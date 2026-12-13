;; Übersetzung der Rechenknoten (Katalog scripts/material_nodes_math.fnl).
;; Alles entsteht aus Operationen des Materialprogramms (sub, mul, div, floor, min, max, select, saturate, dot3,
;; normalize, time, uv, combine, swizzle, const, pow, sqrt, exp, log, atan2, vertex-color, screen-uv, scene-distance,
;; view, world-normal); gebacken bauen one-minus und clamp die Rezeptarten subtract, maximum und minimum. Eingänge und
;; Hilfen kommen vom Übersetzer (material_graph.fnl).

(local HANDLED {"one-minus" true "clamp" true "negate" true "round" true "sign" true "mod" true "step" true
                "smoothstep" true "remap" true "reflect" true "panner" true "flipbook" true "normal-blend" true
                "power" true "sqrt" true "exp" true "log" true "atan2" true "length" true "distance" true
                "fresnel" true "detail" true "vertex-color" true "depth-fade" true "camera-distance" true
                "fade" true "screen-position" true})

(fn node-of [state id] (. state.graph.by-id id))

;;; Gebacken (Rezept): one-minus und clamp

(fn recipe-add [state entry]
  (table.insert state.recipe-nodes entry)
  (length state.recipe-nodes))

(fn recipe-baked-input [state node add-error recipe-input field-value port-id field-name]
  "Ein Eingang im gebackenen Weg: Kabel wie die Vorgabe. Der Rezeptvertrag nimmt nur Werte 0..1; ein größeres Feld
  ohne Kabel ist ein Fehler am Knoten (live gilt −16..16, aber gebacken rechnet der Rezeptkern nicht damit)."
  (when (not (. state.graph.wires (.. node.id "." port-id)))
    (let [value (field-value node field-name)]
      (when (or (< value 0) (> value 1))
        (add-error state.out nil node.id node.number
                   (.. "gebacken rechnet nur Werte 0 bis 1 (Rezeptvertrag); " field-name " = " value)))))
  (recipe-input state node port-id field-name))

(fn recipe-node [state id recipe-input recipe-constant field-value add-error]
  "one-minus als subtract(1, a), clamp als minimum(maximum(x, low), high); nil für andere Knoten."
  (let [node (node-of state id)]
    (when (and node (or (= node.kind "one-minus") (= node.kind "clamp")))
      (let [key (.. "node:" id)
            baked-in (fn [port-id field-name]
                       (recipe-baked-input state node add-error recipe-input field-value port-id field-name))]
        (or (. state.recipe-at key)
            (let [index (if (= node.kind "one-minus")
                            (recipe-add state {:kind "subtract"
                                               :a (recipe-constant state 1)
                                               :b (baked-in "a" "a")})
                            (let [upper (recipe-add state {:kind "maximum"
                                                           :a (baked-in "x" "x")
                                                           :b (baked-in "low" "low")})]
                              (recipe-add state {:kind "minimum" :a upper
                                                 :b (baked-in "high" "high")})))]
              (tset state.recipe-at key index)
              index))))))

;;; Live (Programm)

(fn mod-code [state id push a b]
  "GLSL mod: a − b · floor(a / b)."
  (let [q (push state :floor id [(push state :div id [a b])])]
    (push state :sub id [a (push state :mul id [b q])])))

(fn base-uv [state id push input]
  "Der Eingang uv eines Knotens, ohne Kabel die Texturkoordinate des Teils."
  (if (. state.graph.wires (.. id ".uv"))
      (input "uv")
      (push state :uv id [] 0)))

(fn panner-code [state node id push push-const input]
  "uv + time · speed; Uhr 15 wie der Knoten time. Das Tempo kommt als Vektor über den Eingang speed (Unreal), sonst
  aus den Achsenfeldern speed-x/speed-y. Der UV-Eingang zuerst: Sein Quellgraph rechnet, bevor Register gehalten werden."
  (let [clock 15
        uv (base-uv state id push input)
        zero (push-const state id 0)
        ;; Ein Vektor am Eingang speed verschiebt nur u und v: z und w bleiben null (sonst wanderten z/w der UV mit).
        speed (if (. state.graph.wires (.. id ".speed"))
                 (let [vector (input "speed" nil)]
                   (push state :combine id [vector vector zero zero] [:x :y :x :x]))
                 (push state :combine id [(input "speed-x" "speed-x") (input "speed-y" "speed-y") zero zero]
                       [:x :x :x :x]))
        moved (push state :mul id [(push state :time id [] clock) speed])]
    (tset state.clocks clock true)
    (push state :add id [uv moved])))

(fn flipbook-code [state node id push push-const input]
  "i = floor(time · rate) mod (columns · rows); uv' = (uv + (i mod columns, floor(i / columns))) / (columns, rows).
  Der UV-Eingang zuerst: Ein verschachteltes Flipbook rechnet so, bevor Zelle und Größe Register halten (sonst
  „9 Werte zugleich“)."
  (let [clock 15
        uv (base-uv state id push input)
        columns (input "columns" "columns")
        rows (input "rows" "rows")
        frames (push state :mul id [columns rows])
        frame (mod-code state id push
                        (push state :floor id [(push state :mul id [(push state :time id [] clock)
                                                                    (input "rate" "rate")])])
                        frames)
        row (push state :floor id [(push state :div id [frame columns])])
        column (push state :sub id [frame (push state :mul id [columns row])])
        zero (push-const state id 0)
        one (push-const state id 1)
        cell (push state :combine id [column row zero zero] [:x :x :x :x])
        scale (push state :combine id [columns rows one one] [:x :x :x :x])]
    (tset state.clocks clock true)
    (push state :div id [(push state :add id [uv cell]) scale])))

(fn normal-blend-code [state node id push push-const field-value input]
  "Whiteout: normalize(a.xy + b.xy, a.z · b.z); Reoriented (RNM) auf Normale im Tangentenraum −1..1. Ein freier Eingang
  ist die flache Normale, und mit ihr zu mischen ändert nichts: Der andere Eingang geht unverändert durch (ohne
  normalize; RNM mit a = (0, 0, −1) gäbe sonst normalize(0)), ohne beide Kabel die flache Normale selbst."
  (let [wired-a (. state.graph.wires (.. id ".a"))
        wired-b (. state.graph.wires (.. id ".b"))]
    (if (and (not wired-a) (not wired-b)) (push-const state id 0 0 1 0)
        (not wired-b) (input "a" nil)
        (not wired-a) (input "b" nil)
        (let [a (input "a" nil)
              b (input "b" nil)]
          (if (= (field-value node "mode") "reoriented")
              (let [t (push state :add id [a (push-const state id 0 0 1 0)])
                    u (push state :mul id [b (push-const state id -1 -1 1 0)])
                    d (push state :dot3 id [t u])
                    td (push state :mul id [t d])
                    tz (push state :swizzle id [t] [:z :z :z :z])]
                (push state :normalize id [(push state :sub id [td (push state :mul id [u tz])])]))
              (let [sum (push state :add id [a b])
                    az (push state :swizzle id [a] [:z :z :z :z])
                    bz (push state :swizzle id [b] [:z :z :z :z])
                    zz (push state :mul id [az bz])]
                (push state :normalize id [(push state :combine id [sum sum zz zz] [:x :y :x :x])])))))))

(fn remap-code [state node id push push-const field-value input]
  "out-low + (x − in-low) · (out-high − out-low) / (in-high − in-low) als gewöhnliche Anweisungen; keine eigene
  Vorrechnung, das allgemeine Falten rechnet, was fest ist. Stehen alle vier Grenzen fest, in der Folge
  (x − in-low) · ((out-high − out-low) / (in-high − in-low)) + out-low: Der Faktor faltet zu einer Konstante (sub, mul,
  add); x = in-low gibt genau out-low, auch bei fast gleichen Grenzen. Gleiche Grenzen faltet es nicht (Teilung durch
  null): Die Teilung bleibt und setzt das Fehlerbit wie ein Kabel mit 0. Mit Kabeln an den Grenzen sechs Rechenschritte."
  (let [fixed? (fn [port] (not (. state.graph.wires (.. id "." port))))
        x (input "x" "x")
        in-low (input "in-low" "in-low")
        span (push state :sub id [(input "in-high" "in-high") in-low])
        range (push state :sub id [(input "out-high" "out-high") (input "out-low" "out-low")])
        shifted (push state :sub id [x in-low])]
    (if (and (fixed? "in-low") (fixed? "in-high") (fixed? "out-low") (fixed? "out-high"))
        (push state :add id [(push state :mul id [shifted (push state :div id [range span])])
                             (input "out-low" "out-low")])
        (push state :add id [(input "out-low" "out-low")
                             (push state :mul id [(push state :div id [shifted span]) range])]))))

;;; Knoten auf den Operationen 50–57

(fn length-code [state id push input]
  "Länge: sqrt(dot3(v, v)) (Op 51 über 22)."
  (let [v (input "vector" nil)]
    (push state :sqrt id [(push state :dot3 id [v v])])))

(fn distance-code [state id push input]
  "Abstand: length(a − b) = sqrt(dot3(a − b, a − b))."
  (let [d (push state :sub id [(input "a" nil) (input "b" nil)])]
    (push state :sqrt id [(push state :dot3 id [d d])])))

(fn fresnel-code [state node id push push-const field-value input]
  "pow(saturate(1 − dot(norm(normal), norm(−view))), power) · (1 − base) + base, wie Godot und Unity
  (pow(1 − saturate(dot(N, V)), p)); mit normierten Vektoren ist 1 − dot(n, −view) = 1 + dot(n, view). Der Eingang
  normal ist eine Normale in der Welt wie Godots NORMAL (etwa der Ausgang normal der Texturkoordinate); ohne Kabel die
  Weltnormale des Teils (Op 49). Keine Drehung aus dem Tangentenraum: Sie verlangte Tangenten am Modell, die
  die Vorschaukörper nicht haben. Fester Grundanteil 0: ohne Mischen (pow liefert nie −0, also gäbe + 0 dasselbe Bit)."
  (let [n (push state :normalize id [(if (. state.graph.wires (.. id ".normal"))
                                         (input "normal" nil)
                                         (push state :world-normal id))])
        v (push state :normalize id [(push state :view id)])
        facing (push state :saturate id [(push state :add id [(push state :dot3 id [n v]) (push-const state id 1)])])
        powered (push state :pow id [facing (input "power" "power")])]
    (if (and (not (. state.graph.wires (.. id ".base"))) (= 0 (field-value node "base")))
        powered
        (let [base (input "base" "base")]
          (push state :add id [(push state :mul id [powered (push state :sub id [(push-const state id 1) base])])
                               base])))))

(fn map-slot [state id path space add-error]
  "Der Kartenplatz einer Detailabtastung, angelegt wie bei `sample` (bis acht Dateien, arrange-samples ordnet sie
  in Schichtbilder); mehr und eine leere Datei sind Fehler am Knoten."
  (let [numeric (= space :numeric)
        key (if numeric (.. path "|numeric") path)
        known (. state.sample-slots key)
        slot (or known (+ 1 (length state.maps)))]
    (when (not known)
      (tset state.sample-slots key slot)
      (table.insert state.maps (if numeric {: slot : path :space :numeric} {: slot : path})))
    (when (or (> slot 8) (= path ""))
      (let [node (. state.graph.by-id id)]
        (add-error state.out nil id (and node node.number)
                   (if (= path "") "detail braucht eine Datei" "Höchstens acht Bilder, Dateien und gebackene Knoten je Material"))))
    slot))

(fn detail-uv [state node id push push-const input field-value]
  "Die Texturkoordinate mal Größe; ohne Kabel die UV des Teils, ohne abweichende Größe unverändert."
  (let [uv (if (. state.graph.wires (.. id ".uv")) (input "uv" nil) (push state :uv id [] 0))
        wired (. state.graph.wires (.. id ".scale"))
        scale (field-value node "scale")]
    (if (and (not wired) (= 1 (. scale 1)) (= 1 (. scale 2)) (= 1 (. scale 3)))
        uv
        (push state :mul id [uv (if wired (input "scale" nil)
                                     (state.push-field state id (.. id "|scale") (. scale 1) (. scale 2) (. scale 3)
                                                       1))]))))

(fn detail-code [state node id port push push-const field-value input add-error]
  "Detailkarte: Farbe base · mix(1, 2 · d, mask) oder Normale RNM aus derselben Datei (dort space=normal).
  Der Ausgang entscheidet, welche Abtastung entsteht; beide zusammen belegen die zwei Kartenplätze. Knotensemantik:
  ohne Kabel an base (weiß) keine Multiplikation, mit fester Maske 1 ist mix(1, 2·d, 1) = 2·d (ohne den Weg über
  2·d − 1)."
  (let [path (field-value node "path")
        uv (detail-uv state node id push push-const input field-value)]
    (if (= port "normal")
        (let [packed (push state :sample id [uv] (map-slot state id path :numeric add-error))
              detail (push state :sub id [(push state :mul id [packed (push-const state id 2 2 2 1)])
                                          (push-const state id 1 1 1 0)])]
          (if (not (. state.graph.wires (.. id ".normal")))
              ;; Flache Basis (0, 0, 1): RNM ist dann die Detailnormale selbst (t = (0, 0, 2) kürzt sich heraus).
              (push state :normalize id [detail])
              ;; RNM: r = t · dot(t, u) − u · t.z mit t = base + (0, 0, 1), u = detail · (−1, −1, 1); die Normale ist
              ;; r / t.z. Bei t.z → 0 (Basis gegen (0, 0, −1)) ist die Drehung unbestimmt. Stetig statt einer Schwelle:
              ;; s = max(t.z, ε), w = t.z / s, m = r / s + whiteout · (1 − w), normalize(m). Ab t.z ≥ ε ist es RNM
              ;; (w = 1), darunter geht es gleitend in Whiteout (b.xy + d.xy, b.z · d.z) über; bei t.z = 0 ist r = 0
              ;; und m allein Whiteout (kein normalize(0)). ε = 1/128: Basis mehr als rund 172,8° vom Lot.
              (let [base (input "normal" nil)
                    t (push state :add id [base (push-const state id 0 0 1 0)])
                    u (push state :mul id [detail (push-const state id -1 -1 1 0)])
                    d (push state :dot3 id [t u])
                    td (push state :mul id [t d])
                    tz (push state :swizzle id [t] [:z :z :z :z])
                    r (push state :sub id [td (push state :mul id [u tz])])
                    s (push state :max id [tz (push-const state id 0.0078125)])
                    w (push state :div id [tz s])
                    sum (push state :add id [base detail])
                    zz (push state :mul id [(push state :swizzle id [base] [:z :z :z :z])
                                            (push state :swizzle id [detail] [:z :z :z :z])])
                    white (push state :combine id [sum sum zz zz] [:x :y :x :x])
                    rest (push state :mul id [white (push state :sub id [(push-const state id 1) w])])]
                (push state :normalize id [(push state :add id [(push state :div id [r s]) rest])]))))
        (let [detail (push state :sample id [uv] (map-slot state id path :color add-error))
              fixed-mask (and (not (. state.graph.wires (.. id ".mask")))
                              (= 1 (field-value node "mask")))
              twice (push state :mul id [detail (push-const state id 2)])
              factor (if fixed-mask twice
                         (push state :add id [(push state :mul id [(push state :sub id [twice (push-const state id 1)])
                                                                   (input "mask" "mask")])
                                              (push-const state id 1)]))]
          (if (. state.graph.wires (.. id ".base"))
              (push state :mul id [(input "base" nil) factor])
              factor)))))

(fn fade-code [state node id push push-const field-value input add-error]
  "saturate((x − near) / (far − near)). Stehen Nah und Fern fest und sind als Float32 gleich (die Engine nimmt
  Konstanten als Float32: 1 und 1,00000001 sind dieselbe Zahl) oder ist ihre Differenz subnormal (die GPU nimmt sie
  als 0), wäre es eine Teilung durch eine feste Null, und die
  Engine verwürfe das ganze Programm: ein Fehler am Knoten, der Knoten liefert 0."
  (let [fixed? (fn [port] (not (. state.graph.wires (.. id "." port))))]
    (if (and (fixed? "near") (fixed? "far")
             ;; Unter der kleinsten Normalen (2^-126) rechnet die GPU die Differenz als 0 (Flush to zero).
             (< (math.abs (state.f32 (- (state.f32 (field-value node "far")) (state.f32 (field-value node "near")))))
                1.1754943508222875e-38))
        (do (add-error state.out nil id node.number
                       "Ausblenden: Nah und Fern sind gleich oder zu nah beieinander (Teilung durch null)")
            (push-const state id 0))
        (let [x (input "x" "x") near (input "near" "near") far (input "far" "far")]
          (push state :saturate id [(push state :div id [(push state :sub id [x near])
                                                          (push state :sub id [far near])])])))))

(fn vertex-color-code [state id port push]
  "Op 55: die rohe Eckpunktfarbe; der Ausgang alpha nimmt deren vierten Kanal."
  (let [value (push state :vertex-color id)]
    (if (= port "alpha")
        (push state :swizzle id [value] [:w :w :w :w])
        value)))

(fn program-node [state id port push push-const field-value program-input add-error]
  "Der Wert eines Rechenknotens als Anweisung; nil für andere Knoten. port wählt bei mehreren Ausgängen."
  (let [node (node-of state id)
        kind (and node node.kind)
        key (if port (.. id "." port) id)]
    (when (and node (. HANDLED kind))
      (or (. state.value-at key)
          (let [input (fn [port field] (program-input state node port field id))
                value (case kind
                        "one-minus" (push state :sub id [(push-const state id 1) (input "a" "a")])
                        "negate" (push state :sub id [(push-const state id 0) (input "a" "a")])
                        ;; floor(a) + (frac(a) ≥ ½ ? 1 : 0) statt floor(a + ½): a + ½ rundet in Float32 knapp unter ½
                        ;; (0,49999997) auf 1. a − floor(a) und frac − ½ sind in Float32 exakt.
                        "round" (let [a (input "a" "a")
                                      whole (push state :floor id [a])
                                      up (push state :select id [(push state :sub id [(push state :sub id [a whole])
                                                                                     (push-const state id 0.5)])
                                                                 (push-const state id 1) (push-const state id 0)])]
                                  (push state :add id [whole up]))
                        "sign" (let [a (input "a" "a")
                                     neg (push state :sub id [(push-const state id 0) a])
                                     up (push state :select id [a (push-const state id 1) (push-const state id 0)])
                                     down (push state :select id [neg (push-const state id 1) (push-const state id 0)])]
                                 (push state :sub id [up down]))
                        "mod" (mod-code state id push (input "a" "a") (input "b" "b"))
                        "step" (push state :select id [(push state :sub id [(input "x" "x") (input "edge" "edge")])
                                                       (push-const state id 1) (push-const state id 0)])
                        "smoothstep" (let [t (push state :saturate id
                                                   [(push state :div id
                                                          [(push state :sub id [(input "x" "x") (input "edge0" "edge0")])
                                                           (push state :sub id [(input "edge1" "edge1") (input "edge0" "edge0")])])])]
                                       (push state :mul id
                                             [(push state :mul id [t t])
                                              (push state :sub id [(push-const state id 3)
                                                                   (push state :mul id [t (push-const state id 2)])])]))
                        "clamp" (push state :min id [(push state :max id [(input "x" "x") (input "low" "low")])
                                                      (input "high" "high")])
                        "remap" (remap-code state node id push push-const field-value input)
                        "reflect" (let [normal (input "normal" "normal") vector (input "vector" "vector")
                                        d (push state :dot3 id [normal vector])
                                        twice (push state :mul id [d (push-const state id 2)])]
                                    (push state :sub id [vector (push state :mul id [twice normal])]))
                        "panner" (panner-code state node id push push-const input)
                        "flipbook" (flipbook-code state node id push push-const input)
                        "normal-blend" (normal-blend-code state node id push push-const field-value input)
                        ;; Je eine Operation der Engine.
                        "power" (push state :pow id [(input "a" "a") (input "b" "b")])
                        "sqrt" (push state :sqrt id [(input "a" "a")])
                        "exp" (push state :exp id [(input "a" "a")])
                        "log" (push state :log id [(input "a" "a")])
                        "atan2" (push state :atan2 id [(input "a" "a") (input "b" "b")])
                        "length" (length-code state id push input)
                        "distance" (distance-code state id push input)
                        "fresnel" (fresnel-code state node id push push-const field-value input)
                        "detail" (detail-code state node id port push push-const field-value input add-error)
                        "vertex-color" (vertex-color-code state id port push)
                        ;; Tiefenausblenden liest die Szene hinter dem Bildpunkt (Op 57) und verlangt die
                        ;; Tiefenkopie der Materialregel; welche Mischarten sie tragen, prüft der Übersetzer.
                        ;; scene-distance liefert den Abstand nur in x: auf alle Kanäle, damit der Knoten als Maske und
                        ;; als Farbe ein Grau ist.
                        "depth-fade" (let [scene (push state :swizzle id [(push state :scene-distance id)]
                                                       [:x :x :x :x])]
                                       (tset state.out :scene-depth true)
                                       (push state :saturate id [(push state :div id [scene (input "distance" "distance")])]))
                        "camera-distance" (let [view (push state :view id)]
                                            (push state :sqrt id [(push state :dot3 id [view view])]))
                        "fade" (fade-code state node id push push-const field-value input add-error)
                        "screen-position" (push state :screen-uv id))]
            (tset state.value-at key value)
            value)))))

{: recipe-node : program-node}
