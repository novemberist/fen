;; Materialgraph: aus den Zeilen einer Materialdatei (material_text.fnl) entsteht, was die Engine schon kann: ein
;; Materialprogramm, Programmkarten (Dateien und Bilder aus Rezepten) und Teilkarten. Ohne Engine lauffähig.
;;
;;   (local mg (require :material_graph))
;;   (local out (mg.compile document {:size 128}))
;;   out.program   ; Tabelle für engine.material-program (Fragment) oder nil
;;   out.maps      ; [{:slot 1 :path "x.png"}], Programmkarten der sample-Knoten und Bildknoten (Bildname recipe:…)
;;   out.images    ; [{:node :name :channel}] Bildknoten, die das Programm liest oder die abgesenkt sind (Editor)
;;   out.clocks    ; Liste der Uhren der time-Knoten
;;   out.sway      ; Wiegen im Wind (Knoten wind am Eingang offset) oder nil
;;   out.params    ; Vierer der Parameter (param 0..3) für die Regel oder nil; out.param-list nennt Namen und Art
;;   out.scene-depth ; true, wenn ein Programm scene-distance liest (Knoten depth-fade): Regel braucht die Tiefenkopie
;;   out.blend-rule ; dazu die bekannte Mischart der Engine (:alpha, :add) für set-model-blend-rule vor dem Laden, sonst nil
;;   out.classes   ; Knoten → :live, :image (Bildknoten, für den Nutzer „gebacken“), :vertex oder :bad
;;   out.errors    ; [{:wire "farbe.in" :node "farbe" :line 7 :reason "…"}]; ein falsches Kabel wirkt nicht
;;   out.notes     ; nil oder Hinweise wie out.errors, die nichts verwerfen (etwa Kamera an der Maske im Schatten);
;;                 ; fehlt ohne Hinweis, damit die Übersetzung sonst gleich bleibt
;;   out.lowered   ; {Kanal → Pfad oder Bildname}: sample und Bildknoten ohne Rechnen, zur Teilkarte abgesenkt
;;   out.standard  ; {Kabel → true}: Kabel aus dem Knoten maps ohne Rechnen in ihren Eingang (Standardweg, kein Programm)
;;   out.shadow-program ; Programm der Maske im Schatten (masked, Kabel wirkt) oder nil; Parameter, Uhren und
;;                 ; Programmkarten wie out.program
;;   out.alpha     ; {:input "opacity"|"mask"|nil :kind :none|:live|:default}: Eingang der Mischart und ob ein
;;                 ; Kabel wirkt
;;   out.surface-wires ; {Eingang → true}: Kabel an der Oberfläche, die wirken (vor dem Absenken, ohne Standardweg)
;;   out.plan      ; mit :plan das rohe Programm mit Quellports und Bindungen vor der Modellmodulation („Als Bild
;;                 ; speichern“ im Editor), sonst der Grund in out.plan-problem
;;
;; Ein Bildknoten ist ein Bild, dessen Name sein Rezept ist (texture_transfer.recipe-name, recipe:1;…); das Programm
;; liest ihn mit sample wie eine Datei.
(local bit (require :bit))
(local mt (require :material_text))
(local catalog (require :material_nodes))
;; Rechenknoten ohne neue Operation: eigene Übersetzung, hier nur eingehängt.
(local math-nodes (require :material_graph_math))
;; Knoten „Karten“ (maps) und Absenken von sample zur Teilkarte.
(local image-plan (require :material_image_plan))
(local maps-node (require :material_graph_maps))
;; Live-Fassungen von Rampe, Rauschen und Mustern.
(local procedural (require :material_graph_procedural))
;; Bildnamen aus Rezepten: die eine Stelle, die ein Rezept in einen Namen übersetzt.
(local transfer (require :texture_transfer))

(local MAX-RECIPE 32)
;; Anweisungen je Programm: die Grenze der Engine (uv_programs.f90, MAX_UV_FRAGMENT_INSTRUCTIONS).
(local MAX-CODE 112)
(local MAX-CONSTANTS 64)
(local MAX-REGISTERS 8)
;; Abtastungen (sample, cube) je Programm: die Grenze der Engine (uv_programs.f90, MAX_UV_SAMPLES).
(local MAX-SAMPLES 12)
(local DEFAULT-SIZE 512)
;; Höchstens acht Bilder je Material (Programmkarten als Schichtbilder): Dateien, die zweimal gelesen werden (Farbe und
;; Zahlen), und Bildknoten zählen gleich.
(local EIGHT-IMAGES "Höchstens acht Bilder, Dateien und gebackene Knoten je Material")
(local SURFACE-LABELS {"base" "Grundfarbe" "rough" "Rauheit" "metal" "Metall" "normal" "Normale" "emission" "Eigenleuchten"
                       "opacity" "Deckkraft" "mask" "Maske" "offset" "Versatz"})
;; Parameter je Material: so viele Vierer hat die Regel (param 0..3).
(local MAX-PARAMS 4)
;; Anteile des Ausgangs surface: Kanal und Bit der Maske in w.
(local SURFACE-PARTS {"rough" [:x 1] "metal" [:y 2] "opacity" [:z 4]})

;;; Lesen

(fn read-graph [document]
  "Knoten und gültige Kabel der Datei: {:nodes [..] :by-id {} :wires {Ziel → Zeile}}."
  (let [graph {:nodes [] :by-id {} :wires {} :wire-list []}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key)
        (let [node {:id line.key :kind line.node-kind :line line :number line.number :bad line.bad
                    :spec (. catalog.by-kind line.node-kind)}]
          (table.insert graph.nodes node)
          (tset graph.by-id node.id node))))
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "wire") line.key (not line.bad))
        (tset graph.wires line.key line)
        (table.insert graph.wire-list line)))
    graph))

(fn field-value [node name]
  "Der Wert eines Felds: aus der Zeile, sonst die Vorgabe des Katalogs."
  (let [field (catalog.field-of node.kind name)
        part (and field (mt.field-of node.line name))]
    (if (and part (not node.bad))
        (let [value (mt.typed part.value)]
          (if (catalog.field-problem field value) field.default value))
        (and field field.default))))

;;; Fehler am Kabel und am Knoten

(fn add-error [out wire node number reason]
  (table.insert out.errors {: wire : node :line number : reason}))

(fn drop-wire [state wire reason]
  (let [line (. state.graph.wires wire)]
    (add-error state.out wire (wire:match "^(.-)%.") (and line line.number) reason)
    (tset state.graph.wires wire nil)))

(fn drop-unplaced-params [state index-of]
  "Ein Parameterknoten ohne Vierer (mehr als vier Namen, Name schon als andere Art; der Fehler am Knoten steht schon)
  gilt nicht: Seine Kabel fallen mit Fehler weg, statt still den Vierer 0 zu lesen."
  (each [_ node (ipairs state.graph.nodes)]
    (when (and node.spec node.spec.param (not node.bad) (= nil (. index-of node.id)))
      (tset state.out.classes node.id :bad)
      (let [keys (icollect [key line (pairs state.graph.wires)] (when (= line.from node.id) key))]
        (table.sort keys)
        (each [_ key (ipairs keys)]
          (drop-wire state key (.. "Der Knoten " node.id " gilt nicht")))))))

;;; Rezept

(fn clamp01 [value] (math.max 0 (math.min 1 value)))

(fn recipe-constant [state value]
  "Eine Konstante im Rezept. Der Schlüssel liegt im eigenen Namensraum: Kein Knotenname kann ihn treffen."
  (let [key (.. "constant:" (tostring (clamp01 value)))
        known (. state.recipe-at key)]
    (or known
        (do (table.insert state.recipe-nodes {:kind :constant :value (clamp01 value)})
            (tset state.recipe-at key (length state.recipe-nodes))
            (length state.recipe-nodes)))))

(fn fnv1a [text]
  "FNV-1a über die Bytes von text, 32 Bit (als Zahl von bit.tobit)."
  (var hash (bit.tobit 2166136261))
  (for [index 1 (length text)]
    (set hash (bit.bxor hash (string.byte text index)))
    ;; · 16777619 = · 2^24 + · 403, ohne Doppelgenauigkeit zu verlieren; tobit nimmt den Rest modulo 2^32.
    (set hash (bit.tobit (+ (bit.lshift hash 24) (* hash 403)))))
  hash)

(fn name-seed [name]
  "Startwert eines Knotens aus seinem Namen: FNV-1a über die Bytes, auf 24 Bit gefaltet (0..2^24 − 1).
  Gleicher Name, gleiches Muster, wo der Knoten im Rezept auch steht; umbenannt ein anderes. Gebacken wie live."
  (let [hash (fnv1a name)]
    (bit.bxor (bit.rshift hash 24) (bit.band hash 0xFFFFFF))))

(fn seed-of [node]
  "Startwert eines Knotens: das Feld seed, sonst der seines Namens. 0 ist ein Wert. Gebacken wie live."
  (or (field-value node "seed") (name-seed node.id)))

(fn bake-seed [document]
  "Startwert des Satzes (Zeile bake), Vorgabe 1; eine ungültige Zeile (line.bad, etwa seed=1.5) wirkt nicht (sonst
  gäbe das Rauschen live Hälften mit Nachkommateil, die die Engine abweist)."
  (let [line (mt.line-of document "bake")
        value (and line (not line.bad) (mt.value-at document "bake" "seed"))]
    (if (= (type value) :number) value 1)))

(var recipe-node nil)

(fn recipe-input [state node port-id field-name]
  (let [line (. state.graph.wires (.. node.id "." port-id))]
    (if line
        (recipe-node state line.from)
        (recipe-constant state (field-value node field-name)))))

(fn wood-block [state node]
  "Alle Holzknoten eines Rezepts (eines Bildes) teilen ihren Block; ein zweiter anderer Block ist ein Fehler."
  (let [block {}]
    (each [_ [name default] (ipairs catalog.WOOD)]
      (tset block name (field-value node name)))
    (if state.wood
        (each [name value (pairs block)]
          (when (not= value (. state.wood name))
            (add-error state.out nil node.id node.number
                       (.. "Holzknoten eines Bildes teilen ihre Holzwerte, " name " weicht ab"))))
        (set state.wood block))))

(set recipe-node
     (fn [state id]
       "Die Nummer des Knotens im Rezept (ab 1); Eingänge zuerst, jede Quelle einmal."
       (let [known (. state.recipe-at (.. "node:" id))]
         (or known
             (math-nodes.recipe-node state id recipe-input recipe-constant field-value add-error)
             (let [node (. state.graph.by-id id)
                   entry {:kind node.kind}
                   copy (fn [...] (each [_ name (ipairs [...])] (tset entry name (field-value node name))))]
               (case node.kind
                 "mix" (do (set entry.a (recipe-input state node "a" "a"))
                           (set entry.b (recipe-input state node "b" "b"))
                           (if (. state.graph.wires (.. id ".mask"))
                               (set entry.mask (recipe-input state node "mask" "value"))
                               (copy "value")))
                 "curve" (do (set entry.a (recipe-input state node "a" "a")) (copy "low" "high"))
                 "constant" (copy "value")
                 (where (or "wood-grain" "wood-end"))
                 (do (copy "period" "octaves" "warp" "jitter" "channel")
                     (when (= node.kind "wood-grain") (copy "cut"))
                     (wood-block state node))
                 (where (or "wood" "marble")) (do (copy "period" "octaves" "warp") (set entry.seed (seed-of node)))
                 "radial" (copy "bevel")
                 _ (if node.spec.bake
                       (do (set entry.a (recipe-input state node "a" "a"))
                           (set entry.b (recipe-input state node "b" "b")))
                       (= node.spec.group :noise)
                       (do (copy "period" "octaves" "gain" "warp" "mode") (set entry.seed (seed-of node)))
                       ;; Nur die Felder des Katalogs (ohne scale: das Bild ist eine Kachel, ohne bake und
                       ;; ohne seed, der steht darunter); was eine Art nicht hat, setzt der Rezeptarbeitsbereich auf seine
                       ;; Vorgabe, die der Kern dort nicht liest.
                       (= node.spec.group :pattern)
                       (do (each [_ field (ipairs node.spec.fields)]
                             (when (and (not= field.name "scale") (not= field.name "bake") (not= field.name "seed")) (copy field.name)))
                           (set entry.seed (seed-of node)))))
               (table.insert state.recipe-nodes entry)
               (tset state.recipe-at (.. "node:" id) (length state.recipe-nodes))
               (length state.recipe-nodes))))))

(fn stops-of [node]
  (let [flat (field-value node "stops") stops []]
    (for [index 1 (/ (length flat) 4)]
      (let [at (* 4 (- index 1))]
        (table.insert stops [(. flat (+ at 1)) (. flat (+ at 2)) (. flat (+ at 3)) (. flat (+ at 4))])))
    stops))

(fn ramp-style [recipe node]
  "Übergang und Farbraum einer Rampe ins Rezept; Vorgaben (linear, RGB) bleiben fort."
  (let [mode (field-value node "interpolation")
        space (field-value node "space")]
    (when (and mode (not= mode "linear")) (set recipe.ramp-interpolation mode))
    (when (and space (not= space "rgb")) (set recipe.ramp-space space))))

(fn surface-at [document field]
  "Ein Feld der Zeile surface; eine ungültige Zeile (line.bad) wirkt nicht, wie beim Anwenden (materials.usable) und im
  Schlüssel der Kleinbilder (sonst ginge base einer Zeile mit rough=kaputt ins Rezept). Auch die Domäne: Eine
  ungültige Zeile mit domain=decal macht kein Decal, an jeder Stelle (materials.decal-domain?, decal_materials,
  material_graph_maps)."
  (let [line (mt.line-of document "surface")]
    (when (and line (not line.bad)) (mt.value-at document "surface" field))))

(fn surface-number [document field default]
  (let [value (surface-at document field)]
    (if (= (type value) :number) value default)))

(fn surface-color [document field default]
  (let [value (surface-at document field)]
    (if (and (= (type value) :table) (>= (length value) 3)) value default)))

(local MIN-NORMAL 1.1754943508222875e-38)

(fn finite? [value]
  (and (= value value) (not= value math.huge) (not= value (- math.huge))))

(fn round-even [value]
  "Ganze Zahl zur nächsten, bei genau 0,5 zur geraden (IEEE-Rundung)."
  (let [below (math.floor value)
        rest (- value below)]
    (if (> rest 0.5) (+ below 1)
        (< rest 0.5) below
        (= 0 (% below 2)) below
        (+ below 1))))

(fn f32 [value]
  "Der Wert als Float32 (was die Engine aus einer Konstanten macht), zur geraden gerundet."
  (if (or (= value 0) (not (finite? value))) value
      (let [rounded
            (if (< (math.abs value) MIN-NORMAL)
                ;; Subnormale: Vielfache von 2^-149 (unter der halben kleinsten wird es null, mit Vorzeichen).
                (let [small (math.ldexp (round-even (math.ldexp value 149)) -149)]
                  (if (= small 0) (* value 0) small))
                (let [(mantissa exponent) (math.frexp value)]
                  (math.ldexp (round-even (* mantissa 16777216)) (- exponent 24))))]
        (if (> (math.abs rounded) 3.4028234663852886e38) (if (< rounded 0) (- math.huge) math.huge) rounded))))

;;; Einteilung: Jeder Knoten ist live (Materialprogramm), ein Bildknoten (:image: ein Bild aus dem Rezept seiner
;;; Quellen, gelesen wie eine Datei), :vertex (Eckpunkt-Ausgang) oder :bad. Regeln in Folge:
;;;   K1 ungültig (Zeile, Art, uneingebettet, Parameter ohne Vierer, was es nicht gibt)          → :bad
;;;   K2 Eckpunkt-Ausgang (wind)                                                                → :vertex
;;;   K3 eigenes Bild: Art nur als Bild, bake=true, oder im Decal Rampe, Rauschen, Muster       → :image
;;;      (vector und scale lesen live, wo das Bild steht; jeder andere Eingang braucht eine Quelle, die ins Bild passt
;;;      (bakeable), sonst fällt dieses Kabel mit dem Grund der tiefsten Ursache; Prüfung am Knoten und Rezept je Bild)
;;;   K4 Teil eines Bildes: mindestens ein Kabel hinaus, jedes an einen Eingang (nicht vector/scale) eines Bildknotens,
;;;      und bakeable (rückwärts bis zum Fixpunkt, settle-parts)                                → :image
;;;   K5 sonst                                                                                  → :live

(local COORDINATE {"vector" true "scale" true})

(fn bake-on? [node]
  "Ob der Knoten mit dem Feld bake=true selbst ein Bild ist."
  (and node.spec node.spec.kernel (= true (field-value node "bake"))))

(fn image-root? [domain node]
  "K3: ein eigenes Bild (Art nur als Bild, bake=true, im Decal Rampe, Rauschen und Muster: die Engine rechnet sie dort
  nicht live, decal_set_material)."
  (and node.spec (or (= node.spec.class :image) (bake-on? node)
                     (and (= domain "decal") (procedural.live? node.kind)))))

(fn pattern-port-problem [node port]
  (when (and node (not node.bad) (. procedural.PATTERN-KINDS node.kind)
             (or (= port "mortar") (= port "cell")))
    (.. "Der Musterausgang " port " rechnet nur live")))

(fn image-output-problem [domain node port]
  "Grund, wenn der Ausgang eines gebackenen Musters fehlt. Gilt auch für aufgelöste Ausgänge einer Knotengruppe."
  (let [problem (pattern-port-problem node port)]
    (when (and problem (image-root? domain node))
      (.. problem ". Ein gebackenes Muster liefert nur out"))))

(fn second-normal-path [node]
  "Der gesetzte zweite Bildpfad, auch wenn am Knoten noch der falsche Raum gewählt ist."
  (when (and node (= node.kind "triplanar"))
    (let [path (field-value node "path-b")]
      (when (not= path "") path))))

(fn triplanar-normal? [node]
  (and node (= node.kind "triplanar") (= (field-value node "space") "normal")))

(fn effective-domain [document inherited]
  "Die Domäne der gültigen surface-Zeile, sonst die geerbte Domäne."
  (or (surface-at document "domain") inherited))

(fn recipe-kind? [spec]
  (and spec (or spec.kernel (= spec.class :image))))

(fn ramp-colors-problem [stops]
  "Was der Rezeptkern an den Punkten einer Rampe abwiese (valid_recipe), sonst nil: Farben außerhalb 0..1, Lagen, die
  nach der Rundung auf Float32 nicht streng steigen, mehr als acht Punkte."
  (if (> (length stops) 8) "Eine Rampe im Bild hat höchstens 8 Punkte"
      (do (var problem nil)
          (each [index stop (ipairs stops) &until problem]
            (for [channel 2 4]
              (let [value (. stop channel)]
                (when (and (not problem) (or (< value 0) (> value 1)))
                  (set problem "Eine Farbe der Rampe liegt außerhalb 0..1; im Bild geht nur 0 bis 1"))))
            (when (and (not problem) (> index 1) (<= (f32 (. stop 1)) (f32 (. stops (- index 1) 1))))
              (set problem "Die Punkte der Rampe steigen in Float32 nicht streng (im Bild)")))
          problem)))

(fn image-problem [state node role]
  "Warum der Knoten nicht in ein Bild kann, nur aus ihm selbst (knotenlokal), sonst nil. role :root: er ist das Bild
  (die immer geltenden Gründe); :inside: er rechnet im Rezept eines anderen Bildes (dazu: keine Koordinate, keine
  Rampe, keine Normale)."
  (let [spec node.spec
        id node.id
        wired? (fn [port] (. state.graph.wires (.. id "." port)))]
    (or (and (not (recipe-kind? spec)) (.. node.kind " rechnet nur live"))
        (and (= role :inside) spec.normal "Eine Normale geht in kein Bild hinein")
        (and (= (field-value node "dimensions") "3d") "dimensions=3d geht nicht in ein Bild (es ist eine 2D-Kachel)")
        ;; Rezeptvertrag: Rechenfelder ohne Kabel 0..1 (clamp low=-1, one-minus a=2).
        (accumulate [problem nil _ port (ipairs spec.inputs) &until problem]
          (when (and port.field (not (. COORDINATE port.id)) (not (wired? port.id)))
            (let [value (field-value node port.field)]
              (when (and (= (type value) :number) (or (< value 0) (> value 1)))
                (.. "im Bild rechnet der Kern nur Werte 0 bis 1 (Rezeptvertrag); " port.field " = " value)))))
        (and (= node.kind "curve") (>= (f32 (field-value node "low")) (f32 (field-value node "high")))
             "curve braucht im Bild low < high (Rezeptvertrag)")
        (and spec.color (ramp-colors-problem (stops-of node)))
        (and (= role :inside) spec.color
             "Eine Farbrampe geht in kein Bild hinein (der Kern kennt keine Farbe als Eingang)")
        (and (= role :inside) (or (wired? "vector") (wired? "scale"))
             "vector und scale wirken nur am Bildknoten selbst, nicht in seinem Rezept")
        (and (= role :inside) (let [scale (field-value node "scale")] (and (= (type scale) :number) (not= scale 1)))
             "scale ≠ 1 wirkt nur am Bildknoten selbst, nicht in seinem Rezept"))))

(var classify-node nil)

(fn bakeable [state id port]
  "Ob der Ausgang port samt seinen Quellen in ein Bild passt: nil, sonst die Ursache {:path [Knoten … bis zur
  Ursache] :reason}. Die knotenlokale Prüfung wird gemerkt. Ein Knoten in Arbeit (Kreis über das gedachte Kabel)
  passt nicht."
  (let [node (. state.graph.by-id id)
        live-port (pattern-port-problem node port)
        memo (. state.bake-memo id)]
    (if live-port {:path [id] :reason live-port}
        (= memo true) nil
        memo memo
        (do (tset state.bake-memo id {:path [id] :reason "Kreis"})
            (let [class (classify-node state id)
                  cause (if (or (not node) (= class :bad) (= class :open)) {:path [id] :reason (.. "der Knoten " id " gilt nicht")}
                            (let [problem (image-problem state node :inside)]
                              (if problem {:path [id] :reason problem}
                                  (accumulate [found nil _ port (ipairs node.spec.inputs) &until found]
                                    (let [line (. state.graph.wires (.. id "." port.id))
                                          inner (and line (bakeable state line.from line.from-port))]
                                      (when inner
                                        {:path (let [path [id]] (each [_ step (ipairs inner.path)] (table.insert path step)) path)
                                         :reason inner.reason}))))))]
              (tset state.bake-memo id (or cause true))
              cause)))))

(fn bake-reason [node cause]
  "Grund am Kabel in einen Bildknoten mit der tiefsten Ursache, etwa „bump rechnet als Bild; dieser Eingang hängt über
  add an time: time rechnet nur live“."
  (let [path cause.path
        culprit (. path (length path))
        via (fcollect [index 1 (- (length path) 1)] (. path index))]
    (.. node.kind " rechnet als Bild; dieser Eingang hängt "
        (if (> (length via) 0) (.. "über " (table.concat via ", ") " ") "") "an " culprit ": " cause.reason)))

(fn image-channel [node]
  "Kanal des Bildes eines Knotens: normal (bump), color (Rampe), sonst value (Grau, linear)."
  (if node.spec.normal "normal" node.spec.color "color" "value"))

(fn image-recipe [state id size]
  "Rezept des Bildes, das der Knoten id ist (Material, Kleinbild): Knoten des Bildes in Quellfolge, Größe size,
  Startwert bake seed, Startwert je Knoten nach Name; kanonische Ausgänge je Kanal: value der Knoten selbst als Grau,
  color die Rampe des Knotens über der Quelle von in, normal die Quelle von height mit strength. Ohne
  Umgebungsverdeckung, ohne Metall, Eigenleuchten und Alpha. Liefert Rezept und Kanal, oder nil und Grund
  (mehr als 32 Schritte, zwei verschiedene Holzblöcke)."
  (let [node (. state.graph.by-id id)
        sub {:graph state.graph :out {:errors []} :recipe-nodes [] :recipe-at {}}
        channel (image-channel node)
        recipe {:width size :height size :seed (bake-seed state.document) :nodes sub.recipe-nodes
                :ramp [[0 0 0 0] [1 1 1 1]] :normal-strength 0 :ao-strength 0 :ao-radius 0}
        source (fn [port] (let [line (. state.graph.wires (.. id "." port))]
                            (if line (recipe-node sub line.from) (recipe-constant sub 0))))]
    (case channel
      "color" (do (set recipe.color-node (source "in"))
                  (set recipe.ramp (stops-of node))
                  (ramp-style recipe node))
      "normal" (do (set recipe.color-node (source "height"))
                   (set recipe.normal-strength (field-value node "strength")))
      _ (set recipe.color-node (recipe-node sub id)))
    (set recipe.height-node recipe.color-node)
    (set recipe.rough-node recipe.color-node)
    (when sub.wood (set recipe.wood sub.wood))
    (if (> (length sub.recipe-nodes) MAX-RECIPE)
        (values nil (.. (length sub.recipe-nodes) " Rechenschritte in diesem Bild, höchstens " MAX-RECIPE))
        (> (length sub.out.errors) 0) (values nil (. sub.out.errors 1 :reason))
        (values recipe channel))))

(fn file-size [document]
  "Die Größe der Bilder nach der Datei (bake size, Vorgabe 512), ohne die Größe des Aufrufers (Griffzug, Prüfung); eine
  ungültige Zeile bake wirkt nicht (wie bake-seed)."
  (let [line (mt.line-of document "bake")
        wanted (and line (not line.bad) (mt.value-at document "bake" "size"))]
    (if (= (type wanted) :number) wanted DEFAULT-SIZE)))

(fn image-size [state]
  "Größe der Bilder: die des Aufrufers (:size), sonst bake size der Datei, Vorgabe 512."
  (or state.size (file-size state.document)))

(fn image-check [state node]
  "Rezept und Name eines eigenen Bildes (K3) in state.image-of; der Grund, wenn es keins gibt (am Knoten)."
  (let [(recipe channel) (image-recipe state node.id (image-size state))
        (name reason) (if recipe (transfer.recipe-name recipe (image-size state) channel) (values nil channel))]
    (if name (do (tset state.image-of node.id {: name : channel : recipe}) nil)
        recipe (.. "Bildname: " reason)
        reason)))

(set classify-node
     (fn [state id]
       (let [known (. state.out.classes id)
             node (. state.graph.by-id id)]
         (if known known
             (or (not node) node.bad) :bad
             ;; Knotengruppen: Ein Aufruf wirkt erst eingebettet; uneingebettet ist er ein Fehler am Knoten und
             ;; nie still ohne Übersetzung. `material_groups.compile` ersetzt ihn vor diesem Schritt.
             (do
               (tset state.out.classes id :open)
               (if node.spec.embed-only
                   (do
                     (add-error state.out nil id node.number
                                (.. (case node.kind "texture" "Textur" "switch" "Schalter" _ node.kind)
                                    " wirkt nur eingebettet (material_groups.compile)"))
                     (tset state.out.classes id :bad)
                     :bad)
                   (let [own (image-root? state.domain node)]
                     (each [_ port (ipairs node.spec.inputs)]
                       (let [wire (.. id "." port.id)
                             line (. state.graph.wires wire)]
                         (when line
                           (let [source (classify-node state line.from)
                                 from (. state.graph.by-id line.from)]
                             (if (= source :open)
                                 (drop-wire state wire (.. "Das Kabel " line.from " nach " wire " schließt einen Kreis"))
                                 (= source :bad)
                                 (drop-wire state wire (.. "Der Knoten " line.from " gilt nicht"))
                                 ;; Eingang image von sample: nur ein Knoten texture, und den setzt
                                 ;; material_groups vorher in die Felder ein. Was hier noch ankommt, ist kein Bild.
                                 (= port.id "image")
                                 (drop-wire state wire "Der Eingang Textur nimmt nur ein Kabel aus einem Knoten Textur")
                                 (= source :vertex)
                                 (drop-wire state wire (.. from.kind " geht nur in den Eingang Versatz der Oberfläche"))
                                 (and from from.spec.normal)
                                 (drop-wire state wire "Eine Normale geht nur in den Eingang Normale der Oberfläche")
                                 ;; K3: Was ins Bild geht, muss samt Quellen hinein passen; vector und scale lesen live.
                                 (and own (not (. COORDINATE port.id)))
                                 (let [cause (bakeable state line.from line.from-port)]
                                   (when cause (drop-wire state wire (bake-reason node cause)))))))))
                     (let [impossible (procedural.impossible node field-value)
                           problem (and own (not impossible)
                                        (or (image-problem state node :root) (image-check state node)))
                           class (if impossible (do (add-error state.out nil id node.number impossible) :bad)
                                     (= node.spec.class :vertex) :vertex
                                     problem (do (add-error state.out nil id node.number problem) :bad)
                                     own :image
                                     :live)]
                       (tset state.out.classes id class)
                       class))))))))

(fn settle-parts [state]
  "K4, rückwärts bis zum Fixpunkt: Ein live eingeteilter Knoten, der ins Bild passt und dessen Kabel alle in
  Eingänge (nicht vector/scale) von Bildknoten gehen, ist Teil eines Bildes (:image ohne eigenes Bild)."
  (let [classes state.out.classes
        outgoing {}]
    (each [key line (pairs state.graph.wires)]
      (let [list (or (. outgoing line.from) [])]
        (table.insert list key)
        (tset outgoing line.from list)))
    (var changed true)
    (while changed
      (set changed false)
      (each [_ node (ipairs state.graph.nodes)]
        (let [keys (. outgoing node.id)]
          (when (and (= (. classes node.id) :live) keys (> (length keys) 0)
                     (accumulate [all true _ key (ipairs keys) &until (not all)]
                       (let [(target port) (key:match "^(.-)%.([^.]+)$")]
                         (and (not= target "surface") (not (. COORDINATE port)) (= (. classes target) :image))))
                     (= nil (bakeable state node.id)))
            (tset classes node.id :image)
            (set changed true)))))))

(fn classify-all [state]
  "Einteilung aller Knoten (K1–K3 vorwärts, K4 rückwärts)."
  (each [_ node (ipairs state.graph.nodes)]
    (classify-node state node.id))
  (settle-parts state))

;;; Programm: Anweisungen über Werte, dann Register über Lebensdauern

(var program-value nil)

(fn literal-text [literal]
  (if (= (type literal) :table) (table.concat (icollect [_ item (ipairs literal)] (tostring item)) ",") (tostring literal)))

(local CHANNEL-INDEX {:x 1 :y 2 :z 3 :w 4})

;;; Konstantenfalten: Was ganz aus festen Feldern und Konstanten besteht, rechnet der Übersetzer selbst; eine solche
;;; Anweisung entfällt, ihr Wert wird eine Konstante. Gerechnet wird wie im Shader: nach jeder Anweisung auf Float32
;;; gerundet (die Engine übernimmt Konstanten als Float32). Nicht endliche Zwischenwerte werden nicht gefaltet, dann
;;; bleibt die Anweisung stehen und der Prüfer der Engine entscheidet. Ebenso nicht nach nicht normalen Werten (Betrag
;;; unter 2^-126, nicht null) als Quelle oder Zwischenergebnis: Die GPU rechnet sie als null (Flush to zero, Vulkan
;;; sichert Denormale nicht zu), das Orakel nach IEEE; gefaltet stünde einer von beiden still anders da (1e-40/1e-40
;;; gäbe 1 statt des Fehlerbits, −1e-25·1e-25 das Vorzeichen). Eine gefaltete Konstante steht als eigene Anweisung am
;;; Ort der gefalteten (keine frühere gleiche Konstante wird verlängert, sonst hielte sie ihr Register länger als die
;;; Anweisung, die sie ersetzt).

;; Anweisungen, die sich falten lassen, mit ihrer Quellenzahl; sin/cos, normalize und to-linear bleiben stehen
;; (Rundung der GPU nicht zugesichert).
(local FOLD-ARITY {:add 2 :sub 2 :mul 2 :div 2 :min 2 :max 2
                   :saturate 1 :abs 1 :frac 1 :floor 1
                   :swizzle 1 :combine 4 :select 3 :dot3 2 :dot4 2 :cross 2})

(fn lane-of [value channel]
  (if (= channel :x) (. value 1) (= channel :y) (. value 2) (= channel :z) (. value 3)
      (= channel :w) (. value 4) (= channel 0) 0 (= channel 1) 1))

(fn lanes-of [quad literal]
  "Die vier gewählten Kanäle eines Vierers; nil, wenn eine Kanalwahl unbekannt ist."
  (let [result {}]
    (var ok true)
    (for [index 1 4 &until (not ok)]
      (let [value (lane-of quad (. literal index))]
        (if (= nil value) (set ok false) (tset result index value))))
    (when ok result)))

(fn lanes-combined [quads literal]
  "Je Quelle ein gewählter Kanal (ohne Angabe x, wie program-code); nil, wenn eine Kanalwahl unbekannt ist."
  (let [result {}]
    (var ok true)
    (for [index 1 4 &until (not ok)]
      (let [value (lane-of (. quads index) (or (and literal (. literal index)) :x))]
        (if (= nil value) (set ok false) (tset result index value))))
    (when ok result)))

(fn constant-at [state at]
  "Der Vierer einer früheren Anweisung, wenn sie eine Konstante ist (sonst nil), als Float32."
  (let [instruction (and at (. state.code at))]
    (when (and instruction (= instruction.op :const))
      (let [quad (. state.constants (+ 1 instruction.literal))]
        (fcollect [index 1 4] (f32 (. quad index)))))))

(fn fold-value [state op args literal]
  "Der Vierer, den die Anweisung aus lauter Konstanten ergibt; nil, wenn sie nicht faltbar ist, ein Zwischenwert nicht
  endlich bleibt oder eine Quelle bzw. ein Zwischenwert nicht normal ist (Flush to zero der GPU, oben)."
  (when (= (length args) (. FOLD-ARITY op))
    (let [quads (icollect [_ arg (ipairs args)] (constant-at state arg))
          tiny? (fn [value] (and (not= value 0) (< (math.abs value) MIN-NORMAL)))]
      (when (and (= (length quads) (length args))
                 (accumulate [ok true _ quad (ipairs quads) &until (not ok)]
                   (accumulate [lane-ok true _ value (ipairs quad) &until (not lane-ok)] (not (tiny? value)))))
        (var subnormal false)
        (let [r32 (fn [value] (when (tiny? value) (set subnormal true)) (f32 value))
              map4 (fn [f quad] (fcollect [index 1 4] (f (. quad index))))
              zip4 (fn [f a b] (fcollect [index 1 4] (f (. a index) (. b index))))
              zip3 (fn [f a b c] (fcollect [index 1 4] (f (. a index) (. b index) (. c index))))
              ;; GLSL: min = b < a ? b : a, max = a < b ? b : a; saturate = min(max(x, 0), 1) behält −0.
              min2 (fn [x y] (if (< y x) y x))
              max2 (fn [x y] (if (< x y) y x))
              result
              (case op
                :swizzle (lanes-of (. quads 1) literal)
                :combine (lanes-combined quads literal)
                :select (let [test (. quads 1) a (. quads 2) b (. quads 3)]
                          (zip3 (fn [t x y] (if (and (finite? t) (>= t 0)) x y)) test a b))
                :dot3 (let [a (. quads 1) b (. quads 2)
                            d (r32 (+ (r32 (+ (r32 (* (. a 1) (. b 1))) (r32 (* (. a 2) (. b 2)))))
                                      (r32 (* (. a 3) (. b 3)))))]
                        [d d d d])
                :dot4 (let [a (. quads 1) b (. quads 2)
                            d (r32 (+ (r32 (+ (r32 (+ (r32 (* (. a 1) (. b 1))) (r32 (* (. a 2) (. b 2)))))
                                             (r32 (* (. a 3) (. b 3)))))
                                      (r32 (* (. a 4) (. b 4)))))]
                        [d d d d])
                :cross (let [a (. quads 1) b (. quads 2)
                             part (fn [i j] (r32 (- (r32 (* (. a i) (. b j))) (r32 (* (. a j) (. b i))))))]
                         [(part 2 3) (part 3 1) (part 1 2) 0])
                :add (zip4 (fn [x y] (r32 (+ x y))) (. quads 1) (. quads 2))
                :sub (zip4 (fn [x y] (r32 (- x y))) (. quads 1) (. quads 2))
                :mul (zip4 (fn [x y] (r32 (* x y))) (. quads 1) (. quads 2))
                :div (zip4 (fn [x y] (r32 (/ x y))) (. quads 1) (. quads 2))
                :min (zip4 min2 (. quads 1) (. quads 2))
                :max (zip4 max2 (. quads 1) (. quads 2))
                :saturate (map4 (fn [x] (min2 (max2 x 0) 1)) (. quads 1))
                :abs (map4 (fn [x] (r32 (math.abs x))) (. quads 1))
                :frac (map4 (fn [x] (r32 (- x (math.floor x)))) (. quads 1))
                :floor (map4 (fn [x] (if (= x 0) x (r32 (math.floor x)))) (. quads 1)))]
          (when (and result (not subnormal))
            (let [complete? (and (not= nil (. result 1)) (not= nil (. result 2))
                                 (not= nil (. result 3)) (not= nil (. result 4)))]
              (when (and complete?
                         (accumulate [ok true _ value (ipairs result) &until (not ok)] (finite? value)))
                result))))))))

;;; Vertrag „Struktur unabhängig von Werten“: Zwei Graphen, die sich nur in Feldwerten unterscheiden, ergeben dieselben
;;; Programmwörter bis auf den Inhalt der Vierer (außer benannten Ausnahmen).
;;; Die Engine legt je Struktur eine Pipeline an; teilten sich Vierer nach Wert, wechselte ein Regler, der zufällig
;;; auf den Wert eines anderen Felds oder einer festen Zahl trifft, die Struktur. Deshalb drei Namensräume:
;;;   Feldwert  "f:<Knoten>|<Feld>[|Teil]"  push-field; dasselbe Feld mehrfach gelesen teilt Vierer und Anweisung
;;;   fest      "x:<Wert>"                  push-const; Zahlen der Übersetzung teilen sich untereinander nach Wert
;;;   gefaltet  "fold:<Anweisung>"          das Ergebnis des Faltens, nie geteilt (topologiegebunden)

(fn constant-index [state key four]
  "Nummer des Vierers zum Schlüssel (0-basiert); ein neuer Schlüssel legt einen Vierer an."
  (or (. state.constant-at key)
      (do (table.insert state.constants four)
          (tset state.constant-at key (- (length state.constants) 1))
          (- (length state.constants) 1))))

(var push-const nil)
(var push-field nil)
(var push nil)
(set push
     (fn [state op owner args literal]
       "Eine Anweisung; args sind Nummern früherer Anweisungen. Liefert ihre Nummer. Eine gleiche Anweisung über
       dieselben Quellen gibt es nur einmal, und eine Kanalwahl über einer Kanalwahl wird eine; der Wert bleibt
       derselbe. Besteht die Anweisung ganz aus Konstanten, rechnet sie der Übersetzer (state.fold) und legt das
       Ergebnis als Konstante ab."
       (let [args (or args [])
             inner (and (= op :swizzle) (. state.code (. args 1)))]
         (if (and inner (= inner.op :swizzle))
             (push state :swizzle owner [(. inner.args 1)]
                   (icollect [_ channel (ipairs literal)]
                     (let [at (. CHANNEL-INDEX channel)] (if at (. inner.literal at) channel))))
             (let [key (.. (tostring op) "|" (table.concat args ",") "|" (literal-text literal))
                   known (and state.code-at (. state.code-at key))]
               (or known
                   ;; Gefaltet: eine eigene Konstante an dieser Stelle (nicht über value-at an eine frühere gleiche
                   ;; gebunden), damit sie genau so lange lebt wie die Anweisung, die sie ersetzt.
                   (let [folded (and state.fold (fold-value state op args literal))
                         entry (if folded
                                   {:op :const : owner :args []
                                    :literal (constant-index state (.. "fold:" (+ 1 (length state.code))) folded)}
                                   {: op : owner : args : literal})
                         ;; Vierer, die das Falten verwaisen lassen kann (Quellen und Ergebnis); nur diese darf
                         ;; finish-program aus dem Vorrat nehmen.
                         _ (when folded
                             (tset state.folded entry.literal true)
                             (each [_ source (ipairs args)] (tset state.folded (. state.code source :literal) true)))
                         at (do (table.insert state.code entry)
                                (length state.code))]
                     (when state.code-at (tset state.code-at key at))
                     at)))))))

(set push-const
     (fn [state owner a b c d]
       "Eine feste Zahl der Übersetzung (Namensraum fest, geteilt nach Wert); nie ein Feld des Nutzers (push-field)."
       (let [key (.. "x:" a "," (or b a) "," (or c a) "," (or d a))]
         (or (. state.value-at key)
             (let [at (push state :const owner [] (constant-index state key [a (or b a) (or c a) (or d a)]))]
               (tset state.value-at key at)
               at)))))

(set push-field
     (fn [state owner field a b c d]
       "Ein Wert aus einem Feld des Nutzers (Namensraum Feldwert): field ist \"<Knoten>|<Feld>[|Teil]\"; derselbe Schlüssel
  ergibt denselben Vierer und dieselbe Anweisung, gleich welchen Wert er trägt, und teilt nie mit einem anderen Feld oder
  einer festen Zahl gleichen Werts."
       (let [key (.. "f:" field)]
         (or (. state.value-at key)
             (let [at (push state :const owner [] (constant-index state key [a (or b a) (or c a) (or d a)]))]
               (tset state.value-at key at)
               at)))))

(fn sample-name [node]
  "Der Parametername eines sample-Knotens (Feld name) oder nil."
  (let [name (field-value node "name")]
    (when (and (= (type name) :string) (not= name "")) name)))

(fn sample-path [state node]
  "Die Datei eines sample-Knotens: Trägt er einen Namen und nennt die Zeile `param` (auch geerbt) dazu einen Pfad, gilt
  dieser (Bild als Parameter, wie Unreals TextureSampleParameter2D in einer Material Instance); sonst das Feld path."
  (let [name (sample-name node)
        given (and name state.document (mt.value-at state.document "param" name))]
    (if (= (type given) :string) given (field-value node "path"))))

(fn sample-slot [state node path numeric]
  "Mehrere Abtastungen derselben Datei im selben Farbraum teilen den Kartenplatz."
  (let [key (if numeric (.. path "|numeric") path)
        known (. state.sample-slots key)
        slot (or known (+ 1 (length state.maps)))]
    (when (not known)
      (tset state.sample-slots key slot)
      (table.insert state.maps (if numeric {: slot : path :space :numeric} {: slot : path})))
    (when (or (> slot 8) (= path ""))
      (add-error state.out nil node.id node.number
                 (if (= path "") (.. node.kind " braucht eine Datei") EIGHT-IMAGES)))
    slot))

(fn program-input [state node port-id field-name owner]
  "Der Wert eines Eingangs im Programm: Kabel (live gerechnet oder ein Bildknoten, gelesen wie eine Datei) oder das Feld
  als Konstante."
  (let [wire (.. node.id "." port-id)
        line (. state.graph.wires wire)
        source (and line (. state.out.classes line.from))]
    (or (when (or (= source :live) (= source :image)) (program-value state line.from line.from-port))
        (if field-name
            (push-field state owner (.. node.id "|" field-name) (or (field-value node field-name) 0))
            (push-const state owner 0)))))

(fn curve-code [state id a low high]
  "Die quintische Kurve des Rezeptkerns als Anweisungen."
  (let [start (push-field state id (.. id "|low") low)
        span (push-field state id (.. id "|span") (math.max 1e-5 (- high low)))
        t (push state :saturate id [(push state :div id [(push state :sub id [a start]) span])])
        six (push-const state id 6)
        fifteen (push-const state id 15)
        ten (push-const state id 10)
        inner (push state :add id [(push state :mul id [t (push state :sub id [(push state :mul id [t six]) fifteen])]) ten])]
    (push state :mul id [(push state :mul id [t (push state :mul id [t t])]) inner])))

;; Mapping wie in Blender (Art Punkt): Größe, dann Drehung (Grad, Euler X, Y, Z), dann Ort. Die Drehung steht fest; ihre
;; Matrix rechnet der Übersetzer, das Programm drei Skalarprodukte.
(fn rotation-rows [degrees]
  (let [[ax ay az] (icollect [_ d (ipairs degrees)] (math.rad d))
        (cx sx) (values (math.cos ax) (math.sin ax))
        (cy sy) (values (math.cos ay) (math.sin ay))
        (cz sz) (values (math.cos az) (math.sin az))]
    ;; R = Rz · Ry · Rx (Blender, XYZ-Euler)
    [[(* cz cy) (- (* cz sy sx) (* sz cx)) (+ (* cz sy cx) (* sz sx))]
     [(* sz cy) (+ (* sz sy sx) (* cz cx)) (- (* sz sy cx) (* cz sx))]
     [(- sy) (* cy sx) (* cy cx)]]))

(fn mapping-code [state node vector]
  (let [id node.id
        location (field-value node "location")
        rotation (field-value node "rotation")
        scale (field-value node "scale")
        scaled (if (and (= (. scale 1) 1) (= (. scale 2) 1) (= (. scale 3) 1)) vector
                   (push state :mul id [vector (push-field state id (.. id "|scale") (. scale 1) (. scale 2) (. scale 3)
                                                           1)]))
        turned (if (and (= (. rotation 1) 0) (= (. rotation 2) 0) (= (. rotation 3) 0)) scaled
                   (let [rows (rotation-rows rotation)
                         dot (fn [index] (let [row (. rows index)]
                                           (push state :dot3 id [scaled (push-field state id (.. id "|rotation|" index)
                                                                                    (. row 1) (. row 2) (. row 3) 0)])))
                         x (dot 1) y (dot 2) z (dot 3)]
                     (push state :combine id [x y z scaled] [:x :x :x :w])))]
    (if (and (= (. location 1) 0) (= (. location 2) 0) (= (. location 3) 0)) turned
        (push state :add id [turned (push-field state id (.. id "|location") (. location 1) (. location 2) (. location 3)
                                                0)]))))

(fn hsv-of [state id color]
  "Farbe zu (Farbton, Sättigung, Wert, ·) ohne Verzweigung (Verfahren nach Sam Hocevar); einmal je Knoten."
  (let [key (.. id ":hsv")]
    (or (. state.value-at key)
        (let [k (push-const state id 0 (/ -1 3) (/ 2 3) -1)
              broadcast (fn [value channel] (push state :swizzle id [value] [channel channel channel channel]))
              g-b (push state :sub id [(broadcast color :y) (broadcast color :z)])
              p (push state :select id [g-b
                                        (push state :combine id [color color k k] [:y :z :x :y])
                                        (push state :combine id [color color k k] [:z :y :w :z])])
              ;; r − p.x in allen Kanälen: der Kanal x der Differenz, einmal verteilt (spart eine Anweisung).
              r-p (broadcast (push state :sub id [color p]) :x)
              q (push state :select id [r-p
                                        (push state :combine id [color p p p] [:x :y :z :x])
                                        (push state :combine id [p p p color] [:x :y :w :x])])
              qw (broadcast q :w)
              qy (broadcast q :y)
              d (push state :sub id [(broadcast q :x) (push state :min id [qw qy])])
              ;; (q.w − q.y, d, q.x, q.w) / (6d + e, q.x + e, 1, 1) + (q.z, 0, 0, 0), dann Betrag: (h, s, v, ·).
              top (push state :combine id [(push state :sub id [qw qy]) d q q] [:x :x :x :w])
              bottom (push state :add id [(push state :mul id [(push state :combine id [d q q q] [:x :x :x :x])
                                                               (push-const state id 6 1 0 0)])
                                          (push-const state id 1e-10 1e-10 1 1)])
              at (push state :abs id [(push state :add id [(push state :div id [top bottom])
                                                           (push state :swizzle id [q] [:z 0 0 0])])])]
          (tset state.value-at key at)
          at))))

(fn rgb-of-hsv [state id h s v]
  "(Farbton, Sättigung, Wert) zu Farbe: v · mix(1, saturate(|frac(h + (1, 2/3, 1/3)) · 6 − 3| − 1), s)."
  (let [one (push-const state id 1)
        hue (push state :swizzle id [h] [:x :x :x :x])
        wave (push state :abs id [(push state :sub id [(push state :mul id [(push state :frac id [(push state :add id [hue (push-const state id 1 (/ 2 3) (/ 1 3) 0)])])
                                                                           (push-const state id 6)])
                                                       (push-const state id 3)])])
        tint (push state :sub id [(push state :saturate id [(push state :sub id [wave one])]) one])
        mixed (push state :add id [(push state :mul id [tint (push state :swizzle id [s] [:x :x :x :x])]) one])]
    (push state :mul id [mixed (push state :swizzle id [v] [:x :x :x :x])])))

(var program-raw nil)

(fn note-image [state id]
  "Ein Bildknoten, den das Programm liest oder der abgesenkt ist, einmal in out.images (nur der Editor liest es)."
  (when (not (. state.noted id))
    (tset state.noted id true)
    (let [image (. state.image-of id)]
      (table.insert state.out.images {:node id :name image.name :channel image.channel}))))

(fn image-coordinate [state node input]
  "Wo ein Bildknoten gelesen wird: Arten mit vector und scale an vector (ohne Kabel die UV) mal scale; ohne Kabel und
  mit scale = 1 kein mul (benannte Ausnahme der Struktur); Rampe, Rechnen und bump an der UV."
  (let [id node.id
        wired? (fn [port] (. state.graph.wires (.. id "." port)))]
    (if (not (catalog.input-of node.kind "vector")) (push state :uv id [] 0)
        (let [coordinate (if (wired? "vector") (input "vector") (push state :uv id [] 0))
              scale (field-value node "scale")]
          (if (wired? "scale") (push state :mul id [coordinate (push state :swizzle id [(input "scale" "scale")] [:x :x :x :x])])
              (not= scale 1) (push state :mul id [coordinate (push-field state id (.. id "|scale") scale)])
              coordinate)))))

(fn image-code [state node]
  "Ein Bildknoten im Programm: sample seines Bildnamens wie eine Datei (Zahl und Normale an Platz 2 als Zahlen,
  Farbe an Platz 1 als sRGB; arrange-samples ordnet Schichten), dann Zahl als Grau (x), Normale entpackt (· 2 − 1)."
  (let [id node.id
        image (. state.image-of id)
        numeric (not= image.channel "color")
        key (if numeric (.. image.name "|numeric") image.name)
        slot (or (. state.sample-slots key) (+ 1 (length state.maps)))
        input (fn [port field] (program-input state node port field id))]
    (when (not (. state.sample-slots key))
      (tset state.sample-slots key slot)
      (table.insert state.maps (if numeric {: slot :path image.name :space :numeric} {: slot :path image.name})))
    (when (> slot 8) (add-error state.out nil id node.number EIGHT-IMAGES))
    (note-image state id)
    (let [at (push state :sample id [(image-coordinate state node input)] slot)]
      (case image.channel
        "normal" (push state :sub id [(push state :mul id [at (push-const state id 2 2 2 1)]) (push-const state id 1 1 1 0)])
        "value" (push state :swizzle id [at] [:x :x :x :x])
        _ at))))

(set program-value
     (fn [state id port]
       "Die Anweisung, deren Ergebnis der Knoten an seinem Ausgang port liefert (nil: der erste); jede Quelle einmal. Ein
  Bildknoten liest sein Bild (image-code), alles andere rechnet live."
       (if (= (. state.out.classes id) :image)
           (or (. state.value-at id)
               (let [at (image-code state (. state.graph.by-id id))]
                 (tset state.value-at id at)
                 at))
           (program-raw state id port))))

(set program-raw
     (fn [state id port]
       "Der Wert des Knotens im Programm ohne die Begrenzung von program-value."
       (let [node (. state.graph.by-id id)
             output (catalog.output-of node.kind port)
             port (and output (not= output.id "out") output.id)
             key (if port (.. id "." port) id)
             known (. state.value-at key)]
         (or known
             (math-nodes.program-node state id port push push-const field-value program-input add-error)
             (let [input (fn [port field] (program-input state node port field id))
                   live-code (. procedural.LIVE node.kind)
                   problem (and live-code (procedural.live-problem node state.domain field-value stops-of f32))
                   result
                   (if problem
                       ;; Was die Engine an dieser Live-Fassung abwiese, ist ein Fehler am Knoten.
                       (do (add-error state.out nil id node.number problem) (push-const state id 0))
                       live-code (live-code state node input push field-value stops-of
                                            (fn [name] (if name (seed-of node) (bake-seed state.document))) port)
                   (case node.kind
                     "texcoord" (case port
                                  "uv2" (push state :uv id [] 1)
                                  "normal" (push state :world-normal id)
                                  "view" (push state :view id)
                                  "object" (push state :object id)
                                  "world" (push state :world id)
                                  _ (push state :uv id [] 0))
                     ;; Ohne Kabel nimmt Mapping die UV des Teils, wie Blender die erzeugte Koordinate.
                     "mapping" (mapping-code state node (if (. state.graph.wires (.. id ".vector"))
                                                            (input "vector")
                                                            (push state :uv id [] 0)))
                     (where (or "separate-rgb" "separate-xyz"))
                     (let [channel (case port (where (or "g" "y")) :y (where (or "b" "z")) :z _ :x)]
                       (push state :swizzle id [(input (if (= node.kind "separate-rgb") "color" "vector"))]
                             [channel channel channel 1]))
                     (where (or "combine-rgb" "combine-xyz"))
                     (let [rgb (= node.kind "combine-rgb")
                           names (if rgb ["r" "g" "b"] ["x" "y" "z"])]
                       (push state :combine id [(input (. names 1) (. names 1)) (input (. names 2) (. names 2))
                                                (input (. names 3) (. names 3)) (push-const state id (if rgb 1 0))]))
                     "separate-hsv" (let [hsv (hsv-of state id (input "color"))
                                          channel (case port "s" :y "v" :z _ :x)]
                                      (push state :swizzle id [hsv] [channel channel channel 1]))
                     "combine-hsv" (rgb-of-hsv state id (input "h" "h") (input "s" "s") (input "v" "v"))
                     "time" (let [clock (field-value node "clock")
                                  speed (field-value node "speed")
                                  at (push state :time id [] clock)]
                              (tset state.clocks clock true)
                              (if (= speed 1) at (push state :mul id [at (push-field state id (.. id "|speed") speed)])))
                     "uv" (push state :uv id [] (field-value node "set"))
                     "view" (push state :view id)
                     "normal" (push state :world-normal id)
                     "base-color" (push state :base-color id)
                     (where (or "param" "param-color")) (push state :param id [] (or (. state.param-index id) 0))
                     "color" (let [c (field-value node "color")]
                                (push-field state id (.. id "|color") (. c 1) (. c 2) (. c 3) 1))
                     "constant" (push-field state id (.. id "|value") (field-value node "value"))
                     "split" (let [c (field-value node "channel")]
                               (push state :swizzle id [(input "in")] [c c c 1]))
                     "combine" (push state :combine id [(input "x" "x") (input "y" "y") (input "z" "z") (input "w" "w")])
                     ;; Knoten „Karten“: die Teilkarten der Engine über map k.
                     "maps" (maps-node.program-value state port push push-const)
                     "sample" (let [path (sample-path state node)
                                    space (field-value node "space")
                                    ;; Eine Normale liest die Datei als Zahlen und entpackt sie danach.
                                    slot (sample-slot state node path (or (= space "numeric") (= space "normal")))
                                    line (. state.graph.wires (.. id ".uv"))]
                                (let [at (push state :sample id [(if line (input "uv") (push state :uv id [] 0))] slot)]
                                  ;; space=normal: 0..1 nach −1..1 (·2 − 1), Alpha bleibt (Unreal Sampler Type Normal).
                                  (if (= space "normal")
                                      (push state :sub id [(push state :mul id [at (push-const state id 2 2 2 1)])
                                                           (push-const state id 1 1 1 0)])
                                      at)))
                     "triplanar" (let [path (field-value node "path")
                                       space (field-value node "space")
                                       ;; space=normal liest die Datei wie sample space=normal als Zahlen.
                                       slot (sample-slot state node path (or (= space "numeric") (= space "normal")))]
                                   ;; uv-frame gehört zur Stufe 2, die decals.frag nicht rechnet
                                   ;; (decal_set_material weist solche Programme ab): schon hier ein Fehler am Knoten.
                                   (if (and (= space "normal") (= state.domain "decal"))
                                       (do (add-error state.out nil id node.number
                                                      (.. "triplanar space=normal rechnet im Decal nicht (uv-frame, Stufe 2 "
                                                          "der Materialprogramme; Decals können ramp, noise, pattern und "
                                                          "uv-frame nicht)"))
                                           (push-const state id 0))
                                       (let [path-b (second-normal-path node)
                                             slot-b (when path-b (sample-slot state node path-b true))]
                                         (procedural.triplanar-code state node input push push-const slot space slot-b))))
                     "mix" (let [a (input "a" "a") b (input "b" "b") m (input "mask" "value")
                                 rest (push state :sub id [(push-const state id 1) m])]
                             (push state :add id [(push state :mul id [a rest]) (push state :mul id [b m])]))
                     "curve" (curve-code state id (input "a" "a") (field-value node "low") (field-value node "high"))
                     "select" (push state :select id [(input "test" "test") (input "a" "a") (input "b" "b")])
                     _ (if (= (length node.spec.inputs) 2)
                           (push state node.spec.op id [(input "a" "a") (input "b" "b")])
                           (push state node.spec.op id [(input "a" "a")]))))]
               (tset state.value-at key result)
               result)))))

(fn allocate [state outputs]
  "Register über Lebensdauern (lineare Abtastung): Was nach einer Anweisung niemand mehr liest, gibt sein
  Register frei; ihr Ziel darf das Register einer ihrer Quellen übernehmen. Mehr als acht Werte zugleich ist
  ein Fehler am Knoten (place-registers meldet ihn). Anweisungen, die kein Ausgang braucht, entfallen. Scheitert es,
  nil und die Nummer der Anweisung."
  (let [count (length state.code)
        needed {}
        last-use {}
        registers {}
        at-register {}]
    (each [_ output (ipairs outputs)]
      (tset needed output.at true)
      (tset last-use output.at (+ count 1)))
    (for [index count 1 -1]
      (when (. needed index)
        (each [_ source (ipairs (. state.code index :args))]
          (tset needed source true)
          (tset last-use source (math.max (or (. last-use source) 0) index)))))
    (var failed false)
    (var peak 0)
    (for [index 1 count &until failed]
      (when (. needed index)
        (each [reg holder (pairs at-register)]
          (when (<= (or (. last-use holder) 0) index) (tset at-register reg nil)))
        (var occupied 0)
        (each [_reg _holder (pairs at-register)] (set occupied (+ occupied 1)))
        (set peak (math.max peak (+ occupied 1)))
        (var free nil)
        (if state.measure
            (do (var reg 0)
                (while (not free)
                  (when (not (. at-register reg)) (set free reg))
                  (set reg (+ reg 1))))
            (for [reg 0 (- MAX-REGISTERS 1) &until free]
              (when (not (. at-register reg)) (set free reg))))
        (if free
            (do (tset at-register free index)
                (tset registers index free))
            (set failed index))))
    (if failed (values nil failed) (values registers needed peak))))

;; Anweisungen ohne Quelle, die nur einen Wert lesen: Eine Kopie rechnet dasselbe, an jeder Stelle.
(local REMATERIAL {:const true :uv true :time true :view true :world-normal true :object true :world true
                   :base-color true :param true :map true})

(fn rematerialize [code wanted]
  "Reichen die Register nicht, lädt jede Verwendung eines mehrfach gelesenen Werts ohne Quelle (Konstante, Uhr, UV …)
  ihre eigene Kopie unmittelbar davor, statt ihn von der ersten bis zur letzten Verwendung zu halten (zwei
  verschachtelte flipbook teilen sonst Uhr und Konstanten über den ganzen inneren Knoten). Kostet je Verwendung eine
  Anweisung, deshalb nur, wenn die Vergabe sonst scheitert; ein Programm, das passt, bleibt bytegleich. Liefert den
  neuen Code und die Ausgänge darauf, nil ohne solche Werte."
  (let [uses {}
        again? (fn [at] (let [origin (. code at)]
                          (and (. REMATERIAL origin.op) (= 0 (length origin.args)) (> (or (. uses at) 0) 1))))]
    (each [_ instruction (ipairs code)]
      (each [_ source (ipairs instruction.args)] (tset uses source (+ 1 (or (. uses source) 0)))))
    (each [_ output (ipairs wanted)] (tset uses output.at (+ 1 (or (. uses output.at) 0))))
    (when (accumulate [any false index _ (ipairs code) &until any] (again? index))
      (let [result []
            moved {}]
        (each [index instruction (ipairs code)]
          (let [copies {}
                args (icollect [_ source (ipairs instruction.args)]
                       (if (again? source)
                           (or (. copies source)
                               (let [origin (. code source)]
                                 (table.insert result {:op origin.op :owner origin.owner :args []
                                                       :literal origin.literal})
                                 (tset copies source (length result))
                                 (length result)))
                           (. moved source)))]
            (table.insert result {:op instruction.op :owner instruction.owner : args :literal instruction.literal})
            (tset moved index (length result))))
        (values result (icollect [_ output (ipairs wanted)]
                         (collect [key value (pairs output)] key (if (= key :at) (. moved value) value))))))))

(fn place-registers [state wanted]
  "Register vergeben, wenn nötig nach rematerialize ein zweites Mal. Liefert Register, gebrauchte Anweisungen, die
  größte Zahl zugleich lebender Werte und die Ausgänge; scheitert es, nil, die Anweisung, an der es scheiterte, und die
  Spitze ohne Grenze (für die Meldung)."
  (let [(registers needed peak) (allocate state wanted)]
    (if registers (values registers needed peak wanted)
        (let [failed needed
              ;; Spitze ohne Grenze für die Meldung (wie die Zählprobe, vor dem Neuladen).
              measure state.measure
              _ (set state.measure true)
              (_counted _used unbounded) (allocate state wanted)
              _ (set state.measure measure)
              (code moved) (rematerialize state.code wanted)]
          (if (not code) (values nil failed unbounded)
              (do (set state.code code)
                  (let [(again-registers again-needed again-peak) (allocate state moved)]
                    (if again-registers (values again-registers again-needed again-peak moved)
                        (values nil again-needed unbounded)))))))))

(fn program-code [state instruction registers target]
  (let [out [instruction.op]]
    (case instruction.op
      :const (table.insert out instruction.literal)
      :uv (table.insert out instruction.literal)
      :time (table.insert out instruction.literal)
      :map (table.insert out instruction.literal)
      :param (table.insert out instruction.literal)
      :sample (do (table.insert out instruction.literal)
                  (table.insert out (. registers (. instruction.args 1))))
      ;; [:ramp angabe a :to r] (Operation 59, Angabe mit Verweis auf die Vierer der Rampe).
      :ramp (do (table.insert out instruction.literal)
                (table.insert out (. registers (. instruction.args 1))))
      ;; [:noise angabe a :to r] (Operation 58, Angabe mit Verweis auf die drei Vierer des Rauschens).
      :noise (do (table.insert out instruction.literal)
                 (table.insert out (. registers (. instruction.args 1))))
      ;; [:pattern angabe a :to r] (Operation 60, Angabe mit Verweis auf die vier Vierer des Musters).
      :pattern (do (table.insert out instruction.literal)
                   (table.insert out (. registers (. instruction.args 1))))
      :swizzle (do (table.insert out (. registers (. instruction.args 1)))
                   (table.insert out instruction.literal))
      :combine (each [index source (ipairs instruction.args)]
                 (table.insert out [(. registers source) (or (and instruction.literal (. instruction.literal index)) :x)]))
      _ (each [_ source (ipairs instruction.args)]
          (table.insert out (. registers source))))
    (table.insert out :to)
    (table.insert out target)
    out))

(fn dependencies [code roots]
  "Markiert die für die Ausgänge nötigen Werte rückwärts in der topologischen Folge."
  (let [used (collect [_ at (ipairs roots)] at true)]
    (for [i (length code) 1 -1]
      (when (. used i)
        (each [_ source (ipairs (. code i :args))] (tset used source true))))
    used))

(fn schedule-values [code wanted]
  (let [used (dependencies code (icollect [_ output (ipairs wanted)] output.at))
        indices (icollect [i _ (ipairs code)] (when (. used i) i))]
    (when (<= (length indices) MAX-CODE)
      (let [planned []
            moved {}
            place (fn [at]
                    (when (not (. moved at))
                      (let [inputs (dependencies code [at])]
                        (each [_ i (ipairs indices)]
                          (when (and (. inputs i) (not (. moved i)))
                            (let [ins (. code i)]
                              (table.insert planned {:op ins.op :owner ins.owner :literal ins.literal :origin i
                                                     :args (icollect [_ source (ipairs ins.args)] (. moved source))})
                              (tset moved i (length planned))))))))]
        ;; Zwei gleich gebaute Normalensummen teilen die Projektionswerte. Je Ebene zuerst A und B
        ;; abtasten, beide entpacken und in ihren Rahmen bringen, dann gewichten und je Karte (X+Y)+Z bilden.
        (var previous nil)
        (each [_ i (ipairs indices)]
          (when (= (. code i :op) :normalize)
            (let [current (dependencies code [i])]
              (when (accumulate [frame false _ k (ipairs indices) &until frame]
                      (and (. current k) (= (. code k :op) :uv-frame)))
                (if (not previous) (set previous current)
                    (let [left (icollect [_ k (ipairs indices)] (when (and (. previous k) (not (. current k))) k))
                          right (icollect [_ k (ipairs indices)] (when (and (. current k) (not (. previous k))) k))
                          same (and (> (length left) 0) (= (length left) (length right))
                                    (accumulate [matches true j k (ipairs left) &until (not matches)]
                                      (= (. code k :op) (. code (. right j) :op))))]
                      (if same (do (each [j k (ipairs left)] (place k) (place (. right j)))
                                   (set previous nil))
                          (set previous current))))))))
        ;; Nur der Zeitpunkt der Rechnung wechselt. Die Ausgangsliste behält ihre Reihenfolge.
        (each [_ output (ipairs wanted)]
          (when (or (= output.kind :normal) (= output.kind :normal-world)) (place output.at)))
        (each [_ output (ipairs wanted)] (place output.at))
        (values planned (icollect [_ output (ipairs wanted)]
                          {:kind output.kind :owner output.owner :at (. moved output.at)}))))))

(fn next-spill [code wanted]
  "Am ersten Engpass den billigsten zulässigen Wert mit spätester nächster Nutzung wählen.
  Der kleinste ursprüngliche Index entscheidet einen Gleichstand."
  (let [last-use {}
        finish (+ (length code) 1)]
    (each [i ins (ipairs code)]
      (each [_ source (ipairs ins.args)] (tset last-use source i)))
    (each [_ output (ipairs wanted)] (tset last-use output.at finish))
    (var victim nil)
    (var reload nil)
    (each [i _ (ipairs code) &until reload]
      (let [live (fcollect [v 1 (- i 1)] (when (> (or (. last-use v) 0) i) v))]
        (when (>= (length live) MAX-REGISTERS)
          (let [next-use {}]
            (for [j (length code) (+ i 1) -1]
              (each [_ source (ipairs (. code j :args))] (tset next-use source j)))
            (set reload 0)
            (each [_ v (ipairs live)]
              (let [ins (. code v)
                    at (or (. next-use v) finish)
                    cheap (or (and (. REMATERIAL ins.op) (= (length ins.args) 0))
                              (and (= ins.op :swizzle) (>= (. last-use (. ins.args 1)) at)))]
                (when (and cheap (or (> at reload) (and (= at reload) (< ins.origin (. code victim :origin)))))
                  (set victim v)
                  (set reload at))))
            (when (not victim) (set victim false))))))
    (values victim reload)))

(fn replan [original wanted]
  (let [(code outputs) (schedule-values original wanted)]
    (when code
      (var (victim at) (next-spill code outputs))
      (while (and victim (< (length code) MAX-CODE))
        ;; Kopie unmittelbar vor der nächsten Nutzung, auch vor der Ausgabe am Programmende.
        ;; Frühere Leser behalten das Original. args gehört jeder Anweisung für sich.
        (let [ins (. code victim)]
          (table.insert code at {:op ins.op :literal ins.literal :owner ins.owner :origin ins.origin
                                 :args (icollect [_ source (ipairs ins.args)] source)})
          (each [i entry (ipairs code)]
            (each [j source (ipairs entry.args)]
              (if (>= source at) (tset entry.args j (+ source 1))
                  (and (> i at) (= source victim)) (tset entry.args j at))))
          (each [_ output (ipairs outputs)]
            (if (>= output.at at) (set output.at (+ output.at 1))
                (= output.at victim) (set output.at at))))
        (set (victim at) (next-spill code outputs)))
      (when (= victim nil) (values code outputs)))))

(fn try-program [state wanted]
  "wanted: [{:kind :albedo|:emission :at Anweisung}]. Im Messmodus entstehen Code und out.measure auch über den Grenzen.
  Grenzen gelten dem ganzen Material (:scope :material), nicht dem Knoten, an dem sie auffallen; ihn
  nennt :owner, nur für die Kabelvorprüfung des Editors (error-key)."
  (let [(registers needed peak placed) (place-registers state wanted)
        limit (fn [owner reason retry] (values nil {:scope :material : owner : reason} retry))]
    (if (not registers)
      ;; peak ist dann die Spitze ohne Grenze (place-registers), nicht fest eins über der Grenze.
      (limit (. state.code needed :owner) (.. (or peak (+ MAX-REGISTERS 1)) " Werte zugleich, höchstens " MAX-REGISTERS) true)
      ;; Gefaltete Zwischenwerte und die Quellen einer gefalteten Anweisung, die keine gebrauchte Anweisung mehr lädt,
      ;; fallen aus dem Vorrat (sie zählten sonst tot gegen die Grenze von 64 Vierern). Andere ungeladene Vierer bleiben,
      ;; damit ein Programm ohne Falten seine Platznummern (und Signatur, Pipeline) behält. Die Folge bleibt.
      (let [code []
            used {}
            renumber {}
            constants []
            samples []]
        (each [index instruction (ipairs state.code)]
          (when (and (. needed index) (= instruction.op :const))
            (tset used instruction.literal true)))
        (each [index quad (ipairs state.constants)]
          (when (or (. used (- index 1)) (not (. state.folded (- index 1))))
            (table.insert constants quad)
            (tset renumber (- index 1) (- (length constants) 1))))
        (set state.constants constants)
        (each [index instruction (ipairs state.code)]
          (when (. needed index)
            (when (or (= instruction.op :sample) (= instruction.op :cube) (= instruction.op :cube-bias))
              (table.insert samples instruction.owner))
            (let [line (program-code state instruction registers (. registers index))]
              (when (= instruction.op :const) (tset line 2 (. renumber instruction.literal)))
              ;; Die Vierer einer Rampe fallen nie weg (nicht gefaltet), rücken aber mit; die Felder bleiben.
              (when (or (= instruction.op :ramp) (= instruction.op :noise) (= instruction.op :pattern))
                (let [(first fields) (procedural.ramp-fields instruction.literal)]
                  (tset line 2 (+ (. renumber first) fields))))
              (table.insert code line))))
        (if (and (not state.measure) (> (length samples) MAX-SAMPLES))
            (limit (. samples (+ MAX-SAMPLES 1)) (.. (length samples) " Bildabtastungen, höchstens " MAX-SAMPLES))
            (and (not state.measure) (> (length code) MAX-CODE))
            (limit (. wanted 1 :owner) (.. (length code) " Anweisungen, höchstens " MAX-CODE) true)
            (and (not state.measure) (> (length state.constants) MAX-CONSTANTS))
            (limit (. wanted 1 :owner) (.. (length state.constants) " Konstanten, höchstens " MAX-CONSTANTS))
            (do (when state.measure
                  (set state.out.measure {:instructions (length code)
                                          :registers peak
                                          :constants (length state.constants)}))
                {:stage :fragment :code code :constants state.constants
                 :outputs (icollect [_ output (ipairs placed)] [output.kind (. registers output.at)])}))))))

(fn finish-program [state wanted]
  ;; Beide Listen vor place-registers sichern. Die erste Vergabe ersetzt die Codeliste beim
  ;; Neuladen und den Vierervorrat beim Verdichten. Ihre ursprünglichen Einträge bleiben unberührt.
  (let [original state.code
        constants state.constants
        (program problem retry) (try-program state wanted)]
    (if program program
        (let [(code outputs) (when retry (replan original wanted))
              (second diagnostic overflow) (when code
                                             (set state.code code)
                                             (set state.constants constants)
                                             (try-program state outputs))]
          (if second second
              (do (table.insert state.out.errors (if (and diagnostic (not overflow)) diagnostic problem))
                  nil))))))

;;; Parameter

(fn param-quad [kind value]
  "Der Vierer eines Werts: Zahl (v, v, v, 1), Farbe (r, g, b, 1); eine Zahl an einer Farbe gilt als Grau. nil, wenn der
  Wert nicht passt."
  (if (= (type value) :number) [value value value 1]
      (and (= kind :color) (= (type value) :table) (= (length value) 3)
           (= (type (. value 1)) :number) (= (type (. value 2)) :number) (= (type (. value 3)) :number))
      [(. value 1) (. value 2) (. value 3) 1]
      nil))

(fn param-list [document graph out quiet]
  "Die Parameter des Graphen nach Namen: [{:name :kind :index :default :value :nodes}], alphabetisch; index ist der
  Vierer der Regel (0..3). Mehrere Knoten mit demselben Namen teilen ihn (der erste gibt die Vorgabe). Stabil gegen
  Umordnen, nicht gegen neue oder umbenannte Namen (dann verschieben sich die Vierer; scenes.settle-params setzt
  deshalb neu). Mehr als MAX-PARAMS Namen und ein Name, der schon Zahl und Farbe zugleich ist, sind Fehler am Knoten;
  die Zeile `param` der Datei (auch geerbt) setzt den Wert. Liefert die Liste und je Knoten seinen Vierer. quiet
  (`:quiet-params`): Namen der Parameter, deren Knoten ein Schalter entfernt hat; ein Wert der Zeile `param` für sie
  ist keine Meldung. Zahl, Farbe und Bild (sample name=) teilen einen Namensraum: derselbe Name in zwei Arten ist ein
  Fehler am zweiten Knoten in Zeilenfolge (sonst gewänne das Bild still)."
  (let [by-name {}
        names []
        index-of {}
        image-at {}]
    (each [_ node (ipairs graph.nodes)]
      (when (and (= node.kind "sample") (not node.bad))
        (let [name (sample-name node)] (when (and name (not (. image-at name))) (tset image-at name node)))))
    (each [_ node (ipairs graph.nodes)]
      (when (and node.spec node.spec.param (not node.bad))
        (let [name (field-value node "name")
              kind node.spec.param
              known (. by-name name)
              image (. image-at name)]
          (if (and image (< image.number node.number))
              (add-error out nil node.id node.number (.. "Parameter " name " steht schon als Bild im Material"))
              (and known (not= known.kind kind))
              (add-error out nil node.id node.number
                         (.. "Parameter " name " steht schon als " (if (= known.kind :color) "Farbe" "Zahl") " im Material"))
              known (table.insert known.nodes node.id)
              (let [_ (when image
                        (add-error out nil image.id image.number
                                   (.. "Parameter " name " steht schon als "
                                       (if (= kind :color) "Farbe" "Zahl") " im Material")))
                    default (param-quad kind (field-value node (if (= kind :color) "color" "value")))]
                (tset by-name name {: name : kind : default :nodes [node.id]})
                (table.insert names name))))))
    (table.sort names)
    (let [list []]
      (each [position name (ipairs names)]
        (let [entry (. by-name name)]
          (if (> position MAX-PARAMS)
              (each [_ id (ipairs entry.nodes)]
                (let [node (. graph.by-id id)]
                  (add-error out nil id node.number (.. "Höchstens " MAX-PARAMS " Parameter je Material"))))
              (let [given (mt.value-at document "param" name)
                    quad (and (not= given nil) (param-quad entry.kind given))]
                (when (and (not= given nil) (not quad))
                  (add-error out nil nil (?. (mt.line-of document "param") :number)
                             (if (= (type given) :boolean)
                                 (.. "param " name ": true oder false gilt nur für einen Schalter")
                                 (.. "param " name ": erwartet " (if (= entry.kind :color) "eine Zahl oder drei Zahlen" "eine Zahl")))))
                (set entry.index (- position 1))
                (set entry.value (or quad entry.default))
                (each [_ id (ipairs entry.nodes)] (tset index-of id entry.index))
                (table.insert list entry)))))
      ;; Ein Name der Zeile param, den kein Knoten trägt (Tippfehler), wirkt nicht und ist ein Fehler mit Zeile. Der
      ;; Name eines sample-Knotens nimmt einen Bildpfad statt einer Zahl.
      (let [line (mt.line-of document "param")
            samples {}]
        (each [_ node (ipairs graph.nodes)]
          (when (and (= node.kind "sample") (not node.bad))
            (let [name (sample-name node)] (when name (tset samples name true)))))
        (each [_ part (ipairs (or (and line (not line.bad) line.parts) []))]
          (when part.key
            (if (and quiet (. quiet part.key)) nil
                ;; Gewann der Parameter den Namen gegen ein späteres Bild, prüft die Liste oben den Wert.
                (. by-name part.key) nil
                (. samples part.key)
                (when (not= (type (mt.typed part.value)) :string)
                  (add-error out nil nil line.number (.. "param " part.key ": erwartet einen Bildpfad")))
                (add-error out nil nil line.number
                           (if (= (type (mt.typed part.value)) :boolean)
                               (.. "param " part.key ": true oder false gilt nur für einen Schalter")
                               (.. "param " part.key ": kein Knoten param mit diesem Namen")))))))
      (values list index-of))))

;;; Oberfläche

(fn surface-wire [state port]
  "Quelle eines Eingangs der Oberfläche nach den Regeln des Eingangs; ein falsches Kabel fällt weg."
  (let [wire (.. "surface." port)
        line (. state.graph.wires wire)]
    (when line
      (let [class (classify-node state line.from)
            node (. state.graph.by-id line.from)
            label (. SURFACE-LABELS port)]
        (if (= class :bad) (drop-wire state wire (.. "Der Knoten " line.from " gilt nicht"))
            ;; Eckpunkt-Ausgang: nur wind dorthin, wind nirgends sonst hin.
            (and (= port "offset") (not= class :vertex))
            (drop-wire state wire "Versatz nimmt bisher nur den Knoten wind")
            (and (= class :vertex) (not= port "offset"))
            (drop-wire state wire (.. node.kind " geht nur in den Eingang Versatz der Oberfläche"))
            (and node.spec.normal (not= port "normal")) (drop-wire state wire "Eine Normale geht nur in den Eingang Normale")
            ;; Als Bild nimmt die Normale nur bump; live jeden Vektor im Tangentenraum, wie Unreal.
            (and (= port "normal") (not node.spec.normal) (not= class :live))
            (drop-wire state wire "Normale nimmt als Bild nur den Knoten bump (Höhe zu Normalen), live einen Vektor")
            ;; Eine Rampe liefert eine Farbe 0..1, keine Normale; live bliebe sie dort sonst ohne Fehler.
            (and (= port "normal") node.spec.color)
            (drop-wire state wire "Eine Farbrampe liefert keine Normale")
            (and (not= port "base") (not= port "emission") (not= port "normal") node.spec.color)
            (drop-wire state wire (.. label " nimmt eine Zahl, keine Farbe"))
            (do ;; normal-world nur am direkten Kabel einer Weltnormale; Decals kennen den Ausgang nicht.
                (when (and (= port "normal") (not= state.domain "decal"))
                  (set state.normal-world (or (= node.kind "normal") (triplanar-normal? node)
                                              (and (= node.kind "texcoord") (= line.from-port "normal")))))
                (values line.from line.from-port)))))))

(fn alpha-input [document opts]
  "Der Eingang, der Alpha trägt: im Decal (surface domain=decal, auch geerbt) die Deckkraft, sonst der Eingang der
  wirksamen Mischart (`surface blend`, ohne Feld die geerbte opts.blend: Elternmaterial, glb-Glied); ohne Mischart
  deckend, keiner. Kabel ändern ihn nie; ein Kabel am anderen Eingang wirkt nicht und ist kein Fehler (der Editor zeigt
  es gedämpft)."
  (let [own (surface-at document "blend")
        blend (if (catalog.blend-of own) own opts.blend)
        own-domain (surface-at document "domain")
        domain (if (= own-domain nil) opts.domain own-domain)]
    (if (= domain "decal") "opacity"
        (catalog.blend-of blend) (catalog.alpha-input blend)
        nil)))

(fn dither? [document opts]
  "Ob die wirksame Mischart (`surface blend`, sonst die geerbte opts.blend) dither ist."
  (let [own (surface-at document "blend")]
    (= "dither" (if (catalog.blend-of own) own opts.blend))))

(fn prefilter [state document opts]
  "Gemeinsame Vorstufe von compile, node-recipe und node-program vor der Einteilung: Die Parameterknoten ohne Vierer
  fallen samt Kabeln. Bildknoten liefern aus ihrem Muster nur out. Eine dreiplanare Normale geht nur an
  surface.normal."
  (let [{: graph : out} state]
    (let [(params index-of) (param-list document graph out opts.quiet-params)]
      (set state.param-index index-of)
      (set state.params params)
      (drop-unplaced-params state index-of))
    ;; Ein unbrauchbares Kartenpaar hat einen Fehler am Knoten, auch ohne ausgehendes Kabel.
    (each [_ node (ipairs graph.nodes)]
      (when (second-normal-path node)
        (let [cause (if (not (triplanar-normal? node)) "Eine zweite Normalenkarte braucht den Raum Normale"
                        (= (field-value node "path") "") "Zur zweiten Normalenkarte fehlt die erste Datei")]
          (when cause
            (add-error out nil node.id node.number cause)
            (tset out.classes node.id :bad)))))
    (let [problems (collect [key line (pairs graph.wires)]
                     (let [node (. graph.by-id line.from)
                           target (. graph.by-id (key:match "^(.-)%.factor$"))
                           problem (or (image-output-problem state.domain node line.from-port)
                                       (and (triplanar-normal? node) (not= key "surface.normal")
                                            "Eine dreiplanare Normale geht nur direkt an „Normalenstärke“")
                                       (and target (= target.kind "triplanar") (not (second-normal-path target))
                                            "Anteil zweite Karte braucht eine zweite Normalenkarte"))]
                       (when problem (values key problem))))
          keys (icollect [key (pairs problems)] key)]
      (table.sort keys)
      (each [_ key (ipairs keys)]
        (drop-wire state key (. problems key))))))

(fn prepare-standard [state]
  "Die Kabel des Standardwegs fallen aus der Übersetzung (kein Programm, state.standard-lines merkt sie für die
  Sperre beim Absenken und für maps.alpha neben live Grundfarbe); der Knoten maps entsteht, sobald ein Kabel aus ihm
  kommt. Abgesenkt wird erst nach der Einteilung (lower-maps)."
  (let [{: graph : out} state]
    (set state.standard-lines [])
    (each [key line (pairs graph.wires)]
      (when (maps-node.standard-wire? line)
        (tset out.standard key true)
        (table.insert state.standard-lines line)
        (tset graph.wires key nil)))
    (maps-node.add-node graph)))

(fn lower-maps [state opts alpha]
  "Absenken nach den Klassen: sample und Bildknoten ohne Rechnen zur Teilkarte (opts.lower: false keins, eine Tabelle
  nur diese Kanäle), nie in einen Kanal, den ein Kabel aus maps liest (Sperre)."
  (let [{: graph : out : document} state]
    (if (= opts.lower false) (set out.lowered {})
        (let [(lowered images)
              (maps-node.lower graph document field-value (fn [node] (sample-path state node))
                               {:allowed (when (= (type opts.lower) :table) opts.lower)
                                :alpha-read (not= nil alpha)
                                :decal (= "decal" state.domain)
                                :locked (maps-node.locked graph state.standard-lines)
                                :image-of (fn [node] (when (= (. out.classes node.id) :image) (. state.image-of node.id)))})]
          (set out.lowered lowered)
          (each [_ node (ipairs graph.nodes)]
            (when (. images node.id) (note-image state node.id)))))))

(fn arrange-samples [state]
  "Bis zwei Dateien behält jede ihren Platz (1, 2) als Schichtbild mit einer Schicht im eigenen Farbraum. Mehr:
  Platz 1 trägt die Farbbilder als sRGB-Schichten, Platz 2 die Zahlenbilder als lineare, je in der Folge ihres ersten
  Lesens; die Anweisungen sample nennen dann Platz + 4 · Schicht (Unreal: Texture2DArray, je Farbraum eins)."
  (when (> (length state.maps) 2)
    (let [literal {}
          counts {1 0 2 0}]
      (each [_ m (ipairs state.maps)]
        (let [slot (if (= m.space :numeric) 2 1)
              layer (. counts slot)]
          (tset counts slot (+ layer 1))
          (tset literal m.slot (+ slot (* 4 layer)))
          (set m.slot slot)
          (set m.layer layer)))
      (each [_ entry (ipairs state.code)]
        (when (and (= entry.op :sample) (. literal entry.literal))
          (set entry.literal (. literal entry.literal)))))))

(fn program-maps [maps]
  "Die Programmkarten einer Übersetzung je Platz: [{:slot 1|2 :image pfad-oder-liste :space}], die Liste in der Folge
  der Schichten. Eine Datei je Platz bleibt ein Pfad."
  (let [by-slot {}]
    (each [_ m (ipairs (or maps []))]
      (let [entry (or (. by-slot m.slot) (let [e {:slot m.slot :paths [] :space m.space}] (tset by-slot m.slot e) e))]
        (tset entry.paths (+ 1 (or m.layer 0)) m.path)))
    (icollect [_ slot (ipairs [1 2])]
      (let [entry (. by-slot slot)]
        (when entry
          {:slot slot :space entry.space
           :image (if (= (length entry.paths) 1) (. entry.paths 1) entry.paths)})))))

(fn new-state [document opts prepared-graph]
  "Der Zustand einer Übersetzung (compile, Kleinbilder)."
  (let [graph (or prepared-graph (read-graph document))
        out {:errors [] :classes {} :maps [] :clocks [] :standard {} :lowered {} :images []}]
    {: graph : out :recipe-nodes [] :recipe-at {} :code [] :code-at {} :constants [] :constant-at {} :value-at {}
     :clocks {} :maps out.maps :sample-slots {} :fold (not= opts.fold false) :measure opts.measure
     :folded {} : document : f32 : push-field :bake-memo {} :image-of {} :noted {} :size opts.size
     :domain (effective-domain document opts.domain)}))

(fn prepare-state [document opts]
  (let [state (new-state document opts)
        {: graph : out} state]
    (when opts.extra
      (tset graph.wires opts.extra.to {:from opts.extra.from :from-port opts.extra.from-port :key opts.extra.to}))
    (prepare-standard state)
    ;; Tiefenausblenden liest die Tiefenkopie der Szene. Die hat ein Teil nur, wenn er durchsichtig oder addierend
    ;; gezeichnet wird (nie in Decals); sonst fallen die Kabel aus dem Knoten weg, mit Grund. Es zählt die wirksame
    ;; Mischart: das Feld der Datei (im Spiel samt Elternkette), sonst die geerbte (opts.blend, Elternmaterial oder glb,
    ;; soweit der Aufrufer sie kennt). Ist keine bekannt (Spiel vor dem Laden: die glb liest erst die Engine), bleibt
    ;; das Kabel, und die Engine entscheidet beim Laden (ein deckender Teil mit :scene-depth wird abgewiesen).
    ;; Ist sie bekannt, nennt out.blend-rule sie als Mischart der Engine: Die Regel vor dem Laden (set-model-blend-rule)
    ;; lässt eine deckende glb mit surface blend=translucent laden.
    (let [own (surface-at document "blend")
          blend (if (catalog.blend-of own) own opts.blend)
          domain state.domain
          mode (catalog.blend-of blend)
          allowed (and (not= domain "decal")
                       (or (= blend nil) (and mode (or (= mode.engine :alpha) (= mode.engine :add)))))]
      (set state.depth-blend (and allowed mode mode.engine))
      (when (not allowed)
        (let [wires (icollect [key (pairs graph.wires)] key)]
          (table.sort wires)
          (each [_ node (ipairs graph.nodes)]
            (when (= node.kind "depth-fade")
              (each [_ key (ipairs wires)]
                (let [line (. graph.wires key)]
                  ;; Auch das gedachte Kabel aus `:extra` (connect-check vor dem Ablegen) fällt hier weg.
                  (when (and line (= line.from node.id))
                    (drop-wire state key (if (= domain "decal")
                                              "Tiefenausblenden geht nicht in Decals"
                                              "Tiefenausblenden braucht eine durchsichtige oder addierende Mischart"))
                    ;; :context: Das Kabel fällt wegen des Umfelds (wirksame Mischart aus glb oder Elternmaterial, oder
                    ;; Decal), nicht wegen der Datei; ein frisches Laden zeigt dieselbe Übersetzung (materials.fnl,
                    ;; untranslated?).
                    (tset (. state.out.errors (length state.out.errors)) :context true)))))))))
    ;; Parameter ohne Vierer fallen vor der Einteilung (prefilter, gemeinsam mit den Kleinbildern).
    (prefilter state document opts)
    (classify-all state)
    state))

(fn emit-node-program [state id port]
  "Das Programm für das Kleinbild eines live-Knotens (Fragment, Ausgang albedo), oder nil. port wählt bei
  mehreren Ausgängen (Vorgabe der erste). Bildknoten, die er liest, sind Programmkarten (out.maps)."
  (let [{: graph : out} state]
    (when (= (. out.classes id) :live)
      (let [before (length out.errors)
            value (program-value state id port)
            at (push state :swizzle id [value] [:x :y :z 1])
            ;; Eine Live-Fassung, die die Engine abwiese (live-problem), steht im Programm als const 0: dann kein
            ;; Kleinbild statt eines schwarzen.
            refused (fcollect [i (+ before 1) (length out.errors)]
                      (let [error (. out.errors i)
                            node (and error.node (. graph.by-id error.node))]
                        (and node (. procedural.LIVE node.kind)
                             (procedural.live-problem node state.domain field-value stops-of f32))))]
        (when (= 0 (length refused))
          ;; Mehr als zwei Karten als Schichtbilder wie im Material (sonst sample 3, das die Engine abweist, und
          ;; kein Kleinbild).
          (arrange-samples state)
          (finish-program state [{:kind :albedo :owner id : at}]))))))

(fn preview-channel [node port]
  (if (or (= node.kind "normal") (= node.kind "normal-blend") (= port "normal")
          (and (= node.kind "sample") (= (field-value node "space") "normal"))) :normal
      (or (= node.spec.group :noise) (= node.spec.group :pattern) (= node.spec.param :number)
          (= node.kind "constant") (= node.kind "split") (= node.kind "time")
          (= node.kind "depth-fade") (= node.kind "fresnel") (= node.kind "length") (= node.kind "distance")
          (= node.kind "camera-distance") (= node.kind "fade") (= port "alpha")
          (node.kind:match "^separate%-") (= node.kind "dot3") (= node.kind "dot4")
          (and node.spec.maps port (not= port :color) (not= port :emission))) :value
      :color))

(fn preview-source [prepared opts]
  ;; Die Hauptübersetzung senkt anschließend Kabel ab und bildet Klassen auf Aufrufe zurück.
  ;; Ein flacher Schnappschuss behält genau die für die Einzelprogramme gültigen Verbindungen.
  (let [base prepared.graph
        ;; Auch ein Standardweg oder ein unverbundener Gruppenausgang darf seine Teilkarte zeigen.
        by-id (setmetatable {:maps (maps-node.virtual-node)} {:__index base.by-id})
        graph {:nodes base.nodes :by-id by-id :wires (collect [k v (pairs base.wires)] k v)}
        classes (setmetatable {:maps :live} {:__index prepared.out.classes})
        document prepared.document
        params prepared.params
        indices prepared.param-index
        images prepared.image-of]
    (fn [id port size]
      (let [node (. graph.by-id id)
            output (and node (catalog.output-of node.kind port))
            class (and output (. classes id))]
        (if (and (= class :image) (= output.id :out))
            (let [image (. images id)
                  (recipe channel) (if image (values image.recipe image.channel)
                                       (image-recipe {: graph : document} id size))
                  name (and recipe (transfer.recipe-name recipe size channel))]
              (when name {:recipe name : channel :output output.id}))
            (= class :live)
            (let [state (new-state document opts graph)]
              (set state.out.classes classes)
              (set state.param-index indices)
              (set state.image-of images)
              (let [program (emit-node-program state id port)]
                (when program
                  (let [values-read {}]
                    (each [_ op (ipairs program.code)]
                      (when (= (. op 1) :param)
                        (let [index (+ 1 (. op 2))]
                          (tset values-read index (. params index :value)))))
                    {: program :params values-read :maps (program-maps state.maps) :output output.id
                     :channel (preview-channel node output.id)})))))))))

;; Was die Maske im Schatten nicht lesen kann: Blickrichtung, Bildschirm und Szenentiefe gehören der Kamera, nicht dem
;; Licht (Projektion, Ableitungen, Mips und Filter bleiben dagegen ansichtsbezogen erlaubt).
(local SHADOW-VIEW-OPS {:view "die Blickrichtung (view)" :screen-uv "die Bildschirmlage (screen-uv)"
                        :scene-distance "die Szenentiefe (depth-fade)" :scene-depth "die Szenentiefe (scene-depth)"
                        :clip "die Bildschirmlage (clip)" :projection "die Projektion der Kamera"})

(fn shadow-program [state source code constants wire alpha]
  "Die wirksame Maske eines Teils mit Mischart masked stanzt auch den Schatten aus, ebenso die Deckkraft unter
  dither (alpha nennt den Eingang, mask oder opacity). Aus den Anweisungen vor der Vergabe des Bildprogramms (code,
  constants) entsteht ein zweites Programm nur mit den erreichbaren Anweisungen des Eingangs: Ausgang surface mit
  z = Alpha und w = 4 (Alpha-Bit, wie im Bild). Parameter, Uhren und Programmkarten teilt es mit dem Bildprogramm.
  Liest der Eingang etwas, das es nur aus Sicht der Kamera gibt, steht ein Hinweis am Kabel (out.notes, mit seiner
  Zeile), und der Schatten fällt wie ohne Kabel (Alpha der Farbkarte, sonst voll). Kein Fehler: Das Bild übersetzt
  wie ohne Schattenprogramm."
  (let [{: out} state
        used (dependencies code [source.at])
        reached (accumulate [found nil index _ (pairs used) &until found]
                  (. SHADOW-VIEW-OPS (. code index :op)))]
    (if reached
        (do
          (when (not out.notes) (set out.notes []))
          (table.insert out.notes {:wire (.. "surface." alpha) :node source.owner :line (and wire wire.number)
                                 :reason (.. (if (= alpha "mask") "Die Maske liest " "Die Deckkraft liest ") reached
                                             "; im Schatten gibt es keine Kamera, er fällt wie ohne Kabel (Alpha der Farbkarte, sonst voll)")}))
        (let [measure out.measure]
          (set state.code code)
          (set state.constants constants)
          (let [zero (push-const state source.owner 0)
                bit (push-const state source.owner 4)
                at (push state :combine source.owner [zero zero source.at bit] [:x :x :x :x])]
            (set out.shadow-program (finish-program state [{:kind :surface :owner source.owner : at}])))
          (set out.measure measure)))))

(fn compile-pass [document opts mode]
  (let [state (prepare-state document opts)
        {: graph : out} state]
    (when opts.previews (set out.preview-source (preview-source state opts)))
    (let [params state.params]
      (when (> (length params) 0)
        (set out.param-list params)
        (set out.params (icollect [_ entry (ipairs params)] entry.value))))
    ;; Eckpunkt-Ausgang: wind am Eingang offset gibt das Wiegen im Wind dieses Teils.
    (let [wind (surface-wire state "offset")
          node (and wind (. graph.by-id wind))]
      (when node (set out.sway (field-value node "amount"))))
    (let [alpha (alpha-input document opts)
          sources {}]
      ;; Kabel an der Oberfläche nach den Regeln je Eingang, vor dem Absenken (out.surface-wires schließt abgesenkte
      ;; Eingänge ein; der Standardweg zählt nicht, er ist kein Programm).
      (each [_ port (ipairs (if alpha ["base" "rough" "metal" "normal" alpha "emission"] ["base" "rough" "metal" "normal" "emission"]))]
        (let [(from from-port) (surface-wire state port)]
          (when from (tset sources port [from from-port]))))
      (set out.surface-wires (collect [port (pairs sources)] port true))
      (when out.sway (tset out.surface-wires "offset" true))
      (set out.alpha {:input alpha :kind (if (not alpha) :none (. sources alpha) :live :default)})
      (when (= mode :plan)
        (set out.image-sources
             (collect [port pair (pairs sources)]
               (let [id (. pair 1)
                     output (catalog.output-of (. graph.by-id id :kind) (. pair 2))]
                 (values port [id (if output output.id (or (. pair 2) :out))]))))
        (set out.image-problem (image-plan.source-problem graph sources alpha field-value)))
      (when (not= mode :plan) (lower-maps state opts alpha))
      ;; Was abgesenkt ist, hat kein Kabel mehr und kein Programm.
      (let [source (fn [port] (let [entry (. sources port)]
                                (when (and entry (. graph.wires (.. "surface." port))) (values (. entry 1) (. entry 2)))))
            (base base-port) (source "base")
            (rough rough-port) (source "rough")
            (metal metal-port) (source "metal")
            (normal normal-port) (source "normal")
            (opacity opacity-port) (when alpha (source alpha))
            (emission emission-port) (source "emission")
            program? (fn [id] (and id (let [class (. out.classes id)] (or (= class :live) (= class :image)))))
            wanted []]
        (var shadow-source nil)
        ;; Live Grundfarbe ersetzt den Eingang (der Faktor der Datei oder glb gilt nicht, apply-surface setzt ihn auf
        ;; 1), wirkt aber wie die Teilkarte: mal Grundfarbe der Engine (Eckpunktfarbe und Alpha-Faktor;
        ;; out.tinted). Eine Regel für alle Quellen: liest die Mischart Alpha, (Wert mit w := 1) · base-color, also
        ;; Alpha = Faktor × Eckpunktalpha; sonst Wert · base-color mit w := 1. maps.alpha am Eingang der Mischart (Standard-
        ;; weg) neben live Grundfarbe: w = base-color.w · map0.w. Im Decal kein base-color (seine Grundfarbe ist die
        ;; Farbe des Decals), w := 1.
        (when (program? base)
          (let [value (program-value state base base-port)]
            (if (or (= mode :plan) (= state.domain "decal"))
                (table.insert wanted {:kind :albedo :owner base :at (push state :swizzle base [value] [:x :y :z 1])})
                (do (set out.tinted true)
                    (if alpha
                        (let [lit (push state :mul base [(push state :swizzle base [value] [:x :y :z 1])
                                                         (push state :base-color base)])
                              standard-alpha (accumulate [found false _ line (ipairs state.standard-lines)]
                                               (or found (and (= line.key (.. "surface." alpha))
                                                              (= line.from-port "alpha"))))]
                          (table.insert wanted
                                        {:kind :albedo :owner base
                                         :at (if standard-alpha
                                                 (push state :mul base [lit (push state :swizzle base
                                                                                  [(push state :map base [] 0)] [1 1 1 :w])])
                                                 lit)}))
                        (table.insert wanted
                                      {:kind :albedo :owner base
                                       :at (push state :swizzle base [(push state :mul base [value (push state :base-color base)])]
                                                 [:x :y :z 1])}))))))
        (when (program? emission)
          (table.insert wanted {:kind :emission :owner emission :at (program-value state emission emission-port)}))
        ;; Rauheit, Metall und Deckkraft: ein Ausgang surface, w nennt die gesetzten Anteile; z nur, wenn ein Kabel am
        ;; Eingang der Mischart wirkt (out.alpha :live).
        (let [sources {}]
          (var mask 0)
          (var owner nil)
          (each [_ [key id port] (ipairs [["rough" rough rough-port] ["metal" metal metal-port] ["opacity" opacity opacity-port]])]
            (when (program? id)
              (let [[channel bit] (. SURFACE-PARTS key)]
                (set mask (+ mask bit))
                (set owner (or owner id))
                (tset sources channel (push state :swizzle id [(program-value state id port)] [:x :x :x :x]))
                ;; Die wirksame Maske, aus der das Schattenprogramm entsteht (masked, nie im Decal); ebenso die
                ;; Deckkraft unter dither.
                (when (and (= key "opacity") (or (= alpha "mask") (and (= alpha "opacity") (dither? document opts)))
                           (not= state.domain "decal") (not= mode :plan))
                  (set shadow-source {:owner id :at (. sources channel)})))))
          (when (> mask 0)
            (let [zero (push-const state owner 0)
                  pick (fn [channel] (or (. sources channel) zero))]
              (table.insert wanted {:kind :surface : owner
                                    :at (push state :combine owner [(pick :x) (pick :y) (pick :z) (push-const state owner mask)]
                                              [:x :x :x :x])}))))
        (when (program? normal)
          (table.insert wanted {:kind (if state.normal-world :normal-world :normal) :owner normal
                                :at (program-value state normal normal-port)}))
        (when (> (length wanted) 0)
          (arrange-samples state)
          (let [code state.code
                constants state.constants]
            (set out.program (finish-program state wanted))
            (when (and out.program shadow-source)
              (shadow-program state shadow-source code constants (. graph.wires (.. "surface." alpha)) alpha)))
          (each [clock (pairs state.clocks)] (table.insert out.clocks clock))
          (table.sort out.clocks))))
    (when (= mode :plan) (set out.image-problem (or out.image-problem (image-plan.dependencies state))))
    (when (and out.scene-depth state.depth-blend) (set out.blend-rule state.depth-blend))
    (values out state)))

;;; Vorschau je Knoten

(fn node-recipe [document id size]
  "Das Rezept für das Kleinbild eines Bildknotens (Klasse :image, eigenes Bild oder Teil eines Bildes) und sein Kanal
  (value, color, normal für bump), oder nil (dieselbe Funktion wie im Material, image-recipe)."
  (let [state (prepare-state document {})]
    (when (= (. state.out.classes id) :image)
      (let [(recipe channel) (image-recipe state id size)]
        (when recipe (values recipe channel))))))

(fn node-program [document id port]
  "Das Fragmentprogramm für den Ausgang port eines Live-Knotens, ohne port für den ersten Ausgang."
  (emit-node-program (prepare-state document {}) id port))

(fn signature [value]
  "Ein Text, der eine Tabelle aus Zahlen, Texten und Listen eindeutig nennt (für den Vergleich zweier Stände)."
  (case (type value)
    :table (let [keys (icollect [key (pairs value)] key)]
             (table.sort keys (fn [a b] (< (tostring a) (tostring b))))
             (.. "{" (table.concat (icollect [_ key (ipairs keys)]
                                     (.. (tostring key) "=" (signature (. value key)))) ",") "}"))
    _ (tostring value)))

(fn new-id [document kind]
  "Ein freier Name für einen neuen Knoten dieser Art."
  (let [base (kind:gsub "[^%w]" "_")
        taken {}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key) (tset taken line.key true)))
    (var number 1)
    (while (. taken (.. base number)) (set number (+ number 1)))
    (.. base number)))

(fn has-graph? [document]
  "Ob die Datei einen Graphen nennt: eine Zeile node oder ein gültiges wire. Ein Graph aus Kabeln des festen Knotens
  maps braucht keine Zeile node (sonst übergingen Spiel und Kette eine solche Datei). Ein ungültiges Kabel (line.bad,
  etwa auf einen Knoten, den nur das Elternmaterial hat) wirkt nicht und macht keinen Graphen."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (or (= line.name "node") (and (= line.name "wire") (not line.bad)))))

;;; Exportplan („Als Bild speichern“)

(fn channel-plan [document opts]
  "Das Programm an den Texelmitten vor der Modellmodulation. Quellbilder behalten ihre Dateigröße."
  (let [options (collect [k v (pairs opts)] k v)
        size (file-size document)]
    (set options.size size)
    (set options.measure false)
    (set options.previews false)
    (let [out (compile-pass document options :plan)
          channels (icollect [_ channel (ipairs mt.IMAGE-CHANNELS)]
                     (let [port (image-plan.input-port channel out.alpha.input)]
                       (when (and port (. out.image-sources port)) channel)))
          reason (or (and (?. (mt.line-of document :bake) :bad) "Ungültige Zeile bake")
                     (and (mt.output-off? document) "Oberfläche ist abgetrennt")
                     (and (= "decal" (effective-domain document opts.domain)) "Decals haben keinen Bildsatz")
                     (and out.sway "surface.offset: Wind bewegt die Eckpunkte")
                     (?. out.errors 1 :reason) out.image-problem
                     (and (= 0 (length channels)) "Kein Bildkanal belegt"))
          plan {: size :seed (bake-seed document) : channels
                :sources out.image-sources :program out.program :maps out.maps
                :alpha (when (. out.image-sources (or out.alpha.input "")) out.alpha.input)}]
      (if reason (values nil reason)
          plan))))

(fn compile [document options]
  "Normale Übersetzung; :plan liefert dazu den Exportplan (out.plan, sonst der Grund in out.plan-problem)."
  (let [opts (or options {})
        out (compile-pass document opts)]
    (when opts.plan
      (let [(plan reason) (channel-plan document opts)]
        (set out.plan plan)
        (set out.plan-problem reason)))
    out))

(fn image-name? [name]
  "Ob ein Pfad in out.maps oder out.lowered ein Bildname aus einem Rezept ist (recipe:…), keine Datei."
  (catalog.image-name? name))

{: compile : read-graph : field-value : node-recipe : node-program : signature : new-id : has-graph? : param-quad
 : second-normal-path : name-seed :noise-seed procedural.noise-seed
 : program-maps : image-name?
 : image-root? : image-output-problem : effective-domain
 :standard-wire? maps-node.standard-wire? :MAPS maps-node.ID}
