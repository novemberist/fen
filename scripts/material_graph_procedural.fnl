;; Materialgraph: Live-Fassungen von Rampe, Rauschen und Mustern und die Gründe, warum die Engine eine abwiese. Diese
;; Knoten rechnen immer live, außer als Bildknoten (bake=true, in Decals). Ohne Engine; material_graph hängt die
;; Tabelle ein.
;;
;; LIVE nennt je Art die Live-Fassung (fn [state node input push field-value stops-of seed-of port] → Anweisung); input
;; liest einen Eingang wie im Programm (Kabel, Bildknoten als Programmkarte oder Live-Fassung, sonst das Feld). Die
;; Rampe rechnet Operation 59, Wert- und Perlin-Rauschen Operation 58, Worley ebenso (die Kante nur in 2D), die sieben
;; Muster Operation 60.

;; Übergänge der Rampe in der Angabe der Operation 59 (UV_RAMP_* in uv_programs.f90).
(local TINY32 (math.ldexp 1 -126))   ; kleinste normale Float32 (tiny in uv_programs.f90)
(local BLEND {"linear" 0 "constant" 1 "ease" 2})

(fn triplanar-code [state node input push push-const slot space slot-b]
  "Drei Projektionen einer Karte, gewichtet nach der Normalen. Alle Schritte sind gewöhnliche Programmoperationen.
  Mit space=normal ist jede Abtastung eine Normale im Tangentenraum ihrer Projektion: entpackt (· 2 − 1) und
  mit uv-frame (Operation 61) in die Welt gebracht, im Rahmen der tatsächlich gelesenen Koordinate (Ableitungen des
  Bildpunkts wie die Ableitungsbasis der Engine: Grün nach Bild-oben), um die Normale des Eingangs normal; dann
  gewichtet summiert und normiert. So folgt das Relief Drehung, Spiegelung und Maßstab von position und scale."
  (let [id node.id
        tangent-space (= space "normal")
        wired? (fn [port] (. state.graph.wires (.. id "." port)))
        op (fn [kind ...] (push state kind id [...]))
        swizzle (fn [value x y z w] (push state :swizzle id [value] [x y z w]))
        lane (fn [value channel] (swizzle value channel channel channel channel))
        given-normal (if (wired? "normal") (input "normal") (push state :world-normal id))
        n (op :abs given-normal)
        one (push-const state id 1)
        ;; Der größte Anteil wird 1. So bleiben auch sehr kleine oder große Normalen berechenbar.
        ;; Für eine Nullnormale erhalten alle drei Ebenen dasselbe Gewicht.
        pair (op :max n (swizzle n :y :z :x 0))
        peak (lane (op :max pair (swizzle n :z :x :y 0)) :x)
        has-normal (op :sub peak (push-const state id TINY32))
        direction (op :div (op :select has-normal (swizzle n :x :y :z 0) one)
                           (op :select has-normal peak one))
        blend (if (wired? "blend")
                  (op :min (op :max (lane (input "blend" "blend") :x) one) (push-const state id 32))
                  (input "blend" "blend"))
        weights (op :pow direction blend)
        normalized (op :div weights (op :dot3 weights one))
        position (if (wired? "position") (input "position") (push state :world id))
        scale (input "scale" "scale")
        p (op :mul position (if (wired? "scale") (lane scale :x) scale))
        projection (fn [map-slot u v channel]
                     (let [uv (swizzle p u v 0 0)
                           sampled (push state :sample id [uv] map-slot)
                           value (if tangent-space
                                     (op :uv-frame (op :sub (op :mul sampled (push-const state id 2 2 2 1))
                                                           (push-const state id 1 1 1 0))
                                         uv given-normal)
                                     sampled)]
                       (op :mul value (lane normalized channel))))
        card (fn [map-slot]
               (let [x (projection map-slot :z :y :x)
                     y (projection map-slot :x :z :y)
                     xy (op :add x y)
                     sum (op :add xy (projection map-slot :x :y :z))]
                 (if tangent-space (op :normalize sum) sum)))
        a (card slot)]
    ;; Erst A, dann B. Bei Registerdruck zieht die Vergabe je Achse beide Abtastungen,
    ;; beide Entpackungen und beide Rahmen vor die Gewichtung (so passt sie in 112 Schritte).
    (if slot-b
        (let [b (card slot-b)
              t (op :saturate (lane (input "factor" "factor") :x))]
          (op :add (op :mul a (op :sub one t)) (op :mul b t)))
        a)))

(fn ramp-constants [state stops hsv]
  "Die Vierer einer Rampe hinten im Vorrat, zusammenhängend und nie mit anderen Konstanten geteilt (nicht in
  state.constant-at; die Engine überschreibt Kehrwerte und HSV-Punkte beim Anlegen): ⌈n/4⌉ Lagen, ⌈(n−1)/4⌉ Plätze für
  die Kehrwerte, n Farben (r, g, b, 1), mit HSV n Plätze dahinter. Liefert den ersten Vierer (0-basiert)."
  (let [n (length stops)
        first (length state.constants)
        add (fn [quad] (table.insert state.constants quad))]
    (for [v 0 (- (math.ceil (/ n 4)) 1)]
      (add (fcollect [k 1 4] (let [stop (. stops (+ (* 4 v) k))] (if stop (. stop 1) 0)))))
    (for [_ 1 (math.ceil (/ (- n 1) 4))] (add [0 0 0 0]))
    (each [_ stop (ipairs stops)] (add [(. stop 2) (. stop 3) (. stop 4) 1]))
    (when hsv (for [_ 1 n] (add [0 0 0 0])))
    first))

(fn ramp-given [first count blend hsv]
  "Die Angabe der Operation 59: Vierer + n · 2^17 + Übergang · 2^21 + HSV · 2^23."
  (+ first (* count 131072) (* blend 2097152) (if hsv 8388608 0)))

(fn ramp-fields [given]
  "Verweis und die Felder darüber einer Angabe (für das Umnummerieren in finish-program)."
  (let [first (% given 131072)] (values first (- given first))))

(fn ramp-code [state node input push field-value stops-of]
  "Live-Rampe (Operation 59): t = saturate(Eingang in.x), an einer Farbe also Rot; ohne Kabel 0 wie gebacken."
  (let [stops (stops-of node)
        hsv (= (field-value node "space") "hsv")
        blend (or (. BLEND (field-value node "interpolation")) 0)
        ;; Erst der Eingang, dann die Vierer: Die Rampe steht hinter den Konstanten ihrer Quelle.
        t (input "in")
        first (ramp-constants state stops hsv)]
    (push state :ramp node.id [t] (ramp-given first (length stops) blend hsv))))

;; Rauschen live (Operation 58). Angabe = Vierer + Art · 2^17 + 3D · 2^20 + (Oktaven − 1) · 2^21 + Modus · 2^24 +
;; Verzerren · 2^26.
(local NOISE-KINDS {"value" 1 "perlin" 2 "worley" 3 "f2" 4 "difference" 5 "edge" 6})
(local MODES {"fbm" 0 "ridged" 1 "turbulence" 2})
;; Blende in der Ferne (Größe des Bildpunkts in Zellen der ersten Oktave): voll scharf bis BLEND-START, ab BLEND-END der
;; Mittelwert der Oktave (Nyquist: eine Zelle über zwei Bildpunkte).
(local BLEND-START 0.25)
(local BLEND-END 0.5)
;; Mittelwert einer Oktave je Art, Dimension und Modus (gemessen in material_noise_check über 65.536 Punkte bei Periode
;; 128; der Modultest prüft die Tabelle gegen den Kern, Abweichung höchstens 0,01).
(local MEANS {"value-2d-fbm" 0.5 "value-2d-ridged" 0.447 "value-2d-turbulence" 0.378
              "value-3d-fbm" 0.5 "value-3d-ridged" 0.501 "value-3d-turbulence" 0.33
              "perlin-2d-fbm" 0.5 "perlin-2d-ridged" 0.694 "perlin-2d-turbulence" 0.177
              "perlin-3d-fbm" 0.5 "perlin-3d-ridged" 0.725 "perlin-3d-turbulence" 0.157
              ;; Worley (F1, F2, Differenz in 2D und 3D, Kante nur 2D).
              "worley-2d-fbm" 0.429 "worley-2d-ridged" 0.5 "worley-2d-turbulence" 0.332
              "worley-3d-fbm" 0.521 "worley-3d-ridged" 0.557 "worley-3d-turbulence" 0.282
              "f2-2d-fbm" 0.696 "f2-2d-ridged" 0.39 "f2-2d-turbulence" 0.441
              "f2-3d-fbm" 0.717 "f2-3d-ridged" 0.364 "f2-3d-turbulence" 0.453
              "difference-2d-fbm" 0.27 "difference-2d-ridged" 0.297 "difference-2d-turbulence" 0.538
              "difference-3d-fbm" 0.196 "difference-3d-ridged" 0.211 "difference-3d-turbulence" 0.628
              "edge-2d-fbm" 0.167 "edge-2d-ridged" 0.165 "edge-2d-turbulence" 0.668})

(fn noise-seed [bake name]
  "Startwert des Knotens wie der Rezeptkern (cell_seed_of(Satz, Name, 0) modulo 2^32) als zwei Hälften zu 16 Bit."
  (let [seed (% (+ (* bake 7919) (* name 104729)) 4294967296)
        low (% seed 65536)]
    (values low (/ (- seed low) 65536))))

(fn noise-mean [kind three mode]
  (. MEANS (.. kind (if three "-3d-" "-2d-") mode)))

(fn noise-code [state node input push field-value stops-of seed-of]
  "Rauschen live (Operation 58): Koordinate aus vector (ohne Kabel die UV, mit dimensions=3d der Ort im Modell)
  mal scale (Feld oder Kabel, immer eine Anweisung: keine wertabhängige Struktur), dann drei eigene Vierer hinten im
  Vorrat (Perioden und Startwert; Startwert, warp, gain; Mittelwert und Blende), nie geteilt. Art, Dimension,
  Oktaven, Modus und warp ≠ 0 stehen in der Angabe (Struktur)."
  (let [three (= (field-value node "dimensions") "3d")
        mode (or (field-value node "mode") "fbm")
        period (field-value node "period")
        warp (or (field-value node "warp") 0)
        ;; Ein Wert unter der kleinsten Normalen gilt als 0 (die Engine flusht ihn), ohne Verzerren-Bit.
        warp-on (>= (math.abs warp) TINY32)
        ;; Ein Kabel an scale ist eine Zahl (x, wie die Rampe an einer Farbe Rot nimmt); das Feld liefert
        ;; (s, s, s, s) ohnehin.
        scale (if (. state.graph.wires (.. node.id ".scale"))
                  (push state :swizzle node.id [(input "scale" "scale")] [:x :x :x :x])
                  (input "scale" "scale"))
        coordinate (if (. state.graph.wires (.. node.id ".vector")) (input "vector")
                       three (push state :object node.id)
                       (push state :uv node.id [] 0))
        scaled (push state :mul node.id [coordinate scale])
        (low high) (noise-seed (seed-of) (seed-of node.id))
        first (length state.constants)
        given (+ first (* (. NOISE-KINDS node.kind) 131072) (if three 1048576 0)
                 (* (- (or (field-value node "octaves") 1) 1) 2097152) (* (. MODES mode) 16777216)
                 (if warp-on 67108864 0))]
    (table.insert state.constants [(. period 1) (. period 2) (. period 3) low])
    (table.insert state.constants [high warp (or (field-value node "gain") 0.5) 0])
    (table.insert state.constants [(noise-mean node.kind three mode) BLEND-START BLEND-END 0])
    (push state :noise node.id [scaled] given)))

(fn noise-scaled [state node input push]
  "Koordinate aus vector (ohne Kabel uv 0) mal scale (Feld oder x des Kabels), wie beim Rauschen in 2D."
  (let [scale (if (. state.graph.wires (.. node.id ".scale"))
                  (push state :swizzle node.id [(input "scale" "scale")] [:x :x :x :x])
                  (input "scale" "scale"))
        coordinate (if (. state.graph.wires (.. node.id ".vector")) (input "vector") (push state :uv node.id [] 0))]
    (push state :mul node.id [coordinate scale])))

;; Muster live (Operation 60). Angabe = Vierer + Art · 2^17.
(local PATTERN-KINDS {"brick" 1 "tile" 2 "hex" 3 "checker" 4 "stripes" 5 "dots" 6 "radial" 7})
;; Blende zum Kachelmittel je Art (Größe des Bildpunkts in Zellen): voll scharf bis s₀, ab s₁ das Mittel. Vorgabe wie
;; beim Rauschen.
(local PATTERN-BLEND {"brick" [0.25 0.5] "tile" [0.25 0.5] "hex" [0.25 0.5] "checker" [0.25 0.5]
                      "stripes" [0.25 0.5] "dots" [0.25 0.5] "radial" [0.25 0.5]})

(fn pattern-value [state node input push field-value seed-of]
  "Muster live (Operation 60): Koordinate aus vector (ohne Kabel die UV) mal scale wie beim Rauschen, dann vier
  eigene Vierer hinten im Vorrat, nie geteilt: (Pₓ, P_y, Startwert Bits 0–15, Bits 16–31), (gap, bevel, jitter,
  vary), (offset, Platz für k, s₀, s₁), (Platz für den Kehrwert der Blende und die drei Mittelwerte); die Plätze
  schreibt die Engine (derive_pattern). Felder, die eine Art nicht hat, sind 0."
  (let [radial (= node.kind "radial")
        period (if radial [1 1] (field-value node "period"))
        value (fn [name] (or (field-value node name) 0))
        scaled (noise-scaled state node input push)
        (low high) (if radial (values 0 0) (noise-seed (seed-of) (seed-of node.id)))
        [s0 s1] (. PATTERN-BLEND node.kind)
        first (length state.constants)
        given (+ first (* (. PATTERN-KINDS node.kind) 131072))]
    (table.insert state.constants [(. period 1) (. period 2) low high])
    (table.insert state.constants [(value "gap") (value "bevel") (value "jitter") (value "vary")])
    (table.insert state.constants [(value "offset") 0 s0 s1])
    (table.insert state.constants [0 0 0 0])
    (push state :pattern node.id [scaled] given)))

(fn pattern-code [state node input push field-value _stops-of seed-of port]
  "Eine Musteroperation je Knoten. Je gelesener Ausgang wählt seinen Kanal als Grauwert."
  (let [id node.id
        key (.. id ":pattern")
        at (or (. state.value-at key)
               (let [at (pattern-value state node input push field-value seed-of)]
                 (tset state.value-at key at)
                 at))
        channel (case port "mortar" :y "cell" :z _ :x)]
    (push state :swizzle id [at] [channel channel channel channel])))

(local LIVE {"ramp" ramp-code "value" noise-code "perlin" noise-code "worley" noise-code "f2" noise-code
             "difference" noise-code "edge" noise-code
             "brick" pattern-code "tile" pattern-code "hex" pattern-code "checker" pattern-code "stripes" pattern-code
             "dots" pattern-code "radial" pattern-code})

(local LARGEST-COLOR (math.ldexp 1 64))

(fn ramp-problem [stops hsv f32]
  "Was der Prüfer der Operation 59 (derive_ramp in uv_programs.f90) an den Punkten abwiese, sonst nil: Lagen in Float32
  (Subnormale als null) nicht streng steigend um mindestens die kleinste Normale, Farben über 2^64 im Betrag, mit HSV
  außerhalb 0..1."
  (let [normal (fn [value] (let [v (f32 value)] (if (< (math.abs v) TINY32) 0 v)))]
    (var problem nil)
    (for [index 2 (length stops) &until problem]
      (let [gap (f32 (- (normal (. stops index 1)) (normal (. stops (- index 1) 1))))]
        (when (not (>= gap TINY32))
          (set problem "Die Punkte der Rampe liegen in Float32 zusammen (Abstand unter der kleinsten Zahl); live nimmt die Engine sie nicht"))))
    (each [_ stop (ipairs stops) &until problem]
      (for [channel 2 4]
        (let [value (f32 (. stop channel))]
          (if (not (<= (math.abs value) LARGEST-COLOR))
              (set problem "Eine Farbe der Rampe ist live höchstens 2^64 groß")
              (and hsv (or (< value 0) (> value 1)))
              (set problem "Eine HSV-Rampe rechnet live nur mit Farben von 0 bis 1")))))
    problem))

(fn impossible [node field-value]
  "Was es weder gebacken noch live gibt, sonst nil: die Worley-Kante mit dimensions=3d (die Engine rechnet die Kante nur
  in 2D, der Satz ist eine 2D-Kachel; Fehler am Knoten, auch unverbunden oder vor bump)."
  (when (and (= node.kind "edge") (= (field-value node "dimensions") "3d"))
    "edge (Worley-Kante) rechnet live nur mit dimensions=2d; in 3D gibt es sie nicht"))

(fn live-problem [node domain field-value stops-of f32]
  "Warum die Engine die Live-Fassung abwiese, sonst nil: Decals rechnen weder Rampe noch Rauschen noch Muster live
  (decal_set_material); die Punkte prüft ramp-problem wie der Prüfer der Operation 59; die Worley-Kante
  rechnet live nur in 2D (derive_noise)."
  (if (= node.kind "ramp")
      (if (= domain "decal") "Eine Farbrampe rechnet in Decals nur gebacken (hier wäre sie live)"
          (ramp-problem (stops-of node) (= (field-value node "space") "hsv") f32))
      (and (or (. NOISE-KINDS node.kind) (. PATTERN-KINDS node.kind)) (= domain "decal"))
      (.. node.kind " rechnet in Decals nur gebacken (hier wäre es live)")
      (impossible node field-value)))

(fn live? [kind]
  "Ob die Art eine Live-Fassung als eigene Operation hat (Rampe, Rauschen, Muster; Rechenknoten haben ihre im Programm
  ohnehin). In Decals sind genau diese Arten Bildknoten (die Engine rechnet sie dort nicht live)."
  (not= nil (. LIVE kind)))

{: LIVE : live-problem : impossible : live? : ramp-code : ramp-fields : ramp-given : ramp-problem : noise-seed : MEANS
 : PATTERN-KINDS : PATTERN-BLEND : triplanar-code
 :BLEND [BLEND-START BLEND-END]}
