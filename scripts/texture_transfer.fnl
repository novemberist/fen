;; Gemeinsamer synchroner Rezepttransfer; kein eigener Zustand pro Erzeuger. write-recipe ist die eine Stelle, die ein
;; Rezept in die 741 Floats des Arbeitsbereichs übersetzt: fill-recipe schreibt sie in den Arbeitsbereich der Engine,
;; recipe-name macht daraus einen Bildnamen recipe:1;…. recipe-floats und recipe-name brauchen die Engine nicht (der Arbeitsbereich wird erst beim Füllen geholt).
(local ffi (require :ffi))
(var buffer nil)
(local kinds {:value 1 :perlin 2 :simplex 3 :worley 4 :f2 5 :difference 6 :edge 7
              :brick 8 :tile 9 :hex 10 :checker 11 :stripes 12 :dots 13 :wood 14 :marble 15
              :mix 16 :multiply 17 :curve 18 :constant 19 :radial 21 :wood-grain 22 :wood-end 23
              :add 24 :subtract 25 :minimum 26 :maximum 27})
(local modes {:fbm 0 :ridged 1 :turbulence 2})
;; Holzknoten: Kanal je Knoten, Schnitt im Längsholz, Holzblock je Rezept. Reihenfolge und Vorgaben wie
;; W_LATE..W_GROWTH und WOOD_DEFAULTS in src/assets/procedural_wood.f90; beide Stellen zusammen ändern.
(local channels {:tone 1 :density 2 :zone 3 :ray 4 :knot 5 :crack 6 :fiber 7 :height 8 :rot 9})
(local cuts {:flat 0 :quarter 1})
(local wood-fields [[:late 0.3] [:soft 0.5] [:pith 16] [:sweep 2] [:heart 0] [:rays 0.3] [:ray-size 0.3]
                    [:knots 0] [:knot-size 2] [:dead 0.3] [:holes 0.2] [:cracks 0] [:weather 0]
                    [:eccentric 0.1] [:bark 0.06] [:growth 1] [:decay 0] [:edge 0] [:checks 0]])

(local MAX-NODE-SEED 16777215)

(fn node-seed [seed]
  "Startwert eines Knotens im Arbeitsbereich: ohne Angabe 0 (dann zählt der Platz im Rezept), sonst seed + 1. Was nicht
  ganz in 0..2^24 − 1 liegt, wird −1, das die Engine abweist (Float32 trägt größere ganze Zahlen nicht genau)."
  (if (= seed nil) 0
      (and (= (type seed) :number) (>= seed 0) (<= seed MAX-NODE-SEED) (= seed (math.floor seed))) (+ seed 1)
      -1))

(fn write-recipe [recipe put]
  "Schreibt das Rezept als Floats über (put index wert) mit 0-basierten Indizes des Arbeitsbereichs; was es nicht
  schreibt, ist 0."
  (assert (and recipe.nodes (>= (# recipe.nodes) 1) (<= (# recipe.nodes) 32)) "1..32 Texturknoten nötig")
  (each [i node (ipairs recipe.nodes)]
    (let [base (* (- i 1) 20)
          kind (assert (. kinds node.kind) (.. "Unbekannter Texturknoten: " (tostring node.kind)))
          wood? (or (= kind 22) (= kind 23))
          mode (if wood?
                   (assert (. cuts (or node.cut :flat)) "Unbekannter Holzschnitt (flat, quarter)")
                   (assert (. modes (or node.mode :fbm)) "Unbekannte Rauschmischung"))
          period node.period]
      (put base kind)
      (for [axis 1 3] (put (+ base axis) (or (and period (. period axis)) 4)))
      (put (+ base 4) (or node.octaves 1))
      (put (+ base 5) mode)
      (put (+ base 6) (or node.a 0))
      (put (+ base 7) (or node.b 0))
      (put (+ base 8) (or node.mask 0))
      (put (+ base 9) (or node.gain 0.5))
      (put (+ base 10) (or node.warp 0))
      (put (+ base 11) (or node.gap 0.04))
      (put (+ base 12) (or node.bevel 0.08))
      (put (+ base 13) (or node.offset 0.5))
      (put (+ base 14) (or node.jitter 0))
      (put (+ base 15) (or node.vary 0.15))
      (put (+ base 16) (or node.low 0))
      (put (+ base 17) (or node.high 1))
      (put (+ base 18) (or node.value 0.5))
      (when wood?
        (put (+ base 19)
              (assert (. channels (or node.channel :tone)) "Unbekannter Holzkanal")))
      ;; Startwert je Knoten hinter dem Rezept: 709 + Platz − 1.
      (put (+ 708 i) (node-seed node.seed))))
  (let [wood (or recipe.wood {})]
    (each [i [name default] (ipairs wood-fields)]
      (put (+ 687 i) (or (. wood name) default))))
  (let [ramp (assert recipe.ramp "Farbrampe nötig")]
    (assert (and (>= (# ramp) 2) (<= (# ramp) 8)) "2..8 Rampenpunkte nötig")
    (each [i stop (ipairs ramp)]
      (assert (= (# stop) 4) "Rampenpunkt: Wert, Rot, Grün, Blau")
      (for [j 1 4] (put (+ 640 (* (- i 1) 4) (- j 1)) (. stop j)))))
  (put 672 (or (and recipe.roughness (. recipe.roughness 1)) 0.6))
  (put 673 (or (and recipe.roughness (. recipe.roughness 2)) 0.9))
  (put 674 (or (and recipe.metal (. recipe.metal 1)) 0))
  (put 675 (or (and recipe.metal (. recipe.metal 2)) 0))
  (for [j 1 3] (put (+ 675 j) (or (and recipe.emission (. recipe.emission j)) 0)))
  (put 679 (or recipe.normal-strength 4))
  (put 680 (or recipe.ao-strength 1))
  (put 681 (or recipe.ao-radius 3))
  (put 682 (or recipe.color-node (# recipe.nodes)))
  (put 683 (or recipe.height-node (# recipe.nodes)))
  (put 684 (or recipe.rough-node (# recipe.nodes)))
  (put 685 (or recipe.metal-node 0))
  (put 686 (or recipe.emission-node 0))
  (put 687 (or recipe.alpha-node 0))
  ;; Übergang und Farbraum der Rampe (Materialgraph); ohne Angabe linear in RGB.
  (put 707 (case recipe.ramp-interpolation :constant 1 :ease 2 _ 0))
  (put 708 (case recipe.ramp-space :hsv 1 _ 0)))

(fn fill-recipe [recipe]
  ;; Statisch großer C-Arbeitsbereich: auch bei Reglerwechseln keine Hilfstabellen/FFI-Felder anlegen.
  (when (not buffer) (set buffer ((. (require :engine_c) :engine_texture_recipe_buffer))))
  (for [i 0 740] (tset buffer i 0))
  (write-recipe recipe (fn [i value] (tset buffer i value))))

(fn recipe-floats [recipe]
  "Die 741 Floats, die fill-recipe in den Arbeitsbereich schriebe, als Tabelle mit Indizes 0..740 (Werte als Lua-Zahl,
  noch nicht auf Float32 gerundet)."
  (let [out {}]
    (for [i 0 740] (tset out i 0))
    (write-recipe recipe (fn [i value] (tset out i value)))
    out))

;; Zahlform der Bildnamen: jeder Wert erst auf Float32 gerundet, dann die kürzeste Dezimalform
;; %.{p}g (p = 1..9), die eine Float32-Lesung mit einfacher Rundung (Fortran read in real(c_float)) sicher auf
;; denselben Wert bringt. LuaJIT liest den Text erst als double v und rundet danach auf Float32 (doppelt); deshalb
;; gilt p < 9 nur, wenn auch v · (1 ∓ 2^-51) auf denselben Float32 fallen (der Text liegt in diesem Band, also nach
;; Monotonie auch seine einfach gerundete Lesung). Mit p = 9 ist jede Float32-Zahl eindeutig (FLT_DECIMAL_DIG).
(local single (ffi.new "float[1]"))
(fn f32 [x] (tset single 0 x) (. single 0))
(local BELOW (- 1 (^ 2 -51)))
(local ABOVE (+ 1 (^ 2 -51)))

(fn number-text? [text]
  "Nur die Grammatik der Leser: -?Ziffern(.Ziffern)?(e[+-]Ziffern)? (kein Komma eines fremden LC_NUMERIC)."
  (or (not= nil (text:match "^%-?%d+$")) (not= nil (text:match "^%-?%d+%.%d+$"))
      (not= nil (text:match "^%-?%d+e[%+%-]%d+$")) (not= nil (text:match "^%-?%d+%.%d+e[%+%-]%d+$"))))

(fn shortest [value]
  "Kürzeste sichere Dezimalform des auf Float32 gerundeten Werts; nil und Grund für nicht Endliches."
  (if (not= (type value) :number) (values nil (.. "keine Zahl (" (type value) ")"))
  (let [x (f32 value)]
    ;; Endlichkeit und -0 erst nach dem Runden: 1e40 wird hier erst unendlich, -1e-46 erst -0.
    (if (not= x x) (values nil "nicht endlich (NaN)")
        (= (math.abs x) math.huge) (values nil "nicht endlich (über Float32)")
        (= x 0) "0"
        (do
          (var found nil)
          (var reason nil)
          (for [p 1 9 &until found]
            (let [text (string.format (.. "%." p "g") x)]
              (if (not (number-text? text))
                  (set reason (.. "Zahlform " text " (Gebietsschema?)"))
                  (let [v (tonumber text)]
                    (when (and v (= (f32 v) x)
                               (or (= p 9) (and (= (f32 (* v BELOW)) x) (= (f32 (* v ABOVE)) x))))
                      (set found text))))))
          (if found found (values nil (or reason "keine Dezimalform"))))))))

(local CHANNELS {:value true :color true :normal true})

(fn whole-in? [n low high]
  (and (= (type n) :number) (= n (math.floor n)) (>= n low) (<= n high)))

(fn name-of-floats [recipe floats width height channel seed]
  "Der Bildname aus den Floats von recipe-floats; nil und Grund für einen Wert ohne sichere Form."
  (let [n (# recipe.nodes)
        s (# recipe.ramp)
        wood? (accumulate [any false _ node (ipairs recipe.nodes)]
                (or any (= node.kind "wood-grain") (= node.kind "wood-end")))
        indices []]
    (for [i 0 (- (* 20 n) 1)] (table.insert indices i))
    (for [i 640 (+ 639 (* 4 s))] (table.insert indices i))
    (for [i 672 687] (table.insert indices i))
    (when wood? (for [i 688 706] (table.insert indices i)))
    (table.insert indices 707)
    (table.insert indices 708)
    (for [i 709 (+ 708 n)] (table.insert indices i))
    (var failure nil)
    (let [parts (icollect [_ i (ipairs indices) &until failure]
                  (let [(text reason) (shortest (. floats i))]
                    (when (not text) (set failure (.. "Wert " i ": " reason)))
                    text))]
      (if failure (values nil failure)
          (.. "recipe:1;" width "x" height ";" channel ";" (string.format "%d" seed) ";" n ";" s ";"
              (table.concat parts ","))))))

(fn recipe-name [recipe size channel]
  "Bildname recipe:1;<B>x<H>;<Kanal>;<seed>;<n>;<s>;<Werte> eines Rezepts (Kanal value, color oder normal; size eine
  Zahl oder [Breite Höhe], 1..2048, ohne Angabe width/height des Rezepts, sonst 256). Werte: die belegten Bereiche des
  Arbeitsbereichs in fester Folge (20 je Knoten, 4 je Rampenpunkt, 16 Globalwerte, der Holzblock nur mit Holzknoten,
  Übergang und Farbraum der Rampe, Startwert je Knoten). Liefert den Namen oder nil und Grund, auch für ein Rezept,
  das write-recipe abweist (unbekannte Art, Rampe fehlt, zu viele Knoten), und für Werte, die keine Zahl
  sind."
  (let [width (if (= (type size) :table) (. size 1) (or size recipe.width 256))
        height (if (= (type size) :table) (. size 2) (or size recipe.height recipe.width 256))
        seed (or recipe.seed 1)]
    (if (not (. CHANNELS channel)) (values nil (.. "Kanal " (tostring channel) " (value, color, normal)"))
        (not (and (whole-in? width 1 2048) (whole-in? height 1 2048))) (values nil "Größe 1..2048 je Achse")
        (not (whole-in? seed -2147483648 2147483647)) (values nil "seed ist eine ganze Zahl in int32")
        (let [(written floats) (pcall recipe-floats recipe)]
          (if written
              (name-of-floats recipe floats width height channel seed)
              (values nil (tostring floats)))))))


{: fill-recipe : recipe-floats : recipe-name : shortest : wood-fields : MAX-NODE-SEED}
