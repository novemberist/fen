;; Teil von engine: UV-Programme je Materialkarte, Materialuhren und CPU-Orakel (src/engine/api_uv_programs.f90):
;; Vertrag und Orakel, Fragment- und Eckpunktweg, abhängige Abtastung (sample, basis), Materialprogramme (Ausgänge,
;; Stufe Licht, Materialregel, Programmkarten) und Farbprogramme im Bild. Programme legt ein Spiel einmal beim Laden
;; seiner Tabellen an, nicht je Schritt (das Übersetzen der Tabellen legt Listen an).
(local c (require :engine_c))
(local {: text : whole?} (require :engine_base))
(local fixed-result (require :engine_buffers))
;; Feste Adressen der Arbeitsbereiche, einmal beim Laden geholt.
(local code (c.engine_uv_program_code))
(local constants (c.engine_uv_program_constants))
(local inputs (c.engine_uv_program_inputs))
(local map-texels (c.engine_uv_program_map_texels))
(local params (c.engine_material_program_params))
;; Die abweichenden Uhrbindungen einer Entity für den Abzug: füllend, feste Adresse.
(local clock-routes (fixed-result :entity_material_clock_routes "void (*)(int)"
                                  c.engine_entity_material_clock_routes))
(local MAP_SIDE 256)
(local INPUT_FLOATS 174)
(local ops {:uv 1 :const 2 :color 3 :normal 4 :time 5 :vertex 6 :add 7 :sub 8 :mul 9 :div 10 :frac 11 :floor 12
            :abs 13 :sin 14 :cos 15 :swizzle 16 :combine 17 :sample 18 :view 19 :basis 20 :normalize 21
            :dot3 22 :dot4 23 :cross 24 :min 25 :max 26 :saturate 27 :to-linear 28 :cube 29 :map 30 :param 31
            :base-color 33 :shading-normal 34 :light 35 :attribute 36 :model 37 :select 38 :skin-direction 39
            :dyn 41 :from-basis 42 :cube-bias 43
            ; Szenentiefe und Bildschirmlage des Bildpunkts (nur Fragment, nur mit :scene-depth der Materialregel)
            :scene-depth 44 :clip 45 :projection 46
            ; Ort im Modell, Ort und Normale in der Welt (alle Stufen, nur Materialregel)
            :object 47 :world 48 :world-normal 49
            ; Potenz, Wurzel, e-Funktion, Logarithmus, atan2 (alle Stufen); rohe Eckpunktfarbe (alle Stufen),
            ; Bildschirm-UV und Abstand der Szene hinter dem Bildpunkt (nur Fragment; scene-distance mit :scene-depth)
            :pow 50 :sqrt 51 :exp 52 :log 53 :atan2 54 :vertex-color 55 :screen-uv 56 :scene-distance 57
            ; Farbrampe live (nur Fragment, nur Materialregel); [:ramp angabe a :to r], die Angabe packt
            ; Verweis, Punktzahl, Übergang und HSV
            :ramp 59
            ; Rauschen live (Wert, Perlin; nur Fragment, nur Materialregel); [:noise angabe a :to r], die Angabe
            ; packt Verweis, Art, 3D, Oktaven, Modus und Verzerren
            :noise 58
            ; Muster live (brick, tile, hex, checker, stripes, dots, radial; nur Fragment, nur Materialregel);
            ; [:pattern angabe a :to r], die Angabe packt Verweis und Art
            :pattern 60
            ; Richtung t aus dem Tangentenraum der Koordinate c um die Normale n in die Welt (nur Fragment,
            ; nur Materialregel, Stufe 2; Rahmen aus den Ableitungen des Bildpunkts); [:uv-frame t c n :to r]
            :uv-frame 61})
;; Wie viele Angaben zwischen Operation und :to stehen und was sie bedeuten.
(local parameter-ops {:uv true :const true :time true :vertex true :map true :param true :attribute true
                      :skin-direction true :dyn true})
(local plain-ops {:color true :normal true :view true :base-color true :shading-normal true :light true
                  :clip true :projection true :object true :world true :world-normal true
                  :vertex-color true :screen-uv true :scene-distance true})
(local binary-ops {:add true :sub true :mul true :div true :dot3 true :dot4 true :cross true :min true :max true
                   :pow true :atan2 true})
(local unary-ops {:frac true :floor true :abs true :sin true :cos true :basis true :from-basis true :normalize true
                  :saturate true :to-linear true :model true :scene-depth true :sqrt true :exp true :log true})
(local components {:x 0 :y 1 :z 2 :w 3})
(local swizzle-literals {0 4 1 5})
(local stages {:fragment 0 :vertex 1})
(local material-stages {:fragment 0 :vertex 1 :light 2})
(local output-kinds {:uv 1 :albedo 2 :emission 3 :final 4 :diffuse 5 :vertex 6 :surface 7 :normal 8 :normal-world 9})
(local output-names [:uv :albedo :emission :final :diffuse :vertex :surface :normal :normal-world])
(local maps {:color 0 :normal 1 :surface 2 :specular 3 :specular-color 4 :emission 5})
(local bases {:native 1 :engine 2})
(local color-spaces {:numeric 0 :color 1})
(local wraps {:repeat 1 :clamp 2 :mirror 3 :border 4})
(local filters {:linear false :nearest true})
(local mip-filters {:nearest 1 :linear 2})

(fn reject [message]
  (print (.. "UV-Programm: " message))
  nil)

(fn register? [v] (whole? v 0 7))

;; Eine Anweisung als vier Ganzzahlen, oder nil mit Meldung. Felder zur Basis 8 (Quellen, Kanalwahl).
(fn encode [ins n]
  (let [list? (= (type ins) :table)
        count (if list? (# ins) 0)
        name (and list? (. ins 1))
        op (and list? (. ops name))
        target (and list? (. ins count))
        args (- count 3)]
    (if (not list?) (reject (.. "Anweisung " n " ist keine Liste"))
        (= op nil) (reject (.. "Anweisung " n ": unbekannte Operation " (tostring name)))
        (or (< count 3) (not= (. ins (- count 1)) :to) (not (register? target)))
        (reject (.. "Anweisung " n ": Form [:op ... :to register] mit Register 0..7"))
        (. plain-ops name) (when (= args 0) (values op target 0 0))
        (. parameter-ops name)
        (when (and (= args 1) (whole? (. ins 2) 0 65535)) (values op target 0 (. ins 2)))
        (. unary-ops name) (when (and (= args 1) (register? (. ins 2))) (values op target (. ins 2) 0))
        (. binary-ops name)
        (when (and (= args 2) (register? (. ins 2)) (register? (. ins 3)))
          (values op target (+ (. ins 2) (* 8 (. ins 3))) 0))
        ;; sample nennt Platz + 4 · Schicht (0..30, die Engine prüft das Muster).
        (= name :sample)
        (when (and (= args 2) (whole? (. ins 2) 0 30) (register? (. ins 3))) (values op target (. ins 3) (. ins 2)))
        (= name :cube)
        (when (and (= args 2) (whole? (. ins 2) 0 7) (register? (. ins 3))) (values op target (. ins 3) (. ins 2)))
        ;; Die Angabe der Rampe (24 Bit, die Engine prüft die Felder und die Konstanten).
        (or (= name :ramp) (= name :noise) (= name :pattern))
        (when (and (= args 2) (whole? (. ins 2) 0 134217727) (register? (. ins 3)))
          (values op target (. ins 3) (. ins 2)))
        (= name :cube-bias)
        (when (and (= args 3) (whole? (. ins 2) 0 7) (register? (. ins 3)) (register? (. ins 4)))
          (values op target (+ (. ins 3) (* 8 (. ins 4))) (. ins 2)))
        (or (= name :select) (= name :uv-frame))
        (when (and (= args 3) (register? (. ins 2)) (register? (. ins 3)) (register? (. ins 4)))
          (values op target (+ (. ins 2) (* 8 (. ins 3)) (* 64 (. ins 4))) 0))
        (= name :swizzle)
        (let [mask (. ins 3)]
          (when (and (= args 2) (register? (. ins 2)) (= (type mask) :table) (= (# mask) 4))
            (var packed 0)
            (var ok true)
            (for [k 4 1 -1]
              (let [sel (or (. components (. mask k)) (. swizzle-literals (. mask k)))]
                (if sel (set packed (+ (* packed 8) sel)) (set ok false))))
            (when ok (values op target (. ins 2) packed))))
        (= name :combine)
        (when (= args 4)
          (var sources 0)
          (var packed 0)
          (var ok true)
          (for [k 4 1 -1]
            (let [pick (. ins (+ k 1))
                  from (and (= (type pick) :table) (. pick 1))
                  sel (and (= (type pick) :table) (. components (. pick 2)))]
              (if (and (register? from) sel)
                  (do (set sources (+ (* sources 8) from)) (set packed (+ (* packed 8) sel)))
                  (set ok false))))
          (when ok (values op target sources packed))))))

;; Schreibt :code und :constants in die Arbeitsbereiche; true oder nil mit Meldung. limit: Anweisungsgrenze der
;; Stufe (112 Fragment, 64 Eckpunkt, 24 Licht; die Engine prüft verbindlich).
(fn fill [list values-list limit]
  (if (or (not= (type list) :table) (< (# list) 1) (> (# list) limit))
      (reject (.. ":code braucht 1 bis " limit " Anweisungen"))
      (or (not= (type values-list) :table) (> (# values-list) 64))
      (reject ":constants hat höchstens 64 Vierer")
      (do
        (var ok true)
        (each [n ins (ipairs list) &until (not ok)]
          (let [(op target sources parameter) (encode ins n)
                base (* 4 (- n 1))]
            (if op
                (do (tset code base op) (tset code (+ base 1) target)
                    (tset code (+ base 2) sources) (tset code (+ base 3) parameter))
                (set ok false))))
        (each [n four (ipairs values-list) &until (not ok)]
          (if (and (= (type four) :table) (= (# four) 4))
              (for [k 1 4]
                (let [v (. four k)]
                  (if (= (type v) :number) (tset constants (+ (* 4 (- n 1)) (- k 1)) v) (set ok false))))
              (set ok false)))
        (if ok true (reject "ungültige Anweisung oder Konstante; nichts angelegt")))))

(fn uv-program [spec]
  "Legt ein UV-Programm an. spec: {:stage :fragment|:vertex :code [[:uv 0 :to 0] [:const 0 :to 1] [:mul 0 1 :to 2]]
  :constants [[a b c d] ...] :result 2}. Register 0..7, UV-Lagen 0..2, Konstanten, Uhren 0..15 und Eckpunktergebnisse
  0..3 ab 0 gezählt; ein Eckpunktprogramm liefert den ganzen Vierer seines Ergebnisregisters. Liefert die Kennung oder
  nil mit Grund; ohne Zuweisung keine Bildwirkung. Kurzform von material-program mit einem Ausgang uv (vertex)."
  (let [stage (and (= (type spec) :table) (. stages spec.stage))
        values-list (or (and stage spec.constants) [])]
    (if (not stage) (do (reject "spec braucht :stage :fragment oder :vertex") -1)
        (not (register? spec.result)) (do (reject ":result braucht ein Register 0..7") -1)
        (fill spec.code values-list (case stage 1 64 2 24 _ 112)) (c.engine_uv_program stage (# spec.code) (# values-list) spec.result)
        -1)))

;; Die Ausgänge [[:albedo 3] [:emission 4]] als ein Wort (je Ausgang ein Byte Art · 8 + Register) oder nil.
(fn output-word [outputs]
  (when (and (= (type outputs) :table) (>= (# outputs) 1) (<= (# outputs) 4))
    (var word 0)
    (var ok true)
    (for [k (# outputs) 1 -1]
      (let [pair (. outputs k)
            kind (and (= (type pair) :table) (= (# pair) 2) (. output-kinds (. pair 1)))
            register (and kind (. pair 2))]
        (if (and kind (register? register))
            (set word (+ (* word 256) (* kind 8) register))
            (set ok false))))
    (when ok word)))

(fn material-program [spec]
  "Legt ein Materialprogramm an (derselbe Vorrat wie uv-program). spec: {:stage :fragment|:vertex|:light :code
  [...] :constants [...] :outputs [[:albedo 3] [:emission 4]]}; Ausgänge (bis vier, in dieser Folge): im Fragment :uv
  (allein) oder :albedo, :emission, :surface, :normal, :final (final allein), im Eckpunkt :vertex (auch mehrfach), im
  Licht :diffuse. :surface ist (Rauheit, Metall, Deckkraft, Maske): w nennt die gesetzten Anteile (1 Rauheit,
  2 Metall, 4 Deckkraft); :normal die Normale im Tangentenraum (xyz, wie Unreal), statt ihrer :normal-world die
  Normale in der Welt (xyz, ohne Tangenten; nicht in Decals). Operationen über die der UV-Programme hinaus:
  [:dot4 a b :to r] [:min a b :to r] [:max a b :to r] [:saturate a :to r] [:to-linear a :to r] [:cube 3 a :to r]
  [:map k :to r] [:param k :to r] [:base-color :to r] [:shading-normal :to r] [:light :to r] [:attribute k :to r]
  [:model a :to r] [:select a b c :to r] [:dyn k :to r] (der zusätzliche Materialvierer k 0..2 dieses Teils, je
  Entity gesetzt, Vorgabe null; die vier Parameter der Regel bleiben daneben unverändert). Liefert die Kennung oder
  nil mit Grund. Im Bild wirken die Farbausgänge (albedo, emission, final), cube, model und attribute (im Bild nur in
  Eckpunktprogrammen) und die Stufe Licht (diffuse je direktem Licht der Engine; shading-normal nur dort).
  [:scene-depth a :to r] (Tiefe nach dem deckenden Durchgang an der Bildschirm-UV a.xy in r.x, nur mit
  :scene-depth der Materialregel), [:clip :to r] (homogene Bildschirmlage) und [:projection :to r] (near, far, aspect,
  0), nur im Fragment. [:object :to r] (Ort im Raum des Modells, nach Morphs,
  vor Haut und Matrix), [:world :to r] (Ort in der Welt) und [:world-normal :to r] (Normale in der Welt, interpoliert,
  nicht normiert), je (x, y, z, 0), in allen Stufen. [:pow a b :to r] [:sqrt a :to r] [:exp a :to r]
  [:log a :to r] [:atan2 a b :to r] komponentenweise in allen Stufen (Bereich verlassen oder nicht endlich: Fehlerbit;
  Werte unter der kleinsten Normalen gelten als 0), [:vertex-color :to r] (rohe Eckpunktfarbe COLOR_0, ohne
  (1, 1, 1, 1); trennt sie im Teil von der Grundfarbe), [:screen-uv :to r] (Bildschirm-UV des Bildpunkts, v nach unten)
  und [:scene-distance :to r] (Abstand der Szene hinter dem Bildpunkt entlang der Blickachse in r.x, nur mit
  :scene-depth), die beiden letzten nur im Fragment."
  (let [stage (and (= (type spec) :table) (. material-stages spec.stage))
        word (and stage (output-word spec.outputs))
        values-list (or (and stage spec.constants) [])]
    (if (not stage) (do (reject "spec braucht :stage :fragment, :vertex oder :light") -1)
        (not word) (do (reject ":outputs braucht 1 bis 4 Ausgänge [art register] (:uv :albedo :emission :final :diffuse :vertex :surface :normal :normal-world)") -1)
        (fill spec.code values-list (case stage 1 64 2 24 _ 112)) (c.engine_material_program stage (# spec.code) (# values-list) word)
        -1)))

(fn program-id [v]
  (if (or (= v nil) (= v false) (= v 0)) 0 v))

(fn set-model-uv-program [path material map options]
  "Regel vor dem Laden: Karte map (:color :normal :surface :specular :specular-color :emission oder 0..5) der Teile
  mit Material material (nil: alle Teile; ein Materialname geht vor) nimmt options = {:fragment p :vertex [a b c d]
  :basis :native|:engine}. :vertex nennt die Eckpunktprogramme des Teils (vertex 0..3); alle Karten eines Teils, die
  welche nennen, nennen dieselben. false: ausdrücklich kein Programm, nil nimmt die eigene Regel zurück. Liefert true
  oder false (alter Stand bleibt; ein geladenes Modell lehnt ab). Wirkt beim nächsten Laden."
  (let [m (if (= (type map) :number) map (. maps map))
        o options
        vertex (and (= (type o) :table) o.vertex)
        basis (and (= (type o) :table) o.basis)]
    (if (not (whole? m 0 5)) (do (reject "unbekannte Karte") false)
        (= o nil) (c.engine_set_model_uv_program path (or material "") m true 0 0 0 0 0 0)
        (= o false) (c.engine_set_model_uv_program path (or material "") m false 0 0 0 0 0 0)
        (not= (type o) :table) (do (reject "Zuweisung braucht eine Tabelle, false oder nil") false)
        (not= (type o.fragment) :number) (do (reject ":fragment braucht eine Programmkennung") false)
        (and vertex (not= (type vertex) :table)) (do (reject ":vertex braucht eine Liste") false)
        (and basis (not (. bases basis))) (do (reject ":basis :native oder :engine") false)
        (and vertex (> (# vertex) 4)) (do (reject ":vertex nennt höchstens vier Eckpunktprogramme") false)
        (let [a (program-id (and vertex (. vertex 1)))
              b (program-id (and vertex (. vertex 2)))
              d3 (program-id (and vertex (. vertex 3)))
              d4 (program-id (and vertex (. vertex 4)))]
          (if (and (= (type a) :number) (= (type b) :number) (= (type d3) :number) (= (type d4) :number))
              (c.engine_set_model_uv_program path (or material "") m false o.fragment a b d3 d4
                                             (or (. bases basis) 0))
              (do (reject ":vertex nennt Programmkennungen") false))))))

;; Rand je Achse aus :repeat oder [:repeat :clamp]; nil ohne Angabe (Vorgabe wiederholen), false bei Unbekanntem.
(fn wrap-pair [w]
  (if (= w nil) (values 1 1)
      (. wraps w) (values (. wraps w) (. wraps w))
      (and (= (type w) :table) (= (# w) 2) (. wraps (. w 1)) (. wraps (. w 2))) (values (. wraps (. w 1)) (. wraps (. w 2)))
      false))

;; Angaben einer Karte (Abhängigkeits- oder Programmkarte): Bild, Farbraum, Rand, Filter, Mips, Mipfilter,
;; Anisotropie; nil mit Meldung bei Unbekanntem.
;; :image als Liste mehrerer Pfade (Schichtbild der Programmkarten 1 und 2) wird ein Text mit | dazwischen.
(fn image-list [image]
  (if (= (type image) :string) image
      (and (= (type image) :table) (>= (# image) 1) (<= (# image) 8))
      (do (var ok true)
          (each [_ path (ipairs image)]
            (when (or (not= (type path) :string) (= path "") (path:find "|" 1 true)) (set ok false)))
          (when ok (table.concat image "|")))
      nil))

(fn map-arguments [o layered]
  (if (not= (type o) :table) (reject "Karte braucht eine Tabelle, false oder nil")
      (and (= (type o.image) :table) (not layered))
      (reject ":image als Liste nur für die Programmkarten 1 und 2 (Schichtbild)")
      (= (type o.image) :table)
      (let [joined (image-list o.image)]
        (if joined (map-arguments (collect [k v (pairs o)] (values k (if (= k :image) joined v))) layered)
            (reject ":image als Liste: 1 bis 8 Bildpfade ohne |")))
      (or (not= (type o.image) :string) (= o.image "")) (reject ":image braucht einen Bildpfad")
      (= nil (. color-spaces o.color-space)) (reject ":color-space :numeric oder :color ausdrücklich wählen")
      (and (not= o.filter nil) (= nil (. filters o.filter))) (reject ":filter :linear oder :nearest")
      (and (not= o.mip-filter nil) (= nil (. mip-filters o.mip-filter))) (reject ":mip-filter :linear oder :nearest")
      (and (not= o.anisotropy nil) (not (or (= o.anisotropy 2) (= o.anisotropy 4)
                                            (= o.anisotropy 8) (= o.anisotropy 16))))
      (reject ":anisotropy 2, 4, 8 oder 16")
      (and (not= o.anisotropy nil) (= o.filter :nearest)) (reject ":anisotropy verlangt :filter :linear")
      (let [(wu wv) (wrap-pair o.wrap)]
        (if (not wu) (reject ":wrap :repeat, :clamp, :mirror, :border oder [u v]")
            {:image o.image :color-space (. color-spaces o.color-space) :wrap-u wu :wrap-v wv
             :nearest (= o.filter :nearest) :mips (not= o.mips false) :anisotropy (or o.anisotropy 0)
             :mip-filter (or (. mip-filters o.mip-filter) 0)}))))

;; :wrap :border oder [:border :repeat]: RGBA-null-Randtexel, auch im Filterfuß. Nicht mit :anisotropy kombinierbar.
(fn set-model-dependent-map [path material options]
  "Vor dem Laden: Abhängigkeitskarte für sample 0 der UV-Programme der Teile mit Material material (nil: alle;
  ein Materialname geht vor). options = {:image pfad :color-space :numeric|:color :wrap :repeat|:clamp|:mirror oder
  [u v] :filter :linear|:nearest :mips true|false :mip-filter :linear|:nearest :anisotropy 2|4|8|16}; :color-space
  ist Pflicht (:numeric liest Zahlen ohne Kurve, :color dekodiert sRGB), Vorgaben wiederholen, linear, mit Mips.
  :mip-filter wählt die Mipstufe unabhängig vom Filter; ohne ihn folgt sie dem Filter, :mips false
  bleibt Stufe 0. false: ausdrücklich keine Karte, nil nimmt die eigene Regel zurück. :anisotropy verlangt linearen
  Filter, Mipfilter bleibt unabhängig; mit :wrap :border nur, wenn der Mipfilter dem Filter entspricht. Wirksame
  Gerätegrenze über SDL unbekannt. Ohne Angabe unverändert. Liefert true oder false (alter Stand bleibt; ein
  geladenes Modell lehnt ab)."
  (let [o options
        m (or material "")]
    (if (= o nil) (c.engine_set_model_dependent_map path m true "" 0 1 1 false true)
        (= o false) (c.engine_set_model_dependent_map path m false "" 0 1 1 false true)
        (let [a (map-arguments o)]
          (if (not a) false
              (not= a.mip-filter 0)
              (c.engine_set_model_dependent_map_mip path m false a.image a.color-space a.wrap-u a.wrap-v a.nearest a.mips
                                                    a.anisotropy a.mip-filter)
              (= a.anisotropy 0)
              (c.engine_set_model_dependent_map path m false a.image a.color-space a.wrap-u a.wrap-v a.nearest a.mips)
              (c.engine_set_model_dependent_map_sampler path m false a.image a.color-space a.wrap-u a.wrap-v false a.mips
                                                      a.anisotropy))))))

;; Karte des Orakels aus {:width w :height h :texels [[r g b a] ...] :color-space ... :wrap ... :filter ...}; ohne Karte
;; nimmt sie die Karte zurück. Werte wie gespeichert (0..1), zeilenweise, oberste Zeile zuerst.
(fn put-map [m]
  (if (not= (type m) :table) (c.engine_uv_program_map 0 0 0 1 1 false)
      (let [w m.width h m.height (wu wv) (wrap-pair m.wrap)
            texels m.texels]
        (if (or (not (whole? w 1 MAP_SIDE)) (not (whole? h 1 MAP_SIDE)) (not= (type texels) :table)
                (not= (# texels) (* w h)) (= nil (. color-spaces m.color-space)) (not wu)
                (and (not= m.filter nil) (= nil (. filters m.filter))))
            (do (reject ":map braucht :width, :height, :texels (Breite · Höhe Vierer), :color-space, :wrap, :filter")
                (c.engine_uv_program_map 0 0 0 1 1 false)
                false)
            (do
              (for [k 1 (* w h)]
                (let [four (. texels k)]
                  (for [j 1 4]
                    (tset map-texels (+ (* 4 (- k 1)) (- j 1)) (or (and (= (type four) :table) (. four j)) -1)))))
              (c.engine_uv_program_map w h (. color-spaces m.color-space) wu wv (= m.filter :nearest)))))))

;; Programmkarten der Materialregel: 1 und 2 zweidimensional, 3 und 4 (:cube, :cube2) die Würfel.
(local program-map-slots {1 1 2 2 3 3 4 4 :cube 3 :cube2 4})

(fn set-model-program-map [path material slot options]
  "Vor dem Laden: Programmkarte slot (1, 2 zweidimensional; 3/4 oder :cube/:cube2 die beiden Würfel aus je
  sechs untereinander liegenden Flächen +X −X +Y −Y +Z −Z oder einer FMIP-Würfelkette) der Teile mit Material material
  (nil: alle; ein Materialname geht vor). options wie set-model-dependent-map ({:image :color-space :wrap :filter
  :mips :mip-filter :anisotropy}), die Würfel ohne :wrap; 1 und 2 sind Schichtbilder: :image als Liste
  [a b …] (bis 8 Bilder, eine Schicht je Bild, ein Farbraum für alle; ungleiche Größen auf die größte, solange das
  höchstens das Doppelte der Einzelbilder belegt; kein :border mit mehreren), `sample` liest Platz + 4 · Schicht; beide Würfelplätze teilen eine Bindung und brauchen denselben
  Samplerzustand. false ausdrücklich keine, nil nimmt die eigene Regel zurück. Platz 0 ist die Abhängigkeitskarte.
  Liefert true oder false. sample 1 und 2 der Farbprogramme lesen die Plätze 1 und 2, cube 3 den ersten Würfel und
  cube 4 den zweiten (Fläche und Lage nach Vulkan: +X zeigt −z nach rechts und −y nach unten)."
  (let [s (. program-map-slots slot)
        m (or material "")]
    (if (not s) (do (reject "Programmkarte 1, 2, 3, 4 (:cube, :cube2); Platz 0 ist set-model-dependent-map") false)
        (= options nil) (c.engine_set_model_program_map path m s true "" 0 1 1 false true 0)
        (= options false) (c.engine_set_model_program_map path m s false "" 0 1 1 false true 0)
        (and (>= s 3) (= (type options) :table) (not= options.wrap nil))
        (do (reject "Die Würfel (Programmkarten 3 und 4) haben keinen Rand je Achse") false)
        (let [a (map-arguments options (<= s 2))]
          (if a
              (if (not= a.mip-filter 0)
                  (c.engine_set_model_program_map_mip path m s false a.image a.color-space a.wrap-u a.wrap-v a.nearest
                                                      a.mips a.anisotropy a.mip-filter)
                  (c.engine_set_model_program_map path m s false a.image a.color-space a.wrap-u a.wrap-v a.nearest a.mips
                                                  a.anisotropy))
              false)))))

(local speculars {:none 0 :engine 1})
(local fogs {:none 0 :attenuate 1 :full 2})
(local material-keys {:color true :light true :vertex true :specular true :fog true :params true :basis true
                      :scene-depth true :shadow true})

;; Schreibt bis zu vier Parametervierer in den Arbeitsbereich (Rest 0); true oder nil mit Meldung.
(fn put-params [list]
  (for [k 0 15] (tset params k 0))
  (if (= list nil) true
      (or (not= (type list) :table) (> (# list) 4)) (reject ":params hat höchstens vier Vierer")
      (do
        (var ok true)
        (each [n four (ipairs list)]
          (if (and (= (type four) :table) (= (# four) 4))
              (for [k 1 4]
                (let [v (. four k)]
                  (if (= (type v) :number) (tset params (+ (* 4 (- n 1)) (- k 1)) v) (set ok false))))
              (set ok false)))
        (if ok true (reject ":params braucht Vierer aus Zahlen")))))

(fn set-model-material-program [path material options]
  "Vor dem Laden: Materialregel der Teile mit Material material (nil: alle; ein Materialname geht vor). options
  = {:color p :light p :vertex [a b] :specular :none|:engine :fog :none|:attenuate|:full :params [[a b c d] ...]
  :basis :native|:engine}: :color ein Fragmentprogramm mit :albedo/:emission oder :final, :light ein Lichtprogramm
  (:diffuse), :vertex bis zu zwei Eckpunktprogramme (zusammen höchstens vier Ausgänge, vertex 0..3 in Listenfolge),
  :specular nur mit :light (Vorgabe :none), :fog nur mit :final (Vorgabe :attenuate), :params bis vier Vierer für
  param 0..3 (Rest 0), :basis nur mit from-basis (muss mit den Kartenregeln des Teils übereinstimmen),
  :scene-depth true nur für durchscheinend gezeichnete Teile (blend oder add) und genau dann, wenn ein Programm
  scene-depth oder scene-distance liest (nicht mit :cube/:cube-bias im selben Teil), :shadow ein
  Fragmentprogramm mit nur dem Ausgang surface (z Maske, w 4), das mit :color den Schatten des Teils ausstanzt, wenn
  er ausgestanzt gezeichnet wird (cutoff über 0; Parameter, Uhren und Programmkarten der Regel). false
  ausdrücklich kein Materialprogramm, nil nimmt die eigene Regel zurück. Liefert true oder false (alter Stand bleibt;
  ein geladenes Modell lehnt ab). Eine Regel wirkt beim nächsten Laden im Bild, mit Farbprogramm, Würfel, Attributen
  (nur in Eckpunktprogrammen), Modellmatrix und Lichtprogramm: Dessen Ausgang diffuse ersetzt je direktem Licht
  (Sonne, Lampen) den stumpfen Term samt Diffusmodell, Schatten, Abnahme,
  indirektes Licht und Nebel bleiben die der Engine; :specular :engine nimmt den Glanz der Engine dazu. Nicht mit
  :final, nicht auf unbeleuchteten oder addierenden Teilen; nur spezialisiert (zu lange Programme weist das Laden ab)."
  (let [o options
        m (or material "")]
    (if (= o nil) (c.engine_set_model_material_program path m true 0 0 0 0 0 1 0 false 0)
        (= o false) (do (put-params nil) (c.engine_set_model_material_program path m false 0 0 0 0 0 1 0 false 0))
        (not= (type o) :table) (do (reject "Materialregel braucht eine Tabelle, false oder nil") false)
        (do
          (var unknown nil)
          (each [key (pairs o)] (when (not (. material-keys key)) (set unknown key)))
          (let [vertex (or o.vertex [])
                a (program-id (. vertex 1))
                b (program-id (. vertex 2))]
            (if unknown (do (reject (.. "Materialregel: unbekannte Angabe " (tostring unknown))) false)
                (and (not= o.color nil) (not= (type o.color) :number)) (do (reject ":color braucht eine Programmkennung") false)
                (and (not= o.light nil) (not= (type o.light) :number)) (do (reject ":light braucht eine Programmkennung") false)
                (or (not= (type vertex) :table) (> (# vertex) 2) (not= (type a) :number) (not= (type b) :number))
                (do (reject ":vertex nennt höchstens zwei Programmkennungen") false)
                (and (not= o.specular nil) (= nil (. speculars o.specular))) (do (reject ":specular :none oder :engine") false)
                (and (not= o.fog nil) (= nil (. fogs o.fog))) (do (reject ":fog :none, :attenuate oder :full") false)
                (and (not= o.basis nil) (= nil (. bases o.basis))) (do (reject ":basis :native oder :engine") false)
                (and (not= o.scene-depth nil) (not= (type o.scene-depth) :boolean))
                (do (reject ":scene-depth braucht true oder false") false)
                (and (not= o.shadow nil) (not= (type o.shadow) :number)) (do (reject ":shadow braucht eine Programmkennung") false)
                (not (put-params o.params)) false
                (c.engine_set_model_material_program path m false (or o.color 0) (or o.light 0) a b
                                                     (. speculars (or o.specular :none)) (. fogs (or o.fog :attenuate))
                                                     (or (. bases o.basis) 0) (or o.scene-depth false) (or o.shadow 0))))))))

(fn put [offset list size]
  (when (= (type list) :table)
    (for [k 1 size]
      (let [v (. list k)]
        (when (= (type v) :number) (tset inputs (+ offset (- k 1)) v))))))

(fn put-pairs [offset list pairs-count width]
  (when (= (type list) :table)
    (for [k 1 pairs-count]
      (put (+ offset (* width (- k 1))) (. list k) width))))

;; Die Eingaben des Orakels aus given in den Arbeitsbereich; false bei
;; ungültiger Karte.
(fn put-inputs [g]
  (for [k 0 (- INPUT_FLOATS 1)] (tset inputs k 0))
  (let [map-ok (put-map g.map)]
    (put-pairs 0 g.uv 3 2)
    (put 6 g.color 4)
    (put 10 g.normal 3)
    (put 13 g.view 3)
    (put-pairs 16 g.vertex 4 4)
    (put-pairs 32 g.basis 3 3)
    (put 41 g.sample 4)
    (put-pairs 45 g.maps 6 4)
    (put-pairs 69 g.params 4 4)
    (put-pairs 85 g.attributes 4 4)
    (put 101 g.base-color 4)
    (put 105 g.shading-normal 3)
    (put 108 g.light 3)
    (put-pairs 111 g.model 3 3)
    (put 120 g.cube 4)
    (put-pairs 124 g.samples 2 4)
    (put-pairs 132 g.dyn 3 4)
    (put 144 g.cube2 4)
    ; Fester Tiefenwert des Orakels (scene-depth), Bildschirmlage (clip) und Projektionsgrößen (projection).
    (when (= (type g.scene-depth) :number) (tset inputs 148 g.scene-depth))
    (put 149 g.clip 4)
    (put 153 g.projection 4)
    ; Ort im Modell, Weltort, Weltnormale (object, world, world-normal).
    (put 157 g.object 3)
    (put 160 g.world 3)
    (put 163 g.world-normal 3)
    ; Rohe Eckpunktfarbe (ohne Angabe weiß wie ein Modell ohne COLOR_0), Bildschirm-UV, fester Abstand.
    (for [k 166 169] (tset inputs k 1))
    (put 166 g.vertex-color 4)
    (put 170 g.screen-uv 2)
    (when (= (type g.scene-distance) :number) (tset inputs 172 g.scene-distance))
    ; Größe des Bildpunkts in Zellen der ersten Oktave für noise (Vorgabe 0: volle Schärfe).
    (when (= (type g.footprint) :number) (tset inputs 173 g.footprint))
    map-ok))

(fn evaluate-material-program [program given single]
  "CPU-Orakel aller Ausgänge eines Materialprogramms. given wie bei evaluate-uv-program, dazu :maps [[r g b a]
  ...] (Teilkarten 0..5, wie die Engine sie las), :params [[a b c d] ...] (param 0..3), :attributes [[x y z w] ...]
  (_MP_0.._MP_3), :base-color [r g b a], :shading-normal [x y z], :light [x y z], :model [[Zeile] [Zeile] [Zeile]],
  :cube [r g b a] (Ergebnis jeder Würfelabtastung), :cube2 [r g b a] (Ergebnis der Abtastung von Platz 4), :samples
  [[r g b a] [r g b a]] (sample 1 und 2), :dyn
  [[x y z w] [x y z w] [x y z w]] (die drei zusätzlichen Materialvierer dyn 0..2), :scene-depth Zahl (der feste
  Tiefenwert, den scene-depth an jeder endlichen Koordinate liefert; das Orakel kennt keine Tiefenkarte), :clip
  [x y z w] (homogene Bildschirmlage) und :projection [near far aspect 0], :object [x y z], :world [x y z] und
  :world-normal [x y z] (Ort im Modell, Weltort, Weltnormale), :vertex-color [r g b a] (ohne Angabe
  [1 1 1 1]), :screen-uv [u v] und :scene-distance Zahl (fester Abstand, wie :scene-depth), :footprint Zahl
  (Größe des Bildpunkts in Zellen für noise und pattern, Vorgabe 0); sample 0 liest :map oder
  :sample. Liefert je Ausgang {:kind :albedo :value [x y z w] :status :ok|:failed} (beim festen
  Fehlerergebnis dessen Werte) oder nil bei unbekannter Kennung oder ungültiger Karte. single rechnet Float32
  Schritt für Schritt, sonst Double."
  (let [map-ok (put-inputs (or given {}))
        count (if map-ok (c.engine_evaluate_material_program program (= single true)) -1)]
    (when (>= count 0)
      (let [result []]
        (for [k 0 (- count 1)]
          (table.insert result
                        {:kind (. output-names (c.engine_material_program_result k 5))
                         :value [(c.engine_material_program_result k 0) (c.engine_material_program_result k 1)
                                 (c.engine_material_program_result k 2) (c.engine_material_program_result k 3)]
                         :status (if (= (c.engine_material_program_result k 4) 0) :ok :failed)}))
        result))))

(local grid-channels {:color 1 :value 2 :normal 3})
(local preview-inputs {:view [0 0 1] :normal [0 1 0] :world-normal [0 1 0] :base-color [1 1 1 1]
                       :maps [[0.5 0.5 0.5 0.5] [0.5 0.5 1 1] [1 0.5 0.5 1] [0 0 0 0] [0 0 0 0] [0 0 0 1]]
                       :samples [[0.5 0.5 0.5 1] [0.5 0.5 0.5 1]]})

(fn evaluate-material-program-grid [program width height given channel output]
  "Bereitet das Float32-Gitter vor. given wie beim Punktorakel, UV und Ort folgen den Zellmitten.
  clock-time setzt alle Uhren für diesen Auftrag, ohne Angabe gilt der aktuelle Stand.
  footprint in Zellen, Vorgabe 0. channel ist :color (Vorgabe), :value oder :normal, output zählt ab 1.
  Liefert die Auftragskennung oder nil und Grund. Mit advance-material-grid zeilenweise fortsetzen."
  (let [kind (. grid-channels (if (= channel nil) :color channel))
        index (if (= output nil) 1 output)]
    (if (not (and (whole? width 1 128) (whole? height 1 128))) (values nil "Gittermaße außerhalb 1..128")
        (not (and kind (whole? index 1 4))) (values nil "Ungültiger Gitterkanal oder Ausgang")
        (not (whole? program 0 2147483647)) (values nil "Ungültige Programmkennung")
        (and (not= given nil) (not= :table (type given))) (values nil "Orakeleingaben brauchen eine Tabelle")
        (and given (not= nil given.clock-time) (not= :number (type given.clock-time))) (values nil "Uhrstand muss eine Zahl sein")
        (let [g (setmetatable {} {:__index preview-inputs})]
          (each [k v (pairs (or given {}))] (tset g k v))
          (if (not (put-inputs g)) (values nil "Ungültige Orakelkarte")
              (let [id (c.engine_material_grid_begin program width height index kind (not= nil g.clock-time) (or g.clock-time 0))]
                (if (> id 0) id (values nil "Programm, Ausgang oder Auftragsplatz nicht verfügbar"))))))))

(fn evaluate-recipe-grid [name]
  "Bereitet einen recipe:1-Bildnamen (1..128 je Achse) für dieselbe Anzeige vor, ohne Datei.
  Bei :normal folgt der Feldrechnung ein zweiter Zeilendurchgang für die Torus-Normalen."
  (if (not= (type name) :string) (values nil "Rezeptbildname muss eine Zeichenkette sein")
      (let [id (c.engine_recipe_grid_begin name)]
        (if (> id 0) id (values nil "Ungültiger Rezeptbildname, Maße außerhalb 1..128 oder kein Auftragsplatz")))))

(fn advance-material-grid [job rows]
  "Rechnet höchstens rows Zeilen. Liefert :pending, :ready oder nil und Grund; Rechenfehler verwerfen den Auftrag."
  (if (not (whole? job 1 2147483647)) (values nil "Ungültige Auftragskennung")
      (not (whole? rows 1 2147483647)) (values nil "Zeilenzahl muss positiv und ganz sein")
      (case (c.engine_material_grid_step job rows)
        1 :ready 0 :pending _ (values nil "Gitterauftrag ungültig oder Auswertung fehlgeschlagen"))))

(fn publish-material-grid [job image]
  "Lädt das vollständige Bild als sRGB-Zeichentextur hoch. Ohne image neu, sonst bei gleichen Maßen
  am selben Platz. Erfolg liefert die Bildkennung und verbraucht job. Bei Fehler bleibt job zum Abbrechen oder Wiederholen."
  (if (not (whole? job 1 2147483647)) (values nil "Ungültige Auftragskennung")
      (and (not= image nil) (not (whole? image 1 2147483647))) (values nil "Ungültige Bildkennung")
      (let [id (c.engine_material_grid_publish job (if (= image nil) 0 image))]
        (if (> id 0) id (values nil "Auftrag unvollständig oder Zeichentextur nicht verfügbar")))))

(fn evaluate-uv-program [program given single]
  "CPU-Orakel: Ergebnis u v und :ok oder :failed (festes Fehlerergebnis 0 0), dahinter z w des Ergebnisregisters
  (für Eckpunktprogramme: der ganze Vierer, scheitert über alle vier Komponenten); nil bei unbekannter Kennung. given:
  {:uv [[u v] [u v] [u v]] :color [r g b a] :normal [x y z] :view [x y z] :vertex [[x y z w] ...] (bis vier, fehlende
  Komponenten 0) :basis [[T] [B] [N]] :sample [r g b a]}, Fehlendes ist 0; die Uhren sind die Materialuhren.
  :entity wählt zusätzlich deren Umleitung für die Programmstufe. Mit
  :map {:width w :height h :texels [[r g b a] ...] :color-space :numeric|:color :wrap ... :filter ...} tastet
  sample diese Karte ab (Werte wie gespeichert, zeilenweise, Stufe 0) statt :sample zu liefern; eine ungültige Karte
  liefert nil. single rechnet Float32 Schritt für Schritt, sonst Double."
  (let [g (or given {})
        map-ok (put-inputs g)]
    (let [status (if (not map-ok) -1
                      (not= g.entity nil) (c.engine_evaluate_entity_uv_program g.entity program (= single true))
                      (c.engine_evaluate_uv_program program (= single true)))]
      (when (>= status 0)
        (values (c.engine_uv_program_result 0) (c.engine_uv_program_result 1) (if (= status 0) :ok :failed)
                (c.engine_uv_program_result 2) (c.engine_uv_program_result 3))))))

(fn clock-or-nil [value]
  (when (> value -1e29) value))

(fn set-material-clock [clock value rate]
  "Materialuhr 0..15 auf value setzen, rate je Sekunde Bildzeit (Vorgabe 0: das Spiel führt sie selbst). Steht bei
  Pause, ohne Kürzen; Weltleeren setzt sie auf 0. Liefert true oder false (unverändert)."
  (if (and (whole? clock 0 15) (= (type value) :number) (or (= rate nil) (= (type rate) :number)))
      (c.engine_set_material_clock clock value (or rate 0))
      (do (print "Materialuhr: Nummer 0..15, Wert und Rate als Zahlen") false)))

(fn set-entity-material-clock [entity stage source target]
  "Leitet für entity in :fragment oder :vertex den Uhrplatz source auf target (je 0..15) um. nil nimmt genau
  diese Umleitung zurück. Liefert true oder false; globale Uhren und andere Entities bleiben unverändert."
  (let [st (. stages stage)]
    (if (and st (whole? source 0 15) (or (= target nil) (whole? target 0 15)))
        (c.engine_set_entity_material_clock entity st source (if (= target nil) -1 target))
        false)))

(fn entity-material-clock [entity stage source]
  "Wirksame Uhr 0..15 für Entity/Stufe/Uhrplatz (ohne Umleitung source), nil bei ungültigen Angaben."
  (let [st (. stages stage)]
    (when (and st (whole? source 0 15))
      (let [target (c.engine_entity_material_clock entity st source)]
        (when (>= target 0) target)))))

(fn entity-material-clock-routes [entity]
  "Alle vom Programm abweichenden Uhrbindungen dieser Entity als Liste [Stufe Uhrplatz Zieluhr], erst Fragment,
  dann Eckpunkt, je Stufe aufsteigend; nil bei unbekannter Kennung, sonst auch leer. Ein Aufruf statt 32 Abfragen
  (Abzug)."
  (let [address (clock-routes entity)
        count (tonumber (. address 0))]
    (when (>= count 0)
      (let [routes []]
        (for [index 0 (- count 1)]
          (table.insert routes [(if (= (. address (+ 1 (* 3 index))) 0) :fragment :vertex)
                                (. address (+ 2 (* 3 index)))
                                (. address (+ 3 (* 3 index)))]))
        routes))))

;; Materialteil einer Entity als Nummer ab 1 (wie engine.model-part sie nennt) oder Materialname; nil, wenn es
;; ihn nicht gibt.
(fn part-number [entity part]
  (if (= (type part) :number)
      (when (and (= part (math.floor part)) (>= part 1)) part)
      (= (type part) :string)
      (let [model (text (c.engine_entity_model entity))
            number (if (= model "") 0 (c.engine_model_part_find model part))]
        (when (> number 0) number))))

(fn set-entity-material-params [entity part index x y z w]
  "Setzt den Parametervierer index (0..3, wie [:param index] im Programm) für einen Materialteil dieser bereits
  geladenen Entity (Teilnummer ab 1 oder Materialname): [x y z w]. Gilt für Fragment-, Eckpunkt- und Lichtprogramme
  desselben Teils, ohne neues Übersetzen oder Laden; andere Entities, andere Teile und nicht gesetzte Vierer behalten
  die Parameter der Materialregel. Mehrfaches Setzen ersetzt denselben Vierer. Ungültiges Ziel oder nicht endliche
  Werte: false, nichts ändert sich. Weltleeren, Entfernen und ein anderes Modell vergessen die Angabe."
  (let [p (part-number entity part)]
    (if (and p (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 3)
             (= (type x) :number) (= (type y) :number) (= (type z) :number) (= (type w) :number))
        (c.engine_set_entity_material_params entity p index x y z w)
        (do (print "Materialparameter: Teil, Vierer 0..3 und vier endliche Zahlen; alter Stand bleibt.") false))))

(fn set-model-material-params [path material index x y z w]
  "Ändert den Parametervierer index (0..3, wie [:param index] im Programm) der Materialregel eines Modells zur
  Laufzeit, ohne Neuladen und ohne Zeichenaufträge je Entity: [x y z w]. material nil oder \"\": die Regel des Modells
  (set-model-material-program path nil …), sonst die des Materials. Wirkt auf alle Entities des Modells, die keine
  eigene Angabe haben (set-entity-material-params geht vor), und auf später angelegte; auch im Spieler-Bau. Der Wert
  wird Teil der Regel (Weltleeren und F5 erhalten ihn wie die Regel). Ohne diese Regel mit Farb- oder Lichtprogramm,
  ungültiger Vierer oder nicht endliche Werte: false, nichts ändert sich."
  (if (and (= (type path) :string) (or (= material nil) (= (type material) :string))
           (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 3)
           (= (type x) :number) (= (type y) :number) (= (type z) :number) (= (type w) :number))
      (let [ok (c.engine_set_model_material_params path (or material "") index x y z w)]
        (when (not ok)
          (print "Materialparameter des Modells: ohne ausdrückliche Materialregel mit Farb- oder Lichtprogramm, mit Vierer außerhalb 0..3 oder nicht endlichen Werten; alter Stand bleibt."))
        ok)
      (do (print "Materialparameter des Modells: Pfad, Material, Vierer 0..3 und vier endliche Zahlen; alter Stand bleibt.") false)))

(fn model-material-param [path material index]
  "Der Parametervierer index (0..3) der ausdrücklichen Materialregel (Pfad, Material; nil: die des Modells) als
  [x y z w]; nil ohne diese Regel oder bei ungültigem Vierer."
  (when (and (= (type path) :string) (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 3))
    (let [m (or material "")
          x (c.engine_model_material_param path m index 0)]
      (when (> x -1e29)
        [x (c.engine_model_material_param path m index 1) (c.engine_model_material_param path m index 2)
         (c.engine_model_material_param path m index 3)]))))

(fn clear-entity-material-params [entity part]
  "Nimmt die gesetzten Parameter eines Materialteils (Nummer ab 1 oder Materialname) zurück; ohne Teil alle
  Teile. Danach gelten wieder die Parameter der Materialregel. Liefert true oder false (ungültiges Ziel)."
  (if (= part nil)
      (c.engine_clear_entity_material_params entity 0)
      (let [p (part-number entity part)]
        (if p (c.engine_clear_entity_material_params entity p)
            (do (print "Materialparameter: unbekannter Teil; alter Stand bleibt.") false)))))

(fn entity-material-param [entity part index]
  "Der gesetzte Parametervierer index (0..3) des Teils als [x y z w]; nil, wenn er nicht gesetzt oder das Ziel
  ungültig ist."
  (let [p (part-number entity part)]
    (when (and p (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 3))
      (let [mask (c.engine_entity_material_param_mask entity p)]
        (when (and (>= mask 0) (not= 0 (bit.band mask (bit.lshift 1 index))))
          [(c.engine_entity_material_param entity p index 0) (c.engine_entity_material_param entity p index 1)
           (c.engine_entity_material_param entity p index 2) (c.engine_entity_material_param entity p index 3)])))))

(fn entity-material-params [entity]
  "Alle gesetzten Parameter dieser Entity als Liste [teil index x y z w]; leer ohne Angabe. Für Spielstände
  und Abzüge."
  (let [model (text (c.engine_entity_model entity))
        parts (if (= model "") 0 (c.engine_model_part_count model))
        result []]
    (for [part 1 parts]
      (let [mask (c.engine_entity_material_param_mask entity part)]
        (for [index 0 3]
          (when (not= 0 (bit.band mask (bit.lshift 1 index)))
            (table.insert result [part index (c.engine_entity_material_param entity part index 0)
                                  (c.engine_entity_material_param entity part index 1)
                                  (c.engine_entity_material_param entity part index 2)
                                  (c.engine_entity_material_param entity part index 3)])))))
    result))

(fn set-entity-material-extra [entity part index x y z w]
  "Setzt den zusätzlichen Materialvierer index (0..2, wie [:dyn index] im Programm; die drei Projektorspalten)
  für einen Materialteil dieser bereits geladenen Entity (Teilnummer ab 1 oder Materialname): [x y z w]. Gilt für
  Farb-, Eckpunkt- und Lichtprogramme desselben Teils, ohne neues Übersetzen oder Laden; die vier Parameter der
  Materialregel bleiben unverändert, ebenso andere Entities, Teile und nicht gesetzte Vierer (Vorgabe null).
  Mehrfaches Setzen ersetzt denselben Vierer. Ungültiges Ziel oder nicht endliche Werte: false, nichts ändert sich.
  Weltleeren, Entfernen und ein anderes Modell vergessen die Angabe."
  (let [p (part-number entity part)]
    (if (and p (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 2)
             (= (type x) :number) (= (type y) :number) (= (type z) :number) (= (type w) :number))
        (c.engine_set_entity_material_extra entity p index x y z w)
        (do (print "Projektorwerte: Teil, Vierer 0..2 und vier endliche Zahlen; alter Stand bleibt.") false))))

(fn clear-entity-material-extra [entity part]
  "Nimmt die zusätzlichen Materialvierer eines Materialteils (Nummer ab 1 oder Materialname) zurück; ohne Teil
  alle Teile. Danach gilt wieder die Vorgabe null; die Parameter der Materialregel bleiben stehen. Liefert true oder
  false (ungültiges Ziel)."
  (if (= part nil)
      (c.engine_clear_entity_material_extra entity 0)
      (let [p (part-number entity part)]
        (if p (c.engine_clear_entity_material_extra entity p)
            (do (print "Projektorwerte: unbekannter Teil; alter Stand bleibt.") false)))))

(fn entity-material-extra [entity part index]
  "Der gesetzte zusätzliche Materialvierer index (0..2) des Teils als [x y z w]; nil, wenn er nicht gesetzt
  oder das Ziel ungültig ist."
  (let [p (part-number entity part)]
    (when (and p (= (type index) :number) (= index (math.floor index)) (>= index 0) (<= index 2))
      (let [mask (c.engine_entity_material_extra_mask entity p)]
        (when (and (>= mask 0) (not= 0 (bit.band mask (bit.lshift 1 index))))
          [(c.engine_entity_material_extra entity p index 0) (c.engine_entity_material_extra entity p index 1)
           (c.engine_entity_material_extra entity p index 2) (c.engine_entity_material_extra entity p index 3)])))))

(fn entity-material-extras [entity]
  "Alle gesetzten zusätzlichen Materialvierer dieser Entity als Liste [teil index x y z w]; leer ohne Angabe.
  Für Spielstände und Abzüge."
  (let [model (text (c.engine_entity_model entity))
        parts (if (= model "") 0 (c.engine_model_part_count model))
        result []]
    (for [part 1 parts]
      (let [mask (c.engine_entity_material_extra_mask entity part)]
        (for [index 0 2]
          (when (not= 0 (bit.band mask (bit.lshift 1 index)))
            (table.insert result [part index (c.engine_entity_material_extra entity part index 0)
                                  (c.engine_entity_material_extra entity part index 1)
                                  (c.engine_entity_material_extra entity part index 2)
                                  (c.engine_entity_material_extra entity part index 3)])))))
    result))

;; Würfel-Programmkarten (Plätze 3 und 4) je Entity und Materialteil zur Laufzeit. Der Samplerzustand kommt
;; aus der Angabe des Platzes am Modell; je Entity wechselt nur das Bild.
(fn entity-program-map-slot [slot]
  (let [s (or (. program-map-slots slot) slot)]
    (when (and (= (type s) :number) (or (= s 3) (= s 4))) s)))

(fn entity-program-map-space [options]
  ;; Farbraum aus der Angabe oder nil für „wie die Angabe des Platzes“. Andere Schlüssel weist die Funktion ab.
  (if (= options nil) -1
      (not= (type options) :table) nil
      (let [unknown (accumulate [found nil k (pairs options)]
                      (if (not= k :color-space) k found))]
        (if unknown nil
            (= options.color-space nil) -1
            (. color-spaces options.color-space)))))

(fn set-entity-program-map [entity part slot path options]
  "Setzt oder ersetzt den Würfel der Programmkarte slot (3 oder 4, auch :cube/:cube2) für einen Materialteil
  dieser bereits geladenen Entity (Teilnummer ab 1 oder Materialname); path ist ein Bild mit sechs Flächen
  untereinander oder eine FMIP-Würfelkette. Andere Entities desselben Modells, andere Teile und der andere Platz
  behalten ihre Bindung; das Modell und seine Programme werden weder neu übersetzt noch geladen. options darf nur
  :color-space :numeric|:color nennen (ohne: wie die Angabe des Platzes am Modell); Filter, Mips, Mipfilter und
  Anisotropie kommen aus der Angabe des Platzes. Rückgabe :ready (dieselbe Karte war schon gebunden), :pending (sie
  wird beim nächsten Bild gebunden, bis dahin gilt die bisherige Bindung) oder false mit Grund in der Ausgabe
  (Datei fehlt, falsche Form, ungültiges Ziel; nichts ändert sich, nie ein stiller Ersatzwürfel als Erfolg).
  Anlegen des Platzes, Entfernen, ein anderes Modell und Weltleeren vergessen die Karte; F5 erhält sie."
  (let [p (part-number entity part)
        s (entity-program-map-slot slot)
        cs (entity-program-map-space options)]
    (if (or (not p) (not s))
        (do (reject "Würfel-Programmkarte: Teil und Platz 3 (:cube) oder 4 (:cube2)") false)
        (not= (type path) :string)
        (do (reject "Würfel-Programmkarte: ein Bildpfad") false)
        (= path "")
        (do (reject "Würfel-Programmkarte: ein Bildpfad; zum Zurücknehmen clear-entity-program-map") false)
        (= cs nil)
        (do (reject "Würfel-Programmkarte: :color-space :numeric oder :color; anderer Samplerzustand kommt vom Modell")
            false)
        (let [status (c.engine_set_entity_program_map entity p s path cs)]
          (if (= status 1) :ready (if (= status 2) :pending false))))))

(fn clear-entity-program-map [entity part slot]
  "Nimmt die Würfel-Programmkarte eines Materialteils (Nummer ab 1 oder Materialname) zurück; ohne Teil alle
  Teile, ohne Platz beide (3 und 4). Danach gilt wieder die Angabe des Modells; der andere Platz bleibt stehen.
  Liefert true oder false (ungültiges Ziel)."
  (let [p (if (= part nil) 0 (part-number entity part))
        s (if (= slot nil) 0 (entity-program-map-slot slot))]
    (if (or (not p) (not s))
        (do (reject "Würfel-Programmkarte: unbekannter Teil oder Platz 3 (:cube) oder 4 (:cube2)") false)
        (c.engine_clear_entity_program_map entity p s))))

(fn entity-program-map [entity part slot]
  "Der Pfad, den das Skript für den Würfel slot (3 oder 4) dieses Teils gesetzt hat, wie es ihn schrieb; nil,
  wenn keine Karte gesetzt oder das Ziel ungültig ist."
  (let [p (part-number entity part)
        s (entity-program-map-slot slot)]
    (when (and p s)
      (let [name (text (c.engine_entity_program_map entity p s))]
        (when (not= name "") name)))))

(fn entity-program-maps [entity]
  "Alle gesetzten Würfel-Programmkarten dieser Entity als Liste [teil platz pfad]; leer ohne Angabe. Für
  Spielstände und Abzüge."
  (let [model (text (c.engine_entity_model entity))
        parts (if (= model "") 0 (c.engine_model_part_count model))
        result []]
    (for [part 1 parts]
      (for [slot 3 4]
        (let [path (entity-program-map entity part slot)]
          (when path (table.insert result [part slot path])))))
    result))

(fn set-model-uv-inputs [path enabled]
  "Vor dem Laden: _UV_COLOR und _UV_NORMAL des Modells werden unverändert die Eingaben :color und :normal seiner
  UV-Programme (Vorgabe aus). enabled als Tabelle {:color-normal true :attributes true}; :attributes liest die
  rohen glTF-Attribute _MP_0.._MP_3 (VEC4) unverändert als [:attribute k :to r] der Eckpunktprogramme einer
  Materialregel. Liefert true oder false (ein geladenes Modell mit anderer Angabe lehnt ab)."
  (if (= (type enabled) :table)
      (do
        (var unknown nil)
        (each [key (pairs enabled)] (when (not (or (= key :color-normal) (= key :attributes))) (set unknown key)))
        (if unknown
            (do (reject (.. "set-model-uv-inputs: unbekannte Angabe " (tostring unknown) " (:color-normal :attributes)"))
                false)
            (c.engine_set_model_uv_input_mode path (+ (if enabled.color-normal 1 0) (if enabled.attributes 2 0)))))
      (c.engine_set_model_uv_inputs path (not (not enabled)))))

{: uv-program : set-model-uv-program : evaluate-uv-program : set-material-clock : set-model-uv-inputs
 : set-model-dependent-map : set-entity-material-clock : entity-material-clock : entity-material-clock-routes
 : set-entity-material-params : clear-entity-material-params : entity-material-param : entity-material-params
 : set-model-material-params : model-material-param
 : set-entity-material-extra : clear-entity-material-extra : entity-material-extra : entity-material-extras
 : set-entity-program-map : clear-entity-program-map : entity-program-map : entity-program-maps
 : evaluate-material-program-grid : evaluate-recipe-grid : advance-material-grid : publish-material-grid
 :remove-material-grid (fn [job] (when (whole? job 1 2147483647) (c.engine_remove_material_grid job)))
 : material-program : evaluate-material-program : set-model-material-program : set-model-program-map
 :retain-uv-program c.engine_retain_uv_program
 :drop-uv-program c.engine_drop_uv_program
 :remove-uv-program c.engine_remove_uv_program
 :remove-material-program c.engine_remove_uv_program
 :uv-program-count c.engine_uv_program_count
 :material-clock (fn [clock] "Wert der Materialuhr oder nil." (clock-or-nil (c.engine_material_clock clock)))
 :material-clock-rate (fn [clock] "Rate der Materialuhr oder nil." (clock-or-nil (c.engine_material_clock_rate clock)))}
