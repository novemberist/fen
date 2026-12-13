;; Der Knotenkatalog des Materialgraphen, ohne Engine. Ein Katalog für alles: Ob ein Knoten live rechnet oder ein
;; gebackenes Bild ist, sieht der Nutzer nur als Zeichen am Knoten; es folgt aus :class, dem Feld bake und den Quellen.
;;
;;   :class :image  nur als Bild (Bildknoten, für den Nutzer „gebacken“): Holz, Marmor, Simplex, bump. Das Bild ist ein
;;                  Bildname recipe:1;… aus dem Rezept des Knotens; gelesen wird es wie eine Datei (sample)
;;          :live   rechnet im Materialprogramm; mit :kernel true kann die Art außerdem in ein Bild (Rezeptart im
;;                  Kern): Rauschen, Muster, Rampe, Rechnen mit Rezeptart. Feld bake=true macht sie zum eigenen Bild
;;          :vertex nur am Eckpunkt-Ausgang (Eingang offset der Oberfläche: wind)
;;   :group         Gruppe im Hinzufügen-Menü (GROUPS, Reihenfolge wie dort); Katalogfolge innerhalb der Gruppe
;;   :inputs        Eingänge mit Kabel; :field nennt das Feld, das der freie Eingang trägt; :coordinate (vector, scale):
;;                  wo gelesen wird (live, auch an einem Bildknoten; im Rezept eines anderen Bildes kein Kabel)
;;   :outputs       Ausgänge (Vorgabe ein Ausgang "out"); mit mehreren nennt ein Kabel seinen Ausgang
;;                  (`wire tc.uv m.vector`, outputs-of, output-of)
;;   :fields        Felder der Zeile; Art :number, :int, :list (ganze Zahlen), :vec (drei Zahlen), :choice, :path, :color,
;;                  :word (Name eines Parameters), :bool (true oder false);
;;                  :row zeigt das Feld am Knoten, ohne :row steht es nur im Inspektor
;; Wertebereiche wie im Rezeptvertrag; `validate` prüft sie beim Laden.

(fn num [name default low high step row]
  {: name :type :number : default :min low :max high :step (or step 0.01) :row (not= row false)})
(fn int [name default low high row]
  {: name :type :int : default :min low :max high :step 1 :row (not= row false)})
(fn period [default]
  "Perioden je Achse; so viele Zahlen wie die Vorgabe (Rauschen und Holz drei, Muster zwei)."
  {:name "period" :type :list :count (length default) : default :min 1 :max 128 :whole true :row true})

;; Gemeinsame Felder der Rausch- und Musterknoten.
;; Feld bake (wie Unreals Static Switch: ändert die Struktur) an jeder Art mit Rezeptart außer constant; true macht
;; den Knoten zum eigenen Bild. Ohne das Feld bleibt jede Datei bytegleich (Vorgabe false, nicht geschrieben).
(local BAKE {:name "bake" :type :bool :default false :row false})
(fn with-bake [fields]
  (table.insert fields BAKE)
  fields)
;; Startwert: an jeder Art, deren Muster am Namen des Knotens hängt. Ohne Vorgabe: Fehlt das Feld, gilt der
;; Startwert des Namens (material_graph.seed-of); eine Zahl hier gälte für alle Knoten ohne Feld.
(local SEED {:name "seed" :type :int :min 0 :max 16777215 :step 1 :row false})
;; Koordinate eines Knotens, der eine Kachel liest (Rauschen, Muster, Holz, Marmor, Simplex): vector (ohne Kabel die
;; UV) mal scale (Feld und Eingang), wie Unitys Scale.
(local COORDINATE-INPUTS [{:id "vector" :coordinate true} {:id "scale" :field "scale" :coordinate true}])

(fn noise-fields []
  [(period [4 4 4]) (int "octaves" 1 1 8) (num "gain" 0.5 0 1) (num "warp" 0 -4 4)
   {:name "mode" :type :choice :choices ["fbm" "ridged" "turbulence"] :default "fbm"}])

;; Musterknoten: je Art nur die Felder, die der Kern liest (warp und die dritte Periode wirkten in keinem Muster,
;; jitter/vary/bevel nicht bei Schachbrett und Streifen); period zwei Zahlen. Alle sieben Arten haben
;; wie das Rauschen den Eingang vector (ohne Kabel die UV) und scale als Feld und Eingang.
(local PATTERN-FIELDS
  {"brick" ["period" "gap" "bevel" "jitter" "vary" "offset"] "tile" ["period" "gap" "bevel" "jitter" "vary"]
   "hex" ["period" "gap" "bevel" "jitter" "vary"] "checker" ["period"] "stripes" ["period" "gap"]
   "dots" ["period" "gap" "bevel"] "radial" ["bevel"]})
(fn pattern-field [name]
  (case name
    "period" (period [8 8])
    "gap" (num "gap" 0.04 0 0.49)
    "bevel" (num "bevel" 0.08 0 0.5)
    "jitter" (num "jitter" 0 0 1)
    "vary" (num "vary" 0.15 0 1)
    "offset" (num "offset" 0.5 0 1)))
(fn pattern-fields [kind]
  (let [fields (icollect [_ name (ipairs (. PATTERN-FIELDS kind))] (pattern-field name))]
    (table.insert fields (num "scale" 1 0 1000 0.01))
    (when (not= kind "radial") (table.insert fields SEED))
    (with-bake fields)))

;; Holzblock je Rezept: Reihenfolge und Vorgaben wie wood-fields in texture_transfer.fnl (Prüfung vergleicht beide).
(local WOOD [["late" 0.3 1] ["soft" 0.5 1] ["pith" 16 64] ["sweep" 2 16] ["heart" 0 128] ["rays" 0.3 1] ["ray-size" 0.3 4]
             ["knots" 0 1] ["knot-size" 2 16] ["dead" 0.3 1] ["holes" 0.2 1] ["cracks" 0 1] ["weather" 0 1]
             ["eccentric" 0.1 1] ["bark" 0.06 1] ["growth" 1 16] ["decay" 0 1] ["edge" 0 1] ["checks" 0 1]])
(fn wood-fields [cuts]
  (let [fields [(period [8 1 4]) (int "octaves" 3 1 8) (num "warp" 0.3 -4 4) (num "jitter" 0.5 0 1)
                {:name "channel" :type :choice :default "tone"
                 :choices ["tone" "density" "zone" "ray" "knot" "crack" "fiber" "height" "rot"]}]]
    (when cuts (table.insert fields {:name "cut" :type :choice :choices ["flat" "quarter"] :default "flat"}))
    (each [_ [name default high] (ipairs WOOD)]
      (table.insert fields (num name default 0 high 0.01 false)))
    (table.insert fields (num "scale" 1 0 1000 0.01))
    fields))

;; Drei Zahlen mit Komma (Mapping: Ort, Drehung in Grad, Größe).
(fn vec [name default low high step]
  {:name name :type :vec :count 3 :default default :min low :max high :step (or step 0.01) :row true})

;; Rauschknoten: Eingang vector (ohne Kabel die UV, mit dimensions=3d der Objektraum), Feld und Eingang
;; scale (eine Einheit des Eingangs mal scale ist eine Kachel, wie Unitys Scale) und Feld dimensions wie in Blender.
;; Live rechnen sie immer (Operation 58); bake=true und Decals machen sie zum Bild (eine 2D-Kachel: dimensions=3d geht
;; dort nicht). Simplex hat keine Live-Fassung und ist immer ein Bild (ohne dimensions).
(fn noise-live-fields []
  (let [fields (noise-fields)]
    (table.insert fields (num "scale" 1 0 1000 0.01))
    (table.insert fields {:name "dimensions" :type :choice :choices ["2d" "3d"] :default "2d"})
    (table.insert fields SEED)
    (with-bake fields)))
(fn noise [kind]
  (if (= kind "simplex")
      (let [fields (noise-fields)]
        (table.insert fields (num "scale" 1 0 1000 0.01))
        (table.insert fields SEED)
        {: kind :group :noise :class :image :inputs COORDINATE-INPUTS : fields})
      {: kind :group :noise :class :live :kernel true :inputs COORDINATE-INPUTS :fields (noise-live-fields)}))
(fn pattern [kind]
  {: kind :group :pattern :class :live :kernel true :inputs COORDINATE-INPUTS :fields (pattern-fields kind)
   :outputs [{:id "out"} {:id "mortar"} {:id "cell"}]})
(fn pair [a b] [{:id a :field a} {:id b :field b}])
(fn pair-fields [a b low high] [(num a 0 low high) (num b 0 low high)])
;; Rechnen mit zwei Eingängen; :bake nennt die Art im Rezeptkern, :op die Anweisung im Programm. Im Bild rechnet der
;; Kern nur mit Werten 0..1 (Rezeptvertrag); darum sind die Felder der Arten mit
;; Rezeptart so begrenzt. Live gilt bei den übrigen der weitere Bereich.
(fn math2 [kind op bake]
  {: kind :group :math :class :live :kernel (not= nil bake) : op : bake :inputs (pair "a" "b")
   :fields (let [fields (pair-fields "a" "b" (if bake 0 -16) (if bake 1 16))] (if bake (with-bake fields) fields))})
(fn math1 [kind op]
  {: kind :group :math :class :live : op :inputs [{:id "a" :field "a"}] :fields [(num "a" 0 -16 16)]})

(local NODES
  [(noise "value") (noise "perlin") (noise "simplex") (noise "worley") (noise "f2") (noise "difference") (noise "edge")
   (pattern "brick") (pattern "tile") (pattern "hex") (pattern "checker") (pattern "stripes") (pattern "dots")
   (pattern "radial")
   ;; Holz und Marmor: nur als Bild, gelesen an vector · scale wie das Rauschen.
   {:kind "wood" :group :wood :class :image :inputs COORDINATE-INPUTS
    :fields [(period [8 4 4]) (int "octaves" 1 1 8) (num "warp" 0.35 -4 4) (num "scale" 1 0 1000 0.01) SEED]}
   {:kind "marble" :group :wood :class :image :inputs COORDINATE-INPUTS
    :fields [(period [3 2 4]) (int "octaves" 1 1 8) (num "warp" 0.5 -4 4) (num "scale" 1 0 1000 0.01) SEED]}
   {:kind "wood-grain" :group :wood :class :image :inputs COORDINATE-INPUTS :fields (wood-fields true)}
   {:kind "wood-end" :group :wood :class :image :inputs COORDINATE-INPUTS :fields (wood-fields false)}
   ;; Karten aus einer Eingabe. Interpolation und Farbraum der Rampe rechnet der Rezeptkern (Felder 708, 709 des
   ;; Arbeitsbereichs) wie die Live-Fassung (Operation 59, an einer Farbe gilt Rot).
   ;; Live immer; mit bake=true (und in Decals) ein Farbbild aus der Quelle von in, die ins Bild passen muss.
   {:kind "ramp" :group :color :class :live :kernel true :color true :inputs [{:id "in"}]
    :fields [{:name "stops" :type :stops :default [0 0 0 0 1 1 1 1]}
             {:name "interpolation" :type :choice :choices ["linear" "constant" "ease"] :default "linear"}
             {:name "space" :type :choice :choices ["rgb" "hsv"] :default "rgb"}
             BAKE]}
   ;; Höhe zu Normalen: ein Normalenbild aus der Quelle von height (ohne Umgebungsverdeckung).
   {:kind "bump" :group :vector :class :image :normal true :inputs [{:id "height"}]
    :fields [(num "strength" 4 0 128 0.1)]}
   ;; In beiden Welten
   ;; Texturkoordinate nach Blender (UV, zweite UV-Menge, Normale, Ansicht, Objekt, Welt); Normale ist die der Welt
   ;; (wie Unreal VertexNormalWS), Objekt der Ort im Raum des Modells vor Haut und Matrix (Blender Object), Welt der
   ;; Weltort (Unreal Absolute World Position). Erste der Eingaben im Menü.
   {:kind "texcoord" :group :input :class :live :inputs [] :fields []
    :outputs [{:id "uv"} {:id "uv2"} {:id "normal"} {:id "view"} {:id "object"} {:id "world"}]}
   {:kind "constant" :group :input :class :live :kernel true :inputs [] :fields [(num "value" 0.5 0 1)]}
   {:kind "mix" :group :math :class :live :kernel true :inputs [{:id "a" :field "a"} {:id "b" :field "b"} {:id "mask" :field "value"}]
    :fields [(num "a" 0 0 1) (num "b" 1 0 1) (num "value" 0.5 0 1) BAKE]}
   {:kind "curve" :group :math :class :live :kernel true :inputs [{:id "a" :field "a"}]
    :fields [(num "a" 0.5 0 1) (num "low" 0 0 1) (num "high" 1 0 1) BAKE]}
   (math2 "add" :add 24) (math2 "subtract" :sub 25) (math2 "multiply" :mul 17) (math2 "minimum" :min 26) (math2 "maximum" :max 27)
   (math2 "divide" :div) (math2 "dot3" :dot3) (math2 "dot4" :dot4) (math2 "cross" :cross)
   (math1 "frac" :frac) (math1 "floor" :floor) (math1 "abs" :abs) (math1 "sin" :sin) (math1 "cos" :cos)
   (math1 "saturate" :saturate) (math1 "normalize" :normalize) (math1 "to-linear" :to-linear)
   {:kind "select" :group :math :class :live :op :select :inputs [{:id "test" :field "test"} {:id "a" :field "a"} {:id "b" :field "b"}]
    :fields [(num "test" 0 -16 16) (num "a" 0 -16 16) (num "b" 0 -16 16)]}
   ;; Eingaben, die vom Bild abhängen
   {:kind "time" :group :input :class :live :inputs [] :fields [(num "speed" 1 -16 16) (int "clock" 15 0 15 false)]}
   {:kind "uv" :group :input :class :live :inputs [] :fields [(int "set" 0 0 2 false)]}
   {:kind "view" :group :input :class :live :inputs [] :fields []}
   {:kind "normal" :group :input :class :live :inputs [] :fields []}
   {:kind "base-color" :group :input :class :live :inputs [] :fields []}
;; Parameter (Unreal ScalarParameter/VectorParameter): ein Name und eine Vorgabe. Eine
   ;; Zeile `param name=wert` (Kindmaterial, Material Instance) und die Komponente param an der Entity ändern den Wert;
   ;; den Vierer 0..3 vergibt der Übersetzer nach den Namen. Eine Zahl liefert (v, v, v, 1), eine Farbe (r, g, b, 1).
   {:kind "param" :group :input :class :live :param :number :inputs []
    :fields [{:name "name" :type :word :default "value" :row false} (num "value" 0 -16 16 0.01 false)]}
   {:kind "param-color" :group :input :class :live :param :color :inputs []
    :fields [{:name "name" :type :word :default "color" :row false}
             {:name "color" :type :color :default [1 1 1] :row false}]}
   ;; Schalter beim Übersetzen (Unreal StaticSwitchParameter, Unity Boolean Keyword, Godot Schalter des
   ;; StandardMaterial3D): Die Stellung steht fest, sobald übersetzt wird; Kabel aus dem Schalter kommen aus dem
   ;; gewählten Eingang, Knoten, die nur der andere liest, fallen weg. Die Zeile `param <name>=true|false` (Instanz,
   ;; Kindmaterial) legt ihn um, sonst gilt value. Nur im Material; er wirkt nur eingebettet (material_groups).
   {:kind "switch" :group :input :class :live :embed-only true :inputs [{:id "true"} {:id "false"}]
    :fields [{:name "name" :type :word :default "switch" :row false}
             {:name "value" :type :bool :default false :row false}]}
   ;; Eckpunkt-Ausgang (Unreal World Position Offset mit SimpleGrassWind): Wiegen im Wind, nur am Eingang
   ;; offset der Oberfläche. Der Fuß der Entity steht, die Spitze neigt sich um amount mal ihre Höhe (Bäume 0,1 bis
   ;; 0,3; als Bewuchs wie ein Halm, Gras 1). Die Formel ist die der Engine (mesh.vert), Wind und Böen der Welt.
   {:kind "wind" :group :vector :class :vertex :inputs [] :fields [(num "amount" 0.25 0 4)]}
   {:kind "color" :group :input :class :live :inputs [] :fields [{:name "color" :type :color :default [1 1 1] :row true}]}
   {:kind "split" :group :vector :class :live :inputs [{:id "in"}]
    :fields [{:name "channel" :type :choice :choices ["x" "y" "z" "w"] :default "x"}]}
   {:kind "combine" :group :vector :class :live :inputs [{:id "x" :field "x"} {:id "y" :field "y"} {:id "z" :field "z"} {:id "w" :field "w"}]
    :fields [(num "x" 0 -16 16) (num "y" 0 -16 16) (num "z" 0 -16 16) (num "w" 1 -16 16)]}
   ;; Mehrere Ausgänge: Mapping, Trennen und Zusammenführen; die Texturkoordinate steht oben bei den Eingaben.
   {:kind "mapping" :group :vector :class :live :inputs [{:id "vector"}]
    :fields [(vec "location" [0 0 0] -64 64) (vec "rotation" [0 0 0] -360 360 1) (vec "scale" [1 1 1] -64 64)]}
   {:kind "separate-rgb" :group :color :class :live :inputs [{:id "color"}] :fields []
    :outputs [{:id "r"} {:id "g"} {:id "b"}]}
   {:kind "combine-rgb" :group :color :class :live :inputs [{:id "r" :field "r"} {:id "g" :field "g"} {:id "b" :field "b"}]
    :fields [(num "r" 0 0 1) (num "g" 0 0 1) (num "b" 0 0 1)]}
   {:kind "separate-hsv" :group :color :class :live :inputs [{:id "color"}] :fields []
    :outputs [{:id "h"} {:id "s"} {:id "v"}]}
   {:kind "combine-hsv" :group :color :class :live :inputs [{:id "h" :field "h"} {:id "s" :field "s"} {:id "v" :field "v"}]
    :fields [(num "h" 0 0 1) (num "s" 0 0 1) (num "v" 1 0 1)]}
   {:kind "separate-xyz" :group :vector :class :live :inputs [{:id "vector"}] :fields []
    :outputs [{:id "x"} {:id "y"} {:id "z"}]}
   {:kind "combine-xyz" :group :vector :class :live :inputs [{:id "x" :field "x"} {:id "y" :field "y"} {:id "z" :field "z"}]
    :fields [(num "x" 0 -16 16) (num "y" 0 -16 16) (num "z" 0 -16 16)]}
   ;; space: Farbe (sRGB, Vorgabe), Zahlen (Masken; Unreal „Sampler Type“ Linear) oder Normale (Zahlen,
   ;; entpackt auf −1..1 wie Unreals Sampler Type Normal und Godots NormalMap). name: das Bild als Parameter;
   ;; ein Kindmaterial setzt es mit `param <name>=<pfad>` (Unreal TextureSampleParameter2D, Godot uniform sampler2D).
   ;; Eingang image: ein Kabel aus einem Knoten texture; dann gelten Pfad, Farbraum und Name des texture, die
   ;; Felder hier nicht (material_groups setzt sie beim Einbetten ein).
   {:kind "sample" :group :texture :class :live :inputs [{:id "uv"} {:id "image"}]
    :fields [{:name "path" :type :path :default "" :row false}
             {:name "space" :type :choice :choices ["color" "numeric" "normal"] :default "color" :row false}
             {:name "name" :type :word :default "" :row false}]}
   ;; Dreiplanar: space wie bei sample; mit normal eine Normalenkarte, je Projektion über die Ableitungsbasis, als
   ;; Normale in der Welt (Unity Triplanar Type Normal, Unreal WorldAlignedNormal).
   {:kind "triplanar" :group :texture :class :live
    :inputs [{:id "position"} {:id "normal"} {:id "scale" :field "scale"} {:id "blend" :field "blend"}
             {:id "factor" :field "factor"}]
    :outputs [{:id "color"}]
    :fields [{:name "path" :type :path :default "" :row false}
             {:name "space" :type :choice :choices ["color" "numeric" "normal"] :default "color" :row false}
             {:name "path-b" :type :path :default "" :optional true :row false}
             (num "scale" 1 -64 64) (num "blend" 4 1 32) (num "factor" 0.5 0 1)]}
   ;; Bild als Kabel (Unreal TextureObject, Unity Texture 2D Asset, Godot Texture-Parameter): dieselben Felder
   ;; wie sample, ein Ausgang der Art Bild. Er geht nur in den Eingang image von sample oder in einen Eingang
   ;; `type=image` einer Knotengruppe; name macht ihn zum Bildparameter des Materials (wie sample name=). Er wirkt nur
   ;; eingebettet (material_groups.compile); material_graph.compile allein weist ihn ab wie einen Aufruf.
   {:kind "texture" :group :texture :class :live :inputs [] :embed-only true
    :fields [{:name "path" :type :path :default "" :row false}
             {:name "space" :type :choice :choices ["color" "numeric" "normal"] :default "color" :row false}
             {:name "name" :type :word :default "" :row false}]}])

;; Rechenknoten ohne neue Operation: Katalog und Übersetzung in eigenen Dateien, hier nur eingehängt.
(each [_ spec (ipairs (. (require :material_nodes_math) :NODES))] (table.insert NODES spec))

;; Knotengruppen: `group-input` und `group-output` gehören in eine `.nodegroup`, `nodegroup` ist der Aufruf im Material. Die drei stehen nur in by-kind, nicht in NODES: Das
;; Hinzufügen-Menü und die Katalogprobe fahren die Arten eines Materials, keine Gruppen. Freie Felder und Anschlüsse
;; des Aufrufs prüft erst das Einbetten; der Leser lässt sie zu, `compile` weist den uneingebetteten Aufruf ab.
(local GROUP-NODES
  [{:kind "group-input" :group :input :class :live :inputs [{:id "default"}]
    :fields [{:name "type" :type :choice :choices ["number" "color" "vector" "image"] :default "number" :row false}
             {:name "default" :type :input-default :row false}
             {:name "min" :type :number :min -1000000 :max 1000000 :step 0.01 :row false}
             {:name "max" :type :number :min -1000000 :max 1000000 :step 0.01 :row false}]}
   ;; Ein Ausgang hat keinen Ausgang; `:outputs []` (nicht nil) sagt das den Kabelprüfungen.
   {:kind "group-output" :group :input :class :live :inputs [{:id "value"}] :outputs [] :fields []}
   {:kind "nodegroup" :group :input :class :live :inputs [] :free-ports true :free-fields true :embed-only true
    :fields [{:name "path" :type :path :default "" :row false}]}])

(local by-kind (let [result {}]
                 (each [_ node (ipairs NODES)] (tset result node.kind node))
                 (each [_ node (ipairs GROUP-NODES)] (tset result node.kind node))
                 result))

;; Gruppen des Hinzufügen-Menüs in ihrer Folge (wie Blender: Eingabe, Textur, Farbe, Vektor, Rechnen; die Texturen der
;; Engine stehen nach Art getrennt).
(local GROUPS [:input :texture :noise :pattern :wood :color :vector :math :effect])

(local DEFAULT-OUTPUTS [{:id "out"}])

;; Knoten „Karten“: reservierter Name maps, keine Zeile node und nicht im Katalog (by-kind); je Kanal der
;; Teilkarten ein Ausgang (Übersetzung: material_graph_maps.fnl).
(local MAPS-OUTPUTS [{:id "color"} {:id "alpha"} {:id "normal"} {:id "occlusion"} {:id "rough"} {:id "metal"}
                     {:id "emission"}])

(fn outputs-of [kind]
  "Die Ausgänge einer Art; ohne Angabe einer namens out."
  (let [node (. by-kind kind)]
    (if (= kind "maps") MAPS-OUTPUTS
        (or (and node node.outputs) DEFAULT-OUTPUTS))))

(fn output-of [kind id]
  "Der Ausgang id einer Art; nil (Vorgabe) ist der erste."
  (let [list (outputs-of kind)]
    (if (= id nil) (. list 1)
        (accumulate [found nil _ port (ipairs list) &until found]
          (when (= port.id id) port)))))

(fn in-group [group]
  "Die Arten einer Gruppe in der Folge des Katalogs."
  (icollect [_ node (ipairs NODES)] (when (= node.group group) node)))


;; Die Eingänge des Oberflächenknotens, die ein Kabel nehmen, und der Ausgang des Programms dazu (Rauheit, Metall,
;; Deckkraft und Maske über surface; ein Bildknoten wird dort wie eine Datei gelesen).
(local SURFACE-WIRES {"base" {:live :albedo}
                      "emission" {:live :emission}
                      "rough" {:live :surface}
                      "metal" {:live :surface}
                      "normal" {:live :normal}
                      "opacity" {:live :surface}
                      "mask" {:live :surface}
                      ;; Eckpunkt-Ausgang (Unreal World Position Offset); nur der Knoten wind.
                      "offset" {:vertex :sway}})

(fn field-of [kind name]
  (let [node (. by-kind kind)]
    (when node
      (accumulate [found nil _ field (ipairs node.fields) &until found]
        (when (= field.name name) field)))))

(fn input-of [kind id]
  (let [node (. by-kind kind)]
    (when node
      (accumulate [found nil _ port (ipairs node.inputs) &until found]
        (when (= port.id id) port)))))

;; Knotengruppen: Ein Aufruf trägt freie Felder (die Eingänge) und freie Anschlüsse (Ausgänge heißen wie die
;; group-output der Gruppe), bis das Einbetten sie prüft.
(fn free-fields? [kind]
  "Ob die Art freie Felder trägt (der Aufruf einer Knotengruppe: seine Felder heißen wie ihre Eingänge)."
  (let [node (. by-kind kind)] (and node (= true node.free-fields))))

(fn free-ports? [kind]
  "Ob die Art freie Anschlüsse trägt (der Aufruf einer Knotengruppe: ihre group-input und group-output)."
  (let [node (. by-kind kind)] (and node (= true node.free-ports))))

;; Bildnamen aus Rezepten (recipe:1;…) schreibt nur der Übersetzer.
;; In einer Datei ist das Präfix in jedem Pfadfeld eine Meldung (material_text.fnl fragt dieselbe Stelle): Ein
;; gebackenes Bild schreibt man als Knoten, nicht als Name (keine unsichtbaren Sonderwege).
(fn image-name? [text]
  "Ob text ein Bildname aus einem Rezept ist (Präfix recipe:)."
  (and (= (type text) :string) (= (text:sub 1 7) "recipe:")))
(local RESERVED-NAME "recipe: ist der Engine vorbehalten (Bilder aus Rezepten); ein gebackenes Bild ist ein Knoten")

(fn choice? [field text]
  (accumulate [found false _ choice (ipairs field.choices) &until found] (= choice text)))

(fn field-problem [field value kind]
  "Der Grund, warum ein Wert (schon gedeutet: Zahl, Liste, Text) nicht ins Feld passt, sonst nil."
  (case field.type
    :number (if (not= (type value) :number) "erwartet eine Zahl"
                (or (< value field.min) (> value field.max)) (.. "erwartet " field.min " bis " field.max))
    :int (if (or (not= (type value) :number) (not= value (math.floor value))) "erwartet eine ganze Zahl"
             (or (< value field.min) (> value field.max)) (.. "erwartet " field.min " bis " field.max))
    :color (when (or (not= (type value) :table) (< (length value) 3)) "erwartet drei Zahlen mit Komma")
    :choice (when (not (and (= (type value) :string) (choice? field value)))
              (.. "erwartet " (table.concat field.choices ", ")))
    :path (if (not= (type value) :string) "erwartet einen Pfad"
              (image-name? value) RESERVED-NAME)
    :bool (when (not= (type value) :boolean) "erwartet true oder false")
    :word (when (not (and (= (type value) :string) (value:find "^[%a_][%w_-]*$") (<= (length value) 32)))
            "erwartet einen Namen aus Buchstaben, Ziffern, _ und - (höchstens 32 Zeichen)")
    :vec (if (or (not= (type value) :table) (not= (length value) 3)) "erwartet 3 Zahlen mit Komma"
             (accumulate [problem nil _ item (ipairs value) &until problem]
               (when (or (not= (type item) :number) (< item field.min) (> item field.max))
                 (.. "erwartet Zahlen von " field.min " bis " field.max))))
    :list (if (or (not= (type value) :table) (not= (length value) field.count)) (.. "erwartet " field.count " Zahlen mit Komma")
              (accumulate [problem nil _ item (ipairs value) &until problem]
                (when (or (not= item (math.floor item)) (< item field.min) (> item field.max))
                  (.. "erwartet ganze Zahlen von " field.min " bis " field.max))))
    ;; Vorgabe eines Gruppeneingangs: eine Zahl (number) oder drei Zahlen (color, vector); ein Bild hat keine.
    :input-default (if (= (type value) :number) nil
                       (and (= (type value) :table) (= (length value) 3)
                            (accumulate [ok true _ item (ipairs value) &until (not ok)] (= (type item) :number)))
                       nil
                       "erwartet eine Zahl oder drei Zahlen mit Komma")
    :stops (let [count (and (= (type value) :table) (/ (length value) 4))]
             (if (or (not count) (not= count (math.floor count)) (< count 2) (> count 8))
                 "erwartet 2 bis 8 Punkte zu je Wert, Rot, Grün, Blau"
                 (or (not= (. value 1) 0) (not= (. value (+ 1 (* 4 (- count 1)))) 1))
                 "der erste Punkt steht bei 0, der letzte bei 1"
                 (do
                   (var problem nil)
                   (for [index 2 count]
                     (when (<= (. value (+ 1 (* 4 (- index 1)))) (. value (+ 1 (* 4 (- index 2)))))
                       (set problem "die Werte der Punkte steigen streng")))
                   problem)))
    _ nil))

(fn period-steps [kind count]
  "Raster je Achse der Perioden im Inspektor: 1, auf Achsen, die gerade sein müssen
  (pattern-problem), 2; so bleibt ein gezogener oder mit Pfeiltasten geänderter Wert gültig."
  (fcollect [axis 1 count]
    (if (or (and (= axis 2) (or (= kind "brick") (= kind "hex") (= kind "checker")))
            (and (= axis 1) (= kind "checker")))
        2 1)))

(fn pattern-problem [kind period]
  "Ziegel und Sechsecke brauchen eine gerade Zeilenzahl, das Schachbrett gerade Zellen je Achse (Rezeptvertrag)."
  (if (and (or (= kind "brick") (= kind "hex") (= kind "checker")) (not= 0 (% (. period 2) 2)))
      "period: die zweite Zahl muss gerade sein"
      (and (= kind "checker") (not= 0 (% (. period 1) 2)))
      "period: die erste Zahl muss gerade sein"))

;; Shading-Modelle (Unreal „Shading Model“, Blender die Wahl des BSDF): das Feld
;; `surface shading=…` wählt eins; es liest nur seine Eingänge (Zeile → Felder, :all alle Felder der Zeile). Die Zeile des
;; Zusatzes heißt wie das Modell. Ohne Feld erbt das Modell (Elternmaterial, sonst glb), die Werte der Zusätze wirken.
(local LIT {"surface" :all "specular" :all})
(fn with-lit [line]
  (let [reads {}]
    (each [key value (pairs LIT)] (tset reads key value))
    (when line (tset reads line :all))
    reads))
(local SHADING
  [{:id "standard" :reads (with-lit nil)}
   {:id "unlit" :reads {"surface" {"base" true}}}
   {:id "scatter" :reads (with-lit "scatter")}
   {:id "coat" :reads (with-lit "coat")}
   {:id "sheen" :reads (with-lit "sheen")}
   {:id "grain" :reads (with-lit "grain")}])
;; Die Zeilen der Zusätze, je eine für ein Modell.
(local SHADING-ADDITIONS ["scatter" "coat" "sheen" "grain"])

(fn shading-of [id]
  (accumulate [found nil _ model (ipairs SHADING) &until found] (when (= model.id id) model)))

(fn shading-ids []
  (icollect [_ model (ipairs SHADING)] model.id))

(fn shading-reads? [id line field]
  "Ob das Modell id das Feld field der Zeile line liest (Eingänge außerhalb der Oberfläche liest jedes Modell)."
  (let [model (shading-of id)
        known (or (. LIT line) (= line "scatter") (= line "coat") (= line "sheen") (= line "grain"))]
    (if (not (and model known)) true
        ;; Deckkraft, Maske und Schwelle liest jedes Modell, auch unbeleuchtet; sie hängen an der Mischart.
        (and (= line "surface") (or (= field "opacity") (= field "mask") (= field "cutoff"))) true
        (let [reads (. model.reads line)]
          (or (= reads :all) (and (= (type reads) :table) (= true (. reads field))))))))

(fn shading-guess [value]
  "Das Modell, das ohne Feld gilt, aus den wirksamen Werten (value line field → Wert): der erste Zusatz mit Stärke,
  sonst standard. So zeigt der Editor das Modell einer alten Datei oder der glb."
  (let [positive (fn [x] (and (= (type x) :number) (> x 0)))
        lit (fn [list] (and (= (type list) :table) (accumulate [any false _ x (ipairs list)] (or any (positive x)))))]
    (if (positive (value "scatter" "amount")) "scatter"
        (positive (value "coat" "strength")) "coat"
        (lit (value "sheen" "color")) "sheen"
        (positive (value "grain" "strength")) "grain"
        "standard")))

;; Mischarten (Unreal „Blend Mode“): das Feld `surface blend=…`. Deckend liest weder
;; Deckkraft noch Maske, ausgestanzt die Maske samt Schwelle (cutoff), gerastert (deckend, Deckkraft als
;; Anteil eines festen 4×4-Rasters), durchsichtig, addierend und multiply-add die Deckkraft; multiply, multiply2 und
;; screen lesen nichts davon (Stärke über die Farbe). Ohne Feld erbt die Mischart (Elternmaterial, sonst glb). :engine
;; ist die Mischart von set-model-blend; masked und dither setzen dazu die Schwelle (materials.fnl, apply-blend).
(local BLEND
  [{:id "opaque" :reads {} :engine :opaque}
   {:id "masked" :reads {"mask" true "cutoff" true} :engine :opaque}
   {:id "dither" :reads {"opacity" true} :engine :opaque}
   {:id "translucent" :reads {"opacity" true} :engine :alpha}
   {:id "additive" :reads {"opacity" true} :engine :add}
   {:id "multiply" :reads {} :engine :multiply}
   {:id "multiply2" :reads {} :engine :multiply2}
   {:id "multiply-add" :reads {"opacity" true} :engine :multiply-add}
   {:id "screen" :reads {} :engine :screen}])
(local BLEND-FIELDS {"opacity" true "mask" true "cutoff" true})

(fn blend-of [id]
  (accumulate [found nil _ mode (ipairs BLEND) &until found] (when (= mode.id id) mode)))

(fn blend-ids []
  (icollect [_ mode (ipairs BLEND)] mode.id))

(fn blend-reads? [id line field]
  "Ob die Mischart id das Feld field der Zeile line liest (nur Deckkraft, Maske und Schwelle hängen an ihr)."
  (let [mode (blend-of id)]
    (if (not (and mode (= line "surface") (. BLEND-FIELDS field))) true
        (= true (. mode.reads field)))))

(fn alpha-input [id]
  "Der Eingang, der unter der Mischart id Alpha trägt: mask, opacity oder nil (liest keins)."
  (let [mode (blend-of id)]
    (if (not mode) nil
        mode.reads.mask "mask"
        mode.reads.opacity "opacity"
        nil)))

;; Domänen (Unreal „Material Domain“): das Feld `surface domain=…`. surface (Vorgabe) ist die
;; Fläche eines Modells, decal ein Decal (Komponente decal, decals.fnl :material): Es liest Grundfarbe, Deckkraft,
;; Eigenleuchten, Rauheit, Metall und Normale (Unreals Satz der DBuffer-Decals), Mischart translucent (übermalen) oder
;; multiply (abdunkeln); Rauheit, Metall oder Normale ändern die Fläche darunter vor dem Licht.
(local DOMAIN
  [{:id "surface"}
   {:id "decal" :reads {"base" true "opacity" true "emission" true "rough" true "metal" true "normal" true
                        "blend" true "domain" true}
    :blends {"translucent" true "multiply" true}}])

(fn domain-of [id]
  (accumulate [found nil _ domain (ipairs DOMAIN) &until found] (when (= domain.id id) domain)))

(fn domain-ids []
  (icollect [_ domain (ipairs DOMAIN)] domain.id))

(fn domain-reads? [id line field]
  "Ob die Domäne id das Feld field der Zeile line liest (surface liest alles; decal nur seinen Satz der Oberfläche)."
  (let [domain (domain-of id)]
    (if (or (not domain) (not domain.reads)) true
        (not= line "surface") false
        (= true (. domain.reads field)))))

(fn engine-blend [id]
  "Die Mischart der Engine (set-model-blend) zur Mischart id der Datei; unbekannt wie deckend."
  (let [mode (blend-of id)]
    (if mode mode.engine :opaque)))

{: DOMAIN : domain-of : domain-ids : domain-reads?
 : BLEND : blend-of : blend-ids : blend-reads? : alpha-input : engine-blend
 : NODES : by-kind : GROUPS : MAPS-OUTPUTS : SHADING : SHADING-ADDITIONS : shading-of : shading-ids : shading-reads? : shading-guess : outputs-of : output-of : in-group : SURFACE-WIRES : field-of : input-of : free-fields? : free-ports? : field-problem : pattern-problem : period-steps : WOOD
 : image-name? : RESERVED-NAME}
