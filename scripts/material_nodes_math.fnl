;; Rechenknoten: one-minus negate round sign mod step smoothstep clamp remap reflect, panner flipbook normal-blend
;; (Gruppe :effect) sowie power sqrt exp log atan2 length distance fresnel detail vertex-color depth-fade
;; camera-distance fade screen-position (auf den Operationen 50–57). Alles rechnet der Übersetzer aus den Operationen
;; des Materialprogramms; in ein Bild können one-minus und clamp (Rezeptarten subtract, maximum, minimum; :kernel, Feld
;; bake). Katalogaufbau wie material_nodes.fnl; die Übersetzung steht in material_graph_math.fnl.

(fn num [name default low high]
  {:name name :type :number :default default :min low :max high :step 0.01 :row true})
(fn int [name default low high]
  {:name name :type :int :default default :min low :max high :step 1 :row true})
(fn port [id field] {:id id :field field})
;; bake=true macht einen Knoten mit Rezeptart zum eigenen Bild (material_nodes.fnl).
(local BAKE {:name "bake" :type :bool :default false :row false})

;; Gruppenschlüssel der drei zusammengesetzten Knoten im Hinzufügen-Menü (material_nodes.GROUPS nimmt ihn auf).
(local GROUP :effect)

(local NODES
  [;; Im Bild wie add/subtract bzw. minimum/maximum; live gilt der weitere Bereich −16..16 wie bei den übrigen
   ;; Rechenknoten (clamp low=-1 high=1 an einem Live-Signal geht). Der Rezeptvertrag 0..1 gilt nur im Bild: Dort
   ;; prüft ihn der Übersetzer (image-problem in material_graph.fnl). one-minus = 1 − a, clamp = min(max(x, low), high).
   {:kind "one-minus" :group :math :class :live :kernel true :bake true :inputs [(port "a" "a")]
    :fields [(num "a" 0 -16 16) BAKE]}
   {:kind "clamp" :group :math :class :live :kernel true :bake true
    :inputs [(port "x" "x") (port "low" "low") (port "high" "high")]
    :fields [(num "x" 0 -16 16) (num "low" 0 -16 16) (num "high" 1 -16 16) BAKE]}
   ;; Nur live; live gilt der weitere Bereich −16..16 wie bei den übrigen Rechenknoten.
   {:kind "negate" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 0 -16 16)]}
   {:kind "round" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 0 -16 16)]}
   {:kind "sign" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 0 -16 16)]}
   {:kind "mod" :group :math :class :live :inputs [(port "a" "a") (port "b" "b")]
    :fields [(num "a" 0 -16 16) (num "b" 1 -16 16)]}
   {:kind "step" :group :math :class :live :inputs [(port "x" "x") (port "edge" "edge")]
    :fields [(num "x" 0 -16 16) (num "edge" 0.5 -16 16)]}
   {:kind "smoothstep" :group :math :class :live
    :inputs [(port "x" "x") (port "edge0" "edge0") (port "edge1" "edge1")]
    :fields [(num "x" 0 -16 16) (num "edge0" 0 -16 16) (num "edge1" 1 -16 16)]}
   {:kind "remap" :group :math :class :live
    :inputs [(port "x" "x") (port "in-low" "in-low") (port "in-high" "in-high")
             (port "out-low" "out-low") (port "out-high" "out-high")]
    :fields [(num "x" 0 -16 16) (num "in-low" 0 -16 16) (num "in-high" 1 -16 16)
             (num "out-low" 0 -16 16) (num "out-high" 1 -16 16)]}
   ;; Reflexion an einer Normalen (GLSL reflect): vector − 2 · dot3(normal, vector) · normal.
   {:kind "reflect" :group :math :class :live :inputs [(port "normal" "normal") (port "vector" "vector")]
    :fields [(num "normal" 0 -16 16) (num "vector" 0 -16 16)]}
   ;; Verschieben über die Zeit (Unreal Panner): uv + time · speed. Das Tempo kommt als Vektor über den Eingang
   ;; speed (wie Unreals Vector2-Eingang), sonst aus den Achsenfeldern speed-x/speed-y.
   {:kind "panner" :group :effect :class :live
    :inputs [(port "uv" nil) (port "speed" nil) (port "speed-x" "speed-x") (port "speed-y" "speed-y")]
    :fields [(num "speed-x" 0.1 -16 16) (num "speed-y" 0 -16 16)]}
   ;; Bildfolge aus einem Atlas (Unreal Flipbook): Spalte und Zeile aus floor(time · rate), dann in die Zelle.
   {:kind "flipbook" :group :effect :class :live
    :inputs [(port "uv" nil) (port "columns" "columns") (port "rows" "rows") (port "rate" "rate")]
    :fields [(int "columns" 4 1 16) (int "rows" 4 1 16) (num "rate" 12 0 120)]}
   ;; Normalen mischen (Unity Normal Blend): Whiteout oder Reoriented (RNM) auf Normale im Tangentenraum −1..1.
   ;; Ohne Kabel liefert ein Eingang die flache Tangentennormale (0, 0, 1); ein frischer Knoten rechnet damit.
   {:kind "normal-blend" :group :effect :class :live :inputs [(port "a" nil) (port "b" nil)]
    :fields [{:name "mode" :type :choice :choices ["whiteout" "reoriented"] :default "whiteout"}]}

   ;; Knoten auf den Operationen 50–57. Alles live; Felder auch als Eingang.
   ;; Potenz, Wurzel, e-Funktion, Logarithmus und atan2 sind je eine Operation der Engine.
   {:kind "power" :group :math :class :live :inputs [(port "a" "a") (port "b" "b")]
    :fields [(num "a" 1 -16 16) (num "b" 2 -16 16)]}
   {:kind "sqrt" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 1 -16 16)]}
   {:kind "exp" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 0 -16 16)]}
   {:kind "log" :group :math :class :live :inputs [(port "a" "a")] :fields [(num "a" 1 -16 16)]}
   {:kind "atan2" :group :math :class :live :inputs [(port "a" "a") (port "b" "b")]
    :fields [(num "a" 0 -16 16) (num "b" 1 -16 16)]}
   ;; Länge eines Vektors (sqrt(dot3)) und Abstand zweier Orte in der Welt (Unreal Length, Distance).
   {:kind "length" :group :vector :class :live :inputs [(port "vector" nil)] :fields []}
   {:kind "distance" :group :vector :class :live :inputs [(port "a" nil) (port "b" nil)] :fields []}
   ;; Fresnel-Rand: saturate(1 − dot(norm(normal), norm(−view)))^power · (1−base) + base (wie Godot und Unity). Der
   ;; Eingang normal ist eine Weltnormale (Godots NORMAL), ohne Kabel die des Teils. power über 0 (pow(0, 0) ist ein
   ;; Fehler der Operation).
   {:kind "fresnel" :group :effect :class :live
    :inputs [(port "normal" nil) (port "base" "base") (port "power" "power")]
    :fields [(num "base" 0 0 1) (num "power" 5 0.01 16)]}
   ;; Detailkarte (Unreal DetailTexturing): Farbe base · mix(1, 2·d, mask), Normale RNM. Die Datei wird zweimal
   ;; gelesen (Farbe sRGB, Normale als Zahlen, space=normal) und belegt damit beide Kartenplätze des Materials.
   {:kind "detail" :group :effect :class :live
    :inputs [(port "uv" nil) (port "base" nil) (port "mask" "mask") (port "normal" nil) (port "scale" nil)]
    :outputs [{:id "color"} {:id "normal"}]
    :fields [{:name "path" :type :path :default "" :row false}
             {:name "scale" :type :vec :count 3 :default [1 1 1] :min -16 :max 16 :step 0.01 :row false}
             (num "mask" 1 0 1)]}
   ;; Rohe Eckpunktfarbe (Op 55): die Farbe selbst und ihr Alpha als getrennte Ausgänge.
   {:kind "vertex-color" :group :input :class :live :inputs [] :fields []
    :outputs [{:id "color"} {:id "alpha"}]}
   ;; Tiefenausblendung (Unreal DepthFade): saturate(scene-distance / distance); nur auf durchsichtigen oder
   ;; addierenden Teilen, sonst ist das Kabel ein Fehler mit Grund.
   {:kind "depth-fade" :group :effect :class :live :inputs [(port "distance" "distance")]
    :fields [(num "distance" 1 0.01 100)]}
   ;; Abstand zur Kamera (Unreal CameraDistance): length(view).
   {:kind "camera-distance" :group :effect :class :live :inputs [] :fields []}
   ;; Ausblenden über einen Bereich (Unity/Unreal): saturate((x − near) / (far − near)).
   {:kind "fade" :group :effect :class :live
    :inputs [(port "x" "x") (port "near" "near") (port "far" "far")]
    :fields [(num "x" 0 -16 16) (num "near" 0 0 100) (num "far" 10 0 1000)]}
   ;; Bildschirmposition des Bildpunkts (Op 56, Bildschirm-UV 0..1), ohne Tiefenkopie.
   {:kind "screen-position" :group :input :class :live :inputs [] :fields []}])

{: NODES : GROUP}
