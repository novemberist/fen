;; Werte des Materialreiters: die Eingänge des Oberflächenknotens (SECTIONS), die Namen der festen Knoten und was je
;; Feld gilt (Datei, Elternmaterial, glb, Vorgabe), dazu Shading-Modell, Mischart und Domäne (Decal) und welche Eingänge
;; sie lesen. Aus editor_material.fnl ausgegliedert (Grenze von 200 lokalen Namen je Lua-Datei). Reine Funktionen ohne
;; eigenen Zustand: s ist der Zustand des Materialreiters (editor_material state), document das gelesene Dokument.
;;
;;   (local values-lib (require :editor_material_values))
;;   (values-lib.shading-now s document)  (values-lib.reads? s document line field)  values-lib.SECTIONS
(local mt (require :material_text))
(local catalog (require :material_nodes))

;; Gleich dem Wert der glb heißt: bis auf diese Abweichung je Zahl (Farbwähler und Regler runden).
(local SAME-AS-GLB 1e-4)

;; Die Eingänge des Oberflächenknotens. Eine Gruppe ist eine Zeile der Datei und ein Abschnitt im Inspektor, ein Feld
;; ein Anschluss. :default zeigt, was gilt, solange die Datei das Feld nicht nennt (dann bestimmt in Wahrheit die glb).
(local SECTIONS
  [{:line "surface" :label :app.material.surface
    :fields [{:name "base" :type :color :default [1 1 1] :label :app.material.base}
             {:name "rough" :type :number :min 0 :max 1 :step 0.01 :default 1 :label :app.material.roughness}
             {:name "metal" :type :number :min 0 :max 1 :step 0.01 :default 0 :label :app.material.metal}
             {:name "normal" :type :number :min 0 :max 3 :step 0.01 :default 1 :label :app.material.normal}
             {:name "occlusion" :type :number :min 0 :max 1 :step 0.01 :default 1 :label :app.material.occlusion}
             {:name "emission" :type :color :default [0 0 0] :label :app.material.emission}
             ;; Deckkraft und Maske (Unreal Opacity, Opacity Mask), die Schwelle der Maske
             ;; (ohne Kabel); welche gilt, sagt die Mischart.
             {:name "opacity" :type :number :min 0 :max 1 :step 0.01 :default 1 :label :app.material.opacity}
             {:name "mask" :type :number :min 0 :max 1 :step 0.01 :default 1 :label :app.material.mask}
             {:name "cutoff" :type :number :min 0 :max 1 :step 0.01 :default 0.5 :label :app.material.cutoff}]}
   {:line "specular" :label :app.material.specular
    :fields [{:name "factor" :type :number :min 0 :max 2 :step 0.01 :default 1 :label :app.material.specular}
             {:name "color" :type :color :default [1 1 1] :label :app.material.specular_color}]}
   {:line "sheen" :label :app.material.sheen
    :fields [{:name "color" :type :color :default [0 0 0] :label :app.material.sheen}]}
   {:line "scatter" :label :app.material.scatter
    :fields [{:name "amount" :type :number :min 0 :max 1 :step 0.01 :default 0 :label :app.material.scatter}
             {:name "color" :type :color :default [1 1 1] :label :app.material.scatter_color}]}
   {:line "coat" :label :app.material.coat
    :fields [{:name "strength" :type :number :min 0 :max 1 :step 0.01 :default 0 :label :app.material.coat}
             {:name "rough" :type :number :min 0 :max 1 :step 0.01 :default 0.05 :label :app.material.coat_rough}]}
   {:line "grain" :label :app.material.grain
    :fields [{:name "strength" :type :number :min 0 :max 1 :step 0.01 :default 0 :label :app.material.grain}
             {:name "turn" :type :number :min -180 :max 180 :step 1 :default 0 :label :app.material.grain_turn}]}
   ;; Karten aus Bilddateien (Zeile maps, Regel vor dem Laden), je Kanal ein Bildfeld wie Godots
   ;; StandardMaterial3D; die Graubilder klappt der Inspektor ein (editor_material_maps.section-fields).
   {:line "maps" :label :app.material.maps
    :fields (icollect [_ field (ipairs (. (require :editor_material_maps) :FIELDS))]
              {:name field.name :type :asset :default "" :label field.label})}])

(local SURFACE "surface")
(local OUTPUT "output")

;; Die Felder, die von einer Quelle des Erbes kommen können: die Eingänge der SECTIONS und die drei Wahlen, die keine
;; Wertzeile sind (Domäne, Shading-Modell, Mischart). `field-state` bestimmt die Quelle über Zeilen- und Feldnamen
;; (sonst trüge etwa `surface blend=translucent` vom Elternmaterial keinen Zustand).
(local INHERITABLE {})
(each [_ section (ipairs SECTIONS)]
  (each [_ field (ipairs section.fields)]
    (tset INHERITABLE (.. section.line "." field.name) true)))
(each [_ key (ipairs ["surface.domain" "surface.shading" "surface.blend"])]
  (tset INHERITABLE key true))

(fn inherited-value-at [s line field]
  "Was für ein Feld gilt, das die Datei nicht nennt: der Wert des Elternmaterials (Zeile `parent`, samt dessen Eltern),
  sonst der der glb; nil ohne beide."
  (let [key (.. line "." field)
        parent (and s s.parent s.parent.values (. s.parent.values key))]
    (if (not= parent nil) parent
        (and s s.glb (. s.glb key)))))

(fn inherited-value [s section field]
  "Was für ein Feld gilt, das die Datei nicht nennt (Abschnitt und Feld der SECTIONS)."
  (inherited-value-at s section.line field.name))

(fn inherited-default [s section field]
  "Was gilt, solange die Datei das Feld nicht nennt: der Wert des Elternmaterials oder der glb, sonst die Vorgabe des
  Felds."
  (let [value (inherited-value s section field)]
    (if (= value nil) field.default value)))

(fn shown-value [s document section field]
  "Was gilt: der Wert der Datei, wenn er zur Art des Felds passt; sonst der der glb oder die Vorgabe (ein falscher
  Wert ist beim Lesen gemeldet und wirkt nicht)."
  (let [value (mt.value-at document section.line field.name)
        fallback (inherited-default s section field)]
    (if (= field.type :color)
        (if (and (= (type value) :table) (>= (length value) 3)) value fallback)
        (if (= (type value) :number) value fallback))))

(fn inherited-shading [s document]
  "Das Shading-Modell, das ohne Feld der Datei gilt: das des Elternmaterials, sonst geraten aus den wirksamen Werten
  (catalog.shading-guess: der erste Zusatz mit Stärke, sonst standard); so zeigt der Editor eine alte Datei und die glb."
  (let [parent (and s s.parent s.parent.values (. s.parent.values "surface.shading"))]
    (if (catalog.shading-of parent) parent
        (catalog.shading-guess
          (fn [line name]
            (let [section (accumulate [found nil _ item (ipairs SECTIONS) &until found] (when (= item.line line) item))
                  field (and section (accumulate [found nil _ item (ipairs section.fields) &until found]
                                       (when (= item.name name) item)))]
              (and field (shown-value s document section field))))))))

(fn surface-own [document field]
  "Ein Feld der eigenen Zeile surface; eine ungültige Zeile wirkt nicht, auch nicht ihre Mischart, Domäne oder ihr
  Shading-Modell (wie material_graph.surface-at und materials.surface-domain: sonst übersetzte der Editor als Decal,
  was das Spiel nicht als Decal nimmt)."
  (let [line (mt.line-of document "surface")]
    (when (and line (not line.bad)) (mt.value-at document "surface" field))))

(fn shading-now [s document]
  "Das Shading-Modell, das gilt: das Feld der Datei, sonst das geerbte (inherited-shading)."
  (let [effective (or (and s s.effective) document)
        own (surface-own effective "shading")]
    (if (catalog.shading-of own) own (inherited-shading s effective))))

(fn inherited-blend [s]
  "Die Mischart, die ohne Feld der Datei gilt: die des Elternmaterials, sonst die des glb-Glieds (s.link, aus
  dem JSON-Teil der glb wie im Spiel, auch vor dem Laden des Modells), sonst deckend."
  (let [parent (and s s.parent s.parent.values (. s.parent.values "surface.blend"))
        glb (and s s.link s.link.blend)]
    (if (catalog.blend-of parent) parent
        (catalog.blend-of glb) glb
        "opaque")))

(fn blend-now [s document]
  "Die Mischart, die gilt: das Feld der Datei, sonst die geerbte (inherited-blend)."
  (let [own (surface-own (or (and s s.effective) document) "blend")]
    (if (catalog.blend-of own) own (inherited-blend s))))

(fn domain-now [s document]
  "Die Domäne, die gilt: das Feld der Datei, sonst die des Elternmaterials, sonst surface."
  (let [own (surface-own (or (and s s.effective) document) "domain")
        parent (and s s.parent s.parent.values (. s.parent.values "surface.domain"))]
    (if (catalog.domain-of own) own
        (catalog.domain-of parent) parent
        "surface")))

(fn decal? [s document]
  (= (domain-now s document) "decal"))

(fn decal-blend [s document]
  "Die Mischart eines Decals: das Feld der Datei, sonst die des Elternmaterials, sonst durchsichtig (ein Decal kennt nur
  übermalen und abdunkeln)."
  (let [own (surface-own (or (and s s.effective) document) "blend")
        parent (and s s.parent s.parent.values (. s.parent.values "surface.blend"))]
    (if (or (= own "translucent") (= own "multiply")) own
        (or (= parent "translucent") (= parent "multiply")) parent
        "translucent")))

(fn inherited-decal-blend [s]
  "Die Mischart eines Decals ohne Feld der Datei (Vorgabe im Inspektor): die des Elternmaterials, sonst durchsichtig."
  (let [parent (and s s.parent s.parent.values (. s.parent.values "surface.blend"))]
    (if (or (= parent "translucent") (= parent "multiply")) parent "translucent")))

(fn reads? [s document line field]
  "Ob Shading-Modell und Mischart den Eingang lesen (sonst gedämpft, ohne Wert, ohne neues Kabel). Ein Decal liest
  seinen Satz der Oberfläche: Grundfarbe, Deckkraft, Eigenleuchten, Rauheit, Metall und Normale."
  (if (decal? s document)
      (catalog.domain-reads? "decal" line field)
      (and (catalog.shading-reads? (shading-now s document) line field)
           (catalog.blend-reads? (blend-now s document) line field))))

(fn field-state [s document line field]
  "Erbe je Feld (ui_widgets_editor, ui_graph_model :state): :overridden, wenn die Datei das Feld nennt, sonst
  :inherited, wenn es dafür eine Quelle gibt (Elternmaterial oder glb); nil ohne Quelle des Erbes und für Zeilen, die
  nicht von der glb erben (Knoten, Lagen). Die Quelle bestimmen Zeilen- und Feldname, auch für Domäne, Shading-Modell
  und Mischart. Eine abgelehnte Kette ohne glb trägt nichts bei (sonst zeigte sie :inherited ohne Quelle)."
  (let [known (and s (. INHERITABLE (.. line "." field)))
        own (and known (mt.value-at document line field))]
    (when (and known (or (not= nil own) (not= nil (inherited-value-at s line field))))
      (if (not= nil own) :overridden :inherited))))

(fn same-number? [a b]
  (and (= (type a) :number) (= (type b) :number) (<= (math.abs (- a b)) SAME-AS-GLB)))

;; Sichtbare Vorgabe der Stärke beim Wechsel des Shading-Modells, wenn sie sonst 0 wäre (Unreal wirkt die Wahl allein,
;; hier steht die Stärke auf dem Wert der glb, meist 0). Die Werte sind typische Beispiele: Klarlack 1 (voller Lack),
;; Streuung 0,5 (Haut), Samtglanz 0,5 grau (Stoff), gerichteter Glanz 0,9 (gebürstetes Metall).
(local SHADING-DEFAULTS
  {"coat" {:line "coat" :field "strength" :value 1}
   "scatter" {:line "scatter" :field "amount" :value 0.5}
   "sheen" {:line "sheen" :field "color" :value [0.5 0.5 0.5]}
   "grain" {:line "grain" :field "strength" :value 0.9}})

(fn zero-strength? [value]
  "Ob eine Stärke (Zahl oder Farbe) 0 ist; was fehlt oder nicht passt, zählt als 0."
  (if (= (type value) :number) (<= value 0)
      (= (type value) :table) (accumulate [none true _ x (ipairs value)] (and none (not (and (= (type x) :number) (> x 0)))))
      true))

(fn shading-default [s document model]
  "Der Befehl, der die Stärke des Modells auf die Vorgabe setzt, wenn sie jetzt (Datei, Elternmaterial, glb) 0 ist, sonst nil."
  (let [default (. SHADING-DEFAULTS model)
        section (and default (accumulate [found nil _ item (ipairs SECTIONS) &until found]
                               (when (= item.line default.line) item)))
        field (and section (accumulate [found nil _ item (ipairs section.fields) &until found]
                             (when (= item.name default.field) item)))]
    (when (and field (zero-strength? (shown-value s document section field)))
      {:do :set-field :line default.line :field default.field :value default.value})))

(fn same-as-glb? [s line field value]
  "Ob ein Wert dem geerbten gleicht (Elternmaterial oder glb; dann ist er keine Abweichung und gehört nicht in die
  Datei)."
  (let [section (accumulate [found nil _ item (ipairs SECTIONS) &until found] (when (= item.line line) item))
        spec (and section (accumulate [found nil _ item (ipairs section.fields) &until found]
                            (when (= item.name field) item)))
        inherited (and spec (inherited-value s section spec))]
    (if (= inherited nil) false
        (= (type inherited) :table)
        (and (= (type value) :table) (same-number? (. inherited 1) (. value 1))
             (same-number? (. inherited 2) (. value 2)) (same-number? (. inherited 3) (. value 3)))
        (same-number? inherited value))))

{: SECTIONS : SURFACE : OUTPUT : inherited-default : shown-value : inherited-shading : shading-now
 : inherited-blend : blend-now : domain-now : decal? : decal-blend : inherited-decal-blend : reads? : field-state : same-as-glb? : shading-default}
