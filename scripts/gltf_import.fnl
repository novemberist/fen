;; Der Rückweg des Szenenexports: eine glTF, die der Export geschrieben hat (und die Blender oder ein anderes Werkzeug
;; vielleicht verändert hat), wieder als Szenendatei. Ohne Engine (setzt scene_text, scene_nodes, component_values,
;; gltf_writer, json_text und keys voraus). Der Editor nimmt von hier nur component-of (glb_node_values).
;;
;;   (local {: import-scene : exported?} (require :gltf_import))
;;   (let [(document notes) (import-scene gltf {:path "build/hof.glb" :name "scenes/yard.scene" :draw draw
;;                                              :reader reader})]
;;     (scene-text.write-scene document))
;;
;; Was zurückkommt (die Abbildung steht in gltf_export.fnl):
;;   - Jeder Knoten eine Entity, in der Folge, in der die Engine die Datei liest. entity.id ist die Kennung; fehlt sie
;;     (in Blender neu angelegt) oder steht sie doppelt (in Blender kopiert), kommt eine neue aus der festen Folge.
;;   - Lage aus translation, rotation, scale (oder matrix) relativ zum Elternknoten, wenn der Knoten attach trägt
;;     (dann parent), sonst in der Welt. Zahlen in einfacher Genauigkeit, so kurz wie möglich geschrieben.
;;   - model aus entity.model oder der Eigenschaft model; ein Netz ohne beides (in Blender angelegt) als
;;     model path=<diese Datei>#<Knoten>. Lichter und Kameras aus der Datei. Eigenschaften nach dem Schema als
;;     Komponenten, type als erste Spielkomponente, entity.<Komponente> als Zeile, Unbekanntes in die Spielkomponente
;;     (mit type, außer entity.extras nennt es) oder in extras. Felder mit dem Wert der Vorgabe entfallen.
;;   - Eine Wurzel mit entity.prefab wird wieder ein Exemplar: Was ihre Knoten (Kennungen wurzel/kind) von einem
;;     frischen Exemplar der Vorlage unterscheidet, wird zu Zeilen des Blocks, override und remove.
(local st (require :scene_text))
(local sn (require :scene_nodes))
(local cv (require :component_values))
(local gw (require :gltf_writer))
(local json (require :json_text))
(local {: sorted-keys} (require :keys))
(local (has-ffi ffi) (pcall require :ffi))

(local prefix "entity.")
(local float-box (when has-ffi (ffi.new "float[1]")))

(fn as-float [x]
  (if (and float-box (= (type x) :number)) (do (tset float-box 0 x) (. float-box 0)) x))

;; Um so viele Einheiten der letzten Stelle einfacher Genauigkeit darf eine kürzere Zahl abweichen: So viel Rauschen
;; hinterlässt Blender beim Umrechnen (0.49999997 statt 0.5, 1.5000002 statt 1.5; gemessen bis 3). Winkel rechnet Blender
;; aus Matrizen zurück, mit einem Fehler, der nicht mit dem Winkel wächst (20.00001 statt 20 Grad): dort gilt
;; zusätzlich angle-noise im Bogenmaß.
(local noise-units 4)
(local angle-noise 5e-7)

(fn unit-of [f]
  "Eine Einheit der letzten Stelle der Zahl einfacher Genauigkeit f."
  (if (= f 0) 1.4e-45 (^ 2 (- (math.floor (/ (math.log (math.abs f)) (math.log 2))) 23))))

(fn short [x stored floor]
  "Die Zahl mit den wenigsten Stellen, deren gespeicherte Form (stored: wie die Engine sie hält, dann einfache
  Genauigkeit) höchstens noise-units Einheiten der letzten Stelle (oder floor) von der von x abweicht."
  (let [target (as-float (stored x))
        tolerance (math.max (* noise-units (unit-of target)) (or floor 0))]
    (var found nil)
    (for [digits 1 9 &until found]
      (let [value (tonumber (string.format (.. "%." digits "g") x))]
        (when (<= (math.abs (- (as-float (stored value)) target)) tolerance) (set found value))))
    (or found x)))

(fn same [x] x)

(fn degrees [radians]
  "Grad mit den wenigsten Stellen, die beim Lesen (Grad nach Bogenmaß, einfache Genauigkeit) wieder dieselbe Zahl
  ergeben, bis auf das Rauschen von noise-units."
  (short (* radians (/ 180 math.pi)) (fn [d] (* d (/ math.pi 180))) angle-noise))

(fn exported? [gltf]
  "Ob die Datei vom Export einer Szene kommt: ein Knoten trägt einen Schlüssel mit entity. in extras."
  (var found false)
  (each [_ node (ipairs (or gltf.nodes [])) &until found]
    (when (= (type node.extras) :table)
      (each [key (pairs node.extras)]
        (when (and (= (type key) :string) (= (key:sub 1 (length prefix)) prefix)) (set found true)))))
  found)

(fn text-of [value]
  "Ein Wert aus extras als Text der Datei."
  (if (= (type value) :string) value
      (= (type value) :boolean) (if value "true" "false")
      (= (type value) :number) (st.format-number value)
      nil))

(fn flag? [value]
  (or (= value true) (= value "true") (= value 1) (= value "1")))

;;; Lagen

(fn quaternion-matrix [q scale translation]
  "Matrix (Spalten wie scene_nodes.matrix-of) aus Quaternion [x y z w], Größe und Ort."
  (let [[x y z w] q
        [a b c] scale]
    [(* a (- 1 (* 2 (+ (* y y) (* z z))))) (* a 2 (+ (* x y) (* z w))) (* a 2 (- (* x z) (* y w)))
     (* b 2 (- (* x y) (* z w))) (* b (- 1 (* 2 (+ (* x x) (* z z))))) (* b 2 (+ (* y z) (* x w)))
     (* c 2 (+ (* x z) (* y w))) (* c 2 (- (* y z) (* x w))) (* c (- 1 (* 2 (+ (* x x) (* y y)))))
     (. translation 1) (. translation 2) (. translation 3)]))

(fn local-matrix [node]
  (if (and node.matrix (= (length node.matrix) 16))
      (let [m node.matrix]
        [(. m 1) (. m 2) (. m 3) (. m 5) (. m 6) (. m 7) (. m 9) (. m 10) (. m 11) (. m 13) (. m 14) (. m 15)])
      (quaternion-matrix (or node.rotation [0 0 0 1]) (or node.scale [1 1 1]) (or node.translation [0 0 0]))))

(fn transform-fields [m]
  "Felder von transform aus einer Matrix; nur, was von der Vorgabe abweicht."
  (let [(position rotation scale) (sn.decompose m)
        fields {}
        position (icollect [_ x (ipairs position)] (short x same))
        scale (icollect [_ x (ipairs scale)] (short x same))
        ;; Was ein Quaternion an Rauschen in einer Achse ohne Drehung hinterlässt (1e-17), ist keine Drehung.
        rotation (icollect [_ x (ipairs rotation)] (if (< (math.abs x) 1e-6) 0 (degrees x)))]
    (when (not (and (= (. position 1) 0) (= (. position 2) 0) (= (. position 3) 0))) (set fields.position position))
    (when (not (and (= (. rotation 1) 0) (= (. rotation 2) 0) (= (. rotation 3) 0))) (set fields.rotation rotation))
    (when (not (and (= (. scale 1) 1) (= (. scale 2) 1) (= (. scale 3) 1))) (set fields.scale scale))
    fields))

;;; Eigenschaften zu Komponenten

(fn component-of [properties property]
  "Zu welcher Komponente eine Eigenschaft gehört: die erste, deren Kennzeichen der Knoten trägt, sonst die erste ohne
  Kennzeichen (far gehört an einer Fläche mit scatter zu scatter, sonst zu scatter-kind). scatter-kind nur an Knoten
  ohne type: Sonst ist es ein Feld der Spielkomponente (weight einer Kiste). Auch für glb_to_scene.fnl."
  (let [targets (icollect [_ entry (ipairs (or (cv.property-fields property) []))]
                  (when (not (and properties.type (= entry.component "scatter-kind"))) entry))]
    (var chosen nil)
    (each [_ entry (ipairs targets) &until chosen]
      (let [schema (cv.component entry.component)]
        (when (and schema.marker (not= nil (. properties schema.marker)) (not entry.marker))
          (set chosen entry))))
    (each [_ entry (ipairs targets) &until chosen]
      (let [schema (cv.component entry.component)]
        (when (and (not schema.marker) (not entry.marker)) (set chosen entry))))
    chosen))

(fn line-fields [text name]
  "Die Felder aus dem Text einer Zeile (feld=wert …) als Liste {:key :text}, gelesen vom Leser der Szenendateien."
  (let [document (st.read-scene (.. "scene 1\nentity x\n  " name " " text "\n") "extras")
        entity (and document (. document.entities 1))
        component (and entity (. entity.components 1))]
    (icollect [_ field (ipairs (or (and component component.fields) []))] {:key field.key :text field.text})))

(fn default? [component key text]
  "Ob der Text den Wert der Vorgabe des Felds hat (einfache Genauigkeit für Zahlen)."
  (let [field (cv.field-of component key)]
    (when (and field (not= field.default nil))
      (let [value (cv.from-text field text)]
        (if (= (type value) :number) (= (as-float value) (as-float field.default))
            (= (type value) :table) (and (= (type field.default) :table)
                                         (accumulate [same true i x (ipairs value)]
                                           (and same (= (as-float x) (as-float (. field.default i))))))
            (= value field.default))))))

(fn add-field [components order name key text]
  (when (not (. components name))
    (tset components name {: name :fields []})
    (table.insert order name))
  ;; Ein Feld zweimal (Reichweite aus KHR_lights_punctual und aus entity.light): das erste gilt.
  (when (and key (not (accumulate [found false _ field (ipairs (. components name :fields))] (or found (= field.key key)))))
    (table.insert (. components name :fields) {: key : text})))

(fn number-text [x] (st.format-number (short x same)))

(fn triple-text [v] (.. (number-text (. v 1)) "," (number-text (. v 2)) "," (number-text (. v 3))))

(fn node-components [state node index]
  "Die Komponenten eines Knotens der glTF: Liste {:name :fields [{:key :text}]} in fester Folge (Lage, Eltern,
  Modell, Komponenten der Engine nach dem Schema, Spielkomponenten, extras)."
  (let [extras (if (= (type node.extras) :table) node.extras {})
        components {}
        order []
        properties {}
        game []
        free []
        free-listed {}
        record (. state.records index)]
    ;; Lage (die Komponente steht immer da, auch ohne Felder: für den Vergleich mit einer Vorlage)
    (add-field components order "transform" nil nil)
    (let [fields (transform-fields (if record.parent-key record.local record.world))]
      (each [_ key (ipairs [:position :rotation :scale])]
        (let [value (. fields key)]
          (when value
            (add-field components order "transform" key
                       (if (= key :rotation) (table.concat (icollect [_ x (ipairs value)] (st.format-number x)) ",")
                           (triple-text value)))))))
    (when record.parent-key (add-field components order "parent" "entity" record.parent-key))
    ;; Modell
    (let [path (or (text-of (. extras (.. prefix "model"))) (text-of extras.model))]
      (if path (add-field components order "model" "path" path)
          (and node.mesh (not record.id-given) (= (. state.mesh-names node.name) 1))
          (add-field components order "model" "path" (.. state.path "#" node.name))
          (and node.mesh (not record.id-given))
          (state.note "Knoten mit gleichem Namen bekommen ihr Netz nicht (ein Verweis file.glb#Knoten nennt den Namen)")))
    ;; Licht und Kamera
    (let [light-index (and node.extensions node.extensions.KHR_lights_punctual
                           node.extensions.KHR_lights_punctual.light)
          light (and light-index state.lights (. state.lights (+ light-index 1)))]
      (when light
        (let [kind (if (= light.type "directional") "sun" (= light.type "spot") "spot" "point")]
          (add-field components order "light" nil nil)
          (when (not (default? "light" "kind" kind)) (add-field components order "light" "kind" kind))
          (when light.color
            (let [text (triple-text light.color)]
              (when (not (default? "light" "color" text)) (add-field components order "light" "color" text))))
          (when (and light.intensity (not (default? "light" "power" (number-text light.intensity))))
            (add-field components order "light" "power" (number-text light.intensity)))
          (when (and light.range (> light.range 0)) (add-field components order "light" "range" (number-text light.range)))
          (when (= kind "spot")
            (let [spot (or light.spot {})
                  inner (st.format-number (degrees (or spot.innerConeAngle 0)))
                  outer (st.format-number (degrees (or spot.outerConeAngle (/ math.pi 4))))]
              (when (not (default? "light" "inner" inner)) (add-field components order "light" "inner" inner))
              (when (not (default? "light" "outer" outer)) (add-field components order "light" "outer" outer)))))))
    (let [camera (and node.camera state.cameras (. state.cameras (+ node.camera 1)))
          p (and camera camera.perspective)]
      (when p
        (add-field components order "camera" nil nil)
        (let [fov (st.format-number (degrees (or p.yfov 0.9)))
              near (number-text (or p.znear 0.1))
              far (number-text (or p.zfar 100))]
          (when (not (default? "camera" "fov" fov)) (add-field components order "camera" "fov" fov))
          (when (not (default? "camera" "near" near)) (add-field components order "camera" "near" near))
          (when (not (default? "camera" "far" far)) (add-field components order "camera" "far" far)))))
    ;; Eigenschaften
    (each [key value (pairs extras)]
      (when (and (= (type key) :string) (not= (key:sub 1 (length prefix)) prefix))
        (tset properties (pick-values 1 (key:gsub "_" "-")) {: key :text (text-of value)})))
    (each [name (string.gmatch (or (text-of (. extras (.. prefix "extras"))) "") "%S+")] (tset free-listed name true))
    (let [plain {}]
      (each [property entry (pairs properties)] (tset plain property entry.text))
      (each [_ property (ipairs (sorted-keys properties))]
        (let [{: key : text} (. properties property)
              entry (when (not (. free-listed key)) (component-of plain property))
              field (when entry (cv.field-of entry.component entry.field))]
          (if (or (not text) (= property "type") (= property "attach") (= property "model")) nil
              field
              (let [text (if (and (= field.name "billboard") (or (= text "false") (= text "0"))) "none" text)]
                (if (= field.type :entity)
                    (table.insert state.later [index entry.component entry.field text])
                    ;; Ein Feld, dessen Eigenschaft die Komponente einschaltet (zone shape=box), bleibt stehen: Ohne
                    ;; das Feld wäre die Zone keine (scene_nodes setzt das Kennzeichen dann nicht).
                    (or (not (default? entry.component entry.field text))
                        (= property (. (cv.component entry.component) :marker)))
                    (add-field components order entry.component entry.field text)
                    ;; Ein Feld mit dem Wert der Vorgabe: die Komponente bleibt, ohne das Feld.
                    (add-field components order entry.component nil nil)))
              (and entry entry.marker) (add-field components order entry.component nil nil)
              (and plain.type (not (. free-listed key))) (table.insert game {: key : text})
              (cv.free-key-problem key) (state.note (.. "Eigenschaft " key ": " (cv.free-key-problem key) " (ausgelassen)"))
              (table.insert free {: key : text})))))
    ;; Zeilen unter entity.<Komponente>, Spielkomponenten
    (let [games []]
      (when (text-of extras.type) (table.insert games {:name (text-of extras.type) :fields game}))
      (each [_ key (ipairs (sorted-keys extras))]
        (let [name (key:sub (+ 1 (length prefix)))]
          (when (and (= (key:sub 1 (length prefix)) prefix)
                     (not (. {:id true :model true :prefab true :extras true :part true} name)))
            (let [fields (line-fields (or (text-of (. extras key)) "") name)]
              (if (name:find "^%u") (table.insert games {: name : fields})
                  (cv.component name)
                  (do (add-field components order name nil nil)
                      (each [_ field (ipairs fields)] (add-field components order name field.key field.text)))
                  (state.note (.. key ": keine Komponente dieses Namens (ausgelassen)")))))))
      (let [listed (icollect [_ name (ipairs (cv.component-names))] (when (. components name) (. components name)))]
        (each [_ entry (ipairs games)] (table.insert listed entry))
        (when (> (length free) 0) (table.insert listed {:name "extras" :fields free}))
        listed))))

;;; Vorlagen

(fn same-text? [component key a b]
  "Ob zwei Texte eines Felds denselben Wert meinen (nach dem Schema, Zahlen in einfacher Genauigkeit)."
  (let [field (cv.field-of component key)]
    (if (not field) (or (= a b) (and (tonumber a) (= (tonumber a) (tonumber b))))
        (let [x (cv.from-text field a)
              y (cv.from-text field b)]
          (if (and (= (type x) :number) (= (type y) :number)) (= (as-float x) (as-float y))
              (and (= (type x) :table) (= (type y) :table))
              (accumulate [same true i v (ipairs x)] (and same (= (as-float v) (as-float (. y i)))))
              (= x y))))))

(fn template-fields [component]
  "Felder einer Komponente eines Blocks der Vorlage als Feld -> Text (Namen mit Bindestrich)."
  (let [texts {}]
    (each [_ field (ipairs component.fields)] (tset texts (pick-values 1 (field.key:gsub "_" "-")) field.text))
    texts))

(fn differences [template-component exported]
  "Was ein zurückgelesenes Exemplar an einer Komponente anders hat als die Vorlage: Liste {:key :text}. Ein Feld der
  Vorlage, das fehlt, bekommt den Wert der Vorgabe (wenn es eine gibt)."
  (let [wanted (template-fields template-component)
        out []
        name exported.name
        seen {}]
    (each [_ field (ipairs exported.fields)]
      (let [key (pick-values 1 (field.key:gsub "_" "-"))]
        (tset seen key true)
        (when (or (= (. wanted key) nil) (not (same-text? name key (. wanted key) field.text)))
          (table.insert out field))))
    (each [_ key (ipairs (sorted-keys wanted))]
      (when (not (. seen key))
        (let [spec (cv.field-of name key)]
          (when (and spec (not= spec.default nil) (not (default? name key (. wanted key))))
            (table.insert out {: key :text (if (= (type spec.default) :table) (triple-text spec.default)
                                               (or (text-of spec.default) ""))})))))
    out))

(fn by-name [components]
  (let [found {}]
    (each [_ component (ipairs components)] (tset found component.name component))
    found))

;;; Ganze Datei

(fn import-scene [gltf options]
  "Liest eine exportierte glTF (gelesenes JSON) als Szenendatei: das Dokument (scene_text) und die Meldungen (Texte).
  options: path (wie die Szene diese Datei nennt, für Netze ohne Verweis), name (für das Dokument), draw (Folge für
  neue Kennungen, wie scene_text.new-id), reader (scene-document für Vorlagen, wie bei scene_nodes)."
  (let [counts {}
        notes []
        note (fn [text]
               (when (not (. counts text)) (tset counts text 0) (table.insert notes text))
               (tset counts text (+ 1 (. counts text))))
        nodes (or gltf.nodes [])
        (order parents) (gw.visit-order gltf)
        document (st.read-scene (.. "# Aus " (or options.path "glTF") " zurückgelesen von tools/glb_to_scene.sh"
                                    (let [scene (and gltf.scenes (. gltf.scenes (+ 1 (or gltf.scene 0))))
                                          source (and scene scene.extras (. scene.extras (.. prefix "source")))]
                                      (if source (.. " (exportiert aus " source ")") ""))
                                    ".\nscene 1\n")
                                (or options.name "scene"))
        state {: note :records {} :later [] :path (or options.path "") :mesh-names {}
               :lights (and gltf.extensions gltf.extensions.KHR_lights_punctual gltf.extensions.KHR_lights_punctual.lights)
               :cameras gltf.cameras}
        taken {}
        key-of {}]
    (each [_ node (ipairs nodes)]
      (when (and node.mesh node.name) (tset state.mesh-names node.name (+ 1 (or (. state.mesh-names node.name) 0)))))
    ;; Kennungen, Lagen, Eltern in der Folge der Engine.
    (each [_ index (ipairs order)]
      (let [node (. nodes (+ index 1))
            extras (if (= (type node.extras) :table) node.extras {})
            given (text-of (. extras (.. prefix "id")))
            parent (. parents index)
            local-m (local-matrix node)
            world (if parent (sn.multiply (. state.records parent :world) local-m) local-m)
            record {:local local-m : world}]
        (tset state.records index record)
        (if (and given (st.id? given) (not (. taken given))) (do (set record.id given) (set record.id-given true))
            (and given (given:find "/") (not (. taken given))) (do (set record.id given) (set record.inner true)
                                                                    (set record.id-given true))
            (do
              (when given (note (.. "Kennung " given " ungültig oder doppelt (in Blender kopiert?): neue Kennung")))
              (set record.id (st.new-id document options.draw))))
        (tset taken record.id true)
        (tset document.by-key record.id true)
        (tset key-of index record.id)
        (when (and parent (flag? extras.attach)) (set record.parent-key (. key-of parent)))
        (set record.name (when (and node.name (not= node.name record.id)) node.name))
        (set record.prefab (text-of (. extras (.. prefix "prefab"))))))
    (each [key (pairs taken)] (tset document.by-key key nil))
    ;; Exemplare: die Kinder einer Wurzel mit entity.prefab gehören zu ihr, wenn die Vorlage sie kennt.
    (let [instances {}
          inner-of {}]
      (each [_ index (ipairs order)]
        (let [record (. state.records index)]
          (when (and record.prefab (not record.inner))
            (let [(blocks cause) (sn.prefab-blocks options.reader record.prefab record.id)]
              (if blocks (tset instances record.id {: blocks : record :by-key {}})
                  (note (.. "Exemplar " record.id ": " cause " (als eigene Entitäten zurückgelesen)")))))))
      (each [_ index (ipairs order)]
        (let [record (. state.records index)
              head (and record.inner (record.id:match "^([^/]+)/"))
              instance (and head (. instances head))]
          (if (and instance (accumulate [found false _ block (ipairs instance.blocks)] (or found (= block.key record.id))))
              (do (tset instance.by-key record.id index) (tset inner-of index instance))
              record.inner
              (let [fresh (st.new-id document options.draw)]
                (note (.. "Kennung " record.id " gehört zu keinem Exemplar: neue Kennung"))
                (set record.id fresh)
                (set record.inner nil)))))
      ;; Entitäten schreiben.
      (each [_ index (ipairs order)]
        (let [record (. state.records index)
              node (. nodes (+ index 1))
              components (node-components state node index)
              instance (. instances record.id)]
          (fn spec-of [list]
            ;; transform ohne Felder (alles Vorgabe) schreibt keine Zeile.
            (icollect [_ component (ipairs list)]
              (when (not (and (= component.name "transform") (= (length component.fields) 0)))
                (let [fields {}]
                  (each [_ field (ipairs component.fields)] (tset fields field.key field.text))
                  {:name component.name : fields}))))
          (fn add [spec]
            (let [(entity reason) (st.add-entity document spec)]
              (if entity entity
                  (do
                    (note (.. "Entity " spec.id ": " reason " (Komponenten einzeln übernommen)"))
                    (let [bare (st.add-entity document {:id spec.id :name spec.name :prefab spec.prefab})]
                      (each [_ component (ipairs spec.components)]
                        (let [(ok why) (st.add-component document bare component.name component.fields)]
                          (when (not ok) (note (.. "Entity " spec.id ": " component.name ": " why " (ausgelassen)")))))
                      bare)))))
          (if (. inner-of index) nil
              instance
              (let [root (accumulate [found nil _ block (ipairs instance.blocks)]
                           (or found (when (= block.key record.id) block)))
                    template (by-name root.components)
                    lines (icollect [_ component (ipairs components)]
                            (let [known (. template component.name)]
                              (if (not known) component
                                  (let [fields (differences known component)]
                                    (when (> (length fields) 0) {:name component.name : fields})))))
                    exported (by-name components)
                    entity (add {:id record.id :name (when (not= record.name root.name) record.name)
                                 :components (spec-of lines) :prefab record.prefab})]
                (each [_ component (ipairs root.components)]
                  (when (and (not (. exported component.name)) (not= component.name "transform"))
                    (note (.. "Exemplar " record.id ": " component.name " der Wurzel fehlt; an der Wurzel lässt sich nichts "
                              "aus der Vorlage herausnehmen (bleibt)"))))
                ;; Kinder: override für Abweichungen, remove für Fehlendes.
                (each [_ block (ipairs instance.blocks)]
                  (when (not= block.key record.id)
                    (let [target (block.key:sub (+ 2 (length record.id)))
                          child-index (. instance.by-key block.key)]
                      (if (not child-index) (st.remove-inner document entity target)
                          (let [child (node-components state (. nodes (+ child-index 1)) child-index)
                                found (by-name child)
                                template (by-name block.components)]
                            (each [_ component (ipairs child)]
                              (let [known (. template component.name)
                                    fields (if known (differences known component) component.fields)]
                                (if (= component.name "parent")
                                    (when (and known (> (length fields) 0))
                                      (note (.. "Exemplar " record.id ": Eltern von " target " lassen sich im Exemplar nicht "
                                                "ändern (bleibt wie in der Vorlage)")))
                                    (> (length fields) 0)
                                    (each [_ field (ipairs fields)]
                                      (let [(ok why) (st.set-override document entity target component.name field.key
                                                                      field.text)]
                                        (when (not ok) (note (.. "Exemplar " record.id ": override " target " "
                                                                 component.name ": " why)))))
                                    (not known)
                                    ;; Eine Komponente ohne Felder, die die Vorlage nicht hat: nicht als override schreibbar.
                                    (note (.. "Exemplar " record.id ": " target " " component.name " ohne Felder "
                                              "(ausgelassen)")))))
                            (each [_ component (ipairs block.components)]
                              (when (and (not (. found component.name)) (not= component.name "transform"))
                                (st.remove-inner document entity target component.name)))))))))
              (add {:id record.id :name record.name :components (spec-of components)})))))
    ;; Verweise auf Knoten (scatter.ground nennt in der glb den Namen): die Kennung des Knotens dieses Namens.
    (each [_ [index component key name] (ipairs state.later)]
      (var target nil)
      (each [_ other (ipairs order) &until target]
        (when (= (. nodes (+ other 1) :name) name) (set target (. state.records other :id))))
      (let [entity (st.entity-of document (. state.records index :id))]
        (if (and target entity) (st.set-field document entity component key target)
            (note (.. component "." key ": Knoten " name " fehlt (ausgelassen)")))))
    (values document (icollect [_ text (ipairs notes)]
                       (if (> (. counts text) 1) (.. (. counts text) " × " text) text)))))

{: import-scene : exported? : component-of : local-matrix}
