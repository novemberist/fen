;; Knoten „Karten“ im Materialreiter (nach Unreals Ausgängen einer TextureSample und Godots
;; StandardMaterial3D mit einem Feld je Kanal): ein fester Knoten `maps` mit je Kanal einem Ausgang (color alpha normal
;; occlusion rough metal emission) und je Bild eine Zeile mit Kleinbild; er ersetzt die Anzeigeknoten der glb. Was gilt:
;; Zeile `maps` der Datei, sonst des Elternmaterials (wirksames Dokument), sonst die Karte der glb. Dazu die Felder des
;; Abschnitts „Karten“ im Inspektor und die Vorgabe Metall 0 beim ersten Bild. Reine Funktionen über dem Zustand s des
;; Materialreiters.
;;
;;   (local maps-ui (require :editor_material_maps))
;;   (maps-ui.node-of s document)        ; Knoten für graph-of oder nil
;;   maps-ui.FIELDS                      ; Felder der Zeile maps (Inspektor, SECTIONS)
;;   (maps-ui.metal-default s data field) ; Befehl surface metal=0 nach dem ersten Bild oder nil
(local mt (require :material_text))
(local catalog (require :material_nodes))
(local base-lib (require :editor_material_base))
(local {: t} (require :lang))

(local ID "maps")

;; Die Felder der Zeile maps in der Folge des Inspektors; :engine ist der Kanal der Engine, den das Feld ersetzt
;; (model-part-map); :single sind die Graubilder, die die Engine zu einer Oberflächenkarte packt (eingeklappt wie in
;; Godot die Kanalwahl unter Metallic/Roughness).
(local FIELDS
  [{:name "color" :label :app.material.maps_color :engine :color}
   {:name "normal" :label :app.material.maps_normal :engine :normal}
   {:name "orm" :label :app.material.maps_orm :engine :surface}
   {:name "rough" :label :app.material.maps_rough :engine :surface :single true}
   {:name "metal" :label :app.material.maps_metal :engine :surface :single true}
   {:name "occlusion" :label :app.material.maps_occlusion :engine :surface :single true}
   {:name "emission" :label :app.material.maps_emission :engine :emission}
   {:name "height" :label :app.material.maps_height}])

(fn file-name [path]
  (or (and (= (type path) :string) (path:match "([^/|]+)$")) (tostring path)))

(fn thumb [path]
  "Kleinbild einer Datei (dasselbe Kleinbild wie die Karten der glb, base-lib.thumb-of); gepackte Namen (pack:)
  haben keins."
  (when (and (= (type path) :string) (not (path:find "^pack:")))
    (base-lib.thumb-of path)))

(fn effective-maps [s document]
  "Die Zeile maps, die gilt: die des wirksamen Dokuments (Datei über Elternmaterial), sonst der Datei."
  (let [line (mt.line-of (or s.effective document) "maps")]
    (when (and line (not line.bad)) line)))

(fn lowered-at [s field-name]
  "Der Bildname, den die Übersetzung in diesen Kanal absenkt (er ersetzt Zeile maps und glb), sonst nil."
  (?. s :compiled :lowered field-name))

(fn covered? [s line engine-channel]
  "Ob die Zeile maps oder ein abgesenkter Bildknoten den Kanal der Engine belegt (dann gilt nicht die Karte der glb)."
  (accumulate [found false _ field (ipairs FIELDS) &until found]
    (and (= field.engine engine-channel)
         (or (lowered-at s field.name) (and line (not= nil (mt.field-of line field.name)))))))

;; Graubilder, die neben orm nicht wirken (materials.map-set).
(local GRAY {"rough" true "metal" true "occlusion" true})

(fn rows-of [s document]
  "Je Bild, das gilt, eine Zeile: Kleinbild, Kanal und Dateiname; der Hinweis nennt Pfad und Quelle."
  (let [rows []
        line (effective-maps s document)
        own (mt.line-of document "maps")]
    (each [_ field (ipairs FIELDS)]
      (let [part (and line (mt.field-of line field.name))
            path (and part (mt.typed part.value))]
        ;; Ein abgesenkter Bildknoten im selben Kanal geht vor (materials.map-set): die Datei wirkt dann nicht.
        (when (and (= (type path) :string) (> (length path) 0) (not (lowered-at s field.name)))
          (let [mine (and own (not own.bad) (mt.field-of own field.name))
                from (if mine (t :app.material.maps_from_file) (t :app.material.maps_from_parent))
                ;; Ein Graubild neben orm wirkt nicht (es gilt orm): Warnzeichen statt Kleinbild, Grund im Hinweis,
                ;; wie im Inspektor.
                idle (and (. GRAY field.name) (not= nil (mt.field-of line "orm")))]
            (table.insert rows {:text (.. (t field.label) " · " (file-name path)) :image (when (not idle) (thumb path))
                                :symbol (if idle "warning" (when (not (thumb path)) "image"))
                                :hint (.. path " (" from ")" (if idle (.. " – " (t :app.material.maps_orm_wins)) ""))
                                :field field.name :idle idle})))))
    ;; Abgesenkte Bildknoten (Farbbild, bump) sind Teilkarten aus Rezepten: „gebacken (<Knoten>)“, ohne Datei.
    ;; Je Kanal eine Zeile, auch wenn zwei Bildknoten denselben Namen tragen (gleiche Werte): der erste.
    (each [_ field (ipairs FIELDS)]
      (let [name (lowered-at s field.name)
            image (and name (accumulate [found nil _ item (ipairs (or (?. s :compiled :images) [])) &until found]
                              (when (= item.name name) item)))]
        (when image
          (table.insert rows {:text (.. (t field.label) " · " (t :app.material.maps_baked_node {:node image.node}))
                              :symbol "image" :hint (t :app.material.maps_baked_node {:node image.node})
                              :lowered field.name :node image.node}))))
    (each [_ item (ipairs (or s.maps []))]
      (when (and (not (covered? s line item.channel)) (not= item.channel :specular) (not= item.channel :specular-color))
        (table.insert rows {:text (.. (t item.label)) :image item.thumb :symbol (when (not item.thumb) "image")
                            :hint (.. item.source " (" (t :app.material.maps_from_glb) ")")
                            :glb item.channel})))
    rows))

(fn wired? [document]
  "Ob ein gültiges Kabel aus maps kommt (ein ungültiges wirkt nicht und macht keinen Graphen)."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (and (= line.name "wire") (= line.from ID) (not line.bad))))

(fn node-of [s document label-of]
  "Der Knoten für die Fläche, oder nil, wenn kein Bild gilt und kein Kabel aus ihm kommt (dann bleibt jedes Bild
  unverändert)."
  (let [rows (rows-of s document)]
    (when (or (> (length rows) 0) (wired? document))
      (let [first-image (accumulate [found nil _ row (ipairs rows) &until found] row.image)]
        {:id ID :title (t :app.material.node_maps)
         :badge (when (wired? document) (t :app.material.badge_live))
         :rows rows
         :inputs []
         :outputs (icollect [_ port (ipairs catalog.MAPS-OUTPUTS)] {:id port.id :label (label-of "output" port.id)})
         :preview (and first-image {:image first-image})}))))

(fn section-fields [s section surface-field wired]
  "Die Felder des Abschnitts „Karten“: alle Kanäle als Bildfelder; die Graubilder in einer eingeklappten Gruppe."
  (icollect [_ field (ipairs section.fields)]
    (let [spec (surface-field s section field wired)
          known (accumulate [found nil _ item (ipairs FIELDS) &until found] (when (= item.name field.name) item))]
      (when (and known known.single)
        (set spec.group "single")
        (set spec.group-label (t :app.material.maps_singles))
        (set spec.group-collapsed true))
      spec)))

;;; Vorgabe Metall: glTF nimmt metallicFactor ohne Angabe als 1, Godot 0. Ein Graubild für Rauheit
;;; oder Verdeckung packt die Engine mit Metall 255, der Faktor der glb bliebe 1: metallisch. Darum schreibt der Editor
;;; beim ersten Bild der Oberflächenkarte (Rauheit, Verdeckung) in derselben Gruppe surface metal=0, wenn niemand einen
;;; Wert nennt. Farbe, Normale, Eigenleuchten und Höhe ändern Metall nicht (wie Godot und Unity); ein Metall- oder
;;; ORM-Bild trägt Metall selbst und braucht den Faktor 1.

(local TRIGGERS {"rough" true "occlusion" true})
(local SURFACE-FIELDS ["orm" "rough" "metal" "occlusion"])

(fn metal-default [s data field]
  "Der Befehl surface metal=0, wenn field (Rauheit oder Verdeckung) das erste Bild der Oberflächenkarte ist (die Datei
  nennt kein anderes, das Elternmaterial keins, die glb keine Oberflächenkarte) und weder Datei noch Elternmaterial
  Metall nennen und die glb keinen Wert außer der glTF-Vorgabe 1 hat; sonst nil."
  (let [line (mt.line-of data "maps")
        others (accumulate [any false _ name (ipairs SURFACE-FIELDS)]
                 (or any (and (not= name field) line (not= nil (mt.field-of line name)))))
        parent-maps (and s.parent s.parent.values
                         (accumulate [any false _ name (ipairs SURFACE-FIELDS)]
                           (or any (not= nil (. s.parent.values (.. "maps." name))))))
        glb-surface (accumulate [any false _ item (ipairs (or s.maps []))] (or any (= item.channel :surface)))
        parent-metal (and s.parent s.parent.values (. s.parent.values "surface.metal"))
        glb-metal (and s.glb (. s.glb "surface.metal"))]
    (when (and (. TRIGGERS field) (not others) (not parent-maps) (not glb-surface)
               (= nil (mt.value-at data "surface" "metal")) (= nil parent-metal)
               (or (= nil glb-metal) (= glb-metal 1)))
      {:do :set-field :line "surface" :field "metal" :value 0})))

{: ID : FIELDS : node-of : rows-of : section-fields : metal-default : wired?}
