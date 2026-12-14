;; Was ein Knoten einer glb unter `import` an Komponenten mitbringt, als Block wie aus einer Szenendatei gelesen:
;; {:key "@Name" :name :components [{:name :fields [{:key :text}] :values {Feld Wert}}] :by-component}. Der Inspektor
;; zeigt damit den geerbten Wert eines Felds, das der Block `entity @Knoten` nicht nennt; die Abweichung vergleicht
;; gegen dieselben Werte. Zuordnung: Eigenschaften nach Schema, Lichter, Kameras, Netz als pfad#Knoten; ohne Engine: Die Knoten kommen aus dem Leser der Szenen (scenes.document-reader.glb-nodes).
;;
;;   (local gv (require :glb_node_values))
;;   (gv.blocks path nodes)    ; Name → Block, nur der erste Knoten je Namen (wie @Knoten in der Szenendatei)
(local cv (require :component_values))
(local sn (require :scene_nodes))
(local gi (require :gltf_import))

(fn flag? [value]
  (or (= value true) (= value "true") (= (tonumber value) 1)))

(fn degrees [radians]
  "Grad; -0 als 0 (der Inspektor zeigte sonst „-0“)."
  (let [value (* radians (/ 180 math.pi))] (if (= value 0) 0 value)))

(fn add [block component key value]
  (var entry (. block.by-component component))
  (when (not entry)
    (set entry {:name component :fields [] :values {} :texts {}})
    (tset block.by-component component entry)
    (table.insert block.components entry))
  (when key
    (table.insert entry.fields {: key :text (if (= (type value) :table) (table.concat (icollect [_ v (ipairs value)] (tostring v)) ",")
                                              (tostring value))})
    (tset entry.values key value)))

(fn same3? [v x y z]
  (and (= (. v 1) x) (= (. v 2) y) (= (. v 3) z)))

(fn block-of [path nodes index]
  "Der Block, den der Knoten index der glb path mitbringt."
  (let [node (. nodes index)
        p (or node.properties {})
        block {:key (.. "@" node.name) :node node.name :name node.name :components [] :by-component {}}
        parent (and node.parent (flag? p.attach) (. nodes node.parent))
        (position rotation scale)
        (if parent
            (sn.decompose (sn.multiply (sn.inverse (sn.matrix-of parent.position parent.rotation parent.scale))
                                       (sn.matrix-of node.position node.rotation node.scale)))
            (values node.position node.rotation node.scale))]
    (add block :transform :position [(. position 1) (. position 2) (. position 3)])
    (add block :transform :rotation [(degrees (. rotation 1)) (degrees (. rotation 2)) (degrees (. rotation 3))])
    (add block :transform :scale [(. scale 1) (. scale 2) (. scale 3)])
    (when parent (add block :parent :entity (.. "@" parent.name)))
    (when (= node.kind :mesh) (add block :model :path (.. path "#" node.name)))
    (when (and (= node.kind :light) node.light (not= node.light.kind :sun))
      (let [light node.light]
        (add block :light :kind (tostring light.kind))
        (add block :light :color [(. light.color 1) (. light.color 2) (. light.color 3)])
        (add block :light :power light.intensity)
        (when (not= light.range 0) (add block :light :range light.range))
        (when (= light.kind :spot)
          (add block :light :inner (degrees light.inner))
          (add block :light :outer (degrees light.outer)))))
    (when (and (= node.kind :camera) node.camera)
      (add block :camera :fov (degrees node.camera.fov))
      (add block :camera :near node.camera.near)
      (add block :camera :far node.camera.far))
    (each [key text (pairs p)]
      (let [entry (gi.component-of p key)
            schema (when (and entry (not (cv.reserved? key))) (cv.field-of entry.component entry.field))]
        (if (or (= key "type") (= key "attach")) nil
            (= key "model") (add block :model :path text)
            schema
            (let [value (if (= (type text) :string) (cv.from-text schema text) (cv.check-value schema text))]
              (when (not= value nil) (add block entry.component entry.field value)))
            (and entry entry.marker) (add block entry.component nil nil)
            ;; Die Spielkomponente, die der Knoten als `type` trägt: Ihre Felder sind die übrigen Eigenschaften (die
            ;; Laufzeit legt alle Eigenschaften des Knotens über sie, scene_nodes.apply-game). So erbt ein Block
            ;; `entity @Knoten` ihre Werte, und „+ Komponente“ sieht, dass die Art schon da ist.
            (and (= (type p.type) :string) (not= p.type "") (not= key "type")) (add block p.type key text))))
    ;; Auch ohne Eigenschaften bringt der Knoten die Art mit (die Laufzeit nimmt ihre Vorgaben).
    (when (and (= (type p.type) :string) (not= p.type "") (not (. block.by-component p.type)))
      (add block p.type nil nil))
    block))

(fn blocks [path nodes]
  "Name → Block je Knoten der glb (der erste je Namen; ein doppelter trägt keinen @Knoten)."
  (let [result {}]
    (each [index node (ipairs (or nodes []))]
      (when (and node.name (not (. result node.name)))
        (tset result node.name (block-of path nodes index))))
    result))

{: blocks : block-of}
