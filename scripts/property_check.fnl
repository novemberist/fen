;; Unbekannte Eigenschaften in Knoten einer glb.
;; Ohne Engine lauffähig (setzt component_values, component_types, types und keys voraus). Szenendateien .scene
;; prüft der Leser, glb-Knoten prüft scenes.fill; beide melden nur, sie brechen nichts ab.
;;
;;   (local {: unknown-properties : report-lines} (require :property_check))
;;   (unknown-properties nodes)      ; -> Liste von {:property "fass" :node "Fass_3" :count 4}, nach Namen
;;   (report-lines "level.glb" nodes) ; -> Zeilen für die Ausgabe (höchstens zehn Eigenschaften, dann die Zahl der übrigen)
;;
;; Bekannt ist eine Eigenschaft, wenn das Schema der Engine sie liest (Feld oder Kennzeichen einer Komponente, oder
;; die Bindung type), wenn sie mit entity. beginnt (Schlüssel des Exports nach glTF für den Rückweg), oder
;; wenn der Typ des Knotens (Eigenschaft type) ein Struct mit Schema (Makro component) ist, das ein Feld dieses Namens
;; hat. Hat der Typ ein Struct ohne Schema, kann jede Eigenschaft eines seiner Felder sein, und der Knoten bleibt
;; ungeprüft; ebenso einer, dessen Typ es nicht gibt (das meldet scenes.fnl schon).
(local cv (require :component_values))
(local ct (require :component_types))
(local types (require :types))
(local {: sorted-keys} (require :keys))

(fn normal [name]
  "Schreibweise wie im Schema: Bindestrich statt Unterstrich."
  (pick-values 1 (name:gsub "_" "-")))

(fn known? [name type-name]
  "Ob die Eigenschaft name an einem Knoten des Typs type-name (oder ohne Typ: nil) gelesen wird; nil heißt bei
  einem Typ ohne Schema: nicht zu entscheiden (wahr zählt)."
  (let [name (normal name)]
    ;; Schlüssel mit entity. schreibt der Export nach glTF für den Rückweg (gltf_export.fnl).
    (if (or (cv.property-fields name) (cv.reserved? name) (= (name:sub 1 7) "entity.")) true
        (not type-name) false
        (let [the-type (types.find-type type-name)]
          (if (not (and the-type the-type.fields)) true
              (not the-type.schema) true
              (not= (ct.field-of the-type name) nil))))))

(fn unknown-properties [nodes]
  "Die Eigenschaften der Knoten, die nichts liest: je Name der erste Knoten und die Zahl der Knoten damit."
  (let [found {}]
    (each [_ node (ipairs nodes)]
      (when (= (type node.properties) :table)
        (let [type-name node.properties.type]
          (each [name _ (pairs node.properties)]
            (when (and (= (type name) :string) (not (known? name type-name)))
              (let [entry (. found name)]
                (if entry (set entry.count (+ entry.count 1))
                    (tset found name {:property name :node node.name :count 1}))))))))
    (icollect [_ name (ipairs (sorted-keys found))] (. found name))))

(fn report-lines [path nodes]
  "Zeilen für die Ausgabe zu unknown-properties: eine je Eigenschaft (höchstens zehn), danach die Zahl der übrigen."
  (let [list (unknown-properties nodes)
        lines []]
    (each [index entry (ipairs list)]
      (when (<= index 10)
        (table.insert lines (.. "Szene: " path ": Eigenschaft '" entry.property "' an Knoten '" entry.node "'"
                                (if (> entry.count 1) (.. " und " (- entry.count 1) " weiteren") "")
                                " wird von keiner Komponente gelesen"))))
    (when (> (length list) 10)
      (table.insert lines (.. "Szene: " path ": " (- (length list) 10) " weitere unbekannte Eigenschaften")))
    lines))

;; Gemeinsame Grenze je Lauf statt je Datei: Wer meldet, sammelt (Ausgabe eines Laufs unter 40 Zeilen).
;; state: {:limit n :shown 0 :rest 0}; rest-line gibt die eine Sammelzeile und setzt rest zurück.
(fn bounded-lines [state path nodes]
  "Zeilen aus report-lines, aber über den ganzen Lauf zusammen höchstens state.limit. Was darüber liegt, zählt
  state.rest; rest-line fasst es in einer Zeile zusammen."
  (let [lines []]
    (each [_ line (ipairs (report-lines path nodes))]
      (if (< state.shown state.limit)
          (do (set state.shown (+ state.shown 1)) (table.insert lines line))
          (set state.rest (+ state.rest 1))))
    lines))

(fn rest-line [state]
  "Die eine Sammelzeile für die übrigen Meldungen, oder nil; setzt state.rest zurück."
  (when (> state.rest 0)
    (let [line (.. "Szene: " state.rest " weitere unbekannte Eigenschaften (nicht einzeln gemeldet)")]
      (set state.rest 0)
      line)))

{: unknown-properties : report-lines : known? : bounded-lines : rest-line}
