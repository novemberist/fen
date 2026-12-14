;; Erbe in der Szene: Knoten einer glb unter `import` und Exemplare einer
;; Vorlage erben ihre Felder; die Szenendatei nennt nur Abweichungen (`entity @Knoten`, `remove @Knoten komp`, die
;; Zeilen eines Exemplarblocks, `override`, `remove`). Ohne Engine: Die Knoten der glb liest der übergebene Leser
;; (scenes.document-reader).
;;
;;   (local inherit (require :scene_inherit))
;;   (inherit.import-children cache reader data)          ; Zeilen des Baums je import, Knoten als @Name
;;   (inherit.glb-block cache reader data "@Kiste")       ; was der Knoten aus der glb mitbringt
;;   (inherit.field-state data unit component field source)   ; :inherited, :overridden oder nil (keine Quelle)
;;   (inherit.settle data unit component field source)    ; Befehl, der eine Abweichung gleich dem Erbe herausnimmt
;;
;; cache ist eine Tabelle des Aufrufers (je Datensatz der Vorschau); stamp eine Zahl, die bei neu gelesenen Dateien
;; wächst (F6). source ist der Block der Quelle (scene_edit.template-block): Vorlage oder glb.
(local gv (require :glb_node_values))
(local model (require :ui_widgets_editor_model))
(local cv (require :component_values))
(local ct (require :component_types))

(local TOLERANCE 1e-4)

(fn glb-entry [cache reader path stamp]
  (let [known (. cache path)]
    (if (and known (= known.stamp stamp)) known
        (let [nodes (or (reader.glb-nodes path [0 0 0] [0 0 0] [1 1 1]) [])
              entry {: stamp : nodes :blocks (gv.blocks path nodes)}]
          (tset cache path entry)
          entry))))

(fn node-name [key]
  (when (and (= (type key) :string) (= (key:sub 1 1) "@")) (key:sub 2)))

(fn glb-block [cache reader data key stamp]
  "Der Block, den der Knoten @Name aus der ersten glb unter import mitbringt, die ihn hat; sonst nil."
  (let [name (node-name key)]
    (when (and name data)
      (var found nil)
      (each [_ entry (ipairs (or data.imports [])) &until found]
        (set found (. (glb-entry cache reader entry.path (or stamp 0)) :blocks name)))
      found)))

(fn removed-nodes [data]
  "Knotennamen, die die Szene ganz herausnimmt (remove @Knoten ohne Komponente)."
  (let [gone {}]
    (each [_ remove (ipairs (or data.removes []))]
      (when (not remove.component) (tset gone remove.node true)))
    gone))

(fn changed-nodes [data]
  "Knotennamen mit einer Abweichung ohne eigenen Block (remove @Knoten komp)."
  (let [changed {}]
    (each [_ remove (ipairs (or data.removes []))]
      (when remove.component (tset changed remove.node true)))
    changed))

(fn import-children [cache reader data stamp]
  "Je Zeile import {:id \"import <pfad>\" :label <Dateiname> :path :line :children}; Knoten {:id \"@Name\" :label :block
  :children :changed} in der Folge und Hierarchie der glb. Doppelte Namen (kein @Knoten) und herausgenommene
  Knoten (samt Zweig) fehlen; seen sorgt dafür, dass ein Name unter zwei Dateien nur beim ersten steht."
  (let [gone (removed-nodes data)
        changed (changed-nodes data)
        seen {}]
    (icollect [_ entry (ipairs (or data.imports []))]
      (let [glb (glb-entry cache reader entry.path (or stamp 0))
            kids {}
            roots []]
        (each [index node (ipairs glb.nodes)]
          (if node.parent
              (do (when (not (. kids node.parent)) (tset kids node.parent []))
                  (table.insert (. kids node.parent) index))
              (table.insert roots index)))
        (var build nil)
        (set build (fn [indices]
                     (let [out []]
                       (each [_ index (ipairs indices)]
                         (let [node (. glb.nodes index)
                               block (. glb.blocks node.name)]
                           (when (and block (= block.node node.name) (not (. seen node.name)) (not (. gone node.name))
                                      (= (. glb.blocks node.name) block)
                                      ;; Nur der erste Knoten dieses Namens trägt @Knoten (gv.blocks merkt ihn).
                                      (= (accumulate [first nil i other (ipairs glb.nodes) &until first]
                                           (when (= other.name node.name) i)) index))
                             (tset seen node.name true)
                             (table.insert out {:id (.. "@" node.name) :label node.name : block
                                                :changed (. changed node.name)
                                                :children (build (or (. kids index) []))}))))
                       out)))
        {:id (.. "import " entry.path) :label (or (entry.path:match "([^/]+)$") entry.path) :path entry.path
         :line entry.line :children (build roots)}))))

;;; Zustand je Feld

(fn source-kind [data unit]
  "Welche Quelle eine Einheit hat: :glb (@Knoten), :template (Kind oder Wurzel eines Exemplars) oder nil."
  (let [(block inner) (model.block-of data unit)]
    (if (node-name unit) :glb
        inner :template
        (and block block.prefab) :template
        nil)))

(fn source-entry [source component occurrence]
  "Das Vorkommen der Art in der Quelle (Vorlage oder glb-Block) in Dateifolge — Rang gegen Rang, wie die Laufzeit
  schichtet (scene_nodes.layer) — oder nil, wenn die Quelle es nicht hat."
  (and source (model.component-occurrence source component occurrence)))

(fn field-state [data unit component field source occurrence]
  "Erbe je Feld: :overridden, wenn die Szene das Feld selbst nennt, :inherited sonst; nil für Einheiten ohne Quelle
  (eigene Entities: dort gilt der Vergleich mit der Vorgabe des Schemas). Eine Komponente, die die Quelle nicht hat,
  erbt nichts: nil wie bei eigenen Entities (der Inspektor zeigt dort kein „überschrieben“). occurrence zählt mehrere
  Exemplare derselben Art einzeln; die Quelle muss dieses Vorkommen haben (Rang über ihre Zeilen), sonst ist
  die Zeile eine neue Komponente und erbt nichts."
  (when (and (source-kind data unit) (source-entry source component occurrence))
    (if (model.present-field? data unit component field occurrence) :overridden :inherited)))

(fn same? [a b]
  (if (and (= (type a) :number) (= (type b) :number)) (<= (math.abs (- a b)) TOLERANCE)
      (and (= (type a) :table) (= (type b) :table))
      (and (= (length a) (length b))
           (accumulate [ok true index value (ipairs a) &until (not ok)] (same? value (. b index))))
      (= a b)))

(fn settle [data unit component field source written occurrence]
  "Nach einer Änderung: Gleicht der geschriebene Wert dem geerbten, ein Befehl, der die Abweichung herausnimmt
  (:settle, scene_document.fnl), sonst nil. written ist der Wert im Dokument (documents.value-at). occurrence zählt
  mehrere Exemplare derselben Art einzeln und steht im Befehl; geerbt ist der Wert des Vorkommens gleichen Rangs in
  der Quelle. Ein Vorkommen, das die Quelle nicht hat, erbt nichts (die Zeile ist eine neue Komponente)."
  (when (and (source-kind data unit) (not= written nil))
    ;; Geerbt ist der Wert der Quelle; schweigt sie zu einem Feld einer Komponente, die sie hat, die Vorgabe des
    ;; Schemas (friction=0.5 an einem Körper der glb ohne Reibung ist keine Abweichung).
    (let [entry (source-entry source component occurrence)
          given (and entry (model.template-value source component field occurrence))
          schema (and entry (= given nil) (or (cv.field-of (tostring component) field)
                                              (ct.field-of (tostring component) field)))
          inherited (if (not= given nil) given (and schema schema.default))]
      (when (and entry (not= inherited nil) (same? written inherited))
        {:do :settle :entity unit :component component :field field :occurrence occurrence
         :inherited-component true}))))

(fn cleanup [data unit component source occurrence]
  "Nach dem Zurücksetzen eines Felds: der Befehl, der eine leer gewordene Zeile und einen leeren Block entity
  @Knoten mitnimmt (:settle ohne Feld), oder nil. occurrence ist das Vorkommen der Zeile; hat die Quelle es nicht,
  erbt die Zeile nichts und es bleibt nichts zu räumen."
  (when (and (source-kind data unit) (source-entry source component occurrence))
    {:do :settle :entity unit :component component :occurrence occurrence :inherited-component true}))

{: glb-block : import-children : field-state : settle : cleanup : source-kind : node-name}
