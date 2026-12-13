;; Einen Teilbaum einer Szene als Vorlage herauslösen, wie „Save Branch as Scene“ in Godot. Ohne Engine.
;;
;;   (local prefab (require :scene_text_prefab))
;;   (prefab.problem document "haus")                    ; nil oder der Grund
;;   (prefab.template-text document "haus")              ; Text der neuen Datei prefabs/haus.scene
;;   (documents.run doc {:do :make-exemplar :entity "haus" :prefab "prefabs/haus.scene"})
;;
;; Was wohin wandert: Die Wurzel und alle Blöcke, die über parent an ihr hängen, kommen in die Vorlage, Zeilen und
;; Kommentare wörtlich. Die Lage bleibt in der Szene: Der Block der Wurzel behält Kopf, transform und parent und
;; bekommt die Zeile prefab; seine übrigen Komponenten und die Blöcke der Kinder fallen dort heraus. Die Vorlage hat
;; keine Lage an der Wurzel (sonst stünde ein neues Exemplar dort, wo das alte stand). So sieht die Szene danach
;; genau so aus wie vorher; die Kinder heißen dann wurzel/kind (Kennungen eines Exemplars).
(local st (require :scene_text))

;; Komponenten, die die Lage in der Szene festhalten und deshalb im Block des Exemplars bleiben.
(local KEPT {:transform true :parent true})

(fn parent-of [document entity]
  (let [parent (. entity.by-component :parent)
        text (and parent (. parent.values :entity))]
    (and (= (type text) :string) (. document.by-key text) text)))

(fn below? [document entity root-key]
  "Ob entity über parent (beliebig tief) an root-key hängt."
  (var key (parent-of document entity))
  (var found false)
  (var guard 0)
  (while (and key (not found) (< guard 64))
    (if (= key root-key) (set found true)
        (set key (parent-of document (. document.by-key key))))
    (set guard (+ guard 1)))
  found)

(fn subtree [document key]
  "Die Wurzel und ihre Nachfahren über parent, in Dateifolge (die Wurzel zuerst)."
  (let [root (st.entity-of document key)
        members (if root [root] [])]
    (when root
      (each [_ entity (ipairs document.entities)]
        (when (and (not= entity root) (below? document entity key)) (table.insert members entity))))
    members))

(fn hits? [value keys]
  "Ob ein Verweis (Kennung oder Kennungspfad) auf eine der Kennungen zeigt."
  (var found false)
  (each [key _ (pairs keys) &until found]
    (when (or (= value key) (= (value:sub 1 (+ (length key) 1)) (.. key "/"))) (set found true)))
  found)

(fn problem [document key]
  "Warum der Block key nicht als Vorlage herausgelöst werden kann, sonst nil."
  (let [root (and (= (type key) :string) (st.entity-of document key))]
    (if (not root) (.. (tostring key) " steht nicht in der Datei")
        root.node (.. key ": ein Knoten der glb (@) lässt sich nicht herauslösen")
        root.prefab (.. key " ist schon ein Exemplar einer Vorlage (" root.prefab.path ")")
        (let [members (subtree document key)
              inner {}
              others {}]
          (each [index entity (ipairs members)]
            (when (> index 1) (tset inner entity.key true)))
          (each [_ entity (ipairs members)] (tset others entity.key true))
          (var reason nil)
          (each [index entity (ipairs members) &until reason]
            (if entity.node (set reason (.. "an " key " hängt ein Knoten der glb (" entity.key ")"))
                (each [_ ref (ipairs (st.entity-references entity)) &until reason]
                  ;; Verweise aus dem Teilbaum nach draußen hingen in der Vorlage im Leeren; parent der Wurzel bleibt
                  ;; in der Szene.
                  (when (and (not (and (= index 1) (= ref.component :parent)))
                             (not (hits? ref.value others)))
                    (set reason (.. entity.key " (" ref.component "." ref.field ") verweist auf " ref.value
                                    " außerhalb des Teilbaums"))))))
          ;; Verweise von draußen auf ein Kind: Das Kind heißt danach wurzel/kind.
          (each [_ entity (ipairs document.entities) &until reason]
            (when (not (. others entity.key))
              (each [_ ref (ipairs (st.entity-references entity)) &until reason]
                (when (hits? ref.value inner)
                  (set reason (.. entity.key " (" ref.component "." ref.field ") verweist auf " ref.value
                                  " im Teilbaum"))))))
          reason))))

(fn owned-lines [document entity]
  "Die Zeilen eines Blocks samt der Kommentare direkt über seinem Kopf, in Dateifolge."
  (let [lines document.lines
        result []]
    (var head nil)
    (each [index line (ipairs lines) &until head]
      (when (= line entity.line) (set head index)))
    (when head
      (var first head)
      (while (let [above (. lines (- first 1))]
               (and above (= above.kind :comment) (not above.owner) (= above.indent "")))
        (set first (- first 1)))
      (for [index first head] (table.insert result (. lines index)))
      (var index (+ head 1))
      (while (let [line (. lines index)] (and line (= line.owner entity)))
        (table.insert result (. lines index))
        (set index (+ index 1))))
    result))

(fn template-text [document key]
  "Der Text der neuen Vorlage: scene 1, dann die Blöcke des Teilbaums wörtlich; an der Wurzel ohne transform und
  parent. nil und der Grund, wenn es nicht geht."
  (let [reason (problem document key)]
    (if reason (values nil reason)
        (let [ending (or document.ending "\n")
              parts ["scene 1" ending]]
          (each [index entity (ipairs (subtree document key))]
            (table.insert parts ending)
            (each [_ line (ipairs (owned-lines document entity))]
              (when (not (and (= index 1) (= line.kind :component) line.component
                              (. KEPT line.component.name)))
                (table.insert parts line.text)
                (table.insert parts ending))))
          ;; Leerzeilen am Ende eines Blocks gehören ihm; zwei hintereinander werden eine.
          (let [text (table.concat parts)
                doubled (.. ending ending ending)]
            (var result text)
            (while (result:find doubled 1 true)
              (set result (pick-values 1 (result:gsub (.. ending ending ending) (.. ending ending)))))
            (while (and (> (length result) (* 2 (length ending)))
                        (= (result:sub (- (* 2 (length ending)))) (.. ending ending)))
              (set result (result:sub 1 (- (length result) (length ending)))))
            result)))))

(fn make-exemplar [document command]
  "Befehl make-exemplar: der Block command.entity wird Exemplar der Vorlage command.prefab. Seine Komponenten außer
  transform und parent fallen heraus, die Blöcke der Kinder ebenso, die Zeile prefab kommt dazu. Einheiten: die
  Kennung der Wurzel und die der Kinder. Abgelehnt (nichts geändert), wenn problem einen Grund nennt."
  (let [key command.entity
        reason (problem document key)]
    (if reason (values nil reason)
        (let [members (subtree document key)
              root (. members 1)
              units [key]
              names (icollect [_ component (ipairs root.components)]
                      (when (not (. KEPT component.name)) component.name))]
          (var failure nil)
          ;; `names` nennt jede Zeile einzeln; steht eine Art mehrfach, rückt nach dem Entfernen des ersten Vorkommens
          ;; die nächste Zeile nach. Deshalb immer Vorkommen 1: Ohne Angabe lehnte remove-component bei zwei Zeilen ab.
          (each [_ name (ipairs names) &until failure]
            (let [(ok why) (st.remove-component document root name 1)]
              (when (not ok) (set failure why))))
          ;; Kinder in einer Folge herausnehmen, in der keines mehr auf ein schon fortgenommenes zeigt: zuerst die
          ;; ohne Verweis von übrigen.
          (var left (icollect [index entity (ipairs members)] (when (> index 1) entity)))
          (while (and (not failure) (> (length left) 0))
            (var taken nil)
            (each [index entity (ipairs left) &until taken]
              (var referred false)
              (each [_ other (ipairs left) &until referred]
                (when (not= other entity)
                  (each [_ ref (ipairs (st.entity-references other)) &until referred]
                    (when (hits? ref.value {entity.key true}) (set referred true)))))
              (when (not referred) (set taken index)))
            (if (not taken) (set failure "Kreis über Verweise im Teilbaum")
                (let [entity (. left taken)
                      (ok why) (st.remove-entity document entity)]
                  (if ok
                      (do (table.insert units entity.key) (table.remove left taken))
                      (set failure why)))))
          (if failure (values nil failure)
              (let [(ok why) (st.add-prefab document root command.prefab)]
                (if ok units (values nil why))))))))

{: subtree : problem : template-text : make-exemplar}
