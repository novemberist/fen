;; Entities einer Szene als Szenentext kopieren und wieder einfügen, ohne Engine. Dazu die Kopierhilfen des
;; Duplizierens.
;;
;;   (local clip (require :scene_clipboard))
;;   (local text (clip.copy-text doc.data "kiste"))        ; "scene 1\n\nentity kiste \"Kiste\"\n  transform …"
;;   (local plan (clip.paste-plan doc.data text {:parent "wagen" :after "wagen" :new-id (fn [] …)}))
;;   ;; plan.commands: Befehle add-entity in Dateifolge, plan.roots: Kennungen der eingefügten Wurzeln
;;
;; Die Ablage ist eine gewöhnliche Szenendatei: `scene 1`, dann die Blöcke der Entity und ihrer Kinder, wie sie in
;; der Datei stehen (Kommentare direkt darüber, Leerraum, Kommentare am Zeilenende), nur ohne die Zeile `parent` der
;; Wurzel (sie gälte im Ziel nichts). Ein Mensch, ein LLM oder ein Texteditor kann sie lesen und einfügen.
;;
;; Was beim Einfügen nicht mitkommt: Kommentare und die Folge der Felder in der Zeile (die Blöcke entstehen über den
;; Befehl add-entity, Felder in Schemafolge); die Werte kommen als Text der Ablage und werden im Ziel geprüft. Was das
;; Ziel nicht annimmt, lehnt das ganze Einfügen mit Grund ab.
;;
;; Einfügen: Jede Kennung bleibt, solange sie im Ziel frei ist (nach Ausschneiden oder in einer anderen Szene; Skripte
;; finden die Entity dann weiter, wie Godot beim Ausschneiden und Einfügen den Knoten behält), sonst bekommt sie eine
;; neue aus zwölf Hexziffern. Verweise zwischen den eingefügten Entities (parent der Kinder, auch andere Felder der Art
;; entity) zeigen auf die neuen Kennungen. Die Wurzel bekommt einen freien Namen (`Kiste` → `Kiste2`, wie beim
;; Duplizieren), wenn ihr Name im Ziel schon steht; Kinder behalten ihren.
(local st (require :scene_text))
(local cv (require :component_values))
(local ct (require :component_types))

(fn list-of-references? [component-name key]
  "Ob das Feld eine Liste von Verweisen ist (items entity, etwa waypoints des Npc): dann folgt jeder Eintrag einzeln."
  (let [field (if (string.find (tostring component-name) "^%u") (ct.field-of component-name key)
                  (cv.field-of component-name key))]
    (and field (= field.type :list) (= field.items :entity))))

;;; Kopierhilfen (aus scene_edit.fnl, Duplizieren)

(fn component-copy [component]
  "Die Felder einer gelesenen Komponente als Tabelle Feld -> Wert (eine Kopie). Hat eine Spielkomponente keine
  gelesenen Werte (ihr Schema war beim Lesen unbekannt, etwa im Editor vor dem Anmelden aus dem Quelltext), gelten
  ihre Texte; sonst schriebe Duplizieren eines NPC eine leere Zeile Npc."
  (let [fields {}
        read (or component.values {})
        source (if (and component.game (= nil (next read))) (or component.texts {}) read)]
    (each [name value (pairs source)]
      (tset fields name value))
    fields))

(fn field-list-copy [fields]
  "Die Felder einer gelesenen Komponente als Liste (eine Kopie je Feld)."
  (icollect [_ field (ipairs (or fields []))]
    {:key field.key :text field.text :raw field.raw :sep field.sep}))

(fn table-copy [source]
  "Eine flache Kopie einer Tabelle (für texts und values einer gelesenen Komponente)."
  (let [copy {}]
    (each [key value (pairs (or source {}))] (tset copy key value))
    copy))

(fn name-taken? [data name]
  "Ob ein Block der Szene diesen Namen schon trägt."
  (var found false)
  (each [_ block (pairs (or (and data data.by-key) {})) &until found]
    (when (and (= (type block) :table) (= block.name name)) (set found true)))
  found)

(fn copy-name [data name]
  "Name einer Kopie wie in Godot: `Entity` wird zu `Entity2`, die nächste zu `Entity3`. Eine schon angehängte Zahl wird fortgezählt."
  (let [plain (or name "Entity")
        base (or (plain:match "^(.-)%d+$") plain)]
    (var index 2)
    (while (name-taken? data (.. base (tostring index)))
      (set index (+ index 1)))
    (.. base (tostring index))))

(fn follow [renamed text]
  "Die neue Kennung zu text: die Kopie einer mitkopierten Entity, auch für ein Kind eines Exemplars (kennung/kind ->
  neu/kind, Inspektor v2: Blöcke unter einem Kind eines Exemplars gehören zum Teilbaum); sonst nil."
  (or (. renamed text)
      (let [head (text:match "^([^/]+)/")]
        (when (and head (. renamed head)) (.. (. renamed head) (text:sub (+ (length head) 1)))))))

(fn copy-command [block id name after renamed]
  "Befehl add-entity für die Kopie eines Blocks unter der Kennung id; Felder, die auf eine mitkopierte Entity zeigen
  (parent der Kinder), zeigen auf deren Kopie (renamed: alte Kennung -> neue)."
  (let [components []
        prefab (and block.prefab block.prefab.path)
        overrides (icollect [_ override (ipairs (or block.overrides []))]
                    {:target override.target :name override.component.name
                     :fields (field-list-copy override.component.fields)
                     :texts (table-copy override.component.texts)
                     :values (table-copy override.component.values)})
        removes (icollect [_ remove (ipairs (or block.removes []))]
                  {:target remove.target :component remove.component})]
    (each [_ component (ipairs block.components)]
      (let [fields (component-copy component)]
        (each [field value (pairs fields)]
          (if (and (= (type value) :string) (follow renamed value)) (tset fields field (follow renamed value))
              (and (= (type value) :string) (list-of-references? component.name field))
              (tset fields field (pick-values 1 (value:gsub "[^,]+" (fn [part] (follow renamed part)))))
              ;; Liste von Verweisen (items entity): jeder Eintrag folgt seiner Kopie.
              (= (type value) :table)
              (tset fields field (icollect [_ item (ipairs value)] (or (and (= (type item) :string) (follow renamed item)) item)))))
        (table.insert components {:name component.name : fields})))
    (var has-transform false)
    (each [_ component (ipairs components)]
      (when (= component.name :transform) (set has-transform true)))
    (when (not has-transform)
      (table.insert components {:name :transform :fields {:position [0 0 0]}}))
    {:do :add-entity :entity id :name name :components components :after after
     :prefab prefab :overrides overrides :removes removes}))

;;; Kopieren

(fn line-index [data line]
  (var found nil)
  (each [index other (ipairs data.lines) &until found]
    (when (= other line) (set found index)))
  found)

(fn block-lines [data block skip]
  "Die Zeilen eines Blocks samt der Kommentare direkt darüber, als Texte; die Zeile skip fällt weg."
  (let [start (line-index data block.line)
        texts []]
    (var first start)
    (while (let [above (. data.lines (- first 1))]
             (and above (= above.kind :comment) (= above.owner nil) (= above.indent "")))
      (set first (- first 1)))
    (var last start)
    (while (let [following (. data.lines (+ last 1))] (and following (= following.owner block)))
      (set last (+ last 1)))
    (for [index first last]
      (let [line (. data.lines index)]
        (when (not= line skip) (table.insert texts line.text))))
    texts))

(fn subtree [data key]
  "Die Wurzel und ihre Nachfahren in Dateifolge."
  (let [root (st.entity-of data key)
        result [root]]
    (each [_ block (ipairs (st.descendants data key))] (table.insert result block))
    result))

(fn copy-text [data key]
  "Szenentext der Entity key samt ihren Kindern für die Zwischenablage, oder nil und der Grund (Knoten einer glb,
  Kinder einer Vorlage, Kinder an einem Knoten: sie haben keinen eigenen Block, der für sich stehen kann)."
  (let [root (and (= (type key) :string) (st.entity-of data key))]
    (if (not root) (values nil (.. (tostring key) ": kein eigener Block in der Datei"))
        (or root.node (not root.id)) (values nil (.. key ": ein Knoten der glb lässt sich nicht kopieren"))
        (let [blocks (subtree data key)
              blocked (accumulate [found nil _ block (ipairs blocks) &until found]
                        (when (or block.node (not block.id)) block))]
          (if blocked (values nil (.. key ": darunter hängt ein Knoten der glb"))
              (let [parent (. root.by-component :parent)
                    parts ["scene 1"]]
                (each [_ block (ipairs blocks)]
                  (table.insert parts "")
                  (each [_ text (ipairs (block-lines data block (and (= block root) parent parent.line)))]
                    (table.insert parts text)))
                (.. (table.concat parts "\n") "\n")))))))

;;; Einfügen

(fn read-clipboard [text]
  "Liest den Text der Zwischenablage als Szene; nil und Grund, wenn er keine ist oder keine Entity mit Kennung trägt."
  (if (not= (type text) :string) (values nil "die Zwischenablage ist leer")
      (let [(clip reason) (st.read-scene text "Zwischenablage")]
        (if (not clip) (values nil (.. "die Zwischenablage enthält keine Szene (" (tostring reason) ")"))
            (= (length clip.entities) 0) (values nil "die Zwischenablage enthält keine Entity")
            (accumulate [found nil _ block (ipairs clip.entities) &until found] (when (or block.node (not block.id)) block))
            (values nil "die Zwischenablage nennt Knoten einer glb (@…); nur Entities mit Kennung lassen sich einfügen")
            clip))))

(fn text-fields [component renamed]
  "Die Felder einer gelesenen Komponente als Tabelle Feld -> Text, wie er in der Ablage stand (nicht die
  gelesenen Werte; was das Schema dort nicht annahm, fiele sonst still weg und steht so beim Einfügen als Fehler da).
  Ein Text, der eine mitkopierte Kennung nennt, zeigt auf deren neue."
  (let [fields {}]
    (each [_ field (ipairs (or component.fields []))]
      (let [text field.text]
        (tset fields field.key
              (if (and (= (type text) :string) (follow renamed text)) (follow renamed text)
                  ;; Liste von Verweisen (items entity): jeder Eintrag zwischen den Kommas einzeln.
                  (and (= (type text) :string) (list-of-references? component.name field.key))
                  (pick-values 1 (text:gsub "[^,]+" (fn [part] (follow renamed part))))
                  text))))
    fields))

(fn clip-parent [clip block]
  "Der Block der Eltern in der Ablage, sonst nil."
  (let [p (. block.by-component :parent)
        key (and p p.values p.values.entity)]
    ;; Ein Kind eines Exemplars (kennung/kind) hat keinen eigenen Block: Eltern ist dann das Exemplar (Inspektor v2).
    (and key (or (st.entity-of clip key) (let [head (key:match "^([^/]+)/")] (and head (. clip.by-key head)))))))

(fn clip-depth [clip block]
  (var depth 0)
  (var current (clip-parent clip block))
  (for [_ 1 64 &until (not current)]
    (set depth (+ depth 1))
    (set current (clip-parent clip current)))
  depth)

(fn unique-name [data taken name]
  "Ein freier Name wie beim Duplizieren (Wagen → Wagen2), auch gegen die Namen, die derselbe Plan schon vergab."
  (if (not (or (name-taken? data name) (. taken name))) name
      (let [base (or (name:match "^(.-)%d+$") name)]
        (var index 2)
        (while (or (name-taken? data (.. base index)) (. taken (.. base index)))
          (set index (+ index 1)))
        (.. base index))))

(fn forward? [text pending]
  "Ob ein Text (Kennung oder Liste mit Komma) eine Kennung aus pending nennt, auch als kennung/kind."
  (and (= (type text) :string)
       (accumulate [hit false part (string.gmatch text "[^,]+") &until hit]
         (or (= true (. pending part)) (= true (. pending (or (part:match "^([^/]+)/") "")))))))

(fn count-named [block name]
  (accumulate [n 0 _ component (ipairs block.components)] (if (= component.name name) (+ n 1) n)))

(fn paste-plan [data text options]
  "Plant das Einfügen des Szenentexts text in das Dokument data. options: :parent (Kennung der neuen Eltern der
  Wurzeln oder nil), :after (Kennung des Blocks, hinter den die Blöcke kommen, sonst ans Ende), :new-id (Funktion →
  freie Kennung des Dokuments). Liefert {:commands [add-entity …] :roots [neue Kennungen der Wurzeln]}, Eltern vor
  ihren Kindern (sonst stünde ein Verweis parent ins Leere), sonst stabil in der Folge der Ablage; oder nil
  und den Grund. Die Felder kommen als Text der Ablage; was das Ziel nicht annimmt (Schema, Verweis ins Leere,
  unbekannte Komponente), lässt den Befehl und damit das ganze Einfügen scheitern, nichts geht still verloren."
  (let [(clip reason) (read-clipboard text)
        opts (or options {})]
    (if (not clip) (values nil reason)
        (let [renamed {}
              used {}]
          (var missing false)
          (each [_ block (ipairs clip.entities) &until missing]
            (if (and (not (. data.by-key block.key)) (not (. used block.key)))
                (do (tset renamed block.key block.key) (tset used block.key true))
                (do
                  (var fresh nil)
                  (for [_ 1 16 &until fresh]
                    (let [candidate (and opts.new-id (opts.new-id))]
                      (when (and candidate (not (. used candidate)) (not (. clip.by-key candidate)))
                        (set fresh candidate))))
                  (if fresh
                      (do (tset renamed block.key fresh) (tset used fresh true))
                      (set missing true)))))
          (if missing (values nil "keine freie Kennung")
              (let [commands []
                    later []
                    pending {}
                    roots []
                    taken {}
                    order (icollect [index block (ipairs clip.entities)]
                            {: block : index :depth (clip-depth clip block)})]
                (table.sort order (fn [a b] (if (= a.depth b.depth) (< a.index b.index) (< a.depth b.depth))))
                (each [_ fresh (pairs renamed)] (tset pending fresh true))
                (var after opts.after)
                (each [_ item (ipairs order)]
                  (let [block item.block
                        root? (= item.depth 0)
                        id (. renamed block.key)
                        name (if (and root? block.name) (unique-name data taken block.name) block.name)
                        command (copy-command block id name after renamed)]
                    (when (and root? name) (tset taken name true))
                    ;; Felder als Text der Ablage (copy-command nimmt die gelesenen Werte).
                    (each [index component (ipairs block.components)]
                      (tset (. command.components index) :fields (text-fields component renamed)))
                    ;; Block entity-picker: Ein Verweis auf eine Kopie, die erst danach entsteht (die Wurzel nennt ein
                    ;; Kind, etwa in einer Liste von Verweisen), kommt als set-field hinter alle add-entity; sonst
                    ;; lehnte das Dokument ihn als Verweis ins Leere ab.
                    (let [seen {}]
                      (each [index component (ipairs command.components)]
                        (let [name component.name
                              occurrence (do (tset seen name (+ 1 (or (. seen name) 0))) (. seen name))]
                          (when (not= name :parent)
                            (each [_ key (ipairs (let [keys (icollect [k _ (pairs (or component.fields {}))] k)]
                                                   (table.sort keys) keys))]
                              (when (forward? (. component.fields key) pending)
                                (table.insert later {:do :set-field :entity id :component name :field key
                                                     :value (. component.fields key)
                                                     :occurrence (when (> (count-named block name) 1) occurrence)})
                                (tset component.fields key nil))))))
                    (tset pending id nil))
                    (when root?
                      ;; Die Wurzel hängt unter den neuen Eltern (oder oben); was die Ablage an parent nannte, gilt nicht.
                      (for [i (length command.components) 1 -1]
                        (when (= (. command.components i :name) :parent) (table.remove command.components i)))
                      (when opts.parent
                        (table.insert command.components {:name :parent :fields {:entity opts.parent}}))
                      (table.insert roots id))
                    (table.insert commands command)
                    (set after id)))
                (each [_ command (ipairs later)] (table.insert commands command))
                {: commands : roots}))))))

{: copy-text : paste-plan : read-clipboard : subtree : copy-command : copy-name : name-taken?}
