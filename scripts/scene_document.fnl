;; Szenendateien als Dokument: das Format :scene für documents.fnl, mit seinen Befehlen.
;;
;;   (local documents (require :documents))
;;   (local scene-document (require :scene_document))      ; meldet das Format an
;;   (local doc (documents.open-file :scene "scenes/yard.scene"))
;;   (documents.run doc {:do :set-field :entity "kiste" :component :transform :field :position :value [1 0 2]})
;;   (documents.run doc {:do :remove-component :entity "kiste" :component :body})
;;   (documents.run doc {:do :set-field :entity "lampe-2/licht" :component :light :field :color :value [0 1 0]})
;;
;; Die Einheit für changed-at ist die Kennung der Entity, wie by-id sie kennt: eine eigene Kennung, @Knoten einer glb
;; oder ein Kind eines Exemplars (lampe-2/licht). Wohin ein Befehl schreibt, folgt aus der Kennung:
;;   - eigene Kennung: der Block der Entity;
;;   - @Knoten: der Block entity @Knoten (fehlt er, kommt er ans Ende), Herausnehmen als remove @Knoten [Komponente];
;;   - exemplar/kind (Kind eines Exemplars einer Vorlage): override kind komponente feld=… und remove kind
;;     [komponente] im Block des Exemplars; die Vorlage selbst bleibt unberührt. Wer die Vorlage ändern will, öffnet
;;     sie als eigenes Dokument (ihre Kennungen sind dort die eigenen).
;;
;; Befehle (alle Felder außer :do und :entity je nach Befehl):
;;   :set-field        :component :field :value      Feld setzen (legt die Komponente an, wenn sie fehlt)
;;   :reset-field      :component :field             Feld aus der Zeile nehmen (Vorgabe, Wert der glb oder der Vorlage)
;;   :add-component    :component :fields            Komponente mit Feldern (Tabelle Feld -> Wert)
;;   :remove-component :component [:line]            Komponente herausnehmen (:line: am @Knoten nur die Zeile, nie
;;                                                   remove @Knoten komp; für die Aufräumung der Auffüllzeilen)
;;   :settle           :component [:field]           Abweichung gleich dem Erbe herausnehmen
;; Bei mehreren Exemplaren derselben Spielkomponentenart (scene_text) wählt :occurrence (Dateifolge) die Zeile;
;; :set-field, :reset-field, :remove-component und :settle nehmen es an.
;;   :add-entity       [:name :components :after :prefab]   neue Entity (Kennung in :entity; @Knoten: Block an der glb)
;;   :instance-prefab  :prefab [:name :components :after]   neues Exemplar einer Vorlage (wie add-entity mit :prefab)
;;   :remove-entity                                  Entity herausnehmen (auch @Knoten, Kind eines Exemplars)
;;   :restore-entity   [:component]                  remove @Knoten oder remove kind im Exemplar zurücknehmen
;;   :set-parent       :parent                       Eltern setzen (Kennung) oder mit nil lösen
;;   :rename           :name                         Name für Menschen (nil nimmt ihn heraus)
;;   :make-exemplar    :prefab                       Teilbaum als Vorlage herauslösen: der Block wird Exemplar von
;;                                                   :prefab, Kinder und Komponenten außer Lage fallen heraus
;;   :move-entity      :before | :after                Entity samt Kindern in der Datei vor/hinter einen Block setzen
;;                                                   (Folge der Geschwister im Baum)
;;   :rename-asset     :from :to                     eine Datei (oder ein Verzeichnis) heißt jetzt anders: schreibt jeden
;;                                                   Verweis in der Datei um (import, prefab, Felder der Art
;;                                                   asset); ohne :entity
;; Ein Befehl merkt sich beim Ausführen den alten Text des Felds in :old (für das Protokoll). Kennungen ändert kein
;; Befehl (sie sind die Identität über Läufe; eine neue Kennung ist eine neue Entity).
;; Ohne Engine lauffähig.
(local st (require :scene_text))
(local ct (require :component_types))
(local documents (require :documents))

(fn value-text [value]
  "Ein Wert für das Protokoll."
  (if (= (type value) :table)
      (table.concat (icollect [_ part (ipairs value)] (if (= (type part) :number) (st.format-number part) (tostring part)))
                    ",")
      (= (type value) :number) (or (st.format-number value) (tostring value))
      (tostring value)))

(fn split-key [key]
  "Kennung eines Exemplars und Pfad in seiner Vorlage (lampe-2/licht: lampe-2, licht); ohne / nur die Kennung."
  (let [slash (key:find "/" 1 true)]
    (if slash (values (key:sub 1 (- slash 1)) (key:sub (+ slash 1))) key)))

(fn node-name [key]
  (when (= (key:sub 1 1) "@") (key:sub 2)))

(fn target-of [data command]
  "Wohin ein Befehl zielt: :own und der Block; :node, der Block entity @Knoten (oder nil) und der Knotenname;
  :inner, der Block des Exemplars und der Pfad in seiner Vorlage; oder nil und der Grund."
  (let [key command.entity]
    (if (not (and (= (type key) :string) (not= key ""))) (values nil (.. command.do ": :entity fehlt"))
        (node-name key) (values :node (st.entity-of data key) (node-name key))
        (let [(head inner) (split-key key)
              block (st.entity-of data head)]
          (if (and inner (not block)) (values nil (.. head " steht nicht in der Datei (Exemplar für " key ")"))
              inner (values :inner block inner)
              (not block) (values nil (.. key " steht nicht in der Datei"))
              (values :own block))))))

(fn field-text [component key]
  "Der Text eines Felds einer Komponente (auch mit _ statt -), sonst false."
  (var found false)
  (when component
    (each [_ field (ipairs component.fields)]
      (when (or (= field.key key) (= (field.key:gsub "_" "-") (key:gsub "_" "-"))) (set found field.text))))
  found)

(fn occurrence-component [block component occurrence]
  "Die Komponente zum Vorkommen (Dateifolge): scene_text.single-component, die eine Quelle für die Wahl der Zeile.
  nil, wenn es das Vorkommen nicht gibt (kein stiller Rückfall auf die erste Zeile)."
  (let [(entry _) (st.single-component block component occurrence)]
    entry))

(fn done [units ok reason]
  "units, wenn die Änderung gelang (ok), sonst nil und der Grund."
  (if ok units (values nil reason)))

(fn writable [data kind block name]
  "Der Block, in den ein Befehl schreibt: an @Knoten der Block entity @Knoten (fehlt er, kommt er ans Ende)."
  (if (and (= kind :node) (not block)) (st.node-entity data name) block))

(fn block-count [block component]
  "Wie oft die Komponentenart im Block der Entity steht."
  (accumulate [count 0 _ other (ipairs (or (and block block.components) []))]
    (if (= (tostring other.name) (tostring component)) (+ count 1) count)))

(fn single-error [kind block inner component command]
  "Der Grund, aus dem ein Befehl mit :occurrence nicht geht, oder nil: am Kind eines Exemplars gibt es eine Zeile
  override je Komponente, am @Knoten so viele Vorkommen wie Blockzeilen (mindestens eines, die glb-Art)."
  (let [occurrence command.occurrence]
    (when occurrence
      (if (and (= kind :inner) (> occurrence 1))
          (.. "override " inner " " (tostring component) ": ein Kind eines Exemplars hat je Komponente nur eine Zeile"
              " (Vorkommen " occurrence " gibt es dort nicht)")
          (and (= kind :node) (> occurrence (math.max 1 (block-count block component))))
          (.. "Komponente " (tostring component) " hat am Knoten " (tostring command.entity) " kein " occurrence
              ". Vorkommen")))))

(fn set-field [data command]
  "Befehl set-field: ein Feld setzen (legt die Komponente an, wenn sie fehlt)."
  (let [(kind block inner) (target-of data command)
        {: component : field : value} command
        problem (single-error kind block inner component command)]
    (if (not kind) (values nil block)
        problem (values nil problem)
        (= kind :inner)
        (let [override (st.override-of block inner component)]
          (set command.old (field-text (and override override.component) field))
          (let [(ok why) (st.set-override data block inner component field value)]
            ;; Erbe: eine neue Zeile override gehört dem Editor (settle darf sie wieder herausnehmen).
            (when (and ok (not override))
              (let [made (st.override-of block inner component)]
                (when made (set made.made-here true))))
            (done [command.entity] ok why)))
        (let [fresh-block (= block nil)
              (block reason) (writable data kind block inner)]
          (if (not block) (values nil reason)
              (let [fresh-line (= nil (occurrence-component block component command.occurrence))]
                (set command.old (field-text (occurrence-component block component command.occurrence) field))
                (let [(ok why) (st.set-field data block component field value command.occurrence)]
                  ;; Erbe: Was dieser Befehl anlegt (Block entity @Knoten, Komponentenzeile), darf settle wieder
                  ;; herausnehmen; was schon in der Datei stand, nie. Die Tabellen sind neu, die Marke gehört ihnen
                  ;; (Rückgängig nimmt sie samt Marke, Wiederholen legt sie neu an).
                  (when ok
                    (when fresh-block (set block.made-here true))
                    (let [entry (. block.by-component component)]
                      (when (and fresh-line entry) (set entry.made-here true))))
                  (done [command.entity] ok why))))))))

(fn commented? [data line owner]
  "Ob eine Zeile einen Kommentar trägt: am Zeilenende oder als Kommentarzeile direkt darüber (desselben Besitzers)."
  (var at nil)
  (each [index other (ipairs data.lines) &until at] (when (= other line) (set at index)))
  (let [above (and at (. data.lines (- at 1)))]
    (or (and line.tail (not= nil (line.tail:find "#" 1 true)))
        (and above (= above.kind :comment) (or (= above.owner owner) (= owner nil)))
        false)))

(fn block-commented? [data block]
  "Ob ein Block irgendwo einen Kommentar trägt (Kopfzeile, Zeilen darin, direkt darüber)."
  (or (commented? data block.line nil)
      (accumulate [found false _ line (ipairs data.lines) &until found]
        (or (and (= line.owner block) (= line.kind :comment))
            (and (= line.owner block) line.tail (not= nil (line.tail:find "#" 1 true)))))))

(fn later-same-kind? [block entry]
  "Ob im Block hinter der Zeile entry noch eine Zeile derselben Komponentenart steht. Dann hält entry als leere Zeile
  den Rang: Nähme settle sie heraus, rückte die nächste Zeile auf ihren Rang und verschmölze still mit dem Erbe."
  (var after false)
  (var found false)
  (each [_ other (ipairs (or (and block block.components) [])) &until found]
    (if (= other entry) (set after true)
        (and after (= (tostring other.name) (tostring entry.name))) (set found true)))
  found)

(fn reset-field [data command]
  "Befehl reset-field: ein Feld aus der Zeile nehmen (es gilt die Vorgabe, der Wert der glb oder der Vorlage)."
  (let [(kind block inner) (target-of data command)
        {: component : field} command
        problem (single-error kind block inner component command)]
    (if (not kind) (values nil block)
        problem (values nil problem)
        (= kind :inner)
        (let [override (st.override-of block inner component)]
          (set command.old (field-text (and override override.component) field))
          (done [command.entity] (st.reset-override data block inner component field)))
        (not block) (values nil (.. command.entity " steht nicht in der Datei"))
        (do
          (set command.old (field-text (occurrence-component block component command.occurrence) field))
          (done [command.entity] (st.reset-field data block component field command.occurrence))))))

(fn settle [data command]
  "Befehl settle (Erbe): nimmt am Knoten einer glb oder in einem Exemplar heraus, was dem Geerbten gleicht. Mit :field
  das Feld; danach eine leer gewordene Komponentenzeile, wenn die Quelle die Komponente hat (:inherited-component)
  und hinter ihr keine Zeile derselben Art mehr steht (sonst hielte sie den Rang), und einen Block entity @Knoten
  ohne Komponente und Namen. Ändert nichts, wenn nichts zu tun ist."
  (let [(kind block inner) (target-of data command)
        {: component : field} command
        problem (single-error kind block inner component command)]
    (if (not kind) (values nil block)
        problem (values nil problem)
        (= kind :inner)
        ;; Das letzte Feld einer Zeile override nimmt settle nur heraus, wenn der Editor die Zeile angelegt hat und
        ;; kein Kommentar daran steht; eine Zeile aus der Datei bleibt mit ihrem Wert.
        (let [override (st.override-of block inner component)
              last? (and override (= (length override.component.fields) 1))]
          (if (and field override (field-text override.component field)
                   (or (not last?) (and override.made-here (not (commented? data override.line block)))))
              (done [command.entity] (st.reset-override data block inner component field))
              [command.entity]))
        (not block) [command.entity]
        (do
          (var ok true)
          (var reason nil)
          ;; Das Vorkommen wählt die Zeile; ohne Angabe die erste.
          (let [entry (occurrence-component block component command.occurrence)]
            (when (and field entry (field-text entry field))
              (set (ok reason) (st.reset-field data block component field command.occurrence)))
            ;; Nur, was der Editor selbst angelegt hat und was keinen Kommentar trägt: Eine Zeile
            ;; oder ein Block aus der Datei bleibt, auch leer; Kommentare bleiben immer.
            (let [entry (occurrence-component block component command.occurrence)]
              (when (and ok entry entry.made-here command.inherited-component (= (length entry.fields) 0)
                         (not (commented? data entry.line block))
                         ;; Steht dahinter noch eine Zeile derselben Art, bleibt die leere Zeile stehen und hält
                         ;; den Rang; sonst verschmölze das eigene Vorkommen still mit dem geerbten.
                         (not (later-same-kind? block entry)))
                (set (ok reason) (st.remove-component data block component command.occurrence)))))
          (when (and ok (= kind :node) block.made-here (= (length block.components) 0) (not block.name)
                     (not (block-commented? data block)))
            (set (ok reason) (st.remove-entity data block)))
          (done [command.entity] ok reason)))))

(fn add-component [data command]
  "Befehl add-component: eine Komponente mit Feldern (am Kind eines Exemplars als override)."
  (let [(kind block inner) (target-of data command)
        {: component : fields} command]
    (if (not kind) (values nil block)
        ;; Ebenso am Kind eines Exemplars: remove kind komp fällt, die Vorlage gilt wieder.
        (and (= kind :inner)
             (accumulate [found false _ remove (ipairs (or block.removes [])) &until found]
               (and (= remove.target inner) (= remove.component (tostring component)))))
        (done [command.entity] (st.restore-inner data block inner (tostring component)))
        (= kind :inner)
        (let [keys (icollect [key (pairs (or fields {}))] key)]
          (table.sort keys)
          (if (= (length keys) 0) (values nil (.. "override " inner " " (tostring component) ": ohne Feld nichts zu überschreiben"))
              (st.override-of block inner component)
              (values nil (.. "override " inner " " component " steht schon im Block " block.key))
              (do
                (var problem nil)
                (each [_ key (ipairs keys) &until problem]
                  (let [(ok reason) (st.set-override data block inner component key (. fields key))]
                    (when (not ok) (set problem reason))))
                (if problem (values nil problem) [command.entity]))))
        ;; Erbe: An einem Knoten der glb holt „Komponente ergänzen“ eine mit remove @Knoten komp herausgenommene
        ;; zurück: Die Abweichung remove fällt, es gilt wieder, was die glb sagt; die Vorgaben des Menüs (body
        ;; kind=static) kommen nicht als Überschreibung dazu.
        (and (= kind :node)
             (accumulate [found false _ remove (ipairs data.removes) &until found]
               (and (= remove.node inner) (= remove.component (tostring component)))))
        (done [command.entity] (st.restore-node data inner (tostring component)))
        (let [fresh-block (= block nil)
              (block reason) (writable data kind block inner)]
          (if (not block) (values nil reason)
              (let [(ok why) (st.add-component data block component fields)]
                ;; Erbe: Ein hier angelegter Block entity @Knoten gehört dem Editor; settle darf ihn wieder
                ;; herausnehmen, wenn seine letzte Zeile fort ist.
                (when (and ok fresh-block) (set block.made-here true))
                (done [command.entity] ok why)))))))

(fn remove-node-line [data block component command]
  "Nimmt am @Knoten nur die Zeile (`:line`, für die Aufräumung der Auffüllzeilen), nie `remove @Knoten komp`: Der
  Knoten trägt die Art danach weiter, die glb gilt. Einen leer gewordenen Block entity @Knoten nimmt sie mit, wenn
  der Editor ihn angelegt hat (wie settle: kein Name, kein Kommentar). Liefert die Einheit."
  (let [(ok reason) (st.remove-component data block component command.occurrence)]
    (if (not ok) (values nil reason)
        (if (and block.made-here (= (length block.components) 0) (not block.name)
                 (not (block-commented? data block)))
            (done [command.entity] (st.remove-entity data block))
            (done [command.entity] ok reason)))))

(fn remove-component [data command]
  "Befehl remove-component: eine Komponente herausnehmen (an @Knoten und Kindern eines Exemplars als remove). Steht die
  Art im Block eines @Knoten mehrfach, nimmt ein Vorkommen nur seine Zeile; erst die letzte schreibt
  `remove @Knoten komp` (eine Zeile daneben neben einer Komponente im Block wäre ein Zeilenfehler). Ein Vorkommen
  außerhalb der Zeilen wird abgelehnt statt still die erste Zeile zu nehmen. Mit :line nimmt sie am @Knoten auch die
  letzte Zeile nur heraus (Aufräumung der Auffüllzeilen; kein remove, kein stehen bleibender leerer Block)."
  (let [(kind block inner) (target-of data command)
        component command.component
        problem (single-error kind block inner component command)]
    (if (not kind) (values nil block)
        problem (values nil problem)
        (= kind :inner) (done [command.entity] (st.remove-inner data block inner component))
        (and (= kind :node) command.line)
        (if (not block) (values nil (.. command.entity " steht nicht in der Datei"))
            (remove-node-line data block component command))
        (and (= kind :node) command.occurrence (> (block-count block component) 1))
        (done [command.entity] (st.remove-component data block component command.occurrence))
        ;; An einem Knoten der glb: Er hat die Komponente danach nicht, gleich ob sie aus der glb oder dem Block kam.
        (= kind :node) (done [command.entity] (st.remove-node data inner component))
        (done [command.entity] (st.remove-component data block component command.occurrence)))))

(fn add-entity [data command]
  "Befehl add-entity: eine neue Entity mit Kennung (oder ein Block entity @Knoten), wahlweise als Exemplar."
  (let [key command.entity
        node (and (= (type key) :string) (node-name key))
        after (and command.after (st.entity-of data command.after))]
    (if (not (and (= (type key) :string) (not= key ""))) (values nil (.. command.do ": :entity fehlt"))
        (and command.after (not after)) (values nil (.. command.after " steht nicht in der Datei (:after)"))
        (let [(entity reason) (st.add-entity data {:id (when (not node) key) : node :name command.name
                                                   :components command.components :prefab command.prefab
                                                   :overrides command.overrides :removes command.removes}
                                             after)]
          (if entity [key] (values nil reason))))))

(fn instance-prefab [data command]
  "Befehl instance-prefab: ein neues Exemplar der Vorlage :prefab."
  (if (not command.prefab) (values nil "instance-prefab: :prefab fehlt")
      (add-entity data command)))

(fn remove-entity [data command]
  "Befehl remove-entity: eine Entity herausnehmen (@Knoten: remove @Knoten; Kind eines Exemplars: remove kind)."
  (let [(kind block inner) (target-of data command)]
    (if (not kind) (values nil block)
        (= kind :inner) (done [command.entity] (st.remove-inner data block inner nil))
        (= kind :node) (done [command.entity] (st.remove-node data inner nil))
        (done [command.entity] (st.remove-entity data block)))))

(fn restore-entity [data command]
  "Befehl restore-entity: remove @Knoten oder remove kind im Exemplar zurücknehmen."
  (let [(kind block inner) (target-of data command)]
    (if (not kind) (values nil block)
        (= kind :inner) (done [command.entity] (st.restore-inner data block inner command.component))
        (= kind :node) (done [command.entity] (st.restore-node data inner command.component))
        (values nil (.. command.entity ": nur @Knoten und Kinder von Exemplaren lassen sich zurückholen")))))

(fn set-parent [data command]
  "Befehl set-parent: Eltern setzen (Kennung) oder mit nil lösen."
  (let [(kind found name) (target-of data command)]
    (if (not kind) (values nil found)
        (= kind :inner) (values nil (.. command.entity ": Eltern eines Kinds einer Vorlage ändert die Vorlage"))
        (let [(block reason) (writable data kind found name)
              parent (and block (. block.by-component :parent))]
          (set command.old (field-text parent :entity))
          (if (not block) (values nil reason)
              (= command.parent nil)
              (if parent (done [command.entity] (st.remove-component data block :parent))
                  (values nil (.. command.entity " hat keine Eltern")))
              (done [command.entity] (st.set-field data block :parent :entity command.parent)))))))

(fn rename [data command]
  "Befehl rename: den Namen für Menschen setzen (nil nimmt ihn heraus)."
  (let [(kind block) (target-of data command)]
    (if (not kind) (values nil block)
        (not= kind :own) (values nil (.. command.entity ": nur Entitäten mit eigener Kennung haben einen Namen hier"))
        (do
          (set command.old (or block.name false))
          (done [command.entity] (st.set-name data block command.name))))))

(fn moved [path from to]
  "Der neue Pfad, wenn path die Datei from ist oder darunter liegt (from ein Verzeichnis), sonst nil."
  (if (= path from) to
      (and (> (length path) (length from)) (= (path:sub 1 (+ (length from) 1)) (.. from "/")))
      (.. to (path:sub (+ (length from) 1)))))

(fn rename-asset [data command]
  "Befehl rename-asset: jeden Verweis auf die Datei :from (oder unter dem Verzeichnis :from) auf :to umschreiben:
  Zeilen import und prefab, Felder der Art asset (auch in override), ein Knoten hinter # bleibt. Einheiten: die
  Kennungen der Blöcke, bei import \"import <neuer Pfad>\". Abgelehnt (nichts geändert), wenn es keinen Verweis gibt
  oder eine Umschreibung abgelehnt wird."
  (let [{: from : to} command]
    (if (not (and (= (type from) :string) (not= from "") (= (type to) :string) (not= to "")))
        (values nil "rename-asset: :from und :to fehlen")
        (let [found (st.references data (fn [path] (moved path from to)))
              units []
              seen {}]
          (var problem nil)
          (fn unit [text] (when (not (. seen text)) (tset seen text true) (table.insert units text)))
          (each [_ ref (ipairs found) &until problem]
            (let [new (.. (moved ref.path from to) ref.node)]
              (match ref.kind
                :import (let [(entry reason) (st.set-import data ref.path (.. (moved ref.path from to)))]
                          (if entry (unit (.. "import " (moved ref.path from to))) (set problem reason)))
                :prefab (let [(entity reason) (st.set-prefab data (st.entity-of data ref.entity) (moved ref.path from to))]
                          (if entity (unit ref.entity) (set problem reason)))
                :asset (let [block (st.entity-of data ref.entity)
                             (done reason) (if ref.target
                                               (st.set-override data block ref.target ref.component ref.field new)
                                               (st.set-field data block ref.component ref.field new))]
                         (if done (unit ref.entity) (set problem reason))))))
          (if problem (values nil problem)
              (= (length units) 0) (values nil (.. from ": kein Verweis in der Datei"))
              units)))))

(fn move-entity [data command]
  "Befehl move-entity: die Entity mit eigener Kennung samt ihren Kindern in der Datei vor den Block :before oder
  hinter den Block :after (samt dessen Kindern) setzen. Die Folge der Geschwister im Szenenbaum ist die Folge der
  Datei. Einheiten: die bewegten Kennungen."
  (let [block (and (= (type command.entity) :string) (st.entity-of data command.entity))
        anchor-key (or command.before command.after)
        anchor (and anchor-key (st.entity-of data anchor-key))
        group (if block (st.descendants data command.entity) [])]
    (when block (table.insert group 1 block))
    (let [moving {}]
      (each [_ entity (ipairs group)] (tset moving entity true))
      (if (not block) (values nil (.. (tostring command.entity) " steht nicht in der Datei"))
          (or block.node (not block.id)) (values nil (.. command.entity ": nur Entitäten mit eigener Kennung lassen sich verschieben"))
          (not (= (type anchor-key) :string)) (values nil "move-entity: :before oder :after fehlt")
          (not anchor) (values nil (.. anchor-key " steht nicht in der Datei"))
          (. moving anchor) (values nil (.. anchor-key " liegt im verschobenen Teilbaum"))
          (let [before (if command.before
                           anchor
                           ;; Hinter :after samt seinen Kindern, die direkt dahinter stehen (ein Kind weit
                           ;; hinten in der Datei zählt nicht, sonst spränge der Block über andere Geschwister).
                           (select 2 (st.behind data anchor-key moving)))
                (done reason) (st.move-blocks data group before)]
            (if done (icollect [_ entity (ipairs group)] entity.key) (values nil reason)))))))

(local commands {:rename-asset rename-asset :set-field set-field :reset-field reset-field :add-component add-component
                 :remove-component remove-component :add-entity add-entity :instance-prefab instance-prefab
                 :remove-entity remove-entity :restore-entity restore-entity :set-parent set-parent :rename rename
                 :settle settle
                 ;; Hoch/Runter schieben im Szenenbaum.
                 :move-entity move-entity
                 ;; „Als Vorlage speichern“ (scene_text_prefab.fnl).
                 :make-exemplar (. (require :scene_text_prefab) :make-exemplar)})

(fn describe [command]
  "Eine Zeile für das Protokoll, etwa: set-field kiste transform.position=1,0,2 (vorher 0,0,0)."
  (let [what (.. (tostring command.do) " " (tostring command.entity))
        before (if (= command.old false) " (vorher nichts)"
                   (not= command.old nil) (.. " (vorher " (value-text command.old) ")")
                   "")]
    (match command.do
      :set-field (.. what " " (tostring command.component) "." (tostring command.field) "=" (value-text command.value)
                     before)
      :reset-field (.. what " " (tostring command.component) "." (tostring command.field) before)
      :settle (.. what " " (tostring command.component) (if command.field (.. "." command.field) ""))
      :add-component (.. what " " (tostring command.component))
      :remove-component (.. what " " (tostring command.component))
      :add-entity (.. what (if command.prefab (.. " prefab " command.prefab) ""))
      :instance-prefab (.. what " prefab " (tostring command.prefab))
      :restore-entity (.. what (if command.component (.. " " command.component) ""))
      :set-parent (.. what " parent=" (tostring command.parent) before)
      :rename (.. what " \"" (tostring command.name) "\"" before)
      :rename-asset (.. "rename-asset " (tostring command.from) " -> " (tostring command.to))
      :make-exemplar (.. what " prefab " (tostring command.prefab))
      :move-entity (.. what (if command.before (.. " vor " command.before) (.. " hinter " (tostring command.after))))
      _ what)))

(fn slot [command]
  "Befehle desselben Felds derselben Entity ersetzen einander in einer Gruppe (Ziehen); das Vorkommen gehört dazu, damit
  zwei Exemplare derselben Art nicht einander ersetzen."
  (when (= command.do :set-field)
    (.. (tostring command.entity) " " (tostring command.component) " " (tostring command.field)
        (if command.occurrence (.. " " (tostring command.occurrence)) ""))))

(fn read [text name]
  "Liest den Text einer Szenendatei (scene_text.read-scene)."
  (st.read-scene text name))

(local no-fields [])

(fn field-value [component key]
  "Der gelesene Wert eines Felds einer Komponente (Feld auch mit _ statt - geschrieben): aus den Werten der
  gelesenen Komponente, sonst der Text der Zeile. nil, wenn das Feld nicht dasteht."
  (var found nil)
  (each [_ field (ipairs (or (and component component.fields) no-fields)) &until (not= found nil)]
    (when (or (= field.key key) (= (field.key:gsub "_" "-") (key:gsub "_" "-")))
      (let [normal (pick-values 1 (field.key:gsub "_" "-"))]
        (var value (. component.values normal))
        (when (= value nil) (set value (. component.values field.key)))
        ;; Eine Spielkomponente, deren Schema erst nach dem Lesen der Szene bekannt wurde (Editor: aus dem Quelltext).
        (when (and (= value nil) component.game)
          (let [schema-field (ct.field-of component.name normal)]
            (when schema-field (set value (ct.read-value schema-field (. component.texts field.key))))))
        (set found (if (not= value nil) value (. component.texts field.key))))))
  found)

(fn value-at [data unit component field occurrence]
  "Der gelesene Wert eines Felds der Einheit (eigene Kennung, @Knoten oder Kind eines Exemplars) für das
  Dokumentmodell und die Bindung an Oberflächen: aus den Werten der gelesenen Komponente, sonst ihr Text.
  occurrence wählt bei mehreren Exemplaren derselben Art das Vorkommen in Dateifolge; ein Vorkommen außerhalb der
  Zeilen gibt es nicht (nil, nicht die erste Zeile). nil auch, wenn es die Einheit, die Komponente oder das Feld nicht
  gibt."
  (let [(head inner) (split-key unit)
        block (st.entity-of data head)]
    (when block
      (let [found (if inner
                      (and (or (not occurrence) (= occurrence 1))
                           (let [override (st.override-of block inner component)]
                             (and override override.component)))
                      (occurrence-component block component occurrence))]
        (when found (field-value found field))))))

(local format {: read :write st.write-scene : commands : describe : slot :value value-at})
(documents.register-format :scene format)

(fn new-id [doc draw]
  "Eine Kennung aus zwölf Hexziffern, die im Dokument noch frei ist (draw wie scene_text.new-id)."
  (st.new-id doc.data draw))

{: format : new-id : split-key : moved}
