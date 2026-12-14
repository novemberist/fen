;; Szenenbaum — der Dokumentbaum mit Sichtbarkeit und Sperre, Umhängen als ein Zug (ein Schritt der Geschichte),
;; Umbenennen. Der Baum ist ui_widgets_data_tree (flache Vorordnung, Auf-/Zuklappen, Auswahl, Tasten, Ziehen); die
;; Zeilen kommen aus dem Dokument, geändert wird nur über Befehle. Sichtbarkeit ist `look.visible` (ein Befehl),
;; die Sperre ist Zustand des Editors (kein Feld des Schemas).
;;
;; Jede Zeile trägt rechts Auge und Schloss als eigene Umschalter (ein Klick schaltet nur diese Entity und
;; ändert weder Auswahl noch Fokus); die Sperre gilt nur im 3D-Fenster, im Baum bleibt jede Zeile wählbar, umhängbar
;; und umbenennbar. Ein Doppelklick bearbeitet den Namen in der Zeile (Eingabe übernimmt, Escape bricht ab). Umhängen behält die Weltlage
;; (`scene_transforms.fnl`, eine Gruppe mit set-parent und transform). Die rechte Taste öffnet ein Kontextmenü (neue
;; Entity, duplizieren, entfernen, Eltern lösen, auf Eltern zurücksetzen, umbenennen, Komponenten); Einträge, die die
;; Anwendung ausführt, meldet der Baum über :on-command.
;;
;;   (local tree (require :ui_widgets_editor_tree))
;;   (tree.add-root :main root routes)
;;   (local scene-tree (tree.create {:parent root :rect [20 20 320 400] :doc doc :font fonts.body :size 13
;;                                   :on-select "selected" :on-command "tree-command"}))
;;   (tree.set-document scene-tree doc)  (tree.toggle-visible scene-tree)  (tree.move scene-tree 2 1)
;;   (tree.begin-rename scene-tree 2)
;;
;; Rückrufe als Namen; der Schritt holt sie aus der Tabelle des aktuellen Skripts (nach F5 neu). Der Zustand liegt in
;; engine.state.ui-widgets-editor-tree (übersteht F5). Keine Tabellen je Schritt: neu aufgestellt wird nur bei
;; geändertem Dokumentstand oder nach einem Befehl. Ein Filterfeld über dem Baum filtert nach Name oder Komponente.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local menus (require :ui_widgets_menus))
(local command-icons (require :command_icons))
(local data-tree (require :ui_widgets_data_tree))
(local data-view (require :ui_widgets_data_view))
(local rect-source (require :ui_widgets_rect))
(local documents (require :documents))
(local model (require :ui_widgets_editor_model))
(local transforms (require :scene_transforms))
(local icon-names (require :icon_names))

(local metrics (require :ui_metrics))

(fn toolbar-height [] (metrics.get :toolbar-height))

(fn store []
  (when (not engine.state.ui-widgets-editor-tree)
    (set engine.state.ui-widgets-editor-tree {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-editor-tree)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "tree-" state.counter)))

(fn user-call [record name a b c]
  (when (and name record.callbacks)
    (let [callback (. record.callbacks name)]
      (when callback (callback record a b c)))))

(fn pixel-size [size]
  "Bildpunkte einer Symbolgröße in Einheiten (dp mit Skalierung, sonst eins zu eins)."
  (let [scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)]
    (math.floor (+ 0.5 (* size scale)))))

;; --- Aufstellen ---

(fn rows-of [record]
  "Die Zeilen des Baums; Symbole nach den Komponenten (game-icons: Symbole der Spielkomponenten), ein unbekanntes
  Symbol zeigt die Marke. template-children führt die Kinder eines
  Exemplars aus seiner Vorlage."
  (when record.template-pass (record.template-pass true))
  (let [rows (model.tree-rows record.doc.data record.locked record.expanded record.query record.game-icons
                              record.template-children
                              (and record.import-children (record.import-children)))]
    (when record.template-pass (record.template-pass false))
    (each [_ row (ipairs rows)]
      (set row.symbol (or (icon-names.known row.symbol) (icon-names.known "marker")))
      ;; :symbol-role (Funktion Symbol Spielkomponente? → Rollenname oder nil) färbt das Artsymbol.
      (when record.symbol-role (set row.symbol-role (record.symbol-role row.symbol row.symbol-game))))
    rows))

(fn all-rows [record]
  "Alle Zeilen des Baums unabhängig von Aufklappung und Filter, in derselben Folge und mit denselben Namen und Symbolen
  (Auswahl eines Verweisfelds im Inspektor)."
  (when record.template-pass (record.template-pass true))
  (let [rows (model.tree-rows record.doc.data record.locked {} "" record.game-icons record.template-children
                              (and record.import-children (record.import-children)))]
    (when record.template-pass (record.template-pass false))
    (each [_ row (ipairs rows)]
      (set row.symbol (or (icon-names.known row.symbol) (icon-names.known "marker")))
      (when record.symbol-role (set row.symbol-role (record.symbol-role row.symbol row.symbol-game))))
    rows))

(fn filter-status [record]
  "Statuszeile des Baums: Trefferzahl beim Filtern, sonst leer."
  (if (= (or record.query "") "")
      ""
      (t :w.editor_tree.hits {:n (length record.nodes)})))

(fn index-of [record key]
  (var found 0)
  (each [index node (ipairs record.nodes) &until (> found 0)]
    (when (= node.id key) (set found index)))
  found)

(fn untouched-rename [record]
  "Kennung des Knotens, dessen Name gerade in der Zeile bearbeitet wird, solange das Feld den Fokus hat und noch den
  Namen vom Beginn zeigt (nichts getippt); sonst nil."
  (let [view (and record.tree record.tree.view)
        edit (and view view.edit)
        renaming record.renaming
        field (and edit edit.field edit.field.field)]
    (when (and renaming field (engine.element? field) (= (engine.focused-element) field)
               (= (engine.element-text field) renaming.label))
      renaming.key)))

(var begin-rename nil)

(fn rebuild [record]
  "Stellt die Zeilen aus dem Dokument neu auf; Auswahl und Auf-/Zuklappen bleiben an den Kennungen. Ein unverändertes
  Umbenennfeld bleibt (Strg+Z daraus geht an das Dokument, der Neubau beendete das Umbenennen sonst stumm); es zeigt danach den Namen aus dem Dokument, ganz markiert."
  (let [renaming (untouched-rename record)
        rows (rows-of record)]
    (set record.nodes rows)
    (data-tree.set-nodes record.tree rows)
    ;; Die Auswahl hängt an der Kennung, nicht an der Stelle: Nach dem Umhängen stehen die Zeilen anders.
    (when record.current-key
      (let [index (index-of record record.current-key)]
        (when (> index 0) (data-tree.select-node record.tree index))))
    (when renaming
      (let [index (index-of record renaming)]
        (when (> index 0) (begin-rename record index))))
    (set record.revision (documents.revision record.doc))
    ;; Zähler der Neubauten (auch Filter): daran erkennt der Abgleich der Auswahl, dass neue Zeilen stehen.
    (set record.builds (+ (or record.builds 0) 1))
    ;; Fassung der Vorschau (sie stellt Vorlagen neu auf); daran baut der Baum die Zeilen der Exemplare neu.
    (set record.structure (and record.structure-of (record.structure-of)))
    (when record.status (basic.set-text record.status (or record.error (filter-status record))))
    record))

(fn set-filter [record query]
  "Filtert den Baum nach Name oder Komponente (leer zeigt alle Zeilen); liefert die Zahl der sichtbaren Zeilen."
  (set record.query (string.lower (or query "")))
  (set record.error nil)
  (rebuild record)
  (length record.nodes))

(fn current-key [record]
  (let [index (data-tree.selected record.tree)]
    (or (and (. record.nodes index) (. record.nodes index :id)) record.current-key)))

(fn current-node [record]
  (let [index (index-of record (current-key record))]
    (and (> index 0) (. record.nodes index))))

;; --- Befehle ---

(fn change [record command label]
  "Führt einen Befehl des Dokuments aus; bei einem Zug als Gruppe (ein Rückgängig)."
  (let [doc record.doc]
    (if label
        (do
          (documents.begin-group doc label)
          (let [(units reason) (documents.replace doc command)]
            (if units
                (do (documents.end-group doc) (rebuild record) units)
                (do (documents.cancel-group doc) (set record.error reason) (values nil reason)))))
        (let [(units reason) (documents.replace doc command)]
          (if units
              (do (rebuild record) units)
              (do (set record.error reason) (values nil reason)))))))

(fn change-all [record commands label]
  "Mehrere Befehle als eine Gruppe (ein Schritt der Geschichte); scheitert einer, wird die Gruppe zurückgenommen."
  (let [doc record.doc]
    (documents.begin-group doc label)
    (var failed nil)
    (var units [])
    (each [_ command (ipairs commands) &until failed]
      (let [(done reason) (documents.run doc command)]
        (if done
            (each [_ unit (ipairs done)] (table.insert units unit))
            (set failed (or reason "abgelehnt")))))
    (if failed
        (do (documents.cancel-group doc) (set record.error failed) (rebuild record) (values nil failed))
        (do (documents.end-group doc) (rebuild record) units))))

(fn node-of-key [record key]
  (let [index (index-of record key)]
    (and (> index 0) (. record.nodes index))))

(fn toggle-visible-key [record key]
  "Sichtbarkeit einer Entity als Befehl (look.visible); die Auswahl bleibt."
  (let [node (node-of-key record key)]
    (if node
        (change record {:do :set-field :entity node.id :component :look :field :visible
                        :value (not node.visible)})
        (values nil (t :w.editor_tree.no_node)))))

(fn toggle-lock-key [record key]
  "Sperrt oder entsperrt eine Entity (Zustand des Editors; kein Befehl, kein Feld im Schema)."
  (let [node (node-of-key record key)]
    (when node
      (tset record.locked node.id (if node.locked nil true))
      (rebuild record)
      (user-call record record.on-lock node.id (not node.locked)))
    record))

(fn toggle-visible [record]
  "Sichtbarkeit des gewählten Knotens als Befehl (look.visible); Kürzel und Drehbücher."
  (let [node (current-node record)]
    (if node (toggle-visible-key record node.id) (values nil (t :w.editor_tree.no_node_chosen)))))

(fn toggle-lock [record]
  "Sperre des gewählten Knotens (Kürzel und Drehbücher)."
  (let [node (current-node record)]
    (when node (toggle-lock-key record node.id))
    record))

(fn world-options [record]
  (when record.world-of {:world-of record.world-of}))

(fn reparent [record key target]
  "Hängt key unter target (nil: Eltern lösen) und behält die Weltlage: set-parent und transform in einer Gruppe."
  (let [template? (fn [wanted] (let [node (and wanted (node-of-key record wanted))] (and node node.template)))
        (allowed refusal) (if (or (template? key) (template? target))
                              ;; Die Eltern eines Vorlagenkinds gehören der Vorlage; darunter hängt auch nichts.
                              (values nil (t :w.editor_tree.template_no_parent))
                              record.allow-parent (record.allow-parent key target)
                              true)
        (commands reason) (if allowed
                              (transforms.reparent-commands record.doc.data key target (world-options record))
                              (values nil refusal))]
    (if commands
        (change-all record commands (if target (t :w.editor_tree.reparent) (t :w.editor_tree.unparent)))
        (do (set record.error reason) (values nil reason)))))

(fn reset-to-parent [record key]
  "Setzt die relative Lage eines Kinds auf den Elternteil (Ort 0, Drehung 0, Größe 1); ein Schritt der Geschichte."
  (let [(commands reason) (transforms.reset-commands record.doc.data (or key (current-key record)))]
    (if commands
        (change-all record commands (t :w.editor_tree.reset_to_parent))
        (do (set record.error reason) (values nil reason)))))

(fn reset-transform [record key]
  "Setzt Ort, Drehung und Größe auf die Vorgabe (ein Schritt der Geschichte, rückgängig machbar)."
  (let [(commands reason) (transforms.reset-transform-commands record.doc.data (or key (current-key record)))]
    (if commands
        (change-all record commands (t :w.editor_tree.reset_transform))
        (do (set record.error reason) (values nil reason)))))

(var move-beside nil)

(fn siblings? [record a b]
  "Ob a und b eigene Blöcke mit denselben Eltern sind (Ziehen ordnet dann um)."
  (let [data record.doc.data
        own (fn [key] (let [block (. data.by-key key)] (and block (not block.node) block.id)))]
    (and (own a) (own b) (= (transforms.parent-key data a) (transforms.parent-key data b)))))

(fn move [record from-index to-index zone]
  "Hängt den Knoten from unter den Knoten to (ein Schritt „Umhängen“, die Weltlage bleibt). Gesperrte Knoten lassen
  sich im Baum umhängen (die Sperre gilt nur im 3D-Fenster). zone :before oder :after auf einem
  Bruder (dieselben Eltern) ordnet um statt umzuhängen; auf einer Zeile anderer Ebene gilt die ganze Zeile."
  (let [from (and (. record.nodes from-index) (. record.nodes from-index :id))
        to (and (. record.nodes to-index) (. record.nodes to-index :id))]
    (if (not (and from to))
        (values nil (t :w.editor_tree.no_target))
        (= from to) (values nil (t :w.editor_tree.same_node))
        (and (or (= zone :before) (= zone :after)) (siblings? record from to))
        (move-beside record from to zone)
        (reparent record from to))))

;; Geschwister hoch und runter schieben. Die Folge der Geschwister im Baum ist die Folge ihrer
;; Blöcke in der Datei; ein Schritt setzt den Block (samt Kindern) vor den vorigen oder hinter den nächsten Bruder.

(fn own-block? [block] (and block (not block.node) block.id true))

(fn sibling-keys [record key]
  "Kennungen der Geschwister von key mit eigenem Block (dieselben Eltern), in Dateifolge, key eingeschlossen; nil,
  wenn key keinen eigenen Block hat."
  (let [data record.doc.data
        block (. data.by-key key)]
    (when (own-block? block)
      (let [parent (transforms.parent-key data key)]
        (icollect [_ other (ipairs data.entities)]
          (when (and (own-block? other) (= (transforms.parent-key data other.key) parent)) other.key))))))

(fn sibling-step [record key direction]
  "Der Bruder, an dem key mit einem Schritt (-1 hoch, 1 runter) vorbeigeht, oder nil."
  (let [keys (or (sibling-keys record key) [])]
    (var found nil)
    (each [index other (ipairs keys) &until found]
      (when (= other key) (set found (or (. keys (+ index direction)) false))))
    (or found nil)))

(fn move-allowed [record key]
  (let [block (and key (. record.doc.data.by-key key))]
    (if (not (own-block? block))
        (values nil (t :w.editor_tree.only_own_move))
        record.allow-parent (record.allow-parent key (transforms.parent-key record.doc.data key))
        true)))

(set move-beside (fn [record key target where]
  "Setzt key vor (where :before) oder hinter (:after) den Bruder target: ein Befehl move-entity, ein Schritt der
  Geschichte. Andere Eltern lehnt es ab (dafür ist Umhängen da)."
  (let [(allowed refusal) (move-allowed record key)
        data record.doc.data]
    (if (not allowed) (do (set record.error refusal) (values nil refusal))
        (or (not target) (= target key)
            (not (own-block? (. data.by-key target)))
            (not= (transforms.parent-key data target) (transforms.parent-key data key)))
        (do (set record.error (t :w.editor_tree.not_sibling)) (values nil record.error))
        (change record (if (= where :before)
                           {:do :move-entity :entity key :before target}
                           {:do :move-entity :entity key :after target}))))))

(fn move-sibling [record key direction]
  "Schiebt key unter seinen Geschwistern einen Platz hoch (-1) oder runter (1); ein Schritt der Geschichte."
  (let [key (or key (current-key record))
        target (and key (sibling-step record key direction))]
    (if (not target)
        (let [reason (t (if (< direction 0) :w.editor_tree.already_first :w.editor_tree.already_last))]
          (set record.error reason)
          (values nil reason))
        (move-beside record key target (if (< direction 0) :before :after)))))

(fn movable? [record key direction]
  "Ob key einen Schritt in direction gehen kann (Zustand der Menüeinträge)."
  (and key (move-allowed record key) (sibling-step record key direction) true))

(fn rename [record index name]
  "Benennt den Knoten index um (nur Entitäten mit eigener Kennung; leerer Text nimmt den Namen heraus). Derselbe Name
  wie in der Datei (auch leer an einer Entity ohne Namen) ist keine Änderung und kein Schritt; liefert
  dann eine leere Liste."
  (let [node (. record.nodes index)
        wanted (or (and (> (length (or name "")) 0) name) nil)
        block (and node (not node.node) (not node.template) (model.block-of record.doc.data node.id))]
    (if (or (not node) node.node node.template)
        (values nil (t :w.editor_tree.only_own_id))
        (and block (= wanted block.name)) []
        (change record {:do :rename :entity node.id :name wanted}))))

;; --- Auswahl und Rückrufe ---

(fn select-node [record index node _mods]
  (set record.current-key (and node node.id))
  (user-call record record.on-select (and node node.id) node))

(fn expand-node [record index expanded]
  (let [node (. record.nodes index)]
    (when node (tset record.expanded node.id (= expanded true)))
    (user-call record record.on-expand (and node node.id) expanded)))

(fn toggle-record [record]
  (basic.set-text record.status (or record.error (filter-status record)))
  record)

(set begin-rename (fn [record index]
  "Bearbeitet den Namen des Knotens index direkt in der Zeile (Doppelklick, Kontextmenü)."
  (let [node (. record.nodes (or index 0))]
    (if (not node) (values nil (t :w.editor_tree.no_node))
        (or node.node node.template)
        (do (set record.error (t :w.editor_tree.only_own_id))
            (toggle-record record) nil)
        (let [key node.id]
          (set record.renaming {:key key :label node.label})
          (data-tree.edit-label record.tree index
                                {:text node.label
                                 :on-commit (fn [text]
                                              (let [(units reason) (rename record (index-of record key) text)]
                                                (set record.error (and (not units) reason))
                                                (toggle-record record)))}))))))

(fn node-components [record node]
  "Die Komponenten einer Zeile; mit :components-of auch die der Vorlage (Kind eines Exemplars)."
  (if (and record.components-of node)
      (or (record.components-of node.id) [])
      (model.component-names record.doc.data node.id)))

(fn shortcut [record id]
  "Kürzeltext eines Eintrags aus der Anwendung (:shortcut-of), sonst nil."
  (and record.shortcut-of (record.shortcut-of id)))

(fn yes [value]
  ":enabled ausdrücklich als Wahrheitswert. Das Menümodell nimmt nil als „bedienbar“
  (ui_widgets_menu_model.normalize); eine Bedingung, die nil statt false liefert, ließe sonst Einträge bedienbar, die
  nichts tun (Vorlage öffnen an einer Entity ohne Vorlage, Nach unten schieben an der letzten Zeile)."
  (if value true false))

(fn context-items [record node]
  "Einträge des Kontextmenüs eines Knotens; die Ids der Anwendung beginnen mit „szene.“."
  (let [has-parent (yes (transforms.has-parent? record.doc.data (and node node.id)))
        own (not (and node (or node.node node.template)))
        own-entity (yes (and node (own-block? (. record.doc.data.by-key node.id))))
        components []]
    (each [_ name (ipairs (node-components record node))]
      (table.insert components {:id (.. "component:" name) :label name}))
    (when (= (length components) 0)
      (table.insert components {:id "_none" :label (t :w.editor_tree.no_component) :enabled false}))
    ;; Einträge der Anwendung vor den eigenen (:context-extra, Funktion Knoten -> Liste); ohne Angabe keine.
    (local items (or (and record.context-extra (record.context-extra node)) []))
    (each [_ item (ipairs
     [{:id "tree.new-child" :label (t :w.editor_tree.new_child) :enabled own}
     {:id "tree.new" :label (t :w.editor_tree.new_root)}
     {:separator true}
     ;; Ausschneiden, Kopieren, Einfügen (Szenentext in der Zwischenablage), Kennung kopieren,
     ;; Hoch/Runter schieben. Ausschneiden und Kopieren nur mit eigenem Block (wie Duplizieren).
     {:id "tree.cut" :label (t :w.editor_tree.cut) :shortcut (shortcut record "tree.cut") :enabled own-entity}
     {:id "tree.copy" :label (t :w.editor_tree.copy) :shortcut (shortcut record "tree.copy") :enabled own-entity}
     {:id "tree.paste" :label (t :w.editor_tree.paste) :shortcut (shortcut record "tree.paste")
      :enabled (yes (and node (not node.template) (not node.import)))}
     {:id "tree.paste-sibling" :label (t :w.editor_tree.paste_sibling) :enabled own-entity}
     {:id "tree.duplicate" :label (t :w.editor_tree.duplicate)
      :shortcut (and record.shortcut-of (record.shortcut-of "tree.duplicate")) :enabled own}
     {:id "tree.remove" :label (t :w.editor_tree.remove)
      :shortcut (and record.shortcut-of (record.shortcut-of "tree.remove"))}
     {:separator true}
     {:id "tree.rename" :label (t :w.editor_tree.rename) :enabled own
      :shortcut (shortcut record "tree.rename")}
     {:id "tree.copy-id" :label (t :w.editor_tree.copy_id) :enabled (yes (and node (not node.import)))}
     {:id "tree.move-up" :label (t :w.editor_tree.move_up) :shortcut (shortcut record "tree.move-up")
      :enabled (yes (and node (movable? record node.id -1)))}
     {:id "tree.move-down" :label (t :w.editor_tree.move_down) :shortcut (shortcut record "tree.move-down")
      :enabled (yes (and node (movable? record node.id 1)))}
     {:id "tree.unparent" :label (t :w.editor_tree.unparent) :enabled has-parent}
     {:id "tree.reset" :label (t :w.editor_tree.reset_to_parent) :enabled has-parent}
     {:separator true}
     {:id "tree.components" :label (t :w.editor_tree.components) :items components}])]
      (table.insert items item))
    ;; Symbole aus der gemeinsamen Zuordnung der Befehle (command_icons), dieselben wie im Hauptmenü.
    (command-icons.decorate items)))

(fn component-items [record node]
  "Einträge nur der Komponenten eines Knotens (Kontextmenü ohne :on-command)."
  (let [items []]
    (each [_ name (ipairs (model.component-names record.doc.data node.id))]
      (table.insert items {:id (.. "component:" name) :label name}))
    (when (= (length items) 0)
      (table.insert items {:id "_none" :label (t :w.editor_tree.no_component) :enabled false}))
    items))

(fn context-menu [record index node point]
  "Rechte Taste: Kontextmenü dieses Knotens am Ort point [x y]; ohne Ort (open-components) an der Ecke des
  Baumfensters. Komponenten melden :on-component (Einheit Komponente), die Befehle :on-command (Befehl Einheit)."
  (when node
    (set record.context-key node.id)
    (let [(vx vy _vw _vh) (engine.element-rect (. record.tree :view :viewport))
          px (if point (. point 1) (+ vx 20))
          py (if point (. point 2) (+ vy 10))]
      (menus.context {:point [px py] :area record.area
                      ;; Ohne :on-command (Werkzeuge außerhalb des Editors) bleibt es das Menü der Komponenten.
                      :items (if record.on-command (context-items record node) (component-items record node))
                      :font record.font :size record.size
                      ;; Auswahlband deckend unter den Zeilen, die gewählte Zeile trägt den SELECTED-Text.
                      :band-under true
                      :on-action (.. record.prefix ".context")})))
  true)

(fn run-context [record id]
  "Führt eine Wahl des Kontextmenüs aus: Komponenten an :on-component, Baumbefehle hier oder an :on-command."
  (let [key record.context-key]
    (when (and id key)
      (if (= (string.sub id 1 10) "component:")
          (user-call record record.on-component key (string.sub id 11))
          (= id "tree.rename") (begin-rename record (index-of record key))
          (= id "tree.unparent") (do (reparent record key nil) (toggle-record record))
          (= id "tree.reset") (do (reset-to-parent record key) (toggle-record record))
          (or (= id "tree.move-up") (= id "tree.move-down"))
          (do (move-sibling record key (if (= id "tree.move-up") -1 1)) (toggle-record record))
          (user-call record record.on-command id key)))))

(fn handle-toggle [record node toggle]
  "Klick auf Auge (1) oder Schloss (2) einer Zeile: schaltet nur diese Entity; Auswahl und Fokus bleiben."
  (when node
    (if (= toggle 1)
        (let [(units reason) (toggle-visible-key record node.id)]
          (set record.error (and (not units) reason)))
        (do (set record.error nil) (toggle-lock-key record node.id))))
  (toggle-record record))

;; --- Bau ---

(fn create [options]
  "Baut einen Szenenbaum. options: :parent :rect :doc :locked :expanded :font :size :row-height :world-of
  (Kennung -> Weltmatrix, für das Umhängen), :game-icons (Name der Spielkomponente → Symbol) und die Rückrufe
  :on-select :on-expand :on-component :on-command (Befehl Einheit) :on-lock (Einheit gesperrt). :template-children
  (Funktion Kennung → Baum der Vorlagenkinder), :template-pass (Funktion an/aus um jeden Neubau der Zeilen),
  :structure (Funktion → Fassung der Vorschau) und :components-of (Funktion Kennung → Komponentennamen, auch die der
  Vorlage). :symbol-role (Funktion Symbol → Rollenname oder nil) tönt die Artsymbole der Zeilen."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 340 400]))
        prefix (next-prefix)
        root (ui.build-under [:box {:id (.. prefix ".root") :style :panel :rect [x y w h]}]
                              {:parent opts.parent})
        gap (metrics.get :gap)
        status-h (metrics.get :row-height)
        filter-h (metrics.get :field-height)
        ;; Filter oben, Statuszeile (Trefferzahl, Meldung) unten; leer nimmt sie nur ihre Zeile ein.
        tree-y (+ y filter-h gap)
        record {:prefix prefix :root root :rect [x y w h] :doc opts.doc
                :locked (or opts.locked {}) :expanded (or opts.expanded {})
                :nodes [] :current-key nil :revision -1 :error nil :query (string.lower (or opts.filter ""))
                :callbacks nil :on-select opts.on-select :on-expand opts.on-expand
                :on-change opts.on-change :on-component opts.on-component :on-command opts.on-command
                :on-lock opts.on-lock :world-of opts.world-of :game-icons opts.game-icons
                :symbol-role opts.symbol-role
                :template-children opts.template-children :template-pass opts.template-pass
                :import-children opts.import-children :on-open-import opts.on-open-import
                ;; Ein Zug, der außerhalb des Baums endet, meldet (Kennung Knoten) an den Aufrufer
                ;; (Ablegen in ein Verweisfeld des Inspektors).
                :on-drag-out opts.on-drag-out
                :structure-of opts.structure
                :components-of opts.components-of :structure nil
                ;; (Funktion Kennung Ziel -> true | nil Grund) sperrt Umhängen (Isoliermodus); ohne Angabe frei.
                :allow-parent opts.allow-parent
                ;; (Funktion Knoten -> Einträge) stellt Einträge der Anwendung vor das Kontextmenü; ohne Angabe
                ;; keine.
                :context-extra opts.context-extra
                ;; Kürzeltext eines Eintrags (Funktion Kennung -> Text): Die Anwendung kennt die Belegung; ohne Angabe keiner.
                :shortcut-of opts.shortcut-of
                :area (or opts.area [1280 720]) :context-key nil
                :font opts.font :size (or opts.size (metrics.get :font-body))}]
    (set record.status (basic.label {:parent root :rect [x (+ y h (- status-h)) (math.max 1 w) status-h]
                                     :text "" :role :dim :elide true :valign :center
                                     :font opts.font :size (metrics.get :font-body)}))
    (set record.filter-field
         (form.text-field {:parent root :rect [x y w filter-h]
                           :text (or opts.filter "") :placeholder (t :w.editor_tree.filter)
                           :on-change (.. prefix ".filter")
                           :font opts.font :size opts.size}))
    (set record.tree
         (data-tree.create {:parent root
                            :rect [x tree-y w (math.max 1 (- h (- tree-y y) gap status-h))]
                            :nodes (if record.doc (rows-of record) [])
                            :font opts.font :size opts.size :row-height opts.row-height
                            :icon true :mark false :drag true :selection :single :twisty-symbol true
                            ;; In einem flachen Baum keine leere Pfeilspalte.
                            :twisty-collapse true
                            :layout-epoch rect-source.layout-epoch
                            :toggles 2 :dims true :activate-expands false
                            :on-select (fn [_view index node mods] (select-node record index node mods))
                            :on-expand (fn [_view index expanded] (expand-node record index expanded))
                            :on-context (fn [_view index _node point]
                                         (context-menu record index (. record.nodes index) point))
                            :drop-zones true :alt-updown true
                            :on-move (fn [_view from to zone]
                                       (let [(units reason) (move record from to zone)]
                                         (set record.error (and (not units) reason))
                                         (toggle-record record)))
                            :on-toggle (fn [_view _index node toggle] (handle-toggle record node toggle))
                            :on-drag (fn [_view _index node]
                                       (when (and record.on-drag-out node node.id (not node.import))
                                         (record.on-drag-out node.id node)))
                            :on-activate (fn [_view index _node]
                                           ;; Erbe: Doppelklick auf die Zeile import meldet die Datei (Einstellungen
                                           ;; des Modells), sonst Umbenennen in der Zeile.
                                           (let [node (. record.nodes index)]
                                             (if (and node node.import record.on-open-import)
                                                 (user-call record record.on-open-import node.import)
                                                 (begin-rename record index))))}))
    (set record.filter-callback (fn [_widget text] (set-filter record text)))
    (when record.doc (rebuild record))
    (table.insert (. (store) :records) record)
    record))

(fn mark-laid [record]
  "Meldet dem Baum, dass seine Fläche in diesem Schritt unverändert bleibt (ein anderer Teiler wurde gezogen)."
  (when (and record record.tree (. record.tree :view)) (data-view.mark-laid (. record.tree :view)))
  record)

(fn set-rect [record rect]
  "Legt Filter, Status und Baum auf eine neue Fläche um, ohne Knoten, Auswahl oder Filter neu zu bauen
  (`gui-umlegen.md`: eine reine Flächenänderung baut nicht neu). Sonst bleibt der Baum, wie er ist."
  (let [(x y w h) (table.unpack rect)
        gap (metrics.get :gap)
        status-h (metrics.get :row-height)
        filter-h (metrics.get :field-height)
        tree-y (+ y filter-h gap)]
    (set record.rect rect)
    (engine.set-element-rect record.root x y w h)
    ;; Über form.set-rect: Der Rahmen des Filterfelds kennt damit seine Fläche.
    (form.set-rect record.filter-field x y w filter-h)
    (engine.set-element-rect (. record.status :root) x (+ y h (- status-h)) (math.max 1 w) status-h)
    (data-view.set-rect (. record.tree :view)
                        [x tree-y w (math.max 1 (- h (- tree-y y) gap status-h))]))
  record)

(fn set-document [record doc]
  "Setzt das Dokument neu und stellt den Baum auf; der Filter beginnt leer."
  (set record.doc doc)
  (set record.revision -1)
  (set record.query "")
  (when record.filter-field (engine.set-element-text record.filter-field.field ""))
  (rebuild record)
  record)

(fn selected [record] (current-key record))

(fn open-components [record key]
  "Öffnet das Kontextmenü eines Knotens (für Drehbücher und Werkzeuge)."
  (let [index (index-of record (or key (current-key record)))]
    (when (> index 0) (context-menu record index (. record.nodes index)))))

(fn open-ancestors [record key]
  "Klappt die Vorfahren eines Knotens auf, damit seine Zeile sichtbar wird (Auswahl aus dem 3D-Bild); liefert,
  ob sich die Aufklappung geändert hat."
  (let [by-key {}]
    (each [_ row (ipairs record.nodes)] (tset by-key row.id row))
    (var changed false)
    (var row (. by-key key))
    (for [_ 1 64 &until (or (not row) (not row.parent))]
      (when (= false (. record.expanded row.parent))
        (tset record.expanded row.parent true)
        (set changed true))
      (set row (. by-key row.parent)))
    changed))

(fn set-selected [record key]
  "Wählt den Knoten mit dieser Kennung (für Drehbücher) und meldet ihn wie ein Klick."
  (when (and key (open-ancestors record key)) (rebuild record))
  (let [index (index-of record key)]
    (when (> index 0)
      (data-tree.select-node record.tree index)
      (select-node record index (. record.nodes index) nil))
    index))

(fn present? [record key]
  "Ob die Zeile key gerade gezeigt wird (nicht unter einem zugeklappten Zweig, nicht vom Filter verborgen)."
  (let [index (index-of record key)]
    (and (> index 0)
         (accumulate [hit false _ node (ipairs (or record.tree.present [])) &until hit] (= node index)))))

(fn reveal [record key]
  "Macht die Zeile key sichtbar: Vorfahren aufklappen, verbirgt der Filter sie, den Filter leeren.
  Liefert ihren Index oder 0."
  (when (and key (open-ancestors record key)) (rebuild record))
  (when (and key (not (present? record key)) (not= (or record.query "") ""))
    (when record.filter-field (engine.set-element-text record.filter-field.field ""))
    (set-filter record ""))
  (if (and key (present? record key)) (set-selected record key) 0))

(fn clear-selected [record]
  "Nimmt die Auswahl ohne Rückruf zurück (die Auswahl der Szene ist leer, also ist es auch der Baum)."
  (set record.current-key nil)
  (data-tree.select-node record.tree 0)
  record)

(fn toggle-at [record key toggle]
  "Für Drehbücher: wie ein Klick auf Auge (1) oder Schloss (2) der Zeile key."
  (handle-toggle record (node-of-key record key) toggle))

;; --- Wächter ---

(fn install-callbacks [record callbacks]
  (when (not= record.callbacks callbacks)
    (set record.callbacks callbacks)
    (tset callbacks (.. record.prefix ".context")
          (fn [id _entry] (run-context record id)))
    (tset callbacks (.. record.prefix ".filter") record.filter-callback)))

(fn sync-record [record]
  (let [doc record.doc
        structure (and record.structure-of (record.structure-of))]
    (when (and doc (or (not= (documents.revision doc) record.revision)
                       (not= structure record.structure)))
      (rebuild record))))

(fn step [entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (do
                  ;; Die Rückrufe des abgeräumten Baums aus der Tabelle des Skripts nehmen (ein Neubau, etwa bei
                  ;; einer neuen Fenstergröße, legt neue an).
                  (let [cbs record.callbacks]
                    (when cbs
                      (each [_ suffix (ipairs [".context" ".filter"])]
                        (tset cbs (.. record.prefix suffix) nil))))
                  (table.remove records index))
                (do
                  (install-callbacks record callbacks)
                  (sync-record record)))))))))

(fn add-root [name root routes]
  (widgets.ensure-root name root routes {:watches [:basic :form :data :editor-tree]})
  root)

(widgets.set-watch :editor-tree step)

{:add-root add-root :create create :set-document set-document :selected selected
 :set-selected set-selected :clear-selected clear-selected :set-filter set-filter :toggle-visible toggle-visible :toggle-lock toggle-lock
 :toggle-visible-key toggle-visible-key :toggle-lock-key toggle-lock-key :toggle-at toggle-at
 :reparent reparent :reset-to-parent reset-to-parent :reset-transform reset-transform :begin-rename begin-rename :run-context run-context
 :context-items context-items :index-of index-of :all-rows all-rows
 :reveal reveal :present? present? :move-sibling move-sibling :move-beside (fn [...] (move-beside ...)) :movable? movable? :sibling-keys sibling-keys
 :open-components open-components :move move :rename rename :rebuild rebuild :set-rect set-rect :mark-laid mark-laid :store store}
