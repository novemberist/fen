;; „Speichern unter“ mit Ordnerwahl statt getipptem
;; Pfad. Ein Dialog mit dem Ordnerbaum des Projekts (dasselbe Baumwidget und dieselben Knoten wie der Ordnerbaum
;; des Projektbrowsers, editor_project_ui) und einem Namensfeld mit Endung; Vorgabe ist der Ordner der aktuellen Datei.
;; „Neuer Ordner“ fragt einen Namen und hängt den Ordner in den Baum; angelegt wird er erst beim Speichern (Abbrechen
;; ändert nichts auf der Platte). Gibt es die Zieldatei schon, fragt ein zweiter Dialog („Ersetzen“). Wie Godot (Ordner,
;; Dateiname, Rückfrage beim Überschreiben), Unity (Ordner und Name im Dialog des Systems) und Unreal („Save As“ mit
;; Ordnerbaum und Namensfeld); ohne Dateiliste, weil der Projektbrowser sie schon zeigt.
;;
;;   (local save-as (require :editor_save_as))
;;   (save-as.install-callbacks callbacks)                 ; beim Laden (F5), aus editor_documents.install-callbacks
;;   (save-as.open docs-record entry callbacks)            ; Dialog für das Dokument entry
;;   (save-as.target)                                      ; Pfad, den „Speichern“ jetzt schriebe (Drehbücher)
;;
;; Die Arbeit selbst ist session.save-as (editor_session); hier entsteht nur die Bedienung. Zustand in engine.state
;; (F5), Rückrufe sind Namen. Maße aus dem Thema (ui_metrics).
(local engine (require :engine))
(local metrics (require :ui_metrics))
(local window (require :ui_widgets_window))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local data-tree (require :ui_widgets_data_tree))
(local text-edit (require :ui_text))
(local project (require :editor_project))
(local project-files (require :editor_project_files))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local ask (require :editor_dialogs))
(local {: t} (require :lang))

(local BUTTON-CALLBACK "save-as-button")
(local NAME-CALLBACK "save-as-name")
(local NEW-FOLDER-CALLBACK "save-as-new-folder")
(local NEW-FOLDER-ANSWER "save-as-folder-answer")
(local REPLACE-CALLBACK "save-as-replace")
;; Zeilen des Ordnerbaums im Dialog (kompakt; der Baum rollt darüber hinaus).
(local TREE-ROWS 10)

(fn store []
  (when (not engine.state.editor-save-as)
    (set engine.state.editor-save-as {:dialog nil :confirm nil}))
  engine.state.editor-save-as)

;;; Pfade

(fn basename [path] (or (string.match (or path "") "([^/]+)$") (or path "")))
(fn dirname [path] (or (string.match (or path "") "^(.*)/[^/]*$") ""))
(fn join [folder name] (if (= (or folder "") "") name (.. folder "/" name)))

(fn split-extension [name]
  (let [(stem extension) (name:match "^(.*)(%.[^./]+)$")]
    (if (and stem (> (length stem) 0)) (values stem extension) (values name ""))))

(fn with-extension [typed extension]
  "Wie das Umbenennen im Projektbrowser: Ein Name ohne Endung bekommt die der Datei
  zurück; eine ausdrücklich getippte andere Endung bleibt."
  (let [typed (or typed "")]
    (if (and extension (not= extension "") (not (typed:find "%.")) (not= typed "")) (.. typed extension) typed)))

(fn settings []
  "Angaben der Projektdatei des Arbeitsbereichs (Folge der Ordner wie im Projektbrowser)."
  (let [(file _) (engine.workspace-file (project.project-file-name))
        handle (and file (io.open file "rb"))
        text (when handle (let [value (handle:read "*a")] (handle:close) value))]
    (project.settings-of (or text ""))))

(fn project-label []
  (or (string.match (or (engine.workspace-directory) "") "([^/]+)$") (t :ed.project_ui.default_name)))

;;; Ordnerbaum (dieselben Knoten wie im Projektbrowser: editor_project.children-nodes, nur Ordner)

(fn folder-node [id label depth]
  {:id id :label label :depth depth :kind :directory :folder true :expanded false :symbol "folder"})

(fn folder-children [path depth extra]
  "Unterordner von path (die Wurzel: die Ordner der obersten Ebene des Projekts) samt der im Dialog neu benannten,
  die es auf der Platte noch nicht gibt. Ein solcher Ordner wird nicht gelesen (list-directory fiele sonst
  auf einen gleichnamigen Ordner der Anwendung oder Engine zurück)."
  (let [virtual (accumulate [found false _ id (ipairs (or extra [])) &until found] (= id path))
        result (if virtual []
                   (= path "")
                   (icollect [_ name (ipairs (project-files.project-directories (settings)))]
                     (folder-node name name depth))
                   (let [(entries _) (engine.list-directory path)]
                     (icollect [_ node (ipairs (if entries (project.children-nodes entries path depth nil) []))]
                       (when node.folder node))))]
    (each [_ id (ipairs (or extra []))]
      (when (and (= (dirname id) path) (not (project.index-of result id)))
        (table.insert result (folder-node id (basename id) depth))))
    result))

(fn load-folder [state index]
  (let [node (. state.nodes index)]
    (when (and node (not node.loaded))
      (set node.loaded true)
      (project.insert-children state.nodes index
                               (folder-children node.id (+ (or node.depth 0) 1) state.virtual)))))

(fn reveal [state path]
  "Klappt den Baum bis path auf; liefert den Knotenindex (oder den der Wurzel)."
  (var prefix "")
  (var index 1)
  (each [part (string.gmatch (or path "") "[^/]+")]
    (set prefix (if (= prefix "") part (.. prefix "/" part)))
    (let [found (project.index-of state.nodes prefix)]
      (when found
        (set index found)
        (load-folder state found)
        (set (. state.nodes found :expanded) true))))
  (when (not= path "") (set (. state.nodes index :expanded) true))
  index)

;;; Anzeige

(fn name-problem [name]
  "Grund, warum name kein Dateiname sein kann, sonst nil: leer, Pfad (/), „.“ und „..“, Steuerzeichen,
  länger als 100 Bytes (editor_project_files.name-problem), dazu Leerraum am Rand und ein Name, der nur Endung ist."
  (or (project-files.name-problem name)
      (and (or (name:match "^%s") (name:match "%s$")) (t :ed.save_as.name_space))
      (and (name:match "^%.[^.]*$") (t :ed.save_as.name_only_extension))))

(fn chosen-name [state]
  (with-extension (engine.element-text state.field.field) state.extension))

(fn target [state]
  "Pfad im Projekt, den „Speichern“ schreiben würde, oder nil (kein oder kein gültiger Name)."
  (when (and state state.field (engine.element? state.field.field))
    (let [name (chosen-name state)]
      (when (not (name-problem name)) (join state.folder name)))))

(fn show-line [state text]
  (when (and state.line (engine.element? state.line.root))
    (basic.set-text state.line (or text ""))))

(fn refresh-line [state]
  "Die Zeile unter dem Namen: der Fehler, solange nichts geändert ist, sonst das Ziel."
  (let [path (target state)
        problem (and state.field (engine.element? state.field.field) (name-problem (chosen-name state)))]
    (show-line state (if state.error state.error
                         path (t :ed.save_as.target {:path path})
                         (or problem (t :ed.save_as.no_name))))
    (window.dialog-set-enabled state.dialog :accept (not= nil path))))

(fn select-folder [state path]
  (set state.folder (or path ""))
  (set state.error nil)
  (refresh-line state))

;;; Dialog

(fn close-confirm []
  (let [s (store)]
    (when s.confirm
      (window.dialog-close s.confirm nil :cancel)
      (window.dialog-remove s.confirm)
      (set s.confirm nil))))

(fn remove-dialog []
  (let [s (store)
        state s.dialog]
    (when state
      (set s.dialog nil)
      (when (and state.tree state.tree.view) (data-tree.remove state.tree))
      (when (not state.dialog.closed) (window.dialog-close state.dialog nil :cancel))
      (window.dialog-remove state.dialog))))

(fn say [record callbacks text]
  (let [name (and record record.on-message)
        handler (and name callbacks (. callbacks name))]
    (when handler (handler text))))

(fn open [record entry callbacks options]
  "Öffnet den Dialog für entry (Dokument der Sitzung). options (beim Wiederöffnen nach einer Rückfrage oder einem
  Fehler): :folder :name :error :virtual."
  (remove-dialog)
  (close-confirm)
  (let [opts (or options {})
        size record.size
        font record.font
        row (metrics.get :row-height)
        field-h (metrics.get :field-height)
        gap (metrics.get :gap)
        tree-h (* TREE-ROWS row)
        content-h (+ field-h gap tree-h gap row field-h gap row)
        path (or (and entry entry.path) "")
        folder (if opts.folder opts.folder (dirname path))
        name (or opts.name (basename path))
        (stem extension) (split-extension (basename path))
        dialog (window.dialog-open {:area record.area :min-width (* 30 size) :max-width (* 36 size)
                                    :title (t :ed.documents.save_as_title)
                                    :content-height content-h
                                    :font font :size size
                                    :buttons [{:id :cancel :text (t :ed.documents.cancel) :kind :normal}
                                              {:id :accept :text (t :ed.documents.save) :kind :primary}]
                                    :on-button BUTTON-CALLBACK})
        (cx cy cw _) (table.unpack dialog.content-rect)
        button-w (math.min cw (+ (engine.text-width (t :ed.save_as.new_folder) size (or font 0))
                                 (* 2 (metrics.get :padding)) (* 2 gap)))
        state {:dialog dialog :record record :entry entry :folder folder :extension extension
               :virtual (or opts.virtual []) :error opts.error :nodes []}]
    (form.add-root dialog.name dialog.root dialog.routes)
    (data-tree.add-root dialog.name dialog.root dialog.routes)
    ;; Kopfzeile des Baums: Beschriftung links, „Neuer Ordner“ rechts (wie Godot „Ordner erstellen“ über der Liste).
    (basic.label {:parent dialog.body :rect [cx cy (- cw button-w gap) field-h] :text (t :ed.save_as.folder)
                  :role :dim :font font :size size})
    (set state.new-folder (basic.button {:parent dialog.body :rect [(+ cx (- cw button-w)) cy button-w field-h]
                                         :text (t :ed.save_as.new_folder) :font font :size size
                                         :on-click NEW-FOLDER-CALLBACK}))
    ;; Ordnerbaum: Wurzel ist das Projekt, Ordner der obersten Ebene wie im Projektbrowser.
    (set state.nodes [{:id "" :label (project-label) :depth 0 :folder true :expanded true :symbol "folder"
                       :kind :directory}])
    (load-folder state 1)
    (let [index (reveal state folder)
          tree-y (+ cy field-h gap)]
      (set state.tree (data-tree.create {:parent dialog.body :rect [cx tree-y cw tree-h] :nodes state.nodes
                                         :row-height row :font font :size size :selection :single :drag false
                                         :mark false :icon true :twisty-symbol true
                                         :on-select (fn [_view _index node _mods]
                                                      (when node (select-folder state node.id)))
                                         :on-activate (fn [_view node-index node]
                                                        (when node
                                                          (load-folder state node-index)
                                                          (set node.expanded (not node.expanded))
                                                          (data-tree.set-nodes state.tree state.nodes)))
                                         :on-expand (fn [_view node-index expanded]
                                                      (let [node (. state.nodes node-index)]
                                                        (when node
                                                          (when expanded (load-folder state node-index))
                                                          (set node.expanded (= expanded true))
                                                          (data-tree.set-nodes state.tree state.nodes))))}))
      (data-tree.select-node state.tree index)
      ;; Name mit Endung; gewählt ist nur der Stamm wie beim Umbenennen (Eingabe ersetzt ihn, die Endung bleibt).
      (let [name-y (+ tree-y tree-h gap)]
        (basic.label {:parent dialog.body :rect [cx name-y cw row] :text (t :ed.save_as.name) :role :dim
                      :font font :size size})
        (set state.field (form.text-field {:parent dialog.body :rect [cx (+ name-y row) cw field-h] :text name
                                           :font font :size size :on-change NAME-CALLBACK}))
        (set state.line (basic.label {:parent dialog.body :rect [cx (+ name-y row field-h gap) cw row] :text ""
                                      :role :dim :font font :size size}))))
    (set state.select-length (length (split-extension name)))
    (engine.focus-element state.field.field)
    (text-edit.select-range state.field.field state.select-length 0)
    (tset (store) :dialog state)
    (refresh-line state)
    (set state.stem stem)
    dialog))

(fn reopen [state callbacks extra]
  "Öffnet den Dialog mit Ordner, Name und neuen Ordnern des vorigen wieder (nach Rückfrage oder Fehler)."
  (let [name (if (and state.field (engine.element? state.field.field)) (engine.element-text state.field.field)
                 state.name)]
    (set state.name name)
    (open state.record state.entry callbacks
          {:folder state.folder :name (or (and extra extra.name) name) :virtual state.virtual
           :error (and extra extra.error)})))

(fn missing-folders [path]
  "Die Ordner von path, die es im Projekt noch nicht gibt, von oben nach unten (Pfade im Projekt)."
  (let [result []]
    (var prefix "")
    (each [part (string.gmatch (or path "") "[^/]+")]
      (set prefix (if (= prefix "") part (.. prefix "/" part)))
      (let [(file _) (engine.workspace-file prefix)
            info (and file (engine.file-info file))]
        (when (not (and info (= info.kind :directory))) (table.insert result prefix))))
    result))

(fn make-folders [paths]
  "Legt die Ordner an (mkdir wie das erste Speichern neuer Dokumente); true, wenn alle danach da sind."
  (accumulate [ok true _ path (ipairs paths) &until (not ok)]
    (let [(file _) (engine.workspace-file path)]
      (if (not file) false
          (do (os.execute (.. "mkdir '" (file:gsub "'" "'\\''") "' 2>/dev/null"))
              (let [info (engine.file-info file)] (and info (= info.kind :directory) true)))))))

(fn remove-folders [paths]
  "Nimmt eben angelegte, leere Ordner wieder fort (von unten), wenn das Speichern scheiterte."
  (for [index (length paths) 1 -1]
    (let [(file _) (engine.workspace-file (. paths index))]
      (when file (os.remove file)))))

(fn open-elsewhere [state path]
  "Grund, wenn path schon als anderes Dokument offen ist (wie session.save-as), sonst nil; vor der Rückfrage geprüft."
  (let [other (documents.document-at path)]
    (when (and other (not= other state.entry.doc)) (t :ed.session.already_open {:path path}))))

(fn finish [state callbacks path force]
  "Schreibt über die Sitzung; bei Erfolg Meldung und Reiter neu, sonst wieder der Dialog mit dem Grund."
  ;; Ordner erst nach allen Prüfungen anlegen und wieder fortnehmen, wenn das Speichern scheitert.
  (var created nil)
  (fn prepare []
    (set created (missing-folders state.folder))
    (if (make-folders created) true (values nil (t :ed.project_files.no_folder {:path state.folder}))))
  (let [record state.record
        problem (or (project.path-problem path) (open-elsewhere state path))
        (ok result) (if problem (values nil problem)
                        ;; Derselbe Pfad wie das Dokument: gewöhnliches Speichern (wie Godot).
                        (= path state.entry.path) (let [(ready cause) (prepare)]
                                                    (if ready (session-lib.save record.session state.entry)
                                                        (values nil cause)))
                        (session-lib.save-as record.session state.entry path force prepare))]
    (when (and created (not ok)) (remove-folders created))
    (if ok
        (do (say record callbacks (t :ed.documents.saved_as {:path path}))
            ((. (require :editor_documents) :refresh) record callbacks)
            true)
        (let [text (if (and (= (type result) :table) result.exists)
                       (t :ed.documents.exists {:path path})
                       (and (= (type result) :table) result.reason) (tostring result.reason)
                       (tostring (or result (t :ed.documents.not_possible))))]
          (say record callbacks text)
          (reopen state callbacks {:name (basename path) :error text})
          nil))))

(fn ask-replace [state callbacks path]
  "Rückfrage beim Überschreiben (wie Godot „Datei existiert, überschreiben?“): Abbrechen führt zurück in den Dialog."
  (close-confirm)
  (set state.pending path)
  (tset (store) :replaced state)
  (tset (store) :confirm
        (window.dialog-open {:area state.record.area :min-width (* 22 state.record.size)
                             :title (t :ed.save_as.replace_title)
                             :message (t :ed.save_as.replace_message {:path path})
                             :font state.record.font :size state.record.size
                             :buttons [{:id :cancel :text (t :ed.documents.cancel) :kind :normal}
                                       {:id :accept :text (t :ed.save_as.replace) :kind :primary}]
                             :on-button REPLACE-CALLBACK})))

(fn accept [state callbacks]
  (let [path state.chosen
        (file _) (and path (engine.workspace-file path))
        info (and file (engine.file-info file))]
    (if (not path) (reopen state callbacks {:error (or (name-problem (with-extension (or state.name "") state.extension)) (t :ed.save_as.no_name))})
        (open-elsewhere state path) (reopen state callbacks {:error (open-elsewhere state path)})
        ;; Dieselbe Datei wie das Dokument: einfach speichern (wie Godot), ohne Rückfrage.
        (and info (not= path state.entry.path)) (ask-replace state callbacks path)
        (finish state callbacks path false))))

(fn answer-replace [callbacks id]
  (let [s (store)
        state s.replaced]
    (set s.confirm nil)
    (set s.replaced nil)
    (when state
      (if (= id :accept)
          (finish state callbacks state.pending true)
          (reopen state callbacks nil)))))

(fn add-folder [state callbacks name]
  "Hängt einen im Dialog benannten Ordner unter den gewählten und wählt ihn; auf der Platte entsteht er beim Speichern."
  (let [problem (project-files.name-problem name)
        id (join state.folder (or name ""))]
    (if problem
        (do (set state.error problem) (refresh-line state))
        (do
          (when (not (project.index-of state.virtual id)) (table.insert state.virtual id))
          (let [parent (or (project.index-of state.nodes state.folder) 1)
                node (. state.nodes parent)]
            (if (and node node.loaded (not (project.index-of state.nodes id)))
                (project.insert-children state.nodes parent [(folder-node id name (+ (or node.depth 0) 1))])
                (load-folder state parent))
            (set node.expanded true))
          (data-tree.set-nodes state.tree state.nodes)
          (let [index (project.index-of state.nodes id)]
            (when index (data-tree.select-node state.tree index)))
          (select-folder state id)
          (show-line state (.. (t :ed.save_as.folder_named {:name name}) " · "
                               (t :ed.save_as.target {:path (or (target state) id)})))))
    (when (and state.field (engine.element? state.field.field)) (engine.focus-element state.field.field))))

(fn current [] (. (store) :dialog))

(fn install-callbacks [callbacks]
  (tset callbacks BUTTON-CALLBACK
        (fn [_dialog id]
          (let [state (current)]
            (when state
              ;; Ziel und Name vor dem Abbau lesen: Danach gibt es das Feld nicht mehr.
              (set state.chosen (target state))
              (set state.name (engine.element-text state.field.field))
              ;; Jeder Knopf schließt den Dialog (ui_widgets_window); Speichern prüft und öffnet bei Bedarf wieder.
              (tset (store) :dialog nil)
              (when (and state.tree state.tree.view) (data-tree.remove state.tree))
              (window.dialog-remove state.dialog)
              (if (= id :accept)
                  (accept state callbacks)
                  (say state.record callbacks (t :ed.documents.aborted)))))))
  (tset callbacks NAME-CALLBACK
        (fn [_entry _text]
          (let [state (current)]
            (when state (set state.error nil) (refresh-line state)))))
  (tset callbacks NEW-FOLDER-CALLBACK
        (fn [_button _action]
          (let [state (current)]
            (when state
              (ask.text {:title (t :ed.save_as.new_folder) :message (t :ed.save_as.name)
                         :text (t :ed.save_as.new_folder_name) :ok (t :ed.save_as.new_folder)
                         :done NEW-FOLDER-ANSWER :area state.record.area :font state.record.font
                         :size state.record.size})))))
  (tset callbacks NEW-FOLDER-ANSWER
        (fn [ok text _data]
          (let [state (current)]
            (when (and ok state) (add-folder state callbacks text)))))
  (tset callbacks REPLACE-CALLBACK
        (fn [_dialog id] (answer-replace callbacks id)))
  callbacks)

(fn target-path []
  "Für Drehbücher: der Pfad, den „Speichern“ im offenen Dialog schriebe, oder nil."
  (target (current)))

{: open : install-callbacks :target target-path :current current :close remove-dialog
 :BUTTON-CALLBACK BUTTON-CALLBACK}
