;; Vorschau-Browser — Ordnerbaum links, durchsuchbare Dateiliste rechts, Beschreibung, ziehbarer Teiler. Die Ordner
;; kommen aus der Verzeichnisliste (engine.list-directory), die Liste und der Baum sind die Datenansichten Liste und
;; Baum. Ein Ordner wird beim Aufklappen gelesen (Ladearbeit, nicht je Schritt); die geladene Marke ist die Marke der
;; Zeile. Doppelklick in der Liste öffnet einen Eintrag.
;;
;;   (local browser (require :ui_widgets_data_browser))
;;   (local br (browser.create {:parent root :rect [20 20 600 360] :path "assets/ui"
;;                              :on-open "geoeffnet" :on-select "gewaehlt"}))
;;   (browser.set-loaded br {"assets/ui/example.ui" true})
;;
;; Wurzel außerhalb des Projekts: mit :absolute true ist :path ein absoluter Pfad (etwa unter
;; (engine.home-directory)) und wird über engine.list-directory-absolute gelesen, nur lesend; ohne die Angabe gelten
;; relative Projektpfade. Der Name der Wurzel im Baum ist der letzte Pfadteil.
;;
;; Rückrufe: (callback browser eintrag) mit eintrag {:path :name :kind :size :folder}; kein Schritt liest ein
;; Verzeichnis.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local layout (require :ui_widgets_window_layout))
(local data (require :ui_widgets_data))
(local data-view (require :ui_widgets_data_view))
(local data-tree (require :ui_widgets_data_tree))
(local model (require :ui_widgets_data_model))

(local metrics (require :ui_metrics))

(fn field-height [] (metrics.get :field-height))
(fn description-height [] (metrics.get :description-height))

(fn store []
  (when (not engine.state.ui-widgets-data-browser)
    (set engine.state.ui-widgets-data-browser {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-data-browser)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "browser-" state.counter)))

(fn top-root [element]
  (var current element)
  (var top element)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  top)

(fn ensure-watches [parent]
  (let [top (top-root parent)
        entry (and top (widgets.entry-of-root top))]
    (when entry
      (widgets.ensure-root entry.name top entry.routes
                           {:watches [:basic :form :data :data-browser :fenster]}))
    entry))

(fn user-call [record name entry]
  (when name
    (let [callback (and record.callbacks (. record.callbacks name))]
      (when callback (callback record entry)))))

;; --- Verzeichnisse ---

(fn entry-for [kind name path size]
  {:kind kind :name name :path path :size size :folder (= kind :directory)
   :symbol (if (= kind :directory) "folder" "file") :label name})

(fn listing [record path]
  "Einträge eines Verzeichnisses (einmal gelesen, sortiert: Ordner zuerst)."
  (or (. record.listings path)
      (let [(entries error) ((if record.absolute engine.list-directory-absolute engine.list-directory) path)]
        (if entries
            (let [sorted (model.sort-entries entries)]
              (tset record.listings path sorted)
              sorted)
            (do (tset record.listings path [])
                (set record.last-error (if error
                                           (t :w.data_browser.no_directory_error {:path path :error error})
                                           (t :w.data_browser.no_directory {:path path})))
                [])))))

(fn folder-entry [items path parent]
  (let [result []]
    (each [_ item (ipairs items)]
      (let [child (model.join-path parent item.name)]
        (when (= item.kind :directory)
          (table.insert result (entry-for :directory item.name child nil)))))
    result))

(fn file-entries [record path]
  (let [items (listing record path)
        result []]
    (each [_ item (ipairs items)]
      (when (= item.kind :file)
        (table.insert result (entry-for :file item.name (model.join-path path item.name) item.size))))
    result))

;; --- Knoten des Ordnerbaums ---

(fn root-node [path]
  {:id path :label (model.basename path) :path path :depth 0 :expanded true :folder true :symbol "folder" :loaded false})

(fn insert-children [record node-index children]
  "Fügt die Kindknoten hinter den Unterknoten des Knotens ein (flache Vorordnung)."
  (let [nodes record.nodes
        depth (or (. nodes node-index :depth) 0)
        count (length nodes)]
    (var at (+ node-index 1))
    (while (and (<= at count) (> (or (. nodes at :depth) 0) depth))
      (set at (+ at 1)))
    (for [offset (length children) 1 -1]
      (table.insert nodes at (. children offset)))
    at))

(fn load-folder [record node-index]
  "Liest die Unterordner eines Knotens einmal und ergänzt sie im Baum."
  (let [node (. record.nodes node-index)]
    (when (and node (not node.loaded))
      (let [items (listing record node.path)
            children (folder-entry items node.path node.path)]
        (set node.loaded true)
        (each [_ child (ipairs children)] (set child.depth (+ (or node.depth 0) 1)))
        (insert-children record node-index children)
        (data-tree.set-nodes record.tree record.nodes)
        (set node.expanded true)))
    node))

(fn folder-activate [record node-index _node]
  (load-folder record node-index)
  (data-tree.set-nodes record.tree record.nodes))

(fn folder-expand [record node-index expanded]
  (let [node (. record.nodes node-index)]
    (when node
      (if expanded
          (do (load-folder record node-index)
              (set node.expanded true))
          (set node.expanded false))
      (data-tree.set-nodes record.tree record.nodes))))

;; --- Dateiliste ---

(fn show-rows [record entries]
  (set record.shown entries)
  (let [rows []
        row-of record.row-of]
    (each [_ entry (ipairs entries)]
      (table.insert rows (if row-of
                            (row-of entry)
                            {:label entry.name :path entry.path :size entry.size :kind entry.kind
                             :symbol (if entry.folder "folder" "file")
                             :marked (= (. record.loaded entry.path) true)
                             :data entry})))
    (data.set-rows record.list rows)
    (length rows)))

(fn filter-files [record query]
  (let [query (or query "")
        accept record.accept
        entries (if (= query "")
                    (file-entries record record.current-path)
                    (model.filter-entries (file-entries record record.current-path) query [:name :path]))
        entries (if accept
                    (let [kept []]
                      (each [_ entry (ipairs entries)]
                        (when (accept entry) (table.insert kept entry)))
                      kept)
                    entries)]
    (set record.filtered entries)
    (show-rows record entries)
    (set record.query query)
    (length entries)))

(fn describe [record entry]
  (let [text (if entry
                 (t (if (= (. record.loaded entry.path) true) :w.data_browser.entry_loaded :w.data_browser.entry)
                    {:kind (t (if entry.folder :w.data_browser.folder :w.data_browser.file))
                     :name entry.name
                     :size (if entry.size (.. "  ·  " (model.format-size entry.size)) "")})
                 (or record.last-error (t :w.data_browser.no_selection)))]
    (basic.set-text record.description text)
    text))

(fn list-select [record _view row _mods]
  (let [entry (. record.shown row)]
    (when entry
      (set record.current-entry entry)
      (describe record entry)
      (user-call record record.on-select entry))))

(fn list-activate [record _view row _extra]
  (let [entry (. record.shown row)]
    (when entry
      (set record.current-entry entry)
      (describe record entry)
      (user-call record record.on-open entry))))

(fn tree-select [record node-index node _mods]
  (when (and node node.folder)
    (set record.current-path node.path)
    (set record.current-entry node)
    (filter-files record record.query)
    (describe record node)
    (user-call record record.on-select node)))

;; --- Schritt ---

(fn step-record [record callbacks]
  (set record.callbacks callbacks)
  (let [text (or (engine.element-text record.query-field.field) "")]
    (when (not= text record.query)
      (let [count (filter-files record text)]
        (user-call record record.on-filter count)))))

(fn step [root-entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (table.remove records index)
                (step-record record callbacks))))))))

;; --- Bau ---

(fn create [options]
  "Baut einen Vorschau-Browser. options: :parent :rect :path (Pflicht) :font :size :split (Anteil links,
  Vorgabe 0,36) :absolute (:path ist ein absoluter Pfad außerhalb des Projekts, nur lesend) :placeholder :on-open
  :on-select :on-filter :loaded (Tabelle Pfad → wahr); dazu :twisty-symbol (Pfeil als Symbol), :accept (Prüfung
  entry → wahr, filtert die Dateiliste, etwa nach Art) und :row-of (entry → Zeile, etwa mit eigenem Symbol).
  Liefert den Eintrag mit :root :split :tree :list :query :description."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 600 360]))
        path (assert opts.path "ui_widgets_data_browser: Pfad fehlt")
        prefix (next-prefix)
        ids {}
        first-width (math.max 80 (math.floor (* w (or opts.split 0.36))))
        record {:prefix prefix :path path :current-path path :absolute (= opts.absolute true)
                :nodes [] :listings {} :loaded (or opts.loaded {})
                :shown [] :filtered [] :query "" :current-entry nil :last-error nil
                :accept opts.accept :row-of opts.row-of
                :callbacks nil :on-open opts.on-open :on-select opts.on-select :on-filter opts.on-filter}]
    (ensure-watches opts.parent)
    (set record.root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}]
                                      {:parent opts.parent :ids ids}))
    (set record.split (layout.splitter {:parent record.root :rect [x y w h] :axis :x
                                        :position first-width :min-first 80 :min-second 120
                                        :thickness (metrics.get :splitter-width)}))
    (let [second-x (+ x first-width (metrics.get :splitter-width))
          second-w (math.max 1 (- w first-width (metrics.get :splitter-width)))
          list-y (+ y (field-height) (metrics.get :gap))
          list-h (math.max 60 (- h (field-height) (metrics.get :gap) (description-height)))]
      (set record.nodes [(root-node path)])
      (set record.tree
           (data-tree.create {:parent record.split.first :rect [x y first-width h]
                              :nodes record.nodes :font opts.font :size opts.size
                              :on-select (fn [_view node-index node mods]
                                           (tree-select record node-index node mods))
                              :on-expand (fn [_view node-index expanded]
                                           (folder-expand record node-index expanded))
                              :on-activate (fn [_view node-index node]
                                             (folder-activate record node-index node))
                              :selection :single :drag false :mark false
                              :twisty-symbol opts.twisty-symbol}))
      (set record.query-field
           (form.text-field {:parent record.split.second
                             :rect [second-x y second-w (field-height)]
                             :text "" :placeholder (or opts.placeholder (t :w.common.search))
                             :font opts.font :size opts.size}))
      (set record.list
           (data.list {:parent record.split.second :rect [second-x list-y second-w list-h]
                       :rows [] :font opts.font :size opts.size :icon true :mark true
                       :selection :single
                       :on-select (fn [_view row mods] (list-select record nil row mods))
                       :on-activate (fn [_view row extra] (list-activate record nil row extra))}))
      (set record.description
           (basic.label {:parent record.split.second
                         :rect [second-x (+ y h (- (description-height))) second-w (description-height)]
                         :text (t :w.data_browser.no_selection) :role :dim :wrap true})))
    (load-folder record 1)
    (filter-files record "")
    (table.insert (. (store) :records) record)
    record))

(fn set-rect [record rect]
  "Setzt die Fläche des Browsers neu und legt Teiler, Baum, Suchfeld, Liste und Beschreibung sofort neu (damit
  ein Inhalt einer Fenstergröße schon während des Zugs folgt). Verzeichnisse werden nicht neu gelesen."
  (let [(x y w h) (table.unpack rect)]
    (engine.set-element-rect record.root x y w h)
    (engine.set-element-rect record.split.root x y w h)
    (layout.splitter-layout record.split)
    (let [(fx fy fw fh) (engine.element-rect record.split.first)
          (sx sy sw sh) (engine.element-rect record.split.second)
          gap (metrics.get :gap)
          field-h (field-height)
          description-h (description-height)
          list-h (math.max 60 (- sh field-h gap description-h))]
      (data-view.set-rect record.tree.view [fx fy fw fh])
      (engine.set-element-rect record.query-field.root sx sy sw field-h)
      (engine.ui-layout)
      (data-view.set-rect record.list [sx (+ sy field-h gap) sw list-h])
      (engine.set-element-rect record.description.root sx (+ sy sh (- description-h)) sw description-h)
      (engine.ui-layout)))
  record)

(fn set-path [record path absolute]
  "Setzt den Wurzelordner neu (Verzeichnis wird einmal gelesen). absolute wechselt zwischen Projektpfad (false)
  und absolutem Pfad (true); ohne Angabe bleibt die Art der Wurzel, wie sie war."
  (when (and (not= absolute nil) (not= record.absolute (= absolute true)))
    ;; Gleiche Pfadtexte meinen jetzt eine andere Wurzel: gelesene Listen verwerfen.
    (set record.absolute (= absolute true))
    (set record.listings {}))
  (set record.path path)
  (set record.current-path path)
  (set record.nodes [(root-node path)])
  (data-tree.set-nodes record.tree record.nodes)
  (load-folder record 1)
  (filter-files record record.query)
  record)

(fn set-query [record text]
  "Setzt das Suchfeld und filtert sofort (für Werkzeuge und Drehbücher)."
  (engine.set-element-text record.query-field.field (or text ""))
  (filter-files record (or text ""))
  record)

(fn set-loaded [record loaded]
  "Setzt die geladenen Pfade (Tabelle Pfad → wahr) und zeichnet die Liste neu."
  (set record.loaded (or loaded {}))
  (show-rows record record.filtered)
  record)

(fn refresh [record]
  "Liest alle bekannten Verzeichnisse neu und stellt Baum und Liste wieder her."
  (set record.listings {})
  (set record.nodes [(root-node record.path)])
  (set record.current-path record.path)
  (data-tree.set-nodes record.tree record.nodes)
  (load-folder record 1)
  (filter-files record record.query)
  record)

(fn remove [record]
  (data-tree.remove record.tree)
  (data.remove record.list)
  (when (and record.query-field record.query-field.root (engine.element? record.query-field.root))
    (form.remove record.query-field))
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

(widgets.set-watch :data-browser step)

{:create create :set-path set-path :set-loaded set-loaded :set-query set-query :refresh refresh :remove remove
 :set-rect set-rect :filter-files filter-files :store store}
