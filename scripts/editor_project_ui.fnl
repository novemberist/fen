;; Oberfläche des Projektbrowsers — zweispaltig im unteren Bereich: eine Kopfzeile mit Reitern,
;; Brotkrumen, Artfilter und Suche, darunter links der Ordnerbaum, rechts der Inhalt des gewählten Ordners als
;; kompakte, mehrspaltige Liste mit Suche über das ganze Projekt. Dazu Startseite mit zuletzt geöffneten
;; Projekten und Pfadfeld und die Listendatei unter
;; build/saves/<Anwendung>/<Name>/recent.projects. Die Rechnung (Knoten, Pfade, zuletzt geöffnete) steht in
;; editor_project.fnl.
;;
;;   (local pui (require :editor_project_ui))
(local rect-source (require :ui_widgets_rect))
(local data-view (require :ui_widgets_data_view))
;;   (pui.install-callbacks callbacks)                       ; beim Laden (F5)
;;   (local tree (pui.create-tree {:root-name :frame :root root :routes routes :parent surface
;;                                 :rect [x y w h] :settings settings :name "hof"
;;                                 :start-scene "scenes/yard.scene" :font font :size 13}))
;;   (pui.create-start {:root-name :frame :root root :routes routes :parent view :rect [x y w h]
;;                      :recent [...] :font font :size 13 :fonts fonts})
;;
;; Nur Lesen: Der Projektbaum liest Verzeichnisse beim Anlegen und Aufklappen und schreibt nie; die Listendatei liegt
;; unter build/saves und wird beim Öffnen eines Projekts fortgeschrieben. Rückrufe sind Namen (F5); die Einträge
;; liegen in engine.state und überstehen F5. Maße kommen aus dem Thema (ui_metrics), nicht aus festen Zahlen.
(local {: t} (require :lang))
(local engine (require :engine))
(local atomic (require :atomic_write))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local window (require :ui_widgets_window))
(local widgets (require :ui_widgets))
(local data (require :ui_widgets_data))
(local data-tree (require :ui_widgets_data_tree))
(local tiles (require :ui_widgets_data_tiles))
(local layout (require :ui_widgets_window_layout))
(local scroll (require :ui_widgets_window_scroll))
(local text-edit (require :ui_text))
(local menus (require :ui_widgets_menus))
(local command-icons (require :command_icons))
(local project (require :editor_project))
(local project-files (require :editor_project_files))
(local editor-model (require :ui_widgets_editor_model))
(local data-model (require :ui_widgets_data_model))

(local OPEN-CALLBACK "project-open")
(local MODEL-CALLBACK "project-model")
(local SELECT-CALLBACK "project-chosen")
(local MESSAGE-CALLBACK "project-message")
(local FILTER-CALLBACK "project-filter")
(local KIND-CALLBACK "project-kind")
(local START-CALLBACK "project-start-open")
(local START-CHOOSE-CALLBACK "project-start-pick")
;; Namen, die die Anwendung belegt (Elementereignisse der Oberfläche emittieren dorthin).
(local START-REQUEST-CALLBACK "project-start-chosen")
;; Kontextmenü des Projektbaums (Umbenennen in der Zeile, Löschen mit Rückfrage); die Anwendung führt aus.
(local CONTEXT-CALLBACK "project-context") ; „Alle einklappen“/„Alle ausklappen“ ebenfalls hier
(local RENAME-REQUEST-CALLBACK "project-rename")
(local DELETE-REQUEST-CALLBACK "project-delete")
;; „Neu ▸ <Art>“ im Kontextmenü (Art, Ordner) und „Neues Projekt …“ auf der Startseite; die Anwendung legt an.
(local NEW-REQUEST-CALLBACK "project-new-file")
(local NEW-PROJECT-CALLBACK "project-new-project")
;; „Duplizieren“ und „Im Dateimanager zeigen“ führt die Anwendung aus (Pfad im Projekt).
(local DUPLICATE-REQUEST-CALLBACK "project-duplicate")
(local SHOW-REQUEST-CALLBACK "project-in-file-manager")
;; Brotkrumen und der Teiler zwischen Ordnerbaum und Inhalt.
(local CRUMB-CALLBACK "project-crumb")
(local SPLIT-CALLBACK "project-split")
(local SPLIT-SAVE-CALLBACK "project-split-width")
(local SEARCH-CLEAR-CALLBACK "project-search-clear")
;; Ansicht des Inhalts, Kacheln (Spalten) oder Liste; die Anwendung merkt die Wahl.
;; Fuge zwischen den Knöpfen eines Segments in dp.
(local SEGMENT-JOINT 1)

(local VIEW-CALLBACK "project-view")
(local VIEW-SAVE-CALLBACK "project-view-save")
(local SORT-SAVE-CALLBACK "project-sort-save")
(local NEW-KINDS [[:scene :ed.project_ui.menu_new_scene] [:material :ed.project_ui.menu_new_material]
                  [:nodegroup :ed.project_ui.menu_new_nodegroup]
                  [:environment :ed.project_ui.menu_new_environment] [:script :ed.project_ui.menu_new_script]])

(fn store []
  (when (not engine.state.ui-widgets-editor-project)
    (set engine.state.ui-widgets-editor-project {:trees [] :starts [] :counter 0 :step -1}))
  engine.state.ui-widgets-editor-project)

(fn first-tree []
  (var found nil)
  (each [_ record (ipairs (. (store) :trees)) &until found]
    (when (engine.element? record.root) (set found record)))
  found)

(fn first-start []
  (var found nil)
  (each [_ record (ipairs (. (store) :starts)) &until found]
    (when (engine.element? record.root) (set found record)))
  found)



(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "eproj-" state.counter)))

(fn sizes [options]
  "Maße aus dem Thema: Schriftgröße, Zeilenhöhe, Abstände. Keine eigenen Pixelzahlen."
  (let [size (or options.size (metrics.get :font-body))]
    {:size size
     :row-height (metrics.get :row-height)
     :gap (metrics.get :gap)
     :padding (metrics.get :padding)}))

(fn read-text [path]
  (let [handle (and path (io.open path "rb"))]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        text))))

(fn emit [callbacks name ...]
  (let [handler (and callbacks name (. callbacks name))]
    (when handler (handler ...))))

;;; --- Ressourcen der Engine ---

(fn resolved-info [path]
  "Art eines Pfads, der **nur** im Arbeitsbereich liegt (absolute Auflösung über workspace-file); nil, wenn es ihn
  dort nicht gibt. So zeigt der Projektbaum nicht die scripts/ oder assets/ der Anwendung oder Engine."
  (let [(file _) (engine.workspace-file path)]
    (when file (engine.file-info file))))

(fn project-directory? [path]
  "Ob ein Verzeichnis im Projekt (nicht in Anwendung oder Engine) liegt."
  (let [info (resolved-info path)]
    (and info (= info.kind :directory))))

(fn project-directories [settings]
  "Die Ordner der obersten Ebene, die es im Projekt gibt: zuerst die aus directory-names, dann die übrigen nach Namen
  (ein umbenannter Ordner `scenes` bliebe sonst unsichtbar)."
  (project-files.project-directories settings))

;;; --- Artfilter ---

(fn kind-items []
  "Der Artfilter des Baums; die Namen stehen als Mehrzahl in der Sprachtabelle."
  [{:id :all :label (t :app.project.kind_all)}
   {:id :model :label (t :app.project.kind_model)}
   {:id :material :label (t :app.project.kind_material)}
   {:id :audio :label (t :app.project.kind_audio)}
   {:id :image :label (t :app.project.kind_image)}
   {:id :scene :label (t :app.project.kind_scene)}
   {:id :script :label (t :app.project.kind_script)}])

(fn kind-accepted? [record node]
  "Ob ein Knoten bei gewähltem Artfilter sichtbar ist: Ordner immer (man muss hineinsehen können), Dateien nach
  ihrer Art."
  (or (= record.kind :all) node.folder (= node.kind record.kind)))

;;; --- Projektbaum, zweispaltig ---
;;
;; Kopfzeile (eine Zeile): links die Reiter Projekt/Konsole (die Anwendung baut sie), daneben der Pfad des gewählten
;; Ordners als Brotkrumen, rechts Artfilter und Suchfeld. Darunter links ein schmaler Ordnerbaum (nur Ordner), rechts
;; der Inhalt des gewählten Ordners als kompakte Liste aus Symbol und Namen, die in Spalten umbricht. Die Suche
;; durchsucht das ganze Projekt und zeigt die Treffer mit ihrem Ordner als Gruppenkopf (wie Unity). Der Artfilter gilt
;; in beiden Fällen; Ordner bleiben sichtbar.

(fn basename [path]
  (or (string.match (or path "") "([^/]+)$") (or path "")))

(fn dirname [path]
  (or (string.match (or path "") "^(.*)/[^/]*$") ""))

(fn matches-query? [text query]
  "Ob jeder Begriff der Suche im Text steht (Groß- und Kleinschreibung gleich, Teiltext)."
  (let [lower (string.lower (or text ""))]
    (accumulate [all true term (query:gmatch "%S+") &until (not all)]
      (not= nil (string.find lower (string.lower term) 1 true)))))

(fn message [record text]
  (when (and record.callbacks text) (emit record.callbacks MESSAGE-CALLBACK text)))

(fn root-node [record]
  {:id "" :label record.name :depth 0 :folder true :expanded true :symbol "folder" :loaded false})

(fn folder-node [id label depth]
  {:id id :label label :depth depth :kind :directory :folder true :expanded false :symbol "folder"})

(fn project-file-node [record]
  {:id (project.project-file-name) :label (project.project-file-name) :depth 0 :kind :other :folder false
   :symbol "file" :marked (= (project.project-file-name) record.start-scene)})

(fn root-listing [record]
  "Die oberste Ebene des Projekts: Ordner zuerst, dann project.game."
  (let [nodes []]
    (each [_ name (ipairs (project-directories record.settings))]
      (table.insert nodes (folder-node name name 0)))
    (table.insert nodes (project-file-node record))
    nodes))

(fn listing-of [record path]
  "Die Einträge eines Ordners (einmal gelesen und gemerkt); Ordner zuerst, dann Dateien."
  (or (. record.listings path)
      (let [nodes (if (= path "")
                      (root-listing record)
                      (let [(entries error) (engine.list-directory path)]
                        (if entries
                            (project.children-nodes entries path 0 record.start-scene)
                            (do
                              (message record (if error
                                                  (t :ed.project_ui.no_directory_why {:path path :why error})
                                                  (t :ed.project_ui.no_directory {:path path})))
                              []))))]
        (tset record.listings path nodes)
        nodes)))

(fn folder-children-of [record path depth]
  "Nur die Ordner unter path; die Dateien zeigt die rechte Fläche."
  (if (= path "")
      (let [result []]
        (each [_ name (ipairs (project-directories record.settings))]
          (table.insert result (folder-node name name depth)))
        result)
      (let [(entries _error) (engine.list-directory path)]
        (if entries
            (let [result []]
              (each [_ node (ipairs (project.children-nodes entries path depth record.start-scene))]
                (when node.folder (table.insert result node)))
              result)
            []))))

(fn load-folder [record node-index]
  "Liest die Unterordner eines Knotens einmal und fügt sie hinter ihm ein."
  (let [node (. record.nodes node-index)]
    (when (and node node.folder (not node.loaded))
      (set node.loaded true)
      (project.insert-children record.nodes node-index
                               (folder-children-of record node.id (+ (or node.depth 0) 1)))
      (data-tree.set-nodes record.tree record.nodes))
    record))

(fn reveal-folder [record path]
  "Klappt den Baum bis zum Ordner path auf und wählt ihn (ohne Rückruf)."
  (when (not= path "")
    (var prefix "")
    (each [part (path:gmatch "[^/]+")]
      (set prefix (if (= prefix "") part (.. prefix "/" part)))
      (let [index (project.index-of record.nodes prefix)]
        (when index
          (load-folder record index)
          (set (. record.nodes index :expanded) true))))
    (data-tree.set-nodes record.tree record.nodes)
    (let [index (project.index-of record.nodes path)]
      (when index (data-tree.select-node record.tree index))))
  record)

(fn kind-filter [record nodes]
  (let [result []]
    (each [_ node (ipairs nodes)]
      (when (kind-accepted? record node) (table.insert result node)))
    result))

(fn walk-directory [record result seen path]
  (when (not (. seen path))
    (tset seen path true)
    (let [(entries _error) (engine.list-directory path)]
      (when entries
        (each [_ node (ipairs (project.children-nodes entries path 0 record.start-scene))]
          (table.insert result node)
          (when node.folder (walk-directory record result seen node.id)))))))

(fn project-entries [record]
  "Alle Einträge des Projekts für die Suche (einmal je Auffrischung gelesen)."
  (or record.walk
      (let [result [] seen {}]
        (each [_ name (ipairs (project-directories record.settings))]
          (walk-directory record result seen name))
        (table.insert result (project-file-node record))
        (set record.walk result)
        result)))

(fn search-entries [record]
  (let [result []]
    (each [_ node (ipairs (project-entries record))]
      (when (or (matches-query? node.label record.query) (matches-query? node.id record.query))
        (table.insert result node)))
    result))

(fn shown-entries [record]
  (kind-filter record (if (= record.query "") (listing-of record record.folder)
                            (search-entries record))))

(fn node-label [node]
  (if node.folder (t :ed.project_ui.kind_folder)
      (= node.kind :model) (t :ed.project_ui.kind_model)
      (= node.kind :image) (t :ed.project_ui.kind_image)
      (t :ed.project_ui.kind_file)))

(fn open-node [record node callbacks]
  (when node
    (if (project.openable? node)
        (emit callbacks OPEN-CALLBACK node.id)
        ;; Ein Modell öffnet der Aufrufer selbst, wenn er es kann (Editor: Reiter des Modells, Bereich
        ;; Animationen; wie der Doppelklick auf eine Datei im FileSystem-Dock von Godot); sonst nur ein Eintrag.
        (and (= node.kind :model) callbacks (. callbacks MODEL-CALLBACK))
        (emit callbacks MODEL-CALLBACK node.id)
        (do (message record (t :ed.project_ui.preview_later {:kind (node-label node) :path node.id}))
            (emit callbacks MESSAGE-CALLBACK (t :ed.project_ui.entry_only {:path node.id})))))
  record)

(fn crumb-segments [record]
  "Der Pfad als Glieder; bei aktiver Suche steht dort „Suche im ganzen Projekt“ statt eines Ordnerpfads (die
  Treffer kommen aus allen Ordnern, der Pfad löge)."
  (if (not= record.query "")
      [{:label (t :ed.project_ui.search_all_crumbs) :path ""}]
  (let [segments [{:label record.name :path ""}]]
    (when (not= record.folder "")
      (var prefix "")
      (each [part (record.folder:gmatch "[^/]+")]
        (set prefix (if (= prefix "") part (.. prefix "/" part)))
        (table.insert segments {:label part :path prefix})))
    segments)))

(fn place-crumbs [record]
  "Legt die vorhandenen Glieder in die Kopfzeile um: Was nicht in die Breite passt, fällt vorn fort und wird versteckt,
  statt dass die Krumen neu gebaut werden. `crumbs.links` nennt die
  sichtbaren Glieder (Orakel und Klickwege), `crumbs.first` das erste sichtbare."
  (let [crumbs record.crumbs]
    (when (and crumbs crumbs.root (engine.element? crumbs.root))
      (let [(hx hy hw hh) (table.unpack (or record.crumb-rect [0 0 1 1]))
            items crumbs.items
            count (length items)
            gap crumbs.gap
            sep-width crumbs.sep-width]
        (engine.set-element-rect crumbs.root hx hy hw hh)
        ;; Von hinten so viele Glieder nehmen, wie in die Breite passen; das letzte (der Ordner) bleibt.
        (var first count)
        (var used 0)
        (var index count)
        (while (>= index 1)
          (let [item (. items index)
                sep (if (< index count) sep-width 0)]
            (if (<= (+ used sep item.width) hw)
                (do (set used (+ used sep item.width)) (set first index) (set index (- index 1)))
                (set index 0))))
        (var cx hx)
        (let [show? (and (> first 1) (<= (+ used crumbs.dots-width gap) hw))]
          (if show?
              (do
                (basic.set-rect crumbs.dots cx hy crumbs.dots-width hh)
                (engine.set-element-hidden crumbs.dots.root false)
                (set cx (+ cx crumbs.dots-width gap)))
              (engine.set-element-hidden crumbs.dots.root true)))
        (let [links []]
          (each [i item (ipairs items)]
            (let [shown (>= i first)]
              (when item.separator
                (if (and shown (> i first))
                    (do
                      (basic.set-rect item.separator cx hy (- sep-width gap) hh)
                      (engine.set-element-hidden item.separator.root false)
                      (set cx (+ cx sep-width)))
                    (engine.set-element-hidden item.separator.root true)))
              (if shown
                  (do
                    (basic.set-rect item.link cx hy item.width hh)
                    (engine.set-element-hidden item.link.root false)
                    (set cx (+ cx item.width gap))
                    (table.insert links item.link))
                  (engine.set-element-hidden item.link.root true))))
          (set crumbs.links links)
          (set crumbs.first first))))
    record))

(fn rebuild-crumbs [record]
  "Baut die Glieder der Brotkrume einmal je Ordner und Suche: je Glied einen Trenner (außer am Anfang) und den Knopf,
  dazu das Zeichen „…“ für abgeschnittene Glieder. `place-crumbs` legt sie danach nur um; es entsteht kein Element."
  (when (and record.crumbs record.crumbs.root (engine.element? record.crumbs.root))
    (engine.remove-element record.crumbs.root))
  (let [(hx hy hw hh) (table.unpack (or record.crumb-rect [0 0 1 1]))
        segments (crumb-segments record)
        size record.size
        font record.font
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        count (length segments)
        width-of (fn [text] (engine.text-width text size font))
        root (ui.build-under [:free {:id (.. record.prefix ".crumbs") :rect [hx hy hw hh]}]
                             {:parent record.root})
        sep-width (+ (width-of "›") gap) ; lang-ok
        items []]
    (each [i seg (ipairs segments)]
      (let [separator (when (> i 1)
                        (basic.label {:parent root :rect [0 0 1 hh] :text "›" :role :dim})) ; lang-ok
            link (basic.toggle {:parent root :rect [0 0 1 hh] :text seg.label
                                :selected (= i count) :on-click "project-crumb"})]
        ;; Der Umschaltknopf bringt die Knopffläche der Rolle `:button` mit; die Brotkrume ist aber ein flacher
        ;; Pfadtext (Rolle `:crumb`): ruhend ohne Fläche, überfahren dezent, das letzte Glied in voller Tinte.
        (let [crumb (engine.style-role :crumb)]
          (when crumb
            (engine.set-element-style (. link :root) crumb)
            (when (and (. link :label) (engine.element? (. link :label)))
              (engine.set-element-style (. link :label) crumb))))
        (set link.path seg.path)
        (table.insert items {:link link :separator separator
                             :width (+ (width-of seg.label) (* 2 pad))})))
    (set record.crumbs {:root root :items items :links []
                        :dots (basic.label {:parent root :rect [0 0 1 hh] :text "…" :role :dim})
                        :dots-width (width-of "…") :gap gap :sep-width sep-width})
    (place-crumbs record))
  record)

(fn update-crumbs [record]
  "Baut die Brotkrumen neu, wenn sich Ordner oder Suche geändert hat. Eine geänderte Breite legt nur um
  (`place-crumbs`)."
  (let [signature (.. record.folder "|" (or record.query ""))]
    (when (not= signature record.crumbs-signature)
      (set record.crumbs-signature signature)
      (rebuild-crumbs record))
    (place-crumbs record))
  record)

(fn place-header [record x y w]
  "Setzt Umschalter, Artfilter und Suchfeld rechts in die Kopfzeile; links bleibt der Platz der Reiter frei. Die
  Brotkrumen stehen seit design7 über dem Inhalt rechts (`relayout`), nicht mehr in der Reiterzeile.

  Die Wunschbreiten der Felder kommen aus der ganzen Kopfzeile, nicht aus dem Rest rechts der Reiter: Ein
  zusätzlicher Reiter im unteren Bereich („Zeitleiste“) verdrängt Artfilter, Suchfeld und Umschalter damit nicht; er
  nimmt ihnen nur Platz weg, wenn rechts von ihm wirklich zu wenig ist. Dann schrumpft zuerst das Suchfeld bis 100 dp
  (darunter passt ein Dateiname nicht mehr), dann der Artfilter bis 80 dp, dann das Suchfeld bis 60 dp, dann fallen
  die Umschalter fort und zuletzt der Artfilter; unter 60 dp fehlt das Suchfeld. Nichts überdeckt die Reiter."
  (let [gap (metrics.get :gap)
        height (metrics.get :field-height)
        offset (or record.tabs-width 0)
        hx (+ x offset (if (> offset 0) (math.max gap 24) 0))
        ;; Wirklich frei rechts der Reiter (der untere Bereich steht nur
        ;; unter der Mitte und ist im kleinsten Fenster rund 240 dp breit).
        room (math.max 0 (- (+ x w) hx))
        ;; Umschalter Kacheln/Liste links vom Artfilter: ein Segment aus zwei quadratischen Knöpfen in Feldhöhe,
        ;; 1 dp Fuge (wie das Segment im Musterblatt).
        views-w (if record.view-buttons (+ (* 2 height) SEGMENT-JOINT) 0)
        want-picker (math.max 80 (math.min 140 (math.floor (* w 0.28))))
        want-search (math.max 60 (math.min 240 (math.floor (* w 0.34))))
        need (fn [views picker search]
               (+ picker gap search (if views (+ views-w gap) 0)))]
    (var picker-w want-picker)
    (var search-w want-search)
    (var views-on true)
    (var picker-on true)
    (when (> (need true picker-w search-w) room)
      (set search-w (math.max (math.min want-search 100) (math.min search-w (- room (need true picker-w 0))))))
    (when (> (need true picker-w search-w) room)
      (set picker-w (math.max 80 (math.min picker-w (- room (need true 0 search-w))))))
    (when (> (need true picker-w search-w) room)
      (set search-w (math.max 60 (math.min search-w (- room (need true picker-w 0))))))
    (when (> (need true picker-w search-w) room)
      (set views-on false)
      (if (> (need false picker-w search-w) room)
          (do (set picker-on false)
              (set search-w (math.min want-search room)))
          (do (set search-w (math.min want-search (- room (need false picker-w 0))))
              (set picker-w (math.min want-picker (- room (need false 0 search-w)))))))
      (let [search-on (>= search-w 60)
            search-x (- (+ x w) search-w)
            picker-x (- search-x gap picker-w)
            views-x (- picker-x gap views-w)]
        (when record.view-buttons
          (basic.set-rect record.view-buttons.tiles views-x y height height)
          (basic.set-rect record.view-buttons.list (+ views-x height SEGMENT-JOINT) y height height)
          (engine.set-element-hidden record.view-buttons.tiles.root (not views-on))
          (engine.set-element-hidden record.view-buttons.list.root (not views-on)))
        (when record.kind-picker
          (form.set-rect record.kind-picker picker-x y picker-w height)
          (engine.set-element-hidden record.kind-picker.root (not picker-on)))
        (when record.search
          (form.set-rect record.search search-x y search-w height)
          (engine.set-element-hidden record.search.root (not search-on))
          ;; Reicht die Breite nicht für „Filter (Name oder Pfad)“, steht der kurze Platzhalter im Feld, statt
          ;; dass der lange abgeschnitten wird (Skalierung 2 im schmalen unteren Bereich).
          (let [inset (metrics.get :field-inset)
                full (t :ed.project_ui.filter_placeholder)
                full-w (+ (engine.text-width full record.size record.font) (* 2 inset))
                short? (< search-w full-w)]
            (when (not= short? record.placeholder-short)
              (set record.placeholder-short short?)
              (engine.set-element-text record.search.placeholder
                                       (t (if short? :ed.project_ui.filter_placeholder_short
                                                :ed.project_ui.filter_placeholder))))))
        record)))

(fn crumb-height [] (metrics.get :field-height))

(fn kind-label [kind]
  "Der Name einer Art im Artfilter (Mehrzahl aus der Sprachtabelle), sonst die Kennung."
  (var found nil)
  (each [_ item (ipairs (kind-items)) &until found]
    (when (= item.id kind) (set found item.label)))
  (or found (tostring kind)))

(fn refresh-entries [record]
  "Stellt den rechten Inhalt neu auf (Ordner des gewählten Ordners oder Treffer der Suche). Bei gesetztem Artfilter
  nennt der Leerzustand die Art und den Weg zurück (nicht nur „Keine Einträge“ ohne Hinweis auf den Filter)."
  (set record.entries (shown-entries record))
  (set record.grid.headers (not= record.query ""))
  (set record.grid.kind.entries (fn [] record.entries))
  (when (and record.grid record.grid.empty-text (engine.element? record.grid.empty-text))
    ;; Eine Suche ohne Treffer nennt den Suchtext und bietet „Suche leeren“ (wie VS Code); mittig, gedämpft.
    (let [searching (not= record.query "")
          label (if searching (t :ed.project_ui.search_empty {:query record.query})
                    (= record.kind :all) (t :ed.project_ui.no_files)
                    (t :ed.project_ui.no_files_kind {:kind (kind-label record.kind)}))]
      (when (not= record.empty-label label)
        (set record.empty-label label)
        (tiles.set-empty record.grid label
                         (when searching {:text (t :ed.project_ui.search_clear) :on-click SEARCH-CLEAR-CALLBACK})))))
  (tiles.refresh record.grid)
  record)

(fn select-folder [record path open-tree]
  "Wählt einen Ordner: linke Auswahl, rechter Inhalt, Brotkrumen. open-tree klappt den Baum bis dorthin auf."
  ;; Ein anderer Ordner beginnt ohne gewählte Datei. Die Auswahl ist eine Stelle
  ;; in der Liste; blieb sie stehen, war im neuen Ordner ein Eintrag gewählt, den niemand gewählt hatte.
  (when (not= (or path "") record.folder)
    (set record.selected nil)
    (when record.grid (tiles.set-selected record.grid 0)))
  (set record.folder (or path ""))
  (when open-tree (reveal-folder record record.folder))
  (refresh-entries record)
  (update-crumbs record)
  record)

(fn tree-select [record _node-index node _mods]
  (when node
    (select-folder record node.id false)
    (emit record.callbacks SELECT-CALLBACK node))
  record)

(fn tree-activate [record node-index node]
  "Doppelklick auf einen Ordner im Baum: aufklappen und seinen Inhalt zeigen."
  (when node
    (load-folder record node-index)
    (set (. record.nodes node-index :expanded) true)
    (data-tree.set-nodes record.tree record.nodes)
    (select-folder record node.id false))
  record)

(fn tree-expand [record node-index expanded]
  (let [node (. record.nodes node-index)]
    (when node
      (when expanded (load-folder record node-index))
      (set node.expanded (= expanded true))
      (data-tree.set-nodes record.tree record.nodes)
      (when expanded (select-folder record node.id false))))
  record)

(fn entry-position [record path]
  (var found nil)
  (each [index entry (ipairs record.entries) &until found]
    (when (= entry.id path) (set found index)))
  found)

(fn entry-under [record position]
  (. record.entries position))

(fn show-entry [record path]
  "Den Ordner der Datei im Ordnerbaum wählen und die Datei rechts wählen und ins Bild rollen (nach dem Anlegen,
  Vorher zeigte der Baum einen anderen Ordner als die Brotkrumen, und die neue Datei stand unterhalb des
  Bildes). Der Inhalt wird dabei frisch gelesen: Die neue Datei stand sonst noch nicht in der Liste."
  (let [folder (or (dirname path) "")]
    (set record.listings {})
    (set record.walk nil)
    (select-folder record folder true)
    (let [position (entry-position record path)]
      (when position
        (set record.selected position)
        (tiles.set-selected record.grid position)
        (tiles.scroll-to record.grid position))))
  record)

(fn group-label [record path]
  (let [dir (dirname path)]
    (if (= dir "") record.name dir)))

(fn activate-entry [record entry]
  (if (and entry entry.folder)
      (do (select-folder record entry.id true)
          (emit record.callbacks SELECT-CALLBACK entry))
      (open-node record entry record.callbacks))
  record)

(fn rename-shortcut []
  "Kürzeltext von „Umbenennen“ aus dem Register der Kürzel (F2, Befehl edit.rename der Anwendung); nil ohne Bindung
  (etwa in einer Spielwiese ohne Editor). Kein getippter Kürzeltext (die Kürzel kommen aus editor_keys)."
  (let [text ((. (require :editor_keys) :display-text) "edit.rename")]
    (and text (not= text "") text)))

(fn menu-items [record node in-tree]
  "Einträge des Kontextmenüs. „Alle einklappen/ausklappen“ gehören dem
  Ordnerbaum (in-tree); an Dateien und Ordnern der Inhaltsliste rechts stehen sie nicht (dort klappt nichts).
  Pfad kopieren, Duplizieren, Im Dateimanager zeigen; F2 am Umbenennen. Die
  Projektwurzel im Ordnerbaum (Kennung leer) hat keinen Pfad, den man kopieren, duplizieren oder umbenennen könnte."
  (let [root (and node (= node.id ""))
        fixed (and node (or root (project.project-file? node.id)))
        openable (and node (or node.folder (project.openable? node)))
        ;; „Öffnen“ an einer Datei mit dem Dateisymbol, am Ordner mit dem Ordnersymbol (nicht
        ;; überall der Ordner aus „Datei → Öffnen“).
        items [{:id "open" :label (t :ed.project_ui.menu_open) :enabled (not (not openable))
                :symbol (if (and node (not node.folder)) "file" "folder")}
               {:label (t :ed.project_ui.menu_new)
                :items (icollect [_ pair (ipairs NEW-KINDS)]
                         {:id (.. "new-" (. pair 1)) :label (t (. pair 2))})}
               {:separator true}
               {:id "copy-path" :label (t :ed.project_ui.menu_copy_path) :enabled (and node (not root))}
               {:id "duplicate" :label (t :ed.project_ui.menu_duplicate) :enabled (and node (not fixed))}
               {:id "rename" :label (t :ed.project_ui.menu_rename) :enabled (and node (not fixed))
                :shortcut (rename-shortcut)}
               {:id "delete" :label (t :ed.project_ui.menu_delete) :enabled (and node (not fixed))}
               {:separator true}
               {:id "file-manager" :label (t :ed.project_ui.menu_show_in_file_manager)}]]
    ;; Nach „Duplizieren“, nur an einer Materialdatei, nicht an Ordnern (Unreal „Create Material Instance“).
    (when (and node (not node.folder) (node.id:match "%.material$"))
      (table.insert items 6 {:id "material-instance" :label (t :ed.project_ui.menu_material_instance) :symbol "material"}))
    (when in-tree
      (table.insert items {:separator true})
      (table.insert items {:id "collapse-all" :label (t :ed.project_ui.menu_collapse_all)})
      (table.insert items {:id "expand-all" :label (t :ed.project_ui.menu_expand_all)}))
    ;; Symbole aus der gemeinsamen Zuordnung der Befehle (command_icons).
    (command-icons.decorate items)))

(fn context-menu [record node point in-tree]
  "Rechte Taste auf einem Eintrag oder im leeren Bereich rechts: Öffnen, Neu ▸, Umbenennen, Löschen; im Ordnerbaum
  (in-tree) dazu „Alle einklappen/ausklappen“."
  (set record.context node)
  (set record.context-folder (if (and node node.folder) node.id
                                 node (dirname node.id)
                                 record.folder))
  (menus.context {:point point :area (or record.area [1280 720]) :band-under true
                  :items (if node (menu-items record node in-tree)
                             (command-icons.decorate
                               [{:label (t :ed.project_ui.menu_new)
                                 :items (icollect [_ pair (ipairs NEW-KINDS)]
                                          {:id (.. "new-" (. pair 1)) :label (t (. pair 2))})}
                                {:separator true}
                                {:id "file-manager" :label (t :ed.project_ui.menu_show_in_file_manager)}]))
                  :font record.font :size record.size :on-action CONTEXT-CALLBACK})
  true)

(fn finish-edit [record]
  (let [edit record.edit]
    (when edit
      (set record.edit nil)
      (when record.callbacks (tset record.callbacks edit.name nil))
      (when (and edit.field (engine.element? edit.field.root)) (form.remove edit.field))
      (when (and edit.restore (engine.element? edit.restore)) (engine.focus-element edit.restore))))
  record)

(fn split-extension [name]
  "Zerlegt einen Dateinamen in Stamm und Endung (letzter Punkt, nicht am Anfang). Ohne Endung ist der Stamm der
  ganze Name und die Endung Leerstring."
  (let [(stem extension) (name:match "^(.*)(%.[^./]+)$")]
    (if (and stem (> (length stem) 0)) (values stem extension) (values name ""))))

(fn commit-edit [record value]
  (let [edit record.edit]
    (when edit
      (let [typed (or value (engine.element-text edit.field.field) "")
            ;; Wer den Stamm ändert, behält die Endung. Tippt jemand den ganzen Namen
            ;; ohne Endung (etwa nach Strg+A), kommt sie zurück; eine ausdrücklich getippte andere Endung bleibt.
            text (if (and edit.extension (not= edit.extension "")
                         (not (typed:find "%.")))
                     (.. typed edit.extension)
                     typed)]
        (finish-edit record)
        (emit record.callbacks RENAME-REQUEST-CALLBACK edit.path text))))
  record)

(fn cancel-edit [record]
  (finish-edit record))

(fn begin-rename [record node]
  "Bearbeitet den Namen eines Eintrags rechts direkt in der Zeile; Eingabe meldet ihn an die Anwendung. Bei einer
  Datei ist nur der Stamm gewählt, die Endung bleibt stehen (sonst schriebe
  das Umbenennen von `m2.material` in `blau` die Datei ohne Endung)."
  (let [path (if (= (type node) :table) (and node node.id) node)
        folder (and (= (type node) :table) node.folder)
        position (and path (entry-position record path))
        rect (and position (tiles.label-rect record.grid position))]
    ;; Aus dem Ordnerbaum links steht der Ordner rechts nicht in der Liste (rechts zeigt
    ;; sein Inhalt). Dann zeigt die rechte Fläche den Elternordner mit dem Eintrag gewählt, und das Feld öffnet im
    ;; nächsten Schritt, wenn seine Kachel ein Rechteck hat.
    (when (and path (not rect) (not (project.project-file? path)) (not (and (= (type node) :table) node.retry)))
      (show-entry record path)
      (set record.pending-rename {: path : folder :step (engine.raw.engine_step_number)}))
    (when (and path rect (not (project.project-file? path)))
      (set record.pending-rename nil)
      (let [text (basename path)
            (stem extension) (if folder (values text "") (split-extension text))
            name (.. record.prefix ".rename")
            field (form.text-field {:parent record.root :rect rect :text text
                                    :font record.font :size record.size :on-submit name})]
        (set record.edit {:path path :field field :name name :extension extension :select-length (length stem)
                          :restore record.grid.viewport :step (engine.raw.engine_step_number) :tries 0})
        (when record.callbacks
          (tset record.callbacks name (fn [_record value] (commit-edit record value))))
        (engine.focus-element field.field)
        (text-edit.select-range field.field (length stem) 0)
        true))))

(fn inside? [element root]
  "Ob element root ist oder darunter liegt (höchstens 32 Ebenen)."
  (var current element)
  (var found false)
  (for [_ 1 32 &until (or found (not current))]
    (if (= current root) (set found true)
        (set current (engine.element-parent current))))
  found)

;; So viele Schritte holt das Feld den Fokus zurück, den ein schließendes Kontextmenü
;; seinem alten Ziel zurückgibt; bleibt er auch danach fort, schließt das Feld, statt über der Kachel liegen zu bleiben.
(local FOCUS-TRIES 3)

(fn step-edit [record]
  (let [pending record.pending-rename]
    ;; Umbenennen aus dem Ordnerbaum, ein Schritt nach dem Zeigen des Eintrags rechts (einmal).
    (when (and pending (> (engine.raw.engine_step_number) pending.step))
      (set record.pending-rename nil)
      (when (not record.edit)
        (begin-rename record {:id pending.path :folder pending.folder :retry true}))))
  (let [edit record.edit]
    (when edit
      ;; Das Kontextmenü gibt beim Schließen den Fokus an sein altes Ziel zurück (nach dem Rückruf, der das Feld
      ;; angelegt hat). Ohne diesen Rückweg gingen Getipptes und Eingabe dorthin, etwa in ein Feld des Inspektors.
      (when (and (not edit.focused) (> (engine.raw.engine_step_number) edit.step)
                 (not= (engine.focused-element) edit.field.field))
        (if (< edit.tries FOCUS-TRIES)
            (do (set edit.tries (+ edit.tries 1))
                (engine.focus-element edit.field.field))
            (set edit.lost true)))
      (when record.callbacks
        (when (not (. record.callbacks edit.name))
          (tset record.callbacks edit.name (fn [_record value] (commit-edit record value)))))
      ;; Der Fokus wird erst im nächsten Schritt wirksam; bis dahin gilt ein anderer Fokus nicht als Verlassen.
      (when (= (engine.focused-element) edit.field.field) (set edit.focused true))
      (let [shared engine.state.ui-text]
        (when (and (not edit.selected) shared (= shared.active edit.field.field))
          (set edit.selected true)
          ;; Die Auswahl deckt nur den Stamm; die Endung bleibt zum Ansehen stehen.
          (text-edit.select-range edit.field.field
                                  (or edit.select-length
                                      (length (or (engine.element-text edit.field.field) ""))) 0)))
      (var escape false)
      (var submit false)
      (var outside false)
      (for [index 1 (engine.ui-event-count)]
        (let [(kind target _ _ _ _ _ _ _ _ key) (engine.ui-event index)]
          (when (= kind :key)
            (if (= key 41) (set escape true)
                (= key 10) (set submit true)))
          ;; Ein Druck neben das Feld schließt es, auch wo der Druck den Fokus nicht verschiebt (freie Fläche).
          (when (and (= kind :press) target (> (engine.raw.engine_step_number) edit.step)
                     (not (inside? target edit.field.root)))
            (set outside true))))
      ;; Eingabe übernimmt das Feld selbst (der Rückruf aus dem Formular kommt je nach Reihenfolge der Schritte zu
      ;; spät); Escape bricht ab, ein Fokus außerhalb ebenso.
      (if submit
          (commit-edit record (engine.element-text edit.field.field))
          (or escape edit.lost)
          (cancel-edit record)
          outside
          (do (set edit.restore nil) (cancel-edit record))
          (and edit.focused (> (engine.raw.engine_step_number) edit.step)
               (not= (engine.focused-element) edit.field.field))
          (do (set edit.restore nil) (cancel-edit record)))))
  record)

(fn step [_root callbacks]
  "Einmal je Schritt: die Rückrufe gehören dem neu geladenen Skript (F5). Kein Bau in ruhigen Schritten."
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (each [_ record (ipairs state.trees)]
        (set record.callbacks callbacks)
        (step-edit record))
      (each [_ record (ipairs state.starts)] (set record.callbacks callbacks)))))

(fn set-all-expanded [record expanded]
  "Klappt alle Ordner auf oder zu. Ausklappen liest fehlende Verzeichnisse einmal."
  (if expanded
      (do
        (var index 1)
        (while (<= index (length record.nodes))
          (let [node (. record.nodes index)]
            (when (and node node.folder)
              (set node.expanded true)
              (load-folder record index)))
          (set index (+ index 1))))
      (each [_ node (ipairs record.nodes)]
        (when node.folder (set node.expanded false))))
  (data-tree.set-nodes record.tree record.nodes)
  record)

(fn copy-path [record path]
  "Legt den Pfad im Projekt (wie `scenes/yard.scene`, so wie Szenen, Skripte und
  project.game ihn nennen) in die Zwischenablage des Systems und meldet ihn."
  (engine.set-clipboard-text path)
  (message record (t :ed.project_ui.path_copied {:path path}))
  path)

(fn part-of [record target]
  "Welche Seite des Projektbrowsers ein Element trägt: :tree (Ordnerbaum), :grid (Inhalt rechts) oder nil."
  (when (and record target (engine.element? target))
    (if (and record.tree record.tree.view record.tree.view.root (inside? target record.tree.view.root)) :tree
        (and record.grid record.grid.root (inside? target record.grid.root)) :grid
        nil)))

(fn rename-selected [record part]
  "F2 im Projektbrowser (wie Godot): benennt die gewählte Datei rechts um, wurde zuletzt der Ordnerbaum bedient
  (part :tree), den gewählten Ordner (über den Weg des Kontextmenüs). Ohne Auswahl oder für project.game und die
  Wurzel eine Meldung. Welche Seite zuletzt bedient wurde, führt die Anwendung (letzter Druck, editor_files)."
  (let [in-tree (= part :tree)
        node (if in-tree (data-tree.node-of record.tree (data-tree.selected record.tree))
                 (and record.selected (> record.selected 0) (. record.entries record.selected)))]
    (if (or (not node) (= node.id "") (project.project-file? node.id))
        (do (message record (t :ed.project_ui.rename_nothing)) nil)
        (begin-rename record node))))

(fn run-context [record id callbacks]
  (let [node record.context]
    (if (or (= id "collapse-all") (= id "expand-all"))
        (do (set-all-expanded record (= id "expand-all"))
            (message record (if (= id "expand-all") (t :ed.project_ui.all_expanded)
                                (t :ed.project_ui.all_collapsed))))
        (= (id:sub 1 4) "new-")
        (emit callbacks NEW-REQUEST-CALLBACK (id:sub 5) (or record.context-folder record.folder))
        (= id "open")
        (when node (activate-entry record node))
        (= id "copy-path")
        (when node (copy-path record node.id))
        (= id "duplicate")
        (when node (emit callbacks DUPLICATE-REQUEST-CALLBACK node.id))
        (= id "material-instance")
        (when node (emit callbacks "project-material-instance" node.id))
        (= id "file-manager")
        ;; Ein Ordner zeigt sich selbst, eine Datei ihren Ordner, der leere Bereich den gewählten Ordner.
        (emit callbacks SHOW-REQUEST-CALLBACK (if (and node node.folder) node.id
                                                  node (dirname node.id)
                                                  (or record.context-folder record.folder))
              ;; Eine Datei nennt sich mit, damit der Dateimanager sie markieren kann.
              (and node (not node.folder) node.id))
        (= id "rename")
        (when node (begin-rename record node))
        (= id "delete")
        (when node (emit callbacks DELETE-REQUEST-CALLBACK node.id))))
  record)

(fn tree-filter [record _field text]
  "Die Suche durchsucht das ganze Projekt; ein leerer Text zeigt wieder den gewählten Ordner."
  (set record.query (or text ""))
  (refresh-entries record)
  (update-crumbs record)
  (length record.entries))

(fn context-items []
  "Einträge des Baumkontextmenüs: die beiden Sammelbefehle für alle Ordner."
  [{:id :collapse-all :label (t :ed.project_ui.menu_collapse_all)}
   {:id :expand-all :label (t :ed.project_ui.menu_expand_all)}])

(fn context-action [id]
  "Führt einen Eintrag des Baumkontextmenüs am sichtbaren Projektbaum aus."
  (let [record (first-tree)]
    (when record
      (set-all-expanded record (= id :expand-all))
      (message record (if (= id :expand-all) (t :ed.project_ui.all_expanded)
                          (t :ed.project_ui.menu_collapse_all))))
    record))

(local TILE-WIDTH 88)

(fn apply-view [record view]
  "Kacheln (großes Symbol oder Kleinbild über dem Namen, feste Breite wie im FileSystem von Godot) oder Liste (eine
  Zeile je Eintrag über die ganze Breite mit den Spalten Name, Art, Größe, Geändert wie im Explorer); setzt die Wahl am
  Umschalter und legt den Inhalt um (Liste oder Kacheln aus Symbol und Namen)."
  ;; Ohne Wahl die Liste (Vorgabe, `editor_frame` :project-view).
  (let [view (if (= view :tiles) :tiles :list)]
    (set record.view view)
    (when record.view-buttons
      (basic.set-selected record.view-buttons.tiles (= view :tiles))
      (basic.set-selected record.view-buttons.list (= view :list)))
    (when record.grid
      (if (= view :list)
          (do (tiles.set-tile-mode record.grid :compact) (tiles.set-cell-width record.grid :fill))
          (do (tiles.set-cell-width record.grid TILE-WIDTH) (tiles.set-tile-mode record.grid :tiles)))
      (when (and record.selected (> record.selected 0)) (tiles.scroll-to record.grid record.selected))))
  record)

;; --- Spalten der Liste ---

(fn entry-info [entry]
  "Größe und Änderungszeit eines Eintrags (einmal je Auffrischung gelesen; die Einträge entstehen dabei neu)."
  (when (= entry.info nil)
    (set entry.info (or (engine.file-info entry.id) false)))
  entry.info)

(fn entry-kind [entry]
  (if entry.folder (t :ed.project_ui.kind_folder)
      (let [kind (editor-model.kind-of entry.id)]
        (if (and kind (not= kind :other)) (editor-model.kind-label kind)
            (let [ext (entry.id:match "%.([^./]+)$")]
              (if ext (t :ed.project_ui.kind_ext {:ext (string.upper ext)}) (t :ed.project_ui.kind_file)))))))

(fn entry-detail [entry id]
  (case id
    :kind (entry-kind entry)
    :size (let [info (entry-info entry)]
            (if (or entry.folder (not info)) "" (data-model.format-size info.size)))
    :modified (let [info (entry-info entry)]
                (or (and info (project.date-text info.modified (os.time))) ""))
    _ ""))

(fn entry-sort-value [entry id]
  (case id
    :kind (entry-kind entry)
    :size (let [info (entry-info entry)] (if (and info (not entry.folder)) info.size 0))
    :modified (let [info (entry-info entry)] (if info info.modified 0))
    _ nil))

(fn view-button [record symbol text]
  "Knopf des Umschalters Kacheln/Liste: ein Segment (Rolle :segment, erhaben, die gewählte Hälfte eingedrückt), Symbol
  ohne Text und ohne Tönung (`:symbol-on-fill`; der Akzent am Symbol gilt nur Schaltern an/aus), Hinweis.
  Nur die äußeren Ecken des Segments sind rund."
  (let [button (basic.toggle {:parent record.root :rect [0 0 (metrics.get :field-height) (metrics.get :field-height)] :text "" :symbol symbol
                              :symbol-size (metrics.get :icon-size-small) :on-change VIEW-CALLBACK})
        r (metrics.get :radius)
        first? (= symbol "grid")]
    (engine.set-element-style button.root (window.role-of :segment))
    (engine.set-element-style-property button.root 3 (if first? r 0) (if first? 0 r) (if first? 0 r) (if first? r 0))
    (when (and button.icon (engine.element? button.icon))
      (engine.set-element-style button.icon (window.role-of :symbol-on-fill)))
    (basic.hint button text)
    ;; Name für den Befehlskanal und die Drehbücher (`#project-view.tiles`, `#project-view.list`).
    (ui.note-name button.root (.. "project-view." (if (= symbol "grid") "tiles" "list")))
    button))

(fn relayout [record]
  "Legt Ordnerbaum und Inhalt in die Flächen des Teilers (nach Zug und Größenwechsel). Über dem Inhalt rechts steht
  eine Zeile mit den Brotkrumen (wie der Pfad über dem Inhalt im Project-Fenster von Unity und im Explorer;
  in der Reiterzeile läsen sie sich als dritter Reiter)."
  (when record.splitter
    (let [(fx fy fw fh) (engine.element-rect record.splitter.first)
          (sx sy sw sh) (engine.element-rect record.splitter.second)
          ch (crumb-height)
          inset (metrics.get :gap)]
      (data-view.set-rect record.tree.view [fx fy fw fh])
      (set record.crumb-rect [(+ sx inset) sy (math.max 1 (- sw (* 2 inset))) ch])
      (set record.crumbs-width (math.max 1 (- sw (* 2 inset))))
      (update-crumbs record)
      (tiles.set-rect record.grid [sx (+ sy ch) sw (math.max 1 (- sh ch))]))
    (engine.ui-layout))
  record)

(fn set-split [record position]
  "Setzt die Breite des Ordnerbaums (Einstellung split.project) und legt beide Flächen neu."
  (set record.split-width position)
  (set record.splitter.position position)
  (layout.splitter-layout record.splitter)
  (relayout record)
  record)

(fn tree-nodes [record]
  [(root-node record)])

(fn create-tree [options]
  "Baut den Projektbrowser im unteren Bereich. options: :root-name :root :routes :parent :rect :tabs-width
  (Breite der Reiter links in der Kopfzeile) :settings (Projektdatei) :name :start-scene :split (Breite des
  Ordnerbaums) :area :font :size :callbacks; für Dateien freiwillig :thumbnail, :symbol und :hint (fn [pfad] wert|nil:
  Kleinbild, Ersatz des Symbols, Hinweis). Liefert den Eintrag (F5-fest in engine.state)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 280 380]))
        measures (sizes opts)
        prefix (next-prefix)
        title (metrics.get :field-height)
        gap measures.gap
        content-y (+ y title gap)
        content-h (math.max 1 (- h title gap))
        split-width (math.max 140 (math.min (or opts.split 220) (- w (metrics.get :splitter-width) 200)))
        record {:prefix prefix :settings (or opts.settings {}) :name (or opts.name (t :ed.project_ui.default_name))
                :start-scene opts.start-scene :font opts.font :size measures.size
                :row-height measures.row-height :gap measures.gap
                :tabs-width (or opts.tabs-width 0)
                :rect [x y w h] :nodes [] :entries [] :listings {} :walk nil
                :folder "" :query "" :kind :all :area opts.area :callbacks opts.callbacks
                :split-width split-width :context nil :context-folder "" :grid nil :crumbs nil
                :crumbs-signature nil :crumbs-width 1 :edit nil}]
    ;; Die Wächter: Baum, Formular und Raster; dazu der Teiler (:window) und die Projektrückrufe (F5).
    (data-tree.add-root (. opts :root-name) opts.root opts.routes)
    (form.add-root (. opts :root-name) opts.root opts.routes)
    (tiles.add-root (. opts :root-name) opts.root opts.routes)
    ;; Der Wächter :window führt den Zug am Spaltenteiler aus; window.add-root meldet ihn an (er fehlt sonst,
    ;; solange kein Fenster gebaut ist).
    (window.add-root (. opts :root-name) opts.root opts.routes)
    (widgets.ensure-root (. opts :root-name) opts.root opts.routes {:watches [:editor-project]})
    (set record.root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}]
                                      {:parent opts.parent}))
    ;; Kopfzeile: Artfilter und Suchfeld rechts; die Brotkrumen füllen den Platz dazwischen.
    (set record.kind-picker (form.choice {:parent record.root
                                          :rect [x y 120 title]
                                          :items (kind-items) :value :all :area (or opts.area [1280 720])
                                          :on-change KIND-CALLBACK
                                          :font opts.font :size measures.size}))
    (set record.view-buttons {:tiles (view-button record "grid" (t :ed.project_ui.view_tiles))
                              :list (view-button record "sequence" (t :ed.project_ui.view_list))})
    (set record.search (form.text-field {:parent record.root
                                         :rect [x y 200 title]
                                         :text ""
                                         :placeholder (t :ed.project_ui.filter_placeholder)
                                         :font opts.font :size measures.size
                                         :on-change FILTER-CALLBACK}))
    ;; Zwei Spalten mit ziehendem Teiler: links der Ordnerbaum, rechts der Inhalt.
    (set record.splitter
         (layout.splitter {:parent record.root
                           :rect [x content-y w content-h] :axis :x
                           :position split-width :min-first 140 :min-second 200
                           :thickness (metrics.get :splitter-width)
                           :on-change "project-split"}))
    (let [(fx fy fw fh) (engine.element-rect record.splitter.first)
          (sx sy sw sh) (engine.element-rect record.splitter.second)]
      (set record.nodes (tree-nodes record))
      (set record.tree
           (data-tree.create {:layout-epoch rect-source.layout-epoch :parent record.splitter.first
                              :rect [fx fy fw fh] :nodes record.nodes :row-height measures.row-height
                              :font opts.font :size measures.size :selection :single :drag false
                              :mark false :icon true :twisty-symbol true
                              :on-select (fn [_view node-index node mods]
                                           (tree-select record node-index node mods))
                              :on-activate (fn [_view node-index node]
                                             (tree-activate record node-index node))
                              :on-expand (fn [_view node-index expanded]
                                           (tree-expand record node-index expanded))
                              :on-context (fn [_view node-index node point]
                                            (context-menu record node point true))}))
      (load-folder record 1)
      (set record.grid
           (tiles.create {:parent record.splitter.second :rect [sx sy sw sh]
                          :compact true :cell-width :auto :cell-height measures.row-height
                          ;; Zeilen ohne Zwischenraum wie im Ordnerbaum daneben (20 dp Teilung).
                          :min-cell-width 96 :max-cell-width 240 :row-gap 0
                          :search false :headers false
                          :empty-label (t :ed.project_ui.no_files) :empty-centered true
                          :font opts.font :size measures.size
                          ;; Liste mit Spalten wie der Explorer, Kacheln mit großem Symbol wie Godot.
                          ;; Vorrang bei wenig Breite (der untere Bereich steht nur unter der Mitte):
                          ;; Geändert, dann Größe, zuletzt Art (die zeigt schon das Symbol).
                          :details [{:id :kind :label (t :ed.project_ui.column_kind) :width (* 7 measures.size)
                                     :priority 3}
                                    {:id :size :label (t :ed.project_ui.column_size) :width (* 6 measures.size)
                                     :align :right :priority 2}
                                    {:id :modified :label (t :ed.project_ui.column_modified)
                                     :width (* 7 measures.size) :priority 1}]
                          :name-label (t :ed.project_ui.column_name)
                          :sort-key (or opts.sort-key :name) :sort-descending opts.sort-descending
                          :on-sort (fn [column descending] (emit record.callbacks SORT-SAVE-CALLBACK column descending))
                          :symbol-tiles true :symbol-size (* 2 (metrics.get :icon-size))
                          ;; Kleinbilder (Kugeln der Materialien) auch in der Liste, im Symbolplatz.
                          :row-thumbnails true
                          :drag-image true
                          :kind {:entries (fn [] record.entries)
                                 :key (fn [entry] entry.id)
                                 :title (fn [entry] entry.label)
                                 ;; Die Anwendung kann das Symbol einer Datei ersetzen (Warnsymbol eines
                                 ;; Materials mit abgelehnter Kette) und einen Hinweis geben (Titel des Materials).
                                 :symbol (fn [entry] (or (and opts.symbol (not entry.folder) (opts.symbol entry.id))
                                                         entry.symbol "file"))
                                 :hint (fn [entry] (and opts.hint (not entry.folder) (opts.hint entry.id)))
                                 :thumbnail (fn [entry] (and opts.thumbnail (not entry.folder) (opts.thumbnail entry.id)))
                                 :detail (fn [entry id] (entry-detail entry id))
                                 :sort-value (fn [entry id] (entry-sort-value entry id))
                                 :rank (fn [entry] (if entry.folder 0 1))
                                 :group (fn [entry] (if (= record.query "") ""
                                                         (group-label record entry.id)))
                                 :open (fn [entry] (activate-entry record entry))
                                 :dragged (fn [entry] {:path entry.id :title entry.label})}
                          :on-select (fn [entry position]
                                        (set record.selected position)
                                        (emit record.callbacks SELECT-CALLBACK entry))
                          :on-context (fn [entry _position point]
                                        (context-menu record entry point))
                          :on-background (fn [point]
                                           (context-menu record nil point))})))
    (place-header record x y w)
    (refresh-entries record)
    (relayout record)
    (apply-view record opts.view)
    (table.insert (. (store) :trees) record)
    record))

(fn set-tree-project [record options]
  "Neues Projekt: Angaben tauschen, Ordnerbaum und Inhalt neu bauen, Filter leeren."
  (set record.settings (or options.settings {}))
  (set record.name (or options.name (t :ed.project_ui.default_name)))
  (set record.start-scene options.start-scene)
  (set record.listings {})
  (set record.walk nil)
  (set record.folder "")
  (set record.query "")
  (engine.set-element-text record.search.field "")
  (set record.kind :all)
  (when record.kind-picker
    (set record.kind-picker.state.value :all)
    (form.draw-choice record.kind-picker))
  (set record.nodes (tree-nodes record))
  (data-tree.set-nodes record.tree record.nodes)
  (load-folder record 1)
  (refresh-entries record)
  (set record.crumbs-signature nil)
  (update-crumbs record)
  record)

(fn tree-refresh [record show]
  "Liest Ordnerbaum und Inhalt neu; zuvor offene Ordner klappt sie wieder auf. Mit show (Pfad einer eben angelegten
  Datei) zeigt der Baum ihren Ordner und rechts ist sie gewählt; sonst bleibt der gewählte Ordner gewählt."
  (let [open-paths []]
    (each [_ node (ipairs record.nodes)]
      (when (and node.folder node.expanded) (table.insert open-paths node.id)))
    (set record.listings {})
    (set record.walk nil)
    (set record.nodes (tree-nodes record))
    (data-tree.set-nodes record.tree record.nodes)
    (load-folder record 1)
    (each [_ path (ipairs open-paths)]
      (when (not= path "") (reveal-folder record path)))
    (if (and show (not= show ""))
        (show-entry record show)
        (if (= record.folder "")
            (data-tree.select-node record.tree 1)
            (reveal-folder record record.folder)))
    (refresh-entries record)
    (set record.crumbs-signature nil)
    (update-crumbs record)
    record))

(fn mark-tree-laid [record]
  "Meldet dem Ordnerbaum, dass seine Fläche unverändert bleibt; dann braucht er im nächsten Schritt keine
  Rechteckabfrage."
  (when (and record record.tree record.tree.view) (data-view.mark-laid record.tree.view))
  record)

(fn set-tree-rect [record rect]
  "Setzt die Fläche des Projektbrowsers; Kopfzeile, Teiler, Baum und Inhalt folgen sofort."
  (let [(x y w h) (table.unpack rect)
        title (metrics.get :field-height)
        gap (metrics.get :gap)]
    (set record.rect rect)
    (engine.set-element-rect record.root x y w h)
    (rect-source.forget)
    (place-header record x y w)
    (engine.set-element-rect record.splitter.root x (+ y title gap) w (math.max 1 (- h title gap)))
    ;; Das Layout klemmt die Lage des Teilers bei schmaler Fläche und schreibt sie zurück;
    ;; gewünscht bleibt die zuletzt gezogene Breite (split-width), damit der Ordnerbaum nach dem Vergrößern
    ;; wieder so breit ist.
    (when record.split-width (set record.splitter.position record.split-width))
    (layout.splitter-layout record.splitter)
    (relayout record)
    (engine.ui-layout))
  record)

(fn set-kind [record kind]
  "Setzt den Artfilter und stellt den Inhalt neu auf (Ordner bleiben, Dateien anderer Art verschwinden)."
  (set record.kind (or kind :all))
  (when record.kind-picker
    (set record.kind-picker.state.value record.kind)
    (form.draw-choice record.kind-picker))
  (refresh-entries record)
  record)

(fn remove-tree [record]
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (when (and record.tree record.tree.view) (data-view.remove record.tree.view))
  (when record.grid (tiles.remove record.grid))
  (let [trees (. (store) :trees)]
    (for [index (length trees) 1 -1]
      (when (= (. trees index) record) (table.remove trees index))))
  record)

;;; --- Startseite ---
;; Eine mittige Spalte wie Godots Projektverwaltung, Unity Hub und der
;; Startbildschirm von VS Code, aber kompakt: Titel mit „Neues Projekt …“ als Hauptaktion, darunter Pfadfeld und
;; „Öffnen“, dann die zuletzt geöffneten Projekte als Liste (Name, Pfad gedämpft, Datum rechts). Ein Klick auf eine
;; Zeile öffnet das Projekt (wie Unity Hub und VS Code).

(local START-ROW-CALLBACK "project-start-row")
(local START-EXAMPLE-CALLBACK "project-start-example")

(fn set-role [id name]
  (engine.set-element-style id (or (engine.style-role name) 0)))

(fn start-geometry [record x y w h]
  "Rechtecke der Startseite aus der Fläche: Spalte höchstens 44 Schriftgrößen breit, mittig. Rechts bleibt Platz für
  die Leiste des Rollbereichs (sie steht nur, wenn die Seite rollt)."
  (let [w (- w (metrics.get :scrollbar-width))
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        row (metrics.get :row-height)
        field-h (metrics.get :field-height)
        title-h (metrics.get :title-height)
        column (math.min (* 44 record.size) (math.max 160 (- w (* 2 pad))))
        left (+ x (math.floor (/ (- w column) 2)))
        top (+ y (math.max pad (math.min 48 (math.floor (* 0.08 h)))))
        new-w (math.min (math.floor (/ column 2)) (* 11 record.size))
        open-w (math.min (math.floor (/ column 3)) (* 8 record.size))
        hint-y (+ top title-h)
        field-y (+ hint-y row (* 3 gap))
        message-y (+ field-y field-h gap)
        count-y (+ message-y row (* 2 gap))
        list-y (+ count-y row gap)
        list-h (math.max row (- (+ y h) list-y pad))]
    {:left left :column column :top top :title-h title-h :new-w new-w :open-w open-w :hint-y hint-y :field-y field-y
     :field-h field-h :message-y message-y :count-y count-y :list-y list-y :list-h list-h :row row :gap gap
     :entry-h (+ (* 2 row) gap)}))

(fn recent-info [path]
  "Angaben eines zuletzt geöffneten Projekts: Name, gezeigter Pfad, Datum der project.game (oder „nicht gefunden“)."
  (let [file (.. (string.match path "^(.-)/*$") "/" (project.project-file-name))
        info (if (= (path:sub 1 1) "/") (engine.file-info-absolute file) (engine.file-info file))]
    {:name (project.project-name path)
     :path (project.display-path path (engine.home-directory))
     :date (if info
               (or (project.date-text info.modified (os.time)) "")
               (t :ed.project_ui.recent_missing))
     :missing (= info nil)}))

(fn elide-front [text width size font]
  "Kürzt einen Pfad vorn mit „…“, bis er in width passt: Bei Pfaden zählt das Ende (Ordner des Projekts)."
  (if (<= (engine.text-width text size font) width)
      text
      (do
        (var shown text)
        (while (and (> (length shown) 1) (> (engine.text-width (.. "…" shown) size font) width))
          (set shown (shown:sub 2))
          ;; Nicht mitten in einem UTF-8-Zeichen beginnen.
          (while (and (> (length shown) 0) (let [byte (shown:byte 1)] (and (>= byte 128) (< byte 192))))
            (set shown (shown:sub 2))))
        (.. "…" shown))))

(fn remove-rows [rows]
  (each [_ entry (ipairs (or rows []))]
    (when (and entry.button (engine.element? entry.button.root)) (engine.remove-element entry.button.root))
    (each [_ part (ipairs [entry.icon entry.name entry.path entry.date])]
      (when (and part (engine.element? part.root)) (engine.remove-element part.root)))))

(fn remove-recent-rows [record]
  (remove-rows record.rows)
  (set record.rows []))

(fn place-row [record entry y visible]
  "Eine Zeile der Startseite: Symbol, Name, darunter gedämpft Pfad oder Beschreibung, rechts Datum oder Art."
  (let [g record.geometry
        inset (metrics.get :padding)
        icon (metrics.get :icon-size)
        date-w (math.min (* 8 record.size) (math.floor (/ g.column 3)))
        text-x (+ g.left inset icon inset)
        text-w (math.max 1 (- (+ g.left g.column) inset date-w inset text-x))]
    (basic.set-rect entry.button g.left y g.column g.entry-h)
    (engine.set-element-rect entry.icon.root (+ g.left inset) (+ y (math.floor (/ (- g.row icon) 2)) (/ g.gap 2))
                             icon icon)
    (basic.set-rect entry.name text-x (+ y (/ g.gap 2)) text-w g.row)
    (basic.set-rect entry.path text-x (+ y (/ g.gap 2) g.row) text-w g.row)
    (basic.set-text entry.path (if entry.front
                                   (elide-front entry.shown text-w record.size (or record.font 0))
                                   entry.shown))
    (basic.set-rect entry.date (- (+ g.left g.column) inset date-w) (+ y (/ g.gap 2)) date-w g.row)
    (each [_ part (ipairs [entry.button entry.icon entry.name entry.path entry.date])]
      (engine.set-element-hidden part.root (not visible)))))

(fn place-recent-rows [record]
  "Legt die zuletzt geöffneten Projekte und darunter die Beispiele untereinander. Was nicht mehr in die
  Fläche passt, liegt unterhalb im Rollbereich der Seite (fit-content gibt ihm die Höhe)."
  (let [g record.geometry]
    (var y g.list-y)
    (each [_ entry (ipairs record.rows)]
      (place-row record entry y true)
      (set y (+ y g.entry-h)))
    (when record.examples-label
      (let [shown (> (length (or record.example-rows [])) 0)
            ;; Ohne zuletzt geöffnete steht die Zeile „Beispiele“ an der Stelle von „Zuletzt geöffnet“.
            label-y (if (> (length record.rows) 0) (+ y (* 3 g.gap)) g.count-y)
            first-y (if (> (length record.rows) 0) (+ label-y g.row g.gap) g.list-y)]
        (basic.set-rect record.examples-label g.left label-y g.column g.row)
        (engine.set-element-hidden record.examples-label.root (not shown))
        (var ey first-y)
        (each [_ entry (ipairs (or record.example-rows []))]
          (place-row record entry ey true)
          (set ey (+ ey g.entry-h)))
        (set y (if shown ey y))))
    (set record.content-bottom y)))

(fn fit-content [record]
  "Gibt der Inhaltsfläche der Startseite ihre Höhe: die Fläche, oder weiter, wenn die Zeilen darüber hinausreichen. Der
  Rollbereich darunter rollt dann (Rad, Leiste) und zeigt eine Leiste; passt alles, rollt nichts."
  (let [(x y w h) (table.unpack record.area)
        pad (metrics.get :padding)
        wanted (+ (- (or record.content-bottom y) y) pad)
        total (math.max h wanted)]
    (engine.set-element-size record.content w total)
    (engine.ui-layout)
    (scroll.place record.scroll))
  record)

(fn row-parts [record callback info]
  "Baut eine Zeile der Startseite als flachen Knopf; Texte und Symbol lassen den Zeiger durch."
  (let [button (basic.button {:parent record.content :rect [0 0 1 1] :text "" :on-click callback})
        icon (basic.icon {:parent record.content :symbol (or info.symbol "folder") :rect [0 0 1 1]})
        name (basic.label {:parent record.content :text info.name :role (if info.missing :dim :body) :elide true
                           :font record.font :size record.size})
        shown (basic.label {:parent record.content :text info.path :role :dim :elide (not info.front)
                            :font record.font :size record.size})
        date (basic.label {:parent record.content :text info.date :role :dim :align :right
                           :font record.font :size record.size})]
    (set-role button.root :button-flat)
    (each [_ part (ipairs [icon name shown date])]
      (engine.set-element-pointer part.root {:ignore true}))
    {:button button :icon icon :name name :path shown :date date :shown info.path :front info.front}))

(fn show-recent [record]
  (remove-recent-rows record)
  ;; Beispiele stehen nur unter „Beispiele“; ein gemerkter Eintrag für eines erscheint hier nicht doppelt.
  (each [index path (ipairs record.recent)]
    (when (not (project.example-path? path record.examples))
      (let [info (recent-info path)
            entry (row-parts record START-ROW-CALLBACK {:name info.name :path info.path :date info.date
                                                         :missing info.missing :front true})]
        (basic.hint entry.button path)
        (set entry.target path)
        (set entry.index index)
        (table.insert record.rows entry))))
  ;; „Noch kein Projekt geöffnet.“ nur, wenn es auch keine Beispiele gibt (sonst führen die Beispiele weiter).
  (engine.set-element-hidden record.empty.root
                             (or (not= (length record.rows) 0) (> (length (or record.example-rows [])) 0)))
  (engine.set-element-hidden record.count.root (= (length record.rows) 0))
  (place-recent-rows record)
  (fit-content record))

;; Beispiele aus dem Bestand der Engine, wie die Vorlagen im Projektmanager von
;; Godot und im Unity Hub: Ein Klick öffnet das Beispielprojekt. Gezeigt wird nur, was es gibt (im Paket fehlen sie).
(fn example-info [path]
  "Name (title der project.game) und Beschreibung (erste Kommentarzeile ohne „Name:“) eines Beispielprojekts, oder nil."
  (let [text (read-text (.. path "/" (project.project-file-name)))]
    (when text
      (let [settings (project.settings-of text)
            name (or settings.title (project.project-name path))
            first-line (or (text:match "^#%s*([^\n]*)") "")
            plain (or (first-line:match "^[^:]+:%s*(.*)$") first-line)
            plain (string.gsub plain "^%l" string.upper)]
        {:name name :path plain :date (t :ed.project_ui.example_kind) :target path :symbol "play"}))))

(fn show-examples [record]
  (remove-rows record.example-rows)
  (set record.example-rows [])
  (each [_ path (ipairs (or record.examples []))]
    (let [info (example-info path)]
      (when info
        (let [entry (row-parts record START-EXAMPLE-CALLBACK info)]
          (basic.hint entry.button path)
          (set entry.target path)
          (table.insert record.example-rows entry)))))
  record)

(fn set-recent [record recent]
  (set record.recent (or recent []))
  (show-recent record)
  record)

(fn start-path-text [record]
  (or (engine.element-text record.field.field) ""))

(fn show-start-problem [record text]
  "Meldungszeile der Startseite: warum sich das Projekt nicht öffnen ließ."
  (when record (basic.set-text record.message text)))

(fn start-open [record callbacks]
  (let [path (start-path-text record)
        problem (project.workspace-problem path)]
    (if problem
        (do (basic.set-text record.message problem) false)
        (do (basic.set-text record.message "")
            (emit callbacks START-REQUEST-CALLBACK path)
            true))))

(fn place-start [record]
  (let [g record.geometry
        right (+ g.left g.column)]
    (basic.set-rect record.heading (+ g.left 0) g.top (- g.column g.new-w g.gap) g.title-h)
    ;; Die Hauptaktion trägt die Höhe der Dialogknöpfe (Rolle :button-primary, Messgruppe editor_ui_lint).
    (let [primary-h (metrics.get :dialog-button-height)]
      (basic.set-rect record.create (- right g.new-w) (+ g.top (math.floor (/ (- g.title-h primary-h) 2))) g.new-w
                      primary-h))
    (basic.set-rect record.hint g.left g.hint-y g.column g.row)
    (form.set-rect record.field g.left g.field-y (- g.column g.open-w g.gap) g.field-h)
    (basic.set-rect record.open (- right g.open-w) g.field-y g.open-w g.field-h)
    (basic.set-rect record.message g.left g.message-y g.column g.row)
    (basic.set-rect record.count g.left g.count-y g.column g.row)
    (basic.set-rect record.empty g.left g.list-y g.column g.row)
    (place-recent-rows record)
    (fit-content record)))

(fn create-start [options]
  "Startseite ohne Projekt: Titel mit „Neues Projekt …“, Pfadfeld mit „Öffnen“ und die zuletzt geöffneten Projekte.
  options: :root-name :root :routes :parent :rect :recent :font :size :fonts :callbacks."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 600 400]))
        measures (sizes opts)
        prefix (next-prefix)
        record {:prefix prefix :recent (or opts.recent []) :font opts.font :size measures.size
                :row-height measures.row-height :gap measures.gap :callbacks opts.callbacks
                :root nil :rows []}]
    (set record.geometry (start-geometry record x y w h))
    (data.add-root (. opts :root-name) opts.root opts.routes)
    (form.add-root (. opts :root-name) opts.root opts.routes)
    (widgets.ensure-root (. opts :root-name) opts.root opts.routes {:watches [:editor-project]})
    (set record.root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}]
                                      {:parent opts.parent}))
    (engine.set-element-clip record.root true)
    ;; Rollbereich der Seite: Ist das Fenster zu niedrig für Titel, Pfadfeld und Zeilen, rollt die Seite (Rad, Leiste)
    ;; statt Zeilen zu verbergen. Alle Elemente hängen an der freien Inhaltsfläche darin; fit-content gibt ihr die Höhe.
    (set record.area [x y w h])
    (set record.scroll (scroll.create {:parent record.root :rect [x y w h]}))
    ;; Ohne Rahmen: Die Seite liegt auf dem Grund des Bereichs (Eigenschaft 2: Randstärke der Rolle).
    (engine.set-element-style-property record.scroll.viewport 2 0 0 0 0)
    (set record.content (ui.build-under [:free {:id (.. prefix ".content")}]
                                         {:parent record.scroll.content}))
    (set record.heading (basic.label {:parent record.content :text (t :ed.project_ui.open_heading) :role :heading
                                      :font (. opts :fonts :heading)}))
    ;; Ein neues Spiel anlegen, wie „Neu“ in der Projektverwaltung von Godot;
    ;; die Hauptaktion der Seite trägt den Akzent (einer je Ansicht).
    (set record.create (basic.button {:parent record.content :rect [0 0 1 1]
                                      :text (t :ed.project_ui.new_button)
                                      :font opts.font :size measures.size :on-click NEW-PROJECT-CALLBACK}))
    (set-role record.create.root :button-primary)
    (when record.create.label (set-role record.create.label :button-primary))
    (set record.hint (basic.label {:parent record.content :text (t :ed.project_ui.start_hint) :role :dim :elide true
                                   :font opts.font :size measures.size}))
    (set record.field (form.text-field {:parent record.content :rect [0 0 1 1]
                                        :text "" :placeholder (t :ed.project_ui.path_placeholder)
                                        :font opts.font :size measures.size
                                        :on-submit START-CALLBACK}))
    (set record.open (basic.button {:parent record.content :rect [0 0 1 1]
                                    :text (t :ed.project_ui.open_button) :symbol "folder" :symbol-size measures.size
                                    :font opts.font :size measures.size :on-click START-CALLBACK}))
    (set record.message (basic.label {:parent record.content :text "" :role :dim :elide true
                                      :font opts.font :size measures.size}))
    (set record.count (basic.label {:parent record.content :text (t :ed.project_ui.recent_count) :role :dim
                                    :font opts.font :size measures.size}))
    (set record.empty (basic.label {:parent record.content :text (t :ed.project_ui.none_open) :role :dim
                                    :align :center :font opts.font :size measures.size}))
    (set record.examples (or opts.examples []))
    (set record.examples-label (basic.label {:parent record.content :text (t :ed.project_ui.examples) :role :dim
                                             :font opts.font :size measures.size}))
    (show-examples record)
    (place-start record)
    (show-recent record)
    (table.insert (. (store) :starts) record)
    record))

(fn set-start-rect [record rect]
  (let [(x y w h) (table.unpack rect)]
    (engine.set-element-rect record.root x y w h)
    (set record.area [x y w h])
    (engine.set-element-rect record.scroll.root x y w h)
    (set record.geometry (start-geometry record x y w h))
    (place-start record)
    (engine.ui-layout))
  record)

(fn remove-start [record]
  (remove-recent-rows record)
  (remove-rows record.example-rows)
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (scroll.remove record.scroll)
  (let [starts (. (store) :starts)]
    (for [index (length starts) 1 -1]
      (when (= (. starts index) record) (table.remove starts index))))
  record)

;;; --- Rückrufe (F5 legt sie beim Laden neu an) ---

(fn install-callbacks [callbacks]
  (tset callbacks CONTEXT-CALLBACK
        (fn [id _entry]
          (let [record (first-tree)]
            (when (and record id) (run-context record id callbacks)))))
  (tset callbacks FILTER-CALLBACK
        (fn [_entry text]
          (let [record (first-tree)]
            (when record (tree-filter record nil text)))))
  (tset callbacks KIND-CALLBACK
        (fn [_picker kind]
          (let [record (first-tree)]
            (when record (set-kind record kind)))))
  (tset callbacks CRUMB-CALLBACK
        (fn [link]
          (let [record (first-tree)]
            (when (and record link link.path) (select-folder record link.path true)))))
  (tset callbacks SPLIT-CALLBACK
        (fn [entry action]
          (let [record (first-tree)]
            (when record
              (set record.split-width entry.position)
              (relayout record)
              (when (or (= action :release) (= action :key))
                (emit callbacks SPLIT-SAVE-CALLBACK entry.position))))))
  (tset callbacks VIEW-CALLBACK
        (fn [button _action]
          (let [record (first-tree)]
            (when (and record record.view-buttons)
              (let [view (if (= button record.view-buttons.list) :list :tiles)]
                ;; Ein Klick auf die schon gewählte Ansicht lässt sie gewählt (der Umschaltknopf wechselte sonst).
                (apply-view record view)
                (emit callbacks VIEW-SAVE-CALLBACK view))))))
  (tset callbacks SEARCH-CLEAR-CALLBACK
        (fn [_button _action]
          (let [record (first-tree)]
            (when record
              (engine.set-element-text record.search.field "")
              (tree-filter record nil "")))))
  (tset callbacks START-CALLBACK
        (fn [...]
          (let [record (first-start)]
            (when record (start-open record callbacks)))))
  (tset callbacks START-ROW-CALLBACK
        (fn [button _action]
          (let [record (first-start)]
            (var target nil)
            (each [_ entry (ipairs (or (and record record.rows) [])) &until target]
              (when (= entry.button button) (set target entry.target)))
            (when target ((. callbacks START-CHOOSE-CALLBACK) target)))))
  (tset callbacks START-EXAMPLE-CALLBACK
        (fn [button _action]
          (let [record (first-start)]
            (var target nil)
            (each [_ entry (ipairs (or (and record record.example-rows) [])) &until target]
              (when (= entry.button button) (set target entry.target)))
            ;; Ein Beispiel öffnet an Ort und Stelle und kommt nicht in „Zuletzt geöffnet“ (es steht schon unter „Beispiele“).
            (when target (emit callbacks START-REQUEST-CALLBACK target)))))
  (tset callbacks START-CHOOSE-CALLBACK
        (fn [path]
          (let [record (first-start)]
            (when record (set record.recent (project.recent-add record.recent path)))
            (emit callbacks START-REQUEST-CALLBACK path))))
  callbacks)

;;; --- Listendatei ---

(fn recent-path [settings-name create]
  (let [directory (engine.save-directory (or settings-name "editor") create)]
    (and directory (.. directory "recent.projects"))))

(fn read-recent [settings-name]
  (project.recent-parse (read-text (recent-path settings-name false))))

(fn write-recent [settings-name paths]
  "Schreibt die Listendatei (nur bei geändertem Text); liefert den Pfad oder nil (auch wenn das Schreiben scheitert)."
  (let [path (recent-path settings-name true)
        text (project.recent-format paths)]
    ;; Über eine eigene Nebendatei (atomic_write): Ein Abbruch oder eine volle Platte lässt die alte Liste ganz
    ;; stehen (sonst bliebe sie halb geschrieben, und Schreibfehler gingen unter).
    (if (and path (not= text (read-text path)))
        (and (atomic.write-file path text) path)
        path)))

(fn remember [settings-name paths path]
  "Trägt ein Projekt in die Liste ein und schreibt sie; liefert die neue Liste."
  (let [list (project.recent-add paths path)]
    (write-recent settings-name list)
    list))

(widgets.set-watch :editor-project step)

{:OPEN-CALLBACK OPEN-CALLBACK :MODEL-CALLBACK MODEL-CALLBACK :SELECT-CALLBACK SELECT-CALLBACK :MESSAGE-CALLBACK MESSAGE-CALLBACK
 :START-CALLBACK START-CALLBACK :START-CHOOSE-CALLBACK START-CHOOSE-CALLBACK
 :START-REQUEST-CALLBACK START-REQUEST-CALLBACK
 :RENAME-REQUEST-CALLBACK RENAME-REQUEST-CALLBACK :DELETE-REQUEST-CALLBACK DELETE-REQUEST-CALLBACK
 :NEW-REQUEST-CALLBACK NEW-REQUEST-CALLBACK :NEW-PROJECT-CALLBACK NEW-PROJECT-CALLBACK
 :begin-rename begin-rename :context-menu context-menu :run-context run-context
 :project-directory? project-directory? :project-directories project-directories
 :create-tree create-tree :set-tree-project set-tree-project :tree-refresh tree-refresh
 :set-tree-rect set-tree-rect :mark-tree-laid mark-tree-laid :remove-tree remove-tree :set-kind set-kind
 :CONTEXT-CALLBACK CONTEXT-CALLBACK :context-items context-items :context-action context-action
 :set-all-expanded set-all-expanded :select-folder select-folder :refresh-entries refresh-entries
 :show-entry show-entry
 :DUPLICATE-REQUEST-CALLBACK DUPLICATE-REQUEST-CALLBACK :SHOW-REQUEST-CALLBACK SHOW-REQUEST-CALLBACK
 ;; „Materialinstanz anlegen“ an einer .material (Unreal „Create Material Instance“);
 ;; ohne eigenen lokalen Namen (Grenze der Datei).
 :INSTANCE-REQUEST-CALLBACK "project-material-instance"
 :copy-path copy-path :part-of part-of :rename-selected rename-selected
 :CRUMB-CALLBACK CRUMB-CALLBACK :SEARCH-CLEAR-CALLBACK SEARCH-CLEAR-CALLBACK :VIEW-CALLBACK VIEW-CALLBACK
 :VIEW-SAVE-CALLBACK VIEW-SAVE-CALLBACK :SORT-SAVE-CALLBACK SORT-SAVE-CALLBACK :apply-view apply-view :SPLIT-CALLBACK SPLIT-CALLBACK :SPLIT-SAVE-CALLBACK SPLIT-SAVE-CALLBACK
 :create-start create-start :set-recent set-recent :set-start-rect set-start-rect :remove-start remove-start
 :start-path-text start-path-text
 :show-start-problem show-start-problem
 :install-callbacks install-callbacks
 :recent-path recent-path :read-recent read-recent :write-recent write-recent :remember remember
 :store store}
