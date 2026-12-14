;; Komponenten der Szenenansicht: „+ Komponente“ (Suchmenü mit „Neues Skript …“, Verhalten des Projekts, Komponenten
;; der Engine), „Komponente entfernen“, die Skripte und Komponenten des Projekts (zwischengespeichert), die Dateiwahl
;; eines Pfadfelds, die Tags des Projekts als Vorschläge und die Wahl des Symbols einer Entity. Aus editor_scene.fnl
;; ausgegliedert (Grenze von 200 lokalen Namen je Lua-Datei). editor_scene ruft install (beim Laden) und die Funktionen der Tabelle am
;; Ende; seine Helfer kommen über install (deps).
;;
;;   (components-ui.install callbacks {: state : message : noted : scene-entry : update-inspector})
;;   (components-ui.open-add-component f anchor)   (components-ui.open-file-pick f spec)
(local engine (require :engine))
(local {: t} (require :lang))
(local menus (require :ui_widgets_menus))
(local session-lib (require :editor_session))
(local editor-widgets (require :ui_widgets_editor))
(local tags-ui (require :ui_widgets_editor_tags))
(local scene-edit (require :scene_edit))
(local metrics (require :ui_metrics))
(local search-menu (require :ui_widgets_search_menu))
(local choices (require :component_choices))
(local cv (require :component_values))
(local pick (require :component_pick))
(local model (require :ui_widgets_editor_model))
(local tag-choices (require :editor_tag_choices))
(local pointer-units (require :ui_pointer_units))

;; Von install gesetzt (editor_scene): Rückrufe der Anwendung und die Helfer der Szenenansicht. F5 lädt beide Module
;; neu und ruft install wieder.
(var callbacks {})
(local deps {})
(fn state [f] (deps.state f))
(fn message [text] (deps.message text))
(fn noted [s entry] (deps.noted s entry))
(fn scene-entry [f] (deps.scene-entry f))
(fn update-inspector [f key] (deps.update-inspector f key))

;; Vorwärtsverweise wie in editor_scene: add-component-by-id ruft open-file-pick, das weiter unten steht.
(var open-add-component nil)
(var open-file-pick nil)

(fn open-component-menu [f items action]
  (let [(mx my) (pointer-units.pointer-in-units)]
    (menus.context {:point [mx my] :area [f.width f.height] :items items
                    :font (. f.fonts :body) :size (metrics.get :font-body) :on-action action
                    :band-under true})))

(fn add-component-items []
  (icollect [_ name (ipairs (scene-edit.addable-components))]
    {:id name :label name}))

(fn remove-component-items [record]
  "Menü „Komponente entfernen“: Pflichtkomponenten stehen gesperrt (nur Zurücksetzen), ebenso Komponenten, die
  eine andere voraussetzt („model (body braucht sie)“); Komponenten nur für den Editor fehlen. Jedes Vorkommen
  einer mehrfachen Art ist ein eigener Eintrag („Dreher 2“, Kennung Dreher#2)."
  (let [key (scene-edit.selected record)
        names (icollect [_ name (ipairs (or (and key (scene-edit.components-of record key)) []))] (tostring name))
        ;; Wie oft jede Art steht (Spielkomponenten dürfen mehrfach stehen), aus dem Plan des Inspektors.
        rows (or (and record record.doc record.doc.data key
                      (model.component-rows record.doc.data key nil (scene-edit.template-block record key))) [])
        counts {}
        items []]
    (each [_ row (ipairs rows)]
      (let [name (tostring row.component)]
        (tset counts name (+ (or (. counts name) 0) 1))))
    (each [_ name (ipairs names)]
      (when (not (cv.hidden? name))
        (let [users (pick.dependents name names)
              ;; Anzeigename einer Komponente der Engine in der Sprache der Oberfläche wie im Inspektor
              ;; (schema.<name>.label); Spielkomponenten behalten ihren Namen.
              label (let [label (if (cv.component name) (. (model.component-info name) :label) (cv.label name))]
                      (if (= label name) name (.. label " (" name ")")))
              count (or (. counts name) 1)]
          (if (cv.required? name)
              (table.insert items {:id "_required" :label (t :app.scene.item_required {:name name}) :enabled false})
              (> (length users) 0)
              (table.insert items {:id "_needed" :label (t :app.scene.item_needed {:name name :users (table.concat users ", ")})
                                   :enabled false})
              (for [occurrence 1 count]
                (table.insert items {:id (if (> count 1) (.. name "#" (tostring occurrence)) name)
                                     :label (if (> count 1) (.. label " " (tostring occurrence)) label)}))))))
    (when (= (length items) 0)
      (table.insert items {:id "_none" :label (t :app.scene.item_none) :enabled false}))
    items))

(fn project-scripts [f]
  "Quellen der Skripte des Projekts ({:path :text}, Dateifolge): offene Dokumente vor der Platte. Nur Skripte, die im
  Projekt liegen (nicht die der Anwendung oder der Engine). Der Stand wird nach Änderungszeit und Größe der Dateien
  und dem Text offener Dokumente zwischengespeichert: Gelesen und zerlegt wird nur, wenn sich
  etwas geändert hat, sonst kommt dieselbe Liste zurück."
  (let [s (state f)
        ;; asset-canonical liefert den physischen, absoluten Pfad auch bei relativ geöffnetem Arbeitsbereich;
        ;; file-info-absolute braucht einen absoluten Pfad.
        canonical (engine.asset-canonical "project.game")
        directory (or (and canonical (: canonical :match "^(.*)/[^/]+$"))
                      (engine.workspace-file "."))
        info (and directory (if (= (directory:sub 1 1) "/") (engine.file-info-absolute directory)
                                 (engine.file-info directory)))]
    (if (not (and info (= info.kind :directory)))
        (do (set s.scripts-cache nil) (set s.scripts-stamp nil) [])
        (let [paths ((. (require :behavior_files) :project-files))
              stamp (table.concat
                     (icollect [_ path (ipairs paths)]
                       (let [(file _) (engine.file-info path)
                             open (and f.session (session-lib.find-entry f.session path))]
                         (.. path ":" (or (and file file.modified) -1) ":"
                             (or (and file file.size) -1) ":"
                             (if open (tostring (session-lib.text open)) "-"))))
                     "\n")]
          (if (and s.scripts-cache (= stamp s.scripts-stamp))
              s.scripts-cache
              (let [result []]
                (each [_ path (ipairs paths)]
                  (let [open (and f.session (session-lib.find-entry f.session path))
                        text (if open
                                 (session-lib.text open)
                                 (let [(file _) (engine.workspace-file path)
                                       handle (and file (io.open file "rb"))]
                                   (when handle
                                     (let [content (handle:read "*a")] (handle:close) content))))]
                    (when text (table.insert result {:path path :text text}))))
                (set s.scripts-stamp stamp)
                (set s.scripts-cache result)
                result))))))


(fn project-entries-of [f]
  "Komponenten des Projekts aus den Skripten, zwischengespeichert nach demselben Stand wie project-scripts (Ursache 6):
  Zerlegt wird nur bei geänderten Dateien oder offenen Dokumenten."
  (let [s (state f)
        scripts (project-scripts f)
        stamp s.scripts-stamp]
    (if (and stamp s.entries-cache (= stamp s.entries-stamp))
        s.entries-cache
        (let [entries (choices.project-entries scripts)]
          (set s.entries-stamp stamp)
          (set s.entries-cache entries)
          entries))))

(fn component-items [f]
  "Einträge von „+ Komponente“: „Neues Skript …“ oben, dann die Verhalten des Projekts als eigene Gruppe (wie Unity
  Skripte führt), darunter die Komponenten der Engine. Gesperrt ist, was schon da ist oder etwas voraussetzt, das
  fehlt."
  (let [record (scene-edit.current)
        present (if (and record record.selected)
                    (icollect [_ name (ipairs (or (scene-edit.components-of record record.selected) []))] (tostring name))
                    [])
        ;; Ein Verhalten des Projekts (die Datei gibt Haken zurück) darf mehrfach an einer Entity stehen;
        ;; Datenarten — der Engine wie des Projekts — bleiben einmalig, dort bleibt „hat sie schon“.
        project (pick.add-items (project-entries-of f) present)
        ;; Die mitgelieferten Spielkomponenten (Mover) stehen bei den Komponenten der Engine; ihr Kopf kommt aus
        ;; der Quelle der Engine (gelesen, nicht ausgeführt).
        engine (pick.add-items
                (let [say (fn [key fallback]
                            (let [lang (require :lang)]
                              (if (lang.has? key) (t key) fallback)))
                      entries (choices.engine-entries say)]
                  (each [_ item (ipairs (choices.shipped-entries
                                         (fn [path]
                                           (let [resolved (engine.asset-file path)
                                                 handle (and (= (type resolved) :string) (io.open resolved "rb"))]
                                             (when handle
                                               (let [text (handle:read "*a")] (handle:close) text))))
                                         say))]
                    (table.insert entries item))
                  entries)
                present)
        items [{:id "new-script" :label (t :app.scene.script_new_item) :symbol "plus"}]]
    (when (> (length project) 0)
      (table.insert items {:header true :label (t :app.scene.group_behaviors)})
      (each [_ item (ipairs project)] (table.insert items item)))
    (table.insert items {:header true :label (t :app.scene.group_engine)})
    (each [_ item (ipairs engine)] (table.insert items item))
    (each [_ item (ipairs items)]
      (when (and item.symbol item.id (not item.header))
        (let [id (tostring item.id)
              engine? (= (string.sub id 1 7) "engine:")
              name (if engine? (string.sub id 8) (= id "new-script") nil (string.sub id 9))]
          ;; Komponenten der Engine beschreibt das Schema (übersetzt wie der Hinweis am Kopf
          ;; im Inspektor); Komponenten des Projekts bringen ihre Beschreibung aus der Form component mit.
          (when (and engine? name (not item.description))
            (set item.description (. (model.component-info name nil) :description))))))
    items))

(set open-add-component
     (fn [f anchor]
       "Öffnet die durchsuchbare Liste von „+ Komponente“ (Suchmenü) am Knopf anchor, sonst am Zeiger;
       so hoch wie der Platz und mit Bildlaufleiste."
       (let [(mx my) (pointer-units.pointer-in-units)]
         (tset (state f) :add-menu
              (search-menu.open {:anchor anchor :rect (when (not anchor) [mx my 0 0])
                                 :area [f.width f.height] :items (component-items f) :symbols true :band-under true
                                 :placeholder (t :w.search_menu.placeholder) :describe true
                                 ;; So hoch wie der Platz bis zum Fensterrand, mit
                                 ;; Rollbalken (Godot „Node erstellen“, Unity „Add Component“, Unreal „Add“).
                                 :fill-height true :scrollbar true
                                 :font (. f.fonts :body) :size (metrics.get :font-body)
                                 :on-action "scene-component-choice"})))))

(fn add-component-by-id [f id]
  "Fügt der Auswahl die gewählte Komponente hinzu (ein Befehl, Vorgaben aus dem Schema bleiben ungeschrieben)."
  (let [record (scene-edit.current) entry (scene-entry f)]
    (when (and record record.selected entry id)
      (if (= id "new-script")
          ((. callbacks "scene-script-new") nil record.selected)
          (let [engine? (= (string.sub id 1 7) "engine:")
                name (if engine? (string.sub id 8) (string.sub id 9))
                field (and engine? (choices.required-asset name))
                missing (pick.missing-requirements (icollect [_ other (ipairs (or (scene-edit.components-of record record.selected) []))]
                                                     (tostring other)) name)]
            (if (> (length missing) 0)
                (message (t :app.scene.not_created_needs {:name name :missing (table.concat missing ", ")}))
                ;; Eine Komponente mit Pflichtpfad (Modell, Szene, Decal, Gelände, Bewuchs) fragt die Datei zuerst.
                (and field field.required (= field.default nil))
                (open-file-pick f {:kind (pick.asset-kind field) :field field.name :add name :unit record.selected})
                (let [fields (if (and engine? (= name "body")) {:kind :static} {})
                      (units reason) (session-lib.run f.session entry {:do :add-component :entity record.selected
                                                                       :component name :fields fields})]
                  (noted (state f) entry)
                  (if units
                      (do (update-inspector f record.selected) (message (t :app.scene.component_added {:name name})))
                      (message (t :app.scene.not_created {:reason (tostring reason)}))))))))))

(set open-file-pick
     (fn [f spec]
       "Öffnet die Wahl einer Datei (Suchmenü mit den Dateien der Art im Projekt) für ein Pfadfeld (spec mit :component
       :field :unit :anchor) oder für eine neue Komponente mit Pflichtpfad (spec mit :add und :unit); der Pfad kommt als
       „scene-file-chosen“ zurück."
       (let [s (state f)
             items (pick.asset-items spec.kind)
             (mx my) (pointer-units.pointer-in-units)]
         (set s.pending-file spec)
         (if (= (length items) 0)
             (message (t :app.scene.no_files {:kind (model.kind-label spec.kind)}))
             (set s.file-menu
                  (search-menu.open {:anchor spec.anchor :rect (when (not spec.anchor) [mx my 0 0])
                                     :area [f.width f.height] :items items :symbols true :band-under true
                                     :font (. f.fonts :body) :size (metrics.get :font-body)
                                     :on-action "scene-file-chosen"}))))))

(fn open-tag-suggestions [f row]
  "Öffnet die Tags des Projekts als Suchmenü am Knopf der Tag-Zeile; die Wahl kommt als „scene-tag-chosen“ zurück.
  Tags, die die Entity schon trägt, stehen nicht im Menü."
  (let [tags (tag-choices.project-tags f.session f.project-settings)
        own {}
        _ (each [_ tag (ipairs (or (and row (tags-ui.current-tags row)) []))] (tset own tag true))
        items (icollect [_ tag (ipairs tags)] (when (not (. own tag)) {:id tag :label tag :symbol "text"}))]
    (if (= (length items) 0)
        (message (if (> (length tags) 0) (t :app.scene.no_new_tags) (t :app.scene.no_tags)))
        (let [(mx my) (pointer-units.pointer-in-units)
              anchor (and row row.tag-suggest row.tag-suggest.root)]
          (tset (state f) :pending-tag row)
          (tset (state f) :tag-menu
               (search-menu.open {:anchor anchor :rect (when (not anchor) [mx my 0 0])
                                  :area [f.width f.height] :items items :symbols true :band-under true
                                  :font (. f.fonts :body) :size (metrics.get :font-body)
                                  :on-action "scene-tag-chosen"}))))))

(fn chosen-file [f id]
  "Die gewählte Datei: schreibt sie in das Pfadfeld (ein Schritt der Geschichte, wie getippt) oder legt die Komponente
  mit diesem Pfad an."
  (let [s (state f) spec s.pending-file record (scene-edit.current) entry (scene-entry f)]
    (set s.pending-file nil)
    (when (and spec record entry id)
      (if spec.add
          (let [(units reason) (session-lib.run f.session entry {:do :add-component :entity spec.unit
                                                                   :component spec.add :fields {(or spec.field :path) id}})]
            (noted s entry)
            (if units
                (do (update-inspector f record.selected) (message (t :app.scene.component_added_path {:name spec.add :path id})))
                (message (t :app.scene.not_created {:reason (tostring reason)}))))
          (let [insp (and s.ui s.ui.inspector)
                ;; Die Datei gehört in die Zeile des Abschnitts, an dem der Knopf saß (Vorkommen), nicht in die
                ;; erste Zeile dieser Art.
                row (and insp (editor-widgets.find-row insp spec.component spec.field spec.occurrence))]
            (if row
                (let [(units reason) (editor-widgets.set-row row id)]
                  (message (if units (.. spec.component "." spec.field ": " id) (t :app.scene.not_changed {:reason (tostring reason)}))))
                (message (t :app.scene.field_gone))))))))

(fn open-symbol-pick [f record unit]
  "Öffnet die Wahl des Symbols, das die Entity im Szenenbaum trägt: „automatisch“ und die Symbole des Sets."
  (let [s (state f)
        items (pick.symbol-items)]
    (table.insert items 1 {:id "_auto" :label (t :app.scene.symbol_auto_item) :symbol "cube"})
    (set s.pending-symbol unit)
    (set s.symbol-menu (search-menu.open {:anchor (and record record.symbol-button record.symbol-button.root)
                                          :area [f.width f.height] :items items :symbols true :band-under true
                                          :font (. f.fonts :body) :size (metrics.get :font-body)
                                          :on-action "scene-symbol-chosen"}))))

(fn chosen-symbol [f id]
  "Schreibt die Wahl als Komponente editor (Feld icon): reine Angabe für den Editor, ohne Wirkung im Spiel; „automatisch“
  nimmt sie heraus. Ein Schritt der Geschichte."
  (let [s (state f) unit s.pending-symbol record (scene-edit.current) entry (scene-entry f)]
    (set s.pending-symbol nil)
    (when (and unit record entry id)
      (let [(block inner) (model.block-of record.doc.data unit)
            has (and block (. block.by-component :editor))]
        (if inner
            (message (t :app.scene.symbol_needs_id))
            (let [command (if (= id "_auto")
                              (and has {:do :remove-component :entity unit :component "editor"})
                              has {:do :set-field :entity unit :component "editor" :field "icon" :value id}
                              {:do :add-component :entity unit :component "editor" :fields {:icon id}})]
              (if command
                  (let [(units reason) (session-lib.run f.session entry command)]
                    (noted s entry)
                    (message (if units (if (= id "_auto") (t :app.scene.symbol_auto) (t :app.scene.symbol_set {:id id}))
                                 (t :app.scene.not_changed {:reason (tostring reason)}))))
                  (message (t :app.scene.symbol_already_auto)))))))))

(fn install [callback-table given]
  (set callbacks callback-table)
  (each [key value (pairs given)] (tset deps key value)))

{: install : open-component-menu : remove-component-items : project-scripts : component-items : open-add-component
 : add-component-by-id : open-file-pick : open-tag-suggestions : chosen-file : open-symbol-pick : chosen-symbol}
