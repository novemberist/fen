;; Teil von editor.fnl: Projekt (Baum, Startseite, Öffnen), der Bau des Rahmens, Menüzustände,
;; Teiler- und Fensterlagen in der Einstellungsdatei, Neubau nach Schrift- oder Sprachwechsel. Geteilt
;; wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local metrics (require :ui_metrics))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local theme (require :ui_theme))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local menus (require :ui_widgets_menus))
(local console-log (require :ui_widgets_editor_console))
(local source (require :ui_source))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local code-ui (require :editor_code))
(local project (require :editor_project))
(local pui (require :editor_project_ui))
(local scene-ui (require :editor_scene))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local header-bar (require :editor_bar))
(local menu-layout (require :editor_menus))
(local side (require :editor_side))
(local empty (require :editor_empty))
(local settings (require :editor_settings))
(local settings-ui (require :editor_settings_ui))
(local {:frame-state frame-state :set-message set-message :log-key log-key :settings-name settings-name :shortcut-text shortcut-text :ui-size ui-size :theme-name theme-name :theme-options theme-options :callbacks callbacks :read-project-settings read-project-settings :apply-theme apply-theme} (require :editor_app_state))
(local {:view-hint view-hint :apply-layout apply-layout :adopt-splitter adopt-splitter :nest-splitters nest-splitters :shortcut-map shortcut-map :set-pane-ids set-pane-ids :build-menu build-menu :build-panes build-panes :build-status build-status :rebuild-console rebuild-console :update-status update-status :shortcut-name shortcut-name :pane-lines pane-lines :areas-context areas-context} (require :editor_app_shell))
(local {:document-message document-message :open-document open-document :build-documents build-documents :sync-documents sync-documents :text-field-owns-undo? text-field-owns-undo?} (require :editor_app_documents))
(local {:context context :register-commands register-commands :invoke invoke} (require :editor_app_commands))

;; Beispielprojekte der Engine auf der Startseite (nur die, die es gibt; im Paket
;; des Editors fehlen sie).
(local EXAMPLES ["examples/crystal_hunt" "examples/courier_city"])

(fn build-menu [f]
  (let [anchor (. f.ids "menu-bar")
        _ (engine.set-element-layout anchor :stack)
        items (menu-layout.decorate
               (commands.menu-items {:context (context f) :shortcut (shortcut-text f) :layout (menu-layout.layout)}))
        ;; Das Auswahlband lag über den Zeilen und tönte die Schrift orange
        ;; (helles Tan auf Orange). `:band-under` legt es deckend unter die Zeilen; die gewählte Zeile trägt dann
        ;; den SELECTED-Text ihrer Rolle und bleibt voll lesbar.
        bar (menus.bar {:root f.root :routes f.routes :root-name :frame :parent anchor
                        :rect [0 0 f.width frame.MENU-HEIGHT] :items items
                        :font (. f.fonts :body) :size (ui-size) :on-action "menu"
                        :shortcuts (shortcut-map f) :area [f.width f.height] :band-under true})]
    (set f.bar bar)
    ;; Die Menüleiste ist die ganze Kopfleiste (Menüs links, Spielgruppe mittig);
    ;; die Unterkante ihrer Rolle trennt sie vom Inhalt (bis dahin zog diese Linie die Werkzeugleiste darunter).
    (engine.set-element-clip (. bar :box) true)))

;;; Projekt

(fn dirty-count [f]
  (var count 0)
  (when f.session
    (each [_ entry (ipairs (session-lib.entries f.session))]
      (when (session-lib.dirty? entry) (set count (+ count 1)))))
  count)

(fn build-project [f]
  "Projektbaum im unteren Bereich (Reiter Projekt), Startseite ohne Projekt; baut den Bereichsinhalt neu. Die
  Platzhaltertexte setzt update-pane-texts."
  (when f.tree (pui.remove-tree f.tree) (set f.tree nil))
  (when f.start (pui.remove-start f.start) (set f.start nil))
  (if (engine.workspace-directory)
      (let [(x y w h) (areas.pane-rect f :console)
            inset frame.PANE-INSET
            ;; Die Reiter stehen in derselben Kopfzeile wie Artfilter und Suchfeld; ihre Breite begrenzt den Platz
            ;; rechts von ihnen. Die Felder nehmen ihre Wunschbreite aus der ganzen Kopfzeile, damit ein
            ;; weiterer Reiter sie nicht verdrängt (scripts/editor_project_ui.fnl, place-header).
            widths (and f.bottom-tabs f.bottom-tabs.widths)
            tab-w (if widths
                      (+ (. widths :project) (metrics.get :gap)
                         (. widths :console) (metrics.get :gap)
                         ;; Der Reiter „Zeitleiste“ (steht zwischen Konsole und Suche).
                         (if (. widths :timeline) (+ (. widths :timeline) (metrics.get :gap)) 0)
                         ;; Der Reiter „Suche“, sobald es ihn gibt.
                         (if (. widths :search) (+ (. widths :search) (metrics.get :gap)) 0))
                      0)]
        (set f.tree (pui.create-tree {:root-name :frame :root f.root :routes f.routes
                                      :parent (. f.pane-ids :console)
                                      :rect [(+ x inset) (+ y frame.PANE-PADDING) (math.max 1 (- w (* 2 inset)))
                                             (math.max 40 (- h frame.PANE-PADDING inset))]
                                      :tabs-width tab-w
                                      :split (. f.settings.splits :project) :view f.settings.project-view
                                      ;; Kugeln der Materialien im Dock (Kacheln und Liste), Warnsymbol bei
                                      ;; abgelehnter Kette, Titel des Materials im Hinweis (editor_material_dock.fnl).
                                      :thumbnail (fn [path]
                                                   ((. (require :editor_material_thumbnails) :known-thumbnail) f path))
                                      :symbol (fn [path] ((. (require :editor_material_dock) :symbol-of) f path))
                                      :hint (fn [path] ((. (require :editor_material_dock) :hint-of) f path))
                                      :settings f.project-settings
                                      :name f.project :start-scene f.start-scene :area [f.width f.height]
                                      :font (. f.fonts :body) :size (ui-size) :callbacks callbacks})))
      (let [(x y w h) (areas.pane-rect f :view)
            inset frame.PANE-INSET]
        (set f.start (pui.create-start {:root-name :frame :root f.root :routes f.routes
                                        :parent (. f.pane-ids :view)
                                        :rect [(+ x inset) (+ y frame.PANE-HEAD) (math.max 1 (- w (* 2 inset)))
                                               (math.max 60 (- h frame.PANE-HEAD inset))]
                                        :recent f.recent :examples EXAMPLES
                                        :font (. f.fonts :body) :size (ui-size) :fonts f.fonts
                                        :callbacks callbacks}))))
  (apply-layout f)
  f)

(fn update-pane-texts [f]
  "Leertexte von Szenenbereich, Ansicht und Inspektor nach dem Öffnen des Projekts. Auch der Inspektor folgt: Nach
  „Öffnen“ über die Startseite bliebe dort sonst „Kein Projekt geöffnet.“ statt „Keine Auswahl.“ stehen);
  den linken Leerzustand führt editor_side."
  (let [lines (pane-lines f)]
    (empty.show f :scene-tree (. (. lines 1) 3))
    (empty.show f :view (. (. lines 2) 3))
    (empty.show f :inspector (. (. lines 3) 3))
    (empty.set-hint f :view (view-hint f)))
  f)

(fn open-project [f path]
  "Öffnet das eine Projekt dieses Prozesses (Startseite, „Neues Projekt …“): Wurzel prüfen und setzen, Welt leeren,
  Dokumente verwerfen (vorher gefragt), Projektbaum, Ressourcen und Startszene neu. Ist schon eines offen, lehnt es
  ab. Schreibzugriff nur auf die Listendatei unter build/saves."
  (let [(ok cause) (if (engine.workspace-directory) (values nil (t :app.frame.project_already_open))
                       (engine.open-workspace path))]
    (if (not ok)
        (do (document-message f (t :app.frame.project_not_opened {:cause (tostring cause)}))
            (pui.show-start-problem f.start (tostring cause))
            false)
        (let [directory (engine.workspace-directory)]
          ;; Kleinbilder (Einträge, Dateistände, Bühne) und Materialien je Teil stammen aus der Zeit ohne
          ;; Projekt; die Bühne der Kleinbilder baut ihr Modul vor clear-world selbst ab.
          (when (?. f :material :root) ((. (require :editor_material) :remove) f true))
          ((. (require :editor_material_thumbnails) :forget) f)
          ((. (require :editor_material_parts) :forget) f)
          (engine.clear-world)
          ;; Die Quellen des Erbes (Pfad → Modell) beginnen mit dem Projekt neu.
          (set f.material-bases nil)
          ;; Auch was die Konsole je Material schon gesagt hat.
          (set f.material-said nil)
          ;; Das Einstellungsfenster zeigt noch den Stand ohne Projekt (project.game); es schließt.
          (settings-ui.close (settings-ui.store))
          (when f.session
            ;; Ein Reiter kann seinen letzten verborgenen Begleiter an einem früheren Platz mitschließen.
            (let [entries (session-lib.entries f.session)]
              (while (> (length entries) 0)
                (session-lib.close f.session (. entries (length entries)) :discard))))
          (set f.project-settings (read-project-settings))
          (set f.project (project.project-name directory))
          ;; Anzeigenamen aus der Sprachdatei des Projekts (editor_app_start).
          ((. (require :lang) :set-overlay) (.. directory "/assets/lang") "schema.")
          (set f.start-scene (. f.project-settings :start-scene))
          (when f.session (session-lib.set-project f.session directory))
          ;; Beispiele öffnen an Ort und Stelle (kein Kopieren) und bleiben unter „Beispiele“; in „Zuletzt geöffnet“
          ;; stünden sie sonst ein zweites Mal.
          (when (not (project.example-path? directory EXAMPLES))
            (set f.recent (pui.remember settings-name f.recent directory)))
          (build-project f)
          (update-pane-texts f)
          (when (and f.session f.start-scene) (open-document f f.start-scene))
          (log-key f :app.frame.project_opened {:path (or directory path)})
          (set-message f (t :app.frame.project {:name (or f.project (or directory path))}))
          (update-status f)
          true))))

(fn request-open [f path]
  "Öffnet path; bei ungespeicherten Dokumenten (auch ohne Projekt lassen sich Dateien öffnen) fragt es erst. Getippte
  Pfade prüft die Startseite (start-open); einen Eintrag der Liste prüft nur die Engine."
  (let [dirty (dirty-count f)]
    (if (and (> dirty 0) (not (engine.workspace-directory)))
        (do ((. (require :editor_dialogs) :confirm)
             {:title (t :ed.project_ui.confirm_title) :message (t :ed.project_ui.discard_note {:n dirty})
              :ok (t :ed.project_ui.discard_open) :cancel (t :ed.project_ui.cancel) :done "project-start-discard"
              :data path :area [f.width f.height] :font (. f.fonts :body) :size (ui-size)})
            true)
        (open-project f path))))

(fn text-field-lock? [id f]
  "Rückgängig und Wiederholen bleiben über die Taste still, solange ein Textfeld des Hauptfensters Getipptes
  zurückzunehmen hat: Das Feld nimmt die Taste selbst an. Ein unverändertes Feld reicht
  sie an das Dokument weiter. Menü, Palette und Leiste melden die Sperre."
  (and (or (= id "edit.undo") (= id "edit.redo"))
       (text-field-owns-undo? f)))

(fn widget-key-lock? [id]
  "Entf gehört einem Widget mit Fokus, das die Taste selbst nimmt (Zeitleiste: Marke, Schlüssel); Löschen
  der Szene ruht dann über die Taste (Menü und Palette bleiben), sonst meldete die Statuszeile zusätzlich „gesperrt:
  Löschen“ oder löschte die gewählte Entity mit."
  (and (= id "scene.delete") ((. (require :ui_widgets_form) :focus-takes-delete?))))

(fn register-shortcut-callbacks []
  "Legt je gebundenem Befehl den Rückruf der Aktion an. Läuft beim Laden erneut, weil F5 ohne init neu lädt und die
  Belegungen in _G stehen; die Rückruftabelle gehört zum aktuellen Skript."
  (each [_ id (ipairs (keys.bound-commands))]
    (let [action (keys.action-of id)
          name (shortcut-name action)]
      (tset callbacks name (fn [_kind _target _related _button _x _y _dx _dy _wx _wy _key _mods]
                             (let [f (frame-state)]
                               ;; Während die Einstellungen eine Taste aufnehmen, löst kein Kürzel aus, auch
                               ;; wenn der Fokus inzwischen woanders steht.
                               (when (not (or (text-field-lock? id f) (widget-key-lock? id)
                                              ((. (require :editor_settings_shortcuts) :resting?))))
                                 ;; Zwei Befehle getrennter Dokumentarten dürfen dieselbe Taste tragen.
                                 (invoke f (keys.for-document id (. (context f) :document))))))))))

;; Nur diese Befehle wirken über die Taste in einem gelösten Materialfenster. Die ganze Liste ginge
;; nicht: Strg+Eingabe öffnet dort die Gruppe und startete zugleich das Projekt.
(local WINDOW-COMMANDS ["material.group-nodes" "edit.undo" "edit.redo"])

(fn install-shortcuts [f]
  "Trägt die Kürzel der Wurzel in routes ein (sortiert wie ui_focus es beim Bau tut) und legt die Rückrufe an.
  Eine schon vorhandene Liste wird an Ort und Stelle neu gefüllt; Fenster des Betriebssystems
  und die Kopfleiste teilen sie (editor_os_window.attach-root), so folgen sie einer neuen Belegung ohne Neubau."
  (let [old (and f.routes f.routes.shortcuts (. f.routes.shortcuts f.root))
        entries (or old [])]
    (for [index (length entries) 1 -1] (table.remove entries index))
    (register-shortcut-callbacks)
    (each [_ id (ipairs (keys.bound-commands))]
      (let [action (keys.action-of id)]
        (table.insert entries [action (shortcut-name action)])))
    (table.sort entries (fn [left right] (< (. left 1) (. right 1))))
    (tset f.routes.shortcuts f.root entries)
    ;; Ein Klick auf einen Knopf der Spielgruppe legt den Fokus in die eigene Wurzel der Kopfleiste;
    ;; ihre Kürzel sind dieselben, sonst wirkten Stoppen, Pause und Einzelschritt danach erst nach einem Klick
    ;; anderswohin (wie bei den Nebenfenstern, editor_os_window).
    (let [bar f.frame-bar]
      (when (and bar bar.routes bar.routes.shortcuts)
        (tset bar.routes.shortcuts bar.root entries)))
    (dock.set-window-shortcuts f (icollect [_ id (ipairs WINDOW-COMMANDS)]
                                   (let [action (keys.action-of id)]
                                     (when action [action (shortcut-name action)]))))))

(fn build [f]
  (let [(root ids routes document cause) (source.build-file "assets/editor/editor.ui")]
    (when (not root) (error (.. "Editor-Rahmen: " (tostring cause)) 0))
    (set f.root root)
    (set f.ids ids)
    (set f.routes routes)
    (set f.document document))
  (window.add-root :frame f.root f.routes)
  (console-log.add-root :frame f.root f.routes)
  (adopt-splitter f "splitter-main" :main :x)
  (adopt-splitter f "splitter-bottom" :bottom :y)
  (adopt-splitter f "splitter-right" :right :x)
  (adopt-splitter f "splitter-side" :side :y)
  (nest-splitters f)
  (set-pane-ids f)
  (build-menu f)
  (header-bar.build f {:size (ui-size) :light (= (theme-name f) :light)})
  (build-panes f)
  (side.build f (ui-size))
  (apply-layout f)
  (build-status f)
  (rebuild-console f)
  (install-shortcuts f)
  (engine.focus-element (. f.placeholders :scene-tree))
  (set f.revision (+ f.revision 1)))

(fn refresh-toolbar [f]
  "Zustände der Werkzeugknöpfe: gewählt (Umschalter, laufendes Spiel) und gesperrt (Rückgängig, Spielgruppe …)."
  (let [ctx (context f)]
    ;; Solange ein Spiel läuft, trägt die Spielgruppe Pause und Einzelschritt (Neubau nur beim Wechsel).
    (header-bar.set-playing f (= ctx.play-phase :running))
    (each [id record (pairs f.tool-buttons)]
      ;; Der Startknopf des laufenden Spiels (Projekt oder Szene, gleich an welchem Ort) trägt die Akzentfläche.
      (if (or (= id "scene.play") (= id "scene.play-scene"))
          (header-bar.mark-running record (and (= ctx.play-phase :running)
                                           (= (not ctx.play-scene) (= id "scene.play"))))
          (basic.set-selected record (commands.checked? id ctx)))
      ;; Der laufende Knopf bleibt in der Akzentfläche sichtbar (nicht ausgegraut); der Befehl selbst ist gesperrt,
      ;; solange das Spiel läuft.
      (basic.set-enabled record (or (and record.running (= ctx.play-phase :running))
                                    (commands.enabled? id ctx))))))

(fn refresh-menu [f]
  "Baut Menüfolge und Werkzeugzustände neu, wenn sich ein Zustand geändert hat (Bauarbeit, nicht je Schritt)."
  ;; Ein offenes Menü bleibt offen: Der Neubau wartet, bis es zu ist (bis zur Behebung schloss jede neue Revision,
  ;; etwa eine Meldung oder ein Spielschritt, das Menü unter dem Zeiger).
  (when (and f.bar (not= f.revision f.menu-revision) (not f.bar.open))
    ;; bar.items sind die Menüs aus editor_menus.fnl; menus.bar normalisiert sie beim Öffnen selbst.
    (set f.bar.items (menu-layout.decorate
                      (commands.menu-items {:context (context f) :shortcut (shortcut-text f) :layout (menu-layout.layout)})))
    (set f.menu-revision f.revision)
    (refresh-toolbar f)))

(fn refresh-shortcuts [f]
  "Nach einer neuen Belegung (Einstellungen → Kürzel) gelten Tasten, Menüs, Palette und
  Hinweise sofort, ohne die Oberfläche neu zu bauen: Kürzel der Wurzeln und der Menüleiste an Ort und Stelle, die
  Tasten, die der Editor bei Spielfokus behält, die Menüzustände und die Hinweise der Leisten. Die Palette baut ihre
  Einträge beim Öffnen, Kontextmenüs ebenso."
  (when f.root (install-shortcuts f))
  (let [bar f.bar
        mapping (and bar bar.shortcuts)]
    (when mapping
      (each [action _ (pairs (collect [k v (pairs mapping)] (values k v)))] (tset mapping action nil))
      (each [action name (pairs (shortcut-map f))] (tset mapping action name))))
  ((. (require :editor_play) :keep-keys))
  ;; Der Hinweis der leeren Ansicht nennt das Kürzel von „Öffnen“.
  (when f.root (empty.set-hint f :view (view-hint f)))
  (set f.revision (+ f.revision 1))
  (refresh-menu f)
  ((. (require :ui_widgets_window_bar) :retext-shortcuts)
   (. (require :editor_app_state) :display-shortcut))
  f)

;;; Teilerzug und Fensterlagen

(fn sync-split-settings [f]
  "Übernimmt die Lagen der Teiler in die Einstellungen (dieselbe Zahl wie Ziehen und Datei). split.bottom ist die
  Höhe des unteren Bereichs, also die zweite Fläche; die übrigen Teiler führen die erste. Bei geschlossenem Bereich
  bleibt die gemerkte Höhe stehen, damit das Öffnen sie wiederherstellt."
  (each [_ name (ipairs [:main :right :side])]
    (tset f.settings.splits name (. f.splitters name :position)))
  ;; Ist der Szenenbaum aus, reicht der rechte Teiler über die ganze Breite (apply-layout); gemerkt wird die Breite
  ;; der Mitte bei sichtbarem Baum, damit das Einblenden die Seitenleiste nicht verschiebt.
  (when (not (areas.visible? f.settings :sidebar))
    (tset f.settings.splits :right (math.max 0 (- (. f.settings.splits :right) (. f.settings.splits :main)
                                                   frame.DIVIDER))))
  (when (areas.visible? f.settings :bottom)
    (let [content-h (. f.area :content 4)]
      (tset f.settings.splits :bottom (math.max 0 (- content-h frame.DIVIDER
                                                    (. f.splitters :bottom :position))))))
  f)
(fn split-changed [entry action]
  "Ein Zug an einem Teiler ändert nur die beiden angrenzenden Bereiche; die mittlere Fläche (die Ansicht) nimmt den
  Platz, nicht der gegenüberliegende Bereich. Deshalb bleibt die Breite der Seitenleiste bei jedem
  anderen Teiler stehen; nur ein Zug am rechten Teiler verschiebt sie selbst. Die Lagen aller Teiler werden danach
  in die Einstellungen übernommen, damit die Datei dieselbe Aufteilung beschreibt."
  (let [f (frame-state)
        keep-sidebar (not= entry (. f.splitters :right))]
    ;; Erst die Lage des gezogenen Teilers in die Einstellungen (frame.layout liest sie), dann das Layout; danach
    ;; noch einmal, weil die erhaltene Seitenleiste eine neue Breite der Ansicht ergibt.
    (sync-split-settings f)
    ;; Der Sync entfällt nur beim Zug am rechten Teiler (dort bleibt der Rahmen gleich); ein Zug am
    ;; Hauptteiler ändert die Breite der Fläche, in der der rechte Teiler liegt.
    (apply-layout f keep-sidebar (not keep-sidebar))
    (sync-split-settings f)
    ;; Die Lage geht beim Loslassen und bei Tastenlage in die Datei, nicht in jedem Ziehschritt (bis zur Behebung
    ;; der Lecks: Text formatieren und Datei schreiben je Schritt). Ein Lauf, der mitten im Zug endet, verliert
    ;; diesen einen Zug.
    (when (or (= action :release) (= action :key))
      (settings.save f settings-name))
    ;; Der Inhalt folgt in jedem Schritt des Zugs, auch im Fokusbereich und in den Skripteditoren; bis dahin
    ;; setzte nur das Loslassen sie neu (der Ausschnitt hielt den Rest zurück).
    (code-ui.relayout f callbacks)
    (when f.dock (dock.layout-all f))
    (when (or (= action :release) (= action :key))
      ;; Keine Zahlenmeldung „Teiler: …“ in der Statuszeile; die Lage steht in der
      ;; Einstellungsdatei und ist dort nachzusehen.
      (update-status f))))

;;; Editor-Einstellungen anwenden

(fn window-roots []
  "Alle Wurzeln mit Besitzer window (Rahmen, Werkzeugfenster, Dialoge, Popups)."
  (let [ids []]
    (for [index 1 (engine.element-count)]
      (let [id (engine.element-at index)]
        (when (and id (not (engine.element-parent id)) (= (engine.element-owner id) :window))
          (table.insert ids id))))
    ids))

(fn rebuild-ui [f]
  "Baut die Oberfläche des Editors neu (nach Schrift-, Symbol- oder Darkening-Änderung). Sitzung, Dokumente,
  Auswahl, Kamera und Einstellungen bleiben; die Kennungen der alten Elemente werden vergessen. Die Wurzelliste der
  Widgetschicht wird geleert, damit keine tote Wurzel doppelt angemeldet wird."
  (let [roots (window-roots)
        code-state (code-ui.snapshot f)
        floating (dock.release f roots)]
    (each [_ id (ipairs roots)]
      (when (engine.element? id) (engine.remove-element id)))
    (let [list (. (widgets.store) :roots)]
      (for [index (length list) 1 -1]
        (widgets.remove-root (. list index :name))))
    ;; Was zu den entfernten Wurzeln gehörte, bleibt nicht in den Beständen der Module liegen (Menüleisten, Fenster,
    ;; Projektbaum, Rückrufe der Widgets mit laufender Nummer): sonst wüchse es mit jedem Sprach- oder Schriftwechsel.
    (let [bars (. (menus.store) :bars)]
      (for [index (length bars) 1 -1]
        (when (not (engine.element? (. bars index :root))) (table.remove bars index))))
    (let [list (. (window.store) :windows)]
      (for [index (length list) 1 -1]
        (when (not (engine.element? (. list index :root))) (table.remove list index))))
    (when f.tree (pui.remove-tree f.tree))
    (when f.start (pui.remove-start f.start))
    (each [name _ (pairs callbacks)]
      (when (name:match "^[%a_]+%-%d+%.") (tset callbacks name nil)))
    (set f.root nil) (set f.ids {}) (set f.routes nil)
    ;; Die Reiter des unteren Bereichs gehören zu den entfernten Wurzeln; ohne Rücksetzen baute build-bottom
    ;; sie nicht neu, und nach einem Sprach- oder Schriftwechsel fehlte die Reiterleiste (Projekt, Konsole).
    (set f.bottom-tabs nil)
    (set f.bar nil) (set f.frame-bar nil) (set f.status nil) (set f.console nil) (set f.console-rect nil)
    (set f.tree nil) (set f.start nil) (set f.docs nil)
    (set f.palette nil) (set f.placeholders {}) (set f.splitters {}) (set f.tool-buttons {})
    (set f.doc-band 0) (set f.pane nil) (set f.pane-open false)
    (set f.side-scene-root nil) (set f.side-empty nil) (set f.side-title nil)
    (set f.side-view nil) (set f.side-buttons nil)
    (code-ui.fresh-store f code-state)
    ;; Die Teile der laufenden Welt (Umschalter, Baum, Inspektor) waren unter den entfernten Wurzeln.
    ((. (require :editor_running_tree) :forget-ui) f)
    (when f.scene (set f.scene.ui nil) (set f.scene.path nil))
    (set f.fonts (theme.use (theme-name f) (theme-options f)))
    ((. (require :editor_symbol_colors) :install) f)
    (build f)
    (scene-ui.build f)
    (build-documents f)
    (code-ui.build f callbacks)
    (build-project f)
    ;; Gab es den Reiter „Suche“, entsteht er neu (mit Anfrage und Treffern).
    ((. (require :editor_find_in_files) :restore) f)
    (side.apply f)
    (sync-documents f)
    (scene-ui.sync f)
    (code-ui.step f)
    ;; Gelöste Reiter: ihre Fenster waren unter den entfernten Wurzeln.
    (dock.restore f floating)
    ;; Die Sprache wechselt in einem Rückruf des Schritts: Der Materialreiter zeichnete in ihm noch auf die alte Fläche.
    ((. (require :editor_material) :sync) f)
    (refresh-menu f)
    (update-status f)
    (engine.ui-layout))
  f)

(fn apply-editor-settings [f key value]
  "Wendet eine geänderte Editor-Einstellung an (Rückruf „settings-apply“). Farben, Kürzel und Kamera
  wirken ohne Neubau; Schrift, Symbol und Darkening bauen die Oberfläche neu, das Einstellungsfenster öffnet sich
  danach wieder."
  (let [was-open (settings-ui.is-open f)]
    (if (= key :theme)
        (do (apply-theme f)
            (set-message f (t (if (= value :light) :app.frame.theme_light :app.frame.theme_dark)))
            (update-status f))
        (= key :tone)
        (do (apply-theme f)
            (set-message f (t (if (= value :neutral) :app.frame.tone_neutral :app.frame.tone_warm)))
            (update-status f))
        (= key :corners)
        (do (apply-theme f)
            (set-message f (t (if (= value :round) :app.frame.corners_round :app.frame.corners_fine)))
            (update-status f))
        (= key :accent)
        (do (apply-theme f)
            (set-message f (t :app.frame.accent {:name (tostring value)}))
            (update-status f))
        (= key :language)
        (let [lang (require :lang)
              (ok why) (lang.use value)]
          (if ok
              (do (register-commands)
                  (rebuild-ui f)
                  (set-message f (t :app.frame.language_changed
                                    {:name (let [found (lang.current)]
                                             (var name found)
                                             (each [_ entry (ipairs (lang.available))]
                                               (when (= entry.code found) (set name entry.name)))
                                             name)}))
                  (update-status f)
                  (when was-open (settings-ui.open f callbacks)))
              (set-message f (tostring why))))
        ;; Belegung geändert (Einstellungen → Kürzel); wirkt ohne Neubau.
        (= key :shortcuts)
        (do (refresh-shortcuts f)
            (update-status f))
        (= key :show-shortcuts)
        (do (set f.revision (+ f.revision 1))
            (refresh-menu f)
            (set-message f (t (if value :app.frame.shortcuts_on :app.frame.shortcuts_off)))
            (update-status f))
        ;; Farben der Artsymbole wirken ohne Neubau (Rollen, Baum, Inspektor).
        (= key :symbol-colors)
        (do ((. (require :editor_symbol_colors) :refresh) f)
            (set-message f (t :app.frame.symbol_colors))
            (update-status f))
        (= key :camera)
        (do (set-message f (t :app.frame.camera_sensitivity {:value (frame.number-text value)}))
            (update-status f))
        (do
          (rebuild-ui f)
          (set-message f (t :app.frame.editor_setting {:key (tostring key)
                                                      :value (if (= (type value) :number)
                                                                 (frame.number-text value) (tostring value))}))
          (update-status f)
          (when was-open (settings-ui.open f callbacks)))))
  f)

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:apply-editor-settings apply-editor-settings :refresh-shortcuts refresh-shortcuts :build build :build-menu build-menu :build-project build-project :dirty-count dirty-count :install-shortcuts install-shortcuts :rebuild-ui rebuild-ui :refresh-menu refresh-menu :refresh-toolbar refresh-toolbar :register-shortcut-callbacks register-shortcut-callbacks :request-open request-open :split-changed split-changed :open-project open-project :sync-split-settings sync-split-settings :update-pane-texts update-pane-texts :window-roots window-roots}
