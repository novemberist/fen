;; Teil von editor.fnl: Befehle und Kürzel der Anwendung (Anmelden im Register, Ausführen, Palette,
;; Aufteilung zurücksetzen). Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local search (require :ui_widgets_search_menu))
(local popups (require :ui_widgets_popups))
(local metrics (require :ui_metrics))
(local console-log (require :ui_widgets_editor_console))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local panes (require :editor_panes))
(local code-ui (require :editor_code))
(local play (require :editor_play))
(local project (require :editor_project))
(local pui (require :editor_project_ui))
(local scene-ui (require :editor_scene))
(local scene-audio (require :editor_scene_audio))
(local material-parts (require :editor_material_parts))
(local new-ui (require :editor_new))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local settings (require :editor_settings))
(local settings-ui (require :editor_settings_ui))
(local {:frame-state frame-state :set-message set-message :log-key log-key :settings-name settings-name :shortcut-text shortcut-text :ui-size ui-size :callbacks callbacks} (require :editor_app_state))
(local {:apply-layout apply-layout :rebuild-console rebuild-console :areas-context areas-context} (require :editor_app_shell))
(local shell (require :editor_app_shell))
(local {:active-entry active-entry :save-active save-active :close-active close-active :close-all-documents close-all-documents :undo-active undo-active :redo-active redo-active :toggle-text-pane toggle-text-pane :document-message document-message :text-field-focused? text-field-focused? :text-field-owns-undo? text-field-owns-undo?} (require :editor_app_documents))

;;; Befehle

(fn context [f]
  "Editorzustand für Register und Menü: Projekt, aktives Dokument, Rückgängig-Tiefen, Zustände der Ansichten."
  (let [ctx {:project f.project
   :document (let [entry (active-entry f)] (and entry (tostring entry.doc.format)))
   :doc-count (if f.session (session-lib.count f.session) 0)
   :dirty (let [entry (active-entry f)] (and entry (session-lib.dirty? entry)))
   ;; „Alle speichern“ zählt auch versteckt offene Dokumente (Einstellungsfenster, .clips).
   :dirty-count (accumulate [n 0 _ entry (ipairs (if f.session (session-lib.entries f.session) []))]
                  (if (session-lib.dirty? entry) (+ n 1) n))
   :recent-count (let [(n _) ((. (require :editor_recent) :counts) f)] n)
   :closed-count (let [(_ n) ((. (require :editor_recent) :counts) f)] n)
   ;; Handbuchseiten sind nur lesbar; Speichern und Speichern unter sind dann aus.
   :read-only (let [entry (active-entry f)] (and entry entry.read-only true))
   ;; Im fokussierten Skripteditor (auch aus einem Feld seiner Leiste) zählt dessen eigene Geschichte, sonst die
   ;; editorweite Liste (Textänderungen stehen allein in der Geschichte ihres
   ;; Dokuments). Hat ein Textfeld Getipptes zurückzunehmen, ist das Rückgängig der Dokumente gesperrt; das Feld nimmt
   ;; die Taste selbst an (ui_text). Ein unverändertes Feld reicht sie weiter.
   :undo (if (text-field-owns-undo? f) false
             (code-ui.target-editor f) (code-ui.local-undo? f)
             ;; In der Ebene einer Knotengruppe die Geschichte ihres Dokuments.
             ((. (require :editor_material) :level-entry) f)
             (> (length (. ((. (require :editor_material) :level-entry) f) :doc :history)) 0)
             (and f.session (> (session-lib.undo-depth f.session) 0)))
   :redo (if (text-field-owns-undo? f) false
             (code-ui.target-editor f) (code-ui.local-redo? f)
             ((. (require :editor_material) :level-entry) f)
             (> (length (. ((. (require :editor_material) :level-entry) f) :doc :future)) 0)
             (and f.session (> (session-lib.redo-depth f.session) 0)))
   ;; Tippt man in einem Feld oder Skripteditor, gehören Strg+C/X/V, F2 und Alt+Pfeile dem Text.
   :typing (or (text-field-focused? f) (and (code-ui.target-editor f) true))
   ;; Zuletzt bedient wurde der Projektbrowser (letzter Druck dort, nicht in Ansicht oder
   ;; Szenenbaum; editor_files.track-browser); dann benennt F2 dort um.
   :browser-focus (and f.tree f.browser-part true)
   ;; Hoch/Runter schieben (Alt+↑/↓) nur mit Fokus im Szenenbaum, über Menü und Kopfleiste auch so.
   :tree-focus (let [s (scene-ui.state f)
                     tree (and s s.ui s.ui.tree)
                     view (and tree tree.tree tree.tree.view)]
                 (or (and view (= (engine.focused-element) view.viewport))
                     (code-ui.passing-focus? f)))
   ;; Strg+F: ein Skripteditor (fokussiert oder gezeigt) sucht, sonst filtert der Inspektor der Szene (unten).
   ;; Im Materialreiter das Suchfeld der Knotenliste.
   :find (or (and (code-ui.search-target f) true) ((. (require :editor_material_node_list) :shown?) f))
   ;; Gehe zu Zeile in jedem Skripteditor, Kommentieren nur in Fennel und Lua.
   :code-lines (and (code-ui.search-target f) true)
   :code-comment (and (code-ui.comment-target f) true)
   :selection (panes.selection)
   :text-preview (areas.pane-open? f)
   :outline (code-ui.outline-open? f)
   :play-phase (play.phase f.play)
   ;; Ob das laufende Spiel eine Szene spielt.
   :play-scene (and f.play (= f.play.phase :running) f.play.scene true)
   ;; Das laufende Spiel ist angehalten (Pause, Einzelschritt).
   :play-paused (play.paused? f.play)
   ;; Pause und Einzelschritt brauchen ein Kind, das lauscht (Projekt mit Skript), und keinen angeforderten Stopp.
   :play-controllable (and f.play (= f.play.phase :running) f.play.scriptable (not f.play.stopping) true)
   ;; Neu starten, solange ein Spiel läuft und weder Stopp noch Neustart wartet.
   :play-restartable (and f.play (= f.play.phase :running) (not f.play.stopping) (not f.play.restart) true)
   :history false
   :bottom (areas.visible? f.settings :bottom)
   :bottom-tab f.settings.bottom-tab
   :console (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :console))
   ;; Der Reiter „Zeitleiste“ (angehakt, solange er den unteren Bereich füllt).
   :timeline (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :timeline))
   :panes f.settings.panes
   :distraction-free ((. (require :editor_distraction_free) :active?) f)
   :ready true}]
    (each [key value (pairs (scene-ui.context f))] (tset ctx key value))
    (when (and (not ctx.find) ctx.scene ctx.scene-key) (set ctx.find true))
    (each [key value (pairs (dock.context f))] (tset ctx key value))
    ;; In der Ansicht „Laufend“ wirken Szenen- und Bearbeiten-Befehle nicht auf die verborgene Szene.
    ((. (require :editor_running_tree) :restrict) f ctx)))

(fn invoke [f id]
  "Führt einen Befehl aus dem Register aus; eine Ablehnung steht in der Statuszeile und der Konsole."
  (let [(ok reason) (commands.run id (context f) callbacks)]
    (when (not ok)
      (set-message f reason)
      (log-key f :app.frame.command_rejected {:reason reason}))
    ok))

(fn close-palette [f]
  (when f.palette
    (let [entry f.palette.entry]
      (when (and entry entry.open) (popups.close entry callbacks))
      (popups.remove entry))
    (set f.palette nil)))

(fn open-palette [f]
  (close-palette f)
  ;; Die Befehlspalette ist ein bewegliches Fenster wie die Werkzeuge: Kopfzeile als Griff, Lage aus den
  ;; Einstellungen, im Fenster gehalten.
  (let [rect (frame.window-rect :palette f.settings f.width f.height)
        record (search.open {:area [f.width f.height]
                             :rect [(. rect 1) (. rect 2) 0 0]
                             :position [(. rect 1) (. rect 2)]
                             :movable true :title (t :app.frame.palette_title) :on-move "palette-moved"
                             ;; Gruppen mit Kopfzeilen, zuletzt benutzte oben, Symbole wie im Menü.
                             :items ((. (require :editor_menus) :palette)
                                     (commands.palette-items {:context (context f) :shortcut (shortcut-text f)})
                                     (or engine.state.editor-palette-recent []))
                             :symbols true :empty-text (t :app.frame.palette_empty) :max-rows 12
                             :font (. f.fonts :body) :size (ui-size) :on-action "palette"
                             ;; Auswahlband deckend unter der Zeile; die gewählte Zeile bleibt lesbar.
                             :band-under true
                             ;; Feldkasten und Schleier, damit die Palette nicht mit dem Fenster darunter
                             ;; verschmilzt.
                             :field-box true :backdrop-dim (metrics.get :scrim-alpha)
                             :placeholder (t :w.search_menu.placeholder)
                             :visible-rows 12})]
    (set f.palette record)
    ;; Ohne gemerkte Lage steht die Palette waagerecht mittig. Eine vom
    ;; Nutzer gezogene Lage aus den Einstellungen bleibt.
    (let [stored (and f.settings f.settings.windows (. f.settings.windows :palette))
          default (and frame.defaults.windows (. frame.defaults.windows :palette))
          untouched (or (not stored)
                        (and default (= (. stored 1) (. default 1)) (= (. stored 2) (. default 2))))]
      (when untouched
        (let [entry record.entry
              (_ y w h) (engine.element-rect entry.panel)
              x (math.max 0 (math.floor (/ (- f.width w) 2)))]
          (when entry.dragged
            (tset entry.dragged 1 x)
            (tset entry.dragged 2 y))
          (engine.set-element-rect entry.panel x y w h))))
    (set-message f (t :app.frame.palette_title))
    record))

(fn remember-palette [id]
  "Merkt einen aus der Palette ausgeführten Befehl vorn in der Liste der zuletzt benutzten (höchstens fünf, ohne
  Doppelte). Die Liste gilt für die Sitzung und übersteht F5 (engine.state)."
  (let [old (or engine.state.editor-palette-recent [])
        recent [id]]
    (each [_ other (ipairs old)]
      (when (and (not= other id) (< (length recent) 5)) (table.insert recent other)))
    (set engine.state.editor-palette-recent recent)))

(fn reset-layout [f]
  ;; Zurücksetzen beendet den ablenkungsfreien Modus sauber: Die Bereiche kommen aus den Vorgaben,
  ;; die gemerkte Liste entfällt, der Haken im Menü verschwindet.
  ((. (require :editor_distraction_free) :leave) f)
  (let [defaults (frame.defaults-copy)]
    (set f.settings.splits defaults.splits)
    (set f.settings.windows defaults.windows)
    (set f.settings.panes defaults.panes)
    (set f.settings.bottom-tab defaults.bottom-tab)
    (apply-layout f false)
    (rebuild-console f)
    (settings.save f settings-name)
    (set-message f (t :app.frame.layout_reset))))

(fn bottom-save [f]
  (apply-layout f)
  (settings.save f settings-name)
  (set f.revision (+ f.revision 1))
  true)

(fn select-bottom [f tab]
  "Wählt einen Reiter des unteren Bereichs (Projekt, Konsole, Suche oder Zeitleiste); ein geschlossener Bereich
  klappt dabei auf."
  (set f.settings.bottom-tab (if (= tab :console) :console
                                   ;; Der Reiter „Zeitleiste“.
                                   (= tab :timeline) :timeline
                                   ;; Der Reiter „Suche“, sobald es ihn gibt.
                                   (and (= tab :search) f.bottom-tabs f.bottom-tabs.search) :search
                                   :project))
  (tset f.settings.panes :bottom true)
  (apply-layout f)
  (when (and (= f.settings.bottom-tab :console) (not f.console)) (rebuild-console f))
  (bottom-save f))

(fn toggle-bottom [f name]
  "Klappt den unteren Bereich zu oder auf (Befehl im Menü Fenster); name ist der Name in der Meldung (Vorgabe:
  „Unterer Bereich“)."
  (let [open (not (areas.visible? f.settings :bottom))]
    (tset f.settings.panes :bottom open)
    (apply-layout f)
    (when (and open (= f.settings.bottom-tab :console) (not f.console)) (rebuild-console f))
    (set-message f (t (if open :app.areas.pane_visible :app.areas.pane_hidden)
                      {:name (or name (t :app.frame.cmd_bottom))}))
    (bottom-save f)))

(fn play-start [f scene?]
  "Startet das Projekt (scene? nil) oder die Szene des Bereichs „Szene“ im eigenen Fenster."
  (let [s (scene-ui.state f)
        path (and s s.path)]
    (play.start f callbacks (and scene? path))))

(fn run-command [id _command _ctx]
  (let [f (frame-state)
        distraction (require :editor_distraction_free)]
    ;; Schaltet der Nutzer im ablenkungsfreien Modus einen seiner Bereiche selbst um, endet der Modus (die Lage bleibt).
    (distraction.interrupt f id)
    (if (= id distraction.COMMAND)
        ;; Die Umschalter laufen über denselben Verteiler wie jeder Befehl, aber nicht noch einmal über das Register: Ein
        ;; Druck ist ein Befehl (Rückruf „befehl“ einmal, wie es die Gruppe editor_menus zählt).
        (let [on (distraction.toggle f (fn [_ id] (run-command id)))]
          (apply-layout f)
          (settings.save f settings-name)
          (set-message f (t (if on :app.frame.distraction_free_on :app.frame.distraction_free_off))))
        (= id "file.open")
        ;; Schnellöffnen (Suchliste der Projektdateien) statt eines Pfadfelds.
        ((. (require :editor_quick_open) :open) f)
        (= id "file.save")
        (save-active f)
        (= id "file.save-as")
        (when (and f.docs (active-entry f))
          (docs-ui.open-save-as f.docs (active-entry f) callbacks))
        (= id "file.close")
        (close-active f)
        ;; Alle speichern, Zuletzt geöffnet ▸, Geschlossenen Reiter wieder öffnen.
        (= id "file.save-all")
        ((. (require :editor_app_documents) :save-all) f)
        (= id "file.reopen-closed")
        (let [recent (require :editor_recent)
              docs (require :editor_app_documents)]
          (when (not (recent.reopen f docs.open-document))
            (set-message f (t :app.frame.reopen_nothing))))
        (= id "file.recent-clear")
        (do ((. (require :editor_recent) :clear) f)
            (set-message f (t :app.frame.recent_cleared)))
        ((. (require :editor_recent) :slot-index) id)
        (let [recent (require :editor_recent)
              docs (require :editor_app_documents)
              index (recent.slot-index id)]
          (when (not (recent.open-slot f index docs.open-document))
            (set-message f (t :app.frame.recent_missing))))
        (= id "file.close-all")
        (close-all-documents f)
        (= id "edit.settings")
        (settings-ui.toggle f callbacks)
        (= id "edit.undo")
        (do (undo-active f) (material-parts.after-history f))
        (= id "edit.redo")
        (do (redo-active f) (material-parts.after-history f))
        (= id "edit.find")
        (when (and (not (code-ui.open-search f))
                   (not ((. (require :editor_material_node_list) :focus-search) f)))
          (scene-ui.handle-command f id))
        ;; In Dateien suchen, Reiter „Suche“ im unteren Bereich.
        (= id "edit.find-in-files")
        ((. (require :editor_find_in_files) :open) f)
        (= id "material.group-nodes")
        ((. (require :editor_material_group_convert) :run) f)
        (= id "view.palette")
        (open-palette f)
        ;; „Ansicht → Konsole“ schaltet wie ein Haken um (wie Strg+J in VS Code): Steht die
        ;; Konsole offen, klappt der untere Bereich zu; sonst öffnet sie. Vorher wählte der Befehl nur den Reiter,
        ;; der Haken ließ sich nicht abwählen.
        (= id "view.console")
        (if (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :console))
            (toggle-bottom f (t :app.frame.cmd_console))
            (select-bottom f :console))
        (= id "view.bottom-area")
        (toggle-bottom f)
        ;; „Fenster → Zeitleiste“ (Umschalter wie ein Reiter; ohne offene Datei zeigt der Reiter den leeren
        ;; Zustand).
        (= id "window.timeline")
        (do ((. (require :editor_timeline_view) :show-tab) f) true)
        (= id "view.repl")
        (do (when (not (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :console)))
              (select-bottom f :console)
              (rebuild-console f))
            (when (and f.console (console-log.focus-repl f.console))
              (set-message f (t :app.frame.cmd_repl))))
        (= id "view.detach")
        (dock.toggle-active f)
        (= id "view.attach")
        (dock.toggle-active f)
        (= id "view.area-sidebar")
        (areas.toggle f :sidebar (t :app.frame.cmd_side) (areas-context))
        (= id "view.area-view")
        (areas.toggle f :view (t :app.frame.view) (areas-context))
        (= id "view.area-inspector")
        (areas.toggle f :inspector (t :app.frame.cmd_inspector) (areas-context))
        ;; Die Gliederung ist ein Streifen am Rand des Skripteditors, kein eigener Bereich.
        (= id "view.outline")
        (do (let [on (not (code-ui.outline-open? f))]
              (code-ui.set-outline-open f on)
              (code-ui.place f)
              (set-message f (t (if on :app.frame.outline_shown :app.frame.outline_hidden))))
            true)
        (= id "view.area-status-bar")
        (areas.toggle f :status-bar (t :app.frame.cmd_status) (areas-context))
        (= id "view.layout")
        (reset-layout f)
        (= id "view.text-preview")
        (toggle-text-pane f)
        ;; „Gehe zu Zeile …“ fragt die Zeile wie Godots Dialog (vorbelegt mit der jetzigen);
        ;; der Rückruf edit-go-to-line (editor_app_wiring) springt im Editor des gemerkten Pfads.
        (= id "edit.go-to-line")
        (let [editor (code-ui.search-target f)
              code (require :ui_widgets_code)
              (line) (code.position editor)]
          ;; Der Pfad, nicht der Editor: Ein F5 oder Neuladen bei offenem Dialog baut die Editoren neu.
          (set f.go-to-line-path editor.path)
          ((. (require :editor_dialogs) :text)
           {:title (t :app.frame.goto_line_title)
            :message (t :app.frame.goto_line_message {:count (tostring (code.line-count editor))})
            ;; Die Marke kann auf der leeren Zeile nach dem letzten Zeilenwechsel stehen; vorbelegt wird
            ;; höchstens die letzte gezählte Zeile.
            :text (tostring (math.min line (code.line-count editor))) :ok (t :app.frame.goto_line_ok) :done "edit-go-to-line"
            :area [f.width f.height] :font (. f.fonts :body) :size (metrics.get :font-body)})
          true)
        (= id "edit.toggle-comment")
        (let [done (code-ui.toggle-comment f)]
          (when done (shell.update-status f))
          ;; :rejected: der Grund steht schon in der Konsole des Skripteditors.
          (when (not= done :rejected)
            (set-message f (t (if (= done :commented) :app.frame.commented
                                  (= done :uncommented) :app.frame.uncommented
                                  :app.frame.comment_nothing))))
          true)
;; Der Start schickt keine Meldung mehr, die die Statuszeile neu setzte; der Abschnitt Spiel
        ;; folgt deshalb gleich hier (und später in fade-message, wenn sich der Zustand von selbst ändert).
        ;; Zwei Startbefehle (Projekt, Szene).
        (= id "scene.play")
        (do (scene-audio.preview-stop nil nil) (play-start f false) (shell.update-status f))
        (= id "scene.play-scene")
        (do (scene-audio.preview-stop nil nil) (play-start f true) (shell.update-status f))
        (= id "scene.stop")
        (play.stop f callbacks)
        ;; Pause und Einzelschritt des laufenden Spiels über seinen Befehlskanal.
        (= id "play.pause")
        (do (play.toggle-pause f callbacks) (shell.update-status f))
        (= id "play.step")
        (play.single-step f callbacks)
        ;; ↻ Neu starten (Stopp, Ende abwarten, gleich wieder starten).
        (= id "play.restart")
        (do (play.restart f callbacks) (shell.update-status f))
        ;; F2 mit Fokus im Projektbrowser benennt die gewählte Datei (oder den Ordner) um;
        ;; sonst gilt es der Szene (editor_scene_clipboard).
        (and (= id "edit.rename") f.tree f.browser-part)
        (pui.rename-selected f.tree f.browser-part)
        (= id "file.refresh")
        ;; Auch die gehaltene Verhaltensliste neu bilden, damit von außen angelegte Dateien
        ;; in „+ Komponente“ erscheinen.
        (do (when f.tree (pui.tree-refresh f.tree))
            ((. (require :behavior_files) :refresh))
            (set-message f (t :app.frame.refreshed)))
        (= id "help.manual")
        ;; Das Handbuch öffnet als Dokument im Editor, gerendert und nur lesbar wie in Godot (Quelle außerhalb des
        ;; Projekts über engine.asset-file). Fehlt die Datei (etwa im Paket), nennt die Statuszeile den Pfad.
        (let [(entry _cause) ((. (require :editor_markdown) :open-manual) f "docs/editor.md")]
          (if entry
              (document-message f (t :app.frame.opened {:path "docs/editor.md"}))
              (do (log-key f :app.frame.manual_path)
                  (set-message f (t :app.frame.manual_path)))))
        ;; Skript-Funktionen, Über den Editor, Systeminformationen kopieren.
        (= id "help.script-functions")
        ;; Fehlt die Datentabelle (nicht gebaut), sagt die Statuszeile es, statt eine leere Liste zu zeigen.
        (let [(dialog reason) ((. (require :editor_script_functions) :open) f)]
          (when (not dialog)
            (set-message f reason)
            (log-key f :app.script_functions.missing)))
        (= id "help.about")
        ((. (require :editor_about) :open) f)
        (= id "help.copy-system-info")
        (do ((. (require :editor_about) :copy))
            (set-message f (t :app.about.copied)))
        (= id "file.quit")
        ;; Mit Rückfrage bei ungespeicherten Dokumenten (gleich in welchem Fenster).
        ((. (require :editor_quit) :request) f)
        (new-ui.handle-command f id)
        true
        ((. (require :editor_export_ui) :handle-command) f id)
        true
        (when (not (scene-ui.handle-command f id))
          (set-message f (t :app.frame.unknown_command {:id (tostring id)}))))
    (set f.revision (+ f.revision 1))
    true))

(fn checked-command [id]
  (fn [ctx]
    (let [pane (case id
                 "view.area-sidebar" :sidebar
                 "view.area-view" :view
                 "view.area-inspector" :inspector
                 "view.area-status-bar" :status-bar
                 _ nil)]
    (if pane
        (not= false (. (or ctx.panes {}) pane))
        (= id "view.bottom-area")
        ctx.bottom
        (= id "view.console")
        ctx.console
        (= id "window.timeline")
        ctx.timeline
        (= id "view.text-preview")
        ctx.text-preview
        (= id "view.distraction-free")
        ctx.distraction-free
        (= id "view.outline")
        ctx.outline
        true))))

(fn has-document? [ctx]
  (and ctx.document true))

(fn group-index [f label]
  "Der Platz einer Menügruppe (für Bilder und Befehle, die ein Menü öffnen)."
  (var found nil)
  (each [index item (ipairs f.bar.items) &until found]
    (when (= (. item :label) label) (set found index)))
  (or found 1))

(fn register-commands []
  (commands.register {:id "file.open" :label (t :app.frame.cmd_open) :group (t :app.frame.group_file) :callback "command" :order 1
                      :enabled (fn [ctx] (and ctx.project true))})
  (commands.register {:id "file.save" :label (t :app.frame.cmd_save) :group (t :app.frame.group_file) :callback "command" :order 3
                      :enabled (fn [ctx] (and (has-document? ctx) (not ctx.read-only)))})
  (commands.register {:id "file.save-as" :label (t :app.frame.cmd_save_as) :group (t :app.frame.group_file) :callback "command"
                      :order 4 :enabled (fn [ctx] (and (has-document? ctx) (not ctx.read-only)))})
  (commands.register {:id "file.close" :label (t :app.frame.cmd_close) :group (t :app.frame.group_file) :callback "command" :order 5
                      :enabled has-document?})
  (commands.register {:id "file.save-all" :label (t :app.frame.cmd_save_all) :group (t :app.frame.group_file)
                      :callback "command" :order 4.5 :enabled (fn [ctx] (> (or ctx.dirty-count 0) 0))})
  ((. (require :editor_recent) :register-commands))
  (commands.register {:id "file.close-all" :label (t :app.frame.cmd_close_all) :group (t :app.frame.group_file) :callback "command"
                      :order 6 :enabled (fn [ctx] (> (or ctx.doc-count 0) 0))})
  (commands.register {:id "file.quit" :label (t :app.frame.cmd_quit) :group (t :app.frame.group_file) :callback "command" :order 20})
  (commands.register {:id "edit.undo" :label (t :app.frame.cmd_undo) :group (t :app.frame.group_edit) :callback "command"
                      :order 1 :enabled (fn [ctx] (and ctx.undo true))})
  (commands.register {:id "edit.redo" :label (t :app.frame.cmd_redo) :group (t :app.frame.group_edit) :callback "command"
                      :order 2 :enabled (fn [ctx] (and ctx.redo true))})
  ;; Strg+F sucht im fokussierten Bereich wie in Godot, Unity und VS Code: im Skripteditor
  ;; seine Suche, im Szenenteil den Filter des Inspektors. Vorher trugen „Inspektor filtern“ und die eigene Taste des
  ;; Skripteditors dasselbe Kürzel.
  (commands.register {:id "edit.find" :label (t :app.frame.cmd_find) :group (t :app.frame.group_edit)
                      :callback "command" :order 5 :enabled (fn [ctx] (and ctx.find true))})
  ;; In Dateien suchen wie Godot (Strg+Umschalt+F), Unreal und VS Code; nur mit Projekt.
  (commands.register {:id "edit.find-in-files" :label (t :app.frame.cmd_find_in_files) :group (t :app.frame.group_edit)
                      :callback "command" :order 6 :context {:project true}})
  ;; Wie Godots Skriptmenü (Gehe zu Zeile Strg+L) und VS Code (Zeilen kommentieren Strg+/;
  ;; Godots Strg+K ist hier das Hinweisfenster der Code-Hilfe).
  (commands.register {:id "edit.go-to-line" :label (t :app.frame.cmd_go_to_line) :group (t :app.frame.group_edit)
                      :callback "command" :order 6.5 :enabled (fn [ctx] (and ctx.code-lines true))})
  (commands.register {:id "edit.toggle-comment" :label (t :app.frame.cmd_toggle_comment) :group (t :app.frame.group_edit)
                      :callback "command" :order 6.6 :enabled (fn [ctx] (and ctx.code-comment true))})
  (commands.register {:id "edit.settings" :label (t :app.frame.cmd_settings) :group (t :app.frame.group_edit)
                      :callback "command" :order 10})
  (commands.register {:id "view.palette" :label (t :app.frame.cmd_palette) :group (t :app.frame.group_view) :callback "command" :order 1})
  (commands.register {:id "view.console" :label (t :app.frame.cmd_console) :group (t :app.frame.group_view) :callback "command" :order 2
                      :checked (checked-command "view.console")})
  ;; Die Fennel-Eingabe gibt es nur im Entwicklungsmodus (die Brücke fehlt mit --release).
  (when (engine.eval-available?)
    (commands.register {:id "view.repl" :label (t :app.frame.cmd_repl) :group (t :app.frame.group_view) :callback "command" :order 2}))
  ;; Der untere Bereich (Reiter Projekt und Konsole) klappt über diesen Befehl zu und auf.
  (commands.register {:id "view.bottom-area" :label (t :app.frame.cmd_bottom) :group (t :app.frame.group_view)
                      :callback "command" :order 3 :checked (checked-command "view.bottom-area")})
  ;; Der Reiter „Zeitleiste“ im unteren Bereich (Godot: Animation-Panel); Englische Kennung nach der Regel
  ;; „Bezeichner englisch“, Beschriftung aus der Sprachdatei.
  (commands.register {:id "window.timeline" :label (t :app.frame.cmd_timeline) :group (t :app.frame.group_view)
                      :callback "command" :order 3.5 :checked (checked-command "window.timeline")})
  ;; Bereiche aus- und einblenden (angehakt = sichtbar), je ein Kürzel.
  (commands.register {:id "view.area-sidebar" :label (t :app.frame.cmd_side) :group (t :app.frame.group_view)
                      :callback "command" :order 6 :checked (checked-command "view.area-sidebar")})
  (commands.register {:id "view.area-view" :label (t :app.frame.cmd_view_area) :group (t :app.frame.group_view)
                      :callback "command" :order 7 :checked (checked-command "view.area-view")})
  (commands.register {:id "view.area-inspector" :label (t :app.frame.cmd_inspector) :group (t :app.frame.group_view)
                      :callback "command" :order 8 :checked (checked-command "view.area-inspector")})
  ;; Statt des Fokusbereichs blendet derselbe Platz die Gliederung am Skripteditor ein und aus.
  (commands.register {:id "view.outline" :label (t :app.frame.cmd_outline) :group (t :app.frame.group_view)
                      :callback "command" :order 9 :checked (checked-command "view.outline")})
  (commands.register {:id "view.area-status-bar" :label (t :app.frame.cmd_status) :group (t :app.frame.group_view)
                      :callback "command" :order 11 :checked (checked-command "view.area-status-bar")})
  ;; Ablenkungsfreier Modus (wie Godot): blendet die Bereiche um die Mitte aus und wieder ein.
  (commands.register {:id "view.distraction-free" :label (t :app.frame.cmd_distraction_free)
                      :group (t :app.frame.group_view) :callback "command" :order 12
                      :checked (checked-command "view.distraction-free")})
  (commands.register {:id "view.layout" :label (t :app.frame.cmd_layout) :group (t :app.frame.group_view) :callback "command"
                      :order 13})
  ;; Einen Reiter als eigenes Fenster lösen und wieder andocken; Werkzeugfenster als Reiter.
  (commands.register {:id "view.detach" :label (t :app.frame.cmd_detach) :group (t :app.frame.group_view) :callback "command"
                      :order 16 :enabled (fn [ctx] (and ctx.document (not ctx.dock-floating)))})
  (commands.register {:id "view.attach" :label (t :app.frame.cmd_attach) :group (t :app.frame.group_view) :callback "command"
                      :order 17 :enabled (fn [ctx] ctx.dock-floating)})
  (commands.register {:id "view.text-preview" :label (t :app.frame.cmd_text_preview) :group (t :app.frame.group_view) :callback "command"
                      :order 14 :checked (checked-command "view.text-preview")})
  (commands.register {:id "scene.play" :label (t :app.frame.cmd_play) :group (t :app.frame.group_scene) :callback "command" :order 1
                      :enabled (fn [ctx] (and ctx.project (not= ctx.play-phase :running)))})
  ;; Das Projekt mit der Szene, die der Bereich „Szene“ zeigt (--start-scene, nur für Spiele mit start-scene).
  (commands.register {:id "scene.play-scene" :label (t :app.frame.cmd_play_scene) :group (t :app.frame.group_scene) :callback "command"
                      :order 1.5 :enabled (fn [ctx] (and ctx.project ctx.scene-kept (not= ctx.play-phase :running)))})
  (commands.register {:id "scene.stop" :label (t :app.frame.cmd_stop) :group (t :app.frame.group_scene) :callback "command" :order 2
                      :enabled (fn [ctx] (= ctx.play-phase :running))})
  ;; Pause (Umschalter) und Einzelschritt, nur solange ein Spiel läuft.
  (commands.register {:id "play.pause" :label (t :app.frame.cmd_pause) :group (t :app.frame.group_scene)
                      :callback "command" :order 1.8 :enabled (fn [ctx] (and (= ctx.play-phase :running) ctx.play-controllable true))
                      :checked (fn [ctx] (and ctx.play-paused true))})
  (commands.register {:id "play.restart" :label (t :app.frame.cmd_restart) :group (t :app.frame.group_scene)
                      :callback "command" :order 1.75 :enabled (fn [ctx] (and ctx.play-restartable true))})
  (commands.register {:id "play.step" :label (t :app.frame.cmd_step) :group (t :app.frame.group_scene)
                      :callback "command" :order 1.9
                      :enabled (fn [ctx] (and (= ctx.play-phase :running) ctx.play-controllable ctx.play-paused true))})
  (commands.register {:id "file.refresh" :label (t :app.frame.cmd_refresh) :group (t :app.frame.group_file) :callback "command"
                      :order 15 :enabled (fn [ctx] (and ctx.project true))})
  (scene-ui.register-commands)
  ;; Datei → Neu ▸ …, Neues Projekt …, Szene → Als Vorlage speichern ….
  (new-ui.register-commands)
  ;; Datei → Exportieren … (nur im Entwicklungsmodus).
  ((. (require :editor_export_ui) :register-commands))
  ;; Menüleiste: editor_menus.fnl (Titel, Folge, Trenner, Untermenüs); die Gruppen hier gelten nur ohne sie.
  ;; „Umgebung öffnen“ der vorderen Szene.
  ((. (require :editor_environment) :register-commands))
  ;; Dieselbe Taste im Materialreiter; die Dokumentarten trennen die beiden (editor_keys.for-document).
  (commands.register {:id "material.group-nodes" :label (t :app.material.group_nodes) :group (t :app.frame.group_edit)
                      :callback "command" :order 7 :context {:documents ["material" "nodegroup"]}
                      :enabled (fn [ctx] (not ctx.typing))})
  ;; Wie Godots Hilfe (Hilfe durchsuchen, Systeminformationen kopieren, Über Godot).
  (commands.register {:id "help.manual" :label (t :app.frame.cmd_manual) :group (t :app.frame.group_help) :callback "command"})
  (commands.register {:id "help.script-functions" :label (t :app.frame.cmd_script_functions)
                      :group (t :app.frame.group_help) :callback "command"})
  (commands.register {:id "help.copy-system-info" :label (t :app.frame.cmd_copy_system_info)
                      :group (t :app.frame.group_help) :callback "command"})
  (commands.register {:id "help.about" :label (t :app.frame.cmd_about) :group (t :app.frame.group_help)
                      :callback "command"}))

(fn bind-keys []
  ;; Buchstabenkürzel hängen am Zeichen der aktuellen Belegung, nicht am Platz der
  ;; US-Tastatur (sonst wäre Strg+Z auf QWERTZ das US-Y, also Wiederholen statt Rückgängig). Return, Escape
  ;; und Ziffern bleiben Plätze: Sie liegen auf allen hier üblichen Belegungen gleich; Satzzeichen wie das Komma
  ;; ebenfalls. Kopieren/Einfügen/Ausschneiden und Alles auswählen im Textbetrieb kommen von SDL (nach Keycode), nicht
  ;; aus diesem Register.
  (keys.bind-as "edit.find" :editor-find [:char "f" :ctrl])
  ;; Strg+Umschalt+F wie Godot, Unreal und VS Code („Fliegen“ trägt Umschalt+F
  ;; wie Godots Freilauf).
  (keys.bind-as "edit.find-in-files" :editor-find-in-files [:char "f" :ctrl :shift])
  ;; Strg+L wie Godot; Strg+/ wie VS Code am Platz der US-Taste „/“ (auf QWERTZ die Taste „-“,
  ;; dort liegt „/“ auf Umschalt+7), dazu Strg+Num / auf jeder Belegung.
  (keys.bind-as "edit.go-to-line" :editor-go-to-line [:char "l" :ctrl])
  (keys.bind-as "edit.toggle-comment" :editor-toggle-comment [:key :slash :ctrl] [:key :kp-divide :ctrl])
  (keys.bind-as "view.palette" :editor-palette [:char "p" :ctrl :shift])
  (keys.bind-as "view.console" :editor-console [:char "j" :ctrl])
  (keys.bind-as "material.group-nodes" :editor-material-group-nodes [:char "g" :ctrl])
  ;; Kürzel des unteren Bereichs; frei geprüft (kein anderer Befehl des Editors belegt es).
  (keys.bind-as "view.bottom-area" :editor-bottom [:char "j" :ctrl :shift])
  (when (engine.eval-available?)
    (keys.bind-as "view.repl" :editor-repl [:key :grave :ctrl]))
  (keys.bind-as "view.area-sidebar" :editor-sidebar [:char "l" :ctrl :shift])
  (keys.bind-as "view.area-view" :editor-view [:char "v" :ctrl :shift])
  (keys.bind-as "view.area-inspector" :editor-inspector [:char "i" :ctrl])
  (keys.bind-as "view.outline" :editor-outline [:char "i" :ctrl :shift])
  (keys.bind-as "view.area-status-bar" :editor-status-bar [:char "u" :ctrl :shift])
  (keys.bind-as "view.layout" :editor-layout [:key "0" :ctrl])
  ;; Godot nimmt Strg+Umschalt+F11; mit Strg+Umschalt gehören F1, F2, F7 bis F11 hier der Engine (`dev-keys`).
  (keys.bind-as "view.distraction-free" :editor-distraction-free [:char "m" :ctrl :shift])
  (keys.bind-as "file.quit" :editor-quit [:char "q" :ctrl])
  (keys.bind-as "scene.play" :editor-play [:key :return :ctrl])
  (keys.bind-as "scene.stop" :editor-stop [:key :return :ctrl :shift])
  ;; Zwei Startbefehle mit Kürzeln (Godot F5/F6; F-Tasten gehören hier der Engine).
  (keys.bind-as "scene.play-scene" :editor-play-scene [:key :return :ctrl :alt])
  ;; Godots F7 und F8/F9 der Engine scheiden aus (mit Fokus im eingebetteten Spiel gehen F1 bis F11
  ;; ans Kind, F7 ist dort „langsamer“); P wie Pause, N wie nächster Schritt, frei in editor_keys.
  (keys.bind-as "play.pause" :editor-play-pause [:char "p" :ctrl :alt])
  (keys.bind-as "play.step" :editor-play-step [:char "n" :ctrl :alt])
  ;; R wie Neustart (Strg+R ist „Aktualisieren“, Godots F5 ist hier Strg+Eingabe: Projekt spielen).
  (keys.bind-as "play.restart" :editor-play-restart [:char "r" :ctrl :alt])
  ;; Strg+P öffnet dieselbe Suchliste wie in VS Code (Strg+O bleibt, wie in Godot und Unity).
  (keys.bind-as "file.open" :editor-open [:char "o" :ctrl] [:char "p" :ctrl])
  ;; Strg+N „Neue Szene“ wie Godot, Unity (New Scene) und Unreal (New Level); „Neue Entity“
  ;; trägt Strg+Umschalt+N (editor_scene), „In eigenem Fenster öffnen“ hat kein Kürzel mehr.
  (keys.bind-as "file.new-scene" :editor-file-new-scene [:char "n" :ctrl])
  (keys.bind-as "file.refresh" :editor-refresh [:char "r" :ctrl])
  (keys.bind-as "file.save" :editor-save [:char "s" :ctrl])
  (keys.bind-as "file.save-as" :editor-save-as [:char "s" :ctrl :shift])
  (keys.bind-as "file.close" :editor-close [:char "w" :ctrl])
  ;; Wie Godot, VS Code und die Browser (Strg+Umschalt+T). „Alle speichern“ wie Godots „Alle
  ;; Szenen speichern“ (Strg+Umschalt+Alt+S); Strg+Umschalt+S bleibt „Speichern unter“ wie in Godot und VS Code.
  (keys.bind-as "file.reopen-closed" :editor-file-reopen-closed [:char "t" :ctrl :shift])
  (keys.bind-as "file.save-all" :editor-file-save-all [:char "s" :ctrl :shift :alt])
  (keys.bind-as "edit.undo" :editor-undo [:char "z" :ctrl])
  ;; Strg+Umschalt+Z wiederholt wie in Godot und VS Code; das getippte Steuerzeichen
  ;; kommt nicht an, und `[:char "z" :ctrl]` passt wegen des Umschalters nicht (genaue Umschalter). Beide Quellen
  ;; hängen an derselben Aktion, damit die Anzeige beide nennt.
  (keys.bind-as "edit.redo" :editor-redo
                [:char "y" :ctrl] [:char "z" :ctrl :shift])
  (keys.bind-as "edit.settings" :editor-settings [:key :comma :ctrl])
  ((. (require :editor_scene_keys) :bind-keys)))

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:remember-palette remember-palette :bind-keys bind-keys :checked-command checked-command :close-palette close-palette :context context :group-index group-index :has-document? has-document? :invoke invoke :open-palette open-palette :register-commands register-commands :reset-layout reset-layout :run-command run-command :select-bottom select-bottom :toggle-bottom toggle-bottom}
