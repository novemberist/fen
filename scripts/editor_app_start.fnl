;; Teil von editor.fnl: init (Thema, Sitzung, Rahmen, Startseite, Menüzustände) und update (Schritt
;; des Editors). Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local theme (require :ui_theme))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local actions (require :actions))
(local session-lib (require :editor_session))
(local panes (require :editor_panes))
(local code-ui (require :editor_code))
(local files-ui (require :editor_files))
(local play (require :editor_play))
(local project (require :editor_project))
(local pui (require :editor_project_ui))
(local scene-ui (require :editor_scene))
(local material-ui (require :editor_material))
(local model-ui (require :editor_model))
(local env-ui (require :editor_environment))
(local graph-ui (require :editor_animgraph))
(local md-ui (require :editor_markdown))
(local timeline-ui (require :editor_timeline_view))
(local material-thumbnails (require :editor_material_thumbnails))
(local material-parts (require :editor_material_parts))
(local dock (require :editor_dock))
(local bar (require :editor_bar))
(local side (require :editor_side))
(local settings (require :editor_settings))
(local settings-ui (require :editor_settings_ui))
(local quit (require :editor_quit))
(local {:frame-state frame-state :log-key log-key :set-message set-message :settings-name settings-name :read-project-settings read-project-settings :fade-message fade-message :theme-name theme-name :theme-options theme-options :callbacks callbacks} (require :editor_app_state))
(local {:step-faults step-faults :sync-area sync-area :update-status update-status :place-bottom-tabs place-bottom-tabs} (require :editor_app_shell))
(local console-marks (require :editor_console_marks))
(local {:open-document open-document :build-documents build-documents :sync-documents sync-documents :publish-panes publish-panes :settle-undo-field settle-undo-field} (require :editor_app_documents))
(local {:register-commands register-commands :bind-keys bind-keys :context context :invoke invoke} (require :editor_app_commands))
(local {:build build :build-project build-project :refresh-menu refresh-menu} (require :editor_app_project))

(fn init []
    (engine.set-environment-value :sky :on false)
    (engine.set-environment-value :background :color 0.02 0.03 0.05)
    (engine.set-ui-scale 1)
    (engine.set-ui-units :dp)
    ;; Das Foto der Pipette des Farbwählers (eigener Name, nicht der der Widget-Prüfung).
    (set engine.state.pipette-photo "editor/pipette.png")
    (actions.respect-ui true)
    ;; Der Schließwunsch des Hauptfensters fragt bei ungespeicherten Dokumenten nach (editor_quit.fnl).
    (quit.install nil)
    (let [f (frame-state)
          directory (engine.workspace-directory)]
      (set f.project-settings (read-project-settings))
      (set f.project (and directory (project.project-name directory)))
      ;; Anzeigenamen der Spielkomponenten (`schema.<Art>.<feld>.choice.<value>` und andere
      ;; `schema.`-Schlüssel) aus der Sprachdatei des Projekts, ohne Pflicht.
      ((. (require :lang) :set-overlay) (and directory (.. directory "/assets/lang")) "schema.")
      (set f.start-scene (and directory (. f.project-settings :start-scene)))
      (set f.recent (pui.read-recent settings-name))
      (set f.messages [])
      (set f.session (session-lib.create {:resolve engine.workspace-file :info engine.file-info
                                          :formats {".scene" :scene ".material" :material ".nodegroup" :nodegroup ".model" :model ".clips" :clips
                                                    ".timeline" :timeline} :interval 30
                                          :project directory
                                          ;; Ein anderer Befehl am Dokument schließt einen offenen Farbwähler
                                          ;; vorher wie OK, Strg+Z wie Abbrechen.
                                          :before-change (fn [kind]
                                                           ((. (require :ui_widgets_editor) :settle-pickers)
                                                            (= kind :undo)))}))
      (settings.load f settings-name)
      ;; Sprache der Oberfläche: in Prüfläufen Deutsch, sonst die Einstellung, ohne sie Deutsch (lang.preferred).
      (let [lang (require :lang)
            (ok why) (lang.use (lang.preferred f.settings.editor.language))]
        (when (not ok) (print (.. "Sprache: " why " (es gilt Deutsch)")) (lang.use "de")))
      ;; Thema, Maße und Schriften aus den Editor-Einstellungen (Vorgabe dunkel, Schrift 14, Symbol 16,
      ;; Darkening-Dosis 0,25 wie das Thema).
      (set f.fonts (theme.use (theme-name f) (theme-options f)))
      ((. (require :editor_symbol_colors) :install) f)
      (table.insert f.messages (if directory {:key :app.frame.project :args {:name directory}}
                                    {:key :app.frame.no_project_open}))
      (register-commands)
      ;; Der Befehlskanal (Kurzformen commands, run) fragt und führt über dieselben Wege wie die Menüleiste.
      (commands.set-host {:context (fn [] (context (frame-state))) :invoke (fn [id] (invoke (frame-state) id))
                          :shortcut keys.display-text})
      (bind-keys)
      ;; Eigene Belegungen aus editor.settings über die Vorgaben (vor dem Bau der Menüs).
      ((. (require :editor_settings_shortcuts) :apply-settings) f)
      (build f)
      (scene-ui.build f)
      (scene-ui.install-callbacks callbacks frame-state)
      (material-ui.install-callbacks callbacks frame-state)
      (model-ui.install-callbacks callbacks frame-state)
      (env-ui.install-callbacks callbacks frame-state)
      (graph-ui.install-callbacks callbacks frame-state)
      (md-ui.install-callbacks callbacks frame-state)
      ;; Die Startszene wird vor der Reiterleiste geöffnet, damit deren erster Bau alle Reiter kennt und im
      ;; ersten Schritt nicht neu gebaut wird (sonst ginge ein Ziehen am Reiter aus Bild 1 verloren).
      (when (and f.session f.start-scene)
        (open-document f f.start-scene))
      (build-documents f)
      (code-ui.build f callbacks)
      (build-project f)
      (when directory
        (set f.recent (pui.remember settings-name f.recent directory)))
      (scene-ui.sync f)
      (material-ui.sync f)
      (step-faults f)
      (model-ui.sync f)
      (env-ui.sync f)
      (graph-ui.sync f)
      (md-ui.sync f)
      ;; Gelöste Reiter und angedockte Werkzeuge aus der Einstellungsdatei.
      (dock.install f)
      (side.apply f)
      ;; Start im ablenkungsfreien Modus: die Bereiche ohne gespeicherten Zustand (Gliederung) wieder schließen.
      ((. (require :editor_distraction_free) :enforce) f
       (fn [_ id] ((. (require :editor_app_commands) :run-command) id)))
      ;; Den Stand der Dokumente einmal übernehmen, damit der erste Schritt die Menüzustände nicht neu baut (und
      ;; ein im Startfall geöffnetes Menü nicht gleich wieder schließt).
      (sync-documents f)
      (code-ui.step f)
      (refresh-menu f)
      (log-key f :app.frame.ready_log)
      (set-message f (t :app.frame.ready))
      (update-status f)
      (engine.ui-layout)))

(fn update [dt _time]
    (let [f (frame-state)]
      (when (fade-message f) (update-status f))
      ;; Punkt am Reiter Konsole setzen oder, sobald die Konsole zu sehen ist, löschen.
      (when (console-marks.step f) (place-bottom-tabs f))
      ((. (require :editor_field_settle) :step))
      (quit.step f)
      (sync-area f)
      (bar.step f)
      (sync-documents f)
      (settings-ui.step f)
      ;; Ein Wechsel des gezeigten Skripteditors ändert die Zeile/Spalte in der Statuszeile (sonst nur beim Tippen).
      (when (code-ui.step f) (update-status f))
      (files-ui.step f)
      ;; Zeitleistenreiter — neuen Dokumentstand hineinreichen, Vorschau mit der Zeit des Bildes führen
      ;; (eine Uhr), Ablegen aus dem Baum hervorheben.
      (timeline-ui.step f dt)
      ;; In Dateien suchen über mehrere Schritte.
      ((. (require :editor_find_in_files) :step) f)
      ;; Suchen, Wählen und Einfügen in der Liste der Skript-Funktionen.
      ((. (require :editor_script_functions) :step) f)
      ;; Spielzustand abfragen und ein Ende melden; ein Wechsel baut die Menüzustände neu.
      (when (play.step f callbacks) (set f.revision (+ f.revision 1)))
      ;; Zuerst abbauen: Die Bühne stellt den Weltstand zurück, bevor eine Szene ihren eigenen setzt.
      (material-ui.leave f)
      (model-ui.leave f)
      (env-ui.leave f)
      (graph-ui.leave f)
      (md-ui.leave f)
      (scene-ui.sync f)
      (material-ui.sync f)
      (step-faults f)
      (model-ui.sync f)
      (env-ui.sync f)
      (graph-ui.sync f)
      (md-ui.sync f)
      ;; Reiterliste und mittleren Inhalt nachführen.
      (dock.sync f)
      (side.apply f)
      (refresh-menu f)
      ;; Bedarf der Kleinbilder aus dem Projekt-Dock, fertige Bilder an ihre Kachel (vor dem Kern); der Kern
      ;; backt nebenher. Das Ablegen eines Zugs aus dem Dock auf Teile läuft nach ui.step, im Schritt des Loslassens
      ;; (`tiles.finished-drag`).
      ((. (require :editor_material_dock) :step) f)
      (material-thumbnails.step f)
      (ui.step callbacks)
      (material-parts.step f)
      (scene-ui.step f)
      (material-ui.step f)
      (model-ui.step f)
      (env-ui.step f)
      (graph-ui.step f)
      (md-ui.step f)
      ;; Laufende Welt im Szenenbaum (nach den Bereichen, die sie verdeckt).
      ((. (require :editor_running_tree) :step) f)
      ;; Ein aus einem unveränderten Feld weitergereichtes Rückgängig: den neuen Wert im Feld ganz markieren.
      (settle-undo-field f)
      ;; Die Ansichten hören erst nach dem Schritt: Ein Klick im Bereich darf die Auswahl noch setzen.
      (panes.step (engine.raw.engine_step_number))
      (publish-panes f)))

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:init init :update update}
