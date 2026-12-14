;; Teil von editor.fnl: die Rückrufe der Oberfläche (Menü, Palette, Werkzeugknopf, Teiler,
;; Fensterlagen, Dokumentband, Andocken, Projekt, Einstellungen) und ihre Anmeldung beim Laden.
;; Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local theme (require :ui_theme))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local panes-text (require :editor_panes_text))
(local code-ui (require :editor_code))
(local files-ui (require :editor_files))
(local play (require :editor_play))
(local pui (require :editor_project_ui))
(local scene-ui (require :editor_scene))
(local material-ui (require :editor_material))
(local model-ui (require :editor_model))
(local env-ui (require :editor_environment))
(local graph-ui (require :editor_animgraph))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local bar (require :editor_bar))
(local side (require :editor_side))
(local settings (require :editor_settings))
(local settings-ui (require :editor_settings_ui))
(local {:frame-state frame-state :log log :log-key log-key :set-message set-message :settings-name settings-name :callbacks callbacks :ui-size ui-size} (require :editor_app_state))
(local {:areas-context areas-context :update-status update-status} (require :editor_app_shell))
(local {:document-message document-message :open-document open-document} (require :editor_app_documents))
(local {:run-command run-command :invoke invoke :select-bottom select-bottom} (require :editor_app_commands))
(local {:split-changed split-changed :request-open request-open :open-project open-project :apply-editor-settings apply-editor-settings :register-shortcut-callbacks register-shortcut-callbacks} (require :editor_app_project))

(fn install-message-callbacks []
  "Menü, Palette, Werkzeugknopf, Teiler und Meldungen (Namen; F5 legt sie neu an)."
  (tset callbacks "command" run-command)
  (tset callbacks "menu" (fn [id _item] (invoke (frame-state) id)))
  ;; Ein aus der Palette ausgeführter Befehl steht beim nächsten Öffnen oben unter „Zuletzt benutzt“.
  (tset callbacks "palette" (fn [id _item]
                              (let [ok (invoke (frame-state) id)]
                                (when ok ((. (require :editor_app_commands) :remember-palette) id))
                                ok)))
  (tset callbacks "tool" (fn [record _action]
                               (let [f (frame-state)
                                     ;; Knöpfe im Überlauf-Popup (») sind eigene Knöpfe; ihr Befehl steht am Eintrag.
                                     id (or (and f.tool-commands (. f.tool-commands (. record :root)))
                                            (and record.item record.item.command))]
                                 (when id (invoke f id)))))
  (tset callbacks "splitter" split-changed)
  (tset callbacks "settings-save" (fn [] (settings.save (frame-state) settings-name)))
  (bar.install-callbacks callbacks)
  ((. (require :editor_distraction_free) :install-callbacks) callbacks)
  (tset callbacks "document-message" (fn [text] (document-message (frame-state) text)))
  ;; Öffnet eine Datei als Reiter (Szenendateien, Materialinspektor, Knotengruppen; derselbe Weg wie jedes Öffnen).
  (tset callbacks "document-open" (fn [path] (open-document (frame-state) path)))
  ;; Meldungen des Spielens — die Konsole bekommt jede Zeile, die Statuszeile die letzte.
  (tset callbacks "play-log" (fn [text] (log (frame-state) text)))
  ;; Fehler des Spiels rot.
  (tset callbacks "play-error" (fn [text] (log (frame-state) {:text text :fore (theme.cell-index :error)})))
  ;; Ausgabe des Spiels im eigenen Fenster mit Art, Verweis und Fortsetzung (editor_play_output).
  (tset callbacks "play-output" (fn [entry] (log (frame-state) entry)))
  ;; Umschalter „Szene | Laufend“, Wahl und Klappen im Baum der laufenden Welt.
  ((. (require :editor_running_tree) :install-callbacks) callbacks)
  (tset callbacks "play-message" (fn [text]
                                    (let [f (frame-state)]
                                      (set-message f text)
                                      (update-status f))))
  true)
(install-message-callbacks)

(fn install-window-callbacks []
  "Die Palette meldet jede Bewegung im selben Schritt (gelöste Reiter: editor_dock, dock-moved)."
  (tset callbacks "palette-moved"
        (fn [record action]
          (let [f (frame-state)
                ;; Das Popup meldet seinen eigenen Eintrag (mit :panel); die Spielwiese reicht das Suchmenü.
                entry (or (and record record.panel record) (and record record.entry))]
            (when (and entry (engine.element? entry.panel))
              (let [(x y w h) (engine.element-rect entry.panel)]
                (tset f.settings.windows :palette [x y w h])
                (when (not= action :drag) (settings.save f settings-name))))))))
(install-window-callbacks)
(docs-ui.install-callbacks callbacks)
(panes-text.install-callbacks callbacks)

;;; Skripte und Gliederung

(fn code-changed [_editor]
  "Nach jedem Tippen nur die Statuszeile (Zeile, Spalte); Reiter und Menüs folgen über die Revision der Sitzung."
  (update-status (frame-state)))

(fn code-saved [editor]
  (let [f (frame-state)]
    (document-message f (t :app.frame.saved {:path (tostring (and editor (. editor :path)))}))))

(fn code-conflict [editor entry conflict]
  (let [f (frame-state)]
    (when entry (set-message f (t :app.frame.conflict {:path (session-lib.path entry)})))
    (when (and f.docs entry) (docs-ui.open-conflict f.docs entry conflict callbacks))
    (log-key f :app.frame.conflict_saving {:path (tostring (and editor (. editor :path)))})))

(fn focus-open [_record part]
  (let [f (frame-state)
        ok (code-ui.open-part f part)]
    (when ok
      (when f.docs (docs-ui.refresh f.docs callbacks))
      (update-status f)
      (set-message f (t :app.frame.jump {:file (tostring (. part :file)) :line (tostring (. part :line))})))
    ok))

(tset callbacks (. code-ui :CHANGE-CALLBACK) code-changed)
(tset callbacks (. code-ui :SAVE-CALLBACK) code-saved)
(tset callbacks (. code-ui :CONFLICT-CALLBACK) code-conflict)
(tset callbacks (. code-ui :OPEN-CALLBACK) focus-open)
(tset callbacks (. code-ui :DEFINITION-CALLBACK)
      (fn [editor]
        ;; Code-Hilfe: F12 oder Strg+Klick auf einen Namen einer Schicht öffnet deren Quelle als Reiter.
        (let [f (frame-state)
              target (code-ui.open-definition f editor)]
          (if target
              (do (when f.docs (docs-ui.refresh f.docs callbacks))
                  (update-status f)
                  (set-message f (t :app.frame.jump {:file (tostring target.path) :line (tostring target.line)})))
              ;; Quelle nicht gefunden (etwa im Paket ohne Engine-Skripte): Meldung statt Stille
              (set-message f (t :w.code.no_definition
                                {:name (tostring (let [jump (code-ui.definition-name editor)] (or jump "?")))}))))))
(tset callbacks (. code-ui :ACTIVE-CALLBACK) (fn [] (code-ui.visible-editor (frame-state))))
;; Antwort des Dialogs „Gehe zu Zeile“ (edit.go-to-line); springt im Editor der Datei, für die
;; er geöffnet wurde (sonst im Editor von search-target). Keine Zahl: Meldung, nichts bewegt.
(tset callbacks "edit-go-to-line"
      (fn [ok text _data]
        (let [f (frame-state)
              target (and f.go-to-line-path (code-ui.editor-at f f.go-to-line-path))
              number (tonumber (string.match (or text "") "^%s*(%d+)%s*$"))]
          (set f.go-to-line-path nil)
          (when ok
            (if number
                (let [line (code-ui.go-to-line f number target)]
                  (when line
                    (update-status f)
                    (set-message f (t :app.frame.went_to_line {:line (tostring line)}))))
                (set-message f (t :app.frame.goto_line_invalid {:text (tostring text)})))))))
;; Komponentenwahl im Inspektor/Baum. Name und Quelltextsymbol öffnen die Definition im Skripteditor als
;; Reiter und zeigen die Gliederung.
(tset callbacks "scene-component-show"
      (fn [_path _key component]
        (let [f (frame-state)]
          (when (code-ui.show-component f component nil)
            (when f.docs (docs-ui.refresh f.docs callbacks))
            (update-status f)))))
(tset callbacks "component-source-open"
      (fn [_path _key component]
        (let [f (frame-state)]
          (when (code-ui.show-component f component nil)
            (when f.docs (docs-ui.refresh f.docs callbacks))
            (update-status f)
            (set-message f (t :app.frame.source {:name (tostring component)}))))))

;; Ein Dialog des Dokumentbands (Schließen mit Rückfrage, Speichern) schließt zuerst eine offene Tippgruppe: sonst
;; stünde eine Gruppe auf einem geschlossenen Dokument.
(let [wrap (fn [name before]
             (let [inner (. callbacks name)]
               (when inner
                 (tset callbacks name (fn [...] (before (frame-state)) (inner ...))))))]
  (wrap "edoc-close" code-ui.finish)
  (wrap "edoc-save" code-ui.finish)
  (wrap "edoc-discard" code-ui.finish))

(fn install-dock-callbacks []
  "Reiter lösen (Werkzeugreiter gibt es nicht); Fenster melden Bewegung und Größe."
  ;; point: Ort des Zugs aus dem Band; das neue Fenster steht dort.
  (tset callbacks "edoc-detach" (fn [id _action point] (dock.detach (frame-state) id point)))
  ;; Reitermenü „Im Projektbrowser zeigen“.
  (tset callbacks "doc-reveal"
        (fn [id _action] ((. (require :editor_app_documents) :reveal-in-browser) (frame-state) id)))
  (dock.install-callbacks callbacks))

(fn install-dock-hooks []
  "Die Wege der Anwendung für das Dock-Modul (Bauen, Melden, Speichern, Flächen)."
  (dock.install-hooks
   {:callbacks callbacks
    :frame frame-state
    :message (fn [f text] (set-message f text))
    :save (fn [f] (settings.save f settings-name))
    :update-status update-status
    :view-rect (fn [f] (let [(x y w h) (code-ui.view-rect f)] [x y w h]))
    :ensure-editor (fn [f entry x y w h] (code-ui.ensure-editor f entry x y w h))
    :editor-at (fn [f path] (code-ui.editor-at f path))
    :code-place (fn [f] (code-ui.place f))
    :scene-place (fn [f] (scene-ui.place f))
    :material-place (fn [f] (material-ui.place f))
    :open-document (fn [f path] (open-document f path))
    :refresh-docs (fn [f]
                    (when f.docs
                      (docs-ui.set-extras f.docs (dock.extras f))
                      (docs-ui.set-hidden f.docs (dock.hidden f))
                      ;; Sofort neu bauen: Ein beim Start gelöstes Dokument verschwände sonst erst im nächsten
                      ;; Schritt aus dem Band (set-hidden merkt nur vor).
                      (docs-ui.refresh f.docs callbacks)))})
  true)

(install-dock-callbacks)
(install-dock-hooks)
(fn install-project-callbacks []
  "Projekt: Elementereignisse der Oberfläche melden Pfade an die Anwendung; Umschalter Projekt/Szene."
  (pui.install-callbacks callbacks)
  (tset callbacks pui.OPEN-CALLBACK (fn [path] (open-document (frame-state) path)))
  (tset callbacks pui.SELECT-CALLBACK
        (fn [node] (set-message (frame-state) (t :app.frame.project {:name (tostring node.id)}))))
  (tset callbacks pui.MESSAGE-CALLBACK (fn [text] (document-message (frame-state) text)))
  ;; Breite des Ordnerbaums im Projektbrowser (split.projekt), beim Loslassen des Teilers geschrieben.
  (tset callbacks pui.SPLIT-SAVE-CALLBACK
        (fn [width]
          (let [f (frame-state)]
            (tset (. f.settings :splits) :project width)
            (settings.save f settings-name))))
  ;; Kacheln oder Liste im Projektbrowser, sofort gemerkt (projekt.ansicht in editor.settings).
  (tset callbacks pui.VIEW-SAVE-CALLBACK
        (fn [view]
          (let [f (frame-state)]
            (set f.settings.project-view view)
            (settings.save f settings-name))))
  (tset callbacks pui.START-REQUEST-CALLBACK (fn [path] (request-open (frame-state) path)))
  (tset callbacks "project-start-discard" (fn [ok _text path] (when ok (open-project (frame-state) path))))
  (scene-ui.install-callbacks callbacks frame-state)
  (material-ui.install-callbacks callbacks frame-state)
  ;; Feld „Elternmaterial“ im Inspektor des Materialreiters (Wahl, Öffnen).
  ((. (require :editor_material_inspector) :install-callbacks) callbacks frame-state)
  (model-ui.install-callbacks callbacks frame-state)
  (env-ui.install-callbacks callbacks frame-state)
  (graph-ui.install-callbacks callbacks frame-state)
  ;; Rückfragen (Dateien löschen und umbenennen, neue Komponentenart) und die Auswahl im Skripteditor nach dem
  ;; Anlegen einer Vorlage; sie gilt, sobald der Editor des Dokuments steht.
  (files-ui.install callbacks frame-state {:log log :message document-message :ui-size ui-size
                                          ;; Neue Dateien und (von der Startseite) neue Projekte öffnen.
                                          :open-document open-document :request-open request-open
                                          :set-message set-message})
  ;; Reiter des unteren Bereichs: Der aktive Reiter klappt den Bereich zu, der andere wechselt. Die
  ;; Reiter tragen die Rolle :tab; ihr Ereignis kommt über f.routes, also mit (Kennung Art Ziel …) — nur der Klick zählt.
  (tset callbacks "bottom-project"
        (fn [_id kind]
          (when (= kind :click)
            (let [f (frame-state)]
              (if (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :project))
                  (invoke f "view.bottom-area")
                  (select-bottom f :project))))))
  (tset callbacks "bottom-console"
        (fn [_id kind]
          (when (= kind :click)
            (let [f (frame-state)]
              (if (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :console))
                  (invoke f "view.bottom-area")
                  (select-bottom f :console))))))
  ;; Reiter „Suche“ wie die beiden anderen; Felder und Treffer von „In Dateien suchen“.
  (tset callbacks "bottom-search"
        (fn [_id kind]
          (when (= kind :click)
            (let [f (frame-state)]
              (if (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :search))
                  (invoke f "view.bottom-area")
                  (select-bottom f :search))))))
  ((. (require :editor_find_in_files) :install-callbacks) callbacks frame-state document-message)
  ;; Knöpfe von „Über den Editor“ und „Skript-Funktionen“.
  ((. (require :editor_about) :install-callbacks) callbacks frame-state document-message)
  ((. (require :editor_script_functions) :install-callbacks) callbacks frame-state document-message)
  ;; Leerzustand des linken Bereichs: die vorhandenen Befehle (Öffnen, Neue Szene).
  ;; „Szene öffnen …“ zeigt die Suchliste nur mit Szenen (wie „Szene öffnen“ in Godot).
  (tset callbacks "side-open-scene" (fn [_record _action]
                                      ((. (require :editor_quick_open) :open) (frame-state) {:scenes true})))
  ((. (require :editor_quick_open) :install-callbacks) callbacks (fn [path] (open-document (frame-state) path)))
  (tset callbacks "side-new-scene" (fn [_record _action] (invoke (frame-state) "file.new-scene")))
  ;; Einstellungsfenster. Die Feldrückrufe liegen in derselben Tabelle; „settings-apply“ baut die
  ;; Oberfläche bei Schrift-, Symbol- und Darkening-Änderungen neu.
  (tset callbacks "settings-apply"
        (fn [key value] (apply-editor-settings (frame-state) key value)))
  (tset callbacks "settings-message" (fn [text] (document-message (frame-state) text)))
  (settings-ui.install-callbacks callbacks frame-state settings-name
                                 "settings-apply" "settings-message")
  true)
(install-project-callbacks)
((. (require :editor_timeline_view) :install-callbacks) callbacks)
;; Rückfrage vor dem Beenden.
((. (require :editor_field_settle) :install)
 (fn [] ((. (require :editor_app_documents) :text-field-owns-undo?) (frame-state))))
((. (require :editor_quit) :install-callbacks) callbacks frame-state (fn [f text] (set-message f text)))
;; Nach F5 stehen die Belegungen in _G; die Rückrufe der Aktionen gehören hierher.
(register-shortcut-callbacks)

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:code-changed code-changed :code-conflict code-conflict :code-saved code-saved :focus-open focus-open :install-dock-callbacks install-dock-callbacks :install-dock-hooks install-dock-hooks :install-message-callbacks install-message-callbacks :install-project-callbacks install-project-callbacks :install-window-callbacks install-window-callbacks}
