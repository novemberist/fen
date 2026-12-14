;; Teil von editor.fnl: Dokumente und Sitzung (Öffnen, Speichern, Schließen, Rückgängig, fremde
;; Änderungen) und die Ansichten (Textvorschau). Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local panes (require :editor_panes))
(local code-ui (require :editor_code))
(local scene-ui (require :editor_scene))
(local material-ui (require :editor_material))
(local model-ui (require :editor_model))
(local env-ui (require :editor_environment))
(local graph-ui (require :editor_animgraph))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local settings (require :editor_settings))
(local {:frame-state frame-state :log log :log-key log-key :set-message set-message :ui-size ui-size :callbacks callbacks :settings-name settings-name} (require :editor_app_state))
(local {:apply-layout apply-layout :update-status update-status :place-pane place-pane :place-documents place-documents} (require :editor_app_shell))

;;; Dokumente

(fn active-entry [f]
  (and f.session (session-lib.active f.session)))

(fn band-height []
  "Höhe des Reiterbands: nur die Reiterzeile. Die Dateiangabe steht in der Statuszeile, nicht in einem
  zweiten Band."
  (metrics.get :tab-height))

(fn document-message [f text]
  (log f text)
  (set-message f text)
  (set f.revision (+ f.revision 1))
  (when f.docs (docs-ui.refresh f.docs callbacks))
  (update-status f))

(fn event-text [event]
  (let [kind (. event :kind)
        path (. event :path)]
    (if (= kind :reloaded) (t :app.frame.event_reloaded {:path path})
        (= kind :changed) (t :app.frame.event_changed {:path path})
        (= kind :missing) (t :app.frame.event_missing {:path path})
        (t :app.frame.event_failed {:path path :cause (tostring (. event :text))}))))

(fn build-documents [f]
  (let [(x y w h) (areas.pane-rect f :view)]
    (set f.doc-band (band-height))
    (place-pane f :view)
    (set f.docs (docs-ui.create {:parent (. f.pane-ids :view)
                                 :rect [(+ x frame.PANE-INSET) y
                                        (math.max 60 (- w (* 2 frame.PANE-INSET))) f.doc-band]
                                 :session f.session :routes f.routes :font (. f.fonts :body)
                                 :size (ui-size) :summary false
                                 :area [f.width f.height] :on-message "document-message"
                                 ;; Werkzeugreiter, gelöste Dokumente und das Ziehen eines Reiters aus dem Band.
                                 :extras (dock.extras f) :hidden (dock.hidden f)
                                 :on-detach "edoc-detach"
                                 ;; „Im Projektbrowser zeigen“ im Reitermenü.
                                 :on-reveal "doc-reveal"
                                 :callbacks callbacks}))
    (place-documents f)
    (scene-ui.place f)
    (material-ui.place f)
    (model-ui.place f)
    (env-ui.place f)
    (graph-ui.place f)))

(fn open-document [f path]
  "Öffnet eine Datei als Dokument (für Befehle und Drehbücher). Liefert den Eintrag oder nil. Eine `.timeline` öffnet
  der Reiter „Zeitleiste“ (versteckt in der Sitzung), nicht der Textreiter."
  (if (and (= (type path) :string) (path:find "%.timeline$"))
      ((. (require :editor_timeline_view) :open) f path)
      (if (not f.session)
          (do (document-message f (t :app.frame.no_session)) nil)
          (let [(entry cause) (session-lib.open f.session path)]
            (if entry
                (do (document-message f (if cause
                                            (t :app.frame.opened_as_text {:path (session-lib.path entry) :cause (tostring cause)})
                                            (t :app.frame.opened {:path (session-lib.path entry)})))
                    entry)
                (do (document-message f (t :app.frame.not_opened {:cause (tostring (or cause path))})) nil))))))

(fn save-entry [f entry]
  "Speichert einen Eintrag und meldet Erfolg oder Konflikt."
  (let [(ok result) (session-lib.save f.session entry)]
    (if ok
        (do (document-message f (t :app.frame.saved {:path (session-lib.path entry)}))
            ;; Eine gespeicherte Sprachdatei des Projekts gilt für die Anzeigenamen ab dem nächsten
            ;; Aufbau des Inspektors (neue Auswahl); ein offener Inspektor behält seine Felder.
            (when (: (session-lib.path entry) :match "^assets/lang/[^/]+%.lang$")
              (let [directory (engine.workspace-directory)]
                (when directory ((. (require :lang) :set-overlay) (.. directory "/assets/lang") "schema."))))
            true)
        (if (and (= (type result) :table) result.conflict)
            (do (log-key f :app.frame.conflict {:path (session-lib.path entry)})
                (set-message f (t :app.frame.conflict {:path (session-lib.path entry)}))
                (when f.docs (docs-ui.open-conflict f.docs entry result callbacks))
                false)
            (do (document-message f (tostring (or result (t :app.frame.not_saved)))) false)))))

(fn save-active [f]
  (code-ui.finish f)
  ;; Steht das Einstellungsfenster auf dem Projekt-Reiter, gilt Strg+S seiner (versteckten) Projektdatei; sonst
  ;; speicherte es den aktiven Reiter, und die Eingaben im Formular blieben ungeschrieben.
  (let [project-entry ((. (require :editor_settings_ui) :project-to-save) f)]
    (if project-entry
        (save-entry f project-entry)
        ;; Strg+S gehört mit Sitzung der Anwendung: Hat ein Skripteditor den Fokus (auch ein
        ;; als Fenster gelöster), gilt Strg+S seinem Dokument, nicht dem Reiter der Mitte.
        (let [focused (code-ui.focused-editor f)
              timeline (require :editor_timeline_view)
              timeline-entry (and (not focused) (timeline.focused-entry f))
              entry (or (and focused focused.entry (session-lib.find-entry f.session focused.entry.path))
                        (active-entry f))]
          (when focused ((. (require :ui_widgets_code) :end-run) focused))
          (if timeline-entry (save-entry f timeline-entry)
              (not entry) (do (document-message f (t :app.frame.no_active_document)) false)
              (not (save-entry f entry)) false
              (do
                ;; Im Reiter des Modells speichert Strg+S die .clips der Animationen mit. Ein Konflikt
                ;; dort hält ebenso an wie bei den Knotengruppen unten.
                (var companions-saved ((. (require :editor_model) :save-companions) f entry save-entry))
                ;; Im Reiter eines Materials die Knotengruppen seiner Ebenen (verborgene Begleiter). Bugjagd F4
                ;; Der erste Konflikt oder Fehler hält an (sein Dialog bleibt stehen, sonst ersetzte der Dialog
                ;; des nächsten Begleiters ihn), und Strg+S meldet dann keinen Erfolg.
                (each [_ other (ipairs (session-lib.companions f.session entry)) &until (not companions-saved)]
                  (when (session-lib.dirty? other)
                    (set companions-saved (save-entry f other))))
                (if (not companions-saved) false
                    focused true
                    (timeline.save-companion f entry save-entry))))))))

(fn save-all [f]
  "Speichert jedes ungespeicherte Dokument der Sitzung, auch versteckt offene
  (Einstellungsfenster, .clips des Modells), wie Godots „Alle Szenen speichern“ und VS Codes „Alle speichern“. Nur ein
  Konflikt hält an (sein Dialog erscheint, die übrigen bleiben ungespeichert); ein anderer Fehler (Schreibfehler) wird
  gezählt, und es geht weiter. Die Meldung nennt gespeicherte und gescheiterte, diese mit Namen."
  (code-ui.finish f)
  (if (not f.session)
      (document-message f (t :app.frame.no_session))
      (do
        (var saved 0)
        (var conflict nil)
        (local failed [])
        (each [_ entry (ipairs (icollect [_ e (ipairs (session-lib.entries f.session))]
                                 (when (and (session-lib.dirty? e) (not e.read-only)) e)))
               &until conflict]
          (let [(ok result) (session-lib.save f.session entry)]
            (if ok (set saved (+ saved 1))
                (and (= (type result) :table) result.conflict) (set conflict [entry result])
                (table.insert failed (session-lib.title entry)))))
        (if conflict
            (let [[entry result] conflict]
              (log-key f :app.frame.conflict {:path (session-lib.path entry)})
              (set-message f (t :app.frame.conflict {:path (session-lib.path entry)}))
              (when f.docs (docs-ui.open-conflict f.docs entry result callbacks)))
            (> (length failed) 0)
            (document-message f (t :app.frame.saved_some {:n saved :m (length failed)
                                                           :names (table.concat failed ", ")}))
            (document-message f (t :app.frame.saved_all {:n saved})))
        (and (not conflict) (= (length failed) 0)))))

(fn reveal-in-browser [f path]
  "Wählt die Datei im Projektbrowser (Ordner im Baum, Datei rechts, ins Bild gerollt) und
  öffnet dafür den unteren Bereich mit dem Reiter Projekt, wie Godots „Im Dateisystem anzeigen“."
  (let [commands-part (require :editor_app_commands)]
    (commands-part.select-bottom f :project)
    (when f.tree ((. (require :editor_project_ui) :show-entry) f.tree path))
    (set-message f (t :app.frame.revealed {:path path}))
    (set f.revision (+ f.revision 1))))

(fn close-active-with [f entry]
  (code-ui.finish f)
  ;; Schließen bei offenem Farbwähler wirkt wie OK (vor der Frage nach ungespeicherten Änderungen).
  (when f.session (session-lib.settle f.session :close))
  (if (and f.docs entry)
      (docs-ui.request-close f.docs entry callbacks)
      (document-message f (t :app.frame.no_active_document))))

(fn close-active [f]
  (close-active-with f (active-entry f)))

(fn close-all-documents [f]
  (code-ui.finish f)
  (if (not f.session)
      (document-message f (t :app.frame.no_session))
      ;; Genau die jetzt offenen Dokumente: Das Schließen kann zwei Schritte warten (editor_field_settle).
      (let [only (collect [_ entry (ipairs (session-lib.entries f.session))] (values entry true))]
      ((. (require :editor_field_settle) :after)
       (fn []
         (let [dirty (session-lib.close-all f.session only)]
           (document-message f (if (> dirty 0)
                                   (t :app.frame.dirty_remain {:n dirty})
                                   (t :app.frame.all_closed)))))))))

(fn inside? [element root]
  "Ob element in root liegt (oder root selbst ist); nil bei ungültigen Kennungen."
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn text-field-focused? [f]
  "Ob ein bearbeitbares Textfeld des Hauptfensters den Fokus hat (Suchfeld, Inspektor, Umbenennen in der Zeile,
  Filter). Der Stand von ui_text wird im Schritt vor den Kürzeln geführt, deshalb genügt der Vergleich mit dem
  Fokusziel. Felder eigener Fenster (Einstellungen, Dialoge, Paletten) zählen nicht: Dort reicht das Kürzel der Wurzel
  ohnehin nicht hin (modal: der Fokusstapel endet am Dialog), und ihr Weg zum Rückgängig ist die editorweite Liste
  (etwa `app.undo` im Einstellungsfenster)."
  (let [state (. engine.state :ui-text)]
    (and state state.active (engine.element? state.active)
         (= state.active (engine.focused-element))
         (inside? state.active f.root))))

(fn text-field-owns-undo? [f]
  "Ob Strg+Z und Strg+Y dem fokussierten Textfeld gehören: nur, solange es seit dem Fokus (oder seit der letzten
  Eingabe) etwas Eigenes zurückzunehmen hat (ui_text.own-history?). Ein unverändertes Feld reicht die Taste an die
  Geschichte des Dokuments weiter (Godots LineEdit nimmt die Taste dagegen immer selbst). Hat man getippt, nimmt die
  erste Taste das Getippte, die nächste den Schritt des Dokuments.
  Ausnahme: Die Felder der Such- und Ersatzleiste eines Skripteditors behalten die Taste immer (wie VS Code und Godot;
  sonst nähme das unveränderte Suchfeld den Text des Skripts zurück, oft außerhalb des Bilds)."
  (and (text-field-focused? f)
       (or ((. (require :ui_text) :own-history?) (. engine.state :ui-text :active))
           (and (code-ui.field-editor f) true))))

(local SETTLE-STEPS 4)

(fn note-passed-undo [f]
  "Strg+Z/Strg+Y kam aus einem unveränderten Feld: Feld, Text, Marke und Ort im Inspektor merken, damit
  settle-undo-field das Feld nach einem Neubau wiederfindet und einen geänderten Wert ganz markiert."
  (set f.undo-field
       (when (text-field-focused? f)
         (let [id (. engine.state :ui-text :active)
               (head anchor) ((. (require :ui_text) :selection-of) id)]
           {:id id :text (or (engine.element-text id) "") :head head :anchor anchor
            :place ((. (require :ui_widgets_editor) :field-place) id)
            :until (+ (engine.raw.engine_step_number) SETTLE-STEPS)}))))

(fn settle-undo-field [f]
  "Je Schritt nach einem weitergereichten Rückgängig: Hat das Rückgängig den Inspektor neu gebaut (gleiches Dokument,
  gleiche Einheit), bekommt dasselbe Feld im neuen den Fokus, mit der Marke von vorher. Zeigt das Feld jetzt einen
  anderen Text (das Rückgängig traf genau seine Eigenschaft), steht der neue Wert ganz markiert darin; sonst bleiben
  Text, Marke und Auswahl. Den Stand beim Fokus führen die Setzer des Formulars nach. Tippt der Nutzer,
  ist das Feld fort (Entity entfernt, Wahl gewechselt) oder vergehen SETTLE-STEPS Schritte, vergisst der Editor es."
  (let [mark f.undo-field
        ui-text (require :ui_text)
        step (engine.raw.engine_step_number)]
    (when mark
      (when (and (not (engine.element? mark.id)) mark.place)
        (let [again ((. (require :ui_widgets_editor) :field-at) mark.place)]
          (when again
            (engine.focus-element again)
            (set mark.id again)
            ;; Die frühere Marke gilt im neuen Feld (ui_text merkt sie bis zum Annehmen vor).
            (when (and mark.head (= (or (engine.element-text again) "") mark.text))
              (ui-text.select-range again mark.head mark.anchor)))))
      (if (or (not (engine.element? mark.id)) (not= (engine.focused-element) mark.id) (> step mark.until)
              (ui-text.own-history? mark.id))
          (set f.undo-field nil)
          (let [text (or (engine.element-text mark.id) "")]
            (when (not= text mark.text)
              (set f.undo-field nil)
              (ui-text.select-range mark.id (length text) 0)))))))

(fn undo-active [f]
  "Rückgängig: im fokussierten Skripteditor (oder aus einem Feld seiner Leiste) nur dessen Text,
  sonst die editorweite Geschichte (Dateianlagen, Szene). Hat ein Textfeld des Hauptfensters Getipptes
  zurückzunehmen, ist der Befehl gesperrt (`text-field-owns-undo?` im Kontext, `editor_app_commands.fnl`) und erreicht
  diese Funktion nicht über Taste, Menü oder Leiste; ein Skript, das sie ausdrücklich ruft (`app.undo`), nimmt weiter
  die Geschichte."
  (code-ui.finish f)
  (note-passed-undo f)
  (let [(focused ok action) (code-ui.undo-focused f)]
    (if focused
        (document-message f (if ok
                                (t :app.frame.undone {:what (or (session-lib.describe-action action) "")})
                                (tostring action)))
        ;; Zeigt der Materialreiter die Ebene einer Knotengruppe, gilt Strg+Z dem Dokument dieser Ebene (die
        ;; editorweite Liste zieht später nach, wie nach dem lokalen Rückgängig eines Skripteditors).
        (let [level (material-ui.level-entry f)
              (units action) (if level (session-lib.undo-document f.session level.doc) (session-lib.undo f.session))]
          (if units
              (document-message f (t :app.frame.undone {:what (or (session-lib.describe-action action) "")}))
              (document-message f (tostring (or action (t :app.frame.nothing_to_undo)))))))))

(fn redo-active [f]
  "Wiederholen: wie `undo-active` in die andere Richtung (das Feld selbst kennt kein Wiederholen)."
  (code-ui.finish f)
  (note-passed-undo f)
  (let [(focused ok action) (code-ui.redo-focused f)]
    (if focused
        (document-message f (if ok
                                (t :app.frame.redone {:what (or (session-lib.describe-action action) "")})
                                (tostring action)))
        (let [level (material-ui.level-entry f)
              (units action) (if level (session-lib.redo-document f.session level.doc) (session-lib.redo f.session))]
          (if units
              (document-message f (t :app.frame.redone {:what (or (session-lib.describe-action action) "")}))
              (document-message f (tostring (or action (t :app.frame.nothing_to_redo)))))))))

(fn drop-closed-selection [f]
  "Gehört die gemeinsame Auswahl (`editor_panes`) zu einem Dokument, das nicht mehr offen ist, fällt sie (sonst
  stünde nach „Alle schließen“ „Auswahl kiste“ weiter in der Statuszeile, und Kennung kopieren und der Export
  `selection` nennten die Entity eines geschlossenen Dokuments). Läuft nur, wenn sich die Sitzung geändert hat."
  (let [sel (panes.selection)
        path (and sel (sel:match "^(.-)#"))]
    (when (and path (not (session-lib.find-entry f.session path)))
      (panes.set-selection nil))))

(fn sync-documents [f]
  "Prüft fremde Änderungen, verteilt ihre Ereignisse und merkt, wenn sich Reiter oder Zustände geändert haben."
  (when f.session
    ;; Nach F5 gehören die Abfragen dem neu geladenen Skript (keine alten Funktionen im Zustand behalten).
    (set f.session.info engine.file-info)
    (set f.session.resolve engine.workspace-file)
    (session-lib.poll f.session)
    ;; Zuletzt geöffnete Dateien und geschlossene Reiter (nur bei geänderter Sitzung).
    ((. (require :editor_recent) :observe) f settings-name)
    (let [events (session-lib.take-events f.session)]
      (when events
        (each [_ event (ipairs events)] (document-message f (event-text event)))))
    (let [s f.session
          active (session-lib.active s)
          ;; Die gezeigte Ebene einer Knotengruppe steht in der Statuszeile (Pfad, ungespeichert).
          level (material-ui.level-entry f)
          state (+ (* 7 (session-lib.revision s))
                   (if (and active (session-lib.dirty? active)) 1 0)
                   (if level (* 17 (+ 1 (length level.path) (if (session-lib.dirty? level) 1000 0))) 0)
                   (* 11 (session-lib.undo-depth s))
                   (* 13 (session-lib.redo-depth s)))]
      (when (not= state f.doc-state)
        (set f.doc-state state)
        (set f.revision (+ f.revision 1))
        (drop-closed-selection f)
        (update-status f))))
  f)

;;; Ansichten

(fn document-text [path]
  "Text einer Quelle für die Ansichten: das offene Dokument (auch ungespeichert) gewinnt gegen die Platte."
  (let [f (frame-state)
        entry (and f.session path (session-lib.find-entry f.session path))
        text (and entry (session-lib.text entry))]
    (or text
        (let [file (and path (engine.workspace-file path))]
          (and file (settings.read-file file))))))

(fn default-selection [f]
  "Ohne Auswahl die erste Form des aktiven Dokuments."
  (let [entry (active-entry f)]
    (and entry (.. (session-lib.path entry) "#form"))))

(fn publish-panes [f]
  "Meldet Quelle, Stand und Auswahl an die Ansichten; nur bei Änderung (keine Tabelle je Schritt)."
  (let [entry (active-entry f)
        path (and entry (session-lib.path entry))
        revision (and f.session (session-lib.revision f.session))]
    (when (panes.publish path revision document-text)
      (update-status f))))

(fn toggle-text-pane [f]
  "Öffnet oder schließt die Textvorschau (Menüeintrag Ansicht → Textvorschau). Sie teilt den Seitenteiler mit
  dem Inspektor; geschlossen füllt der Inspektor die rechte Spalte, geöffnet steht die Vorschau darunter."
  (if (areas.pane-open? f)
      (do
        (panes.remove f.pane)
        (set f.pane nil)
        (set f.pane-open false)
        (apply-layout f)
        (when (. f.placeholders :inspector) (engine.focus-element (. f.placeholders :inspector)))
        (set-message f (t :app.frame.text_preview_closed)))
      (do
        (let [fallback (default-selection f)]
          (when (and (not (panes.selection)) fallback) (panes.set-selection fallback)))
        (set f.pane-open true)
        (apply-layout f)
        (let [record (panes.create :text {:parent (. f.pane-ids :preview) :rect (areas.pane-area f)
                                          :font (. f.fonts :body) :size (ui-size)})]
          (set f.pane record)
          (panes.focus record)
          (set-message f (if (panes.selection) (t :app.frame.text_preview_open)
                           (t :app.frame.text_preview_open_empty))))))
  (set f.revision (+ f.revision 1))
  (publish-panes f)
  (update-status f))

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:save-all save-all :reveal-in-browser reveal-in-browser :active-entry active-entry :band-height band-height :build-documents build-documents :close-active close-active :close-active-with close-active-with :close-all-documents close-all-documents :default-selection default-selection :document-message document-message :document-text document-text :event-text event-text :open-document open-document :publish-panes publish-panes :redo-active redo-active :save-active save-active :sync-documents sync-documents :text-field-focused? text-field-focused? :text-field-owns-undo? text-field-owns-undo? :settle-undo-field settle-undo-field :toggle-text-pane toggle-text-pane :undo-active undo-active}
