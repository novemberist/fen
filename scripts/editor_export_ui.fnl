;; „Datei → Exportieren …“ im Editor. Ein Fenster (modaler Dialog) mit drei Zuständen: Angaben (Ordner),
;; Fortschritt (sechs Schritte des Packers mit Dauer, letzte Zeile der Ausgabe; „Im Hintergrund“ und „Abbrechen“) und
;; Ende (gescheitert mit den FEHLER-Zeilen und einem Hinweis, abgebrochen, nach der Frist beendet oder die Paketzeile).
;; Der Packer (tools/package.sh) läuft als Auftrag der Engine (job-*) neben einem Spiel; seine Ausgabe liest der Editor
;; in Stücken aus <W>tmp/export/<Name>.log und schreibt jede Zeile mit „Export:“ in die Konsole. Vorbilder: Godot
;; „Projekt → Exportieren …“, Unity „Build Profiles“, Unreal „Package Project“ (eigener Prozess, Meldung mit
;; Abbrechen). Das Deuten, Rechnen und Lesen steht ohne Engine in scripts/editor_export.fnl.
;;
;;   (export-ui.register-commands)                  ; aus editor_app_commands.register-commands (nur Entwicklungsmodus)
;;   (export-ui.handle-command f id)                ; true, wenn der Befehl hierher gehört
;;   (export-ui.install callbacks frame-state helpers) ; beim Laden (aus editor_files.install)
;;   (export-ui.step f)                             ; je Schritt: Ausgabe lesen, Ende, Frist, Abbruch
;;   (export-ui.hold-quit? f)                       ; Beenden: true, wenn erst gefragt wird
;;
;; Drehbücher setzen in engine.state.editor-export :tool (ein anderer Packer mit derselben Schnittstelle).
(local engine (require :engine))
(local {: t} (require :lang))
(local window (require :ui_widgets_window))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local theme (require :ui_theme))
(local commands (require :editor_commands))
(local session-lib (require :editor_session))
(local ps (require :editor_project_settings))
(local ask (require :editor_dialogs))
(local export (require :editor_export))

(local COMMAND "file.export")
;; Der eine Packer, vom Verzeichnis der Engine aus (Checkout oder Installation; FEN_ROOT macht es zum
;; Arbeitsverzeichnis des Editors).
(local PACKER "tools/package.sh")
;; Nur ein Checkout hat build.sh: Dort baut der Packer das Programm selbst, in einer Installation bekommt er das
;; laufende Programm (--program), denn dort gibt es nichts zu bauen.
(local CHECKOUT-MARK "build.sh")
;; Ausgabe des Packers unter der Schreibwurzel W (ohne W build/ der Engine); bleibt nach einem Fehler zum Nachlesen.
(local LOG-FOLDER (.. (or (?. package.loaded :engine_paths :root) "build/") "tmp/export"))

;; Frist für einen Export (Sekunden Wanduhr; ein Bau nach Änderungen unter src/ dauert Minuten).
(local LIMIT-SECONDS 1800)
;; Nach „Abbrechen“ (SIGTERM) so viele Sekunden, dann SIGKILL an die Gruppe.
(local GRACE-SECONDS 5)
;; Die Ausgabedatei wird alle so viele Schritte gelesen (0,1 s), nach dem Ende einmal ganz.
(local READ-EVERY 6)
;; Die Meldung „Export: 3/6 …“ in der Statuszeile verblasst nach 300 Schritten; so oft wird sie erneuert.
(local STATUS-EVERY 240)
(local BUTTON "export-button")
(local UNSAVED-BUTTON "export-unsaved-button")
;; Der eine Auftragsplatz des Editors: belegt bis zum Abholen des Ergebnisses.
(local slot (require :editor_job_slot))

(var helpers {})
(var frame-state (fn [] nil))

(fn store []
  (when (not engine.state.editor-export)
    (set engine.state.editor-export {}))
  engine.state.editor-export)

(fn now [] (/ (engine.monotonic-ns) 1e9))
(fn step-number [] (engine.raw.engine_step_number))
(fn message [f text] (helpers.message f text))
(fn ui-size [] (if helpers.ui-size (helpers.ui-size) (metrics.get :font-body)))

(fn shell-word [text]
  (.. "'" (pick-values 1 (string.gsub text "'" "'\\''")) "'"))

(fn real-path [path]
  "Der Pfad mit aufgelösten Verknüpfungen (realpath -m), sonst nil."
  (let [handle (io.popen (.. "realpath -m -- " (shell-word path) " 2>/dev/null"))
        text (and handle (handle:read "*l"))]
    (when handle (handle:close))
    (and text (not= text "") text)))

(fn exists? [path] (not= nil (os.rename path path)))

(fn parent-of [path] (or (string.match path "^(.*)/[^/]*$") "/"))

(fn stage-entries [folder]
  "Bühnen des Packers im Ordner folder (Namen); er legt sie neben dem Ziel an."
  (let [handle (io.popen (.. "ls -A " (shell-word folder) " 2>/dev/null"))
        names []]
    (when handle
      (each [line (handle:lines)] (when (export.stage-name? line) (table.insert names line)))
      (handle:close))
    names))

(fn running? []
  "Ob ein Export läuft (auch während des Abbrechens)."
  (not= nil (. (store) :job)))

;;; Fenster

(fn close-dialog []
  "Schließt das Fenster ohne Antwort (der Export läuft weiter, wenn er läuft)."
  (let [s (store)
        dialog s.dialog]
    (set s.dialog nil)
    (set s.view nil)
    (set s.ui nil)
    (when dialog
      (window.dialog-close dialog nil :close)
      (window.dialog-remove dialog))))

(fn open-dialog [f view options]
  (close-dialog)
  (let [s (store)
        size (ui-size)
        dialog (window.dialog-open {:area [f.width f.height] :title options.title :message options.message
                                    :width (* 44 size) :content-height options.content-height
                                    :font (. f.fonts :body) :size size :buttons options.buttons
                                    :on-button BUTTON})]
    (set s.dialog dialog)
    (set s.view view)
    (set s.ui {})
    dialog))

(fn project-name [f]
  (or f.project (let [dir (engine.workspace-directory)] (and dir (dir:match "([^/]+)$"))) "project"))

(fn row-height [] (metrics.get :field-height))
(fn gap [] (metrics.get :gap))

(fn label [dialog rect text role]
  (basic.label {:parent dialog.body :rect rect :text text :role (or role :body) :elide true}))

;;; Zustand Angaben

(fn path-text []
  (let [ui (. (store) :ui)]
    (or (and ui ui.field (engine.element-text ui.field.field)) "")))

(fn destination-of [f text]
  (let [s (store)]
    (export.destination s.project-dir (project-name f) text)))

(fn refresh-settings [f]
  "Der aufgelöste Ordner; ein unbrauchbarer Pfad sperrt „Exportieren“."
  (let [s (store)
        ui s.ui]
    (when (and ui ui.resolved (= s.view :settings))
      (let [text (path-text)
            problem (export.path-problem text)
            destination (and (not problem) (destination-of f text))
            problem (or problem (and destination (= destination "/") :root))]
        (basic.set-text ui.resolved
                        (if problem (t (.. "app.export.path_" problem))
                            ;; Ein absoluter Pfad steht so in project.game; das Fenster sagt es.
                            (t (if (= (string.sub (string.match text "^%s*(.-)%s*$") 1 1) "/")
                                   :app.export.destination_absolute :app.export.destination)
                               {:path (export.shown-path s.project-dir destination)})))
        (window.dialog-set-enabled s.dialog :export (not problem))))))

(fn show-settings [f]
  "Zustand Angaben: Ordner aus project.game oder der Vorgabe, darunter das aufgelöste Ziel und was das Paket braucht."
  (let [s (store)
        settings (or f.project-settings {})
        name (project-name f)
        row (row-height)
        g (gap)
        dialog (open-dialog f :settings
                            {:title (t :app.export.title {:name name})
                             :content-height (+ (* 4 row) (* 2 g))
                             :buttons [{:id :cancel :text (t :app.export.cancel) :kind :normal}
                                       {:id :export :text (t :app.export.export) :kind :primary}]})
        (x y w _) (table.unpack dialog.content-rect)
        column (* 6 (ui-size))
        rest (- w column)
        ui s.ui]
    (set s.project-dir (or (real-path (or (engine.workspace-directory) ".")) "."))
    (label dialog [x y column row] (t :app.export.folder_label))
    (set ui.field (form.text-field {:parent dialog.body :rect [(+ x column) y rest row]
                                    :text (or (. settings "export-path") "")
                                    :placeholder (t :app.export.path_placeholder {:path (.. "dist/" name)})
                                    :font (. f.fonts :body) :size (ui-size)
                                    :on-change "export-path-changed" :on-submit "export-path-submit"}))
    (form.add-root dialog.name dialog.root dialog.routes)
    ;; Das Feld hat beim Öffnen den Fokus wie in den Rückfragen des Editors; Eingabe darin exportiert.
    (engine.focus-element ui.field.field)
    ;; Zwei Zeilen hoch, umbrechend: Ein absoluter Pfad ist lang.
    (set ui.resolved (basic.label {:parent dialog.body :rect [(+ x column) (+ y row g) rest (* 2 row)]
                                   :text "" :role :dim :wrap true}))
    (set ui.hint (label dialog [(+ x column) (+ y (* 3 row) (* 2 g)) rest row] (t :app.export.hint_package) :dim))
    (refresh-settings f)
    dialog))

;;; Zustand Fortschritt und Ende

(fn step-name [index] (t (.. "app.export.step_" index)))

(fn duration-text [seconds]
  (if (not seconds) ""
      (< seconds 1) (t :app.export.under_second)
      (t :app.export.seconds {:n (string.format "%d" (math.floor seconds))})))

(fn refresh-progress []
  "Setzt Zeichen, Dauer und letzte Zeile der Schritte nach dem Stand des Laufs."
  (let [s (store)
        ui s.ui
        run (or (and s.job s.job.run) (and s.result s.result.run))]
    (when (and ui ui.rows run)
      (let [time (now)]
        (each [index row (ipairs ui.rows)]
          (let [(state duration) (export.step-state run index time)]
            (each [kind icon (pairs row.icons)]
              (engine.set-element-hidden icon.root (not= kind state)))
            (basic.set-text row.duration (duration-text duration))))
        (when ui.last
          (basic.set-text ui.last (if (and s.job s.job.stop-at) (t :app.export.stopping) (or run.last ""))))))))

(fn progress-rows [dialog last?]
  "Sechs Zeilen (Zeichen je Zustand, Nummer und Name, Dauer) und darunter die letzte Zeile der Ausgabe."
  (let [ui (. (store) :ui)
        (x y w _) (table.unpack dialog.content-rect)
        row (row-height)
        icon-size (metrics.get :icon-size)
        g (gap)
        duration-w (* 5 (ui-size))]
    (set ui.rows [])
    (for [index 1 export.STEPS]
      (let [top (+ y (* (- index 1) row))
            icon-y (+ top (math.floor (/ (- row icon-size) 2)))
            icons {}]
        (each [kind symbol (pairs {:done "checkmark" :running "arrow-right" :failed "window-close"})]
          (tset icons kind (basic.icon {:parent dialog.body :symbol symbol :size icon-size
                                        :rect [x icon-y icon-size icon-size]})))
        (label dialog [(+ x icon-size g) top (- w icon-size g duration-w) row]
               (.. index "  " (step-name index)))
        (table.insert ui.rows {: icons :duration (basic.label {:parent dialog.body :rect [(- (+ x w) duration-w) top duration-w row]
                                                                 :text "" :role :dim :align :right})})))
    ;; Die letzte Zeile der Ausgabe nur, solange der Export läuft (am Ende steht die Meldung darüber).
    (when last? (set ui.last (label dialog [x (+ y (* export.STEPS row) g) w row] "" :dim)))
    (refresh-progress)))

(fn rows-height [last?] (if last? (+ (* (+ export.STEPS 1) (row-height)) (gap)) (* export.STEPS (row-height))))

(fn show-progress [f]
  "Zustand Fortschritt: der laufende Export; „Im Hintergrund“ (Eingabe, Escape, ×) schließt nur das Fenster."
  (let [s (store)
        job s.job
        dialog (open-dialog f :progress
                            {:title (t :app.export.title {:name job.name})
                             :content-height (rows-height true)
                             :buttons [{:id :stop :text (t :app.export.stop) :kind :normal :left true}
                                       {:id :background :text (t :app.export.background) :kind :primary}]})]
    (progress-rows dialog true)
    (when job.stop-at (window.dialog-set-enabled dialog :stop false))
    dialog))

(fn code-text [code] (if code (tostring code) "?"))

(fn result-message [result]
  "Text über den Schritten am Ende: Paketzeile, Fehler samt Hinweis, Abbruch oder Frist; dazu eine liegen gebliebene
  Bühne."
  (let [run result.run
        lines (export.failure-lines run)
        hint (export.hint lines)
        stages (if (> (length result.stages) 0)
                   (.. "\n" (t :app.export.stage_left {:paths (table.concat result.stages ", ")}))
                   "")]
    (case result.outcome
      :done (if run.package
                (t :app.export.done {:path (export.shown-path result.project-dir run.package.path)
                                     :mb run.package.megabytes})
                (t :app.export.done_plain))
      :cancelled (.. (t :app.export.cancelled) stages)
      :timeout (.. (t :app.export.timeout {:n (string.format "%d" result.limit)}) stages)
      _ (.. (if (> run.current 0)
                (t :app.export.failed_step {:n run.current :name (step-name run.current)
                                            :code (code-text run.code)})
                (t :app.export.failed {:code (code-text run.code)}))
            ;; Die erste Stelle eines Übersetzerfehlers (pfad:zeile:spalte) vorn als eigener Satz.
            (let [first (. run.locations 1)]
              (if first
                  (.. "\n" (t :app.export.location {:path first.path :line first.line :column first.column
                                                    :message first.message}))
                  ""))
            "\n" (table.concat lines "\n")
            (if hint (.. "\n" (t (.. "app.export.hint_" hint))) "")
            stages))))

(fn show-result [f]
  (let [s (store)
        result s.result
        buttons (if (= result.outcome :done)
                    [{:id :close :text (t :app.export.close) :kind :primary}]
                    [{:id :console :text (t :app.export.show_console) :kind :normal :left true}
                     {:id :close :text (t :app.export.close) :kind :primary}])
        dialog (open-dialog f :result
                            {:title (t (case result.outcome
                                         :done :app.export.title_done
                                         :failed :app.export.title_failed
                                         _ :app.export.title_cancelled)
                                       {:name result.name})
                             :message (result-message result) :content-height (rows-height false) : buttons})]
    (progress-rows dialog false)
    dialog))

;;; Ablauf

(fn log-line [f line parsed]
  (let [text (t :app.export.console_line {:line line})]
    (helpers.log f (case (and parsed parsed.kind)
                     :error {: text :fore (theme.cell-index :error) :kind :error}
                     :location {: text :fore (theme.cell-index :error) :kind :error}
                     :warning {: text :fore (theme.cell-index :warning) :kind :warning}
                     _ text))))

(fn status-text [job]
  (let [run job.run]
    (if (> run.current 0)
        (t :app.export.status_step {:n run.current :total run.total :name (step-name run.current)})
        (t :app.export.status_started))))

(fn read-output [f job final?]
  "Neue Zeilen der Ausgabe: in den Lauf, in die Konsole; true, wenn es welche gab."
  (set job.read-step (step-number))
  (let [lines (export.read-lines job.reader final?)
        time (now)]
    (each [_ line (ipairs lines)]
      (let [parsed (export.feed job.run line time)]
        (when parsed (log-line f parsed.text parsed))))
    (> (length lines) 0)))

(fn settings-values []
  "Der Ordner aus dem Fenster (vor dem Entfernen seiner Elemente gelesen)."
  {:text (path-text)})

(fn start [f chosen]
  "Speichert geänderte Angaben in project.game und startet den Packer als Auftrag; das Fenster zeigt den Fortschritt."
  (let [s (store)
        f (or f (frame-state))
        text chosen.text
        destination (destination-of f text)
        name (project-name f)
        tool (or s.tool PACKER)
        folder LOG-FOLDER
        log (.. folder "/" (export.log-name name))]
    (if (or (export.path-problem text) (= destination "/")) (message f (t :app.export.path_root))
        (slot.busy?) (message f (t :app.export.job_busy))
        (do
          (os.execute (.. "mkdir -p " (shell-word folder)))
          (let [stages (stage-entries (parent-of destination))
                arguments (export.arguments {:project s.project-dir : destination
                                             :program (when (not (exists? CHECKOUT-MARK)) (engine.process-program))})
                (ok cause) (engine.job-start tool arguments log)]
            (if ok
                (do
                  (slot.claim :export)
                  (set s.result nil)
                  (set s.job {: name : destination : log : stages :reader (export.new-reader log)
                              ;; Die Angaben kommen erst nach einem Erfolg in die Projektdatei.
                              :chosen {:path text}
                              :run (export.new-run (now)) :started (now) :read-step (step-number)
                              :status-step 0 :limit LIMIT-SECONDS :project-dir s.project-dir})
                  (helpers.log f (t :app.export.started {:path (export.shown-path s.project-dir destination)}))
                  (show-progress f))
                (message f (t :app.export.not_started {:reason (tostring cause)}))))))))

(fn stop [reason]
  "Bricht den Export geordnet ab (SIGTERM an die Gruppe); nach der Gnadenfrist folgt SIGKILL (step)."
  (let [s (store)
        job s.job]
    (when (and job (slot.mine? :export) (not job.stop-at))
      (set job.stop-at (now))
      (set job.reason reason)
      (engine.job-stop false)
      (when (and s.dialog (= s.view :progress)) (window.dialog-set-enabled s.dialog :stop false))
      (refresh-progress))))

(fn remember-settings [f chosen]
  "Angaben in die Projektdatei (ein Befehl der Sitzung je Zeile, Rückgängig wie im Einstellungsfenster); nur nach einem
  erfolgreichen Export, ein gescheiterter Versuch schreibt nichts."
  (let [changes (export.setting-changes (or f.project-settings {}) chosen)]
    (when (and (> (length changes) 0) f.session)
      (let [(entry) (session-lib.open f.session "project.game" nil nil {:activate false :hidden true})]
        (when entry
          (let [clean (not (session-lib.dirty? entry))]
            (each [_ [key value] (ipairs changes)]
              (let [command (ps.replacement (session-lib.text entry) key value)]
                (when command (session-lib.run f.session entry command))))
            (set f.project-settings (ps.values-of (session-lib.text entry)))
            ;; War die Datei vorher sauber, wird sie gespeichert; sonst bleibt sie mit den Änderungen des Nutzers
            ;; ungespeichert (der Packer bekam den Ordner ohnehin als Argument).
            (when clean (session-lib.save f.session entry))))))))

(fn finish-job [f]
  "Ende des Auftrags: Rest der Ausgabe lesen, Ergebnis merken, Konsole und Statuszeile, Fenster nachziehen."
  (let [s (store)
        job s.job
        _ (read-output f job true)
        ;; Zustand, Code und Freigabe nur für den eigenen Auftrag (editor_job_slot).
        mine (slot.mine? :export)
        state (if mine (engine.job-state) :none)
        code (when (= state :finished) (engine.job-exit-code))
        _ (when (= state :finished) (engine.job-forget))
        _ (slot.release :export)
        run (export.finish job.run (if (= code -256) nil code) (now))
        outcome (if (= job.reason :deadline) :timeout
                    job.reason :cancelled
                    (export.succeeded? run) :done
                    :failed)
        stages (if job.forced
                   (let [folder (parent-of job.destination)]
                     (icollect [_ name (ipairs (export.new-entries job.stages (stage-entries folder)))]
                       (.. folder "/" name)))
                   [])
        result {: outcome : run :name job.name :stages stages :limit job.limit :project-dir job.project-dir}]
    (set s.job nil)
    (set s.result result)
    (when (= outcome :done) (remember-settings f job.chosen))
    (let [text (case outcome
                 :done (if run.package
                           (t :app.export.done {:path (export.shown-path job.project-dir run.package.path)
                                                :mb run.package.megabytes})
                           (t :app.export.done_plain))
                 :cancelled (t :app.export.cancelled)
                 :timeout (t :app.export.timeout {:n (string.format "%d" job.limit)})
                 _ (t :app.export.failed {:code (code-text run.code)}))]
      (helpers.log f (if (= outcome :done) text {: text :fore (theme.cell-index :error) :kind :error}))
      (when (> (length stages) 0)
        (helpers.log f (t :app.export.stage_left {:paths (table.concat stages ", ")})))
      (helpers.set-message f text)
      ;; Endet der Export im Hintergrund, bleibt das Ende sichtbar, bis der Nutzer es gesehen hat: Die
      ;; Statuszeile behält die Meldung (step erneuert sie), der Befehl zeigt dann das Ende statt der Angaben.
      (when (not (and s.dialog (= s.view :progress)))
        (set result.unseen text)
        (set result.status-step (step-number))))
    (when (and s.dialog (= s.view :progress)) (show-result f))
    outcome))

(fn step [f]
  "Je Schritt: Ausgabe lesen (alle READ-EVERY Schritte), Ende erkennen, Frist und Gnadenfrist, Statuszeile."
  (let [s (store)
        job s.job
        unseen (and s.result s.result.unseen)]
    ;; Ein ungesehenes Ende im Hintergrund: die Meldung erneuern, solange keine andere sie ersetzt hat.
    (when (and unseen f (= f.message unseen) (>= (- (step-number) s.result.status-step) STATUS-EVERY))
      (set s.result.status-step (step-number))
      (helpers.set-message f unseen))
    (when (and job f)
      (let [state (if (slot.mine? :export) (engine.job-state) :none)]
        (if (not= state :running)
            (finish-job f)
            (do
              (when (>= (- (step-number) job.read-step) READ-EVERY)
                (when (read-output f job false)
                  (set job.status-step 0))
                (when (and s.dialog (= s.view :progress)) (refresh-progress)))
              (let [time (now)]
                (when (and (not job.stop-at) (> (- time job.started) job.limit))
                  (stop :deadline))
                (when (and job.stop-at (not job.forced) (>= (- time job.stop-at) GRACE-SECONDS))
                  (set job.forced true)
                  (engine.job-stop true)))
              ;; Läuft der Export im Hintergrund, nennt die Statuszeile den Schritt (die Meldung verblasst sonst).
              (when (and (not s.dialog) (>= (- (step-number) job.status-step) STATUS-EVERY))
                (set job.status-step (step-number))
                (helpers.set-message f (status-text job)))))))))

;;; Rückfragen

(fn ask-unsaved [f dirty]
  (close-dialog)
  (let [s (store)]
    (set s.unsaved
         (window.dialog-open {:area [f.width f.height] :title (t :app.export.unsaved_title) :width (* 44 (ui-size))
                              :message (t :app.export.unsaved {:count (tostring (length dirty))
                                                               :names (table.concat (icollect [_ entry (ipairs dirty)]
                                                                                      (session-lib.title entry)) ", ")})
                              :size (ui-size) :font (. f.fonts :body)
                              :buttons [{:id :cancel :text (t :app.export.cancel) :kind :normal :left true}
                                        {:id :discard :text (t :app.export.without_saving) :kind :normal}
                                        {:id :save :text (t :app.export.save_all) :kind :primary}]
                              :on-button UNSAVED-BUTTON}))))

(fn open [f]
  "Datei → Exportieren …: läuft ein Export, zeigt es seinen Fortschritt; sonst erst die Rückfrage bei ungespeicherten
  Dokumenten, dann die Angaben."
  (let [s (store)
        dirty ((. (require :editor_quit) :dirty-entries) f)]
    (if s.job (show-progress f)
        (and s.result s.result.unseen) (do (set s.result.unseen nil) (show-result f))
        (slot.busy?) (message f (t :app.export.job_busy))
        (> (length dirty) 0) (ask-unsaved f dirty)
        (show-settings f))))

(fn hold-quit? [f]
  "Beenden während eines Exports: erst fragen. Nach „Abbrechen und beenden“ geht es einmal ohne Frage weiter; das Ende
  der Engine beendet den Auftrag samt Gruppe (job_shutdown: SIGTERM, dann SIGKILL)."
  (let [s (store)]
    (if s.quit-confirmed (do (set s.quit-confirmed nil) false)
        (running?)
        (do (close-dialog)
            (ask.confirm {:title (t :app.export.busy_title) :message (t :app.export.busy_quit)
                          :ok (t :app.export.stop_and_quit) :cancel (t :app.export.keep_exporting) :done "export-quit-answer"
                          :area [f.width f.height] :font (. f.fonts :body) :size (ui-size) :min-width (* 34 (ui-size))})
            true)
        false)))

;;; Befehle und Rückrufe

(fn register-commands []
  "Nur im Entwicklungsmodus und mit Packer (ein gepacktes Programm hat keinen); sonst fehlt der Befehl in Menü und
  Palette wie die Fennel-Eingabe."
  (if (and (engine.eval-available?) (exists? PACKER))
      (commands.register {:id COMMAND :label (t :app.export.cmd) :group (t :app.frame.group_file) :callback "command"
                          :order 15.5 :context {:project true}})
      (commands.unregister COMMAND)))

(fn handle-command [f id]
  (if (= id COMMAND)
      ;; Eine laufende Zeitleisten-Vorschau vorher herstellen (der Export liest den Dateistand).
      (do (when ((. (require :editor_timeline_preview) :restore-now) f) (open f))
          true)
      false))

(fn install [callbacks state given]
  (set frame-state state)
  (set helpers given)
  (tset callbacks BUTTON
        (fn [dialog id]
          (let [s (store)
                f (frame-state)
                view s.view
                chosen (when (= view :settings) (settings-values))]
            (when (= dialog s.dialog)
              (set s.dialog nil)
              (set s.view nil)
              (window.dialog-remove dialog)
              (if (and (= view :settings) (= id :export)) (start f chosen)
                  (and (= view :progress) (= id :stop)) (do (stop :user) (show-progress f))
                  (and (= view :progress) (running?)) (helpers.set-message f (status-text s.job))
                  (and (= view :result) (= id :console))
                  ((. (require :editor_app_commands) :select-bottom) f :console))))))
  (tset callbacks UNSAVED-BUTTON
        (fn [dialog id]
          (let [s (store)
                f (frame-state)]
            (set s.unsaved nil)
            (window.dialog-remove dialog)
            (if (= id :discard) (show-settings f)
                (= id :save) (if ((. (require :editor_app_documents) :save-all) f)
                                 (show-settings f)
                                 (message f (t :app.export.save_failed)))))))
  (tset callbacks "export-path-changed" (fn [_record _text] (refresh-settings (frame-state))))
  (tset callbacks "export-path-submit"
        (fn [_record _text]
          (let [s (store)]
            (when (and (= s.view :settings) s.dialog
                       (not (accumulate [off false _ b (ipairs s.dialog.buttons)] (or off (and (= b.id :export) b.disabled)))))
              (let [chosen (settings-values)]
                (close-dialog)
                (start (frame-state) chosen))))))
  (tset callbacks "export-quit-answer"
        (fn [ok _text _data]
          (when ok
            (tset (store) :quit-confirmed true)
            (stop :user)
            ((. (require :editor_quit) :request) (frame-state)))))
  true)

{: COMMAND : register-commands : handle-command : install : step : open : running? : hold-quit?
 : store : stop}
