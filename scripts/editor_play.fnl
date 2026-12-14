;; Spielen im Editor. Vor dem Start speichert der Editor die schmutzigen Dokumente über die Sitzung
;; (bei fremder Änderung mit Konfliktdialog); danach startet er das Spiel des geöffneten Projekts als eigenen Prozess
;; mit eigenem Fenster (`--game <project>`, Engine-Seite in scripts/engine_process.fnl). Der Editorprozess war nie
;; im Spielzustand: Dokumente, Auswahl, Kamera und Aufteilung bleiben unverändert. Zustand und Exit-Code stehen in der
;; Statuszeile („spielt“, „beendet mit n“), Meldungen in der Konsole.
;;
;;   (local play (require :editor_play))
;;   (set f.play (play.create))
;;   (play.start f callbacks) (play.stop f callbacks)
;;   (play.step f callbacks)                    ; je Schritt; true, wenn sich der Spielzustand geändert hat
;;   (play.status-text f.play)                  ; „Spiel —“, „spielt“, „beendet mit n“, „beendet, Code unbekannt“
;;
;; Rückrufe sind Namen aus der Tabelle des aktuellen Skripts (F5): :play-log (Konsole), :play-message (Statuszeile
;; und Konsole). Der Schritt liest den Prozesszustand ohne Tabellen und ohne Closures; alles Weitere ist Ereignisarbeit.
;; Höchstens ein Kind je Editorprozess (Engine-Seite); ohne Aufruf entsteht kein Kind und ändert sich kein Bild.
;;
;; Das Spiel startet immer mit --listen <kanal> (Befehlskanal). step meldet Absturz und Ende. Rückruf
;; :play-error (rote Zeile in der Konsole).
;; Die Ausgabe des Kindes (print, Skriptfehler, Warnungen) geht über ein
;; Rohr in die Konsole (editor_play_output.fnl, Rückruf :play-output), nicht ins Terminal.
;; Pause und Einzelschritt, solange ein Spiel läuft, über den Befehlskanal des Kindes. play.toggle-pause schickt die
;; Kurzform pause oder resume, play.single-step im angehaltenen Spiel step 1 (genau ein Schritt, TICK). Der Umschalter
;; folgt sofort dem Wunsch; jede Antwort des Kanals nennt den Stand des Kindes („Schritt n, Pause“), danach richtet er
;; sich, sobald keine weitere Anfrage wartet. Eine Anfrage zur Zeit; bis das Kind lauscht (Start), wartet sie
;; höchstens CONTROL-STEPS Schritte. Beim Ende des Spiels kehrt alles in den Ausgangszustand zurück.
;;
;; Play.restart (↻ Neu starten) stoppt das laufende Spiel, wartet im Schritt auf sein Ende und startet
;; es mit denselben Angaben (Szene) neu; beendet es sich nicht binnen limits.restart-ms (Wanduhr), erzwingt der
;; Editor das Ende (SIGKILL). Das Ende durch ein Signal heißt „abgestürzt (Signal 9, SIGKILL)“ statt „beendet mit -9“.
(local engine (require :engine))
(local {: t} (require :lang))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local client (require :channel_client))
(local output (require :editor_play_output))
(local json (require :json_text))

;; So lange wartet Pause oder Einzelschritt darauf, dass das Spiel lauscht und antwortet; alle limits.status-ms gleicht
;; der Editor den Stand der Pause ab (Kurzform status). Ein Feld der Modultabelle, damit die Prüfung die Grenze kürzen
;; kann (limits).
(local limits {:control-ms 20000 :status-ms 500 :restart-ms 5000})
;; Code eines Spiels, dessen Ende die Engine nicht einsammeln konnte (PROCESS_EXIT_UNKNOWN in process_control.f90: der
;; Kern hat es eingesammelt, weil SIGCHLD ignoriert ist; `docs/intern/editor-spielen.md`, „Ignoriertes SIGCHLD“).
(local EXIT-UNKNOWN -256)

(local SIGNAL-NAMES {1 "SIGHUP" 2 "SIGINT" 3 "SIGQUIT" 4 "SIGILL" 5 "SIGTRAP" 6 "SIGABRT" 7 "SIGBUS" 8 "SIGFPE"
                     9 "SIGKILL" 10 "SIGUSR1" 11 "SIGSEGV" 12 "SIGUSR2" 13 "SIGPIPE" 14 "SIGALRM" 15 "SIGTERM"})

(fn signal-text [code]
  "Das Signal hinter einem negativen Exit-Code (SDL meldet -Signal): „9, SIGKILL“, bei unbekannter Nummer nur „n“."
  (let [number (- code)
        name (. SIGNAL-NAMES number)]
    (if name (.. (tostring number) ", " name) (tostring number))))

(fn create []
  "Zustand des Spielens in engine.state (F5): Phase, letzter Exit-Code, ein offener Konflikt beim Speichern, Kanal."
  {:phase :none :code nil :pending nil :listen nil :forced false
   :ended nil :paused false :controls [] :control nil})

(fn upgrade [play]
  "Ein älterer Stand (F5 über eine Versionsgrenze) bekommt die Felder für Pause und Einzelschritt."
  (when (and play (= play.controls nil))
    (set play.paused false)
    (set play.controls []))
  play)

(fn phase [play]
  "Aktuelle Phase: :none, :running oder :finished."
  (or (and play play.phase) :none))

(fn paused? [play]
  "Ist das laufende Spiel angehalten (Wunsch des Editors, bestätigt vom Kanal)?"
  (and play (= play.phase :running) play.paused true))

(fn status-text [play]
  "Text des Abschnitts „Spiel“ der Statuszeile; ohne Kind „Spiel —“; angehalten „angehalten“."
  (let [current (phase play)]
    (if (and (= current :running) play.paused)
        (t :app.play.status_paused)
        (= current :running)
        (t :app.play.status_running)
        (and (= current :finished) (= play.code EXIT-UNKNOWN))
        (t :app.play.status_finished_unknown)
        ;; Ein Signal als Code („beendet mit -9“) ist ein Absturz, nach einem Stopp (SIGTERM) ein Ende durch Signal.
        (and (= current :finished) (= play.ended :forced))
        (t :app.play.status_forced)
        (and (= current :finished) (= play.ended :crashed) (< (or play.code 0) 0))
        (t :app.play.status_crashed {:signal (signal-text play.code)})
        (and (= current :finished) (= play.ended :signaled) (< (or play.code 0) 0))
        (t :app.play.status_signaled {:signal (signal-text play.code)})
        (= current :finished)
        (t :app.play.status_finished {:code (tostring (or (and play play.code) "?"))})
        (t :app.play.status_none))))

(fn say [callbacks name text]
  "Ruft den benannten Rückruf des aktuellen Skripts, wenn es ihn gibt (F5)."
  (let [action (and callbacks (. callbacks name))]
    (when action (action text))))

(fn save-dirty [f callbacks]
  "Speichert alle schmutzigen Dokumente der Sitzung. Liefert true oder nil und, bei einem Konflikt, die Eintragung;
  dann ist der Konfliktdialog offen und der Start wartet, bis der Nutzer dort wählt."
  (var ok true)
  (var conflict nil)
  (when f.session
    (each [_ entry (ipairs (session-lib.entries f.session)) &until (not ok)]
      (when (session-lib.dirty? entry)
        (let [(saved result) (session-lib.save f.session entry)]
          (if saved
              (let [text (t :app.play.saved {:path (session-lib.path entry)})]
                (say callbacks :play-log text)
                (say callbacks :play-message text))
              (if (and (= (type result) :table) result.conflict)
                  (do (set ok nil)
                      (set conflict entry)
                      (say callbacks :play-log (t :app.play.conflict {:path (session-lib.path entry)}))
                      (say callbacks :play-message (t :app.play.conflict {:path (session-lib.path entry)}))
                      (when f.docs (docs-ui.open-conflict f.docs entry result callbacks)))
                  (do (set ok nil)
                      (say callbacks :play-message (tostring (or result (t :app.play.not_saved)))))))))))
  (values ok conflict))

(fn arguments [directory scene listen]
  "Argumentliste des Kindes (ohne Shell): das Projekt, mit scene dazu die Startszene (--start-scene), mit listen
  den Befehlskanal. Das Kind bekommt das Verzeichnis des Kanals unter der Schreibwurzel des Editors, nicht nur den
  Namen: Ein Projekt außerhalb des Engine-Verzeichnisses hätte sonst eine eigene Schreibwurzel (wie Godot, das dem
  Spiel die Adresse des Debuggers mitgibt)."
  (let [list (if scene ["--game" directory "--start-scene" scene] ["--game" directory])]
    (when listen
      (table.insert list "--listen")
      (table.insert list (client.directory listen)))
    list))

(fn channel-name []
  "Name des Befehlskanals des Spiels: play-<Prozessnummer des Editors>, eindeutig je Editor."
  (.. "play-" (or (client.own-pid) 0)))

;;; Pause und Einzelschritt über den Kanal des Kindes

(fn now-ms []
  "Wanduhr in Millisekunden (monoton): Zeitgrenzen gelten in echter Zeit, auch im Gleichschritt, wo Schritte schneller
  als 60 je Sekunde laufen."
  (/ (engine.monotonic-ns) 1e6))

(fn child-alive? [_play]
  "Lebt das Kind noch? Nach einem Stopp oder Absturz meldet eine offene Anfrage keinen Fehler."
  (= (engine.process-state) :running))

(fn reply-data [summary]
  "Die JSON-Zeile einer Antwort ({ok step paused scale text}) als Tabelle; nil, wenn sie nicht lesbar ist."
  (let [(ok data) (pcall json.decode (or summary ""))]
    (when (and ok (= (type data) :table)) data)))

(fn forget-channel [name force]
  "Räumt das Verzeichnis des Kanals name ab (client.directory), das der Editor für das Kind vergab (Ende des
  Spiels, Ende des Editors). Nur Dateien darin, dann das leere Verzeichnis; lauscht dort noch jemand, bleibt es (außer mit force: Ende
  des Editors, die Engine beendet das Kind gleich danach)."
  (when (and name (client.valid-name? name) (or force (not (client.listener name))))
    (let [dir (client.directory name)
          absolute (if (= (dir:sub 1 1) "/") dir (.. "/proc/self/cwd/" dir))]
      (each [_ entry (ipairs (or (engine.list-directory-absolute absolute) []))]
        (when (= entry.kind :file) (os.remove (.. dir "/" entry.name))))
      (os.remove dir))))

(fn reset-controls [play]
  "Ausgangszustand von Pause und Einzelschritt (Start, Stopp, Ende): nicht angehalten, nichts offen, kein Abgleich."
  (when (and play play.control)
    (client.cancel play.control.request))
  (when play
    (set play.paused false)
    (set play.confirmed false)
    (set play.control nil)
    (set play.status-at nil)
    (set play.controls [])))

(fn end-controls [play]
  "Beim Ende des Spiels: Ausgangszustand, und das Verzeichnis des Kanals räumt der Editor ab."
  (reset-controls play)
  (set play.stopping nil)
  (forget-channel play.listen))

(fn settle [play]
  "Ohne weitere Wünsche gilt der zuletzt bestätigte Stand des Kindes. true, wenn sich der Umschalter dabei ändert."
  (when (and (= (length play.controls) 0) (not= play.paused play.confirmed))
    (set play.paused play.confirmed)
    true))

(fn quiet? [play]
  "Keine Meldungen mehr: Stopp angefordert oder das Kind ist schon fort."
  (or play.stopping (not (child-alive? play))))

(fn step-controls [play callbacks]
  "Je Schritt: die offene Anfrage (pause, resume, step 1 oder der Abgleich status) abfragen, dann den nächsten Wunsch
  stellen, sobald das Kind lauscht; ohne Wunsch alle limits.status-ms Millisekunden den Stand abgleichen (F8/F9 im Spiel selbst). Jede
  Antwort kommt als JSON (@json) und nennt paused; ein Fehler oder die Zeitgrenze lässt den Umschalter auf den
  zuletzt bestätigten Stand fallen. true bei einer Änderung."
  (var changed false)
  (let [now (now-ms)]
    (when play.control
      (let [(ok summary text) (client.poll play.control.request)]
        (if (not= ok nil)
            (let [kind play.control.kind
                  data (reply-data summary)]
              (set play.control nil)
              (when (and data (not= data.paused nil)) (set play.confirmed (= data.paused true)))
              (when (and (not ok) (not= kind :status) (not (quiet? play)))
                (say callbacks :play-error (t :app.play.control_failed
                                                {:text (tostring (or (and data data.text) text))})))
              (when (not ok) (set play.controls []))
              (when (settle play) (set changed true)))
            (> (- now play.control.started) limits.control-ms)
            (let [kind play.control.kind]
              (client.cancel play.control.request)
              (set play.control nil)
              (set play.controls [])
              (when (and (not= kind :status) (not (quiet? play)))
                (say callbacks :play-error (t :app.play.control_timeout)))
              (when (settle play) (set changed true))))))
    (when (and (not play.control) (> (length play.controls) 0))
      (let [wish (. play.controls 1)]
        (if (and play.listen (client.listener play.listen))
            (let [(request cause) (client.ask play.listen (.. "@json\n" wish.word))]
              (table.remove play.controls 1)
              (if request
                  (set play.control {: request :started now :kind :wish})
                  (do (when (not (quiet? play))
                        (say callbacks :play-error (t :app.play.control_failed {:text (tostring cause)})))
                      (set play.controls [])
                      (when (settle play) (set changed true)))))
            (> (- now wish.started) limits.control-ms)
            ;; Das Kind lauscht nicht (Kanal besetzt, kein Skript): Wünsche verwerfen, Umschalter zurück.
            (do (set play.controls [])
                (when (not (quiet? play)) (say callbacks :play-error (t :app.play.control_timeout)))
                (when (settle play) (set changed true))))))
    ;; Abgleich: Ein Druck auf F8/F9 im Spiel selbst (oder mit Spielfokus) ändert die Pause am Editor vorbei.
    (when (and (not play.control) (= (length play.controls) 0) play.listen (not play.stopping)
               (>= now (or play.status-at 0)))
      (set play.status-at (+ now limits.status-ms))
      (when (client.listener play.listen)
        (let [request (client.ask play.listen (.. "@json\n" (tostring :status)))]
          (when request (set play.control {: request :started now :kind :status}))))))
  changed)

(fn control [f callbacks word]
  "Stellt eine Kurzform des Kanals an das laufende Spiel (pause, resume, step 1). true oder nil und die Ursache."
  (let [play (upgrade f.play)]
    (if (not (and play (= play.phase :running) (not play.stopping)))
        (values nil (t :app.play.no_game))
        (do (table.insert play.controls {: word :started (now-ms)})
            (step-controls play callbacks)
            true))))

(fn toggle-pause [f callbacks]
  "Pause umschalten (Befehl play.pause): Der Umschalter zeigt den Wunsch sofort, der Kanal bestätigt ihn."
  (let [play (upgrade f.play)
        wanted (not (paused? play))]
    (if (not (and play (= play.phase :running) (not play.stopping)))
        (values nil (t :app.play.no_game))
        (do (set play.paused wanted)
            (say callbacks :play-log (t (if wanted :app.play.paused :app.play.resumed)))
            (control f callbacks (if wanted "pause" "resume"))))))

(fn single-step [f callbacks]
  "Einzelschritt (Befehl play.step): im angehaltenen Spiel genau einen Schritt weiter (step 1)."
  (if (paused? f.play)
      (control f callbacks "step 1")
      (values nil (t :app.play.not_paused))))

(fn scriptable? [directory]
  "Hat das Projekt ein Skript (Angabe script in project.game, sonst scripts/main.fnl)? Ohne Skript lauscht das Kind
  nicht (--listen braucht eins), Pause und Einzelschritt bleiben gesperrt."
  (let [read (fn [path]
               (let [full (engine.workspace-file path)
                     handle (and full (io.open full "rb"))]
                 (when handle
                   (let [text (handle:read "*a")] (handle:close) text))))
        text (or (read "project.game") "")
        script (or (string.match text "\nscript%s*=%s*([^\r\n]-)%s*[\r\n]")
                   (string.match text "^script%s*=%s*([^\r\n]-)%s*[\r\n]")
                   (string.match text "\nscript%s*=%s*([^\r\n]-)%s*$")
                   "scripts/main.fnl")]
    (and directory (not= nil (read script)))))

(fn source-resolver []
  "Prüft Pfade von Verweisen (editor_code.resolve-source), mit Zwischenspeicher je Spiel: Fehler nennen oft dieselbe
  Datei, und jede Prüfung öffnet Dateien. Höchstens 256 Einträge, dann von vorn."
  (let [cache {}]
    (var count 0)
    (fn [path]
      (let [known (. cache path)]
        (if (not= known nil)
            (if (= known false) nil known)
            ;; Erst beim Aufruf laden: editor_code bindet über editor_markdown mittelbar dieses Modul ein.
            (let [result ((. (require :editor_code) :resolve-source) path)]
              (when (>= count 256) (each [k (pairs cache)] (tset cache k nil)) (set count 0))
              (set count (+ count 1))
              (tset cache path (if (= result nil) false result))
              result))))))

(fn launch [f callbacks]
  "Startet das Spiel des Arbeitsbereichs als Kindprozess; true bei Erfolg. Die Argumentliste ist ohne Shell. Eine
  laufende Zeitleisten-Vorschau wird vorher hergestellt (Spielen zeigt den Dateistand)."
  (when ((. (require :editor_timeline_preview) :restore-now) f)
    (let [directory (engine.workspace-directory)]
    (if (not directory)
        (do (say callbacks :play-message (t :app.play.no_project))
            nil)
        (let [(program cause) (engine.process-program)]
          (if (not program)
              (do (say callbacks :play-message (t :app.play.no_program {:cause (tostring cause)}))
                  nil)
              (let [;; Das Spiel lauscht (Pause und Einzelschritt über den Kanal).
                    listen (channel-name)
                    arguments (arguments directory f.play.scene listen)
                    (started start-cause) (engine.process-start program arguments {:output true})]
                (if (not started)
                    (do (say callbacks :play-log (t :app.play.start_failed {:cause (tostring start-cause)}))
                        (say callbacks :play-message (t :app.play.start_failed {:cause (tostring start-cause)}))
                        nil)
                    (do (set f.play.phase :running)
                        (set f.play.code nil)
                        (set f.play.pending nil)
                        (set f.play.listen listen)
                        (set f.play.forced false)
                        (set f.play.force-at nil)
                        (set f.play.ended nil)
                        (reset-controls f.play)
                        (set f.play.stopping nil)
                        ;; Pause und Einzelschritt nur mit Skript (sonst lauscht das Kind nicht).
                        (set f.play.scriptable (scriptable? directory))
                        (set f.play.output (output.create (source-resolver)))
                        ;; Die Zeile, mit der das Kind seinen Kanal meldet, ersetzt eine eigene Zeile des Editors;
                        ;; der Leser übergeht die des Kindes einmal (Anfang und Kanal).
                        (set f.play.output.quiet (.. "Kanal: lauscht unter " (client.directory listen)))
                        (say callbacks :play-log (if f.play.scene
                                                      (t :app.play.started_scene {:name (or f.project directory)
                                                                                  :scene f.play.scene})
                                                      (t :app.play.started {:name (or f.project directory)})))
                        (say callbacks :play-log (t :app.play.started_channel {:name listen}))
                        ;; Keine Meldung zum Start: Der Abschnitt Spiel sagt es schon („spielt“
                        ;; stünde zweimal, und „gespeichert …“ vor dem Start würde verdrängt).
                        true)))))))))

(fn start [f callbacks scene]
  "Spielen: schmutzige Dokumente speichern (Konfliktdialog) und das Projekt als eigenes Fenster starten. Mit scene
  (Pfad im Projekt, E21b „Diese Szene spielen“) beginnt es mit dieser Szene (--start-scene) statt der aus project.game.
  true, wenn ein Kind läuft; bei Konflikt oder Fehler nil."
  (let [play (upgrade f.play)]
    ;; Die Szene erst, wenn kein Spiel läuft: sonst nähme eine Ablehnung dem laufenden seine Szene.
    (when (and play (not play.pending) (not= play.phase :running))
      (set play.scene scene))
    (if (not play)
        nil
        (if play.pending
            (do (say callbacks :play-message (t :app.play.conflict_open))
                nil)
            (if (or (= (engine.process-state) :running) (= play.phase :running))
                (do (say callbacks :play-message (t :app.play.already_running))
                    nil)
                (let [(saved conflict) (save-dirty f callbacks)]
                  (if (not saved)
                      (do (when conflict (set play.pending conflict))
                          nil)
                      (launch f callbacks))))))))

(fn stopping [play]
  "Ein Stopp ist angefordert: Pause und Einzelschritt zurück, offene Anfragen zurückgezogen, keine Meldungen mehr."
  (when play
    (reset-controls play)
    (set play.stopping true)))

(fn stop [f callbacks]
  "Bittet das laufende Spiel zu enden (geordnet, SIGTERM). Das Ende erscheint mit dem nächsten Schritt. true, wenn
  der Stopp angefordert wurde."
  ;; Ein Stopp von Hand nimmt einen wartenden Neustart zurück (play.restart setzt ihn erst nach dem Stopp); das
  ;; Erzwingen nach limits.restart-ms (play.force-at) bleibt, damit ein Spiel, das SIGTERM ignoriert, trotzdem endet.
  (when f.play (set f.play.restart nil) (set f.play.deferred nil))
  (if (not= (engine.process-state) :running)
      (do (say callbacks :play-message (t :app.play.no_game))
          nil)
      (let [(ok cause) (engine.process-stop false)]
        (if ok
            (do (stopping f.play)
                (say callbacks :play-log (t :app.play.stop_requested))
                (say callbacks :play-message (t :app.play.stopping))
                true)
            (do (say callbacks :play-message (t :app.play.stop_failed {:cause (tostring cause)}))
                nil)))))

(fn restart [f callbacks]
  "Neu starten (Befehl play.restart, ↻ wie Godot): stoppt das laufende Spiel und startet es nach seinem Ende mit
  derselben Szene im selben Projekt; das Warten besorgt `step` (kein Blockieren). true, wenn der
  Stopp angefordert ist; sonst nil und die Ursache."
  (let [play (upgrade f.play)]
    (if (not (and play (= play.phase :running)))
        (do (say callbacks :play-message (t :app.play.no_game))
            nil)
        (or play.stopping play.restart)
        (do (say callbacks :play-message (t :app.play.stopping))
            nil)
        (if (stop f callbacks)
            (do (set play.restart {:scene play.scene})
                (set play.force-at (+ (now-ms) limits.restart-ms))
                (say callbacks :play-log (t :app.play.restart_requested))
                (say callbacks :play-message (t :app.play.restarting))
                true)
            nil))))

(fn step-restart [f callbacks]
  "Je Schritt, solange ein Neustart wartet: ist das Ende da, startet es neu. true, wenn sich der Spielzustand geändert hat."
  (let [play f.play
        wish play.restart]
    (var changed false)
    (when (and wish (not= play.phase :running))
      (set play.restart nil)
      ;; Scheitert der Start (Konflikt, Fehler), hat `start` gemeldet; ein offener Konflikt setzt ihn später fort
      ;; (play.pending, mit der Szene aus dem Zustand).
      (start f callbacks wish.scene)
      (set changed true))
    changed))

(fn step-force [play callbacks]
  "Nach limits.restart-ms ohne Ende erzwingt der Editor es im eigenen Fenster (SIGKILL), auch wenn der Neustart
  inzwischen zurückgenommen ist."
  (when (and play.force-at (= play.phase :running) (> (now-ms) play.force-at))
    (set play.force-at nil)
    (let [(ok cause) (engine.process-stop true)]
      (if ok
          (set play.forced true)
          (do (say callbacks :play-log (t :app.play.stop_failed {:cause (tostring cause)}))
              (say callbacks :play-message (t :app.play.stop_failed {:cause (tostring cause)})))))))

(fn ended-kind [code forced stopped]
  "Art des Endes: :forced (der Editor hat SIGKILL geschickt), :unknown, :signaled (SIGTERM nach angefordertem Stopp bei
  einem Spiel ohne SDL), :crashed (jedes andere Signal, auch SIGKILL von außen) oder :exited. Der Code -1 ist nicht
  sicher als SIGHUP zu lesen (SDL liefert ihn auch ohne Code): er gilt als Ende mit Code."
  (if forced :forced
      (= code EXIT-UNKNOWN) :unknown
      (and code (< code -1)) (if (and stopped (= code -15)) :signaled :crashed)
      :exited))

(fn ended-text [code kind]
  "Meldung zum Ende des Spiels: erzwungen, Code unbekannt, abgestürzt (Signal), beendet durch Signal oder
  beendet mit Code. Das Signal steht mit Namen da („Signal 9, SIGKILL“, 6a)."
  (if (= kind :forced) (t :app.play.finished_forced {:code (tostring code)})
      (= kind :unknown) (t :app.play.finished_unknown)
      (= kind :crashed) (t :app.play.crashed {:signal (signal-text code)})
      (= kind :signaled) (t :app.play.signaled {:signal (signal-text code)})
      (t :app.play.finished {:code (tostring code)})))

(fn step [f callbacks]
  "Je Schritt: einen aufgelösten Konflikt fortsetzen und das Ende des Kindes melden. Legt nichts an; true, wenn sich
  der Spielzustand geändert hat (die Anwendung baut dann das Menü neu)."
  (let [play (upgrade f.play)]
    (var changed false)
    (when play
      (when play.pending
        (let [dialog (and f.docs (. f.docs :dialog))
              open (and dialog (not dialog.closed))]
          (when (not open)
            (let [entry play.pending]
              (set play.pending nil)
              (if (session-lib.dirty? entry)
                  (do (say callbacks :play-log (t :app.play.start_aborted {:title entry.title}))
                      (say callbacks :play-message (t :app.play.start_aborted {:title entry.title}))
                      (set changed true))
                  (when (start f callbacks play.scene) (set changed true)))))))
      ;; Pause und Einzelschritt.
      (when (and (= play.phase :running) (step-controls play callbacks))
        (set changed true))
      (when (= play.phase :running)
        (when play.output (output.read play.output callbacks))
        (when (= (engine.process-state) :finished)
          (let [code (engine.process-exit-code)
                kind (ended-kind code play.forced play.stopping)]
            ;; Was das Spiel vor seinem Ende noch schrieb, steht im Rohr; vor dem Freigeben lesen.
            (when play.output (output.drain play.output callbacks))
            (engine.process-forget)
            (set play.phase :finished)
            (set play.code code)
            (set play.forced (= kind :forced))
            (set play.force-at nil)
            (set play.ended kind)
            (end-controls play)
            (let [text (ended-text code kind)]
              (say callbacks :play-log text)
              (say callbacks :play-message text))
            (set changed true))))
      (step-force play callbacks)
      (when (and play.restart (step-restart f callbacks)) (set changed true)))
    changed))

;; Endet der Editor selbst (Fenster zu, Strg+Q, Absturz des Skripts nicht), räumt ein Wächter beim Schließen des
;; Lua-Zustands das Verzeichnis seines Kanals ab; ein Kind beendet die Engine gleich danach (process_shutdown, nach
;; dem Skript).
(when (not _G.__editor-play-channel-guard)
  (let [guard (_G.newproxy true)]
    (tset (getmetatable guard) :__gc (fn [] (pcall forget-channel (channel-name) true)))
    (set _G.__editor-play-channel-guard guard)))

{: create : phase : status-text : start : stop : step : save-dirty : arguments
 : channel-name : paused? : toggle-pause : single-step : control : limits : forget-channel : restart : ended-kind}
