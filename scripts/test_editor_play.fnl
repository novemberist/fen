;; Drehbuch Spielen, Konsole, Einstellungen: „Spielen“ startet das Projekt als Kindprozess mit eigenem Fenster, „Stopp“
;; beendet es (der Editor meldet das Ende, kein Kind bleibt); was das Spiel ausgibt, steht mit Art und Verweis in der
;; Konsole (die Gruppe hängt dafür zwei print an das Skript der Kopie); Pause und Einzelschritt gehen über den Kanal,
;; auch mit eigener Schreibwurzel des Editors (die Gruppe setzt FEN_WRITE_DIR, das Kind erbt es nicht); die Fennel-Zeile der Konsole wertet aus; die Wahl des
;; unteren Reiters steht danach in den Einstellungen. Ergebniszeile wie scripts/test_editor_kit.fnl.
;;   fen --editor <kopie von examples/crystal_hunt> --script scripts/test_editor_play.fnl --size 1280 720
(local engine (require :engine))
(local kit (require :test_editor_kit))
(local client (require :channel_client))
(local json (require :json_text))
(local k (kit.new "editor_play"))

(fn play [] (. (k.frame) :play))
(fn settings-text []
  (let [path (. (k.frame) :settings-path)
        file (and path (io.open path "rb"))]
    (when file (let [text (file:read "*a")] (file:close) text))))

(fn console-has? [text]
  "Ob eine Zeile der Konsole genau text ist."
  (let [console (. (k.frame) :console)]
    (accumulate [found false _ line (ipairs (or (and console console.lines) [])) &until found]
      (= line.text text))))

(fn output-line [text]
  "Die Zeile der Ausgabe des Spiels (Vorsatz „Spiel: “) mit genau diesem Text (Tabelle mit :kind und :link) oder nil."
  (accumulate [found nil _ line (ipairs (or (. (k.frame) :messages) [])) &until found]
    (when (and (= (type line) :table) (= line.text text)) line)))

(var status nil)
(var request nil)

(fn ask-status []
  "Fragt den Kanal des Kindes nach dem Stand; die Antwort ({:step :paused …}) steht danach in status."
  (k.later (fn [] (set status nil) (set request (client.ask (. (play) :listen) "@json\nstatus"))))
  (k.wait-for "Antwort des Kanals"
              (fn [] (let [(ok summary) (client.poll request)]
                       (when (not= ok nil)
                         (let [(read data) (pcall json.decode (or summary ""))]
                           (set status (if (and read (= (type data) :table)) data {}))))
                       (not= status nil)))))

(fn settled? []
  "Keine Anfrage des Editors offen und keine wartet."
  (let [p (play)] (and (= p.control nil) (= (length p.controls) 0))))

(k.plan
  (fn []
    (k.wait-for "Szene offen" (fn [] (let [f (k.frame)] (and f f.scene f.scene.path))))
    (k.command "scene.play")
    (k.wait-for "Spiel läuft" (fn [] (= (. (play) :phase) :running)))
    (k.later (fn [] (k.check "Kind lebt" (= (engine.process-state) :running))))
    (k.wait-for "Kind lauscht am Kanal des Editors" (fn [] (client.listener (. (play) :listen))))
    (k.command "play.pause")
    (k.wait-for "Pause bestätigt" (fn [] (and (settled?) (. (play) :confirmed))))
    (ask-status)
    (var before nil)
    (k.later (fn [] (set before status.step)
               (k.check "Spiel angehalten" (and (= status.paused true) (= (type before) :number)))))
    (k.command "play.step")
    (k.wait-for "Einzelschritt erledigt" settled?)
    (ask-status)
    (k.later (fn [] (k.check "Einzelschritt geht genau einen Schritt" (and before (= status.step (+ before 1))))))
    (k.command "play.pause")
    (k.wait-for "Pause aufgehoben" (fn [] (and (settled?) (not (. (play) :confirmed)))))
    (k.idle 30)
    (k.command "scene.stop")
    (k.wait-for "Spiel beendet" (fn [] (= (. (play) :phase) :finished)))
    (k.later (fn []
               (k.check "Ende ohne Absturz" (not= (. (play) :ended) :crashed))
               (k.check "kein Kind mehr" (not= (engine.process-state) :running))
               (let [line (output-line "Spiel: Spielausgabe: Probe")]
                 (k.check "Ausgabe des Spiels in der Konsole" (and line (= line.kind :message))))
               (let [line (output-line (.. "Spiel: Warnung: Probe in " (engine.workspace-directory)
                                           "/scripts/crystal_hunt.fnl:1"))]
                 (k.check "Warnung des Spiels mit Verweis"
                          (and line (= line.kind :warning) line.link (= line.link.path "scripts/crystal_hunt.fnl")
                               (= line.link.line 1))))))
    ;; Konsole: Fennel-Zeile.
    (k.command "view.repl")
    (k.idle 3)
    (k.input "type (+ 40 2)")
    (k.input "key enter")
    (k.idle 3)
    (k.later (fn [] (k.check "Konsole zeigt das Ergebnis" (console-has? "42"))))
    ;; Einstellungen: der untere Reiter steht in der Datei.
    (k.wait-for "Einstellungen nennen den Reiter Konsole"
                (fn [] (not= nil (string.find (or (settings-text) "") "console" 1 true))))
    (k.command "edit.settings")
    (k.idle 5)
    (k.later (fn [] (k.check "Einstellungsfenster offen" (> (k.find "\"Einstellungen\"") 0))))
    (k.input "key escape")
    (k.idle 3)))
