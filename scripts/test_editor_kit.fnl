;; Hilfe für Drehbücher des Editors: lädt den Editor (editor.fnl), führt eine Liste von Schritten aus, Eingaben über
;; die Kurzformen des Befehlskanals (scripts/channel_control.fnl: click, key, type, drag …), Befehle des Registers,
;; Prüfungen, und schreibt am Ende eine Zeile mit dem Ergebnis; danach beendet es das Programm.
;;   fen --editor <projekt> --script scripts/test_editor_<name>.fnl --size 1280 720 --frames 600
;;
;;   (local kit (require :test_editor_kit))
;;   (local k (kit.new "editor_frame"))         ; Name der Ergebniszeile
;;   (k.plan (fn []                              ; nach dem init des Editors einmal gerufen
;;     (k.wait-for "Projekt offen" (fn [] (k.frame)))
;;     (k.input "click #file")                  ; Kurzform des Kanals; scheitert sie, zählt das als Fehler
;;     (k.command "file.save")             ; Befehl des Registers (wie „run“)
;;     (k.later (fn [] (k.check "Baum" (> (k.find "\"Spieler\"") 0))))   ; Elemente zählen wie „find“
;;     (k.later (fn [] (k.check "gespeichert" (k.file-has? "scenes/a.scene" "name"))))
;;     (k.idle 10)))
;;
;; Ergebniszeile: „<name>: alle <n> Prüfungen bestanden“ oder „<name>: <f> Fehler von <n> Prüfungen“. Jeder Schritt
;; wartet höchstens WAIT-LIMIT Schritte und WAIT-SECONDS Sekunden, je nachdem, was später kommt (danach ein Fehler).
(local engine (require :engine))

;; Ein Schritt wartet höchstens so viele Schritte der Spiellogik und zugleich höchstens so viele Sekunden echter Zeit
;; (ohne Fenster laufen Schritte schneller als 60 je Sekunde; ein Kindprozess braucht echte Zeit).
(local WAIT-LIMIT 180)
(local WAIT-SECONDS 10)

(fn new [name]
  (let [k {:name name :checks 0 :failures 0 :tick 0 :steps [] :waited 0}
        _ (require :editor)
        control (require :channel_control)
        editor-init _G.init
        editor-update _G.update]
    (fn k.check [label condition]
      (set k.checks (+ k.checks 1))
      (when (not condition)
        (set k.failures (+ k.failures 1))
        (print (.. name ": FEHLER (Schritt " k.tick "): " label)))
      condition)
    (fn k.step [action] (table.insert k.steps action))
    (fn k.later [action] (k.step (fn [] (action) true)))
    (fn k.idle [n] (for [_ 1 (or n 1)] (k.step (fn [] true))))
    (fn k.wait-for [label condition]
      (k.step (fn [] (if (condition) true
                         (and (> k.waited WAIT-LIMIT) (> (- (engine.monotonic-ns) k.since) (* WAIT-SECONDS 1e9)))
                         (do (k.check (.. "wartet vergeblich: " label) false) true)
                         false))))
    (fn k.input [line]
      "Eine Kurzform des Kanals (etwa „click #name“, „key ctrl+s“, „type Text“); wartet, bis sie fertig ist."
      (var job nil)
      (k.step (fn []
                (if (not job)
                    (let [(word rest) (line:match "^%s*(%S+)%s*(.-)%s*$")
                          (handled ok text new-job) (control.short word rest {:channel true})]
                      (if (not (and handled ok))
                          (do (k.check (.. line ": " (tostring text)) false) true)
                          (not new-job)
                          true
                          (do (set job new-job) false)))
                    (let [(finished ok text) (job.tick)]
                      (if finished
                          (do (k.check (.. line ": " (tostring text)) ok) true)
                          false))))))
    (fn k.find [query]
      "Zahl der Elemente, auf die die Suche des Kanals passt (#name, \"Text\", Text, role:, kind:)."
      (let [(handled ok _text _job data) (control.short "find" query {:channel true})]
        (or (and handled ok data data.count) 0)))
    (fn k.ask [line]
      "Eine Kurzform ohne Eingaben (find, commands …) sofort: ok, Text, Daten."
      (let [(word rest) (line:match "^%s*(%S+)%s*(.-)%s*$")
            (handled ok text _job data) (control.short word rest {:channel true})]
        (values (and handled ok) text data)))
    (fn k.command [id] (k.input (.. "run " id)))
    (fn k.frame [] ((. (require :editor) :frame)))
    (fn k.file-text [path]
      "Inhalt einer Datei des offenen Projekts oder nil."
      (let [file (io.open (.. (engine.workspace-directory) "/" path) "rb")]
        (when file (let [text (file:read "*a")] (file:close) text))))
    (fn k.file-has? [path part]
      (not= nil (string.find (or (k.file-text path) "") part 1 true)))
    (fn k.plan [build] (set k.build build))
    (var done nil)
    (fn _G.init [...]
      (when editor-init (editor-init ...))
      (when k.build (k.build)))
    (fn _G.update [dt time]
      (set k.tick (+ k.tick 1))
      (when (and (> k.tick 3) (not done))
        (let [step (. k.steps 1)]
          (if (not step)
              (do (set done k.tick)
                  (print (if (= k.failures 0)
                             (.. name ": alle " k.checks " Prüfungen bestanden")
                             (.. name ": " k.failures " Fehler von " k.checks " Prüfungen"))))
              (do (when (= k.waited 0) (set k.since (engine.monotonic-ns)))
                  (if (= (step) false)
                      (set k.waited (+ k.waited 1))
                      (do (set k.waited 0) (table.remove k.steps 1)))))))
      (when (and done (> k.tick (+ done 2))) (engine.quit))
      (when editor-update (editor-update dt time)))
    k))

{: new}
