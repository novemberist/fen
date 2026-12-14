;; Drehbuch „Datei → Exportieren …“ (Gruppe editor_export) im echten Editor, Projekt ist eine Kopie von
;; examples/crystal_hunt. Der Packer ist packer.sh der Gruppe neben dem Projekt (engine.state.editor-export :tool): Er
;; ruft den echten Packer mit dem Programm des Prüflaufs, mit der Datei mode = abort spielt er zwei Schritte und wartet.
;;   Vorab    Wortlaut der Hinweise steht im Packer; Schlüssel der Schritte, Hinweise und Pfadprobleme in beiden
;;            Sprachen; der Befehl steht im Menü Datei.
;;   Erfolg   Ordner ../pkg/crystal_hunt tippen, Exportieren: Fortschritt, alle sechs Schritte fertig, Fenster
;;            „Exportiert“ mit der Paketzeile, Paket mit Marke, Argumente absolut, export-path in project.game.
;;   Fehler   Fremder Zielordner: Schritt 1 gescheitert, Meldung und Hinweis im Fenster, project.game und der Ordner
;;            unverändert; „In der Konsole zeigen“ wählt die Konsole.
;;   Abbruch  „Im Hintergrund“ nennt den Schritt in der Statuszeile, der Befehl zeigt den Fortschritt wieder,
;;            „Abbrechen“ schickt SIGTERM an die Gruppe des Packers (Marke, sein Kind endet), Ende „Abgebrochen“;
;;            Beenden während eines Exports fragt, „Weiter exportieren“ lässt ihn laufen, „Export abbrechen und
;;            beenden“ bricht ihn ab.
;;   fen --editor <kopie>/crystal_hunt --script scripts/test_editor_export.fnl --size 1280 720
(local engine (require :engine))
(local kit (require :test_editor_kit))
(local lang (require :lang))
(local export (require :editor_export))
(local export-ui (require :editor_export_ui))
(local menus (require :editor_menus))
(local k (kit.new "editor_export"))

;; Ein Export mit dem echten Packer übersetzt die Projektskripte; so lange darf er dauern.
(local EXPORT-SECONDS 45)

(fn st [] (export-ui.store))
(fn view [] (. (st) :view))
(fn workspace []
  "Das Projekt als absoluter Pfad (unter der Engine-Wurzel nennt die Engine es relativ)."
  (let [dir (engine.workspace-directory)]
    (if (= (dir:sub 1 1) "/") dir
        (let [pwd (io.popen "pwd")
              here (pwd:read "*l")]
          (pwd:close)
          (.. here "/" dir)))))
(fn base [] (string.match (workspace) "^(.*)/[^/]+$"))
(fn read-file [path]
  (let [handle (io.open path "rb")]
    (when handle (let [text (handle:read "*a")] (handle:close) text))))
(fn write-file [path text]
  (let [handle (io.open path "wb")]
    (handle:write text)
    (handle:close)))
(fn has? [text part] (not= nil (string.find (or text "") part 1 true)))
(fn dialog-text []
  "Titel und Meldung des offenen Fensters."
  (let [d (. (st) :dialog)]
    (if d (.. (or (engine.element-text d.title) "") "\n" (or d.message "")) "")))
(fn step-states []
  "Zustand der sechs Schritte im Fenster (Zeichen, das sichtbar ist)."
  (icollect [_ row (ipairs (or (?. (st) :ui :rows) []))]
    (accumulate [shown :pending kind icon (pairs row.icons)]
      (if (engine.element-hidden? icon.root) shown kind))))
(fn console-has? [part]
  (accumulate [found false _ line (ipairs (or (. (k.frame) :messages) [])) &until found]
    (has? (if (= (type line) :table) line.text (tostring line)) part)))

(fn wait-result [label]
  "Wartet an der Wanduhr auf das Ende eines Exports (Fenster im Zustand Ende)."
  (var since nil)
  (k.step (fn []
            (when (not since) (set since (engine.monotonic-ns)))
            (if (= (view) :result) true
                (> (- (engine.monotonic-ns) since) (* EXPORT-SECONDS 1e9))
                (do (k.check (.. "wartet vergeblich: " label) false) true)
                false))))

(fn open-export []
  (k.command "file.export")
  (k.wait-for "Angaben offen" (fn [] (= (view) :settings))))

(fn type-folder [text]
  "Ersetzt den Ordner im Feld der Angaben (das Feld hat beim Öffnen den Fokus): alles wählen, tippen."
  (k.input "key ctrl+a")
  (k.input (.. "type " text)))

(var manifest nil)
(var quits 0)
(local engine-quit engine.quit)

(fn child-alive? []
  "Ob das Kind des Ersatzpackers (child.pid) noch lebt; ein Zombie zählt als beendet."
  (let [pid (string.match (or (read-file (.. (base) "/child.pid")) "") "%d+")
        stat (and pid (read-file (.. "/proc/" pid "/stat")))
        letter (and stat (string.match stat "%) (%a)"))]
    (and letter (not= letter "Z"))))

(k.plan
  (fn []
    (k.wait-for "Projekt offen" (fn [] (let [f (k.frame)] (and f f.project))))
    (k.later
      (fn []
        (tset (st) :tool (.. (base) "/packer.sh"))
        (let [packer (or (read-file "tools/package_project.py") "")
              missing (icollect [_ [text] (ipairs export.HINTS)] (when (not (has? packer text)) text))]
          (k.check (.. "Wortlaut der Hinweise im Packer: " (table.concat missing ", ")) (= (length missing) 0)))
        (let [keys (icollect [_ [_ id] (ipairs export.HINTS)] (.. "app.export.hint_" id))]
          (for [index 1 export.STEPS] (table.insert keys (.. "app.export.step_" index)))
          (table.insert keys "app.export.path_newline")
          (table.insert keys "app.export.path_root")
          (each [_ code (ipairs [:de :en])]
            (let [entries (or (lang.table-of code) {})
                  missing (icollect [_ key (ipairs keys)] (when (= nil (. entries key)) key))]
              (k.check (.. "Sprache " code ": " (table.concat missing ", ")) (= (length missing) 0)))))
        (let [items (. (menus.layout) 1 :items)]
          (k.check "Exportieren im Menü Datei"
                   (accumulate [found false _ item (ipairs items)] (or found (= item "file.export")))))
        (write-file (.. (base) "/mode") "real")))
    ;; Erfolg mit dem echten Packer.
    (open-export)
    (k.later (fn [] (k.check "Vorgabe im Projekt" (has? (engine.element-text (. (st) :ui :resolved :label))
                                                         "dist/crystal_hunt"))))
    (type-folder "../pkg/crystal_hunt")
    (k.later (fn [] (k.check "aufgelöstes Ziel" (has? (engine.element-text (. (st) :ui :resolved :label))
                                                      (.. (base) "/pkg/crystal_hunt")))))
    (k.input "click \"Exportieren\"")
    (k.later (fn [] (k.check "Fortschritt gezeigt" (= (view) :progress))
               (k.check "Auftrag läuft" (export-ui.running?))))
    (wait-result "Export fertig")
    (k.later
      (fn []
        (let [result (. (st) :result)
              states (step-states)]
          (k.check "Ergebnis fertig" (= result.outcome :done))
          (k.check "sechs Schritte fertig"
                   (and (= (length states) 6) (accumulate [all true _ s (ipairs states)] (and all (= s :done)))))
          (k.check "Fenster nennt das Paket" (has? (dialog-text) (.. "Exportiert: " (base) "/pkg/crystal_hunt (")))
          (k.check "Schritte in der Konsole" (console-has? "Export: Schritt 6/6 Paket prüfen")))
        (set manifest (read-file (.. (base) "/pkg/crystal_hunt/MANIFEST.txt")))
        (k.check "Paket mit Marke" (= (string.match (or manifest "") "^[^\n]*") "Fen Package 1"))
        (k.check "Argumente: Projekt und Ziel absolut"
                 (= (read-file (.. (base) "/args.txt"))
                    (.. (workspace) "\n" (base) "/pkg/crystal_hunt\n")))
        (k.check "Ordner in project.game" (k.file-has? "project.game" "export-path = ../pkg/crystal_hunt"))
        (os.execute (.. "mkdir -p '" (base) "/foreign/crystal_hunt'"))
        (write-file (.. (base) "/foreign/crystal_hunt/notes.txt") "eigene Datei\n")))
    (k.input "click \"Schließen\"")
    (k.wait-for "Fenster zu" (fn [] (= (view) nil)))
    ;; Fehler: fremder Zielordner.
    (open-export)
    (k.later (fn [] (k.check "gemerkter Ordner im Feld"
                             (= (engine.element-text (. (st) :ui :field :field)) "../pkg/crystal_hunt"))))
    (type-folder "../foreign/crystal_hunt")
    (k.input "key return")
    (wait-result "Export gescheitert")
    (k.later
      (fn []
        (let [result (. (st) :result)
              states (step-states)
              text (dialog-text)]
          (k.check "Ergebnis gescheitert" (= result.outcome :failed))
          (k.check "Schritt 1 gescheitert" (= (. states 1) :failed))
          (k.check "Meldung des Packers" (has? text "kein eigenes Paket"))
          (k.check "Hinweis zum Ordner" (has? text (lang.t :app.export.hint_foreign)))
          (k.check "Fehler in der Konsole" (console-has? "Export: FEHLER:")))
        (k.check "project.game unverändert" (k.file-has? "project.game" "export-path = ../pkg/crystal_hunt"))
        (k.check "fremder Ordner unberührt" (= (read-file (.. (base) "/foreign/crystal_hunt/notes.txt"))
                                              "eigene Datei\n"))))
    (k.input "click \"In der Konsole zeigen\"")
    (k.wait-for "Konsole gewählt" (fn [] (and (= (view) nil) (= (. (k.frame) :settings :bottom-tab) :console))))
    ;; Abbruch eines laufenden Exports.
    (k.later (fn [] (write-file (.. (base) "/mode") "abort")))
    (open-export)
    (k.input "click \"Exportieren\"")
    (k.wait-for "Schritt 2 läuft" (fn [] (= (. (step-states) 2) :running)))
    (k.input "click \"Im Hintergrund\"")
    (k.later (fn [] (k.check "Fenster zu, Export läuft" (and (= (view) nil) (export-ui.running?)))
               (k.check "Statuszeile nennt den Schritt" (has? (. (k.frame) :message) "Export: 2/6"))))
    (k.command "file.export")
    (k.wait-for "Fortschritt wieder offen" (fn [] (= (view) :progress)))
    (k.input "click \"Abbrechen\"")
    (wait-result "Export abgebrochen")
    (k.later
      (fn []
        (k.check "Ergebnis abgebrochen" (= (. (st) :result :outcome) :cancelled))
        (k.check "Fenster sagt abgebrochen" (has? (dialog-text) (lang.t :app.export.cancelled)))
        (k.check "SIGTERM erreichte den Packer" (not= nil (read-file (.. (base) "/term.mark"))))
        (k.check "Auftragsplatz frei" (not ((. (require :editor_job_slot) :busy?))))))
    (k.wait-for "Kind des Packers beendet" (fn [] (not (child-alive?))))
    (k.input "click \"Schließen\"")
    (k.wait-for "Fenster zu" (fn [] (= (view) nil)))
    ;; Beenden während eines Exports: Rückfrage; „Weiter exportieren“ lässt ihn laufen, „Export abbrechen und beenden“
    ;; bricht ihn ab und beendet (engine.quit hier nur gezählt).
    (k.later (fn [] (os.remove (.. (base) "/term.mark"))))
    (open-export)
    (k.input "key return")
    (k.wait-for "Schritt 2 läuft" (fn [] (= (. (step-states) 2) :running)))
    (k.input "click \"Im Hintergrund\"")
    (k.later (fn [] (set engine.quit (fn [] (set quits (+ quits 1))))))
    (k.command "file.quit")
    (k.wait-for "Rückfrage beim Beenden" (fn [] (> (k.find "\"Weiter exportieren\"") 0)))
    (k.input "click \"Weiter exportieren\"")
    (k.idle 10)
    (k.later (fn [] (k.check "Weiter exportieren beendet nicht" (and (= quits 0) (export-ui.running?)))))
    (k.command "file.quit")
    (k.wait-for "Rückfrage beim Beenden" (fn [] (> (k.find "\"Export abbrechen und beenden\"") 0)))
    (k.input "click \"Export abbrechen und beenden\"")
    (k.wait-for "Export beim Beenden abgebrochen" (fn [] (not (export-ui.running?))))
    (k.later
      (fn []
        (set engine.quit engine-quit)
        (k.check "Editor beendet" (= quits 1))
        (k.check "Ergebnis abgebrochen" (= (. (st) :result :outcome) :cancelled))
        (k.check "SIGTERM erreichte den Packer" (not= nil (read-file (.. (base) "/term.mark"))))))
    (k.wait-for "Kind des Packers beendet" (fn [] (not (child-alive?))))))
