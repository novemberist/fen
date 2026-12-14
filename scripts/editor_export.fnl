;; „Datei → Exportieren …“ ohne Engine. Deutet die Zeilen des Packers (tools/package_project.py: „Schritt n/6 Name“,
;; „FEHLER: …“, „WARNUNG: …“, „Teil Name Bytes“, „Paket: Ziel (MB MB), Start mit …“), führt den Stand eines Laufs
;; (Schritte mit Dauer, Fehler, letzte Zeile), liest neue Zeilen der Ausgabedatei ab einer gemerkten Stelle, rechnet
;; Ziel und Argumente aus den Angaben des Fensters und nennt zu bekannten Fehlern einen Hinweis. Das Fenster
;; (scripts/editor_export_ui.fnl) zeigt nur, was hier steht; Texte für Nutzer liefert es selbst über Schlüssel (hier
;; stehen nur Kennungen).
;;
;;   (local export (require :editor_export))
;;   (export.parse-line "Schritt 3/6 Skripte")          ; {:kind :step :index 3 :total 6 :name "Skripte"}
;;   (local run (export.new-run now))                    ; now in Sekunden (Wanduhr des Aufrufers)
;;   (export.feed run line now)                          ; eine Zeile der Ausgabe
;;   (export.finish run code now)                        ; Ende mit Code
;;   (export.step-state run 2 now)                       ; :done/:running/:failed/:pending und Dauer
;;   (local reader (export.new-reader "build/tmp/export/x.log"))
;;   (export.read-lines reader)                          ; neue, vollständige Zeilen seit dem letzten Aufruf
;;   (export.destination project-dir name text)          ; absoluter Zielordner
;;   (export.arguments {:project :destination :program}) ; Argumente für tools/package.sh

(local STEPS 6)
;; So viele Fehlerzeilen nennt das Fenster (sonst die letzten Zeilen der Ausgabe).
(local FAILURE-LINES 5)
;; So viele Zeilen der Ausgabe merkt ein Lauf (für die letzten Zeilen bei einem Fehler ohne FEHLER-Zeile).
(local KEPT-LINES 40)

;;; Zeilen des Packers

(fn trim [text] (or (string.match (or text "") "^%s*(.-)%s*$") ""))

(fn parse-line [line]
  "Deutet eine Zeile der Ausgabe; nil für eine leere Zeile, sonst eine Tabelle mit :kind (:step, :error, :warning,
  :location, :part, :package, :other) und :text (die Zeile ohne Zeilenende, Farbfolgen des Terminals und Leerraum
  außen). :location ist die Zeile eines Übersetzers mit Ort, pfad:zeile:spalte: Meldung (:path :line :column
  :message); der Packer gibt sie bei einem gescheiterten Bau einzeln aus."
  (let [text (trim (-> (or line "") (string.gsub "\27%[[%d;?]*%a" "") (string.gsub "\r$" "")))]
    (when (> (length text) 0)
      (let [(index total name) (string.match text "^Schritt (%d+)/(%d+) (.+)$")]
        (if index
            {:kind :step :index (tonumber index) :total (tonumber total) :name name : text}
            (string.match text "^FEHLER:")
            {:kind :error :message (trim (string.sub text 8)) : text}
            (string.match text "^WARNUNG:")
            {:kind :warning :message (trim (string.sub text 9)) : text}
            (let [(path size) (string.match text "^Paket: (.*) %(([%d,]+) MB%), Start mit %1/start%.sh$")
                  (file row column message) (string.match text "^([^%s:]+):(%d+):(%d+): (.*)$")]
              (if file
                  {:kind :location :path file :line (tonumber row) :column (tonumber column) : message : text}
                  path
                  {:kind :package : path :megabytes size : text}
                  (let [(part bytes) (string.match text "^Teil (.+) (%d+)$")]
                    (if part
                        {:kind :part :name part :bytes (tonumber bytes) : text}
                        {:kind :other : text})))))))))

;;; Stand eines Laufs

(fn new-run [now]
  "Ein neuer Lauf, begonnen zur Zeit now (Sekunden)."
  {:started now :finished nil :code nil :current 0 :total STEPS :steps [] :errors [] :warnings [] :locations [] :parts []
   :package nil :lines [] :last nil})

(fn step-entry [run index]
  (when (not (. run.steps index))
    (tset run.steps index {:index index :name nil :started nil :ended nil}))
  (. run.steps index))

(fn feed [run line now]
  "Nimmt eine Zeile der Ausgabe auf; liefert die gedeutete Zeile oder nil (leer). Ein neuer Schritt beendet den
  vorigen; die Dauer zählt ab der Zeile des Schritts."
  (let [parsed (parse-line line)]
    (when parsed
      (table.insert run.lines parsed.text)
      (when (> (length run.lines) KEPT-LINES) (table.remove run.lines 1))
      (set run.last parsed.text)
      (case parsed.kind
        :step (do
                (when (> run.current 0)
                  (let [previous (step-entry run run.current)]
                    (when (not previous.ended) (set previous.ended now))))
                (set run.total (math.max 1 parsed.total))
                (set run.current parsed.index)
                (let [entry (step-entry run parsed.index)]
                  (set entry.name parsed.name)
                  (set entry.started now)
                  (set entry.ended nil)))
        :error (table.insert run.errors parsed.message)
        :warning (table.insert run.warnings parsed.message)
        :location (table.insert run.locations parsed)
        :part (table.insert run.parts {:name parsed.name :bytes parsed.bytes})
        :package (set run.package {:path parsed.path :megabytes parsed.megabytes})))
    parsed))

(fn finish [run code now]
  "Ende des Laufs mit dem Code des Packers (nil: unbekannt). Bei Erfolg gilt der letzte Schritt als fertig."
  (set run.finished now)
  (set run.code code)
  (when (> run.current 0)
    (let [entry (step-entry run run.current)]
      (when (not entry.ended) (set entry.ended now))))
  run)

(fn succeeded? [run] (and run.finished (= run.code 0) true))

(fn step-state [run index now]
  "(values zustand dauer) eines Schritts: :done (fertig), :running (läuft), :failed (in ihm endete der Lauf ohne
  Erfolg), :pending (noch nicht begonnen) und die Dauer in Sekunden (nil, solange nicht begonnen)."
  (let [entry (. run.steps index)
        started (and entry entry.started)]
    (if (not started) (values :pending nil)
        (let [ended (or entry.ended (and (not run.finished) now) run.finished now)
              duration (math.max 0 (- ended started))]
          (if (and run.finished (= index run.current) (not (succeeded? run))) (values :failed duration)
              (and (= index run.current) (not run.finished)) (values :running duration)
              (values :done duration))))))

(fn failure-lines [run]
  "Was das Fenster bei einem Fehler zeigt: die Zeilen mit FEHLER: (ohne Vorsatz, höchstens fünf, die ersten), sonst
  die letzten fünf Zeilen der Ausgabe."
  (if (> (length run.errors) 0)
      (icollect [index message (ipairs run.errors) &until (> index FAILURE-LINES)] message)
      (let [count (length run.lines)
            from (math.max 1 (+ (- count FAILURE-LINES) 1))]
        (fcollect [index from count] (. run.lines index)))))

;; Bekannte Ursachen (Teiltext einer Fehlerzeile → Kennung des Hinweises); die erste passende gilt. Die Texte stehen
;; im Packer (tools/package_project.py); das Drehbuch test_editor_export prüft, dass jeder dort noch vorkommt.
(local HINTS
  [["kein eigenes Paket" :foreign] ["keine gültige Paketmarke" :foreign] ["Ziel ist ein Symlink" :foreign] ; lang-ok (Wortlaut des Packers)
   ["Paket eines anderen Projekts" :foreign] ; lang-ok (Wortlaut des Packers)
   ["Ziel überlappt" :overlap] ; lang-ok (Wortlaut des Packers)
   ["vorhandenes Paket ist schreibgeschützt" :writable] ; lang-ok (Wortlaut des Packers)
   ["Zielordner ist nicht beschreibbar" :writable] ["kein Ordner; anderen Zielordner" :writable] ; lang-ok (Wortlaut des Packers)
   ["Ordner lässt sich nicht anlegen" :writable] ; lang-ok (Wortlaut des Packers)
   ["zu wenig freier Platz" :space]]) ; lang-ok (Wortlaut des Packers)

(fn hint [lines]
  "Kennung eines Hinweises zu den Fehlerzeilen (:foreign, :overlap, :writable, :space) oder nil."
  (var found nil)
  (each [_ line (ipairs (or lines [])) &until found]
    (each [_ pair (ipairs HINTS) &until found]
      (when (string.find line (. pair 1) 1 true) (set found (. pair 2)))))
  found)

;;; Ausgabedatei lesen

(fn new-reader [path]
  "Liest die Ausgabedatei des Auftrags in Stücken: Jeder Aufruf von read-lines liefert nur die neuen, vollständigen
  Zeilen (ab der gemerkten Stelle); ein angefangener Rest wartet auf sein Zeilenende."
  {: path :offset 0 :rest ""})

(fn read-lines [reader final?]
  "Neue Zeilen seit dem letzten Aufruf; mit final? auch ein Rest ohne Zeilenende (Ende des Auftrags). Fehlt die
  Datei, eine leere Liste. Ist sie kürzer als die gemerkte Stelle (neu angelegt), liest es von vorn."
  (let [lines []
        handle (io.open reader.path "rb")]
    (when handle
      (let [size (handle:seek "end")]
        (when (< size reader.offset)
          (set reader.offset 0)
          (set reader.rest ""))
        (handle:seek "set" reader.offset)
        (let [chunk (or (handle:read "*a") "")]
          (set reader.offset (+ reader.offset (length chunk)))
          (set reader.rest (.. reader.rest chunk))))
      (handle:close))
    (var start 1)
    (var done false)
    (while (not done)
      (let [newline (string.find reader.rest "\n" start true)]
        (if newline
            (do (table.insert lines (string.sub reader.rest start (- newline 1)))
                (set start (+ newline 1)))
            (set done true))))
    (set reader.rest (string.sub reader.rest start))
    (when (and final? (> (length reader.rest) 0))
      (table.insert lines reader.rest)
      (set reader.rest ""))
    lines))

;;; Ziel und Argumente

(fn normalize [path]
  "Ein absoluter Pfad ohne „.“, „..“, doppelte und schließende Schrägstriche; „..“ über der Wurzel bleibt an ihr."
  (let [parts []]
    (each [part (string.gmatch path "[^/]+")]
      (if (= part ".") nil
          (= part "..") (when (> (length parts) 0) (table.remove parts))
          (table.insert parts part)))
    (.. "/" (table.concat parts "/"))))

(fn absolute? [path] (= (string.sub path 1 1) "/"))

(fn path-problem [text]
  "Kennung eines Problems des getippten Zielordners oder nil: :newline (Zeilenumbruch, geht nicht als Argument),
  :root (eine absolute Angabe der Wurzel des Dateisystems; relative rechnet destination ab dem Projekt)."
  (let [text (trim text)]
    (if (string.find text "[\n\r]") :newline
        (and (absolute? text) (= (normalize text) "/")) :root
        nil)))

(fn destination [project-dir name text]
  "Absoluter Zielordner wie der Packer ihn nimmt: ohne Angabe dist/<Name> im Projekt, eine relative Angabe ab dem
  Projekt, eine absolute wie sie ist."
  (let [text (trim text)]
    (if (= text "") (normalize (.. project-dir "/dist/" name))
        (absolute? text) (normalize text)
        (normalize (.. project-dir "/" text)))))

(fn shown-path [project-dir path]
  "Der Zielordner für die Anzeige: relativ zum Projekt, wenn er darunter liegt, sonst absolut."
  (let [root (.. (normalize project-dir) "/")]
    (if (= (string.sub path 1 (length root)) root) (string.sub path (+ (length root) 1)) path)))

(fn arguments [options]
  "Argumente für tools/package.sh: Projekt und Zielordner, beide absolut; mit :program dazu --program (ein fertiges
  Programm statt des Baus)."
  (if options.program
      [options.project options.destination "--program" options.program]
      [options.project options.destination]))

(fn setting-changes [current chosen]
  "Was die Projektdatei nach den Angaben des Fensters bekommt: Liste [Schlüssel Wert] (leerer Wert nimmt die Zeile
  heraus). current sind die Werte der Datei, chosen {:path}; unverändertes bleibt, wie es steht."
  (let [changes []
        path (trim chosen.path)
        old-path (trim (. current "export-path"))]
    (when (not= path old-path) (table.insert changes ["export-path" path]))
    changes))

(fn new-entries [before after]
  "Namen, die in after stehen und in before nicht (Bühnen des Packers, die ein hartes Ende liegen ließ)."
  (let [seen {}]
    (each [_ name (ipairs (or before []))] (tset seen name true))
    (icollect [_ name (ipairs (or after []))] (when (not (. seen name)) name))))

(fn stage-name? [name]
  "Ob ein Eintrag neben dem Ziel eine Bühne des Packers ist (.package-project.*)."
  (not= nil (string.match (or name "") "^%.package%-project%.")))

(fn log-name [name]
  "Dateiname der Ausgabe unter tmp/export/: der Projektname mit _ statt anderer Zeichen."
  (.. (pick-values 1 (string.gsub (or name "project") "[^%w%-_]" "_")) ".log"))

{: STEPS : HINTS : parse-line : new-run : feed : finish : succeeded? : step-state : failure-lines : hint
 : new-reader : read-lines : normalize : path-problem : destination : shown-path : arguments : setting-changes
 : new-entries : stage-name? : log-name}
