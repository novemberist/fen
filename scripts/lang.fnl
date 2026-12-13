;; Sprachen: Texttabellen für Oberflächen (Editor, Widgetschicht, Spiele und Anwendungen).
;;
;;   (local lang (require :lang))
;;   (lang.t :menu.datei)                          ; "Datei" (oder "File")
;;   (lang.t :status.zeilen {:n 12 :name "a.fnl"}) ; "12 Zeilen in a.fnl", Platzhalter {name}
;;   (lang.use "en")                               ; Sprache wählen (true oder nil und Grund)
;;   (lang.available)                              ; [{:code "de" :name "Deutsch"} {:code "en" :name "English"} …]
;;
;; Eine Tabelle je Sprache ist eine Textdatei `assets/lang/<code>.lang` (andere Endungen liest der Leser nicht): Zeilen
;; `schlüssel = Text`, Kommentare mit `#` am Zeilenanfang, Leerzeilen; Zeilenende LF, CR LF oder CR allein, höchstens
;; LIMIT-BYTES (16 MiB) je Datei, die Laufzeit wächst linear mit der Größe. Ein Schlüssel besteht aus Buchstaben, Ziffern, `.`, `-` und `_`. Der Text läuft bis
;; zum Zeilenende (Leerraum außen fällt weg; in Anführungszeichen bleibt er); `\n`, `\t`, `\\` und `\"` sind
;; Escape-Folgen. `{name}` ist ein Platzhalter für `(lang.t schlüssel {:name wert})`. Der Schlüssel `language.name`
;; trägt den Namen der Sprache in ihr selbst; nur Dateien mit diesem Schlüssel erscheinen in der Auswahl.
;;
;; Suchfolge: Jede Sprache ist die Summe ihrer Dateien, die späteren überschreiben einzelne Schlüssel: erst die Datei
;; der Engine (`assets/lang/<code>.lang` im Projektverzeichnis), dann die des laufenden Spiels oder der Anwendung
;; (`<Spielverzeichnis>/assets/lang/<code>.lang`). Eine neue Sprache ist eine neue Datei, in der Engine, im Spiel oder in
;; beiden. Fehlt ein Schlüssel in der gewählten Sprache, gilt der deutsche Text; fehlt er auch dort, steht der Schlüssel
;; selbst da. Jeder fehlende Schlüssel wird einmal gemeldet (`lang.missing` führt die Liste). Ohne Wahl gilt Deutsch.
;;
;; Läuft ohne Engine (LuaJIT allein): Der Zugriff auf Dateien steht in `lang.configure`; die Vorgabe nimmt `io.open`
;; und, wenn das Modul `engine` schon geladen ist, dessen Spielverzeichnis. Zustand in `_G.__engine-lang` (F5-fest).

(local {: switch?} (require :switches))
(local FALLBACK "de")
(local NAME-KEY "language.name")
;; Größte Tabelle in Bytes (eigene Grenze; die Tabellen der Engine haben rund 100 KB). Eine größere Datei gilt nicht und
;; wird mit Grund gemeldet.
(local LIMIT-BYTES (* 16 1024 1024))

(fn new-state []
  {:code FALLBACK :tables {} :table nil :fallback nil :reported {} :missing [] :revision 0 :hooks {}})

(when (not _G.__engine-lang) (set _G.__engine-lang (new-state)))
(local S _G.__engine-lang)
(when (not S.hooks) (set S.hooks {}))

;;; Format

(fn unescape [text]
  (let [(result _count) (text:gsub "\\(.)" (fn [c] (case c "n" "\n" "t" "\t" "\\" "\\" "\"" "\"" _ (.. "\\" c))))]
    result))

(fn space? [byte] (or (= byte 32) (and (>= byte 9) (<= byte 13))))

(fn trim [text]
  "Ohne Leerraum außen, in linearer Zeit: Das Muster ^%s*(.-)%s*$ prüft nach jedem Zeichen die ganze folgende
  Leerraumstrecke und bräuchte für eine 4-MB-Zeile mit tiefer Einrückung rund 40 s."
  (let [first (text:find "%S")]
    (if (not first)
        ""
        (do
          (var last (length text))
          (while (space? (text:byte last)) (set last (- last 1)))
          (text:sub first last)))))

(fn parse-line [line number name result order errors lines]
  (let [line (if (= number 1) (pick-values 1 (line:gsub "^\239\187\191" "")) line)
        body (trim line)]
    (when (and (not= body "") (not= (body:sub 1 1) "#"))
      ;; Schlüssel bis zum ersten =, Text danach; beide ohne Leerraum außen (linear, ohne Muster mit Rückschritten).
      (let [equals (body:find "=" 1 true)
            key (and equals (trim (body:sub 1 (- equals 1))))
            value (and equals (trim (body:sub (+ equals 1))))]
        (if (or (= key nil) (not (key:match "^[%w_.%-]+$")))
            (table.insert errors (.. name ":" number ": keine Zeile „schlüssel = Text“"))
            (. result key)
            (table.insert errors (.. name ":" number ": Schlüssel " key " steht schon in Zeile " (. lines key)))
            (let [quoted (value:match "^\"(.*)\"$")
                  value (unescape (or quoted value))]
              (tset result key value)
              (tset lines key number)
              (table.insert order key)))))))

(fn parse [text name]
  "Liest eine Tabelle. Liefert {Schlüssel → Text}, die Schlüssel in Dateifolge, eine Liste von Fehlern
  „datei:zeile: Grund“ (verdorbene Zeilen werden übergangen, doppelte Schlüssel gelten mit dem ersten Wert) und
  {Schlüssel → Zeile}. Zeilenende ist LF, CR LF oder CR allein; ein Text über LIMIT-BYTES gilt nicht (ein Fehler)."
  (let [result {} order [] errors [] lines {}
        text (or text "")
        size (length text)]
    (if (> size LIMIT-BYTES)
        (table.insert errors (.. name ": größer als " LIMIT-BYTES " Bytes; die Tabelle gilt nicht"))
        (do
          (var at 1)
          (var number 0)
          (while (<= at size)
            (let [ending (text:find "[\r\n]" at)
                  stop (if ending (- ending 1) size)
                  following (if (not ending) (+ size 1)
                                (and (= (text:byte ending) 13) (= (text:byte (+ ending 1)) 10)) (+ ending 2)
                                (+ ending 1))]
              (set number (+ number 1))
              (parse-line (text:sub at stop) number name result order errors lines)
              (set at following)))))
    (values result order errors lines)))

(fn read-table [text name]
  "Liest eine Tabelle im Format der Sprachen aus einem Text: dieselben Regeln wie die Tabellen der Oberfläche.
  Liefert Werte, Schlüssel in Dateifolge, Fehler und Zeilen."
  (parse text name))

;;; Dateien und Schichten

(fn engine-module []
  (let [engine (. package.loaded :engine)]
    (when (= (type engine) :table) engine)))

(fn read-file [path]
  "Der Text einer Tabelle oder nil. Gelesen wird höchstens ein Byte über der Grenze: parse meldet die zu große Datei,
  ohne dass sie ganz im Speicher liegt."
  (let [hook S.hooks.read]
    (if hook (hook path)
        (let [file (io.open path "rb")]
          (when file
            (let [text (or (file:read (+ LIMIT-BYTES 1)) "")] (file:close) text))))))

(fn exists? [path]
  (let [file (io.open path "rb")]
    (when file (file:close) true)))

(fn engine-file [code]
  "Die Tabelle der Engine: relativ zum Projektverzeichnis; die Prüfungen ohne Engine laufen in build/scripts."
  (let [direct (.. "assets/lang/" code ".lang")
        from-scripts (.. "../../assets/lang/" code ".lang")]
    (if (and (not (exists? direct)) (exists? from-scripts)) from-scripts direct)))

(fn layer-paths [code]
  "Die Dateien einer Sprache in der Suchfolge: Engine, dann Spiel oder Anwendung."
  (if S.hooks.layers
      (S.hooks.layers code)
      (let [paths [(engine-file code)]
            engine (engine-module)
            game (and engine engine.game-directory (engine.game-directory))]
        (when (and game (not= game "")) (table.insert paths (.. game "/assets/lang/" code ".lang")))
        paths)))

(local REPORTED-ERRORS 10)

(fn report-errors [errors path]
  "Druckt die ersten REPORTED-ERRORS Fehler einer Datei und danach eine Sammelzeile (Ausgabe eines Laufs)."
  (each [index message (ipairs errors) &until (> index REPORTED-ERRORS)]
    (print (.. "Sprache: " message)))
  (when (> (length errors) REPORTED-ERRORS)
    (print (.. "Sprache: " path ": " (- (length errors) REPORTED-ERRORS) " weitere fehlerhafte Zeilen"))))

(fn read-layer [path]
  "Text einer Tabelle, oder nil, wenn sie fehlt oder über der Grenze liegt (dann mit Meldung: Sie zählt nicht als
  gefunden, eine Sprache nur aus ihr gibt es also nicht)."
  (let [text (read-file path)]
    (if (and text (> (length text) LIMIT-BYTES))
        (do (print (.. "Sprache: " path ": größer als " LIMIT-BYTES " Bytes; die Tabelle gilt nicht")) nil)
        text)))

(fn load-language [code]
  "Liest und führt alle Dateien einer Sprache zusammen. Liefert die Tabelle oder nil, wenn keine Datei da ist. Die
  Überlagerung (set-overlay) gibt danach nur ihre Schlüssel mit dem Präfix dazu; sie allein macht keine Sprache."
  (let [merged {} found []]
    (each [_ path (ipairs (layer-paths code))]
      (let [text (read-layer path)]
        (when text
          (table.insert found path)
          (let [(table _ errors) (parse text path)]
            (report-errors errors path)
            (each [key value (pairs table)] (tset merged key value))))))
    (let [overlay S.overlay
          path (and overlay (> (length found) 0) (.. overlay.directory "/" code ".lang"))
          text (and path (read-layer path))]
      (when text
        (let [(table _ errors) (parse text path)]
          (report-errors errors path)
          (each [key value (pairs table)]
            (when (= (key:sub 1 (length overlay.prefix)) overlay.prefix) (tset merged key value))))))
    (when (> (length found) 0) merged)))

(fn language-table [code]
  (when (= (. S.tables code) nil)
    (tset S.tables code (or (load-language code) false)))
  (. S.tables code))

(fn activate []
  (let [fallback (language-table FALLBACK)]
    (set S.fallback (or fallback {}))
    (set S.table (or (language-table S.code) S.fallback))
    S.table))

;;; Nachschlagen

(fn report-missing [key]
  (let [id (.. S.code "\0" key)]
    (when (not (. S.reported id))
      (tset S.reported id true)
      (table.insert S.missing (.. S.code ":" key))
      (print (.. "Sprache " S.code ": Text fehlt: " key)))))

(fn fill [text args]
  (let [(result _count) (text:gsub "{([%a_][%w_.%-]*)}"
                                   (fn [name]
                                     (let [value (. args name)]
                                       (if (= value nil) nil (tostring value)))))]
    result))

(fn t [key args]
  "Der Text zum Schlüssel in der gewählten Sprache, mit Platzhaltern aus args. Ohne Platzhalter und Argumente ist
  das ein Tabellenzugriff ohne Allokation."
  (let [current (or S.table (activate))
        own (. current key)
        text (or own (. S.fallback key))]
    (when (= own nil) (report-missing key))
    (if (= text nil) (tostring key)
        (and args (text:find "{" 1 true)) (fill text args)
        text)))

(fn has? [key]
  "Ob die gewählte Sprache oder der deutsche Rückfall den Schlüssel kennt (meldet nichts)."
  (let [current (or S.table (activate))]
    (not= nil (or (. current key) (. S.fallback key)))))

;;; Wahl

(fn use [code]
  "Wählt die Sprache. true, oder nil und der Grund, wenn es keine Datei dazu gibt (die Wahl bleibt dann)."
  (let [code (tostring (or code FALLBACK))]
    (if (not (code:match "^[%w_%-]+$"))
        (values nil (.. "ungültiger Sprachcode: " code))
        (do
          ;; Dateien jedes Mal neu lesen: eine Tabelle, die der Nutzer nach dem Start schreibt, gilt sofort.
          (tset S.tables code nil)
          (tset S.tables FALLBACK nil)
          (let [found (language-table code)]
            (if (not found)
                (values nil (.. "keine Tabelle für die Sprache " code))
                (do
                  (set S.code code)
                  (set S.table nil)
                  (set S.revision (+ S.revision 1))
                  (activate)
                  true)))))))

(fn current [] S.code)
(fn revision [] S.revision)

(fn configure [hooks]
  "Ersetzt den Zugriff auf Dateien: {:read (fn [pfad]) :layers (fn [code] [pfade]) :list (fn [] [codes])}. Ohne
  Angabe (nil) gilt wieder die Vorgabe. Leert die geladenen Tabellen."
  (set S.hooks (or hooks {}))
  (set S.tables {})
  (set S.table nil)
  (set S.fallback nil))

(fn set-overlay [directory prefix]
  "Eine Tabelle nach Engine und Spiel, aus der nur Schlüssel mit prefix gelten: `<directory>/<code>.lang` (Editor:
  `schema.` aus `assets/lang` des offenen Projekts, Anzeigenamen der Spielkomponenten). nil
  nimmt sie fort. Liest die Tabellen neu und zählt die Revision, auch bei gleicher Angabe (nach dem Speichern der
  Datei)."
  (set S.overlay (when (and directory prefix (not= directory "")) {: directory : prefix}))
  (set S.tables {})
  (set S.table nil)
  (set S.fallback nil)
  (set S.revision (+ S.revision 1))
  (activate)
  true)

(fn list-codes []
  "Die Sprachcodes, zu denen es eine Datei gibt (Engine und Spiel)."
  (if S.hooks.list (S.hooks.list)
      (let [engine (engine-module)
            found {}
            add (fn [entries]
                  (each [_ entry (ipairs (or entries []))]
                    (let [name (if (= (type entry) :table) entry.name entry)
                          kind (if (= (type entry) :table) entry.kind :file)
                          code (and name (name:match "^([%w_%-]+)%.lang$"))]
                      (when (and code (not= kind :directory)) (tset found code true)))))]
        (when engine
          (let [game (and engine.game-directory (engine.game-directory))
                here (os.getenv "PWD")]
            (when engine.list-directory (add (engine.list-directory "assets/lang")))
            (when (and game (not= game "") engine.list-directory-absolute)
              (let [dir (if (= (game:sub 1 1) "/") game (.. (or here ".") "/" game))]
                (add (engine.list-directory-absolute (.. dir "/assets/lang")))))
            (when (and here engine.list-directory-absolute)
              (add (engine.list-directory-absolute (.. here "/assets/lang"))))))
        (when (not engine)
          (let [pipe (io.popen "ls assets/lang ../../assets/lang 2>/dev/null")]
            (when pipe
              (add (icollect [name (pipe:lines)] name))
              (pipe:close))))
        (let [codes (icollect [code _ (pairs found)] code)]
          (table.sort codes)
          codes))))

(fn available []
  "Die wählbaren Sprachen {:code :name}: Deutsch zuerst, dann nach Code; nur Dateien mit language.name."
  (let [result []]
    (each [_ code (ipairs (list-codes))]
      (let [loaded (language-table code)
            name (and loaded (. loaded NAME-KEY))]
        (when (and name (not= name "")) (table.insert result {: code : name}))))
    (table.sort result (fn [a b]
                         (if (= a.code FALLBACK) (not= b.code FALLBACK)
                             (= b.code FALLBACK) false
                             (< a.code b.code))))
    result))

(fn preferred [code]
  "Die Sprache, die gelten soll: in unbeaufsichtigten Läufen (FEN_UNATTENDED, also jeder Prüflauf) Deutsch, damit
  find und click nach Text weiter treffen, was immer in den Einstellungen steht; sonst code (etwa aus den
  Einstellungen), sonst Deutsch."
  ;; Wie jeder Schalter (switches.fnl): leer, 0, false, off, no heißen aus.
  (if (switch? :FEN_UNATTENDED) FALLBACK
      (or code FALLBACK)))

(fn missing [] S.missing)

(fn forget-reports []
  "Für Prüfungen: vergisst die gemeldeten fehlenden Schlüssel."
  (set S.reported {})
  (set S.missing []))

(fn table-of [code]
  "Die geladene Tabelle einer Sprache (für das Prüfwerkzeug) oder nil."
  (language-table code))

{: t : has? : use : preferred : current : revision : configure : available : missing : forget-reports : set-overlay
 : parse : read-table : fill : table-of : list-codes :FALLBACK FALLBACK :LIMIT-BYTES LIMIT-BYTES}
