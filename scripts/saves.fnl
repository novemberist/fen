;; Spielstände: schlichte Werte, Tabellen daraus und Structs der Typ-Bibliothek (types.fnl) als Text und zurück.
;;
;;   (local saves (require :saves))
;;   (saves.save "spielstand.txt" {:level 3 :player (Player 1 3) :seen ["Tor" "Brunnen"]} 2)  ; 2: Version des Spiels
;;   (let [(state version) (saves.restore "spielstand.txt")] ...)   ; bei Fehlern nil und die Ursache
;;   (saves.encode value 2) und (saves.decode text) tun dasselbe ohne Datei.
;;
;; Gelesen wird mit einem eigenen Leser, nie mit loadstring: Eine Datei ist Daten, kein Code, auch wenn jemand sie
;; verändert hat. Was der Leser nicht versteht (kaputte, abgeschnittene, zu tief geschachtelte Dateien, unbekannte
;; Typen), ergibt nil und eine Meldung, keinen Abbruch.
;;
;; Was geht: nil, true, false, Zahlen (auch unendlich und NaN), Zeichenketten (beliebige Bytes), Tabellen mit
;; Schlüsseln aus Zahlen, Zeichenketten und Wahrheitswerten, Structs. Was nicht geht und beim Schreiben ein Fehler ist:
;; Funktionen, FFI-Werte, Tabellen als Schlüssel, Tabellen, die sich selbst enthalten. Eine Tabelle, die an zwei
;; Stellen vorkommt, steht zweimal in der Datei und kommt als zwei Tabellen zurück.
;; Structs stehen mit ihrem Typnamen und ihren Feldern nach Namen in der Datei. Beim Lesen muss der Typ bekannt sein
;; (das Skript, das ihn anlegt, ist geladen); ein Feld, das es nicht mehr gibt, entfällt, ein neues ist nil (bei
;; einer Spielkomponente mit Schema, Makro component: seine Vorgabe). So übersteht ein Spielstand kleine Änderungen
;; an den Typen; für größere gibt es die Version des Spiels, die decode mit zurückgibt.
;; Kennungen von Entities und andere Nummern der Engine gelten nur in der Sitzung, in der sie entstanden: Ein
;; Spielstand hält, was das Spiel weiß, nicht den Zustand der Engine.
;;
;; Das Format: eine Kopfzeile "spielstand <Format> <Version des Spiels>", dann ein Wert. n nil, t und f, #Zahl,
;; "Text" (mit \\, \", \n, \r, \t und \ddd für andere Steuerzeichen), [Wert ...] für die Werte 1..n einer Liste,
;; {Schlüssel Wert ...} für alles andere, @Typname{Feld Wert ...} für Structs. Schlüssel stehen sortiert, damit
;; derselbe Stand immer denselben Text ergibt.
(local atomic (require :atomic_write))
(local types (require :types))

;; Stand des Formats; ältere Dateien liest der Leser, solange es keine neuere Fassung gibt.
(local format-version 1)
;; So tief geschachtelt darf eine Datei sein; tiefer ist sie kaputt oder böswillig (der Leser ruft sich je Ebene
;; selbst auf).
(local max-depth 200)
;; Byteobergrenze für den Text und Zahl der Werte einschließlich Tabellenschlüsseln und -köpfen.
;; Für 131.072 Entity-Abzüge mit je 40 Zahlen braucht der Leser rund 5,5 Millionen Werte.
(local max-bytes (* 64 1024 1024))
(local max-values (* 8 1024 1024))
(local bytes-error "Spielstand überschreitet 64 MiB")
(local values-error (.. "Spielstand enthält zu viele Werte (höchstens " max-values " einschließlich Schlüssel und Tabellenköpfe)"))

;; --- Schreiben ---

(fn number-text [x]
  (if (not= x x) "#nan"
      (= x math.huge) "#inf"
      (= x (- math.huge)) "#-inf"
      ;; −0 bliebe sonst #0 (string.format "%d"); der Leser gibt aus "#-0" wieder −0 (tonumber).
      (and (= x 0) (< (/ 1 x) 0)) "#-0"
      (and (= x (math.floor x)) (< (math.abs x) 1e15)) (string.format "#%d" x)
      (.. "#" (string.format "%.17g" x))))

(fn string-text [s]
  (.. "\""
      (s:gsub "[%c\"\\]" (fn [c]
                           (if (= c "\\") "\\\\"
                               (= c "\"") "\\\""
                               (= c "\n") "\\n"
                               (= c "\r") "\\r"
                               (= c "\t") "\\t"
                               (string.format "\\%03d" (c:byte)))))
      "\""))

;; Reihenfolge der Schlüssel: Wahrheitswerte, dann Zahlen, dann Zeichenketten, jeweils nach Wert (keys.fnl). Die
;; Folge von pairs geht damit nicht in den Text ein: Gleicher Inhalt ergibt Byte für Byte denselben Spielstand, gleich
;; in welcher Folge die Tabellen gefüllt wurden und in welchem Lauf.
(local {: key-before? : key-rank} (require :keys))

(fn sequence-length [t]
  "Wie viele Werte 1..n die Tabelle ohne Lücke hat."
  (var n 0)
  (while (not= (rawget t (+ n 1)) nil)
    (set n (+ n 1)))
  n)

(var write-value nil)

(fn write-entries [out keys t open depth]
  (each [_ key (ipairs keys)]
    (let [kind (type key)]
      (when (not (. key-rank kind))
        (error (.. "Schlüssel vom Typ " kind " lassen sich nicht speichern") 0))
      (when (and (= kind :number) (not= key key))
        (error "NaN als Schlüssel lässt sich nicht speichern" 0)))
    (table.insert out " ")
    (write-value out key open depth)
    (table.insert out " ")
    (write-value out (rawget t key) open depth)))

(set write-value
     (fn [out value open depth]
       ;; Dieselbe Grenze wie beim Lesen: Was decode nicht mehr annähme, schreibt encode nicht.
       (when (> depth max-depth) (error "zu tief geschachtelt" 0))
       (when (= out.remaining 0) (error values-error 0))
       (set out.remaining (- out.remaining 1))
       (let [kind (type value)]
         (if (= kind :nil) (table.insert out "n")
             (= kind :boolean) (table.insert out (if value "t" "f"))
             (= kind :number) (table.insert out (number-text value))
             (= kind :string) (table.insert out (string-text value))
             (= kind :table)
             (do
               (when (. open value)
                 (error "eine Tabelle enthält sich selbst; das lässt sich nicht speichern" 0))
               (tset open value true)
               (let [the-type (types.type-of value)]
                 (if (not the-type.builtin?)
                     ;; Ein Struct: seine Felder nach Namen, ohne die, die nil sind.
                     (let [names (icollect [_ field (ipairs the-type.fields)]
                                   (when (not= (. value field) nil) field))]
                       (table.sort names)
                       (table.insert out (.. "@" the-type.name "{"))
                       (each [_ field (ipairs names)]
                         (table.insert out " ")
                         (write-value out field open (+ depth 1))
                         (table.insert out " ")
                         (write-value out (. value field) open (+ depth 1)))
                       (table.insert out " }"))
                     (let [n (sequence-length value)
                           keys []]
                       (each [key (pairs value)]
                         (when (not (and (= (type key) :number) (>= key 1) (<= key n) (= key (math.floor key))))
                           (table.insert keys key)))
                       (if (= (length keys) 0)
                           (do
                             (table.insert out "[")
                             (for [i 1 n]
                               (table.insert out " ")
                               (write-value out (rawget value i) open (+ depth 1)))
                             (table.insert out " ]"))
                           (do
                             ;; Auch die Listeneinträge mit Schlüssel schreiben. Die Sortierung stellt die Folge her.
                             (for [i 1 n]
                               (table.insert keys i))
                             (table.sort keys key-before?)
                             (table.insert out "{")
                             (write-entries out keys value open (+ depth 1))
                             (table.insert out " }"))))))
               (tset open value nil))
             (error (.. "Werte vom Typ " kind " lassen sich nicht speichern") 0)))))

(fn encode [value version]
  "Der Spielstand als Text: Kopfzeile mit Format und der Version des Spiels (eine ganze Zahl, Vorgabe 1), dann der
  Wert. Fehler (Funktionen, Zyklen) werfen."
  (let [game-version (or version 1)
        out [(string.format "spielstand %d %d\n" format-version game-version)]]
    (when (or (not= (type game-version) :number) (not= game-version (math.floor game-version)))
      (error "die Version des Spiels ist eine ganze Zahl" 2))
    (set out.remaining max-values)
    (let [(ok message) (pcall write-value out value {} 1)]
      (when (not ok) (error message 2)))
    (table.insert out "\n")
    (var bytes 0)
    (each [_ part (ipairs out)]
      (set bytes (+ bytes (length part)))
      (when (> bytes max-bytes) (error bytes-error 2)))
    (table.concat out)))

;; --- Lesen ---

(fn fail [reader message]
  (error {:save-error (.. message " (Zeichen " reader.at ")")} 0))

(fn skip-space [reader]
  (let [(_ finish) (reader.text:find "^[ \t\r\n]*" reader.at)]
    (set reader.at (+ finish 1))))

(fn peek [reader]
  (skip-space reader)
  (reader.text:sub reader.at reader.at))

(fn read-number [reader]
  (let [(start finish word) (reader.text:find "^#([-+0-9.eEinfa]+)" reader.at)]
    (when (not start) (fail reader "Zahl erwartet"))
    (set reader.at (+ finish 1))
    (if (= word "nan") (/ 0 0)
        (= word "inf") math.huge
        (= word "-inf") (- math.huge)
        ;; Nur, was wie eine Zahl aussieht: tonumber nimmt sonst auch "0x10" und Ähnliches.
        (and (word:find "^[-+]?%d+%.?%d*[eE]?[-+]?%d*$") (tonumber word)) (tonumber word)
        (and (word:find "^[-+]?%.%d+[eE]?[-+]?%d*$") (tonumber word)) (tonumber word)
        (fail reader (.. "keine Zahl: " word)))))

(local escapes {"\\" "\\" "\"" "\"" :n "\n" :r "\r" :t "\t"})

(fn read-string [reader]
  (let [text reader.text
        chunks []]
    (var parts [])
    (var at (+ reader.at 1))
    (var done false)
    (while (not done)
      (let [(start finish piece) (text:find "^([^\"\\]*)" at)]
        (table.insert parts piece)
        (set at (+ finish 1))
        (let [c (text:sub at at)]
          (if (= c "\"")
              (set done true)
              (= c "\\")
              (let [next-char (text:sub (+ at 1) (+ at 1))]
                (if (. escapes next-char)
                    (do
                      (table.insert parts (. escapes next-char))
                      (set at (+ at 2)))
                    (let [digits (text:match "^%d%d%d" (+ at 1))
                          code (and digits (tonumber digits))]
                      (when (or (not code) (> code 255))
                        (set reader.at at)
                        (fail reader "unbekannte Zeichenfolge nach \\ in einem Text"))
                      (table.insert parts (string.char code))
                      (set at (+ at 4)))))
              (do
                (set reader.at at)
                (fail reader "Text ohne Ende"))))
        ;; Viele Escape-Folgen sollen keinen Tabelleneintrag je Folge bis zum Textende festhalten.
        (when (>= (length parts) 4096)
          (table.insert chunks (table.concat parts))
          (set parts []))))
    (set reader.at (+ at 1))
    (if (= (length chunks) 0)
        (table.concat parts)
        (do
          (table.insert chunks (table.concat parts))
          (table.concat chunks)))))

(fn copy-default [value]
  "Eine Kopie der Vorgabe eines Felds (Listen aus drei Zahlen sind Tabellen; jedes Exemplar bekommt seine eigene)."
  (if (= (type value) :table)
      (let [result {}]
        (each [key item (pairs value)] (tset result key (copy-default item)))
        result)
      value))

(var read-value nil)

(fn read-entries [reader depth close target]
  "Liest Schlüssel und Werte bis zum Zeichen close in target."
  (var nil-keys nil)
  (while (not= (peek reader) close)
    (when (= (peek reader) "") (fail reader (.. "Ende der Datei, " close " erwartet")))
    (let [key (read-value reader depth)
          kind (type key)]
      (when (or (not (. key-rank kind)) (and (= kind :number) (not= key key)))
        (fail reader "ungültiger Schlüssel"))
      (when (or (not= (rawget target key) nil) (and nil-keys (. nil-keys key)))
        (fail reader "Schlüssel doppelt"))
      (let [value (read-value reader depth)]
        (if (= value nil)
            (do
              (when (not nil-keys) (set nil-keys {}))
              (tset nil-keys key true))
            (rawset target key value)))))
  (set reader.at (+ reader.at 1))
  target)

(set read-value
     (fn [reader depth]
       (when (> depth max-depth) (fail reader "zu tief geschachtelt"))
       (when (= reader.remaining 0) (fail reader values-error))
       (set reader.remaining (- reader.remaining 1))
       (let [c (peek reader)]
         (if (= c "n") (do (set reader.at (+ reader.at 1)) nil)
             (= c "t") (do (set reader.at (+ reader.at 1)) true)
             (= c "f") (do (set reader.at (+ reader.at 1)) false)
             (= c "#") (read-number reader)
             (= c "\"") (read-string reader)
             (= c "[")
             (let [list []]
               (set reader.at (+ reader.at 1))
               (var n 0)
               (while (not= (peek reader) "]")
                 (when (= (peek reader) "") (fail reader "Ende der Datei, ] erwartet"))
                 (set n (+ n 1))
                 (rawset list n (read-value reader (+ depth 1))))
               (set reader.at (+ reader.at 1))
               list)
             (= c "{")
             (do
               (set reader.at (+ reader.at 1))
               (read-entries reader (+ depth 1) "}" {}))
             (= c "@")
             (let [(start finish name) (reader.text:find "^@([%w_%-%.]+){" reader.at)]
               (when (not start) (fail reader "Typname erwartet"))
               (set reader.at (+ finish 1))
               (let [the-type (types.find-type name)]
                 (when (or (not the-type) the-type.abstract? the-type.builtin? (not the-type.fields))
                   (fail reader (.. "unbekannter Typ " name)))
                 (let [fields (read-entries reader (+ depth 1) "}" {})
                       filled []]
                   ;; Alle Felder in ihrer Reihenfolge, auch die, die nil sind (icollect ließe sie aus). Einer
                   ;; Spielkomponente mit Schema (component_types.fnl) fehlt ein Feld eines älteren Spielstands
                   ;; nicht: Es bekommt seine Vorgabe.
                   (each [index field (ipairs the-type.fields)]
                     (let [value (rawget fields field)
                           schema-field (and (= value nil) the-type.schema (. the-type.schema.by-name field))]
                       (tset filled index (if schema-field (copy-default schema-field.default) value))))
                   (the-type (unpack filled 1 (length the-type.fields))))))
             (= c "") (fail reader "Ende der Datei, Wert erwartet")
             (fail reader (.. "unerwartetes Zeichen " c))))))

(fn decode [text]
  "Liest einen Spielstand aus Text. Liefert den Wert und die Version des Spiels, oder nil und die Ursache."
  (if (not= (type text) :string)
      (values nil "kein Text")
      (> (length text) max-bytes)
      (values nil bytes-error)
      (let [(start finish format game) (text:find "^spielstand (%d+) (%-?%d+)\n")]
        (if (not start) (values nil "keine Datei mit Spielstand (Kopfzeile fehlt)")
            (> (tonumber format) format-version)
            (values nil (.. "Format " format " ist neuer als dieses Programm (" format-version ")"))
            (let [reader {: text :at (+ finish 1) :remaining max-values}
                  (ok value) (pcall read-value reader 1)]
              (if (not ok)
                  (values nil (if (and (= (type value) :table) value.save-error) value.save-error (tostring value)))
                  (not= (peek reader) "")
                  (values nil (.. "nach dem Wert folgt noch etwas (Zeichen " reader.at ")"))
                  (values value (tonumber game))))))))

;; --- Dateien ---

(fn save [path value version]
  "Schreibt den Spielstand in die Datei (erst in eine eigene Nebendatei, dann umbenannt: Eine Datei ist nie halb
  geschrieben, und zwei Schreiber teilen sich keine Nebendatei). Liefert true oder nil und die Ursache. Scheitert das
  Schreiben oder das Schließen (volle Platte: ENOSPC, Grenze der Dateigröße: EFBIG), bleibt die alte Datei stehen und
  es kommt nil und die Ursache."
  (let [(ok text) (pcall encode value version)]
    (if (not ok)
        (values nil text)
        (let [(written reason warning) (atomic.write-file path text)]
          (if written (values true nil warning) (values nil reason))))))

(fn restore [path]
  "Liest den Spielstand aus der Datei: der Wert und die Version des Spiels, oder nil und die Ursache."
  (let [file (io.open path :rb)]
    (if (not file)
        (values nil (.. "nicht lesbar: " path))
        (let [parts []]
          (var remaining (+ max-bytes 1))
          (var reason nil)
          (var reading true)
          (while (and reading (> remaining 0))
            (let [requested (math.min remaining 65536)
                  (part message) (file:read requested)]
              (when part
                (table.insert parts part)
                (set remaining (- remaining (length part))))
              (when (or (not part) (< (length part) requested))
                (set reason message)
                (set reading false))))
          (file:close)
          (if reason (values nil reason)
              (= remaining 0) (values nil bytes-error)
              (decode (table.concat parts)))))))

{: encode : decode : save : restore : format-version}
