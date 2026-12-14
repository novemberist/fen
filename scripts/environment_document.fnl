;; Umgebungsdateien als Dokumente: das Format :environment für documents.fnl (Editorreiter).
;; Ohne Engine lauffähig. Das Dokument hält jede Zeile der Datei; was kein Befehl berührt, schreibt es Byte für Byte so
;; zurück, wie es gelesen wurde (Kommentare, Leerzeilen, Reihenfolge, CRLF, BOM, fehlender Zeilenwechsel am Ende).
;; Ob der Text eine gültige Umgebung ist, entscheidet allein der Leser aus environment_text.fnl: Nach jedem Befehl liest
;; er den ganzen Text; lehnt er ihn ab, lehnt der Befehl ab und nimmt damit alles zurück.
;;
;;   (require :environment_document)
;;   (local doc (documents.open-file :environment "assets/environments/abend.environment"))
;;   (documents.run doc {:do :set-field :entry "fog" :field "distance" :value 120})   ; schreibt nur die Zeile fog
;;   (documents.run doc {:do :reset-field :entry "fog" :field "distance"})          ; nimmt das Feld heraus
;;   (documents.run doc {:do :replace :from 0 :to 0 :text "# neu\n"})               ; Text wie im Skripteditor
;;   (documents.value-at doc "fog" "fog" "distance")                                ; der wirksame Wert
;;
;; Befehle:
;;   set-field {:entry :field :value}  Zeile des Eintrags anpassen oder in Schemafolge neu anlegen; ein leerer Pfad
;;                                     und ein Wort der Vorgabe (enum) nehmen das Feld heraus.
;;   reset-field {:entry :field}       Feld herausnehmen; eine Zeile ohne Feld und ohne Kommentar fällt mit.
;;   replace {:from :to :text}, set {:text}  wie das Format :text (Tippen im Quelltext); ein ungültiger Text wird
;;                                     angenommen und bleibt Quelle, data.problem nennt den Grund, data.values bleibt
;;                                     der letzte gültige Stand.
;; Einheiten sind die Namen der Einträge (wie die Komponenten des Inspektors); ein Textbefehl meldet alle.
(local {:put jput :insert jinsert :remove jremove} (require :journal))
(local text (require :environment_text))
(local documents (require :documents))

;;; Zeilen

(fn split-line [body]
  "Zerlegt den Inhalt einer Zeile: Teile {:sep :raw :key :value} bis zum ersten Wort mit # vorn, dahinter tail."
  (let [parts []]
    (var pos 1)
    (var tail "")
    (var done false)
    (while (not done)
      (let [(s e) (body:find "^%s*" pos)
            sep (body:sub s e)
            start (+ e 1)]
        (if (> start (length body))
            (do (set tail sep) (set done true))
            (= (body:sub start start) "#")
            (do (set tail (body:sub pos)) (set done true))
            (let [(_ stop) (body:find "^%S+" start)
                  raw (body:sub start stop)
                  (key value) (raw:match "^([^=]+)=(.*)$")]
              (table.insert parts {: sep : raw : key : value})
              (set pos (+ stop 1))))))
    (values parts tail)))

(fn read-line [document body ending]
  (let [first (body:find "%S")
        line {:text body : ending}]
    (if (not first) (set line.kind :blank)
        (= (body:sub first first) "#") (set line.kind :comment)
        (let [(parts tail) (split-line body)]
          (set line.parts parts)
          (set line.tail tail)
          (if (not document.header)
              (do (set line.kind :head) (set document.header true))
              (do (set line.kind :line) (set line.name (. parts 1 :raw))))))
    line))

(fn parse-lines [source name]
  "Zeilen, BOM und Zeilenwechsel eines Texts."
  (let [document {: name :bom "" :ending "\n" :lines [] :header false}
        size (length source)]
    (var pos 1)
    (when (= (source:sub 1 3) "\239\187\191")
      (set document.bom "\239\187\191")
      (set pos 4))
    (var first true)
    (while (<= pos size)
      (let [newline (source:find "\n" pos true)
            stop (or newline (+ size 1))
            crlf (and newline (> stop pos) (= (source:byte (- stop 1)) 13))
            finish (if crlf (- stop 2) (- stop 1))
            ending (if crlf "\r\n" newline "\n" "")]
        (when (and first (not= ending "")) (set document.ending ending))
        (set first false)
        (table.insert document.lines (read-line document (source:sub pos finish) ending))
        (set pos (+ stop 1))))
    document))

(fn write [data]
  "Der Text des Dokuments; unverändert, wo nichts geändert wurde."
  (let [out [data.bom]]
    (each [_ line (ipairs data.lines)]
      (table.insert out line.text)
      (table.insert out line.ending))
    (table.concat out)))

(fn check [data]
  "Liest den ganzen Text mit dem Leser der Umgebung: die Werte oder nil und den Grund."
  (text.read-environment (write data) data.name))

(fn read [source name]
  "Ein Dokument aus dem Text einer Umgebungsdatei. Auch ein ungültiger Text öffnet (problem nennt den Grund), damit er
  im Quelltext zu beheben ist; nur ein zu großer oder kein Text scheitert."
  (if (not= (type source) :string) (values nil (.. (tostring name) ": kein Text"))
      (> (length source) text.max-bytes) (values nil (.. (tostring name) ": größer als " text.max-bytes " Bytes"))
      (let [document (parse-lines source (or name "Umgebung"))
            (values* problem) (check document)]
        (set document.header nil)
        (set document.values (or values* (text.defaults)))
        (set document.problem (when (not values*) problem))
        document)))

;;; Suchen

(fn line-of [data entry]
  "Die erste Zeile des Eintrags entry oder nil."
  (var found nil)
  (each [_ line (ipairs data.lines) &until found]
    (when (and (= line.kind :line) (= line.name entry)) (set found line)))
  found)

(fn part-of [line key]
  (var found nil)
  (each [_ part (ipairs line.parts) &until found]
    (when (= part.key key) (set found part)))
  found)

(fn position-of [data line]
  (accumulate [found nil index other (ipairs data.lines) &until found]
    (when (= other line) index)))

(fn named [data]
  "Die Einträge, die die Datei nennt (Name → Zeilennummer ab 1)."
  (let [result {}]
    (each [index line (ipairs data.lines)]
      (when (and (= line.kind :line) (not (. result line.name))) (tset result line.name index)))
    result))

(fn entry-rank [name]
  (accumulate [found nil index entry (ipairs text.entries) &until found]
    (when (= entry.name name) index)))

;;; Ändern

(fn rebuild [line]
  (let [out []]
    (each [_ part (ipairs line.parts)]
      (table.insert out part.sep)
      (table.insert out part.raw))
    (table.insert out line.tail)
    (jput line :text (table.concat out))))

(fn insert-line [data line]
  "Hängt eine neue Zeile hinter die letzte Zeile eines Eintrags, der im Schema davor steht, sonst hinter die Kopfzeile;
  so bleibt eine von Hand geordnete Datei geordnet und eine neue folgt der Schemafolge."
  (let [rank (entry-rank line.name)]
    (var at nil)
    (each [index other (ipairs data.lines)]
      (when (or (= other.kind :head)
                (and (= other.kind :line) (let [r (entry-rank other.name)] (and r (< r rank)))))
        (set at index)))
    (if (not at)
        ;; Ohne Kopfzeile (ungültige Datei) ans Ende.
        (set at (length data.lines)))
    (let [previous (. data.lines at)]
      (when (and previous (= previous.ending ""))
        (jput previous :ending data.ending)
        (set line.ending ""))
      (jinsert data.lines (+ at 1) line))))

(fn remove-line [data line]
  (let [at (position-of data line)]
    (when (and (= at (length data.lines)) (= line.ending "") (> at 1))
      (jput (. data.lines (- at 1)) :ending ""))
    (jremove data.lines at)))

(fn settle-values [data entry]
  "Nach einem Feldbefehl: den ganzen Text prüfen; gültig neue Werte, sonst abgelehnt (das Journal nimmt zurück)."
  (let [(values* problem) (check data)]
    (if values*
        (do (jput data :values values*)
            (jput data :problem nil)
            [entry])
        (values nil problem))))

(fn drop-part [data line part]
  (let [at (accumulate [found nil index other (ipairs line.parts) &until found]
             (when (= other part) index))]
    (jremove line.parts at)
    (rebuild line)
    (when (and (= (length line.parts) 1) (not (line.tail:find "#" 1 true)))
      (remove-line data line))))

(fn command-reset-field [data command]
  "reset-field: nimmt das Feld aus der Zeile; eine Zeile ohne Feld und ohne Kommentar fällt mit."
  (let [line (and command.entry (line-of data command.entry))
        part (and line command.field (part-of line command.field))]
    (if (not part) (values nil (.. (tostring command.entry) "." (tostring command.field) " steht nicht in der Datei"))
        (do (set command.old part.value)
            (drop-part data line part)
            (settle-values data command.entry)))))

(fn command-set-field [data command]
  "set-field: schreibt das Feld in die Zeile seines Eintrags oder legt sie in Schemafolge an."
  (let [entry command.entry
        field (and entry command.field (text.field-of entry command.field))
        value command.value]
    (if (not (and entry (. text.by-name entry))) (values nil (.. "unbekannter Eintrag " (tostring entry)))
        (not field) (values nil (.. entry ": unbekanntes Feld " (tostring command.field)))
        (let [why (text.check-field field value)]
          (if why (values nil (.. entry "." field.name ": " why))
              (let [line (line-of data entry)
                    part (and line (part-of line field.name))]
                (set command.old (and part part.value))
                (if (or (and (= field.kind :path) (= value ""))
                        (and (= field.kind :enum) (= value field.default)))
                    ;; Kein Pfad ist die Vorgabe und steht nicht als `feld=` in der Datei; ebenso ein Wort, das die
                    ;; Vorgabe ist (Niederschlag zurück auf none nimmt kind= heraus, statt kind=none zu schreiben).
                    (when part (drop-part data line part))
                    (let [written (text.value-text field value)
                          raw (.. field.name "=" written)]
                      (if part
                          (do (jput part :raw raw) (jput part :value written) (rebuild line))
                          line
                          (do (jinsert line.parts {:sep " " : raw :key field.name :value written}) (rebuild line))
                          (let [fresh {:kind :line :name entry :ending data.ending :tail ""
                                       :parts [{:sep "" :raw entry} {:sep " " : raw :key field.name :value written}]}]
                            (set fresh.text (.. entry " " raw))
                            (insert-line data fresh)))))
                (settle-values data entry)))))))

(fn all-units []
  (let [units ["text"]]
    (each [_ entry (ipairs text.entries)] (table.insert units entry.name))
    units))

(fn take-text [data source]
  "Ein ganzer neuer Text (Tippen im Quelltext): Zeilen neu gelesen; ein Fehler bleibt als problem stehen."
  (if (> (length source) text.max-bytes) (values nil (.. "größer als " text.max-bytes " Bytes"))
      (let [fresh (parse-lines source data.name)
            (values* problem) (text.read-environment source data.name)]
        (jput data :lines fresh.lines)
        (jput data :bom fresh.bom)
        (jput data :ending fresh.ending)
        (if values*
            (do (jput data :values values*) (jput data :problem nil))
            (jput data :problem problem))
        (all-units))))

(fn offset [value low high]
  (when (and (= (type value) :number) (= value (math.floor value)) (>= value low) (<= value high)) value))

(fn command-replace [data command]
  "replace: ersetzt die Bytes [from, to) wie das Format :text."
  (let [current (write data)
        size (length current)
        from (offset command.from 0 size)
        to (offset command.to 0 size)]
    (if (or (not from) (not to)) (values nil "Byteposition fehlt")
        (> from to) (values nil "Bereich verdreht")
        (not= (type command.text) :string) (values nil "Ersatztext fehlt")
        (take-text data (.. (current:sub 1 from) command.text (current:sub (+ to 1)))))))

(fn command-set [data command]
  "set: setzt den ganzen Text."
  (if (not= (type command.text) :string) (values nil "Text fehlt")
      (take-text data command.text)))

;;; Format

(fn value [data _unit component field]
  "Der wirksame Wert (letzter gültiger Stand, Ungenanntes mit Vorgabe). `feld:n` ist der n-te Anteil eines Paars oder
  Vektors (der Inspektor zeigt ein Paar als zwei Zahlen)."
  (let [record (. data.values component)
        (name index) (string.match (tostring field) "^(.-):(%d)$")]
    (when record
      (if name
          (let [whole (. record name)]
            (and (= (type whole) :table) (. whole (tonumber index))))
          (. record field)))))

(fn describe [command]
  "Eine Zeile für das Protokoll."
  (if (or (= command.do :replace) (= command.do :set))
      (.. "Text (" (tostring (length (or command.text ""))) " Bytes)")
      (.. (tostring command.do) " " (tostring command.entry) "." (tostring command.field)
          (if (= command.value nil) ""
              (.. "=" (if (= (type command.value) :table) (table.concat command.value ",") (tostring command.value))))
          (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") ""))))

(fn slot [command]
  "Befehle, die einander in einer Gruppe ersetzen: je Feld, beim Tippen der Text."
  (if (= command.do :set-field) (.. (tostring command.entry) " " (tostring command.field))
      (= command.do :replace) "text"))

(local format {: read : write : describe : slot : value
               :commands {:set-field command-set-field :reset-field command-reset-field
                          :replace command-replace :set command-set}})

(documents.register-format :environment format)

(fn format-of [path]
  "Das Format zu einer Datei nach ihrer Endung, sonst nil."
  (when (and (= (type path) :string) (path:find "%.environment$")) :environment))

{: format : format-of : named : line-of : write}
