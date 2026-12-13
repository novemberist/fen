;; Gemeinsame Hilfen für Zeilendateien (Szenendateien `.scene`, Oberflächen `.ui`): Zahlen in kürzester Schreibweise,
;; Wörter mit Anführungszeichen und Kommentaren, Einrückung. Ohne Engine und ohne Formatwissen; die Formate legen
;; ihre eigene Zeilenbedeutung darüber (scene_text.fnl und die Leser der Oberflächen benutzen dieselben).
;;
;; Ein Wort ist {:sep Leerraum davor :raw wie in der Datei :prefix Teil ohne Anführungszeichen :quoted Inhalt der
;; Anführungszeichen oder nil}. Anführungszeichen dürfen nur am Anfang, hinter = oder hinter @ beginnen und kennen
;; \" \\ und \n. `#` beginnt einen Kommentar nur am Anfang eines Worts (das prüft der Aufrufer).
(local (has-ffi ffi) (pcall require :ffi))
(local float-box (when has-ffi (ffi.new "float[1]")))

(fn as-float [x]
  "x auf die nächste Zahl einfacher Genauigkeit gerundet (ohne FFI unverändert)."
  (if float-box
      (do (tset float-box 0 x) (. float-box 0))
      x))

(fn finite? [x]
  (and (= (type x) :number) (= x x) (not= x math.huge) (not= x (- math.huge))))

(fn format-number [x]
  "Die kürzeste Schreibweise einer Zahl, die beim Zurücklesen dieselbe ist: ganze Zahlen ohne Punkt, sonst %.Ng mit
  dem kleinsten N; ist x genau eine Zahl einfacher Genauigkeit (wie die Engine sie hält), genügt es, dass das
  Zurückgelesene dieselbe Zahl einfacher Genauigkeit ergibt (0.1 statt 0.10000000149011612). nil für Unendliches."
  (if (not (finite? x)) nil
      (= x 0) (if (< (/ 1 x) 0) "-0" "0")
      (and (= x (math.floor x)) (< (math.abs x) 1e15)) (string.format "%d" x)
      (do
        (var found nil)
        (when (= (as-float x) x)
          (for [digits 1 9 &until found]
            (let [text (string.format (.. "%." digits "g") x)]
              (when (= (as-float (tonumber text)) x) (set found text)))))
        (for [digits 1 17 &until found]
          (let [text (string.format (.. "%." digits "g") x)]
            (when (= (tonumber text) x) (set found text))))
        found)))

(fn name-bytes? [name low high more]
  "Ob name mit einem Byte von low bis high beginnt und danach nur Bytes hat, für die more wahr ist."
  (let [first (string.byte name 1)]
    (var good (and first (>= first low) (<= first high)))
    (for [index 2 (length name) &until (not good)]
      (set good (more (string.byte name index))))
    (= good true)))

;; Die Leser gehen Byte für Byte vor: string.byte übersetzt LuaJIT zu einem Laden aus dem Speicher, string.find mit
;; einem Muster nicht (gemessen: zehnmal langsamer als die Schleife). Nur Suchen ohne Muster (plain) gehen über
;; string.find.
(local byte string.byte)
(local sub string.sub)
(local find string.find)

(fn space? [b] (or (= b 32) (= b 9)))
(fn word-byte? [b] (and b (not= b 32) (not= b 9) (not= b 34)))

(fn skip-space [text pos]
  "Die erste Stelle ab pos, an der kein Leerzeichen und kein Tabulator steht (hinter dem Ende: Länge + 1)."
  (var at pos)
  (while (space? (byte text at)) (set at (+ at 1)))
  at)

(fn read-quoted [text at]
  "Liest ab at (dem öffnenden Anführungszeichen) Text in Anführungszeichen: den Inhalt und die Stelle hinter dem
  schließenden, oder nil und den Grund."
  (var pos (+ at 1))
  (var chunk pos)
  (var parts nil)
  (var done nil)
  (var problem nil)
  (while (and (not done) (not problem))
    (let [b (byte text pos)]
      (if (= b nil) (set problem "Anführungszeichen nicht geschlossen")
          (= b 34) (set done (+ pos 1))
          (= b 92)
          (let [escaped (byte text (+ pos 1))
                piece (if (= escaped 34) "\"" (= escaped 92) "\\" (= escaped 110) "\n" nil)]
            (if piece
                (do
                  (when (not parts) (set parts []))
                  (table.insert parts (sub text chunk (- pos 1)))
                  (table.insert parts piece)
                  (set pos (+ pos 2))
                  (set chunk pos))
                (= escaped nil) (set problem "Anführungszeichen nicht geschlossen")
                (set problem (.. "\\" (string.char escaped) " gibt es nicht (nur \\\", \\\\ und \\n)"))))
          (set pos (+ pos 1)))))
  (if problem (values nil problem)
      (not parts) (values (sub text chunk (- done 2)) done)
      (do
        (table.insert parts (sub text chunk (- done 2)))
        (values (table.concat parts) done))))

(fn read-word [text start]
  "Das Wort ab start (dort steht kein Leerraum): raw (wie in der Datei), prefix (Teil vor den Anführungszeichen),
  quoted (deren Inhalt oder nil) und die Stelle dahinter; oder nil und der Grund. Anführungszeichen dürfen nur am
  Anfang, hinter = oder hinter @ beginnen."
  (var stop start)
  (while (word-byte? (byte text stop)) (set stop (+ stop 1)))
  (if (not= (byte text stop) 34)
      (let [raw (sub text start (- stop 1))] (values raw raw nil stop))
      (let [prefix (sub text start (- stop 1))
            last (byte prefix -1)]
        (if (not (or (= prefix "") (= prefix "@") (= last 61)))
            (values nil (.. "Anführungszeichen mitten im Wort " prefix))
            (let [(quoted after) (read-quoted text stop)]
              (if (not quoted) (values nil after)
                  (or (word-byte? (byte text after)) (= (byte text after) 34))
                  (values nil "hinter dem schließenden Anführungszeichen fehlt Leerraum")
                  (values (sub text start (- after 1)) prefix quoted after)))))))

(fn word-start [text pos]
  "Ab pos (Anfang des Leerraums vor einem Wort): die Stelle des Worts und ob dort eins beginnt (nicht am Zeilenende,
  nicht an einem Kommentar)."
  (let [start (skip-space text pos)
        first (byte text start)]
    (values start (and first (not= first 35)))))

(fn lex [text]
  "Zerlegt eine Zeile in Einrückung, Wörter und Rest (Leerraum und Kommentar am Zeilenende). Ein Wort ist
  {:sep Leerraum davor :raw wie in der Datei :prefix Teil ohne Anführungszeichen :quoted Inhalt der
  Anführungszeichen oder nil}. Liefert indent, tokens, tail oder nil und den Grund."
  (let [tokens []
        first (skip-space text 1)
        indent (sub text 1 (- first 1))]
    (var pos first)
    (var tail nil)
    (var problem nil)
    (while (and (not tail) (not problem))
      (let [gap pos
            (start word?) (word-start text pos)]
        (if (not word?) (set tail (sub text gap))
            (let [(raw prefix quoted after) (read-word text start)]
              (if (not raw) (set problem prefix)
                  (do
                    (table.insert tokens {:sep (sub text gap (- start 1)) : raw : prefix : quoted})
                    (set pos after)))))))
    (if problem (values nil problem) (values indent tokens tail))))

(fn bare-word [token]
  "Das Wort, wenn es ohne Anführungszeichen steht, sonst nil."
  (when (not token.quoted) token.prefix))

(fn plain-text [token]
  "Ein Wort oder Text in Anführungszeichen (ohne @ und =): sein Text, sonst nil."
  (if token.quoted (when (= token.prefix "") token.quoted) token.prefix))

(fn control? [text]
  "Ob text ein Steuerzeichen außer Tabulator und Zeilenwechsel enthält."
  (var found false)
  (for [index 1 (length text) &until found]
    (let [b (byte text index)]
      (set found (or (and (< b 32) (not= b 9) (not= b 10)) (= b 127)))))
  found)

(fn bare? [text]
  (and (not= text "") (= nil (text:find "[%s\"\\%c]")) (not= (text:sub 1 1) "#")))

(fn quoted [text]
  "Text in Anführungszeichen mit \\\" \\\\ \\n."
  (.. "\"" (: (: (text:gsub "\\" "\\\\") :gsub "\"" "\\\"") :gsub "\n" "\\n") "\""))

(fn encode [text]
  "Text als Wort der Datei: ohne Anführungszeichen, wo es geht, sonst in Anführungszeichen."
  (if (bare? text) text (quoted text)))

(fn join-line [indent tokens tail]
  (let [parts [indent]]
    (each [_ token (ipairs tokens)]
      (table.insert parts token.sep)
      (table.insert parts token.raw))
    (table.insert parts tail)
    (table.concat parts)))

(fn read-bounded [path limit label]
  (let [name (or label path)
        file (io.open path "rb")]
    (if (not file) (values nil (.. name ": lässt sich nicht öffnen"))
        (let [(text cause) (file:read (+ limit 1))]
          (file:close)
          (if cause (values nil (.. name ": " cause))
              (> (length (or text "")) limit) (values nil (.. name ": größer als " limit " Bytes"))
              (or text ""))))))

{: as-float : finite? : format-number : name-bytes? : space? : word-byte? : skip-space : read-bounded
 : read-quoted : read-word : word-start : lex : bare-word : plain-text : control? : bare? : quoted : encode
 : join-line}
