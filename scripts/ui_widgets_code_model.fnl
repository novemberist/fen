;; Reine Rechnung des Skripteditors — Zeilen eines Textes, Lage einer Byteposition (Zeile und Spalte),
;; Zeilenbewegung, Anzeigespalten mit Tabulator, Bildlauf zur Marke. Ohne Engine, Zeichnen und Zeiger.
;;
;; Bytepositionen zählen ab 0 wie in text_selection.fnl und dem Format :text (text_document.fnl). Anzeigespalten
;; zählen Zeichen; ein Tabulator rückt auf die nächste Vielfache von `tab` (Vorgabe 2, wie der Fennel-Stil).
(local data-model (require :ui_widgets_data_model))

(local DEFAULT-TAB 2)

(fn line-starts [text]
  "Anfänge der Zeilen als Bytepositionen ab 0; die erste Zeile beginnt bei 0, nach jedem \\n folgt eine."
  (let [starts [0]
        text (or text "")
        size (length text)]
    (var at 1)
    (while (<= at size)
      (when (= (text:byte at) 10) (table.insert starts at))
      (set at (+ at 1)))
    starts))

(fn line-count [starts]
  (length starts))

(fn line-of [starts offset]
  "Zeile (ab 1) einer Byteposition; eine Position auf dem \\n gehört zu ihrer Zeile."
  (let [offset (math.max 0 (or offset 0))
        last (length starts)]
    (var low 1)
    (var high last)
    (while (< low high)
      (let [middle (math.floor (/ (+ low high 1) 2))]
        (if (<= (. starts middle) offset) (set low middle) (set high (- middle 1)))))
    low))

(fn line-bounds [starts text line]
  "Anfang und Ende (ohne \\n) einer Zeile als Bytepositionen ab 0."
  (let [start (. starts line)
        stop (if (< line (length starts)) (- (. starts (+ line 1)) 1) (length text))]
    (values start stop)))

(fn line-text [text starts line]
  (let [(start stop) (line-bounds starts text line)]
    (text:sub (+ start 1) stop)))

(fn line-column [starts text offset]
  "Zeile (ab 1) und Spalte in Bytes ab Zeilenanfang."
  (let [line (line-of starts offset)
        (start _stop) (line-bounds starts text line)]
    (values line (- (math.max 0 (or offset 0)) start))))

(fn continuation? [byte]
  (and byte (>= byte 128) (< byte 192)))

(fn snap [text offset]
  "Byteposition auf eine Zeichengrenze ziehen (nie in ein Folgebyte)."
  (var at (math.max 0 (math.min (or offset 0) (length text))))
  (while (and (> at 0) (continuation? (text:byte (+ at 1)))) (set at (- at 1)))
  at)

(fn offset-of [starts text line column]
  "Byteposition zu Zeile (ab 1) und Spalte in Bytes, geklemmt und auf einer Zeichengrenze."
  (let [line (math.max 1 (math.min (or line 1) (length starts)))
        (start stop) (line-bounds starts text line)]
    (snap text (+ start (math.max 0 (math.min (or column 0) (- stop start)))))))

(fn move-vertical [starts text offset delta]
  "Um delta Zeilen nach oben/unten; die Spalte in Bytes bleibt, wo es geht."
  (let [(line column) (line-column starts text offset)
        wanted (math.max 1 (math.min (+ line (or delta 0)) (length starts)))]
    (offset-of starts text wanted column)))

(fn home-offset [starts text offset]
  (let [line (line-of starts offset)]
    (line-bounds starts text line)))

(fn end-offset [starts text offset]
  (let [line (line-of starts offset)
        (_start stop) (line-bounds starts text line)]
    stop))

(fn clamp [value low high]
  (math.max low (math.min high value)))

(fn max-offset [lines row-height height]
  (math.max 0 (- (* (math.max 0 lines) (math.max 0 row-height)) (math.max 0 height))))

(fn scroll-wanted [offset row-height height line]
  "Bildlauf so, dass die Zeile (ab 1) ganz im Fenster steht."
  (let [top (* (math.max 0 (- (or line 1) 1)) (math.max 0 row-height))]
    (data-model.reveal-offset offset top (+ top (math.max 0 row-height)) height
                              (max-offset 1e9 row-height height))))

(fn tab-width [column tab]
  "Anzeigebreite eines Tabulators an der Spalte column (0-basiert)."
  (let [tab (math.max 1 (or tab DEFAULT-TAB))
        column (math.max 0 (or column 0))]
    (- tab (% column tab))))

(fn byte-at [line index]
  "Byte an der 1-basierten Stelle; fehlt es (abgeschnittener Text), gilt ein Ersatzbyte."
  (or (line:byte index) 128))

(fn codepoint [line at width lead]
  (if (= width 1) lead
      (= width 2) (+ (* (- lead 192) 64) (- (byte-at line (+ at 2)) 128))
      (= width 3) (+ (* (- lead 224) 4096) (* (- (byte-at line (+ at 2)) 128) 64)
                     (- (byte-at line (+ at 3)) 128))
      (+ (* (- lead 240) 262144) (* (- (byte-at line (+ at 2)) 128) 4096)
         (* (- (byte-at line (+ at 3)) 128) 64) (- (byte-at line (+ at 4)) 128))))

(fn walk [line from tab]
  "Geht die Zeile ab der Byteposition from (0-basiert) durch: je Anzeigezelle die Byteposition, die Spalte und den
  Codepunkt; ein Tabulator steht für seine Leerspalten."
  (let [result []
        line (or line "")
        size (length line)]
    (var at (math.max 0 (or from 0)))
    (var column 0)
    (while (< at size)
      (let [lead (byte-at line (+ at 1))
            width (if (>= lead 240) 4 (>= lead 224) 3 (>= lead 192) 2 1)
            code (codepoint line at width lead)]
        (if (= code 9)
            (let [spaces (tab-width column tab)]
              (for [index 1 spaces] (table.insert result [at (+ column index -1) 32]))
              (set column (+ column spaces)))
            (do (table.insert result [at column code])
                (set column (+ column 1))))
        (set at (+ at width))))
    result))

(fn width [line tab]
  "Anzeigebreite einer Zeile (Zellen) wie `(length (walk line 0 tab))`, ohne je Zeichen eine Tabelle anzulegen: ohne
  Tabulator schreitet sie wie walk nach dem Leitbyte (auch bei ungültigem UTF-8 gleich). Sonst legte walk für jede
  Zeile beim Öffnen von 300 KB Text 230 MB an."
  (let [line (or line "")
        size (length line)]
    (if (string.find line "\t" 1 true) (length (walk line 0 tab))
        ;; Reine ASCII-Zeilen: die Länge (string.find legt nichts an).
        (not (string.find line "[\128-\255]")) size
        (do (var at 0)
            (var cells 0)
            (while (< at size)
              (let [lead (line:byte (+ at 1))]
                (set at (+ at (if (>= lead 240) 4 (>= lead 224) 3 (>= lead 192) 2 1)))
                (set cells (+ cells 1))))
            cells))))

(fn display-column [line offset tab]
  "Anzeigespalte einer Byteposition in der Zeile."
  (let [cells (walk line 0 tab)]
    (var found nil)
    (each [_ entry (ipairs cells) &until found]
      (when (>= (. entry 1) offset) (set found (. entry 2))))
    (if found found
        (if (> (length cells) 0) (+ (. (. cells (length cells)) 2) 1) 0))))

(fn offset-at-column [line column tab]
  "Byteposition (0-basiert in der Zeile) zur Anzeigespalte; hinter dem Zeilenende das Ende."
  (let [line (or line "")
        cells (walk line 0 tab)]
    (if (or (= (length cells) 0) (> column (. (. cells (length cells)) 2)))
        (length line)
        (do
          (var found 0)
          (each [_ entry (ipairs cells)]
            (when (<= (. entry 2) column) (set found (. entry 1))))
          found))))

(fn indent-of [line]
  "Führender Leerraum einer Zeile (für die neue Zeile nach Eingabe)."
  (let [line (or line "")]
    (or (line:match "^[ \t]*") "")))

(fn selection-bounds [anchor head]
  (values (math.min (or anchor 0) (or head 0)) (math.max (or anchor 0) (or head 0))))

(fn first-difference [old new]
  "Erste Zeile (ab 1), in der sich zwei Zeilenfolgen unterscheiden; 0, wenn sie gleich sind."
  (let [limit (math.max (length old) (length new))]
    (var found 0)
    (var index 1)
    (while (and (= found 0) (<= index limit))
      (when (not= (. old index) (. new index)) (set found index))
      (set index (+ index 1)))
    found))

(fn last-difference [old new]
  "Letzte Zeile (ab 1), in der sich zwei Zeilenfolgen unterscheiden; 0, wenn sie gleich sind."
  (let [limit (math.max (length old) (length new))]
    (var found 0)
    (var index limit)
    (while (and (= found 0) (>= index 1))
      (when (not= (. old index) (. new index)) (set found index))
      (set index (- index 1)))
    found))


;; --- Offener Text am Ende (Marken im Rollbalken, ui_widgets_code_marks) ---

(fn continuation? [tokens]
  "Ob eine Zeile ganz Fortsetzung eines offenen Texts ist: leer, oder nur Teile :string und :error, von denen keiner
  mit einem Anführungszeichen beginnt (sonst begänne in der Zeile ein Text, etwa `ende\"\"offen`)."
  (var only true)
  (each [_ token (ipairs tokens)]
    (when (or (not (or (= token.role :string) (= token.role :error)))
              (= "\"" (string.sub token.value 1 1)))
      (set only false)))
  only)

(fn open-text-line [lines]
  "Zeile, in der ein Text beginnt, der bis zum Dateiende offen bleibt, sonst nil. Der Lexer kennt nur diesen Fehler und
  markiert ihn in der letzten Zeile (Rolle :error); die Zeilen davor sind :string bis zur Zeile mit dem öffnenden
  Anführungszeichen. Gesucht wird deshalb rückwärts vom Textende: Kosten nach der Länge des offenen Texts. `lines`
  sind die Zeilen des Lexers (fennel_lexer, je Zeile :tokens mit :role und :value); Marken im Rollbalken."
  (let [tokens-of (fn [index] (or (. lines index :tokens) []))]
    (var found nil)
    (when lines
      (var index (length lines))
      ;; Leere Zeilen am Ende überspringen; die letzte Zeile mit Inhalt muss einen Teil :error tragen.
      (while (and (>= index 1) (= 0 (length (tokens-of index)))) (set index (- index 1)))
      (var has-error false)
      (each [_ token (ipairs (if (>= index 1) (tokens-of index) []))]
        (when (= token.role :error) (set has-error true)))
      (when has-error
        (set found index)
        (while (and (> found 1) (continuation? (tokens-of found)))
          (set found (- found 1)))))
    found))

{: line-starts : line-count : line-of : line-bounds : line-text : line-column : snap : offset-of
 : move-vertical : home-offset : end-offset : clamp : max-offset : scroll-wanted : tab-width : walk
 : width : display-column : offset-at-column : indent-of : selection-bounds : first-difference : last-difference
 : open-text-line}
