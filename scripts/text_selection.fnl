;; Auswahlbereiche in Text über Bytepositionen (0 ist vor dem ersten Byte), dazu Schritte über UTF-8-Zeichen und
;; Wortgrenzen. Ohne Darstellung, ohne Engine.
(import-macros {: mutable-struct} :types-macros)

(mutable-struct TextSelection [anchor head active])

(fn text-selection [cursor]
  "Leere Auswahl am Zeiger cursor (Vorgabe 0)."
  (TextSelection (or cursor 0) (or cursor 0) false))

(fn text-selection-bounds [selection]
  "(values von bis) in aufsteigender Folge."
  (values (math.min selection.anchor selection.head) (math.max selection.anchor selection.head)))

(fn select-text [selection anchor head extent]
  "Auswahl von anchor bis head setzen, begrenzt auf 0 bis extent (Vorgabe: unbegrenzt)."
  (let [limit (or extent math.huge)]
    (set selection.anchor (math.max 0 (math.min limit anchor)))
    (set selection.head (math.max 0 (math.min limit head)))
    (set selection.active (not= selection.anchor selection.head))))

(fn clear-text-selection [selection cursor]
  (set selection.anchor cursor)
  (set selection.head cursor)
  (set selection.active false))

(fn selected-text [selection value]
  "Der ausgewählte Teil von value (leer ohne Auswahl)."
  (let [(first last) (text-selection-bounds selection)]
    (if selection.active (value:sub (+ first 1) last) "")))

(fn replace-text-selection [selection value cursor replacement maximum]
  "Auswahl (oder die Stelle cursor) durch replacement ersetzen, höchstens maximum Bytes insgesamt. Liefert
  (values neuer-text neuer-zeiger geändert?); die Auswahl ist danach leer. Zu lange Ersetzungen ändern nichts."
  (let [(first last) (text-selection-bounds selection)
        low (if selection.active first cursor)
        high (if selection.active last cursor)]
    (if (> (+ (- (length value) (- high low)) (length replacement)) (or maximum math.huge))
        (values value cursor false)
        (let [text (.. (value:sub 1 low) replacement (value:sub (+ high 1)))
              after (+ low (length replacement))]
          (clear-text-selection selection after)
          (values text after (not= text value))))))

;; --- Schritte über Zeichen und Wörter (UTF-8) ---

(fn continuation? [byte]
  (and byte (>= byte 128) (< byte 192)))

(fn char-after [value position]
  "Position hinter dem Zeichen, das auf position folgt (am Ende: das Ende)."
  (let [size (length value)]
    (var at (math.min size (+ position 1)))
    (while (and (< at size) (continuation? (value:byte (+ at 1))))
      (set at (+ at 1)))
    at))

(fn char-before [value position]
  "Position vor dem Zeichen, das vor position steht (am Anfang: 0)."
  (var at (math.max 0 (- (math.min position (length value)) 1)))
  (while (and (> at 0) (continuation? (value:byte (+ at 1))))
    (set at (- at 1)))
  at)

(fn word-byte? [value position]
  "Ob das Byte an der 1-basierten Stelle position zu einem Wort gehört (Buchstabe, Ziffer, _ oder Nicht-ASCII)."
  (let [byte (value:byte position)]
    (and byte (or (>= byte 128) (not= (string.match (value:sub position position) "[%w_]") nil)))))

(fn word-after [value position]
  "Ende des Worts ab position: erst Nicht-Wortzeichen überspringen, dann das Wort."
  (let [size (length value)]
    (var at position)
    (while (and (< at size) (not (word-byte? value (+ at 1)))) (set at (+ at 1)))
    (while (and (< at size) (word-byte? value (+ at 1))) (set at (+ at 1)))
    at))

(fn word-before [value position]
  "Anfang des Worts vor position."
  (var at (math.min position (length value)))
  (while (and (> at 0) (not (word-byte? value at))) (set at (- at 1)))
  (while (and (> at 0) (word-byte? value at)) (set at (- at 1)))
  at)

(fn word-bounds [value position]
  "(values von bis) des Worts, das position berührt (für Doppelklick); ohne Wort (values position position)."
  (let [size (length value)]
    (var low position)
    (var high position)
    (while (and (> low 0) (word-byte? value low)) (set low (- low 1)))
    (while (and (< high size) (word-byte? value (+ high 1))) (set high (+ high 1)))
    (values low high)))

{: TextSelection : text-selection : text-selection-bounds : select-text : clear-text-selection : selected-text
 : replace-text-selection : word-byte? : char-after : char-before : word-after : word-before : word-bounds}
