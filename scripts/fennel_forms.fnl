;; Formen der obersten Ebene einer Fennel-Datei mit ihren Bytebereichen. Der Lexer (fennel_lexer) zerlegt den Text in
;; Zeilen und Teile; hier zählen nur Klammern außerhalb von Texten und Kommentaren. Jede Form trägt Anfang und Ende
;; (Bytepositionen ab 0, Ende ausschließlich), ihre Zeile, ob sie schließt, und für benannte Formen Art und Name; eine
;; Methode trägt die Typen ihrer Signatur. Eine Änderung ersetzt genau den Bereich einer Form, der Rest des Textes
;; bleibt Byte für Byte stehen. Rein, ohne Engine; unvollständige Texte liefern eine offene Form bis zum Ende, nie einen
;; Fehler.
;;
;;   (local forms (require :fennel_forms))
;;   (local doc (forms.read text))
;;   (local first (forms.find doc :component "Player"))
;;   (forms.replace text first "…")          ; Text mit ersetztem Bereich, sonst unverändert
;;   (forms.types first)                     ; Typen der Signatur einer method-Form
;;
;; Nur Liste (…) auf der obersten Ebene wird eine Form; Vektoren und Tabellen ebenso (ihre Art ist dann nil). Ein
;; Leserzeichen (#_, #(, ') bleibt außerhalb des Bereichs; die Ansicht fasst nur benannte Formen an.
(local lexer (require :fennel_lexer))

(local OPEN {"(" true "[" true "{" true})
(local CLOSE {")" true "]" true "}" true})
;; Formen mit einem Namen an zweiter Stelle: das Makro, das sie anlegt, und die Bindungen.
(local NAMED {:component true :method true :generic true :fn true :local true :var true
              :struct true :mutable-struct true :abstract true :macro true})

(fn token-table [text]
  "Alle Teile des Textes mit Byteposition (ab 0) und Zeile (ab 1) in einer Folge."
  (let [document (lexer.fennel-document)
        tokens []]
    (lexer.tokenize-fennel document (or text ""))
    (each [index line (ipairs document.lines)]
      (var offset line.start)
      (each [_ token (ipairs line.tokens)]
        (table.insert tokens {:value token.value :role token.role :start offset :line index})
        (set offset (+ offset (length token.value)))))
    tokens))

(fn delimiter? [value]
  (let [lead (value:sub 1 1)]
    (or (. OPEN lead) (. CLOSE lead))))

(fn atom? [token]
  "Ein Zeichen oder Wort, das kein Trenner, Leerraum, Kommentar oder Text ist."
  (and (not= token.role :comment) (not= token.role :string)
       (not= nil (token.value:find "%S"))
       (not (delimiter? token.value))))

(fn atoms [tokens from to limit]
  "Die ersten limit Atome der Teile mit Start in [from, to)."
  (let [result []]
    (for [index 1 (length tokens)
          &until (or (>= (length result) limit) (>= (. tokens index :start) to))]
      (let [token (. tokens index)]
        (when (and (>= token.start from) (atom? token))
          (table.insert result token))))
    result))

(fn find-token [tokens from to value]
  "Der erste Teil mit diesem Wert im Bereich."
  (var found nil)
  (for [index 1 (length tokens) &until (or found (>= (. tokens index :start) to))]
    (let [token (. tokens index)]
      (when (and (>= token.start from) (= token.value value)) (set found token))))
  found)

(fn cleaned [tokens from to]
  "Der Text des Bereichs, in dem Kommentare und Texte zu Leerraum werden (für die Signatur)."
  (let [parts []]
    (for [index 1 (length tokens) &until (>= (. tokens index :start) to)]
      (let [token (. tokens index)]
        (when (>= token.start from)
          (table.insert parts (if (or (= token.role :comment) (= token.role :string))
                                 (string.rep " " (length token.value))
                                 token.value)))))
    (table.concat parts)))

(fn words [text]
  (let [result []]
    (each [word (text:gmatch "[^%s%(%)%[%]{}]+")] (table.insert result word))
    result))

(fn signature-types [tokens form]
  "Die Typen der Signatur einer method-Form: je Glied (name Typ) der zweite Name."
  (let [types []
        open (find-token tokens form.start form.stop "[")]
    (when open
      (let [text (cleaned tokens open.start form.stop)
            open-at (text:find "%[")
            close-at (and open-at (text:find "%]" open-at))
            stop (or close-at (length text))]
        (var depth 0)
        (var inner nil)
        (for [index (+ (or open-at 1) 1) (- stop 1)]
          (let [character (text:sub index index)]
            (if (or (= character "(") (= character "[") (= character "{"))
                (do
                  (set depth (+ depth 1))
                  (when (and (= character "(") (= depth 1)) (set inner (+ index 1))))
                (or (= character ")") (= character "]") (= character "}"))
                (do
                  (when (and (= character ")") (= depth 1) inner)
                    (let [parts (words (text:sub inner (- index 1)))]
                      (when (>= (length parts) 2) (table.insert types (. parts 2))))
                    (set inner nil))
                  (set depth (- depth 1))))))))
    types))

(fn head [tokens form]
  "Art und Name einer Form aus ihren ersten beiden bedeutenden Teilen. Folgt auf die Art ein Trenner, gibt es keinen
  Namen (etwa (local {: a 1} …)); ein Vektor oder eine Tabelle auf der obersten Ebene hat keine Art."
  (var kind nil)
  (var second nil)
  (var state 0)
  (for [index 1 (length tokens) &until (>= (. tokens index :start) form.stop)]
    (let [token (. tokens index)]
      (when (and (>= token.start (+ form.start 1)) (not= token.role :comment)
                 (not= token.role :string) (not= nil (token.value:find "%S")))
        (if (= state 0)
            (do
              (set state 1)
              (if (delimiter? token.value) (set state 2) (set kind token.value)))
            (= state 1)
            (do
              (set state 2)
              (when (not (delimiter? token.value)) (set second token.value)))))))
  (when (not= form.character "(") (set kind nil) (set second nil))
  (values kind (and kind (. NAMED kind) second)))

(fn read [text]
  "Liest den Text: {:text :tokens :forms}. Formen sind {:start :stop :line :closed :kind :name :types}."
  (let [text (or text "")
        tokens (token-table text)
        forms []
        stack []]
    (each [token-index token (ipairs tokens)]
      ;; Klammern tragen die eigene Rolle :bracket; Leerraum und übrige Satzzeichen :plain.
      (when (or (= token.role :plain) (= token.role :bracket))
        (let [value token.value]
          (for [index 1 (length value)]
            (let [character (value:sub index index)
                  at (+ token.start index -1)]
              (if (. OPEN character)
                  (do
                    (table.insert stack {:character character :start at})
                    (when (= (length stack) 1)
                      (table.insert forms {:start at :stop nil :line token.line :closed false
                                           :character character :first token-index})))
                  (and (. CLOSE character) (> (length stack) 0))
                  (do
                    (table.remove stack)
                    (when (= (length stack) 0)
                      (let [form (. forms (length forms))]
                        (set form.stop (+ at 1))
                        (set form.closed true))))))))))
    (each [_ form (ipairs forms)]
      (when (not form.stop) (set form.stop (length text))))
    (each [_ form (ipairs forms)]
      (let [(kind name) (head tokens form)]
        (set form.kind kind)
        (set form.name name)
        (when (= kind :method) (set form.types (signature-types tokens form)))))
    {:text text :tokens tokens :forms forms}))

(fn form-text [text form]
  (text:sub (+ form.start 1) form.stop))

(fn replace [text form replacement]
  "Der Text mit dem Bereich der Form ersetzt; davor und danach Byte für Byte unverändert."
  (.. (text:sub 1 form.start) (or replacement "") (text:sub (+ form.stop 1))))

(fn insert [text offset addition]
  "Der Text mit addition an der Byteposition offset (ab 0)."
  (.. (text:sub 1 offset) (or addition "") (text:sub (+ offset 1))))

(fn find [document kind name]
  "Die erste Form dieser Art mit diesem Namen."
  (var found nil)
  (each [_ form (ipairs document.forms) &until found]
    (when (and (= form.kind kind) (= form.name name)) (set found form)))
  found)

(fn find-all [document kind name]
  "Alle Formen dieser Art (name nil: jede dieser Art)."
  (let [result []]
    (each [_ form (ipairs document.forms)]
      (when (and (= form.kind kind) (or (= name nil) (= form.name name)))
        (table.insert result form)))
    result))

(fn has-type? [form type-name]
  (var found false)
  (each [_ name (ipairs (or form.types [])) &until found]
    (when (= name type-name) (set found true)))
  found)

(fn line-of [text offset]
  "Zeile (ab 1) einer Byteposition: die Zahl der Zeilenwechsel davor plus eins."
  (var count 1)
  (for [at 1 (math.min (length text) (or offset 0))]
    (when (= (text:byte at) 10) (set count (+ count 1))))
  count)

(fn offset-line [document offset]
  "Zeile (ab 1) einer Byteposition, aus den Teilen (ohne erneutes Zählen)."
  (let [tokens document.tokens]
    (var found 1)
    (for [index 1 (length tokens) &until (> (. tokens index :start) offset)]
      (set found (. tokens index :line)))
    found))

(fn form-at-line [document line]
  "Die oberste Form, die diese Zeile enthält."
  (var found nil)
  (each [_ form (ipairs document.forms) &until found]
    (when (>= line form.line)
      (let [last (offset-line document (- form.stop 1))]
        (when (<= line last) (set found form)))))
  found)

{: read : form-text : replace : insert : find : find-all : has-type? : line-of : offset-line
 : form-at-line : signature-types}
