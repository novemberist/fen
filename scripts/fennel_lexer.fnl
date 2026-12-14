;; Fennel-Syntaxfärbung in Zeilen und Wörtern, ohne den Code auszuführen.
;; Jede Zeile zerfällt lückenlos in Teile (FennelToken) mit einer Rolle:
;;   :comment  Zeilenkommentar ab ;
;;   :string   Zeichenkette, auch mehrzeilig
;;   :number   Zahl
;;   :keyword  Fennels Schlüsselliteral :name (das einen Text ergibt)
;;   :special  Sonderform (fn, let, if, set …)
;;   :macro    eingebautes Makro (when, each, -> …) und die Makro-Sonderformen (macro, import-macros …)
;;   :constant nil, true, false, ... und GROSSBUCHSTABEN
;;   :call     Name in Rufstellung hinter einer öffnenden Klammer
;;   :name     sonstiger Name (Bezeichner; die Rolle :plain tragen nur Leerraum und Satzzeichen)
;;   :bracket  ( ) [ ] { }
;;   :error    ein Text, der bis zum Dateiende offen bleibt
;;   :plain    Leerraum und sonstige Satzzeichen (ohne eigene Farbe; nimmt die Farbe der Namen an)
;; Texte tragen ihren Zustand von Zeile zu Zeile; mehrzeilige Kommentare gibt es in Fennel nicht. Der Lexer wertet
;; nicht aus: Ein Name, der einer Sonderform gleicht, wird wie diese gefärbt, und selbst angelegte Makros kennt er
;; nicht; nur die eingebauten stehen in der Liste.
;; Zerlegen mit festem Anker statt Reststücke abzuschneiden, verlustfrei, unveränderter Text lässt die Zeilen stehen.
;; Rein, ohne Engine. Eigene Typnamen, weil Typen über alle Skripte gelten.
(import-macros {: mutable-struct : struct} :types-macros)

(struct FennelToken [value role])
(struct FennelLine [value tokens start])
(mutable-struct FennelDocument [value lines])
(mutable-struct FennelLexState [open])

;; Sonderformen (Fennel-Referenz): Namen, die eine Anweisung beginnen und nicht als Makro expandieren.
(local specials {})
(each [_ word (ipairs ["and" "break" "do" "eval-compiler" "fn" "for" "global" "hashfn" "if" "lambda"
                       "length" "let" "local" "lua" "not" "or" "pick-values" "quote" "require" "set" "tset"
                       "unquote" "values" "var" "while"])]
  (tset specials word true))

;; Eingebaute Makros und die Makro-Sonderformen; sie tragen die Rolle :macro. Eigene Makros eines Skripts kennt der
;; Lexer nicht (er führt nichts aus).
(local macro-forms {})
(each [_ word (ipairs ["->" "->>" "-?>" "-?>>" "?." "case" "case-try" "collect" "comment" "doto" "each"
                       "faccumulate" "fcollect" "icollect" "import-macros" "macro" "macros" "match"
                       "match-try" "require-macros" "set-forcibly!" "type" "when" "with-open"])]
  (tset macro-forms word true))

(local constants {"nil" true "true" true "false" true "..." true})
(local word-start "[%a_%-%?%*%+%/%<%>%=%!%&%|%$%^%.~\192-\255]")
(local word-body "[%w_%-%?%*%+%/%<%>%=%!%&%|%$%^%.~\128-\255]*")

(fn fennel-document []
  "Leeres Dokument; tokenize-fennel füllt es."
  (FennelDocument nil []))

(fn append-token [tokens value role]
  (when (> (length value) 0)
    (table.insert tokens (FennelToken value role))))

(fn number-at [line at]
  "Der Zahlenteil, der bei at beginnt (hex, mit Exponent, mit Bruch, ganze Zahl) oder nil."
  (or (line:match "^0[xX]%x+" at)
      (line:match "^%d+%.?%d*[eE][%+%-]?%d+" at)
      (line:match "^%d+%.?%d*" at)
      (line:match "^%.%d+" at)))

(fn scan-string [line at]
  "Stelle hinter dem Text, der bei at mit \" beginnt, und ob er in dieser Zeile schließt."
  (let [size (length line)]
    (var stop (+ at 1))
    (var escaped false)
    (var closed false)
    (while (and (<= stop size) (not closed))
      (let [character (line:sub stop stop)]
        (if escaped (set escaped false)
            (= character "\\") (set escaped true)
            (= character "\"") (set closed true)))
      (set stop (+ stop 1)))
    (values stop closed)))

(fn call-position? [line at]
  "Ob das Wort bei at in Rufstellung steht (davor nur Leerraum und eine öffnende Klammer)."
  (let [before (line:sub 1 (- at 1))]
    (and (> at 1) (not= nil (before:match "%(%s*$")))))

(fn word-role [line at word]
  (if (. specials word) :special
      (. macro-forms word) :macro
      (. constants word) :constant
      (not= nil (word:match "^[%u_][%u%d_%-]*$")) :constant
      (call-position? line at) :call
      :name))

(fn bracket? [character]
  "Ob das Zeichen eine der drei Klammerarten ist."
  (or (= character "(") (= character ")")
      (= character "[") (= character "]")
      (= character "{") (= character "}")))

(fn tokenize-line [state line start]
  "Zerlegt eine Zeile; state trägt einen offenen mehrzeiligen Text."
  (let [tokens []
        size (length line)]
    (var at 1)
    (while (<= at size)
      (if state.open
          ;; Innerhalb eines Textes: bis zum schließenden Anführungszeichen oder zum Zeilenende.
          (let [(stop closed) (scan-string line (- at 1))]
            (append-token tokens (line:sub at (- stop 1)) :string)
            (if closed
                (do (set state.open false) (set at stop))
                (set at (+ size 1))))
          (= (line:sub at at) ";")
          (do (append-token tokens (line:sub at) :comment)
              (set at (+ size 1)))
          (= (line:sub at at) ":")
          (let [word (line:match (.. "^" word-start word-body) (+ at 1))]
            (if word
                (do (append-token tokens (.. ":" word) :keyword)
                    (set at (+ at 1 (length word))))
                (do (append-token tokens ":" :plain)
                    (set at (+ at 1)))))
          (bracket? (line:sub at at))
          (do (append-token tokens (line:sub at at) :bracket)
              (set at (+ at 1)))
          (= (line:sub at at) "\"")
          (let [(stop closed) (scan-string line at)]
            (append-token tokens (line:sub at (- stop 1)) :string)
            (set state.open (not closed))
            (set at stop))
          (number-at line at)
          (let [number (number-at line at)]
            (append-token tokens number :number)
            (set at (+ at (length number))))
          (not= nil (line:match (.. "^" word-start) at))
          (let [word (line:match (.. "^" word-start word-body) at)]
            (append-token tokens word (word-role line at word))
            (set at (+ at (length word))))
          (not= nil (line:match "^%s" at))
          (let [space (line:match "^%s+" at)]
            (append-token tokens space :plain)
            (set at (+ at (length space))))
          ;; Sonstiges: ein Zeichen (bei UTF-8 alle Bytes des Zeichens).
          (let [lead (line:byte at)
                width (if (>= lead 240) 4 (>= lead 224) 3 (>= lead 192) 2 1)]
            (append-token tokens (line:sub at (+ at width -1)) :plain)
            (set at (+ at width)))))
    (FennelLine line tokens start)))

(fn plain-line [line start]
  "Eine Zeile ohne Zerlegung: ein Teil der Rolle :plain (oder keiner, wenn sie leer ist)."
  (let [tokens []]
    (when (> (length line) 0) (append-token tokens line :plain))
    (FennelLine line tokens start)))

(fn mark-open-error [document]
  "Der Text, der am Dateiende noch offen ist, wird zur Rolle :error: Sein letzter Teil in der letzten Zeile mit
  einem Text trägt die Rolle; Zeilen ohne Teile werden übersprungen. Mehrzeilige Texte bleiben sonst :string."
  (var done false)
  (for [line-index (length document.lines) 1 -1 &until done]
    (let [tokens (or (. document.lines line-index :tokens) [])]
      (for [index (length tokens) 1 -1 &until done]
        (let [token (. tokens index)]
          (when (= token.role :string)
            (tset tokens index (FennelToken token.value :error))
            (set done true)))))))

(fn tokenize-plain [document value]
  "Zerlegt value in document.lines ohne Hervorhebung: je Zeile ein Teil :plain. Für Textdokumente, die kein Fennel
  sind (project.game, .md, .txt, .json, .ui und weitere); die Anzeige bleibt dieselbe, nur ohne Syntaxfarben.
  Liefert true bei Änderung wie tokenize-fennel."
  (let [value (or value "")]
    (when (not= document.value value)
      (set document.value value)
      (for [index (length document.lines) 1 -1]
        (tset document.lines index nil))
      (var at 1)
      (var done false)
      (while (not done)
        (let [stop (value:find "\n" at true)
              finish (if stop (- stop 1) (length value))]
          (table.insert document.lines (plain-line (value:sub at finish) (- at 1)))
          (set done (= stop nil))
          (when stop (set at (+ stop 1))))))
    true))

(fn tokenize-fennel [document value]
  "Zerlegt value in document.lines; liefert true, wenn sich etwas geändert hat (unveränderter Text lässt die
  Zeilen und Teile unberührt)."
  (let [value (or value "")]
    (when (not= document.value value)
      (set document.value value)
      (for [index (length document.lines) 1 -1]
        (tset document.lines index nil))
      (let [state (FennelLexState false)]
        (var at 1)
        (var done false)
        (while (not done)
          (let [stop (value:find "\n" at true)
                finish (if stop (- stop 1) (length value))]
            (table.insert document.lines (tokenize-line state (value:sub at finish) (- at 1)))
            (set done (= stop nil))
            (when stop (set at (+ stop 1)))))
        (when state.open (mark-open-error document)))
      true)))


{: FennelToken : FennelLine : FennelDocument : specials : macro-forms : fennel-document : tokenize-fennel : tokenize-plain}
