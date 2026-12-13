;; JSON lesen und schreiben, ohne Engine (setzt nur keys voraus und läuft unter LuaJIT allein). Gebraucht für glTF
;; (den JSON-Teil einer glb lesen und schreiben) und die Antworten des Befehlskanals als JSON.
;;
;;   (local json (require :json_text))
;;   (let [(value cause) (json.decode text)] ...)       ; nil und „JSON: Zeichen 17: …“ bei Fehlern
;;   (json.encode {:nodes (json.array [{:name "A"}]) :scene 0})
;;
;; Werte in Lua: Objekte sind Tabellen mit Textschlüsseln, Felder (Arrays) Tabellen mit der Metatabelle von
;; json.array (so bleibt ein leeres Feld ein Feld), null ist json.null, Zahlen und Texte wie in Lua. Geschrieben wird
;; kompakt, Schlüssel eines Objekts in fester Folge (sorted-keys), Zahlen in der kürzesten Schreibweise, die beim
;; Lesen dieselbe Zahl doppelter Genauigkeit ergibt: gleiche Werte geben Byte für Byte denselben Text. Eine Tabelle
;; ohne Metatabelle mit den Schlüsseln 1 bis n (n > 0) gilt beim Schreiben als Feld, jede andere als Objekt.
(local {: sorted-keys} (require :keys))

(local array-meta {:json :array})
;; null aus JSON: dieser eine Wert (Vergleich mit =).
(local null {:json :null})
;; Tiefe der Verschachtelung beim Lesen und Schreiben (glTF braucht weniger als zehn).
(local depth-limit 256)

(fn array [items]
  "Macht items (Tabelle mit 1 bis n) zum JSON-Feld und liefert sie."
  (setmetatable (or items []) array-meta))

(fn array? [value]
  (and (= (type value) :table) (= (getmetatable value) array-meta)))

;;; Lesen

(local byte string.byte)
(local sub string.sub)

(fn utf8 [code]
  (if (< code 0x80) (string.char code)
      (< code 0x800) (string.char (+ 0xc0 (math.floor (/ code 64))) (+ 0x80 (% code 64)))
      (< code 0x10000) (string.char (+ 0xe0 (math.floor (/ code 4096))) (+ 0x80 (% (math.floor (/ code 64)) 64))
                                    (+ 0x80 (% code 64)))
      (string.char (+ 0xf0 (math.floor (/ code 262144))) (+ 0x80 (% (math.floor (/ code 4096)) 64))
                   (+ 0x80 (% (math.floor (/ code 64)) 64)) (+ 0x80 (% code 64)))))

(fn decode [text]
  "Liest einen JSON-Text: den Wert oder nil und die Ursache mit der Stelle (ab 1)."
  (var pos 1)
  (var failure nil)
  (local size (length text))
  (fn fail [reason]
    (when (not failure) (set failure (.. "JSON: Zeichen " pos ": " reason)))
    nil)
  (fn skip []
    (var b (byte text pos))
    (while (or (= b 32) (= b 9) (= b 10) (= b 13))
      (set pos (+ pos 1))
      (set b (byte text pos))))
  (fn hex4 [at]
    (let [digits (sub text at (+ at 3))]
      (when (digits:find "^%x%x%x%x$") (tonumber digits 16))))
  (fn read-string []
    ;; pos steht auf dem öffnenden Anführungszeichen.
    (set pos (+ pos 1))
    (let [parts []]
      (var start pos)
      (var done false)
      (while (and (not done) (not failure))
        (let [b (byte text pos)]
          (if (= b nil) (fail "Text ohne Ende")
              (= b 34) (do (table.insert parts (sub text start (- pos 1))) (set pos (+ pos 1)) (set done true))
              (< b 32) (fail "Steuerzeichen im Text")
              (= b 92)
              (let [e (byte text (+ pos 1))]
                (table.insert parts (sub text start (- pos 1)))
                (if (= e 34) (table.insert parts "\"") (= e 92) (table.insert parts "\\") (= e 47) (table.insert parts "/")
                    (= e 98) (table.insert parts "\b") (= e 102) (table.insert parts "\f")
                    (= e 110) (table.insert parts "\n") (= e 114) (table.insert parts "\r")
                    (= e 116) (table.insert parts "\t")
                    (= e 117)
                    (let [code (hex4 (+ pos 2))]
                      (if (not code) (fail "\\u ohne vier Hexziffern")
                          (and (>= code 0xd800) (< code 0xdc00))
                          (let [low (and (= (sub text (+ pos 6) (+ pos 7)) "\\u") (hex4 (+ pos 8)))]
                            (if (and low (>= low 0xdc00) (< low 0xe000))
                                (do (table.insert parts (utf8 (+ 0x10000 (* (- code 0xd800) 1024) (- low 0xdc00))))
                                    (set pos (+ pos 6)))
                                (fail "halbes Ersatzpaar")))
                          (table.insert parts (utf8 code)))
                      (set pos (+ pos 4)))
                    (fail "unbekanntes Escape"))
                (set pos (+ pos 2))
                (set start pos))
              (set pos (+ pos 1)))))
      (when (not failure) (table.concat parts))))
  (fn read-number []
    (let [(first last) (text:find "^-?%d+%.?%d*[eE]?[-+]?%d*" pos)
          number (and first (tonumber (sub text first last)))]
      (if (not number) (fail "keine Zahl")
          (do (set pos (+ last 1)) number))))
  (var read-value nil)
  (fn read-list [depth]
    (set pos (+ pos 1))
    (let [items (array [])]
      (skip)
      (if (= (byte text pos) 93) (do (set pos (+ pos 1)) items)
          (do
            (var done false)
            (while (and (not done) (not failure))
              (let [value (read-value (+ depth 1))]
                (when (not failure)
                  (table.insert items value)
                  (skip)
                  (let [b (byte text pos)]
                    (if (= b 44) (set pos (+ pos 1))
                        (= b 93) (do (set pos (+ pos 1)) (set done true))
                        (fail "Komma oder ] erwartet"))))))
            (when (not failure) items)))))
  (fn read-object [depth]
    (set pos (+ pos 1))
    (let [entries {}]
      (skip)
      (if (= (byte text pos) 125) (do (set pos (+ pos 1)) entries)
          (do
            (var done false)
            (while (and (not done) (not failure))
              (skip)
              (if (not= (byte text pos) 34) (fail "Schlüssel erwartet")
                  (let [key (read-string)]
                    (skip)
                    (if failure nil
                        (not= (byte text pos) 58) (fail "Doppelpunkt erwartet")
                        (do
                          (set pos (+ pos 1))
                          (let [value (read-value (+ depth 1))]
                            (when (not failure)
                              (tset entries key value)
                              (skip)
                              (let [b (byte text pos)]
                                (if (= b 44) (set pos (+ pos 1))
                                    (= b 125) (do (set pos (+ pos 1)) (set done true))
                                    (fail "Komma oder } erwartet"))))))))))
            (when (not failure) entries)))))
  (set read-value
       (fn [depth]
         (skip)
         (let [b (byte text pos)]
           (if (> depth depth-limit) (fail "zu tief verschachtelt")
               (= b 123) (read-object depth)
               (= b 91) (read-list depth)
               (= b 34) (read-string)
               (or (= b 45) (and b (>= b 48) (<= b 57))) (read-number)
               (= (sub text pos (+ pos 3)) "true") (do (set pos (+ pos 4)) true)
               (= (sub text pos (+ pos 4)) "false") (do (set pos (+ pos 5)) false)
               (= (sub text pos (+ pos 3)) "null") (do (set pos (+ pos 4)) null)
               (fail (if b "unerwartetes Zeichen" "Text zu Ende"))))))
  (if (not= (type text) :string) (values nil "JSON: kein Text")
      (let [value (read-value 0)]
        (skip)
        (if failure (values nil failure)
            (<= pos size) (values nil (.. "JSON: Zeichen " pos ": Text nach dem Wert"))
            value))))

;;; Schreiben

(fn number-text [x]
  "Die kürzeste Schreibweise, die dieselbe Zahl doppelter Genauigkeit ergibt; ganze Zahlen ohne Punkt."
  (if (or (not= x x) (= x math.huge) (= x (- math.huge))) nil
      (and (= x (math.floor x)) (< (math.abs x) 1e15)) (if (and (= x 0) (< (/ 1 x) 0)) "0" (string.format "%d" x))
      (do
        (var found nil)
        (for [digits 15 17 &until found]
          (let [text (string.format (.. "%." digits "g") x)]
            (when (= (tonumber text) x) (set found text))))
        found)))

(fn escape [text]
  (.. "\"" (text:gsub "[%z\1-\31\\\"]" (fn [char]
                                         (if (= char "\\") "\\\\" (= char "\"") "\\\"" (= char "\n") "\\n"
                                             (= char "\t") "\\t" (= char "\r") "\\r"
                                             (string.format "\\u%04x" (byte char)))))
      "\""))

(fn list-like? [value]
  "Ob eine Tabelle ohne Metatabelle genau die Schlüssel 1 bis n (n > 0) hat."
  (let [n (length value)]
    (and (> n 0) (= (accumulate [count 0 _ (pairs value)] (+ count 1)) n))))

(fn encode-into [value parts depth]
  (let [kind (type value)]
    (if (> depth depth-limit) (error "JSON: zu tief verschachtelt" 0)
        (= value null) (table.insert parts "null")
        (= kind :string) (table.insert parts (escape value))
        (= kind :boolean) (table.insert parts (if value "true" "false"))
        (= kind :number) (table.insert parts (or (number-text value) (error "JSON: keine endliche Zahl" 0)))
        (and (= kind :table) (or (array? value) (and (= (getmetatable value) nil) (list-like? value))))
        (do
          (table.insert parts "[")
          (for [index 1 (length value)]
            (when (> index 1) (table.insert parts ","))
            (encode-into (. value index) parts (+ depth 1)))
          (table.insert parts "]"))
        (= kind :table)
        (do
          (table.insert parts "{")
          (each [index key (ipairs (sorted-keys value))]
            (when (not= (type key) :string) (error (.. "JSON: Schlüssel " (tostring key) " ist kein Text") 0))
            (when (> index 1) (table.insert parts ","))
            (table.insert parts (escape key))
            (table.insert parts ":")
            (encode-into (. value key) parts (+ depth 1)))
          (table.insert parts "}"))
        (error (.. "JSON: ein Wert vom Typ " kind " lässt sich nicht schreiben") 0))))

(fn encode [value]
  "Der Wert als kompakter JSON-Text (Fehler, wenn er sich nicht schreiben lässt: Funktion, Unendliches, Kreis über die
  Tiefe)."
  (let [parts []]
    (encode-into value parts 0)
    (table.concat parts)))

{: decode : encode : array : array? : null : number-text}
