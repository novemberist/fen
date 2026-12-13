;; Literale Textsuche mit Groß-/Kleinschreibung (nur ASCII) und ganzen Wörtern, Ersetzen. Ohne Leiste, ohne Engine.
;; Treffer sind (values von bis) in Bytepositionen wie in text_selection.fnl: von zählt ab 0 (Byte vor dem Treffer),
;; bis ist das letzte Byte des Treffers (1-basiert), also bis - von = Länge.
(local {: word-byte?} (require :text_selection))

(fn whole-word-at? [source first last]
  "Ob der Treffer first..last (1-basiert) nicht an Wortzeichen grenzt."
  (and (not (word-byte? source (- first 1))) (not (word-byte? source (+ last 1)))))

(fn find-text [value query cursor case-sensitive whole-word]
  "Erster Treffer ab der Bytestelle cursor (nil: 0). Leere Suche findet nichts."
  (when (> (length query) 0)
    (let [source (if case-sensitive value (value:lower))
          needle (if case-sensitive query (query:lower))]
      (var at (+ (math.max 0 (or cursor 0)) 1))
      (var found-first nil)
      (var found-last nil)
      (while (and (<= at (length source)) (not found-first))
        (let [(first last) (source:find needle at true)]
          (if (not first) (set at (+ (length source) 1))
              (or (not whole-word) (whole-word-at? source first last))
              (do (set found-first (- first 1)) (set found-last last))
              (set at (+ first 1)))))
      (values found-first found-last))))

(fn find-text-wrapping [value query cursor case-sensitive whole-word]
  "Wie find-text, aber ohne Treffer hinter cursor beginnt die Suche am Anfang. Dritter Wert: ob umgebrochen wurde."
  (let [(first last) (find-text value query cursor case-sensitive whole-word)]
    (if first (values first last false)
        (> (or cursor 0) 0)
        (let [(wrapped-first wrapped-last) (find-text value query 0 case-sensitive whole-word)]
          (values wrapped-first wrapped-last (not= wrapped-first nil)))
        (values nil nil false))))

(fn find-text-before [value query cursor case-sensitive whole-word]
  "Letzter Treffer, der vor cursor endet; sonst der letzte im ganzen Text (dritter Wert: umgebrochen)."
  (var best-first nil)
  (var best-last nil)
  (var any-first nil)
  (var any-last nil)
  (var at 0)
  (var done false)
  (while (not done)
    (let [(first last) (find-text value query at case-sensitive whole-word)]
      (if (not first) (set done true)
          (do (when (<= last cursor) (set best-first first) (set best-last last))
              (set any-first first)
              (set any-last last)
              (set at (+ first 1))))))
  (if best-first (values best-first best-last false)
      (values any-first any-last (not= any-first nil))))

(fn count-text [value query case-sensitive whole-word]
  "Zahl der Treffer (ohne Überlappung)."
  (var at 0)
  (var count 0)
  (var done false)
  (while (not done)
    (let [(first last) (find-text value query at case-sensitive whole-word)]
      (if first (do (set count (+ count 1)) (set at last)) (set done true))))
  count)

(fn replace-all-text [value query replacement case-sensitive whole-word]
  "(values neuer-text anzahl): alle Treffer ersetzt, ersetzter Text wird nicht neu durchsucht."
  (let [parts []]
    (var at 0)
    (var count 0)
    (var done false)
    (while (not done)
      (let [(first last) (find-text value query at case-sensitive whole-word)]
        (if first
            (do (table.insert parts (value:sub (+ at 1) first))
                (table.insert parts replacement)
                (set count (+ count 1))
                (set at last))
            (set done true))))
    (table.insert parts (value:sub (+ at 1)))
    (values (table.concat parts) count)))

(fn replace-match-text [value first last replacement]
  "Den Treffer first..last durch replacement ersetzen: (values neuer-text ende-des-ersetzten-teils)."
  (values (.. (value:sub 1 first) replacement (value:sub (+ last 1))) (+ first (length replacement))))

{: find-text : find-text-wrapping : find-text-before : count-text : replace-all-text : replace-match-text}
