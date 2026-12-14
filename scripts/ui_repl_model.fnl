;; Reine Rechnung der Fennel-Eingabezeile (Editor-Konsole). Prüft, ob Klammern, Zeichenketten und Kommentare geschlossen
;; sind (dann wertet Eingabe aus, sonst gilt die Zeile als Fortsetzung), führt den Verlauf und formt die Zeilen für die
;; Konsole. Ohne Engine und ohne Dateizugriff; der Aufrufer merkt den Verlauf und schreibt ihn.
;;
;;   (repl.balanced? "(+ 1 2)")        → true
;;   (repl.balanced? "(let [x 1]")     → false   (offene Klammer)
;;   (repl.add-history history "…")    → neuer Verlauf (höchstens 200 Zeilen, keine Doppelten am Ende)
;;   (repl.history-text state)         → Text der gewählten Verlaufszeile oder der angefangene Entwurf

(local QUOTE 34)
(local BACKSLASH 92)
(local SEMICOLON 59)
(local NEWLINE 10)
(local MAX-HISTORY 200)

(local OPEN {40 true 91 true 123 true})
(local CLOSE {41 true 93 true 125 true})

(fn balanced? [text]
  "Ob alle Klammern geschlossen sind und keine Zeichenkette offen bleibt. Ein Kommentar am Ende zählt als
  geschlossen (er endet mit der Zeile)."
  (var depth 0)
  (var in-string false)
  (var in-comment false)
  (var escaped false)
  (let [source (or text "")]
    (for [i 1 (length source) &until (< depth 0)]
      (let [code (string.byte source i)]
        (if in-comment
            (when (= code NEWLINE) (set in-comment false))
            escaped
            (set escaped false)
            in-string
            (if (= code BACKSLASH)
                (set escaped true)
                (= code QUOTE)
                (set in-string false))
            (= code SEMICOLON)
            (set in-comment true)
            (= code QUOTE)
            (set in-string true)
            (. OPEN code)
            (set depth (+ depth 1))
            (. CLOSE code)
            (set depth (- depth 1))))))
  (and (not in-string) (= depth 0)))

(fn trim [text]
  (let [source (or text "")]
    (or (source:match "^%s*(.-)%s*$") "")))

(fn add-history [history line]
  "Hängt eine nicht leere Zeile an den Verlauf, höchstens 200; eine Wiederholung am Ende bleibt einmal."
  (let [line (trim line)
        copy []]
    (each [_ entry (ipairs (or history []))] (table.insert copy entry))
    (when (and (> (length line) 0)
               (not= line (. copy (length copy))))
      (table.insert copy line)
      (when (> (length copy) MAX-HISTORY) (table.remove copy 1)))
    copy))

(fn history-text [state]
  "Text, den die Eingabezeile beim Blättern zeigen soll: die gewählte Verlaufszeile oder der Entwurf."
  (let [history (or state.history [])
        index (or state.index (+ (length history) 1))]
    (if (and (>= index 1) (<= index (length history)))
        (. history index)
        (or state.draft ""))))

(fn history-step [state direction]
  "Blättert im Verlauf: -1 aufwärts (älter), 1 abwärts (neuer); am Ende kommt der Entwurf zurück. Liefert den
  neuen Zustand {:history :index :draft}."
  (let [history (or state.history [])
        count (length history)
        current (or state.index (+ count 1))
        draft (if (>= current (+ count 1)) (or state.draft "") (or state.draft ""))
        next-index (math.max 1 (math.min (+ count 1) (+ current direction)))]
    {:history history :index next-index :draft draft}))

(fn lines-of [text]
  "Zerlegt einen Text an Zeilenumbrüchen. Ein abschließender Umbruch erzeugt keine leere Zeile; leerer Text ergibt
  keine Zeile."
  (let [source (or text "")
        lines []]
    (when (> (length source) 0)
      (let [full (if (= (string.sub source -1) "\n") source (.. source "\n"))]
        (each [line (string.gmatch full "([^\n]*)\n")] (table.insert lines line))))
    lines))

{:balanced? balanced? :trim trim :add-history add-history :history-text history-text
 :history-step history-step :lines-of lines-of}
