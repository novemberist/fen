;; Zeilenpool für große Listen über den Rollbereich. Statt 10.000 Elemente hält die Liste nur so viele
;; Zeilen wie sichtbar sind; je Bildlauf bekommen die Plätze neuen Text. Reine Rechnung ohne Engine:
;;
;;   (pool.range {:scroll 0 :row-height 24 :height 200 :rows 10000})   → 1, 9
;;   (pool.plan state {:scroll 24 :row-height 24 :height 200 :rows 10000 :slots 10})
;;     → {:first 2 :last 10 :updates [[1 10]]}     ; nur die neu sichtbare Zeile 10 bekommt Platz 1
;;
;; Die Plätze sind ein Ring: Zeile z liegt auf Platz (z-1) mod slots + 1, wie die Zeilenringe des Zellrasters.
;; So schreibt ein Bildlauf um eine Zeile genau einen Platz neu, die übrigen Zeilen behalten ihre Exemplare. springt
;; der Bildlauf weiter als die Zahl der Plätze, werden alle sichtbaren Plätze geschrieben.
(local EMPTY {:first 0 :last -1 :updates []})

(fn range [config]
  "Erste und letzte sichtbare Zeile (ab 1, einschließlich) bei config {:scroll :row-height :height :rows}.
  Höhe 0 liefert keine Zeile (first 1, last 0)."
  (let [scroll (math.max 0 (or config.scroll 0))
        row-height (or config.row-height 0)
        height (or config.height 0)
        rows (math.max 0 (or config.rows 0))]
    (if (or (<= row-height 0) (<= height 0) (= rows 0))
        (values 1 0)
        (let [first (math.min rows (+ 1 (math.floor (/ scroll row-height))))
              last (math.min rows (+ 1 (math.floor (/ (+ scroll height -1e-6) row-height))))]
          (values first (math.max first last))))))

(fn slot-of [row slots]
  "Ringplatz einer Zeile (ab 1)."
  (if (<= slots 0) 0 (+ 1 (% (- row 1) slots))))

(fn plan [state config]
  "Neue sichtbare Zeilen und die Plätze, die neuen Text brauchen. state hält :lines (Platz → Zeile) und :slots.
  Liefert {:first :last :updates [[Platz Zeile] …]}; state wird fortgeschrieben."
  (let [(first last) (range config)
        slots (or config.slots 0)
        lines (or state.lines {})
        updates []]
    (when (or (not= state.slots slots) (not= state.first first) (not= state.last last))
      ;; Erster Lauf, andere Platzfolge oder gleicher Bereich: alles vergleichen, nur Geändertes schreiben.
      (set state.slots slots)
      (for [row first last]
        (let [slot (slot-of row slots)]
          (when (and (> slot 0) (not= (. lines slot) row))
            (tset lines slot row)
            (table.insert updates [slot row]))))
      ;; Zeilen, die nicht mehr sichtbar sind, geben ihren Platz frei (für den nächsten Bildlauf).
      (for [slot 1 (math.max slots 0)]
        (let [row (. lines slot)]
          (when (and row (or (< row first) (> row last))) (tset lines slot nil)))))
    (set state.first first)
    (set state.last last)
    (set state.lines lines)
    {:first first :last last :updates updates}))

(fn reset [state]
  "Vergisst die Belegung (nach einem neuen Inhalt der Liste)."
  (set state.lines {})
  (set state.first nil)
  (set state.last nil)
  state)

(fn empty? [plan]
  (= (length plan.updates) 0))

{:range range :slot-of slot-of :plan plan :reset reset :empty? empty?}
