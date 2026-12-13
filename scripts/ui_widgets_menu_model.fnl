;; Menüdaten als reine Rechnung. Ein Menü ist eine Folge von Einträgen (Text, Kürzel, Haken, Symbol, Untermenü,
;; Trenner, gesperrt); hier stehen Höhen, Auswahlschritte, Bildlauf und die Lage eines Untermenüs, ohne Engine,
;; Zeichnen oder Tabellen je Schritt.
;;
;;   (local model (require :ui_widgets_menu_model))
;;   (let [items (model.normalize [{:label "Neu"} {:separator true} {:label "Öffnen" :enabled false}
;;                                 {:label "Sicher" :shortcut "Strg+S"}])
;;         next (model.step items 1 1)]       ; 1 → 4, Trenner und Gesperrtes übersprungen, mit Umlauf
;;     (model.reveal 0 120 140 200))           ; Zeile ins Bild rollen
;;
;; Eintrag mit :swatch [r g b a]: Farbetikett in der Markenspalte (Zeitleiste).
;;
;; Herkunft des Verhaltens: Übernommen aus einem älteren Menü (nur gelesen) sind die Verfahren (Trenner überspringen,
;; Umlauf, Bildlauf mit Pfeilen), kein Quelltext.
(local metrics (require :ui_metrics))
(local DEFAULT-MARGIN 8)

(fn row-height [] (metrics.get :menu-row-height))
(fn separator-height [] (metrics.get :menu-separator-height))

(fn copy [table]
  (let [result {}]
    (each [key value (pairs (or table {}))] (tset result key value))
    result))

(fn normalize [items]
  "Kopie der Einträge mit Vorgaben: :label Text, :enabled an, :separator aus, :id die Beschriftung."
  (let [result []]
    (each [index item (ipairs (or items []))]
      (let [entry (copy item)
            label (or entry.label "")]
        (set entry.label label)
        (set entry.id (or entry.id label index))
        (set entry.enabled (not= entry.enabled false))
        (set entry.separator (= entry.separator true))
        (set entry.checked (= entry.checked true))
        (when (= entry.symbol "") (set entry.symbol nil))
        (when (and (= (type entry.items) :table) (= (length entry.items) 0)) (set entry.items nil))
        (table.insert result entry)))
    result))

(fn selectable? [item]
  "Ob ein Eintrag gewählt werden kann (kein Trenner, nicht gesperrt)."
  (and item (not item.separator) item.enabled))

(fn height-of [item]
  "Höhe einer Zeile in Einheiten: Trenner flach, sonst die Zeilenhöhe."
  (if item.separator (separator-height) (row-height)))

(fn content-height [items]
  "Gesamthöhe der Einträge ohne Rand."
  (var total 0)
  (each [_ item (ipairs items)] (set total (+ total (height-of item))))
  total)

(fn first-selectable [items]
  "Erster wählbarer Eintrag oder 0."
  (var found 0)
  (for [i 1 (length items) &until (> found 0)]
    (when (selectable? (. items i)) (set found i)))
  found)

(fn last-selectable [items]
  "Letzter wählbarer Eintrag oder 0."
  (var found 0)
  (for [i (length items) 1 -1 &until (> found 0)]
    (when (selectable? (. items i)) (set found i)))
  found)

(fn step [items index direction]
  "Nächster wählbarer Eintrag von index aus in Richtung -1 oder +1, mit Umlauf. index 0 beginnt vorn
  beziehungsweise hinten. Liefert 0, wenn keiner wählbar ist."
  (let [count (length items)]
    (if (= count 0)
        0
        (let [start (if (> index 0) index (if (> direction 0) 0 (+ count 1)))
              target (if (= start 0) (first-selectable items) 0)]
          (if (> target 0)
              target
              (do
                (var current start)
                (var found 0)
                (for [_ 1 count &until (> found 0)]
                  (set current (+ (% (+ current direction count -1) count) 1))
                  (when (selectable? (. items current)) (set found current)))
                found))))))

(fn clamp-offset [offset content visible]
  "Bildlauf auf 0 bis Inhalt minus sichtbaren Bereich."
  (math.max 0 (math.min (or offset 0) (math.max 0 (- content visible)))))

(fn reveal [offset top bottom visible]
  "Bildlauf so, dass die Zeile [top, bottom] im Fenster [offset, offset+visible] liegt."
  (if (< top offset)
      top
      (if (> bottom (+ offset visible))
          (- bottom visible)
          (or offset 0))))

(fn row-offsets [items]
  "Oberkante jeder Zeile ab 0 als Liste."
  (let [result []]
    (var y 0)
    (each [_ item (ipairs items)]
      (table.insert result y)
      (set y (+ y (height-of item))))
    result))

(fn row-at [offsets y]
  "Zeile unter der Höhe y (ab 1) oder 0."
  (var found 0)
  (for [i 1 (length offsets)]
    (when (>= y (. offsets i)) (set found i)))
  found)

(fn label-width [measure item]
  "Gemessene Breite der Beschriftung."
  (if item.separator 0 (or (measure item.label) 0)))

(fn shortcut-width [measure item]
  "Gemessene Breite des Kürzels."
  (or (measure (or item.shortcut "")) 0))

(fn has-any? [items key]
  (var found false)
  (each [_ item (ipairs items) &until found]
    (when (. item key) (set found true)))
  found)

(fn width [items measure options]
  "Breite des Menüs aus gemessenen Texten. measure(text) liefert die Breite; options: :padding (6), :check (22),
  :gap (24), :arrow (16), :minimum (120), :right (6). Die Haken- und Pfeilspalten zählen nur, wenn ein Eintrag sie
  braucht; die Kürzelspalte samt Abstand nur bei einem Kürzel."
  (let [opts (or options {})
        padding (or opts.padding 6)
        check (if (or (has-any? items :checked) (has-any? items :symbol) (has-any? items :image-slot)
                      (has-any? items :swatch))
                  (or opts.check 22) 0)
        arrow (if (has-any? items :items) (or opts.arrow 16) 0)
        gap (or opts.gap 24)
        right (or opts.right 6)]
    (var labels 0)
    (var shortcuts 0)
    (var any-shortcut false)
    (each [_ item (ipairs items)]
      (when (not item.separator)
        (set labels (math.max labels (label-width measure item)))
        (let [width (shortcut-width measure item)]
          (when (> width 0) (set any-shortcut true) (set shortcuts (math.max shortcuts width))))))
    (math.max (or opts.minimum 120)
              ;; Ohne Kürzelspalte steht vor dem Pfeil ein Abstand (padding): Der längste Name berührte ihn sonst
              ;; (etwa „Holz und Stein ›“ im Hinzufügen-Menü des Materialreiters).
              (+ padding check labels (if any-shortcut (+ gap shortcuts) (if (> arrow 0) padding 0)) arrow right))))

(fn submenu-x [anchor-x anchor-width width area-width margin]
  "Waagerechte Lage eines Untermenüs: rechts neben dem Eintrag, am Rand nach links ausweichend, dann geklemmt."
  (let [margin (or margin DEFAULT-MARGIN)
        right (+ anchor-x anchor-width -1)
        left (- anchor-x width)]
    (if (<= (+ right width) (- area-width margin))
        right
        (if (>= left margin) left (math.max margin (- area-width width margin))))))

(fn submenu-y [anchor-y height area-height margin]
  "Senkrechte Lage eines Untermenüs am Eintrag, an der Fläche geklemmt (bevorzugt oben bündig)."
  (let [margin (or margin DEFAULT-MARGIN)]
    (math.max margin (math.min anchor-y (- area-height height margin)))))

{:row-height row-height :separator-height separator-height :normalize normalize :selectable? selectable?
 :height-of height-of :content-height content-height :first-selectable first-selectable
 :last-selectable last-selectable :step step :clamp-offset clamp-offset :reveal reveal
 :row-offsets row-offsets :row-at row-at :width width :submenu-x submenu-x :submenu-y submenu-y
 :has-any? has-any?}
