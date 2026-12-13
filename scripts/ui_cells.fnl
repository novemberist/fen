;; Zellraster in ui. Prüft die Angaben und legt das Gitter einmal an; danach schreibt das Skript Zellen über die Zeiger
;; aus engine.cells-codes/cells-fore/cells-back und meldet einen Bereich mit engine.cells-changed. Keine Fachlogik:
;; Zeichen, Farben nach Zustand und eine hervorgehobene Zeile sind Angaben des Skripts.
;;
;; Eigenschaften (nur an :cells): :cell-columns und :cell-rows (Pflicht), :column-chars und :column-gap (Zahl oder
;; Folge je Spalte, Vorgabe 1 und 0 Zeichen), :row-height (Zahl oder Folge je Zeile, 0: Zeilenhöhe der Schrift),
;; :hidden-columns (Folge von Spalten ab 1), :background (Elementfläche hinter den Zellen), dazu :font und :size.
(local engine (require :engine))

(local known {:cell-columns true :cell-rows true :column-chars true :column-gap true :row-height true
              :hidden-columns true :background true})
(local cells-keys [:cell-columns :cell-rows :column-chars :column-gap :row-height :hidden-columns :background])

(fn finite? [value]
  (and (= (type value) :number) (= value value) (<= (math.abs value) 3.4028234e38)))
(fn nonnegative? [value] (and (finite? value) (>= value 0)))
(fn whole? [value low high]
  (and (finite? value) (= value (math.floor value)) (>= value low) (<= value high)))
(fn number-or-list [value count label]
  (if (= (type value) :number)
      (assert (nonnegative? value) (.. "ui: " label " muss nicht negativ sein"))
      (do
        (assert (= (type value) :table) (.. "ui: " label " braucht Zahlen oder eine Folge"))
        (assert (= (length value) count) (.. "ui: " label " braucht eine Zahl je Spalte/Zeile"))
        (each [_ v (ipairs value)]
          (assert (nonnegative? v) (.. "ui: " label " muss nicht negativ sein"))))))

(fn validate [props kind]
  (var has-cells false)
  (each [_ key (ipairs cells-keys)]
    (when (not= (. props key) nil) (set has-cells true)))
  (let []
    (when has-cells
      (assert (= kind :cells) "ui: Zellangaben gehören an ein cells-Element"))
    (when (= kind :cells)
      (assert (whole? props.cell-columns 1 1024) "ui: cells braucht cell-columns von 1 bis 1024")
      (assert (whole? props.cell-rows 1 65536) "ui: cells braucht cell-rows von 1 bis 65536")
      (assert (<= (* props.cell-columns props.cell-rows) 1048576) "ui: höchstens 1.048.576 Zellen")
      (when props.column-chars (number-or-list props.column-chars props.cell-columns "column-chars"))
      (when props.column-gap (number-or-list props.column-gap props.cell-columns "column-gap"))
      (when props.row-height (number-or-list props.row-height props.cell-rows "row-height"))
      (when props.hidden-columns
        (assert (= (type props.hidden-columns) :table) "ui: hidden-columns braucht eine Folge")
        (each [_ column (ipairs props.hidden-columns)]
          (assert (whole? column 1 props.cell-columns) "ui: hidden-columns nennt Spalten ab 1")))
      (when (not= props.background nil)
        (assert (= (type props.background) :boolean) "ui: background braucht einen Wahrheitswert")))))

(fn at [value index fallback]
  (if (= (type value) :number) value
      (= (type value) :table) (or (. value index) fallback)
      fallback))

(fn apply [id props]
  (assert props.cell-columns "ui: cells braucht cell-columns")
  (assert props.cell-rows "ui: cells braucht cell-rows")
  (assert (engine.configure-cells id props.cell-columns props.cell-rows props.font props.size)
          "ui: Zellraster nicht anlegbar")
  (when (or props.font props.size) (engine.set-element-font id props.font props.size))
  (for [column 1 props.cell-columns]
    (engine.set-cell-column id column (at props.column-chars column 1) (at props.column-gap column 0)))
  (when props.row-height
    (for [row 1 props.cell-rows]
      (engine.set-cell-row-height id row (at props.row-height row 0))))
  (when props.hidden-columns
    (each [_ column (ipairs props.hidden-columns)]
      (engine.set-cell-column-hidden id column true)))
  (when (not= props.background nil) (engine.set-cells-background id props.background)))

{: known : validate : apply}
