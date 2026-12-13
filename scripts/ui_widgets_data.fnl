;; Datenansichten mit Zeilen — Liste und Tabelle auf der gemeinsamen Zeilenansicht. Beide zeigen beliebig viele
;; Zeilen über den Zeilenpool (ui_widgets_pool): 10.000 Zeilen kosten nur die sichtbaren Plätze. Die Auswahl
;; zeichnet die Rolle `table-row` (SELECTED überlebt den Zeiger), die Tabelle hat
;; Spaltenköpfe und feste oder wachsende Spalten.
;;
;;   (local data (require :ui_widgets_data))
;;   (data.add-root :haupt root routes)
;;   (local liste (data.list {:parent root :rect [20 20 320 200]
;;                            :rows [{:label "Alpha" :symbol "file" :marked true}]
;;                            :selection :single :on-select "gewaehlt" :on-activate "geoeffnet"
;;                            :on-drop "verschoben" :drag true}))
;;   (local tabelle (data.table {:parent root :rect [20 240 500 200]
;;                               :columns [{:label "Name" :width 200} {:label "Größe" :grow 1}]
;;                               :rows [{:cells ["a.ui" "1,2 kB"]}]}))
;;   (data.set-rows liste zeilen)  (data.set-selected liste 3)  (data.scroll-to liste 3)
;;
;; Rückrufe des Zeilenwegs: (callback eintrag zeile mods), Doppelklick (callback eintrag zeile nil),
;; Ablegen (callback eintrag von nach). Keine Tabelle je Schritt.
(local {: t} (require :lang))
(local data (require :ui_widgets_data_view))

(fn merge [options extra]
  "Kopie der Angaben mit den zusätzlichen Werten; die Angaben des Aufrufers bleiben unverändert."
  (let [result {}]
    (each [key value (pairs (or options {}))] (tset result key value))
    (each [key value (pairs extra)] (tset result key value))
    result))

(fn list [options]
  "Liste: Zeilen mit Text, Symbol, Farbe und Marke, Auswahl, Tastatur, Doppelklick, Ziehen, Bildlauf.
  options wie data_view.create, dazu wie hier beschrieben."
  (let [opts (or options {})]
    (data.create (merge opts {:kind :liste :icon (= opts.icon true) :mark (= opts.mark true)
                              :swatch (= opts.swatch true) :drop (= opts.drag true)}))))

(fn column-cells [columns row]
  "Zellen einer Zeile aus ihren Spalten (row.cells hat Vorrang; sonst die Spaltenkennung)."
  (or row.cells
      (if row.label
          [row.label]
          (let [cells []]
            (each [_ column (ipairs columns)]
              (when (not= column.key nil)
                (table.insert cells (tostring (or (. row column.key) "")))))
            cells))))

(fn table-rows [columns rows]
  "Kopie der Zeilen mit Zellen; sonst bleiben die Zeilen, wie sie sind."
  (let [result []]
    (each [_ row (ipairs (or rows []))]
      (if row.cells
          (table.insert result row)
          (let [copy {}]
            (each [key value (pairs row)] (tset copy key value))
            (set copy.cells (column-cells columns row))
            (table.insert result copy))))
    result))

(fn table [options]
  "Tabelle: Spalten mit Kopf, Zeilen aus :cells (oder den Spaltenkennungen), Auswahl, virtuelle Zeilen.
  options wie data_view.create; :columns ist Pflicht. :rows gilt schon beim Anlegen; die Zellen
  ergänzt die Tabelle vorher aus den Spalten."
  (let [opts (or options {})
        columns (assert opts.columns "ui_widgets_data: Tabelle braucht Spalten")
        labels (fcollect [i 1 (length columns)]
                 (let [column (. columns i)]
                   (or column.label column.key (t :w.data.column {:n i}))))
        header (or opts.header labels)]
    (data.create (merge opts {:kind :tabelle :columns columns :header header
                              :rows (when opts.rows (table-rows columns opts.rows))
                              :icon (= opts.icon true)}))))

(fn set-rows [view rows]
  "Neuer Inhalt; bei einer Tabelle werden die Zellen aus den Spalten ergänzt."
  (if (= view.kind :tabelle)
      (data.set-rows view (table-rows view.columns rows))
      (data.set-rows view rows)))

(fn set-column-width [view index width]
  "Setzt die feste Breite einer Spalte (die übrigen teilen den Rest)."
  (let [column (. view.columns index)]
    (when column
      (set column.width width)
      (set view.column-count (length view.columns))
      (data.place view)))
  view)

{:add-root data.add-root
 :list list
 :table table
 :create data.create
 :set-rows set-rows
 :set-selected data.set-selected
 :selected data.selected
 :selection-indices data.selection-indices
 :set-offset data.set-offset
 :scroll-to data.scroll-to
 :refresh data.refresh
 :finish-drag data.finish-drag
 :set-drop-target data.set-drop-target
 :place data.place
 :remove data.remove
 :set-column-width set-column-width
 :row-of-target data.row-of-target
 :row-selected? data.row-selected?
 :store data.store}
