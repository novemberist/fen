;; Zellraster-Ansicht über das Zellraster der Engine. Eine Konsole, ein Log oder ein Muster als cells:
;; 64 Spalten × 512 Zeilen und mehr, Palette des Themas, Zeilenhöhe, Folgen (der Bildlauf bleibt am Ende), Treffer
;; auf eine Zelle. Das Skript schreibt Zeilen über append; die Felder des Gitters hält die Engine (feste Adressen).
;;
;;   (local cells (require :ui_widgets_data_cells))
;;   (local log (cells.create {:parent root :rect [20 20 560 260] :columns 64 :rows 512
;;                             :font fonts.mono :on-hit "zelle"}))
;;   (cells.append log "Zeile eins" {:fore 0})   ; Palettenplatz; 0 ist der Name/Text des Themas
;;   (cells.append-lines log text)  (cells.scroll-to-end log)
;;
;; Rückruf: (callback log zeile spalte zeichen) bei einem Klick auf eine Zelle. Folgen ist an, solange niemand nach
;; oben rollt. Keine Tabelle und keine Closure je Schritt.
(local engine (require :engine))
(local ffi (require :ffi))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local model (require :ui_widgets_data_model))

(local DEFAULT-FORE 0)
(local DEFAULT-BACK -1)
(local metrics (require :ui_metrics))
(local INT-BYTES 4)

(fn store []
  (when (not engine.state.ui-widgets-data-cells)
    (set engine.state.ui-widgets-data-cells {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-data-cells)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "zellen-" state.counter)))

(fn top-root [element]
  (var current element)
  (var top element)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  top)

(fn ensure-watches [parent]
  (let [top (top-root parent)
        entry (and top (widgets.entry-of-root top))]
    (when entry
      (widgets.ensure-root entry.name top entry.routes {:watches [:data-cells]}))
    entry))

(fn user-call [record name a b c]
  (when name
    (let [callback (and record.callbacks (. record.callbacks name))]
      (when callback (callback record a b c)))))

(fn row-height-of [record]
  "Zeilenhöhe in Einheiten; 0 im Gitter heißt die Zeilenhöhe der Schrift."
  (if (> (or record.height 0) 0)
      record.height
      (let [pointer (engine.cells-row-height record.id)
            value (and pointer (tonumber (. pointer 0)))]
        (if (and value (> value 0)) value (* record.size 1.25)))))

(fn probe-bottom [record]
  "Größter Bildlauf, den die Engine zulässt (Probe mit einem sehr großen Wert, danach zurück)."
  (engine.cells-set-scroll record.id 0 1e9)
  (let [(_ y) (engine.cells-scroll record.id)]
    (engine.cells-set-scroll record.id 0 record.offset)
    y))

(fn maximum [record]
  (let [(_ _ _ height) (engine.element-rect record.id)]
    (when (not= height record.rect-h)
      (set record.rect-h height)
      (set record.bottom (probe-bottom record)))
    (math.max 0 (or record.bottom 0))))

(fn update-follow [record]
  (let [maximum (maximum record)]
    (set record.follow (>= record.offset (- maximum 0.5)))
    record.follow))

(fn set-scroll [record value]
  "Setzt den Bildlauf des Gitters (die Engine klemmt ihn); das Folgen bleibt, wie es ist."
  (engine.cells-set-scroll record.id 0 (math.max 0 (or value 0)))
  (let [(_ y) (engine.cells-scroll record.id)]
    (set record.offset y)
    (update-follow record))
  record)

(fn scroll-to-end [record]
  (engine.cells-set-scroll record.id 0 1e9)
  (let [(_ y) (engine.cells-scroll record.id)]
    (set record.offset y))
  (set record.follow true)
  record)

(fn scroll-to-line [record row]
  "Rollt so, dass die Zeile (ab 1) am unteren Rand des Fensters steht; davor bleibt der Anfang."
  (let [(_ _ _ height) (engine.element-rect record.id)
        wanted (math.max 0 (- (* (or row 1) (row-height-of record)) height))]
    (engine.cells-set-scroll record.id 0 wanted)
    (let [(_ y) (engine.cells-scroll record.id)]
      (set record.offset y)))
  record)

(fn write-row [record row text style]
  "Schreibt Text in eine Zeile (ab 1): höchstens columns Zellen zu drei Zeichen, Rest leer."
  (let [columns record.columns
        codes (engine.cells-codes record.id)
        fore (engine.cells-fore record.id)
        back (engine.cells-back record.id)
        row-back (engine.cells-row-back record.id)
        units (model.utf8-codes (or text ""))
        fore-index (or (and style style.fore) record.fore DEFAULT-FORE)
        back-index (or (and style style.back) record.back DEFAULT-BACK)]
    (tset row-back (- row 1) (if (= back-index -1) -1 back-index))
    (for [column 1 columns]
      (let [cell (+ (* (- row 1) columns) (- column 1))
            base (* cell 3)
            at (* 3 (- column 1))]
        (tset codes base (or (. units (+ at 1)) 0))
        (tset codes (+ base 1) (or (. units (+ at 2)) 0))
        (tset codes (+ base 2) (or (. units (+ at 3)) 0))
        (tset fore cell fore-index)
        (tset back cell (if (= back-index -1) -1 back-index))))))

(fn shift-step [record]
  "Um so viele Zeilen rückt ein voller Puffer auf einmal nach oben (5b: ein Sechzehntel, bei 512 Zeilen 32). Vorher
  rückte jede angehängte Zeile das ganze Gitter um eine Zeile und schrieb alle Exemplare neu (gemessen rund 1 ms je
  Zeile bei 512 Zeilen); jetzt einmal je 32 Zeilen. Die ältesten Zeilen des Gitters fallen dabei blockweise fort."
  (math.max 1 (math.min (- record.rows 1) (math.floor (/ record.rows 16)))))

(fn shift-up [record]
  "Verschiebt das Gitter um shift-step Zeilen nach oben (wenn der Puffer voll ist); die frei gewordenen Zeilen am
  Ende sind leer. record.shifted zählt die verschobenen Zeilen (für Zuordnungen je Gitterzeile)."
  (let [columns record.columns
        rows record.rows
        k (shift-step record)
        codes (engine.cells-codes record.id)
        fore (engine.cells-fore record.id)
        back (engine.cells-back record.id)
        row-back (engine.cells-row-back record.id)
        code-row (* columns 3)]
    (ffi.copy codes (+ codes (* k code-row)) (* (- rows k) code-row INT-BYTES))
    (ffi.copy fore (+ fore (* k columns)) (* (- rows k) columns INT-BYTES))
    (ffi.copy back (+ back (* k columns)) (* (- rows k) columns INT-BYTES))
    (ffi.copy row-back (+ row-back k) (* (- rows k) INT-BYTES))
    (for [row (+ (- rows k) 1) rows] (write-row record row "" nil))
    (set record.count (- rows k))
    (set record.shifted (+ (or record.shifted 0) k))
    (engine.cells-changed record.id 1 rows 1 columns)
    ;; Wer hochgerollt liest (Folgen aus), bleibt an derselben Zeile: Der Bildlauf rückt mit dem Inhalt um k Zeilen.
    (when (not record.follow)
      (set-scroll record (math.max 0 (- record.offset (* k (row-height-of record))))))))

(fn append [record text style]
  "Hängt eine Zeile an (mit Umbruch über den Puffer): Folgen rollt mit. Liefert die Zeile im Gitter."
  (when (>= record.count record.rows) (shift-up record))
  (let [row (+ record.count 1)]
    (write-row record row text style)
    (engine.cells-changed record.id row row 1 record.columns)
    (set record.count (+ record.count 1))
    (set record.total (+ record.total 1))
    (when record.follow (scroll-to-line record row))
    row))

(fn append-lines [record text style]
  "Hängt mehrere Zeilen an (getrennt durch LF)."
  (let [text (or text "")
        full (if (or (= text "") (= (string.sub text -1) "\n")) text (.. text "\n"))]
    (each [line (string.gmatch full "([^\n]*)\n")]
      (append record line style)))
  record)

(fn clear [record]
  "Leert das Gitter und setzt den Bildlauf auf den Anfang."
  (let [columns record.columns
        codes (engine.cells-codes record.id)
        fore (engine.cells-fore record.id)
        back (engine.cells-back record.id)
        row-back (engine.cells-row-back record.id)
        cells (* columns record.rows)]
    (for [cell 0 (- cells 1)]
      (let [base (* cell 3)]
        (tset codes base 0)
        (tset codes (+ base 1) 0)
        (tset codes (+ base 2) 0)
        (tset fore cell record.fore)
        (tset back cell -1))
      (when (= (% cell columns) 0) (tset row-back (/ cell columns) -1)))
    (engine.cells-changed record.id 1 record.rows 1 columns))
  (set record.count 0)
  (set record.total 0)
  (set record.offset 0)
  (set record.follow true)
  (engine.cells-set-scroll record.id 0 0)
  record)

(fn set-row-height [record height]
  "Setzt die Zeilenhöhe aller Zeilen des Gitters."
  (set record.height height)
  (for [row 1 record.rows] (engine.set-cell-row-height record.id row height))
  (engine.cells-geometry-changed record.id)
  (set record.rect-h 0)
  (set record.offset (math.min record.offset (maximum record)))
  (engine.cells-set-scroll record.id 0 record.offset)
  record)

(fn set-palette [record index r g b a]
  "Setzt eine Farbe der Palette des Stils (0 bis 16)."
  (engine.set-cell-palette index r g b a)
  record)

(fn set-style [record fore back]
  "Setzt die Vorgabefarben weiterer Zeilen (Palettennummern)."
  (when fore (set record.fore fore))
  (when back (set record.back back))
  record)

(fn data-view-inside? [element root]
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn handle-events [record callbacks]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related _button x y _dx _dy _wx wy _key _mods) (engine.ui-event index)]
      (when (and target (data-view-inside? target record.id))
        (case kind
          :wheel (do (set-scroll record (+ record.offset (* -3 (row-height-of record) (or wy 0))))
                     (set record.follow (>= record.offset (- (maximum record) 0.5))))
          :click (let [(row column code) (engine.cells-hit record.id x y)]
                   (when row
                     (set record.callbacks callbacks)
                     (user-call record record.on-hit row column code)))
          ;; 5b: Mit :double-hit meldet auch der zweite Druck eines Doppelklicks einen Treffer (die Engine liefert
          ;; dafür nur :double-click, kein zweites :click); sonst bliebe ein rascher zweiter Klick ohne Wirkung.
          :double-click (when record.double-hit
                          (let [(row column code) (engine.cells-hit record.id x y)]
                            (when row
                              (set record.callbacks callbacks)
                              (user-call record record.on-hit row column code))))
          _ nil)))))

(fn step [root-entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.id))
                (table.remove records index)
                (do (set record.callbacks callbacks)
                    (handle-events record callbacks)))))))))

(fn create [options]
  "Baut eine Zellraster-Ansicht. options: :parent :rect :columns (Vorgabe 64) :rows (Vorgabe 512)
  :font :size :row-height :color :fore :back :follow (Vorgabe an) :on-hit :double-hit (auch der zweite Druck eines
  Doppelklicks trifft). Liefert den Eintrag."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 560 260]))
        prefix (next-prefix)
        ids {}
        columns (or opts.columns 64)
        rows (or opts.rows 512)
        description [:cells {:id (.. prefix ".gitter") :rect [x y w h]
                             :cell-columns columns :cell-rows rows
                             :column-chars (or opts.column-chars 3) :column-gap 0
                             :font opts.font :size (or opts.size (metrics.get :font-mono))
                             :pointer {:hit true :wheel true}}]]
    (when opts.row-height (tset (. description 2) :row-height opts.row-height))
    (when opts.color (tset (. description 2) :color opts.color))
    (ensure-watches opts.parent)
    (ui.build-under description {:parent opts.parent :ids ids})
    (let [record {:id (. ids (.. prefix ".gitter")) :prefix prefix :columns columns :rows rows
                  :font opts.font :size (or opts.size (metrics.get :font-mono)) :height opts.row-height
                  :fore (or opts.fore DEFAULT-FORE)
                  :back (or opts.back DEFAULT-BACK) :follow (not= opts.follow false)
                  :offset 0 :count 0 :total 0 :rect-h 0 :bottom 0
                  :callbacks nil :on-hit opts.on-hit :double-hit opts.double-hit}]
      (table.insert (. (store) :records) record)
      (set record.offset (select 2 (engine.cells-scroll record.id)))
      record)))

(widgets.set-watch :data-cells step)

{:create create :append append :append-lines append-lines :clear clear
 :set-scroll set-scroll :scroll-to-end scroll-to-end :scroll-to-line scroll-to-line :maximum maximum
 :row-height (fn [record] (row-height-of record)) :used-rows (fn [record] (. record :count))
 :set-row-height set-row-height :set-palette set-palette :set-style set-style
 :follow? (fn [record] record.follow) :store store :shifted (fn [record] (or record.shifted 0))}
