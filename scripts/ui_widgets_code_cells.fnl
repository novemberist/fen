;; Zellraster-Ansicht des Skripteditors mit eigenen Zellen: zwei Gitter teilen sich die Zeilen — links die
;; Zeilennummern (rollt nur senkrecht), rechts der Quelltext mit Syntaxfarbe, Marke, Auswahl und Suchtreffern. Die
;; Farben sind Rollen des Themas (`ui_theme.cell-index`: Name, Kommentar,
;; Zeichenkette, Zahl, Schlüsselwort/Sonderform, Makro, Konstante, Aufruf, Klammer, Fehler, Auswahl, Treffer,
;; aktuelle Zeile, Zeilennummer, aktuelle Zeilennummer, Marke). Ohne Thema bleiben die Plätze gültig. Geschrieben
;; wird je Zeile; ein geänderter Bereich meldet nur seine Exemplare.
;;
;;   (local view (require :ui_widgets_code_cells))
;;   (local record (view.create {:parent root :rect [20 60 900 400] :font mono :size 13
;;                               :rows 120 :columns 100 :advance 8 :row-height 18}))
;;   (view.render-range record editor 1 120)
;;   (view.scroll-to record 40 7)  (view.hit record x y)
;;
;; `editor` ist die gemeinsame Beschreibung (Text, Zeilen, Marke, Auswahl, Treffer); die Ansicht liest daraus.
;; Keine Tabelle und keine Closure je Schritt: gezeichnet wird nur nach einer Änderung.
(local engine (require :engine))
(local metrics (require :ui_metrics))
(local ui (require :ui))
(local model (require :ui_widgets_code_model))
(local data-model (require :ui_widgets_data_model))
(local theme (require :ui_theme))

;; Palettenplätze aus dem Thema; die Rollen selbst stehen in ui_theme.fnl. `:plain` (Leerraum, Satzzeichen)
;; trägt die Farbe der Namen. BACK-INHERIT lässt den Zeilenhintergrund (aktuelle Zeile) durch.
(local FOR-NAME (theme.cell-index :name))
(local FOR-COMMENT (theme.cell-index :comment))
(local FOR-NUMBER (theme.cell-index :number))
(local FOR-STRING (theme.cell-index :string))
(local FOR-KEYWORD (theme.cell-index :keyword))
(local FOR-SPECIAL (theme.cell-index :special))
(local FOR-MACRO (theme.cell-index :macro))
(local FOR-CONSTANT (theme.cell-index :constant))
(local FOR-CALL (theme.cell-index :call))
(local FOR-BRACKET (theme.cell-index :bracket))
(local FOR-ERROR (theme.cell-index :error))
(local FOR-PLAIN FOR-NAME)
(local GUTTER-FORE (theme.cell-index :gutter))
(local GUTTER-CURRENT (theme.cell-index :gutter-current))
(local SELECT-BACK (theme.cell-index :selection))
(local SELECT-FORE FOR-NAME)
(local CARET-BACK (theme.cell-index :caret))
(local CARET-FORE FOR-NAME)
(local MATCH-BACK (theme.cell-index :match))
(local MATCH-FORE FOR-NAME)
(local LINE-BACK (theme.cell-index :line))
(local BACK-INHERIT -1)
(local INT-BYTES 4)

(local ROLE-FORE {:comment FOR-COMMENT :number FOR-NUMBER :string FOR-STRING :keyword FOR-KEYWORD
                  :special FOR-SPECIAL :macro FOR-MACRO :constant FOR-CONSTANT :call FOR-CALL
                  :bracket FOR-BRACKET :error FOR-ERROR :name FOR-NAME :plain FOR-PLAIN})

(fn role-fore [role]
  (or (. ROLE-FORE role) FOR-NAME))

(fn set-cell [codes fore back cell code fore-index back-index]
  "Schreibt eine Zelle; cell zählt ab 0 (Zeile für Zeile)."
  (let [place (* cell 3)]
    (tset codes place code)
    (tset codes (+ place 1) 0)
    (tset codes (+ place 2) 0)
    (tset fore cell fore-index)
    (tset back cell back-index)))

(fn clear-row [codes fore back row columns]
  (for [column 1 columns]
    (let [cell (+ (* (- row 1) columns) (- column 1))]
      (set-cell codes fore back cell 0 FOR-PLAIN BACK-INHERIT))))

(fn write-gutter [record line]
  "Schreibt die Zeilennummer rechtsbündig und blass; die aktuelle Zeile trägt die hellere Nummer, Zeilen ohne Text
  bleiben leer. Der Zeilenhintergrund (aktuelle Zeile) kommt aus render-line."
  (let [columns record.gutter-columns
        codes (engine.cells-codes record.gutter)
        fore (engine.cells-fore record.gutter)
        back (engine.cells-back record.gutter)
        line-count (length (or (and record.editor record.editor.lines) []))
        caret-line (and record.editor (model.line-of record.editor.starts record.editor.caret))
        number (tostring line)
        padding (math.max 0 (- columns 1 (length number)))
        text (if (> line line-count) (string.rep " " columns)
                 (.. (string.rep " " padding) number " "))
        ink (if (and (= line caret-line) (<= line line-count)) GUTTER-CURRENT GUTTER-FORE)]
    (for [column 1 columns]
      (set-cell codes fore back (+ (* (- line 1) columns) (- column 1))
                (or (string.byte text column) 32) ink BACK-INHERIT))))

(fn write-cell-mark [editor line line-start offset column caret-line caret-column selected-low selected-high]
  "Markierung einer Zelle: Marke vor Auswahl vor Treffer; nil, wenn die Rolle gilt."
  (let [absolute (+ line-start offset)]
    (if (and (= line caret-line) (= offset caret-column) editor.caret-visible)
        [CARET-FORE CARET-BACK]
        (and (>= absolute selected-low) (< absolute selected-high))
        [SELECT-FORE SELECT-BACK]
        nil)))

(fn match-back [editor line-start line-end offset]
  "Trefferfarbe einer Zelle (Bereich in Textpositionen) oder nil."
  (var found nil)
  (each [_ entry (ipairs (or editor.matches [])) &until (or found (> (. entry 1) (+ line-end 1)))]
    (let [first (math.max (. entry 1) line-start)
          last (math.min (. entry 2) line-end)]
      (when (and (<= first (+ line-start offset)) (>= last (+ line-start offset)))
        (set found true))))
  (and found [MATCH-FORE MATCH-BACK]))

(fn write-code [record line]
  "Schreibt eine Quelltextzeile: Rollenfarbe, Markierung, Marke und Treffer; leere Zeilen bleiben leer."
  (let [editor record.editor
        columns record.code-columns
        codes (engine.cells-codes record.grid)
        fore (engine.cells-fore record.grid)
        back (engine.cells-back record.grid)]
    (clear-row codes fore back line columns)
    (when (<= line (length (or editor.lines [])))
      (let [line-text (or (. editor.lines line) "")
            token-line (. editor.tokens.lines line)
            tokens (or (and token-line token-line.tokens) [])
            (line-start line-end) (model.line-bounds editor.starts editor.text line)
            (selected-low selected-high) (model.selection-bounds editor.anchor editor.caret)
            selected (not= selected-low selected-high)
            caret-line (model.line-of editor.starts editor.caret)
            caret-column (if (= line caret-line)
                             (model.display-column line-text (- editor.caret line-start) editor.tab)
                             0)
            roles {}
            cells (model.walk line-text 0 editor.tab)]
        ;; Rolle je Byteposition: jeder Byte eines Teils trägt seine Rolle.
        (var at 0)
        (each [_ token (ipairs tokens)]
          (let [ink (role-fore token.role)]
            (for [index 1 (length token.value)]
              (tset roles (+ at index) ink)))
          (set at (+ at (length token.value))))
        (each [_ entry (ipairs cells) &until (> (. entry 2) (- columns 1))]
          (let [offset (. entry 1)
                column (+ (. entry 2) 1)
                ink (or (. roles (+ offset 1)) FOR-PLAIN)
                mark (write-cell-mark editor line line-start offset (. entry 2) caret-line caret-column
                                      selected-low selected-high)
                hit (and (not mark) (match-back editor line-start line-end offset))]
            (if hit
                (set-cell codes fore back (+ (* (- line 1) columns) (- column 1)) (. entry 3)
                          (. hit 1) (. hit 2))
                mark
                (set-cell codes fore back (+ (* (- line 1) columns) (- column 1)) (. entry 3)
                          (. mark 1) (. mark 2))
                (set-cell codes fore back (+ (* (- line 1) columns) (- column 1)) (. entry 3) ink
                          BACK-INHERIT))))
        ;; Die Stelle hinter dem letzten Zeichen (Marke am Zeilenende, ausgewählter Zeilenwechsel).
        ;; Die Zelle gleich hinter dem letzten Zeichen (Spalte width): ohne Lücke zur Auswahl davor.
        (let [width (+ (if (> (length cells) 0) (+ (. (. cells (length cells)) 2) 1) 0) 1)
              end-column width]
          (when (<= end-column columns)
            (let [offset (- line-end line-start)
                  mark (write-cell-mark editor line line-start offset end-column caret-line caret-column
                                        selected-low selected-high)
                  newline-selected (and selected (> selected-high line-end) (<= selected-low line-end))
                  hit (and (not mark) (not newline-selected) (match-back editor line-start line-end offset))]
              (when (or mark newline-selected hit)
                (let [cell (+ (* (- line 1) columns) (- end-column 1))]
                  (set-cell codes fore back cell 32 (if mark (. mark 1) SELECT-FORE)
                            (if mark (. mark 2) SELECT-BACK))))))
        width)))))

(fn row-background [record line caret-line]
  "Setzt den Zeilenhintergrund beider Gitter: die aktuelle Zeile etwas heller, alle anderen ohne (der Rand bzw.
  die Quelltextfläche des Themas scheint durch)."
  (let [back (if (and caret-line (= line caret-line)) LINE-BACK BACK-INHERIT)]
    (tset (engine.cells-row-back record.grid) (- line 1) back)
    (tset (engine.cells-row-back record.gutter) (- line 1) back)))

(fn render-line [record line]
  "Zeichnet eine Zeile und liefert ihre Anzeigebreite (Zellen, samt Marke am Ende)."
  (let [caret-line (and record.editor (model.line-of record.editor.starts record.editor.caret))]
    (row-background record line caret-line))
  (write-gutter record line)
  (write-code record line))

(fn render-range [record first last]
  "Zeichnet die Zeilen first bis last (einschließlich) in beiden Gittern."
  (let [first (math.max 1 (or first 1))
        last (math.min (or last first) record.rows)]
    (when (<= first last)
      (for [line first last] (render-line record line))
      (engine.cells-changed record.grid first last 1 record.code-columns)
      (engine.cells-changed record.gutter first last 1 record.gutter-columns))))

(fn render-set [record lines]
  "Zeichnet die Zeilen einer Menge (Zeile → wahr) und meldet ihren Bereich."
  (var first nil)
  (var last nil)
  (each [line _ (pairs lines)]
    (when (and (>= line 1) (<= line record.rows))
      (render-line record line)
      (when (or (not first) (< line first)) (set first line))
      (when (or (not last) (> line last)) (set last line))))
  (when first
    (engine.cells-changed record.grid first last 1 record.code-columns)
    (engine.cells-changed record.gutter first last 1 record.gutter-columns))
  first)

(fn widest [record lines]
  "Größte Anzeigebreite der genannten Zeilen (ohne sie zu zeichnen)."
  (var widest 0)
  (each [line _ (pairs lines)]
    (when (and (>= line 1) (<= line (length (or (and record.editor record.editor.lines) []))))
      (let [width (+ 1 (model.width (. record.editor.lines line) record.editor.tab))]
        (when (> width widest) (set widest width)))))
  widest)

(fn clear-range [record first last]
  "Leert die Zeilen (nach dem Löschen von Zeilen)."
  (let [codes (engine.cells-codes record.grid)
        fore (engine.cells-fore record.grid)
        back (engine.cells-back record.grid)
        row-back (engine.cells-row-back record.grid)
        gutter-codes (engine.cells-codes record.gutter)
        gutter-fore (engine.cells-fore record.gutter)
        gutter-back (engine.cells-back record.gutter)
        gutter-row-back (engine.cells-row-back record.gutter)]
    (for [line first last]
      (clear-row codes fore back line record.code-columns)
      (tset row-back (- line 1) BACK-INHERIT)
      (tset gutter-row-back (- line 1) BACK-INHERIT)
      (for [column 1 record.gutter-columns]
        (set-cell gutter-codes gutter-fore gutter-back (+ (* (- line 1) record.gutter-columns) (- column 1))
                  32 GUTTER-FORE BACK-INHERIT)))
    (engine.cells-changed record.grid first last 1 record.code-columns)
    (engine.cells-changed record.gutter first last 1 record.gutter-columns)))

(fn scroll [record x y]
  "Setzt den Bildlauf beider Gitter (die Engine klemmt ihn)."
  (engine.cells-set-scroll record.grid (math.max 0 (or x 0)) (math.max 0 (or y 0)))
  (engine.cells-set-scroll record.gutter 0 (math.max 0 (or y 0)))
  record)

(fn scroll-y [record]
  (select 2 (engine.cells-scroll record.grid)))

(fn scroll-x [record]
  (select 1 (engine.cells-scroll record.grid)))

(fn scroll-to [record line column]
  "Rollt so, dass die Zeile und Spalte (Anzeigespalte, ab 0) sichtbar sind."
  (let [(_x _y width height) (engine.element-rect record.grid)
        y (model.scroll-wanted (scroll-y record) record.row-height height line)
        content (* record.code-columns record.advance)
        maximum (math.max 0 (- content width))
        x (data-model.reveal-offset (scroll-x record) (* column record.advance)
                                    (* (+ column 1) record.advance) width maximum)]
    (scroll record x y)))

(fn visible-line [record y]
  "Zeile unter einem Punkt y der Zeichenfläche (für Treffer und Ziehen)."
  (let [(_x top _w height) (engine.element-rect record.grid)
        offset (scroll-y record)
        line (+ 1 (math.floor (/ (+ (- y top) offset) record.row-height)))]
    (if (and (>= y top) (<= y (+ top height)) (>= line 1) (<= line record.rows)) line nil)))

(fn hit [record x y]
  "Zeile (ab 1) und Byteposition in der Zeile unter dem Punkt; nil außerhalb. Unterhalb des Textes liegt die
  Marke am Ende der letzten Zeile: Das Gitter ist stets mindestens 64 Zeilen groß, und ein Treffer in den leeren
  Zeilen darüber hinaus darf nicht in `editor.starts` greifen (sonst stürzte ein Klick in eine kurze .txt-Datei in
  `caret-from-point` ab)."
  (let [(row column _code) (engine.cells-hit record.grid x y)]
    (when row
      (let [rows (math.max 1 (length record.editor.lines))
            beyond (> row rows)
            row (math.min row rows)
            line-text (or (. record.editor.lines row) "")
            ;; Unter dem Text zählt die Spalte nicht; eine große Anzeigespalte setzt sicher ans Zeilenende
            ;; (bei Tabulatoren wäre die Byte-Länge nicht die Anzeigespalte).
            column (if beyond 1e9 (math.max 0 (- (or column 1) 1)))
            offset (model.offset-at-column line-text column record.editor.tab)]
        (values row offset)))))

(fn create [options]
  "Baut die beiden Gitter. options: :parent :rect [x y w h] :font :size :rows :columns :advance :row-height
  :tab. Liefert den Eintrag; :editor setzt der Aufrufer."
  (let [font (or options.font 0)
        size (or options.size (metrics.get :font-mono))
        row-height (or options.row-height (math.ceil (* size 1.4)))
        advance (or options.advance (math.max 1 (engine.text-width "M" size font)))
        rows (math.max 1 (math.min (or options.rows 1) 65536))
        columns (math.max 1 (math.min (or options.columns 80) 1024))
        digits (math.max 3 (length (tostring rows)))
        gutter-columns (+ digits 1)
        gutter-width (* gutter-columns advance)
        (x y w h) (table.unpack (or options.rect [0 0 600 400]))
        ids {}
        root (ui.build-under [:free {:id "code.surface" :rect [x y w h]}
                               [:cells {:id "code.numbers" :rect [x y gutter-width h]
                                        :cell-columns gutter-columns :cell-rows rows
                                        :column-chars 1 :column-gap 0 :row-height row-height
                                        :font font :size size :style :code-gutter
                                        :pointer {:ignore true}}]
                               [:cells {:id "code.text" :rect [(+ x gutter-width) y (- w gutter-width) h]
                                        :cell-columns columns :cell-rows rows
                                        :column-chars 1 :column-gap 0 :row-height row-height
                                        :font font :size size :style :view
                                        :focusable true :takes-arrows true
                                        :pointer {:hit true :wheel true :cursor :text}}]]
                              {:parent options.parent :ids ids})
        record {:root root :grid (. ids "code.text") :gutter (. ids "code.numbers")
                :rows rows :code-columns columns :gutter-columns gutter-columns
                :font font :size size :row-height row-height :advance advance
                :editor nil :owned true}]
    (clear-range record 1 rows)
    record))

(fn set-rect [record rect]
  "Setzt Fläche, Zeilennummern und Quelltextgitter neu (Fenstergröße und Teilerzug). Die Spaltenzahl des Gitters
  bleibt; der sichtbare Bereich folgt der neuen Breite."
  (let [(x y w h) (table.unpack rect)
        gutter-width (* record.gutter-columns record.advance)]
    (engine.set-element-rect record.root x y w h)
    (engine.set-element-rect record.gutter x y gutter-width h)
    (engine.set-element-rect record.grid (+ x gutter-width) y (math.max 1 (- w gutter-width)) h))
  record)

(fn remove [record]
  (when (and record.owned (engine.element? record.root)) (engine.remove-element record.root)))

{:create create :set-rect set-rect :remove remove :render-line render-line :render-range render-range :render-set render-set
 :clear-range clear-range :scroll scroll :scroll-y scroll-y :scroll-x scroll-x :scroll-to scroll-to
 :visible-line visible-line :hit hit :role-fore role-fore :widest widest}
