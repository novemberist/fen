;; Gemeinsame Zeilenansicht der Daten-Widgets. Ein Fenster aus Zeilen über den Zeilenpool (ui_widgets_pool):
;; sichtbar sind nur wenige Zeilen-Elemente, ein Bildlauf schreibt einen Platz neu; die Zeilen liegen als freie
;; Kinder eines Inhalts im nativen Rollbereich, darum zeichnet der Rollbereich eine per Stil ausgewählte Zeile
;; richtig. Dazu Bildlaufleiste mit ziehendem Griff, Fokusrahmen, Tastatur, Doppelklick, Ziehen
;; und Ablegen, Spaltenköpfe und Messen mit dem nativen Layout.
;;
;;   (local data (require :ui_widgets_data))
;;   (data.add-root :main root routes)               ; Wächter :basic und :data
;;   (local liste (data.list {:parent root :rect [20 20 300 200]
;;                            :rows [{:label "Alpha"} {:label "Beta"}]
;;                            :selection :single :on-select "gewaehlt" :on-activate "geoeffnet"}))
;;   (data.set-rows liste neue-zeilen)  (data.set-selected liste 2)  (data.scroll-to liste 2)
;;
;; Rückrufe sind Namen; der Schritt holt sie aus der Tabelle, die ui.step bekommt (F5). Die Einträge liegen in
;; engine.state.ui-widgets-data und überstehen F5. Keine Tabelle und keine Closure je Schritt.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local pool (require :ui_widgets_pool))
(local model (require :ui_widgets_data_model))
(local multi (require :multi_selection))

(local KEY-RETURN 40)
(local KEY-SPACE 44)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local KEY-PAGE-UP 75)
(local KEY-PAGE-DOWN 78)
(local metrics (require :ui_metrics))

(fn symbol-pixels [size]
  "Rastergröße eines Symbols von size dp: mal Skalierung, wenn die Oberfläche in dp rechnet (Symbole zeichnet die Engine
  1:1 in ihrer Rastergröße, ohne Strecken)."
  (math.floor (+ 0.5 (* size (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)))))

(fn bar-width [] (metrics.get :scrollbar-width))
(fn pad-x [] (metrics.get :padding))
(fn gap [] (metrics.get :gap))
(fn row-height [] (metrics.get :row-height))
(fn header-height [] (metrics.get :table-header-height))

(fn store []
  "Zustand der Datenansichten in engine.state (F5): Ansichten, Schrittnummer, Zähler, Messgerät."
  (when (not engine.state.ui-widgets-data)
    (set engine.state.ui-widgets-data {:views [] :step -1 :counter 0 :measure nil}))
  engine.state.ui-widgets-data)

(fn next-prefix [kind]
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. (tostring (or kind :data)) "-" state.counter)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rounded [value]
  (math.floor (+ 0.5 value)))

(fn inside? [element root]
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn call-name [view name row extra more]
  (when name
    (if (= (type name) :function)
        (name view row extra more)
        (let [callback (and view.callbacks (. view.callbacks name))]
          (when callback (callback view row extra more))))))

;; --- Messen und Kürzen ---

(fn measure-element []
  "Wurzel zum Messen von Text im nativen Layout (einmal, fensterbesitzend, außerhalb des Bildes)."
  (let [state (store)]
    (when (not (engine.element? state.measure))
      (let [root (engine.element :box nil :window)
            node (engine.element :text root)]
        (set state.measure root)
        (set state.measure-text node)
        (engine.set-element-rect root 100000 100000 4000 40)
        (engine.set-element-layout root :line)
        (engine.set-element-align root :start :center)
        (engine.set-element-style-property node 4 0 0 0 0)))
    state.measure))

(fn measure-text [view text]
  (measure-element)
  (let [state (store)
        node state.measure-text]
    (engine.set-element-font node view.font view.size)
    (engine.set-element-text node (or text ""))
    (engine.ui-layout)
    (let [(_ _ width _) (engine.element-rect node)]
      width)))

(fn quick-fits? [view text width]
  "Grobe Schranke: Ein Text aus wenigen Zeichen passt sicher, ohne das Layout zu bemühen."
  (<= (* (length (or text "")) view.size 0.75) width))

(fn elide [view text width]
  "Kürzt einen Text am Zeichenende mit „…“, bis er in width passt. Kurze Texte messen nicht."
  (let [text (or text "")]
    (if (or (= text "") (<= width 0))
        ""
        (if (quick-fits? view text width)
            text
            (if (<= (measure-text view text) width)
                text
                (let [bounds (model.char-boundaries text)
                      count (length bounds)]
                  (if (< count 2)
                      "…"
                      (let []
                        (var low 1)
                        (var high count)
                        (while (< low high)
                          (let [middle (math.floor (/ (+ low high 1) 2))
                                prefix (model.gap-before text (. bounds middle))]
                            (if (<= (measure-text view (.. prefix "…")) width)
                                (set low middle)
                                (set high (- middle 1)))))
                        (.. (model.gap-before text (. bounds low)) "…")))))))))

;; --- Bau der Zeilen ---

(fn row-parts [view prefix index]
  "Beschreibung einer Zeilenplatzhalter-Zeile: Einzug, Pfeil, Symbol, Farbe, Texte, Marke."
  (let [row [:box {:id (.. prefix ".r" index) :layout :line :dir :row :align :center :gap (metrics.get :gap)
                   :padding [(pad-x) 0 (pad-x) 0] :style :table-row
                   :pointer {:hit true :drag view.drag :drop view.drop :cursor (if view.drag :pointer :default)}
                   :hidden true}]]
    (when view.indent
      (table.insert row [:box {:id (.. prefix ".r" index ".indent") :width 0
                               :height view.row-height :pointer {:ignore true}}]))
    (when view.twisty
      ;; Mit :twisty-symbol das Symbol der Winkelfamilie (chevron-right/chevron-down), sonst ein
      ;; Textdreieck.
      (table.insert row (if view.twisty-symbol
                            [:box {:id (.. prefix ".r" index ".twisty") :width (metrics.get :tree-twisty-width)
                                   :height (metrics.get :icon-size) :symbol "chevron-fine-right"
                                   :symbol-size (metrics.get :fold-symbol) :style :symbol-on-fill
                                   :pointer {:ignore true}}]
                            [:text {:id (.. prefix ".r" index ".twisty") :text "▶" :width (metrics.get :tree-twisty-width) :height view.row-height
                                    :style :table-row :font view.font :size view.size :padding 0
                                    :align-y :center :pointer {:ignore true}}])))
    (when view.icon
      (table.insert row [:box {:id (.. prefix ".r" index ".symbol") :width (metrics.get :tree-twisty-width) :height (metrics.get :icon-size)
                               :symbol "file" :symbol-size (metrics.get :icon-size) :style :symbol-on-fill :pointer {:ignore true}}]))
    (when view.swatch
      (table.insert row [:box {:id (.. prefix ".r" index ".swatch") :width (metrics.get :icon-size-small) :height (metrics.get :icon-size-small)
                               :pointer {:ignore true}}]))
    (if view.hit-role
        ;; Eine Textspalte in drei Teilen ohne Abstand (vor dem Treffer, Treffer auf der Fläche der
        ;; Rolle :hit-role, danach), damit der Treffer hervorgehoben im Zeilentext steht (Suchtreffer).
        (table.insert row [:box {:id (.. prefix ".r" index ".line") :layout :line :dir :row :align :center :gap 0
                                 :height view.row-height :pointer {:ignore true}}
                           [:text {:id (.. prefix ".r" index ".c1") :text "" :style :table-row
                                   :font view.font :size view.size :padding 0 :wrap false
                                   :align-y :center :pointer {:ignore true}}]
                           [:box {:id (.. prefix ".r" index ".h") :style view.hit-role :layout :stack :width 0
                                  :height (math.min view.row-height (math.ceil (* 1.3 view.size)))
                                  :pointer {:ignore true}}
                            [:text {:id (.. prefix ".r" index ".ht") :text "" :style :table-row
                                    :font view.font :size view.size :padding 0 :wrap false
                                    :align-x :center :align-y :center :pointer {:ignore true}}]]
                           [:text {:id (.. prefix ".r" index ".t") :text "" :style :table-row
                                   :font view.font :size view.size :padding 0 :wrap false
                                   :align-y :center :pointer {:ignore true}}]])
        (for [column 1 view.column-count]
          (table.insert row [:text {:id (.. prefix ".r" index ".c" column) :text "" :style :table-row
                                    :font view.font :size view.size :padding 0 :wrap false
                                    :align-y :center :pointer {:ignore true}}])))
    (when (or view.mark (> view.toggle-count 0))
      (table.insert row [:spacer {:grow 1}]))
    (when view.mark
      (table.insert row [:box {:id (.. prefix ".r" index ".mark") :width (metrics.get :icon-size) :height (metrics.get :icon-size)
                               :symbol "star" :symbol-size (metrics.get :icon-size-small) :style :symbol-on-fill
                               :pointer {:ignore true}}]))
    ;; Umschalter am rechten Rand (etwa Auge und Schloss des Szenenbaums). Der Kasten nimmt den Treffer und
    ;; trägt die Rolle eines flachen Knopfs (Hover), das Symbol darin die Rolle :symbol; ein Klick meldet
    ;; :on-toggle und wählt die Zeile nicht.
    (for [toggle 1 view.toggle-count]
      (table.insert row [:box {:id (.. prefix ".r" index ".u" toggle) :width (metrics.get :toolbar-button-width)
                               :height view.row-height :style :button-flat :layout :stack :padding 0
                               :pointer {:hit true}}
                         [:box {:id (.. prefix ".r" index ".u" toggle ".s") :width (metrics.get :icon-size)
                                :height (metrics.get :icon-size) :align-x :center :align-y :center
                                :symbol "eye" :symbol-size (metrics.get :icon-size) :style :symbol
                                :pointer {:ignore true}}]]))
    row))

(fn read-slot [view ids prefix index row]
  "Eintrag eines gebauten Zeilenplatzhalters."
  (let [parts []
        texts []
        record {:index index :box (. ids (.. prefix ".r" index))
                :indent (. ids (.. prefix ".r" index ".indent"))
                :twisty (. ids (.. prefix ".r" index ".twisty"))
                :icon (. ids (.. prefix ".r" index ".symbol"))
                :swatch (. ids (.. prefix ".r" index ".swatch"))
                :mark (. ids (.. prefix ".r" index ".mark"))
                :row 0}]
    (for [column 1 view.column-count]
      (let [id (. ids (.. prefix ".r" index ".c" column))]
        (tset texts column id)
        (table.insert parts id)))
    (set record.texts texts)
    (when view.hit-role
      (set record.line-box (. ids (.. prefix ".r" index ".line")))
      (set record.hit-box (. ids (.. prefix ".r" index ".h")))
      (set record.hit-text (. ids (.. prefix ".r" index ".ht")))
      (set record.tail-text (. ids (.. prefix ".r" index ".t")))
      ;; Die Zeile der drei Teile ist ein Kasten ohne eigene Fläche (die Zeile trägt Auswahl und Hover).
      (engine.set-element-style-property record.line-box 0 0 0 0 0))
    (set record.toggles
         (fcollect [toggle 1 view.toggle-count]
           {:box (. ids (.. prefix ".r" index ".u" toggle))
            :icon (. ids (.. prefix ".r" index ".u" toggle ".s"))}))
    (set record.row row)
    (when record.icon (engine.set-element-style-property record.icon 0 0 0 0 0))
    (when record.swatch (engine.set-element-style-property record.swatch 0 0 0 0 0))
    record))

(fn build-slot [view index]
  (let [prefix view.prefix
        description (row-parts view prefix index)
        ids view.ids]
    (ui.build-under description {:parent view.content :ids ids})
    (let [record (read-slot view ids prefix index 0)]
      (table.insert view.slots record)
      record)))

(fn ensure-slots [view needed]
  "Legt weitere Platzhalter an, wenn die Fläche mehr Zeilen zeigt (Größenänderung, nicht je Schritt)."
  (when (> needed (length view.slots))
    (while (< (length view.slots) needed)
      (build-slot view (+ 1 (length view.slots))))
    (pool.reset view.pool)))

;; --- Masse und Lage ---

(fn inner-width [view]
  (math.max 1 (- view.content-w (pad-x))))

(fn extras-width [view row]
  "Breite, die Einzug, Pfeil, Symbol, Farbe und Marke einer Zeile neben dem Text belegen."
  (var total 0)
  (var parts 0)
  (when view.indent
    (set total (+ total (* (metrics.get :tree-indent) (math.max 0 (or row.depth 0)))))
    (set parts (+ parts 1)))
  (when (and view.twisty (not view.no-branch)) (set total (+ total 18)) (set parts (+ parts 1)))
  (when view.icon (set total (+ total 18)) (set parts (+ parts 1)))
  (when view.swatch (set total (+ total 14)) (set parts (+ parts 1)))
  (when view.mark (set total (+ total 16)) (set parts (+ parts 1)))
  (when (> view.toggle-count 0)
    ;; Mit Umschaltern zählen auch der Abstand vor dem Füller und der rechte Innenabstand der Zeile; ohne sie ragten
    ;; Auge und Schloss 12 dp über den rechten Rand der Zeile (bis an die Kante des Baums).
    (set total (+ total (* view.toggle-count (metrics.get :toolbar-button-width)) (pad-x)))
    (set parts (+ parts view.toggle-count 1)))
  (values total parts))

(fn compute-widths [view]
  "Spaltenbreiten aus der inneren Breite; bei einer Spalte wird der Rest dem Text gegeben."
  (set view.widths (model.columns-widths view.columns (inner-width view) 0)))

(fn place-header [view]
  (when view.header
    (let [(x y w _) (engine.element-rect view.root)
          height (header-height)]
      (engine.set-element-rect view.header x y w height)
      (compute-widths view)
      (each [index id (ipairs view.header-texts)]
        (let [width (or (. view.widths index) 0)]
          (engine.set-element-size id width -1)
          (engine.set-element-text id (or (. view.header-labels index) "")))))))

;; --- Zeileninhalt setzen ---

(fn set-row-symbol [view record row]
  (when record.icon
    (let [symbol (if row.folder (or row.symbol "folder") row.symbol)
          visual (engine.element-visual record.icon)]
      (engine.set-element-hidden record.icon false)
      ;; :symbol-role (Rollenname) tönt das Symbol der Zeile (Farbe je Art im Szenenbaum); ohne Angabe trägt
      ;; es :symbol-on-fill. Gesetzt wird nur beim Wechsel (der Zeilenpool wechselt Zeilen).
      (let [wanted (or row.symbol-role :symbol-on-fill)]
        (when (not= wanted (or record.icon-role :symbol-on-fill))
          (set record.icon-role wanted)
          (engine.set-element-style record.icon (engine.style-role (tostring wanted)))))
      (when visual
        (engine.set-box-symbol visual (if (and symbol (> (length symbol) 0)) symbol "") (symbol-pixels 16))))))

(fn set-row-swatch [view record row]
  (when record.swatch
    (let [color row.color]
      (engine.set-element-hidden record.swatch false)
      (if (and (= (type color) :table) (= (length color) 4))
          (engine.set-element-style-property record.swatch 0 (. color 1) (. color 2) (. color 3) (. color 4))
          (engine.set-element-style-property record.swatch 0 0 0 0 0)))))

(fn set-row-twisty [view record row]
  (when (and record.twisty view.no-branch)
    (engine.set-element-hidden record.twisty true))
  (when (and record.twisty (not view.no-branch))
    (let [branch row.branch
          expanded row.expanded]
      (engine.set-element-hidden record.twisty false)
      (if view.twisty-symbol
          (do
            (engine.set-element-size record.twisty 18 (metrics.get :icon-size))
            (let [visual (engine.element-visual record.twisty)
                  symbol (if branch (if expanded "chevron-fine-down" "chevron-fine-right") "")]
              ;; Wie beim Dateisymbol bei jedem Aufstellen der Zeile (das Tönen der Auswahl hängt an der Reihenfolge).
              (when visual
                (engine.set-box-symbol visual symbol (symbol-pixels (metrics.get :fold-symbol))))))
          (do
            (engine.set-element-size record.twisty 18 -1)
            (engine.set-element-text record.twisty
                                     (if branch (if expanded "▼" "▶") "")))))))

(fn set-row-mark [view record row]
  (when record.mark
    (engine.set-element-hidden record.mark (not (= row.marked true)))))

(fn set-row-toggles [view record row]
  "Symbole der Umschalter: row.toggles ist eine Liste {:symbol :strong}; ein blasser Zustand nimmt die gedämpfte
  Tinte der Rolle (Zustand „gesperrt“ des Symbols, der Kasten bleibt treffbar)."
  (each [toggle part (ipairs (or record.toggles []))]
    (let [spec (and row.toggles (. row.toggles toggle))
          visual (engine.element-visual part.icon)
          pixels (math.floor (+ 0.5 (* (metrics.get :icon-size) (unit-scale))))]
      (engine.set-element-hidden part.box (not spec))
      (when (and spec visual (not= spec.symbol part.symbol))
        (set part.symbol spec.symbol)
        (engine.set-box-symbol visual spec.symbol pixels))
      (when (and spec (not= (= spec.strong true) part.strong))
        (set part.strong (= spec.strong true))
        (engine.set-element-pointer part.icon {:ignore true :disabled (not part.strong)})))))

(fn set-row-dim [view record row]
  "Blasse Beschriftung: :inherited zeigt den gesperrten Zustand der Zeilenrolle, :own dazu die Rolle :dim."
  (let [dim (or row.dim false)]
    (when (not= dim record.dim)
      (set record.dim dim)
      (let [role (engine.style-role (if (= dim :own) :dim :table-row))]
        (each [_ id (ipairs record.texts)]
          (when (and role (engine.element? id)) (engine.set-element-style id role)))))))

(fn row-selected? [view row]
  (case view.selection-mode
    :multiple (multi.selection-selected? view.multi row)
    :none false
    _ (= view.selected row)))

(fn set-row-selected [record selected]
  (engine.set-element-selected record.box selected)
  (each [_ id (ipairs record.texts)]
    (when (engine.element? id) (engine.set-element-selected id selected)))
  (when record.icon (engine.set-element-selected record.icon selected))
  (when record.hit-text
    (engine.set-element-selected record.hit-text selected)
    (engine.set-element-selected record.tail-text selected))
  (when record.twisty (engine.set-element-selected record.twisty selected))
  (when record.mark (engine.set-element-selected record.mark selected)))

(fn row-cells [row]
  (or row.cells [row.label]))

(fn text-span [view text]
  "Breite eines Texts in Schrift und Größe der Zeilen, aufgerundet (ein dp Luft, damit nichts umbricht)."
  (if (= text "") 0 (+ 1 (math.ceil (engine.text-width text view.size view.font)))))

(fn apply-hit [view record data width]
  "Zeilentext mit hervorgehobenem Treffer. data.hit = [von bis] (Bytes im Text, 1-basiert,
  einschließlich): davor, Treffer auf der Fläche der Rolle :hit-role, danach (gekürzt mit „…“). Ohne :hit steht der
  ganze Text in der ersten Spalte wie sonst."
  (let [label (or data.label "")
        hit data.hit
        first (and hit (. hit 1))
        last (and hit (. hit 2))]
    (engine.set-element-size record.line-box width -1)
    (if (and first last (>= first 1) (>= last first) (<= last (length label)))
        (let [before (label:sub 1 (- first 1))
              middle (label:sub first last)
              after (label:sub (+ last 1))
              w1 (math.min width (text-span view before))
              ;; Ohne Zugabe in der Breite (sonst stand der Treffer wie „[ spinner ]“); ein überlanger Treffer wird im
              ;; Kasten mit „…“ gekürzt.
              wh (math.min (- width w1) (text-span view middle))
              wt (math.max 0 (- width w1 wh))]
          (engine.set-element-size (. record.texts 1) w1 -1)
          (engine.set-element-text (. record.texts 1) before)
          (engine.set-element-size record.hit-box wh -1)
          (engine.set-element-text record.hit-text (elide view middle wh))
          (engine.set-element-size record.tail-text wt -1)
          (engine.set-element-text record.tail-text (elide view after wt)))
        (do
          (engine.set-element-size (. record.texts 1) width -1)
          (engine.set-element-text (. record.texts 1) (elide view label width))
          (engine.set-element-size record.hit-box 0 -1)
          (engine.set-element-text record.hit-text "")
          (engine.set-element-size record.tail-text 0 -1)
          (engine.set-element-text record.tail-text "")))))

(fn apply-slot [view slot row]
  "Setzt einen Platzhalter auf eine logische Zeile: Lage, Text, Symbol, Farbe, Einzug, Marke, Auswahl."
  (let [record (. view.slots slot)
        data (or (. view.rows row) {})
        y (+ view.content-y (* (- row 1) view.row-height))
        x view.content-x
        height view.row-height]
    (engine.set-element-rect record.box x y view.content-w height)
    (engine.set-element-hidden record.box false)
    (let [enabled (not= data.enabled false)]
      (engine.set-element-pointer record.box {:hit true :drag view.drag :drop view.drop
                                              :cursor (if view.drag :pointer :default)
                                              :disabled (not enabled)})
      (each [_ id (ipairs record.texts)]
        (when (engine.element? id)
          (engine.set-element-pointer id {:ignore true :disabled (or (not enabled) (not= nil data.dim))})))
      (when record.icon (engine.set-element-pointer record.icon {:ignore true :disabled (not enabled)})))
    (when record.indent
      (engine.set-element-size record.indent (* (metrics.get :tree-indent) (math.max 0 (or data.depth 0))) -1))
    (when record.twisty
      (if view.no-branch
          (engine.set-element-size record.twisty 0 (if view.twisty-symbol (metrics.get :icon-size) -1))
          (engine.set-element-size record.twisty 18 (if view.twisty-symbol (metrics.get :icon-size) -1))))
    (set-row-symbol view record data)
    (set-row-swatch view record data)
    (set-row-twisty view record data)
    (set-row-mark view record data)
    (when (> view.toggle-count 0) (set-row-toggles view record data))
    (when view.dims (set-row-dim view record data))
    (let [(extras parts) (extras-width view data)
          one-column? (= view.column-count 1)
          cells (row-cells data)]
      (each [column id (ipairs record.texts)]
        (let [width (if one-column?
                        (math.max 0 (- (inner-width view) extras (* (metrics.get :gap) parts)))
                        (or (. view.widths column) 0))
              text (if one-column? (or data.label "") (or (. cells column) ""))]
          (if (and record.hit-box one-column?)
              (apply-hit view record data width)
              (do
                (engine.set-element-size id width -1)
                (engine.set-element-text id (elide view text width)))))))
    (set record.row row)
    (set-row-selected record (row-selected? view row))
    record))

(fn hide-other-slots [view]
  (let [lines view.pool.lines]
    (each [slot record (ipairs view.slots)]
      (when (not (. lines slot))
        (engine.set-element-hidden record.box true)))))

;; --- Bildlauf ---

(fn maximum-offset [view]
  (model.maximum-offset view.row-count view.row-height view.viewport-h))

(fn thumb-height [view]
  (let [total (* view.row-count view.row-height)
        track (math.max 1 view.viewport-h)]
    (if (<= total view.viewport-h)
        track
        (math.max (metrics.get :scroll-thumb-min) (* track (/ view.viewport-h (math.max 1 total)))))))

(fn update-thumb [view]
  (let [track-h (math.max 1 view.viewport-h)
        total (* view.row-count view.row-height)
        maximum (maximum-offset view)
        show (and (> view.bar-width 0) (> maximum 0))
        height (if show (thumb-height view) track-h)
        free (math.max 0 (- track-h height))
        where (if (> maximum 0) (* free (/ (math.min view.offset maximum) maximum)) 0)
        x (+ view.content-x view.content-w)]
    (set view.visible show)
    (engine.set-element-hidden view.track (not show))
    (engine.set-element-hidden view.thumb (not show))
    (engine.set-element-rect view.track x view.content-y view.bar-width track-h)
    (engine.set-element-rect view.thumb x (+ view.content-y (rounded where)) view.bar-width height))
  view)

(fn plan-pool [view]
  "Führt den Zeilenpool nach: nur geänderte Plätze bekommen neuen Inhalt, leere werden ausgeblendet."
  (let [plan (pool.plan view.pool {:scroll view.offset :row-height view.row-height
                                   :height view.viewport-h :rows view.row-count
                                   :slots (length view.slots)})]
    (each [_ entry (ipairs plan.updates)]
      (apply-slot view (. entry 1) (. entry 2)))
    (hide-other-slots view)
    plan))

(fn refresh-selection [view]
  (let [lines view.pool.lines]
    (each [slot record (ipairs view.slots)]
      (let [row (. lines slot)]
        (when row (set-row-selected record (row-selected? view row)))))))

(fn refresh [view]
  "Neuer Inhalt der Zeilen (nach set-rows, Bewegung oder Größenänderung)."
  (pool.reset view.pool)
  (plan-pool view)
  (update-thumb view)
  view)

(fn place [view]
  "Setzt Kopf, Rollbereich, Inhalt, Leiste und Fokusrahmen aus dem Rechteck der Wurzel."
  (let [(x y w h) (engine.element-rect view.root)
        header-height (if view.header (header-height) 0)
        viewport-h (math.max 1 (- h header-height))
        total (* view.row-count view.row-height)
        needed (math.max 1 (+ (math.ceil (/ viewport-h view.row-height)) 1))]
    (ensure-slots view needed)
    (let [maximum (math.max 0 (- total viewport-h))
          show (and (> view.bar-width 0) (> maximum 0))
          viewport-w (math.max 1 (- w (if show view.bar-width 0)))]
      (engine.set-element-rect view.viewport x (+ y header-height) viewport-w viewport-h)
      (engine.set-element-size view.content viewport-w total)
      (set view.content-x x)
      (set view.content-y (+ y header-height))
      (set view.content-w viewport-w)
      (set view.viewport-h viewport-h)
      (compute-widths view)
      (when view.header (place-header view))
      (engine.ui-layout)
      (set view.offset (model.clamp-offset view.offset total viewport-h))
      (engine.set-element-scroll view.viewport 0 view.offset)
      (engine.set-element-rect view.frame x (+ y header-height) viewport-w viewport-h)
      (each [_ record (ipairs view.slots)]
        (engine.set-element-rect record.box x (+ y header-height) viewport-w view.row-height))
      (update-thumb view)
      (set view.laid-x x)
      (set view.laid-y y)
      (set view.laid-w w)
      (set view.laid-h h)
      (set view.laid-step (engine.step-number))
      (when view.layout-epoch (set view.laid-epoch (view.layout-epoch))))
    (refresh view)))

(fn mark-laid [view]
  "Merkt den jetzigen Layoutstand, ohne die Ansicht zu setzen: Der Aufrufer weiß, dass ihr Rechteck unverändert ist
  (etwa ein anderer Teiler wurde gezogen). Dann braucht der nächste Schritt keine Rechteckabfrage."
  (set view.laid-step (engine.step-number))
  (when view.layout-epoch (set view.laid-epoch (view.layout-epoch)))
  view)

(fn place-if-moved [view]
  ;; Hat der Aufrufer die Ansicht gesetzt (set-rect), ist ihr Rechteck bekannt. Mit :layout-epoch (Editor) genügt
  ;; der Stand der Layoutläufe: Solange keiner lief, hat sich an der Fläche nichts geändert. Sonst prüft die Ansicht
  ;; ihr Rechteck. Beides spart die Abfrage in ruhigen Schritten.
  (let [epoch (and view.layout-epoch (view.layout-epoch))
        quiet (or (= view.laid-step (engine.step-number))
                  (and epoch (= epoch view.laid-epoch)))]
    (when (and (not quiet) (not (engine.element-hidden? view.root)))
      (let [(x y w h) (engine.element-rect view.root)]
        (when (or (not= x view.laid-x) (not= y view.laid-y)
                  (not= w view.laid-w) (not= h view.laid-h))
          (place view))))))

(fn set-offset [view value callbacks]
  "Setzt den Bildlauf (geklemmt) und führt Leiste und Zeilen nach."
  (when callbacks (set view.callbacks callbacks))
  (let [maximum (maximum-offset view)
        wanted (math.max 0 (math.min (or value 0) maximum))]
    (when (not= wanted view.offset)
      (set view.offset wanted)
      (engine.set-element-scroll view.viewport 0 wanted)
      (plan-pool view)
      (update-thumb view)
      (call-name view view.on-scroll nil wanted))
    view))

(fn scroll-to [view row]
  "Rollt die Zeile ganz ins Bild."
  (when (> row 0)
    (let [top (* (- row 1) view.row-height)
          maximum (maximum-offset view)
          wanted (model.reveal-offset view.offset top (+ top view.row-height) view.viewport-h maximum)]
      (set-offset view wanted nil)))
  view)

;; --- Auswahl ---

(fn selection-primary [view]
  (case view.selection-mode
    :multiple (if (> view.multi.primary 0) view.multi.primary view.row-count)
    :none 0
    _ (or view.selected 0)))

(fn set-selected [view row callbacks]
  "Wählt eine Zeile (Einzel- oder Mehrfachauswahl) und meldet sie."
  (when callbacks (set view.callbacks callbacks))
  (case view.selection-mode
    :multiple (do (multi.selection-clear view.multi)
                  (when (> row 0) (multi.selection-pick view.multi row false false))
                  (refresh-selection view))
    :none nil
    _ (do (set view.selected (if (and (> row 0) (<= row view.row-count)) row 0))
          (refresh-selection view)))
  (call-name view view.on-select row nil :program)
  view)

(fn selected [view]
  "Hauptzeile der Auswahl oder 0."
  (selection-primary view))

(fn select-quietly [view row]
  "Wählt eine Zeile ohne Rückruf (etwa nach einem Filterwechsel) und zeichnet die Auswahl nach."
  (set view.selected row)
  (when (= view.selection-mode :multiple)
    (multi.selection-clear view.multi)
    (when (> row 0) (multi.selection-pick view.multi row false false)))
  (refresh-selection view)
  row)

(fn selection-indices [view]
  (if (= view.selection-mode :multiple)
      (multi.selection-indices view.multi)
      (if (> (or view.selected 0) 0) [view.selected] [])))

(fn trim-selection [view]
  (when (= view.selection-mode :multiple)
    (for [row (+ view.row-count 1) (length view.multi.marks)]
      (tset view.multi.marks row nil))
    (when (> view.multi.primary view.row-count) (set view.multi.primary 0))
    (when (> view.multi.anchor view.row-count) (set view.multi.anchor 0)))
  (when (> (or view.selected 0) view.row-count) (set view.selected 0)))

(fn set-rows [view rows]
  "Neuer Inhalt der Ansicht. Auswahl bleibt, soweit es die Zeilen noch gibt; eine Bearbeitung in der Zeile bricht ab."
  (when view.edit ((. (require :ui_widgets_data_edit) :cancel) view))
  (set view.rows (or rows []))
  (set view.row-count (length view.rows))
  ;; Ein flacher Baum (keine Zeile mit Kindern) braucht keine Pfeilspalte; mit
  ;; :twisty-collapse beginnt das Symbol dann am linken Rand statt nach 30 dp Leere (wie Godot und Unity).
  (set view.no-branch (and view.twisty-collapse
                           (let [found [false]]
                             (each [_ row (ipairs view.rows) &until (. found 1)]
                               (when row.branch (tset found 1 true)))
                             (not (. found 1)))))
  (trim-selection view)
  (set view.visible (fcollect [i 1 view.row-count] i))
  (place view)
  view)

;; --- Ereignisse ---

(fn slot-of [view target]
  (var found 0)
  (for [index 1 (length view.slots) &until (> found 0)]
    (when (= (. view.slots index :box) target) (set found index)))
  found)

(fn row-of-slot [view slot]
  (let [row (and (> slot 0) (. view.pool.lines slot))]
    (or row 0)))

(fn row-of-target [view target]
  (row-of-slot view (slot-of view target)))

(fn toggle-of-target [view target]
  "Zeile und Nummer eines Umschalters unter dem Treffer, sonst nil."
  (var found nil)
  (when (> view.toggle-count 0)
    (each [slot record (ipairs view.slots) &until found]
      (each [toggle part (ipairs record.toggles) &until found]
        (when (= part.box target)
          (let [row (row-of-slot view slot)]
            (when (> row 0) (set found [row toggle])))))))
  found)

(fn slot-of-row [view row]
  "Platzhalter, der die logische Zeile zeigt (0, wenn nicht sichtbar)."
  (var found 0)
  (each [slot value (pairs view.pool.lines) &until (> found 0)]
    (when (= value row) (set found slot)))
  found)

(fn row-part [view row x]
  "Teil der Zeile unter x: :twisty, :mark oder :row."
  (let [record (and (> row 0) (. view.slots (slot-of-row view row)))]
    (if (not record)
        :row
        (let [(rx _ rw _) (engine.element-rect record.box)]
          (if (and view.twisty (. view.rows row :branch)
                   (< x (+ rx (* (metrics.get :tree-indent) (or (. view.rows row :depth) 0)) (metrics.get :gap-small) (metrics.get :tree-twisty-width))))
              :twisty
              (if (and view.mark (> x (- (+ rx rw) (+ (metrics.get :icon-size) (metrics.get :padding))))) :mark :row))))))

(fn choose-row [view row mods callbacks source]
  (when (> row 0)
    (engine.focus-element view.viewport)
    (case view.selection-mode
      :multiple (do (multi.selection-pick view.multi row
                                          (not= 0 (bit.band (or mods 0) 1))
                                          (not= 0 (bit.band (or mods 0) 2)))
                    (refresh-selection view))
      :none nil
      _ (set view.selected row))
    (refresh-selection view)
    ;; Quelle der Wahl als fünftes Argument (:pointer linke Taste, :pointer-right rechte).
    (call-name view view.on-select row mods (or source :pointer))
    (set view.press-row row)))

(fn activate-row [view row callbacks]
  (when (> row 0) (call-name view view.on-activate row nil)))

(fn place-drop-mark [view]
  "Linie über (:before) oder unter (:after) der Zielzeile; sonst verborgen."
  (when (and view.drop-mark (engine.element? view.drop-mark))
    (let [slot (if (> (or view.drop-row 0) 0) (slot-of-row view view.drop-row) 0)
          record (and (> slot 0) (or (= view.drop-zone :before) (= view.drop-zone :after)) (. view.slots slot))]
      (if record
          (let [(rx ry rw rh) (engine.element-rect record.box)
                depth (or (. view.rows view.drop-row :depth) 0)
                inset (if view.indent (* depth (metrics.get :tree-indent)) 0)
                line (metrics.get :tab-mark-height)]
            (engine.set-element-rect view.drop-mark (+ rx inset) (if (= view.drop-zone :before) ry (- (+ ry rh) line))
                                     (math.max 1 (- rw inset)) line)
            (engine.set-element-hidden view.drop-mark false))
          (engine.set-element-hidden view.drop-mark true)))))

(fn drop-zone-at [view row y]
  "Zone der Zeile unter y: oberes Viertel :before, unteres :after, dazwischen :into."
  (let [slot (slot-of-row view row)
        record (and (> slot 0) (. view.slots slot))]
    (if (not (and record y)) :into
        (let [(_ ry _ rh) (engine.element-rect record.box)
              edge (* 0.25 rh)]
          (if (< y (+ ry edge)) :before
              (> y (- (+ ry rh) edge)) :after
              :into)))))

(fn finalize-drag [view callbacks]
  (when (> (or view.drag-row 0) 0)
    (if (> (or view.drop-row 0) 0)
        (call-name view view.on-drop view.drag-row view.drop-row)
        (call-name view view.on-drag-end view.drag-row nil))
    (set view.drag-row 0)
    (set view.drop-row 0)
    (set view.drop-zone nil)
    (place-drop-mark view)))

(fn handle-key [view key mods callbacks]
  (when (= (engine.focused-element) view.viewport)
    (let [count view.row-count
          primary (selection-primary view)
          page (math.max 1 (math.floor (/ view.viewport-h view.row-height)))]
      ;; Mit :alt-updown gehören Alt+↑/↓ dem Aufrufer (im Szenenbaum Hoch/Runter schieben), nicht der Wahl;
      ;; alle anderen Tasten mit Alt wirken wie ohne.
      (if (and view.alt-updown (not= 0 (bit.band (or mods 0) 4)) (or (= key KEY-UP) (= key KEY-DOWN)))
          nil
          (or (= key KEY-UP) (= key KEY-DOWN) (= key KEY-HOME) (= key KEY-END)
              (= key KEY-PAGE-UP) (= key KEY-PAGE-DOWN))
          (when (> count 0)
            (let [target (if (= key KEY-HOME) 1
                             (= key KEY-END) count
                             (= key KEY-UP) (math.max 1 (- primary 1))
                             (= key KEY-DOWN) (math.min count (+ primary 1))
                             (= key KEY-PAGE-UP) (math.max 1 (- primary page))
                             (math.min count (+ primary page)))]
              (if (= view.selection-mode :multiple)
                  (multi.selection-pick view.multi target
                                        (not= 0 (bit.band (or mods 0) 1))
                                        (not= 0 (bit.band (or mods 0) 2)))
                  (set view.selected target))
              (refresh-selection view)
              (scroll-to view target)
              (call-name view view.on-select target mods :key)))
          (or (= key KEY-RETURN) (= key KEY-SPACE))
          (activate-row view primary callbacks)
          (and view.on-left (= key KEY-LEFT))
          (view.on-left view mods callbacks)
          (and view.on-right (= key KEY-RIGHT))
          (view.on-right view mods callbacks)
          nil))))

(fn handle-thumb-drag [view dy callbacks]
  (let [height (thumb-height view)
        free (math.max 0 (- view.viewport-h height))
        maximum (maximum-offset view)
        ratio (if (> free 0) (/ maximum free) 0)
        travel (/ dy (unit-scale))]
    (set-offset view (+ view.offset (* travel ratio)) callbacks)))

(fn handle-events [view callbacks]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target related button x y dx dy _wx wy key mods) (engine.ui-event index)]
      (when (and target (inside? target view.root))
        (case kind
          :wheel (when (not= (or wy 0) 0)
                   (set-offset view (+ view.offset (* -3 view.row-height wy)) callbacks))
          :press (if (toggle-of-target view target)
                     ;; Ein Umschalter nimmt den Fokus nicht: Der Druck gab ihn dem Rollbereich (erstes
                     ;; fokussierbares Element auf dem Weg nach oben); er geht an das vorige Ziel zurück.
                     (when (and view.last-focus (not= view.last-focus (engine.focused-element))
                                (engine.element? view.last-focus))
                       (engine.focus-element view.last-focus))
                     (= target view.thumb)
                     (set view.dragging-thumb true)
                     (if (= target view.track)
                         (when (= button 1)
                           (set-offset view (+ view.offset view.viewport-h) callbacks))
                         (let [row (row-of-target view target)]
                           (when (> row 0)
                             (engine.focus-element view.viewport)
                             (when (= button 3)
                               (choose-row view row mods callbacks :pointer-right)
                               ;; Der Ort des Rechtsklicks gehört zum Rückruf: Ein Kontextmenü steht am Zeiger,
                               ;; nicht an der Ecke der Ansicht.
                               (call-name view view.on-context row [x y]))))))
          :click (let [row (row-of-target view target)
                       hit (toggle-of-target view target)]
                   (when (and (= button 1) hit)
                     (call-name view view.on-toggle (. hit 1) (. hit 2)))
                   (when (and (= button 1) (> row 0))
                     (let [part (row-part view row x)]
                       (if (and (not= part :row) view.on-part)
                           (view.on-part view row part callbacks)
                           (choose-row view row mods callbacks)))))
          :double-click (let [row (row-of-target view target)]
                          (when (> row 0) (activate-row view row callbacks)))
          :drag-start (let [row (row-of-target view target)]
                        (when (> row 0) (set view.drag-row row) (set view.drop-row 0) (set view.drop-zone nil)))
          :drag-move (if view.dragging-thumb
                         (handle-thumb-drag view dy callbacks)
                         (let [row (row-of-target view related)]
                           (if (and (> (or view.drag-row 0) 0) (> row 0) (not= row view.drag-row))
                               (do
                                 (set view.drop-row row)
                                 ;; Mit :drop-zones zählt, wo in der Zeile der Zeiger steht.
                                 (when view.drop-zones
                                   (set view.drop-zone (drop-zone-at view row y))
                                   (place-drop-mark view)))
                               ;; Verlässt der Zeiger die Ansicht, gilt keine Zeile mehr als Ziel;
                               ;; der Zug endet dann als :on-drag-end (Ablegen außerhalb, etwa in ein Feld des
                               ;; Inspektors), nicht als Umhängen auf die zuletzt überfahrene Zeile.
                               (and (> (or view.drag-row 0) 0) (> (or view.drop-row 0) 0)
                                    (not (and related (inside? related view.root))))
                               (do
                                 (set view.drop-row 0)
                                 (set view.drop-zone nil)
                                 (place-drop-mark view)))))
          :release (if (= button 1)
                       (do (set view.dragging-thumb false)
                           (finalize-drag view callbacks))
                       nil)
          :drag-end (when (not view.dragging-thumb) (finalize-drag view callbacks))
          :key (handle-key view key mods callbacks)
          _ nil)))))

(fn set-drop-target [view row zone]
  "Merkt ein Ziel für einen laufenden Zug (für Drehbücher: vorgetäuschte Bewegung verschiebt den Zeigerort nicht);
  zone (:before, :after, :into) gilt mit :drop-zones."
  (set view.drop-row (or row 0))
  (set view.drop-zone zone)
  (place-drop-mark view)
  view)

(fn cancel-drag [view]
  "Bricht einen laufenden Zug ab, ohne :on-drop oder :on-drag-end zu melden (Escape im Zug)."
  (when (> (or view.drag-row 0) 0)
    (set view.drag-row 0)
    (set view.drop-row 0)
    (set view.drop-zone nil)
    (place-drop-mark view))
  view)

(fn dragging? [view]
  "Ob gerade eine Zeile gezogen wird."
  (> (or view.drag-row 0) 0))

(fn finish-drag [view callbacks]
  "Schließt einen laufenden Zug wie das Loslassen (für Drehbücher, deren vorgetäuschte Eingabe nicht loslassen kann)."
  (when callbacks (set view.callbacks callbacks))
  (finalize-drag view callbacks)
  view)

(fn ensure-frame [view]
  (when view.frame
    (let [focused (= (engine.focused-element) view.viewport)]
      (when (not= focused view.frame-on)
        (set view.frame-on focused)
        (engine.set-element-hidden view.frame (not focused))))))

(fn step-view [view callbacks]
  (set view.callbacks callbacks)
  (ensure-frame view)
  (place-if-moved view)
  (handle-events view callbacks)
  (when view.edit ((. (require :ui_widgets_data_edit) :step) view))
  (when (> view.toggle-count 0) (set view.last-focus (engine.focused-element))))

(fn step [root-entry callbacks]
  "Je Schritt einmal: alle Ansichten nachführen; die Schrittnummer verhindert doppelte Arbeit über Wurzeln."
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (let [views state.views]
        (for [index (length views) 1 -1]
          (let [view (. views index)]
            (if (not (engine.element? view.root))
                (table.remove views index)
                (step-view view callbacks))))))))

;; --- Bau einer Ansicht ---

(fn header-description [view prefix]
  (let [header [:box {:id (.. prefix ".header") :style :table-header :layout :line :dir :row
                      :height (header-height) :gap 0 :padding [(pad-x) 0 (pad-x) 0]
                      :pointer {:ignore true}}]]
    (for [column 1 view.column-count]
      (table.insert header [:text {:id (.. prefix ".header" column) :text "" :style :table-header
                                   :font view.font :size view.size :padding 0 :wrap false
                                   :align-y :center :pointer {:ignore true}}]))
    header))

(fn set-rect [view rect]
  "Setzt die Fläche der Ansicht neu und legt Kopf, Rollbereich, Inhalt, Leiste und Plätze sofort neu (für
  Inhalte, die einer Fenstergröße schon während des Zugs folgen sollen). Inhalt, Auswahl und Bildlauf bleiben."
  (let [(x y w h) (table.unpack rect)]
    (engine.set-element-rect view.root x y w h)
    (place view))
  view)

(fn create [options]
  "Baut eine Zeilenansicht. options:
    :parent :rect              Elternteil und Fläche (Pflicht)
    :row-height                Zeilenhöhe (Vorgabe 26)
    :bar-width                 Breite der Bildlaufleiste (Vorgabe 10, 0 blendet sie ganz aus)
    :font :size                Schrift und Größe der Zeilen
    :columns                   Spalten [{\"width n} oder {:grow n}], Vorgabe eine wachsende
    :header                    Beschriftungen der Spalten (dann mit Kopfzeile)
    :indent :twisty :icon :swatch :mark   Teile einer Zeile (Baum, Liste)
    :selection                 :single (Vorgabe), :multiple oder :none
    :selected                  Anfangswahl (Zeile ab 1)
    :rows                      Inhalt beim Anlegen (sonst leer; `set-rows` tauscht ihn später)
    :drag :drop                Zeilen ziehen und als Ziel dienen
    :drop-zones                oberes/unteres Viertel der Zielzeile als Zone :before/:after
                               (Linie, `view.drop-zone` beim Ablegen), dazwischen :into
    :alt-updown                Alt+↑/↓ wählen keine Zeile (die Tasten gehören dem Aufrufer)
    :hit-role                  Rolle der Fläche hinter dem Treffer einer Zeile (:hit [von bis] in Bytes ihres
                               :label), nur bei einer Spalte; ohne Angabe ohne Hervorhebung
    :toggles :dims             Zahl der Umschalter je Zeile (Zeile :toggles [{:symbol :strong}]) und
                               blasse Beschriftung (Zeile :dim :inherited/:own)
    :on-select :on-activate :on-context :on-drop :on-drag-end :on-scroll :on-toggle   Rückrufnamen
               (:on-toggle bekommt (Eintrag Zeile Nummer))
               (:on-context bekommt (Eintrag Zeile [x y]) mit dem Ort des Rechtsklicks)
  Liefert den Eintrag; er liegt in engine.state und übersteht F5."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 300 200]))
        prefix (next-prefix (or opts.kind :list))
        ids {}
        columns (or opts.columns [{:grow 1}])
        view {:prefix prefix :ids ids :root nil :viewport nil :content nil :track nil :thumb nil
              :kind (or opts.kind :list)
              :frame nil :slots [] :pool {:lines {} :slots 0 :first nil} :rows [] :row-count 0
              :visible [] :selected (or opts.selected 0) :selection-mode (or opts.selection :single)
              :multi (multi.multi-selection) :row-height (or opts.row-height (row-height))
              :bar-width (if (= opts.bar-width nil) (bar-width) opts.bar-width)
              :font (or opts.font 0) :size (or opts.size (metrics.get :font-body))
              ;; Die Schrift, wie der Aufrufer sie angegeben hat: nil (keine Angabe) oder die Zahl, auch 0 für die
              ;; eingebaute Pixelschrift. `:font` trägt für die Zeilen immer eine Zahl; das Bearbeiten in der Zeile
              ;; (ui_widgets_data_edit) gibt dagegen nur eine ausdrückliche Angabe weiter.
              :font-given opts.font
              :columns columns :column-count (length columns) :column-gap 0
              :widths [] :indent opts.indent :twisty opts.twisty :twisty-symbol (= opts.twisty-symbol true) :icon opts.icon
              ;; Mit :twisty-collapse belegt die Pfeilspalte keinen Platz, solange keine Zeile Kinder hat.
              :twisty-collapse (= opts.twisty-collapse true) :no-branch false
              :swatch opts.swatch :mark opts.mark :drag (= opts.drag true) :drop (= opts.drop true)
              :drop-zones (= opts.drop-zones true) :drop-zone nil :drop-mark nil
              :alt-updown (= opts.alt-updown true)
              :toggle-count (or opts.toggles 0) :dims (= opts.dims true) :on-toggle opts.on-toggle
              ;; Rolle der Fläche hinter einem Treffer (Zeile :hit [von bis]); nur bei einer Spalte.
              :hit-role (and opts.hit-role (<= (length columns) 1) opts.hit-role)
              :last-focus nil
              :header opts.header :header-labels opts.header :header-texts []
              :on-select opts.on-select :on-activate opts.on-activate :on-context opts.on-context
              :on-drop opts.on-drop :on-drag-end opts.on-drag-end :on-scroll opts.on-scroll
              :callbacks nil :offset 0 :visible? false :viewport-h (math.max 1 h)
              :dragging-thumb false :drag-row 0 :drop-row 0 :press-row 0 :frame-on false
              :laid-x nil :laid-y nil :laid-w nil :laid-h nil :laid-epoch nil
              :layout-epoch opts.layout-epoch
              :content-x x :content-y y :content-w (math.max 1 w)}]
    (set view.root
         (ui.build-under [:box {:id (.. prefix ".root") :rect [x y w h] :style :panel}]
                          {:parent opts.parent :ids ids}))
    (set view.root (. ids (.. prefix ".root")))
    (when view.header
      (ui.build-under (header-description view prefix) {:parent view.root :ids ids}))
    (set view.header (. ids (.. prefix ".header")))
    (when view.header
      (for [column 1 view.column-count]
        (table.insert view.header-texts (. ids (.. prefix ".header" column)))))
    (ui.build-under [:box {:id (.. prefix ".viewport") :layout :scroll :style :panel
                            :pointer {:hit true :wheel true} :focusable true :takes-arrows true}]
                     {:parent view.root :ids ids})
    (set view.viewport (. ids (.. prefix ".viewport")))
    (ui.build-under [:free {:id (.. prefix ".content")}] {:parent view.viewport :ids ids})
    (set view.content (. ids (.. prefix ".content")))
    (ui.build-under [:box {:id (.. prefix ".track") :style :scrollbar-track :pointer {:hit true}}]
                     {:parent view.root :ids ids})
    (set view.track (. ids (.. prefix ".track")))
    (ui.build-under [:box {:id (.. prefix ".thumb") :style :scrollbar-thumb
                            :pointer {:hit true :drag true}}]
                     {:parent view.root :ids ids})
    (set view.thumb (. ids (.. prefix ".thumb")))
    (ui.build-under [:box {:id (.. prefix ".frame") :style :entry :hidden true
                            :pointer {:ignore true}}]
                     {:parent view.root :ids ids})
    (set view.frame (. ids (.. prefix ".frame")))
    (engine.set-element-style-property view.frame 0 0 0 0 0)
    ;; Einfügelinie beim Ziehen zwischen Zeilen (Rolle der Reiterlinie; ohne sie keine Linie).
    (when view.drop-zones (set view.drop-mark ((. (require :ui_tab_mark) :create) view.root)))
    (let [height (math.max 1 (- h (if view.header (header-height) 0)))
          needed (math.max 1 (+ (math.ceil (/ height view.row-height)) 1))]
      (for [index 1 needed] (build-slot view index))
      (set view.viewport-h height))
    (when (= view.selection-mode :multiple)
      (when (> (or opts.selected 0) 0)
        (multi.selection-pick view.multi opts.selected false false))
      (set view.selected 0))
    (set view.selected (if (and (> view.selected 0) (= view.selection-mode :single)) view.selected 0))
    (table.insert (. (store) :views) view)
    (place view)
    ;; :rows gilt schon beim Anlegen, nicht erst nach `set-rows`. Ohne die Angabe bleibt es bei der leeren Ansicht.
    (when opts.rows (set-rows view opts.rows))
    view))

;; --- Wurzelliste ---

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Grundelemente und der Datenansichten auf."
  (widgets.set-watch :data step)
  (widgets.ensure-root name root routes {:watches [:basic :data]}))

(fn remove [view]
  "Entfernt eine Ansicht samt Elementen und Eintrag."
  (when (and view.edit view.callbacks) (tset view.callbacks view.edit.name nil))
  (when (and view.root (engine.element? view.root)) (engine.remove-element view.root))
  (let [views (. (store) :views)]
    (for [index (length views) 1 -1]
      (when (= (. views index) view) (table.remove views index))))
  view)

(widgets.set-watch :data step)

{:add-root add-root :create create :step step :remove remove :store store :next-prefix next-prefix
 :inside? inside? :call-name call-name
 :set-rows set-rows :set-selected set-selected :selected selected :selection-indices selection-indices
 :set-offset set-offset :scroll-to scroll-to :refresh refresh :select-quietly select-quietly
 :finish-drag finish-drag :cancel-drag cancel-drag :dragging? dragging? :set-drop-target set-drop-target :place place :set-rect set-rect :mark-laid mark-laid
 :maximum-offset maximum-offset :thumb-height thumb-height
 :row-selected? row-selected? :row-of-target row-of-target :row-part row-part
 :slot-of-row slot-of-row :row-height row-height :header-height header-height :pad-x pad-x}
