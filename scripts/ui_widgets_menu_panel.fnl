;; Menüpanel als ui-Baum. Ein Panel ist ein Kasten mit der Rolle :menu; darin liegen die Zeilen (Text, Kürzel,
;; Haken oder Symbol, Pfeil für ein Untermenü, Trenner) als freie Kinder. Die Zeilen setzt dieses Modul selbst in
;; Flächenkoordinaten; ein Zeilenfenster (Bildlauf) blendet aus, was nicht in das Panel passt. Grund: Ein nativer
;; Rollbereich zeichnet eine per Stil ausgewählte Zeile nicht; ohne ihn
;; bleibt die Auswahl sichtbar und der Bildlauf ist ohnehin nur ein Versatz weniger Zeilen.
;;
;;   (let [plan (panel.plan items {:prefix "menue.datei" :area [1280 720] :font font :size 13})
;;         entry (popups.open {:anchor titel :area [1280 720] :size [plan.width plan.height]
;;                             :content plan.content :panel-style :menu :panel-layout :free})]
;;     (set entry.menu (panel.attach plan entry))  (panel.layout entry.menu))
;;
;; Optionen von plan: :band-under legt das Auswahlband (Rolle :band-role, Vorgabe :selection) deckend unter die
;; Zeilen; die Zeilen tragen :item-role und die gewählte Zeile bekommt ihren Zustand SELECTED (Textfarbe der Rolle auf
;; dem Band); :arrows zeigt bei Überlauf oben und unten einen Pfeil (13 dp hoch), ein Klick rollt um 36 dp.
;;
;; Die Kennungen der Zeilen stehen als "<Präfix>.r<N>" (Text: ".label", Kürzel: ".short", Haken: ".check", Pfeil:
;; ".arrow"); sie sind stabil und überstehen F5.
(local engine (require :engine))
(local ui (require :ui))
(local model (require :ui_widgets_menu_model))
(local metrics (require :ui_metrics))
(local theme (require :ui_theme))

(fn standard? []
  "Standardthema (Grauleiter ohne eigene Formwerte einer Anwendung): Auswahlband in der Auswahlfarbe und Trenner im
  Rand der Popup-Ebene."
  (theme.standard?))

(fn padding [] (metrics.get :padding-small))
(fn row-text-size [] (metrics.get :font-body))
(local CHECK-SYMBOL "checkmark")
;; Höhe der Überlaufpfeile und Rollweite je Klick.
(local ARROW-HEIGHT 13)
(local ARROW-STEP 36)

(fn id [prefix suffix]
  (.. prefix "." (tostring suffix)))

(fn row-id [prefix index] (id prefix (.. "r" index)))
(fn part-id [prefix index part] (id prefix (.. "r" index "." part)))

(fn native-measure [font size]
  "Maßfunktion der Menüzellen. engine.text-width liefert dieselben Breiten wie ein Elementmaß, aber ohne Layoutlauf
  und Rechteckabfrage je Eintrag. Der zweite Wert (Wurzel) bleibt nil; Aufrufer, die eine
  Wurzel erwarten, prüfen ihn."
  (values (fn [text] (engine.text-width (or text "") size font)) nil))

(fn pointer [enabled]
  (if enabled {:hit true} {:hit true :disabled true}))

(fn item-style [options] (or (and options options.item-role) :menu-item))

(fn check-part [prefix index item options]
  "Haken- oder Symbolspalte eines Eintrags (leer, aber mit fester Breite). :image-slot gibt der Marke zusätzlich
  einen Bildplatz (Kleinbild): Das Symbol der Art steht, bis ein Bild gesetzt wird (set-row-image); ohne
  :image-slot entsteht kein Bild."
  (let [element (if (= (length (or item.symbol "")) 0) CHECK-SYMBOL item.symbol)
        symbol? (or item.checked (> (length (or item.symbol "")) 0))]
    (let [column [:box {:id (part-id prefix index :check) :style (item-style options)
                        ;; Ohne eigenen Innenabstand; der der Rolle (6 links/rechts) drückte die 16er-Marke sonst auf
                        ;; 6 Bildpunkte zusammen, und der Haken würde abgeschnitten.
                        :padding [0 0 0 0]
                        :width (metrics.get :menu-check-width) :height (model.row-height)
                        :layout :stack :align :center}]
          ;; Der Träger der Marke bleibt durchsichtig. Ohne Farbe zeichnet ein Kasten die Vorgabe des Elementspeichers
          ;; (deckend weiß), und in den Menüs stünde hinter jedem Haken und jedem Symbol ein weißes Quadrat.
          mark [:box {:id (part-id prefix index :mark) :width (metrics.get :icon-size) :height (metrics.get :icon-size)
                      :color [0 0 0 0]
                      :layout :stack :align :center :align-x :center :align-y :center
                      :pointer {:disabled (not item.enabled)}}]]
      ;; Kinder nur anlegen, wenn es sie gibt: Ein nil in der Beschreibung lehnt das Layout ab.
      ;; :swatch [r g b a] (Farbetikett): ein kleines gerundetes Farbfeld unter dem Haken (Blender, Godot); der Haken
      ;; des gewählten Eintrags steht darauf.
      (when item.swatch
        (table.insert mark
                      [:box {:id (part-id prefix index :mark-swatch) :color item.swatch :radius 3 :width 12 :height 12
                             :align-x :center :align-y :center :pointer {:ignore true}}]))
      (when symbol?
        (table.insert mark
                      [:box {:id (part-id prefix index :mark-symbol) :symbol element
                             :symbol-size (metrics.get :icon-size)
                             ;; :symbol-role tönt das Symbol (Farbe je Art in „+ Komponente“).
                             :style (or item.symbol-role :symbol)
                             :width (metrics.get :icon-size) :height (metrics.get :icon-size)
                             :align-x :center :align-y :center :pointer {:disabled (not item.enabled)}}]))
      (when item.image-slot
        ;; Weiß tönt das Bild; ein Kasten ohne Bild ist durchsichtig (wie die Kachel des Browsers).
        (table.insert mark
                      [:box {:id (part-id prefix index :mark-image) :color [1 1 1 1] :hidden (not item.image)
                             :width (metrics.get :icon-size) :height (metrics.get :icon-size)
                             :align-x :center :align-y :center :pointer {:ignore true}}]))
      (when (or symbol? item.image-slot item.swatch) (table.insert column mark))
      column)))

(fn text-part [prefix index item part text extra]
  "Ein Textteil einer Zeile; gesperrte Einträge tragen den gesperrten Zustand der Rolle."
  (let [props {:id (part-id prefix index part) :text (or text "") :style (item-style extra)
               :padding 0 :align-y :center :size (row-text-size)
               :pointer {:disabled (not item.enabled)}}]
    (each [key value (pairs (or extra {}))] (when (not= key :item-role) (tset props key value)))
    [:text props]))

(fn row-description [prefix index item options]
  "Zeile eines Eintrags; Trenner ist eine Linie ohne Treffer."
  (if item.separator
      [:box {:id (row-id prefix index) :style (if (standard?) :menu-separator :separator) :rect [0 0 1 1]
             :pointer {:ignore true}}]
      (let [row [:box {:id (row-id prefix index) :style (item-style options) :height (model.row-height)
                       :min-height (model.row-height) :max-height (model.row-height)
                       :rect [0 0 (or options.width 120) (model.row-height)]
                       :layout :line :dir :row :align :center :gap 0 :padding [(metrics.get :padding) 0 (metrics.get :padding) 0]
                       :pointer (pointer item.enabled)}]]
        (when options.check
          (table.insert row (check-part prefix index item options)))
        (table.insert row (text-part prefix index item :label item.label
                                     {:font (or options.font 0) :align :start :item-role options.item-role}))
        ;; :detail ist ein gedämpfter Zusatz hinter der Beschriftung (Ordner einer Datei im
        ;; Schnellöffnen, wie VS Code und Godot); ohne die Angabe entsteht kein Element.
        (when (> (length (or item.detail "")) 0)
          (table.insert row [:text {:id (part-id prefix index :detail) :text item.detail :style :dim
                                    :padding 0 :align-y :center :size (row-text-size) :font (or options.font 0)
                                    :margin [(metrics.get :padding) 0 0 0] :pointer {:ignore true}}]))
        (table.insert row [:spacer {:grow 1}])
        (when (> (length (or item.shortcut "")) 0)
          (table.insert row (text-part prefix index item :short item.shortcut
                                       {:font (or options.font 0) :align :end :item-role options.item-role})))
        (when item.items
          ;; Untermenüpfeil aus der Winkelfamilie (chevron-right).
          (table.insert row [:box {:id (part-id prefix index :arrow) :style :symbol
                                   :width (metrics.get :number-step-symbol) :height (metrics.get :number-step-symbol)
                                   :symbol "chevron-right" :symbol-size (metrics.get :number-step-symbol)
                                   :align-y :center :margin [(metrics.get :gap) 0 (metrics.get :gap) 0]
                                   :pointer {:disabled (not item.enabled)}}]))
        row)))

(fn plan [items options]
  "Plant ein Menüpanel aus Einträgen. options: :prefix (Pflicht), :font, :size, :area [Breite Höhe], :max-width,
  :max-height. Liefert Breite, Höhe, Zeilenhöhen und die Zeilenbeschreibungen."
  (let [opts (or options {})
        prefix (assert opts.prefix "ui_widgets_menu_panel: prefix fehlt")
        normalized (model.normalize items)
        (measure measure-root) (native-measure (or opts.font 0) (or opts.size (row-text-size)))
        area (or opts.area [1280 720])
        ;; Die Maße der Zeile aus dem Thema (Innenabstand links und rechts, Haken- und Symbolspalte, Pfeil mit seinem
        ;; Abstand). Mit den Vorgaben des Modells (6, 22, 16, 6) wäre ein Menü ohne Kürzelspalte, dessen längste
        ;; Beschriftung die Breite bestimmt, 6 dp zu schmal, und der Text liefe über den Rand.
        width (model.width normalized measure {:padding (metrics.get :padding) :right (metrics.get :padding)
                                               :check (metrics.get :menu-check-width)
                                               :arrow (+ (metrics.get :number-step-symbol) (* 2 (metrics.get :gap)))})
        width (math.min width (or opts.max-width (- (. area 1) 16)))
        ;; Eine feste Breite (Popup eines Auswahlfelds in Feldbreite) ersetzt die gemessene.
        width (or opts.width width)
        _ (when measure-root (engine.remove-element measure-root))
        content-height (model.content-height normalized)
        max-height (or opts.max-height (- (. area 2) 16))
        height (math.min (+ content-height (* 2 (padding))) max-height)
        rows []
        offsets (model.row-offsets normalized)
        ;; Eine Auswahlfarbe: Im Standardthema ist das Band ohne eigene Rolle die gewählte Listenzeile
        ;; (`:selected-row`, gewählt: `:accent-soft`) und liegt deckend unter den Zeilen, wie die Auswahl in Baum,
        ;; Liste und Kachel. Anwendungen mit eigener Bandrolle und die Adwaita-Themen behalten ihr Band.
        own-band (and (standard?) (not opts.band-role))
        band-under (or opts.band-under own-band)
        highlight [:box {:id (id prefix :highlight) :style (or opts.band-role (if own-band :selected-row :selection))
                         :selected own-band :rect [0 0 1 1]}]
        content []]
    ;; :check false lässt die Haken- und Symbolspalte weg (kompakte Zeilen des Popups eines Auswahlfelds).
    (let [check-column (and (not= opts.check false)
                            (or (model.has-any? normalized :checked) (model.has-any? normalized :symbol)
                                (model.has-any? normalized :image-slot) (model.has-any? normalized :swatch)))]
      (each [index item (ipairs normalized)]
        (table.insert rows (row-description prefix index item {:font opts.font :size opts.size :width width
                                                              :check check-column :item-role opts.item-role}))))
    ;; Das deckende Band liegt vor den Zeilen, damit der Text darüber steht.
    (when band-under (table.insert content highlight))
    (each [_ row (ipairs rows)] (table.insert content row))
    ;; Der Markenkasten liegt über den Zeilen (Rolle :selection, durchscheinender Akzent); Zeiger und Text der Zeilen
    ;; bleiben darunter erreichbar, weil der Kasten keinen Treffer nimmt.
    (when (not band-under) (table.insert content highlight))
    (when opts.arrows
      ;; Überlaufpfeile (erst bei Überlauf sichtbar): Treffer mit einem gefüllten Dreieck (7 × 4) darin.
      (each [_ name (ipairs [:up :down])]
        (table.insert content [:box {:id (id prefix (.. "arrow-" (tostring name))) :color [0 0 0 0] :rect [0 0 1 1]
                                     :layout :stack :hidden true :pointer {:hit true}}
                               [:box {:id (id prefix (.. "arrow-" (tostring name) ".form")) :style (or opts.item-role :menu-item)
                                      :form (if (= name :up) :triangle-up :triangle-down) :form-hard true
                                      :width 7 :height 4 :align-x :center :align-y :center
                                      :pointer {:ignore true}}]])))
    {:prefix prefix :items normalized :width width :height height :band-under band-under
     :item-role opts.item-role :arrows opts.arrows
     :content-height content-height :offsets offsets :rows rows :content content}))

(fn set-row-image [record path]
  "Kleinbild der Marke einer Zeile (:image-slot): path setzt das Bild und blendet das Symbol der Art aus, nil nimmt
  es fort. Ohne Bildplatz tut es nichts."
  (let [box (and record record.mark-image)]
    (when (and box (engine.element? box))
      (let [visual (engine.element-visual box)]
        (when visual (engine.set-box-image visual (or path ""))))
      (engine.set-element-hidden box (not path))
      (when (and record.mark-symbol (engine.element? record.mark-symbol))
        (engine.set-element-hidden record.mark-symbol (not path))))))

(fn row-map [prefix items ids]
  "Tabelle Elementkennung → Zeile für Zeilen und ihre Teile."
  (let [result {}]
    (each [index item (ipairs items)]
      (let [put (fn [name] (let [handle (. ids name)]
                             (when handle (tset result handle index))))]
        (put (row-id prefix index))
        (when (not item.separator)
          (put (part-id prefix index :label))
          (put (part-id prefix index :short))
          (put (part-id prefix index :arrow))
          (put (part-id prefix index :check))
          (put (part-id prefix index :mark))
          (put (part-id prefix index :mark-symbol))
          (put (part-id prefix index :mark-image)))))
    result))

(fn register [plan ids panel options]
  "Macht aus einem gebauten Panel einen Eintrag mit Kennungen, Auswahl und Bildlauf."
  (let [prefix plan.prefix
        records []
        by-element (row-map prefix plan.items ids)]
    (each [index item (ipairs plan.items)]
      (let [record {:index index :item item :box (. ids (row-id prefix index))
                    :label (. ids (part-id prefix index :label))
                    :short (. ids (part-id prefix index :short))
                    :arrow (. ids (part-id prefix index :arrow))
                    :check (. ids (part-id prefix index :check))
                    :mark (. ids (part-id prefix index :mark))
                    :mark-symbol (. ids (part-id prefix index :mark-symbol))
                    :mark-image (. ids (part-id prefix index :mark-image))}]
        (when (and record.mark-image item.image) (set-row-image record item.image))
        (table.insert records record)))
    {:prefix prefix :plan plan :panel panel :ids ids :rows records :by-element by-element
     :highlight (. ids (id prefix :highlight))
     :arrow-up (. ids (id prefix :arrow-up)) :arrow-down (. ids (id prefix :arrow-down))
     :active 0 :offset 0 :child nil :laid-x nil :laid-offset nil :laid-active nil
     :options (or options {})}))

(fn attach [plan entry options]
  "Eintrag zum Hauptpanel eines Popups (die Kennungen stammen aus entry.ids)."
  (register plan entry.ids entry.panel options))

(fn build-under [plan parent options]
  "Baut ein eigenständiges Panel (Untermenü) unter parent; liefert den Eintrag."
  (let [opts (or options {})
        box [:box {:id (id plan.prefix :panel) :style :menu :layout :free
                   :rect [0 0 plan.width plan.height]}]
        ids (or opts.ids {})
        routes (or opts.routes {:shortcuts {} :edits {}})]
    (each [_ child (ipairs plan.content)] (table.insert box child))
    (ui.build-under box {:parent parent :ids ids :routes routes})
    (register plan ids (. ids (id plan.prefix :panel)) opts)))

(fn overflow? [record]
  "Ob der Inhalt höher ist als das Panel (nur mit :arrows)."
  (let [(x y w h) (engine.element-rect record.panel)]
    (and record.plan.arrows (> record.plan.content-height (- h (* 2 (padding)))))))

(fn visible-height [record]
  "Höhe des Zeilenfensters: Panel ohne Innenabstand, bei Überlauf mit Pfeilen ohne deren Höhe."
  (let [(x y w h) (engine.element-rect record.panel)]
    (math.max 1 (- h (* 2 (padding)) (if (overflow? record) (* 2 ARROW-HEIGHT) 0)))))

(fn mark-active-text [record]
  "Mit :band-under: Die Teile der gewählten Zeile tragen den Zustand SELECTED ihrer Rolle (Textfarbe auf dem Band)."
  (when (not= record.marked-active record.active)
    (let [mark (fn [index on]
                 (let [row (. record.rows index)]
                   (when row
                     (each [_ part (ipairs [row.label row.short row.arrow row.mark])]
                       (when (and part (engine.element? part)) (engine.set-element-selected part on))))))]
      (when record.marked-active (mark record.marked-active false))
      (when (> record.active 0) (mark record.active true))
      (set record.marked-active record.active))))

(fn layout-rows [record]
  "Setzt die Zeilen in das sichtbare Fenster; Zeilen außerhalb werden ausgeblendet. Nur bei geänderter Lage oder
  geändertem Bildlauf."
  (let [(x y w h) (engine.element-rect record.panel)]
    (when (or (not= record.laid-x x) (not= record.laid-y y) (not= record.laid-w w)
              (not= record.laid-h h) (not= record.laid-offset record.offset)
              (not= record.laid-active record.active))
      (set record.laid-x x)
      (set record.laid-y y)
      (set record.laid-w w)
      (set record.laid-h h)
      (set record.laid-offset record.offset)
      (set record.laid-active record.active)
      (let [arrows (overflow? record)
            arrow-h (if arrows ARROW-HEIGHT 0)
            inner-x (+ x (padding))
            inner-w (math.max 1 (- w (* 2 (padding))))
            top (+ y (padding) arrow-h)
            bottom (- (+ y h) (padding) arrow-h)]
        (when record.plan.arrows
          (when (and record.arrow-up (engine.element? record.arrow-up))
            (engine.set-element-rect record.arrow-up inner-x (+ y (padding)) inner-w ARROW-HEIGHT)
            (engine.set-element-hidden record.arrow-up (not arrows))
            (engine.set-element-rect record.arrow-down inner-x (- (+ y h) (padding) ARROW-HEIGHT) inner-w ARROW-HEIGHT)
            (engine.set-element-hidden record.arrow-down (not arrows))))
        (each [_ row (ipairs record.rows)]
          (let [row-top (+ top (- (. record.plan.offsets row.index) record.offset))
                row-height (model.height-of row.item)
                shown (and (>= row-top (- top 0.01)) (<= (+ row-top row-height) (+ bottom 0.01)))]
            (if row.item.separator
                (engine.set-element-rect row.box inner-x (+ row-top 4) (math.max 1 (- inner-w 16)) 1)
                (engine.set-element-rect row.box inner-x row-top inner-w row-height))
            (engine.set-element-hidden row.box (not shown))))
        (when record.highlight
          (let [row (. record.rows record.active)
                row-top (and row (+ top (- (. record.plan.offsets record.active) record.offset)))
                row-height (and row (model.height-of row.item))
                shown (and row row-top (>= row-top (- top 0.01))
                           (<= (+ row-top row-height) (+ bottom 0.01)))]
            (if shown
                (do (engine.set-element-rect record.highlight inner-x row-top inner-w row-height)
                    (engine.set-element-hidden record.highlight false))
                (engine.set-element-hidden record.highlight true))))
        (when record.plan.band-under (mark-active-text record)))))
  record)

(fn row-of [record element]
  "Zeile zu einem Element im Panel oder 0."
  (var current element)
  (var found 0)
  (for [_ 1 (engine.element-count) &until (or (> found 0) (not current))]
    (let [index (. record.by-element current)]
      (if index (set found index) (set current (engine.element-parent current)))))
  found)

(fn select-row [record index]
  "Wählt eine Zeile; den sichtbaren Akzent zeichnet der Markenkasten (Rolle :selection) über den Zeilen. Die Zeilen
  selbst bleiben unstilisiert: Eine per Stil ausgewählte Zeile verschwände in einem Panel aus dem Bild."
  (set record.active index)
  (set record.laid-x nil)
  index)

(fn set-offset [record offset]
  "Setzt den Bildlauf (geklemmt), merkt ihn und legt die Zeilen neu."
  (let [content record.plan.content-height
        visible (visible-height record)
        value (model.clamp-offset offset content visible)]
    (set record.offset value)
    (set record.laid-x nil)
    (layout-rows record)
    value))

(fn scroll-by [record rows]
  "Rollt um rows Zeilen (positiv nach unten)."
  (set-offset record (+ record.offset (* rows (model.row-height)))))

(fn reveal [record index]
  "Rollt die Zeile ins Bild."
  (when (and (> index 0) (. record.plan.offsets index))
    (let [top (. record.plan.offsets index)
          height (model.height-of (. record.rows index :item))
          visible (visible-height record)]
      (set-offset record (model.reveal record.offset top (+ top height) visible)))))

(fn arrow-of [record element]
  "-1 für den oberen, 1 für den unteren Überlaufpfeil, wenn element dazu gehört, sonst 0."
  (var current element)
  (var found 0)
  (for [_ 1 4 &until (or (not= found 0) (not current))]
    (if (and record.arrow-up (= current record.arrow-up)) (set found -1)
        (and record.arrow-down (= current record.arrow-down)) (set found 1)
        (set current (engine.element-parent current))))
  found)

(fn scroll-pixels [record amount]
  "Rollt um amount dp (positiv nach unten); die Pfeile rollen um ARROW-STEP."
  (set-offset record (+ record.offset amount)))

(fn row-rect [record index]
  "Sichtbares Rechteck einer Zeile."
  (let [row (. record.rows (or index 0))]
    (when row (engine.element-rect row.box))))

{:plan plan :native-measure native-measure :attach attach :build-under build-under :register register
 :set-row-image set-row-image :layout layout-rows
 :row-of row-of :select-row select-row :set-offset set-offset :scroll-by scroll-by :reveal reveal
 :arrow-of arrow-of :scroll-pixels scroll-pixels :ARROW-STEP ARROW-STEP
 :row-rect row-rect :row-description row-description :id id :row-id row-id :part-id part-id
 :padding padding :row-text-size row-text-size}
