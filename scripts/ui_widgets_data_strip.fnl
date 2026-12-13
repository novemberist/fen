;; Bildlaufstreifen: waagerechte feste Elemente mit Pfeilen und Sichtbarmachen. Die Elemente sind Knöpfe der
;; Grundelemente (mit Symbol oder Text) als freie Kinder; der Streifen verschiebt sie, blendet aus,
;; was nicht hineinpasst, und rollt mit den Pfeilen oder dem Rad. Sichtbarmachen eines Elements über scroll-to.
;;
;;   (local strip (require :ui_widgets_data_strip))
;;   (local leiste (strip.create {:parent root :rect [20 20 400 40]
;;                                :items [{:symbol "save" :width 40 :on-click "sichern"}
;;                                        {:text "Neu" :width 60 :on-click "neu"}]}))
;;   (strip.scroll-to leiste 2)
;;
;; Rückrufe der Elemente sind Namen aus der Tabelle, die ui.step bekommt (F5); die Pfeile bedient das Modul.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local model (require :ui_widgets_data_model))

(local metrics (require :ui_metrics))

(fn arrow-width [] (metrics.get :toolbar-button-width))
(fn strip-height [] (metrics.get :button-height))

(fn store []
  (when (not engine.state.ui-widgets-data-strip)
    (set engine.state.ui-widgets-data-strip {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-data-strip)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "streifen-" state.counter)))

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
      (widgets.ensure-root entry.name top entry.routes {:watches [:basic :data-strip]}))
    entry))

(fn inside? [element root]
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn item-width [item size]
  (or item.width
      (let [symbol (if (and item.symbol (> (length item.symbol) 0)) 20 0)
            text (if (and item.text (> (length item.text) 0))
                     (+ 12 (math.floor (* (length item.text) size 0.62)))
                     0)
            gap (if (and (> symbol 0) (> text 0)) 4 0)]
        (math.max 28 (+ symbol text gap 16)))))

(fn widths-of [record]
  (let [result []]
    (each [index item (ipairs record.items)]
      (tset result index (or (. record.widths index) (item-width item record.size))))
    result))

(fn content-area [record]
  (let [(x _ w _) (engine.element-rect record.root)]
    (values (+ x (arrow-width) (metrics.get :gap)) (math.max 1 (- w (* 2 (+ (arrow-width) (metrics.get :gap))))))
    ))

(fn maximum [record]
  (model.strip-maximum (widths-of record) (metrics.get :gap) (content-area record)))

(fn place [record]
  "Setzt Pfeile und Elemente; blendet aus, was nicht in die Fläche passt. In Ruhe kostet es nichts."
  (let [(x y w h) (engine.element-rect record.root)
        height (math.min h (strip-height))
        widths (widths-of record)
        total (model.strip-total widths (metrics.get :gap))
        (content-x content-w) (content-area record)
        max-offset (math.max 0 (- total content-w))
        offset (math.max 0 (math.min record.offset max-offset))]
    (when (or (not= record.laid-x x) (not= record.laid-y y) (not= record.laid-w w)
              (not= record.laid-h h) (not= record.laid-offset offset))
      (set record.laid-offset offset)
      (set record.offset offset)
      (engine.set-element-rect record.left.root x (+ y (math.floor (/ (- h height) 2))) (arrow-width) height)
      (engine.set-element-rect record.right.root (+ x (- w (arrow-width))) (+ y (math.floor (/ (- h height) 2))) (arrow-width) height)
      (engine.set-element-hidden record.left.root (not (> max-offset 0)))
      (engine.set-element-hidden record.right.root (not (> max-offset 0)))
      (when record.bridges-ok
        (let [left-on (and (> max-offset 0) (> offset 0))
              right-on (and (> max-offset 0) (< offset max-offset))]
          (when (not= left-on record.left-on)
            (set record.left-on left-on) (basic.set-enabled record.left left-on))
          (when (not= right-on record.right-on)
            (set record.right-on right-on) (basic.set-enabled record.right right-on))))
      (let [offsets (model.strip-offsets widths (metrics.get :gap))]
        (each [index record-item (ipairs record.items)]
          (let [position (+ content-x (. offsets index) (- offset))
                width (. widths index)]
            (engine.set-element-rect record-item.root position (+ y (math.floor (/ (- h height) 2))) width height)
            (engine.set-element-hidden record-item.root
                                       (or (not (model.strip-visible? offset (. offsets index) width content-w))
                                           (< (+ position width) content-x)
                                           (> position (+ content-x content-w)))))))
      (set record.laid-x x) (set record.laid-y y) (set record.laid-w w) (set record.laid-h h)))
  record)

(fn set-offset [record value]
  (set record.offset (math.max 0 (math.min (or value 0) (maximum record))))
  (place record)
  record)

(fn scroll-to [record index]
  "Rollt das Element mit diesem Index ganz ins Bild."
  (let [widths (widths-of record)
        offsets (model.strip-offsets widths (metrics.get :gap))
        position (. offsets (or index 0))
        width (. widths (or index 0))]
    (when (and position width)
      (set record.offset (model.strip-reveal record.offset position width (content-area record)
                                             (maximum record)))
      (place record)))
  record)

(fn scroll-by [record direction]
  "Rollt um ein sichtbares Element (Richtung -1 oder 1)."
  (let [widths (widths-of record)
        offsets (model.strip-offsets widths (metrics.get :gap))
        step (or (. widths 1) 40)]
    (set-offset record (+ record.offset (* direction step))))
  record)

(fn ensure-bridges [record callbacks]
  (when (and callbacks (not= record.callbacks callbacks))
    (set record.callbacks callbacks)
    (tset callbacks record.left-name (fn [_button _action] (scroll-by record -1)))
    (tset callbacks record.right-name (fn [_button _action] (scroll-by record 1)))
    (set record.bridges-ok true)
    (set record.left-on nil)
    (set record.right-on nil)))

(fn step-record [record callbacks]
  (ensure-bridges record callbacks)
  (place record)
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related _button _x _y _dx _dy wx wy _key _mods) (engine.ui-event index)]
      (when (and (= kind :wheel) target (inside? target record.root))
        (let [delta (if (and wx (not= wx 0)) wx (- (or wy 0)))]
          (set-offset record (+ record.offset (* -24 delta))))))))

(fn step [root-entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (table.remove records index)
                (step-record record callbacks))))))))

(fn create [options]
  "Baut einen Bildlaufstreifen. options: :parent :rect :items :size :font. items: {:text :symbol :width
  :on-click :hint :enabled}. Liefert den Eintrag mit :root :items :left :right."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 40]))
        prefix (next-prefix)
        ids {}
        record {:prefix prefix :items [] :widths [] :callbacks nil :offset 0
                :left-name (.. prefix ".links") :right-name (.. prefix ".rechts")
                :left-on nil :right-on nil :bridges-ok false :size (or opts.size (metrics.get :font-body))
                :laid-x nil :laid-y nil :laid-w nil :laid-h nil}]
    (ensure-watches opts.parent)
    (set record.root (ui.build-under [:box {:id (.. prefix ".root") :rect [x y w h] :style :toolbar}]
                                      {:parent opts.parent :ids ids}))
    (set record.left (basic.button {:parent record.root :rect [x y (arrow-width) (strip-height)] :symbol "arrow-left"
                                    :symbol-size (metrics.get :icon-size-small) :on-click record.left-name}))
    (set record.right (basic.button {:parent record.root :rect [(- (+ x w) (arrow-width)) y (arrow-width) (strip-height)]
                                     :symbol "arrow-right" :symbol-size (metrics.get :icon-size-small) :on-click record.right-name}))
    (each [index item (ipairs (or opts.items []))]
      (let [width (item-width item record.size)
            button (basic.button {:parent record.root
                                  :rect [x y width (strip-height)]
                                  :text (or item.text "") :symbol (or item.symbol "")
                                  :symbol-size (or item.symbol-size 16)
                                  :on-click item.on-click :enabled (not= item.enabled false)})]
        (table.insert record.items button)
        (tset record.widths index width)
        (when item.hint (basic.hint button item.hint))))
    (table.insert (. (store) :records) record)
    (place record)
    record))

(fn remove [record]
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

(widgets.set-watch :data-strip step)

{:create create :scroll-to scroll-to :scroll-by scroll-by :set-offset set-offset
 :place place :maximum maximum :remove remove :store store}
