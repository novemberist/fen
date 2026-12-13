;; Suchbaum: Suchfeld, Baum und Fußknöpfe. Der Filter ist der hierarchische Filter aus tree_filter.fnl: Der
;; Suchtext filtert beim Tippen im nächsten Schritt (der Wächter liest das Feld vor dem dispatch), Treffer zeigen
;; ihre Vorfahren und alle Kinder. Eingabe öffnet den gewählten Knoten, der Pfeil abwärts geht ins Feld, „Leeren“
;; setzt den Filter zurück.
;;
;;   (local search (require :ui_widgets_data_search))
;;   (local such (search.create {:parent root :rect [20 20 340 360] :nodes knoten
;;                               :placeholder "Suchen" :on-open "geoeffnet" :on-filter "gefiltert"}))
;;   (search.set-query such "hof")
;;
;; Rückrufe: (callback such knotenindex knoten) für Öffnen; (callback such anzahl) nach einem Filterwechsel.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local data-tree (require :ui_widgets_data_tree))
(local data-view (require :ui_widgets_data_view))

(local KEY-DOWN 81)
(local KEY-RETURN 40)
(local metrics (require :ui_metrics))

(fn field-height [] (metrics.get :field-height))
(fn foot-bar-height [] (metrics.get :dialog-button-height))

(fn store []
  (when (not engine.state.ui-widgets-data-search)
    (set engine.state.ui-widgets-data-search {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-data-search)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "suchbaum-" state.counter)))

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
      (widgets.ensure-root entry.name top entry.routes {:watches [:basic :form :data :data-search]}))
    entry))

(fn user-call [record name a b]
  (when name
    (if (= (type name) :function)
        (name record a b)
        (let [callback (and record.callbacks (. record.callbacks name))]
          (when callback (callback record a b))))))

(fn clear [record]
  "Leert das Suchfeld und hebt den Filter auf."
  (when record.field
    ;; Über form.set-text, damit der Platzhalter dem Text folgt.
    (form.set-text record.field "" nil)
    (engine.set-text-edit record.field.field 0 0))
  (set record.query "")
  (data-tree.set-filter record.tree "")
  (user-call record record.on-filter 0 nil)
  record)

(fn open-selected [record]
  "Öffnet den gewählten Knoten (Rückruf :on-open)."
  (let [node-index (data-tree.selected record.tree)]
    (when (> node-index 0)
      (user-call record record.on-open node-index (data-tree.node-of record.tree node-index))))
  record)

(fn ensure-bridges [record callbacks]
  "Legt die Rückrufe der Fußknöpfe einmal je Tabelle an (F5); keine Closure je Schritt."
  (when (and callbacks (not= record.callbacks callbacks))
    (set record.callbacks callbacks)
    (tset callbacks record.open-name (fn [_button _action] (open-selected record)))
    (tset callbacks record.clear-name (fn [_button _action] (clear record))))
  record)

(fn field-key [record key callbacks]
  (when (= (engine.focused-element) record.field.field)
    (if (= key KEY-DOWN)
        (engine.focus-element record.tree.view.viewport)
        (= key KEY-RETURN)
        (open-selected record)
        nil)))

(fn step-record [record callbacks step]
  (when (engine.element? record.root)
    (ensure-bridges record callbacks)
    (let [text (or (engine.element-text record.field.field) "")]
      (when (not= text record.query)
        (set record.query text)
        (let [count (data-tree.set-filter record.tree text)]
          (user-call record record.on-filter count nil))))
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related _button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
        (when (and (= kind :key) target (= target record.field.field))
          (field-key record key callbacks))))))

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
                (step-record record callbacks step-number))))))))

(fn create [options]
  "Baut einen Suchbaum. options: :parent :rect :nodes :placeholder :font :size :area
  :on-open :on-filter :on-select :on-expand :on-move :focus (Vorgabe an) :foot (Vorgabe an); wie am Baum :drag
  :on-drag :mark :icon :twisty-symbol.
  Liefert den Eintrag mit :root :field :tree :open-button :clear-button."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 320 360]))
        prefix (next-prefix)
        ids {}
        foot? (not= opts.foot false)
        foot-height (if foot? (foot-bar-height) 0)
        tree-y (+ y (metrics.get :padding) (field-height) (metrics.get :gap))
        tree-h (math.max 40 (- h (* 2 (metrics.get :padding)) (field-height) (metrics.get :gap) foot-height))
        record {:prefix prefix :callbacks nil :query "" :on-open opts.on-open
                :on-filter opts.on-filter :open-name (.. prefix ".oeffnen")
                :clear-name (.. prefix ".leeren")}]
    (ensure-watches opts.parent)
    (set record.root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}]
                                      {:parent opts.parent :ids ids}))
    (set record.field (form.text-field {:keep-focus true :parent record.root :rect [x (+ y (metrics.get :padding)) (- w (* 2 (metrics.get :padding))) (field-height)]
                                        :text (or opts.text "") :placeholder (or opts.placeholder (t :w.common.search))
                                        :font opts.font :size opts.size :area (or opts.area [1280 720])}))
    (let [activate (or opts.on-activate (fn [_view _row _extra] (open-selected record)))]
      (set record.tree (data-tree.create {:parent record.root :rect [x tree-y (- w (* 2 (metrics.get :padding))) tree-h]
                                          :nodes opts.nodes :font opts.font :size opts.size
                                          :on-select opts.on-select :on-activate activate
                                          :on-expand opts.on-expand :on-move opts.on-move
                                          ;; Ziehen, Marken und Symbole wie am Baum.
                                          :drag opts.drag :on-drag opts.on-drag :mark opts.mark :icon opts.icon
                                          :twisty-symbol opts.twisty-symbol
                                          :selection :single})))
    (when foot?
      (let [button-y (- (+ y h) (metrics.get :padding) (foot-bar-height))
            half (math.floor (/ (- w (* 2 (metrics.get :padding)) (metrics.get :gap)) 2))]
        (set record.open-button
             (basic.button {:parent record.root :rect [(+ x (metrics.get :padding)) button-y half (foot-bar-height)]
                            :text (t :w.common.open) :on-click record.open-name}))
        (set record.clear-button
             (basic.button {:parent record.root :rect [(+ x (metrics.get :padding) half (metrics.get :gap)) button-y half (foot-bar-height)]
                            :text (t :w.common.clear) :on-click record.clear-name}))))
    (when (not= opts.focus false)
      (engine.focus-element record.field.field))
    (table.insert (. (store) :records) record)
    record))

(fn set-query [record text]
  "Setzt den Suchtext und den Filter."
  (form.set-text record.field (or text "") nil)
  (set record.query (or text ""))
  (let [count (data-tree.set-filter record.tree (or text ""))]
    (user-call record record.on-filter count nil))
  record)

(fn set-rect [record x y w h]
  "Legt Suchfeld, Baum und Fußknöpfe auf ein neues Rechteck um, ohne neu zu bauen (etwa linker Bereich des
  Editors bei Größenwechsel und Teilerzug); dieselbe Aufteilung wie create."
  (let [pad (metrics.get :padding)
        gap (metrics.get :gap)
        foot-height (if record.open-button (foot-bar-height) 0)
        tree-y (+ y pad (field-height) gap)
        tree-h (math.max 40 (- h (* 2 pad) (field-height) gap foot-height))]
    (engine.set-element-rect record.root x y w h)
    (form.set-rect record.field x (+ y pad) (- w (* 2 pad)) (field-height))
    (data-view.set-rect record.tree.view [x tree-y (- w (* 2 pad)) tree-h])
    (when record.open-button
      (let [button-y (- (+ y h) pad (foot-bar-height))
            half (math.floor (/ (- w (* 2 pad) gap) 2))]
        (basic.set-rect record.open-button (+ x pad) button-y half (foot-bar-height))
        (basic.set-rect record.clear-button (+ x pad half gap) button-y half (foot-bar-height)))))
  record)

(fn set-nodes [record nodes]
  (data-tree.set-nodes record.tree nodes)
  (if (= record.query "") nil (data-tree.set-filter record.tree record.query))
  record)

(fn remove [record]
  (data-tree.remove record.tree)
  (when (and record.field record.field.root (engine.element? record.field.root))
    (form.remove record.field))
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

(widgets.set-watch :data-search step)

{:create create :set-query set-query :set-nodes set-nodes :set-rect set-rect :remove remove :clear clear
 :open-selected open-selected :store store}
