;; Baum-Popup — Popup am Anker mit Suchfeld, Baum und Fußknöpfen. Das Popup-Gerüst liefert eigene Wurzel,
;; Hintergrund (Klick daneben schließt), Klemmen an die Fläche, Escape und Fokus zurück; der Inhalt ist der Suchbaum
;; (ui_widgets_data_search). Ein Knoten lässt sich in ein Ziel außerhalb ziehen (:on-drag) oder mit OK/Doppelklick
;; annehmen (:on-accept).
;;
;;   (local pop (require :ui_widgets_data_tree_popup))
;;   (local p (pop.open {:anchor ids.knopf :area [1280 720] :size [320 360] :nodes knoten
;;                       :on-accept "angenommen" :on-drag "gezogen"}))
;;   (pop.close p callbacks)
;;
;; Rückrufe: (callback popup knotenindex knoten) für Annehmen und Ziehen. Das Popup liegt in engine.state und
;; übersteht F5; Schließen räumt Wurzel und Inhalt.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local popups (require :ui_widgets_popups))
(local data-tree (require :ui_widgets_data_tree))
(local search (require :ui_widgets_data_search))

(local metrics (require :ui_metrics))

(fn foot-height [] (metrics.get :dialog-button-height))

(fn store []
  (when (not engine.state.ui-widgets-data-tree-popup)
    (set engine.state.ui-widgets-data-tree-popup {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-data-tree-popup)

(fn next-name []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "baum-popup-" state.counter)))

(fn user-call [record name node-index node]
  (when name
    (if (= (type name) :function)
        (name record node-index node)
        (let [callback (and record.callbacks (. record.callbacks name))]
          (when callback (callback record node-index node))))))

(fn close [record callbacks]
  (when (and record (not record.closed))
    (set record.closed true)
    (when callbacks (set record.callbacks callbacks))
    (popups.close record.entry record.callbacks)
    (popups.remove record.entry))
  record)

(fn selected-node [record]
  (let [index (data-tree.selected record.search.tree)]
    (values index (and (> index 0) (data-tree.node-of record.search.tree index)))))

(fn accept [record]
  (let [(node-index node) (selected-node record)]
    (when (> node-index 0)
      (user-call record record.on-accept node-index node)
      (close record record.callbacks)))
  record)

(fn cancel [record]
  (user-call record record.on-cancel 0 nil)
  (close record record.callbacks)
  record)

(fn drag-node [record _view node-index node]
  (user-call record record.on-drag node-index node))

(fn ensure-bridges [record callbacks]
  (when (and callbacks (not= record.callbacks callbacks))
    (set record.callbacks callbacks)
    (tset callbacks record.ok-name (fn [_button _action] (accept record)))
    (tset callbacks record.cancel-name (fn [_button _action] (cancel record)))))

(fn step-record [record callbacks]
  (set record.callbacks callbacks)
  (when (not (engine.element? record.entry.root))
    (set record.dead true))
  (when (and (not record.dead) (not record.entry.open))
    (set record.dead true))
  (when (not record.dead)
    (ensure-bridges record callbacks)))

(fn step [root-entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (step-record record callbacks)
            (when record.dead
              (table.remove records index))))))))

(fn open [options]
  "Öffnet ein Baum-Popup. options: :anchor oder :rect, :area, :size [Breite Höhe], :nodes, :title,
  :on-accept, :on-cancel, :on-drag, :on-select, :on-filter, :font, :text-size. Liefert den Eintrag."
  (let [opts (or options {})
        name (next-name)
        area (or opts.area [1280 720])
        size (or opts.size [320 360])
        entry (popups.open {:anchor opts.anchor :rect opts.rect :area area :size size
                            :content [] :name name :panel-layout :free :panel-style :popup
                            :watches [:basic :form :data :data-search :data-tree-popup]})
        (px py pw ph) (engine.element-rect entry.panel)
        record {:entry entry :search nil :ok nil :cancel nil :callbacks nil :dead false
                :on-accept opts.on-accept :on-cancel opts.on-cancel :on-drag opts.on-drag
                :ok-name (.. name ".ok") :cancel-name (.. name ".abbrechen")}
        footer-y (- (+ py ph) (metrics.get :padding) (foot-height))
        inner-w (math.max 80 (- pw (* 2 (metrics.get :padding))))
        half (math.max 60 (math.floor (/ (- inner-w (metrics.get :gap)) 2)))]
    (set record.search
         (search.create {:parent entry.panel
                         :rect [(+ px (metrics.get :padding)) (+ py (metrics.get :padding)) inner-w
                                (math.max 60 (- ph (* 2 (metrics.get :padding)) (foot-height) (metrics.get :gap)))]
                         :nodes opts.nodes
                         :font opts.font :size opts.text-size :foot false :focus true
                         :placeholder (or opts.placeholder (t :w.common.search))
                         :on-open (fn [_record node-index node]
                                    (user-call record opts.on-accept node-index node)
                                    (close record record.callbacks))
                         :on-select opts.on-select :on-filter opts.on-filter
                         :on-activate (fn [_view node-index node]
                                        (user-call record opts.on-accept node-index node)
                                        (close record record.callbacks))}))
    (set record.ok (basic.button {:parent entry.panel
                                  :rect [(+ px (metrics.get :padding)) footer-y half (foot-height)]
                                  :text (t :w.common.ok) :on-click record.ok-name}))
    (set record.cancel (basic.button {:parent entry.panel
                                      :rect [(+ px (metrics.get :padding) half (metrics.get :gap)) footer-y (- inner-w half (metrics.get :gap)) (foot-height)]
                                      :text (t :w.common.cancel) :on-click record.cancel-name}))
    ;; Der Baum meldet einen Zug nach außen; das Popup bleibt stehen, der Aufrufer setzt das Ziel.
    (let [view (. record.search.tree :view)]
      (when view
        (let [previous view.on-drag-end]
          (set view.on-drag-end (fn [v row extra]
                                  (drag-node record v (or (. record.search.tree :present row) 0)
                                             (. record.search.tree :nodes
                                                (or (. record.search.tree :present row) 0)))
                                  (when previous (previous v row extra)))))))
    (table.insert (. (store) :records) record)
    record))

(fn remove [record]
  (close record record.callbacks)
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

(widgets.set-watch :data-tree-popup step)

{:open open :close close :remove remove :accept accept :cancel cancel :store store}
