;; Farbrampe. Eine Leiste mit 2 bis 8 Haltepunkten für die Rezepte der prozeduralen Texturen: Ziehen versetzt
;; einen Punkt, Doppelklick legt einen an, Rechtsklick oder Entf nimmt ihn weg, die Farbeingabe darunter (mit Wähler)
;; ändert den gewählten Punkt. Die Rampe ändert ihre Daten nie selbst dauerhaft: :on-change bekommt die neue Liste
;; [[Wert R G B] …] als einen Schritt, :on-drag während eines Zugs für die Vorschau. Der Aufrufer schreibt seinen Text und
;; reicht den Stand mit set-stops zurück. Rechnung: ui_widgets_ramp_model.fnl.
;;
;;   (local ramp (require :ui_widgets_ramp))
;;   (local r (ramp.create {:parent root :rect [20 20 240 48] :stops [[0 0.2 0.1 0.05] [1 0.8 0.6 0.4]]
;;                          :on-change "rampe" :on-drag "rampe-vorschau"}))
(local engine (require :engine))
(local ui (require :ui))
(local form (require :ui_widgets_form))
(local value-widgets (require :ui_widgets_form_value))
(local metrics (require :ui_metrics))
(local ramp-model (require :ui_widgets_ramp_model))
(local widgets-theme (require :ui_widgets_theme))

(local BAR-HEIGHT 16)
(local HANDLE-HEIGHT 8)
(local HANDLE-HALF 5)
(local SLICES 64)
(local KEY-DELETE 76)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)

(fn call [record name data callbacks]
  (let [callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn bar-rect [record]
  "Leiste in Einheiten der Oberfläche; die Griffe stehen darunter."
  (let [(x y w _) (engine.element-rect record.root)]
    (if record.compact
        (values x y w record.at-h)
        (values (+ x HANDLE-HALF) y (- w (* 2 HANDLE-HALF)) BAR-HEIGHT))))

(fn draw [record]
  (let [d (engine.element-visual record.drawing)
        (x y w h) (bar-rect record)
        stops (or record.preview record.stops)
        graph (let [themed (widgets-theme.graph-colors)]
                (when themed (set record.seen-colors themed))
                (or record.seen-colors {:border [0.3 0.3 0.3 1] :accent [0.21 0.52 0.89 1] :text [1 1 1 1]}))
        slice (/ w SLICES)]
    (set record.draws (+ record.draws 1))
    (engine.begin-drawing d)
    (engine.set-drawing-snap d false)
    (for [i 0 (- SLICES 1)]
      (let [(r g b) (ramp-model.sample stops (/ (+ i 0.5) SLICES) record.style)]
        (engine.set-drawing-color d r g b 1)
        (engine.drawing-rect d (+ x (* i slice)) y (+ slice 0.5) h)))
    (engine.set-drawing-snap d true)
    (engine.set-drawing-color d 0 0 0 0)
    (engine.set-drawing-border d 1 (. graph.border 1) (. graph.border 2) (. graph.border 3) 1)
    (engine.drawing-rect d x y w h)
    (engine.set-drawing-border d 0)
    (for [index 1 (if record.compact 0 (length stops))]
      (let [stop (. stops index)
            at (+ x (* (. stop 1) w))
            top (+ y h 1)
            tone (if (= index record.chosen) graph.accent graph.text)]
        ;; Griff: ein Dreieck unter der Leiste, Spitze zur Stelle, darin die Farbe des Punkts
        (engine.set-drawing-color d (. tone 1) (. tone 2) (. tone 3) 1)
        (engine.drawing-triangle d at (- top 1) (- at HANDLE-HALF) (+ top HANDLE-HEIGHT) (+ at HANDLE-HALF)
                                 (+ top HANDLE-HEIGHT))
        (engine.set-drawing-color d (. stop 2) (. stop 3) (. stop 4) 1)
        (engine.drawing-triangle d at (+ top 2) (- at 3) (+ top HANDLE-HEIGHT -1) (+ at 3) (+ top HANDLE-HEIGHT -1))))
    (engine.end-drawing d)))

(fn sync-color [record]
  "Die Farbeingabe zeigt den gewählten Punkt, ohne etwas zu melden."
  (let [stop (. record.stops record.chosen)]
    (when (and stop record.color-field)
      (value-widgets.set-color record.color-field [(. stop 2) (. stop 3) (. stop 4) 1] nil false))))

(fn set-style [record style]
  "Übergang und Farbraum der Leiste ({:interpolation :space}); nur ein neuer Stil zeichnet neu."
  (when (not= (and style (.. (tostring style.interpolation) (tostring style.space)))
              (and record.style (.. (tostring record.style.interpolation) (tostring record.style.space))))
    (set record.style style)
    (draw record)))

(fn set-stops [record stops]
  "Neuer Stand von außen. Ein laufender Zug endet hier, wie beim Graphen: Sonst zeigte sein Punkt nach dem Kürzen der
  Liste ins Leere."
  (assert (ramp-model.valid? stops) "ui_widgets_ramp: keine gültige Rampe")
  (set record.dragging nil)
  (set record.stops (ramp-model.copy stops))
  (set record.preview nil)
  (set record.chosen (math.min record.chosen (length stops)))
  (sync-color record)
  (draw record)
  record)

(fn value-at [record x]
  (let [(bx _ w _) (bar-rect record)]
    (/ (- x bx) w)))

(fn choose [record index]
  (when (not= index record.chosen)
    (set record.chosen index)
    (sync-color record)
    (draw record)))

(fn remove-stop [record index callbacks]
  (let [result (ramp-model.remove record.stops index)]
    (when result
      (set record.stops result)
      (set record.chosen (math.min record.chosen (length result)))
      (sync-color record)
      (draw record)
      (call record :on-change (ramp-model.copy result) callbacks))))

(fn handle [record kind target button key _dx _dy callbacks _step x _y]
  (when (= target record.bar)
    (case kind
      :press (when (= button 1)
               (let [(bx _ w _) (bar-rect record)
                     index (ramp-model.hit record.stops w (- x bx) (+ HANDLE-HALF 1))]
                 (when index (choose record index))
                 (set record.dragging index)))
      :drag-move (when (and (= button 1) record.dragging)
                   (let [moved (ramp-model.move (or record.preview record.stops) record.dragging (value-at record x))]
                     (set record.preview moved)
                     (draw record)
                     (call record :on-drag (ramp-model.copy moved) callbacks)))
      :drag-end (when record.dragging
                  (set record.dragging nil)
                  (when record.preview
                    (set record.stops record.preview)
                    (set record.preview nil)
                    (draw record)
                    (call record :on-change (ramp-model.copy record.stops) callbacks)))
      :cancel (do
                (set record.dragging nil)
                (when record.preview
                  (set record.preview nil)
                  (draw record)))
      :double-click (when (= button 1)
                      (let [(result index) (ramp-model.insert record.stops (value-at record x))]
                        (when result
                          (set record.stops result)
                          (set record.chosen index)
                          (sync-color record)
                          (draw record)
                          (call record :on-change (ramp-model.copy result) callbacks))))
      :click (when (= button 3)
               (let [(bx _ w _) (bar-rect record)
                     index (ramp-model.hit record.stops w (- x bx) (+ HANDLE-HALF 1))]
                 (when index (remove-stop record index callbacks))))
      :key (when (and (not record.compact) (= (engine.focused-element) record.bar))
             (if (= key KEY-DELETE) (remove-stop record record.chosen callbacks)
                 (= key KEY-LEFT) (choose record (math.max 1 (- record.chosen 1)))
                 (= key KEY-RIGHT) (choose record (math.min (length record.stops) (+ record.chosen 1)))))
      _ nil)))

(fn ensure-bridge [record callbacks]
  "Die Farbeingabe ruft über einen Namen; die Brücke entsteht einmal je Tabelle des Schritts (F5). Die Tabelle wird am
  Eintrag gemerkt, damit sweep sie beim Entfernen wieder abmelden kann."
  (when callbacks (set record.callbacks callbacks))
  (when (and callbacks (not (. callbacks record.bridge)))
    (tset callbacks record.bridge
          (fn [_ color]
            (let [result (ramp-model.recolor record.stops record.chosen (. color 1) (. color 2) (. color 3))]
              (set record.stops result)
              (draw record)
              (call record :on-change (ramp-model.copy result) callbacks))))))

(fn create [options]
  "Farbrampe. options: :parent :rect (Höhe mindestens Leiste, Griffe und Feld) :stops [[Wert R G B] …] :on-change :on-drag
  :area (Fläche für den Wähler, Vorgabe [1280 720]) :style ({:interpolation :space}, Vorgabe linear in RGB)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 240 52]))
        prefix (form.next-prefix :rampe)
        ids {}
        root-id (.. prefix ".root")
        bar-id (.. prefix ".leiste")
        drawing-id (.. prefix ".striche")
        strip (+ BAR-HEIGHT HANDLE-HEIGHT 2)
        ;; Die Farbeingabe hängt als Kind unter der Wurzel: Wer die Rampe entfernt oder ausblendet, räumt sie mit ab.
        ;; Als Geschwister der Wurzel bliebe sie stehen.
        tree [:free {:id root-id :rect [x y w (+ strip 2 (metrics.get :field-height))]}
              [:box {:id bar-id :rect [x y w strip] :color [0 0 0 0]
                     :pointer {:hit true :drag true :capture true}
                     :focusable true :takes-arrows true}
               [:drawing {:id drawing-id :rect [x y w strip] :pointer {:ignore true}}]]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        bar (. ids bar-id)
        stops (or opts.stops [[0 0 0 0] [1 1 1 1]])
        record (form.store-record :ramp prefix
                                  {:root root :bar bar :focus bar :drawing (. ids drawing-id)
                                   :elements {root true bar true} :pointers {bar true}
                                   :pointer-base {bar {:hit true :drag true :capture true}}
                                   :on-change opts.on-change :on-drag opts.on-drag
                                   :bridge (.. prefix ".farbe") :bridges [(.. prefix ".farbe")]
                                   :chosen 1 :draws 0 :style opts.style})]
    (assert (ramp-model.valid? stops) "ui_widgets_ramp: keine gültige Rampe")
    (set record.stops (ramp-model.copy stops))
    (set record.color-field
         (value-widgets.color {:parent root
                               :rect [x (+ y strip 2) (math.min w 132) (metrics.get :field-height)]
                               :value [(. stops 1 2) (. stops 1 3) (. stops 1 4) 1]
                               :on-change record.bridge :area opts.area}))
    (draw record)
    record))

(fn place-rect [record x y w h]
  (let [strip (if record.compact h (+ BAR-HEIGHT HANDLE-HEIGHT 2))]
    (engine.set-element-rect record.root x y w (if record.compact h (+ strip 2 (metrics.get :field-height))))
    (engine.set-element-hidden record.color-field.root record.compact)
    (engine.set-element-pointer record.bar (if record.compact {:ignore true} (. record.pointer-base record.bar)))
    (engine.set-element-rect record.bar x y w strip)
    (engine.set-element-rect record.drawing x y w strip)
    (form.set-rect record.color-field x (+ y strip 2) (math.min w 132) (metrics.get :field-height))
    (engine.ui-layout)
    (draw record))
  record)

(fn set-rect [record x y w h compact]
  "Legt die Rampe auf ein Rechteck. Dasselbe Rechteck wie zuletzt tut nichts; der Materialreiter ruft das je Schritt,
  und sonst kostete jede sichtbare Rampe je Schritt ein Layout und 64 neu aufgenommene Streifen. Ein neues Thema
  (neue Farbtabelle) zeichnet neu."
  (let [themed (widgets-theme.graph-colors)]
    (if (not (and (= x record.at-x) (= y record.at-y) (= w record.at-w) (= h record.at-h) (= compact record.compact)))
        (do (set record.compact compact)
            (set record.at-x x)
            (set record.at-y y)
            (set record.at-w w)
            (set record.at-h h)
            (place-rect record x y w h))
        (and themed (not= themed record.seen-colors))
        (draw record)))
  record)

(form.add-handler :ramp handle)
(form.add-advance
 (fn [records callbacks _step]
   (for [index 1 (length records)]
     (let [record (. records index)]
       (when (and (= record.kind :ramp) (engine.element? record.root))
         (ensure-bridge record callbacks))))))

{: create : set-stops : set-rect : set-style}
