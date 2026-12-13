;; Bildlaufbereich mit Leiste. Der native Rollbereich (`:layout :scroll`) trägt den Inhalt, die Leiste steht
;; rechts daneben; das Rad übernimmt dieses Modul selbst (`:pointer {:wheel true}`), damit der Griff und der
;; gespeicherte Versatz zusammenpassen. Die Leiste verschwindet, sobald der Inhalt hineinpasst. Der Griff lässt sich
;; ziehen; der Inhalt wird frei unter :content platziert (etwa als Spalte mit fester Zeilenhöhe).
;;
;;   (local scroll (require :ui_widgets_window_scroll))
;;   (local view (scroll.create {:parent root :rect [560 540 320 130] :bar-width 10}))
;;   (ui.build-under [:column {:id "liste.spalte" :gap 2}
;;                     [:text {:id "liste.zeile1" :text "Zeile 1" :size 16}] …]
;;                    {:parent view.content})
;;   (scroll.set-offset view 40)   ; je Schritt führt der Wächter Versatz und Griff nach
;;
;; Der gespeicherte Versatz ist die einzige Quelle; die Leiste folgt ihm, das Rad und der Griff schreiben ihn.
(local engine (require :engine))
(local ui (require :ui))
(local window (require :ui_widgets_window))

(local metrics (require :ui_metrics))

(fn store []
  (when (not engine.state.ui-widgets-window-scroll)
    (set engine.state.ui-widgets-window-scroll {:scrolls [] :step -1 :counter 0}))
  engine.state.ui-widgets-window-scroll)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "bildlauf-" state.counter)))

(fn rect-of [id] (engine.element-rect id))

(fn set-place [id x y w h] (engine.set-element-rect id x y w h))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn call [name callbacks entry result]
  (when name
    (let [callback (and callbacks (. callbacks name))]
      (when callback (callback entry result)))))

(fn maximum [entry]
  (let [(_ _ _ view-height) (rect-of entry.viewport)
        (_ content-height) (engine.element-content entry.viewport)]
    (math.max 0 (- (or content-height 0) view-height))))

(fn thumb-height [entry]
  (let [(_ _ _ view-height) (rect-of entry.viewport)
        (_ content-height) (engine.element-content entry.viewport)
        track (math.max 1 view-height)]
    (if (<= (or content-height 0) view-height)
        track
        (math.max (metrics.get :scroll-thumb-min) (* track (/ view-height (or content-height 1)))))))

(fn update-thumb [entry]
  "Führt Versatz und Griff nach; ohne Überlauf verschwindet die Leiste."
  (let [(x y width view-height) (rect-of entry.viewport)
        bar entry.bar-width
        max-offset (maximum entry)
        thumb (thumb-height entry)
        free (math.max 0 (- view-height thumb))
        offset (math.min entry.offset max-offset)
        where (if (> max-offset 0) (* free (/ offset max-offset)) 0)
        show (and (> bar 0) (> max-offset 0))]
    (set entry.offset offset)
    (set entry.visible show)
    (engine.set-element-hidden entry.track (not show))
    (engine.set-element-hidden entry.thumb (not show))
    (engine.set-element-scroll entry.viewport 0 offset)
    (set-place entry.track (+ x width) y bar view-height)
    (set-place entry.thumb (+ x width) (+ y (math.floor (+ 0.5 where))) bar thumb))
  entry)

(fn place [entry]
  "Legt Rollbereich, Leiste und Griff aus dem Rechteck der Wurzel; der Versatz bleibt."
  (let [(x y w h) (rect-of entry.root)
        bar entry.bar-width
        show (and (> bar 0) (> (maximum entry) 0))
        view-width (math.max 1 (- w (if show bar 0)))]
    (set-place entry.viewport x y view-width h)
    (set-place entry.track (+ x view-width) y bar h)
    (update-thumb entry))
  entry)

(fn set-offset [entry offset callbacks]
  "Setzt den Bildlauf (geklemmt auf den Inhalt) und zieht den Griff nach."
  (let [max-offset (maximum entry)
        wanted (math.min (math.max 0 (or offset 0)) max-offset)]
    (when (not= wanted entry.offset)
      (set entry.offset wanted)
      (update-thumb entry)
      (call entry.on-scroll callbacks entry wanted)))
  entry)

(fn create [options]
  "Bildlaufbereich mit Leiste. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht),
  :bar-width (Vorgabe 10; 0 blendet die Leiste ganz aus), :step (Einheiten je Radschritt, Vorgabe 40),
  :on-scroll (Rückrufname). Liefert :root, :viewport (der Rollbereich), :content (dasselbe Element zum Einhängen),
  :track und :thumb."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 300 120]))
        bar (or opts.bar-width (metrics.get :scrollbar-width))
        prefix (next-prefix)
        ids {}
        tree [:free {:id (.. prefix ".root") :rect [x y w h]}
              [:box {:id (.. prefix ".viewport") :layout :scroll :style :panel
                     :pointer {:hit true :wheel true}}]
              [:box {:id (.. prefix ".track") :style :scrollbar-track :pointer {:hit true}}]
              [:box {:id (.. prefix ".thumb") :style :scrollbar-thumb
                     :pointer {:hit true :drag true :cursor :default}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids})
        entry {:root root :viewport (. ids (.. prefix ".viewport"))
               :content (. ids (.. prefix ".viewport")) :track (. ids (.. prefix ".track"))
               :thumb (. ids (.. prefix ".thumb")) :bar-width bar :always-bar (> bar 0)
               :step (or opts.step 40) :offset 0 :on-scroll opts.on-scroll
               :dragging false :press-y 0 :start-offset 0}]
    (table.insert (. (store) :scrolls) entry)
    (place entry)
    entry))

(fn remove [entry]
  "Nimmt einen Bildlauf aus dem Bestand (nach dem Entfernen seiner Elemente); der Wächter lässt ihn dann aus."
  (when entry
    (let [records (. (store) :scrolls)]
      (for [index (length records) 1 -1]
        (when (= (. records index) entry) (table.remove records index)))))
  entry)

(fn scroll-handler [entry callbacks]
  (let [(_ y _ view-height) (rect-of entry.viewport)]
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button _x _y _dx dy _wx wy _key) (engine.ui-event index)]
        (when (and target (window.inside? target entry.root))
          (if (= kind :wheel)
              (when (and wy (not= wy 0))
                (set-offset entry (+ entry.offset (- (* wy entry.step))) callbacks))
              (= kind :press)
              (when (= button 1)
                (if (= target entry.thumb)
                    (set entry.dragging true)
                    ;; Klick in die Bahn springt eine Seite, über dem Griff nach oben, darunter nach unten.
                    (when (= target entry.track)
                      (let [(_ thumb-y _ _) (rect-of entry.thumb)]
                        (set-offset entry (+ entry.offset (if (< _y thumb-y) (- view-height) view-height))
                                    callbacks)))))
              (= kind :drag-move)
              (when entry.dragging
                (let [thumb (thumb-height entry)
                      free (math.max 0 (- view-height thumb))
                      max-offset (maximum entry)
                      ratio (if (> free 0) (/ max-offset free) 0)
                      travel (/ dy (unit-scale))]
                  (set-offset entry (+ entry.offset (* travel ratio)) callbacks)))
              (= kind :release)
              (when (= button 1) (set entry.dragging false))
              (= kind :drag-end)
              (when entry.dragging (set entry.dragging false))
              nil)))))
  entry)

(fn scrolls-handler [_entry callbacks]
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (let [scrolls state.scrolls]
        (for [i 1 (length scrolls)]
          (let [entry (. scrolls i)]
            (when (engine.element? entry.root)
              (engine.ui-layout)
              (place entry)
              (scroll-handler entry callbacks)))))))
  nil)

(window.add-handler scrolls-handler)

{:create create :place place :remove remove :set-offset set-offset :maximum maximum
 :thumb-height thumb-height :update-thumb update-thumb}
