;; Schmale Bildlaufleiste als eigene Schicht. Sie gehört zu einem Rollbereich (nativer Bildlauf oder
;; Zellraster) und zeigt nur, wenn der Inhalt höher ist als die Fläche: Spur rechts neben dem Ziel, Griff proportional
;; zur Fläche. Ziehen am Griff und Klick in die Bahn (eine Seite) verschieben den Inhalt; das Rad liest dieses Modul,
;; wenn das Ziel es nicht selbst nimmt (Zellraster und Rollbereich tun das).
;;   (local scrollbar (require :ui_widgets_scrollbar))
;;   (local bar (scrollbar.attach {:target viewport :parent root}))
;;   (scrollbar.set-offset bar 40)        ; je Schritt führt der Wächter Versatz und Griff nach
;;
;; Anschluss (adapter) für fremde Rollbereiche:
;;   :maximum    (fn [ziel] größter Versatz)      Vorgabe: Inhalt minus Fläche (engine.element-content)
;;   :offset     (fn [ziel] jetziger Versatz)     Vorgabe: engine.element-scroll-y
;;   :set-offset (fn [ziel versatz])              Vorgabe: engine.set-element-scroll ziel 0 versatz
;;   :wheel      false, wenn das Ziel das Rad selbst nimmt (Vorgabe an). Auch :wheel? false gilt; sonst rollten
;;               Konsole und Zellraster je Raste doppelt.
;; :axis :x macht eine waagrechte Leiste unter dem Ziel (Spur so breit wie das Ziel, Griff
;; proportional zur Breite; Ziehen und Klick in die Bahn wie senkrecht). Vorgaben des Anschlusses dann
;; engine.element-content (Breite), engine.element-scroll-x und engine.set-element-scroll ziel versatz y.
;; :jump true setzt den Griff bei einem Druck in die Bahn mit der Mitte unter den Zeiger (statt
;; seitenweise) und zieht dann absolut weiter (der Griff folgt dem Zeiger, ein Druck auf den Griff behält den Griff-
;; punkt); :step ist der Radschritt in Einheiten des Inhalts (Vorgabe 40).
;; Die Leiste entsteht nur, wenn jemand sie anfordert.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local metrics (require :ui_metrics))
(local rect-source (require :ui_widgets_rect))

;; Die Leiste zeigt einen schmalen, halbtransparenten Griff ohne Bahn (GNOME-Überlagerungsleiste). Beim
;; Überfahren, Rollen, Klicken oder Ziehen wird er breiter und deutlicher; nach dieser Zahl Schritten fällt er zurück.
(local ACTIVE-STEPS 45)

(fn store []
  (when (not engine.state.ui-widgets-scrollbar)
    (set engine.state.ui-widgets-scrollbar {:bars [] :step -1 :counter 0}))
  engine.state.ui-widgets-scrollbar)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "leiste-" state.counter)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rounded [value] (math.floor (+ 0.5 value)))

(fn clamp [value low high]
  (math.max low (math.min value (math.max low high))))

(fn inside? [element root]
  "Ob element in der Kette unter root liegt."
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn top-root [element]
  (var current element)
  (var top element)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  top)

(fn ensure-watch [target]
  "Meldet den Wächter an der Wurzel des Ziels an (F5 lädt ihn beim Laden neu)."
  (let [top (top-root target)
        entry (and top (widgets.entry-of-root top))]
    (when entry
      (widgets.ensure-root entry.name top entry.routes {:watches [:scrollbar]}))
    entry))

(fn horizontal? [bar] (= bar.axis :x))

(fn maximum-of [bar height]
  "Größter Versatz. height (bei :axis :x die Breite) vermeidet eine zweite Rechteckabfrage, wenn der Aufrufer sie
  schon hat."
  (if bar.maximum-fn
      (bar.maximum-fn bar.target)
      (horizontal? bar)
      (let [width (or height (let [(_ _ w _) (rect-source.rect bar.target)] w))
            (content-width _) (engine.element-content bar.target)]
        (math.max 0 (- (or content-width 0) width)))
      (let [height (or height (let [(_ _ _ h) (rect-source.rect bar.target)] h))
            (_ content-height) (engine.element-content bar.target)]
        (math.max 0 (- (or content-height 0) height)))))

(fn offset-of [bar]
  (if bar.offset-fn
      (bar.offset-fn bar.target)
      (horizontal? bar)
      (engine.element-scroll-x bar.target)
      (engine.element-scroll-y bar.target)))

(fn thumb-height [bar height maximum]
  (if (<= maximum 0)
      height
      (let [content (+ height maximum)]
        (math.max (metrics.get :scroll-thumb-min) (* height (/ height (math.max 1 content)))))))

(fn state-of [element]
  "Zeigerzustand eines Elements (0, wenn es ihn nicht mehr gibt)."
  (if (and element (engine.element? element)) (or (engine.element-state element) 0) 0))

(fn active? [bar now]
  "Ob der Griff gerade deutlich gezeigt wird: unter dem Zeiger, gedrückt, gezogen oder kurz nach einem Rollen; mit
  :always stets (in Ruhe ist der Griff im hellen Thema sonst kaum zu sehen)."
  (or bar.always bar.dragging
      (> (bit.band (state-of bar.thumb) 3) 0)
      (> (bit.band (state-of bar.track) 1) 0)
      (and bar.activity (> bar.activity 0) (<= (- now bar.activity) ACTIVE-STEPS))))

(fn touch [bar]
  "Merkt die Tätigkeit für die kurze deutliche Anzeige; jetzt ist die Step-Nummer."
  (set bar.activity (engine.raw.engine_step_number))
  bar)

(fn update [bar rect]
  "Führt Sichtbarkeit, Spur und Griff aus Rechteck, Inhalt und Versatz nach. Der Griff ist in Ruhe schmal und
  halbtransparent, bei Tätigkeit breiter und in der aktiven Rolle; die Spur bleibt die Trefferbreite. rect (x y w h)
  kommt vom Schritt, damit das Ziel je Schritt einmal gelesen wird."
  (when (and bar.track (engine.element? bar.track))
    (let [rect (or rect (let [(a b c d) (rect-source.rect bar.target)] [a b c d]))
          x (. rect 1) y (. rect 2) width (. rect 3) height (. rect 4)
          horizontal (horizontal? bar)
          span (if horizontal width height)
          maximum (maximum-of bar span)
          offset (clamp (offset-of bar) 0 maximum)
          visible (and (> bar.bar-width 0) (> maximum 0))
          thumb (thumb-height bar span maximum)
          free (math.max 0 (- span thumb))
          where (if (> maximum 0) (* free (/ offset maximum)) 0)
          now (engine.raw.engine_step_number)
          active (active? bar now)
          thumb-width (math.min bar.bar-width
                                (if active (metrics.get :scroll-thumb-active-width)
                                    (metrics.get :scroll-thumb-width)))
          inset (math.floor (/ (- bar.bar-width thumb-width) 2))
          role (if active bar.active-role bar.normal-role)]
      (set bar.maximum maximum)
      (set bar.offset offset)
      ;; Kommt, geht oder wandert eine sichtbare Leiste, legen die Teiler ihre Trefferzonen neu
      ;; (`ui_widgets_window_layout`): Eine Bahn an ihrer Kante bleibt bedienbar, auch wenn sie erst nach dem Layout des
      ;; Rahmens erscheint oder ihr Ziel danach umgelegt wird.
      (let [old bar.track-rect
            tx (if horizontal x (+ x width))
            ty (if horizontal (+ y height) y)]
        (when (or (not= (= bar.visible true) visible)
                  (and visible (or (not old) (not= (. old 1) tx) (not= (. old 2) ty)
                                   (not= (. old 3) (if horizontal width bar.bar-width))
                                   (not= (. old 4) (if horizontal bar.bar-width height)))))
          (tset (store) :changed true)))
      (set bar.visible visible)
      (set bar.active active)
      (when (not= bar.role role)
        (set bar.role role)
        (engine.set-element-style bar.thumb role))
      (engine.set-element-hidden bar.track (not visible))
      (engine.set-element-hidden bar.thumb (not visible))
      ;; Das Rechteck der Spur gemerkt: Der Teiler prüft je Zugschritt, ob sie an seiner Kante liegt, und soll dafür
      ;; nicht den Elementspeicher lesen.
      (if horizontal
          ;; Waagrecht (:axis :x): Spur unter dem Ziel, so breit wie das Ziel; der Griff wandert nach rechts.
          (do
            (set bar.track-rect [x (+ y height) width bar.bar-width])
            (engine.set-element-rect bar.track x (+ y height) width bar.bar-width)
            (engine.set-element-rect bar.thumb (+ x (rounded where)) (+ y height inset)
                                     thumb thumb-width))
          (do
            (set bar.track-rect [(+ x width) y bar.bar-width height])
            (engine.set-element-rect bar.track (+ x width) y bar.bar-width height)
            (engine.set-element-rect bar.thumb (+ x width inset) (+ y (rounded where))
                                     thumb-width thumb)))))
  bar)

(fn call [name callbacks bar offset]
  (when name
    (let [callback (and callbacks (. callbacks name))]
      (when callback (callback bar offset)))))

(fn set-offset [bar value callbacks]
  "Setzt den Versatz (geklemmt), zieht den Griff nach und meldet die Änderung."
  (let [maximum (maximum-of bar)
        wanted (clamp (or value 0) 0 maximum)]
    (when (not= wanted (offset-of bar))
      (if bar.set-offset-fn
          (bar.set-offset-fn bar.target wanted)
          (horizontal? bar)
          (engine.set-element-scroll bar.target wanted (engine.element-scroll-y bar.target))
          (engine.set-element-scroll bar.target 0 wanted))
      (set bar.offset wanted)
      (update bar)
      (call bar.on-scroll callbacks bar wanted)))
  bar)

(fn attach [options]
  "Hängt eine Leiste an ein Rollziel. options: :target (Pflicht) :parent (Vorgabe: Eltern des Ziels)
  :bar-width (Vorgabe :scrollbar-width; 0 blendet sie aus) :step (Einheiten je Radschritt, Vorgabe 40)
  :wheel (Vorgabe an; false, wenn das Ziel das Rad selbst nimmt) :maximum :offset :set-offset (Anschluss, siehe
  Kopf) :on-scroll (Rückrufname) :axis (:y Vorgabe, :x waagrecht unter dem Ziel) :always (Griff stets deutlich,
  wie unter dem Zeiger), :jump true.
  Liefert den Eintrag mit :track :thumb :visible :offset."
  (let [opts (or options {})
        target opts.target
        parent (or opts.parent (engine.element-parent target))
        prefix (next-prefix)
        ids {}
        track-id (.. prefix ".spur")
        thumb-id (.. prefix ".griff")
        bar-width (if (= opts.bar-width nil) (metrics.get :scrollbar-width) opts.bar-width)]
    ;; Die Bahn nimmt auch das Rad: Über ihr rollt das Ziel wie über dem Inhalt.
    (ui.build-under [:box {:id track-id :style :scrollbar-track
                            :pointer (if (= opts.jump true) {:hit true :drag true :capture true :wheel true}
                                         {:hit true :wheel true})}]
                     {:parent parent :ids ids})
    (ui.build-under [:box {:id thumb-id :style :scrollbar-thumb
                            :pointer {:hit true :drag true :cursor :default}}]
                     {:parent parent :ids ids})
    (let [bar {:target target :track (. ids track-id) :thumb (. ids thumb-id)
               :bar-width bar-width :step (or opts.step 40)
               :wheel (and (not= opts.wheel false) (not= (. opts :wheel?) false)) :jump (= opts.jump true)
               :maximum-fn opts.maximum :offset-fn opts.offset :set-offset-fn opts.set-offset
               :on-scroll opts.on-scroll :axis (if (= opts.axis :x) :x :y) :always (= opts.always true)
               :normal-role (engine.style-role "scrollbar-thumb")
               :active-role (engine.style-role "scrollbar-thumb-active")
               :role nil :active false :activity 0
               :visible false :dragging false}]
      (ensure-watch target)
      (table.insert (. (store) :bars) bar)
      (update bar)
      bar)))

(fn jump-to [bar y callbacks]
  "Versatz so, dass der Griffpunkt (bar.grab) unter dem Zeiger y steht; absolut, gerechnet aus der Lage der Bahn.
  Bei :axis :x ist y die waagrechte Lage des Zeigers."
  (let [(tx ty tw th) (engine.element-rect bar.track)
        horizontal (horizontal? bar)
        track-y (if horizontal tx ty)
        track-h (if horizontal tw th)
        maximum (maximum-of bar)
        thumb (thumb-height bar track-h maximum)
        free (math.max 1 (- track-h thumb))
        fraction (clamp (/ (- y track-y (or bar.grab (/ thumb 2))) free) 0 1)]
    (set-offset bar (* maximum fraction) callbacks)))

(fn bar-handler [bar callbacks rect]
  (let [rect (or rect (let [(a b c d) (rect-source.rect bar.target)] [a b c d]))
        horizontal (horizontal? bar)
        view-height (if horizontal (. rect 3) (. rect 4))
        thumb-h (thumb-height bar view-height (maximum-of bar view-height))]
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button px py pdx pdy pwx pwy _key _mods) (engine.ui-event index)
            ;; Waagrecht zählt die x-Richtung (Zeiger, Zug, Rad); senkrecht die y-Richtung.
            y (if horizontal px py)
            dy (if horizontal pdx pdy)
            wy (if horizontal pwx pwy)]
        (when (and target (or (= target bar.target) (= target bar.track) (= target bar.thumb)
                              (inside? target bar.target)))
          (if (= kind :wheel)
              (when (not= (or wy 0) 0)
                ;; Rollt das Ziel selbst (:wheel false), zeigt die Leiste den Griff trotzdem deutlich.
                (touch bar)
                (when bar.wheel
                  (set-offset bar (+ (offset-of bar) (- (* wy bar.step))) callbacks)))
              (= kind :press)
              (when (= button 1)
                (touch bar)
                (if (= target bar.thumb)
                    ;; Der Griffpunkt bleibt unter dem Zeiger (absolut, wie Godot, VS Code, GTK), auch nach Überziehen
                    ;; über den Anschlag und zurück. Der Zeiger wird ab dem Druck über die Deltas fortgeschrieben.
                    (let [(thumb-x thumb-y _ _) (engine.element-rect bar.thumb)]
                      (set bar.dragging true)
                      (set bar.pointer y)
                      (set bar.grab (- y (if horizontal thumb-x thumb-y))))
                    (when (= target bar.track)
                      (if bar.jump
                          ;; Die Griffmitte springt unter den Zeiger, der Zug danach bleibt absolut.
                          (do (set bar.dragging true)
                              (set bar.grab (/ thumb-h 2))
                              (jump-to bar y callbacks))
                          ;; Klick in die Bahn springt eine Seite; über dem Griff nach oben, darunter nach unten.
                          (let [(thumb-x thumb-y _ _) (engine.element-rect bar.thumb)]
                            (set-offset bar (+ (offset-of bar)
                                               (if (< y (if horizontal thumb-x thumb-y)) (- view-height) view-height))
                                        callbacks))))))
              (= kind :drag-move)
              (when bar.dragging
                (touch bar)
                (if bar.jump
                    (jump-to bar y callbacks)
                    (do (set bar.pointer (+ (or bar.pointer y) (/ (or dy 0) (unit-scale))))
                        (jump-to bar bar.pointer callbacks))))
              (= kind :release)
              (when (= button 1) (set bar.dragging false))
              (= kind :drag-end)
              (when bar.dragging (set bar.dragging false))
              nil)))))
  bar)

(fn step [_entry callbacks]
  "Einmal je Schritt über alle Leisten: Versatz und Griff nachführen, dann die Ereignisse lesen."
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [bars state.bars]
        (for [i (length bars) 1 -1]
          (let [bar (. bars i)]
            (if (not (engine.element? bar.target))
                (do
                  (when (engine.element? bar.track) (engine.remove-element bar.track))
                  (when (engine.element? bar.thumb) (engine.remove-element bar.thumb))
                  (table.remove bars i))
                (do
                  (let [(tx ty tw th) (rect-source.rect bar.target)]
                    (update bar [tx ty tw th])
                    (bar-handler bar callbacks [tx ty tw th])))))))))
  nil)

(fn detach [bar]
  "Nimmt eine Leiste aus dem Register und entfernt Spur und Griff (etwa wenn der Aufrufer sein Ziel neu anlegt);
  sonst bliebe sie bis zum nächsten Schritt stehen, und eine wiedervergebene Kennung hielte sie am Leben."
  (when bar
    (let [bars (. (store) :bars)]
      (for [i (length bars) 1 -1]
        (when (= (. bars i) bar) (table.remove bars i))))
    (when (engine.element? bar.track) (engine.remove-element bar.track))
    (when (engine.element? bar.thumb) (engine.remove-element bar.thumb)))
  nil)

(widgets.set-watch :scrollbar step)

{:attach attach :detach detach :set-offset set-offset :update update :maximum maximum-of
 :thumb-height thumb-height :touch touch :store store}
