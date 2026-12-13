;; Kurvenfenster, ein allgemeines Widget ohne Bindung an Animationsdaten (Abnehmer: Wertkurven der Animationen im
;; Reiter des Modells, Spielwiese mit einer .timeline). Links die
;; Liste der Kurven, daneben die Werteachse, oben das Lineal mit der Zeit, darunter die Kurven mit Schlüsseln und den
;; Tangentengriffen gewählter Schlüssel; über allem eine Leiste mit der Art der Tangenten (Auto, Flach, Frei, Gebrochen)
;; und der Interpolation (Glatt, Linear, Stufe) und Einpassen. Rechnung: ui_curve_model.fnl (mit keyframes.fnl, wie die
;; Laufzeit). Wie die Zeitleiste ändert das Widget nie Daten: Jede Änderung ist ein Rückruf, der Aufrufer schreibt seinen
;; Text und reicht den neuen Stand mit set-data herein (Rückgängig liegt bei ihm).
;;
;;   (local curves (require :ui_widgets_curves))
;;   (local k (curves.create {:parent root :rect [0 400 1280 320] :fps 30
;;                            :data {:curves [{:id "a" :name "Tür · Drehung" :keys [{:at 0 :value 0} {:at 2 :value 90}]}]}
;;                            :on-move "verschoben" :on-tangent "tangente"}))
;;
;; Rückrufe (Namen aus der Tabelle des Schritts), alle mit (eintrag daten):
;;   :on-move    {:moves [{:curve :index :from :to :value-from :value}]} Loslassen eines Zugs an Schlüsseln (ein Schritt)
;;   :on-tangent {:changes [{:curve :index :at :tangent :slope :in :out}]} Loslassen eines Griffs oder Knopf der Leiste
;;   :on-ease    {:changes [{:curve :index :at :ease}]} Knopf der Leiste (Abschnitt nach dem Schlüssel)
;;   :on-delete  {:keys [{:curve :index :at}]} Entf oder Rücktaste
;;   :on-add     {:curve :at :value} Doppelklick auf eine Kurve (Zeit auf ein Bild gerundet, Wert der Kurve dort)
;;   :on-select  {:keys [{:curve :index :at :value}]} nach einer Änderung der Auswahl
;;   :on-scrub   {:time :phase} Abspielmarke im Lineal (:begin, :change, :end)
;;   :on-view    {} nach Zoom, Verschieben, Einpassen (Editorzustand)
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local actions (require :actions))
(local widgets (require :ui_widgets))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local window-bar (require :ui_widgets_window_bar))
(local menus (require :ui_widgets_menus))
(local metrics (require :ui_metrics))
(local painter (require :ui_widgets_timeline_draw))
(local cm (require :ui_curve_model))
(local {: t} (require :lang))

(local RULER 20)
(local AXIS 48)
(local LIST 168)
(local ROW 18)
(local HIT 6)
(local KEY 4)
(local STEP 2)          ; Abstand der Stützstellen einer Kurve in Einheiten der Oberfläche
(local WHEEL-ZOOM 1.2)
(local KEY-ESCAPE 41)
(local KEY-BACKSPACE 42)
(local KEY-DELETE 76)
(local KEY-A 4)
(local KEY-F 9)

;; Farben der Kurven (sRGB): x, y, z wie Unity und Blender rot, grün, blau, danach weitere klar getrennte Töne.
(local TONES {:dark [0xe5534b 0x6cc24a 0x4a90e2 0xe5c04b 0xc86dd7 0x4acfc9 0xe8914a 0xa0a0a0]
              :light [0xc62828 0x2e7d32 0x1565c0 0x9a7400 0x8e44ad 0x00897b 0xc04800 0x616161]})

(local MODES [:auto :flat :free :broken])
(local EASES [:smooth :linear :step])

(fn mods [] (or (actions.modifiers) 0))
(fn ctrl? [] (= 1 (bit.band (mods) 1)))
(fn shift? [] (= 2 (bit.band (mods) 2)))
(fn mode-of-mods [] (if (ctrl?) :toggle (shift?) :add :only))

(fn call [record name data callbacks]
  (let [callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn linear [hex]
  (let [f (fn [c] (let [s (/ c 255)] (if (<= s 0.04045) (/ s 12.92) (^ (/ (+ s 0.055) 1.055) 2.4))))]
    [(f (bit.band (bit.rshift hex 16) 255)) (f (bit.band (bit.rshift hex 8) 255)) (f (bit.band hex 255)) 1]))

(fn tone-of [record colors curve]
  (let [dark (> (+ (. colors.text 1) (. colors.text 2) (. colors.text 3)) 1.5)
        list (. TONES (if dark :dark :light))
        index (if (= (type curve.tone) :number) (+ 1 (% (- curve.tone 1) (length list))) (+ 1 (% (- curve.index 1) (length list))))]
    (linear (. list index))))

;;; Lagen

(fn rect-of [record]
  (let [(x y w h) (engine.element-rect record.root)] (values x y w h)))

(fn plot-rect [record]
  "Kurvenfläche in Einheiten der Oberfläche: rechts der Liste und der Werteachse, unter Leiste und Lineal."
  (let [(x y w h) (rect-of record)
        left (+ x record.list AXIS)
        top (+ y record.bar RULER)]
    (values left top (math.max 1 (- (+ x w) left)) (math.max 1 (- (+ y h) top)))))

(fn local-of [record x y]
  (let [(px py) (plot-rect record)] (values (- x px) (- y py))))

(fn region [record x y]
  (let [(rx ry) (rect-of record)
        lx (- x rx)
        ly (- y ry)]
    (if (< ly record.bar) :bar
        (< lx record.list) :list
        (< ly (+ record.bar RULER)) (if (>= lx (+ record.list AXIS)) :ruler :corner)
        (< lx (+ record.list AXIS)) :axis
        :plot)))

(fn list-row [record y]
  (let [(_ ry) (rect-of record)
        row (+ 1 (math.floor (/ (+ (- y ry record.bar RULER) record.list-top) ROW)))]
    (when (and (>= row 1) (<= row (length record.model.curves))) row)))

;;; Zeichnen

(fn pen [d color alpha]
  (engine.set-drawing-color d (. color 1) (. color 2) (. color 3) (or alpha (. color 4) 1)))

(fn diamond [d x y r]
  (engine.drawing-triangle d (- x r) y x (- y r) (+ x r) y)
  (engine.drawing-triangle d (- x r) y (+ x r) y x (+ y r)))

(fn number-text [v step]
  (let [power (math.floor (+ 1e-9 (/ (math.log (math.max step 1e-9)) (math.log 10))))
        digits (if (< power 0) (math.min 6 (- 0 power)) 0)]
    (string.format (string.format "%%.%df" digits) (if (< (math.abs v) (* step 1e-6)) 0 v))))

(fn draw [record]
  (let [d (engine.element-visual record.drawing)
        m record.model
        colors (painter.colors-of record)
        (face size) (painter.font-of record)
        (x y w h) (rect-of record)
        (px py pw ph) (plot-rect record)
        top (+ y record.bar)]
    (cm.set-size m pw ph)
    (set record.draws (+ record.draws 1))
    (engine.begin-drawing d)
    (engine.set-drawing-font d face size)
    (engine.set-drawing-border d 0)
    ;; Liste der Kurven: Farbstreifen und Name (zu lange mit „…“), Kurven mit gewählten Schlüsseln abgesetzt.
    (engine.set-drawing-clip d x (+ top RULER) record.list (- h record.bar RULER))
    (each [index curve (ipairs m.curves)]
      (let [ry (+ top RULER (* (- index 1) ROW) (- record.list-top))
            chosen (accumulate [hit false _ k (ipairs curve.keys) &until hit] (cm.selected? m curve k))
            tone (tone-of record colors curve)]
        (when chosen
          (pen d (or colors.choice-fill colors.accent) (if colors.choice-fill 1 0.35))
          (engine.drawing-rect d x ry record.list ROW))
        (pen d tone (if curve.editable 1 0.5))
        (engine.drawing-rect d (+ x 6) (+ ry 4) 3 (- ROW 8))
        (pen d (if curve.editable colors.text colors.dim))
        (engine.drawing-text d (+ x 14) (+ ry (* 0.5 (- ROW (* size 1.2))))
                             (painter.fit-text curve.name (- record.list 18) size face))))
    (when (= 0 (length m.curves))
      (pen d colors.dim)
      (engine.set-drawing-clip d px py pw ph)
      (let [text (t :w.curves.empty)]
        (engine.drawing-text d (+ px (* 0.5 (- pw (engine.text-width text size face)))) (+ py (* 0.5 ph)) text)))
    ;; Raster und Beschriftung der Werte.
    (let [(values-list vstep) (cm.ticks m :value 28)
          (times tstep) (cm.ticks m :time 64)]
      (engine.set-drawing-clip d (+ x record.list) py (+ AXIS pw) ph)
      (each [_ v (ipairs values-list)]
        (let [ly (+ py (cm.y-of m v))
              text (number-text v vstep)]
          (pen d colors.border (if (= v 0) 1 0.55))
          (engine.drawing-rect d px (math.floor ly) pw 1)
          (pen d colors.dim)
          (engine.drawing-text d (- px 4 (engine.text-width text size face)) (- ly (* 0.6 size)) text)))
      (engine.set-drawing-clip d px top pw (+ RULER ph))
      (each [_ tv (ipairs times)]
        (let [lx (+ px (cm.x-of m tv))
              text (number-text tv tstep)]
          (pen d colors.border 0.55)
          (engine.drawing-rect d (math.floor lx) py 1 ph)
          (pen d colors.dim)
          (engine.drawing-rect d (math.floor lx) (+ top RULER -5) 1 5)
          (engine.drawing-text d (+ lx 3) (+ top 2) text)))
      (pen d colors.border)
      (engine.drawing-rect d px (+ top RULER -1) pw 1))
    ;; Kurven.
    (engine.set-drawing-clip d px py pw ph)
    (each [_ curve (ipairs m.curves)]
      (let [shown (cm.shown m curve)
            tone (tone-of record colors curve)
            count (math.ceil (/ pw STEP))]
        (when (> (length shown.keys) 0)
          (pen d tone (if curve.editable 1 0.5))
          (var lx nil)
          (var ly nil)
          (for [i 0 count]
            (let [sx (* i STEP)
                  v (cm.sample shown (cm.t-of m sx))
                  sy (cm.y-of m v)]
              (when lx (engine.drawing-line d (+ px lx) (+ py ly) (+ px sx) (+ py sy) 1.5))
              (set lx sx)
              (set ly sy))))))
    ;; Griffe gewählter Schlüssel, dann die Schlüssel.
    (each [_ curve (ipairs m.curves)]
      (let [shown (cm.shown m curve)
            tone (tone-of record colors curve)]
        (when (and record.tangents curve.editable)
          (each [index k (ipairs shown.keys)]
            (when (and (not= k.editable false) (cm.selected? m curve (. curve.keys (or k.origin index))))
              (let [(kx ky ix iy ox oy) (cm.handles-of m shown index)]
                (each [_ [hx hy] (ipairs [[ix iy] [ox oy]])]
                  (when hx
                    (pen d colors.text 0.7)
                    (engine.drawing-line d (+ px kx) (+ py ky) (+ px hx) (+ py hy) 1)
                    (pen d colors.text)
                    (engine.set-drawing-radius d 3 3 3 3)
                    (engine.drawing-rect d (+ px hx -3) (+ py hy -3) 6 6)
                    (engine.set-drawing-radius d 0 0 0 0)))))))
        (each [index k (ipairs shown.keys)]
          (let [kx (+ px (cm.x-of m k.at))
                ky (+ py (cm.y-of m k.value))
                original (. curve.keys (or k.origin index))
                chosen (and original (cm.selected? m curve original))
                ;; Ein geerbter Schlüssel einer zusammengelegten Kurve ist blass (nur ansehen).
                dim? (= false (or (and original original.editable) k.editable))
                key-tone (if dim? colors.dim tone)]
            ;; Gewählt: Ring in der Schriftfarbe um den Akzent (in beiden Themen klar von der Kurvenfarbe getrennt).
            (pen d (if chosen colors.text colors.node))
            (diamond d kx ky (if chosen (+ KEY 2.5) (+ KEY 1.5)))
            (pen d (if chosen colors.accent key-tone) (if (and curve.editable (not dim?)) 1 0.5))
            (diamond d kx ky (if chosen (+ KEY 0.5) KEY))))))
    ;; Abspielmarke und Rahmen der Wahl.
    (let [mx (cm.x-of m m.playhead)]
      (when (and (>= mx 0) (<= mx pw))
        (engine.set-drawing-clip d px top pw (+ RULER ph))
        (pen d colors.accent)
        (engine.drawing-rect d (math.floor (+ px mx)) top 1 (+ RULER ph))))
    (when record.marquee
      (let [q record.marquee
            left (math.min q.x0 q.x1) right (math.max q.x0 q.x1) up (math.min q.y0 q.y1) down (math.max q.y0 q.y1)]
        (engine.set-drawing-clip d px py pw ph)
        (pen d colors.accent 0.15)
        (engine.drawing-rect d (+ px left) (+ py up) (- right left) (- down up))
        (engine.set-drawing-border d 1 (. colors.accent 1) (. colors.accent 2) (. colors.accent 3) 1)
        (engine.set-drawing-color d 0 0 0 0)
        (engine.drawing-rect d (+ px left) (+ py up) (- right left) (- down up))
        (engine.set-drawing-border d 0)))
    (engine.set-drawing-clip d 0 0 0 0)
    (engine.end-drawing d)))

;;; Leiste

(fn can-edit-selection? [record]
  (and record.tangents record.editable (> (length (cm.selection-list record.model)) 0)))

(fn sync-bar [record]
  "Knöpfe der Leiste: gewählt ist die gemeinsame Art der gewählten Schlüssel; ohne Auswahl (oder ohne Tangenten) gesperrt."
  (let [m record.model
        any (can-edit-selection? record)
        mode (and any (cm.common m :tangent :auto))
        ease (and any (cm.common m :ease :smooth))]
    (each [name button (pairs record.mode-buttons)]
      (basic.set-enabled button any)
      (basic.set-selected button (= name mode)))
    (each [name button (pairs record.ease-buttons)]
      (basic.set-enabled button any)
      (basic.set-selected button (= name ease)))))

(fn changed [record]
  (set record.dirty true)
  (set record.dirty-bar true))

(fn selection-changed [record callbacks]
  (changed record)
  (call record :on-select {:keys (cm.selection-list record.model)} callbacks))

(fn view-changed [record callbacks]
  (set record.dirty true)
  (call record :on-view {} callbacks))

(fn frame [record callbacks]
  (let [(_ _ pw ph) (plot-rect record)]
    (cm.set-size record.model pw ph)
    (when (cm.frame record.model true) (view-changed record callbacks))))

;;; Eingaben

(fn scrub [record x phase callbacks]
  (let [(px) (plot-rect record)
        m record.model
        time (math.max 0 (cm.snap-time m (cm.t-of m (- x px))))]
    (set m.playhead time)
    (set record.dirty true)
    (call record :on-scrub {: time : phase} callbacks)))

(fn press-left [record x y callbacks]
  (let [m record.model
        place (region record x y)
        (lx ly) (local-of record x y)]
    (set record.press {: x : y : lx : ly :moved false})
    (case place
      :ruler (do (set record.mode :scrub) (scrub record x :begin callbacks))
      :list (let [row (list-row record y)]
              (when row
                (cm.select-curve m (. m.curves row :id) (mode-of-mods))
                (selection-changed record callbacks))
              (set record.mode nil))
      :plot (let [h (cm.hit m lx ly HIT (not (and record.tangents record.editable)))]
              (set record.press.hit h)
              (if (and h (= h.kind :handle) record.tangents record.editable)
                  (do (cm.begin-handle m h.curve h.index h.side) (set record.mode :handle))
                  (and h (= h.kind :key))
                  (let [curve (. m.by-id h.curve)
                        k (. curve.keys h.index)
                        mode (mode-of-mods)]
                    (when (or (not= mode :only) (not (cm.selected? m curve k)))
                      (cm.select-keys m [[curve h.index]] mode)
                      (selection-changed record callbacks))
                    (set record.mode (if record.editable :keys nil)))
                  (set record.mode :marquee)))
      _ (set record.mode nil))))

(fn on-drag [record x y callbacks]
  (let [m record.model
        p record.press
        (lx ly) (local-of record x y)]
    (when p
      (set p.moved true)
      (case record.mode
        :scrub (scrub record x :change callbacks)
        :pan (do (cm.pan-by m (- x p.x) (- y p.y)) (set p.x x) (set p.y y) (view-changed record callbacks))
        :keys (do
                (when (not p.started) (set p.started (cm.begin-move m)))
                (when p.started
                  (let [dx (- lx p.lx) dy (- ly p.ly)
                        axis (when (shift?) (if (>= (math.abs dx) (math.abs dy)) :time :value))]
                    (cm.move-to m dx dy (not (ctrl?)) axis)
                    (set record.dirty true))))
        :handle (do (cm.handle-to m lx ly) (set record.dirty true))
        :marquee (do (set record.marquee {:x0 p.lx :y0 p.ly :x1 lx :y1 ly}) (set record.dirty true))
        _ nil))))

(fn end-drag [record callbacks]
  (let [m record.model
        p record.press]
    (case record.mode
      :scrub (scrub record (let [(px) (plot-rect record)] (+ px (cm.x-of m m.playhead))) :end callbacks)
      :keys (let [moves (cm.end-move m)]
              (set record.dirty true)
              (when moves (call record :on-move {: moves} callbacks)))
      :handle (let [change (cm.end-handle m)]
                (set record.dirty true)
                (when change (call record :on-tangent {:changes [change]} callbacks)))
      :marquee (let [q record.marquee]
                 (set record.marquee nil)
                 (set record.dirty true)
                 (when q
                   (cm.select-rect m q.x0 q.y0 q.x1 q.y1 (mode-of-mods))
                   (selection-changed record callbacks)))
      _ nil)
    (set record.mode nil)
    (set record.press nil)))

(fn cancel [record]
  (cm.cancel-drag record.model)
  (set record.marquee nil)
  (set record.mode nil)
  (set record.press nil)
  (set record.dirty true))

(fn click-left [record callbacks]
  "Klick ins Leere (oder auf eine Kurve) ohne Umschalter wählt ab (Blender, Unity)."
  (let [p record.press]
    (when (and p (not p.moved) (= (region record p.x p.y) :plot)
               (or (not p.hit) (= p.hit.kind :curve)) (= (mode-of-mods) :only))
      (when (> (length (cm.selection-list record.model)) 0)
        (cm.clear record.model)
        (selection-changed record callbacks)))))

(fn delete-selection [record callbacks]
  "Meldet die gewählten Schlüssel bearbeitbarer Kurven mit :on-delete (Befehl „Löschen“)."
  (let [m record.model
        keys (icollect [_ item (ipairs (cm.selection-list m))]
               (when (. m.by-id item.curve :editable) {:curve item.curve :index item.index :at item.at}))]
    (when (and record.editable (> (length keys) 0))
      (call record :on-delete {: keys} callbacks))))

(fn on-key [record key callbacks]
  (let [m record.model]
    (if (= key KEY-ESCAPE) (if record.mode (cancel record)
                               (do (cm.clear m) (selection-changed record callbacks)))
        (or (= key KEY-DELETE) (= key KEY-BACKSPACE)) (delete-selection record callbacks)
        (and (= key KEY-A) (ctrl?)) (do (cm.select-all m) (selection-changed record callbacks))
        (= key KEY-F) (frame record callbacks)
        nil)))

(fn on-wheel [record x y wheel callbacks]
  "Rad zoomt beide Achsen um den Zeiger (Unity), Strg nur die Zeit, Umschalt nur den Wert; über der Liste rollt es sie
  (viele Kurven)."
  (if (= (region record x y) :list)
      (let [(_ _ _ h) (rect-of record)
            room (- h record.bar RULER)
            most (math.max 0 (- (* ROW (length record.model.curves)) room))]
        (set record.list-top (math.max 0 (math.min most (- record.list-top (* wheel 3 ROW)))))
        (set record.dirty true))
      (let [(lx ly) (local-of record x y)
            f (^ WHEEL-ZOOM wheel)]
        (cm.zoom-at record.model (if (shift?) 1 f) (if (ctrl?) 1 f) lx ly)
        (view-changed record callbacks))))

(fn double-click [record x y callbacks]
  (let [m record.model
        (lx ly) (local-of record x y)
        h (and (= (region record x y) :plot) (cm.hit m lx ly HIT))]
    (when (and h (= h.kind :curve) record.editable (. m.by-id h.curve :editable))
      (let [at (math.max 0 (cm.snap-time m h.t))]
        (call record :on-add {:curve h.curve : at :value (cm.sample (. m.by-id h.curve) at)} callbacks)))))

(fn handle [record kind target button key _dx _dy callbacks _step x y wheel-y]
  (when (= target record.hit)
    (set record.callbacks callbacks)
    (case kind
      :press (case button
               1 (press-left record x y callbacks)
               2 (do (set record.mode :pan) (set record.press {: x : y}))
               _ nil)
      :drag-move (when (or (= button 1) (= button 2)) (on-drag record x y callbacks))
      :drag-end (end-drag record callbacks)
      :release (when (or (= record.mode :pan) (and (= record.mode :scrub) record.press (not record.press.moved)))
                 (end-drag record callbacks))
      :click (when (= button 1)
               (click-left record callbacks)
               (when (not= record.mode :scrub)
                 (set record.mode nil)
                 (set record.press nil)))
      :double-click (when (= button 1) (double-click record x y callbacks))
      :cancel (cancel record)
      :wheel (when (and wheel-y (not= wheel-y 0) (not record.mode)) (on-wheel record x y wheel-y callbacks))
      :key (on-key record key callbacks)
      _ nil))
  record)

;;; Arbeit je Schritt

(fn open-more [record]
  "Menü mit den Interpolationen, Einpassen und Tangentenarten, deren Knöpfe nicht in die Leiste passen."
  (let [button record.more-button
        (bx by bw bh) (engine.element-rect button.root)
        enabled (can-edit-selection? record)
        items []]
    (each [_ mode (ipairs MODES)]
      (when (engine.element-hidden? (. record.mode-buttons mode :root))
        (table.insert items {:id (.. "mode." mode) :label (t (.. "w.curves." mode)) : enabled})))
    (each [_ ease (ipairs EASES)]
      (table.insert items {:id (tostring ease) :label (t (.. "w.curves." ease)) : enabled}))
    (table.insert items {:id "fit" :label (t :w.curves.fit_label)})
    (set record.more-menu
         (menus.context {:point [(+ bx (math.floor (/ bw 2))) (+ by bh)]
                         :area [(engine.ui-width) (engine.ui-height)]
                         :font record.font :size record.font-size
                         :on-action (.. record.prefix ".more") :items items}))))

(fn apply-ease [record ease callbacks]
  (let [changes (cm.ease-changes record.model ease)]
    (set record.dirty-bar true)
    (when (> (length changes) 0) (call record :on-ease {: changes} callbacks))))

(fn ensure-bridges [record callbacks]
  (when callbacks
    (set record.callbacks callbacks)
    (when (not (. callbacks record.bridge-fit))
      (tset callbacks record.bridge-fit (fn [_] (frame record callbacks)))
      (each [_ mode (ipairs MODES)]
        (tset callbacks (.. record.prefix ".mode." mode)
              (fn [_]
                (let [changes (cm.tangent-changes record.model mode)]
                  (set record.dirty-bar true)
                  (when (> (length changes) 0) (call record :on-tangent {: changes} callbacks))))))
      (each [_ ease (ipairs EASES)]
        (tset callbacks (.. record.prefix ".ease." ease)
              (fn [_] (apply-ease record ease callbacks))))
      ;; Menü „Weitere Befehle“ (Knopf rechts in der Leiste) mit denselben Befehlen wie die Knöpfe.
      (tset callbacks (.. record.prefix ".more-open")
            (fn [_] (open-more record)))
      (tset callbacks (.. record.prefix ".more")
            (fn [chosen]
              (let [chosen (tostring chosen)
                    command (if (or (= chosen "fit") (chosen:find "^mode%."))
                                chosen
                                (.. "ease." chosen))
                    action (. callbacks (.. record.prefix "." command))]
                (when action (action))))))))

(fn advance [records callbacks _step]
  (for [index 1 (length records)]
    (let [record (. records index)]
      (when (and record (= record.kind :curves) (engine.element? record.root))
        (ensure-bridges record callbacks)
        (form.focus-ring-visible record (and (= (engine.focused-element) record.hit)
                                             (not= 0 (bit.band (engine.element-state record.hit) 64))))
        (when record.dirty-bar
          (set record.dirty-bar false)
          (sync-bar record))
        (when record.dirty
          (set record.dirty false)
          (draw record))))))

;;; Bau

(fn place-bar-button [button x y w h right]
  (let [covered (> (+ x w) right)]
    (engine.set-element-hidden button.root covered)
    (when (not covered) (basic.set-rect button x y w h))))

(fn place-bar [record x y w]
  (let [bh (metrics.get :button-height)
        top (+ y (math.floor (/ (- record.bar bh) 2)))
        gap (metrics.get :gap)
        padding (metrics.get :padding)
        size (metrics.get :toolbar-button-width)
        icon-y (+ y (math.floor (/ (- record.bar size) 2)))
        more-x (math.max x (- (+ x w) size padding))
        right (- more-x gap)]
    (var left (+ x padding))
    (each [_ mode (ipairs MODES)]
      (place-bar-button (. record.mode-buttons mode) left top 70 bh right)
      (set left (+ left 70 gap)))
    (set left (+ left gap gap))
    (each [_ ease (ipairs EASES)]
      (place-bar-button (. record.ease-buttons ease) left top 62 bh right)
      (set left (+ left 62 gap)))
    (set left (+ left gap gap))
    (place-bar-button record.fit-button left icon-y size size right)
    (basic.set-rect record.more-button more-x icon-y size size)))

(fn create [options]
  "Kurvenfenster. options: :parent :rect :data ({:curves [{:id :name :tone :group :editable :keys}]}) :fps (Vorgabe 30)
  :editable (Vorgabe true; false: nur ansehen) :tangents (Vorgabe true; false: keine Griffe, Knöpfe der Art und der
  Interpolation gesperrt, für Kurven, die nur linear rechnen) :list (Breite der Liste, Vorgabe 168) :font :font-size
  :colors und die Rückrufnamen aus dem Dateikopf."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 800 300]))
        bar (metrics.get :toolbar-height)
        prefix (form.next-prefix :curves)
        ids {}
        id (fn [name] (.. prefix "." name))
        list (or opts.list LIST)
        tree [:free {:id (id "root") :rect [x y w h]}
              [:box {:id (id "back-bar") :style :toolbar :rect [x y w bar] :pointer {:ignore true}}]
              [:box {:id (id "back-list") :style :panel :rect [x (+ y bar) list (- h bar)] :pointer {:ignore true}}]
              [:box {:id (id "back-plot") :style :panel-view :rect [(+ x list) (+ y bar) (- w list) (- h bar)]
                     :pointer {:ignore true}}]
              [:drawing {:id (id "drawing") :rect [x y w h] :pointer {:ignore true}}]
              [:box {:id (id "hit") :rect [x (+ y bar) w (- h bar)] :color [0 0 0 0]
                     :pointer {:hit true :drag true :capture true :wheel true}
                     :focusable true :takes-arrows true}]
              [:box {:id (id "frame") :style :entry :color [0 0 0 0] :rect [x (+ y bar) w (- h bar)] :hidden true
                     :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        part (fn [name] (. ids (id name)))
        hit (part "hit")
        m (cm.new {:fps opts.fps})
        record (form.store-record
                :curves prefix
                {:root root :hit hit :focus hit :frame (part "frame") :drawing (part "drawing") : prefix
                 :back-bar (part "back-bar") :back-list (part "back-list") :back-plot (part "back-plot")
                 :bar bar :list list :list-top 0 :model m :draws 0 :dirty true :dirty-bar true
                 :editable (not= opts.editable false) :tangents (not= opts.tangents false)
                 :font opts.font :font-size opts.font-size :colors opts.colors
                 :elements {hit true} :pointers {hit true}
                 :pointer-base {hit {:hit true :drag true :capture true :wheel true}}
                 :takes-delete true
                 :mode-buttons {} :ease-buttons {}
                 :bridge-fit (.. prefix ".fit") :more-menu nil
                 :bridges (let [out [(.. prefix ".fit")]]
                            (each [_ mode (ipairs MODES)] (table.insert out (.. prefix ".mode." mode)))
                            (each [_ ease (ipairs EASES)] (table.insert out (.. prefix ".ease." ease)))
                            out)
                 :on-move opts.on-move :on-tangent opts.on-tangent :on-ease opts.on-ease :on-delete opts.on-delete
                 :on-add opts.on-add :on-select opts.on-select :on-scrub opts.on-scrub :on-view opts.on-view})]
    (painter.colors-of record)
    (painter.font-of record)
    (cm.set-data m opts.data)
    (each [_ mode (ipairs MODES)]
      (let [button (basic.toggle {:parent root :rect [x y 70 20] :text (t (.. "w.curves." mode))
                                  :on-change (.. prefix ".mode." mode)})]
        ;; Knöpfe nehmen keinen Fokus (wie die Zeitleiste): Entf, F, Strg+A bleiben bei der Fläche.
        (engine.set-element-focus button.root {:focusable false})
        (basic.hint button (t (.. "w.curves." mode "_hint")))
        (tset record.mode-buttons mode button)))
    (each [_ ease (ipairs EASES)]
      (let [button (basic.toggle {:parent root :rect [x y 62 20] :text (t (.. "w.curves." ease))
                                  :on-change (.. prefix ".ease." ease)})]
        (engine.set-element-focus button.root {:focusable false})
        (basic.hint button (t (.. "w.curves." ease "_hint")))
        (tset record.ease-buttons ease button)))
    (set record.fit-button
         (window-bar.flat-style (basic.button {:parent root :rect [x y 18 18] :symbol "fit-all"
                                               :on-click record.bridge-fit})))
    (engine.set-element-focus record.fit-button.root {:focusable false})
    (basic.hint record.fit-button (t :w.curves.fit))
    (set record.more-button
         (window-bar.flat-style (basic.button {:parent root :rect [x y 18 18] :symbol "more"
                                               :on-click (.. prefix ".more-open")})))
    (engine.set-element-focus record.more-button.root {:focusable false})
    (basic.hint record.more-button (t :w.curves.more))
    (place-bar record x y w)
    (let [(_ _ pw ph) (plot-rect record)]
      (cm.set-size m pw ph)
      (cm.frame m false))
    (sync-bar record)
    (draw record)
    record))

(form.add-handler :curves handle)
(form.add-advance advance)

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Knöpfe und Formulare auf."
  (widgets.ensure-root name root routes {:watches [:basic :form]})
  root)

(fn set-data [record data]
  "Neuer Stand von außen (nach jedem Schritt der Geschichte). Ein laufender Zug endet; Ansicht und Auswahl bleiben."
  (cm.set-data record.model data)
  (set record.mode nil)
  (set record.press nil)
  (set record.marquee nil)
  (changed record)
  record)

(fn set-playhead [record time]
  "Setzt die Abspielmarke (Sekunden), ohne etwas zu melden."
  (set record.model.playhead (or time 0))
  (set record.dirty true)
  record)

(fn set-rect [record x y w h]
  "Legt das Fenster um (neues Rechteck in Einheiten der Oberfläche)."
  (let [bar record.bar
        list record.list]
    (engine.set-element-rect record.root x y w h)
    (engine.set-element-rect record.back-bar x y w bar)
    (engine.set-element-rect record.back-list x (+ y bar) list (- h bar))
    (engine.set-element-rect record.back-plot (+ x list) (+ y bar) (- w list) (- h bar))
    (engine.set-element-rect record.drawing x y w h)
    (engine.set-element-rect record.hit x (+ y bar) w (- h bar))
    (engine.set-element-rect record.frame x (+ y bar) w (- h bar))
    (place-bar record x y w)
    (engine.ui-layout)
    (set record.dirty true))
  record)

(fn frame-all [record]
  "Passt alle Kurven ein (wie F ohne Auswahl)."
  (let [(_ _ pw ph) (plot-rect record)]
    (cm.set-size record.model pw ph)
    (cm.frame record.model false)
    (set record.dirty true)))

(fn select-keys [record list mode]
  "Wählt Schlüssel von außen: list [[Kurve Index] …] nach Kennung der Kurve."
  (let [m record.model]
    (cm.select-keys m (icollect [_ [id index] (ipairs list)] (let [c (. m.by-id id)] (when c [c index]))) (or mode :only))
    (changed record)))

;;; Orte für Züge über den Kanal

(fn screen-of-key [record id index]
  "Ort eines Schlüssels (Kurve, Stelle) in Einheiten der Oberfläche; nil ohne ihn."
  (let [m record.model
        curve (. m.by-id id)
        k (and curve (. curve.keys index))
        (px py) (plot-rect record)]
    (when k (values (+ px (cm.x-of m k.at)) (+ py (cm.y-of m k.value))))))

(fn screen-of-handle [record id index side]
  "Ort eines Tangentengriffs (:in oder :out) oder nil, wo die Seite nicht wirkt."
  (let [m record.model
        curve (. m.by-id id)
        (px py) (plot-rect record)]
    (when (and curve (. curve.keys index))
      (let [(_ _ ix iy ox oy) (cm.handles-of m curve index)]
        (if (= side :in) (when ix (values (+ px ix) (+ py iy))) (when ox (values (+ px ox) (+ py oy))))))))

(fn screen-of-point [record time value]
  "Ort eines Punkts aus Zeit und Wert."
  (let [(px py) (plot-rect record)]
    (values (+ px (cm.x-of record.model time)) (+ py (cm.y-of record.model value)))))

(fn screen-of-time [record time]
  "Ort einer Zeit im Lineal."
  (let [(px py) (plot-rect record)]
    (values (+ px (cm.x-of record.model time)) (- py (* 0.5 RULER)))))

(fn screen-of-curve-name [record id]
  "Ort des Namens einer Kurve in der Liste (Mitte der Zeile)."
  (let [(x y) (rect-of record)
        index (accumulate [found nil i c (ipairs record.model.curves) &until found] (when (= c.id id) i))]
    (when index (values (+ x (* 0.5 record.list)) (+ y record.bar RULER (* (- index 0.5) ROW) (- record.list-top))))))

(fn value-of [record id time]
  "Wert einer Kurve zur Zeit (wie gezeichnet), nil ohne Kurve."
  (let [curve (. record.model.by-id id)] (and curve (cm.sample curve time))))

(fn button-of [record name]
  "Knopf der Leiste nach Namen (:auto … :step, :fit, :more)."
  (or (. record.mode-buttons name) (. record.ease-buttons name) (and (= name :fit) record.fit-button)
      (and (= name :more) record.more-button)))

(fn screen-of-menu-item [record name]
  "Ort einer Zeile des offenen Menüs „Weitere Befehle“ (Mitte); nil ohne Menü oder Zeile."
  (let [menu record.more-menu]
    (when (and menu menu.main)
      (accumulate [place nil _ row (ipairs (or menu.main.rows [])) &until place]
        (when (= (tostring (. row.item :id)) (tostring name))
          (let [(x y w h) (engine.element-rect row.box)]
            [(+ x (/ w 2)) (+ y (/ h 2))]))))))

{: add-root : create : set-data : set-playhead : set-rect : frame-all : select-keys : delete-selection
 : screen-of-key : screen-of-handle : screen-of-point : screen-of-time : screen-of-curve-name : button-of : value-of : plot-rect
 : screen-of-menu-item}
