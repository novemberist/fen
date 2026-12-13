;; Wert-Widgets der Formulare — Farbeingabe, XY-Fläche und Kurveneditor. Sie melden ihre Händler bei
;; ui_widgets_form an; der gemeinsame Wächter ruft sie einmal je Schritt. Fläche und Kurve sind Zeichnungen und
;; werden nur bei Änderung neu aufgenommen, nicht bei Hover oder Fokus.
;;
;;   (local value (require :ui_widgets_form_value))
;;   (local farbe (value.color {:parent root :rect [20 20 180 32] :value [0.2 0.4 0.8 1] :on-change "farbe"}))
;;   (local xy (value.xy {:parent root :rect [20 60 160 160] :x 0.5 :y 0.5 :reset [0.5 0.5]}))
;;   (local kurve (value.curve-widget {:parent root :rect [220 60 320 180] :points [] :mode :line}))
;;
;; Rückrufe: (callback eintrag wert) wie bei den Feldern; die XY-Fläche gibt x und y, die Kurve ihr Modell.
(local {: t} (require :lang))
(local engine (require :engine))
(local widgets-theme (require :ui_widgets_theme))
(local bit (require :bit))
(local ui (require :ui))
(local actions (require :actions))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local model (require :ui_widgets_form_model))
(local curve (require :curve_ops))
(local popups (require :ui_widgets_popups))
(local widgets (require :ui_widgets))
(local number-codec (require :number_codec))

(local KEY-ESCAPE 41)
(local KEY-RETURN 40)
(local KEY-SPACE 44)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local metrics (require :ui_metrics))

(local KEY-DELETE 76)
;; Feste Name des Fotos für die Pipette: unter dem Verzeichnis der Bildschirmfotos, überschreibt sich bei jedem Aufnehmen.
(local PIPETTE-DEFAULT "widgets/pipette.png")
;; Eine Anwendung nennt ihr eigenes Foto in `engine.state.pipette-photo` (der Editor „editor/pipette.png“); sonst
;; schrieben zwei Anwendungen unter demselben Namen, und ein Bildvergleich zeigte mal das eine, mal das andere.
(fn pipette-name [] (or engine.state.pipette-photo PIPETTE-DEFAULT))
(local GRID-COLOR [0.55 0.57 0.60 0.25])
(local CURVE-COLOR [0.21 0.52 0.89 1])
(local POINT-COLOR [0.10 0.28 0.58 1])
(local SELECTED-COLOR [0.85 0.31 0.10 1])
(local PALETTE [[0.00 0.00 0.00 1] [0.30 0.30 0.30 1] [0.62 0.62 0.62 1] [0.95 0.95 0.95 1]
                [0.78 0.12 0.12 1] [0.85 0.47 0.10 1] [0.82 0.72 0.10 1] [0.18 0.55 0.22 1]
                [0.10 0.45 0.62 1] [0.18 0.30 0.78 1] [0.48 0.22 0.72 1] [0.70 0.20 0.48 1]])


;; Fennel kennt kein cond; dieses Makro schreibt eine Bedingungsfolge als verschachteltes if (nur Übersetzung).
(macro cond [...]
  ;; Ohne table.unpack (Lua 5.1/5.4, headless-Lauf; siehe ui_widgets_form.fnl).
  (let [forms [...]]
    (fn build [index]
      (if (> index (length forms))
          nil
          (if (= (- (length forms) index) 0)
              (. forms index)
              `(if ,(. forms index) ,(. forms (+ index 1)) ,(build (+ index 2))))))
    (build 1)))

(fn rect-of [id] (engine.element-rect id))

(fn set-place [id x y w h] (engine.set-element-rect id x y w h))

(fn copy-color [color]
  [(. color 1) (. color 2) (. color 3) (or (. color 4) 1)])

(fn fill-color [id color]
  "Setzt die Füllung eines Kastens auf eine lineare Farbe (überschreibt den Stil)."
  (engine.set-element-style-property id 0 (. color 1) (. color 2) (. color 3) (. color 4)))

(fn transparent [id]
  "Nimmt die Füllung eines Kastens weg; Rand und Radius der Rolle bleiben."
  (engine.set-element-style-property id 0 0 0 0 0))

(fn emit-line [drawing x0 y0 x1 y1 width color]
  (engine.set-drawing-color drawing (. color 1) (. color 2) (. color 3) (. color 4))
  (engine.drawing-line drawing x0 y0 x1 y1 width))

(fn emit-rect [drawing x y width height color]
  (engine.set-drawing-color drawing (. color 1) (. color 2) (. color 3) (. color 4))
  (engine.drawing-rect drawing x y width height))

(fn drawing-of [id]
  (engine.element-visual id))

(fn shift? []
  (= (bit.band (or (actions.modifiers) 0) 2) 2))

(fn same-rect? [record x y w h]
  (and (= record.drawn-x x) (= record.drawn-y y) (= record.drawn-w w) (= record.drawn-h h)))

(fn note-rect [record x y w h]
  (set record.drawn-x x) (set record.drawn-y y) (set record.drawn-w w) (set record.drawn-h h))

(fn focus-frame [record]
  (let [(x y w h) (rect-of record.root)]
    ;; Vier Zahlen statt einer Tabelle (der Vergleich mit einer frischen Tabelle war immer wahr).
    (when (not (and (= record.frame-x x) (= record.frame-y y) (= record.frame-w w) (= record.frame-h h)))
      (set record.frame-x x) (set record.frame-y y) (set record.frame-w w) (set record.frame-h h)
      (set-place record.frame x y w h))
    (let [on (= (engine.focused-element) record.focus)]
      (engine.set-element-hidden record.frame (not on))
      (when (not= record.frame-on on)
        (set record.frame-on on)
        (when on
          (engine.set-element-style-property record.frame 2 (widgets-theme.ring-width) 0 0 0)
          (engine.set-element-style-property record.frame 1 (table.unpack (widgets-theme.ring-color))))))))

;; --- XY-Fläche ---

(fn draw-xy [record]
  (let [(x y w h) (rect-of record.root)
        size 14]
    (set-place record.point (+ x (* (- w size) record.state.x))
               (+ y (* (- h size) (- 1 record.state.y))) size size)
    record))

(fn notify-xy [record callbacks]
  (let [callback (and record.on-change callbacks (. callbacks record.on-change))]
    (when callback (callback record record.state.x record.state.y))))

(fn set-xy [record x y callbacks notify]
  (let [nx (model.clamp-unit x)
        ny (model.clamp-unit y)
        changed (or (not= nx record.state.x) (not= ny record.state.y))]
    (set record.state.x nx)
    (set record.state.y ny)
    (draw-xy record)
    (when (and changed notify) (notify-xy record callbacks))
    nx))

(fn xy [options]
  "XY-Fläche: zwei Achsen 0 bis 1, Klick und Ziehen, Rücksprung optional, Tasten. options: :parent :rect
  :x :y :reset [x y] :on-change :enabled."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 160 160]))
        prefix (form.next-prefix :xy)
        ids {}
        root-id (.. prefix ".root")
        grid-id (.. prefix ".raster")
        point-id (.. prefix ".punkt")
        frame-id (.. prefix ".rahmen")
        tree [:box {:id root-id :rect [x y w h] :style :panel :pointer {:hit true}
                    :focusable true :takes-arrows true}
              [:box {:id grid-id :symbol "xy-grid" :symbol-size 128 :style :dim
                     :rect [x y w h] :pointer {:ignore true}}]
              [:box {:id point-id :symbol "xy-point" :symbol-size (metrics.get :icon-size) :style :symbol
                     :rect [x y 14 14] :pointer {:ignore true}}]
              [:box {:id frame-id :style :entry :rect [x y w h] :hidden true :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        record (form.store-record :xy prefix {:root root :grid (. ids grid-id) :point (. ids point-id)
                                              :frame (. ids frame-id) :focus (. ids root-id)
                                              :elements {(. ids root-id) true (. ids grid-id) true
                                                         (. ids point-id) true (. ids frame-id) true}
                                              :pointers {(. ids root-id) true}
                                              :state {:x (or opts.x 0.5) :y (or opts.y 0.5) :on-change opts.on-change}
                                              :on-change opts.on-change :reset opts.reset :dragging false})]
    (set record.enabled (not= opts.enabled false))
    (transparent record.frame)
    (draw-xy record)
    record))

(fn xy-handle [record kind target button key dx dy callbacks _step x y]
  (cond
    (= kind :press)
    (when (and (= button 1) record.enabled)
      (engine.focus-element record.focus)
      (let [(rx ry w h) (rect-of record.root)]
        (set record.dragging true)
        (set-xy record (/ (- x rx) (math.max 1 w)) (- 1 (/ (- y ry) (math.max 1 h))) callbacks true)))
    (or (= kind :hold) (= kind :drag-move))
    (when (and record.dragging record.enabled (or (not= (or dx 0) 0) (not= (or dy 0) 0)))
      (let [(rx ry w h) (rect-of record.root)]
        (set-xy record (+ record.state.x (/ (or dx 0) (math.max 1 w)))
                (- record.state.y (/ (or dy 0) (math.max 1 h))) callbacks true)))
    (= kind :release)
    (do (set record.dragging false)
        (when (and record.reset record.enabled)
          (set-xy record (. record.reset 1) (. record.reset 2) callbacks true)))
    (= kind :drag-end)
    (set record.dragging false)
    (= kind :key)
    (when (= (engine.focused-element) record.focus)
      (let [step (if (shift?) 0.1 0.01)]
        (cond
          (= key KEY-LEFT) (set-xy record (- record.state.x step) record.state.y callbacks true)
          (= key KEY-RIGHT) (set-xy record (+ record.state.x step) record.state.y callbacks true)
          (= key KEY-UP) (set-xy record record.state.x (+ record.state.y step) callbacks true)
          (= key KEY-DOWN) (set-xy record record.state.x (- record.state.y step) callbacks true))))
    nil)
  record)

;; --- Kurveneditor ---

(fn curve-points [points]
  "Punkte aus {x y}, [x y] oder CurvePoint; ohne Angabe eine steigende Gerade."
  (let [result []]
    (if (> (length (or points [])) 0)
        (each [_ point (ipairs points)]
          (table.insert result (curve.CurvePoint (or point.x (. point 1)) (or point.y (. point 2))
                                                 (or point.tension 0))))
        (do (table.insert result (curve.CurvePoint 0 0 0))
            (table.insert result (curve.CurvePoint 1 1 0))))
    result))

(fn draw-curve [record]
  "Zeichnet Raster, Kurve und Punkte neu (nur bei Änderung aufgerufen)."
  (let [(x y w h) (rect-of record.root)
        plot [x y w h]
        drawing (drawing-of record.canvas)
        samples (model.polyline plot record.model.points 48 record.model.mode
                                (fn [fraction] (curve.curve-sample record.model fraction)))]
    (engine.begin-drawing drawing)
    (when record.grid?
      (for [column 1 3]
        (let [gx (+ x (* w (/ column 4)))]
          (emit-line drawing gx y gx (+ y h) 1 GRID-COLOR)))
      (for [row 1 3]
        (let [gy (+ y (* h (/ row 4)))]
          (emit-line drawing x gy (+ x w) gy 1 GRID-COLOR))))
    (if (= record.model.mode :line)
        (each [index point (ipairs record.model.points)]
          (when (> index 1)
            (let [(x0 y0) (model.curve-position plot (. record.model.points (- index 1)))
                  (x1 y1) (model.curve-position plot point)]
              (emit-line drawing x0 y0 x1 y1 2 CURVE-COLOR))))
        (let [count (/ (length samples) 2)]
          (for [index 2 count]
            (emit-line drawing (. samples (- (* 2 index) 3)) (. samples (- (* 2 index) 2))
                       (. samples (- (* 2 index) 1)) (. samples (* 2 index)) 2 CURVE-COLOR))))
    (each [index point (ipairs record.model.points)]
      (let [(px py) (model.curve-position plot point)
            selected (= index record.model.selected)
            size (if selected 9 6)]
        (emit-rect drawing (- px (/ size 2)) (- py (/ size 2)) size size
                   (if selected SELECTED-COLOR POINT-COLOR))))
    (engine.end-drawing drawing)
    (set record.draws (+ (or record.draws 0) 1))
    (note-rect record x y w h)
    record))

(fn curve-changed [record callbacks]
  (draw-curve record)
  (let [callback (and record.on-change callbacks (. callbacks record.on-change))]
    (when callback (callback record record.model)))
  record)

(fn curve-tool [record target]
  (cond
    (= target record.linear) :linear
    (= target record.exponential) :exponential
    (= target record.sine) :sine
    nil))

(fn curve-handle [record kind target button key dx dy callbacks _step x y]
  (cond
    (= kind :press)
    (when (= button 1)
      (engine.focus-element record.focus)
      (cond
        (= target record.grid-button)
        (do (set record.grid? (not record.grid?)) (curve-changed record callbacks))
        (curve-tool record target)
        (do (set record.seed (curve.curve-generate record.model (curve-tool record target) record.seed))
            (curve-changed record callbacks))
        :else
        (let [(px py pw ph) (rect-of record.root)
              (unit-x unit-y) (model.curve-coordinates [px py pw ph] x y)
              found (model.curve-nearest record.model.points [px py pw ph] x y 10)]
          (if (> found 0)
              (do (set record.model.selected found)
                  (set record.dragging true)
                  (draw-curve record))
              (do (curve.curve-add record.model unit-x unit-y)
                  (set record.dragging true)
                  (curve-changed record callbacks))))))
    (or (= kind :hold) (= kind :drag-move))
    (when (and record.dragging (= button 1) (or (not= (or dx 0) 0) (not= (or dy 0) 0)))
      (let [(px py pw ph) (rect-of record.root)
            point (. record.model.points record.model.selected)]
        (when point
          (curve.curve-move record.model record.model.selected
                            (+ point.x (/ (or dx 0) (math.max 1 pw)))
                            (- point.y (/ (or dy 0) (math.max 1 ph))))
          (curve-changed record callbacks))))
    (= kind :release)
    (set record.dragging false)
    (= kind :drag-end)
    (set record.dragging false)
    (= kind :key)
    (when (= (engine.focused-element) record.focus)
      (let [point (. record.model.points record.model.selected)]
        (cond
          (= key 30) (do (set record.seed (curve.curve-generate record.model :linear record.seed))
                         (curve-changed record callbacks))
          (= key 31) (do (set record.seed (curve.curve-generate record.model :exponential record.seed))
                         (curve-changed record callbacks))
          (= key 32) (do (set record.seed (curve.curve-generate record.model :sine record.seed))
                         (curve-changed record callbacks))
          (= key 33) (do (set record.grid? (not record.grid?)) (curve-changed record callbacks))
          (= key KEY-DELETE)
          (when point
            (table.remove record.model.points record.model.selected)
            (set record.model.selected (math.min record.model.selected (length record.model.points)))
            (curve-changed record callbacks))
          (= key KEY-HOME) (do (set record.model.selected 1) (draw-curve record))
          (= key KEY-END) (do (set record.model.selected (length record.model.points)) (draw-curve record))
          (and point (or (= key KEY-LEFT) (= key KEY-RIGHT) (= key KEY-UP) (= key KEY-DOWN)))
          (let [step (if (shift?) 0.1 0.01)
                step-x (if (= key KEY-LEFT) (- step) (if (= key KEY-RIGHT) step 0))
                step-y (if (= key KEY-DOWN) (- step) (if (= key KEY-UP) step 0))]
            (curve.curve-move record.model record.model.selected (+ point.x step-x) (+ point.y step-y))
            (curve-changed record callbacks))
          nil)))
    nil)
  record)

(fn curve-widget [options]
  "Kurveneditor: normalisierte Kurve, Punkte ziehen, Werkzeuge Linear/Exponentiell/Sinus, Raster. options:
  :parent :rect :points :mode (:line/:steps/:curves) :grid :on-change :enabled."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 320 180]))
        prefix (form.next-prefix :kurve)
        ids {}
        root-id (.. prefix ".root")
        panel-id (.. prefix ".buehne")
        canvas-id (.. prefix ".flaeche")
        frame-id (.. prefix ".rahmen")
        linear-id (.. prefix ".linear")
        exp-id (.. prefix ".exponent")
        sine-id (.. prefix ".sinus")
        grid-id (.. prefix ".raster")
        tool-y (+ y h (metrics.get :gap))
        ;; Werkzeugtexte als Kasten mit Textkind: Ein Textelement mit Rollenfläche beginnt seine Zeile am Rechteck
        ;; statt in dessen Mitte.
        tool (fn [id text tx]
               [:box {:id id :style :button :layout :stack
                      :rect [tx tool-y (metrics.get :curve-tool-width) (metrics.get :button-height)] :pointer {:hit true}}
                [:text {:id (.. id ".label") :text text :style :button :size (metrics.get :font-body) :padding 0
                        :align-x :center :align-y :center
                        :pointer {:ignore true}}]])
        tree [:free {:id root-id :rect [x y w h]}
              [:box {:id panel-id :style :panel :rect [x y w h] :pointer {:hit true}
                     :focusable true :takes-arrows true}]
              [:drawing {:id canvas-id :rect [x y w h] :pointer {:hit true}}]
              [:box {:id frame-id :style :entry :rect [x y w h] :hidden true :pointer {:ignore true}}]
              (tool linear-id (t :w.catalog.curve_linear) x)
              (tool exp-id (t :w.catalog.curve_exp) (+ x (metrics.get :curve-tool-step)))
              (tool sine-id (t :w.catalog.curve_sine) (+ x (* 2 (metrics.get :curve-tool-step))))
              (tool grid-id (t :w.catalog.curve_grid) (+ x (* 3 (metrics.get :curve-tool-step))))]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        record (form.store-record :curve prefix {:root root :panel (. ids panel-id) :canvas (. ids canvas-id)
                                                  :frame (. ids frame-id) :focus (. ids panel-id)
                                                  :linear (. ids linear-id) :exponential (. ids exp-id)
                                                  :sine (. ids sine-id) :grid-button (. ids grid-id)
                                                  :linear-label (. ids (.. linear-id ".label"))
                                                  :exponential-label (. ids (.. exp-id ".label"))
                                                  :sine-label (. ids (.. sine-id ".label"))
                                                  :grid-label (. ids (.. grid-id ".label"))
                                                  :elements {(. ids root-id) true (. ids panel-id) true
                                                             (. ids canvas-id) true (. ids frame-id) true
                                                             (. ids linear-id) true (. ids exp-id) true
                                                             (. ids sine-id) true (. ids grid-id) true}
                                                  :pointers {(. ids root-id) true (. ids panel-id) true
                                                             (. ids canvas-id) true}
                                                  :model (curve.curve-model (curve-points opts.points)
                                                                            (or opts.mode :line))
                                                  :grid? (not= opts.grid false) :dragging false :on-change opts.on-change
                                                  :seed 137 :draws 0})]
    (set record.enabled (not= opts.enabled false))
    (transparent record.frame)
    (draw-curve record)
    record))

;; --- Farbeingabe ---
;; Der Wähler ist vollständig HSV — die Fläche zeigt Sättigung × Wert, die Leiste den Farbton — und über einen
;; Umschalter auch RGB (drei Regler 0 bis 255). Palette, Hexfeld, Pipette und, wo vorhanden, Alpha gelten in beiden
;; Wegen. Fläche und Farbtonleiste sind Zeichnungen und werden nur bei Änderung neu aufgenommen.

(fn color-of-record [record]
  (copy-color record.state.value))

(fn show-color [record]
  "Zeigt die Farbe am Feld der Farbeingabe (Farbfeld und Hextext). Den Hextext im Wähler führt sync-popup."
  (let [color (color-of-record record)]
    (fill-color record.swatch color)
    (when (and record.field (engine.element? record.field))
      (let [popup record.popup
            focused (engine.focused-element)
            hex-focused (and popup popup.hex (= focused (. popup.hex :field)))]
        (when (not hex-focused)
          (engine.set-element-text record.field (model.color-text color)))))))

(fn current-hsv [popup]
  "(values h s v) im Bereich 0 bis 1. Solange die Farbe von diesem Wähler selbst stammt, bleiben Farbton und Sättigung
  auch bei Grau und Schwarz erhalten (sonst spränge der Farbton beim Ziehen von S oder V auf 0); eine fremde Änderung
  (Hex, RGB, Pipette, Palette) liest den Stand neu aus der Farbe."
  (let [color (color-of-record popup.record)
        saved popup.hsv-color]
    (if (and popup.hsv saved (= (. saved 1) (. color 1)) (= (. saved 2) (. color 2)) (= (. saved 3) (. color 3)))
        (values (. popup.hsv 1) (. popup.hsv 2) (. popup.hsv 3))
        (let [(h s v) (model.hsv-of color)]
          (set popup.hsv [h s v])
          (set popup.hsv-color (copy-color color))
          (values h s v)))))

(fn same-rect4? [saved x y w h]
  (and saved (= (. saved 1) x) (= (. saved 2) y) (= (. saved 3) w) (= (. saved 4) h)))

(fn draw-marker [drawing x y]
  "Kreismarke: dunkler Ring außen, heller innen; auf jeder Farbe zu sehen."
  (engine.set-drawing-radius drawing 5.5 5.5 5.5 5.5)
  (engine.set-drawing-color drawing 0 0 0 0)
  (engine.set-drawing-border drawing 1 0 0 0 0.6)
  (engine.drawing-rect drawing (- x 5.5) (- y 5.5) 11 11)
  (engine.set-drawing-radius drawing 4.5 4.5 4.5 4.5)
  (engine.set-drawing-border drawing 2 1 1 1 1)
  (engine.drawing-rect drawing (- x 4.5) (- y 4.5) 9 9)
  (engine.set-drawing-radius drawing 0 0 0 0)
  (engine.set-drawing-border drawing 0 0 0 0 0))

(fn draw-plane [popup]
  "Malt die Fläche (Sättigung waagerecht, Wert senkrecht) für den jetzigen Farbton samt Marke; nur bei geändertem
  Farbton, Sättigung, Wert oder Rechteck."
  (when (and popup.plane (engine.element? popup.plane))
    (let [(hue sat value) (current-hsv popup)
          (x y w h) (rect-of popup.plane)]
      (when (or (not= popup.plane-hue hue) (not= popup.plane-sat sat) (not= popup.plane-value value)
                (not (same-rect4? popup.plane-rect x y w h)))
        (let [hue-changed (not= popup.plane-hue hue)
              drawing (drawing-of popup.plane)
              columns 24
              rows 16
              cell-w (/ w columns)
              cell-h (/ h rows)]
          (set popup.plane-hue hue)
          (set popup.plane-sat sat)
          (set popup.plane-value value)
          (set popup.plane-rect [x y w h])
          (engine.begin-drawing drawing)
          (for [row 0 (- rows 1)]
            (for [column 0 (- columns 1)]
              ;; Sättigung waagerecht, Wert senkrecht; der Farbton steht fest (Farbtonleiste daneben).
              (let [fill (model.color-of-hsv hue (/ (+ column 0.5) columns) (- 1 (/ (+ row 0.5) rows)) 1)]
                (emit-rect drawing (+ x (* column cell-w)) (+ y (* row cell-h)) (+ cell-w 0.5) (+ cell-h 0.5)
                           fill))))
          (draw-marker drawing (+ x (math.max 5.5 (math.min (- w 5.5) (* w sat))))
                       (+ y (math.max 5.5 (math.min (- h 5.5) (* h (- 1 value))))))
          (engine.end-drawing drawing)))))
  popup)

(fn draw-bar-mark [drawing x y w frac h]
  (let [mark-y (+ y (* h (model.clamp-unit frac)))]
    (emit-line drawing x (- mark-y 1) (+ x w) (- mark-y 1) 2 [0 0 0 1])
    (emit-line drawing x mark-y (+ x w) mark-y 2 [1 1 1 1])))

(fn draw-hue [popup]
  "Malt die Farbtonleiste (oben 0, unten 1) und den Markenstrich; nur bei geändertem Farbton oder Rechteck."
  (when (and popup.hue (engine.element? popup.hue))
    (let [(hue _sat _value) (current-hsv popup)
          (x y w h) (rect-of popup.hue)]
      (when (or (not= popup.hue-value hue) (not (same-rect4? popup.hue-rect x y w h)))
        (set popup.hue-value hue)
        (set popup.hue-rect [x y w h])
        (let [drawing (drawing-of popup.hue)
              cells 36
              cell-h (/ h cells)]
          (engine.begin-drawing drawing)
          (for [row 0 (- cells 1)]
            (emit-rect drawing x (+ y (* row cell-h)) w (+ cell-h 0.5)
                       (model.color-of-hsv (/ (+ row 0.5) cells) 1 1 1)))
          (draw-bar-mark drawing x y w hue h)
          (engine.end-drawing drawing)))))
  popup)

(fn draw-alpha [popup]
  "Malt die Alphaleiste (oben deckend, unten durchsichtig) über einem Schachbrett; nur bei geänderter Farbe, Alpha
  oder Rechteck."
  (when (and popup.alpha-bar (engine.element? popup.alpha-bar))
    (let [color (color-of-record popup.record)
          (x y w h) (rect-of popup.alpha-bar)
          alpha (or (. color 4) 1)
          key [(. color 1) (. color 2) (. color 3) alpha]]
      (when (or (not popup.alpha-key) (not= (. popup.alpha-key 1) (. key 1)) (not= (. popup.alpha-key 2) (. key 2))
                (not= (. popup.alpha-key 3) (. key 3)) (not= (. popup.alpha-key 4) alpha)
                (not (same-rect4? popup.alpha-rect x y w h)))
        (set popup.alpha-key key)
        (set popup.alpha-rect [x y w h])
        (let [drawing (drawing-of popup.alpha-bar)
              cells 24
              cell-h (/ h cells)]
          (engine.begin-drawing drawing)
          (for [row 0 (- cells 1)]
            (let [fade (- 1 (/ (+ row 0.5) cells))
                  cy (+ y (* row cell-h))
                  half (/ w 2)
                  dark? (= 0 (% row 2))]
              ;; Schachbrett: zwei Spalten, versetzt; darüber die Farbe mit ihrer Deckkraft an dieser Stelle.
              (emit-rect drawing x cy half (+ cell-h 0.5) (if dark? [0.02 0.02 0.02 1] [0.06 0.06 0.06 1]))
              (emit-rect drawing (+ x half) cy half (+ cell-h 0.5) (if dark? [0.06 0.06 0.06 1] [0.02 0.02 0.02 1]))
              (emit-rect drawing x cy w (+ cell-h 0.5) [(. color 1) (. color 2) (. color 3) fade])))
          (draw-bar-mark drawing x y w (- 1 alpha) h)
          (engine.end-drawing drawing)))))
  popup)

(fn rgb-values [color]
  "(values r g b) als ganze Zahlen 0 bis 255."
  (model.bytes-of color))

(fn row-value [popup id]
  "Ganze Zahl der Zeile id aus dem Stand des Wählers: H 0 bis 360, S, V und A 0 bis 100, R, G, B 0 bis 255."
  (let [color (color-of-record popup.record)
        (h s v) (current-hsv popup)
        (r g b) (rgb-values color)]
    (if (= id :h) (math.floor (+ 0.5 (* 360 h)))
        (= id :s) (math.floor (+ 0.5 (* 100 s)))
        (= id :v) (math.floor (+ 0.5 (* 100 v)))
        (= id :r) r
        (= id :g) g
        (= id :b) b
        (math.floor (+ 0.5 (* 100 (or (. color 4) 1)))))))

(fn fill-swatch [id color]
  (when (and id (engine.element? id))
    (fill-color id [(. color 1) (. color 2) (. color 3) 1])))

(fn sync-rows [popup]
  "Zahl und Regler jeder Zeile auf den Stand bringen; ein Zahlfeld mit Fokus (es wird gerade getippt) bleibt stehen."
  (let [focused (engine.focused-element)]
    (each [_ row (ipairs (or popup.rows []))]
      (when (and row.slider (engine.element? row.slider.root))
        (let [value (row-value popup row.id)]
          (form.set-slider row.slider value {})
          (when (and (not= focused row.number.field) (not= row.number.state.value value))
            (form.set-number row.number value {}))))))
  popup)

(local GRADIENT-CELLS 32)

(fn gradient-color [popup id fraction]
  "Farbe des Verlaufs in der Spur der Zeile id an der Stelle fraction (0 links, 1 rechts), linear: H der volle
  Farbkreis (Sättigung und Wert voll), S und V vom jetzigen Stand aus, R, G, B mit den beiden anderen Kanälen fest
  (wie Godot)."
  (let [color (color-of-record popup.record)
        (h s v) (current-hsv popup)]
    (if (= id :h) (model.color-of-hsv fraction 1 1 1)
        (= id :s) (model.color-of-hsv h fraction v 1)
        (= id :v) (model.color-of-hsv h s fraction 1)
        (let [(r g b) (rgb-values color)
              byte (math.floor (+ 0.5 (* 255 fraction)))
              (lr lg lb) (model.linear-from-bytes (if (= id :r) byte r) (if (= id :g) byte g) (if (= id :b) byte b) 255)]
          [lr lg lb 1]))))

(fn gradient-inputs [popup id]
  "Die zwei Zahlen, von denen der Verlauf der Zeile id abhängt (der eigene Kanal nicht): S an Farbton und Wert, V an
  Farbton und Sättigung, R an G und B usw.; H an nichts (0 0). Ohne Tabelle."
  (if (= id :h) (values 0 0)
      (or (= id :s) (= id :v))
      (let [(h s v) (current-hsv popup)]
        (if (= id :s) (values h v) (values h s)))
      (let [(r g b) (rgb-values (color-of-record popup.record))]
        (if (= id :r) (values g b) (= id :g) (values r b) (values r g)))))

(fn draw-gradients [popup]
  "Malt den Verlauf in die Spur jedes Reglers (zeigt, wohin er führt); nur wenn sich die Werte,
  von denen er abhängt, oder Rechteck und Sichtbarkeit ändern (Zahlen je Zeile wie draw-hue, ohne Tabelle oder Text
  je Bild). Ohne :track-gradients gibt es keine Verläufe."
  (each [_ row (ipairs (or popup.rows []))]
    (when (and row.gradient (engine.element? row.gradient))
      (if (engine.element-hidden? row.gradient)
          (set row.gradient-w nil)
          (let [(a b) (gradient-inputs popup row.id)
                (x y w h) (rect-of row.gradient)]
            (when (or (not= a row.gradient-a) (not= b row.gradient-b) (not= x row.gradient-x) (not= y row.gradient-y)
                      (not= w row.gradient-w) (not= h row.gradient-h))
              (set row.gradient-a a) (set row.gradient-b b) (set row.gradient-x x) (set row.gradient-y y)
              (set row.gradient-w w) (set row.gradient-h h)
              (let [drawing (drawing-of row.gradient)
                    cell-w (/ w GRADIENT-CELLS)]
                (engine.begin-drawing drawing)
                (for [cell 0 (- GRADIENT-CELLS 1)]
                  (emit-rect drawing (+ x (* cell cell-w)) y (+ cell-w 0.5) h
                             (gradient-color popup row.id (/ (+ cell 0.5) GRADIENT-CELLS))))
                (engine.end-drawing drawing)))))))
  popup)

(fn sync-popup [popup callbacks]
  "Führt Flächen, Regler, Zahlen und Texte des Wählers nach; still, ohne Rückruf."
  (let [record popup.record
        color (color-of-record record)]
    (draw-plane popup)
    (draw-hue popup)
    (draw-alpha popup)
    (sync-rows popup)
    (draw-gradients popup)
    (fill-swatch popup.new-swatch color)
    (when (and popup.hex (engine.element? (. popup.hex :field)))
      (when (not= (engine.focused-element) (. popup.hex :field))
        (engine.set-element-text (. popup.hex :field) (model.color-text color)))))
  popup)

(fn set-color [record value callbacks notify]
  (set record.state.value (copy-color value))
  (show-color record)
  (when (and record.popup record.popup.open)
    (sync-popup record.popup callbacks))
  (when (and notify callbacks)
    (let [callback (and record.on-change (. callbacks record.on-change))]
      (when callback (callback record (color-of-record record)))))
  record)

(fn set-hsv [popup h s v callbacks]
  "Setzt die Farbe aus h, s, v (0 bis 1) und merkt den Stand, damit Grau seinen Farbton behält."
  (let [record popup.record
        color (model.color-of-hsv h s v (or (. record.state.value 4) 1))]
    (set popup.hsv [h s v])
    (set popup.hsv-color (copy-color color))
    (set-color record color callbacks true)))

(fn same-color-bytes? [a b]
  "Ob zwei lineare Farben dieselbe 8-Bit-Farbe sind. Das Hexfeld trägt nur 8 Bit je Kanal; „#0D1930“ auf einen
  Wert 0.004,0.01,0.03 ist damit keine Änderung."
  (let [(ar ag ab _) (model.bytes-of a)
        (br bg bb _) (model.bytes-of b)]
    (and (= ar br) (= ag bg) (= ab bb))))

(fn color-hex [record callbacks]
  "Eingabe im Hexfeld: eine andere Farbe wird ein Schritt (Rückruf), dieselbe 8-Bit-Farbe schreibt der Geschichte
  keinen Schritt und keinen verfeinerten Wert; unlesbar stellt den gespeicherten Stand wieder her."
  (let [text (or (engine.element-text record.field) "")
        alpha (or (. record.state.value 4) 1)
        parsed (model.color-of-hex text alpha)]
    (if parsed
        (if (same-color-bytes? (color-of-record record) parsed)
            (engine.set-element-text record.field (model.color-text (color-of-record record)))
            (do
              (set-color record parsed callbacks true)
              (engine.set-element-text record.field (model.color-text (color-of-record record)))
              (set record.saved (color-of-record record))))
        (show-color record))))

(fn map-by-element [record ids]
  (let [store (form.store)]
    (each [_ id (ipairs ids)]
      (when id (tset (. store :by-element) id record)))))

;; --- Pipette ---
;; Ein Klick nimmt die Farbe eines Bildpunkts im Editorfenster. Gelesen wird das fertige Bild über den vorhandenen
;; Weg der Bildschirmfotos (screenshot + image-pixel): Das Bild zeigt Szene, Nachbearbeitung und Oberfläche genau so,
;; wie das Fenster es zeigt; ein zweiter Zeichenweg entsteht nicht. Das Foto entsteht nach dem Bild des Schritts,
;; deshalb liest der nächste Schritt den Bildpunkt. Während des Aufnehmens liegt eine unsichtbare, modale Fläche über
;; dem Fenster: Sie nimmt den Klick und Escape, zeigt aber selbst nichts (das Foto bleibt das Fensterbild).

(fn remove-pick [record]
  (let [pick record.pick]
    (when pick
      (when (and pick.root (engine.element? pick.root)) (engine.remove-element pick.root))
      (when pick.name (widgets.remove-root pick.name))
      (set record.pick nil)))
  record)

(fn cancel-pick [record popup]
  (remove-pick record)
  (when (and popup popup.entry popup.entry.panel (engine.element? popup.entry.panel))
    (engine.focus-element popup.entry.panel))
  record)

(fn pick-watch [entry callbacks]
  "Wächter der Aufnahmefläche: linker Druck nimmt auf, Escape bricht ab."
  (let [record entry.pick-record
        popup entry.pick-popup]
    (when (and record popup)
      (for [index 1 (engine.ui-event-count) &until (not record.pick)]
        (let [(kind target _related button x y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
          (when (= target entry.pick-element)
            (if (and (= kind :key) (= key KEY-ESCAPE))
                (cancel-pick record popup)
                (when (and (= kind :press) (= button 1))
                  (let [pick record.pick]
                    (set pick.x x) (set pick.y y)
                    (set pick.queued (engine.raw.engine_step_number))
                    (engine.screenshot (pipette-name))
                    ;; Die Aufnahmefläche verschwindet sofort; sie ist unsichtbar, das Foto ist das Fensterbild.
                    (when (and pick.root (engine.element? pick.root)) (engine.remove-element pick.root))
                    (when pick.name (widgets.remove-root pick.name))
                    (when (and popup.entry popup.entry.panel (engine.element? popup.entry.panel))
                      (engine.focus-element popup.entry.panel))))))))))
  entry)

(widgets.set-watch :pick pick-watch)

(fn start-pick [record popup]
  (remove-pick record)
  (let [area (or record.area [1280 720])
        name (.. record.prefix ".pipette")
        root-id (.. name ".wurzel")
        field-id (.. name ".flaeche")
        (root ids routes) (ui.build [:free {:id root-id :owner :window :layer 7
                                             :rect [0 0 (. area 1) (. area 2)]
                                             :units (engine.ui-units)}
                                       [:box {:id field-id :rect [0 0 (. area 1) (. area 2)]
                                              :pointer {:modal true :hit true :cursor :pointer} :focusable true}]])]
    (when root
      ;; Ein Kasten ohne Stil malt sich weiß: Ohne diese Zeile deckte die „unsichtbare“ Fläche das ganze Fenster mit
      ;; einem weißen Bild zu.
      (transparent (. ids field-id))
      (widgets.add-root name root routes {:watches [:pick]})
      (let [entry (widgets.root-of name)]
        (set entry.pick-record record)
        (set entry.pick-popup popup)
        (set entry.pick-element (. ids field-id))
        (set record.pick {:root root :name name :element (. ids field-id) :x 0 :y 0
                          :queued nil})
        (engine.focus-element (. ids field-id)))))
  record)

(fn advance-pick [record callbacks step]
  (let [pick record.pick]
    (when pick
      (if (and pick.queued (< pick.queued step))
          (do
            (let [area (or record.area [1280 720])
                  (r g b _a) (engine.image-pixel (pipette-name)
                                                 (/ pick.x (math.max 1 (. area 1)))
                                                 (/ pick.y (math.max 1 (. area 2))))]
              (when (and r (>= r 0))
                (let [(lr lg lb _la) (model.linear-from-bytes r g b 255)]
                  (set-color record [lr lg lb (or (. record.state.value 4) 1)] callbacks true))))
            (set record.pick nil))
          ;; Ein geschlossener Wähler beendet auch eine wartende Aufnahme.
          (when (not (and record.popup record.popup.open)) (remove-pick record)))))
  record)

;; --- Wähler aufbauen ---
;; Aufbau (von oben): Fläche mit Farbtonleiste (und Alphaleiste), Umschalter HSV/RGB mit der Pipette als Symbol,
;; Zahlenzeilen (Beschriftung, Regler, Eingabefeld), Hex mit Vorher/Nachher, zuletzt benutzte Farben, Palette, OK und
;; Abbrechen. Alle Werte hängen an derselben Farbe und stehen in beiden Ansichten gleich.

(local ROWS
  [{:id :h :label "H" :mode :hsv :slot 1 :max 360}
   {:id :s :label "S" :mode :hsv :slot 2 :max 100}
   {:id :v :label "V" :mode :hsv :slot 3 :max 100}
   {:id :r :label "R" :mode :rgb :slot 1 :max 255}
   {:id :g :label "G" :mode :rgb :slot 2 :max 255}
   {:id :b :label "B" :mode :rgb :slot 3 :max 255}
   {:id :a :label "A" :mode :both :slot 4 :max 100}])

(local RECENT-MAX 12)

(fn recent-colors []
  "Zuletzt bestätigte Farben (neueste zuerst), in engine.state: überleben F5 und gelten für alle Wähler."
  (when (not engine.state.ui-color-recent) (set engine.state.ui-color-recent []))
  engine.state.ui-color-recent)

(fn remember-recent [color]
  (let [list (recent-colors)
        (r g b) (model.bytes-of color)]
    (for [index (length list) 1 -1]
      (let [(r2 g2 b2) (model.bytes-of (. list index))]
        (when (and (= r r2) (= g g2) (= b b2)) (table.remove list index))))
    (table.insert list 1 [(. color 1) (. color 2) (. color 3) 1])
    (while (> (length list) RECENT-MAX) (table.remove list))))

(fn picker-layout [alpha?]
  "Maße des Wählers (Bildpunkte im Panel): Spalte, Zeilen, Fläche, Leisten und Gesamtgröße."
  (let [inset 12
        label-w 14
        slider-w (math.min 160 (metrics.get :slider-max-width))
        number-w 56
        gap 6
        content-w (+ label-w 4 slider-w gap number-w)
        field-h (metrics.get :field-height)
        pitch (+ field-h 2)
        bar-w 16
        bar-gap 8
        plane-w (- content-w (* (+ bar-w bar-gap) (if alpha? 2 1)))
        plane-h 120
        mode-y (+ inset plane-h 8)
        mode-h 22
        rows-y (+ mode-y mode-h 8)
        row-count (if alpha? 4 3)
        hex-y (+ rows-y (* row-count pitch) 4)
        recent-y (+ hex-y field-h 10)
        palette-y (+ recent-y 18)
        button-h (metrics.get :button-height)
        buttons-y (+ palette-y 14 12)]
    {: inset : label-w : slider-w : number-w : gap : content-w : field-h : pitch : bar-w : bar-gap : plane-w : plane-h
     : mode-y : mode-h : rows-y : hex-y : recent-y : palette-y : buttons-y : button-h
     :width (+ content-w (* 2 inset)) :height (+ buttons-y button-h inset)}))

(fn set-mode [popup mode]
  "Schaltet die Zahlenzeilen zwischen HSV (H, S, V) und RGB (R, G, B); Fläche und Leisten bleiben stehen."
  (set popup.mode mode)
  (set engine.state.ui-color-mode mode)
  (each [_ row (ipairs (or popup.rows []))]
    (let [hidden (not (or (= row.mode :both) (= row.mode mode)))]
      (when (engine.element? row.slider.root) (engine.set-element-hidden row.slider.root hidden))
      (when (engine.element? row.number.root) (engine.set-element-hidden row.number.root hidden))
      (when (and row.gradient (engine.element? row.gradient)) (engine.set-element-hidden row.gradient hidden))
      (let [label (. popup.ids row.label-id)]
        (when (and label (engine.element? label)) (engine.set-element-hidden label hidden)))))
  (when (and popup.mode-hsv (engine.element? popup.mode-hsv.root))
    (basic.set-selected popup.mode-hsv (= mode :hsv)))
  (when (and popup.mode-rgb (engine.element? popup.mode-rgb.root))
    (basic.set-selected popup.mode-rgb (= mode :rgb)))
  popup)

(fn row-changed [popup id value callbacks]
  "Eine Zahl oder ein Regler einer Zeile hat sich geändert: Farbe nach ihr setzen."
  (let [record popup.record
        color (color-of-record record)
        (h s v) (current-hsv popup)]
    (if (= id :h) (set-hsv popup (/ value 360) s v callbacks)
        (= id :s) (set-hsv popup h (/ value 100) v callbacks)
        (= id :v) (set-hsv popup h s (/ value 100) callbacks)
        (= id :a) (set-color record [(. color 1) (. color 2) (. color 3) (model.clamp-unit (/ value 100))]
                             callbacks true)
        (let [(r g b) (rgb-values color)
              channels {:r r :g g :b b}]
          (tset channels id (math.floor (+ 0.5 value)))
          (let [(lr lg lb _la) (model.linear-from-bytes channels.r channels.g channels.b 255)]
            (set-color record [lr lg lb (or (. color 4) 1)] callbacks true))))))

(fn color-popup-callbacks [record popup callbacks entry]
  (let [prefix entry.name
        hex-name (.. prefix ".hex")]
    (tset callbacks hex-name
          (fn [_record text]
            (let [alpha (or (. record.state.value 4) 1)
                  parsed (model.color-of-hex text alpha)]
              (if parsed
                  (if (same-color-bytes? (color-of-record record) parsed)
                      (when (and popup.hex (engine.element? popup.hex.field))
                        (engine.set-element-text popup.hex.field (model.color-text (color-of-record record))))
                      (set-color record parsed callbacks true))
                  (when (and popup.hex (engine.element? popup.hex.field))
                    (engine.set-element-text popup.hex.field
                                             (model.color-text (color-of-record record))))))))
    (each [_ row (ipairs ROWS)]
      (let [handler (fn [_widget value] (row-changed popup row.id value callbacks))]
        (tset callbacks (.. prefix ".s-" (tostring row.id)) handler)
        (tset callbacks (.. prefix ".n-" (tostring row.id)) handler)))
    popup))

(fn build-color-controls [record popup callbacks entry]
  "Baut Fläche, Leisten, Umschalter, Pipette, Zahlenzeilen, Hex, Vergleich, Farbmuster und Knöpfe im Panel."
  (let [(px py pw ph) (rect-of entry.panel)
        L (picker-layout popup.alpha)
        ids entry.ids
        prefix entry.name
        panel entry.panel
        body (metrics.get :font-body)
        x0 (+ px L.inset)
        plane-id (.. prefix ".flaeche")
        hue-id (.. prefix ".farbton")
        alpha-id (.. prefix ".alphaleiste")
        ok-id (.. prefix ".ok")
        cancel-id (.. prefix ".abbrechen")
        old-id (.. prefix ".vorher")
        new-id (.. prefix ".nachher")
        swatches []
        rows []
        tree [:free {:id (.. prefix ".inhalt") :rect [px py 1 1]}
              [:drawing {:id plane-id :rect [x0 (+ py L.inset) L.plane-w L.plane-h] :pointer {:hit true}}]
              [:drawing {:id hue-id :rect [(+ x0 L.plane-w L.bar-gap) (+ py L.inset) L.bar-w L.plane-h]
                         :pointer {:hit true}}]
              [:free {:id (.. prefix ".hex-label") :layout :stack :rect [x0 (+ py L.hex-y) 30 L.field-h]}
               [:text {:id (.. prefix ".hex-text") :text "Hex" :style :dim :size body :align-y :center
                       :pointer {:ignore true}}]]
              [:box {:id old-id :style :card :rect [(- (+ x0 L.content-w) 68) (+ py L.hex-y 1) 34 (- L.field-h 2)]
                     :pointer {:hit true}}]
              [:box {:id new-id :style :card :rect [(- (+ x0 L.content-w) 34) (+ py L.hex-y 1) 34 (- L.field-h 2)]
                     :pointer {:hit true}}]]]
    (when popup.alpha
      (table.insert tree [:drawing {:id alpha-id
                                    :rect [(+ x0 L.plane-w L.bar-gap L.bar-w L.bar-gap) (+ py L.inset) L.bar-w L.plane-h]
                                    :pointer {:hit true}}]))
    ;; Farbmuster: erst die zuletzt bestätigten Farben (leere Plätze bleiben dunkel), dann die feste Palette.
    (let [recent (recent-colors)]
      (for [index 1 RECENT-MAX]
        (let [id (.. prefix ".zuletzt" index)
              color (. recent index)]
          (table.insert tree [:box {:id id :style (if color :card :entry)
                                    :rect [(+ x0 (* (- index 1) 20)) (+ py L.recent-y) 18 14]
                                    :pointer (if color {:hit true} {:ignore true})}])
          (when color (table.insert swatches {:id id :color color}))))
      (each [index color (ipairs PALETTE)]
        (let [id (.. prefix ".farbe" index)]
          (table.insert tree [:box {:id id :style :card :rect [(+ x0 (* (- index 1) 20)) (+ py L.palette-y) 18 14]
                                    :pointer {:hit true}}])
          (table.insert swatches {:id id :color color}))))
    ;; Beschriftungen der Zeilen (je Wähler eigene Zeilentabellen)
    (each [_ spec (ipairs ROWS)]
      (when (or popup.alpha (not= spec.id :a))
        (let [row {:id spec.id :label spec.label :mode spec.mode :slot spec.slot :max spec.max
                   :label-id (.. prefix ".zeile-" (tostring spec.id))
                   :gradient-id (and record.track-gradients (not= spec.id :a)
                                     (.. prefix ".gradient-" (tostring spec.id)))}]
          (table.insert rows row)
          ;; Der Verlauf liegt als Zeichnung unter dem Regler (vor ihm gebaut, also darunter);
          ;; so hoch wie die Spur plus 2 dp, damit die Farben neben dem Griff lesbar bleiben.
          (when row.gradient-id
            (let [slider-h (metrics.get :slider-height)
                  gh (math.min slider-h (+ (metrics.get :slider-track) 2))
                  gy (+ py L.rows-y (* (- row.slot 1) L.pitch) (/ (- L.field-h gh) 2))]
              (table.insert tree [:drawing {:id row.gradient-id :rect [(+ x0 L.label-w 4) gy L.slider-w gh]
                                            :pointer {:ignore true}}])))
          (table.insert tree [:free {:id row.label-id :layout :stack
                                     :rect [x0 (+ py L.rows-y (* (- row.slot 1) L.pitch)) L.label-w L.field-h]}
                              [:text {:id (.. row.label-id ".text") :text row.label :style :dim :size body
                                      :align-y :center :pointer {:ignore true}}]]))))
    (ui.build-under tree {:parent panel :ids ids :routes (form.routes-under panel)})
    ;; :id ist der Name im Baum, :element das Element: Treffer, Zuordnung und Abräumen vergleichen das Element (mit
    ;; dem Namen täte ein Klick auf die Palette nichts).
    (each [_ swatch (ipairs swatches)]
      (set swatch.element (. ids swatch.id))
      (fill-color swatch.element swatch.color)
      (tset (. (form.store) :by-element) swatch.element record))
    (fill-swatch (. ids old-id) popup.previous)
    (set popup.old-swatch (. ids old-id))
    (set popup.new-swatch (. ids new-id))
    (map-by-element record [(. ids plane-id) (. ids hue-id) (. ids old-id) (. ids new-id)
                            (and popup.alpha (. ids alpha-id))])
    ;; Umschalter (klein, aneinander) und Pipette (nur Symbol): Knöpfe der Grundelemente, hier vom Farbwähler
    ;; geführt (die Popup-Wurzel trägt keinen :basic-Wächter); der Druck setzt Fokus und Auswahl selbst.
    (let [mode-w 38
          hsv (basic.button {:parent panel :rect [x0 (+ py L.mode-y) mode-w L.mode-h] :text "HSV" :on-click nil})
          rgb (basic.button {:parent panel :rect [(+ x0 mode-w 2) (+ py L.mode-y) mode-w L.mode-h]
                             :text "RGB" :on-click nil})
          pipette (basic.button {:parent panel
                                 :rect [(- (+ x0 L.content-w) 30) (+ py L.mode-y) 30 L.mode-h]
                                 :text "" :symbol "pipette" :symbol-size (metrics.get :icon-size) :on-click nil})]
      (set popup.mode-hsv hsv)
      (set popup.mode-rgb rgb)
      (set popup.pipette pipette)
      (basic.hint pipette (t :w.form_value.pipette_hint) {:header (t :w.form_value.pipette_title)})
      (map-by-element record [(. hsv :root) (. rgb :root) (. pipette :root)]))
    ;; Zahlenzeilen: Regler und Eingabefeld je Größe; beide führen sich über den Formularwächter selbst.
    (each [_ row (ipairs rows)]
      (let [y (+ py L.rows-y (* (- row.slot 1) L.pitch))
            slider-h (metrics.get :slider-height)
            slider (form.slider {:parent panel
                                 :rect [(+ x0 L.label-w 4) (+ y (/ (- L.field-h slider-h) 2)) L.slider-w slider-h]
                                 :value 0 :min 0 :max row.max :step 1
                                 :on-change (.. prefix ".s-" (tostring row.id))
                                 :font (widgets-theme.sans-font) :size body})
            number (form.number {:parent panel
                                 :rect [(+ x0 L.label-w 4 L.slider-w L.gap) y L.number-w L.field-h]
                                 :value 0 :min 0 :max row.max :step 1 :codec number-codec.integer-codec
                                 ;; Zahlenfelder wie Godot nur, wenn der Aufrufer sie nennt (:number-arrows, der
                                 ;; Editor): ▴▾ wie Godots Farbwähler, keine Leiste (der Regler daneben zeigt den
                                 ;; Anteil).
                                 :arrows record.number-arrows
                                 :on-change (.. prefix ".n-" (tostring row.id))
                                 :font (widgets-theme.sans-font) :size body})]
        (set row.slider slider)
        (set row.number number)
        ;; Mit Verlauf tragen Spur und Füllung keine Fläche (der Treffer der Spur bleibt); der Griff zeigt den Wert.
        (when row.gradient-id
          (set row.gradient (. ids row.gradient-id))
          (transparent slider.track)
          (transparent slider.fill))))
    (set popup.rows rows)
    (let [ok-w (* 4 body)
          cancel-w (* 8 body)
          buttons-y (+ py L.buttons-y)
          cancel-x (- (+ px pw) L.inset cancel-w)
          ok-x (- cancel-x L.gap ok-w)
          ok (basic.button {:parent panel :rect [ok-x buttons-y ok-w L.button-h] :text (t :w.common.ok) :on-click nil})
          cancel (basic.button {:parent panel :rect [cancel-x buttons-y cancel-w L.button-h]
                                :text (t :w.common.cancel) :on-click nil})
          ok-role (engine.style-role :button-primary)]
      (when ok-role
        (when (. ok :root) (engine.set-element-style (. ok :root) ok-role))
        (when (. ok :label) (engine.set-element-style (. ok :label) ok-role)))
      (tset ids ok-id (. ok :root))
      (tset ids cancel-id (. cancel :root))
      (set popup.ok (. ok :root))
      (set popup.cancel (. cancel :root))
      (map-by-element record [(. ok :root) (. cancel :root)]))
    (let [hex (form.text-field {:parent panel :rect [(+ x0 32) (+ py L.hex-y) 84 L.field-h]
                                :text (model.color-text (color-of-record record))
                                :max-length 9 :on-submit (.. prefix ".hex") :font (widgets-theme.sans-font) :size body})]
      (set popup.hex hex)
      (set popup.plane (. ids plane-id))
      (set popup.hue (. ids hue-id))
      (set popup.alpha-bar (and popup.alpha (. ids alpha-id)))
      (set popup.swatches swatches)
      (color-popup-callbacks record popup callbacks entry)
      (set-mode popup (or engine.state.ui-color-mode :hsv))
      (sync-popup popup callbacks)))
  popup)

(fn unmap-popup [popup]
  "Nimmt die Zuordnung Element → Eintrag der Teile des Wählers zurück (Farbmuster, Fläche, Leisten, Knöpfe): Sie
  wüchse sonst mit jedem Öffnen."
  (let [by-element (. (form.store) :by-element)]
    (each [_ swatch (ipairs (or popup.swatches []))] (when swatch.element (tset by-element swatch.element nil)))
    (each [_ id (ipairs [popup.plane popup.hue popup.alpha-bar popup.old-swatch popup.new-swatch popup.ok
                         popup.cancel])]
      (when id (tset by-element id nil)))
    (each [_ button (ipairs [popup.mode-hsv popup.mode-rgb popup.pipette])]
      (when (and button button.root) (tset by-element button.root nil)))))

(fn commit-edits [popup callbacks all]
  "Übernimmt getippte, noch nicht bestätigte Zahlen: von Zeilen, die den Fokus verloren haben (Tab, Klick daneben)
  oder, mit all, auch der Zeile mit Fokus (vor OK). Ein unveränderter Text bleibt ohne Wirkung; ein ungültiger wird
  vom Zahlenfeld auf den alten Wert zurückgesetzt."
  (let [focused (engine.focused-element)]
    (each [_ row (ipairs (or popup.rows []))]
      (let [field row.number.field
            was row.editing]
        (set row.editing (= focused field))
        (when (and (or all was) (or all (not= focused field)) (engine.element? field))
          (let [text (or (engine.element-text field) "")]
            (when (not= text (string.format "%.0f" row.number.state.value))
              (form.commit-number row.number callbacks))))))))

(fn finish-color [record popup callbacks restore]
  "Schließt den Wähler; restore stellt die Farbe vom Öffnen wieder her, sonst merkt er sie als zuletzt benutzt.
  Elemente und Wurzel werden entfernt."
  (when (and popup popup.open)
    (when (not restore) (commit-edits popup callbacks true))
    (set popup.open false)
    (remove-pick record)
    (unmap-popup popup)
    (set record.popup nil)
    (if restore
        (do (set record.drag-cancelled true)
            (set-color record popup.previous callbacks true))
        (remember-recent (color-of-record record)))
    (let [entry popup.entry]
      (set entry.on-close nil)
      (popups.close entry callbacks)
      (popups.remove entry)))
  record)

(fn anchor-shortcuts [element]
  "Die Kürzel der Wurzel, in der element liegt (Aktion → Rückrufname), oder nil. Der Wähler trägt sie an seinem Panel
  wie die Menüs der Leiste: Kürzel des Fensters wirken auch bei offenem Wähler (der Editor
  schließt den Wähler vorher wie OK, Strg+Z wie Abbrechen). Ohne Kürzel der Wurzel trägt das Panel keine."
  (var current element)
  (var top nil)
  (for [_ 1 64 &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  (let [entry (and top (widgets.entry-of-root top))
        entries (and entry entry.routes entry.routes.shortcuts (. entry.routes.shortcuts top))]
    (when (and entries (> (length entries) 0))
      (let [mapping {}]
        (each [_ pair (ipairs entries)] (tset mapping (. pair 1) (. pair 2)))
        mapping))))

(fn open-color [record callbacks]
  (let [previous (color-of-record record)
        alpha? (= record.alpha true)
        layout (picker-layout alpha?)
        entry (popups.open {:anchor record.swatch :area record.area
                            :size [layout.width layout.height] :content [] :panel-style :popup :panel-layout :free
                            :panel-shortcuts (anchor-shortcuts record.swatch)
                            :name (.. record.prefix ".waehler")
                            :on-close (fn [_root _kind]
                                        (when record.popup
                                          (set record.popup.open false)
                                          (remove-pick record)
                                          (unmap-popup record.popup)
                                          (set record.drag-cancelled true)
                                          (set-color record previous callbacks true)))})
        popup {:entry entry :record record :previous previous :open true :dragging nil
               :ids entry.ids :name entry.name :plane nil :hue nil :hex nil :ok nil :cancel nil
               :pipette nil :mode-hsv nil :mode-rgb nil :rows nil :alpha-bar nil :mode :hsv
               :alpha alpha? :hover-pipette false
               :swatches [] :hsv nil :hsv-color nil :plane-hue nil :plane-sat nil :plane-value nil :plane-rect nil
               :hue-value nil :hue-rect nil :alpha-key nil :alpha-rect nil}]
    (set record.popup popup)
    (build-color-controls record popup callbacks entry)
    entry))

(fn swatch-of [popup target]
  (var found nil)
  (each [_ item (ipairs (or popup.swatches [])) &until found]
    (when (and item.element (= item.element target)) (set found item)))
  found)

(fn plane-handle [popup kind target x y dx dy callbacks]
  (when (and (= target popup.plane) (or (= kind :press) (= kind :hold) (= kind :drag-move)))
    (let [(px py w h) (rect-of popup.plane)]
      (if (= kind :press)
          (let [(hue _sat _value) (current-hsv popup)]
            (set popup.dragging :plane)
            (set-hsv popup hue (model.clamp-unit (/ (- x px) (math.max 1 w)))
                     (model.clamp-unit (- 1 (/ (- y py) (math.max 1 h)))) callbacks))
          (when (= popup.dragging :plane)
            (let [(hue sat value) (current-hsv popup)]
              (set-hsv popup hue
                       (model.clamp-unit (+ sat (/ (or dx 0) (math.max 1 w))))
                       (model.clamp-unit (- value (/ (or dy 0) (math.max 1 h)))) callbacks))))))
  popup)

(fn bar-handle [popup bar kind y dy apply]
  "Gemeinsam für Farbton- und Alphaleiste: Druck setzt nach dem Ort, Ziehen rechnet mit dem Versatz."
  (let [(_px py _w h) (rect-of bar)]
    (if (= kind :press)
        (do (set popup.dragging bar)
            (apply (model.clamp-unit (/ (- y py) (math.max 1 h))) nil))
        (when (= popup.dragging bar)
          (apply nil (/ (or dy 0) (math.max 1 h))))))
  popup)

(fn hue-handle [popup kind target y dy callbacks]
  (when (and (= target popup.hue) (or (= kind :press) (= kind :hold) (= kind :drag-move)))
    (bar-handle popup popup.hue kind y dy
                (fn [absolute delta]
                  (let [(hue sat value) (current-hsv popup)]
                    (set-hsv popup (model.clamp-unit (or absolute (+ hue delta))) sat value callbacks)))))
  popup)

(fn alpha-handle [popup kind target y dy callbacks]
  (when (and popup.alpha-bar (= target popup.alpha-bar) (or (= kind :press) (= kind :hold) (= kind :drag-move)))
    (bar-handle popup popup.alpha-bar kind y dy
                (fn [absolute delta]
                  (let [color (color-of-record popup.record)
                        now (- 1 (or (. color 4) 1))]
                    (set-color popup.record [(. color 1) (. color 2) (. color 3)
                                             (- 1 (model.clamp-unit (or absolute (+ now delta))))]
                               callbacks true)))))
  popup)

(fn color-popup-handle [popup kind target button key dx dy callbacks x y]
  (cond
    (or (= kind :press) (= kind :hold) (= kind :drag-move))
    (cond
      ;; Die Knöpfe führen den Formularwächter nicht (die Popup-Wurzel trägt keinen :basic-Wächter); der Druck setzt
      ;; Fokus und Auswahl selbst.
      (= target popup.ok) (when (= kind :press)
                            (engine.focus-element popup.ok)
                            (finish-color popup.record popup callbacks false))
      (= target popup.cancel) (when (= kind :press)
                                (engine.focus-element popup.cancel)
                                (finish-color popup.record popup callbacks true))
      (= target (. popup.mode-hsv :root)) (when (= kind :press) (set-mode popup :hsv))
      (= target (. popup.mode-rgb :root)) (when (= kind :press) (set-mode popup :rgb))
      (= target (. popup.pipette :root)) (when (= kind :press)
                                           (basic.hide-hint popup.pipette)
                                           (start-pick popup.record popup))
      (= target popup.old-swatch) (when (= kind :press)
                                    (set-color popup.record popup.previous callbacks true))
      (swatch-of popup target)
      (when (= kind :press)
        (let [swatch (swatch-of popup target)
              alpha (or (. popup.record.state.value 4) 1)]
          (set-color popup.record [(. swatch.color 1) (. swatch.color 2) (. swatch.color 3) alpha]
                     callbacks true)))
      (= target popup.hue) (hue-handle popup kind target y dy callbacks)
      (and popup.alpha-bar (= target popup.alpha-bar)) (alpha-handle popup kind target y dy callbacks)
      :else (plane-handle popup kind target x y dx dy callbacks))
    (= kind :release) (set popup.dragging nil)
    (= kind :drag-end) (set popup.dragging nil)
    (= kind :key)
    (when (or (= key KEY-RETURN) (= key KEY-SPACE))
      (let [focused (engine.focused-element)]
        (cond
          (= focused popup.ok) (finish-color popup.record popup callbacks false)
          (= focused popup.cancel) (finish-color popup.record popup callbacks true)
          nil)))
    nil)
  popup)

(fn color-handle [record kind target button key dx dy callbacks _step x y]
  (let [popup record.popup]
    (cond
      (and popup popup.open
           (or (= target popup.ok) (= target popup.cancel) (= target popup.plane) (= target popup.hue)
               (and popup.alpha-bar (= target popup.alpha-bar))
               (= target popup.old-swatch) (= target popup.new-swatch)
               (and popup.mode-hsv (= target (. popup.mode-hsv :root)))
               (and popup.mode-rgb (= target (. popup.mode-rgb :root)))
               (and popup.pipette (= target (. popup.pipette :root)))
               (swatch-of popup target)))
      (color-popup-handle popup kind target button key dx dy callbacks x y)
      (= kind :press)
      (cond
        (= target record.swatch) (when (and (= button 1) record.enabled) (open-color record callbacks))
        (= button 1) (do
                       (when (not= (engine.focused-element) record.field)
                         (set record.saved (color-of-record record)))
                       (engine.focus-element record.field))
        nil)
      (= kind :key)
      (when (and (= (engine.focused-element) record.field) record.enabled)
        (cond
          (= key KEY-RETURN) (color-hex record callbacks)
          (= key KEY-ESCAPE) (do (set-color record record.saved callbacks true)
                                 (engine.set-element-text record.field (model.color-text record.saved)))
          nil))
      nil)
    record))

(fn color [options]
  "Farbeingabe: Farbfeld mit Hextext; ein Klick öffnet den Wähler (HSV-Fläche, Farbtonleiste, RGB-Weg, Palette,
  Hex, optional Alpha, Pipette). options: :parent :rect :value [r g b a] :on-change :enabled :area :alpha;
  :number-arrows gibt den Zahlenfeldern des Wählers eine Art (`:spin`, Zahlenfelder wie Godot; ohne Angabe ‹ ›);
  :track-gradients true malt in die Spur der Regler H, S, V, R, G, B den Verlauf ihrer Größe (Alpha
  bleibt neutral, ohne Angabe alle)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 180 (metrics.get :field-height)]))
        prefix (form.next-prefix :farbe)
        ids {}
        root-id (.. prefix ".root")
        swatch-id (.. prefix ".feld")
        field-id (.. prefix ".text")
        ;; Stapel wie Text- und Zahlenfeld: Farbfeld links, Hextext rechts davon, senkrecht mittig.
        tree [:free {:id root-id :rect [x y w h] :layout :stack}
              [:box {:id swatch-id :style :card :width h :height h :align-x :start :align-y :center
                     :pointer {:hit true}}]
              [:box {:id (.. prefix ".hintergrund") :style :entry :margin [(+ h 6) 0 0 0]
                     :pointer {:hit true}}]
              [:text {:id field-id :style :body :focusable true :takes-arrows true
                      :margin [(+ h 14) 0 0 0] :size (metrics.get :font-body) :align-y :center
                      :pointer {:hit true}
                      :text-edit {:max-length 9 :drag-select true
                                  :on-submit (.. prefix ".submit")}}]
              [:box {:id (.. prefix ".rahmen") :style :entry :margin [(+ h 6) 0 0 0] :hidden true
                     :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        value (copy-color (or opts.value [1 0 0 1]))
        record (form.store-record :color prefix {:root root :swatch (. ids swatch-id) :field (. ids field-id)
                                                  :background (. ids (.. prefix ".hintergrund"))
                                                  :frame (. ids (.. prefix ".rahmen"))
                                                  :elements {(. ids root-id) true (. ids swatch-id) true
                                                             (. ids field-id) true
                                                             (. ids (.. prefix ".hintergrund")) true
                                                             (. ids (.. prefix ".rahmen")) true}
                                                  :pointers {(. ids swatch-id) true (. ids field-id) true
                                                             (. ids (.. prefix ".hintergrund")) true}
                                                  :focus (. ids field-id)
                                                  :state {:value value} :saved (copy-color value)
                                                  :on-change opts.on-change
                                                  :area (or opts.area [1280 720]) :alpha (= opts.alpha true)
                                                  :number-arrows opts.number-arrows
                                                  :track-gradients (= opts.track-gradients true)
                                                  :popup nil :pick nil})]
    (set record.enabled (not= opts.enabled false))
    (engine.set-element-style-property record.frame 0 0 0 0 0)
    (set-color record value nil false)
    record))

;; --- Arbeit je Schritt ---

(fn inside-element? [element root]
  (var current element)
  (var found false)
  (for [_ 1 8 &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn track-hint [popup]
  "Der Hinweis der Pipette beginnt beim Überfahren (die Popup-Wurzel trägt keinen :basic-Wächter, der es täte)."
  (let [pipette popup.pipette]
    (when (and pipette (engine.element? pipette.root))
      (let [hovered (engine.hovered-element)
            over (and hovered (inside-element? hovered pipette.root) true)]
        (when (not= over popup.hover-pipette)
          (set popup.hover-pipette over)
          (if over (basic.show-hint pipette {:delay 30}) (basic.hide-hint pipette)))))))

(fn advance-values [records callbacks step]
  (let [store (form.store)]
    (for [index (length records) 1 -1]
      (let [record (. records index)]
        (if (not (engine.element? record.root))
            (do
              (table.remove records index)
              (each [id _ (pairs (or record.elements {}))] (tset (. store :by-element) id nil)))
            (case record.kind
              :xy (do
                    (focus-frame record)
                    (let [(x y w h) (rect-of record.root)]
                      (when (not (same-rect? record x y w h))
                        (note-rect record x y w h)
                        (draw-xy record))))
              :curve (do
                       (focus-frame record)
                       (let [(x y w h) (rect-of record.root)]
                         (when (not (same-rect? record x y w h))
                           (note-rect record x y w h)
                           (draw-curve record))))
              :color (do
                       (let [popup record.popup]
                         (when popup
                           (if (not popup.entry.open)
                               (do (popups.remove popup.entry)
                                   (remove-pick record)
                                   (unmap-popup popup)
                                   (set record.popup nil))
                               (do (commit-edits popup callbacks false) (sync-popup popup callbacks) (track-hint popup)))))
                       (advance-pick record callbacks step))
              _ nil)))))
  nil)

(fn color-submit [record callbacks]
  (color-hex record callbacks))

(form.add-submit :color color-submit)
(form.add-handler :xy xy-handle)
(form.add-handler :curve curve-handle)
(form.add-handler :color color-handle)
(form.add-advance advance-values)

;; Die Wert-Widgets stehen an derselben Tabelle wie die Felder (dieses Modul lädt nach ui_widgets_form).
(tset form :xy xy)
(tset form :curve curve-widget)
(tset form :color color)
(tset form :set-xy set-xy)
(tset form :set-color set-color)
(tset form :draw-curve draw-curve)
(tset form :open-color open-color)

{: xy : curve-widget : color : draw-curve : draw-xy : set-xy : set-color : open-color : finish-color
 : advance-values}
