;; Drehregler. Ein kleiner runder Regler (Vorgabe 20 × 20 dp) für Pan, Breite, Mischer und Effekte, wo ein Regler über
;; 100 dp nicht hinpasst. Wert mit Codec wie das Zahlenfeld und der Regler (Skalar, Gain, Pan, Bereich), Ziehen
;; senkrecht (nach oben mehr; Umschalter fein, Strg grob), Mausrad, Doppelklick setzt die Vorgabe zurück, beim Ziehen
;; zeigt ein Hinweis den Wert, der Bogen läuft vom Minimum oder von der Mitte (:center, etwa 0 beim Pan), Bindung an
;; Daten (:bind, ui_bind) und Widgetzeile `knob` in `.ui`.
;;
;;   (local knob (require :ui_widgets_form_knob))
;;   (local pan (knob.create {:parent root :rect [20 20 20 20] :value 0 :min -1 :max 1 :center 0 :default 0
;;                            :step 0.01 :codec (number-codec.pan-codec) :on-change "pan"}))
;;   (knob.set-value pan 0.25)                         ; still, ohne Rückruf
;;   ;; aus einer .ui-Datei:  knob #pan rect=20,20,20,20 value=0 min=-1 max=1
;;   (knob.adopt ids "pan" {:default 0 :center 0})     ; macht das gebaute Widget bedienbar (ids von ui_source.build)
;;
;; Körper ist ein Kasten der Rolle :button (Thema, Rand, Verlauf) mit Radius der halben Größe, darüber eine Zeichnung
;; mit Bahn, Bogen und Zeiger, nur bei Änderung neu aufgenommen. Ohne dieses Modul ändert sich kein Bild.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local actions (require :actions))
(local form (require :ui_widgets_form))
(local model (require :ui_widgets_form_model))
(local hint (require :ui_widgets_hint))
(local number-codec (require :number_codec))
(local widgets-theme (require :ui_widgets_theme))
(local bind (require :ui_bind))
(local {: t} (require :lang))


;; Fennel kennt kein cond; dieses Makro schreibt eine Bedingungsfolge als verschachteltes if (nur Übersetzung).
(macro cond [...]
  (let [forms [...]]
    (fn build [index]
      (if (> index (length forms))
          nil
          (if (= (- (length forms) index) 0)
              (. forms index)
              `(if ,(. forms index) ,(. forms (+ index 1)) ,(build (+ index 2))))))
    (build 1)))

(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local SIZE 20)
;; Zeichnung in dp: Bogen von 135° (unten links) über oben bis 45° (unten rechts), 270° im Uhrzeigersinn.
(local START-DEGREES 135)
(local SWEEP-DEGREES 270)
(local SEGMENT-DEGREES 9)
;; Ziehen: so viele Bildpunkte laufen über den ganzen Bereich (Umschalter fein ×0,1, Strg grob ×10).
(local DRAG-RANGE-PIXELS 120)

(fn shift? []
  (= 2 (bit.band (or (actions.modifiers) 0) 2)))

(fn ctrl? []
  (= 1 (bit.band (or (actions.modifiers) 0) 1)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rect-of [id] (engine.element-rect id))

(fn quantize [record value]
  (model.quantize value (or record.step 0) record.min record.max))

(fn value-text [record]
  (if record.codec
      (number-codec.print-number record.codec record.state.value)
      (let [text (string.format "%.3f" record.state.value)]
        (-> text (string.gsub "0+$" "") (string.gsub "%.$" "")))))

;; --- Zeichnen ---

(fn point-at [cx cy radius degrees]
  (let [angle (* degrees (/ math.pi 180))]
    (values (+ cx (* radius (math.cos angle))) (+ cy (* radius (math.sin angle))))))

(fn arc-lines [drawing cx cy radius from-degrees to-degrees width color]
  "Bogen als Folge von Strecken mit runden Enden (Zeichnungen kennen keine Kreisbögen)."
  (when (> (- to-degrees from-degrees) 0.01)
    (engine.set-drawing-color drawing (. color 1) (. color 2) (. color 3) (. color 4))
    (let [count (math.max 1 (math.ceil (/ (- to-degrees from-degrees) SEGMENT-DEGREES)))]
      (var (px py) (point-at cx cy radius from-degrees))
      (for [i 1 count]
        (let [degrees (+ from-degrees (* (- to-degrees from-degrees) (/ i count)))
              (qx qy) (point-at cx cy radius degrees)]
          (engine.drawing-line drawing px py qx qy width)
          (set px qx)
          (set py qy))))))

(fn colors-of [record]
  "Farben der Zeichnung: ausdrücklich über :colors {:track :arc :pointer}, sonst aus dem Thema."
  (let [theme (or (widgets-theme.text-colors) {})
        given (or record.colors {})
        dim (or theme.dim [0.5 0.5 0.5 1])
        text (or theme.text [0.9 0.9 0.9 1])
        ring (widgets-theme.ring-color)]
    {:track (or given.track [(. dim 1) (. dim 2) (. dim 3) 0.35])
     :arc (or given.arc ring)
     :pointer (or given.pointer text)}))

(fn draw [record]
  (let [(x y w h) (rect-of record.root)
        drawing (engine.element-visual record.arc)
        cx (+ x (/ w 2))
        cy (+ y (/ h 2))
        radius (- (/ (math.min w h) 2) 1)
        colors (colors-of record)
        (low high value-fraction) (model.knob-arc record.state.value record.min record.max record.center)
        at (fn [fraction] (+ START-DEGREES (* SWEEP-DEGREES fraction)))]
    (when drawing
      (engine.begin-drawing drawing)
      (arc-lines drawing cx cy radius START-DEGREES (+ START-DEGREES SWEEP-DEGREES) 2 colors.track)
      (when record.enabled
        (arc-lines drawing cx cy radius (at low) (at high) 2 colors.arc)
        ;; Zeiger vom Rand des Körpers nach innen
        (let [(ax ay) (point-at cx cy (* radius 0.62) (at value-fraction))
              (bx by) (point-at cx cy (* radius 0.25) (at value-fraction))]
          (engine.set-drawing-color drawing (. colors.pointer 1) (. colors.pointer 2) (. colors.pointer 3) 1)
          (engine.drawing-line drawing ax ay bx by 1.5)))
      (engine.end-drawing drawing))
    (set record.drawn-value record.state.value)
    (set record.drawn-enabled record.enabled)
    (set record.drawn-x x)
    (set record.drawn-y y)
    record))

(fn needs-draw? [record]
  (let [(x y _ _) (rect-of record.root)]
    (or (not= record.drawn-value record.state.value) (not= record.drawn-enabled record.enabled)
        (not= record.drawn-x x) (not= record.drawn-y y))))

;; --- Wert und Hinweis ---

(fn show-hint [record]
  "Hinweis mit dem Wert; er entsteht neu, wenn sich der Text ändert (die Maße des Hinweises werden beim Öffnen gemessen)."
  (let [text (value-text record)]
    (when (not= record.hint-text text)
      (when record.hint-entry (hint.close record.hint-entry) (set record.hint-entry nil))
      (set record.hint-text text)
      (set record.hint-entry (hint.open {:anchor record.root :text text :max-width 160})))))

(fn hide-hint [record]
  (when record.hint-entry
    (hint.close record.hint-entry)
    (set record.hint-entry nil))
  (set record.hint-text nil))

(fn call [record value callbacks]
  (let [name record.on-change
        callback (and name callbacks (. callbacks name))]
    (when callback (callback record value))))

(fn set-value [record value callbacks]
  "Setzt den Wert (geklemmt, gerastet), zeichnet bei Änderung neu und meldet sie: :on-change, bei Bindung die Quelle."
  (let [stepped (quantize record value)
        changed (not= stepped record.state.value)]
    (when changed
      (set record.state.value stepped)
      (draw record)
      (when record.dragging (show-hint record))
      (when (and record.bind callbacks)
        (bind.set-from-element record.bind stepped))
      (call record stepped callbacks))
    stepped))

(fn silent [record value]
  "Setzt den Wert still (Quelle → Widget): kein Rückruf, kein Schreiben."
  (set record.state.value (quantize record value))
  (draw record))

;; --- Ereignisse ---

(fn step-size [record]
  (or record.step (/ (- record.max record.min) 100)))

(fn begin-drag [record]
  (set record.dragging true)
  (set record.raw record.state.value)
  (when record.bind (bind.begin-group record.bind (t :w.editor.drag_value)))
  (show-hint record))

(fn end-drag [record]
  (when record.dragging
    (set record.dragging false)
    (when record.bind (bind.end-group record.bind))
    (hide-hint record)))

(fn handle [record kind target button key dx dy callbacks _step _x _y wheel-y]
  (cond
    (= kind :press)
    (when (and (= button 1) record.enabled)
      (engine.focus-element record.root)
      (begin-drag record))
    (= kind :double-click)
    (when (and (= button 1) record.enabled record.default)
      (set-value record record.default callbacks))
    (= kind :drag-move)
    (when (and record.dragging record.enabled (= button 1) (not= (or dy 0) 0))
      ;; Ziehen senkrecht: nach oben mehr. Der Rohwert nimmt auch Bruchteile auf, die das Raster sonst verschluckt.
      (let [factor (if (shift?) 0.1 (if (ctrl?) 10 1))]
        (set record.raw (model.knob-drag record.raw (/ dy (unit-scale)) (- record.max record.min) DRAG-RANGE-PIXELS
                                         factor record.min record.max))
        (set-value record record.raw callbacks)))
    (or (= kind :release) (= kind :drag-end) (= kind :cancel))
    (end-drag record)
    (= kind :wheel)
    (when (and record.enabled wheel-y (not= wheel-y 0))
      (set-value record (+ record.state.value (* wheel-y (step-size record) (if (shift?) 0.1 1))) callbacks))
    (= kind :key)
    (when (and record.enabled (= (engine.focused-element) record.root))
      (let [step (* (step-size record) (if (shift?) 0.1 1))]
        (cond
          (or (= key KEY-LEFT) (= key KEY-DOWN)) (set-value record (- record.state.value step) callbacks)
          (or (= key KEY-RIGHT) (= key KEY-UP)) (set-value record (+ record.state.value step) callbacks)
          (= key KEY-HOME) (set-value record record.min callbacks)
          (= key KEY-END) (set-value record record.max callbacks)
          nil)))
    nil)
  record)

;; --- Bau ---

(fn finish [record opts]
  (set record.enabled (not= opts.enabled false))
  (set record.min (or opts.min 0))
  (set record.max (or opts.max 1))
  (set record.step opts.step)
  (set record.default opts.default)
  (set record.center opts.center)
  (set record.codec opts.codec)
  (set record.on-change opts.on-change)
  (set record.colors opts.colors)
  (set record.bind opts.bind)
  (set record.dragging false)
  (set record.state {:value 0})
  (engine.set-element-style-property record.frame 0 0 0 0 0)
  (let [start (if record.bind (bind.value-of record.bind) nil)]
    (silent record (or (and (= (type start) :number) start) opts.value record.min)))
  (form.set-enabled record record.enabled)
  record)

(fn create [options]
  "Drehregler. options: :parent :rect (Vorgabe 20 × 20) :value :min (0) :max (1) :step :default (Doppelklick) :center
  (Wert, von dem der Bogen läuft, Vorgabe das Minimum) :codec :on-change (Rückrufname, (eintrag wert)) :bind (Bindung
  aus ui_bind) :colors {:track :arc :pointer} :enabled :body-role (Vorgabe :button)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 SIZE SIZE]))
        prefix (form.next-prefix :drehregler)
        ids {}
        body-size (- (math.min w h) 6)
        tree [:box {:id (.. prefix ".root") :rect [x y w h] :color [0 0 0 0]
                    :pointer {:hit true :drag true :capture true :wheel true}
                    :focusable true :takes-arrows true}
              [:box {:id (.. prefix ".rahmen") :style :entry :rect [x y w h] :hidden true :pointer {:ignore true}}]
              [:box {:id (.. prefix ".koerper") :style (or opts.body-role :button)
                     :rect [(+ x 3) (+ y 3) body-size body-size]
                     :pointer {:hit true :drag true :capture true :wheel true}}]
              [:drawing {:id (.. prefix ".bogen") :rect [x y w h] :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        body (. ids (.. prefix ".koerper"))
        record (form.store-record :knob prefix
                                  {:root root :body body :arc (. ids (.. prefix ".bogen"))
                                   :frame (. ids (.. prefix ".rahmen")) :focus root
                                   :elements {root true body true (. ids (.. prefix ".bogen")) true
                                              (. ids (.. prefix ".rahmen")) true}
                                   :pointers {root true body true}
                                   :pointer-base {root {:hit true :drag true :capture true :wheel true}
                                                  body {:hit true :drag true :capture true :wheel true}}})]
    (engine.set-element-style-property body 3 (/ body-size 2) (/ body-size 2) (/ body-size 2) (/ body-size 2))
    (finish record opts)))

(fn adopt [ids name options]
  "Macht ein aus einer .ui-Datei gebautes Widget `knob` (Kennungen <name>, <name>.body, <name>.arc, <name>.frame in der
  Tabelle ids von ui_source.build) bedienbar."
  (let [opts (or options {})
        root (. ids name)
        body (. ids (.. name ".body"))
        arc (. ids (.. name ".arc"))
        frame (. ids (.. name ".frame"))]
    (assert (and root body arc frame) (.. "ui_widgets_form_knob: kein Widget knob " (tostring name)))
    (let [record (form.store-record :knob name
                                    {:root root :body body :arc arc :frame frame :focus root
                                     :elements {root true body true arc true frame true}
                                     :pointers {root true body true}
                                     :pointer-base {root {:hit true :drag true :capture true :wheel true}
                                                    body {:hit true :drag true :capture true :wheel true}}})]
      (engine.set-element-pointer root {:hit true :drag true :capture true :wheel true})
      (engine.set-element-pointer body {:hit true :drag true :capture true :wheel true})
      (finish record opts))))

;; --- Arbeit je Schritt ---

(fn advance [records callbacks _step]
  (for [index 1 (length records)]
    (let [record (. records index)]
      (when (and (= record.kind :knob) (engine.element? record.root))
        (form.focus-ring-visible record (and (= (engine.focused-element) record.root) true))
        (when record.hint-entry (hint.place record.hint-entry))
        ;; Bindung: die Quelle gewinnt, solange nicht gezogen wird.
        (when (and record.bind (not record.dragging))
          (let [value (bind.value-of record.bind)]
            (when (and (= (type value) :number) (not= (quantize record value) record.state.value))
              (silent record value))))
        (when (needs-draw? record) (draw record))))))

(form.add-handler :knob handle)
(form.add-advance advance)

{:create create :adopt adopt :set-value set-value :silent silent :value-text value-text :draw draw
 :hide-hint hide-hint}
