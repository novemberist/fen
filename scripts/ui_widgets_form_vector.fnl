;; Vektorfeld (2, 3 oder 4 Zahlen) als eigene Formularart. Je Komponente ein Zahlfeld mit einer kleinen Achsmarke davor;
;; ein Zug im Wert oder über der Marke ändert die Komponente (wie das Zahlenfeld: Schritt/8 je Bildpunkt, Umschalt fein,
;; Strg grob), Eingabe übernimmt, Tab geht zur nächsten Komponente des Formulars, Eingabe (Return) zur nächsten
;; Komponente des Felds. Eine Änderung meldet das ganze Tupel über :on-change; der Aufrufer schreibt daraus einen Befehl
;; (Rückgängig je Komponente, weil jede Übernahme ein eigener Befehl ist).
;;
;;   (local vector (require :ui_widgets_form_vector))
;;   (vector.add-root :main root routes)              ; Wächter :vector (mit :form für die Textfelder)
;;   (local v (vector.create {:parent root :rect [20 20 300 22] :value [0 0 0] :on-change "vektor"}))
;;   (vector.set-values v [1 2 3])
;;
;; Die Kennbuchstaben tragen die gedeckten Achsfarben des Themas als Stilrollen (:axis-x …); ohne Thema bleibt
;; die Textfarbe. Rollen liegen im Stilvorrat der Engine und überstehen damit einen Skript-Reload. Keine Tabellen je Schritt: Der Wächter liest Ereignisse und setzt Texte nur bei Änderungen.
(local {: t} (require :lang))
(local engine (require :engine))
(local text-edit (require :ui_text))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local nc (require :number_codec))
(local drag (require :ui_widgets_drag))
(local form-model (require :ui_widgets_form_model))
(local actions (require :actions))

(local KEY-ESCAPE 41)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-TAB 43)
(local KEY-RETURN 40)
(local AXIS-STYLES [:axis-x :axis-y :axis-z :axis-w])
;; Ziehen im ganzen Wert wie das Zahlenfeld: ein Schritt je acht Bildpunkte, Umschalt fein (ein Zehntel), Strg grob
;; (zehnfach).
(local DRAG-PIXELS 8)
;; Zeigerangaben eines Werts: ziehbar mit Fang, Zeiger für waagerechtes Ziehen (wie Godot und Blender).
(fn value-pointer [disabled]
  {:hit true :drag true :capture true :cursor :ew-resize :disabled disabled})

(fn store []
  (when (not engine.state.ui-widgets-vector)
    (set engine.state.ui-widgets-vector {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-vector)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "vector-" state.counter)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn format-number [record value]
  (if record.codec (nc.print-number record.codec value) (tostring value)))

(fn limits [record]
  "(values low high) der Komponenten: die Grenzen des Felds, sonst die Vorgabe-Obergrenze des Zahlenfelds."
  (form.number-limits record.min record.max))

(fn in-range? [record value]
  (let [(low high) (limits record)]
    (and (>= value low) (<= value high))))

(fn values-copy [record]
  (let [out []]
    (for [index 1 record.count] (table.insert out (. record.values index)))
    out))

(fn notify [record callbacks]
  (when record.on-change
    (let [callback (and callbacks (. callbacks record.on-change))]
      (when callback (callback record (values-copy record))))))

(fn show-component [record index]
  "Schreibt den gemerkten Wert ins Feld und merkt den Text als Ausgangsstand."
  (let [field (. record.fields index)
        text (format-number record (. record.values index))]
    (engine.set-element-text field text)
    (set (. record.saved index) text)
    text))

(fn set-component [record index value]
  "Setzt eine Komponente ohne Rückruf (Anzeige folgt dem Dokument)."
  (set (. record.values index) value)
  (show-component record index)
  (when (= (engine.focused-element) (. record.fields index))
    (let [text (engine.element-text (. record.fields index))]
      (engine.set-text-edit (. record.fields index) (length text) (length text))))
  value)

(fn set-values [record tuple-in]
  "Setzt das ganze Tupel still; eine gerade bearbeitete Komponente bleibt stehen (dort wird getippt). Eine fokussierte,
  unberührte Komponente folgt dem Wert (Rückgängig aus dem Feld heraus)."
  (let [focus (engine.focused-element)]
    (for [index 1 record.count]
      (let [value (and tuple-in (. tuple-in index))
            field (. record.fields index)]
        (when (and (= (type value) :number)
                   (or (not= focus field)
                       (and (not (. record.typed index))
                            (= (or (engine.element-text field) "") (. record.saved index)))))
          (set-component record index value)))))
  record)

(fn tuple [record]
  "Kopie der Werte (für Drehbücher und Anzeigen)."
  (values-copy record))

(fn focus-component [record index]
  (let [field (. record.fields index)]
    (when (engine.element? field)
      (engine.focus-element field)
      (let [text (or (engine.element-text field) "")]
        ;; Ganze Zahl beim Fokussieren auswählen: Tippen ersetzt sie (Zahlenfeld-Verhalten).
        (engine.set-text-edit field 0 (length text))
        (set (. record.saved index) text)))))

(fn grid-of [record index]
  "Raster der Komponente (Option :steps, je Komponente eine Zahl) oder nil."
  (and record.steps (. record.steps index)))

(fn snap [record index value]
  "Mit Raster (:steps): der nächste Vielfache des Rasters innerhalb der Grenzen (Perioden ganz, gerade Achsen
  in Zweierschritten; der Wert bleibt so immer gültig). Ohne Raster der Wert selbst."
  (let [grid (grid-of record index)]
    (if (not grid) value
        (let [(low high) (limits record)
              n (math.floor (+ (/ value grid) 0.5))]
          (* grid (math.max (math.ceil (/ low grid)) (math.min (math.floor (/ high grid)) n)))))))

(fn commit [record index callbacks move?]
  "Übernimmt den Text einer Komponente. Ungültig oder außerhalb der Grenzen: der gemerkte Wert bleibt. move? setzt
  den Fokus auf die nächste Komponente (Eingabetaste)."
  (let [field (. record.fields index)
        text (or (engine.element-text field) "")
        parsed (if record.codec (nc.parse-number record.codec text) (nc.parse-text text))]
    (if (and parsed (in-range? record parsed))
        ;; Übernommen wird nur, was getippt wurde (Tasten im Feld seit dem Fokus, `typed`).
        ;; Ohne Tippen bleibt der gemerkte, ungerundete Wert (nach einem Zug) und nur die Anzeige wird erneuert; sonst
        ;; wanderte die Rundung des Texts als zweiter Befehl in den Verlauf. Getippt zählt auch die angezeigte Zahl
        ;; („1234.56“ bei 1234.5625).
        (if (or (. record.typed index) (not= text (. record.saved index)))
            (let [old (. record.values index)
                  value (snap record index parsed)]
              (set (. record.typed index) false)
              (set-component record index value)
              (when (not= old value) (notify record callbacks)))
            (show-component record index))
        (do
          (set (. record.typed index) false)
          (show-component record index)
          (when record.on-error
            (let [callback (and callbacks (. callbacks record.on-error))]
              (when callback (callback record index (t :w.form_vector.not_a_number)))))))
    (when move?
      (focus-component record (+ 1 (% index record.count))))
    record))

(fn step-component [record index delta callbacks]
  "Pfeiltasten: ändert die Komponente um delta (geklemmt an die Grenzen); mit Raster um ein Raster."
  (let [value (. record.values index)
        (low high) (limits record)
        grid (grid-of record index)
        moved (if grid
                  (snap record index (+ value (* grid (if (< delta 0) -1 1))))
                  (drag.step value delta 0 {:axis :x :scale 1 :min low :max high :step 0}))]
    (when (not= moved value)
      (set-component record index moved)
      (notify record callbacks))
    record))

(fn shift? [] (= 2 (bit.band (or (actions.modifiers) 0) 2)))
(fn ctrl? [] (= 1 (bit.band (or (actions.modifiers) 0) 1)))

(fn drag-component [record index dx callbacks]
  "Ziehen im Wert (oder über der Achsmarke) wie am Zahlenfeld: :step/8 je Bildpunkt (ohne :step 1/8),
  Umschalt fein, Strg grob, geklemmt an die Grenzen. Fortgeschrieben wird der ungerundete Stand (drag-value), damit
  sich kleine Bewegungen sammeln; gemeldet wird das ganze Tupel (der Inspektor fasst den Zug zu einer Gruppe)."
  (let [(low high) (limits record)
        grid (grid-of record index)
        raw (form-model.number-drag (or record.drag-value (. record.values index)) dx
                                    {:scale (/ (or grid record.drag-step 1) DRAG-PIXELS) :min low :max high}
                                    {:shift (shift?) :ctrl (ctrl?)})
        ;; Mit Raster sammelt drag-value den ungerundeten Stand, gemeldet wird der gerasterte (nur bei Wechsel).
        moved (snap record index raw)]
    (set record.drag-value raw)
    (when (not= moved (. record.values index))
      (set-component record index moved)
      (notify record callbacks))
    record))

;;; Bau

(fn component-width [total count index gap letter-width]
  "Breite einer Komponente: der Rest der Zeile, gleich verteilt; der letzte Platz bekommt den Rest."
  (let [slots (math.max 1 count)
        usable (math.max 1 (- total (* (- slots 1) gap)))
        share (math.floor (/ usable slots))]
    (if (= index slots) (math.max 1 (- usable (* share (- slots 1)))) share)))

(fn create [options]
  "Vektorfeld. options: :parent :rect :value (Liste) :components (2 bis 4, Vorgabe 3) :labels :step :min :max
  :codec :steps (Raster je Komponente: Ziehen, Pfeiltasten und Getipptes landen auf Vielfachen) :on-change :enabled
  :font :size :compact."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 220 (metrics.get :field-height)]))
        count (math.min 4 (math.max 2 (or opts.components 3)))
        gap (metrics.get :gap)
        compact (not= opts.compact false)
        letter-width (if compact (metrics.get :vector-letter-width) (metrics.get :vector-letter-width-wide))
        inset (if compact (metrics.get :vector-inset) (metrics.get :field-inset))
        prefix (next-prefix)
        ids {}
        description [:free {:id (.. prefix ".root") :rect [x y w h]}]]
    (var cursor x)
    (for [index 1 count]
      (let [slot (component-width w count index gap letter-width)
            letter-id (.. prefix ".axis" index)
            group-id (.. prefix ".group" index)
            field-id (.. prefix ".field" index)
            background-id (.. prefix ".background" index)
            frame-id (.. prefix ".frame" index)
            mark-id (.. prefix ".mark" index)
            field-x (+ cursor letter-width (metrics.get :gap-small))
            field-w (math.max 1 (- slot letter-width (metrics.get :gap-small)))
            mark-width (metrics.get :axis-mark-width)
            mark-height (math.max 4 (math.floor (* 0.55 h)))]
        ;; Die Achse ist eine schmale, gedeckte Markierung am linken Feldrand, senkrecht mittig. Der unsichtbare
        ;; Streifen davor bleibt die Trefferfläche zum Ziehen der Komponente.
        (table.insert description
                      [:box {:id letter-id :rect [cursor y letter-width h]
                             :color [0 0 0 0] :pointer (value-pointer false)}])
        (table.insert description
                      [:box {:id group-id :rect [field-x y field-w h] :layout :stack :color [0 0 0 0]}
                       [:box {:id background-id :style :vector-entry :pointer {:hit true}}]
                       [:box {:id mark-id :style (. AXIS-STYLES index) :width mark-width :height mark-height
                              :align-x :start :align-y :center :pointer {:ignore true}}]
                       [:text {:id field-id :text "" :style :body :focusable true :takes-arrows true
                               :margin [inset 0 inset 0] :size (or opts.size (metrics.get :font-body))
                               :font opts.font :align-y :center :pointer (value-pointer false)
                               :text-edit {:max-length 32 :drag-select false
                                           :on-submit (.. prefix ".submitted" index)}}]
                       [:box {:id frame-id :style :vector-entry :hidden true :pointer {:ignore true}}]])
        (set cursor (+ cursor slot gap))))
    (let [root (ui.build-under description {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
          record {:root root :prefix prefix :count count :rect [x y w h]
                  ;; :field ist die erste Komponente (Drehbücher und der Inspektor fragen sie als Fokusziel ab).
                  :field nil :fields [] :letters [] :marks [] :groups [] :backgrounds [] :frames []
                  :values [] :saved [] :subrecords [] :focused [] :typed [] :hovered []
                  :gap gap :letter-width letter-width :compact compact
                  :step (or opts.step 0.1) :drag-step opts.step :min opts.min :max opts.max :codec opts.codec
                  :steps opts.steps
                  :on-change opts.on-change :on-error opts.on-error :callbacks nil
                  :enabled (not= opts.enabled false)
                  ;; Fokusziel nach einem Zug, wenn außerhalb nie ein Nicht-Textfeld den Fokus hatte.
                  :focus-fallback opts.focus-fallback}]
      (set record.field (. ids (.. prefix ".field" 1)))
      (for [index 1 count]
        (table.insert record.fields (. ids (.. prefix ".field" index)))
        (table.insert record.letters (. ids (.. prefix ".axis" index)))
        (table.insert record.marks (. ids (.. prefix ".mark" index)))
        (table.insert record.groups (. ids (.. prefix ".group" index)))
        ;; Jede Komponente schneidet ab, sonst ragte ein langer Wert in einem schmalen Feld in das Feld daneben.
        (engine.set-element-clip (. ids (.. prefix ".group" index)) true)
        (table.insert record.backgrounds (. ids (.. prefix ".background" index)))
        (table.insert record.frames (. ids (.. prefix ".frame" index)))
        (table.insert record.values (or (and opts.value (. opts.value index)) 0))
        (table.insert record.saved "")
        (table.insert record.focused false)
        (table.insert record.typed false)
        (table.insert record.hovered false)
        (table.insert record.subrecords {:frame (. ids (.. prefix ".frame" index))
                                         :field (. ids (.. prefix ".field" index))
                                         :frame-on false}))
      (each [index frame (ipairs record.frames)]
        (engine.set-element-style-property frame 0 0 0 0 0)
        ;; Der Fokusrahmen ist im Ruhezustand fort (das Baumfeld `:hidden true` allein genügt hier nicht).
        (engine.set-element-hidden frame true))
      (for [index 1 count] (show-component record index))
      (table.insert (. (store) :records) record)
      record)))

(fn drop-callbacks [record]
  "Nimmt die Übernahme-Rückrufe eines abgeräumten Vektorfelds aus der Tabelle des Skripts."
  (let [callbacks record.callbacks]
    (when callbacks
      (for [index 1 record.count]
        (tset callbacks (.. record.prefix ".submitted" index) nil)))))

(fn remove [record]
  "Entfernt ein Vektorfeld samt Elementen und Eintrag."
  (when record
    (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
    (drop-callbacks record)
    (let [records (. (store) :records)]
      (for [index (length records) 1 -1]
        (when (= (. records index) record) (table.remove records index)))))
  record)

(fn set-hover [record index on]
  "Der Grund des Werts unter dem Zeiger ist eine Stufe heller
  (:vector-entry-hover), als Hinweis, dass man ziehen kann. Gesetzt nur beim Wechsel."
  (when (not= (. record.hovered index) on)
    (set (. record.hovered index) on)
    (let [role (engine.style-role (if on "vector-entry-hover" "vector-entry"))]
      (when role (engine.set-element-style (. record.backgrounds index) role)))))

(fn set-enabled [record on]
  "Schaltet ein Vektorfeld scharf oder gesperrt (Zeigerangaben der Felder und Buchstaben)."
  (set record.enabled (= on true))
  (let [off (not record.enabled)]
    ;; Die Zeigerangaben bleiben (Ziehen, Fang, Zeigerform); nur gesperrt wechselt (wie form.set-enabled).
    (each [_ id (ipairs record.fields)]
      (engine.set-element-pointer id (value-pointer off)))
    (each [_ id (ipairs record.letters)]
      (engine.set-element-pointer id (value-pointer off)))
    ;; Gesperrt kein Hover-Grund.
    (when off
      (for [index 1 record.count] (set-hover record index false))))
  record)

;;; Wächter

(fn field-index [record target]
  (var found nil)
  (each [index field (ipairs record.fields) &until found]
    (when (= field target) (set found index)))
  found)

(fn letter-index [record target]
  (var found nil)
  (each [index letter (ipairs record.letters) &until found]
    (when (= letter target) (set found index)))
  found)

(fn group-index [record target]
  (var found nil)
  (each [index group (ipairs record.groups) &until found]
    (when (= group target) (set found index)))
  found)

(fn select-component [record index]
  "Wählt den ganzen Wert der Komponente im nächsten Schritt (Doppelklick, Enter, Eintritt ohne Zeiger): Tippen
  ersetzt ihn. Gleich gesetzt würde die Auswahl von der Engine überschrieben."
  (set record.select-at (+ (engine.raw.engine_step_number) 1))
  (set record.select-index index))

(fn install [record callbacks]
  (when (and callbacks (not= record.callbacks callbacks))
    (set record.callbacks callbacks)
    (for [index 1 record.count]
      (tset callbacks (.. record.prefix ".submitted" index)
            (fn [_id _text]
              (commit record index callbacks true)
              (when (= (engine.focused-element) (. record.fields index)) (select-component record index)))))))

(fn record-of [target]
  (var current target)
  (var found nil)
  (let [records (. (store) :records)]
    (for [_ 1 (engine.element-count) &until (or found (not current))]
      (var hit-record nil)
      (each [_ record (ipairs records) &until hit-record]
        (when (or (= record.root current)
                  (let [found-hit false]
                    (var hit-found false)
                    (for [index 1 record.count &until hit-found]
                      (when (or (= (. record.fields index) current)
                                (= (. record.letters index) current)
                                (= (. record.groups index) current)
                                (= (. record.backgrounds index) current))
                        (set hit-found true)))
                    hit-found))
          (set hit-record record)))
      (if hit-record (set found hit-record) (set current (engine.element-parent current)))))
  found)

(fn handle-event [record kind target button key dx dy callbacks]
  (let [letter (letter-index record target)
        field (field-index record target)
        group (group-index record target)]
    (if (= kind :double-click)
        (when (and (= button 1) field) (select-component record field))
        (= kind :press)
        (when (= button 1)
          (when (or field group letter) (set record.pointer-focus (or field group letter)))
          ;; Ein Druck auf den Wert oder die Achsmarke kann ein Zug werden; erst die Bewegung über die
          ;; Ziehschwelle des Zeigers (drag-move) zieht, ein Klick ohne Bewegen setzt nur die Marke.
          (set record.drag-from (or field letter))
          (set record.drag-value nil)
          (if letter
              (focus-component record letter)
              (when group (focus-component record group))))
        (= kind :drag-move)
        (when (and record.enabled record.drag-from (not= (or dx 0) 0))
          ;; Ein Zug ist keine Eingabe: Der Wert verliert den Fokus, den der Druck gesetzt hat (wie Godot und Blender),
          ;; damit Strg+Z danach den Zug im Verlauf trifft und nicht den Text des Felds.
          (var skip false)
          (when (and (not record.dragging) (= (engine.focused-element) (. record.fields record.drag-from)))
            ;; Getippter, nicht übernommener Text gilt zuerst (ein eigener Befehl vor dem Zug). Die Bewegung dieses
            ;; Ereignisses zählt dann nicht, sonst legte die Sitzung Text und ersten Zugschritt in eine Aktion (je
            ;; Schritt eine).
            (let [index record.drag-from
                  text (or (engine.element-text (. record.fields index)) "")]
              (when (or (. record.typed index) (not= text (. record.saved index)))
                (commit record index callbacks false)
                (set skip true)))
            ;; Fokus: zurück an ein Nicht-Textelement von unmittelbar vor dem Druck, sonst :focus-fallback
            ;; (`form.drag-focus-target`).
            (form.drag-focus-target record (fn [id] (and (field-index record id) true))))
          (set record.dragging record.drag-from)
          (when (not skip)
            (drag-component record record.dragging (/ dx (unit-scale)) callbacks)))
        (or (= kind :release) (= kind :drag-end) (= kind :cancel))
        (do (set record.dragging nil) (set record.drag-from nil) (set record.drag-value nil))
        (= kind :key)
        (when field
          ;; Jede andere Taste im Feld gilt als Tippen (commit übernimmt nur dann). Kürzel mit Strg (Strg+Z an das
          ;; Dokument) tippen nicht; Einfügen und Ausschneiden ändern den Text und zählen darüber.
          (when (not (or (= key KEY-ESCAPE) (= key KEY-UP) (= key KEY-DOWN) (= key KEY-TAB) (= key KEY-RETURN)
                         (engine.key-down? :lctrl) (engine.key-down? :rctrl)))
            (set (. record.typed field) true))
          (if (= key KEY-ESCAPE) (do (set (. record.typed field) false) (show-component record field))
              (= key KEY-UP) (step-component record field record.step callbacks)
              (= key KEY-DOWN) (step-component record field (- record.step) callbacks)
              nil))
        nil))
  record)

(fn step-record [record callbacks]
  (install record callbacks)
  (when (and record.select-at (>= (engine.raw.engine_step_number) record.select-at))
    (set record.select-at nil)
    (let [field (. record.fields record.select-index)]
      (when (and field (= (engine.focused-element) field))
        (text-edit.select-range field (length (or (engine.element-text field) "")) 0))))
  ;; Fokus außerhalb der Werte merken (ein Zug gibt ihn dorthin zurück).
  (let [focus (engine.focused-element)]
    (when (not record.drag-from)
      (form.note-focus-before record focus)))
  ;; Heller Grund am Wert unter dem Zeiger (nicht mit Fokus, nicht gesperrt).
  (let [hovered (engine.hovered-element)
        focus (engine.focused-element)]
    (for [index 1 record.count]
      (set-hover record index
                 (and record.enabled (not= focus (. record.fields index))
                      (or (= record.dragging index)
                          (and hovered (or (= hovered (. record.fields index)) (= hovered (. record.backgrounds index))
                                           (= hovered (. record.letters index)) (= hovered (. record.groups index)))))
                      true))))
  (when record.enabled
    ;; Der Fokus wird einmal je Schritt gelesen, nicht je Komponente.
    (let [focus (engine.focused-element)]
      (for [index 1 record.count]
      (let [focused (= focus (. record.fields index))]
        (when (and focused (not (. record.focused index)))
          (set (. record.typed index) false)
          (set (. record.saved index) (or (engine.element-text (. record.fields index)) ""))
          ;; Eintritt ohne Zeiger (Tab, Fokus aus dem Skript) wählt den ganzen Wert; ein Klick setzt die Marke.
          (if (= record.pointer-focus index)
              (set record.pointer-focus nil)
              (select-component record index)))
        (when (and (not focused) (. record.focused index))
          (when (= record.pointer-focus index) (set record.pointer-focus nil))
          (commit record index callbacks false))
        (set (. record.focused index) focused)
        (form.focus-ring-visible (. record.subrecords index) focused)))))
  record)

(fn step [_entry callbacks]
  (let [state (store)
        number (engine.raw.engine_step_number)]
    (when (not= state.step number)
      (set state.step number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (do (drop-callbacks record) (table.remove records index))
                (do
                  (for [event 1 (engine.ui-event-count)]
                    (let [(kind target _related button _x _y dx dy _wx _wy key) (engine.ui-event event)]
                      (when target
                        (let [owner (record-of target)]
                          (when (= owner record)
                            (handle-event record kind target button key dx dy callbacks))))))
                  (step-record record callbacks)))))))))

(fn set-rect [record x y w h]
  "Setzt ein Vektorfeld auf ein neues Rechteck, ohne es neu zu bauen: Die Komponenten teilen die Zeile neu, ihre
  Felder ordnet der Stapel (sonst baute der Inspektor beim Ziehen alle Zeilen neu)."
  (when (and record record.root (engine.element? record.root))
    (set record.rect [x y w h])
    (engine.set-element-rect record.root x y w h)
    (var cursor x)
    (for [index 1 record.count]
      (let [slot (component-width w record.count index record.gap record.letter-width)
            field-x (+ cursor record.letter-width (metrics.get :gap-small))]
        (engine.set-element-rect (. record.letters index) cursor y record.letter-width h)
        (engine.set-element-rect (. record.groups index) field-x y
                                 (math.max 1 (- slot record.letter-width (metrics.get :gap-small))) h)
        (set cursor (+ cursor slot record.gap))))
    record))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit dem Wächter der Vektorfelder auf (und :form für Text, Rahmen und Tasten)."
  (widgets.ensure-root name root routes {:watches [:form :vector]})
  root)

(widgets.set-watch :vector step)

{:create create :remove remove :set-values set-values :values tuple :set-enabled set-enabled :set-rect set-rect
 :add-root add-root
 :commit (fn [record index callbacks]
           "Übernimmt eine Komponente ohne Fokuswechsel (für Drehbücher)."
           (commit record index callbacks false))}
