;; Textvorschau — der Dummy-Bereich des Ansichtsregisters (Naht für Knoteneditoren). Er zeigt die Textspanne
;; einer Auswahl (datei#form, datei#form/name oder datei#op<n>) in einem festen Rechteck, meldet Quelle, Form und
;; Bytebereich und bietet einen Knopf „Nächste Form“, der die gemeinsame Auswahl weiterrückt (ein Bereich darf sie
;; setzen). Kein Knoteneditor: Es gibt nur diesen einen Bereich als Beispiel; ein echter Knoteneditor meldet sich mit
;; derselben Definition an (editor_panes.fnl).
;;
;;   (local panes-text (require :editor_panes_text))     ; meldet die Art :text an
;;   (panes-text.install-callbacks callbacks)            ; beim Laden (F5), für den Knopf
;;   (panes.create :text {:parent element :rect [x y w h] :font fonts.body :size 13})
;;
;; Die Quelle liest der Bereich über die read-Funktion aus publish (offenes Dokument gewinnt gegen die Platte). Er
;; rechnet bei neuer Auswahl, neuer Quelle, geändertem Stand oder Größenwechsel, nicht je Schritt; Maße kommen aus
;; dem Thema (ui_metrics), nicht aus festen Zahlen.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local panes (require :editor_panes))
(local {: t} (require :lang))

(local NEXT-CALLBACK "epane-next")
;; Zeilen der Vorschau: aus der Höhe des Textfelds und der Schriftgröße; so viel Text wird gezeigt, nie der ganze
;; Text (ein Textfeld zeichnet ohne eigenen Ausschnitt über sein Rechteck hinaus).
(local LINE-FACTOR 0.55)

(fn first-record []
  (panes.find :text))

(fn form-label [form]
  (if (not form)
      (t :ed.panes_text.form)
      (t :ed.panes_text.form_numbered {:index (tostring form.index) :name (if form.name (.. " " form.name) "")})))

;;; Aufbau

(fn place [record]
  "Setzt Titel, Auswahlzeile, Text und Knopf aus dem Rechteck (Anlegen und Größenwechsel)."
  (let [state record.state
        (x y w h) (table.unpack record.rect)
        pad state.pad
        gap state.gap
        row state.row
        inner (math.max 1 (- w (* 2 pad)))
        title-y (+ y pad)
        selection-y (+ title-y row gap)
        button-y (- (+ y h) pad row)
        body-y (+ selection-y row gap)
        body-h (math.max row (- button-y gap body-y))
        button-w (math.max row (* 12 state.size))]
    (set state.body [x body-y inner body-h])
    (engine.set-element-rect record.ids.title-band (+ x pad) title-y inner row)
    (engine.set-element-rect record.ids.selection-band (+ x pad) selection-y inner row)
    (engine.set-element-rect record.ids.body (+ x pad) body-y inner body-h)
    (when state.button
      (engine.set-element-rect (. state.button :root) (+ x pad) button-y button-w row))
    record))

(fn preview-text [record]
  "Der Text der Spanne, auf die Zeilen des Textfelds gekürzt (Anzeige, kein Dokumentstand)."
  (let [state record.state
        (raw cause) (panes.spans.text-of state.text state.span)]
    (if (not raw)
        (t :ed.panes_text.no_span {:reason (or cause (t :ed.panes_text.unknown))})
        (let [size (math.max 1 state.size)
              (bw bh) (values (. state.body 3) (. state.body 4))
              lines (math.max 1 (math.floor (/ bh state.row)))
              per-line (math.max 20 (math.floor (/ bw (* LINE-FACTOR size))))
              limit (math.max 40 (* lines per-line))]
          (if (> (length raw) limit)
              (.. (raw:sub 1 limit) "\n…")
              raw)))))

(fn show-source [record source selection parsed reason read]
  (let [state record.state]
    (engine.set-element-text record.ids.title (or source (t :ed.panes_text.title)))
    (set state.source source)
    (let [text (and read (read source))]
      (if (not text)
          (do
            (set state.text nil) (set state.span nil) (set state.form nil) (set state.form-count 0)
            (engine.set-element-text record.ids.selection
              (t :ed.panes_text.sel_unreadable {:fragment (panes.selection-fragment (or selection ""))}))
            (engine.set-element-text record.ids.body (t :ed.panes_text.body_unreadable {:source (tostring source)})))
          (let [document (panes.spans.read text)
                (span form missing) (panes.spans.resolve document parsed)]
            (set state.text text)
            (set state.form-count (length document.forms))
            (if span
                (do
                  (set state.span span)
                  (set state.form (and form form.index))
                  (engine.set-element-text record.ids.selection
                    (t :ed.panes_text.sel_span {:fragment (panes.selection-fragment (or selection "")) :form (form-label form) :start (tostring span.start) :stop (tostring span.stop)}))
                  (engine.set-element-text record.ids.body (preview-text record)))
                (do
                  (set state.span nil) (set state.form nil)
                  (engine.set-element-text record.ids.selection
                    (t :ed.panes_text.sel_missing {:fragment (panes.selection-fragment (or selection "")) :reason (or missing (t :ed.panes_text.no_span_short))}))
                  (engine.set-element-text record.ids.body
                    (t :ed.panes_text.no_span {:reason (or missing (t :ed.panes_text.unknown))})))))))))

(fn select [record selection parsed reason path read]
  "Neue Auswahl, neue Quelle oder neuer Stand: Titel, Auswahlzeile und Vorschau setzen (nicht je Schritt)."
  (let [state record.state]
    (set state.selection selection)
    (if (and selection (not parsed))
        (do
          (engine.set-element-text record.ids.title (or path (t :ed.panes_text.title)))
          (set state.source path) (set state.text nil) (set state.span nil) (set state.form nil)
          (set state.form-count 0)
          (engine.set-element-text record.ids.selection (t :ed.panes_text.invalid_selection {:reason (or reason (t :ed.panes_text.unknown))}))
          (engine.set-element-text record.ids.body
            (t :ed.panes_text.invalid_hint)))
        (if (not selection)
            (do
              (engine.set-element-text record.ids.title (or path (t :ed.panes_text.title)))
              (set state.source path) (set state.text nil) (set state.span nil) (set state.form nil)
              (set state.form-count 0)
              (engine.set-element-text record.ids.selection (t :ed.panes_text.no_selection))
              (engine.set-element-text record.ids.body
                (if path
                    (t :ed.panes_text.selection_hint)
                    (t :ed.panes_text.no_document_hint))))
            (show-source record (or (and parsed parsed.source) path) selection parsed reason read))))
  record)

;;; Lebenszyklus

(fn create [record options]
  (let [size (or options.size (metrics.get :font-body))
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        row (metrics.get :row-height)
        (x y w h) (table.unpack (or options.rect [0 0 200 120]))
        ids {}]
    (set record.state {:size size :pad pad :gap gap :row row :body nil :button nil
                       :selection nil :source nil :text nil :span nil :form nil :form-count 0})
    (set record.rect [x y w h])
    (set record.root
         (ui.build-under
           [:free {:id "epane.root" :rect [x y w h]}
            ;; Titel und Auswahlzeile stehen je in einem eigenen Band (Stapel): Die Zeile liegt senkrecht mittig.
            [:free {:id "epane.header" :layout :stack :rect [0 0 1 1]}
             [:text {:id "epane.title" :text (t :ed.panes_text.title) :style :heading
                     :align-x :start :align-y :center :pointer {:ignore true}}]]
            [:free {:id "epane.selection-band" :layout :stack :rect [0 0 1 1]}
             [:text {:id "epane.selection" :text (t :ed.panes_text.no_selection) :style :dim
                     :align-x :start :align-y :center :pointer {:ignore true}}]]
            [:text {:id "epane.content" :text "" :style :body :size size :wrap true
                    :focusable true :pointer {:hit true}}]]
           {:parent options.parent :ids ids}))
    (set record.ids {:title (. ids "epane.title") :title-band (. ids "epane.header")
                     :selection (. ids "epane.selection") :selection-band (. ids "epane.selection-band")
                     :body (. ids "epane.content") :root record.root})
    (set (. record.state :button)
         (basic.button {:parent record.root :rect [x y (* 12 size) row] :text (t :ed.panes_text.next_form)
                        :font options.font :size size :on-click NEXT-CALLBACK}))
    (place record)
    record))

(fn update [record]
  "Je Schritt: nichts. Der Bereich liest seine Quelle bei neuer Auswahl, neuem Stand oder Größenwechsel (select,
  resize), nicht je Bild — so entstehen weder Tabellen noch Text im laufenden Betrieb."
  record)

(fn resize [record _rect]
  "Größenwechsel: Rechtecke neu setzen und die Vorschau aus dem gemerkten Text und der Spanne neu kürzen."
  (place record)
  (when (and record.state.span record.state.text)
    (engine.set-element-text record.ids.body (preview-text record)))
  record)

(fn focus [record]
  (engine.focus-element record.ids.body)
  record)

(fn remove [record]
  (when (and record.root (engine.element? record.root))
    (engine.remove-element record.root))
  record)

;;; Auswahl setzen (der Bereich darf das)

(fn advance [record]
  "Rückt die gemeinsame Auswahl auf die nächste Form derselben Quelle (op<n>, mit Umlauf)."
  (let [state (and record record.state)]
    (when (and state state.source state.form-count (> state.form-count 0))
      (let [current (or state.form 0)
            next (if (>= current state.form-count) 1 (+ current 1))]
        (panes.set-selection (.. state.source "#op" (tostring next))))))
  nil)

(fn install-callbacks [callbacks]
  (tset callbacks NEXT-CALLBACK
        (fn [_entry _action] (advance (first-record))))
  callbacks)

(panes.register :text
                {:create create :update update :select select :resize resize :focus focus :remove remove})

{:create create :select select :resize resize :focus focus :remove remove :advance advance
 :install-callbacks install-callbacks :callback-name NEXT-CALLBACK}
