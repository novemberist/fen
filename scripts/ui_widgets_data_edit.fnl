;; Beschriftung einer Zeile direkt in der Zeile bearbeiten (Szenenbaum, Projektbaum). Über die Textspalte der
;; Zeile legt sich ein einzeiliges Textfeld mit dem vorhandenen Text, ganz markiert; Eingabe übernimmt, Escape
;; und ein Fokuswechsel brechen ab. Der Aufrufer bekommt den Text über eine Funktion und schreibt selbst (Befehl,
;; Dateioperation); das Modul ändert keine Daten.
;;
;;   (local edit (require :ui_widgets_data_edit))
;;   (edit.begin view zeile {:text "Laterne" :on-commit (fn [text] …) :on-cancel (fn [] …)})
;;   (edit.active? view)  (edit.commit view)  (edit.cancel view)
;;
;; Das Feld gehört der Wurzel der Ansicht (Besitzer wie sie) und verschwindet beim Abschluss. Die Rückrufe liegen am
;; Eintrag der Ansicht, nicht im Modulzustand; der Wächter der Ansicht ruft je Schritt `step` (kein Bau je Schritt).
(local engine (require :engine))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local text-edit (require :ui_text))

(local KEY-ESCAPE 41)

(fn finish [view]
  (let [edit view.edit]
    (when edit
      (set view.edit nil)
      (when view.callbacks (tset view.callbacks edit.name nil))
      (when (and edit.field (engine.element? edit.field.root))
        (form.remove edit.field))
      (when (and edit.restore (engine.element? edit.restore))
        (engine.focus-element edit.restore)))))

(fn cancel [view]
  "Bricht die Bearbeitung ab; ruft :on-cancel."
  (let [edit view.edit]
    (when edit
      (finish view)
      (when edit.on-cancel (edit.on-cancel)))))

(fn commit [view text]
  "Übernimmt den Text (ohne Angabe den des Feldes); ruft :on-commit mit dem Text."
  (let [edit view.edit]
    (when edit
      (let [value (or text (engine.element-text edit.field.field) "")]
        (finish view)
        (when edit.on-commit (edit.on-commit value))))))

(fn text-rect [view row]
  "Sichtbares Rechteck der Textspalte einer Zeile bis vor die Umschalter (nil, wenn die Zeile nicht sichtbar ist)."
  (let [slot ((. (require :ui_widgets_data_view) :slot-of-row) view row)
        record (and (> slot 0) (. view.slots slot))]
    (when record
      (let [(bx by bw bh) (engine.element-rect record.box)
            first (. record.texts 1)
            (tx _ _ _) (engine.element-rect first)
            tail (* (or view.toggle-count 0) (metrics.get :toolbar-button-width))
            x (math.max bx (- tx (metrics.get :gap-small)))]
        [x by (math.max 1 (- (+ bx bw) tail x)) bh]))))

(fn begin [view row options]
  "Beginnt die Bearbeitung der Zeile row (sichtbar gerollt). options: :text :on-commit :on-cancel. Liefert true."
  (when view.edit (cancel view))
  ((. (require :ui_widgets_data_view) :scroll-to) view row)
  (let [rect (text-rect view row)]
    (when rect
      (let [opts (or options {})
            text (or opts.text "")
            name (.. view.prefix ".bearbeiten")
            ;; Ohne eigene Schrift der Zeilenansicht gilt die Textschrift des Themas. `view.font`
            ;; führt für die Zeilen die 0 der eingebauten Schrift; `view.font-given` sagt, ob der Aufrufer eine Schrift
            ;; angegeben hat, und wird deshalb unverändert weitergegeben: fehlt sie, nichts; `:font 0` bleibt 0.
            field (form.text-field {:parent view.root :rect rect :text text
                                    :font view.font-given :size view.size
                                    :on-submit name})]
        (set view.edit {:row row :field field :on-commit opts.on-commit :on-cancel opts.on-cancel
                        :restore view.viewport :step (engine.raw.engine_step_number) :name name})
        (when view.callbacks
          (tset view.callbacks name (fn [_record value] (commit view value))))
        (engine.focus-element field.field)
        ;; Ganz markiert: Der Textweg nimmt das Feld erst im nächsten Schritt an und setzt dann die Marke selbst;
        ;; select-range merkt die Auswahl bis dahin vor (sonst hängte Getipptes an den alten Namen an).
        (text-edit.select-range field.field (length text) 0)
        true))))

(fn active? [view] (not= nil view.edit))

(fn step [view]
  "Je Schritt aus dem Wächter der Ansicht: Escape bricht ab, ein Fokus außerhalb des Feldes ebenso."
  (let [edit view.edit]
    (when edit
      (when view.callbacks
        (when (not (. view.callbacks edit.name))
          (tset view.callbacks edit.name (fn [_record value] (commit view value)))))
      ;; Sobald der Textweg das Feld angenommen hat, gilt die Markierung des ganzen Namens (einmal).
      (let [shared engine.state.ui-text]
        (when (and (not edit.selected) shared (= shared.active edit.field.field))
          (set edit.selected true)
          (text-edit.select-range edit.field.field (length (or (engine.element-text edit.field.field) "")) 0)))
      (var escape false)
      (for [index 1 (engine.ui-event-count)]
        (let [(kind target _ _ _ _ _ _ _ _ key) (engine.ui-event index)]
          (when (and (= kind :key) (= key KEY-ESCAPE) (= target edit.field.field))
            (set escape true))))
      (if escape
          (cancel view)
          (and (> (engine.raw.engine_step_number) edit.step)
               (not= (engine.focused-element) edit.field.field))
          ;; Der Fokus liegt schon woanders: dort bleibt er.
          (do (set edit.restore nil) (cancel view))))))

{: begin : commit : cancel : active? : step : text-rect}
