;; Inspektorzeile und Parameterzeile — die beiden Wertwerkzeuge des Editors. Eine Zeile ist eine
;; Beschriftung, ein Widget nach der Schemaart (Zahlenfeld, Auswahlfeld, Kontrollkästchen, Farbeingabe, Textfeld) und
;; ein Knopf zum Zurücksetzen; die Bindung an das Dokument liest in jedem Schritt nur, was sich
;; geändert hat, und schreibt eine Änderung als genau einen Befehl. Überschriebene Felder eines Exemplars zeigen
;; „überschrieben“; Zurücksetzen nimmt die Zeile override beziehungsweise die Feldzeile heraus.
;;
;;   (local editor (require :ui_widgets_editor))
;;   (editor.add-root :main root routes)                 ; Wächter :editor
;;   (local insp (editor.inspector {:parent root :rect [20 120 460 320] :doc doc :unit "crate"}))
;;   (editor.set-unit insp doc "lamp")
;;   (local r (editor.find-row insp :transform :position))
;;   (editor.set-row r [1 0 -2])  (editor.reset r)        ; je ein Befehl, Rückgängig stellt beides her
;;   (local par (editor.parameter {:parent root :rect [20 460 460 32] :label "Masse" :doc doc
;;                                 :unit "crate" :component :body :field :mass :min 0 :max 20}))
;;   ;; je Schritt am Ende: (ui.step callbacks)
;;
;; Der Zustand liegt in engine.state.ui-widgets-editor. Keine Tabellen und keine Closures je Schritt; gelesen
;; wird ein Feld nur bei gewachsenem Änderungsstand, geschrieben eine Änderung als ein Befehl der Bindung.
;;
;; :scheme macht den Inspektor für ein Dokument ohne Entities und Komponenten brauchbar (Materialdatei): {:plan (Daten
;; Einheit → [{:component :fields}]) :label (Daten Einheit → Kopf) :info (Komponente → {:label :icon :description})
;; :command (Befehlsart Komponente Feld Wert → Befehl) :on-reject (Grund, ein abgelehntes Schreiben)}. Eine Komponente ist
;; dann zugleich die Einheit ihrer Zeilen; Vorlagen, Überschreiben und Quelltextsymbol gibt es dort nicht. Ein Griffzug
;; (auch der Farbwähler) ist eine Gruppe, ein Abbruch nimmt sie zurück. Ohne :scheme ändert sich nichts.
;;
;; Eine Zeile schrumpft geordnet (Beschriftung mit „…“, dann Hinweis und Feld bis zu ihren Mindestbreiten aus
;; dem Thema), der Inspektor rollt seinen Inhalt senkrecht statt ihn über den Rand laufen zu lassen.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(require :ui_widgets_form_value)
(local vector (require :ui_widgets_form_vector))
(local bind (require :ui_bind))
(local documents (require :documents))
(local cv (require :component_values))
(local model (require :ui_widgets_editor_model))
(local scrollbar (require :ui_widgets_scrollbar))
(local menus (require :ui_widgets_menus))
(local icon-names (require :icon_names))
(local pick (require :component_pick))

(local metrics (require :ui_metrics))
(local {: t} (require :lang))
;; Verweise (Feldart entity und Listen mit items entity): ui_widgets_editor_refs. Über ein Makro
;; statt eines lokalen Namens, weil die Hauptfunktion dieser Datei an der Grenze von 180 lokalen Namen steht.
(macro refs [name ...] `((. (require :ui_widgets_editor_refs) ,name) ,...))
;; Tag-Zeilen (ui_widgets_editor_tags) und Zurücksetzen je Eigenschaft (ui_widgets_editor_reset), ebenso über
;; Makros; ihre Rückwege (row-write, read-only-reason, reset-row, same-row?) geben die
;; Aufrufe link am Dateiende herein.
(macro tag-ui [name ...] `((. (require :ui_widgets_editor_tags) ,name) ,...))
(macro reset-ui [name ...] `((. (require :ui_widgets_editor_reset) ,name) ,...))
;; Gruppen der Felder: Zwischenüberschriften und Klappzustand, ui_widgets_editor_groups.fnl.
(macro group-ui [name ...] `((. (require :ui_widgets_editor_groups) ,name) ,...))
;; Datei aus dem Projekt-Dock auf ein Asset-Feld ziehen (Option :file-drop): ui_widgets_editor_drop.fnl.
(macro drop-ui [name ...] `((. (require :ui_widgets_editor_drop) ,name) ,...))
;; Grund im Kopf (set-fault): ui_widgets_editor_fault.fnl.
(macro fault-ui [name ...] `((. (require :ui_widgets_editor_fault) ,name) ,...))

;; Merkt den Schritt, in dem ein Inspektorzug mit Escape abgebrochen wurde: Der Schritt des
;; Inspektors läuft vor dem der Szene; ohne die Marke nähme dieselbe Taste im Isoliermodus auch die Auswahl fort oder
;; ginge eine Ebene hinaus. Die Verweisliste führt ihre eigene Marke (`ui_widgets_editor_refs`).
(var drag-escape-step nil)

(fn row-height [] (metrics.get :row-height))

;; Feldzeilen des Inspektors tragen Knopf- und Feldhöhe, nicht die Zeilenhöhe von Listen: Mit 14 dp Text füllt
;; die Zeilenmetrik eine 22er-Zeile fast aus, der Text klebte sonst oben.
(fn field-row-height [] (metrics.get :field-height))

;; Abstand zwischen zwei Feldzeilen; zusammen mit der Feldhöhe ergibt er die Inspektorzeile
;; (:inspector-row-height 22 = Feld 20 + 2).
(fn row-gap [] (math.max 0 (- (metrics.get :inspector-row-height) (metrics.get :field-height))))
(local DEFAULT-AREA [1280 720])

;; Gemeinsame Spalten aller Zeilen eines Inspektors (Beschriftung, Feld, Einheit, Hinweis „überschrieben“,
;; Zurücksetzen), damit Felder und Einheiten untereinander bündig stehen. Die Beschriftungsspalte hängt nur von der
;; Breite ab (sonst wanderte die Feldspalte beim Wechsel der Auswahl), die Einheitenspalte so breit wie die breiteste
;; Einheit der Zahlen- und Vektorzeilen (höchstens :inspector-unit-max); der Hinweis „überschrieben“ hat nur bei einem
;; Kind einer Vorlage eine Spalte. Ist die Fläche zu schmal, fällt zuerst die Einheitenspalte fort, dann schrumpft die
;; Beschriftung bis :inspector-label-min; lange Beschriftungen kürzen mit „…“ (der Hinweis nennt den vollen Namen).
;; Alle Felder (auch Vektor, Farbe, Auswahl) haben dieselbe linke und rechte Kante. Eine Vektorzeile braucht Platz
;; für drei lesbare Zahlen; reicht er nicht, fällt die Einheitenspalte für alle Zeilen fort (die Einheit steht dann
;; im Kopf des Hinweises), dann schrumpft die Beschriftungsspalte für alle.
;; Liefert {:label :editor :unit :indicator :reset :inner-x :inner-w}.
(fn text-px [record text size]
  "Breite eines Texts in der Schrift des Inspektors; Beschriftungen und Einheiten tragen die Größe ihrer Rolle
  (`:font-body`), Zahlen im Vektorfeld die Größe des Inspektors (size)."
  (engine.text-width text (or size (metrics.get :font-body)) (or record.font 0)))

(fn vector-strip []
  "Breite des Trefferstreifens vor der ersten Zahl eines Vektorfelds (er ragt in den Abstand zur Beschriftung)."
  (+ (metrics.get :vector-letter-width) (metrics.get :gap-small)))

;; Zeichen am Feld (Option :field-mark des Aufrufers): ein kleines Symbol rechts in der
;; Beschriftungsspalte mit Hinweis, etwa die Neigung einer Figur am Feld rotation. Die Beschriftung wird nur an dieser
;; Zeile schmaler, solange das Zeichen steht.
(fn mark-size [] (metrics.get :icon-size-small))
(fn mark-room [] (+ (mark-size) (metrics.get :gap-small)))

(fn vector-minimum [record]
  "Mindestbreite eines Vektorfelds: drei Komponenten, je Trefferstreifen, Einzug, vier Zeichen („-0.0“) und Einzug."
  (let [per (+ (metrics.get :vector-letter-width) (metrics.get :gap-small) (* 2 (metrics.get :vector-inset))
               (text-px record "-0.0" record.size))]
    (+ (* 3 per) (* 2 (metrics.get :gap)))))

(fn plan-has-kind? [plan kind]
  "Ob eine Gruppe des Plans ein Feld dieser Widgetart hat."
  (var found false)
  (each [_ group (ipairs plan) &until found]
    (each [_ field (ipairs group.fields) &until found]
      (when (= (model.editor-kind field) kind) (set found true))))
  found)

(fn plan-has-component? [plan name]
  (var found false)
  (each [_ group (ipairs plan) &until found]
    (when (= (tostring group.component) (tostring name)) (set found true)))
  found)

(fn scheme-line [record component]
  "Die Zeile der Datei zu einer Komponente des Plans (`:scheme :line-of`): Ein Abschnitt darf in eine andere
  Zeile schreiben (Materialreiter: Abschnitt „Material“ → Zeile `surface`). Ohne Angabe die Komponente selbst. Jeder Zugriff
  auf das Dokument geht hierüber: die Zeile (`make-row`: Lesen, Schreiben, Zurücksetzen, Erbe, Nachschieben),
  der Filter, die Höhe einer Feldzeile und die Raute (`plan-key?`). Abschnittskopf, :info und
  Klappzustand bleiben bei der Komponente."
  (let [line-of (and record record.scheme record.scheme.line-of)]
    (or (and line-of (line-of component)) component)))

(fn plan-has-asset? [plan]
  "Ob eine Gruppe des Plans ein Feld der Art asset hat (Dateipfad)."
  (plan-has-kind? plan :asset))

(fn plan-key? [record plan]
  "Ob der Plan ein Feld mit Spurziel hat: dann bekommt der Inspektor die Spalte der Raute. Der Aufrufer
  entscheidet je Feld (`:key-of`, Vorkommen nil), ob dieses Feld eine Raute trägt."
  (var found false)
  (each [_ group (ipairs (or plan [])) &until found]
    (each [_ field (ipairs (or group.fields [])) &until found]
      (when (and record.key-of record.doc record.unit
                 (record.key-of record.doc.data record.unit (tostring (scheme-line record group.component))
                                (tostring field.name) nil))
        (set found true))))
  found)

(fn inspector-columns [record plan w]
  (let [gap (metrics.get :gap)
        pad (metrics.get :padding)
        inner-w (math.max 1 (- w (* 2 pad)))
        reset (metrics.get :inspector-reset-width)
        ;; Rechts neben dem Feld die Raute (Schlüssel setzen), links vom Zurücksetzen; ohne sie entsteht die
        ;; Spalte nicht.
        keyw (if (plan-key? record plan) reset 0)
        label-min (metrics.get :inspector-label-min)
        field-min (metrics.get :inspector-field-min)
        ;; Eine Zeile mit Dateipfad trägt einen Knopf „Datei wählen“ (nur wenn der Inspektor eine Wahl melden kann).
        ;; Er steht in der Spalte der Einheiten (ein Pfad hat keine); die Spalte ist dann mindestens so breit wie der
        ;; Knopf. Fällt die Einheitenspalte fort (zu schmal), bekommt der Knopf eine eigene Spalte vor dem Zurücksetzen,
        ;; für alle Zeilen (gleiche Kanten). Eine Materialzeile trägt „Bearbeiten“ in derselben Spalte.
        picker? (or (and record.on-pick (plan-has-asset? plan))
                    (and record.on-material-open (plan-has-kind? plan :material)))
        pick-width (metrics.get :inspector-reset-width)
        ;; Auch ein Exemplar einer Vorlage zeigt die Spalte: seine eigenen Zeilen überschreiben die Vorlage.
        indicator (if (or record.inner record.exemplar)
                      (math.min (metrics.get :inspector-indicator-width)
                                (math.max (metrics.get :inspector-indicator-min)
                                          (- inner-w reset keyw label-min field-min (* 4 gap))))
                      0)]
    (var unit-wide 0)
    (var vectors? false)
    (each [_ group (ipairs plan)]
      (each [_ field (ipairs group.fields)]
        (let [kind (model.editor-kind field)]
          (when (= kind :vector) (set vectors? true))
          ;; Auch ein Vektorfeld trägt seine Einheit (m, Grad, Faktor); sonst stünde eine Entity mit bloßer
          ;; Transformation (nur Vektoren) ohne Einheitenspalte da.
          (when (and (not= kind :choice) (not= (or field.unit "") ""))
            (set unit-wide (math.max unit-wide (text-px record field.unit)))))))
    (let [cap (math.min record.label-width (math.max label-min inner-w))
          unit-max (metrics.get :inspector-unit-max)
          ;; Der Ordnerknopf liegt flach und bündig am Feld (row-rects), nicht in der Spalte der Einheiten oder
          ;; einer eigenen Spalte.
          unit (if (> unit-wide 0) (math.min unit-max (+ unit-wide (metrics.get :gap-small))) 0)]
      ;; Die Beschriftungsspalte hängt nur von der Breite der Fläche ab, nicht von
      ;; den Beschriftungen der gewählten Entity; sonst wanderte die Feldspalte beim Wechsel der Auswahl. Wie Unity und Godot: feste Spalte, lange Namen mit „…“ und Hinweis. Sie ist so breit, dass daneben
      ;; ein Vektorfeld mit drei lesbaren Zahlen, eine Einheitenspalte für „Faktor“ (die längste der häufigen Einheiten
      ;; m, Grad, Faktor) und Zurücksetzen Platz haben, höchstens :inspector-label-width; die Rechnung darunter
      ;; verkleinert sie nur noch bei sehr schmaler Fläche oder längeren Einheiten.
      (var label (let [unit-room (math.min (metrics.get :inspector-unit-max)
                                           (+ (text-px record (model.unit-text "factor")) (metrics.get :gap-small)))
                       reserve (+ (- (vector-minimum record) (vector-strip)) gap unit-room gap
                                  gap reset (if (> indicator 0) (+ gap indicator) 0))]
                   (math.max label-min (math.min cap (- inner-w reserve)))))
      (var unit-col unit)
      (var pick 0)
      (fn drop-unit []
        (set unit-col 0))
      (fn editor-width []
        (- inner-w label gap (if (> unit-col 0) (+ gap unit-col) 0) (if (> indicator 0) (+ gap indicator) 0)
           (if (> pick 0) (+ gap pick) 0) (if (> keyw 0) (+ gap keyw) 0) gap reset))
      ;; Zu schmal für die Einheitenspalte: sie fällt für alle Zeilen fort.
      (when (and (> unit-col 0) (< (editor-width) (+ field-min 0)))
        (drop-unit))
      (when (< (editor-width) field-min)
        (set label (math.max label-min (- label (- field-min (editor-width))))))
      ;; Eine Vektorzeile hat dieselbe Feldspalte wie jede andere (gleiche linke und rechte Kante). Ihr Trefferstreifen
      ;; vor der ersten Zahl ragt in den Abstand zur Beschriftung; reicht das Feld nicht für drei lesbare Zahlen, fällt
      ;; zuerst die Einheitenspalte für alle Zeilen fort, dann schrumpft die Beschriftung.
      (when vectors?
        (let [need (vector-minimum record)
              strip (vector-strip)]
          (when (and (> unit-col 0) (< (+ (editor-width) strip) need))
            (drop-unit))
          (when (< (+ (editor-width) strip) need)
            (set label (math.max label-min (- label (- need strip (editor-width))))))))
      ;; Unter der Breite für volle Beschriftung, ein Vektorfeld mit drei lesbaren
      ;; Zahlen und Zurücksetzen stehen Beschriftungen über ihrem Feld (wie Godot und Unity in schmalen Inspektoren);
      ;; das Feld nimmt die ganze Breite, die Einheitenspalte entfällt (die Einheit steht im Hinweis). Die Schwelle hängt
      ;; nur von Maßen ab, nicht von der Auswahl. Sonst schrumpften Beschriftung und Felder bis „Positi…“ und „(“.
      (if (< inner-w (+ record.label-width gap (vector-minimum record) gap reset (if (> keyw 0) (+ gap keyw) 0)))
          (let [pick-col 0]
            ;; Zurücksetzen steht rechts in der Beschriftungszeile (wie der Rückpfeil in Godot); das Feld darunter
            ;; nimmt die ganze Breite, nur eine Pfad- oder Materialzeile behält rechts ihre Knöpfe (row-rects).
            {:label (math.max 1 (- inner-w gap reset (if (> keyw 0) (+ gap keyw) 0)
                                   (if (> indicator 0) (+ gap indicator) 0)))
             :editor inner-w
             :unit 0 :indicator indicator :reset reset :key keyw :pick pick-col :picker picker?
             :inner-x pad :inner-w inner-w :stacked true :line (metrics.get :row-height)})
          {:label label :editor (math.max 1 (editor-width)) :unit unit-col :indicator indicator :reset reset
           :key keyw :pick pick :picker picker?
           :inner-x pad :inner-w inner-w :stacked false :line 0}))))

(fn stack-line [record]
  "Höhe der Beschriftungszeile über dem Feld im schmalen Inspektor, sonst 0."
  (or (and record.cols record.cols.stacked record.cols.line) 0))

(fn row-rects [record row x y w h]
  "Rechtecke einer Zeile aus den gemeinsamen Spalten: Beschriftung, Widget, Einheit, Hinweis, Zurücksetzen und
  Dateiwahl. x/y sind die linke obere Ecke des Inhaltsbereichs; dieselbe Rechnung dient dem Bau und dem Umlegen
  (sonst baute der Inspektor beim Ziehen jeder Flächenänderung alle Zeilen neu)."
  (let [cols record.cols
        kind row.kind
        vector? (= kind :vector)
        strip (if vector? (+ (metrics.get :vector-letter-width) (metrics.get :gap-small)) 0)
        gap (metrics.get :gap)
        pad cols.inner-x
        inner-x (+ x pad)
        inner-w cols.inner-w
        label-width cols.label
        editor-width cols.editor
        reset-width cols.reset
        editor-x (+ inner-x label-width gap)
        unit-x (+ editor-x editor-width gap)
        unit-width (if (> cols.unit 0) cols.unit 0)
        reset-x (+ inner-x inner-w (- reset-width))
        ;; Die Raute steht links vom Zurücksetzen (eigene Spalte, nur wenn der Plan ein Spurziel hat).
        key-width (or cols.key 0)
        key-x (- reset-x gap key-width)
        ;; Der Ordnerknopf (Dateiwahl, „Bearbeiten“ eines Materials) ist ein flacher
        ;; Symbolknopf in Feldhöhe, bündig rechts am Feld wie die Schrittknöpfe ‹ › am Zahlenfeld; das Feld wird um ihn
        ;; schmaler. Vorher stand er mit Abstand in der Spalte der Einheiten.
        flush (and (or cols.picker (= kind :material)) (or (= kind :asset) (= kind :material)))
        pick-width (if flush (metrics.get :field-height) 0)
        ;; Zeichen am Feld: Steht eines, wird die Beschriftung schmaler und das Zeichen sitzt rechts in der Spalte.
        marked (and row row.mark-icon row.mark)
        base-label (if vector? (math.max 1 (- label-width (- strip gap))) label-width)]
    (if cols.stacked
        ;; Schmal: Beschriftung allein in der ersten Zeile, darunter das Feld ab dem linken Rand; der
        ;; Trefferstreifen eines Vektorfelds liegt innerhalb des Felds.
        (let [right (case kind
                      :material (+ gap reset-width)
                      _ 0)
              editor-w (math.max 1 (- inner-w right))]
          {:label-x inner-x :label-w (math.max 1 (- cols.label (if marked (mark-room) 0)))
           :editor-x inner-x :editor-w (math.max 1 (- editor-w pick-width))
           :unit-x unit-x :unit-w 0
           :indicator-x (- reset-x gap cols.indicator (if (> key-width 0) (+ gap key-width) 0))
           :indicator-w cols.indicator
           :reset-x reset-x :reset-w reset-width
           :key-x key-x :key-w key-width
           :pick-x (+ inner-x (- editor-w pick-width))
           :pick-w pick-width
           :mark-x (+ inner-x (- cols.label (mark-size)))
           :cut 0})
    {:label-x inner-x
     :label-w (math.max 1 (- base-label (if marked (mark-room) 0)))
     :editor-x (- editor-x strip) :editor-w (math.max 1 (- (+ editor-width strip) pick-width))
     :unit-x unit-x :unit-w unit-width
     :indicator-x (+ editor-x cols.editor (if (> cols.unit 0) (+ gap cols.unit) 0) gap)
     :indicator-w cols.indicator
     :reset-x reset-x :reset-w reset-width
     :key-x key-x :key-w key-width
     :pick-x (- (+ editor-x editor-width) pick-width) :pick-w pick-width
     :mark-x (+ inner-x (- base-label (mark-size)))
     :cut (if vector? (- strip gap) 0)})))

;; Weiter unten gesetzt (der Schritt baut die Zeilen neu, wenn die Höhe einer Tag-Zeile sich ändert).
(var build-rows nil)
;; Weiter unten gesetzt (eine neue Komponente hängt nur ihren Abschnitt an).
(var append-section nil)

(fn place-row [record row x y w h]
  "Legt eine vorhandene Zeile auf ihr Rechteck um; die Widgets folgen ohne Neubau (basic/form/vector.set-rect). Eine
  Tag-Zeile ist so hoch wie ihre Chipzeilen; Beschriftung und Zurücksetzen stehen in ihrer ersten Zeile."
  (let [rects (row-rects record row x y w h)
        cols record.cols
        ;; Im schmalen Inspektor steht die Beschriftung in einer eigenen Zeile über dem Feld; alles Übrige
        ;; (Feld, Einheit, Zurücksetzen, Dateiwahl) liegt in der Zeile darunter.
        line (if cols.stacked cols.line 0)
        label-y y
        y (+ y line)
        h (math.max 1 (- h line))
        head-h (if (or (= row.kind :tags) (= row.kind :entities)) (math.min h (field-row-height)) h)]
    ;; Die Fläche der Zeile für ein späteres Nachführen des Zeichens am Feld (update-mark).
    (set row.rect [x label-y w (+ h line)])
    (basic.set-rect row.label (. rects :label-x) label-y (. rects :label-w) (if (> line 0) line head-h))
    (let [widget-x (. rects :editor-x)
          widget-w (. rects :editor-w)]
      (if (= row.kind :material)
          (when (and row.material-box (engine.element? row.material-box))
            (engine.set-element-rect row.material-box widget-x y widget-w h))
          (= row.kind :preview)
          (let [size (metrics.get :toolbar-button-width)
                gap (metrics.get :gap-small)
                text-x (+ widget-x size gap size gap)
                text-w (math.max 1 (- (. rects :reset-x) gap text-x))]
            (basic.set-rect row.preview-play widget-x y size h)
            (basic.set-rect row.preview-stop (+ widget-x size gap) y size h)
            (basic.set-rect row.preview-text text-x y text-w h))
          ;; Eine Zeile mit einem Knopf und dem Text seines Standes („Backen“, Stand des Würfels).
          (= row.kind :action)
          (let [gap (metrics.get :gap)
                button-w (math.max 64 (math.min (- widget-w 80) (math.floor (* widget-w 0.5))))
                text-x (+ widget-x button-w gap)
                text-w (math.max 1 (- (. rects :reset-x) gap text-x))]
            (basic.set-rect row.action-button widget-x y button-w h)
            (basic.set-rect row.action-text text-x y text-w h))
          (= row.kind :vector)
          (vector.set-rect row.widget widget-x y widget-w h)
          (or (= row.kind :switch) (= row.kind :list))
          (basic.set-rect row.widget widget-x y widget-w h)
          ;; Verweise: Feld mit ▾ und Pipette, bei einer Liste die Einträge darüber.
          (or (= row.kind :entity) (= row.kind :entities))
          (refs :place row widget-x y widget-w h)
          ;; Das Feld einer Tag-Zeile legt place-tags hin: Es teilt sich die Spalte mit Chips und Knopf.
          (not= row.kind :tags)
          (form.set-rect row.widget widget-x y widget-w h)))
    (when (= row.kind :tags) (tag-ui :place-tags row rects y h))
    (when row.unit-label
      ;; Die Spalte gilt für alle Zeilen; ob **diese** Zeile ihre Einheit zeigt, entscheidet die Zeile (Auswahl ohne
      ;; Wert: show-value setzt unit-visible? auf false). Ohne Merker gilt die Einheit (Zahl, Vektor, Text).
      (engine.set-element-hidden row.unit-label.root
                                (or (not (> cols.unit 0)) (= false row.unit-visible?)))
      (basic.set-rect row.unit-label (. rects :unit-x) y (. rects :unit-w) head-h))
    (when row.indicator
      (basic.set-rect row.indicator (. rects :indicator-x) (if (> line 0) label-y y) (. rects :indicator-w)
                      (if (> line 0) line head-h)))
    ;; Zeichen am Feld: rechts in der Beschriftungsspalte; verborgen, solange der
    ;; Aufrufer (:field-mark) keines nennt.
    (when row.mark-icon
      (let [size (mark-size)
            mark-line (if (> line 0) line head-h)]
        (engine.set-element-rect row.mark-icon.root (. rects :mark-x)
                                 (+ label-y (math.floor (/ (- mark-line size) 2))) size size)
        (engine.set-element-hidden row.mark-icon.root (not (= true (and row.mark true))))))
    (basic.set-rect row.reset (. rects :reset-x) (if (> line 0) label-y y) (. rects :reset-w)
                    (if (> line 0) line head-h))
    ;; Die Raute (Schlüssel an der Marke setzen) links vom Zurücksetzen; ohne Spalte verborgen.
    (when row.key-button
      (let [key-w (. rects :key-w)]
        (basic.set-rect row.key-button (. rects :key-x) (if (> line 0) label-y y) (math.max 1 key-w)
                        (if (> line 0) line head-h))
        (engine.set-element-hidden row.key-button.root (not (= true (and row.key-shown (> key-w 0)))))))
    (when row.material-arrow
      (basic.set-rect row.material-arrow (. rects :reset-x) y (. rects :reset-w) head-h))
    (when row.pick
      (basic.set-rect row.pick (. rects :pick-x) y (math.max 1 (. rects :pick-w)) head-h)
      (engine.set-element-hidden row.pick.root (not (= true cols.picker))))
    ;; Die y-Lage des Rollbereichs liest set-rect einmal vor der Schleife: je Zeile kostete die Abfrage
    ;; ein erzwungenes Layout.
    (set row.rel-y (- label-y (or record.viewport-y 0)))
    (set row.height (+ h line))
    row))

(fn store []
  (when (not engine.state.ui-widgets-editor)
    (set engine.state.ui-widgets-editor {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-editor)

;; --- Zeichen am Feld (Option :field-mark) ---

(fn mark-of [row]
  "Das Zeichen, das der Aufrufer an dieser Zeile nennt (Option :field-mark des Inspektors: Funktion Dokument Einheit
  Komponente Feld Vorkommen → {:symbol :hint} oder nil), sonst nil."
  (and row.record row.record.field-mark row.doc row.unit
       (row.record.field-mark row.doc.data row.unit row.component row.name row.occurrence)))

(fn add-mark [row record]
  "Legt das Zeichen einer Zeile an; verborgen, solange der Aufrufer keines nennt. Ohne :field-mark entsteht kein
  Element und kein Bild ändert sich."
  (when record.field-mark
    (set row.mark (mark-of row))
    (let [icon (basic.icon {:parent (or record.body record.root)
                            :symbol (or (and row.mark row.mark.symbol) "warning")
                            :rect [0 0 (mark-size) (mark-size)] :size (mark-size)})]
      (set row.mark-icon icon)
      ;; Gezeigtes Symbol und gezeigter Hinweis: update-mark gleicht beide einzeln ab.
      (set row.mark-symbol (or (and row.mark row.mark.symbol) "warning"))
      (set row.mark-hint (and row.mark row.mark.hint))
      (engine.set-element-pointer icon.root {:hit true})
      (engine.set-element-style icon.root (engine.style-role "symbol-kind-warning"))
      (when (and row.mark row.mark.hint)
        (basic.hint icon row.mark.hint {:header (or row.label-text row.name)}))
      (engine.set-element-hidden icon.root (not (= (type row.mark) :table))))))

(fn update-mark [row]
  "Führt das Zeichen am Feld nach: Der Aufrufer entscheidet je Stand des Dokuments. Symbol und Hinweis gleicht der
  Schritt einzeln ab (ein Wechsel „fehlt“ → „veraltet“ behält das Zeichen, aber nicht den alten Hinweis; ein entfallener
  Hinweis wird gelöscht). Erscheint oder schwindet es, legt place-row Beschriftung und Zeichen
  neu (die Beschriftung ist nur mit Zeichen schmaler)."
  (when row.mark-icon
    (let [wanted (mark-of row)
          shown (= (type wanted) :table)
          was (= (type row.mark) :table)
          symbol (and shown (or wanted.symbol "warning"))
          hint (and shown wanted.hint)]
      (set row.mark (and shown wanted))
      (when (and symbol (not= symbol row.mark-symbol))
        (let [visual (engine.element-visual row.mark-icon.root)
              pixels (math.floor (+ 0.5 (* (mark-size) (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))))]
          (when (and visual (engine.set-box-symbol visual symbol pixels))
            (set row.mark-symbol symbol))))
      (when (and shown (not= hint row.mark-hint))
        (if hint
            (basic.hint row.mark-icon hint {:header (or row.label-text row.name)})
            (do (basic.hide-hint row.mark-icon)
                (set row.mark-icon.hint nil)))
        (set row.mark-hint hint))
      (when (not= shown was)
        (when row.rect (place-row row.record row (table.unpack row.rect)))))))

(fn next-prefix [kind]
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. (tostring kind) "-" state.counter)))

;; --- Raute am Feld (Option :key-of) ---

(fn key-of-row [row]
  "Was der Aufrufer zur Raute dieser Zeile sagt (Option :key-of: Funktion Dokument Einheit Komponente Feld Vorkommen →
  {:hint :enabled} oder nil), sonst nil."
  (and row.record row.record.key-of row.doc row.unit
       (row.record.key-of row.doc.data row.unit row.component row.name row.occurrence)))

(fn update-key [row]
  "Führt die Raute nach: Sie erscheint nur an Feldern mit Spurziel (der Aufrufer nennt sie), gesperrt, wenn er es sagt
  (etwa an einem Kind mit `parent`). Erscheint oder schwindet sie, legt place-row die Zeile neu (die Feldspalte bleibt
  dieselbe, die Knöpfe rechts wechseln)."
  (when row.key-button
    (let [wanted (key-of-row row)
          shown (= (type wanted) :table)
          enabled (not= false (and wanted wanted.enabled))]
      (when (not= shown row.key-shown)
        (set row.key-shown shown)
        (when row.rect (place-row row.record row (table.unpack row.rect))))
      (when (and shown (not= enabled row.key-enabled))
        (set row.key-enabled enabled)
        (basic.set-enabled row.key-button enabled))
      (when (and shown wanted wanted.hint (not= wanted.hint row.key-hint))
        (set row.key-hint wanted.hint)
        (basic.hint row.key-button wanted.hint {:header row.label-text}))))
  row)

;; --- Gemerkter Wert einer Zeile (drei Zahlen für Vektor und Farbe) ---

(fn remember-row [row value]
  (if (= (type value) :table)
      (do
        (set row.last-count (length value))
        (set row.last-1 (. value 1))
        (set row.last-2 (. value 2))
        (set row.last-3 (. value 3))
        (when (or (= row.kind :tags) (= row.kind :entities)) (set row.last-tags (tag-ui :copy-tags value))))
      (do
        (set row.last-count 0)
        (set row.last-1 value))))

(fn same-row? [row value]
  (if (or (= row.kind :tags) (= row.kind :entities))
      (tag-ui :same-tags? (or row.last-tags []) (tag-ui :tag-values value))
      (if (= (type value) :table)
          (and (> row.last-count 0) (= row.last-count (length value))
               (= row.last-1 (. value 1)) (= row.last-2 (. value 2)) (= row.last-3 (. value 3)))
          (and (= row.last-count 0) (= row.last-1 value)))))

(fn last-value [row]
  (if (or (= row.kind :tags) (= row.kind :entities)) (tag-ui :copy-tags (or row.last-tags []))
      (if (> row.last-count 0) [row.last-1 row.last-2 row.last-3] row.last-1)))

;; --- Anzeigen (still: kein Rückruf) ---

(fn settle-focused [widget saved]
  "Zeigt ein fokussiertes Feld ohne Getipptes einen neuen Wert des Dokuments
  (Rückgängig aus dem Feld heraus), gilt er als Stand beim Fokus; Escape und das Verlassen stellen ihn her."
  (when (and widget widget.field (= (engine.focused-element) widget.field)
             (not ((. (require :ui_text) :own-history?) widget.field)))
    (set widget.saved saved)))

(fn show-value [row value]
  (let [kind row.kind
        widget row.widget]
    (if (= kind :material)
        (when (and row.material-text (engine.element? row.material-text))
          (engine.set-element-text row.material-text (tostring (or value ""))))
        (= kind :number)
        ;; Ein Text, der keine Zahl ist (PlayerFigure radius=abc aus der Datei), zeigt 0 statt den Editor anzuhalten.
        (do (form.set-number widget (or (tonumber value) 0) {})
            (settle-focused widget (if widget.empty nil widget.state.value)))
        (= kind :switch)
        (basic.set-selected widget (= value true))
        (= kind :tags) (tag-ui :show-tags row value)
        (or (= kind :entity) (= kind :entities))
        (let [text (refs :show row value)]
          (when (= kind :entity) (settle-focused widget text)))
        (= kind :choice)
        (do
          (set widget.state.value (and (not= value nil) (tostring value)))
          (form.draw-choice widget)
          ;; Die Einheit einer Auswahl (etwa „Bildpunkte“ bei lod) gilt nur, wenn eine Zahl gewählt ist.
          (when (and row.unit-label (engine.element? row.unit-label.root))
            (let [show (not= nil (tonumber (tostring value)))]
              (set row.unit-visible? show)
              (engine.set-element-hidden row.unit-label.root (not show)))))
        (= kind :color)
        (let [ok (and (= (type value) :table) (>= (length value) 3))
              color (if ok [(. value 1) (. value 2) (. value 3) 1] [1 1 1 1])]
          (form.set-color widget color nil false))
        (= kind :list)
        (basic.set-text widget (t :w.editor.list))
        (= kind :connected)
        (basic.set-text widget (t :app.material.connected
                                 {:source (or (and row.field row.field.connected row.field.connected.source) "")}))
        (= kind :vector)
        ;; :vector2 mit zwei Komponenten (model.vector-count), sonst drei.
        (let [count (model.vector-count row.field)]
          (vector.set-values widget (if (and (= (type value) :table) (>= (length value) count))
                                       (fcollect [i 1 count] (. value i))
                                       (fcollect [_ 1 count] 0))))
        (when widget
          (let [text (model.value-text kind row.field value)]
            (form.set-text widget text {})
            (settle-focused widget text)))))
  row)

;; --- Wert des Widgets in einen Wert der Bindung ---

(fn cond-value [kind given field]
  "Der Wert, den ein Widget liefert, als Wert der Bindung und in der Form, die die Zeile sich merkt. Liefert Wert, roh
  und Grund; Wert nil, wenn die Form nicht passt."
  (if (= kind :switch) (values (= given true) (= given true) nil)
      (or (= kind :tags) (= kind :entities))
      (let [(parsed reason) (if (= (type given) :table) (cv.check-value field given)
                                 (cv.from-text field (tostring (or given ""))))]
        (if parsed (values parsed (tag-ui :copy-tags parsed) nil) (values nil nil reason)))
      (= kind :number)
      (if (= (type given) :number) (values given given nil) (values nil nil (t :w.editor.not_number)))
      (= kind :choice) (values (and given (tostring given)) (and given (tostring given)) nil)
      (= kind :color)
      (if (and (= (type given) :table) (>= (length given) 3))
          (values [(. given 1) (. given 2) (. given 3)] [(. given 1) (. given 2) (. given 3)] nil)
          (values nil nil (t :w.editor.not_color)))
      (= kind :vector)
      ;; Das Vektorfeld liefert drei Zahlen (:vector2 zwei); der Text daraus ist der Wert der Bindung (das Dokument
      ;; prüft und schreibt die Zahlen). Eine Zeichenkette gilt weiter als getippter Text.
      ;; Eine Liste genau so lang wie das Feld, nur endliche Zahlen in den Grenzen (wie der Textweg);
      ;; sonst der Grund des Textwegs.
      (if (= (type given) :table)
          (let [count (model.vector-count field)
                low (and field field.min)
                high (and field field.max)
                good (and (= (length given) count)
                          (accumulate [ok true _ item (ipairs given) &until (not ok)]
                            (and (= (type item) :number) (= item item) (not= item math.huge) (not= item (- math.huge))
                                 (or (not low) (>= item low)) (or (not high) (<= item high)))))]
            (if good
                (let [parsed (fcollect [i 1 count] (. given i))]
                  (values (model.triple-text parsed) parsed nil))
                (let [(_ reason) (model.parse-field field (table.concat (icollect [_ v (ipairs given)] (tostring v)) ", "))]
                  (values nil nil (or reason (t :w.form_vector.not_a_number))))))
          (let [text (or (and given (tostring given)) "")
                (parsed reason) (model.parse-field field text)]
            (if parsed (values text parsed nil) (values nil nil reason))))
      (let [text (or (and given (tostring given)) "")
            (parsed reason) (model.parse-field field text)]
        (if parsed (values text text nil) (values nil nil reason)))))

;; --- Überschreiben, Zurücksetzen, Schritt einer Zeile ---

(fn update-override [row]
  (if (= row.kind :material)
      ;; Kein Überschreiben und kein Zurücksetzen; die Zeile öffnet das Material über „Bearbeiten“ oder Doppelklick.
      (do
        (when row.indicator
          (basic.set-text row.indicator "")
          (engine.set-element-hidden row.indicator.root true))
        (reset-ui :show-reset-state row))
      (do
        (when row.doc
          (let [data row.doc.data
                state (reset-ui :field-state row)
                overridden (if state
                               (= state :overridden)
                               (and (not row.record.scheme)
                                    (model.override-field? data row.unit row.component row.name
                                                           (and row.record row.record.template) row.occurrence)))]
            (set row.overridden overridden)
            ;; Mit Erbe trägt der Zurücksetzen-Knopf das Überschreiben (wie der Rückpfeil in Godot); das Wort
            ;; „überschrieben“ bleibt den Vorlagen, deren Inspektor die Spalte dafür hat.
            (basic.set-text row.indicator (if (and overridden (not state)) (t :w.editor.overridden) ""))
            (engine.set-element-hidden row.indicator.root (or (not overridden) (not= state nil)))
            ;; Geerbt: Beschriftung gedämpft (:dim); überschrieben: Schrift wie sonst, dazu „überschrieben“ und der
            ;; Zurücksetzen-Knopf in der Akzentfarbe (show-reset-state).
            (when (and state (not= state row.shown-state) row.label (engine.element? row.label.label))
              (set row.shown-state state)
              (engine.set-element-style row.label.label
                                        (or (engine.style-role (if (= state :inherited) "dim" "body")) 0)))))
        (reset-ui :show-reset-state row)))
  row)

;; --- Schreiben: eine Änderung, ein Befehl ---

(fn written [row value raw units]
  "Nach einem angenommenen Schreibvorgang: Änderungsstand merken, Wert zurückbehalten und den Zustand des
  Zurücksetzens nachführen (sonst bliebe der Knopf nach einer Änderung gedämpft, bis ein weiterer Befehl kam)."
  (if row.doc
      (set row.seen (documents.changed-at row.doc row.unit))
      (set row.seen 0))
  (set row.error nil)
  (when (and row.record row.record.status (engine.element? row.record.status.root))
    (basic.set-text row.record.status ""))
  (remember-row row raw)
  ;; Den angenommenen Wert sofort anzeigen (etwa „2, 0.5, -2“ als „2,0.5,-2“); der nächste Abgleich sähe die
  ;; Zeile sonst als schon gesehen und ließe den getippten Text stehen.
  (show-value row raw)
  (update-override row)
  ;; Das Zeichen am Feld folgt auch dem eigenen Schreiben (der Abgleich sähe die Zeile als gesehen,
  ;; das Zeichen bliebe nach getippter Neigung im Feld rotation aus).
  (update-mark row)
  ;; Tags: Die Zahl der Chipzeilen hängt an der Liste; der nächste Schritt baut die Zeilen mit ihrer neuen Höhe.
  (when (or (= row.kind :tags) (= row.kind :entities))
    (when row.record (set row.record.layout-stale true)))
  (when (and row.on-change row.callbacks)
    (let [callback (. row.callbacks row.on-change)]
      (when callback (callback row value))))
  units)

(fn picker-number-busy? [widget]
  "Ob im offenen Farbwähler einer Farbzeile ein Zahlenfeld gezogen oder ein Pfeil gehalten wird."
  (let [popup widget.popup]
    (and popup popup.open
         (accumulate [busy false _ r (ipairs (or popup.rows [])) &until busy]
           (let [n r.number] (and n (or (= n.value-drag true) (not= n.hold-target nil)) true))))))

(fn picker-open? [widget]
  "Ob die Farbeingabe der Zeile ihren Wähler offen hat."
  (and widget widget.popup widget.popup.open true))

(fn row-dragging? [row]
  "Ob das Widget der Zeile gerade einen Wert zieht (Zahlenfeld über dem Wert, Vektorfeld über dem Kennbuchstaben). Auch
  der offene Farbwähler gilt als Zug (in jedem Inspektor): alles vom Öffnen bis OK ist ein Schritt, Abbrechen nimmt ihn ganz zurück."
  (let [widget row.widget]
    ;; Auch ein gehaltener Pfeil ▴/▾ (hold-target) ist ein Zug: Halten mit Wiederholung ist ein
    ;; Schritt im Verlauf, ein Klick ebenso (das Rad bleibt ein Befehl je Raste).
    (and widget (or (= widget.value-drag true) (not= widget.dragging nil) (not= widget.hold-target nil)
                    ;; Zug oder Halten an einem Zahlenfeld des offenen Farbwählers (auch ohne :scheme).
                    (picker-number-busy? widget)
                    (picker-open? widget))
         true)))

(fn open-drag-group [row]
  "Zieht das Widget gerade einen Wert, gehören alle Schritte des Zugs in eine Gruppe des Dokuments: ein Schritt der
  Geschichte und eine Aktion der Sitzung statt einer je Bild. Der Inspektor schließt sie, sobald der Zug endet.
  Übernimmt der Schreibhaken die Zeile (Aufnahme der Zeitleiste), bleibt das Szenendokument ohne Gruppe: Schon eine
  leere offene Gruppe machte es schmutzig."
  (let [record row.record]
    (when (and record row.doc (not record.drag-row) (row-dragging? row))
      (set record.drag-row row)
      (let [claims (and record.field-write-claims (record.field-write-claims row))]
        (set record.drag-grouped (not claims))
        (when (not claims)
          ;; Der Schritt eines Farbwählers heißt „Farbe wählen“, nicht „Wert ziehen“.
          (bind.begin-group row.bind (t (if (picker-open? row.widget) :w.editor.pick_color :w.editor.drag_value))))))))

(fn rejected [row reason]
  "Mit :scheme: Ein abgelehntes Schreiben steht sofort im Status und geht an den Aufrufer. Ein Verweis (Feldart entity)
  nennt den Grund immer im Status: Eine unbekannte Kennung sprang sonst stumm zurück."
  (let [record row.record]
    (when (and record (not record.scheme) (or (= row.kind :entity) (= row.kind :entities)) record.status
               (engine.element? record.status.root))
      (basic.set-text record.status (or reason "")))
    (when (and record record.scheme)
      (when (and record.status (engine.element? record.status.root))
        (basic.set-text record.status (or reason "")))
      (when record.scheme.on-reject (record.scheme.on-reject reason)))))

(fn read-only-reason [row]
  "Grund, aus dem die Komponente der Zeile schreibgeschützt ist: die Option :read-only des Inspektors. Ein mehrfaches
  Exemplar derselben Art ist nicht gesperrt; die Zeile schreibt ihr Vorkommen. Das Feld wird als
  viertes Argument mitgegeben (die Aufnahme sperrt einzelne Felder, deren Spur die Zeitleiste führt)."
  (let [check (and row.record row.record.read-only)]
    (and check (check row.component row.unit row.occurrence row.name))))

(fn hook-reply [row reply]
  "Antwort eines Schreibhakens (`:field-write`): {:ok true} heißt geschrieben (kein Dokumentbefehl), sonst
  dessen Grund. Nil: kein Haken, der gewohnte Weg schreibt."
  (if (= true (and reply reply.ok))
      (do (set row.error nil) (show-value row (last-value row)) true)
      (do
        (set row.error (and reply reply.reason))
        (show-value row (last-value row))
        (when reply (rejected row reply.reason))
        (values nil (and reply reply.reason)))))

(fn row-write-now [row given]
  (let [locked (read-only-reason row)]
    (when (not locked) (open-drag-group row)))
  (let [locked (read-only-reason row)
        (value raw reason) (cond-value row.kind given row.field)
        ;; Bei Aufnahme schreibt die Zeile den Schlüssel in die Zeitleiste statt eines Befehls in die Szene.
        reply (and (not locked) (not= value nil) row.record row.record.field-write
                   (row.record.field-write row raw value))]
    (if reply
        (hook-reply row reply)
    (if locked
        (do
          (set row.error locked)
          (show-value row (last-value row))
          (rejected row locked)
          (values nil locked))
        (not= value nil)
        ;; Erbe (Option :settle-field, mit Schema nur bei :settle-writes): Gleicht der geschriebene Wert dem geerbten, nimmt die Quelle die
        ;; Abweichung in derselben Gruppe wieder heraus (ein Schritt der Geschichte). Im Zug erst an seinem Ende.
        (let [record row.record
              scheme (and record record.scheme)
              settle (and record row.doc (not record.drag-row)
                          (if scheme (and scheme.settle-writes scheme.settle-field) record.settle-field))
              ;; Ein einzelnes Schreiben ist kein Zug; die Gruppe heißt „Wert ändern“. Ihr Name ist
              ;; allgemein: Mit nur einem Befehl nennt die Statuszeile nach Rückgängig allein ihn.
              _ (when settle (documents.begin-group row.doc (t :w.editor.set_value) true))
              (units cause) (bind.set-from-element row.bind value)]
          (when settle
            (let [command (and units (settle row.doc.data row.unit row.component row.name row.occurrence))]
              (when command (documents.run row.doc command))
              (if units (documents.end-group row.doc) (documents.cancel-group row.doc))))
          (if units
              (written row value raw units)
              (do
                (set row.error cause)
                (show-value row (last-value row))
                (rejected row cause)
                (values nil cause))))
        (do
          (set row.error reason)
          (show-value row (last-value row))
          (rejected row reason)
          (values nil reason))))))

(fn row-write [row given]
  "Schreibt einen Wert des Widgets als Befehl (oder in die Tabelle) und zeigt den behaltenen Stand, wenn er abgelehnt
  wird. Liefert die Einheiten oder nil und den Grund."
  ;; Abbruch (`drag-cancelled`, in jedem Inspektor): Das Zurückstellen eines abgebrochenen Farbwählers schreibt nichts
  ;; (sonst schriebe „Abbrechen“ ohne Änderung den Ausgangswert als Befehl, die Szene gälte als ungespeichert); eine offene Gruppe fällt im Schritt weg. Eine Marke ohne offene
  ;; Gruppe an einem anderen Widget (Zahlenzug abgebrochen vor dem ersten Schreiben) ist veraltet: Sie fällt, und der
  ;; Wert wird geschrieben (sonst verschluckte die Zeile den nächsten getippten Wert).
  (let [widget row.widget
        record row.record]
    (if (and record widget widget.drag-cancelled (or record.drag-row (= row.kind :color)))
        (do (when (not record.drag-row) (set widget.drag-cancelled nil))
            (show-value row (last-value row))
            nil)
        (do (when (and widget widget.drag-cancelled) (set widget.drag-cancelled nil))
            (row-write-now row given)))))

(fn widget-callback [row]
  "Die eine Closure einer Zeile (beim Anlegen, nicht je Schritt); sie liest den Stand des Widgets und schreibt ihn."
  (fn [_widget value]
    (if (= row.kind :switch)
        (row-write row (= row.widget.state.selected true))
        ;; Verweise: Getipptes deuten (Kennung, Name, Gezeigtes; leer nimmt das Feld heraus), dann schreiben.
        (or (= row.kind :entity) (= row.kind :entities))
        (refs :submit row value)
        (row-write row value))))

(fn shown-value [record inner component field name value occurrence]
  "Was eine Zeile zeigt: den Wert der Datei, sonst den des Vorkommens gleichen Rangs in der Vorlage, sonst
  die Vorgabe des Schemas (nicht im Kind)."
  (if (and record record.scheme field
           ;; Mit :scheme zeigt ein Wert der falschen Art die Vorgabe (er ist beim Lesen gemeldet und wirkt nicht);
           ;; Wahrheitswerte, Wörter und Pfade sind dort so gültig wie Zahlen (Umgebungsreiter).
           (case field.type
             (where (or :color :vector3)) (not (and (= (type value) :table) (>= (length value) 3)))
             :vector2 (not (and (= (type value) :table) (= (length value) (or field.stored-count 2))))
             :boolean (not= (type value) :boolean)
             (where (or :enum :asset :text :entity)) (not= (type value) :string)
             _ (not= (type value) :number)))
      field.default
      (not= value nil) value
      (let [template (and record record.template (model.template-value record.template component name occurrence))]
        (if (not= template nil) template
            (not inner) (and field field.default)
            nil))))

(fn update-preview [row running]
  "Führt Dauer und Zustand der Vorhören-Zeile nach; ein neuer Pfad beendet eine laufende Vorschau. `running` (läuft die
  Vorschau noch?) gibt der Schritt mit, wenn er den Stimmzustand in diesem Schritt schon gelesen hat; sonst liest die
  Zeile ihn hier einmal."
  (let [record row.record
        running (if (not= running nil) running
                    (if (and record record.preview-voice (record.preview-voice record row)) true false))
        path (and record record.preview-path (record.preview-path record row))]
    (when (and record row.preview-text (engine.element? row.preview-text.root))
      (when (not= path row.preview-path)
        (when (and record.preview-stop row.preview-path) (record.preview-stop record row))
        (set row.preview-path path))
      (set row.preview-running running)
      (basic.set-text row.preview-text
                      (or (and record.preview-info (record.preview-info record row running)) ""))))
  row)

(fn sync-preview [record]
  "Endet eine Vorschau von selbst (Ende der Datei), meldet der Schritt ihren Zustand. Gelesen wird je Schritt einmal,
  und nur solange eine Vorschau läuft; sonst kostet der Abgleich nichts."
  (each [_ row (ipairs record.rows)]
    (when (and (= row.kind :preview) row.preview-running row.record row.record.preview-voice)
      (when (not (row.record.preview-voice row.record row))
        (update-preview row false))))
  record)

(fn update-action [row]
  "Führt den Text einer Aktionszeile nach (Stand, Fortschritt): Die Angabe kommt aus :action-info des Aufrufers,
  sonst aus der Zeile der Planung. Geschrieben wird nur bei geändertem Text."
  (let [record row.record
        text (or (and record record.action-info (record.action-info record row)) row.action-status "")]
    (when (and row.action-text (engine.element? row.action-text.root) (not= text row.action-shown))
      (set row.action-shown text)
      (basic.set-text row.action-text text)))
  row)

(fn sync-action [record]
  "Aktionszeilen fragen je Schritt ihren Text: ein Auftrag kann laufen oder enden, ohne dass sich das Dokument
  ändert. Auch das Zeichen am Feld folgt dem Stand (etwa das Warnzeichen, das nach dem Backen schwindet). Ohne
  :action-info kostet der Abgleich nur einen Vergleich."
  (each [_ row (ipairs record.rows)]
    (when (= row.kind :action) (update-action row) (update-mark row)))
  record)

(fn live-of-row [row]
  "Der Vorschauwert, den der Aufrufer an dieser Zeile zeigt (Option :live-of: Funktion Dokument Einheit Komponente Feld
  Vorkommen → {:value :hint} oder nil), sonst nil. Solange die Vorschau an ist, zeigt ein geführtes Feld
  den Wert an der Marke, getönt."
  (and row.record row.record.live-of row.doc row.unit
       (row.record.live-of row.doc.data row.unit row.component row.name row.occurrence)))

(fn show-live [row live]
  "Tönt ein Feld, das die Zeitleiste führt; ohne Spur ist die Zeile wie zuvor und ohne die Option entsteht kein anderer
  Stand. Verlässt die Zeile die Vorschau, kehrt der Hinweis der Beschreibung zurück (der Vorschauhinweis
  bleibt sonst stehen)."
  (let [on (= (type live) :table)]
    (when (not= on row.live-shown)
      (set row.live-shown on)
      (engine.set-element-style row.label.root (engine.style-role (if on "dim" "body")))
      (if on
          (when live.hint
            (basic.hint row.label live.hint {:header row.label-text}))
          (basic.hint row.label (or row.base-hint "") {:header (or row.base-hint-header "")}))))
  row)

(fn show-row-value [row]
  "Zeigt den Wert der Datei (oder der Tabelle) an der Zeile, wie ihn der Abgleich liest — auch ohne neuen
  Dokumentschritt, etwa wenn ein Feld die Vorschau verlässt."
  (if row.doc
      (let [value (bind.value-of row.bind)
            given (shown-value row.record row.inner row.component row.field row.name value row.occurrence)
            ;; Verweise zeigen den Text der Datei, auch was der Leser abgelehnt hat (⚠ fehlt).
            shown (if (or (= row.kind :entity) (= row.kind :entities)) (refs :shown row given) given)]
        (when (not (same-row? row shown))
          (show-value row shown)
          (remember-row row shown)
          (when (= row.kind :tags) (set row.record.layout-stale true))))
      (let [value (. row.table row.key)
            shown (if (= value nil) (and row.field row.field.default) value)]
        (when (not (same-row? row shown))
          (show-value row shown)
          (remember-row row shown)
          (reset-ui :show-reset-state row))))
  row)

(fn sync-live [row]
  "Der Vorschauwert folgt der Marke: Er wird gezeigt, solange die Spur die Zeile führt. Beim Verlassen der Vorschau
  (Vorschau aus, Spur fort) zeigt die Zeile wieder ihren Wert aus der Datei: Der Dokumentabgleich sähe keine Änderung
  (die Datei ist dieselbe) und ließe den Vorschauwert stehen. Ohne Änderung geschieht sonst nichts."
  (let [live (and (not= row.kind :material) (live-of-row row))]
    (when (and (not live) row.live-shown) (show-row-value row))
    (when (and live (not= nil live.value) (not (same-row? row live.value)))
      (show-value row live.value)
      (remember-row row live.value))
    (show-live row live)
    row))

(fn sync-row [row force]
  ;; Raute und Vorschauwert laufen **nach** dem Dokumentabgleich, nicht als dessen Alternative: Das
  ;; mehrarmige `if` führte sonst immer nur einen von beiden aus.
  (if (= row.kind :material)
      nil
      (= row.kind :action)
      (update-action row)
      (= row.kind :preview)
      (let [at (and row.doc (documents.changed-at row.doc row.unit))]
        (when (or force (and at (> at row.seen)) (= row.seen -1))
          (set row.seen (or at -1))
          (update-preview row))
        row)
      (do
        (if row.doc
            (let [at (documents.changed-at row.doc row.unit)]
              (when (or force (> at row.seen))
                (set row.seen at)
                ;; Die Bindung merkt den Stand der Datei (nach Rückgängig nicht den zuletzt geschriebenen
                ;; Wert), sonst wiese sie denselben Wert erneut als „unverändert“ ab.
                (when row.bind (bind.remember-source row.bind))
                (show-row-value row)
                (update-override row)
                (update-mark row)))
            (show-row-value row))
        (update-key row)
        (sync-live row)))
  row)

(fn reset-row [row]
  "Nimmt die Feldzeile beziehungsweise die Zeile override heraus (ein Befehl); ohne Dokument setzt sie den Vorgabewert
  der Tabelle. Liefert die Einheiten oder nil und den Grund. Bei Aufnahme lehnt der Aufrufer ab (der Pfeil
  führte sonst `documents.replace` der Szene aus und umginge den Schreibhaken)."
  (let [locked (read-only-reason row)
        blocked (and (not locked) row.record row.record.field-reset-blocked
                     (row.record.field-reset-blocked row))]
    (if (or locked blocked)
        (let [reason (or locked blocked)]
          (set row.error reason)
          (rejected row reason)
          (values nil reason))
        (if row.table
            (do
              (tset row.table row.key (and row.field row.field.default))
              (sync-row row true)
              true)
            (let [cleanup (and (not row.record.scheme) row.record.cleanup-field)
                  _ (when cleanup (documents.begin-group row.doc (t :w.editor.reset_group)))
                  (units reason) (documents.replace row.doc
                                                    (if row.record.scheme
                                                        (row.record.scheme.command :reset-field row.component row.name nil)
                                                        {:do :reset-field :entity row.unit
                                                         :component row.component :field row.name
                                                         :occurrence row.occurrence}))]
              ;; Erbe: Eine leer gewordene Zeile und ein leerer Block entity @Knoten gehen im selben Schritt mit.
              (when cleanup
                (let [command (and units (cleanup row.doc.data row.unit row.component row.occurrence))]
                  (when command (documents.run row.doc command))
                  (if units (documents.end-group row.doc) (documents.cancel-group row.doc))))
              (if units
                  (do
                    (set row.error nil)
                    units)
                  (do
                    (set row.error reason)
                    (values nil reason))))))))

;; --- Bau einer Zeile ---

(fn drag-focus-fallback [record]
  "Fokusziel nach einem Zug im Wert, wenn unmittelbar vor dem Druck kein Nicht-Textelement den Fokus hatte: der
  Rollbereich des Inspektors (kein Textfeld; dort wirken die Kürzel wie Strg+Z; `form.area-fallback`). Einmal je
  Inspektor angelegt."
  (when (not record.focus-fallback)
    (set record.focus-fallback (form.area-fallback (fn [] (or record.viewport record.root)))))
  record.focus-fallback)

(fn build-widget [row record x y w h]
  "Widget nach der Art der Zeile; Rückrufe als Namen, die der Schritt in die Tabelle des Skripts legt."
  (let [kind row.kind
        field row.field
        name row.change-name
        parent (or record.body record.root)]
    (if (= kind :number)
        (form.number {:parent parent :rect [x y w h] :value 0
                      :min (and field field.min) :max (and field field.max)
                      :step (or row.step (and field (= field.type :integer) 1))
                      :codec (or row.codec (model.codec-of field)) :on-change name
                      :font record.font :size record.size
                      ;; Zahlenfelder wie Godot: mit vollem Bereich (:min und :max im Schema) eine
                      ;; Leiste mit Füllstand, sonst ▴▾ nur unter dem Zeiger oder mit Fokus; ‹ › entfällt hier.
                      ;; :bar nur bei einem echten Bereich (max > min).
                      :arrows (if (and field field.min field.max (> field.max field.min)) :bar :spin)
                      :focus-fallback (drag-focus-fallback record)})
        (= kind :switch)
        (basic.check {:parent parent :rect [x (+ y (/ (- h (metrics.get :checkbox-size)) 2))
                                          (metrics.get :checkbox-size) (metrics.get :checkbox-size)]
                      ;; :size ist die Kantenlänge des Kästchens, nicht die Schrift; mit der Textgröße stünde es
                      ;; 13 statt 16 dp (:checkbox-size).
                      :text "" :on-change name})
        (= kind :choice)
        (form.choice {:parent parent :rect [x y w h]
                      :items (model.choice-items field)
                      :on-change name :area record.area :font record.font :size record.size
                      ;; Die Vorgabe des Schemas mit ihrem Anzeigenamen („Vorgabe Punkt“).
                      :placeholder (let [default (and field field.default)]
                                     (if (= default nil)
                                         (t :w.editor.default)
                                         (t :w.editor.default_with
                                            {:value (or (and field.labels (. field.labels (tostring default)))
                                                        (tostring default))})))})
        (= kind :color)
        (form.color {:parent parent :rect [x y w h] :value [1 1 1 1]
                     :on-change name :area record.area :number-arrows :spin
                     ;; Verlauf in den Spuren der Regler des Wählers.
                     :track-gradients true})
        (= kind :list)
        (basic.label {:parent parent :rect [x y w h] :text (t :w.editor.list) :role :dim})
        (= kind :connected)
        ;; Ein verkabelter Eingang: kein Wert und nichts zu tippen, nur die Quelle des Kabels (wie Godot VisualShader
        ;; und Blender). Der Hinweis nennt die Quelle ausgeschrieben.
        (let [source (or (and field field.connected field.connected.source) "")
              label (basic.label {:parent parent :rect [x y w h]
                                  :text (t :app.material.connected {:source source})
                                  :role :dim :elide true :font record.font :size record.size})]
          (basic.hint label (t :app.material.connected_hint {:source source}))
          label)
        (= kind :tags)
        ;; Die Chips setzt show-tags; das Feld nimmt einen neuen Tag (Komma trennt mehrere).
        (form.text-field {:parent parent :rect [x y w h] :text ""
                          :placeholder (t :w.editor.tag_add) :max-length 256
                          :on-submit row.add-name :font record.font :size record.size})
        (= kind :vector)
        ;; Drei Zahlen als eigene Felder mit Kennbuchstaben X/Y/Z; jede Übernahme ist ein Befehl.
        (vector.create {:parent parent :rect [x y w h] :value (fcollect [_ 1 (model.vector-count field)] 0)
                        :components (model.vector-count field)
                        ;; Ziehen im Wert mit dem Schritt der Zeile (ohne Angabe 1/8 je Bildpunkt).
                        :step row.step
                        :min (and field field.min) :max (and field field.max)
                        ;; Ganze Zahlen im Raster (Perioden; :steps je Komponente, :whole ganz).
                        :steps (and field (or field.steps (and field.whole (fcollect [_ 1 (model.vector-count field)] 1))))
                        :codec (or row.codec (model.codec-of field))
                        :on-change name :on-error row.error-name
                        :focus-fallback (drag-focus-fallback record)
                        :font record.font :size record.size})
        (form.text-field {:parent parent :rect [x y w h] :text ""
                          :placeholder (if (= kind :entity) (t :w.editor.entity_placeholder)
                                           (= kind :entities) (t :w.editor.entity_add)
                                           (= kind :asset) (t :w.editor.path) "")
                          :max-length 256 :on-submit name
                          :elide (if (= kind :asset) :path nil)
                          :font record.font :size record.size}))))

(fn remove-widget [row]
  (let [kind row.kind
        widget row.widget]
    (when widget
      (if (= kind :material)
          nil
          (or (= kind :switch) (= kind :list) (= kind :connected))
          (when (and widget.root (engine.element? widget.root)) (engine.remove-element widget.root))
          (= kind :vector)
          (vector.remove widget)
          (form.remove widget)))
    (when (or (= kind :entity) (= kind :entities)) (refs :remove row))
    (when (= kind :tags)
      (tag-ui :remove-chips row)
      (when (and row.tag-suggest (engine.element? row.tag-suggest.root)) (engine.remove-element row.tag-suggest.root)))
    (when (and row.material-box (engine.element? row.material-box)) (engine.remove-element row.material-box))
    (when (and row.preview-play (engine.element? row.preview-play.root)) (engine.remove-element row.preview-play.root))
    (when (and row.preview-stop (engine.element? row.preview-stop.root)) (engine.remove-element row.preview-stop.root))
    (when (and row.preview-text (engine.element? row.preview-text.root)) (engine.remove-element row.preview-text.root))
    (when (and row.action-button (engine.element? row.action-button.root)) (engine.remove-element row.action-button.root))
    (when (and row.action-text (engine.element? row.action-text.root)) (engine.remove-element row.action-text.root))
    (when (and row.label (engine.element? row.label.root))
      (engine.remove-element row.label.root))
    (when (and row.unit-label (engine.element? row.unit-label.root))
      (engine.remove-element row.unit-label.root))
    (when (and row.indicator (engine.element? row.indicator.root))
      (engine.remove-element row.indicator.root))
    (when (and row.mark-icon (engine.element? row.mark-icon.root))
      (engine.remove-element row.mark-icon.root))
    (when (and row.material-arrow (engine.element? row.material-arrow.root))
      (engine.remove-element row.material-arrow.root))
    (when (and row.pick (engine.element? row.pick.root)) (engine.remove-element row.pick.root))
    (when (and row.key-button (engine.element? row.key-button.root)) (engine.remove-element row.key-button.root))
    (when (and row.reset (engine.element? row.reset.root)) (engine.remove-element row.reset.root))))

(fn make-row [record spec x y w h]
  "Baut eine Zeile: Beschriftung, Widget, Hinweis „überschrieben“ und Knopf zum Zurücksetzen."
  (let [field spec.field
        kind (if (and field field.connected) :connected (model.editor-kind field))
        material? (= kind :material)
        preview? (= kind :preview)
        action? (= kind :action)
        prefix (next-prefix :row)
        ;; Die Zeile schreibt in die Dateizeile ihres Abschnitts (`scheme-line`); :section bleibt der Abschnitt.
        line (scheme-line record spec.component)
        row {:kind kind :component line :section spec.component :name (or field.name spec.name) :field field
             :occurrence spec.occurrence :duplicate spec.duplicate
             :record record :doc record.doc :unit (if record.scheme line record.unit)
             :table record.table :key record.key
             :inner record.inner :change-name (.. prefix ".change") :error-name (.. prefix ".error") :on-change record.on-change
             :add-name (.. prefix ".tag-add") :suggest-name (.. prefix ".tag-suggestions")
             :reset-name (.. prefix ".reset") :pick-name (.. prefix ".pick")
             :play-name (.. prefix ".preview-play") :stop-name (.. prefix ".preview-stop")
             :run-name (.. prefix ".run") :action-text nil :action-shown nil
             :action-status (and field field.status)
             :preview-text nil :preview-path nil :preview-running false
             :seen -1 :last-count 0 :last-1 nil :last-2 nil :last-3 nil :last-tags []
             :chips [] :chip-x nil :chip-y nil :chip-w nil :chip-h nil :tag-more nil :tag-add nil :tag-suggest nil
             :error nil :overridden false :callbacks nil
             :step spec.step :codec spec.codec :label-width record.label-width}
        cols record.cols
        unit-text (or (and field (not= (or field.unit "") "") field.unit) "")
        ;; Spalten kommen gemeinsam für alle Zeilen aus `inspector-columns`; eine Vektorzeile ohne Platz für die
        ;; Einheitenspalte nimmt deren Platz, ihre Einheit steht dann im Hinweis der Beschriftung.
        vector? (= kind :vector)
        strip (if vector? (+ (metrics.get :vector-letter-width) (metrics.get :gap-small)) 0)
        unit-width (if (and (> cols.unit 0) (> (length unit-text) 0)) cols.unit 0)        pad cols.inner-x
        inner-x (+ x pad)
        inner-w cols.inner-w
        label-width cols.label
        editor-width cols.editor
        indicator-width cols.indicator
        reset-width cols.reset
        gap (metrics.get :gap)
        editor-x (+ inner-x label-width gap)
        unit-x (+ editor-x editor-width gap)
        indicator-x (+ editor-x cols.editor (if (> cols.unit 0) (+ gap cols.unit) 0) gap)
        reset-x (+ inner-x inner-w (- reset-width))]
    (assert (= (type row.name) :string)
            (.. "ui_widgets_editor: Feld ohne Namen in " (tostring spec.component)))
    (when (not (or material? preview? action?))
      (set row.bind (bind.add record.bindings
                              {:source (if record.doc
                                           {:kind :document :doc record.doc :unit row.unit
                                            :component line :field row.name :occurrence spec.occurrence
                                            :command (when record.scheme
                                                       (fn [source value]
                                                         (record.scheme.command :set-field source.component source.field value)))}
                                           {:kind :table :table record.table :key row.name})
                               :kind (case kind
                                       :number :number
                                       :switch :switch
                                       :choice :choice
                                       :color :color
                                       :tags :tags
                                       :entities :tags
                                       :connected :text
                                       _ :text)
                               :field field :choices (model.choices field)})))
    ;; Der Trefferstreifen vor der ersten Zahl eines Vektorfelds ragt in den Abstand zur Beschriftung, damit die
    ;; erste Zahl wie jedes andere Feld an der Kante der Feldspalte beginnt; die Beschriftung wird entsprechend kürzer.
    (set row.label (basic.label {:parent (or record.body record.root)
                                 :rect [inner-x y (if vector? (math.max 1 (- label-width (- strip gap))) label-width) h]
                                 :text (or spec.label (and field field.label) (model.readable-name row.name))
                                 :role :body :elide true
                                 :font record.font :size record.size}))
    ;; Beschreibung aus dem Schema als Hinweis beim Überfahren; die Beschriftung ist der Anker. Ist sie gekürzt,
    ;; nennt der Hinweis den vollen Namen. Eine Zeile ohne Einheitenspalte nennt ihre Einheit im Kopf. Weicht die
    ;; Beschriftung vom Namen in der Datei ab, nennt der Hinweis beide (wie der Kopf einer Komponente) — auch ohne
    ;; Beschreibung, sonst wäre der Name bei einem freien Feld ohne Beschreibung (extras) nirgends ablesbar.
    (let [full (or spec.label (and field field.label) (model.readable-name row.name))
          shown (if (= full row.name) full (t :w.editor.field_header {:label full :name row.name}))
          differs (not= full row.name)
          has-description (and field field.description (> (length field.description) 0))
          clipped (> (text-px record full) (- label-width (if vector? (- strip gap) 0)))]
      (when (or has-description clipped differs)
        (let [text (if has-description field.description full)
              header (if (and (> (length unit-text) 0) (= unit-width 0))
                         (t :w.editor.name_unit {:name shown :unit unit-text})
                         shown)]
          ;; Der Hinweis der Zeile für das Verlassen der Vorschau merken (`show-live` stellt ihn
          ;; wieder her).
          (set row.base-hint text)
          (set row.base-hint-header header)
          ;; Die Beschriftung ist ein passives Textelement. Ein Feldhinweis braucht einen Treffer beim Überfahren.
          (when has-description (engine.set-element-pointer row.label.root {:hit true}))
          (basic.hint row.label text {:header header}))))
    (if preview?
        ;; Klangvorhören: zwei Symbolknöpfe (▶ und ■) und daneben Dauer und Zustand. Der Wert kommt nicht aus dem
        ;; Dokument, sondern aus der Vorschau des Aufrufers.
        (let [size (metrics.get :toolbar-button-width)
              gap (metrics.get :gap-small)
              play (basic.button {:parent (or record.body record.root) :rect [editor-x y size h]
                                  :text "" :symbol "play" :symbol-size (metrics.get :icon-size-small)
                                  :on-click (. row :play-name)})
              stop (basic.button {:parent (or record.body record.root)
                                  :rect [(+ editor-x size gap) y size h]
                                  :text "" :symbol "stop" :symbol-size (metrics.get :icon-size-small)
                                  :on-click (. row :stop-name)})
              text-x (+ editor-x size gap size gap)
              text-w (math.max 1 (- reset-x gap text-x))]
          (basic.hint play (t :app.scene.audio_preview_hint))
          (basic.hint stop (t :app.scene.audio_preview_stop_hint))
          (set row.preview-play play)
          (set row.preview-stop stop)
          (set row.preview-text (basic.label {:parent (or record.body record.root)
                                              :rect [text-x y text-w h] :text "" :role :dim :elide true
                                              :font record.font :size record.size}))
          (set row.widget {:kind :preview}))
        ;; Ein Knopf, der den Rückruf :action-run des Aufrufers ausführt, daneben der Stand (Text aus
        ;; :action-info oder der Angabe des Plans). Der Wert kommt nicht aus dem Dokument.
        action?
        (let [gap (metrics.get :gap)
              button-w (math.max 64 (math.min (- editor-width 80) (math.floor (* editor-width 0.5))))
              text-x (+ editor-x button-w gap)
              text-w (math.max 1 (- reset-x gap text-x))
              button (basic.button {:parent (or record.body record.root) :rect [editor-x y button-w h]
                                    :text (or field.button field.label "") :on-click row.run-name})
              text (basic.label {:parent (or record.body record.root)
                                 :rect [text-x y text-w h] :text (or field.status "") :role :dim :elide true
                                 :font record.font :size record.size})]
          (when (and field field.hint) (basic.hint button field.hint))
          (set row.action-button button)
          (set row.action-text text)
          (set row.widget {:kind :action}))
        material?
        ;; Der zugeordnete Name als Fläche, die einen Zug aus dem Projekt-Dock annimmt (drop). Der Wert
        ;; kommt aus dem Plan (der Aufrufer liest die Zuordnung), nicht aus der Bindung.
        (let [ids {}
              root (ui.build-under [:box {:id (.. prefix ".value") :layout :line :align-y :center
                                           :style :entry :pointer {:hit true :drop true}}
                                     [:text {:id (.. prefix ".value.text") :text "" :style :body :wrap false
                                             :align-y :center :pointer {:ignore true}}]]
                                    {:parent (or record.body record.root) :ids ids})]
          (set row.material-box root)
          (set row.material-text (. ids (.. prefix ".value.text")))
          (engine.set-element-clip root true)
          (engine.set-element-text row.material-text (or (and field.material field.material.shown) ""))
          (set row.widget {:kind :material :root root}))
        (set row.widget (build-widget row record (- editor-x strip) y (+ editor-width strip) h)))
    ;; Verweise: ▾ und Pipette, bei einer Liste die Zeilen der Einträge; geschrieben wird über die Zeile (ein Befehl).
    (when (or (= kind :entity) (= kind :entities))
      (set row.writer (fn [value] (row-write row value)))
      (set row.resetter (fn [] (reset-row row)))
      (refs :build row record))
    (when (= kind :tags)
      (set row.tag-add row.widget)
      (let [(cx cy cw ch fx fy fw fh sx sw) (tag-ui :tag-geometry row (- editor-x strip) (+ editor-width strip) y h)]
        (set row.chip-x cx) (set row.chip-y cy) (set row.chip-w cw) (set row.chip-h ch)
        (form.set-rect row.tag-add fx fy fw fh)
        (set row.tag-suggest (basic.button {:parent (or record.body record.root)
                                            :rect [sx fy sw fh] :text "" :symbol "chevron-down"
                                            :symbol-size (metrics.get :icon-size-small)
                                            :on-click row.suggest-name}))
        (basic.hint row.tag-suggest (t :w.editor.tag_suggest) {})
        (set row.add-callback (fn [_widget text] (tag-ui :tags-add row text)))
        (set row.suggest-callback
             (fn [_button _action]
               (let [callback (and record.on-suggest record.callbacks (. record.callbacks record.on-suggest))]
                 (when callback (callback record row)))))))
    ;; Das Einheiten-Etikett entsteht für jede Zeile mit Einheit, auch wenn die Spalte gerade fehlt (dann versteckt):
    ;; So hängt der Elementbestand des Inspektors nicht an der Breite, und das Umlegen (set-rect) blendet es nur ein
    ;; oder aus.
    (when (> (length unit-text) 0)
      (set row.unit-text unit-text)
      (set row.unit-label
           (basic.label {:parent (or record.body record.root)
                         :rect [unit-x y (math.max 1 unit-width) h]
                         :text unit-text :role :dim :elide true
                         :font record.font :size record.size}))
      (engine.set-element-hidden row.unit-label.root (not (> unit-width 0))))
    ;; Das Feld schneidet ab; sonst ragte ein langer Wert (etwa ein Pfad) im schmalen Textfeld bis zum
    ;; Zurücksetzen-Knopf.
    (when (and row.widget (= row.widget.kind :entry) row.widget.root (engine.element? row.widget.root))
      (engine.set-element-clip row.widget.root true))
    (set row.indicator (basic.label {:parent (or record.body record.root)
                                     :rect [indicator-x y indicator-width h]
                                     :text "" :role :dim :elide true
                                     :font record.font :size (metrics.get :font-body)}))
    (engine.set-element-hidden row.indicator.root true)
    ;; Der Zurücksetzen-Pfeil ist der kreisende Pfeil (`reload`, nicht `undo` wie „Rückgängig“ in der Hauptleiste) und
    ;; erscheint nur, wo der Wert von der Vorgabe des Schemas abweicht oder ein Erbe überschreibt (reset-mode); die
    ;; Spalte bleibt sonst frei.
    (set row.reset (basic.button {:parent (or record.body record.root) :rect [reset-x y reset-width h]
                                  :text "" :symbol "reload"
                                  :symbol-size (metrics.get :icon-size-small)
                                  :on-click row.reset-name}))
    ;; Die Raute setzt einen Schlüssel an der Marke (Godots Schlüsselsymbol am Eigenschaftswert). Sie steht
    ;; links vom Zurücksetzen, nur wo der Aufrufer :key-of und :on-key gibt und der Plan eine Spalte dafür hat; das
    ;; Zeichen ist die gefüllte Raute der Zeitleisten (`◆`, in der Schrift des Themas vorhanden).
    (when (and record.key-of record.on-key (> (or cols.key 0) 0) (not material?) (not preview?) (not action?))
      (set row.key-name (.. prefix ".key"))
      (let [button (basic.button {:parent (or record.body record.root)
                                  :rect [(- reset-x gap cols.key) y cols.key h]
                                  :text "◆" :on-click row.key-name})]
        (engine.set-element-style button.root (engine.style-role "button-flat"))
        (engine.set-element-padding button.root 0 0 0 0)
        (engine.set-element-hidden button.root true)
        ;; Name für Drehbücher (auch auf gesperrten Knöpfen auffindbar).
        (ui.note-name button.root (.. "timeline.key." (tostring row.component) "." (tostring row.name)))
        (set row.key-button button)
        (set row.key-callback
             (fn [_button _action]
               ;; Der gezeigte Wert der Zeile (Datei, Erbe, Vorgabe oder Vorschauwert) geht mit: Die Datei allein
               ;; verfehlte Vorgabe, Erbe und Vorkommen.
               (when record.on-key (record.on-key record row (last-value row)))))))
    ;; Mit :reset-to-default setzt show-reset-state den Hinweis (Erbe: „Auf glb zurücksetzen“,
    ;; sonst Vorgabe oder „Angabe entfernen“) beim Erscheinen und bei jedem Wechsel des Ziels; ohne die Option der
    ;; Hinweis des Aufrufers wie zuvor.
    (set row.label-text (or spec.label (and field field.label) (model.readable-name row.name)))
    (when (not record.reset-to-default)
      (let [given (or record.reset-hint (and record.scheme record.scheme.reset-hint))
            hint (if (= (type given) :function) (given row.unit row.component) given)]
        (when (and hint (not material?))
          (basic.hint row.reset hint {:header (or spec.label row.name)}))))
    ;; Eine Materialzeile hat nur „Bearbeiten“: Das glb-Material öffnet sich selbst, eine Vollkopie gibt es nicht.
    (when (or (= kind :preview) material? (= kind :connected)) (engine.set-element-hidden row.reset.root true))
    ;; An der Stelle des Zurücksetzens wählt der Pfeil das Material des Teils (Auswahlfeld wie in
    ;; Godot/Unity/Unreal); „Bearbeiten“ und Doppelklick bleiben daneben. Der Klick auf die Fläche selbst bleibt dem
    ;; Doppelklick, damit sich beide nicht in die Quere kommen.
    (when material?
      (set row.material-arrow (basic.button {:parent (or record.body record.root)
                                             :rect [reset-x y reset-width h]
                                             :text "" :symbol "chevron-down"
                                             :symbol-size (metrics.get :icon-size-small)
                                             :on-click (.. prefix ".material.pick")}))
      ;; Ein Feld darf eigene Hinweise nennen (:pick-hint, :open-hint; Elternmaterial im Materialinspektor).
      (basic.hint row.material-arrow (or field.pick-hint (t :w.editor.material_choose)) {:header (or spec.label row.name)})
      (set row.material-pick-name (.. prefix ".material.pick"))
      (set row.material-pick-callback
           (fn [_button _action]
             (let [callback (and record.on-material-pick record.callbacks
                                 (. record.callbacks record.on-material-pick))]
               (when callback (callback row))))))
    ;; Knopf „Datei wählen“ bei einem Dateipfad; der Rückruf (:on-pick) bekommt Inspektor und Zeile und öffnet die
    ;; Wahl; den gewählten Pfad schreibt der Aufrufer mit set-row.
    ;; Wie das Einheiten-Etikett entsteht auch der Dateiwahl-Knopf für jede Pfadzeile, auch ohne Spalte (dann
    ;; versteckt): Das Umlegen blendet ihn ein, statt den Inspektor neu zu bauen.
    (when (or (= kind :asset) material?)
      (set row.pick (basic.button {:parent (or record.body record.root)
                                   :rect [(if (> cols.pick 0) (- reset-x gap cols.pick) unit-x) y
                                          (math.max 1 (if (> cols.pick 0) cols.pick (math.min cols.unit (metrics.get :inspector-reset-width)))) h]
                                   :text "" :symbol (if material? (or field.open-symbol "folder") "folder")
                                   :symbol-size (metrics.get :icon-size-small)
                                   :on-click row.pick-name}))
      (engine.set-element-hidden row.pick.root (not (or (= true cols.picker) material?)))
      (basic.hint row.pick (if material? (or field.open-hint (t :w.editor.material_edit)) (t :w.editor.pick_file_hint))
                  {:header (if material? (or spec.label row.name) (t :w.editor.pick_file))})
      (set row.pick-callback
           (fn [_button _action]
             (if material?
                 (let [callback (and record.on-material-open record.callbacks
                                     (. record.callbacks record.on-material-open))]
                   (when callback (callback row)))
                 (let [callback (and record.on-pick record.callbacks (. record.callbacks record.on-pick))]
                   (when callback (callback record row)))))))
    (set row.callback (widget-callback row))
    (set row.reset-callback
         (fn [_button _action]
           (when (not= row.kind :material) (reset-row row))))
    (let [value (and row.bind (bind.value-of row.bind))
          shown (if material?
                    (or (and field.material field.material.shown) "")
                    (shown-value record record.inner row.component field row.name value))
          shown (if (or (= kind :entity) (= kind :entities)) (refs :shown row shown) shown)]
      (show-value row shown)
      (remember-row row shown)
      ;; Tags: ein Rückruf je Chip, alle Chips sind einzeln entfernbar.
      (when (= kind :tags)
        (set row.tag-callbacks (fcollect [index 1 (length (tag-ui :tag-values shown))] (tag-ui :chip-callback row index)))))
    (update-override row)
    ;; Zeichen am Feld (etwa die Neigung einer Figur am Feld rotation): entsteht mit der Zeile und folgt in sync-row.
    (add-mark row record)
    ;; Die Raute an diesem Feld (Sichtbarkeit und Sperre aus :key-of); vor place-row, damit ihr Rechteck steht.
    (update-key row)
    ;; Dieselben Rechtecke noch einmal über die Widget-Setzer: Sie merken die Lage relativ zum Rollbereich für das
    ;; spätere Umlegen (set-rect) und setzen bei einem gekürzten Etikett den vollen Text an der neuen Breite.
    (place-row record row x y w h)
    row))

;; --- Parameterzeile ---

(fn show-parameter [record value]
  (let [value (or value (or record.default record.min 0))]
    (form.set-slider record.slider value {})
    (form.set-number record.number value {})
    record))

(fn parameter-write [record value]
  (let [(units reason) (bind.set-from-element record.bind value)]
    (if units
        (do
          (set record.error nil)
          (set record.seen (if record.doc (documents.changed-at record.doc (or record.unit "")) 0))
          (remember-row record value)
          (show-parameter record value)
          (when (and record.on-change record.callbacks)
            (let [callback (. record.callbacks record.on-change)]
              (when callback (callback record value))))
          units)
        (do
          (set record.error reason)
          (show-parameter record (last-value record))
          (values nil reason)))))

(fn sync-parameter [record]
  (if record.doc
      (let [at (documents.changed-at record.doc (or record.unit ""))]
        (when (> at record.seen)
          (set record.seen at)
          (let [value (bind.value-of record.bind)
                shown (if (= value nil) (or record.default record.min 0) value)]
            (when (not (same-row? record shown))
              (show-parameter record shown)
              (remember-row record shown)))
          (when (and record.status (engine.element? record.status.root))
            (basic.set-text record.status (or record.error "")))))
      (let [value (. record.table record.key)
            shown (if (= value nil) (or record.default record.min 0) value)]
        (when (not (same-row? record shown))
          (show-parameter record shown)
          (remember-row record shown))))
  record)

(fn reset-parameter [record]
  (if record.doc
      (let [(units reason) (documents.replace record.doc {:do :reset-field :entity record.unit
                                                          :component record.component
                                                          :field record.field-name})]
        (if units
            (do (set record.error nil) units)
            (do (set record.error reason) (values nil reason))))
      (do
        (tset record.table record.key record.default)
        (sync-parameter record)
        true)))

(fn merge-extras [plan extras]
  "Hängt die zusätzlichen Abschnitte an den Plan. Nennt ein Zusatz eine Komponente, die schon einen Abschnitt hat (etwa
  „Vorhören“ an audio), kommen seine Zeilen in diesen Abschnitt statt unter einen zweiten Kopf.
  Liefert den Plan und die Zusätze, die eigene Abschnitte bleiben."
  (let [index {}
        alone []]
    (each [i group (ipairs plan)] (tset index (tostring group.component) i))
    (each [_ group (ipairs extras)]
      (let [i (. index (tostring group.component))]
        (if i
            (let [host (. plan i)
                  merged (collect [k v (pairs host)] k v)
                  fields (icollect [_ field (ipairs (or host.fields []))] field)]
              (each [_ field (ipairs (or group.fields []))] (table.insert fields field))
              (set merged.fields fields)
              (tset plan i merged))
            (do (table.insert plan group) (table.insert alone group)))))
    (values plan alone)))

(fn plan-of [record]
  "Der Plan der Zeilen: vom Aufrufer (:scheme), aus dem Szenendokument und dazu die zusätzlichen Abschnitte
  (:extra-plan, etwa „Materialien“ je Teil)."
  (let [plan (if record.scheme
                 (record.scheme.plan record.doc.data record.unit)
                 (model.row-plan record.doc.data record.unit record.explicit record.template))]
    (if record.extra-plan
        (let [(merged _) (merge-extras plan (or (record.extra-plan record.doc.data record.unit) []))] merged)
        plan)))

(fn label-of [record]
  (if record.scheme
      (record.scheme.label record.doc.data record.unit)
      (model.unit-label record.doc.data record.unit)))

(fn head-height [record]
  "Höhe des Kopfs: die Titelzeile, im Kopf einer Entity (nach Unity) darunter die gedämpfte Zeile
  „Entity · n Komponenten“; mit `:scheme :summary` die Kurzzeile des Schemas; dazu der Grund (set-fault)."
  (+ (metrics.get :title-height) (if record.summary (metrics.get :row-height) 0) (fault-ui :height record)))

(fn summary-text [record]
  "Zweite Zeile im Kopf einer Entity: Art und Zahl der Komponenten (wie der Untertitel im Inspektor von Unity);
  mehrere Exemplare derselben Art zählen einzeln. Mit `:scheme :summary` (Funktion Dokument Einheit → Text) dessen
  Text (Materialreiter: „Material · Standard · Deckend“)."
  (if (and record.scheme record.scheme.summary)
      (or (record.scheme.summary record.doc.data record.unit) "")
  (let [count (length (model.component-rows record.doc.data record.unit record.explicit record.template))
        key record.unit]
    ;; Die Kennung steht dabei (Verweise wie goal=, parent entity= nennen sie; sonst nur über „Kennung kopieren“).
    (if (and (= (type key) :string) (not (key:find "/" 1 true)))
        (if (= count 1) (t :w.editor.entity_summary_key_one {: key}) (t :w.editor.entity_summary_key {: count : key}))
        (= count 1) (t :w.editor.entity_summary_one) (t :w.editor.entity_summary {:count count})))))

(fn current-symbol [record]
  "Das Symbol, das die Entity im Szenenbaum trägt: eigene Wahl, Spielkomponente, Vorlage, Komponente der Engine.
  Am Kind eines Exemplars zählt der Block der Vorlage (auch ohne eigene Zeile)."
  (let [(block inner) (model.block-of record.doc.data record.unit)
        block (or (and inner record.template) block)]
    (let [(symbol origin) (model.node-symbol block (pick.icons-of (or record.project {})))]
      ;; Herkunft für die Farbe der Art (Spielkomponente: Skript).
      (set record.symbol-origin origin)
      (icon-names.known symbol))))

;; --- Schritt eines Eintrags ---

(fn rebuild-tag-rows [record]
  "Baut die Zeilen mit der neuen Höhe einer Tag-Zeile. Das Eingabefeld wird dabei neu angelegt; hatte es den Fokus,
  bekommt ihn das neue, sonst liefen die nächsten Tasten ins Leere (mehrere Tags nacheinander tippen)."
  (set record.layout-stale nil)
  (let [focused (engine.focused-element)
        was (accumulate [found nil _ row (ipairs record.rows) &until found]
              (when (and row.tag-add (= row.tag-add.field focused)) row))
        component (and was was.component)
        name (and was was.name)
        occurrence (and was was.occurrence)]
    (build-rows record)
    (when was
      (each [_ row (ipairs record.rows)]
        (when (and row.tag-add (= row.component component) (= row.name name) (= row.occurrence occurrence))
          (engine.focus-element row.tag-add.field))))))

(fn tint-symbol [record element symbol component base game?]
  "Tönt ein Artsymbol nach :symbol-role des Aufrufers (Funktion Symbol Komponente Spielkomponente? →
  Rollenname oder nil); ohne Rolle trägt es base. Gesetzt wird nur beim Wechsel, ohne :symbol-role nie (jedes Bild
  bleibt gleich)."
  (when (and record.symbol-role element (engine.element? element))
    (let [wanted (or (record.symbol-role symbol component game?) base)
          tinted (or record.tinted (do (set record.tinted {}) record.tinted))]
      (when (not= wanted (or (. tinted element) base))
        (tset tinted element wanted)
        (engine.set-element-style element (engine.style-role (tostring wanted)))))))

(fn tint-entity-symbol [record]
  (when (and record.symbol-button record.symbol-shown)
    (tint-symbol record (or record.symbol-button.icon record.symbol-button.root) record.symbol-shown nil
                 :symbol-on-toggle (= record.symbol-origin :game))))

(fn refresh-symbol-roles [record]
  "Führt die Tönung aller Artsymbole des Inspektors nach (nach einer neuen Farbwahl in den Einstellungen)."
  (each [_ entry (ipairs (or record.heading-elements []))]
    (when entry.mark (tint-symbol record (. entry.mark :root) entry.symbol entry.component :symbol)))
  (tint-entity-symbol record)
  record)

(fn show-symbol [record]
  "Führt das Symbol im Kopf nach, wenn sich das Symbol der Entity im Szenenbaum geändert hat."
  (when (and record.symbol-button (engine.element? record.symbol-button.root))
    (let [symbol (current-symbol record)]
      (when (and symbol (not= symbol record.symbol-shown))
        (set record.symbol-shown symbol)
        ;; Das Symbol sitzt im Teil :icon des Knopfs; am Knopfkasten selbst gesetzt wurde es auf dessen 24 dp gestreckt
        ;; („hochskaliert und weich“).
        (let [visual (engine.element-visual (or record.symbol-button.icon record.symbol-button.root))
              scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)]
          (when visual
            (engine.set-box-symbol visual symbol (math.floor (+ 0.5 (* (metrics.get :icon-size-small) scale))))))
        (tint-entity-symbol record)))))

(fn header-place [tool]
  "Wo ein Werkzeug des Kopfs steht: :header (immer sichtbar, Schlosssperre), :changed (sichtbar, solange :changed?
  wahr liefert: Zurücksetzen nur bei Abweichung) oder :menu (im Menü „⋮“, Vorgabe auch für „Komponente entfernen“
  wie „Remove Component“ in Unity; ein Fehlklick neben „⋮“ entfernte sonst die
  Komponente, Rückgängig bleibt)."
  (or tool.place :menu))

(fn tool-shown? [tool]
  (case (header-place tool)
    :header true
    :changed (= true (and tool.changed? (tool.changed?)))
    _ false))

(fn refresh-header-tools [record]
  "Zurücksetzen im Kopf folgt dem Dokument: sichtbar nur, solange die Komponente von der Vorgabe abweicht."
  (each [_ entry (ipairs (or record.heading-elements []))]
    (each [_ item (ipairs (or entry.tools []))]
      (when (and (= (header-place item.tool) :changed) (engine.element? item.button.root))
        (engine.set-element-hidden item.button.root (not (tool-shown? item.tool)))))))

(fn run-menu-choice [record]
  "Führt die Wahl aus dem Menü „⋮“ aus (zwei Schritte nach der Wahl, siehe .mehr-wahl)."
  (let [choice record.menu-choice]
    (when (and choice (> choice.wait 0)) (set choice.wait (- choice.wait 1)))
    (when (and choice (<= choice.wait 0))
      (set record.menu-choice nil)
      (if (= choice.id "_source")
          (let [name (or record.on-source record.on-component)
                callback (and name record.callbacks (. record.callbacks name))]
            (when callback (callback record choice.component record.unit)))
          (let [callback (and record.on-tool record.callbacks (. record.callbacks record.on-tool))]
            (when callback (callback record choice.id choice.component record.unit choice.occurrence)))))))

(fn sync-record [record]
  (when (= record.kind :inspector) (run-menu-choice record))
  (if (= record.kind :inspector)
      (let [doc record.doc]
        (when doc
          ;; Eine Tag-Liste ist gewachsen oder geschrumpft: neue Zeilenhöhe, die Zeilen darunter rücken nach.
          (when record.layout-stale (rebuild-tag-rows record))
          (let [revision (documents.revision doc)]
            (when (not= revision record.revision)
              (set record.revision revision)
              (each [_ row (ipairs record.rows)] (sync-row row false))
              ;; sync-row hat eine geänderte Tag-Liste gesehen (etwa Rückgängig): einmal neu bauen.
              (when record.layout-stale (rebuild-tag-rows record))
              (when (and record.status (engine.element? record.status.root))
                (var message "")
                (each [_ row (ipairs record.rows) &until (not= message "")]
                  (when row.error (set message row.error)))
                (basic.set-text record.status message))
              (when (and record.header (engine.element? record.header.root))
                (let [label (label-of record)]
                  (basic.set-text record.header label)
                  ;; Der Hinweis nennt weiter den vollen Namen (etwa nach dem Umbenennen).
                  (basic.hint record.header label)))
              (when (and record.name-field (engine.element? record.name-field.root))
                (form.set-text record.name-field (label-of record) {}))
              (when (and record.summary-label (engine.element? record.summary-label.root))
                (basic.set-text record.summary-label (summary-text record)))
              (refresh-header-tools record)
              (when (not record.scheme) (show-symbol record))))
        ;; Egal ob sich das Dokument geändert hat: Eine Vorschau kann von selbst enden (Vorhören abgelaufen); der
        ;; Stand einer Aktionszeile ändert sich mit einem Auftrag. Der Vorschauwert der Zeitleiste
        ;; folgt der Marke, ohne dass die Szene sich ändert (`:live-stamp`).
        (when (and record.live-stamp (not= (record.live-stamp) record.live-seen))
          (set record.live-seen (record.live-stamp))
          (each [_ row (ipairs record.rows)] (sync-row row false)))
        (when doc (sync-preview record) (sync-action record))))
      (sync-parameter record)))

;; --- Inspektor ---

(fn end-drag-group [record]
  "Schließt die Gruppe eines Wertziehens (ein Geschichtsschritt vom Drücken bis zum Loslassen). Ein Abbruch oder ein Zug
  ohne Wirkung (documents.group-changed?: kein Befehl oder alle zusammen ohne Wirkung) nimmt sie ganz zurück (in jedem
  Inspektor, ohne den Text des Dokuments zu bilden). Hat der Schreibhaken den Zug übernommen
  (Aufnahme), gab es keine Gruppe des Szenendokuments; ein Abbruch wird gezählt, damit der Schreiber seine eigene Gruppe
  zurücknehmen kann."
  (let [row record.drag-row]
    (when row
      (set record.drag-row nil)
      (let [widget row.widget
            grouped (not= false record.drag-grouped)
            cancelled (and widget widget.drag-cancelled)
            settle (or record.settle-field (and record.scheme record.scheme.settle-field))]
        (set record.drag-grouped nil)
        (when cancelled
          (set record.drag-cancelled-total (+ (or record.drag-cancelled-total 0) 1)))
        ;; Erbe: Die Quelle darf den Zug noch in seiner Gruppe abschließen (ein Wert, der auf dem geerbten endet, erbt
        ;; wieder; ein Schritt der Geschichte). Vertrag: gui-widgets-inspektor.md, „Erbe je Feld“.
        (when (and settle grouped (not cancelled) row.doc)
          (let [command (settle row.doc.data row.unit row.component row.name row.occurrence)]
            (when command (documents.run row.doc command))))
        (let [aborted (or cancelled
                          (and grouped (not (documents.group-changed? row.doc))))]
          (when widget (set widget.drag-cancelled nil))
          (if aborted
              (do (when grouped (bind.cancel-group row.bind))
                  (sync-row row true))
              (when grouped (bind.end-group row.bind))))))))

(fn cancel-drag-widget [widget]
  "Markiert den Zug eines Widgets als abgebrochen und beendet ihn (Zahlen- und Vektorfeld). Escape nimmt so den Zug
  ganz zurück, ohne einen Eintrag im Verlauf."
  (when widget
    (set widget.drag-cancelled true)
    (set widget.value-drag false)
    (set widget.hold-target nil)
    (set widget.dragging nil)
    (set widget.drag-from nil)))

(fn dragging-row [record]
  "Die Zeile des Inspektors, an der gerade eine Zeigergeste läuft (Zahlenzug, gehaltener Pfeil). Der offene Farbwähler
  bleibt ausgenommen: Sein Escape schließt ihn selbst. Das Vektorfeld setzt beim Druck nur `drag-from` (gezogen wird
  erst nach der Ziehschwelle, `dragging`); für den Abbruch zählt die gedrückte Taste schon, sonst schriebe das
  Weiterziehen nach Escape die Komponente. `row-dragging?` bleibt ohne
  `drag-from`: Erst der Zug öffnet die Gruppe."
  (accumulate [found nil _ row (ipairs record.rows) &until found]
    (when (and (not= row.kind :color)
               (or (row-dragging? row) (and row.widget (not= row.widget.drag-from nil))))
      row)))

(fn handle-drag-escape [record]
  "Escape während eines Inspektorzugs (Ziehen am Wert, gehaltener Pfeil): Der Zug endet als Abbruch, der Wert vor dem
  Zug kommt über die zurückgenommene Gruppe zurück (kein Undo-Eintrag). Den offenen Farbwähler schließt sein eigenes
  Escape; hier bleibt er ausgenommen. Gekoppelt ist der Abbruch an die laufende Zeigergeste, nicht erst an die geöffnete
  Gruppe: Escape zwischen Druck und erstem Schreibschritt nahm den Zug sonst nicht zurück, und Weiterziehen änderte den
  Wert trotzdem. Die Taste gilt danach im Schritt als verbraucht, damit die Szene sie nicht auch
  nimmt."
  (when (or (and record.drag-row (not= record.drag-row.kind :color)) (dragging-row record))
    (var escape false)
    (for [index 1 (engine.ui-event-count) &until escape]
      (let [(kind _target _related _button _x _y _dx _dy _wx _wy key) (engine.ui-event index)]
        (when (and (= kind :key) (= key 41)) (set escape true))))
    (when escape
      (let [row (or record.drag-row (dragging-row record))]
        (when row
          (set drag-escape-step (engine.raw.engine_step_number))
          (cancel-drag-widget row.widget)
          (if (= row record.drag-row)
              (end-drag-group record)
              ;; Noch keine Gruppe: Die Zeile zeigt wieder ihren Wert, der nächste Zug beginnt frisch.
              (sync-row row true)))))))

(fn escape-taken? []
  "Ob ein Zug des Inspektors in diesem Schritt Escape verbraucht hat: dann bricht die Szene weder die Auswahl ab noch
  geht sie im Isoliermodus eine Ebene hinaus. Ein Zug einer Verweisliste zählt ebenso (deren eigene Marke)."
  (or (= drag-escape-step (engine.raw.engine_step_number))
      (refs :escape-taken?)
      ;; Ein Dateizug aus dem Dock (Kachelansicht), den Escape abgebrochen hat.
      ((. (require :ui_widgets_data_tiles) :escape-taken?))))

(fn drop-row-callbacks [record row]
  "Nimmt die Rückrufe einer abgeräumten Zeile aus der Tabelle des Skripts (sonst wüchse sie mit jedem Neubau)."
  (let [callbacks record.callbacks]
    (when callbacks
      (tset callbacks row.change-name nil)
      (tset callbacks row.reset-name nil)
      (tset callbacks row.pick-name nil)
      (when row.key-name (tset callbacks row.key-name nil))
      (when row.material-pick-name (tset callbacks row.material-pick-name nil))
      (tset callbacks row.error-name nil)
      (tset callbacks (. row :play-name) nil)
      (tset callbacks (. row :stop-name) nil)
      (refs :uninstall row callbacks)
      (when (= row.kind :tags)
        (tset callbacks row.add-name nil)
        (tset callbacks row.suggest-name nil)
        (each [index _ (ipairs (or row.tag-callbacks []))]
          (tset callbacks (.. row.change-name ".tag" index) nil))))))

(fn remove-rows [record]
  (end-drag-group record)
  (each [_ row (ipairs record.rows)]
    (drop-row-callbacks record row)
    (remove-widget row))
  (each [_ item (ipairs record.headings)]
    (when (and item.root (engine.element? item.root)) (engine.remove-element item.root)))
  (each [_ item (ipairs (or record.sections []))]
    (when (and item.root (engine.element? item.root)) (engine.remove-element item.root)))
  (set record.rows [])
  ;; Getönte Köpfe sind fort; nur das Symbol der Entity im Kopf bleibt (es wird nicht neu gebaut).
  (let [icon (and record.symbol-button (or record.symbol-button.icon record.symbol-button.root))
        kept (and record.tinted icon (. record.tinted icon))]
    (set record.tinted (if kept {icon kept} {})))
  (set record.headings [])
  (set record.sections [])
  (set record.heading-elements [])
  (set record.tool-map {})
  (set record.add-button nil)
  record)

(fn section-key [component _occurrence]
  "Schlüssel eines Abschnitts für den Klappzustand: der Komponentenname als Text (das Dokument führt Zeichenketten,
  Aufrufer oft Wörter). Die Nummer des Vorkommens gehört nicht dazu: Nach Entfernen oder
  Anhängen wandern die Nummern, ein gemerkter Zustand ginge auf den falschen Abschnitt. So klappen die Vorkommen einer
  Art gemeinsam, und der Zustand wandert mit."
  (tostring component))

(fn section-collapsed? [record component occurrence]
  (= true (. record.collapsed (section-key component occurrence))))

(fn section-height [record group items]
  "Höhe eines Abschnitts: Kopfzeile und (offen) die Zeilen mit ihren Abständen; items ist die Folge der Zeilen aus
  group-ui :layout (Felder mit ihrer Höhe, Tag-Zeilen wachsen mit ihren Chipzeilen, und die Überschriften der Gruppen)."
  (let [heading-height (metrics.get :section-header-height)]
    (if (section-collapsed? record group.component group.occurrence)
        heading-height
        (+ heading-height
           (accumulate [total 0 _ item (ipairs items)] (+ total item.height (row-gap)))))))

(fn menu-entries [record group tools]
  "Einträge des Menüs „⋮“ eines Kopfs: die Werkzeuge mit Platz :menu, Zurücksetzen (gesperrt ohne Abweichung) und
  „Quelltext öffnen“, wenn es etwas zu öffnen gibt (:source?). Leer: kein Knopf „⋮“."
  (let [items []]
    (each [_ tool (ipairs tools)]
      (let [place (header-place tool)]
        (when (or (= place :menu) (= place :changed))
          ;; Das Entfernen steht abgesetzt am Ende der Werkzeuge, vor „Quelltext öffnen“ nur durch einen Trenner.
          (when (and (= tool.id :remove) (> (length items) 0)) (table.insert items {:separator true}))
          (table.insert items {:id (tostring tool.id) :label (or tool.label tool.hint (tostring tool.id))
                               :symbol tool.symbol
                               :enabled (or (= place :menu) (tool-shown? tool))}))))
    (when (not (or record.scheme group.extra (and record.source? (not (record.source? group)))))
      (table.insert items {:id "_source" :label (t :w.editor.source_open) :symbol "script"}))
    ;; Steht nur Zurücksetzen darin, gibt es kein Menü: Der Knopf daneben genügt (Lage, Körper ohne Quelle).
    (if (accumulate [other false _ tool (ipairs tools) &until other] (= (header-place tool) :menu))
        items
        (> (length items) 0)
        (if (= (. items (length items) :id) "_source") items [])
        items)))

(fn build-header-tools [record group x y w h]
  "Werkzeugknöpfe rechts in der Kopfzeile als flache Symbolknöpfe neben dem Kopf (Geschwister,
  damit der Kopf seine Klicks behält). :header-tools liefert je Komponente {:id :symbol :hint :label :place :changed?};
  sichtbar stehen nur „⋮“ ganz rechts (seltene Aktionen, „Komponente entfernen“ und „Quelltext öffnen“ im Menü, wie
  Unity und Godot) und davor Zurücksetzen, solange die Komponente abweicht. Ein Klick meldet :on-tool (Eintrag Werkzeug
  Komponente Einheit), eine Wahl im Menü ebenso oder :on-source."
  (let [tools (or (and record.header-tools (record.header-tools group.component record.unit group.occurrence)) [])
        size (metrics.get :toolbar-button-width)
        inset (metrics.get :gap-small)
        built []
        visible (icollect [_ tool (ipairs tools)] (when (not= (header-place tool) :menu) tool))
        entries (menu-entries record group tools)
        ;; Von rechts: „⋮“, dann die übrigen sichtbaren (Zurücksetzen, Sperre, „+ Quelle“).
        ordered (let [first [] rest []]
                  (each [_ tool (ipairs visible)] (table.insert rest tool))
                  (when (> (length entries) 0) (table.insert first {:id :_more :symbol "more" :more true
                                                                   :hint (t :w.editor.more)}))
                  (each [_ tool (ipairs rest)] (table.insert first tool))
                  first)]
    (each [index tool (ipairs ordered)]
      (let [bx (- (+ x w) inset (* index size))
            ;; Quadratisch und senkrecht mittig im Kopf.
            button (basic.button {:parent (or record.body record.root)
                                  :rect [bx (+ y (math.floor (/ (- h size) 2))) size size]
                                  :text "" :symbol tool.symbol :symbol-size (metrics.get :icon-size-small)
                                  :on-click (.. record.prefix (if tool.more ".more" ".tool"))})
            flat (engine.style-role :button-flat)]
        (when flat (engine.set-element-style button.root flat))
        (when tool.hint (basic.hint button tool.hint))
        (tset record.tool-map button.root {:id tool.id :component group.component :group group
                                           :occurrence group.occurrence
                                           :entries (when tool.more entries)})
        (when (not (tool-shown? (if tool.more {:place :header} tool)))
          (engine.set-element-hidden button.root true))
        (table.insert record.sections {:kind :tool :root button.root})
        (table.insert built {:button button :index index :tool tool :more tool.more})))
    built))

(fn open-header-menu [record button]
  "Öffnet das Menü „⋮“ eines Kopfs unter seinem Knopf; die Wahl meldet .mehr-wahl."
  (let [info (and button (. record.tool-map button.root))]
    (when (and info info.entries (> (length info.entries) 0))
      (set record.menu-component info.component)
      (set record.menu-occurrence info.occurrence)
      (let [(bx by bw bh) (engine.element-rect button.root)
            ;; Die Einträge zum Zeitpunkt des Öffnens (Zurücksetzen gesperrt ohne Abweichung).
            tools (or (and record.header-tools (record.header-tools info.component record.unit info.occurrence)) [])
            items (menu-entries record info.group tools)]
        (set record.header-menu
             (menus.context {:point [(+ bx bw) (+ by bh)] :area record.area :items items
                             :font record.font :size record.size :side :below :band-under true
                             :on-action (.. record.prefix ".more-choice")}))))))

(fn build-header [record group x y w h index]
  "Kopfzeile eines Abschnitts: Winkel zum Auf- und Zuklappen, das Symbol der Komponente, ihr Anzeigename („Modell“
  für model; der Hinweis nennt Namen und Beschreibung). Ein Klick auf den ganzen Kopf klappt den Abschnitt (wie in
  Godot und Unity); die Werkzeugknöpfe behalten ihre eigene Wirkung. Liefert Wurzelelement, Name und Symbol."
  (let [ids {}
        viewport-y (or record.viewport-y 0)
        collapsed (section-collapsed? record group.component group.occurrence)
        prefix (.. record.prefix ".header" index)
        gap (metrics.get :gap-small)
        info (or (if record.scheme
                     (record.scheme.info group.component)
                     group.label {:label group.label :description ""}
                     (model.component-info group.component record.project))
                 {:label (tostring group.component) :description ""})
        symbol (icon-names.known info.icon)
        ;; Der Winkel steht nicht am Rand des Kopfes, sondern dort, wo die Beschriftungen der Zeilen darunter
        ;; beginnen (Innenabstand der Spalten); der Name folgt mit kleinem Abstand. Der volle
        ;; Winkel in 10 dp ist als Bedienelement zu erkennen.
        inset (or (and record.cols record.cols.inner-x) (metrics.get :padding))
        twisty-width (metrics.get :number-step-symbol)
        source-size 0
        symbol-size (if symbol (metrics.get :icon-size-small) 0)
        symbol-x (+ x inset twisty-width gap)
        name-x (+ symbol-x (if symbol (+ symbol-size gap) 0))
        name-width (math.max 24 (- w (- name-x x) gap))
        header (ui.build-under
                [:box {:id (.. prefix ".row") :style :section-header :rect [x y w h] :layout :free
                       :pointer {:hit true :cursor :pointer}}
                 ;; Der Winkel ist durchlässig wie das Komponentensymbol: Über dem ganzen Kopf trifft der Kopf selbst,
                 ;; damit er überall die HOVER-Fläche der Rolle :section-header trägt und ein Klick auf den Pfeil als
                 ;; Klick auf den Kopf ankommt (der ganze Kopf klappt, wie in Godot und Unity).
                 [:box {:id (.. prefix ".twisty")
                        :rect [(+ x inset) (+ y (math.floor (/ (- h twisty-width) 2))) twisty-width twisty-width]
                        :style :symbol
                        :align-y :center :symbol (if collapsed "chevron-right" "chevron-down")
                        :symbol-size (metrics.get :number-step-symbol) :pointer {:ignore true}}]]
                {:parent (or record.body record.root) :ids ids})
        mark (when symbol
               (let [icon (basic.icon {:parent header
                                       :rect [symbol-x (+ y (math.floor (/ (- h symbol-size) 2))) symbol-size symbol-size]
                                       :symbol symbol :size symbol-size})]
                 (engine.set-element-pointer (. icon :root) {:ignore true})
                 icon))
        ;; Bei mehreren Exemplaren derselben Art nennt der Kopf seine Nummer („Dreher 2“, wie Unity und Godot
        ;; gleiche Komponenten zählen); ein einzelnes bleibt ohne Zahl.
        title (if group.duplicate (.. info.label " " (tostring group.occurrence)) info.label)
        ;; Stufe „Abschnitt“ (Textgröße halbfett, Rolle :section-title) in der Kopfzeile :section-header-height 22,
        ;; wie die Kategorien in Godot.
        name (basic.label {:parent header :rect [name-x y name-width h] :text title :role :section-title
                           :elide true :font record.font :size (metrics.get :font-section)})]
    ;; „Quelltext öffnen“ steht im Menü „⋮“ (nicht als Symbol im Kopf), nur wenn es etwas zu öffnen gibt. Die Knöpfe
    ;; entstehen nach dem Kopf (sonst deckte seine Fläche sie zu), der Name kürzt vor ihnen.
    (local tools (when (not group.extra) (build-header-tools record group x y w h)))
    (local tool-room (+ (metrics.get :gap-small) (* (length (or tools [])) (metrics.get :toolbar-button-width))))
    (basic.set-rect name name-x y (math.max 24 (- w (- name-x x) gap tool-room)) h)
    ;; Der Hinweis am Namen nennt den Namen in der Datei und die Beschreibung der Komponente. Die Nummer
    ;; steht im Kopf, der Hinweis bleibt die Beschreibung.
    (let [shown (tostring group.component)]
      (basic.hint name (or info.description "")
                  {:header (if (= info.label shown) shown (t :w.editor.component_header {:label info.label :name shown}))}))
    (table.insert record.heading-elements
                  {:element header :component group.component :occurrence group.occurrence :mark mark :name-record name
                   :symbol symbol
                   :twisty (. ids (.. prefix ".twisty"))
                   ;; Maße für das Umlegen (set-rect): Offsets zur linken Kante, damit Breite und Lage neu rechnen.
                   :twisty-off inset :twisty-width twisty-width :symbol-off (- symbol-x x)
                   :symbol-size symbol-size :name-off (- name-x x) :gap gap :source-size source-size
                   :tool-room tool-room :tools tools
                   :rel-y (- y viewport-y) :height h})
    (when mark (tint-symbol record (. mark :root) symbol group.component :symbol))
    (values header (. name :label) nil)))

(fn place-header [record entry x y w h]
  "Legt einen vorhandenen Abschnittskopf um (ohne Neubau): Rahmen, Winkel, Symbol, Name, Quelltextsymbol und die
  Werkzeugknöpfe rechts."
  (engine.set-element-rect entry.element x y w h)
  (when (and entry.twisty (engine.element? entry.twisty))
    (engine.set-element-rect entry.twisty (+ x entry.twisty-off)
                             (+ y (math.floor (/ (- h entry.twisty-width) 2)))
                             entry.twisty-width entry.twisty-width))
  (when (and entry.mark (engine.element? entry.mark.root) (> entry.symbol-size 0))
    (engine.set-element-rect entry.mark.root (+ x entry.symbol-off)
                             (+ y (math.floor (/ (- h entry.symbol-size) 2)))
                             entry.symbol-size entry.symbol-size))
  (basic.set-rect entry.name-record (+ x entry.name-off) y
                  (math.max 24 (- w entry.name-off entry.gap (or entry.tool-room 0))) h)
  (let [size (metrics.get :toolbar-button-width)
        inset (metrics.get :gap-small)]
    (each [_ tool (ipairs (or entry.tools []))]
      (basic.set-rect tool.button (- (+ x w) inset (* tool.index size)) (+ y (math.floor (/ (- h size) 2))) size size))))

(fn end-button-rect [x w slot count]
  "Lage eines Knopfs unter den Abschnitten: count Knöpfe teilen sich die Zeile zu gleichen Teilen."
  (let [pad (metrics.get :padding)
        between (metrics.get :gap)
        inner (math.max 1 (- w (* 2 pad)))
        count (math.max 1 (or count 1))
        width (math.max 1 (math.floor (/ (- inner (* (- count 1) between)) count)))
        slot (or slot 1)]
    (values (+ x pad (* (- slot 1) (+ width between)))
            (if (= slot count) (math.max 1 (- (+ x pad inner) (+ x pad (* (- slot 1) (+ width between))))) width))))

(fn place-section [record item x vy w]
  "Legt eine Abschnittsfläche, ein Trefferband oder den Knopf „+ Komponente“ um; die Werkzeugknöpfe der Köpfe setzt
  place-header."
  (when (and item.root (engine.element? item.root))
    (let [y (+ vy (or item.rel-y 0))
          pad (metrics.get :padding)]
      (if (= item.kind :add)
          (let [(bx bw) (end-button-rect x w item.slot item.count)]
            (engine.set-element-rect item.root bx y bw (or item.height 0)))
          (= item.kind :section)
          (engine.set-element-rect item.root x y w (or item.height 0))
          (= item.kind :hit)
          (engine.set-element-rect item.root x y w (or item.height 0))
          nil))))

(fn filtered-plan [record plan]
  "Der Plan nach dem Filter der Sitzung; ohne Filtertext der Plan selbst. Der gezeigte Wert eines Felds ist der
  Wert aus dem Dokument (sonst die Vorgabe des Schemas) als Text; eine Auswahl mit :labels zählt auch mit der
  Beschriftung, die das Feld zeigt („Deckend“ findet blend=opaque)."
  (if (= (or record.filter "") "")
      plan
      (model.filter-plan plan record.filter
                         (fn [group field]
                           (let [line (scheme-line record group.component)
                                 value (documents.value-at record.doc record.unit line field.name group.occurrence)
                                 shown (shown-value record record.inner line field field.name value)
                                 text (model.value-text (model.editor-kind field) field shown)
                                 label (and field.labels (not= shown nil) (. field.labels shown))]
                             (if label (.. text " " label) text)))
                         record.project)))

(fn row-field-height [record group field]
  "Höhe einer Feldzeile: die Feldhöhe, bei Tags die Höhe ihrer Chipzeilen und des Felds darunter. Der Wert kommt wie
  beim Anzeigen aus dem Dokument, sonst aus der Vorlage."
  (+ (stack-line record)
     (if (= (model.editor-kind field) :entities)
         (let [line (scheme-line record group.component)
               value (and record.doc (documents.value-at record.doc record.unit line field.name group.occurrence))
               probe {:kind :entities :doc record.doc :unit record.unit :component line
                      :occurrence group.occurrence :name field.name}]
           (refs :list-height (length (refs :items-of probe value))))
         (= (model.editor-kind field) :tags)
         (let [line (scheme-line record group.component)
               value (and record.doc (documents.value-at record.doc record.unit line field.name group.occurrence))
               shown (shown-value record record.inner line field field.name value)]
           (tag-ui :tags-height record line field shown))
         (field-row-height))))

(fn build-group [record group index x start w vy heading-height gap]
  "Baut einen Abschnitt: Fläche (jeder zweite), Kopfzeile und die Zeilen seiner Felder. Liefert den neuen Cursor."
  (var cursor start)
  (let [heights (icollect [_ field (ipairs group.fields)] (row-field-height record group field))
        items (group-ui :layout record group heights (field-row-height))
        height (section-height record group items)
        collapsed (section-collapsed? record group.component group.occurrence)]
    ;; Jeder zweite Abschnitt liegt auf einer leicht abgesetzten Fläche; die Kopfzeile sitzt darüber.
    (when (= 0 (% index 2))
      (let [background (ui.build-under
                        [:box {:id (.. record.prefix ".section" index)
                               :style :section :rect [x cursor w height]
                               :pointer {:ignore true}}]
                        {:parent record.body})]
        (table.insert record.sections {:kind :section :root background
                                       :rel-y (- cursor vy) :height height})))
    (let [(header name-id source) (build-header record group x cursor w heading-height index)]
      ;; Der Kopf steht in `headings` (mit Beschriftung für Abfragen); `remove-rows` nimmt ihn dort heraus.
      (table.insert record.headings {:root header :label name-id :source source
                                     :component group.component}))
    (set cursor (+ cursor heading-height))
    (when (not collapsed)
      (each [_ item (ipairs items)]
        (if item.head
            (do (group-ui :build-head record group item x cursor w item.height index)
                (set cursor (+ cursor item.height (row-gap))))
            (let [field item.field
                  field-h item.height]
              ;; Ein Treffer des Filters liegt auf einem Band (ruhig, Rolle :filter-hit).
              (when (and group.hits (. group.hits field.name))
                (let [stripe (ui.build-under
                            [:box {:id (.. record.prefix ".hit" (+ 1 (length record.sections)))
                                   :style :filter-hit :rect [x cursor w field-h]
                                   :pointer {:ignore true}}]
                            {:parent record.body})]
                  (table.insert record.sections {:kind :hit :root stripe
                                                 :rel-y (- cursor vy) :height field-h})))
              (table.insert record.rows (make-row record {:component group.component :field field
                                                          :occurrence group.occurrence :duplicate group.duplicate
                                                          :step (and record.scheme field.step)}
                                                  x cursor w field-h))
              (set cursor (+ cursor field-h (row-gap)))))))
    cursor))

(fn build-end-buttons [record plan x start w vy gap]
  "„+ Komponente“ unter dem letzten Abschnitt, ein Knopf über die ganze Breite."
  (let [add? (not= nil record.on-add)
        count (if add? 1 0)
        height (metrics.get :button-height)
        y (+ start gap)]
    (var slot 0)
    (fn place [text callback]
      (set slot (+ slot 1))
      (let [(bx bw) (end-button-rect x w slot count)
            button (basic.button {:parent record.body :rect [bx y bw height] :text text :on-click callback})]
        (table.insert record.sections {:kind :add :root button.root :rel-y (- y vy) :height height
                                       :slot slot :count count})
        button))
    (when add?
      (set record.add-button (place (t :w.editor.add_component) (.. record.prefix ".new"))))
    (if (> count 0) (+ start gap height gap) start)))

(fn finish-rows [record w cursor vy]
  "Schließt einen Bau oder ein Anhängen ab: Inhaltshöhe, Mindestmaß der Fläche, frische Rückrufe, Abgleich."
  (set record.content-height (math.max 1 (- cursor vy)))
  (when (and record.body (engine.element? record.body))
    (engine.set-element-min-size record.body w (math.max 1 cursor)))
  (set record.revision -1)
  ;; Die neuen Zeilen tragen neue Rückrufnamen: Der nächste Schritt legt sie in die Tabelle des Skripts. Bis dahin
  ;; blieb nach einem Neubau im selben Inspektor (Abschnitt auf- und zuklappen, set-unit, refresh) die gemerkte
  ;; Tabelle stehen, und die Zeilen schrieben nichts mehr.
  (set record.callbacks nil)
  (sync-record record))

(fn remove-end-buttons [record]
  "Nimmt die Knöpfe unter den Abschnitten ab („+ Komponente“), damit ein neuer Abschnitt davor
  eingehängt werden kann."
  (let [keep []]
    (each [_ item (ipairs (or record.sections []))]
      (if (= item.kind :add)
          (when (and item.root (engine.element? item.root)) (engine.remove-element item.root))
          (table.insert keep item)))
    (set record.sections keep)
    (set record.add-button nil))
  record)

(set build-rows
     (fn [record]
  (remove-rows record)
  ;; Block der Vorlage (:template des Aufrufers), einmal je Bau.
  (set record.template (and record.template-of record.unit (record.template-of record.unit)))
  (let [plan (filtered-plan record (plan-of record))
        ;; Die Zeilen liegen im Inhaltsbereich des Rollbereichs. Rechtecke sind absolute Flächenkoordinaten;
        ;; der Ursprung ist deshalb die obere linke Ecke des Rollbereichs, nicht 0/0.
        (vx vy vw _) (engine.element-rect record.viewport)
        _ (set record.viewport-y vy)
        w (math.max 1 vw)
        x vx
        heading-height (metrics.get :section-header-height)
        gap (metrics.get :gap)]
    (set record.body-width w)
    (set record.cols (inspector-columns record plan w))
    (var cursor vy)
    (var index 0)
    (each [_ group (ipairs plan)]
      (set index (+ index 1))
      (set cursor (build-group record group index x cursor w vy heading-height gap)))
    (set record.rows-end (- cursor vy))
    (set cursor (build-end-buttons record plan x cursor w vy gap))
    (finish-rows record w cursor vy))))

;; Eine hinzugefügte Komponente hängt nur ihren Abschnitt an, statt den ganzen Inspektor neu
;; zu bauen (rund 1.000 Elemente je „+ Komponente“). Nur die zwei Knöpfe unter den Abschnitten entstehen neu.
(fn needs-rebuild? [record cols]
  "Ob das Umlegen Teile verlangt, die es nicht gibt (Einheiten- oder Dateiwahlspalte kam hinzu); dann baut der
  Aufrufer den Inspektor lieber neu."
  ;; Der Wechsel zwischen Beschriftung daneben und darüber ändert die Höhe jeder Zeile: neu bauen.
  (var missing (and record.cols (not= (= true record.cols.stacked) (= true cols.stacked))))
  (each [_ row (ipairs record.rows) &until missing]
    (when (and (> cols.unit 0) (> (length (or row.unit-text "")) 0)
               (not (and row.unit-label (engine.element? row.unit-label.root))))
      (set missing true)))
  (when (and cols.picker record.on-pick)
    (each [_ row (ipairs record.rows) &until missing]
      (when (and (= row.kind :asset) (not row.pick)) (set missing true))))
  missing)

(fn same-columns? [a b]
  "Ob zwei Spaltenmaße dieselben Kanten ergeben. Eine neue Spalte (etwa die Dateiwahl eines Modells) verschiebt die
  Kanten aller Zeilen; vorhandene Zeilen mit den alten Kanten bleiben dann nicht stehen."
  (and (= a.label b.label) (= a.editor b.editor) (= a.unit b.unit) (= a.indicator b.indicator)
       (= a.reset b.reset) (= a.key b.key) (= a.pick b.pick) (= a.picker b.picker)
       (= a.inner-x b.inner-x) (= a.inner-w b.inner-w) (= a.stacked b.stacked)))

(set append-section
     (fn [record component]
  "Hängt den Abschnitt der zuletzt hinzugefügten Komponente an, statt den ganzen Inspektor neu zu bauen. Liefert
  false, wenn der Abschnitt nicht der letzte der Komponenten ist oder ein Filter läuft; dann baut
  der Aufrufer neu. Ein Anhang hinter den Komponenten (etwa „Materialien“ aus :extra-plan) wird abgeräumt und hinter
  dem neuen Abschnitt neu gebaut — er ist wenige Zeilen."
  (if (or record.scheme (not= (or record.filter "") ""))
      false
      (let [(components extras) (merge-extras (model.row-plan record.doc.data record.unit record.explicit record.template)
                                              (if record.extra-plan
                                                  (or (record.extra-plan record.doc.data record.unit) [])
                                                  []))
            ;; Eigene Abschnitte der Zusätze stehen hinter den Komponenten; der letzte Abschnitt einer Komponente
            ;; steht davor.
            components (icollect [i group (ipairs components)] (when (<= i (- (length components) (length extras))) group))
            last-component (and (> (length components) 0) (. components (length components)))]
        (if (and last-component (= (tostring last-component.component) (tostring component)) record.rows-end)
            (let [(vx vy vw _) (engine.element-rect record.viewport)
                  _ (set record.viewport-y vy)
                  w (math.max 1 vw)
                  x vx
                  heading-height (metrics.get :section-header-height)
                  gap (metrics.get :gap)
                  ;; Der neue Plan kann eine Spalte mitbringen (etwa die Dateiwahl eines Modells). Dann behielten die
                  ;; vorhandenen Zeilen ihre alten Kanten; in diesem Fall baut der Aufrufer voll neu.
                  cols (inspector-columns record (filtered-plan record (plan-of record)) w)
                  tail {}]
              (if (or (needs-rebuild? record cols)
                      (and record.cols (not (same-columns? record.cols cols))))
                  false
                  (do
                    (each [_ group (ipairs extras)] (tset tail (tostring group.component) true))
                    ;; Die Einfügestelle ist der Beginn des Anhangs, sonst das Ende der Zeilen.
                    (var insert-y nil)
                    (each [_ row (ipairs record.rows)]
                      (when (and (. tail (tostring row.component))
                                 (or (not insert-y) (< (or row.rel-y 1e9) insert-y)))
                        (set insert-y (or row.rel-y 0))))
                    (each [_ entry (ipairs record.heading-elements)]
                      (when (and (. tail (tostring entry.component))
                                 (or (not insert-y) (< (or entry.rel-y 1e9) insert-y)))
                        (set insert-y (or entry.rel-y 0))))
                    (when (not insert-y) (set insert-y record.rows-end))
                    ;; Zeilen und Köpfe des Anhangs abräumen.
                    (let [keep-rows []
                          keep-headings []]
                      (each [_ row (ipairs record.rows)]
                        (if (. tail (tostring row.component))
                            (do (drop-row-callbacks record row) (remove-widget row))
                            (table.insert keep-rows row)))
                      (each [_ entry (ipairs record.heading-elements)]
                        (if (. tail (tostring entry.component))
                            (when (and entry.element (engine.element? entry.element))
                              (engine.remove-element entry.element))
                            (table.insert keep-headings entry)))
                      (set record.rows keep-rows)
                      (set record.heading-elements keep-headings))
                    ;; Flächen und Trefferbänder ab der Einfügestelle (die des Anhangs).
                    (let [keep []]
                      (each [_ item (ipairs (or record.sections []))]
                        (if (and (not= item.kind :add) (>= (or item.rel-y 0) insert-y))
                            (when (and item.root (engine.element? item.root)) (engine.remove-element item.root))
                            (table.insert keep item)))
                      (set record.sections keep))
                    (remove-end-buttons record)
                    (set record.body-width w)
                    (set record.cols cols)
                    (var cursor (+ vy insert-y))
                    (set cursor (build-group record last-component (length components) x cursor w vy heading-height gap))
                    (each [i group (ipairs extras)]
                      (set cursor (build-group record group (+ (length components) i) x cursor w vy heading-height gap)))
                    (set record.rows-end (- cursor vy))
                    (set cursor (build-end-buttons record (plan-of record) x cursor w vy gap))
                    (finish-rows record w cursor vy)
                    true)))
            false)))))

(fn place-viewport [record]
  "Setzt den Rollbereich unter den Kopf, bei offenem Filter unter die Filterzeile."
  (let [(x y w h) (table.unpack record.rect)
        header-height (head-height record)
        status-height (metrics.get :row-height)
        field (+ (metrics.get :field-height) (metrics.get :gap))
        top (+ header-height (if record.filter-open field 0))]
    (let [rect [x (+ y top) (math.max 1 (- w record.bar-width))
                (math.max 1 (- h top status-height))]]
      (set record.viewport-rect rect)
      (engine.set-element-rect record.viewport (table.unpack rect)))
    record))

(fn set-filter-open [record open]
  "Blendet die Filterzeile ein oder aus. Beim Ausblenden fällt der Filter fort; die Zeilen werden neu gelegt."
  (let [open (= open true)]
    (when (not= open record.filter-open)
      (set record.filter-open open)
      ;; Das Feld entsteht erst beim ersten Öffnen (es zählt in den Kennungen der Felder des Inspektors mit).
      (when (and open (not record.filter-field))
        (let [(x y w _) (table.unpack record.rect)
              pad (metrics.get :padding)]
          (set record.filter-field
               (form.text-field {:parent record.root
                                 :rect [(+ x pad) (+ y (head-height record)) (- w (* 2 pad)) (metrics.get :field-height)]
                                 :text "" :placeholder (t :w.editor.filter_placeholder)
                                 :on-change (.. record.prefix ".filter") :font record.font :size record.size}))
          (set record.callbacks nil)))
      (when record.filter-field (engine.set-element-hidden record.filter-field.root (not open)))
      (when record.search-button (basic.set-selected record.search-button open))
      (if open
          (engine.focus-element record.filter-field.field)
          (when (not= (or record.filter "") "")
            (set record.filter "")
            (when record.filter-field (engine.set-element-text record.filter-field.field ""))))
      (place-viewport record)
      (build-rows record))
    record))

(fn set-filter [record text]
  "Setzt den Filtertext (öffnet die Zeile bei Bedarf) und legt die Zeilen neu; Treffer stehen auf einem Band."
  (let [text (or text "")]
    (when (and (> (length text) 0) (not record.filter-open)) (set-filter-open record true))
    (when record.filter-field (engine.set-element-text record.filter-field.field text))
    (set record.filter text)
    (build-rows record)
    record))

(fn inspector [options]
  "Baut einen Inspektor für die Einheiten eines Dokuments. options: :parent :rect :doc :unit :components
  (für ein Kind einer Vorlage) :font :size :label-width :on-change :on-component (Rückrufname des Quelltextsymbols,
  wenn :on-source fehlt; der Klick auf den Kopf selbst klappt den Abschnitt) :on-source (Rückrufname des
  Quelltextsymbols im Kopf; ohne Angabe gilt :on-component) :source? (Funktion Gruppe → wahr, wenn der Kopf das
  Quelltextsymbol trägt; ohne Angabe trägt ihn jeder Kopf) :collapsed (gemeinsame Tabelle des Klappzustands je
  Komponentenart) :area;
  :header-tools (Funktion Komponente Einheit Vorkommen -> [{:id :symbol :hint}]) mit :on-tool (Eintrag Werkzeug
  Komponente Einheit Vorkommen) und :on-add (Knopf „+ Komponente“ unter den Abschnitten, meldet (Eintrag Einheit));
  :on-back (Rückrufname)
  setzt links im Kopf einen Zurück-Pfeil wie in Godot (der Modellreiter führt damit zur Szene zurück), ohne ihn trägt
  der Kopf keinen. Der Kopf steht fest
  oben, der Status fest
  unten; dazwischen rollt der Inhalt senkrecht, statt über den Rand zu laufen. Die Zeilen schrumpfen zuerst
  ihre Beschriftung („…“) und dann ihr Feld bis zur Mindestbreite aus dem Thema."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 460 360]))
        prefix (next-prefix :inspector)
        pad (metrics.get :padding)
        header-height (metrics.get :title-height)
        status-height (metrics.get :row-height)
        bar-width (if (= opts.scrollbar false) 0 (metrics.get :scrollbar-width))
        scroll-height (math.max 1 (- h header-height status-height))
        root (ui.build-under [:box {:id (.. prefix ".root") :style :panel :rect [x y w h] :clip true}]
                              {:parent opts.parent})
        record {:kind :inspector :prefix prefix :root root :rect [x y w h]
                :doc opts.doc :unit opts.unit :explicit opts.components :inner false
                :table nil :key nil :bar-width bar-width :body-width (math.max 1 (- w bar-width))
                :font opts.font :size (or opts.size (metrics.get :font-body))
                :label-width (or opts.label-width (metrics.get :inspector-label-width))
                :on-change opts.on-change :on-component opts.on-component :on-source opts.on-source
                :source? opts.source?
                ;; true oder Funktion Zeile Pfad → {:ok}|nil; Dateizug aus dem Dock auf Asset-Felder.
                :file-drop opts.file-drop :file-drag nil :drop-box nil :drop-shown false
                :on-pick opts.on-pick :project opts.project :on-symbol opts.on-symbol :filter "" :filter-open false
                ;; Funktion Symbol Komponente → Rollenname oder nil (Farbe je Art).
                :symbol-role opts.symbol-role
                :on-suggest opts.on-suggest
                ;; Verweise: Rückruf (Inspektor Zeile Weg) für ▾ (:menu) und Pipette (:pipette).
                :on-reference opts.on-reference :reference-known? opts.reference-known?
                :area (or opts.area DEFAULT-AREA)
                :header-tools opts.header-tools :on-tool opts.on-tool :on-add opts.on-add :on-back opts.on-back
                :tool-map {}
                ;; (Funktion Komponente Einheit -> Grund | nil) schützt eine Komponente vor dem Schreiben.
                :read-only opts.read-only
                ;; (Funktion Einheit -> Block der Vorlage | nil): Ohne eigene Zeile gilt der Wert der Vorlage.
                :template-of opts.template
                :scheme opts.scheme
                ;; Zusätzliche Abschnitte je Einheit („Materialien“ je Teil) und ihre beiden Rückrufe.
                :extra-plan opts.extra-plan
                :on-material-open opts.on-material-open
                :on-material-pick opts.on-material-pick
                :field-state opts.field-state :reset-hint opts.reset-hint :settle-field opts.settle-field
                :cleanup-field opts.cleanup-field
                ;; :field-mark (Funktion Dokument Einheit Komponente Feld Vorkommen → {:symbol :hint} oder nil): ein
                ;; Zeichen am Feld mit Hinweis, dem Stand des Dokuments folgend.
                :field-mark opts.field-mark
                ;; Die Raute am Feld (Funktion Dokument Einheit Komponente Feld Vorkommen → {:hint :enabled}
                ;; oder nil; `:on-key` (Funktion Inspektor Zeile) schreibt den Schlüssel), der Vorschauwert
                ;; (:live-of gleiche Form → {:value :hint}; :live-stamp wechselt, wenn er sich ändern kann) und ein
                ;; Schreibhaken für die Aufnahme (:field-write Funktion Zeile Wert Rohwert → {:ok} oder {:ok false
                ;; :reason}; nil schreibt wie gewohnt; :field-write-claims Funktion Zeile → wahr, wenn der Haken den
                ;; Zug übernimmt — dann keine Gruppe des Szenendokuments; :field-reset-blocked Funktion Zeile →
                ;; Grund, aus dem der Rücksetzpfeil bei Aufnahme nicht schreibt).
                :key-of opts.key-of :on-key opts.on-key
                :live-of opts.live-of :live-stamp opts.live-stamp
                :field-write opts.field-write :field-write-claims opts.field-write-claims
                :field-reset-blocked opts.field-reset-blocked
                ;; Pfeil bei Abweichung von der Vorgabe des Schemas (nur Inspektoren mit echten
                ;; Vorgaben), sonst bei Abweichung vom Ausgangswert (reset-mode).
                :reset-to-default (= opts.reset-to-default true)
                ;; Vorhören einer Klangdatei (Komponente audio): der Aufrufer spielt, hält an, nennt Dauer/Zustand und
                ;; liest den Stimmzustand (für das Ende einer Vorschau von selbst).
                :preview-play opts.preview-play :preview-stop opts.preview-stop
                :preview-info opts.preview-info :preview-path opts.preview-path
                :preview-voice opts.preview-voice
                ;; Eine Zeile mit Knopf und Stand (etwa „Backen“); der Aufrufer führt aus und nennt den Text.
                :action-run opts.action-run :action-info opts.action-info
                :rows [] :headings [] :sections [] :heading-elements [] :bindings [] :callbacks nil :revision -1
                ;; Der Klappzustand gehört dem Aufrufer (je Komponentenart gemerkt) und überlebt den Neubau
                ;; des Inspektors beim Wechsel der Auswahl; ohne Angabe führt ihn der Eintrag selbst.
                :collapsed (or opts.collapsed {}) :body nil :viewport nil :scroll nil :content-height 0
                :error nil}]
    (when (and record.doc record.unit)
      ;; Ein Exemplar einer Vorlage trägt die Spalte „überschrieben“ für seine eigenen Zeilen.
      (when (not record.scheme)
        (let [(block _inner) (model.block-of record.doc.data record.unit)]
          (set record.exemplar (and block block.prefab true))))
      ;; Rechts im Kopf stehen die Lupe (Filter an und aus) und, wenn der Aufrufer es will, das Symbol der Entity
      ;; im Szenenbaum (ein Klick wählt ein anderes); der Name nimmt den Rest.
      ;; Nach Unity: Im Kopf einer Entity (mit Symbolwahl, also im Szeneneditor) ist der
      ;; Name ein bearbeitbares Feld in der Stufe Titel, davor das Symbol, rechts die Lupe, beide flach; darunter gedämpft
      ;; „Entity · n Komponenten“. Die Komponenten bleiben Balken.
      (set record.summary (or (and opts.on-symbol (not record.scheme) true)
                              (and record.scheme record.scheme.summary true)))
      ;; `:scheme :symbol` (Funktion Dokument Einheit → Name oder nil) setzt ein kleines Symbol vor den Titel
      ;; (Godot: Symbol der Ressource im Kopf); ohne Angabe entsteht kein Element.
      (set record.scheme-symbol (and record.scheme record.scheme.symbol
                                     (icon-names.known (record.scheme.symbol record.doc.data record.unit))))
      (let [button (metrics.get :toolbar-button-width)
            ;; Werkzeugknöpfe im Kopf sind flache Symbolknöpfe (`:toolbar-button-width`, 18) mittig im Kopfband
            ;; (`:title-height` 26), oben und unten 4 dp Luft.
            tool-height button
            tool-y (+ y (math.floor (/ (- header-height tool-height) 2)))
            gap (metrics.get :gap-small)
            right (- (+ x w) pad bar-width)
            count 1
            ;; Zurück-Pfeil links im Kopf (wie in Godot): Er führt zu der Ansicht, aus der man kam; der Titel rückt
            ;; um seine Breite nach rechts. Ohne :on-back entsteht kein Element.
            ;; Das Symbol der Entity steht klein (16 dp) links vor dem Namen wie in Godot und Unity
            ;; (dort öffnet ein Klick auf das Symbol die Wahl).
            back (+ (if opts.on-back (+ button gap) 0) (if opts.on-symbol (+ button gap) 0)
                    (if record.scheme-symbol (+ (metrics.get :icon-size-small) gap) 0))]
        (when opts.on-back
          (set record.back-button (basic.button {:parent root :rect [(+ x pad) tool-y button tool-height]
                                                 :text "" :symbol "arrow-left"
                                                 :symbol-size (metrics.get :icon-size-small)
                                                 :on-click opts.on-back}))
          (basic.hint record.back-button (t :w.editor.back) {:header (t :w.editor.back)}))
        ;; Ein langer Name kürzt mit „…“ vor den Knöpfen; der volle Name hängt als
        ;; Hinweis am Kopf (wie im Szenenbaum).
        (set record.search-button (basic.toggle {:parent root :rect [(- right button) tool-y button tool-height]
                                                 :text "" :symbol "search" :symbol-size (metrics.get :icon-size-small)
                                                 :on-change (.. prefix ".search")}))
        (basic.hint record.search-button (t :w.editor.filter_hint) {:header (t :w.editor.filter)})
        (when opts.on-symbol
          (set record.symbol-button (basic.button {:parent root
                                                   :rect [(+ x pad (if opts.on-back (+ button gap) 0)) tool-y button
                                                          tool-height]
                                                   :text "" :symbol (or (current-symbol record) "marker")
                                                   :symbol-size (metrics.get :icon-size-small)
                                                   :on-click (.. prefix ".symbol")}))
          (basic.hint record.symbol-button (t :w.editor.symbol_hint) {:header (t :w.editor.symbol)}))
        ;; Name (Feld oder Etikett) nach Lupe und Symbol: Fällt der Fokus im Inspektor zurück (sein Knopf entfiel beim
        ;; Neubau, etwa nach „Komponente entfernen“), nimmt er das erste Ziel in Vorordnung; ein Textfeld dort sperrte
        ;; Rückgängig.
        (when record.scheme-symbol
          (let [size (metrics.get :icon-size-small)]
            (set record.scheme-icon (basic.icon {:parent root :symbol record.scheme-symbol :size size
                                                 :rect [(+ x pad (if opts.on-back (+ button gap) 0))
                                                        (+ y (math.floor (/ (- header-height size) 2))) size size]}))))
        (if (and opts.on-symbol (not record.scheme))
            (let [field-h (metrics.get :field-height)]
              (set record.name-field
                   (form.text-field {:parent root
                                     :rect [(+ x pad back) (+ y (math.floor (/ (- header-height field-h) 2)))
                                            (math.max 24 (- w (* 2 pad) bar-width back (* count (+ button gap))))
                                            field-h]
                                     :text (label-of record) :max-length 256 :on-submit (.. prefix ".name")
                                     ;; Wie Unitys DelayedTextField: Eingabe und Fokusverlust übernehmen, Escape
                                     ;; stellt zurück.
                                     :submit-on-blur true
                                     :font opts.heading-font :size (metrics.get :font-heading)}))
              (set record.summary-label
                   (basic.label {:parent root :rect [(+ x pad) (+ y header-height) (- w (* 2 pad) bar-width)
                                                     (metrics.get :row-height)]
                                 :text (summary-text record) :elide true :role :dim
                                 :font record.font :size (metrics.get :font-body)})))
            (do
              (set record.header (basic.label {:parent root
                                               :rect [(+ x pad back) y
                                                      (math.max 24 (- w (* 2 pad) bar-width back (* count (+ button gap))))
                                                      header-height]
                                               :text (label-of record) :elide true
                                               :role :heading :font record.font :size (metrics.get :font-heading)}))
              (basic.hint record.header (label-of record))
              (when record.summary
                (set record.summary-label
                     (basic.label {:parent root :rect [(+ x pad) (+ y header-height) (- w (* 2 pad) bar-width)
                                                       (metrics.get :row-height)]
                                   :text (summary-text record) :elide true :role :dim
                                   :font record.font :size (metrics.get :font-body)}))))))

      (set record.status (basic.label {:parent root
                                       :rect [(+ x pad) (+ y h (- status-height)) (- w (* 2 pad)) status-height]
                                       :text "" :role :dim :elide true
                                       :font record.font :size (metrics.get :font-body)}))
      ;; Die Zeilen sitzen in einem Rollbereich unter Kopf und über dem Status; die schmale Leiste steht
      ;; rechts daneben und erscheint nur, wenn die Zeilen höher sind als der Bereich.
      (set record.viewport
           (ui.build-under [:box {:id (.. prefix ".scroll") :layout :scroll :color [0 0 0 0]
                                   :pointer {:hit true :wheel true}}]
                            {:parent root}))
      (set record.body (ui.build-under [:free {:id (.. prefix ".content")}]
                                        {:parent record.viewport}))
      (place-viewport record)
      (build-rows record)
      (when (> bar-width 0)
        (set record.scroll (scrollbar.attach {:target record.viewport :parent root
                                              :bar-width bar-width}))))
    (table.insert (. (store) :records) record)
    record))

(fn place-frame [record]
  "Legt Kopf, Such- und Symbolknopf, Statuszeile und das Filterfeld eines Inspektors auf sein Rechteck um."
  (let [(x y w h) (table.unpack record.rect)
        pad (metrics.get :padding)
        header-height (metrics.get :title-height)
        status-height (metrics.get :row-height)
        bar-width record.bar-width
        gap (metrics.get :gap-small)
        right (- (+ x w) pad bar-width)
        button (metrics.get :toolbar-button-width)
        tool-height button
        tool-y (+ y (math.floor (/ (- header-height tool-height) 2)))
        count 1
        back (+ (if record.back-button (+ button gap) 0) (if record.symbol-button (+ button gap) 0)
                (if record.scheme-icon (+ (metrics.get :icon-size-small) gap) 0))
        field-h (metrics.get :field-height)
        name-w (math.max 24 (- w (* 2 pad) bar-width back (* count (+ button gap))))]
    (engine.set-element-rect record.root x y w h)
    (when record.back-button
      (basic.set-rect record.back-button (+ x pad) tool-y button tool-height))
    (when record.scheme-icon
      (let [size (metrics.get :icon-size-small)]
        (engine.set-element-rect record.scheme-icon.root (+ x pad (if record.back-button (+ button gap) 0))
                                 (+ y (math.floor (/ (- header-height size) 2))) size size)))
    (when record.header
      (basic.set-rect record.header (+ x pad back) y name-w header-height))
    (when record.name-field
      (form.set-rect record.name-field (+ x pad back) (+ y (math.floor (/ (- header-height field-h) 2))) name-w field-h))
    (when record.summary-label
      (basic.set-rect record.summary-label (+ x pad) (+ y header-height) (- w (* 2 pad) bar-width)
                      (metrics.get :row-height)))
    (when record.search-button
      (basic.set-rect record.search-button (- right button) tool-y button tool-height))
    (when record.symbol-button
      (basic.set-rect record.symbol-button (+ x pad (if record.back-button (+ button gap) 0)) tool-y button
                      tool-height))
    (when record.status
      (basic.set-rect record.status (+ x pad) (+ y h (- status-height)) (- w (* 2 pad)) status-height))
    (fault-ui :place record (+ header-height (if record.summary (metrics.get :row-height) 0)))
    (when (and record.filter-field (engine.element? record.filter-field.root))
      (form.set-rect record.filter-field (+ x pad) (+ y (head-height record)) (- w (* 2 pad))
                     (metrics.get :field-height)))))

(fn reflow-tag-rows [record editor-width]
  "Bricht die Chips der Tag-Zeilen bei der neuen Spaltenbreite um und verschiebt die Zeilen, Köpfe und Flächen
  darunter um die geänderte Höhe. Es entsteht kein Element; die Chips selbst legt
  place-chips um."
  (each [_ row (ipairs record.rows)]
    (when (= row.kind :tags)
      (let [tags (tag-ui :tag-values (if row.bind (bind.value-of row.bind) []))
            new-h (+ (stack-line record) (tag-ui :tag-row-height record editor-width tags))
            delta (- new-h (or row.height new-h))
            ry (or row.rel-y 0)]
        (set row.height new-h)
        (when (not= delta 0)
          (each [_ other (ipairs record.rows)]
            (when (> (or other.rel-y 0) ry) (set other.rel-y (+ (or other.rel-y 0) delta))))
          (each [_ other (ipairs record.heading-elements)]
            (when (> (or other.rel-y 0) ry) (set other.rel-y (+ (or other.rel-y 0) delta))))
          (each [_ other (ipairs (or record.sections []))]
            (when (> (or other.rel-y 0) ry) (set other.rel-y (+ (or other.rel-y 0) delta))))
          ;; Die Abschnittsfläche, die die Tag-Zeile enthält, wächst mit ihr. Ohne das bliebe ihr
          ;; Hintergrund auf der alten Höhe, und eine danach angehängte Komponente fügte an veralteter Stelle ein.
          (each [_ other (ipairs (or record.sections []))]
            (when (and (= other.kind :section) (<= (or other.rel-y 0) ry)
                       (> (+ (or other.rel-y 0) (or other.height 0)) ry))
              (set other.height (+ (or other.height 0) delta))))
          ;; Auch das Ende der Zeilen wandert; append-section fügt dort ein.
          (set record.rows-end (+ (or record.rows-end 0) delta))
          (set record.content-height (math.max 1 (+ (or record.content-height 0) delta))))))))

(fn set-rect [record rect]
  "Legt den Inspektor auf ein neues Rechteck um, ohne Zeilen neu zu bauen (ein Neubau je
  Ziehschritt kostete bei 33 Feldern 37 ms). Die y-Lagen der Zeilen stehen relativ zum Rollbereich, die
  Spalten rechnen aus der neuen Breite. Liefert false, wenn dafür Teile fehlen; dann baut der Aufrufer neu."
  (let [(x y w h) (table.unpack rect)
        old record.rect]
    (set record.rect rect)
    (place-frame record)
    (place-viewport record)
    (let [(vx vy vw _) (table.unpack (or record.viewport-rect
                                         (let [(a b c d) (engine.element-rect record.viewport)] [a b c d])))
          _ (set record.viewport-y vy)
          body-w (math.max 1 vw)
          plan (filtered-plan record (plan-of record))
          cols (inspector-columns record plan body-w)]
      (if (needs-rebuild? record cols)
          (do (set record.rect old) false)
          (do
            (let [old-editor (or (and record.cols (. record.cols :editor)) 0)]
              (set record.cols cols)
              (set record.body-width body-w)
              ;; Eine reine Breitenänderung bricht nur die Chips um; Zeilen darunter rücken nach.
              (when (not= old-editor (. cols :editor)) (reflow-tag-rows record (. cols :editor))))
            (each [_ row (ipairs record.rows)]
              (place-row record row vx (+ vy (or row.rel-y 0)) body-w (or row.height (field-row-height))))
            (each [_ entry (ipairs record.heading-elements)]
              (place-header record entry vx (+ vy (or entry.rel-y 0)) body-w
                            (or entry.height (metrics.get :section-header-height))))
            (each [_ item (ipairs (or record.sections []))]
              (place-section record item vx vy body-w))
            (engine.set-element-min-size record.body body-w (math.max 1 record.content-height))
            true)))))

(fn set-fault [record text]
  "Grund im Kopf unter der Kurzzeile (Materialreiter; nil: keiner): Der Rollbereich rückt, es entsteht keine Zeile neu."
  (when (and (fault-ui :set-text record text) (= false (set-rect record record.rect)))
    (build-rows record))
  record)

(fn inspector-remove [record]
  "Entfernt einen Inspektor samt Inhalt; die Bildlaufleiste räumt sich im Schritt selbst ab, sobald ihr Ziel fehlt."
  (when record
    ;; Erst die Zeilen: Ihre Widgets stehen in den Beständen der Formulare und Vektorfelder, ihre Rückrufe in der
    ;; Tabelle des Skripts; das Entfernen der Wurzel allein ließ beides stehen.
    (when (= record.kind :inspector)
      (let [callbacks record.callbacks]
        ;; Ein getippter, noch nicht übernommener Name gilt, bevor der Inspektor verschwindet (Auswahlwechsel
        ;; im Baum baut ihn neu): wie Unity, das beim Wechsel der Auswahl übernimmt. Er gehört der bisherigen Entity.
        (let [field record.name-field
              commit (and callbacks (. callbacks (.. record.prefix ".name")))]
          (when (and field field.focused commit (engine.element? field.root))
            (let [text (or (engine.element-text field.field) "")]
              (when (not= text (or field.saved ""))
                (set field.saved text)
                (commit field text)))))
        (when callbacks
          (tset callbacks (.. record.prefix ".tool") nil)
          (tset callbacks (.. record.prefix ".more") nil)
          (tset callbacks (.. record.prefix ".more-choice") nil)
          (tset callbacks (.. record.prefix ".filter") nil)
          (tset callbacks (.. record.prefix ".search") nil)
          (tset callbacks (.. record.prefix ".symbol") nil)
          (tset callbacks (.. record.prefix ".name") nil)
      (tset callbacks (.. record.prefix ".new") nil)))
      (remove-rows record))
    (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
    record))

(fn set-unit [record doc unit explicit]
  "Wechselt Dokument und Einheit des Inspektors und baut seine Zeilen neu."
  (set record.doc doc)
  (set record.unit unit)
  (set record.explicit explicit)
  (let [(block inner) (model.block-of doc.data unit)]
    (set record.inner (not= inner nil))
    (set record.exemplar (and block block.prefab true)))
  (build-rows record)
  record)

(fn refresh [record]
  "Baut die Zeilen nach geändertem Dokument neu auf (etwa nach einer neuen Komponente)."
  (if (= record.kind :inspector)
      (do (build-rows record) record)
      (sync-record record)))

;; --- Parameterzeile bauen ---

(fn parameter [options]
  "Baut eine Parameterzeile: Beschriftung, Regler, Zahlenfeld, Zurücksetzen und auf Wunsch eine Zuordnung.
  options: :parent :rect :label :doc :unit :component :field (Schema) oder :table :key, dazu :value :default :min
  :max :step :codec :format :on-change :on-map :map :area :font :size."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 460 32]))
        prefix (next-prefix :parameter)
        root (ui.build-under [:box {:id (.. prefix ".root") :style :panel :rect [x y w h]}]
                              {:parent opts.parent})
        field (if (and opts.field (not= (type opts.field) :table))
                  (model.localize-field opts.component (cv.field-of opts.component opts.field))
                  opts.field)
        low (or opts.min (and field field.min) 0)
        high (or opts.max (and field field.max) 1)
        step (or opts.step (and field (= field.type :integer) 1))
        codec (or opts.codec (model.codec-of field))
        gap (metrics.get :gap)
        reset-width (metrics.get :inspector-reset-width)
        map-width (if opts.map reset-width 0)
        label-min (metrics.get :inspector-label-min)
        label-max (metrics.get :inspector-label-width)
        number-min 60
        number-max 118
        slider-min 48
        avail (math.max 1 (- w reset-width map-width (* 3 gap)))
        label-width (math.min label-max (math.max label-min (- avail number-min slider-min)))
        rest (- avail label-width)
        number-width (math.min number-max (math.max number-min (math.floor (* rest 0.35))))
        slider-width (math.min (metrics.get :slider-max-width) (math.max slider-min (- rest number-width)))
        record {:kind :parameter :prefix prefix :root root :rect [x y w h]
                :doc opts.doc :unit opts.unit :component opts.component :field-name (and field field.name)
                :table opts.table :key opts.key :default opts.default
                :min low :max high :step step :codec codec
                :on-change opts.on-change :on-map opts.on-map :mapped false
                :callbacks nil :seen -1 :last-count 0 :last-1 nil :last-2 nil :last-3 nil
                :error nil :font opts.font :size (or opts.size (metrics.get :font-body))
                :label-width label-width :bindings []}]
    (set record.bind (bind.add record.bindings
                               {:source (if opts.doc
                                            {:kind :document :doc opts.doc :unit opts.unit
                                             :component opts.component :field (and field field.name)}
                                            {:kind :table :table opts.table :key opts.key})
                                :kind :number :field field :codec codec}))
    (set record.label (basic.label {:parent root :rect [x y label-width h]
                                    :text (or opts.label (t :w.editor.value)) :role :body :elide true
                                    :font opts.font :size opts.size}))
    (let [slider-x (+ x label-width gap)
          slider-h (metrics.get :slider-height)
          slider-y (+ y (/ (- h slider-h) 2))]
      (set record.slider (form.slider {:parent root :rect [slider-x slider-y slider-width slider-h]
                                        :value low :min low :max high :step step
                                        :text true :format (or opts.format #(model.parameter-text field $1 codec))
                                        :on-change (.. prefix ".slider")
                                        :font opts.font :size opts.size}))
      (set record.number (form.number {:parent root
                                       :rect [(+ slider-x slider-width gap) y number-width h]
                                       :value low :min low :max high :step step :codec codec
                                       :on-change (.. prefix ".number")
                                       ;; Zahlenfelder wie Godot: ▴▾, keine Leiste (der Regler daneben zeigt den Anteil).
                                       :arrows :spin
                                       :font opts.font :size opts.size})))
    (set record.reset (basic.button {:parent root :rect [(+ x w (- reset-width)) y reset-width h]
                                     :text "" :symbol "undo" :symbol-size (metrics.get :icon-size-small)
                                     :on-click (.. prefix ".reset")}))
    (when opts.map
      (set record.map-button (basic.toggle {:parent root
                                            :rect [(+ x w (- reset-width) (- gap map-width)) y map-width h]
                                            :text "" :symbol "attach" :symbol-size (metrics.get :icon-size-small)
                                            :on-change (.. prefix ".map")})))
    (set record.status (basic.label {:parent root
                                     :rect [x (+ y h) (math.min w 240) (metrics.get :row-height)]
                                     :text "" :role :dim :elide true
                                     :font opts.font :size (metrics.get :font-body)}))
    (set record.slider-callback (fn [_widget value] (parameter-write record value)))
    (set record.number-callback (fn [_widget value] (parameter-write record value)))
    (set record.reset-callback (fn [_button _action] (reset-parameter record)))
    (when record.map-button
      (set record.map-callback
           (fn [_button _action]
             (set record.mapped (= record.map-button.state.selected true))
             (when (and record.on-map record.callbacks)
               (let [callback (. record.callbacks record.on-map)]
                 (when callback (callback record record.mapped)))))))
    (let [value (bind.value-of record.bind)
          shown (if (= value nil) (or opts.value opts.default low) value)]
      (show-parameter record shown)
      (remember-row record shown)
      (set record.seen (if opts.doc (documents.changed-at opts.doc (or opts.unit "")) -1)))
    (table.insert (. (store) :records) record)
    record))

;; --- Wächter und Rückrufe ---

(fn install-callbacks [record callbacks]
  "Legt die einen Closures der Zeilen in die Tabelle des aktuellen Skripts (einmal je Tabelle)."
  (when (not= record.callbacks callbacks)
    (set record.callbacks callbacks)
    (when (= record.kind :inspector)
      (tset callbacks (.. record.prefix ".more")
            (fn [button _action] (open-header-menu record button)))
      ;; Die Wahl läuft zwei Schritte später (sync-record): Das Menü gibt beim Schließen den Fokus an „⋮“ zurück und
      ;; nähme ihn sonst dem Reiter, den die Aktion gerade geöffnet hat (Quelltext, Einstellungen des Modells).
      (tset callbacks (.. record.prefix ".more-choice")
            (fn [id _entry]
              (let [component record.menu-component
                    occurrence record.menu-occurrence]
                (set record.menu-component nil)
                (set record.menu-occurrence nil)
                (when (and id component)
                  (set record.menu-choice {: id : component : occurrence :wait 2})))))
      (tset callbacks (.. record.prefix ".tool")
            (fn [button _action]
              (let [tool (and button (. record.tool-map button.root))
                    callback (and tool record.on-tool record.callbacks (. record.callbacks record.on-tool))]
                (when callback (callback record tool.id tool.component record.unit tool.occurrence)))))
      (tset callbacks (.. record.prefix ".new")
            (fn [_button _action]
              (let [callback (and record.on-add record.callbacks (. record.callbacks record.on-add))]
                (when callback (callback record record.unit)))))
      ;; Filter, Lupe und Symbol der Entity.
      (tset callbacks (.. record.prefix ".filter")
            (fn [_widget text]
              (when (not= text record.filter)
                (set record.filter (or text ""))
                (build-rows record))))
      (tset callbacks (.. record.prefix ".search")
            (fn [_button _action]
              (set-filter-open record (= record.search-button.state.selected true))))
      (tset callbacks (.. record.prefix ".symbol")
            (fn [_button _action]
              (let [callback (and record.on-symbol record.callbacks (. record.callbacks record.on-symbol))]
                (when callback (callback record record.unit)))))
      ;; Eingabe im Namensfeld benennt die Entity um (ein Schritt der Geschichte, wie im Szenenbaum);
      ;; leer nimmt den Namen heraus. Abgelehnt (etwa ein Knoten einer glb) steht der Grund im Status, das Feld zeigt
      ;; wieder den gültigen Namen.
      ;; Verglichen wird mit dem Namen in der Datei (`block.name`), nicht mit der Beschriftung: Eine Entity
      ;; ohne Namen zeigt ihre Kennung, und ein geleertes Feld legte dort einen wirkungslosen Schritt an.
      (tset callbacks (.. record.prefix ".name")
            (fn [_widget text]
              (when (and record.doc record.unit)
                (let [wanted (if (> (length (or text "")) 0) text nil)
                      block (model.block-of record.doc.data record.unit)
                      current (and block block.name)]
                  (if (or (= text (label-of record)) (= wanted current))
                      (when (and record.name-field (engine.element? record.name-field.root)
                                 (not= text (label-of record)))
                        (form.set-text record.name-field (label-of record) {}))
                      (let [(units reason) (documents.run record.doc {:do :rename :entity record.unit
                                                                      :name wanted})]
                        (when (not units)
                          (when (and record.status (engine.element? record.status.root))
                            (basic.set-text record.status (or reason "")))
                          (form.set-text record.name-field (label-of record) {})))))))))
    (if (= record.kind :inspector)
        (each [_ row (ipairs record.rows)]
          (tset callbacks row.change-name row.callback)
          (tset callbacks row.reset-name row.reset-callback)
          (when row.key-name (tset callbacks row.key-name row.key-callback))
          (when row.pick (tset callbacks row.pick-name row.pick-callback))
          (when row.material-pick-name (tset callbacks row.material-pick-name row.material-pick-callback))
          (when (= row.kind :preview)
            ;; ▶ und ■ frischen die Zeile sofort auf; das Ende einer Vorschau meldet der Schritt (sync-preview).
            (tset callbacks (. row :play-name) (fn [_button _action]
                                            (when row.record.preview-play
                                              (row.record.preview-play row.record row))
                                            (update-preview row)))
            (tset callbacks (. row :stop-name) (fn [_button _action]
                                            (when row.record.preview-stop
                                              (row.record.preview-stop row.record row))
                                            (update-preview row))))
          (when (= row.kind :action)
            ;; Der Knopf führt den Rückruf des Aufrufers aus und führt danach den Stand nach.
            (tset callbacks (. row :run-name) (fn [_button _action]
                                                (when row.record.action-run
                                                  (row.record.action-run row.record row))
                                                (update-action row))))
          (refs :install row callbacks)
          (when (= row.kind :tags)
            (tset callbacks row.add-name row.add-callback)
            (tset callbacks row.suggest-name row.suggest-callback)
            (each [index callback (ipairs row.tag-callbacks)]
              (tset callbacks (.. row.change-name ".tag" index) callback)))
          (when (= row.kind :vector)
            (tset callbacks row.error-name
                  (fn [_widget _index reason]
                    (set row.error reason)
                    (when (and row.record row.record.status (engine.element? row.record.status.root))
                      (basic.set-text row.record.status reason))))))
        (do
          (tset callbacks record.slider.on-change record.slider-callback)
          (tset callbacks record.number.on-change record.number-callback)
          (tset callbacks (.. record.prefix ".reset") record.reset-callback)
          (when record.map-button
            (tset callbacks (.. record.prefix ".map") record.map-callback))))))

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn toggle-section [record component occurrence]
  "Klappt den Abschnitt einer Komponente (bei mehreren Exemplaren der genannten Nummer) auf oder zu; die Zeilen werden
  neu gelegt."
  (let [key (section-key component occurrence)]
    (tset record.collapsed key (not (section-collapsed? record component occurrence))))
  (build-rows record)
  record)

(fn heading-action [record callbacks entry target]
  "Führt die Aktion eines getroffenen Kopfs aus: Ein Klick auf den ganzen Kopf klappt den Abschnitt auf oder zu (wie in
  Godot und Unity), nur das Quelltextsymbol öffnet stattdessen die Definition. Werkzeugknöpfe sind
  Geschwister des Kopfes und erreichen diese Stelle nicht."
  (if entry.group
      (do (group-ui :toggle record entry.component entry.group)
          (build-rows record))
      (toggle-section record entry.component entry.occurrence)))

(fn handle-heading-clicks [record callbacks]
  "Ein Klick auf den ganzen Kopf klappt den Abschnitt auf oder zu (wie in Godot und Unity), das Quelltextsymbol öffnet
  die Definition (:on-source, sonst :on-component). Die Werkzeugknöpfe sind Geschwister des Kopfes und klappen nichts.
  Gesucht wird der Kopf, der den Treffer enthält (nicht beim ersten nicht getroffenen Kopf abbrechen, sonst reagierte
  nur der erste Abschnitt)."
  (when (> (length record.heading-elements) 0)
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button) (engine.ui-event index)]
        (when (and (= kind :click) (= button 1) target)
          (var found false)
          (each [_ entry (ipairs record.heading-elements) &until found]
            (when (inside? target entry.element)
              (set found true)
              (heading-action record callbacks entry target))))))))

(fn handle-material-open [record callbacks]
  "Ein Doppelklick auf eine Materialzeile öffnet das Material wie „Bearbeiten“ (:on-material-open), auch das
  der glb ohne eigene Datei."
  (when record.on-material-open
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button) (engine.ui-event index)]
        (when (and (= kind :double-click) (= button 1) target)
          (each [_ row (ipairs record.rows)]
            (when (and (= row.kind :material) row.material-box (engine.element? row.material-box)
                       (inside? target row.material-box))
              (let [callback (. callbacks record.on-material-open)]
                (when callback (callback row))))))))))

(fn handle-filter-keys [record]
  "Escape im Filterfeld blendet die Filterzeile aus und nimmt den Filter fort."
  (when (and record.filter-open record.filter-field (engine.element? record.filter-field.root))
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related _button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
        (when (and (= kind :key) (= key 41) target (inside? target record.filter-field.root))
          (set-filter-open record false))))))

(fn settle-pickers [cancel?]
  "Schließt einen offenen Farbwähler eines Inspektors, bevor ein anderer Befehl am Dokument läuft: wie OK
  (die Gruppe „Farbe wählen“ wird ein Schritt), mit cancel? wie Abbrechen (Strg+Z). Liefert eine Liste
  {:doc :before :kept} je geschlossenem Wähler; before ist der Stand vor der Gruppe, kept, ob ein Schritt blieb (die
  Sitzung trägt ihn dann sofort als Aktion ein, vor dem Befehl, der folgt)."
  (let [form-value (require :ui_widgets_form_value)
        settled []]
    (each [_ record (ipairs (. (store) :records))]
      (when (and (= record.kind :inspector) (engine.element? record.root))
        (each [_ row (ipairs (or record.rows []))]
          (let [widget row.widget]
            (when (picker-open? widget)
              (let [doc row.doc
                    before (and doc doc.at)]
                (form-value.finish-color widget widget.popup (or record.callbacks {}) cancel?)
                (when (= record.drag-row row) (end-drag-group record))
                (table.insert settled {:doc doc :before before :kept (and doc (not= doc.at before))})))))))
    settled))

(fn step [entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (do
                  (when (= record.kind :inspector)
                    (end-drag-group record)
                    (each [_ row (ipairs record.rows)] (drop-row-callbacks record row)))
                  (table.remove records index))
                (do
                  (when (= record.kind :inspector) (handle-drag-escape record))
                  (when (and record.drag-row (not (row-dragging? record.drag-row)))
                    (end-drag-group record))
                  (install-callbacks record callbacks)
                  (sync-record record)
                  (when (= record.kind :inspector)
                    (handle-heading-clicks record callbacks)
                    (handle-material-open record callbacks)
                    (handle-filter-keys record)
                    ;; Einträge einer Liste von Verweisen durch Ziehen umordnen (editor-small-17).
                    (refs :handle-drag record)
                    ;; Datei aus dem Projekt-Dock auf ein Asset-Feld (nur mit :file-drop).
                    (drop-ui :step record))))))))))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Grundelemente, Formulare und Editorwerkzeuge auf."
  (widgets.ensure-root name root routes {:watches [:basic :form :editor :vector]})
  root)

(widgets.set-watch :editor step)

;; --- Abfragen für Drehbücher und Werkzeuge ---

(fn rows [record] record.rows)

(fn row-at [record index] (. record.rows index))

(fn find-row [record component name occurrence]
  "Die Zeile zu Komponente und Feld; mit occurrence die des genannten Exemplars."
  (var found nil)
  (each [_ row (ipairs record.rows) &until found]
    (when (and (= row.component component) (= row.name name)
               (or (not occurrence) (= row.occurrence occurrence)))
      (set found row)))
  found)

(fn row-value [row] (bind.value-of row.bind))

(fn row-display [row]
  (case row.kind
    :switch (= row.widget.state.selected true)
    :choice row.widget.state.value
    :color row.widget.state.value
    :number row.widget.state.value
    :vector (model.triple-text (vector.values row.widget))
    :connected (row-value row)
    :tags (table.concat (tag-ui :tag-values (row-value row)) ", ")
    :entities (table.concat (refs :items-of row (row-value row)) ", ")
    _ (form.value-of row.widget)))

(fn set-row [row value] (row-write row value))

(fn parameter-value-of [record]
  (let [value (bind.value-of record.bind)]
    (if (= value nil) record.last-1 value)))

(fn set-parameter [record value] (parameter-write record value))

(fn reset [target]
  (if (= target.kind :parameter) (reset-parameter target) (reset-row target)))

(fn mapped? [record] (= record.mapped true))

(fn set-mapped [record on]
  "Setzt die Zuordnung einer Parameterzeile (Zustand des Editors; meldet :on-map)."
  (set record.mapped (= on true))
  (when record.map-button (basic.set-selected record.map-button record.mapped))
  (when (and record.on-map record.callbacks)
    (let [callback (. record.callbacks record.on-map)]
      (when callback (callback record record.mapped))))
  record)

(fn header-tool-button [record component id occurrence]
  "Knopf eines Werkzeugs im Kopf der Komponente (id :_more ist „⋮“), nil ohne; für echte Klicks der Prüfungen. Mit
  occurrence der Kopf des genannten Exemplars."
  (var found nil)
  (each [_ entry (ipairs (or (and record record.heading-elements) [])) &until found]
    (when (and (= (tostring entry.component) (tostring component))
               (or (not occurrence) (= entry.occurrence occurrence)))
      (each [_ item (ipairs (or entry.tools [])) &until found]
        (when (= (tostring item.tool.id) (tostring id)) (set found item.button.root)))))
  found)

(fn header-tool-shown? [record component id occurrence]
  (let [button (header-tool-button record component id occurrence)]
    (and button (engine.element? button) (not (engine.element-hidden? button)) true)))

(fn header-menu-ids [record component occurrence]
  "Kennungen der Einträge im Menü „⋮“ einer Komponente (\"_source\" für „Quelltext öffnen“); leer ohne Menü. Mit
  occurrence das Menü des genannten Exemplars."
  (var ids [])
  (each [_ entry (ipairs (or (and record record.heading-elements) []))]
    (when (and (= (tostring entry.component) (tostring component))
               (or (not occurrence) (= entry.occurrence occurrence)))
      (each [_ item (ipairs (or entry.tools []))]
        (when item.more
          (let [info (. record.tool-map item.button.root)
                tools (or (and record.header-tools (record.header-tools info.component record.unit
                                                                          info.occurrence)) [])]
            (set ids (icollect [_ e (ipairs (menu-entries record info.group tools))] e.id)))))))
  ids)

(fn field-place [id]
  "Wo ein Textfeld in einem lebenden Inspektor steht: {:doc :unit :component :name :occurrence :index} oder
  {:doc :unit :name-field true}; nil, wenn es zu keinem gehört. Mit field-at findet eine Anwendung dasselbe Feld nach
  einem Neubau des Inspektors wieder (Rückgängig aus dem Feld heraus)."
  (var found nil)
  (each [_ record (ipairs (. (store) :records)) &until found]
    (when (and (= record.kind :inspector) (engine.element? record.root))
      (if (and record.name-field (= record.name-field.field id))
          (set found {:doc record.doc :unit record.unit :name-field true})
          (each [_ row (ipairs (or record.rows [])) &until found]
            (let [widget row.widget]
              (when widget
                (if (= widget.field id)
                    (set found {:doc record.doc :unit record.unit :component row.component :name row.name
                                :occurrence row.occurrence :index 1})
                    widget.fields
                    (each [index field (ipairs widget.fields) &until found]
                      (when (= field id)
                        (set found {:doc record.doc :unit record.unit :component row.component :name row.name
                                    :occurrence row.occurrence :index index}))))))))))
  found)

(fn field-at [place]
  "Das Textfeld an der Stelle place (aus field-place) in einem lebenden Inspektor desselben Dokuments und derselben
  Einheit, oder nil."
  (var found nil)
  (when place
    (each [_ record (ipairs (. (store) :records)) &until found]
      (when (and (= record.kind :inspector) (engine.element? record.root)
                 (= record.doc place.doc) (= record.unit place.unit))
        (if place.name-field
            (set found (and record.name-field record.name-field.field))
            (let [row (find-row record place.component place.name place.occurrence)
                  widget (and row row.widget)]
              (when widget
                (set found (if widget.fields (. widget.fields place.index) (and (= place.index 1) widget.field))))))
        (when (and found (not (engine.element? found))) (set found nil)))))
  found)

;; Rückwege der ausgegliederten Teile (Tag-Zeilen, Zurücksetzen); F5 lädt alle drei neu und ruft link wieder.
(tag-ui :link {: row-write : read-only-reason : reset-row
               :shown-tags (fn [row]
                             (shown-value row.record row.inner row.component row.field row.name
                                          (bind.value-of row.bind) row.occurrence))})
(reset-ui :link {: same-row?})
(drop-ui :link {: row-write})

{:add-root add-root :inspector inspector
 :field-place field-place :field-at field-at
 :header-tool-button header-tool-button :header-tool-shown? header-tool-shown? :header-menu-ids header-menu-ids :inspector-remove inspector-remove :set-rect set-rect :set-fault set-fault :append-section append-section :parameter parameter :set-unit set-unit
 :toggle-section toggle-section :section-collapsed? section-collapsed?
 :toggle-group (fn [record component group] (group-ui :toggle record component group) (build-rows record) record)
 :group-heads (fn [record component] (group-ui :heads record component))
 :refresh refresh :sync sync-record :set-filter set-filter :set-filter-open set-filter-open
 :refresh-symbol-roles refresh-symbol-roles
 :filter-open? (fn [record] record.filter-open)
 :rows rows :row row-at :find-row find-row :value row-value :display row-display
 :set-row set-row :set-parameter set-parameter :value-of-parameter parameter-value-of
 :reset reset :reset-row reset-row :reset-parameter reset-parameter :mapped? mapped?
 :settle-pickers settle-pickers :escape-taken? escape-taken?
 :set-mapped set-mapped :store store}
