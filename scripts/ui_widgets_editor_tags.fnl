;; Tag-Zeilen des Inspektors (Komponente tags, Feld list; eigene Datei wegen der Grenze von 200 lokalen Namen je
;; Lua-Datei in ui_widgets_editor.fnl): Werte als Liste von Texten, Chips mit Umbruch, das Eingabefeld darunter und der
;; Knopf der Vorschläge, Hinzufügen und Entfernen als je ein Befehl. ui_widgets_editor ruft sie über sein Makro tag-ui (kein lokaler Name) und gibt
;; beim Laden seine Schreibwege mit link herein; Aufrufer außerhalb nehmen das Modul selbst:
;;
;;   (local tags-ui (require :ui_widgets_editor_tags))
;;   (tags-ui.tags-add row "a, b")  (tags-ui.tags-remove row "a")  (tags-ui.current-tags row)
(local engine (require :engine))
(local {: t} (require :lang))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local bind (require :ui_bind))
(local documents (require :documents))
(local cv (require :component_values))
(local model (require :ui_widgets_editor_model))
(local metrics (require :ui_metrics))

;; Von ui_widgets_editor beim Laden gesetzt (link): Schreiben, Sperrgrund und Zurücksetzen einer Zeile. F5 lädt beide
;; Module neu, und ui_widgets_editor ruft link wieder.
(local deps {})
(fn row-write [row given] (deps.row-write row given))
(fn read-only-reason [row] (deps.read-only-reason row))
(fn reset-row [row] (deps.reset-row row))

;; Weiter unten gesetzt (wie in ui_widgets_editor: die Chips entstehen mit dem Anzeigen der Werte).
(var place-tags nil)

;; Tags (Komponente tags): Werte als Liste von Texten; die Chips und ihre Werkzeuge stehen weiter unten.
(fn tag-values [value]
  (if (= (type value) :table) value []))

(fn same-tags? [a b]
  (and (= (length a) (length b))
       (accumulate [same true index tag (ipairs a) &until (not same)] (= tag (. b index)))))

(fn copy-tags [value]
  (let [result []]
    (each [_ tag (ipairs (tag-values value))] (table.insert result tag))
    result))

;; Tags (Komponente tags): Chips mit einem Eingabefeld zum Hinzufügen und einem Knopf für die Vorschläge des Projekts.
;; Jede Änderung ist ein Befehl (die Liste als Ganzes), die Chips zeigen den Stand des Dokuments. Die Chips brechen auf
;; weitere Zeilen um, alle stehen im Bild und lassen sich einzeln entfernen (kein „+n“); das Eingabefeld steht unter
;; den Chips (kompakt: Chipzeile :row-height, Feld :field-height, Abstand :gap-small).
(fn chip-inset [] (metrics.get :padding-small))

(fn chip-width [record tag]
  "Breite eines Chips: der Text in der Schrift des Inspektors, links und rechts der kleine Innenabstand und zwei
  Bildpunkte Rand."
  (+ (engine.text-width tag (or record.size (metrics.get :font-body)) (or record.font 0)) (* 2 (chip-inset)) 2))

(fn tag-chip-height [] (metrics.get :row-height))
(fn tag-line-gap [] (metrics.get :gap-small))
(fn tag-field-height [] (metrics.get :field-height))
(fn tag-chip-gap [] (metrics.get :gap-small))

(fn tag-lines [record width tags]
  "Zahl der Zeilen, in die die Chips bei dieser Breite passen (0 ohne Tags); dieselbe Rechnung legt show-tags."
  (let [width (math.max 1 width)
        gap (tag-chip-gap)]
    (var lines 0)
    (var cursor 0)
    (each [_ tag (ipairs (or tags []))]
      (let [w (math.min (chip-width record tag) width)]
        (if (= lines 0)
            (do (set lines 1) (set cursor w))
            (if (<= (+ cursor gap w) width)
                (set cursor (+ cursor gap w))
                (do (set lines (+ lines 1)) (set cursor w))))))
    lines))

(fn tag-row-height [record width tags]
  "Höhe einer Tag-Zeile bei dieser Breite: die Zeilen der Chips (jede :row-height hoch, dazwischen :gap-small),
  darunter das Feld mit dem Knopf der Vorschläge."
  (let [lines (tag-lines record (math.max 1 width) tags)
        chips (if (> lines 0)
                  (+ (* lines (tag-chip-height)) (* (- lines 1) (tag-line-gap)) (tag-line-gap))
                  0)]
    (+ chips (tag-field-height))))

(fn tags-height [record component field value]
  "Höhe einer Tag-Zeile: die Zeilen der Chips (jede :row-height hoch, dazwischen :gap-small), darunter das Feld mit
  dem Knopf der Vorschläge."
  (let [tags (and (= (tostring component) "tags") (tag-values value))]
    (tag-row-height record (or (and record.cols record.cols.editor) 1) (or tags []))))

(fn remove-chips [row]
  (each [_ chip (ipairs (or row.chips []))]
    (when (and chip.button (engine.element? chip.button.root)) (engine.remove-element chip.button.root)))
  (set row.chips [])
  (set row.chip-tags []))

(fn place-chips [row]
  "Legt die vorhandenen Chips an der gemerkten Fläche um und bricht sie bei der neuen Breite in weitere Zeilen um.
  Es entsteht dabei kein Element (sonst baute jede Breitenänderung alle Chips neu und damit den ganzen Inspektor).
  Liefert die Zahl der belegten Zeilen."
  (let [record row.record
        x row.chip-x y row.chip-y w row.chip-w
        gap (tag-chip-gap)
        height (tag-chip-height)
        line-gap (tag-line-gap)]
    (var lines 0)
    (when (and x y (> w 0))
      (var cursor x)
      (var line-y y)
      (var first? true)
      (each [_ chip (ipairs (or row.chips []))]
        (let [natural (chip-width record chip.tag)
              width (math.min natural w)]
          (var at (if first? cursor (+ cursor gap)))
          ;; Passt der Chip nicht mehr in die Zeile, beginnt die nächste (die erste Zeile beginnt immer links).
          (when (and (not first?) (> (+ at width) (+ x w)))
            (set line-y (+ line-y height line-gap))
            (set at x))
          (when (and chip.button (engine.element? chip.button.root))
            (basic.set-rect chip.button at (+ line-y 2) (math.max 1 width) (math.max 1 (- height 4))))
          (set cursor (+ at width))
          (set first? false)
          (set lines (+ 1 (math.floor (/ (- line-y y) (+ height line-gap))))))))
    (set row.chip-lines lines)
    lines))

(fn build-chips [row tags]
  "Legt die Chips für eine geänderte Tag-Liste an; die Lage folgt gleich mit place-chips."
  (let [record row.record
        height (tag-chip-height)]
    (each [index tag (ipairs tags)]
      (let [button (basic.button {:parent (or record.body record.root)
                                  :rect [0 0 (math.max 1 (chip-width record tag)) (math.max 1 (- height 4))]
                                  :text tag :on-click (.. row.change-name ".tag" index)
                                  :font record.font :size (metrics.get :font-body)})]
        ;; Der Innenabstand der Knopfrolle (6 + 6) ist breiter als der, den chip-width zählt; der Text würde abgeschnitten.
        (engine.set-element-padding button.root (chip-inset) 0 (chip-inset) 0)
        (basic.hint button (t :w.editor.tag_hint) {:header tag})
        (table.insert row.chips {:tag tag :button button})))
    (set row.chip-tags (copy-tags tags))
    (place-chips row)))

(fn show-tags [row value]
  "Zeigt die Tags einer Zeile. Gleiche Liste: nur umlegen; geänderte Liste: Chips neu anlegen (der Aufrufer baut die
  Zeilen mit ihrer neuen Höhe im nächsten Schritt ohnehin neu, layout-stale)."
  (let [tags (tag-values value)
        same (same-tags? tags (or row.chip-tags []))]
    (if (and same (not= (length (or row.chips [])) 0))
        (place-chips row)
        (do
          (when (not same)
            (remove-chips row)
            (when (and row.tag-add (= row.widget row.tag-add)) (form.set-text row.tag-add "" {}))
            (build-chips row tags))))
    row))

(fn tag-geometry [row editor-x editor-w y h]
  "Rechtecke einer Tag-Zeile: die Fläche der Chips (volle Feldbreite, Höhe aus der Zeilenhöhe), darunter das
  Eingabefeld und rechts daneben der Knopf für die Vorschläge. Liefert x y w h der Chips, x y w h des Felds
  und Ort und Größe des Knopfs."
  (let [gap (metrics.get :gap-small)
        button (metrics.get :icon-size-small)
        field-h (tag-field-height)
        field-y (- (+ y h) field-h)
        field-w (math.max 40 (- editor-w button gap))]
    (values editor-x y (math.max 1 editor-w) (math.max 0 (- field-y gap y))
            editor-x field-y field-w field-h
            (+ editor-x field-w gap) button)))

(set place-tags
     (fn [row rects y h]
       (let [(cx cy cw ch fx fy fw fh sx sw)
             (tag-geometry row (. rects :editor-x) (. rects :editor-w) y h)]
         (when row.tag-add (form.set-rect row.tag-add fx fy fw fh))
         (when row.tag-suggest (basic.set-rect row.tag-suggest sx fy sw fh))
         (when (or (not= row.chip-x cx) (not= row.chip-y cy) (not= row.chip-w cw) (not= row.chip-h ch))
           (set row.chip-x cx) (set row.chip-y cy) (set row.chip-w cw) (set row.chip-h ch)
           (place-chips row)))))

;; --- Tags als Chips: Hinzufügen, Entfernen, Vorschläge ---

(fn current-tags [row]
  "Die Tags, die das Dokument der Zeile jetzt gibt (die Vorschläge des Projekts lassen sie fort); am Kind eines
  Exemplars ohne eigene Liste die der Vorlage. Nicht der gemerkte Stand der Anzeige: Hinzufügen und Entfernen schreiben
  die ganze Liste und nähmen sonst ein Tag wieder heraus, das inzwischen im Dokument steht."
  (copy-tags (if row.doc (deps.shown-tags row) row.last-tags)))

(fn tags-add [row text]
  "Fügt die getippten Tags (durch Komma getrennt) der Zeile hinzu: ein Befehl für die ganze Liste. Leerer Text öffnet
  die Vorschläge; ein bereits vorhandenes Tag ändert nichts."
  (let [text (-> (or text "") (: :gsub "%s*,%s*" ",") (: :match "^%s*(.-)%s*$"))]
    (if (= text "")
        (let [callback (and row.record row.record.on-suggest row.record.callbacks
                            (. row.record.callbacks row.record.on-suggest))]
          (when callback (callback row.record row))
          true)
        (let [(parsed reason) (cv.from-text row.field text)]
          (if (not parsed)
              ;; Das Getippte bleibt zum Verbessern stehen; den Grund zeigt die Statuszeile des Inspektors.
              (do (set row.error reason) (values nil reason))
              ;; Was die Zeile zeigt, nicht nur die Zeile der Datei: Am Kind eines Exemplars ersetzt die override-Zeile
              ;; die Liste der Vorlage, deren Tags müssen also mit hinein.
              (let [current (current-tags row)
                    merged (copy-tags current)
                    seen {}]
                (each [_ tag (ipairs current)] (tset seen tag true))
                (each [_ tag (ipairs parsed)]
                  (when (not (. seen tag))
                    (tset seen tag true)
                    (table.insert merged tag)))
                (if (= (length merged) (length current))
                    (do (set row.error nil) (form.set-text row.tag-add "" {}) true)
                    (row-write row merged))))))))

(fn tags-remove [row tag]
  "Nimmt ein Tag aus der Zeile; das letzte nimmt die Feldzeile heraus (Zurücksetzen), beides ein Schritt."
  (let [current (current-tags row)
        left []]
    (each [_ other (ipairs current)]
      (when (not= other tag) (table.insert left other)))
    (if (= (length left) (length current))
        false
        (= (length left) 0)
        ;; Das letzte Tag nimmt die Feldzeile heraus; auch das ändert die Höhe der Zeile. Am Kind eines Exemplars, dessen
        ;; Vorlage Tags hat, kämen sie damit zurück: dort `remove <Kind> tags` (ein Befehl, ersetzt eine override-Zeile).
        (let [record row.record
              (_ inner) (model.split-key row.unit)
              held (and row.doc inner record record.template
                        (model.template-value record.template row.component row.name row.occurrence))
              locked (and held (read-only-reason row))
              (result reason) (if locked (values nil locked)
                                  held (documents.run row.doc {:do :remove-component :entity row.unit
                                                               :component row.component
                                                               :occurrence row.occurrence})
                                  (reset-row row))]
          (when (and held (not result)) (set row.error reason))
          (when (and result record) (set record.layout-stale true))
          (values result reason))
        (row-write row left))))

(fn chip-callback [row index]
  (fn [_button _action]
    (let [chip (. row.chips index)]
      (when chip (tags-remove row chip.tag)))))

(fn link [given]
  (each [key value (pairs given)] (tset deps key value)))

{: link : tag-values : same-tags? : copy-tags : tag-row-height : tags-height : remove-chips : place-chips : show-tags
 : tag-geometry : place-tags : current-tags : tags-add : tags-remove : chip-callback}
