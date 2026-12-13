;; Spuren der Zeitleiste umbenennen und das Kontextmenü am Namen (ui_widgets_timeline.fnl). Wie die
;; Schlüssel ändert das Widget die Spuren nie selbst; jede Änderung ist eine Rückmeldung (eintrag daten), der Aufrufer
;; schreibt seine Quelle und reicht den neuen Stand mit set-data herein:
;;   :on-rename       {:id :name :old}   Doppelklick auf den Namen (oder Menü „Umbenennen“), Eingabe übernimmt; Escape bricht
;;                                       ab, ein Fokuswechsel übernimmt wie in Blender und Unity; leer oder gleich: nichts
;;   :on-reorder      {:id :from :to}    Ziehen am Namen (das Widget meldet es) oder Menü „Nach oben“/„Nach unten“
;;   :on-track-delete {:id :index}       Menü „Löschen“
;; Gruppen von Spuren (`:groups` in den Daten): Umbenennen gibt es nur an Gruppen mit `:renamable true` (Rückruf
;;   :on-group {:kind :rename :id :name :old}) und an Spuren ohne Gruppe; Spuren in Gruppen heißen fest (der Name kommt vom
;;   Aufrufer). Umordnen bleibt in der Gruppe der Spur (:on-reorder {:id :from :to :group}, Lagen im Behälter) oder zwischen
;;   den Gruppen (:on-group {:kind :reorder :id :from :to}); Löschen: :on-track-delete {:id :index :group} und
;;   :on-group {:kind :delete :id :index}; Auf- und Zuklappen (ui_widgets_timeline.fnl): :on-group {:kind :toggle :id :open}.
;; Dasselbe Textfeld benennt Marken um (ui_widgets_timeline_markers.fnl): `begin-marker-edit` setzt es über die Marke,
;; das Ergebnis geht als :on-marker {:kind :text :id :text :old} hinaus.
;; Das Textfeld liegt über der Zeile in der Kopfspalte (Textfeld, ganz markiert) und folgt dem Bildlauf; es gehört der
;; Wurzel des Widgets und verschwindet beim Abschluss (Muster ui_widgets_data_edit.fnl).
(local engine (require :engine))
(local form (require :ui_widgets_form))
(local menus (require :ui_widgets_menus))
(local text-edit (require :ui_text))
(local metrics (require :ui_metrics))
(local model (require :ui_timeline_model))
(local {: t} (require :lang))

(local KEY-ESCAPE 41)

(fn call [record name data callbacks]
  (let [callbacks (or callbacks record.callbacks)
        callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn field-rect [record row]
  "Rechteck des Textfelds über dem Namen der Spur row (Lage des Widgets, nicht der sichtbare Ort: Ein äußerer Bildlauf
  verschiebt Feld und Widget gleich)."
  (let [m record.model
        [x y] record.inner
        height (metrics.get :row-height)
        entry (. m.tracks row)
        ;; Der Name einer Gruppe steht neben ihrem Pfeil; Spuren ohne Gruppe beginnen bündig links.
        left (if entry.group-row (metrics.get :tree-twisty-width) 0)
        top (+ y (model.row-y m row) (math.floor (/ (- model.ROW height) 2)))]
    [(+ x left) top (- m.head 1 left) height]))

(fn marker-rect [record id]
  "Rechteck des Textfelds über der Marke id: mittig in der Markenspur, am Anfang der Marke, mindestens 120 breit und
  innerhalb der Spurfläche (die Lage folgt Ansicht und Marke bei jedem Schritt)."
  (let [m record.model
        marker (. m.marker-by-id id)
        [x y w _h] record.inner
        height (metrics.get :row-height)
        top (+ y (model.marker-top m) (math.floor (/ (- model.MARKER-ROW height) 2)))
        (s e) (model.marker-shown m marker)
        xs (+ x (model.x-of m s))
        width (math.max 120 (- (model.x-of m e) (model.x-of m s)))
        left (math.max (+ x m.head) (math.min xs (- (+ x w) width)))]
    [left top width height]))

(fn edit-rect [record edit]
  (if (= edit.kind :marker) (marker-rect record edit.id) (field-rect record edit.row)))

(fn finish [record]
  (let [edit record.edit]
    (when edit
      (set record.edit nil)
      (set record.dirty-names true)
      (set record.dirty-marks true)
      (when (and record.callbacks edit.name) (tset record.callbacks edit.name nil))
      (when (engine.element? edit.field.root) (form.remove edit.field))
      (when (and edit.restore (engine.element? record.hit)) (engine.focus-element record.hit)))))

(fn cancel [record]
  "Bricht ein laufendes Umbenennen ab (Escape, neuer Stand, Entfernen)."
  (finish record))

(fn commit [record value]
  (let [edit record.edit]
    (when edit
      (let [name (or value (engine.element-text edit.field.field) "")]
        (finish record)
        (when (and (> (length name) 0) (not= name edit.old))
          (case edit.kind
            :marker (call record :on-marker {:kind :text :id edit.id :text name :old edit.old})
            :group (call record :on-group {:kind :rename :id edit.id : name :old edit.old})
            _ (call record :on-rename {:id edit.id : name :old edit.old})))))))

(fn submit-callback [record]
  (fn [_field value] (commit record value)))

(fn open-field [record kind id old row rect]
  "Öffnet das Textfeld über rect mit dem Text old, ganz markiert, und merkt es als laufende Bearbeitung."
  (let [name (.. record.prefix ".rename")
        field (form.text-field {:parent record.root :rect rect :text old :font record.font
                                :size record.font-size :on-submit name})]
    (set record.edit {: kind : row : id : old : field : name : rect :restore true
                      :step (engine.raw.engine_step_number)})
    (when record.callbacks (tset record.callbacks name (submit-callback record)))
    (engine.focus-element field.field)
    ;; Ganz markiert, damit Tippen den alten Text ersetzt (der Textweg nimmt das Feld erst im nächsten Schritt an).
    (text-edit.select-range field.field (length old) 0)
    true))

(fn begin-rename [record row]
  "Öffnet das Textfeld über dem Namen der Zeile row (Spur oder Gruppe; rollt sie erst ins Bild). Liefert true; nil, wenn
  sich die Zeile nicht umbenennen lässt (eine Spur in einer Gruppe, eine Gruppe ohne :renamable)."
  (cancel record)
  (let [m record.model
        track (. m.tracks row)]
    (when (and track (model.renamable? track))
      (when (model.scroll-to-row m row) (set record.view-dirty true))
      (open-field record (if track.group-row :group :track) track.id track.name row (field-rect record row)))))

(fn begin-marker-edit [record id]
  "Öffnet das Textfeld über der Marke id. Liefert true."
  (cancel record)
  (let [marker (. record.model.marker-by-id id)]
    (when marker
      (open-field record :marker marker.id marker.text nil (marker-rect record marker.id)))))

(fn editing? [record] (not= nil record.edit))

(fn step [record callbacks]
  "Je Schritt aus advance: verschobenes Umbenennen beginnen, Feld dem Bildlauf nachführen, Escape und Fokuswechsel."
  (let [pending record.rename-pending]
    ;; Aus dem Menü erst im nächsten Schritt: Das Schließen des Popups gibt den Fokus an sein Rückkehrziel zurück.
    (when (and pending (> (engine.raw.engine_step_number) pending.step))
      (set record.rename-pending nil)
      (if pending.marker
          (begin-marker-edit record pending.marker)
          (let [m record.model
                entry (if pending.group (. m.group-by-id pending.id) (. m.by-id pending.id))]
            (when (and entry entry.index) (begin-rename record entry.index))))))
  (let [edit record.edit]
    (when edit
      (when (and callbacks (not (. callbacks edit.name))) (tset callbacks edit.name (submit-callback record)))
      (let [shared engine.state.ui-text]
        (when (and (not edit.selected) shared (= shared.active edit.field.field))
          (set edit.selected true)
          (text-edit.select-range edit.field.field (length (or (engine.element-text edit.field.field) "")) 0)))
      (let [rect (edit-rect record edit)]
        (when (or (not= (. rect 1) (. edit.rect 1)) (not= (. rect 2) (. edit.rect 2)))
          (set edit.rect rect)
          (form.set-rect edit.field (table.unpack rect))))
      (var escape false)
      (for [index 1 (engine.ui-event-count)]
        (let [(kind target _ _ _ _ _ _ _ _ key) (engine.ui-event index)]
          (when (and (= kind :key) (= key KEY-ESCAPE) (= target edit.field.field))
            (set escape true))))
      (if escape
          (cancel record)
          (and (> (engine.raw.engine_step_number) edit.step) (not= (engine.focused-element) edit.field.field))
          ;; Der Fokus liegt schon woanders: übernehmen (Blender, Unity), der Fokus bleibt, wo er ist.
          (do (set edit.restore false) (commit record nil))))))

;; --- Kontextmenü am Namen ---

(fn menu-bridge [record] (.. record.prefix ".track-menu"))

(fn open-menu [record row x y]
  "Kontextmenü der Zeile row am Zeiger: Umbenennen (nur wo es geht), Nach oben, Nach unten, Löschen (Spur oder Gruppe)."
  (let [m record.model
        entry (. m.tracks row)
        info (model.reorder-info m row)
        group? entry.group-row
        items []]
    (set record.menu-track entry.id)
    (set record.menu-group group?)
    (when (model.renamable? entry)
      (table.insert items {:id "rename" :label (t :w.timeline.rename) :symbol "browser-rename"}))
    (table.insert items {:id "up" :label (t :w.timeline.move_up) :symbol "arrow-up" :enabled (> info.from 1)})
    (table.insert items {:id "down" :label (t :w.timeline.move_down) :symbol "arrow-down" :enabled (< info.from info.count)})
    (table.insert items {:separator true})
    (table.insert items {:id "delete" :label (t (if group? :w.timeline.delete_group :w.timeline.delete_track)) :symbol "delete"})
    (menus.context {:point [x y] :area [(engine.ui-width) (engine.ui-height)] :font record.font
                    :items items :on-action (menu-bridge record)})))

(fn run-menu [record id callbacks]
  (let [m record.model
        group? record.menu-group
        entry (if group? (. m.group-by-id (or record.menu-track "")) (. m.by-id (or record.menu-track "")))]
    (when entry
      (let [index entry.position
            count (if group? (length m.groups)
                      entry.group (length (. (. m.group-by-id entry.group) :members))
                      (accumulate [n 0 _ track (ipairs m.all-tracks)] (if track.group n (+ n 1))))
            reorder (fn [to]
                      (if group?
                          (call record :on-group {:kind :reorder :id entry.id :from index : to} callbacks)
                          (call record :on-reorder {:id entry.id :from index : to :group entry.group} callbacks)))]
        (case id
          "rename" (set record.rename-pending {:id entry.id :group group? :step (engine.raw.engine_step_number)})
          "up" (when (> index 1) (reorder (- index 1)))
          "down" (when (< index count) (reorder (+ index 1)))
          "delete" (if group?
                       (call record :on-group {:kind :delete :id entry.id : index} callbacks)
                       (call record :on-track-delete {:id entry.id : index :group entry.group} callbacks))
          _ nil)))))

(fn ensure-bridges [record callbacks]
  (when (not (. callbacks (menu-bridge record)))
    (tset callbacks (menu-bridge record) (fn [id _item] (run-menu record id callbacks)))))

{: begin-rename : begin-marker-edit : cancel : commit : editing? : step : open-menu : run-menu : ensure-bridges : menu-bridge}
