;; Markenspur der Zeitleiste (ui_widgets_timeline.fnl): Abschnitte und Punktmarken mit Text und Farbe in einer
;; festen Spur unter den Spuren (Vorbild Godot 4.4 Animationsmarken, Unreal „Marked Frames“). Wie Schlüssel und Bereiche
;; ändert das Widget die Marken nie selbst: Jede Änderung ist eine Rückmeldung, der Aufrufer schreibt seine Quelle und
;; reicht den neuen Stand mit set-data herein. Die Spur gibt es nur, wenn die Daten `:markers` tragen (auch leer):
;;   :markers [{:id :start :end :text :color}]   Ende fehlt oder gleich Anfang: Punktmarke; Farbe: Index 1 bis 8 oder Name
;;                                               (:gray :red :olive :green :teal :blue :violet :pink), Vorgabe Grau
;;   :on-marker {:kind … :id …} mit :kind
;;       :new     {:id :start :end :text :color}  Klick (Punktmarke) oder Ziehen (Abschnitt) im Leeren; die Kennung vergibt
;;                das Widget („marker-N“), Text und Farbe sind die Vorgaben, die Marke ist danach gewählt
;;       :move    {:id :start :end :old-start :old-end}  Mitte gezogen (Länge bleibt, in ganzen Bildern, Strg: roh)
;;       :resize  {:id :side :start :end :old-start :old-end}  Rand gezogen (:side :start oder :end, mindestens ein Bild)
;;       :text    {:id :text :old}                Doppelklick, F2 oder Menü „Umbenennen“ (Feld an Ort und Stelle wie bei den Spuren)
;;       :color   {:id :color :old}               Menü „Farbe“
;;       :delete  {:id :marker}                   Entf, Rücktaste oder Befehl „Löschen“
;;   Menü „Als Schleife“ meldet :on-range {:id <Schleifenbereich oder „loop“> :start :end :phase :end :kind :loop :marker :new}
;;   (:new wahr, wenn es noch keinen Schleifenbereich gibt: der Aufrufer legt ihn an).
;; Eine Marke ist wie ein Schlüssel gewählt (Akzentrand, Griffe), nie zugleich mit Schlüsseln. Aussehen: Zeichnung `marks`
;; aus ui_widgets_timeline_draw.fnl (Farben aus dem Thema, `:marker-tones`).
(local engine (require :engine))
(local menus (require :ui_widgets_menus))
(local model (require :ui_timeline_model))
(local tracks (require :ui_widgets_timeline_tracks))
(local painter (require :ui_widgets_timeline_draw))
(local {: t} (require :lang))

(fn call [record name data callbacks]
  (let [callbacks (or callbacks record.callbacks)
        callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn dirty [record] (set record.dirty-marks true))

(fn default-text [record] (or (and record record.marker-text) (t :w.timeline.marker_default)))

(fn selected-marker [record]
  "Die gewählte Marke (Eintrag des Modells) oder nil."
  (let [m record.model]
    (and m.marker-sel (. m.marker-by-id m.marker-sel))))

(fn choose [record id]
  "Wählt die Marke (ohne Schlüssel): Schlüssel und Marke schließen einander aus."
  (let [m record.model]
    (when (model.clear-selection m)
      (set record.select-dirty true)
      (set record.dirty-body true))
    (when (not= m.marker-sel id)
      (set m.marker-sel id)
      (dirty record))))

;; --- Zeiger ---

(fn press [record lx marker part]
  "Druck in die Markenspur: eine Marke wählt sie (der Zug folgt in begin-drag), das Leere hebt die Wahl auf und merkt
  die Zeit für einen neuen Abschnitt oder eine Punktmarke."
  (let [press record.press]
    (set press.marker (and marker marker.id))
    (set press.part part)
    (set press.time (model.time-at record.model lx))
    (choose record (and marker marker.id))))

(fn begin-drag [record]
  "Erster Zug nach dem Druck: an einer Marke Verschieben oder Rand, im Leeren das Aufziehen einer neuen."
  (let [m record.model
        press record.press
        marker (and press.marker (. m.marker-by-id press.marker))]
    (if marker
        (model.begin-marker-drag m marker press.part press.time)
        (model.begin-marker-new m press.time))
    (set record.mode :marker)
    (dirty record)))

(fn on-drag [record lx snapping]
  (model.marker-drag-to record.model (model.time-at record.model lx) snapping)
  (dirty record))

(fn new-event [record start end]
  (let [m record.model
        id (model.new-marker-id m)]
    (set m.marker-sel id)
    (dirty record)
    {:kind :new : id : start : end :text (default-text record) :color 1}))

(fn finish [record callbacks]
  "Loslassen nach einem Zug: meldet die Änderung (nichts, wenn sie keine war)."
  (let [m record.model
        drag m.marker-drag
        event (model.end-marker-drag m)]
    (dirty record)
    (when event
      (set m.marker-sel event.id)
      (when (= event.kind :new)
        (set event.text (default-text record))
        (set event.color 1))
      (call record :on-marker event callbacks))
    (and drag event)))

(fn cancel [record]
  (model.cancel-marker-drag record.model)
  (dirty record))

(fn click [record callbacks]
  "Klick ohne Zug: an einer Marke bleibt es beim Wählen, im Leeren entsteht eine Punktmarke (eingerastet)."
  (let [m record.model
        press record.press]
    (when (and press (= press.place :markers) (not record.mode) (not press.marker))
      (let [t0 (model.floor-time m (model.snap m press.time))]
        (call record :on-marker (new-event record t0 t0) callbacks)))))

(fn hit [record lx ly] (model.marker-at record.model lx ly))

(fn update-hover [record lx ly]
  "Marke und Teil unter dem Zeiger merken; neu zeichnen nur bei einem Wechsel."
  (let [m record.model
        (marker part) (model.marker-at m lx ly)
        old record.marker-hover]
    (when (not (and (= (and marker marker.id) (and old old.id)) (= part (and old old.part))))
      (set record.marker-hover (and marker {:id marker.id : part}))
      (dirty record))))

(fn clear-hover [record]
  (when record.marker-hover
    (set record.marker-hover nil)
    (dirty record)))

;; --- Löschen, Text, Schleife ---

(fn delete-selected [record callbacks]
  "Befehl „Löschen“ für die gewählte Marke: meldet :delete. Liefert die Zahl der gemeldeten Marken (0 oder 1)."
  (let [marker (selected-marker record)]
    (if marker
        (do (call record :on-marker {:kind :delete :id marker.id :marker {:id marker.id :start marker.start :end marker.end
                                                                       :text marker.text :color marker.color}} callbacks)
            1)
        0)))

(fn begin-edit [record id]
  "Befehl „Umbenennen“ für eine Marke (Kennung; Vorgabe die gewählte): Textfeld an Ort und Stelle. Liefert true."
  (let [marker (. record.model.marker-by-id (or id record.model.marker-sel ""))]
    (and marker (tracks.begin-marker-edit record marker.id))))

(fn as-loop [record marker callbacks]
  (let [m record.model
        existing (accumulate [out nil _ range (ipairs m.ranges)]
                   (or out (and (= range.kind :loop) range.id)))]
    (call record :on-range {:id (or existing "loop") :start marker.start :end marker.end :phase :end :kind :loop
                            :marker marker.id :new (not existing)} callbacks)))

;; --- Menü ---

(fn menu-bridge [record] (.. record.prefix ".marker-menu"))

(fn open-menu [record marker x y]
  "Kontextmenü einer Marke am Zeiger: Umbenennen, Als Schleife (nur Abschnitte), Farbe (Untermenü), Löschen."
  (choose record marker.id)
  (set record.menu-marker marker.id)
  (let [colors []]
    (each [index name (ipairs model.MARKER-COLORS)]
      (table.insert colors {:id (.. "color-" index) :label (t (.. "w.timeline.color_" name)) :checked (= index marker.color)
                            :swatch (. (or (. (painter.colors-of record) :marker-tones) []) index)}))
    (let [items [{:id "rename" :label (t :w.timeline.marker_rename) :symbol "browser-rename"}]]
      ;; Nur Punktmarken (:marker-sections false) brauchen „Als Schleife“ nicht, ohne Farben (:marker-colors false,
      ;; etwa Ereignisse einer Animation) gibt es kein Untermenü Farbe.
      (when (not= record.marker-sections false)
        (table.insert items {:id "loop" :label (t :w.timeline.marker_loop) :symbol "loop"
                             :enabled (model.marker-section? marker)}))
      (when (not= record.marker-colors false)
        (table.insert items {:label (t :w.timeline.marker_color) :items colors}))
      (table.insert items {:separator true})
      (table.insert items {:id "delete" :label (t :w.timeline.marker_delete) :symbol "delete"})
      (menus.context {:point [x y] :area [(engine.ui-width) (engine.ui-height)] :font record.font
                      :items items :on-action (menu-bridge record)}))))

(fn run-menu [record id callbacks]
  (let [marker (. record.model.marker-by-id (or record.menu-marker ""))]
    (when marker
      (case id
        "rename" (set record.rename-pending {:marker marker.id :step (engine.raw.engine_step_number)})
        "loop" (as-loop record marker callbacks)
        "delete" (delete-selected record callbacks)
        _ (let [index (and (= (string.sub id 1 6) "color-") (tonumber (string.sub id 7)))]
            (when (and index (not= index marker.color))
              (call record :on-marker {:kind :color :id marker.id :color index :old marker.color} callbacks)))))))

(fn ensure-bridges [record callbacks]
  (when (not (. callbacks (menu-bridge record)))
    (tset callbacks (menu-bridge record) (fn [id _item] (run-menu record id callbacks)))))

{: press : begin-drag : on-drag : finish : cancel : click : hit : update-hover : clear-hover : delete-selected
 : begin-edit : open-menu : run-menu : ensure-bridges : selected-marker : choose : default-text}
