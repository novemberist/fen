;; Zeitleiste, ein allgemeines Widget ohne Bindung an Animationsdaten (Abnehmer: Animationen ansehen und
;; nachbessern, Zeitleisten der Szene). Lineal mit Zeit (Bilder oder Sekunden:Bilder), Abspielmarke, Spuren mit
;; Namen in der Kopfspalte, Schlüssel als Rauten, Bereiche mit Griffen an Anfang und Ende, Zoom und Verschieben, Bildlauf
;; über die Spuren. Daten kommen als einfache Tabelle herein, Änderungen gehen als Rückrufe hinaus: Das Widget ändert nie
;; Schlüssel oder Bereiche selbst, der Aufrufer schreibt seinen Text und reicht den neuen Stand mit set-data herein.
;; Rückgängig liegt deshalb beim Aufrufer (Dokumentmodell). Nur Ansicht, Auswahl und Abspielmarke gehören dem Widget.
;;
;;   (local timeline (require :ui_widgets_timeline))
;;   (timeline.add-root :haupt root routes)
;;   (local z (timeline.create {:parent root :rect [0 400 1280 320] :fps 30
;;                              :data {:tracks [{:id "tuer" :name "Tür" :keys [0 0.5 1]}]
;;                                     :ranges [{:id "spiel" :label "Wiedergabe" :start 0 :end 2 :shade true}]}
;;                              :on-move "verschoben" :on-delete "geloescht" :on-scrub "marke"}))
;;   (timeline.set-data z neuer-stand)
;;
;; Rückrufe sind Namen aus der Tabelle des Schritts (F5), alle mit (eintrag daten):
;;   :on-scrub  {:time :frame :phase} Abspielmarke: :begin (Druck ins Lineal, springt), :change (Zug), :end (Loslassen),
;;              :jump (Taste, von außen nie)
;;   :on-move   {:moves [{:track :index :from :to}]} beim Loslassen eines Zugs an Schlüsseln, ein Schritt der Geschichte
;;   :on-delete {:keys [{:track :index :time}]} Entf, Rücktaste oder (delete-selection z)
;;   :on-range  {:id :start :end :phase} Zug an Anfang oder Ende eines Bereichs: :begin, :change, :end, :cancel
;;   :on-select {:keys [{:track :index :time}] :count} nach einer Änderung der Auswahl (einmal je Schritt)
;;   :on-view   {:zoom :start :scroll} nach Zoom, Verschieben oder Bildlauf (Editorzustand, keine Geschichte)
;;   :on-units  {:units} Umschalten Bilder/Sekunden (Strg+T wie Blender, Knopf in der Ecke)
;;   :on-context {:kind :key|:range|:ruler|:empty :track :time :x :y} rechte Taste; das Menü baut der Aufrufer (am Namen
;;              einer Spur öffnet das Widget sein eigenes, ui_widgets_timeline_tracks.fnl)
;;   :on-track  {:id :tracks} Klick auf einen Namen: wählt die Spur samt ihren Schlüsseln (wie Unity)
;;   :on-reorder {:id :from :to} Ziehen am Namen (Einfügemarke zwischen den Zeilen) oder Menü „Nach oben“/„Nach unten“
;;   :on-group {:kind :toggle|:rename|:reorder|:delete :id …} Gruppen von Spuren (nur mit :groups in den Daten):
;;              Rückmeldungen und Menü: ui_widgets_timeline_tracks.fnl
;;   :on-marker {:kind :new|:move|:resize|:text|:color|:delete :id …} Markenspur unter den Spuren (nur mit :markers in
;;              den Daten): ui_widgets_timeline_markers.fnl
;;   :on-rename, :on-track-delete: ui_widgets_timeline_tracks.fnl; :on-play, :on-pause, :on-stop, :on-loop und :on-scrub
;;              beim Abspielen: ui_widgets_timeline_transport.fnl (Transportleiste über dem Lineal, :transport false ohne)
;; Maße und Rechnung: ui_timeline_model.fnl, Zeichnen: ui_widgets_timeline_draw.fnl, Transport:
;; ui_widgets_timeline_transport.fnl, Umbenennen und Menü: ui_widgets_timeline_tracks.fnl.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local actions (require :actions))
(local widgets (require :ui_widgets))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local window-bar (require :ui_widgets_window_bar))
(local metrics (require :ui_metrics))
(local model (require :ui_timeline_model))
(local painter (require :ui_widgets_timeline_draw))
(local transport (require :ui_widgets_timeline_transport))
(local tracks (require :ui_widgets_timeline_tracks))
(local markers (require :ui_widgets_timeline_markers))
(local pointer-units (require :ui_pointer_units))
(local {: t} (require :lang))

(local CONTENT 40000)
(local WHEEL-ZOOM 1.25)
(local WHEEL-ROWS 3)
(local WHEEL-PAN 40)
(local KEY-ESCAPE 41)
(local KEY-BACKSPACE 42)
(local KEY-DELETE 76)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local KEY-A 4)
(local KEY-F 9)
(local KEY-T 23)
(local KEY-SPACE 44)
(local KEY-F2 59)

(fn mods [] (or (actions.modifiers) 0))
(fn ctrl? [] (= 1 (bit.band (mods) 1)))
(fn shift? [] (= 2 (bit.band (mods) 2)))

(fn mode-of-mods []
  "Auswahl nach Umschaltern: Umschalt nimmt dazu, Strg schaltet um (Blender, Unity), sonst ersetzt."
  (if (ctrl?) :toggle (shift?) :add :only))

(fn can? [record part]
  "Ob dieser Teil bearbeitbar ist (:keys Schlüssel ziehen und löschen, :ranges Ränder der Bereiche, :markers Marken,
  :tracks Spuren umbenennen, umordnen, löschen und ihr Menü)."
  (= true (. record.edit-parts part)))

(fn keys-editable? [record track]
  "Ob die Schlüssel der Spur ziehbar und löschbar sind: alle mit :editable :keys, sonst nur Spuren mit
  :editable true (etwa die Versatzspur eines Knochens neben Spuren, die nur zum Ansehen sind)."
  (or (can? record :keys) (and track (= track.editable true))))

(fn edit-parts [given]
  ":editable als Wahrheitswert (alles oder nichts) oder als Tabelle der bearbeitbaren Teile, etwa
  {:ranges true :markers true}: was sie nicht nennt, ist nur zum Ansehen."
  (if (= (type given) :table)
      {:keys (= given.keys true) :ranges (= given.ranges true) :markers (= given.markers true)
       :tracks (= given.tracks true)}
      (let [on (not= given false)]
        {:keys on :ranges on :markers on :tracks on})))

(fn call [record name data callbacks]
  (let [callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn local-of [record x y]
  "Ereignisort (Einheit der Oberfläche) → relativ zur linken oberen Ecke des Widgets."
  (let [(rx ry) (engine.element-rect record.hit)]
    (values (- x rx) (- y ry))))

(fn outer-shift [record]
  "Bildlauf äußerer Rollbereiche (wie die Knotenfläche: das sichtbare Rechteck enthält ihn schon, die Zeichnung bekäme ihn
  über die Uniform ein zweites Mal)."
  (var x 0)
  (var y 0)
  (var current (engine.element-parent record.root))
  (for [_ 1 (engine.element-count) &until (not current)]
    (when (engine.element-scroll? current)
      (set x (+ x (engine.element-scroll-x current)))
      (set y (+ y (engine.element-scroll-y current))))
    (set current (engine.element-parent current)))
  (values x y))

;; --- Ansicht ---

(fn apply-view [record]
  "Bildlauf der Spurfläche und der Kopfspalte: nur Uniform, solange die Aufnahme die Ansicht enthält; sonst ein neues
  Fenster um die Ansicht und einmal neu aufnehmen."
  (let [m record.model]
    (when (or record.dirty-body (not (painter.covers? record.rec m)))
      (set record.rec (painter.window-of m))
      (set record.dirty-body true)
      (set record.dirty-names true)
      (set record.dirty-live true)
      (set record.dirty-over true))
    (let [rec record.rec
          (bx by) (engine.element-rect record.body-view)
          (hx hy) (engine.element-rect record.head-view)
          (ox oy) (outer-shift record)]
      (let [sx (- (painter.cx rec m.start) bx ox)
            sy (- (painter.cy rec m.scroll) by oy)
            shift (if m.drag (* rec.zoom m.drag.delta) 0)]
        (engine.set-element-scroll record.body-view sx sy)
        (engine.set-element-scroll record.over-view sx sy)
        (engine.set-element-scroll record.live-view (- sx shift) sy))
      (engine.set-element-scroll record.head-view (- painter.BASE hx ox) (- (painter.cy rec m.scroll) hy oy)))))

(fn view-changed [record vertical-only]
  "Nach Zoom, Verschieben oder Bildlauf: Lineal und Marke neu, die Spurfläche nur, wenn das Fenster nicht mehr reicht.
  Ein Bildlauf nur über die Spuren (vertical-only) nimmt nichts neu auf, solange das Fenster reicht."
  (set record.view-dirty true)
  (when (not vertical-only)
    (set record.dirty-ruler true)
    (set record.dirty-head true)
    (set record.dirty-marks true)
    (set record.dirty-over true)))

(fn redraw-all [record]
  (set record.dirty-body true)
  (set record.dirty-names true)
  (set record.dirty-live true)
  (set record.dirty-over true)
  (set record.dirty-ruler true)
  (set record.dirty-head true)
  (set record.dirty-marks true)
  (set record.view-dirty true))

(fn selection-changed [record]
  (set record.select-dirty true)
  (set record.dirty-body true)
  ;; Schlüssel und Marke schließen einander aus.
  (let [m record.model]
    (when (and m.marker-sel (> m.selected-count 0))
      (set m.marker-sel nil)
      (set record.dirty-marks true))))

;; --- Gruppen ---

(fn chevron-width []
  "Breite der Pfeilfläche einer Gruppenzeile in der Kopfspalte (vom linken Rand): Einzug und Pfeil."
  (+ (metrics.get :padding) (metrics.get :tree-twisty-width)))

(fn set-group-open [record id open callbacks]
  "Klappt eine Gruppe auf oder zu (Befehl und Klick auf den Pfeil; auch mit `:editable false` erlaubt, es ändert nichts an
  den Daten). Meldet :on-group :toggle (Editorzustand, keine Geschichte). Liefert, ob sich etwas geändert hat."
  (when (model.set-group-open record.model id open)
    (tracks.cancel record)
    (set record.hover nil)
    (redraw-all record)
    (call record :on-group {:kind :toggle : id : open} (or callbacks record.callbacks))
    true))

(fn group-open? [record id]
  (let [group (. record.model.group-by-id id)]
    (and group group.open)))

;; --- Hineinreichen und Befehle ---

(fn place-parts [record x y w h]
  "Setzt die Teile unter dem Rechteck des Widgets (ohne Leiste) um: Flächen, Zeichnungen und, je nach :markers in den
  Daten, die Markenspur am unteren Rand (ohne sie verborgen und ohne Fläche)."
  (let [m record.model
        top (model.top m)
        head m.head
        mh (model.marker-height m)
        rest (- h top mh)]
    (engine.set-element-rect record.hit x y w h)
    (engine.set-element-rect record.frame x y w h)
    (engine.set-element-rect record.back-ruler x y w top)
    (engine.set-element-rect record.back-head x (+ y top) head rest)
    (engine.set-element-rect record.back-body (+ x head) (+ y top) (- w head) rest)
    (engine.set-element-rect record.ruler-view (+ x head) y (- w head) top)
    (engine.set-element-rect record.head-view x (+ y top) head rest)
    (engine.set-element-rect record.body-view (+ x head) (+ y top) (- w head) rest)
    (engine.set-element-rect record.live-view (+ x head) (+ y top) (- w head) rest)
    (engine.set-element-rect record.over-view (+ x head) (+ y top) (- w head) rest)
    (let [shown (> mh 0)
          my (+ y h (- mh))]
      (engine.set-element-hidden record.back-mk-head (not shown))
      (engine.set-element-hidden record.back-mk-body (not shown))
      (engine.set-element-hidden record.marks-view (not shown))
      (engine.set-element-rect record.back-mk-head x (if shown my y) (if shown head 0) mh)
      (engine.set-element-rect record.back-mk-body (+ x head) (if shown my y) (if shown (- w head) 0) mh)
      (engine.set-element-rect record.marks-view x (if shown my y) (if shown w 0) mh))))


(fn set-data [record data]
  "Neuer Stand aus der Quelle des Aufrufers. Auswahl (über Spur und Zeit), Ansicht und Abspielmarke bleiben; ein
  laufender Zug endet ohne Meldung. Kommt die Markenspur dazu oder fällt sie weg, ordnet sich das Widget neu."
  (let [had (not= nil record.model.markers)]
    (model.set-data record.model data)
    (set record.marker-hover nil)
    (when (not= had (not= nil record.model.markers))
      (let [[x y w h] record.inner]
        (place-parts record x y w h)
        (model.set-size record.model w h)
        (engine.ui-layout))))
  (tracks.cancel record)
  (set record.reorder nil)
  (set record.mode nil)
  (set record.press nil)
  (set record.marquee nil)
  (set record.hover nil)
  (redraw-all record)
  record)

(fn set-playhead [record time]
  "Abspielmarke von außen (Wiedergabe des Aufrufers); meldet nichts."
  (model.set-playhead record.model time false)
  (set record.dirty-head true)
  (set record.dirty-over true)
  record)

(fn set-units [record units callbacks]
  (when (not= units record.model.units)
    (set record.model.units units)
    (set record.dirty-ruler true)
    (set record.dirty-head true)
    (when record.units-button (basic.set-selected record.units-button (= units :seconds)))
    (call record :on-units {: units} (or callbacks record.callbacks)))
  record)

(fn toggle-units [record callbacks]
  (set-units record (if (= record.model.units :seconds) :frames :seconds) callbacks))

(fn frame-all [record]
  "Gewählte Schlüssel ins Bild, ohne Auswahl alles (Unity F; Knopf in der Ecke)."
  (model.frame-all record.model)
  (view-changed record)
  record)

(fn set-view [record zoom start scroll]
  "Ansicht von außen (Editorzustand je Dokument)."
  (let [m record.model]
    (set m.zoom (math.max 0.5 (math.min (model.zoom-max m) zoom)))
    (set m.start start)
    (set m.scroll (or scroll 0))
    (model.set-size m m.width m.height))
  (view-changed record)
  record)

(fn view [record]
  (let [m record.model] (values m.zoom m.start m.scroll)))

(fn selected-keys [record] (model.selection-list record.model))

(fn select-all [record]
  (model.select-all record.model)
  (selection-changed record)
  record)

(fn clear-selection [record]
  (when (model.clear-selection record.model) (selection-changed record))
  (when (model.select-marker record.model nil) (set record.dirty-marks true))
  record)

(fn delete-selection [record callbacks]
  "Befehl „Löschen“: meldet die gewählten Schlüssel mit :on-delete (die gewählte Marke mit :on-marker :delete); der
  Aufrufer nimmt sie aus seiner Quelle. Mit :editable false geschieht nichts."
  (let [list (icollect [_ entry (ipairs (model.selection-list record.model))]
               (when (keys-editable? record (. record.model.by-id entry.track)) entry))]
    (if (and (can? record :markers) (= (length list) 0) record.model.marker-sel)
        (markers.delete-selected record (or callbacks record.callbacks))
        (do
          (when (> (length list) 0)
            (call record :on-delete {:keys list} (or callbacks record.callbacks)))
          (length list)))))

(fn gesture [record] record.mode)

(fn set-rect [record x y w h]
  "Legt das Widget um; nichts wird neu aufgenommen außer dem Lineal."
  (let [m record.model
        bar record.bar
        outer-y y
        y (+ y bar)
        h (- h bar)]
    (set record.inner [x y w h])
    (engine.set-element-rect record.root x outer-y w (+ h bar))
    (when record.back-bar (engine.set-element-rect record.back-bar x outer-y w bar))
    (transport.place record x outer-y)
    (place-parts record x y w h)
    (let [size (metrics.get :toolbar-button-width)
          pad (math.floor (/ (- model.RULER size) 2))]
      (when record.units-button (basic.set-rect record.units-button (+ x (metrics.get :padding)) (+ y pad) size size))
      (when record.fit-button (basic.set-rect record.fit-button (+ x (metrics.get :padding) size (metrics.get :gap)) (+ y pad) size size)))
    (model.set-size m w h)
    (engine.ui-layout)
    (redraw-all record))
  record)

;; --- Orte für Aufrufer und Prüfungen (Einheiten der Oberfläche) ---

(fn screen-of-time [record time]
  "Lage einer Zeit im Lineal: x, y (Mitte des Lineals)."
  (let [(rx ry) (engine.element-rect record.hit)]
    (values (+ rx (model.x-of record.model time)) (+ ry (* 0.5 model.RULER)))))

(fn screen-of-key [record track-id time]
  "Mitte der Raute eines Schlüssels; nil, wenn die Spur fehlt."
  (let [m record.model
        track (. m.by-id track-id)]
    (when track
      (let [(rx ry) (engine.element-rect record.hit)]
        (values (+ rx (model.x-of m time)) (+ ry (model.row-y m (model.row-of-track m track)) (* 0.5 model.ROW)))))))

(fn screen-of-group-key [record group-id time]
  "Mitte der Raute eines Schlüssels auf der Gruppenzeile; nil, wenn es die Gruppe nicht gibt."
  (let [m record.model
        group (. m.group-by-id group-id)]
    (when group
      (let [(rx ry) (engine.element-rect record.hit)]
        (values (+ rx (model.x-of m time)) (+ ry (model.row-y m group.index) (* 0.5 model.ROW)))))))

(fn screen-of-group [record group-id part]
  "Ort an einer Gruppenzeile in der Kopfspalte: :chevron (Pfeil) oder der Name (Vorgabe, Mitte der Kopfspalte)."
  (let [m record.model
        group (. m.group-by-id group-id)]
    (when group
      (let [(rx ry) (engine.element-rect record.hit)]
        (values (+ rx (if (= part :chevron) (- (chevron-width) (* 0.5 (metrics.get :tree-twisty-width))) (* 0.5 m.head)))
                (+ ry (model.row-y m group.index) (* 0.5 model.ROW)))))))

(fn screen-of-track [record track-id]
  "Mitte des Namens einer Spur in der Kopfspalte (bei zugeklappter Gruppe die Zeile der Gruppe)."
  (let [m record.model
        track (. m.by-id track-id)]
    (when track
      (let [(rx ry) (engine.element-rect record.hit)]
        (values (+ rx (* 0.5 m.head)) (+ ry (model.row-y m (model.row-of-track m track)) (* 0.5 model.ROW)))))))

(fn screen-of-range [record range-id side]
  "Griff eines Bereichs (:start oder :end) im Band."
  (let [m record.model]
    (var found nil)
    (each [_ range (ipairs m.ranges)] (when (= range.id range-id) (set found range)))
    (when found
      (let [(rx ry) (engine.element-rect record.hit)
            (s e) (model.range-shown m found)]
        (values (+ rx (model.x-of m (if (= side :start) s e)))
                (+ ry model.RULER (* model.ROW (- found.index 1)) (* 0.5 model.ROW)))))))

;; --- Marken ---
(fn screen-of-marker [record marker-id side]
  "Ort an einer Marke in der Markenspur: :start (linker Rand), :end (rechter Rand) oder :middle (Vorgabe: Mitte des
  Blocks; bei einer Punktmarke der Stiel für :start und :end, sonst die Mitte des Schilds); nil, wenn es die Marke nicht gibt."
  (let [m record.model
        marker (and m.markers (. m.marker-by-id marker-id))]
    (when marker
      (let [(rx ry) (engine.element-rect record.hit)
            (s e) (model.marker-shown m marker)
            xs (+ rx (model.x-of m s))
            xe (+ rx (model.x-of m e))
            y (+ ry (model.marker-top m) (* 0.5 model.MARKER-ROW))]
        (values (if (= side :start) (if (model.marker-section? marker) (+ xs 1) xs)
                    (= side :end) (if (model.marker-section? marker) (- xe 1) xs)
                    (model.marker-section? marker) (* 0.5 (+ xs xe))
                    (+ xs (* 0.5 marker.label-w)))
                y)))))

;; --- Züge ---

(fn scrub [record lx phase callbacks]
  (let [m record.model
        time (model.set-playhead m (model.time-at m lx) true)]
    (set record.dirty-head true)
    (set record.dirty-over true)
    (call record :on-scrub {: time :frame (model.frame-of m time) : phase} callbacks)))

(fn jump [record time callbacks]
  (let [m record.model]
    (when time
      (model.set-playhead m time false)
      (set record.dirty-head true)
      (set record.dirty-over true)
      (call record :on-scrub {:time m.playhead :frame (model.frame-of m m.playhead) :phase :jump} callbacks))))

(fn range-event [record phase callbacks]
  (let [m record.model
        drag m.range-drag
        range (. m.ranges drag.index)]
    (call record :on-range {:id range.id :start drag.start :end drag.end : phase} callbacks)))

(fn press-left [record lx ly callbacks]
  (let [m record.model
        place (model.region m lx ly)
        selecting (mode-of-mods)]
    (set record.press {:x lx :y ly :place place})
    (if (engine.key-down? :space)
        (do (set record.mode :pan) (transport.space-used record))
        (= place :ruler)
        (do (set record.mode :scrub) (scrub record lx :begin callbacks))
        (= place :band)
        (let [(index side) (model.hit-range m lx ly)]
          (when (and index (can? record :ranges))
            (model.begin-range-drag m index side)
            (set record.mode :range)
            (set record.dirty-ruler true)
            (range-event record :begin callbacks)))
        (= place :header)
        (let [row (model.row-at m ly)
              entry (and row (. m.tracks row))]
          (set record.press.row row)
          (when row
            (if (and entry.group-row (< lx (chevron-width)))
                ;; Pfeil der Gruppe: auf- oder zuklappen, kein Wählen und kein Umordnen.
                (do (set record.press.row nil)
                    (set-group-open record entry.id (not entry.open) callbacks))
                (let [(ids groups) (model.select-track-and-keys m row selecting)]
                  (selection-changed record)
                  (set record.dirty-names true)
                  (call record :on-track {:id entry.id :kind (if entry.group-row :group :track) :tracks ids : groups}
                        callbacks)))))
        (= place :markers)
        (let [(marker part) (model.marker-at m lx ly)]
          (markers.press record lx marker part))
        (= place :body)
        (let [(row index) (model.hit-key m lx ly)]
          (set record.press.row row)
          (set record.press.index index)
          (when row
            (let [track (. m.tracks row)
                  time (. track.keys index)]
              (if (not= selecting :only)
                  (do (model.select-key m row index selecting) (selection-changed record))
                  ;; Ein Druck auf einen gewählten Schlüssel lässt die Auswahl stehen (zum Ziehen); der Klick ohne Zug
                  ;; wählt dann nur ihn (click-left).
                  (when (not (model.selected? m track.id time))
                    (model.select-key m row index :only)
                    (selection-changed record)))))))
    (when (= record.mode :pan)
      (set record.pan {:x lx :y ly}))))

(fn click-left [record callbacks]
  (let [m record.model
        press record.press]
    (when (can? record :markers) (markers.click record callbacks))
    (when (and press (= press.place :body) (not record.mode) (= (mode-of-mods) :only))
      (if press.row
          (when (> m.selected-count 1)
            (model.select-key m press.row press.index :only)
            (selection-changed record))
          (when (model.clear-selection m) (selection-changed record))))))

(fn begin-key-drag [record]
  (let [m record.model]
    (model.begin-drag m (when (not (can? record :keys)) (fn [track] (keys-editable? record track))))
    (set record.mode :keys)
    (set record.dirty-body true)
    (set record.dirty-live true)
    (set record.dirty-over true)))

(fn on-drag [record lx ly callbacks]
  (let [m record.model
        press record.press]
    (case record.mode
      :pan (do
             (model.pan-by m (- lx record.pan.x) (- ly record.pan.y))
             (set record.pan.x lx)
             (set record.pan.y ly)
             (view-changed record))
      :scrub (scrub record lx :change callbacks)
      :range (do
               (model.range-drag-to m (model.time-at m lx) (not (ctrl?)))
               (set record.dirty-ruler true)
               (set record.dirty-body true)
               (range-event record :change callbacks))
      :keys (let [before m.drag.delta]
              (model.drag-to m (/ (- lx press.x) m.zoom) (not (ctrl?)))
              ;; Nur der Bildlauf des Zugs ändert sich (apply-view), keine Aufnahme.
              (when (not= before m.drag.delta)
                (set record.view-shift true)
                ;; Ein nur an einem Ende gezogener Abschnitt wird mit jedem Versatz neu gezeichnet (Überlagerung).
                (when m.drag.stretch (set record.dirty-over true))))
      :reorder (let [gap (model.reorder-gap m record.reorder.info ly)]
                 (when (not= gap record.reorder.gap)
                   (set record.reorder.gap gap)
                   (set record.dirty-names true)))
      :marker (markers.on-drag record lx (not (ctrl?)))
      :marquee (do
                 (set record.marquee.x1 lx)
                 (set record.marquee.y1 ly)
                 (set record.dirty-over true))
      _ (if (and press (= press.place :header) press.row (not (can? record :tracks)))
            nil
            (and press (= press.place :header) press.row)
            (do
              ;; Ziehen am Namen ordnet die Spur um (Blender, Unity); die Fuge zeigt die Kopfspalte.
              (set record.mode :reorder)
              (set record.reorder (let [info (model.reorder-info m press.row)]
                                    {: info :gap (if (= info.kind :group) (. m.tracks press.row :index) press.row)
                                     :id info.id}))
              (on-drag record lx ly callbacks))
            (and press (= press.place :markers) (not (can? record :markers)))
            nil
            (and press (= press.place :markers) (not press.marker) (= record.marker-sections false))
            ;; Nur Punktmarken (Ereignisse): Ziehen im Leeren zieht keinen Abschnitt auf.
            nil
            (and press (= press.place :markers))
            (do
              (markers.begin-drag record)
              (markers.on-drag record lx (not (ctrl?))))
            (and press (= press.place :body))
            (do
              (if press.row
                  (when (keys-editable? record (. m.tracks press.row)) (begin-key-drag record))
                  (do
                    (set record.mode :marquee)
                    (set record.marquee {:x0 press.x :y0 press.y :x1 press.x :y1 press.y :mode (mode-of-mods)})))
              (when record.mode (on-drag record lx ly callbacks)))))))

(fn end-drag [record callbacks]
  (let [m record.model]
    (case record.mode
      :keys (let [moves (model.end-drag m)]
              (set record.dirty-body true)
              (set record.dirty-live true)
              (set record.dirty-over true)
              (set record.view-shift true)
              (when (> (length moves) 0)
                (selection-changed record)
                (call record :on-move {: moves} callbacks)))
      :marker (markers.finish record callbacks)
      :marquee (let [q record.marquee]
                 (set record.marquee nil)
                 (set record.dirty-over true)
                 (model.select-rect m q.x0 (math.max q.y0 (model.top m)) q.x1 (math.max q.y1 (model.top m)) q.mode)
                 (selection-changed record))
      :range (do
               (range-event record :end callbacks)
               (model.end-range-drag m)
               (set record.dirty-ruler true)
               (set record.dirty-body true))
      :scrub (scrub record (model.x-of m m.playhead) :end callbacks)
      :reorder (let [r record.reorder
                     info r.info
                     to (model.reorder-target info r.gap)]
                 (set record.reorder nil)
                 (set record.dirty-names true)
                 (when (not= to info.from)
                   (if (= info.kind :group)
                       (call record :on-group {:kind :reorder :id r.id :from info.from : to} callbacks)
                       (call record :on-reorder {:id r.id :from info.from : to :group info.group} callbacks))))
      _ nil)
    (set record.mode nil)))

(fn cancel-gesture [record callbacks]
  "Bricht den laufenden Zug ab (Escape, Abbruch durch die Engine): Schlüssel und Bereiche bleiben, wie sie waren."
  (let [m record.model]
    (case record.mode
      :keys (do (model.cancel-drag m) (set record.dirty-body true) (set record.dirty-live true) (set record.dirty-over true)
                (set record.view-shift true))
      :range (let [drag m.range-drag
                   range (. m.ranges drag.index)]
               (model.end-range-drag m)
               (call record :on-range {:id range.id :start range.start :end range.end :phase :cancel} callbacks)
               (set record.dirty-ruler true)
               (set record.dirty-body true))
      :marker (markers.cancel record)
      :marquee (do (set record.marquee nil) (set record.dirty-over true))
      :reorder (do (set record.reorder nil) (set record.dirty-names true))
      _ nil)
    (set record.mode nil)
    (set record.press nil)))

(fn context-of [record lx ly x y callbacks]
  (let [m record.model
        place (model.region m lx ly)
        (row index) (model.hit-key m lx ly)
        track-row (and (= place :header) (model.row-at m ly))
        marker (and (= place :markers) (model.marker-at m lx ly))]
    (if (and marker (can? record :markers))
        (markers.open-menu record marker x y)
        track-row
        (do
          ;; Wie Unity und Blender: Die Spur unter dem Zeiger wird gewählt, wenn sie es noch nicht ist.
          (when (not (. m.selected-tracks (model.row-key (. m.tracks track-row))))
            (model.select-track-and-keys m track-row :only)
            (selection-changed record)
            (set record.dirty-names true))
          (when (can? record :tracks) (tracks.open-menu record track-row x y)))
        nil)
    ;; Der Rückruf gilt für jeden Rechtsklick (Vertrag im Kopf); das eigene Menü der Spur öffnet nur, wenn die Teile
    ;; der Spur bearbeitbar sind. Ein Abnehmer, der Spuren nur anzeigt, baut sein Menü so selbst.
    (call record :on-context
          {:kind (if row :key track-row :track (= place :band) :range (= place :ruler) :ruler :empty)
           :track (if row (let [e (. m.tracks row)] (and (not e.group-row) e.id))
                      track-row (let [e (. m.tracks track-row)] (and (not e.group-row) e.id))
                      nil)
           :group (let [e (. m.tracks (or row track-row 0))] (and e (if e.group-row e.id e.group)))
           :time (if row (. m.tracks row :keys index) (model.time-at m lx)) : x : y}
          callbacks)))

(fn on-wheel [record lx wheel callbacks]
  "Rad: Strg zoomt um den Zeiger (Unreal), Umschalt verschiebt waagerecht, sonst Bildlauf über die Spuren."
  (let [m record.model]
    (if (ctrl?)
        (when (model.zoom-at m (^ WHEEL-ZOOM wheel) (math.max m.head lx)) (view-changed record))
        (shift?)
        (do (model.pan-by m (* WHEEL-PAN wheel) 0) (view-changed record))
        (let [before m.scroll]
          (model.scroll-rows m (* -1 wheel WHEEL-ROWS model.ROW))
          (when (not= before m.scroll) (view-changed record true))))))

(fn on-key [record key callbacks]
  "Einzeltasten gehören dem Fokusziel; mit Fokus in einem Textfeld ruhen sie."
  (let [m record.model
        frame (/ 1 m.fps)]
    (if (= key KEY-ESCAPE) (if record.mode (cancel-gesture record callbacks) (clear-selection record))
        (= key KEY-F2) (when (can? record :markers) (markers.begin-edit record))
        (or (= key KEY-DELETE) (= key KEY-BACKSPACE)) (delete-selection record callbacks)
        (and (= key KEY-A) (ctrl?)) (select-all record)
        (and (= key KEY-T) (ctrl?)) (toggle-units record callbacks)
        (= key KEY-F) (frame-all record)
        (= key KEY-LEFT) (jump record (model.snap m (- m.playhead frame)) callbacks)
        (= key KEY-RIGHT) (jump record (model.snap m (+ m.playhead frame)) callbacks)
        (= key KEY-UP) (jump record (model.neighbour-key m m.playhead 1) callbacks)
        (= key KEY-DOWN) (jump record (model.neighbour-key m m.playhead -1) callbacks)
        (= key KEY-HOME) (transport.to-start record callbacks)
        (= key KEY-END) (transport.to-end record callbacks)
        (= key KEY-SPACE) (transport.space-pressed record)
        nil)))

(fn handle [record kind target button key _dx _dy callbacks _step x y wheel-y]
  (when (= target record.hit)
    (set record.callbacks callbacks)
    (let [(lx ly) (local-of record x y)]
      (case kind
        :press (case button
                 1 (press-left record lx ly callbacks)
                 2 (do (set record.mode :pan) (set record.pan {:x lx :y ly}))
                 _ nil)
        :drag-move (when (or (= button 1) (= button 2)) (on-drag record lx ly callbacks))
        :click (case button
                 1 (click-left record callbacks)
                 3 (context-of record lx ly x y callbacks)
                 _ nil)
        :double-click (when (= button 1)
                        (let [m record.model
                              place (model.region m lx ly)
                              row (and (= place :header) (model.row-at m ly))
                              entry (and row (. m.tracks row))
                              ;; Der Pfeil einer Gruppe klappt schon mit jedem Druck; ein Doppelklick dort benennt
                              ;; nicht um (sonst zweimal geklappt und das Feld offen).
                              arrow (and entry entry.group-row (< lx (chevron-width)))
                              marker (and (= place :markers) (model.marker-at m lx ly))]
                          (when (and row (not arrow) (can? record :tracks)) (tracks.begin-rename record row))
                          (when (and marker (can? record :markers)) (tracks.begin-marker-edit record marker.id))))
        :drag-end (end-drag record callbacks)
        :release (when (or (= record.mode :pan) (= record.mode :scrub)) (end-drag record callbacks))
        :cancel (cancel-gesture record callbacks)
        :wheel (when (and wheel-y (not= wheel-y 0) (not record.mode)) (on-wheel record lx wheel-y callbacks))
        :key (on-key record key callbacks)
        :pointer-leave (when (or record.hover record.range-hover record.marker-hover)
                         (markers.clear-hover record)
                         (set record.hover nil)
                         (set record.range-hover nil)
                         (set record.dirty-over true)
                         (set record.dirty-ruler true))
        _ nil)))
  record)

;; --- Arbeit je Schritt: nur was sich geändert hat ---

(fn update-hover [record]
  "Schlüssel oder Griff unter dem Zeiger hervorheben; fragt das Modell nur, wenn sich der Zeiger bewegt hat."
  (when (and (not record.mode) (= (engine.hovered-element) record.hit))
    (let [(mx my) (pointer-units.pointer-in-units)]
      (when (or (not= mx record.hover-x) (not= my record.hover-y))
        (set record.hover-x mx)
        (set record.hover-y my)
        (let [m record.model
              (lx ly) (local-of record mx my)
              (row index) (model.hit-key m lx ly)
              (range side) (model.hit-range m lx ly)
              old record.hover
              old-range record.range-hover]
          (when m.markers (markers.update-hover record lx ly))
          (when (not (and (= row (and old old.row)) (= index (and old old.index))))
            (set record.hover (and row {: row : index}))
            (set record.dirty-over true))
          (when (not (and (= range (and old-range old-range.index)) (= side (and old-range old-range.side))))
            (set record.range-hover (and range {:index range : side}))
            (set record.dirty-ruler true)))))))

(fn flush [record callbacks]
  (let [m record.model]
    (when record.select-dirty
      (set record.select-dirty false)
      (call record :on-select {:keys (model.selection-list m) :count m.selected-count} callbacks))
    (when (or record.view-dirty record.dirty-body record.view-shift)
      (set record.view-shift false)
      (when record.view-dirty
        (set record.view-dirty false)
        (call record :on-view {:zoom m.zoom :start m.start :scroll m.scroll} callbacks))
      (apply-view record))
    (when record.dirty-body
      (set record.dirty-body false)
      (painter.draw-rows record)
      (painter.draw-keys record))
    (when record.dirty-live
      (set record.dirty-live false)
      (painter.draw-live record))
    (when record.dirty-names
      (set record.dirty-names false)
      (painter.draw-names record))
    (when record.dirty-over
      (set record.dirty-over false)
      (painter.draw-over record))
    (when record.dirty-ruler
      (set record.dirty-ruler false)
      (painter.draw-ruler record))
    ;; Markenspur: neu bei jeder Änderung und mit der Abspielmarke (ihre Linie läuft durch die Spur).
    (when (or record.dirty-marks (and m.markers record.dirty-head))
      (set record.dirty-marks false)
      (painter.draw-marks record))
    (when record.dirty-head
      (set record.dirty-head false)
      (painter.draw-head record))))

(fn ensure-bridges [record callbacks]
  "Die Knöpfe der Ecke rufen über Namen; die Brücken entstehen einmal je Tabelle des Schritts (F5) und stehen in
  record.bridges, damit sie beim Entfernen abgemeldet werden."
  (when callbacks
    (set record.callbacks callbacks)
    (when (not (. callbacks record.bridge-units))
      (tset callbacks record.bridge-units
            (fn [button _]
              (set-units record (if button.state.selected :seconds :frames) callbacks)))
      (tset callbacks record.bridge-fit (fn [_] (frame-all record))))
    (transport.ensure-bridges record callbacks)
    (tracks.ensure-bridges record callbacks)
    (markers.ensure-bridges record callbacks)))

(fn advance [records callbacks _step]
  (for [index 1 (length records)]
    (let [record (. records index)]
      (when (and record (= record.kind :timeline) (engine.element? record.root))
        (ensure-bridges record callbacks)
        (transport.step-space record callbacks)
        (transport.step-play record callbacks _step)
        (tracks.step record callbacks)
        (update-hover record)
        (form.focus-ring-visible record (and (= (engine.focused-element) record.hit)
                                             (not= 0 (bit.band (engine.element-state record.hit) 64))))
        (flush record callbacks)))))

;; --- Bau ---

(fn create [options]
  "Zeitleiste. options: :parent :rect :data ({:tracks [{:id :name :keys}] :ranges [{:id :label :start :end :shade}]})
  :fps (Vorgabe 30) :units (:frames Vorgabe oder :seconds) :zoom (Einheiten je Sekunde; ohne Angabe eingepasst) :head
  (Breite der Kopfspalte, Vorgabe 160) :min-time (kleinste Zeit, Vorgabe 0; false: keine) :buttons (Vorgabe true: Knöpfe
  Sekunden und Einpassen in der Ecke) :transport (Vorgabe true: Transportleiste über dem Lineal) :loop (Vorgabe true:
  Schleife an) :editable (Vorgabe true; false: nur ansehen: kein Zug an Schlüsseln und Bereichen, kein Löschen,
  Umbenennen, Umordnen und Menü der Spur; Wahl, Marke, Wiedergabe und Ansicht bleiben; eine Tabelle nennt die
  bearbeitbaren Teile, etwa {:ranges true :markers true}) :frame-buttons (Vorgabe false; true: Bild zurück und Bild vor in
  der Transportleiste) :clock (:widget Vorgabe: das Widget spielt selbst; :caller: der Aufrufer führt die Marke und den
  Abspielknopf) :rate (Tempo der Wiedergabe, Vorgabe 1; set-rate) :extra (fremde Knöpfe der
  Transportleiste, {:name :symbol :hint :toggle :selected :enabled :callback}; set-extra) :marker-label (Name der Markenspur in der
  Kopfspalte, Vorgabe „Marken“) :marker-text (Text einer neuen Marke) :marker-colors (false: kein Menü Farbe)
  :marker-sections (false: nur Punktmarken, kein Aufziehen) :font :font-size :colors und die Rückrufnamen aus dem
  Dateikopf."
  (let [opts (or options {})
        (x outer-y w outer-h) (table.unpack (or opts.rect [0 0 800 240]))
        bar (if (= opts.transport false) 0 (transport.bar-height))
        y (+ outer-y bar)
        h (- outer-h bar)
        m (model.new {:fps opts.fps :units opts.units :head opts.head :zoom opts.zoom :min-time opts.min-time})
        _ (model.set-data m opts.data)
        top (model.top m)
        head m.head
        mh (model.marker-height m)
        rest (- h top mh)
        my (+ y h (- mh))
        prefix (form.next-prefix :timeline)
        ids {}
        id (fn [name] (.. prefix "." name))
        drawing (fn [name] [:drawing {:id (id name) :width CONTENT :height CONTENT :pointer {:ignore true}}])
        tree [:free {:id (id "root") :rect [x outer-y w outer-h]}
              (if (> bar 0)
                  [:box {:id (id "back-bar") :style :toolbar :rect [x outer-y w bar] :pointer {:ignore true}}]
                  [:free {:id (id "back-bar") :rect [x outer-y 0 0] :hidden true}])
              [:box {:id (id "back-body") :style :panel-view :rect [(+ x head) (+ y top) (- w head) rest]
                     :pointer {:ignore true}}]
              [:box {:id (id "back-head") :style :panel :rect [x (+ y top) head rest] :pointer {:ignore true}}]
              [:box {:id (id "back-ruler") :style :card :rect [x y w top] :pointer {:ignore true}}]
              ;; Fläche der Markenspur (ohne :markers in den Daten verborgen und ohne Größe).
              [:box {:id (id "back-mk-head") :style :panel :rect (if (> mh 0) [x my head mh] [x y 0 0]) :hidden (= mh 0)
                     :pointer {:ignore true}}]
              [:box {:id (id "back-mk-body") :style :panel-view :rect (if (> mh 0) [(+ x head) my (- w head) mh] [x y 0 0])
                     :hidden (= mh 0) :pointer {:ignore true}}]
              [:free {:id (id "body-view") :layout :scroll :rect [(+ x head) (+ y top) (- w head) rest]}
               (drawing "rows") (drawing "keys")]
              ;; Die gezogenen Schlüssel liegen in einem eigenen Rollbereich: Ein Zug verschiebt nur dessen Bildlauf um den
              ;; Versatz (Uniform), auch bei 25.000 gewählten Schlüsseln wird je Schritt nichts neu aufgenommen.
              [:free {:id (id "live-view") :layout :scroll :rect [(+ x head) (+ y top) (- w head) rest]}
               (drawing "live")]
              [:free {:id (id "over-view") :layout :scroll :rect [(+ x head) (+ y top) (- w head) rest]}
               (drawing "over")]
              [:free {:id (id "head-view") :layout :scroll :rect [x (+ y top) head rest]}
               (drawing "names")]
              [:free {:id (id "ruler-view") :layout :scroll :rect [(+ x head) y (- w head) top]}
               (drawing "ruler") (drawing "head-mark")]
              [:free {:id (id "marks-view") :layout :scroll :rect (if (> mh 0) [x my w mh] [x y 0 0]) :hidden (= mh 0)}
               (drawing "marks")]
              [:box {:id (id "hit") :rect [x y w h] :color [0 0 0 0]
                     :pointer {:hit true :drag true :capture true :wheel true}
                     :focusable true :takes-arrows true}]
              [:box {:id (id "frame") :style :entry :color [0 0 0 0] :rect [x y w h] :hidden true
                     :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        hit (. ids (id "hit"))
        part (fn [name] (. ids (id name)))
        visual (fn [name] (part name))
        record (form.store-record
                :timeline prefix
                {:root root :hit hit :focus hit :frame (part "frame") :bar bar :inner [x y w h]
                 :editable (not= opts.editable false) :edit-parts (edit-parts opts.editable)
                 :frame-buttons (= opts.frame-buttons true) :rate (or opts.rate 1) :clock (or opts.clock :widget)
                 :marker-label opts.marker-label :marker-text opts.marker-text
                 ;; Fremde Knöpfe der Transportleiste ({:name :symbol :hint :toggle :selected :callback}).
                 :extra opts.extra
                 :marker-colors (not= opts.marker-colors false) :marker-sections (not= opts.marker-sections false)
                 :back-bar (and (> bar 0) (part "back-bar")) :loop (not= opts.loop false) :playing false
                 :back-body (part "back-body") :back-head (part "back-head") :back-ruler (part "back-ruler")
                 :back-mk-head (part "back-mk-head") :back-mk-body (part "back-mk-body") :marks-view (part "marks-view")
                 :marks (visual "marks")
                 :body-view (part "body-view") :live-view (part "live-view") :over-view (part "over-view") :head-view (part "head-view") :ruler-view (part "ruler-view")
                 :rows (visual "rows") :keys (visual "keys") :live (visual "live") :over (visual "over")
                 :names (visual "names") :ruler (visual "ruler") :head-mark (visual "head-mark")
                 :elements {hit true}
                 :pointers {hit true}
                 :pointer-base {hit {:hit true :drag true :capture true :wheel true}}
                 ;; Entf und Rücktaste gehören der Zeitleiste, wenn sie den Fokus hat (form.focus-takes-delete?).
                 :takes-delete true
                 :model m :font opts.font :font-size opts.font-size :colors opts.colors
                 :stats {:keys 0 :live 0 :over 0 :ruler 0 :head 0 :drawn 0 :bars 0 :marks 0}
                 :bridge-units (.. prefix ".units") :bridge-fit (.. prefix ".fit")
                 :bridges [(.. prefix ".units") (.. prefix ".fit")]
                 :on-scrub opts.on-scrub :on-move opts.on-move :on-delete opts.on-delete :on-range opts.on-range
                 :on-select opts.on-select :on-track opts.on-track :on-view opts.on-view :on-units opts.on-units
                 :on-context opts.on-context :on-reorder opts.on-reorder :on-rename opts.on-rename
                 :on-track-delete opts.on-track-delete :on-play opts.on-play :on-pause opts.on-pause
                 :on-stop opts.on-stop :on-loop opts.on-loop :on-marker opts.on-marker :on-group opts.on-group})]
    ;; Farben und Schrift gleich beim Bau merken: Nach F5 ist der Modulzustand des Themas leer, bis das Skript es neu
    ;; lädt; die erste Aufnahme kann davor liegen (wie die Knotenfläche).
    (painter.colors-of record)
    (painter.font-of record)
    (model.set-size m w h)
    (when (not opts.zoom) (model.frame-all m))
    (when (not= opts.buttons false)
      ;; Zwei flache Werkzeugknöpfe in der Ecke über den Namen, Symbole aus dem vorhandenen Satz: Uhr (Sekunden statt
      ;; Bilder, gewählt = Sekunden) und Einpassen.
      ;; Flache Symbolknöpfe quadratisch in :toolbar-button-width.
      (let [size (metrics.get :toolbar-button-width)
            pad (math.floor (/ (- model.RULER size) 2))]
        (set record.units-button
             (window-bar.flat-style
              (basic.toggle {:parent root :rect [(+ x (metrics.get :padding)) (+ y pad) size size] :symbol "clock"
                             :selected (= m.units :seconds) :on-change record.bridge-units})))
        (basic.hint record.units-button (t :w.timeline.seconds))
        (set record.fit-button
             (window-bar.flat-style
              (basic.button {:parent root :rect [(+ x (metrics.get :padding) size (metrics.get :gap)) (+ y pad) size size] :symbol "fit-all"
                             :on-click record.bridge-fit})))
        (basic.hint record.fit-button (t :w.timeline.fit))))
    (when (> bar 0) (transport.create record root x outer-y))
    (redraw-all record)
    record))

(form.add-handler :timeline handle)
(form.add-advance advance)

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Knöpfe und Formulare auf."
  (widgets.ensure-root name root routes {:watches [:basic :form]})
  root)

(fn play [record callbacks] (transport.play record callbacks))
(fn pause [record callbacks] (transport.pause record callbacks :user))
(fn stop [record callbacks] (transport.stop record callbacks))
(fn set-loop [record on callbacks] (transport.set-loop record on callbacks))
(fn playing? [record] record.playing)
(fn dragging? [record]
  "Ob das Widget gerade einen Zug führt (Marke, Bereich, Schlüssel, Rahmen, Verschieben): Der Aufrufer baut seine
  Vorschau dann nicht je Schritt neu auf (Aufschub bis zum Loslassen)."
  (and record (not= nil record.mode) true))
(fn set-playing [record playing]
  "Zustand des Abspielknopfs von außen nachführen (Uhr des Aufrufers): kein Rückruf, keine Marke. Der Aufrufer
  meldet so das Ende der Laufzeit."
  (transport.set-playing record playing))
(fn set-clock [record clock]
  "Wer die Marke führt: :widget (Vorgabe, das Widget spielt selbst) oder :caller (der Aufrufer). Nur ein
  Wechsel wirkt; er hält Marke und Auswahl, und der Abspielknopf geht dabei aus."
  (let [wanted (if (= clock :caller) :caller :widget)]
    (when (not= wanted record.clock)
      (set record.clock wanted)
      (transport.set-playing record false))
    record.clock))
(fn set-rate [record rate]
  "Tempo der Wiedergabe (1 Echtzeit, 2 doppelt so schnell); die Marke rückt je Schritt um rate/60 s vor."
  (set record.rate (if (and (= (type rate) :number) (> rate 0)) rate 1))
  record)
(fn set-extra [record name want]
  "Zustand eines fremden Knopfs der Transportleiste nachführen (gewählt, gesperrt); ohne Änderung geschieht
  nichts. Kennung und Zustand stehen in der Angabe `:extra` beim Anlegen."
  (transport.set-extra-state record name want)
  record)
(fn can-edit? [record part] (can? record part))
(fn step-frame [record direction callbacks] (transport.step-frame record direction callbacks))
(fn begin-rename [record track-id]
  "Befehl „Umbenennen“ für eine Spur (Kennung); liefert true, wenn das Feld offen ist."
  (let [track (. record.model.by-id track-id)]
    (and track track.index (tracks.begin-rename record track.index))))

(fn begin-group-rename [record group-id]
  "Befehl „Umbenennen“ für eine Gruppe (Kennung); nur mit :renamable true, liefert true, wenn das Feld offen ist."
  (let [group (. record.model.group-by-id group-id)]
    (and group (tracks.begin-rename record group.index))))

(fn begin-marker-edit [record marker-id]
  "Befehl „Umbenennen“ für eine Marke (Kennung); liefert true, wenn das Feld offen ist."
  (markers.begin-edit record marker-id))
(fn selected-marker [record] (let [marker (markers.selected-marker record)] (and marker marker.id)))
(fn select-marker [record marker-id]
  "Wählt eine Marke (nil: keine); Schlüssel werden dabei abgewählt."
  (markers.choose record marker-id)
  record)

{: begin-group-rename : set-group-open : group-open? : screen-of-group : screen-of-group-key
 : begin-marker-edit : selected-marker : select-marker : screen-of-marker
 : add-root : create : set-data : set-playhead : play : pause : stop : set-loop : playing? : dragging? : set-playing : set-clock : set-rate : set-extra : can-edit? : step-frame : begin-rename : set-units : toggle-units : frame-all : set-view : view
 : selected-keys : select-all : clear-selection : delete-selection : gesture : set-rect : cancel-gesture
 : screen-of-time : screen-of-key : screen-of-track : screen-of-range}
