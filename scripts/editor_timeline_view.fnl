;; Der Reiter „Zeitleiste“ im unteren Bereich des Editors (neben Projekt und Konsole, wie Godots
;; Animation-Panel). Er zeigt eine `.timeline` als Spuren und Schlüssel im vorhandenen Widget (ui_widgets_timeline.fnl);
;; Vorschau, Aufnahme und Kurvenfenster folgen in späteren Stufen.
;;
;; Die Datei wird **versteckt** in der Sitzung geöffnet (wie die `.clips` des Modellreiters): Rückgängig macht keinen
;; Reiterwechsel auf, und Strg+S bei Fokus in Reiter oder Szene speichert sie mit (save-companion, aus
;; editor_app_documents.save-active). Alle Änderungen laufen über das Dokumentmodell (timeline_document.fnl).
;;
;; Geöffnet wird über „Fenster → Zeitleiste“ (`window.timeline`), über das Kopfwerkzeug „Zeitleiste öffnen“ der
;; Komponente `timeline` (editor_scene.szene-werkzeug) und über einen Doppelklick auf eine `.timeline` im
;; Projektbrowser (editor_app_documents.open-document fängt die Endung ab). Die Zeile `scene` der Datei nennt die
;; Szene der Kennungen; der Editor öffnet sie und stellt sie auf.
;;
;; Spuren entstehen durch Ziehen einer Entity aus dem Szenenbaum in den Reiter: Das Zielmenü bietet die animierbaren
;; Ziele der Entity (Register `timeline_check.targets`, dazu Felder ihrer Spielkomponenten aus dem Schema). Eine Wahl
;; schreibt `add-track` als einen Schritt; eine vorhandene Spur wird nur gemeldet. Das Menü der Spur (rechte Taste am
;; Namen) löscht sie samt Schlüsseln (`remove-track`).

(local engine (require :engine))
(local t (. (require :lang) :t))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local search-menu (require :ui_widgets_search_menu))
(local menus (require :ui_widgets_menus))
(local pointer-units (require :ui_pointer_units))
(local timeline (require :ui_widgets_timeline))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local areas (require :editor_areas))
(local scene-edit (require :scene_edit))
(local ct (require :component_types))
(local preview (require :editor_timeline_preview))
;; Aufnahme (Raute am Feld, Aufnahmeschalter, Griff schreibt Schlüssel statt der Szene).
(local recorder (require :editor_timeline_record))
(local curves (require :editor_timeline_curves))
(local {:frame-state frame-state :callbacks callbacks} (require :editor_app_state))
;; Meldet das Format :timeline am Dokumentmodell an, noch bevor die Sitzung eine Datei dieser Endung öffnet.
(local tdoc (require :timeline_document))

(fn store []
  "Zustand des Reiters (übersteht F5): die eine offene Datei, ihr Widget und die Zustandsteile der Oberfläche."
  (or (. engine.state :editor-timeline)
      (let [fresh {:path nil :entry nil :view nil :revision nil :title nil :close nil :empty nil
                   :preview-button nil :follow-button nil :curves-button nil :notice nil
                   :open-button nil :drop nil :menu nil :pending nil :pending-track nil :drop-shown false
                   :tab-open nil}]
        (tset engine.state :editor-timeline fresh)
        fresh)))

(fn message [f key args]
  "Meldung über den Weg der Anwendung (Konsole und Statuszeile; `document-message`)."
  (let [callback (. callbacks "document-message")]
    (when callback (callback (t key args)))))

(fn tab-shown? [f]
  (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :timeline)))

(fn refresh-inspector []
  "Baut den Inspektor der Szene neu, wenn der Reiter öffnet oder schließt oder die Datei wechselt: Die Raute am Feld
  braucht ihre Spalte, sonst stehen die Kanten der Felder anders."
  (let [callback (. callbacks "scene-inspector-new")]
    (when callback (callback))))

(fn current-entry [f]
  (let [s (store)
        entry (and s.path f.session (session-lib.find-entry f.session s.path))]
    (when (and entry (= entry.doc.format :timeline)) entry)))

(fn model-of [entry]
  "Das geprüfte Modell der Datei (timeline_check); es steht in den Daten des Dokuments, nicht am Dokument selbst."
  (and entry entry.doc.data entry.doc.data.model))

(fn base-name [path]
  (or (and path (path:match "([^/]+)$")) path))

(fn content-rect [f]
  "Rechteck unter der Reiterzeile im unteren Bereich (dieselbe Rechnung wie die Konsole)."
  (areas.console-rect f))

;;; Dokument und Szene

(fn bind-scene [f entry]
  "Öffnet die Szene der Zeile `scene` und stellt sie auf (die Kennungen der Spuren gelten dort). Ohne Zeile bleibt die
  aktive Szene. Eine andere Szene wird gewechselt; die Meldung nennt sie."
  (let [model (model-of entry)
        scene (and model model.scene)]
    (when (and (= (type scene) :string) (not= scene ""))
      (let [found (session-lib.find-entry f.session scene)]
        (if found
            (when (not= (session-lib.active f.session) found)
              (session-lib.activate f.session found)
              (message f :app.timeline.scene_switched {:path scene}))
            (let [(opened cause) (session-lib.open f.session scene)]
              (if opened
                  (message f :app.timeline.scene_switched {:path scene})
                  (message f :app.timeline.scene_missing {:path scene :cause (tostring cause)}))))))))

(fn set-entry [f entry]
  "Merkt die gezeigte Datei; ein Wechsel baut das Widget neu (Ansicht und Marke beginnen eingepasst) und die Vorschau
  beginnt mit der Szene und der Komponente der neuen Datei."
  (let [s (store)
        p (preview.store)]
    (recorder.stop f)
    (set s.path (session-lib.path entry))
    (set s.entry entry)
    (set s.doc nil)
    (set s.revision nil)
    (set s.pending nil)
    (set s.pending-track nil)
    (set s.time nil)
    (set p.path s.path)
    (set p.on true)
    (set p.loop nil)
    (set p.loop-override nil)
    (set p.scene-path nil)
    (when (and s.view (engine.element? s.view.root)) (engine.remove-element s.view.root))
    (set s.view nil)
    ;; Das Kurvenfenster gehört zur Datei; ein Wechsel baut es neu (Ansicht und Auswahl beginnen eingepasst).
    (curves.drop-widget f)
    f))

(fn scene-of-entry [f entry]
  "Der Pfad der Szene, in der die Kennungen der Datei gelten: die Zeile `scene`, sonst die aktive Szene."
  (let [model (model-of entry)
        scene (and model model.scene)
        active (and f.session (session-lib.active f.session))]
    (if (and (= (type scene) :string) (not= scene ""))
        scene
        (and active (= active.doc.format :scene) (session-lib.path active)))))

(fn open [f path]
  "Öffnet eine `.timeline` im Reiter (versteckt in der Sitzung). Liefert den Eintrag oder nil."
  (if (not f.session)
      (do (message f :app.timeline.not_opened {:cause (t :app.frame.no_session)}) nil)
      (let [(entry cause) (session-lib.open f.session path :timeline nil {:activate false :hidden true})]
        (if (not entry)
            (do (message f :app.timeline.not_opened {:cause (tostring (or cause path))}) nil)
            ;; Lässt sich die Datei nicht als Zeitleiste lesen, öffnet die Sitzung sie als Text: ihn zeigt der
            ;; Textreiter (bearbeitbar), statt eines leeren Zeitleistenreiters.
            (if (not= entry.doc.format :timeline)
                (do (session-lib.activate f.session entry)
                    (message f :app.timeline.as_text {:path (session-lib.path entry) :cause (tostring cause)})
                    entry)
                (and (. (store) :path) (not= (. (store) :path) (session-lib.path entry))
                     (not (preview.restore-now f))) nil
                (do (set-entry f entry)
                    ((. (require :editor_app_commands) :select-bottom) f :timeline)
                    (refresh-inspector)
                    (message f :app.timeline.opened {:path (session-lib.path entry)})
                    (bind-scene f entry)
                    ;; Die Vorschau hängt an der Szene der Datei (Zeile `scene`, sonst die aktive Szene).
                    (let [p (preview.store)] (set p.scene-path (scene-of-entry f entry)))
                    entry))))))

(fn open-component [f unit]
  "Kopfwerkzeug „Zeitleiste öffnen“ der Komponente timeline: die Datei ihres Felds `path`."
  (let [record (scene-edit.current)
        path (and record unit (scene-edit.field-value record unit :timeline :path))]
    (if (and (= (type path) :string) (not= path ""))
        (open f path)
        (message f :app.timeline.no_component))))

(fn focused-entry [f]
  (let [entry (current-entry f)
        s (store)
        curve (. (curves.store) :widget)]
    (when (and entry (tab-shown? f))
      (let [roots (collect [_ widget (pairs {:view s.view :curve curve :close s.close
                                             :preview s.preview-button :follow s.follow-button
                                             :curves s.curves-button})]
                    (values widget.root true))
            focus (engine.focused-element)]
        (var id focus)
        (while (and id (engine.element? id) (not (. roots id)))
          (set id (engine.element-parent id)))
        (when (and id (. roots id)) entry)))))

(fn save-companion [f scene-entry save-entry]
  (let [entry (current-entry f)]
    (if (and entry scene-entry (= scene-entry.doc.format :scene)
             (= (session-lib.path scene-entry) (. (preview.store) :scene-path))
             (documents.dirty? entry.doc))
        (save-entry f entry)
        true)))

;;; Daten des Widgets

(fn view-data [entry]
  "Spuren und Schlüssel aus dem geprüften Modell (timeline_check). Name der Spur wie die Datei: Kennung und Ziel.
  Marken zeigt die Markenspur; Streifen folgen in einer späteren Stufe."
  (let [model (or (model-of entry) {})
        tracks []]
    (each [_ track (ipairs (or model.tracks []))]
      (table.insert tracks {:id track.unit
                            :name (.. track.id " " track.target)
                            :keys (icollect [_ key (ipairs (or track.keys []))] key.at)}))
    {:tracks tracks
     ;; Das Raster der Datei (`rate`) führt das Widget über set-data nach, auch nach einer Änderung von rate und
     ;; nach Rückgängig.
     :fps (or model.rate 30)
     :markers (icollect [_ marker (ipairs (or model.markers []))]
                {:start marker.at :text marker.name})
     :ranges [{:id :playback :label (t :app.timeline.range) :start 0
               :end (math.max 1 (or model.length 1)) :shade true :kind :playback :handles :none}]}))

(fn notice-line [f]
  "Die eine Zeile der Vorschau unter dem Titel (Grenzen, fehlende Kennungen, „Szene nicht aktiv“) oder nil."
  (let [p (preview.store)]
    (or (and p.on p.status) (and p.on (preview.notice-text p)))))

(fn widget-rect [f]
  "Rechteck des Widgets unter der Titelzeile des Reiters. Der Vorschauhinweis steht neben dem Titel und lässt den
  Spuren ihre Höhe."
  (let [(x y w h) (table.unpack (content-rect f))
        row (metrics.get :row-height)
        gap (metrics.get :gap-small)]
    [x (+ y row gap) w (math.max 40 (- h row gap))]))

(fn curves-rect [f]
  "Rechteck des Kurvenfensters: die Spurenfläche unter der Transportleiste. Die Leiste bleibt sichtbar
  (Transport samt Aufnahmeschalter); das Fenster deckt die Spurenfläche, sein eigenes Lineal liegt darin."
  (let [s (store)
        (x y w h) (table.unpack (widget-rect f))
        bar (or (and s.view s.view.bar) 0)]
    [x (+ y bar) w (math.max 40 (- h bar))]))

(fn view-options [f]
  {:parent (. f.pane-ids :console)
   :rect (widget-rect f)
   :fps 30
   :units :seconds
   ;; Der Reiter zeigt und wählt; Schlüssel schreiben erst Aufnahme und Raute.
   :editable false
   :transport true
   :buttons true
   ;; Die Vorschau führt die Marke über die Laufzeit (`step-timelines`); die Leiste meldet nur ihre Befehle.
   :clock (if (. (preview.store) :on) :caller :widget)
   :marker-label (t :app.timeline.markers)
   :marker-colors false
   :marker-sections false
   ;; Der Aufnahmeschalter in der Transportleiste (Symbol `record`; gesperrt ohne Vorschau, der Rand der
   ;; Ansicht und der Zustand kommen je Schritt über `timeline.set-extra`).
   :extra [{:name "record" :symbol "record" :hint :app.timeline.record :toggle true
            :selected (= true (. (recorder.store) :on)) :enabled false :callback "timeline-record"}]
   :font (. f.fonts :body) :font-size (metrics.get :font-body)
   :on-context "timeline-context"
   :on-scrub "timeline-scrub"
   :on-view "timeline-view"
   :on-play "timeline-play"
   :on-pause "timeline-pause"
   :on-stop "timeline-stop"
   :on-loop "timeline-loop"})

(fn build-view [f entry]
  (let [s (store)
        opts (view-options f)
        model (or (model-of entry) {})]
    (when (and s.view (engine.element? s.view.root)) (engine.remove-element s.view.root))
    (set opts.fps (or model.rate 30))
    (set opts.data (view-data entry))
    (timeline.add-root :frame f.root f.routes)
    (set s.view (timeline.create opts))
    (when s.time (timeline.set-playhead s.view s.time))
    (ui.note-name s.view.hit "timeline.view")
    s.view))

(fn refresh-view [f entry]
  "Reicht den neuen Stand hinein (Ansicht, Auswahl und Marke bleiben) oder baut das Widget beim ersten Mal."
  (let [s (store)]
    (if (and s.view (engine.element? s.view.root))
        (timeline.set-data s.view (view-data entry))
        (when (tab-shown? f) (build-view f entry)))))

(fn update-title [f entry]
  (let [s (store)
        model (or (model-of entry) {})
        scene-path (or model.scene (. (preview.store) :scene-path))
        scene (and scene-path (base-name scene-path))
        title (.. (base-name entry.path)
                  (if scene (.. " — " scene) "")
                  (if (documents.dirty? entry.doc) " •" ""))]
    (when (and s.title (engine.element? s.title.root)) (basic.set-text s.title title))))

;;; Oberfläche des Reiters

(fn hide [element]
  (when (and element (engine.element? element)) (engine.set-element-hidden element true)))

(fn show [element]
  (when (and element (engine.element? element)) (engine.set-element-hidden element false)))

(fn build-ui [f]
  (let [s (store)
        parent (. f.pane-ids :console)
        size (metrics.get :toolbar-button-width)
        close (basic.button {:parent parent :rect [0 0 size size] :symbol "window-close"
                             :on-click "timeline-close"})
        preview-button (basic.toggle {:parent parent :rect [0 0 size size] :symbol "eye"
                                      :selected true :on-change "timeline-preview"})
        follow-button (basic.toggle {:parent parent :rect [0 0 size size] :symbol "camera"
                                     :selected false :on-change "timeline-follow-camera"})
        ;; Schalter „Kurven“ (wie im Modellreiter): Kurvenfenster statt der Spuren, gleiche Stelle.
        curves-button (basic.toggle {:parent parent :rect [0 0 1 (metrics.get :row-height)]
                                     :text (t :app.timeline.curves) :selected false
                                     :on-change "timeline-curves"})
        title (basic.label {:parent parent :rect [0 0 1 (metrics.get :row-height)] :text "" :elide true})
        notice (basic.label {:parent parent :rect [0 0 1 (metrics.get :row-height)] :text ""
                             :role :dim :elide true})
        empty (basic.label {:parent parent :rect [0 0 1 1] :text ""
                            :role :dim :wrap true :align :center})
        open-button (basic.button {:parent parent :rect [0 0 1 (metrics.get :dialog-button-height)]
                                   :text (t :app.timeline.open) :on-click "timeline-open-file"})
        drop (ui.build-under [:box {:id "timeline.drop" :style :selection :hidden true
                                     :pointer {:ignore true}}]
                             {:parent parent :ids f.ids :routes f.routes})]
    (basic.hint close (t :app.timeline.close))
    (basic.hint preview-button (t :app.timeline.preview))
    (basic.hint follow-button (t :app.timeline.follow_camera))
    (basic.hint curves-button (t :app.timeline.curves_hint))
    (ui.note-name title.label "timeline.title")
    (ui.note-name close.root "timeline.close")
    (ui.note-name preview-button.root "timeline.preview")
    (ui.note-name follow-button.root "timeline.follow-camera")
    (ui.note-name curves-button.root "timeline.curves")
    (ui.note-name notice.label "timeline.notice")
    (ui.note-name empty.label "timeline.empty")
    (ui.note-name open-button.root "timeline.open")
    (ui.note-name drop "timeline.drop")
    (set s.title title)
    (set s.close close)
    (set s.preview-button preview-button)
    (set s.follow-button follow-button)
    (set s.curves-button curves-button)
    (set s.notice notice)
    (set s.empty empty)
    (set s.open-button open-button)
    (set s.drop drop)
    true))

(fn ensure-ui [f]
  (let [s (store)]
    (when (not (and s.title (engine.element? s.title.root)
                    s.close (engine.element? s.close.root)
                    s.preview-button (engine.element? s.preview-button.root)
                    s.follow-button (engine.element? s.follow-button.root)
                    s.curves-button (engine.element? s.curves-button.root)
                    s.notice (engine.element? s.notice.root)
                    s.empty (engine.element? s.empty.label)
                    s.open-button (engine.element? s.open-button.root)))
      (build-ui f))))

(fn place-empty [f entry-present]
  (let [s (store)
        (x y w h) (table.unpack (content-rect f))
        row (metrics.get :row-height)
        gap (metrics.get :gap-small)
        width (math.max 80 (math.floor (* w 0.8)))
        bx (+ x (math.floor (/ (- w width) 2)))
        by (+ y (math.max 0 (math.floor (* 0.36 (- h (* 4 row))))))
        button-w (math.min width (math.floor (* w 0.5)))
        button-x (+ x (math.floor (/ (- w button-w) 2)))]
    (if entry-present
        (do (hide s.empty.root) (hide s.open-button.root))
        (do
          (engine.set-element-rect s.empty.root bx by width (* 2 row))
          (basic.set-text s.empty (.. (t :app.timeline.empty) "\n" (t :app.timeline.hint)))
          (show s.empty.root)
          (engine.set-element-rect s.open-button.root button-x (+ by (* 2 row) gap) button-w
                                  (metrics.get :dialog-button-height))
          (show s.open-button.root)))))

(fn curves-width [f]
  "Breite des Schalters „Kurven“ (Text wie im Modellreiter, Höhe der Titelzeile)."
  (+ (or (engine.text-width (t :app.timeline.curves) (metrics.get :font-body) (. f.fonts :body)) 0)
     (* 2 (metrics.get :padding-small))))

(fn place [f]
  "Setzt Titel, Vorschau-Umschalter, Kurven-Schalter, Meldungszeile, leeren Zustand und das Widget (oder das
  Kurvenfenster) in den unteren Bereich; bei anderem Reiter bleibt alles verborgen."
  (let [s (store)
        p (preview.store)
        entry (current-entry f)]
    (when (not (tab-shown? f))
      (hide (and s.title s.title.root))
      (hide (and s.close s.close.root))
      (hide (and s.preview-button s.preview-button.root))
      (hide (and s.follow-button s.follow-button.root))
      (hide (and s.curves-button s.curves-button.root))
      (hide (and s.notice s.notice.root))
      (hide (and s.empty s.empty.root))
      (hide (and s.open-button s.open-button.root))
      (hide s.drop)
      (curves.hide f)
      (when (and s.view (engine.element? s.view.root)) (hide s.view.root)))
    (when (tab-shown? f)
      (ensure-ui f)
      (when entry
        (update-title f entry)
        (when (not (and s.view (engine.element? s.view.root))) (build-view f entry)))
      (let [(x y w h) (table.unpack (content-rect f))
            row (metrics.get :row-height)
            gap (metrics.get :gap-small)
            size (metrics.get :toolbar-button-width)
            cw (curves-width f)
            curves-x (- (+ x w) (* 3 size) (* 4 gap) cw)
            record (scene-edit.current)
            scene-active (and record (= record.path p.scene-path))]
        (when (and (= (type w) :number) (= (type h) :number))
          (engine.set-element-rect s.close.root (- (+ x w) size) y size size)
          (engine.set-element-rect s.follow-button.root (- (+ x w) size gap size) y size size)
          (engine.set-element-rect s.preview-button.root (- (+ x w) size gap size gap size) y size size)
          ;; Der Textschalter steht mit einem Abstand vor den Symbolknöpfen (sonst klebt sein Text am Augensymbol).
          (engine.set-element-rect s.curves-button.root curves-x y cw size)
          (if entry (show s.title.root) (hide s.title.root))
          (show s.close.root)
          (show s.preview-button.root)
          (show s.follow-button.root)
          (show s.curves-button.root)
          (basic.set-selected s.preview-button (= true p.on))
          (basic.set-selected s.follow-button (= true p.follow))
          (basic.set-selected s.curves-button (= true (. (curves.store) :on)))
          (basic.set-enabled s.follow-button
                             (and p.on (and p.holder true) scene-active
                                  (not (and record (scene-edit.isolated? record)))))
          ;; Titel links, die Meldungen der Vorschau rechts daneben (beides in der Titelzeile: Eine eigene
          ;; Zeile nähme den Spuren die Höhe, bei 720 dp läge die zweite Spur sonst unter der Markenspur).
          (let [text (and entry (notice-line f))
                available (math.max 0 (- curves-x x gap))
                notice-w (if text (math.min (math.floor (* w 0.45)) (- available 60 gap)) 0)
                show-notice (> notice-w 40)
                title-w (if show-notice (- available notice-w gap) available)]
            (basic.set-rect s.title x y title-w row)
            (if show-notice
                (do (show s.notice.root)
                    (basic.set-rect s.notice (+ x title-w gap) y notice-w row)
                    (basic.set-text s.notice (.. (t :app.timeline.notice_prefix) " " text)))
                (hide s.notice.root)))
          (place-empty f (and entry true))
          (if (and entry s.view (engine.element? s.view.root))
              (do (timeline.set-rect s.view (table.unpack (widget-rect f)))
                  ;; Das Widget bleibt in beiden Fällen sichtbar: Im Kurvenmodus deckt das Fenster nur die Spurenfläche,
                  ;; die Transportleiste (mit dem Aufnahmeschalter) steht darüber weiter.
                  (if (. (curves.store) :on)
                      (do (curves.ensure f entry (table.unpack (curves-rect f)))
                          (curves.set-mark f (or s.time 0))
                          (curves.show f))
                      (curves.hide f))
                  (show s.view.root))
              (do (curves.hide f)
                  (when s.view (hide s.view.root)))))))))

;;; Ansicht schließen

(fn close-view [f]
  "Schließt die Ansicht (das Dokument bleibt offen, wie die `.clips`); der Reiter zeigt den leeren Zustand. Eine
  laufende Vorschau wird dabei hergestellt."
  (let [s (store)]
    (recorder.stop f)
    (preview.restore f s)
    (set s.path nil)
    (set s.entry nil)
    (set s.doc nil)
    (set s.revision nil)
    (set s.pending nil)
    (set s.pending-track nil)
    (when (and s.view (engine.element? s.view.root)) (engine.remove-element s.view.root))
    (set s.view nil)
    ;; Das Fenster gehört zur Ansicht; der Schalter bleibt, wie er ist.
    (curves.drop-widget f)
    (place f)
    (refresh-inspector)
    (message f :app.timeline.closed)))

;;; Ziehen aus dem Szenenbaum: Zielmenü

(fn carried? [f]
  "Ob der Szenenbaum gerade eine Entity zieht (der Zug endet außerhalb als :on-drag-out)."
  (let [s (and f.scene f.scene.ui)
        view (and s s.tree s.tree.tree s.tree.tree.view)]
    (and view (> (or view.drag-row 0) 0))))

(fn over-content? [f]
  (let [(x y w h) (table.unpack (content-rect f))
        (px py) (pointer-units.pointer-in-units)]
    (and (>= px x) (< px (+ x w)) (>= py y) (< py (+ y h)))))

(fn game-fields [component items]
  "Felder einer Spielkomponente mit Wertarten, die eine Spur führt (Schema der Form component; ohne Schema nichts)."
  (let [schema (ct.schema-of (tostring component))
        kinds {:number true :integer true :angle true :boolean true :enum true :text true
               :vector3 true :color true}]
    (each [_ field (ipairs (or (and schema schema.fields) []))]
      (when (. kinds field.type)
        (table.insert items {:id (.. (tostring component) "." field.name)
                             :label (.. (tostring component) "." field.name)})))))

(fn target-items [f key]
  "Die animierbaren Ziele einer Entity: Register `timeline_check.targets`, gefiltert nach ihren Komponenten, dazu die
  Felder ihrer Spielkomponenten. Verformungen (`model.morph:<Name>`) und Streifen folgen später; ihre Namen stehen
  nicht ohne Modell lesbar bereit."
  (let [record (scene-edit.current)
        names (or (and record key (scene-edit.components-of record key)) [])
        has? (fn [wanted]
               (accumulate [found false _ name (ipairs names) &until found]
                 (= (tostring name) wanted)))
        entity (and record key (scene-edit.entity-of-key record key))
        items []]
    (when (and entity (engine.alive? entity))
      (each [_ target (ipairs ["transform.position" "transform.rotation" "transform.scale"])]
        (table.insert items {:id target :label target})))
    (when (has? "model") (table.insert items {:id "look.visible" :label "look.visible"}))
    (when (has? "light")
      (each [_ target (ipairs ["light.color" "light.power" "light.range"])]
        (table.insert items {:id target :label target})))
    (when (has? "camera")
      (each [_ target (ipairs ["camera.eye" "camera.target" "camera.fov"])]
        (table.insert items {:id target :label target})))
    (each [_ name (ipairs names)]
      (when (string.match (tostring name) "^%u") (game-fields name items)))
    items))

(fn open-target-menu [f key]
  (let [s (store)
        items (target-items f key)
        (mx my) (pointer-units.pointer-in-units)]
    (if (= (length items) 0)
        (message f :app.timeline.no_targets {:id (tostring key)})
        (do
          (set s.pending {:key key :record (scene-edit.current)})
          (set s.menu (search-menu.open {:rect [mx my 0 0] :area [f.width f.height]
                                         :items items :band-under true
                                         :placeholder (t :w.search_menu.placeholder)
                                         :font (. f.fonts :body) :size (metrics.get :font-body)
                                         :on-action "timeline-target"}))))))

(fn track-of [model key target self-key]
  (accumulate [found nil _ track (ipairs (or (and model model.tracks) [])) &until found]
    (when (and (= (if (= track.id "self") (or self-key "self") track.id)
                  (if (= key "self") (or self-key "self") key))
               (= track.target target))
      track)))

(fn bound-record []
  (let [record (scene-edit.current)]
    (when (and record (= record.path (. (preview.store) :scene-path))) record)))

(fn add-track [f key target]
  "add-track als ein Schritt der Geschichte; eine vorhandene Spur wird nur gemeldet."
  (let [s (store)
        entry (current-entry f)
        record (bound-record)
        self-key (and record (preview.holder-key record.instance s.path))
        name (.. (tostring key) " " (tostring target))]
    (if (not entry)
        (message f :app.timeline.not_opened {:cause (t :app.frame.no_active_document)})
        (if (track-of (model-of entry) key target self-key)
            (message f :app.timeline.exists {:name name})
            (let [(units reason) (session-lib.run f.session entry {:do :add-track :id key :target target})]
              (if units
                  (do (set s.revision nil)
                      (message f :app.timeline.added {:name name})
                      true)
                  (do (message f :app.timeline.rejected {:reason (tostring reason)}) false)))))))

(fn dropped [f key]
  "Ein Zug aus dem Szenenbaum endet: über dem Zeitleistenreiter öffnet das Zielmenü der Entity."
  (let [s (store)]
    (when (and (tab-shown? f) (current-entry f) (bound-record) key (over-content? f))
      (open-target-menu f key)
      (hide s.drop)
      (set s.drop-shown false)
      true)))

;;; Spur löschen

(fn track-name [entry unit]
  (let [track (accumulate [found nil _ item (ipairs (or (and (model-of entry) (. (model-of entry) :tracks)) [])) &until found]
                (when (= item.unit unit) item))]
    (or (and track (.. track.id " " track.target)) unit)))

(fn remove-track [f unit]
  (let [s (store)
        entry (current-entry f)]
    (when entry
      (let [name (track-name entry unit)
            (units reason) (session-lib.run f.session entry {:do :remove-track :line (.. "track " unit)})]
        (if units
            (do (set s.revision nil)
                (message f :app.timeline.removed {:name name})
                true)
            (do (message f :app.timeline.rejected {:reason (tostring reason)}) false))))))

(fn open-track-menu [f unit]
  (let [s (store)
        (mx my) (pointer-units.pointer-in-units)]
    (set s.pending-track unit)
    (set s.menu (menus.context {:point [mx my] :items [{:id "delete" :label (t :app.timeline.delete_track)}]
                                :area [f.width f.height] :font (. f.fonts :body)
                                :size (metrics.get :font-body) :on-action "timeline-track"
                                :band-under true}))))

(fn chosen-target [f target]
  (let [s (store)
        pending s.pending]
    (set s.pending nil)
    (when (and pending target (= pending.record (bound-record))
               (accumulate [found false _ item (ipairs (target-items f pending.key)) &until found]
                 (= item.id target)))
      (add-track f pending.key target))))

(fn chosen-track [f choice]
  (let [s (store)
        unit s.pending-track]
    (set s.pending-track nil)
    (when (and unit (= choice "delete")) (remove-track f unit))))

;;; Reiter und Befehle

(fn tab-click [f]
  (if (and (areas.visible? f.settings :bottom) (= f.settings.bottom-tab :timeline))
      ((. (require :editor_app_commands) :toggle-bottom) f (t :app.timeline.tab))
      ((. (require :editor_app_commands) :select-bottom) f :timeline)))

(fn show-tab [f]
  "Befehl „Fenster → Zeitleiste“ (Umschalter): zeigt den Reiter oder klappt den Bereich zu."
  (tab-click f))

(fn context [f data]
  "Rechte Taste im Widget: an einer Spur steht „Spur löschen“ (Schlüssel und Streifen gehen mit, ein Schritt)."
  (when (and data (= data.kind :track) data.track (current-entry f))
    (open-track-menu f data.track)))

(fn set-mark [f time]
  "Die Marke des Reiters setzen (Widget, Kurvenfenster und Vorschau): Mit Vorschau führt die Laufzeit; ein Ziehen oder
  ein Sprung setzt sie auf die Zeit (`seek-timeline`), beim Abspielen kommt sie von `step-timelines`. Die Laufzeit
  begrenzt auf 0 bis Länge; diese wirksame Zeit zeigt der Reiter in beiden Fenstern, damit Marke und Szenenpose nicht
  auseinanderlaufen."
  (let [s (store)
        p (preview.store)]
    (when (and p.on p.playing) (preview.pause f))
    (let [time (if p.on (preview.seek f s time) time)]
      (set s.time time)
      (when (and s.view (engine.element? s.view.root)) (timeline.set-playhead s.view time))
      (curves.set-mark f time)
      time)))

(fn scrub [f data]
  "Die Marke des Widgets (Rückruf `timeline-scrub`); die des Kurvenfensters geht denselben Weg. Beim Abspielen
  (`:phase :play`) kommt die Marke von `step-timelines`, dann wird nur gemerkt."
  (let [s (store)]
    (when (and data (= (type data.time) :number))
      (if (= data.phase :play)
          (set s.time data.time)
          (set-mark f data.time)))))

(fn step [f dt]
  (let [s (store)
        entry (current-entry f)]
    ;; Öffnet oder schließt der Reiter, baut der Inspektor neu (die Spalte der Raute kommt oder geht).
    (let [open (tab-shown? f)]
      (when (not= open s.tab-open)
        (set s.tab-open open)
        (refresh-inspector)))
    (when (and s.path (not entry)) (close-view f))
    (when entry
      (let [changed (not (and (= entry.doc s.doc) (= entry.doc.revision s.revision)))
            dirty (documents.dirty? entry.doc)]
        (when changed
          (set s.doc entry.doc)
          (set s.revision entry.doc.revision)
          ;; Die Befehle ändern nur den Text; das geprüfte Modell liest die Prüfung neu.
          (tdoc.check entry.doc)
          (set s.view-deferred true)
          (curves.refresh f entry))
        (when (and s.view-deferred (not (and s.view (timeline.dragging? s.view))))
          (refresh-view f entry)
          (set s.view-deferred false))
        (when (or changed (not= dirty s.dirty))
          (set s.dirty dirty)
          (update-title f entry)))
      ;; Die Vorschau (Zeitleiste aus dem Dokument, eine Uhr, Kamera folgen, Herstellen); sie meldet ihre
      ;; Grenzen als eine Zeile.
      (let [p (preview.store)]
        (let [before (or (notice-line f) "")]
          (preview.step f s entry dt)
          ;; Aufnahme (an nur mit Vorschau), die Gruppe eines Zugs schließen, den roten Rand der Ansicht legen.
          (recorder.step f s entry)
          (when s.view
            (timeline.set-extra s.view "record" {:selected (= true (. (recorder.store) :on))
                                                 :enabled (= true p.on)}))
          ;; Die Marke der Vorschau (eine Uhr) im Kurvenfenster zeigen.
          (curves.sync f s)
          (when (not= before (or (notice-line f) "")) (place f)))))
    ;; Ablegen aus dem Baum: die Fläche zeigt, dass der Reiter den Zug annimmt.
    (let [on (and (tab-shown? f) (current-entry f) (bound-record) (carried? f) (over-content? f))]
      (when s.drop (engine.set-element-hidden s.drop (not on)))
      (when on
        (let [(x y w h) (table.unpack (content-rect f))]
          (engine.set-element-rect s.drop x y w h)))
      (set s.drop-shown (and on true)))
    true))

(fn install-callbacks [given]
  (tset given "timeline-close" (fn [] (close-view (frame-state))))
  (tset given "timeline-open-file"
        (fn [] ((. (require :editor_quick_open) :open) (frame-state) {:kind :timeline})))
  (tset given "timeline-target" (fn [id _entry] (chosen-target (frame-state) id)))
  (tset given "timeline-track" (fn [id _entry] (chosen-track (frame-state) id)))
  (tset given "timeline-context" (fn [_record data] (context (frame-state) data)))
  (tset given "timeline-scrub" (fn [_record data] (scrub (frame-state) data)))
  (tset given "timeline-view" (fn [_record _data] true))
  ;; Vorschau an/aus und Kamera folgen; die Transportleiste meldet ihre Befehle der Laufzeit (eine Uhr).
  (tset given "timeline-preview"
        (fn [button _]
          (let [f (frame-state)]
            (preview.set-on f (= true button.state.selected))
            ;; Der Umschalter ändert die Meldungszeile schon vor dem Schritt: sofort neu legen.
            (place f))))
  (tset given "timeline-follow-camera"
        (fn [button _] (preview.set-follow (frame-state) (= true button.state.selected))))
  ;; Schalter „Kurven“ und die Meldungen des Kurvenfensters (Zug, Tangente, Interpolation, Löschen, Anlegen).
  ;; Jede Meldung ist ein Schritt des Zeitleistendokuments; die Marke des Lineals geht denselben Weg wie die des Widgets.
  (tset given "timeline-curves"
        (fn [button _]
          (let [f (frame-state)]
            (curves.set-on (= true button.state.selected))
            (place f))))
  (let [send (fn [event]
               (let [f (frame-state)]
                 (curves.apply-event f f.session (current-entry f) event)))]
    (tset given "timeline-curve-move"
          (fn [_record data] (when (and data data.moves) (send {:kind :move :moves data.moves}))))
    (tset given "timeline-curve-tangent"
          (fn [_record data] (when (and data data.changes) (send {:kind :tangent :changes data.changes}))))
    (tset given "timeline-curve-ease"
          (fn [_record data] (when (and data data.changes) (send {:kind :ease :changes data.changes}))))
    (tset given "timeline-curve-delete"
          (fn [_record data] (when (and data data.keys) (send {:kind :delete :keys data.keys}))))
    (tset given "timeline-curve-add"
          (fn [_record data]
            (when (and data data.curve)
              (send {:kind :add :curve data.curve :at data.at :value data.value})))))
  (tset given "timeline-curves-scrub"
        (fn [_record data]
          (when (and data (= (type data.time) :number))
            (set-mark (frame-state) data.time))))
  (tset given "timeline-curves-select" (fn [_record _data] true))
  (tset given "timeline-curves-view" (fn [_record _data] true))
  (tset given "timeline-play"
        (fn [_data] (let [f (frame-state)]
                      (when (and (. (preview.store) :on) (not (preview.play f)))
                        (let [s (store)]
                          (when s.view (timeline.set-playing s.view false)))))))
  (tset given "timeline-pause" (fn [_data] (preview.pause (frame-state))))
  (tset given "timeline-stop" (fn [_data] (preview.stop (frame-state))))
  ;; Der Aufnahmeschalter der Transportleiste; ohne Vorschau bleibt er gesperrt und rastet zurück.
  (tset given "timeline-record"
        (fn [button _]
          (let [f (frame-state)
                s (store)
                on (recorder.set-on f (= true (and button button.state.selected)))]
            (when s.view (timeline.set-extra s.view "record" {:selected (= true on)})))))
  (tset given "timeline-loop" (fn [_record data] (preview.set-loop (= true (and data data.loop)))))
  (tset given "bottom-timeline"
        (fn [_id kind] (when (= kind :click) (tab-click (frame-state)))))
  true)

{:open open :open-component open-component :close-view close-view :save-companion save-companion :focused-entry focused-entry
 :place place :step step :dropped dropped :show-tab show-tab :install-callbacks install-callbacks
 :tab-shown? tab-shown? :current-entry current-entry :view-data view-data
 :target-items target-items :add-track add-track :remove-track remove-track
 :context context :tab-click tab-click}
