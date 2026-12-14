;; Das Kurvenfenster der Zeitleiste im Reiter „Zeitleiste“ (editor_timeline_view.fnl). Der Schalter „Kurven“
;; zeigt statt der Spuren dieselben Kurven wie das Kurvenfenster des Modellreiters (ui_widgets_curves.fnl); die
;; Brücke ist timeline_curves.fnl: aus dem geprüften Modell des offenen Dokuments werden Kurven (je Spur mit Zahlen eine,
;; je Anteil eines Vektors eine), und jede Meldung des Fensters wird als **ein** Schritt der Geschichte ausgeführt
;; (set-field at/value, set-tangent, ease, remove-line, add-key). Rückgängig gibt den Text Byte für Byte.
;;
;; Die Marke bleibt die des Reiters: Sie kommt vom Widget bzw. von der Vorschau (editor_timeline_preview.fnl, eine Uhr)
;; und wird hier nur gezeigt; ein Zug im Lineal setzt sie über den Rückruf des Reiters (`timeline-curves-scrub`), der
;; `seek-timeline` ruft. Die Vorschau läuft weiter — nach jedem Dokumentschritt legt sie die Laufzeit neu an, und das
;; Fenster zeigt den neuen Stand mit `set-data`.
;;
;; Leere Angaben: In `.timeline` gilt ohne `ease` smooth und ohne Tangentenfeld `tangent=auto` (kein „linear wie
;; `.clips`“); keyframes.prepare setzt dieselben Vorgaben wie die Laufzeit, das Fenster zeichnet also genau die
;; Kurve, die das Spiel spielt. Die Leiste „Auto/Flach/Frei/Gebrochen“ und „Glatt/Linear/Stufe“ schreibt dieselben
;; Felder wie das Modellfenster; „Glatt“ nimmt `ease` heraus (Vorgabe), „Stufe“ ist in der Zeitleiste gültig.

(local engine (require :engine))
(local t (. (require :lang) :t))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local tc (require :timeline_curves))
(local curves-w (require :ui_widgets_curves))
(local {:callbacks callbacks} (require :editor_app_state))

(fn store []
  "Zustand des Fensters (übersteht F5): Schalter, das Fenster, die Datei und die zuletzt gezeigte Marke."
  (or (. engine.state :editor-timeline-curves)
      (let [fresh {:on false :widget nil :path nil :shown-time nil}]
        (tset engine.state :editor-timeline-curves fresh)
        fresh)))

(fn message [f key args]
  "Meldung über den Weg der Anwendung (Konsole und Statuszeile)."
  (let [callback (. callbacks "document-message")]
    (when callback (callback (t key args)))))

(fn path-of [entry]
  (and entry (session-lib.path entry)))

(fn fresh-model [entry]
  "Das geprüfte Modell des Dokuments, solange es zu seiner Revision gehört (der Reiter prüft je Schritt ohnehin mit
  timeline_check); sonst nil, dann prüft die Brücke den Text selbst."
  (let [data (and entry entry.doc.data)]
    (when (and data data.model (= data.model-revision entry.doc.revision))
      data.model)))

(fn view-of [entry]
  "Kurven und Zuordnung aus dem Dokument (timeline_curves.view); mit dem frischen Modell statt einer zweiten Prüfung."
  (tc.view entry.doc (fresh-model entry)))

;;; Fenster

(fn drop-widget [f]
  (let [st (store)]
    (when (and st.widget (engine.element? st.widget.root)) (engine.remove-element st.widget.root))
    (set st.widget nil)
    (set st.path nil)
    (set st.shown-time nil)))

(fn ensure [f entry x y w h]
  "Baut das Fenster beim ersten Mal (Vorbild Modellreiter) und legt es; sonst nur das Rechteck. Liefert das Fenster."
  (let [st (store)
        path (path-of entry)]
    (if (not entry)
        (do (drop-widget f) nil)
        (do
          (when (or (not (and st.widget (engine.element? st.widget.root)))
                    (not= st.path path))
            (drop-widget f))
          (if st.widget
              (curves-w.set-rect st.widget x y w h)
              (let [view (view-of entry)
                    model (and entry.doc.data entry.doc.data.model)]
                (set st.path path)
                (curves-w.add-root :frame f.root f.routes)
                (set st.widget (curves-w.create {:parent (. f.pane-ids :console) :rect [x y w h]
                                                 :fps (or (and model model.rate) 30)
                                                 :data view.data
                                                 :font (. f.fonts :body) :font-size (metrics.get :font-body)
                                                 :on-move "timeline-curve-move"
                                                 :on-tangent "timeline-curve-tangent"
                                                 :on-ease "timeline-curve-ease"
                                                 :on-delete "timeline-curve-delete"
                                                 :on-add "timeline-curve-add"
                                                 :on-scrub "timeline-curves-scrub"
                                                 :on-select "timeline-curves-select"
                                                 :on-view "timeline-curves-view"}))
                (ui.note-name st.widget.hit "timeline.curves.window")))
          st.widget))))

(fn refresh [f entry]
  "Neuer Stand aus dem Dokument (Ansicht und Auswahl bleiben); ohne Fenster nichts."
  (let [st (store)]
    (when (and st.widget (engine.element? st.widget.root) entry
               (= st.path (path-of entry)))
      (curves-w.set-data st.widget (. (view-of entry) :data))
      true)))

(fn set-mark [f time]
  "Marke im Fenster zeigen (der Reiter führt sie; ohne Angabe die gemerkte)."
  (let [st (store)]
    (when (and st.widget (engine.element? st.widget.root))
      (set st.shown-time time)
      (curves-w.set-playhead st.widget (or time 0)))
    time))

(fn sync [f s]
  "Die Marke des Reiters ins Fenster (nach jedem Schritt; setzt nur bei Änderung)."
  (let [st (store)
        time (and s s.time)]
    (when (and st.widget (engine.element? st.widget.root) (= (type time) :number)
               (not= st.shown-time time))
      (set-mark f time))))

(fn show [f]
  (let [st (store)]
    (when (and st.widget (engine.element? st.widget.root))
      (engine.set-element-hidden st.widget.root false))))

(fn hide [f]
  (let [st (store)]
    (when (and st.widget (engine.element? st.widget.root))
      (engine.set-element-hidden st.widget.root true))))

(fn set-on [on]
  (tset (store) :on (= on true)))

;;; Änderungen

(fn apply-event [f s entry event]
  "Eine Meldung des Fensters als ein Schritt der Geschichte. Die Brücke führt die Befehle in einer Gruppe des Dokuments
  aus (lehnt einer ab, wird alles zurückgenommen); danach trägt die Sitzung den Schritt als eine Aktion ein und das
  Fenster bekommt den neuen Stand."
  (if (not entry)
      false
      (let [doc entry.doc
            before doc.at
            (ok reason) (tc.apply doc (. (view-of entry) :lookup) event)]
        (if (not ok)
            (if (= reason :nothing)
                true
                (do (message f :app.timeline.curves_rejected {:reason (tostring (or reason "?"))}) false))
            (do (session-lib.note-change s entry before)
                (refresh f entry)
                true)))))

{:store store :ensure ensure :refresh refresh :drop-widget drop-widget :set-mark set-mark :sync sync
 :show show :hide hide :set-on set-on :apply-event apply-event :view-of view-of}
