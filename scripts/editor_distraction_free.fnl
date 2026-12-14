;; Ablenkungsfreier Modus (wie „Ablenkungsfreier Modus“ in Godot): Ein Schalter
;; blendet Szenenbaum, Inspektor, unteren Bereich (Projekt, Konsole), Gliederung und Textvorschau aus, sodass
;; Dokumentreiter und Ansicht die ganze Fläche unter der Kopfleiste nehmen (die Statuszeile bleibt). Ein zweiter
;; Druck stellt genau den vorigen Zustand jedes Bereichs wieder her: Er schaltet nur die Bereiche zurück, die der
;; Modus ausgeschaltet hat; was vorher schon aus war, bleibt aus.
;;
;; Kein zweiter Weg: Der Modus führt die vorhandenen Umschalter des Menüs „Ansicht“ aus (`view.area-*`,
;; `view.bottom-area`, `view.outline`, `view.text-preview`) und merkt sich, welche Bereiche offen
;; waren (Namen aus `editor_frame.DISTRACTION-AREAS`, nicht Befehle). Beim Verlassen stellt er den gemerkten Sollzustand
;; her: Ein gemerkter Bereich, der zu ist, wird geöffnet, ein offener bleibt (Umschalter blind zu
;; wiederholen schaltete die nicht gespeicherte Gliederung nach einem Neustart aus). Nach einem Neustart im Modus
;; schließt `enforce` die Bereiche wieder, die ihren Zustand nicht in den Einstellungen tragen (Gliederung).
;; Nur der untere Bereich braucht mehr: Zugeklappt behält er seine Reiterleiste; im Modus fällt auch sie fort
;; (`editor_areas.apply` fragt `active?`).
;;
;; Bedienung: Befehl `view.distraction-free` (Menü „Ansicht“ mit Haken, Kürzel Strg+Umschalt+M; Godots
;; Strg+Umschalt+F11 gehört hier der Engine: Strg+Umschalt+F1, F2, F7 bis F11 sind ihre Tasten, `dev-keys` in
;; project.game) und ein
;; Symbolknopf rechts in der Reiterzeile über der Ansicht. Der Zustand steht in den Einstellungen
;; (`distraction-free.restore`, editor_frame) und übersteht einen Neustart. Schaltet der Nutzer im Modus einen der
;; Bereiche selbst um, endet der Modus und die jetzige Lage bleibt (`interrupt`).
(local engine (require :engine))
(local {: t} (require :lang))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local basic (require :ui_widgets_basic))
(local frame (require :editor_frame))
(local areas (require :editor_areas))

(local COMMAND "view.distraction-free")
(local CALLBACK "distraction-free-button")

;; Die Bereiche des Modus in fester Folge (Namen wie in editor_frame.DISTRACTION-AREAS): Befehl und Abfrage, ob er
;; gerade offen ist.
(local AREAS
  [{:name "sidebar" :command "view.area-sidebar" :open? (fn [f] (areas.visible? f.settings :sidebar))}
   {:name "inspector" :command "view.area-inspector" :open? (fn [f] (areas.visible? f.settings :inspector))}
   {:name "bottom" :command "view.bottom-area" :open? (fn [f] (areas.visible? f.settings :bottom))}
   {:name "outline" :command "view.outline" :open? (fn [f] ((. (require :editor_code) :outline-open?) f))}
   {:name "text-preview" :command "view.text-preview" :open? (fn [f] (areas.pane-open? f))}])

(local COVERED (collect [_ area (ipairs AREAS)] (values area.command true)))
;; Auch Befehle, die einen dieser Bereiche nur öffnen (Konsole, Fennel-Eingabe), beenden den Modus; sonst bliebe der
;; untere Bereich im Modus unsichtbar.
(each [_ id (ipairs ["view.console" "view.repl"])] (tset COVERED id true))

(fn active? [f]
  "Ob der Modus an ist (die Einstellungen tragen dann die Liste der umgelegten Bereiche, auch leer)."
  (not= nil (and f f.settings f.settings.distraction-free)))

(fn remembered? [f name]
  (accumulate [found false _ other (ipairs (or f.settings.distraction-free [])) &until found] (= other name)))

(fn toggle [f invoke]
  "Schaltet den Modus um. invoke führt einen Befehl aus ((invoke f id), der Verteiler der Befehle). Liefert den neuen
  Zustand."
  (set f.distraction-busy true)
  (if (active? f)
      (let [wanted (collect [_ name (ipairs f.settings.distraction-free)] (values name true))]
        (set f.settings.distraction-free nil)
        ;; Sollzustand je Bereich: gemerkte öffnen, wenn sie zu sind; die übrigen bleiben, wie sie sind.
        (each [_ area (ipairs AREAS)]
          (when (and (. wanted area.name) (not (area.open? f)))
            (invoke f area.command))))
      (let [restore []]
        ;; Erst den Modus setzen, damit schon der erste Umschalter die Reiterleiste unten fortnimmt.
        (set f.settings.distraction-free restore)
        (each [_ area (ipairs AREAS)]
          (when (area.open? f)
            (table.insert restore area.name)
            (invoke f area.command)))))
  (set f.distraction-busy false)
  (active? f))

(fn enforce [f invoke]
  "Nach dem Start im Modus: Bereiche, die ihren Zustand nicht in den Einstellungen tragen (Gliederung, Vorgabe offen),
  wieder schließen. Die Liste der gemerkten Bereiche bleibt."
  (when (active? f)
    (set f.distraction-busy true)
    (each [_ area (ipairs AREAS)]
      (when (area.open? f) (invoke f area.command)))
    (set f.distraction-busy false))
  f)

(fn leave [f]
  "Beendet den Modus ohne Wiederherstellen (Aufteilung zurücksetzen stellt alle Bereiche selbst her)."
  (set f.settings.distraction-free nil)
  f)

(fn interrupt [f id]
  "Ein Bereich wird im Modus von Hand umgeschaltet: Der Modus endet, die Lage bleibt, wie sie jetzt ist. true, wenn er
  endete (der Aufrufer legt danach ohnehin neu aus)."
  (when (and (active? f) (not f.distraction-busy) (. COVERED id))
    (set f.settings.distraction-free nil)
    true))

;;; Knopf rechts in der Reiterzeile über der Ansicht

(fn button-size [] (metrics.get :toolbar-button-width))

(fn reserve [f]
  "Breite, die der Knopf rechts in der Reiterzeile braucht (Knopf und ein Abstand), 0 ohne Reiterzeile."
  (if (> (or f.doc-band 0) 0) (+ (button-size) (metrics.get :gap)) 0))

(fn build-button [f]
  ;; Ein Stück Reiterband hinter dem Knopf: Die Reiterzeile endet vor ihm, das Band läuft unter ihm weiter.
  (let [size (button-size)
        filler (ui.build-under [:box {:style :tab-strip :rect [0 0 1 1] :pointer {:ignore true}}]
                               {:parent (. f.pane-ids :view)})
        record (basic.button {:parent (. f.pane-ids :view) :rect [0 0 size size] :symbol "window-maximize"
                              :symbol-size (metrics.get :icon-size-small) :on-click CALLBACK})]
    (ui.note-name record.root "view.distraction-free")
    (basic.hint record (t :app.frame.cmd_distraction_free))
    (set record.filler filler)
    (set f.distraction-button record)
    record))

(fn place-button [f]
  "Legt den Knopf rechts in die Reiterzeile über der Ansicht (senkrecht mittig); ohne Reiterzeile ist er verborgen.
  Das Symbol zeigt, was ein Druck tut: maximieren oder wiederherstellen."
  (let [strip-h (or f.doc-band 0)
        pane (. f.pane-ids :view)]
    (when (and pane (engine.element? pane))
      (let [record (if (and f.distraction-button (engine.element? f.distraction-button.root)
                            (= (engine.element-parent f.distraction-button.root) pane))
                       f.distraction-button
                       (build-button f))
            size (button-size)
            (x y w _) (engine.element-rect pane)]
        (engine.set-element-rect record.filler (- (+ x w) frame.PANE-INSET (reserve f)) y (reserve f) strip-h)
        (engine.set-element-hidden record.filler (<= strip-h 0))
        (basic.set-rect record (- (+ x w) frame.PANE-INSET size) (+ y (math.floor (/ (- strip-h size) 2))) size size)
        (engine.set-element-hidden record.root (<= strip-h 0))
        (let [symbol (if (active? f) "window-restore" "window-maximize")]
          (when (not= symbol record.distraction-symbol)
            (set record.distraction-symbol symbol)
            (basic.set-symbol record symbol)))))))

(fn install-callbacks [callbacks]
  (tset callbacks CALLBACK
        (fn [_record _action]
          (let [state engine.state.editor]
            (when state ((. (require :editor_app_commands) :invoke) state COMMAND))))))

{: COMMAND : active? : toggle : enforce : leave : remembered? : interrupt : reserve : place-button : install-callbacks}
