;; Isoliermodus: Pfadleiste über dem 3D-Bild („Szene › Haus › Tür“, rechts Kontextschalter und „Fertig“). Ein Glied
;; springt auf seine Ebene, „Szene“ verlässt den Modus. Zustand und Rechnung liegen in scripts/scene_edit.fnl
;; (Kette je Pfad, Wurzelraum, Kontext); die Verdrahtung (Befehle, Escape, Kamera, Raster, Griff) in editor_scene.fnl.
;; Ohne Isoliermodus gibt es keine Leiste und keine Fläche: Das Bild behält sein Rechteck.
;;
;;   (iso-ui.band-height record)                       ; 0 ohne Isoliermodus, sonst die Höhe einer Werkzeugleiste
;;   (iso-ui.place bar parent rect record fonts)       ; baut bei geändertem Inhalt neu; liefert die Leiste
;;   (iso-ui.remove bar)
(local engine (require :engine))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local scene-edit (require :scene_edit))
(local {: t} (require :lang))

;; Knöpfe wie die Leiste der 3D-Ansicht (editor_viewbar: 22 hoch).
(local BUTTON-H 22)

(fn band-height [record]
  (if (scene-edit.isolated? record) (metrics.get :toolbar-height) 0))

(fn node-name [record key]
  (let [block (and record.doc record.doc.data (. record.doc.data.by-key key))]
    (or (and block block.name) key)))

(fn remove [bar]
  (when (and bar bar.root (engine.element? bar.root))
    (engine.remove-element bar.root))
  nil)

(fn signature [record rect]
  "Was die Leiste zeigt: Kette mit Namen, Kontextstufe, Vorlage des Exemplars, Hinweis der Skala, Rechteck
  (Bauarbeit nur bei Änderung)."
  (let [parts []]
    (each [_ key (ipairs (scene-edit.isolation-chain record))]
      (table.insert parts (.. key "=" (tostring (node-name record key)))))
    (table.insert parts (tostring (scene-edit.context-level record)))
    (table.insert parts (tostring (scene-edit.exemplar-path record record.iso-root)))
    (table.insert parts (tostring (scene-edit.root-scaled? record)))
    (table.insert parts (table.concat rect ","))
    (table.concat parts "|")))

(fn text-width [text font size]
  (+ (engine.text-width text size font) (* 2 (metrics.get :padding))))

(fn build [parent rect record font]
  (let [(x y w h) (table.unpack rect)
        size (metrics.get :font-body)
        gap (metrics.get :gap)
        pad (metrics.get :padding)
        by (+ y (math.floor (/ (- h BUTTON-H) 2)))
        root (engine.element :box parent)
        bar {:root root :links [] :signature (signature record rect)}]
    (engine.set-element-style root (window.role-of :toolbar))
    (engine.set-element-rect root x y w h)
    (engine.set-element-clip root true)
    (ui.note-name root "path-bar")
    ;; Rechts: Fertig, davor der Kontextschalter, davor (bei skalierter Wurzel) der Hinweis.
    (let [done-text (t :app.scene.iso_done)
          done-w (text-width done-text font size)
          done-x (- (+ x w) pad done-w)
          context-text (if (= (scene-edit.context-level record) :visible) (t :app.scene.iso_context_visible)
                           (t :app.scene.iso_context_off))
          context-w (text-width context-text font size)
          context-x (- done-x gap context-w)]
      (set bar.done (basic.button {:parent root :rect [done-x by done-w BUTTON-H] :text done-text
                                   :on-click "isolate-done"}))
      (ui.note-name bar.done.root "path-bar.done")
      (set bar.context (basic.toggle {:parent root :rect [context-x by context-w BUTTON-H] :text context-text
                                      :selected (= (scene-edit.context-level record) :visible)
                                      :on-click "isolate-context"}))
      (ui.note-name bar.context.root "path-bar.context")
      (var right (- context-x gap))
      ;; Ein Exemplar einer Vorlage ist in der Pfadleiste gekennzeichnet; Änderungen hier schreibt die Szene als
      ;; Überschreibung („Vorlage öffnen“ bearbeitet stattdessen die Vorlage selbst).
      (let [prefab (scene-edit.exemplar-path record record.iso-root)]
        (when prefab
          (let [text (t :app.scene.iso_prefab {:path prefab})
                label-w (- (text-width text font size) pad)]
            (set bar.prefab-text text)
            (set bar.prefab-path prefab)
            (set bar.prefab (basic.label {:parent root :rect [(- right label-w) by label-w BUTTON-H] :text text
                                          :role :dim :elide true}))
            (ui.note-name bar.prefab.root "path-bar.exemplar")
            (set right (- right label-w gap)))))
      (when (scene-edit.root-scaled? record)
        (let [hint (t :app.scene.iso_scaled)
              hint-w (- (text-width hint font size) pad)]
          (set bar.hint (basic.label {:parent root :rect [(- right hint-w) by hint-w BUTTON-H] :text hint :role :dim}))
          (set right (- right hint-w gap))))
      ;; Links: „Szene“ und je Ebene ein Glied, getrennt durch „›“; was nicht passt, wird nicht gebaut.
      (var cx (+ x pad))
      (let [names [(t :app.scene.iso_scene)]]
        (each [_ key (ipairs (scene-edit.isolation-chain record))]
          (table.insert names (tostring (node-name record key))))
        (each [depth name (ipairs names)]
          (let [bw (text-width name font size)
                sep-w (if (> depth 1) (+ (engine.text-width "›" size font) gap) 0)]
            (when (<= (+ cx sep-w bw) right)
              (when (> depth 1)
                (basic.label {:parent root :rect [cx by (- sep-w gap) BUTTON-H] :text "›" :role :dim}) ; lang-ok
                (set cx (+ cx sep-w)))
              (let [link (basic.toggle {:parent root :rect [cx by bw BUTTON-H] :text name
                                        :selected (= depth (length names)) :on-click "isolate-path"})]
                (set link.iso-depth (- depth 1))
                (ui.note-name link.root (.. "path-bar." (- depth 1)))
                (table.insert bar.links link))
              (set cx (+ cx bw gap)))))))
    bar))

(fn place [bar parent rect record font]
  "Zeigt die Leiste im Rechteck rect (nur im Isoliermodus); baut neu, wenn sich Inhalt oder Rechteck geändert haben.
  Liefert die Leiste oder nil."
  (if (not (scene-edit.isolated? record))
      (remove bar)
      (if (and bar (engine.element? bar.root) (= bar.signature (signature record rect)))
          bar
          (do (remove bar)
              (build parent rect record font)))))

;;; Pfadleiste ohne Ausstieg (Modellreiter)

;; Der Reiter „Einstellungen des Modells“ zeigt das Modell auf einer eigenen Bühne; er ist ein Isoliermodus, den man
;; nur über den Zurück-Pfeil im Inspektor verlässt. Deshalb trägt er dieselbe Pfadleiste wie der Isoliermodus von Hand
;; („Szene › Name“, Höhe, Stil), aber ohne „Fertig“ und ohne Kontextschalter: kein eigener Weg hinaus.

(fn display-signature [names rect]
  (.. (table.concat names "|") "|" (table.concat rect ",")))

(fn build-display [parent rect names font]
  (let [(x y w h) (table.unpack rect)
        size (metrics.get :font-body)
        gap (metrics.get :gap)
        pad (metrics.get :padding)
        by (+ y (math.floor (/ (- h BUTTON-H) 2)))
        root (engine.element :box parent)
        bar {:root root :signature (display-signature names rect)}]
    (engine.set-element-style root (window.role-of :toolbar))
    (engine.set-element-rect root x y w h)
    (engine.set-element-clip root true)
    (ui.note-name root "path-bar")
    ;; Rechts der gedämpfte Hinweis „Isoliert“; er ist kein Knopf, denn der Ausstieg ist der Zurück-Pfeil.
    (var right (- (+ x w) pad))
    (let [hint (t :app.model.isolated)
          hint-w (- (text-width hint font size) pad)]
      (set bar.hint (basic.label {:parent root :rect [(- right hint-w) by hint-w BUTTON-H] :text hint :role :dim}))
      (set right (- right hint-w gap)))
    ;; Links „Szene › Name“, nur Anzeige.
    (var cx (+ x pad))
    (each [depth name (ipairs names)]
      (let [bw (text-width name font size)
            sep-w (if (> depth 1) (+ (engine.text-width "›" size font) gap) 0)]
        (when (<= (+ cx sep-w bw) right)
          (when (> depth 1)
            (basic.label {:parent root :rect [cx by (- sep-w gap) BUTTON-H] :text "›" :role :dim}) ; lang-ok
            (set cx (+ cx sep-w)))
          (basic.label {:parent root :rect [cx by bw BUTTON-H] :text name
                        :role (if (= depth (length names)) :heading :dim)})
          (set cx (+ cx bw gap)))))
    bar))

(fn place-display [bar parent rect names font]
  "Zeigt die Pfadleiste ohne Ausstieg im Rechteck rect; baut nur neu, wenn sich Inhalt oder Rechteck geändert haben.
  Liefert die Leiste oder nil (ohne rect)."
  (if (not rect)
      (remove bar)
      (if (and bar (engine.element? bar.root) (= bar.signature (display-signature names rect)))
          bar
          (do (remove bar)
              (build-display parent rect names font)))))

{: band-height : place : remove : place-display}
