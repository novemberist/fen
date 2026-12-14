;; Verdrahtung der Szenenansicht im Editor — lebendes 3D-Ansichtsfenster im mittleren Bereich, Szenenbaum und
;; Inspektor, Auswahl aus Baum und Strahl mit Hervorheben, Griffe mit Gruppe je Zug, Kürzel und Kontextmenü. Die Sitzung der Vorschau (Öffnen, Nachziehen, Kamera, Befehle auf der Auswahl) liegt in
;; scripts/scene_edit.fnl; hier steht nur die Oberfläche der Anwendung.
;;
;;   (editor-scene.install-callbacks callbacks frame-state)   ; beim Laden (F5)
;;   (editor-scene.build f)                                  ; nach dem Rahmen
;;   (editor-scene.sync f)                                   ; je Schritt vor der Oberfläche
;;   (editor-scene.step f)                                   ; je Schritt nach ui.step
;;   (editor-scene.place f)                                  ; bei jeder neuen Aufteilung
;;
;; Die Anwendung meldet Befehle über editor-scene.register-commands und Kürzel über editor_scene_keys.bind-keys an
;; und führt editor-scene.handle-command aus. Eine Komponentenwahl setzt die gemeinsame Auswahl (editor_panes) und
;; ruft, wenn gemeldet, den Rückruf „scene-component-show“ (Pfad Kennung Komponente) — so hängen sich andere
;; Ansichten an, ohne dieses Modul zu ändern.
(local engine (require :engine))
(local ui (require :ui))
(local commands (require :editor_commands))
(local keys (require :editor_keys))
(local menus (require :ui_widgets_menus))
(local session-lib (require :editor_session))
(local panes (require :editor_panes))
(local scene-tree (require :ui_widgets_editor_tree))
(local editor-widgets (require :ui_widgets_editor))
(local scene-edit (require :scene_edit))
(local gizmo (require :gizmo))
(local metrics (require :ui_metrics))
(local frame-lib (require :editor_frame))
(local empty (require :editor_empty))
(local transforms (require :scene_transforms))
(local choices (require :component_choices))
(local viewbar (require :editor_viewbar))
(local iso-ui (require :editor_isolation))
(local split (require :editor_views))
(local cv (require :component_values))
(local ct (require :component_types))
(local pick (require :component_pick))
(local rect-source (require :ui_widgets_rect))
(local model (require :ui_widgets_editor_model))
(local components-ui (require :editor_scene_components))
(local files-ui (require :editor_scene_files))
(local nav-ui (require :editor_scene_navigation))
(local parts-ui (require :editor_material_parts))
(local audio-ui (require :editor_scene_audio))
(local probe-ui (require :editor_probe_panel))
(local preview-ui (require :editor_scene_preview))
(local cam (require :editor_scene_camera))
(local keys-ui (require :editor_scene_keys))
(local grid (require :editor_scene_grid))
(local pointer-units (require :ui_pointer_units))
(local side (require :editor_side))
(local axes-ui (require :editor_view_axes))
(local {: t} (require :lang))
(local entity-effects (require :entity_effects))

;; Rückrufe und der Zugriff auf den Rahmen kommen beim Laden von der Anwendung (F5 legt sie neu an).
(var callbacks {})
(var frame-fn nil)

(fn frame [] (frame-fn))

(fn message [text]
  (let [callback (. callbacks "document-message")]
    (when callback (callback text))))

(fn noted [s entry]
  "Eigene Schreibwege über die Sitzung tragen ihre Aktion selbst ein; der Stand danach verhindert ein zweites
  Verbuchen durch note-change."
  (when entry (set s.at entry.doc.at)))

;; Vorwärtsverweise: diese Funktionen benutzen einander in beiden Richtungen.
(var choose-key nil)
(var choose-component nil)
(var scene-entry nil)
(var context nil)
(var configure nil)
(var scene-shown? nil)

(fn state [f]
  (or f.scene
      (let [fresh {:path nil :doc nil :at 0 :ui nil :group nil :selection-revision -1
                   :camera-drag nil :choosing false :failed nil :loaded -1 :mode :translate :space :world :snap true
                   :nav :orbit :nav-restore nil :speed 4 :gravity true :context-step nil :walker nil
                   ;; Leiste der 3D-Ansicht: Raster, Anzeigen, Hilfslinien; die Leiste selbst steht in s.ui.bar.
                   :grid true :show-gizmo true :show-outline true :show-stats false :helpers {} :bar-revision -1
                   ;; Klappzustand der Inspektorabschnitte je Komponentenart; er überlebt Auswahlwechsel und F5.
                   :collapsed {}}]
        (set f.scene fresh)
        fresh)))

;;; Rechtecke und Aufteilung

;; Maße aus dem Thema (kompakt): Kopfzeile eines Bereichs, Innenabstand, Abstand.
(fn head-height []
  frame-lib.PANE-HEAD)

(fn pane-rect [f name] (rect-source.rect (. f.pane-ids name)))

(fn area-rect [f]
  "Fläche unter den Reitern (Leiste und Bild zusammen)."
  (let [(x y w h) (pane-rect f :view)
        ;; Der Ansichtsbereich hat keinen eigenen Kopfstreifen mehr; unter den Reitern beginnt die Szene.
        top (+ y (or f.doc-band 0))]
    [x top (math.max 1 w) (math.max 1 (- h (or f.doc-band 0)))]))

(fn bar-height [] (metrics.get :toolbar-height))

(fn split-area [rect]
  "Teilt eine Fläche in die Leiste der 3D-Ansicht (oben) und das Bild darunter; im Isoliermodus liegt zwischen
  beiden die Pfadleiste (dritter Wert), sonst ist sie nil."
  (let [bar (math.min (bar-height) (- (. rect 4) 1))
        strip (math.min (iso-ui.band-height (scene-edit.current)) (math.max 0 (- (. rect 4) bar 1)))]
    (values [(. rect 1) (. rect 2) (. rect 3) bar]
            [(. rect 1) (+ (. rect 2) bar strip) (. rect 3) (math.max 1 (- (. rect 4) bar strip))]
            (when (> strip 0) [(. rect 1) (+ (. rect 2) bar) (. rect 3) strip]))))

(fn viewport-rect [f]
  "Rechteck des 3D-Bilds (unter der Leiste)."
  (let [(_ view) (split-area (area-rect f))] view))

(fn inner-rect [f name]
  (let [(x y w h) (pane-rect f name)
        pad (metrics.get :padding)
        head (head-height)]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

(fn tree-rect [f] (inner-rect f :scene-tree))
(fn inspector-rect [f] (inner-rect f :inspector))

(fn same-rect? [a b]
  (and a b (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 3) (. b 3)) (= (. a 4) (. b 4))))

(fn show-placeholder [f name text]
  "Platzhalter eines Bereichs zeigen: gedämpft und mittig (editor_empty)."
  (empty.show f name text))

(fn hide-placeholder [f name]
  (let [id (. f.ids (.. name ".text"))]
    (when id (engine.set-element-hidden id true))))

(fn hide-strips [s]
  "Verbirgt die vier Streifen hinter dem Ansichtsbereich (nur die einfache Fläche gilt)."
  (each [_ id (ipairs (or s.backgrounds []))]
    (when (and id (engine.element? id)) (engine.set-element-hidden id true))))

(fn place-strips [f hole]
  "Deckt die Fläche des Ansichtsbereichs außer hole [x y w h] mit vier Streifen und verbirgt die einfache Fläche. Eine
  Fläche kann kein Loch haben; ohne die Streifen stünde im freien Teil das Bild des vorigen Bildes (um ein gelöstes
  Szenenfenster bliebe die Welt des Bildes davor stehen und wirkte wie ein Rahmen)."
  (let [s (state f)
        (px py pw ph) (pane-rect f :view)
        strips s.backgrounds
        clamp (fn [value low high] (math.max low (math.min value high)))]
    (when (and s.background (engine.element? s.background))
      (engine.set-element-hidden s.background true))
    (when strips
      (let [cover (fn [index x y w h]
                    (let [id (. strips index)]
                      (when (and id (engine.element? id))
                        (if (and (> w 0) (> h 0))
                            (do (engine.set-element-rect id x y w h)
                                (engine.set-element-hidden id false))
                            (engine.set-element-hidden id true)))))
            (hx hy hw hh) (table.unpack (or hole [px py 0 0]))
            x0 (clamp hx px (+ px pw))
            x1 (clamp (+ hx hw) px (+ px pw))
            y0 (clamp hy py (+ py ph))
            y1 (clamp (+ hy hh) py (+ py ph))]
        ;; Oben und unten über die ganze Breite, links und rechts nur zwischen ihnen.
        (cover 1 px py pw (- y0 py))
        (cover 2 px y1 pw (- (+ py ph) y1))
        (cover 3 px y0 (- x0 px) (- y1 y0))
        (cover 4 x1 y0 (- (+ px pw) x1) (- y1 y0))))
    true))

;;; Das Bild eines gelösten Szenenfensters als Kasten mit Ansicht (`set-box-viewport`): Je Ansichtsplatz liegt ein Kasten im Fensterinhalt,
;;; den der Renderer mit dem fertigen Bild füllt. Damit gilt die gewöhnliche Stapelfolge der Kästen: Fenster derselben
;;; Ebene in ihrer Folge, Menüs darüber, die Griffe an der Stelle ihres Kastens. Der leere Trenner dahinter hebt alles
;;; Spätere (Leiste, Beschriftungen, weitere Fenster) über das Bild.

(fn remove-window-images [f]
  "Nimmt die Bildkästen und den Trenner eines gelösten Szenenfensters weg (Andocken, Schließen, Abbau)."
  (let [s (state f)]
    (when s.ui
      (each [_ id (ipairs (or s.ui.window-images []))]
        (when (and id (engine.element? id)) (engine.remove-element id)))
      (when (and s.ui.window-separator (engine.element? s.ui.window-separator))
        (engine.remove-element s.ui.window-separator))
      (set s.ui.window-images nil)
      (set s.ui.window-separator nil)
      (set s.ui.window-image-mode nil))
    (for [place 1 4]
      (tset f.ids (.. "view.window.image." place) nil))
    (tset f.ids "view.window.separator" nil))
  true)

(fn place-window-images [f floating view]
  "Legt im gelösten Szenenfenster je Ansichtsplatz einen Kasten mit dem Bild des 3D-Rechtecks an und legt ihn auf
  view um; bei anderer Zahl der Plätze (Einzelbild/Vierteilung) neu. Der Trenner folgt den Bildern und bleibt leer."
  (let [s (state f)
        record (scene-edit.current)
        quad (and record (= :quad (scene-edit.view-mode record)))
        rects (split.place nil view quad)
        mode (if quad :quad :single)]
    (when (and floating s.ui (engine.element? s.ui.viewport))
      (when (or (not= (length (or s.ui.window-images [])) (length rects))
                (not= s.ui.window-image-mode mode))
        (remove-window-images f)
        (let [parent floating.window.content
              ;; Vor dem Ansichtselement einfügen: Leiste und Beschriftungen (später gebaut oder umgehängt) bleiben
              ;; darüber, auch wenn die Teilung die Kästen neu anlegt.
              before (when (engine.element? s.ui.viewport) s.ui.viewport)
              ids (icollect [place rect (ipairs rects)]
                    (let [id (ui.build-under
                              [:box {:id (.. "view.window.image." place)
                                     :rect rect :pointer {:ignore true}}]
                              {:parent parent :before before :ids f.ids})]
                      ;; Kastenfunktionen nehmen die Kennung des Zeichenmittels (wie set-box-view), nicht die des Elements.
                      (engine.set-box-viewport (engine.element-visual id) place)
                      id))]
          (set s.ui.window-images ids)
          (set s.ui.window-image-mode mode)
          (set s.ui.window-separator
               (ui.build-under [:drawing {:id "view.window.separator" :rect [0 0 1 1]}]
                               {:parent parent :before before :ids f.ids}))))
      (when (= (length (or s.ui.window-images [])) (length rects))
        (each [place id (ipairs s.ui.window-images)]
          (when (engine.element? id)
            (let [(x y w h) (table.unpack (. rects place))]
              (engine.set-element-rect id x y w h)))))
      (when (and s.ui.window-separator (engine.element? s.ui.window-separator))
        ;; Der leere Trenner steht in der Folge hinter den Bildern; seine Lage zeichnet nichts.
        (let [last (. rects (length rects))]
          (engine.set-element-rect s.ui.window-separator (. last 1) (. last 2) 1 1))))
    true))

(fn place-background [f preview]
  "Die Hintergrundfläche des Ansichtsbereichs: ohne Vorschau die ganze Fläche, mit Vorschau nur der Kopf (Titel und
  Reiterband), weil darunter das 3D-Bild liegt."
  (let [s (state f)]
    (hide-strips s)
    (when (and s.background (engine.element? s.background))
      (let [(x y w h) (pane-rect f :view)]
        (if preview
            (engine.set-element-rect s.background x y w (or f.doc-band 0))
            (engine.set-element-rect s.background x y w h))))))

(fn set-background [f preview]
  "Die Hintergrundfläche des Ansichtsbereichs für eine fremde Vorschau auf den Kopf kürzen (preview)
  oder wieder über die ganze Fläche legen."
  (place-background f preview)
  true)

;;; Baum, Inspektor, Ansichtsfenster

(fn destroy-tree-ui [f]
  "Nimmt den Baum einer ruhenden Szene weg (Material- und Umgebungsreiter vorn).
  `s.tree-ui` hält nur den Baum; Welt, 3D-Bild und Inspektor gehören dann dem anderen Dokument."
  (let [s (state f)
        tree (and s.tree-ui (. s.tree-ui :tree))]
    (when (and tree (. tree :root) (engine.element? (. tree :root)))
      (engine.remove-element (. tree :root)))
    (set s.tree-ui nil)
    (set s.tree-doc nil)
    (set s.tree-path nil)))

(fn destroy-ui [f]
  (let [s (state f) ui s.ui]
    (destroy-tree-ui f)
    (when ui
      (when (and ui.tree (. ui.tree :root) (engine.element? (. ui.tree :root)))
        (engine.remove-element (. ui.tree :root)))
      (when ui.inspector (editor-widgets.inspector-remove ui.inspector))
      (when ui.bar (viewbar.remove ui.bar))
      (when ui.path (iso-ui.remove ui.path))
      (when ui.views (split.destroy ui.views f.ids "scene.view"))
      (when (and ui.viewport (engine.element? ui.viewport))
        (engine.remove-element ui.viewport))
      (remove-window-images f)
      (tset f.ids "view.image" nil)
      (set s.ui nil))
    (when (and s.background (engine.element? s.background))
      (engine.set-element-hidden s.background false))
    (place-background f false)
    (engine.set-viewport 0 0 0 0)
    ;; Wechsel und Schließen schalten die Plätze 2 bis 4 ab; die Teilung bleibt im Bestand des Pfads.
    (when s.views-mode
      (split.switch-off-extra)
      (set s.views-mode nil))
    ;; Mit Projekt bleibt die Statuszeile des Bereichs; der Leerzustand links („Szene öffnen …“ / „Neue Szene …“)
    ;; kommt über editor_side. Ohne Projekt gilt der Hinweis im Ansichtsbereich.
    (if f.tree
        (do (empty.show-view f))
        ;; Ohne Projekt trägt die Startseite den Bereich; kein zweiter Hinweis darüber.
        (do (hide-placeholder f :view)))
    (side.apply f)
    (show-placeholder f :inspector (t :app.scene.no_selection))
    true))

(fn canvas-rect [f rect]
  "Rechteck der Oberfläche (dp) in Einheiten der Zeichenfläche (720 hoch), wie set-viewport sie erwartet."
  (let [scale (/ 720.0 (math.max 1 f.height))
        (x y w h) (table.unpack rect)]
    [(* x scale) (* y scale) (* w scale) (* h scale)]))

(fn over-viewport [f]
  "Ob der Zeiger über dem Ansichtsfenster steht; dann Trefferort in Einheiten der Zeichenfläche. Der Treffer rechnet
  mit dem Zeiger in dp (ui-hit), der Strahl mit dem Ort der Zeichenfläche."
  (let [s (state f)]
    (when (and s.ui s.ui.viewport (engine.element? s.ui.viewport))
      (let [scale (math.max (engine.ui-scale) 1e-6)
            (px py) (engine.mouse-position)
            (mx my) (engine.mouse-canvas)
            hit (engine.ui-hit nil (/ px scale) (/ py scale))]
        (when (= hit s.ui.viewport)
          (values true mx my))))))

(fn sync-tree [f]
  "Zeigt die Auswahl im Baum. set-selected meldet sie als Klick zurück; der Schutz choosing verhindert die Schleife.
  Die Auswahl der Szene (record.selected) ist die eine Quelle; der Baum folgt
  ihr auch, wenn sie leer wird (Klick ins Leere der Ansicht, Löschen), und `step` gleicht je Schritt ab, damit eine
  neue Entity gewählt erscheint, sobald ihre Zeile steht."
  (let [s (state f) record (scene-edit.current)]
    (when (and s.ui s.ui.tree record (not s.choosing)
               (not= (scene-tree.selected s.ui.tree) record.selected)
               ;; Steht die Zeile (noch) nicht im Baum (Filter), versucht es der Abgleich erst nach dem nächsten
               ;; Neubau des Baums wieder, nicht je Schritt.
               (not (and (= s.tree-tried record.selected) (= s.tree-tried-revision s.ui.tree.builds))))
      (set s.choosing true)
      (if record.selected
          (let [index (scene-tree.set-selected s.ui.tree record.selected)]
            (set s.tree-tried (when (= index 0) record.selected))
            (set s.tree-tried-revision s.ui.tree.builds))
          (scene-tree.clear-selected s.ui.tree))
      (set s.choosing false))))

(fn component-key [record key]
  "Die Komponenten einer Entity als ein Text: ändert sich die Menge, baut der Inspektor seine Abschnitte neu.
  Mehrere Exemplare derselben Art zählen einzeln; am Kind eines Exemplars zählen die Komponenten der
  Vorlage mit (auch ohne eigene Zeile)."
  (if (and record key record.doc)
      (let [template (scene-edit.template-block record key)]
        (table.concat
         (icollect [_ row (ipairs (model.component-rows record.doc.data key nil template))]
           ;; Nur mehrfache Exemplare brauchen das Vorkommen im Schlüssel; bei einem bleibt der Name allein, damit
           ;; der Inspektor eine hinzugefügte Komponente weiterhin an ihrem Namen als Anhang erkennt. Felder, die
           ;; für den gewählten Wert nicht gelten (effect.light bei Rauch), hängen an: Wechselt die Art, baut er neu.
           (let [hidden (model.hidden-fields record.doc.data key row.component template row.occurrence)]
             (.. (if row.duplicate (.. (tostring row.component) "#" (tostring row.occurrence))
                     (tostring row.component))
                 (if (= hidden "") "" (.. "~" hidden)))))
         ","))
      ""))

(fn component-line?
  [record unit group]
  "Ob die Komponente in diesem Dokument eine eigene Zeile hat (oder eine Zeile override am Kind einer Vorlage).
  Geerbte Komponenten (Knoten einer glb, Kind einer Vorlage ohne Abweichung) haben keine; ihre Definition steht in
  der glb oder der Vorlage, nicht im Text dieser Datei."
  (and record record.doc
       (not= nil (model.component-of record.doc.data unit (tostring group.component)))
       true))

(fn source-available?
  [project group record unit]
  "Ob der Quelltextknopf im Inspektorkopf etwas zu öffnen hat: eine Datei
  (Feld der Art asset, etwa Modell, Szene, Skript, Gelände), den Quelltext einer Spielkomponente des Projekts oder
  einer geladenen Skriptkomponente. Für transform, Körper, Licht und die übrigen Komponenten ohne beides fehlt der
  Knopf. Er öffnet die Definition im Skripteditor, also nur, wenn die Komponente hier auch eine Zeile hat
  (Godot zeigt „Skript öffnen“ und Unity „Prefab bearbeiten“ ebenfalls nur am Besitzer der Definition, hier die Zeile
  import)."
  (let [name (tostring group.component)]
    (and (component-line? record unit group)
         ;; Die Quelle einer mitgelieferten Spielkomponente (Mover) gehört der Engine, nicht dem Projekt.
         (not (choices.shipped? name))
         (or (not= nil (and project (. project name)))
             (not= nil (ct.schema-of name))
             (accumulate [found false _ field (ipairs (or group.fields [])) &until found]
               (= field.type :asset))))))

;; Die Angaben der Spielkomponenten des Projekts (Anzeigename, Symbol, Quelltext): einmal je Inspektorbau gelesen und
;; im selben Bau für die Köpfe und den Knopf „Quelltext“ benutzt.
(var project-info nil)

(fn update-inspector [f key]
  "Zeigt die Felder der gewählten Entity; ohne Auswahl den Hinweis. Eine neue oder entfernte Komponente baut die
  Abschnitte neu (bis dahin blieb der Inspektor nach „+ Komponente“ unverändert)."
  (let [s (state f) record (scene-edit.current)]
    (when s.ui
      (let [current s.ui.inspector
            new-key (component-key record key)
            old-key (or (and current (. current :component-key)) "")
            ;; Der Inhalt (Dokument, Einheit, Komponenten) entscheidet über einen Neubau; hat sich nur die Fläche
            ;; geändert (Ziehen der Panelgrenze), legt set-rect die vorhandenen Zeilen um (ein Neubau
            ;; je Ziehschritt kostete bei 33 Feldern 37 ms).
            base-same (and current key
                           (= (. current :unit) key)
                           (= (. current :doc) (and record record.doc))
                           ;; Nach F6 (Neuaufstellen der Vorschau) liest der Inspektor die Werte der Vorlage neu.
                           (= (. current :structure) (and record (scene-edit.structure-version record))))
            ;; Neue Komponente am Ende: Der Inspektor hängt nur ihren Abschnitt an.
            appended (and base-same (not= old-key new-key)
                          (let [n (length old-key)]
                            (and (>= (length new-key) n)
                                 (= (string.sub new-key 1 n) old-key)
                                 (or (= n 0) (= (string.sub new-key (+ n 1) (+ n 1)) ","))
                                 (> (length new-key) n)
                                 (string.sub new-key (+ n (if (= n 0) 1 2))))))
            same0 (and base-same (= old-key new-key))]
        (var same-content same0)
        (when (and current (not same-content))
          (var handled false)
          (when appended
            ;; Dieselbe Vorbereitung wie der volle Bau: Erst die Spielkomponenten der Einheit aus
            ;; den Projektskripten anmelden. Sonst zeigt eine erstmals hinzugefügte, bisher nicht deklarierte
            ;; Projektkomponente einen leeren Abschnitt, und dem Quelltextknopf fehlt ihre Projektinformation.
            ((. callbacks "scene-components-read") key)
            (when (editor-widgets.append-section current appended)
              (set current.component-key new-key)
              (set handled true)
              (set same-content true)))
          (when (not handled)
            ;; Ein offener Filter bleibt über Auswahlwechsel in der Sitzung stehen (nicht in den Einstellungen).
            (set s.filter-text (and current.filter-open current.filter))
            (editor-widgets.inspector-remove current)
            (set s.ui.inspector nil)))
        (when (and current same-content (not (same-rect? (inspector-rect f) (. current :rect))))
          (when (= false (editor-widgets.set-rect current (inspector-rect f)))
            (set s.filter-text (and current.filter-open current.filter))
            (editor-widgets.inspector-remove current)
            (set s.ui.inspector nil))))
      (if (and key record)
          (do
            (hide-placeholder f :inspector)
            (var built false)
            (when (not s.ui.inspector)
              (set built true)
              ;; Felder der Spielkomponenten wie @export bei Godot: ihr Schema aus dem Quelltext der Skripte.
              ((. callbacks "scene-components-read") key)
              (set project-info (pick.infos (fn [] (components-ui.project-scripts f))))
              (set s.ui.inspector
                   (editor-widgets.inspector {:parent (. f.pane-ids :inspector)
                                              :rect (inspector-rect f)
                                              :doc record.doc :unit key
                                              ;; Vorgaben aus api/components.json.
                                              :reset-to-default true
                                              :font (. f.fonts :body) :size (metrics.get :font-body)
                                              :heading-font (. f.fonts :heading)
                                              :on-component "scene-component"
                                              :project project-info
                                              :on-pick "scene-file-pick"
                                              ;; Datei aus dem Projekt-Dock auf ein Asset-Feld (Modell, Klang …).
                                              :file-drop true
                                              :on-symbol "scene-symbol-pick"
                                              :on-suggest "scene-tag-suggest"
                                              ;; Block entity-picker: ▾ und Pipette an Verweisfeldern (Art entity).
                                              :on-reference "scene-reference"
                                              :reference-known? (fn [key]
                                                                  ((. (require :editor_scene_reference) :known?) key))
                                              ;; Pflicht ist, was das Schema so kennzeichnet (heute transform): kein
                                              ;; Entfernen, bei transform stattdessen Zurücksetzen (Ort 0, Drehung 0, Größe 1;
                                              ;; bei einem Kind auf den Elternteil). Alle übrigen tragen „Komponente entfernen“.
                                              ;; Occurrence nennt bei mehreren Exemplaren derselben Art die Nummer
                                              ;; des Abschnitts; die Werkzeuge gelten für seine Zeile.
                                              :header-tools (fn [component unit occurrence]
                                                              (let [current (scene-edit.current)]
                                                                (if (and current (= (tostring component) "transform")
                                                                         (= unit current.iso-root))
                                                                    ;; Die Lage der Wurzel gehört zur äußeren Szene.
                                                                    [{:id :root-locked :symbol "lock-closed" :place :header
                                                                      :hint (t :app.scene.iso_root_locked)}]
                                                                    ;; Eigenes Motiv (Kreispfeil um den
                                                                    ;; Ausgangspunkt, nicht „Rückgängig“), sichtbar nur bei
                                                                    ;; Abweichung von der Vorgabe; im Menü „⋮“ sonst gesperrt.
                                                                    (= (tostring component) "transform")
                                                                    [{:id :reset :symbol "reset" :place :changed
                                                                      :label (t :app.scene.reset_label)
                                                                      :changed? (fn []
                                                                                  (let [now (scene-edit.current)]
                                                                                    (not= nil (and now (transforms.reset-transform-commands
                                                                                                         now.doc.data unit)))))
                                                                      :hint (if (and current (transforms.parent-key current.doc.data unit))
                                                                                (t :app.scene.reset_parent_hint)
                                                                                (t :app.scene.reset_required_hint))}]
                                                                    ;; Die Umgebung öffnet sich als Reiter.
                                                                    (= (tostring component) "environment")
                                                                    [{:id :open-environment :symbol "environment"
                                                                      :hint (t :app.environment.cmd_open)}
                                                                     {:id :remove :symbol "delete"
                                                                      :hint (t :app.scene.remove_component_hint)}]
                                                                    ;; Erbe: Einstellungen des Modells (<Modell>.model) wie
                                                                    ;; der Import in Godot oder Unity.
                                                                    (= (tostring component) "model")
                                                                    [{:id :model-settings-open :symbol "tool" :label (t :app.model.open_label)
                                                                      :hint (t :app.model.open_hint)}
                                                                     {:id :remove :symbol "delete"
                                                                      :hint (t :app.scene.remove_component_hint)}]
                                                                    ;; Die Zeitleiste der Komponente öffnet ihren
                                                                    ;; Reiter im unteren Bereich (wie „Graph öffnen“).
                                                                    (= (tostring component) "timeline")
                                                                    [{:id :timeline-open :symbol "clock"
                                                                      :label (t :app.timeline.open_label)
                                                                      :hint (t :app.timeline.open_hint)}
                                                                     {:id :remove :symbol "delete"
                                                                      :hint (t :app.scene.remove_component_hint)}]
                                                                    (cv.required? component) []
                                                                    [{:id :remove :symbol "delete"
                                                                      :hint (t :app.scene.remove_component_hint)}])))
                                              :on-tool "scene-tool"
                                              :template (fn [unit] (scene-edit.template-block (scene-edit.current) unit))
                                              ;; Erbe je Feld: Knoten einer glb und
                                              ;; Exemplare zeigen geerbt/überschrieben; ein Wert gleich dem geerbten ist
                                              ;; keine Abweichung, Zurücksetzen räumt leere Zeilen und Blöcke ab.
                                              :field-state (fn [data unit component field occurrence]
                                                             (let [current (scene-edit.current)]
                                                               (and current (scene-edit.field-state current data unit component field occurrence))))
                                              :settle-field (fn [data unit component field occurrence]
                                                              (let [current (scene-edit.current)]
                                                                (and current (scene-edit.settle-field current data unit component field occurrence))))
                                              ;; Eine geneigte Figur steht im Spiel
                                              ;; aufrecht; statt einer einmaligen Meldung trägt das Feld rotation ein
                                              ;; dauerhaftes Zeichen mit Hinweis (die Datei behält die Neigung).
                                              :field-mark (fn [data unit component field _occurrence]
                                                            (if (and (= (tostring component) "transform")
                                                                     (= (tostring field) "rotation")
                                                                     (preview-ui.figure-tilt (scene-edit.current) unit))
                                                                {:symbol "warning" :hint (t :app.scene.tilt_mark)}
                                                                (and (= (tostring component) "reflection-probe")
                                                                     (= (tostring field) "bake"))
                                                                (probe-ui.mark f data unit)))
                                              ;; Raute am Feld (Schlüssel an der Marke), Vorschauwert
                                              ;; geführter Felder und das Schreiben bei Aufnahme (editor_timeline_record).
                                              :key-of (fn [data unit component field occurrence]
                                                        ((. (require :editor_timeline_record) :key-of)
                                                         f data unit component field occurrence))
                                              :on-key (fn [ins row value]
                                                        ((. (require :editor_timeline_record) :press-key)
                                                         f ins row value))
                                              :live-of (fn [data unit component field occurrence]
                                                         ((. (require :editor_timeline_record) :live-of)
                                                          f data unit component field occurrence))
                                              :live-stamp (fn []
                                                            ((. (require :editor_timeline_record) :live-stamp)))
                                              :field-write (fn [row value raw]
                                                             ((. (require :editor_timeline_record) :field-write)
                                                              f row value raw))
                                              ;; Der Inspektor fragt vor einer Gruppe des
                                              ;; Szenendokuments, ob die Aufnahme die Zeile übernimmt, und lehnt den
                                              ;; Rücksetzpfeil bei Aufnahme ab.
                                              :field-write-claims (fn [row]
                                                                    ((. (require :editor_timeline_record) :claims?)
                                                                     f row))
                                              :field-reset-blocked (fn [row]
                                                                     ((. (require :editor_timeline_record) :reset-blocked)
                                                                      f row))
                                              :cleanup-field (fn [data unit component occurrence]
                                                               (let [current (scene-edit.current)]
                                                                 (and current (scene-edit.cleanup-command current data unit component occurrence))))
                                              :reset-hint (fn [unit]
                                                            (let [current (scene-edit.current)]
                                                              (if (= (unit:sub 1 1) "@") (t :app.scene.reset_glb)
                                                                  (and current (scene-edit.template-block current unit))
                                                                  (t :app.scene.reset_template))))
                                              ;; Ein Kind eines Exemplars überschreibt je
                                              ;; Komponente in einer Zeile override; ein zweites Vorkommen der
                                              ;; Vorlage ist dort nur lesbar (kein stilles Zusammenfallen).
                                              :read-only (fn [component unit occurrence field]
                                                           (let [current (scene-edit.current)]
                                                             (or
                                                              ;; Ein Feld mit Spur lehnt die Änderung ab,
                                                              ;; solange die Vorschau an und die Aufnahme aus ist
                                                              ;; die Zeitleiste führt es.
                                                              (and current
                                                                   ((. (require :editor_timeline_record) :guided-reason)
                                                                    f current component field occurrence))
                                                              (if (and current current.iso-root (= unit current.iso-root)
                                                                       (= (tostring component) "transform"))
                                                                  (t :app.scene.iso_root_locked)
                                                                  (and (= (type occurrence) :number) (> occurrence 1)
                                                                       (= (type unit) :string)
                                                                       (not= nil (unit:find "/" 1 true)))
                                                                  (t :app.scene.occurrence_override)))))
                                              :on-add "scene-component-new"
                                              :on-source "scene-component-source"
                                              ;; Der Quelltextknopf nur an Köpfen mit Datei oder Skriptquelle und
                                              ;; eigener Zeile im Dokument (geerbte Komponenten haben keine).
                                              :source? (fn [group] (source-available? project-info group (scene-edit.current) key))
                                              ;; Abschnitt „Materialien“ je Teil, „Bearbeiten“ und „Neu aus Teil“.
                                              ;; Dazu „Vorhören“ für die Komponente audio.
                                              :extra-plan (fn [data unit]
                                                            (let [groups (or (parts-ui.plan (frame) data unit) [])]
                                                              (each [_ group (ipairs (audio-ui.plan data unit))]
                                                                (table.insert groups group))
                                                              ;; „Backen“ im Abschnitt der Reflexionsprobe (nil ohne die Komponente).
                                                              (each [_ group (ipairs (or (probe-ui.plan f data unit) []))]
                                                                (table.insert groups group))
                                                              groups))
                                              :on-material-open "material-open"
                                              :on-material-pick "material-pick"
                                              :preview-play audio-ui.preview-play
                                              :preview-stop audio-ui.preview-stop
                                              :preview-info audio-ui.preview-info
                                              :preview-voice audio-ui.preview-voice
                                              :preview-path audio-ui.preview-path
                                              ;; „Backen“ führt den Backauftrag aus, der Stand kommt je Schritt.
                                              :action-run (fn [record _row] (probe-ui.run f record.unit))
                                              :action-info probe-ui.info
                                              :collapsed s.collapsed
                                              :area [f.width f.height]}))
            (set s.ui.inspector.component-key (component-key record key))
            (set s.ui.inspector.structure (scene-edit.structure-version record))
            ;; Ein Filtertext gehört an einen Neubau; beim bloßen Umlegen bliebe er sonst stehen und würde die
            ;; Zeilen (set-filter baut sie neu) wieder aufbauen.
            (when (and built s.filter-text (not= s.filter-text ""))
              (editor-widgets.set-filter s.ui.inspector s.filter-text))))
          (do
            (when s.ui.inspector
              (editor-widgets.inspector-remove s.ui.inspector)
              (set s.ui.inspector nil))
            (show-placeholder f :inspector (t :app.scene.no_selection)))))))

(fn build-tree [f record target]
  "Baut den Szenenbaum aus dem Dokument von record. target (etwa `s.tree-ui`) nimmt den Baum auf, wenn die
  Szene nicht aufgestellt ist; ohne Angabe hängt er an `s.ui`."
  (let [s (state f)
        into (or target s.ui)]
    (set into.tree
         (scene-tree.create {:parent (. f.pane-ids :scene-tree) :rect (tree-rect f)
                             :doc record.doc :font (. f.fonts :body) :size (metrics.get :font-body)
                             :area [f.width f.height]
                             ;; Die Sperre liegt je Pfad in scene_edit (gilt im 3D-Fenster, übersteht den
                             ;; Neubau des Baums); Umhängen rechnet mit den Weltlagen der aufgestellten Knoten.
                             :locked (scene-edit.locks record.path)
                             :game-icons (pick.icons-of (pick.infos (fn [] (components-ui.project-scripts f))))
                             :world-of (fn [key]
                                         (let [current (scene-edit.current)]
                                           (and current (scene-edit.world-of current key))))
                             ;; Kinder eines Exemplars als Zeilen der Vorlage, geschachtelt; die Fassung zählt F6 mit.
                             :template-children (fn [key]
                                                  (let [current (scene-edit.current)]
                                                    (and current (scene-edit.template-children current key))))
                             :template-pass (fn [on] (scene-edit.template-pass on))
                             ;; Ein Zug aus dem Baum in ein Verweisfeld des Inspektors;
                             ;; derselbe Zug kann über dem Zeitleistenreiter ein Ziel wählen.
                             :on-drag-out (fn [key _node]
                                            ((. (require :editor_scene_reference) :dropped) f key)
                                            ((. (require :editor_timeline_view) :dropped) f key))
                             ;; Erbe: Knoten jeder glb unter import, aufgeklappt unter ihrer Zeile (wie in Unity).
                             :import-children (fn []
                                                (let [current (scene-edit.current)]
                                                  (and current (scene-edit.import-children current))))
                             :structure (fn [] (scene-edit.structure-version (scene-edit.current)))
                             ;; Auch die Komponenten der Vorlage stehen im Menü eines Exemplarkinds (Überschreibungen).
                             :components-of (fn [key]
                                              (let [current (scene-edit.current)]
                                                (and current (scene-edit.components-of current key))))
                             :allow-parent (fn [key target]
                                             (let [current (scene-edit.current)]
                                               (if current (scene-edit.parent-allowed? current key target) true)))
                             ;; „Isoliert bearbeiten“ vorn im Kontextmenü des Baums (Befehl scene.isolate).
                             ;; „Vorlage öffnen“ und „Szene öffnen“ ebenfalls dort, wo sie gelten.
                             ;; Kürzeltext je Eintrag aus dem Register.
                             :shortcut-of (fn [id]
                                            (let [command (case id
                                                            "tree.duplicate" "scene.duplicate"
                                                            "tree.remove" "scene.delete"
                                                            "tree.rename" "edit.rename" "tree.cut" "edit.cut"
                                                            "tree.copy" "edit.copy" "tree.paste" "edit.paste"
                                                            "tree.move-up" "scene.move-up"
                                                            "tree.move-down" "scene.move-down")]
                                              (and command (keys.bound? command) (keys.display-text command))))
                             :context-extra (fn [node]
                                              (let [current (scene-edit.current)
                                                    key (and node node.id)]
                                                ;; :enabled stets true oder false; nil gilt im Menümodell als
                                                ;; bedienbar.
                                                [{:id "tree.isolate" :label (t :app.scene.cmd_isolate)
                                                  :enabled (if (and current key (not= key current.iso-root)
                                                                    (not (scene-edit.outside? current key)))
                                                               true false)}
                                                 {:id "tree.open-prefab" :label (t :app.scene.cmd_open_prefab)
                                                  :enabled (if (and current key (scene-edit.exemplar-path current key))
                                                               true false)}
                                                 {:id "tree.open-scene" :label (t :app.scene.cmd_open_scene)
                                                  ;; Inline statt scene-path-of (Vorwärtsverweis spart einen lokalen Namen).
                                                  :enabled (if (and current key
                                                                (let [(block inner) (and current.doc
                                                                                         (model.block-of current.doc.data key))
                                                                      component (and block (not inner)
                                                                                     (. block.by-component :scene))
                                                                      value (and component component.values
                                                                                 component.values.path)]
                                                                  (and (= (type value) :string) (> (length value) 0))))
                                                               true false)}
                                                 ;; Wie „Save Branch as Scene“ in Godot.
                                                 {:id "tree.as-prefab" :label (t :app.new.cmd_prefab)
                                                  :enabled (if (and current key (not (key:find "[/@]"))) true false)}
                                                 {:separator true}]))
                             :on-select "scene-tree-choice"
                             :on-open-import "scene-import-open"
                             :on-component "scene-tree-component"
                             :on-command "scene-tree-command"
                             :on-lock "scene-tree-lock"}))
    (if (= into s.ui)
        (set s.ui.tree-rect (tree-rect f))
        (set into.rect (tree-rect f)))))

(fn build-resting-tree [f entry]
  "Der Szenenbaum der zuletzt offenen Szene, ohne die Szene aufzustellen. Ein Material- oder Umgebungsreiter
  besitzt Mitte und Inspektor; links bleibt der Baum sichtbar und nimmt Klicks an. Die Korrektur betrifft nur den
  Inhalt des Baums, nicht welche Szene gezeichnet oder aufgestellt wird (hinter der Umgebung
  steht keine Szene)."
  (let [s (state f)
        path (session-lib.path entry)]
    (destroy-ui f)
    (hide-placeholder f :scene-tree)
    (set s.tree-ui {:tree nil :rect nil})
    (set s.tree-doc entry.doc)
    (set s.tree-path path)
    (set s.tree-loaded scene-edit.state.loaded)
    (build-tree f entry s.tree-ui)
    (side.apply f)
    true))

;; Teilung der Ansichten (weiter unten bei place-bar).
(var sync-views nil)

(fn build-ui [f]
  (let [s (state f)
        record (scene-edit.current)
        (bar-area rect) (split-area (area-rect f))]
    (destroy-ui f)
    (engine.set-element-hidden s.background false)
    (place-background f true)
    (hide-placeholder f :view)
    (hide-placeholder f :scene-tree)
    (let [root (ui.build-under [:viewport {:id "view.image" :rect rect}]
                                {:parent (. f.pane-ids :view) :ids f.ids})
          view (canvas-rect f rect)]
      (engine.set-element-pointer root {:hit true :capture true})
      (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4))
      (set s.ui {:viewport root :viewport-rect rect :tree nil :inspector nil :tree-rect nil
                 :bar (let [bar (viewbar.create f {:parent (. f.pane-ids :view) :rect bar-area
                                                    :area [f.width f.height]})]
                        (viewbar.stats-create bar (. f.pane-ids :view) (. f.fonts :body) (metrics.get :font-body))
                        bar)})
      (set s.bar-revision -1)
      ;; Der Zustand der Knöpfe gilt sofort („gewählt“ und „an“ setzen Stil und Rahmen). Ohne diesen ersten
      ;; Durchgang zeigte das Bild direkt nach F5 bis zum nächsten Schritt die ungestylten Knöpfe und wiche damit vom
      ;; Bild vor dem Neuladen ab.
      (viewbar.refresh (. s.ui :bar) (context f))
      (set s.bar-revision f.revision)
      ;; Pfadleiste, wenn der Pfad isoliert ist (sonst nichts).
      (let [(_ _ path-area) (split-area (area-rect f))]
        (set s.ui.path (iso-ui.place nil (. f.pane-ids :view) (or path-area [0 0 0 0]) record (. f.fonts :body)))))
    (build-tree f record)
    (scene-edit.apply-camera record)
    (sync-views f)
    (update-inspector f record.selected)
    (configure f)
    (scene-edit.set-outline s.show-outline)
    (set s.loaded scene-edit.state.loaded)
    ;; Wird die Szene hinter einem Skript- oder Textreiter aufgebaut (der ruhende Baum),
    ;; bleibt ihr 3D-Bild samt Werkzeugleiste sonst sichtbar über dem Text — der geänderte Zustand rief place nicht.
    ;; Hier dieselbe Ruhe wie im Zweig von place (ohne Werkzeugleiste, ohne Bild, Fläche deckend).
    (set s.shown (and (scene-shown? f) (not (and f.dock f.dock.active))))
    (when (not s.shown)
      (engine.set-viewport 0 0 0 0)
      (when (engine.element? s.ui.viewport) (engine.set-element-hidden s.ui.viewport true))
      (set s.ui.viewport-rect nil)
      (when s.ui.bar
        (viewbar.hide s.ui.bar (. f.pane-ids :view))
        (viewbar.close-popover s.ui.bar)
        (viewbar.stats-step s.ui.bar false))
      (place-background f false)
      (when record
        (gizmo.hide!)
        (when (and record.highlight (engine.alive? record.highlight))
          (engine.set-entity-highlight record.highlight 0)))
      (set s.view-resting true))
    true))

(fn rebuild-panes [f key]
  "Teilerlage oder Fenstergröße haben sich geändert: Baum und Inspektor neu bauen (Auswahl bleibt)."
  (let [s (state f) record (scene-edit.current)]
    (when (and s.ui record)
      ;; Umlegen statt Neubau: Eine reine Flächenänderung legt den Baum um;
      ;; Zeilen, Aufklappung und Auswahl bleiben. Neu gebaut wird nur, wenn es den Baum nicht mehr gibt.
      (if (and s.ui.tree (. s.ui.tree :tree) (. s.ui.tree :tree :view)
               (engine.element? (. s.ui.tree :tree :view :root)))
          (let [rect (tree-rect f)]
            (if (same-rect? rect s.ui.tree-rect)
                ;; Ein anderer Teiler wurde gezogen: Die Fläche des Baums bleibt. Das meldet der Baum seiner
                ;; Datenansicht, damit sie im nächsten Schritt keine Rechteckabfrage braucht (Ursache 2).
                (scene-tree.mark-laid s.ui.tree)
                (do (scene-tree.set-rect s.ui.tree rect)
                    (set s.ui.tree-rect rect))))
          (do
            (build-tree f record)
            (when key (scene-tree.set-selected s.ui.tree key))))
      (when (and s.ui.inspector (not (same-rect? (inspector-rect f) (. s.ui.inspector :rect))))
        (update-inspector f key)))))

(fn floating-of [f]
  "Eintrag des als Fenster gelösten aktiven Szenendokuments oder nil."
  (let [s (state f)]
    (and s.path f.dock f.dock.floating (. f.dock.floating s.path))))

(fn tool-tab? [f]
  "Ob ein Werkzeugreiter im Reiterband der Mitte gewählt ist."
  (and f.dock f.dock.active true))

(fn show-viewport [f rect]
  "Setzt das 3D-Rechteck (Element und Engine) auf dieses Rechteck in dp."
  (let [s (state f)]
    (when (engine.element? s.ui.viewport)
      (engine.set-element-rect s.ui.viewport (. rect 1) (. rect 2) (. rect 3) (. rect 4))
      (engine.set-element-hidden s.ui.viewport false)
      (let [view (canvas-rect f rect)]
        (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4))))))

;;; Ansichten der Szene (3D, oben, vorn, seitlich einzeln oder vier) über editor_views; die
;;; Kameras je Platz und Wurzel hält scene_edit. Ohne Wahl (:single) bleibt es bei einem Rechteck und nichts wird gebaut.

(local VIEW-LABELS [:app.scene.view.3d :app.scene.view.top :app.scene.view.front :app.scene.view.side])

(fn views-off [f]
  "Nimmt die Teile über dem Bild weg und schaltet die Plätze 2 bis 4 ab (Einzelbild, Verlassen, Ausblenden)."
  (let [s (state f)]
    (when (and s.ui s.ui.views)
      (split.destroy s.ui.views f.ids "scene.view")
      (set s.ui.views nil))
    (when s.views-mode
      (split.switch-off-extra)
      (set s.views-mode nil))))

(set sync-views (fn [f]
  "Rechtecke der Plätze, Beschriftungen und Knopf nach der Teilung des Datensatzes (scene_edit.view-mode). Bleibt die
  Teilung, wird nur umgelegt. Ohne Wahl tut es nichts, außer eine vorige Teilung zurückzunehmen."
  (let [s (state f) record (scene-edit.current)
        mode (if record (scene-edit.view-mode record) :single)
        rect (and s.ui s.ui.viewport-rect)]
    (if (or (not rect) (not (engine.element? s.ui.viewport)) (= mode :single))
        (when s.views-mode
          (views-off f)
          ;; Platz 1 bekommt das ganze Bild zurück.
          (when rect (let [view (canvas-rect f rect)]
                       (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4))))
          (when record (scene-edit.apply-camera record)))
        (let [quad (= mode :quad)]
          (when (not (and s.ui.views (= s.ui.views.mode mode)))
            (when s.ui.views (split.destroy s.ui.views f.ids "scene.view"))
            (set s.ui.views (split.build {:parent (engine.element-parent s.ui.viewport) :ids f.ids
                                          :prefix "scene.view" :area rect :quad quad
                                          :labels (icollect [_ key (ipairs VIEW-LABELS)] (t key))
                                          :button-text (t (if quad :app.scene.view.button_single
                                                              :app.scene.view_button_3d))
                                          :on-click "scene-views" :mode mode})))
          (let [rects (split.place s.ui.views rect quad)]
            (each [place r (ipairs rects)]
              (let [view (canvas-rect f r)]
                (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4) place)))
            (when (not quad) (split.switch-off-extra)))
          (set s.views-mode mode)
          (scene-edit.apply-camera record)))
    mode)))

(fn set-scene-views [f mode]
  "Wählt die Teilung der Szene (je Pfad und Wurzel) und setzt Rechtecke und Kameras."
  (let [record (scene-edit.current)]
    (when record
      (scene-edit.set-view-mode record mode)
      (sync-views f)
      (configure f)
      (set f.revision (+ f.revision 1))
      (scene-edit.view-mode record))))

(fn make-bar [f parent area]
  "Baut Leiste und Statistik der 3D-Ansicht unter parent. Nötig, wenn ein gelöstes Szenenfenster sie beim Andocken
  mitgenommen hat; sonst stehen sie seit build-ui. Der Knopfzustand gilt sofort, sonst
  wiche das Bild nach dem Neuladen bis zum nächsten Schritt ab."
  (let [bar (viewbar.create f {:parent parent :rect area :area [f.width f.height]})]
    (viewbar.stats-create bar parent (. f.fonts :body) (metrics.get :font-body))
    (viewbar.refresh bar (context f))
    (tset (state f) :bar-revision f.revision)
    bar))

(fn place-bar [f area parent]
  "Setzt Leiste und Statistik über dem Bild für die ganze Fläche area (Leiste oben, Bild darunter); liefert das Bild.
  Eine fortgenommene Leiste wird hier neu gebaut, statt mit fehlendem Rechteck zu rechnen."
  (let [s (state f)
        (bar-area view path-area) (split-area area)]
    (when s.ui
      (when (or (not s.ui.bar) (not (viewbar.alive? s.ui.bar)))
        (set s.ui.bar (make-bar f parent bar-area))
        (set s.bar-revision -1))
      (viewbar.place s.ui.bar bar-area parent)
      (viewbar.stats-place s.ui.bar view))
    ;; Pfadleiste des Isoliermodus (ohne ihn keine).
    (when s.ui
      (set s.ui.path (iso-ui.place s.ui.path parent (or path-area [0 0 0 0]) (scene-edit.current) (. f.fonts :body))))
    view))

(fn place [f]
  "Setzt das Ansichtsfenster und (bei geänderter Fläche) Baum und Inspektor neu. Die Hintergrundfläche folgt der
  Fläche auch ohne aufgestellte Szene; sonst bliebe sie nach einem Größenwechsel auf ihrem alten Rechteck.
  Ist der Ansichtsbereich ausgeblendet, zeichnet kein Rechteck; beim Einblenden setzt place neu.
  Ein gelöstes Szenenfenster trägt das eine aktive 3D-Rechteck; bei gewähltem Werkzeugreiter ruht es."
  (let [s (state f)
        floating (floating-of f)
        hidden-view (and f.settings f.settings.panes (= false (. f.settings.panes :view)))]
    ;; Der ruhende Baum (Material- und Umgebungsreiter vorn) folgt der Fläche wie der Baum der aufgestellten
    ;; Szene; er hat kein 3D-Bild und keinen Inspektor.
    (when (and s.tree-ui s.tree-ui.tree)
      (let [rect (tree-rect f)]
        (if (same-rect? rect s.tree-ui.rect)
            (scene-tree.mark-laid s.tree-ui.tree)
            (do (scene-tree.set-rect s.tree-ui.tree rect) (set s.tree-ui.rect rect)))))
    (if (and floating s.ui (engine.element? s.ui.viewport))
        (do
          ;; Der Inhalt des Fensters ist der einzige lebende Rahmen. Die Fläche der Mitte deckt alles außer dem
          ;; 3D-Rechteck im Fenster: Bliebe dort etwas frei, stünde das Bild des vorigen Bildes.
          (when (not= (engine.element-parent s.ui.viewport) floating.window.content)
            (engine.set-element-parent s.ui.viewport floating.window.content))
          ;; Bildkästen vor der Leiste anlegen, damit Leiste, Beschriftungen und der Trenner darüber liegen.
          (let [(_ view _) (split-area floating.rect)]
            (place-window-images f floating view))
          (let [view (place-bar f floating.rect floating.window.content)]
            (set s.ui.viewport-rect view)
            (show-viewport f view)
            (place-strips f view))
          (sync-views f)
          ;; Die Teilung kann die Plätze geändert haben; die Bildkästen folgen ihr.
          (let [(_ view _) (split-area floating.rect)]
            (place-window-images f floating view))
          (let [record (scene-edit.current)]
            (when record (rebuild-panes f record.selected)))
          true)
        (if (or (tool-tab? f) hidden-view (not (scene-shown? f)))
            (do (remove-window-images f)
                (engine.set-viewport 0 0 0 0)
                (views-off f)
                (when (and s.ui (engine.element? s.ui.viewport))
                  (engine.set-element-hidden s.ui.viewport true))
                (when s.ui (set s.ui.viewport-rect nil)
                  (when s.ui.bar
                    ;; Zurück in die Fläche der Mitte: Ein gelöstes Szenenfenster nähme Leiste und Statistik beim
                    ;; Andocken sonst mit.
                    (viewbar.hide s.ui.bar (. f.pane-ids :view))
                    (viewbar.close-popover s.ui.bar)
                    (viewbar.stats-step s.ui.bar false)))
                ;; Ruht die Szene hinter einem Skript- oder Textreiter, zeichnen weder Griff noch Umriss über
                ;; dem fremden Dokument; Baum und Inspektor bleiben.
                ;; Die Fläche deckt den ganzen Bereich: Ohne Rechteck zeichnet die Engine die Szene ins ganze
                ;; Fenster, und durch Lücken zwischen den Teilen des Skripteditors schiene sie sonst durch.
                (place-background f false)
                (let [record (scene-edit.current)]
                  (when record
                    (gizmo.hide!)
                    (when (and record.highlight (engine.alive? record.highlight))
                      (engine.set-entity-highlight record.highlight 0))
                    (set s.view-resting true)))
                ;; Auch ohne sichtbares 3D-Bild (Skriptreiter vorn) folgen Baum und Inspektor der neuen Fläche, bei
                ;; Größenwechsel und Teilerzug.
                (let [record (scene-edit.current)]
                  (when (and record s.ui) (rebuild-panes f record.selected)))
                false)
            (do
              (remove-window-images f)
              (place-background f (not= nil (scene-edit.current)))
              (when s.view-resting
                (set s.view-resting false)
                (let [record (scene-edit.current)]
                  (when record (scene-edit.refresh-targets record))))
              (when s.ui
                (let [rect (place-bar f (area-rect f) (. f.pane-ids :view))]
                  (when (not (same-rect? rect s.ui.viewport-rect))
                    (set s.ui.viewport-rect rect)
                    (if (engine.element? s.ui.viewport)
                        (do (when (not= (engine.element-parent s.ui.viewport) (. f.pane-ids :view))
                              (engine.set-element-parent s.ui.viewport (. f.pane-ids :view)))
                            (show-viewport f rect))
                        (let [view (canvas-rect f rect)]
                          (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4))))))
                (sync-views f)
                (let [record (scene-edit.current)]
                  (when record (rebuild-panes f record.selected))))
              true)))))

;;; Auswahl

(set choose-key
     (fn [f key]
       "Auswahl aus Baum oder Ansicht: gemeinsame Auswahl, Hervorheben, Griff und Inspektor. Eine Klangvorschau endet
       mit dem Wechsel. Steht keine Szene (Material- oder Umgebungsreiter vorn), wählt der Baum nur die gemeinsame
       Auswahl; sie gilt nach dem Aufstellen weiter."
       (let [s (state f) record (scene-edit.current)]
         (if record
             (when (not s.choosing)
               (audio-ui.preview-stop nil nil)
               (if (and (= (type key) :string) (scene-edit.entity-alive? record key))
                   (do
                     (panes.set-selection (.. record.path "#" key))
                     (scene-edit.select-key record key)
                     (update-inspector f key)
                     (sync-tree f)
                     (set f.revision (+ f.revision 1))
                     key)
                   (do
                     (panes.set-selection nil)
                     (scene-edit.select-key record nil)
                     (update-inspector f nil)
                     (set f.revision (+ f.revision 1))
                     nil)))
             (when (and (not s.choosing) (= (type key) :string) s.tree-path)
               (panes.set-selection (.. s.tree-path "#" key))
               (set f.revision (+ f.revision 1))
               key)))))

(set choose-component
     (fn [f key component source?]
       "Komponentenwahl (Baummenü, Inspektorüberschrift, Quelltextsymbol): Auswahl als Pfad mit Komponente. source?
       meldet die Definition an den Skripteditor, sonst nur die Gliederung ans Ansichtsregister."
       (let [record (scene-edit.current)]
         (when (and record key component)
           (scene-edit.select-key record key)
           (panes.set-selection (scene-edit.component-path record key component))
           (update-inspector f key)
           (sync-tree f)
           (set f.revision (+ f.revision 1))
           (let [name (if source? "component-source-open" "scene-component-show")
                 callback (. callbacks name)]
             (when callback (callback record.path key component)))
           component))))

;;; Kontextmenü und Griffe

(local VIEWS [["view.front" :app.scene.cmd_view_front 0 0 :kp-1] ["view.back" :app.scene.cmd_view_back 180 0 :kp-1]
              ["view.right" :app.scene.cmd_view_right 90 0 :kp-3] ["view.left" :app.scene.cmd_view_left -90 0 :kp-3]
              ["view.top" :app.scene.cmd_view_top 0 89.5 :kp-7] ["view.bottom" :app.scene.cmd_view_bottom 0 -89.5 :kp-7]])

;; „Vorlage öffnen“ und „Szene öffnen“ stehen im Kontextmenü der Ansicht wie im Menü „Szene“; ohne Auswahl
;; oder ohne passende Datei sind sie gesperrt (commands.enabled?).
(local scene-menu ["scene.isolate" "scene.open-prefab" "scene.open-scene" "scene.as-prefab" "scene.new" "scene.new-child"
                   "scene.reflection-probe"
                   "scene.duplicate" "scene.delete"
                   "scene.add-component" "scene.remove-component" "scene.unparent"
                   "scene.to-parent"])

(fn menu-items [f]
  (let [ctx (context f) items []]
    (each [_ id (ipairs scene-menu)]
      (let [entry (commands.find id)]
        (when entry
          (table.insert items {:id id :label entry.label
                               :enabled (not= false (commands.enabled? id ctx))}))))
    items))

(fn open-context [f]
  (let [s (state f)
        (mx my) (pointer-units.pointer-in-units)]
    (set s.context-step (engine.raw.engine_step_number))
    (menus.context {:point [mx my] :items (menu-items f)
                    :area [f.width f.height]
                    :font (. f.fonts :body) :size (metrics.get :font-body) :on-action "scene-context"
                    ;; Auswahlband unter den Zeilen statt darüber.
                    :band-under true})))

(fn gizmo-step [f record]
  (let [s (state f) entry (scene-entry f)]
    (when entry
      (when (and (not (gizmo.dragging?)) (> (engine.gizmo-hover) 0) (engine.mouse-pressed? :left))
        (session-lib.begin-group f.session entry (t :app.scene.group_drag))
        (set s.group entry))
      (let [dragging (gizmo.step!)]
        (when (and (not dragging) s.group)
          (if (= (type entry.doc.group) :table)
              (session-lib.end-group f.session entry)
              (session-lib.cancel-group f.session entry))
          (set s.group nil)
          (set s.at entry.doc.at)
          (scene-edit.refresh-targets record)
          (set f.revision (+ f.revision 1)))))))

;;; Befehle und Kürzel

(fn snap-steps [f]
  "Schrittweiten des Einrastens aus den Editor-Einstellungen (Verschieben m, Drehen Grad, Skalieren Faktor)."
  (let [editor (and f.settings f.settings.editor)]
    (values (or (and editor editor.snap-move) 0.5) (or (and editor editor.snap-rotate) 15)
            (or (and editor editor.snap-scale) 0.1))))

(fn set-view [f yaw pitch record]
  "Stellt die Kamera auf eine Achse (Ansichten Vorne bis Unten): Blickziel und Abstand bleiben, das Auge steht auf der
  Achse. Die Ansicht bleibt perspektivisch; die Neigung endet vor dem Pol wie beim Kreisen. record: die Kamera einer
  anderen Ansicht (Modellreiter), sonst die der Szene."
  (let [record (or record (scene-edit.current))]
    (when record
      (let [e record.camera.eye t record.camera.target
            dx (- (. e 1) (. t 1)) dy (- (. e 2) (. t 2)) dz (- (. e 3) (. t 3))
            distance (math.max (or record.min-distance 1) (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
            yaw (math.rad yaw) pitch (math.rad pitch)
            cp (math.cos pitch)]
        (cam.apply-eye record (+ (. t 1) (* distance (math.sin yaw) cp)) (+ (. t 2) (* distance (math.sin pitch)))
                   (+ (. t 3) (* distance (math.cos yaw) cp)))
        true))))

(fn fit-all [f]
  "Passt die Kamera auf alle Knoten der Szene ein: Blickziel Mitte der Lagen, Abstand aus der Ausdehnung."
  (let [record (scene-edit.current)]
    (if (not (and record record.instance))
        (do (message (t :app.scene.fit_no_scene)) false)
        (do
          (var count 0) (var sx 0) (var sy 0) (var sz 0)
          (var lo-x math.huge) (var hi-x (- math.huge)) (var lo-y math.huge) (var hi-y (- math.huge))
          (var lo-z math.huge) (var hi-z (- math.huge))
          (each [key _ (pairs record.instance.by-id)]
            (let [(wx wy wz) (if (scene-edit.outside? record key) nil (scene-edit.key-position record key))
                  (x y z) (if wx (scene-edit.to-root record wx wy wz) (values nil nil nil))]
              (when x
                (set count (+ count 1))
                (set lo-x (math.min lo-x x)) (set hi-x (math.max hi-x x))
                (set lo-y (math.min lo-y y)) (set hi-y (math.max hi-y y))
                (set lo-z (math.min lo-z z)) (set hi-z (math.max hi-z z)))))
          (if (= count 0)
              (do (message (t :app.scene.fit_empty)) false)
              (let [cx (/ (+ lo-x hi-x) 2) cy (/ (+ lo-y hi-y) 2) cz (/ (+ lo-z hi-z) 2)
                    radius (math.max 1 (* 0.5 (math.sqrt (+ (^ (- hi-x lo-x) 2) (^ (- hi-y lo-y) 2) (^ (- hi-z lo-z) 2)))))
                    distance (math.min nav-ui.ORBIT-FAR (math.max nav-ui.FOCUS-NEAR (* nav-ui.FOCUS-MARGIN (+ radius 1))))
                    (fx fy fz) (cam.forward-of record)]
                (cam.apply-target record cx cy cz)
                (cam.apply-eye record (- cx (* fx distance)) (- cy (* fy distance)) (- cz (* fz distance)))
                (message (t :app.scene.fit_done))
                true))))))

(fn bump [f] (set f.revision (+ f.revision 1)))

(fn view-spec [id]
  (var found nil)
  (each [_ view (ipairs VIEWS) &until found] (when (= (. view 1) id) (set found view)))
  found)

(fn register-commands []
  ((. (require :editor_scene_clipboard) :register-commands))
  (commands.register {:id "scene.new" :label (t :app.scene.cmd_new) :group (t :app.scene.group_scene) :callback "command" :order 1
                      :enabled (fn [ctx] (and ctx.scene true))})
  (commands.register {:id "scene.new-child" :label (t :app.scene.cmd_new_child) :group (t :app.scene.group_scene) :callback "command"
                      :order 1.5 :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  ;; „Reflexionsprobe“ legt Entity und Komponente in einem Dokumentschritt an (Rückgängig nimmt beides).
  (commands.register {:id "scene.reflection-probe" :label (t :app.scene.cmd_reflection_probe)
                      :group (t :app.scene.group_scene) :callback "command" :order 1.7
                      :enabled (fn [ctx] (and ctx.scene true))})
  (commands.register {:id "scene.duplicate" :label (t :app.scene.cmd_duplicate) :group (t :app.scene.group_scene) :callback "command" :order 2
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  (commands.register {:id "scene.delete" :label (t :app.scene.cmd_delete) :group (t :app.scene.group_scene) :callback "command" :order 3
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  (commands.register {:id "scene.unparent" :label (t :app.scene.cmd_unparent) :group (t :app.scene.group_scene) :callback "command"
                      :order 3.2 :enabled (fn [ctx] (and ctx.scene ctx.scene-parent true))})
  (commands.register {:id "scene.to-parent" :label (t :app.scene.cmd_to_parent) :group (t :app.scene.group_scene) :callback "command"
                      :order 3.4 :enabled (fn [ctx] (and ctx.scene ctx.scene-parent true))})
  ;; Isoliermodus (Kürzel I als Einzeltaste der Szene, Escape führt nach Zug und Auswahl eine Ebene hinaus).
  (commands.register {:id "scene.isolate" :label (t :app.scene.cmd_isolate) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.6 :enabled (fn [ctx] (and ctx.scene ctx.scene-isolatable true))})
  (commands.register {:id "scene.isolate-leave" :label (t :app.scene.cmd_isolate_leave) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.7 :enabled (fn [ctx] (and ctx.scene ctx.scene-isolated true))})
  (commands.register {:id "scene.isolate-context" :label (t :app.scene.cmd_isolate_context) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.8 :enabled (fn [ctx] (and ctx.scene ctx.scene-isolated true))
                      :checked (fn [ctx] (= ctx.scene-context :visible))})
  ;; Dateien öffnen — die eingebettete Szene (Komponente scene) oder die Vorlage eines Exemplars als eigener Reiter.
  (commands.register {:id "scene.open-scene" :label (t :app.scene.cmd_open_scene) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.85
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-embedded true))})
  (commands.register {:id "scene.open-prefab" :label (t :app.scene.cmd_open_prefab) :group (t :app.scene.group_scene)
                      :callback "command" :order 3.9
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-prefab true))})
  (commands.register {:id "scene.add-component" :label (t :app.scene.cmd_add_component) :group (t :app.scene.group_scene)
                      :callback "command" :order 5
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  (commands.register {:id "scene.remove-component" :label (t :app.scene.cmd_remove_component) :group (t :app.scene.group_scene)
                      :callback "command" :order 6
                      :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  ;; „Licht backen“ (Menü Szene): ein kopfloser Lauf backt die Würfel der Reflexionsproben der Szene. Ausgegraut,
  ;; solange ein Auftrag läuft (ein Platz je Prozess) und im gepackten Editor (--release: keine Aufträge).
  (commands.register {:id "scene.bake-light" :label (t :app.scene.cmd_bake_light) :group (t :app.scene.group_scene)
                      :callback "command" :order 6.5
                      :enabled (fn [ctx] (and ctx.scene-kept (not ctx.job-running) (engine.eval-available?)))})
  (commands.register {:id "scene.focus" :label (t :app.scene.cmd_focus) :group (t :app.scene.group_scene) :callback "command"
                      :order 7 :enabled (fn [ctx] (and ctx.scene ctx.scene-key true))})
  ;; Fliegen, Gehen und Schwerkraft gehören zur Kamera der Szene, nicht zwischen die Bereiche des Menüs
  ;; „Ansicht“. Ein Trenner scheidet sie von den Szenenbefehlen; „Schwerkraft“ nennt im Namen, wann sie gilt.
  ;; Ohne Szene vorn (Modell-, Material-, Umgebungsreiter) gesperrt; sonst schalteten sie die
  ;; unsichtbare Szene dahinter um.
  (commands.register {:id "view.fly" :label (t :app.scene.cmd_fly) :group (t :app.scene.group_scene) :callback "command" :order 9
                      :enabled (fn [ctx] (and ctx.scene true))
                      :checked (fn [ctx] (= ctx.scene-nav :fly))})
  (commands.register {:id "view.walk" :label (t :app.scene.cmd_walk) :group (t :app.scene.group_scene) :callback "command" :order 10
                      ;; Der Geher fällt in Weltschwerkraft; im gedrehten Raum der Wurzel gibt es kein Gehen.
                      :enabled (fn [ctx] (and ctx.scene (not ctx.scene-isolated)))
                      :checked (fn [ctx] (= ctx.scene-nav :walk))})
  (commands.register {:id "view.gravity" :label (t :app.scene.cmd_gravity) :group (t :app.scene.group_scene) :callback "command"
                      :order 11 :enabled (fn [ctx] (and ctx.scene (= ctx.scene-nav :walk)))
                      :checked (fn [ctx] (= ctx.scene-gravity true))})
  (commands.register {:id "view.orbit" :label (t :app.scene.cmd_orbit) :group (t :app.scene.group_scene) :callback "command" :order 8.9
                      :enabled (fn [ctx] (and ctx.scene true))
                      :checked (fn [ctx] (= ctx.scene-nav :orbit))})
  (commands.register {:id "view.fit-all" :label (t :app.scene.cmd_fit_all) :group (t :app.scene.group_scene) :callback "command"
                      :order 7.5 :enabled (fn [ctx] (and ctx.scene true))})
  (each [index view (ipairs VIEWS)]
    (commands.register {:id (. view 1) :label (t (. view 2)) :group (t :app.scene.group_scene) :callback "command"
                        :order (+ 12 (* 0.1 index)) :enabled (fn [ctx] (and ctx.scene true))}))
  ;; Ansichten der Szene (je Pfad und Wurzel): vier (V, Knopf), oder ein Rechteck in 3D,
  ;; oben, vorn oder seitlich (orthografisch, im Isoliermodus in den Achsen der Wurzel).
  (commands.register {:id "view.quad" :label (t :app.scene.cmd_view_quad) :group (t :app.scene.group_view)
                      :callback "command" :order 85 :enabled (fn [ctx] (and ctx.scene true))
                      :checked (fn [ctx] (= ctx.scene-views :quad))})
  (each [i [id label mode] (ipairs [["view.3d" :app.scene.cmd_view_3d :single]
                                   ["view.ortho-top" :app.scene.cmd_view_ortho_top :top]
                                   ["view.ortho-front" :app.scene.cmd_view_ortho_front :front]
                                   ["view.ortho-side" :app.scene.cmd_view_ortho_side :side]])]
    (commands.register {:id id :label (t label) :group (t :app.scene.group_view) :callback "command"
                        :order (+ 85 (* 0.1 i)) :enabled (fn [ctx] (and ctx.scene true))
                        :checked (fn [ctx] (= ctx.scene-views mode))}))
  (commands.register {:id "view.raster" :label (t :app.scene.cmd_grid) :group (t :app.scene.group_view) :callback "command" :order 90
                      :enabled (fn [ctx] (and ctx.scene true))
                      :checked (fn [ctx] (= ctx.scene-grid true))})
  (commands.register {:id "view.gizmo" :label (t :app.scene.cmd_gizmo) :group (t :app.scene.group_view) :callback "command" :order 91
                      :enabled (fn [ctx] (and ctx.scene true)) :checked (fn [ctx] (= ctx.scene-gizmo true))})
  (commands.register {:id "view.selection-outline" :label (t :app.scene.cmd_outline) :group (t :app.scene.group_view) :callback "command"
                      :order 92 :enabled (fn [ctx] (and ctx.scene true)) :checked (fn [ctx] (= ctx.scene-outline true))})
  (commands.register {:id "view.stats" :label (t :app.scene.cmd_stats) :group (t :app.scene.group_view) :callback "command" :order 93
                      :enabled (fn [ctx] (and ctx.scene true)) :checked (fn [ctx] (= ctx.scene-stats true))})
  (commands.register {:id "tool.select" :label (t :app.scene.cmd_select) :group (t :app.scene.group_tool) :callback "command"
                      :order 0 :checked (fn [ctx] (= ctx.scene-mode :select))})
  (commands.register {:id "tool.move" :label (t :app.scene.cmd_move) :group (t :app.scene.group_tool) :callback "command"
                      :order 1 :checked (fn [ctx] (= ctx.scene-mode :translate))})
  (commands.register {:id "tool.rotate" :label (t :app.scene.cmd_rotate) :group (t :app.scene.group_tool) :callback "command" :order 2
                      :checked (fn [ctx] (= ctx.scene-mode :rotate))})
  (commands.register {:id "tool.scale" :label (t :app.scene.cmd_scale) :group (t :app.scene.group_tool) :callback "command" :order 3
                      :checked (fn [ctx] (= ctx.scene-mode :scale))})
  (commands.register {:id "tool.snap" :label (t :app.scene.cmd_snap) :group (t :app.scene.group_tool) :callback "command" :order 5
                      :checked (fn [ctx] (= ctx.scene-snap true))})
  (commands.register {:id "tool.local" :label (t :app.scene.cmd_local) :group (t :app.scene.group_tool) :callback "command" :order 6
                      :checked (fn [ctx] (= ctx.scene-space :local))})
  (commands.register {:id "tool.root" :label (t :app.scene.cmd_root_space) :group (t :app.scene.group_tool) :callback "command"
                      :order 6.5 :enabled (fn [ctx] (and ctx.scene-isolated true))
                      :checked (fn [ctx] (= ctx.scene-space :root))}))

(set configure
     (fn [f]
       (let [s (state f)]
         (let [(move angle scale) (snap-steps f)
               record (scene-edit.current)
               pointer-tool (= s.mode :select)]
           ;; Auswählen (Q) braucht keinen Griff; „Griffe“ aus dem Menü Anzeigen versteckt ihn auch bei den anderen.
           (gizmo.configure {:mode (if pointer-tool :translate s.mode) :space s.space :size 96
                             ;; Raum „Wurzel“ nimmt die Achsen der isolierten Wurzel (Spalten ihrer Drehung).
                             :axes (let [m (and record (= s.space :root) record.iso-frame)]
                                     (if m [(. m 1) (. m 2) (. m 3) (. m 4) (. m 5) (. m 6) (. m 7) (. m 8) (. m 9)]
                                         false))
                             :viewport (and s.ui s.ui.viewport) :snap [s.snap move angle scale]
                             :hidden (or pointer-tool (not s.show-gizmo))})))))

(fn probe-target [record parent]
  "Wo „Reflexionsprobe“ die Probe anlegt: das Ziel der Ansicht, die das Rechteck zeigt (eine einzelne
  ortho-Ansicht hat ihr eigenes, verschobenes Ziel), über den Raum der Wurzel (Isoliermodus) in die Welt und dann in
  den Raum der Eltern, wenn die Probe Kind wird (die Datei nennt die lokale Lage)."
  (let [direction (scene-edit.view-direction record 1)
        view (if (> direction 1) (scene-edit.ortho-camera record direction) record.camera)
        given (or (and view view.target) [0 0 0])
        (wx wy wz) (scene-edit.from-root record (. given 1) (. given 2) (. given 3))
        m (and parent (scene-edit.world-of record parent))]
    (if (not m)
        [wx wy wz]
        (let [sn (require :scene_nodes)
              n (sn.inverse m)
              tidy (fn [v] (let [r (/ (math.floor (+ (* v 1e6) 0.5)) 1e6)] (if (= r 0) 0 r)))]
          [(tidy (+ (. n 10) (* (. n 1) wx) (* (. n 4) wy) (* (. n 7) wz)))
           (tidy (+ (. n 11) (* (. n 2) wx) (* (. n 5) wy) (* (. n 8) wz)))
           (tidy (+ (. n 12) (* (. n 3) wx) (* (. n 6) wy) (* (. n 9) wz)))]))))

(fn handle-command [f id]
  "Führt die Befehle dieses Blocks aus; true, wenn der Befehl hierher gehört."
  (let [s (state f) record (scene-edit.current) entry (scene-entry f) session f.session]
    (if
      ;; Kopieren, Ausschneiden, Einfügen, Kennung kopieren, Schieben, F2 (eigene Datei).
      ((. (require :editor_scene_clipboard) :owns?) id)
      ((. (require :editor_scene_clipboard) :handle)
       f id {:state s : record : entry : session :choose-key choose-key :message message :noted noted})
      (= id "scene.new")
      (do (if (not record)
              (message (t :app.scene.msg_no_scene))
              (let [(key reason) (scene-edit.add-entity session entry record record.selected
                                                        ;; Im Isoliermodus Kind der Auswahl (im Teilbaum) oder der Wurzel.
                                                        (and (scene-edit.isolated? record)
                                                             (or record.selected record.iso-root)))]
                (if key (do (choose-key f key) (message (t :app.scene.msg_new {:key (model.block-name record.doc.data key)})))
                    (message (t :app.scene.not_created {:reason (tostring reason)})))))
          (noted s entry)
          true)
      (= id "scene.new-child")
      (do (if (not (and record record.selected))
              (message (t :app.scene.msg_no_selection))
              (let [(key reason) (scene-edit.add-entity session entry record record.selected record.selected)]
                (if key (do (choose-key f key) (message (t :app.scene.msg_new_child {:key (model.block-name record.doc.data key)})))
                    (message (t :app.scene.not_created {:reason (tostring reason)})))))
          (noted s entry)
          true)
      (= id "scene.reflection-probe")
      (do (if (not record)
              (message (t :app.scene.msg_no_scene))
              (let [;; Im Isoliermodus Kind der Auswahl (im Teilbaum) oder der Wurzel, wie „Neue Entity“.
                    inside (and (scene-edit.isolated? record) (or record.selected record.iso-root))
                    target (probe-target record inside)
                    (key reason) (scene-edit.add-entity session entry record record.selected inside
                                                        [{:name :reflection-probe}]
                                                        {:name (t :app.scene.cmd_reflection_probe) :position target})]
                (if key
                    (do (choose-key f key)
                        (message (t :app.scene.msg_new {:key (model.block-name record.doc.data key)})))
                    (message (t :app.scene.not_created {:reason (tostring reason)})))))
          (noted s entry)
          true)
      (or (= id "scene.unparent") (= id "scene.to-parent"))
      (do (if (not (and record record.selected s.ui s.ui.tree))
              (message (t :app.scene.msg_no_selection))
              (let [(units reason) (if (= id "scene.unparent")
                                       (scene-tree.reparent s.ui.tree record.selected nil)
                                       (scene-tree.reset-to-parent s.ui.tree record.selected))]
                (message (if units
                             (if (= id "scene.unparent") (t :app.scene.msg_unparented)
                                 (t :app.scene.msg_reset_parent))
                             (t :app.scene.not_changed {:reason (tostring reason)})))))
          true)
      (= id "scene.duplicate")
      (do (if (not record)
              (message (t :app.scene.msg_no_scene))
              (let [(key reason) (scene-edit.duplicate session entry record)]
                (if key (do (choose-key f key) (message (t :app.scene.msg_duplicated {:key (model.block-name record.doc.data key)})))
                    (message (t :app.scene.msg_not_duplicated {:reason (tostring reason)})))))
          (noted s entry)
          true)
      (= id "scene.delete")
      (do (if (not record)
              (message (t :app.scene.msg_no_scene))
              (let [name (and record.selected (or (model.block-name record.doc.data record.selected) record.selected))
                    (ok reason) (scene-edit.delete session entry record)]
                (if ok (do (choose-key f nil)
                           (message (if (> (length reason) 0)
                                        (t :app.scene.msg_deleted_refs {:name name :refs (scene-edit.referrers-text reason)})
                                        (t :app.scene.msg_deleted {:name name}))))
                    (message (t :app.scene.msg_not_deleted {:reason (tostring reason)})))))
          (noted s entry)
          true)
      (= id "scene.add-component")
      (do (if (and record record.selected)
              (components-ui.open-add-component f)
              (message (t :app.scene.msg_no_selection)))
          true)
      (= id "scene.remove-component")
      (do (if (and record record.selected)
              (components-ui.open-component-menu f (components-ui.remove-component-items record) "scene-component-remove")
              (message (t :app.scene.msg_no_selection)))
          true)
      ;; Die Würfel der Reflexionsproben der offenen Szene backen (der Knopf im Inspektor nimmt denselben Weg).
      ;; Eine laufende Zeitleisten-Vorschau wird vorher hergestellt (gebacken wird der Dateistand).
      (= id "scene.bake-light")
      (do (probe-ui.run f (and record record.selected)) true)
      (= id "scene.isolate")
      (do (if (not (and record record.selected))
              (message (t :app.scene.msg_no_selection))
              (let [(key reason) (scene-edit.isolate record record.selected)]
                (if key
                    (do (when (= s.nav :walk) (nav-ui.set-nav f :orbit))
                        (message (t :app.scene.msg_isolated {:name key})))
                    (message (t :app.scene.not_isolated {:reason (tostring reason)})))))
          true)
      (= id "scene.isolate-leave")
      (do (when record (scene-edit.leave record)) true)
      (= id "scene.isolate-context")
      (do (when record
            (let [level (scene-edit.set-context record (if (= (scene-edit.context-level record) :visible) :off :visible))]
              (message (if (= level :visible) (t :app.scene.msg_context_visible) (t :app.scene.msg_context_off)))))
          true)
      ;; „Szene öffnen“ (eingebettete Szene) und „Vorlage öffnen“ (Exemplar einer Vorlage) als eigener Reiter.
      (or (= id "scene.open-scene") (= id "scene.open-prefab"))
      (do (if (not (and record record.selected))
              (message (t :app.scene.msg_no_selection))
              (let [path (if (= id "scene.open-scene")
                             (files-ui.scene-path-of record record.selected)
                             (files-ui.prefab-path-of record record.selected))]
                (if path
                    (files-ui.open-document f path)
                    (message (t :app.scene.no_open_path)))))
          true)
      (= id "tool.root")
      (do (set s.space (if (= s.space :root) :world :root)) (configure f) (bump f)
          (when record (scene-edit.refresh-targets record))
          (message (if (= s.space :root) (t :app.scene.msg_space_root) (t :app.scene.msg_space_world))) true)
      (= id "scene.focus")
      (do (nav-ui.focus-selection f) true)
      ;; Strg+F ohne Skripteditor (edit.find, editor_app_commands.fnl): der Filter des Inspektors.
      (= id "edit.find")
      (do (let [insp (and s.ui s.ui.inspector)]
            (if insp
                (editor-widgets.set-filter-open insp (not (editor-widgets.filter-open? insp)))
                (message (t :app.scene.msg_no_inspector))))
          true)
      (= id "tool.select")
      (do (set s.mode :select) (configure f) (bump f) true)
      (= id "view.orbit")
      (do (nav-ui.set-nav f :orbit) true)
      (= id "view.quad")
      (do (when record
            (when (= s.nav :walk) (nav-ui.set-nav f :orbit))
            (set-scene-views f (if (= (scene-edit.view-mode record) :quad) :single :quad)))
          true)
      (or (= id "view.3d") (= id "view.ortho-top") (= id "view.ortho-front") (= id "view.ortho-side"))
      (do (when record
            (when (and (not= id "view.3d") (= s.nav :walk)) (nav-ui.set-nav f :orbit))
            (set-scene-views f (case id "view.ortho-top" :top "view.ortho-front" :front
                                 "view.ortho-side" :side _ :single)))
          true)
      (= id "view.fit-all")
      (do (fit-all f) true)
      (view-spec id)
      (let [view (view-spec id)]
        (set-view f (. view 3) (. view 4))
        (message (t (. view 2)))
        true)
      (= id "view.raster")
      (do (set s.grid (not s.grid)) (bump f) (message (if s.grid (t :app.scene.msg_grid_on) (t :app.scene.msg_grid_off))) true)
      (= id "view.gizmo")
      (do (set s.show-gizmo (not s.show-gizmo)) (configure f) (bump f)
          (message (if s.show-gizmo (t :app.scene.msg_gizmo_on) (t :app.scene.msg_gizmo_off))) true)
      (= id "view.selection-outline")
      (do (set s.show-outline (not s.show-outline)) (scene-edit.set-outline s.show-outline) (bump f)
          (message (if s.show-outline (t :app.scene.msg_outline_on) (t :app.scene.msg_outline_off))) true)
      (= id "view.stats")
      (do (set s.show-stats (not s.show-stats)) (bump f) true)
      (= id "tool.move")
      (do (set s.mode :translate) (configure f) (set f.revision (+ f.revision 1)) true)
      (= id "tool.rotate")
      (do (set s.mode :rotate) (configure f) (set f.revision (+ f.revision 1)) true)
      (= id "tool.scale")
      (do (set s.mode :scale) (configure f) (set f.revision (+ f.revision 1)) true)
      (= id "tool.snap")
      (do (set s.snap (not s.snap)) (configure f)
          (set f.revision (+ f.revision 1))
          (message (if s.snap (t :app.scene.msg_snap_on) (t :app.scene.msg_snap_off))) true)
      (= id "tool.local")
      (do (set s.space (if (not= s.space :local) :local
                           (and record (scene-edit.isolated? record)) :root :world))
          (configure f)
          (when (and record (scene-edit.isolated? record)) (scene-edit.refresh-targets record))
          (set f.revision (+ f.revision 1))
          (message (if (= s.space :local) (t :app.scene.msg_space_local) (= s.space :root) (t :app.scene.msg_space_root)
                       (t :app.scene.msg_space_world))) true)
      (= id "view.fly")
      (do (nav-ui.toggle-nav f :fly) true)
      (= id "view.walk")
      (do (nav-ui.toggle-nav f :walk) true)
      (= id "view.gravity")
      (do (set s.gravity (not s.gravity))
          (set f.revision (+ f.revision 1))
          (message (if s.gravity (t :app.scene.msg_gravity_on) (t :app.scene.msg_gravity_off))) true)
      false)))

(set context
     (fn [f]
       (let [s (state f) record (scene-edit.current) entry (scene-entry f)]
         {:scene (and entry (scene-shown? f))
          :scene-kept (and entry true)
          ;; Ein Auftrag je Prozess (Export, Neues Projekt, Backen); „Licht backen“ ist dann ausgegraut, auch
          ;; solange ein beendeter Auftrag sein Ergebnis noch nicht abgeholt hat (editor_job_slot).
          :job-running ((. (require :editor_job_slot) :busy?))
          :scene-key (and record record.selected)
          ;; Auswahl mit eigenem Block (Kopieren, Ausschneiden, Schieben, Umbenennen).
          :scene-own (and record record.selected
                          (let [block (. record.doc.data.by-key record.selected)]
                            (and block (not block.node) block.id true)))
          ;; Dieselbe Bedingung wie das Kontextmenü des Baums (scene_transforms.has-parent?).
          :scene-parent (and record (transforms.has-parent? record.doc.data record.selected))
          :scene-isolated (and record (scene-edit.isolated? record))
          :scene-views (and record (scene-edit.view-mode record))
          :scene-isolatable (and record record.selected (not= record.selected record.iso-root)
                                 (not (scene-edit.outside? record record.selected)) true)
          ;; Dateien der Auswahl (eingebettete Szene, Vorlage eines Exemplars).
          :scene-embedded (and record record.selected (files-ui.scene-path-of record record.selected) true)
          :scene-prefab (and record record.selected (files-ui.prefab-path-of record record.selected) true)
          :scene-context (and record (scene-edit.isolated? record) (scene-edit.context-level record))
          :scene-mode (and record s.mode)
          :scene-space (and record s.space)
          :scene-snap (and record s.snap)
          :scene-nav (and record s.nav)
          :scene-gravity (and record s.gravity)
          :scene-grid (and record s.grid) :scene-gizmo (and record s.show-gizmo)
          :scene-outline (and record s.show-outline) :scene-stats (and record s.show-stats)
          :scene-component (when record
                             (let [(_key component) (scene-edit.selection-key record)] component))})))

;;; Aktivieren, Nachziehen, Schritt

(set scene-entry
     (fn [f]
       "Das Szenendokument der Szenenansicht: das aktive, wenn es eine Szene ist; sonst die zuletzt gewählte Szene,
       solange sie geöffnet ist (ein Skript-, Material- oder Umgebungsreiter vorne baut die Szene nicht ab: Der
       Szenenbaum links zeigt die aktive oder zuletzt aktive offene Szene)."
       (let [entry (and f.session (session-lib.active f.session))]
         (if (and entry (= entry.doc.format :scene))
             entry
             ;; Material, Umgebung und Modell belegen nur Mitte und Inspektor; dort verbirgt
             ;; `panes-owned-elsewhere?` die Teile der Szene, ihr Baum bleibt stehen, auch hinter dem Modellreiter
             ;; („Einstellungen“ am Komponentenkopf).
             (let [s (state f)
                   kept (and f.session s.path (session-lib.find-entry f.session s.path))]
               (if (and kept (= kept.doc.format :scene))
                   kept
                   ;; Die gezeigte Szene ist zu: eine andere offene Szene übernimmt (die letzte in der Reiterfolge);
                   ;; ohne offene Szene bleibt nichts stehen.
                   (do
                     (var found nil)
                     (when f.session
                       (each [_ other (ipairs (session-lib.entries f.session))]
                         (when (= other.doc.format :scene) (set found other))))
                     found)))))))

(set scene-shown?
     (fn [f]
       "Ob das aktive Dokument die Szene der Ansicht ist (dann trägt der Ansichtsbereich das 3D-Bild)."
       (let [entry (and f.session (session-lib.active f.session))]
         (and entry (= entry.doc.format :scene) true))))

(fn activate [f path doc]
  ;; Spielkomponenten des Projekts vor dem Lesen der Szene anmelden (editor_scene_script).
  ((. (require :editor_scene_script) :declare-project) f components-ui.project-scripts)
  (let [s (state f)
        (record cause) (scene-edit.activate path doc)]
    (if (not record)
        (do
          ;; Nicht jeden Schritt neu versuchen: erst eine neue Fassung des Dokuments ändert die Lage.
          (set s.failed [path doc])
          (message (tostring cause))
          (destroy-ui f))
        (do
          (set s.failed nil)
          (set s.path path)
          (set s.doc doc)
          (set s.at doc.at)
          (set s.selection-revision -1)
          (build-ui f)
          (message (t :app.scene.msg_scene {:path path}))
          ;; Nach dem Aufstellen zeigen die Modelle den Stand ihrer zugeordneten Materialdateien (sonst
          ;; gälte beim Öffnen wieder die glb).
          (parts-ui.sync f record)))))

(fn deactivate [f]
  (let [s (state f)]
    (when s.path
      (audio-ui.preview-stop nil nil)
      (cam.drop-walker s)
      ((. (require :editor_timeline_preview) :before-scene-change) f)
      (scene-edit.deactivate)
      ;; Ist das Dokument geschlossen (nicht nur ein anderer Reiter gewählt), endet sein Isoliermodus.
      ;; Nur dann meldet die Statuszeile „Szene geschlossen“, nicht beim Reiterwechsel.
      (let [closed (not (session-lib.find-entry f.session s.path))]
        (when closed (scene-edit.forget-isolation s.path))
        (set s.path nil)
        (set s.doc nil)
        (set s.group nil)
        (set s.camera-drag nil)
        (set s.failed nil)
        (destroy-ui f)
        (gizmo.hide!)
        (when closed (message (t :app.scene.msg_closed)))))))

(fn panes-owned-elsewhere? [f]
  "Ob Mitte und Inspektor einem anderen Dokument gehören (Material-, Umgebungs- oder Modellreiter vorn). Dann
  bleibt der Szenenbaum links stehen, Inspektor und 3D-Bild der Szene ruhen aber:
  Es gibt nur einen Inspektor und ein Ansichtsrechteck. Ein Skript- oder Textreiter belegt die Seitenleisten nicht.
  Das gilt auch für den Modellreiter: Sein Inspektor gehört dem Modell, links bleibt
  der ruhende Baum der zuletzt aktiven Szene."
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (or (= entry.doc.format :material) (= entry.doc.format :nodegroup) (= entry.doc.format :environment)
                   (= entry.doc.format :model)) true)))

(fn follow [f]
  ;; Sind die Partikelquellen erschöpft, meldet entity_effects das einmal; hier in Konsole und Statuszeile.
  (let [notice (entity-effects.take-notice)]
    (when notice (message notice)))
  (let [record (scene-edit.current)
        ;; F6 stellt die Vorschau neu auf (Vorlagen und Szenendateien); dann liest auch die Oberfläche neu.
        ;; Nicht während eines Griffzugs: reloaded? meldet nur einmal, das Nachziehen käme sonst nie.
        reloaded (and record (not (gizmo.dragging?)) (scene-edit.reloaded? record))]
    (when (and record (not (gizmo.dragging?))
               (or (not= record.doc.revision record.last-revision)
                   reloaded))
      (when reloaded (scene-edit.adopt-reload record))
      (let [(count cause) (scene-edit.follow-record record)]
        (when (not count)
          (message (t :app.scene.msg_not_followed {:cause (tostring cause)})))
        ;; Neu aufgestellte Entitäten (und nach F6 alle) bekommen den Stand ihrer Materialdateien.
        (parts-ui.sync f record reloaded)
        (sync-tree f)
        ;; Der Inspektor gehört bei einem Material- oder Umgebungsreiter dem anderen Dokument.
        (when (not (panes-owned-elsewhere? f)) (update-inspector f record.selected))
        (set f.revision (+ f.revision 1))))))

(fn restore-tree-selection [f path]
  "Die Auswahl im ruhenden Baum (ohne aufgestellte Szene) gilt nach dem Aufstellen weiter."
  (let [s (state f) record (scene-edit.current)
        (parsed _) (panes.parse-selection (panes.selection))]
    (when (and record parsed (= parsed.source path) parsed.id (= parsed.kind :entity)
               (scene-edit.entity-alive? record parsed.id))
      (scene-edit.select-key record parsed.id)
      (when (and s.ui s.ui.tree)
        (set s.choosing true)
        (scene-tree.set-selected s.ui.tree parsed.id)
        (set s.choosing false)))))

(fn sync [f]
  (let [s (state f) entry (scene-entry f) foreign (panes-owned-elsewhere? f)]
    (if (not entry)
        (do (when s.path (deactivate f))
            (destroy-tree-ui f))
        ;; Ein Material- oder Umgebungsreiter besitzt Mitte, Inspektor und Welt; die Szene wird **nicht**
        ;; aufgestellt (sonst stünde sie hinter der Umgebung doppelt). Links bleibt ihr Baum aus
        ;; dem Dokument stehen und nimmt Klicks an — die Korrektur betrifft nur den Inhalt des Baums, nicht das Bild.
        (if foreign
            (do
              (when s.path (deactivate f))
              (when (or (not s.tree-ui) (not= s.tree-doc entry.doc)
                        (not= s.tree-loaded scene-edit.state.loaded))
                (build-resting-tree f entry)))
            (let [path (session-lib.path entry) doc entry.doc]
              (destroy-tree-ui f)
              (when (and (or (not s.path) (not= s.path path) (not= s.doc doc))
                         (not (and s.failed (= (. s.failed 1) path) (= (. s.failed 2) doc))))
                (when s.path (deactivate f))
                (activate f path doc)
                (restore-tree-selection f path))
              (when (not= s.loaded scene-edit.state.loaded)
                ;; F5: die gespeicherten Rückrufe der Werkzeuge gehören dem alten Skript; Oberfläche neu bauen.
                (set s.loaded scene-edit.state.loaded)
                (when s.ui (build-ui f)))
              ;; Beim Zurückwechseln von einem Material- oder Umgebungsreiter baut sich der Inspektor neu auf.
              (when (not= foreign s.foreign)
                (set s.foreign foreign)
                (when s.ui
                  (when (not s.ui.inspector)
                    (let [record (scene-edit.current)]
                      (when record (update-inspector f record.selected))))))
              ;; Auch ein gewählter Werkzeugreiter ändert die Lage: Das 3D-Bild ruht, die Fläche deckt den Bereich.
              (let [shown (and (scene-shown? f) (not (tool-tab? f)))]
                (when (not= shown s.shown)
                  (set s.shown shown)
                  (place f)))
              (follow f)
              (let [revision (panes.selection-revision)]
                (when (not= revision s.selection-revision)
                  (set s.selection-revision revision)
                  (let [(key _component) (scene-edit.selection-key (scene-edit.current))
                        record (scene-edit.current)]
                    (when key
                      (when (and (not= key record.selected) (scene-edit.entity-alive? record key))
                        (scene-edit.select-key record key))
                      (when (not (panes-owned-elsewhere? f)) (update-inspector f key))
                      (sync-tree f))))))))))

(fn step [f]
  "Je Schritt nach ui.step: Änderungen aus Baum und Inspektor in die Aktionsliste, Kamera, Griff, Strahl."
  (let [s (state f) entry (scene-entry f) record (scene-edit.current)]
    (when (and entry s.at (< s.at entry.doc.at) (not entry.doc.group))
      (when session-lib.note-change
        (session-lib.note-change f.session entry s.at)))
    (when entry (set s.at entry.doc.at))
    ;; Ende des Backauftrags abwarten (ohne zu blockieren), danach Proben neu lesen. Auch ohne aufgestellte
    ;; Szene, sonst bliebe ein beendeter Auftrag liegen, sobald ein anderer Reiter vorn ist.
    (probe-ui.step f)
    (when record
      (sync-tree f)
      (keys-ui.plain-keys f record s)
      (when (and s.grid (scene-shown? f) (not (tool-tab? f)))
        (if record.iso-frame (grid.draw-root-grid record) (grid.draw-grid record)))
      ;; Vorschau der Komponenten der Auswahl (Kapsel, Reichweiten, Endlage, Wege, Wegnetz; editor_scene_preview.fnl);
      ;; unbekannte Kennungen in Feldern der Art entity gehen in Konsole und Statuszeile.
      (when (and (scene-shown? f) (not (tool-tab? f)))
        (let [notice (preview-ui.draw record (= true (. s.helpers :nav)))]
          (when notice (message notice))))
      (when (engine.key-pressed? :escape) (audio-ui.preview-stop nil nil))
      ((. (require :editor_scene_reference) :step) f)
      (when s.ui
        (let [bar s.ui.bar]
          (when (and bar (viewbar.alive? bar))
            (when (and bar.popover (not bar.popover.open)) (viewbar.close-popover bar))
            (when (not= s.bar-revision f.revision)
              (set s.bar-revision f.revision)
              (viewbar.refresh bar (context f)))
            (viewbar.stats-step bar (and s.show-stats (scene-shown? f) (not (tool-tab? f)))))))
      ;; Ein- und Ausstieg, Rahmen der Wurzel nach follow, Meldung einer verschwundenen Wurzel.
      (when (not= s.iso-version record.iso-version)
        (set s.iso-version record.iso-version)
        ;; Raum „Wurzel“ ist die Vorgabe im Isoliermodus (auch nach einem Reiterwechsel zurück); beim Ausstieg kehrt
        ;; der vorige Raum zurück.
        (let [isolated (scene-edit.isolated? record)]
          (when (and isolated (not s.iso-was))
            (when (not= s.space :root) (set s.space-outside s.space))
            (set s.space :root))
          (when (and (not isolated) (= s.space :root))
            (set s.space (or s.space-outside :world)))
          (set s.iso-was isolated))
        (configure f)
        (place f)
        (scene-edit.refresh-targets record)
        (let [notice (scene-edit.take-notice record)]
          (when notice (message (t :app.scene.msg_isolation_gone {:name notice.name}))))
        (bump f))
      ;; Escape bricht erst den Zug ab (gizmo.step!), hebt dann die Auswahl auf und führt erst dann eine Ebene
      ;; hinaus; nur im Isoliermodus, sonst bleibt Escape, wie es war.
      ;; Ein Druck in die Ansicht beendet die Eingabe im Feld (Verbrauch 4: Text), der Bereich bleibt; das Feld kann das
      ;; selbst nicht, denn die Ansicht ist kein Fokusziel. Griff und Auswahl laufen unten unverändert.
      (when (and (engine.mouse-pressed? :left) (= 1 (% (math.floor (/ (engine.ui-consumed) 4)) 2)) (over-viewport f))
        (engine.release-focus))
      (when (and (scene-edit.isolated? record) (not (gizmo.dragging?)) (scene-shown? f) (not s.camera-drag)
                 (engine.key-pressed? :escape) (not ((. (require :editor_settings_shortcuts) :resting?)))
                 ;; Ein Feld mit Texteingabe (Verbrauch 4: Text) behält seine Taste; Baum und Knöpfe nicht.
                 (= 0 (% (math.floor (/ (engine.ui-consumed) 4)) 2))
                 ;; Ein Zug, den Escape beendet (Inspektorwert oder Verweisliste),
                 ;; gehört Escape allein (der Inspektor läuft vor der Szene). Sonst höbe derselbe Druck die Auswahl
                 ;; auf oder ginge hinaus; das meldet der Inspektor für jede Zeigergeste.
                 (not (editor-widgets.escape-taken?)))
        (if record.selected
            (choose-key f nil)
            (handle-command f "scene.isolate-leave")))
      (when (= s.nav :walk) (cam.walk-step record s))
      ;; Achsenkreuz: vor Kamera, Griff und Strahl. Es ist für den Zeiger
      ;; durchlässig; ein Kopf nimmt den Druck nur ohne Griff unter dem Zeiger, ohne Griffzug und ohne Kamerataste.
      (let [axes-ui-state (if (and s.ui (scene-shown? f) (not (tool-tab? f))) s.ui nil)
            axes-over (if (over-viewport f) true false)
            axes-free (and (not s.camera-drag) (not (gizmo.dragging?)) (= (engine.gizmo-hover) 0)
                           (not (engine.mouse-down? :right)) (not (engine.mouse-down? :middle)))
            command (axes-ui.scene-step s record axes-ui-state (. f.fonts :heading) axes-over axes-free
                                        (nav-ui.sensitivity f))]
        (when command (commands.run command (context f) callbacks)))
      (when (not (gizmo.dragging?))
        (let [(over mx my) (over-viewport f)] (cam.input f record s over mx my nav-ui.recenter-orbit (nav-ui.sensitivity f))))
      (when (not s.camera-drag) (gizmo-step f record))
      (when (and (not s.camera-drag) (not (gizmo.dragging?)) (= (engine.gizmo-hover) 0)
                 (engine.mouse-pressed? :left) (not (axes-ui.taken? s)))
        (let [(over mx my) (over-viewport f)]
          ;; Block entity-picker: Eine wartende Pipette nimmt den Klick für ihr Verweisfeld statt der Auswahl.
          (when (and over (not ((. (require :editor_scene_reference) :pipette-click) f record mx my)))
            (choose-key f (scene-edit.key-at record mx my)))))
      (when (and (engine.mouse-pressed? :right) (nav-ui.ctrl-down?) (not (gizmo.dragging?)))
        (let [(over mx my) (over-viewport f)]
          (when (and over (nav-ui.context-point? record mx my))
            (open-context f))))
      ;; Achsenkreuz nach Befehl, Kamera und Griff dieses Schritts legen und zeichnen.
      (axes-ui.finish s record))))

;;; Für die Anwendung und Drehbücher

(fn selected-key-of []
  (let [record (scene-edit.current)] (and record record.selected)))

(fn run-command [id]
  (commands.run id (context (frame)) callbacks))

(fn bar-of [f] (let [s (state f)] (and s.ui s.ui.bar)))

(fn save-settings []
  (let [callback (. callbacks "settings-save")]
    (when callback (callback))))

(fn set-step [f key value]
  (let [editor (and f.settings f.settings.editor)]
    (when editor
      (tset editor key value)
      (configure f)
      (save-settings))))

(fn install-bar [callback-table]
  "Zugang der Leiste zum Zustand und ihre Rückrufe (Knöpfe, Menüs, Popover)."
  (viewbar.configure
   {:run (fn [id] (run-command id))
    :snap (fn [] (let [f (frame) s (state f) (move angle scale) (snap-steps f)] (values s.snap move angle scale)))
    :speed (fn [] (. (state (frame)) :speed))
    :shown (fn [name] (let [s (state (frame))]
                        (case name :gizmo s.show-gizmo :outline s.show-outline :stats s.show-stats _ false)))
    :helper (fn [name] (= true (. (state (frame)) :helpers name)))
    ;; Kürzeltexte der Knöpfe und Menüs der Leiste: dieselbe Stelle wie Menüleiste und Palette.
    :shortcut (fn [id] (or (keys-ui.shortcut-label id) (keys.display-text id)))})
  (tset callback-table "viewbar"
        (fn [record _action]
          (let [f (frame) bar (bar-of f)]
            (when bar (viewbar.clicked bar record (context f))))))
  (tset callback-table "viewbar-camera"
        (fn [id _item]
          (let [f (frame) bar (bar-of f)]
            (if (= id "tempo")
                (when bar
                  (let [anchor (. bar.records "popover:camera")]
                    (when anchor (viewbar.open-speed bar anchor.root))))
                (when id (run-command id))))))
  (tset callback-table "viewbar-show"
        (fn [id _item]
          (let [f (frame) s (state f)
                helper (and id (string.match id "^helper:(.+)$"))]
            (if helper
                (let [on (not (. s.helpers helper))]
                  (tset s.helpers helper on)
                  (engine.set-debug-view helper on))
                (when id (run-command id))))))
  (tset callback-table "viewbar-snap-on"
        (fn [record _action]
          (let [f (frame) s (state f)]
            (set s.snap (= record.state.selected true))
            (configure f)
            (bump f))))
  (tset callback-table "viewbar-snap-move"
        (fn [_record value] (set-step (frame) "snap-move" value)))
  (tset callback-table "viewbar-snap-rotate"
        (fn [_record value] (set-step (frame) "snap-rotate" value)))
  (tset callback-table "viewbar-snap-scale"
        (fn [_record value] (set-step (frame) "snap-scale" value)))
  (tset callback-table "viewbar-speed"
        (fn [_record value] (tset (state (frame)) :speed value)))
  true)

(fn install-callbacks [callback-table getter]
  (set callbacks callback-table)
  (set frame-fn getter)
  (install-bar callback-table)
  (tset callback-table "material-open" (fn [row] (files-ui.open-material (frame) row)))
  ;; Die Wahl je Teilzeile (Klick auf den Namen) und ihre Wahl aus dem Suchmenü.
  (tset callback-table "material-pick" (fn [row] (parts-ui.open-picker (frame) row)))
  (tset callback-table "material-chosen" (fn [id _entry] (parts-ui.choose (frame) id)))
  ;; Felder der Komponente param aus den Parametern der Materialien des Modells.
  (model.set-param-source (fn [data unit] (parts-ui.param-fields (frame) data unit)))
  (tset callback-table "materials-refresh" (fn [f] (files-ui.refresh-materials f)))
  ;; Pfadleiste (Glied springt auf seine Ebene, Kontextschalter, Fertig).
  (tset callbacks "isolate-path"
        (fn [record _action]
          (let [current (scene-edit.current)]
            (when (and current record record.iso-depth) (scene-edit.leave current record.iso-depth)))))
  (tset callbacks "isolate-context"
        (fn [_record _action] (handle-command (frame) "scene.isolate-context")))
  (tset callbacks "isolate-done"
        (fn [_record _action] (let [current (scene-edit.current)] (when current (scene-edit.leave current 0)))))
  ;; Knopf oben rechts im Bild: zurück zur einzelnen 3D-Ansicht.
  (tset callbacks "scene-views"
        (fn [_button _action] (set-scene-views (frame) :single)))
  (tset callbacks "scene-context"
        (fn [id _entry] (when id (if (= id "scene.as-prefab") (run-command id) (handle-command (frame) id)))))
  (tset callbacks "scene-component"
        (fn [_record component unit] (choose-component (frame) unit component)))
  ;; Der Zeitleistenreiter öffnet und schließt: Die Raute am Feld erscheint bzw. schwindet, also baut der
  ;; Inspektor neu (die Spalte ändert die Kanten).
  (tset callbacks "scene-inspector-new"
        (fn []
          (let [f (frame)]
            (when (and (scene-shown? f) (state f) (. (state f) :ui))
              (let [s (state f)]
                (when s.ui.inspector
                  (editor-widgets.inspector-remove s.ui.inspector)
                  (set s.ui.inspector nil))
                (update-inspector f (selected-key-of)))))))
  ;; Das Quelltextsymbol im Inspektor öffnet die Definition im Skripteditor; der Name meldet nur die Auswahl.
  (tset callbacks "scene-component-source"
        (fn [_record component unit] (choose-component (frame) unit component true)))
  (tset callbacks "scene-tree-choice"
        (fn [_record key _node]
          ;; Erbe: Die Zeile import ist die Datei, keine Entity; sie wählt nichts (Doppelklick: Einstellungen des Modells).
          (choose-key (frame) (when (not (and key (= (key:sub 1 7) "import "))) key))))
  (tset callbacks "scene-import-open"
        (fn [_record path]
          (let [open (. callbacks "model-settings")]
            (when open (open path)))))
  (tset callbacks "scene-tree-component"
        (fn [_record key component] (choose-component (frame) key component)))
  ;; Kontextmenü des Baums, Sperre, Werkzeuge im Inspektorkopf, „+ Komponente“, neue Komponentenart.
  ;; Das „+“ im Kopf des Szenenbaums legt eine leere Entity an, wählt sie und beginnt das Umbenennen
  ;; in der Zeile (wie Godot und Unity).
  (tset callbacks "scene-new-plus"
        (fn [_record _action]
          (let [f (frame)]
            (handle-command f "scene.new")
            (let [s (state f) record (scene-edit.current)]
              (when (and record record.selected s.ui s.ui.tree)
                (let [index (scene-tree.set-selected s.ui.tree record.selected)]
                  (when (> index 0) (scene-tree.begin-rename s.ui.tree index))))))))
  (tset callbacks "scene-tree-command"
        (fn [_record id key]
          (let [f (frame)
                command (case id
                          "tree.new-child" "scene.new-child" "tree.new" "scene.new"
                          "tree.duplicate" "scene.duplicate" "tree.remove" "scene.delete"
                          "tree.isolate" "scene.isolate"
                          "tree.open-prefab" "scene.open-prefab"
                          "tree.open-scene" "scene.open-scene"
                          "tree.as-prefab" "scene.as-prefab"
                          "tree.cut" "edit.cut" "tree.copy" "edit.copy" "tree.paste" "edit.paste"
                          "tree.paste-sibling" "edit.paste-sibling" "tree.copy-id" "scene.copy-id"
                          _ nil)]
            (when command
              (when (not= key (selected-key-of)) (choose-key f key))
              ;; „Als Vorlage speichern“ gehört editor_new (über das Register).
              (if (= command "scene.as-prefab") (run-command command) (handle-command f command))))))
  (tset callbacks "scene-tree-lock"
        (fn [_record key _locked]
          (let [record (scene-edit.current)]
            ;; Die Sperre wirkt sofort im 3D-Fenster: eine gesperrte Auswahl verliert ihren Griff.
            (when (and record (= key record.selected)) (scene-edit.select-key record key)))))
  (tset callbacks "scene-tool"
        (fn [_record tool component unit occurrence]
          (let [f (frame) s (state f) record (scene-edit.current) entry (scene-entry f)]
            (when (and record entry unit)
              (if (and (= tool :remove) (cv.required? component))
                  (message (t :app.scene.tool_required {:name (tostring component)}))
                  (and (= tool :remove)
                       (> (length (pick.dependents (tostring component)
                                                   (icollect [_ name (ipairs (or (scene-edit.components-of record unit) []))]
                                                     (tostring name)))) 0))
                  (message (t :app.scene.tool_needed {:name (tostring component)
                                          :users (table.concat (pick.dependents (tostring component)
                                                                                (icollect [_ name (ipairs (or (scene-edit.components-of record unit) []))]
                                                                                  (tostring name))) ", ")}))
                  (= tool :open-environment)
                  ((. callbacks "open-environment") unit)
                  (= tool :model-settings-open)
                  (let [path (or (scene-edit.field-value record unit :model :path)
                                 (let [source (scene-edit.template-block record unit)
                                       model (and source (. source.by-component :model))]
                                   (and model (. model.values :path))))
                        open (. callbacks "model-settings")]
                    (if (and path open) (open path unit) (message (t :app.model.no_model {:path (tostring unit)}))))
                  ;; „Zeitleiste öffnen“ an der Komponente timeline.
                  (= tool :timeline-open)
                  ((. (require :editor_timeline_view) :open-component) f unit)
                  (= tool :reset)
                  (when s.ui.tree
                    (let [(units reason) (if (transforms.parent-key record.doc.data unit)
                                             (scene-tree.reset-to-parent s.ui.tree unit)
                                             (scene-tree.reset-transform s.ui.tree unit))]
                      (message (if units (t :app.scene.msg_transform_reset) (t :app.scene.not_changed {:reason (tostring reason)})))))
                  ;; Über scene-edit wie das Menü: dieselbe Sperre für Vorkommen aus der Quelle.
                  (= tool :remove)
                  (let [(units reason) (scene-edit.remove-component f.session entry record component occurrence unit)]
                    (noted s entry)
                    ;; Die Meldung nennt die Nummer des entfernten Vorkommens.
                    (message (if units
                                 (t :app.scene.msg_removed {:name (if occurrence
                                                                     (.. (tostring component) " " (tostring occurrence))
                                                                     (tostring component))})
                                 (t :app.scene.msg_not_removed {:reason (tostring reason)}))))
                  (= tool :to-parent)
                  (when s.ui.tree
                    (let [(units reason) (scene-tree.reset-to-parent s.ui.tree unit)]
                      (message (if units (t :app.scene.msg_reset_parent) (t :app.scene.not_changed {:reason (tostring reason)}))))))))))
  ((. (require :editor_scene_reference) :install) callbacks {: frame : state : message})
  ;; Ausgegliederte Teile (Block scene-split): Komponenten, Dateien, Blickmodus.
  (components-ui.install callbacks {: state : message : noted : scene-entry : update-inspector})
  (files-ui.install callbacks {: state : message : update-inspector})
  ;; Knopf „Backen“ im Inspektor, Stand des Würfels, Auftrag und Ende abwarten.
  (probe-ui.install callbacks {:message message :update-inspector update-inspector :frame-state frame-fn})
  (nav-ui.install {: state : message : canvas-rect : viewport-rect})
  (keys-ui.install callbacks {: context : scene-shown?})
  ((. (require :editor_scene_script) :install)
   callbacks {: frame : state : message : noted : scene-entry : update-inspector :project-scripts components-ui.project-scripts
              :open-document files-ui.open-document})
  ;; Dateiwahl am Pfadfeld (Knopf) und beim Hinzufügen einer Komponente mit Pflichtpfad.
  (tset callbacks "scene-file-pick"
        (fn [_record row]
          (let [f (frame) record (scene-edit.current)]
            (when (and record row row.unit)
              (components-ui.open-file-pick f {:kind (pick.asset-kind row.field) :component (tostring row.component) :field row.name
                                 :occurrence row.occurrence
                                 :unit row.unit :anchor (and row.pick row.pick.root)})))))
  (tset callbacks "scene-file-chosen" (fn [id _entry] (components-ui.chosen-file (frame) id)))
  (tset callbacks "scene-symbol-pick"
        (fn [record unit] (components-ui.open-symbol-pick (frame) record unit)))
  (tset callbacks "scene-symbol-chosen" (fn [id _entry] (components-ui.chosen-symbol (frame) id)))
  ;; Tags (Komponente tags): Vorschläge aus dem Projekt; die Wahl fügt ein Tag hinzu (ein Befehl).
  (tset callbacks "scene-tag-suggest" (fn [_record row] (components-ui.open-tag-suggestions (frame) row)))
  (tset callbacks "scene-tag-chosen"
        (fn [id _entry]
          (let [s (state (frame)) row s.pending-tag]
            (set s.pending-tag nil)
            (when (and row id) ((. (require :ui_widgets_editor_tags) :tags-add) row id)))))
  (tset callbacks "scene-component-new"
        (fn [record _unit]
          (components-ui.open-add-component (frame) (and record record.add-button record.add-button.root))))
  (tset callbacks "scene-component-choice" (fn [id _entry] (components-ui.add-component-by-id (frame) id)))
  (tset callbacks "scene-component-add"
        (fn [name _item]
          (let [f (frame) record (scene-edit.current) session f.session entry (scene-entry f)]
            (when (and record name (not= name "_none"))
              (let [(ok reason) (scene-edit.add-component session entry record name)]
                (if ok (do (update-inspector f record.selected) (message (t :app.scene.component_added {:name name})))
                    (message (t :app.scene.not_created {:reason (tostring reason)})))
                (noted (state f) entry))))))
  (tset callbacks "scene-component-remove"
        (fn [id _item]
          (let [f (frame) record (scene-edit.current) session f.session entry (scene-entry f)
                ;; „Dreher#2“ nennt das Vorkommen; ohne Nummer die erste Zeile.
                (base occurrence) (string.match (tostring id) "^(.*)#(%d+)$")
                name (or base id)]
            (when (and record name (not= name "_none"))
              (let [(ok reason) (scene-edit.remove-component session entry record name
                                                             (and occurrence (tonumber occurrence)))
                    label (if occurrence (.. name " " (tostring occurrence)) name)]
                (if ok (do (update-inspector f record.selected)
                           (message (t :app.scene.msg_removed {:name label})))
                    (message (t :app.scene.msg_not_removed {:reason (tostring reason)})))
                (noted (state f) entry))))))
  true)

(fn build [f]
  "Nimmt die Werkzeugwurzeln mit ihren Wächtern auf (nach dem Bau des Rahmens) und gibt dem Ansichtsbereich eine
  eigene Hintergrundfläche: Die Fläche des Teilers selbst wird durchsichtig (das 3D-Bild liegt unter der Oberfläche,
  jeder Kasten darüber verdeckte es), der Kasten dahinter zeigt ohne Vorschau die Panel-Fläche."
  (scene-tree.add-root :frame f.root f.routes)
  (editor-widgets.add-root :frame f.root f.routes)
  (let [s (state f)
        pane (. f.pane-ids :view)
        (x y w h) (pane-rect f :view)]
    (engine.set-element-style-property pane 0 0 0 0 0)
    (engine.set-element-style-property (. f.splitters :main :second) 0 0 0 0 0)
    ;; Seit der neuen Aufteilung liegt der obere Teil des rechten Bereichs unter dem Hauptteiler; auch diese
    ;; Zwischenfläche muss durchsichtig sein, sonst deckt sie das 3D-Bild ab.
    (engine.set-element-style-property (. f.splitters :bottom :first) 0 0 0 0 0)
    (set s.background
         (ui.build-under [:box {:id "view.surface" :style :panel :rect [x y w h]
                                 :pointer {:ignore true}}]
                          {:parent pane :before (. f.ids "view.root")}))
    ;; Vier Streifen davor: Sie decken die Fläche außer dem 3D-Rechteck eines gelösten Szenenfensters (eine Fläche
    ;; kann kein Loch haben). Ohne Rand: Die Ränder der Streifen lägen als zwei waagerechte Linien über die ganze
    ;; Breite genau auf den Kanten des schwebenden Fensters; die Fläche
    ;; selbst bleibt `:panel`. Verborgen, solange nur die einfache Fläche gilt.
    (set s.backgrounds
         (icollect [_ name (ipairs [:top :bottom :left :right])]
           (let [id (ui.build-under [:box {:id (.. "view.surface." name)
                                           :style :panel :rect [x y 0 0] :pointer {:ignore true}}]
                                    {:parent pane :before (. f.ids "view.root")})]
             (engine.set-element-style-property id 2 0 0 0 0)
             (engine.set-element-hidden id true)
             id)))
    (engine.set-element-hidden s.background false)
    (set s.loaded scene-edit.state.loaded))
  true)

(fn selected-key [_f]
  (let [record (scene-edit.current)] (and record record.selected)))

(fn selected-component [_f]
  (let [record (scene-edit.current)]
    (when record
      (let [(key component field) (scene-edit.selection-key record)]
        (values key component field)))))

;; Für Drehbücher: Auswahl, Strahl, Kamera und das Ende eines Zugs.
(fn select-key [f key] (choose-key f key))
(fn select-component [f key component] (choose-component f key component))
(fn pick-at [f x y]
  (let [record (scene-edit.current)]
    (when record (choose-key f (scene-edit.key-at record x y)))))
(fn camera [_f]
  (let [record (scene-edit.current)] (and record record.camera)))
(fn nav [f]
  "Blickmodus, Tempo und Schwerkraft für Drehbücher und die Statusanzeige; beim Gehen dazu Körper, Bodenstand
  und ob er fällt."
  (let [s (state f)
        place (cam.walker-place s)
        (px py pz vx vy vz) (cam.walker-position s)]
    {:mode s.nav :speed s.speed :gravity s.gravity :eye-height cam.EYE-HEIGHT
     :walker s.walker :x px :y py :z pz :feet-y (and py (- py (* 0.5 cam.WALK-HEIGHT)))
     :grounded (and place (engine.grounded? s.walker))
     :falling (and place (not (engine.grounded? s.walker)) (< vy -0.05))
     :speed-y vy}))
(fn set-camera [f eye target fov near far]
  (let [record (scene-edit.current)] (and record (scene-edit.set-camera record eye target fov near far))))
(fn finish-drag [f]
  (let [s (state f)]
    (if (gizmo.dragging?) (gizmo.finish!) false)
    (when s.group
      (let [entry (scene-entry f)]
        (if (and entry (= (type entry.doc.group) :table))
            (session-lib.end-group f.session entry)
            (session-lib.cancel-group f.session entry))
        (set s.group nil)
        (when entry (set s.at entry.doc.at))))
    (let [record (scene-edit.current)]
      (when record (scene-edit.refresh-targets record)))
    true))

{: install-callbacks : build : sync : step : place : context : register-commands : handle-command
 : set-background
 : pane-rect : area-rect : inner-rect : same-rect? : canvas-rect : show-placeholder : hide-placeholder
 :apply-eye cam.apply-eye :apply-target cam.apply-target :pan cam.pan :zoom cam.zoom
 : selected-key : selected-component : state
 : select-key : select-component : pick-at : camera : nav : set-camera : finish-drag
 : menu-items
 ;; Kamera der Ansicht, gemeinsam mit dem Reiter des Modells (editor_model): derselbe Code für beide Ansichten.
 :camera-input cam.input : set-view : view-spec}
