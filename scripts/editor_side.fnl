;; Kopf und Leerzustand des linken Bereichs (Szenenbaum): Der Bereich zeigt immer den Baum des offenen
;; Dokuments (Szene oder Oberfläche). Ohne Dokument stehen dort „Szene öffnen …“ und „Neue Szene …“ (die
;; vorhandenen Befehle). Das „+“ für eine leere Entity sitzt im Kopf des Baums (wie Godots Scene-Dock und Unitys
;; Hierarchy), nicht in der Leiste der 3D-Ansicht.
;;
;; Der Umschalter Projekt/Szene ist fort: Der Projektbaum steht im unteren Bereich (Reiter Projekt). Ausgelagert aus
;; editor.fnl, damit dessen Hauptfunktion unter der Grenze lokaler Namen bleibt.
(local engine (require :engine))
(local ui (require :ui))
(local rect-source (require :ui_widgets_rect))
(local areas (require :editor_areas))
(local {: t} (require :lang))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local empty-lib (require :editor_empty))
(local node-list (require :editor_material_node_list))

(fn tree-root-of [ui]
  (let [root (and ui ui.tree (. ui.tree :root))]
    (and root (engine.element? root) root)))

(fn scene-tree-root [f]
  "Der Szenenbaum; bei Material- und Umgebungsreiter vorn der ruhende Baum (`s.tree-ui`), dessen Szene nicht
  aufgestellt ist."
  (let [s (. f :scene)]
    (or (tree-root-of (and s s.ui)) (tree-root-of (and s s.tree-ui)))))

(fn project-tree-root [f]
  (let [root (and f.tree (. f.tree :root))]
    (and root (engine.element? root) root)))

(fn clips-tree-root [f]
  "Die Liste der Animationen im Reiter des Modells (Bereich Animationen); sie steht vor dem ruhenden Szenenbaum."
  (let [s (. f :model-settings)
        tree (and s s.clips s.clips.tree)
        root (and tree tree.view tree.view.root)]
    (and root (engine.element? root) root)))

(fn material-list-root [f]
  "Die Knotenliste des Materialreiters. Sie steht vor dem ruhenden Szenenbaum: Dessen Szene ist hinter einem
  Material nicht aufgestellt und nicht zu sehen (Godot zeigt den Baum nur neben der sichtbaren Szene, Unity und Unreal
  im Materialeditor keine Hierarchie)."
  (node-list.root f))

(fn document-root [f]
  "Der Baum des geöffneten Dokuments: Animationen des Modells, Knotenliste des Materials oder Szene."
  (or (clips-tree-root f) (material-list-root f) (scene-tree-root f)))

(fn view [f]
  "Welche Ansicht der linke Bereich zeigt: :scene oder nil."
  (and (document-root f) :scene))

(fn elided [text width size font]
  "Kürzt text am Ende mit „…“, bis er in width passt (Textbreite der Themaschrift; Bauarbeit, nicht je Schritt)."
  (if (<= (engine.text-width text size font) width)
      text
      (do
        (var shown text)
        (while (and (> (length shown) 1) (> (engine.text-width (.. shown "…") size font) width))
          (set shown (shown:sub 1 (- (length shown) 1)))
          ;; Nicht mitten in einem UTF-8-Zeichen enden.
          (while (and (> (length shown) 0) (let [byte (shown:byte -1)] (and (>= byte 128) (< byte 192))))
            (set shown (shown:sub 1 (- (length shown) 1)))))
        (.. shown "…"))))

(fn title-text [f shown]
  "Kopf des linken Bereichs: nur die Art des Baums („Szene“, „Animationen“, „Knoten“), wie „Scene“ in Godot und
  „Hierarchy“ in Unity. Der Dateiname steht schon im Reiter darüber."
  (let [nodes (and shown (material-list-root f))]
    (if (and shown (clips-tree-root f)) (t :app.model.side)
        nodes (t :app.material.node_list)
        (t :app.side.scene))))

(fn plus-width []
  "Breite des „+“ im Kopf: ein quadratischer flacher Symbolknopf wie in den Leisten (`:toolbar-button-width`, 18),
  mittig in der Kopfzeile."
  (metrics.get :toolbar-button-width))

(fn build [f size]
  "Baut das „+“ im Kopf und die beiden Wege des Leerzustands (einmal, F5-fest über engine.state)."
  (when (not f.side-buttons)
    (let [pane (. f.pane-ids :scene-tree)
          plus (basic.button {:parent pane :rect [0 0 (plus-width) (plus-width)] :symbol "plus"
                              :symbol-size (metrics.get :icon-size-small)
                              :on-click "scene-new-plus"})
          _ (ui.note-name (. plus :root) "scene.plus")
          empty (ui.build-under [:free {:id "scene-tree.empty" :rect [0 0 1 1]}
                                 [:text {:id "scene-tree.empty.text" :text (t :app.side.no_scene)
                                         :style :dim :size size :wrap true :pointer {:ignore true}}]]
                                {:parent pane :ids f.ids})
          ;; Die beiden Wege stehen mittig in der Ansicht unter „Keine Szene
          ;; geöffnet“ (Kinder ihres Platzhalters, editor_empty.set-actions), nicht mehr klein im linken Bereich;
          ;; „Szene öffnen …“ ist die Hauptaktion (Rolle :button-primary, eine je Ansicht).
          view-text (. f.ids "view.text")
          open (basic.button {:parent view-text :rect [0 0 1 1] :text (t :app.side.open_scene)
                              :on-click "side-open-scene"})
          new (basic.button {:parent view-text :rect [0 0 1 1] :text (t :app.side.new_scene)
                             :on-click "side-new-scene"})
          primary (engine.style-role :button-primary)]
      (when primary
        (engine.set-element-style open.root primary)
        (when open.label (engine.set-element-style open.label primary)))
      (ui.note-name open.root "view.open-scene")
      (ui.note-name new.root "view.new-scene")
      (set f.side-buttons {:plus plus :empty empty :open open :new new})
      (empty-lib.set-actions f :view [open new]))))

(fn place [f]
  "Setzt das „+“ rechts in die Kopfzeile und die Wege des Leerzustands in die Fläche des Bereichs."
  (let [entry f.side-buttons]
    (when entry
      (let [(x y w h) (areas.pane-rect f :scene-tree)
            inset frame.PANE-INSET
            size (plus-width)
            row (metrics.get :row-height)
            button-height (metrics.get :button-height)
            gap (metrics.get :gap)
            ;; Der Leerzustand steht mittig in der Fläche (wie die leeren
            ;; Docks von Godot), die Knöpfe nur so breit wie nötig; ohne Projekt nur der gedämpfte Hinweis.
            empty-w (math.min (* 16 (metrics.get :font-body)) (math.max 80 (- w (* 2 inset))))
            empty-x (+ x (math.floor (/ (- w empty-w) 2)))
            empty-h row
            body-y (+ y frame.PANE-HEAD)
            body-h (math.max 1 (- h frame.PANE-HEAD frame.PANE-PADDING))
            empty-y (+ body-y (math.max 0 (math.floor (* 0.42 (- body-h empty-h)))))
            text-id (. f.ids "scene-tree.empty.text")
            text-w (math.min empty-w (+ 2 (engine.text-width (or (engine.element-text text-id) "")
                                                             (metrics.get :font-body) (or (. f.fonts :body) 0))))]
        (engine.set-element-rect (. entry.plus :root) (- (+ x w) inset size)
                                 (+ y frame.PANE-PADDING (math.floor (/ (- frame.PANE-TITLE-HEIGHT size) 2)))
                                 size size)
        (engine.set-element-rect entry.empty empty-x empty-y empty-w empty-h)
        (engine.set-element-rect text-id (+ empty-x (math.floor (/ (- empty-w text-w) 2))) empty-y text-w row))))
  f)

(fn set-title [f shown]
  "Kopf des linken Bereichs: der Name des offenen Dokuments, gekürzt vor dem „+“ und, solange ein Spiel läuft, vor dem
  Umschalter „Szene | Laufend“ (sonst läge der Titel unter den Knöpfen)."
  (let [id (. f.ids "scene-tree.title")
        text (title-text f shown)
        toggles (and f.running f.running.toggles)
        reserve (if (and toggles toggles.shown toggles.rect) (+ (. toggles.rect 3) (metrics.get :gap)) 0)
        (_ _ pane-w) (areas.pane-rect f :scene-tree)]
    ;; Neu gekürzt, wenn sich Text oder Platz ändern (der Platz auch mit der Breite des Bereichs, solange der Umschalter
    ;; steht; ohne ihn ruft place nach jeder Aufteilung, und der Platz ist der bisherige).
    (when (and id (or (not= text f.side-title) (not= reserve f.side-title-reserve)
                      (and (> reserve 0) (not= pane-w f.side-title-width))))
      (set f.side-title text)
      (set f.side-title-reserve reserve)
      (set f.side-title-width pane-w)
      (let [(x _y w _h) (areas.pane-rect f :scene-tree)
            room (math.max 1 (- w (* 2 frame.PANE-INSET) (plus-width)
                               (metrics.get :gap) reserve))]
        ;; Passt nicht einmal ein Zeichen mit „…“, bleibt der Kopf ohne Titel (der Umschalter hat Vorrang).
        (let [short (elided text room (metrics.get :font-heading) (. f.fonts :heading))]
          (engine.set-element-text id (if (> (engine.text-width short (metrics.get :font-heading) (. f.fonts :heading)) room)
                                          ""
                                          short)))))))

(fn apply [f]
  "Zeigt den Baum des offenen Dokuments und blendet Leerzustand und „+“ entsprechend; nur bei Änderung (kein
  Aufwand in ruhigen Schritten)."
  (let [root (document-root f)
        shown (view f)
        empty (= shown nil)
        project (and f.project true)
        entry f.side-buttons]
    ;; Auch das Öffnen des Projekts zählt: Nach „Öffnen“ über die Startseite stand hier weiter „Kein Projekt geöffnet.“
    ;; samt gesperrter Knöpfe, weil sich am Leerzustand selbst nichts änderte.
    (when (or (not= shown f.side-view) (not= root f.side-scene-root) (not= empty f.side-empty)
              (not= project f.side-project))
      (set f.side-view shown)
      (set f.side-scene-root root)
      (set f.side-empty empty)
      (set f.side-project project)
      (each [_ other (ipairs [clips-tree-root material-list-root scene-tree-root])]
        (let [id (other f)]
          ;; Nur den Baum des offenen Dokuments zeigen; ein abgelöstes Dokument lässt seinen Baum verborgen stehen.
          (when id (engine.set-element-hidden id (not= id root)))))
      (when (and f.ids "scene-tree.text")
        ;; Ohne Dokument steht der Leerzustand mit eigenem Text; der Platzhalter des Bereichs bleibt leer (er hält
        ;; weiter den Fokus und den Treffer des Bereichs), sonst stünde „Kein Projekt geöffnet.“ zweimal untereinander.
        (engine.set-element-text (. f.ids "scene-tree.text") ""))
      (when entry
        ;; Das „+“ legt eine Entity an; neben der Liste der Animationen gibt es dafür nichts.
        (engine.set-element-hidden (. entry.plus :root) (or (not (= shown :scene)) (not= nil (clips-tree-root f))
                                                          (not= nil (material-list-root f))))
        (engine.set-element-hidden entry.empty (not empty))
        (when empty
          (engine.set-element-text (. f.ids "scene-tree.empty.text")
                                   (t (if f.project :app.side.no_scene :app.frame.no_project_dot)))
          ;; Beide Wege brauchen ein Projekt (Öffnen und Anlegen lösen Befehle aus, die es verlangen); ohne Projekt
          ;; stehen sie nicht gesperrt da, sondern fehlen (die Startseite in der Mitte führt weiter).
          (basic.set-enabled entry.open (and f.project true))
          (basic.set-enabled entry.new (and f.project true))
          (engine.set-element-hidden (. entry.open :root) (not f.project))
          (engine.set-element-hidden (. entry.new :root) (not f.project)))
        (when (not empty)
          ;; Fokus ohne Tastatur nicht im Filterfeld des Baums lassen: Sonst fiele der Fokus beim
          ;; Verbergen des Platzhalters auf das Filterfeld, das nach F5 neu entsteht und dann mit sichtbarem
          ;; Rahmen den Fokus behielte. Ein mit der Tastatur gesetzter Fokus bleibt.
          (let [focused (engine.focused-element)
                pane (. f.pane-ids :scene-tree)]
            (when (and focused (not= 64 (bit.band (engine.element-state focused) 64))
                       (= (engine.element-role focused) "body")
                       (let [parent-of (fn inside [e depth]
                                         (if (or (not e) (> depth 12)) false
                                             (= e pane) true
                                             (inside (engine.element-parent e) (+ depth 1))))]
                         (parent-of focused 0)))
              (engine.release-focus)))
          ;; Mit offenem Dokument gehören die Wege nicht in die Ansicht (der Platzhalter ist dann meist verborgen;
          ;; zeigt ihn ein Werkzeugreiter mit eigenem Text, stünden sie sonst darunter).
          (engine.set-element-hidden (. entry.open :root) true)
          (engine.set-element-hidden (. entry.new :root) true))
        (empty-lib.place f :view))
      (set-title f shown)
      (place f)))
  f)

{: scene-tree-root : material-list-root : project-tree-root : document-root : view : build : place : apply
 : title-text : set-title}
