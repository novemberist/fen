;; Teil von editor.fnl: Rahmen und Aufteilung (Teiler, Bereiche, Leisten, Statuszeile, Konsole, unterer Bereich mit
;; den Reitern Projekt und Konsole), Maße bei Größenwechsel. Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local theme (require :ui_theme))
(local rect-source (require :ui_widgets_rect))
(local layout (require :ui_widgets_window_layout))
(local barlib (require :ui_widgets_window_bar))
(local basic (require :ui_widgets_basic))
(local tab-mark (require :ui_tab_mark))
(local console-marks (require :editor_console_marks))
(local console-log (require :ui_widgets_editor_console))
(local source (require :ui_source))
(local keys (require :editor_keys))
(local frame (require :editor_frame))
(local session-lib (require :editor_session))
(local docs-ui (require :editor_documents))
(local panes (require :editor_panes))
(local code-ui (require :editor_code))
(local play (require :editor_play))
(local pui (require :editor_project_ui))
(local scene-ui (require :editor_scene))
(local material-ui (require :editor_material))
(local model-ui (require :editor_model))
(local env-ui (require :editor_environment))
(local graph-ui (require :editor_animgraph))
(local dock (require :editor_dock))
(local areas (require :editor_areas))
(local bar (require :editor_bar))
(local side (require :editor_side))
(local empty (require :editor_empty))
(local settings (require :editor_settings))
(local {:frame-state frame-state :log-key log-key :message-text message-text :set-message set-message :log log :settings-name settings-name :line-height line-height :surface-size surface-size :shortcut-text shortcut-text :ui-size ui-size :callbacks callbacks :save-repl-history save-repl-history :display-shortcut display-shortcut} (require :editor_app_state))

;;; Aufteilung

(fn set-pane-ids [f]
  (set f.pane-ids {:scene-tree (. f.splitters :main :first)
                   ;; Die Ansicht ist die obere Fläche der Mitte, darunter der
                   ;; untere Bereich; der Inspektor reicht rechts über die volle Höhe.
                   :view (. f.splitters :bottom :first)
                   :inspector (. f.splitters :side :first)
                   ;; Die zweite Fläche des Seitenteilers trägt nur noch die Textvorschau; der
                   ;; Inspektor füllt die rechte Spalte, solange sie zu ist. Kein eigener Fokusbereich mehr.
                   :preview (. f.splitters :side :second)
                   ;; Der untere Bereich trägt die Reiter Projekt und Konsole.
                   :console (. f.splitters :bottom :second)}))

(fn place-pane [f name]
  "Setzt Kopfzeile und Inhalt eines Bereichs in seine Fläche. Im Ansichtsbereich liegt unter dem Titel die
  Reiterleiste der Dokumente. Szenenbaum und Ansicht tragen mit Projekt beziehungsweise Startseite eine
  Statuszeile und darunter Baum oder Startseite; ohne sie füllt der Platzhalter die Fläche. Das
  Wurzelelement des Bereichsinhalts füllt die Fläche, damit auch die Kennung `name.root` in ihrem Container liegt."
  (let [(x y w h) (areas.pane-rect f name)
        inset frame.PANE-INSET
        text (. f.ids (.. name ".text"))
        ;; Im Ansichtsbereich entfällt der leere Kopfstreifen; Reiter und Inhalt beginnen an der Oberkante.
        offset (if (= name :view) f.doc-band frame.PANE-HEAD)
        line (line-height)
        under (+ y offset line (metrics.get :gap))
        rest (math.max 60 (- h (- under y)))]
    (when (. f.ids (.. name ".root"))
      (engine.set-element-rect (. f.ids (.. name ".root")) x y w h))
    ;; Das Kopfband führt den Titel (Stapel, `:align-y :center`); das native Layout setzt die Zeile mittig. Im
    ;; Ansichtsbereich gibt es keinen Titel mehr, sonst blieb über den Reitern ein leerer Streifen.
    (if (= name :view)
        (engine.set-element-hidden (. f.ids (.. name ".header")) true)
        (engine.set-element-hidden (. f.ids (.. name ".header")) false))
    (engine.set-element-rect (. f.ids (.. name ".header")) (+ x inset) (+ y frame.PANE-PADDING)
                             (math.max 1 (- w (* 2 inset))) frame.PANE-TITLE-HEIGHT)
    (if (and (= name :view) f.start)
        (do
          (engine.set-element-rect text (+ x inset) (+ y offset) (math.max 1 (- w (* 2 inset))) line)
          (pui.set-start-rect f.start [(+ x inset) under (math.max 1 (- w (* 2 inset))) rest]))
        ;; Der Platzhalter steht mittig und gedämpft (editor_empty), ein leerer füllt die Fläche.
        (empty.place f name))))

(fn place-documents [f]
  "Reiterzeile über der Ansicht; rechts davon der Knopf des ablenkungsfreien Modus (wie Godot)."
  (let [distraction (require :editor_distraction_free)]
    (when (and f.docs (> f.doc-band 0))
      (let [(x y w h) (areas.pane-rect f :view)]
        (docs-ui.set-rect f.docs [(+ x frame.PANE-INSET) y
                                  (math.max 60 (- w (* 2 frame.PANE-INSET) (distraction.reserve f))) f.doc-band])))
    (distraction.place-button f)))

(fn place-status [f]
  (let [area f.area
        rect (. area :status)]
    (engine.set-element-rect (. f.status :root) (. rect 1) (. rect 2) (. rect 3) (. rect 4))))

(fn place-bars [f]
  ;; Die Anker der .ui-Aufteilung tragen die Leisten; das native Layout setzt ihre Rechtecke.
  (when f.bar
    (set f.bar.area [f.width f.height]))
  (bar.place f)
  ;; Die Statusabschnitte verteilen sich über die Breite; ihr Baum wird beim Breitenwechsel neu gebaut
  ;; (sync-area, nach apply-layout).
  (when f.status
    (place-status f)
    (barlib.status-layout f.status)))

(fn bottom-open? [f]
  (areas.visible? f.settings :bottom))

(fn bottom-tab [f]
  (or f.settings.bottom-tab :project))

(fn tab-width [f text size]
  "Breite eines Reiters: Textbreite der Schrift des Themas plus der waagerechte Innenabstand der Rolle."
  (math.ceil (+ (engine.text-width text size (. f.fonts :body)) (* 2 (metrics.get :padding)))))

(fn build-bottom [f size]
  "Baut die beiden Reiter Projekt und Konsole in die Kopfzeile des unteren Bereichs (einmal; F5-fest in
  engine.state). Sie tragen dasselbe Aussehen wie die Dokumentreiter über der Mitte (Rollen :tab-strip und :tab):
  Band als Hintergrund, je Reiter ein Kasten mit Beschriftung, der aktive mit :selected. Ein Klick auf den aktiven
  Reiter klappt den Bereich zu, ein Klick auf den anderen wechselt. Der Klick kommt als Ereignis über f.routes
  (wie bei den Dokumentreitern über ihren Wächter)."
  (when (not f.bottom-tabs)
    (let [parent (. f.pane-ids :console)
          ;; Die Reiter tragen die Höhe der Dokumentreiter (`:tab-height` 26), nicht die der Bereichsköpfe (24):
          ;; Sie stehen in derselben Rolle `:tab` und sollen gleich hoch aussehen.
          height (metrics.get :tab-height)
          project-text (t :app.side.project)
          console-text (t :app.frame.cmd_console)
          ;; Der Reiter „Zeitleiste“ neben Projekt und Konsole (wie Godots Animation-Panel).
          timeline-text (t :app.timeline.tab)
          project-w (tab-width f project-text size)
          console-w (tab-width f console-text size)
          timeline-w (tab-width f timeline-text size)
          ;; Das Band liegt hinter den Reitern: erst bauen, dann die Reiter darüber.
          strip (ui.build-under [:box {:id "bottom.band" :style :tab-strip
                                       :rect [0 0 1 height] :pointer {:ignore true}}]
                                {:parent parent :ids f.ids :routes f.routes})
          tab (fn [name text callback]
                (let [id (.. "bottom.tab." name)
                      root (ui.build-under [:box {:id id :style :tab :layout :stack :rect [0 0 1 height]
                                                  :pointer {:hit true} :focusable true
                                                  :on-event callback}
                                            [:text {:id (.. id ".title") :text text :style :tab :padding 0
                                                    :align-x :center :align-y :center
                                                    :pointer {:ignore true}}]]
                                           {:parent parent :ids f.ids :routes f.routes})]
                  {:root root :label (. f.ids (.. id ".title"))}))]
      (set f.bottom-tabs {:project (tab :project project-text "bottom-project")
                          :console (tab :console console-text "bottom-console")
                          :timeline (tab :timeline timeline-text "bottom-timeline")
                          :strip strip
                          ;; Gestaltungssystem: Akzentlinie oben am gewählten Reiter (ui_tab_mark), nach den Reitern.
                          :mark (tab-mark.create parent)
                          :widths {:project project-w :console console-w :timeline timeline-w}}))))

(fn ensure-search-tab [f]
  "Reiter „Suche“ hinter Projekt und Konsole, erst beim ersten „In Dateien suchen“ (wie Godots
  „Suchergebnisse“); ohne ihn bleiben Reiterleiste und Kopfzeile des Projektbrowsers wie zuvor."
  (let [tabs f.bottom-tabs]
    (when (and tabs (not tabs.search))
      (let [parent (. f.pane-ids :console)
            height (metrics.get :tab-height)
            text (t :app.find.tab)
            id "bottom.tab.search"
            root (ui.build-under [:box {:id id :style :tab :layout :stack :rect [0 0 1 height]
                                        :pointer {:hit true} :focusable true :on-event "bottom-search"}
                                  [:text {:id (.. id ".label") :text text :style :tab :padding 0
                                          :align-x :center :align-y :center :pointer {:ignore true}}]]
                                 {:parent parent :ids f.ids :routes f.routes})]
        (set tabs.search {:root root :label (. f.ids (.. id ".label"))})
        (tset tabs.widths :search (tab-width f text (metrics.get :font-body)))
        ;; Die Akzentlinie liegt über den Reitern: nach dem neuen Reiter neu anlegen.
        (when (and tabs.mark (engine.element? tabs.mark)) (engine.remove-element tabs.mark))
        (set tabs.mark (tab-mark.create parent))
        ;; Der Projektbrowser lässt links Platz für die Reiter (seine Kopfzeile teilt die Zeile mit ihnen).
        (when f.tree
          (set f.tree.tabs-width (+ f.tree.tabs-width (. tabs.widths :search) (metrics.get :gap)))
          (set f.tree.rect nil))))
    (and tabs tabs.search)))

(fn place-bottom-tabs [f]
  (let [tabs f.bottom-tabs]
    (when tabs
      (let [(x y w _h) (areas.pane-rect f :console)
            gap (metrics.get :gap-small)
            ;; Reiterhöhe des Themas (26), wie die Dokumentreiter über der Mitte; das Band wächst mit.
            height (metrics.get :tab-height)]
        (var bx (+ x frame.PANE-INSET))
        (engine.set-element-rect tabs.strip x (+ y frame.PANE-PADDING) w height)
        (each [_ name (ipairs [:project :console :timeline :search])]
          (when (. tabs name)
            (let [record (. tabs name)
                  width (. tabs.widths name)
                  on (= (bottom-tab f) name)]
              (engine.set-element-rect (. record :root) bx (+ y frame.PANE-PADDING) width height)
              ;; Punkt ungesehener Fehler oder Warnungen im Reiter Konsole.
              (when (= name :console) (console-marks.place f tabs bx (+ y frame.PANE-PADDING) width height))
              (when on (tab-mark.place tabs.mark bx (+ y frame.PANE-PADDING) width))
              (engine.set-element-selected (. record :root) on)
              (engine.set-element-selected record.label on)
              (set bx (+ bx width gap)))))))))

(fn place-bottom [f]
  "Rechtecke der Reiter und der Inhalte des unteren Bereichs. Sichtbar ist der gewählte Reiter, solange der Bereich
  offen ist; bei geschlossenem Bereich bleibt nur die Reiterleiste stehen."
  (place-bottom-tabs f)
  (let [open (bottom-open? f)
        tab (bottom-tab f)
        inset frame.PANE-INSET
        (x y w h) (areas.pane-rect f :console)
        ;; Der Projektbrowser trägt die Reiter in seiner Kopfzeile; seine Fläche beginnt deshalb schon am
        ;; oberen Innenabstand.
        rect [(+ x inset) (+ y frame.PANE-PADDING) (math.max 1 (- w (* 2 inset)))
              (math.max 40 (- h frame.PANE-PADDING inset))]
        tree-shown (and open (= tab :project))
        console-shown (and open (= tab :console))]
    (when f.tree
      (let [root (and f.tree (. f.tree :root))]
        (if tree-shown
            (do
              (when (and root (engine.element? root)) (engine.set-element-hidden root false))
              (let [old (. f.tree :rect)]
                ;; Unveränderte Fläche nur melden: Ein anderer Teiler wurde gezogen.
                (if (and old (= (. old 1) (. rect 1)) (= (. old 2) (. rect 2))
                         (= (. old 3) (. rect 3)) (= (. old 4) (. rect 4)))
                    (pui.mark-tree-laid f.tree)
                    (pui.set-tree-rect f.tree rect))))
            (when (and root (engine.element? root)) (engine.set-element-hidden root true)))))
    (when f.console
      (let [root (. f.console :root)]
        (when (and root (engine.element? root))
          (if console-shown
              (do
                (console-log.set-rect f.console (areas.console-rect f))
                (set f.console-rect (areas.console-rect f))
                (engine.set-element-hidden root false))
              (engine.set-element-hidden root true)))))
    ;; Reiter „Suche“ (In Dateien suchen), sobald es ihn gibt.
    ((. (require :editor_find_in_files) :place) f)
    ;; Reiter „Zeitleiste“ (Titel, leerer Zustand, Widget); verbirgt sich bei anderem Reiter selbst.
    ((. (require :editor_timeline_view) :place) f)))

(fn apply-layout [f preserve-sidebar drag]
  "Setzt Rahmen, Teiler, Leisten und Bereichsinhalte aus der jetzigen Oberfläche und den Teilerlagen. Die Flächen
  verteilt das native Layout (Zeilen/Spalten mit Mindestmaßen); das Skript setzt die festen Maße der Teiler und
  legt danach die Inhalte in die nun gültigen Rechtecke. Läuft bei Größenwechsel und nach jedem Teilerzug, nicht in
  ruhigen Schritten. preserve-sidebar (Vorgabe an) lässt bei einer Größenänderung die Breite der Seitenleiste
  stehen; ein Teilerzug (false) nimmt die Lage aus den Einstellungen."
  (let [(width height) (surface-size)
        area (frame.layout width height f.settings.splits f.settings.panes)
        content-h (math.max 0 (- height (frame.head-height f.settings.panes)
                                  (frame.status-height f.settings.panes)))
        tree-on (areas.visible? f.settings :sidebar)
        side-on (or (areas.visible? f.settings :inspector) (and f.pane-open true))
        ;; Ist der Szenenbaum aus, bekommt die Mitte seinen Platz: Der rechte
        ;; Teiler reicht dann über die ganze Breite, `split.right` bleibt die Breite der Mitte bei sichtbarem Baum
        ;; (offset rechnet um), und die Breite der Seitenleiste bleibt stehen.
        offset (if tree-on 0 (+ (. area :main :position) frame.DIVIDER))
        right-w (+ offset (math.max 0 (- width (. area :main :position) frame.DIVIDER)))
        ;; Der Seitenteiler hält die Breite der Seitenleiste fest und lässt die Ansicht wachsen: Die Einstellung
        ;; nennt die Breite der ersten Fläche (Mitte) bei der Lage, bei der sie geschrieben wurde. Bei einer
        ;; Größenänderung oder wenn der Baum aus- oder eingeblendet wird, bleibt die gemerkte Breite der Seitenleiste.
        old-sidebar (and f.area f.area.sidebar-w)
        right-position (if (and (not= preserve-sidebar false) old-sidebar (>= old-sidebar 0))
                           (frame.split-position :right (- right-w frame.DIVIDER old-sidebar) right-w)
                           (frame.split-position :right (+ (. area :right :position) offset) right-w))]
    (tset area :right :position right-position)
    (set area.right-extent right-w)
    (set area.sidebar-w (math.max 0 (- right-w right-position frame.DIVIDER)))
    (set f.area area)
    ;; Rahmenrechtecke der Teiler für `sync-splitters`: Der rechte Teiler füllt den Bereich rechts des Szenenbaums;
    ;; der untere liegt in der Mitte (Ansicht über dem unteren Bereich), der Seitenteiler in der Seitenleiste
    ;; . Mitte und Seitenleiste folgen der erhaltenen Breite der Seitenleiste, nicht
    ;; der Rechnung von frame.layout (die kennt die Erhaltung nicht).
    ;; Ausgeblendete Bereiche (Szenenbaum, Seitenleiste; auch im ablenkungsfreien Modus) geben ihren Platz ab: Der
    ;; Rahmen des rechten Teilers reicht dann bis an den linken Rand, die Mitte bis an den rechten.
    (let [right (if tree-on (. area :right :rect) [0 (. area :content 2) width (. area :content 4)])
          center-w (if side-on right-position (. right 3))
          sidebar-x (+ (. right 1) right-position frame.DIVIDER)
          sidebar-w area.sidebar-w
          area-roots {:main (. area :main :rect) :right right
                      :bottom [(. right 1) (. right 2) center-w (. right 4)]
                      :side [sidebar-x (. right 2) sidebar-w (. right 4)]}]
    (rect-source.forget)
    (set f.width width)
    (set f.height height)
    (engine.set-element-rect f.root 0 0 width height)
    ;; Lage der vier Teiler aus den Einstellungen, an die jetzige Ausdehnung geklemmt; die festen Maße setzt das
    ;; Layout. Die zweite Fläche wächst, der Griff bleibt seine Stärke.
    (layout.set-native-position (. f.splitters :main) (. area :main :position) width)
    (layout.set-native-position (. f.splitters :bottom) (. area :bottom :position) content-h)
    (layout.set-native-position (. f.splitters :right) right-position right-w)
    (layout.set-native-position (. f.splitters :side) (. area :side :position) content-h)
    (engine.ui-layout)
    ;; Der Teilerrahmen ist frei; sein `body` (Zeile/Spalte) folgt dem Rahmen, ehe die Bereiche ihre
    ;; Rechtecke lesen. `sync-splitters` nimmt die Teiler aus dem Lesecache (nur diese; die übrigen Leser behalten
    ;; ihren Cache) und setzt Rahmen und Trefferzonen nach. Bei einem Teilerzug ist der äußere Rahmen unverändert; die
    ;; Fläche des gezogenen Teilers setzt `splitter-layout` schon, der zweite Durchgang nach `areas.apply` folgt.
    (when (not drag) (layout.sync-splitters area-roots))
    ;; Erst die sichtbaren Bereiche (Nachbarn füllen), dann die Rechtecke der Inhalte aus dem neuen Layout lesen.
    ;; Sichtbarkeit und grow ändern die Flächen; der Rahmen (frei) und die Zonen folgen in einem zweiten Durchgang.
    (areas.apply f)
    (engine.ui-layout)
    ;; Auch beim Zug: die Seitenleiste und der Seitenteiler verschieben sich in x, ihr Rahmen muss folgen.
    (layout.sync-splitters area-roots)
    (set-pane-ids f)
    (place-bars f)
    (each [_ name (ipairs [:scene-tree :view :inspector])]
      (when (areas.visible? f.settings (case name :scene-tree :sidebar _ name))
        (place-pane f name)))
    (side.place f)
    (place-documents f)
    ;; Ein offener Dialog liest die Fläche aus derselben Tabelle; so bleibt er bei jeder Fenstergröße mittig
    ;; und im Fenster (der Dialogschritt rechnet dann neu).
    (when (and f.docs f.docs.area)
      (tset f.docs.area 1 width)
      (tset f.docs.area 2 height))
    (scene-ui.place f)
    (material-ui.place f)
    (model-ui.place f)
    (env-ui.place f)
    (graph-ui.place f)
    (when (areas.pane-open? f) (panes.resize f.pane (areas.pane-area f)))
    (place-bottom f)
    (side.apply f)
    (engine.ui-layout)
    ;; Flächen gelöster Reiter und des angedockten Werkzeugs folgen der neuen Aufteilung.
    (when f.dock (dock.layout-all f)))))

(fn areas-context []
  "Was editor_areas für das Umschalten braucht (einmal je Befehl, nicht je Schritt)."
  {:apply-layout (fn [ed] (apply-layout ed))
   :save-settings (fn [frame] (settings.save frame settings-name))
   :message set-message
   :touched (fn [ed] (set ed.revision (+ ed.revision 1)))
   :callbacks callbacks})

(fn rebuild-console [f]
  "Baut die Konsole neu (das Modul setzt die Rechtecke beim Anlegen; ein Größenwechsel braucht einen Neubau).
  Ist der Bereich zu oder liegt der Reiter Projekt vorn, bleibt der alte Baum stehen und versteckt."
  (if (not f.console-open)
      (do (when f.console (engine.set-element-hidden (. f.console :root) true))
          nil)
      (let [rect (areas.console-rect f)]
        (when f.console (engine.remove-element (. f.console :root)))
        (set f.console (console-log.create {:parent (. f.pane-ids :console) :rect rect
                                            :font (. f.fonts :mono) :size (metrics.get :font-mono) :rows 512
                                            ;; Textfarbe der Palette (view-text des Themas), nicht die Vorgabe
                                            ;; des Zellrasters (violett, auf hellem Grund kaum lesbar).
                                            :fore 0
                                            ;; Umschalter je Art; der Zustand steht in
                                            ;; editor.settings (`console.hidden`), Leeren leert auch die Sammlung, aus
                                            ;; der ein Neubau die Zeilen nachspielt.
                                            :kinds true :label-font (. f.fonts :body)
                                            :hidden (or f.settings.console-hidden [])
                                            :on-kinds (fn [hidden]
                                                        (set f.settings.console-hidden hidden)
                                                        (settings.save f settings-name))
                                            :on-clear (fn [] (set f.messages []))
                                            ;; Klick auf einen Fehler mit Datei und Zeile öffnet die
                                            ;; Quelle im Skripteditor an dieser Zeile.
                                            :on-link (fn [link]
                                                       (let [(ok cause) (code-ui.open-line f link)]
                                                         (when (not ok)
                                                           (set-message f (t :app.play.link_failed
                                                                             {:path (tostring link.path)
                                                                              :cause (tostring cause)})))))
                                            ;; Fennel-Eingabe nur im Entwicklungsmodus; der Verlauf steht
                                            ;; unter build/saves/ und wird nach jeder Auswertung fortgeschrieben.
                                            :repl {:history (or f.repl-history [])
                                                   :on-history (fn [history] (save-repl-history f history))
                                                   :eval (when (engine.eval-available?)
                                                           (fn [source] (engine.eval source)))}}))
        (each [_ line (ipairs f.messages)] (console-log.append f.console (message-text line)))
        (when (> (length f.messages) 0) (console-log.scroll-to-end f.console))
        (set f.console-rect rect)
        (engine.set-element-hidden (. f.console :root) false))))

;;; Statuszeile

(local STATUS-GAP 24)

(fn status-widths [width]
  ;; Höchstbreiten der fünf Abschnitte (Projekt, Dokument, Auswahl, Spiel, Meldung). Die Zellen sind nicht
  ;; starr: Jeder Abschnitt nimmt die Breite seines Texts
  ;; (`status-cells`), höchstens diesen Anteil; leere fallen fort, die Meldung nimmt den Rest. Die Zwischenräume
  ;; (`STATUS-GAP`) und die beiden Ränder gehen zuerst ab, sonst ragte der letzte Abschnitt über den Fensterrand.
  (let [inner (math.max 200 (- width (* 2 frame.PANE-INSET) (* 4 STATUS-GAP)))
        part (fn [share] (math.max 90 (math.floor (+ 0.5 (* inner share)))))]
    [(part 0.2) (part 0.5) (part 0.2) (part 0.15) (part 0.5)]))

(fn line-total [value]
  "Zahl der Zeilen eines Texts (wie editor_session: ein abschließender Zeilenwechsel beginnt keine neue Zeile)."
  (if (= value "")
      0
      (let [(_ breaks) (string.gsub value "\n" "")]
        (if (= (string.sub value -1) "\n") breaks (+ breaks 1)))))

(fn document-status [f]
  "Dateiangabe des aktiven Dokuments, das Wichtige vorn, weil die Statuszeile am Ende kürzt: Pfad,
  bei einem Skript Zeile und Spalte der Marke, Merker („ungespeichert“), dann Zeilen und Bytes. Die Art der Datei
  steht nicht mehr darin: Sie wiederholte die Endung („scenes/arena.scene · scene“)."
  ;; Zeigt der Materialreiter die Ebene einer Knotengruppe, nennt die Zeile deren Datei (sie wird
  ;; bearbeitet, gespeichert oder nicht).
  (let [entry (and f.session (or (material-ui.level-entry f) (session-lib.active f.session)))]
    (if (not entry)
        (t :app.frame.document_none)
        (let [value (or (session-lib.text entry) "")
              marks (.. (if (session-lib.dirty? entry) (t :ed.session.mark_unsaved) "")
                        (if (session-lib.changed? entry) (t :ed.session.mark_changed) "")
                        (if (session-lib.reloaded? f.session entry) (t :ed.session.mark_reread) ""))]
          ;; „1 Zeile“ im Singular.
          (t (if (= (line-total value) 1) :app.frame.document_status_one :app.frame.document_status)
             {:path entry.path :position (or (code-ui.status-line f) "") :marks marks
              :lines (line-total value) :bytes (length value)})))))

(fn front-selection [f]
  "Die gemeinsame Auswahl, wenn sie zum vorderen Dokument gehört, sonst nil. Sonst nennte die Statuszeile mit „Kiste“
  in `arena.scene` gewählt und einem anderen Reiter vorn „Auswahl Kiste“, während Baum und
  Inspektor nichts zeigten. Godot hält die Auswahl je Szenenreiter; Anzeige, Baum und Inspektor stimmen überein. Eine
  Auswahl ohne Dokument (ohne #) gilt immer."
  (let [sel (panes.selection)
        path (and sel (sel:match "^(.-)#"))
        entry (and path f.session (session-lib.active f.session))]
    (when (and sel (or (not path) (and entry (= entry.path path))))
      sel)))

(fn selection-label [f]
  "Der Name der Auswahl statt der Kennung („Auswahl cb511ab2e7fe“ ist kein Text für Menschen). Eine Szene
  liefert den Namen ihres Blocks; andere Auswahlen bleiben der Auswahlpfad."
  (let [sel (panes.selection)]
    (when sel
      (let [(path rest) (sel:match "^(.-)#(.+)$")]
        (if path
            (let [entry (session-lib.find-entry f.session path)
                  key (and rest (rest:match "^([^/]+)"))
                  block (and entry key (= entry.doc.format :scene)
                             ((. (require :ui_widgets_editor_model) :block-of) entry.doc.data key))]
              (or (and block block.name) (panes.selection-fragment sel)))
            (panes.selection-fragment sel))))))

(fn elided [text width size font]
  "Kürzt text am Ende mit „…“, bis er in width passt (hart abgeschnitten stünde etwa „… 2184 Bytes ·
  ungespeiche“)."
  (if (<= (engine.text-width text size font) width)
      text
      (do
        (var shown text)
        (while (and (> (length shown) 1) (> (engine.text-width (.. shown "…") size font) width))
          (set shown (shown:sub 1 (- (length shown) 1)))
          (while (and (> (length shown) 0)
                      (let [byte (shown:byte -1)] (and (>= byte 128) (< byte 192))))
            (set shown (shown:sub 1 (- (length shown) 1)))))
        (.. shown "…"))))

(fn repeats-document? [f text]
  "Ob die Meldung nur Öffnen oder Anlegen des aktiven Dokuments wiederholt („Szene: scenes/arena.scene“, „geöffnet:
  …“, „angelegt: …“): Die Dateiangabe steht schon im Dokumentabschnitt. Die Konsole
  behält die Meldung."
  (let [entry (and f.session (session-lib.active f.session))
        path (and entry entry.path)]
    (and path (or (= text (t :app.scene.msg_scene {:path path})) (= text (t :app.frame.opened {:path path}))
                  (= text (t :app.environment.opened {:path path})) (= text (t :app.new.created {:path path}))))))

(fn status-cells [texts widths size font inner]
  "Breiten der Abschnitte nach ihrem Text (Zellen nicht starr): Projekt, Auswahl und Spiel nehmen ihre
  natürliche Breite bis zu ihrem Anteil, die Dateiangabe danach, was bleibt, ohne der Meldung ihre ersten 160 dp zu
  nehmen; die Meldung bekommt den Rest. Leere Abschnitte haben die Breite 0."
  (let [natural (fn [index]
                  (let [text (. texts index)]
                    (if (= text "") 0
                        (math.min (. widths index) (+ 8 (math.ceil (engine.text-width text size font)))))))
        cells [(natural 1) 0 (natural 3) (natural 4) 0]
        message (. texts 5)
        gaps (* STATUS-GAP (- (accumulate [n 0 _ text (ipairs texts)] (if (= text "") n (+ n 1))) 1))
        room (- inner (math.max 0 gaps) (. cells 1) (. cells 3) (. cells 4))
        reserve (if (= message "") 0 (math.min 160 (+ 8 (math.ceil (engine.text-width message size font)))))]
    (tset cells 2 (if (= (. texts 2) "") 0 (math.max 0 (math.min (natural 2) (- room reserve)))))
    (tset cells 5 (if (= message "") 0 (math.max 0 (- room (. cells 2)))))
    cells))

(fn update-status [f]
  "Setzt die fünf Abschnitte. Leere Abschnitte fallen fort (Breite 0, ohne Zwischenraum), die übrigen nehmen die
  Breite ihres Texts; zu langer Text wird **am Ende** mit „…“ gekürzt (die Kürzung in der Mitte lieferte
  Unlesbares wie „t… Zeilen“). Die ganze Meldung steht als Hinweis beim Überfahren. Ohne sichtbare frische Meldung
  zeigt die fünfte Zelle den Fehlerstand des Materials vorn, ihr Hinweis alle Gründe."
  (when f.status
    (let [dash (t :app.frame.dash)
          empty-text? (fn [text] (or (= text "") (= text dash) (= text (t :app.play.status_none))))
          message (let [text (or f.message "")] (if (or (empty-text? text) (repeats-document? f text)) "" text))
          faults (or (and (= message "") (material-ui.status-reasons f)) [])
          fault-text (if (= (length faults) 0) ""
                         (t (if (= (length faults) 1) :app.material.status_error_one :app.material.status_errors)
                            {:n (length faults)}))
          texts (let [document (if (or (not f.session) (= (session-lib.count f.session) 0))
                                   ""
                                   (document-status f))
                      selection (if (front-selection f)
                                    (t :app.frame.selection
                                       {:what (or (selection-label f)
                                                  (panes.selection-fragment (panes.selection)))})
                                    "")
                      playing (play.status-text f.play)]
                  (icollect [_ text (ipairs [(or f.project "") document selection playing
                                             (if (= message "") fault-text message)])]
                    (if (empty-text? text) "" text)))
          size (metrics.get :font-body)
          font (. f.fonts :body)
          inner (math.max 0 (- f.width (* 2 frame.PANE-INSET)))
          cells (status-cells texts (status-widths f.width) size font inner)]
      (each [index item (ipairs f.status.items)]
        (let [text (. texts index)
              width (. cells index)
              shown (if (= text "") "" (elided text (math.max 0 (- width 8)) size font))]
          (tset item :width width)
          (barlib.set-text f.status index shown)
          (when (= index (length texts))
            ;; Der Hinweis wird für sich verglichen; die Gründe wechseln auch bei gleichem Text der Zelle.
            (let [record (. f.status.records index)
                  hint (if (= fault-text "") text (table.concat faults "\n"))]
              (when (and record (not= record.status-hint hint))
                (set record.status-hint hint)
                ;; Ein offener Hinweis behielte die alten Gründe (anderer Reiter, Reparatur).
                (when record.hint-open (basic.hide-hint record))
                (basic.hint record hint))))))
      ;; Die Abschnitte folgen den neuen Breiten; last-width zurücksetzen, damit status-layout rechnet.
      (set f.status.last-width nil)
      (set f.status.last-height nil)
      (barlib.status-layout f.status))))

(fn note-faults [f]
  "Kommt im Material vorn mindestens ein Grund hinzu, bekommt die Konsole genau einen Eintrag der Art Fehler mit den
  neuen Gründen. Der Merker steht je Pfad am Editor und überdauert Schließen und Wiederöffnen."
  (let [reasons (material-ui.status-reasons f)]
    (when reasons
      (when (not f.material-said) (set f.material-said {}))
      (let [entry (session-lib.active f.session)
            path (session-lib.path entry)
            key (or path entry.doc)
            before (or (. f.material-said key) {})
            now (collect [_ reason (ipairs reasons)] (values reason true))
            added (icollect [_ reason (ipairs reasons)] (when (not (. before reason)) reason))]
        ;; Auch die leere Menge: Nach Reparatur und Strg+Z ist der Fehler wieder hinzugekommen.
        (tset f.material-said key now)
        (when (> (length added) 0)
          (let [text (table.concat added "; ")]
            (log f {:text (if path (.. path ": " text) text) :fore (theme.cell-index :error) :kind :error})))))))

(fn step-faults [f]
  "Je Schritt nach material-ui.sync. Verglichen werden nur Identitäten (Reiter vorn, Dokument und Übersetzung der
  gebauten Fläche), kein Text; erst eine Abweichung setzt Meldungszelle und Konsole nach."
  (let [entry (and f.session (session-lib.active f.session))
        s f.material
        doc (and s s.root-doc)
        compiled (and s s.compiled)]
    (when (or (not= f.faults-entry entry) (not= f.faults-doc doc) (not= f.faults-compiled compiled))
      (set f.faults-entry entry)
      (set f.faults-doc doc)
      (set f.faults-compiled compiled)
      (note-faults f)
      (update-status f))))

(fn build-status [f]
  (when f.status (engine.remove-element (. f.status :root)))
  (let [anchor (. f.ids "status-bar")
        _ (engine.set-element-layout anchor :stack)
        widths (status-widths f.width)
        items [{:text "" :width (. widths 1)}
               {:text "" :width (. widths 2)}
               {:text "" :width (. widths 3)}
               {:text "" :width (. widths 4)}
               {:text "" :width (. widths 5)}]]
    (set f.status-width f.width)
    (set f.status (barlib.status {:parent anchor
                                  :rect [0 (- f.height frame.STATUS-HEIGHT) f.width frame.STATUS-HEIGHT]
                                  :items items :gap STATUS-GAP}))
    (engine.set-element-clip (. f.status :root) true)
    ;; Die Meldung nimmt Treffer an, damit ihr voller Text beim Überfahren als Hinweis erscheint; die übrige
    ;; Statuszeile bleibt durchlässig (die Wurzel trägt kein ignore mehr, das den ganzen Teilbaum gesperrt hätte).
    (engine.set-element-pointer (. f.status :root) {})
    (let [message (. f.status.records (length f.status.records))]
      (when (and message message.root (engine.element? message.root))
        (engine.set-element-pointer message.root {:hit true})))
    ;; Ein langer Abschnitt (Dokument mit Pfad und Merkern) schneidet ab, statt den nächsten zu überdecken.
    (each [_ record (ipairs f.status.records)]
      (when (and record.root (engine.element? record.root)) (engine.set-element-clip record.root true)))
    ;; Rang in der Statuszeile wie VS Code. Dateiangabe und Auswahl stehen in
    ;; voller Textfarbe, Projektname (steht auch im Titel) und Meldung gedämpft (Rolle :dim); die Meldung verfällt.
    (let [dim (engine.style-role :dim)]
      (when dim
        (each [_ index (ipairs [1 5])]
          (let [record (. f.status.records index)]
            (when (and record record.label (engine.element? record.label))
              (engine.set-element-style record.label dim))))))
    ;; Die Abschnitte entstehen mit der Lage des Rechtecks; nach dem Bau ausdrücklich setzen, damit sie auch vor
    ;; dem nächsten Layout an ihrem Platz stehen.
    (barlib.status-layout f.status)
    (update-status f)))

(fn resize-status [f]
  "Neue Fensterbreite: Die Abschnitte der Statuszeile bekommen ihre Anteile, die Zeile selbst ein neues Rechteck;
  gebaut wird nichts."
  (when (and f.status (engine.element? (. f.status :root)))
    (let [widths (status-widths f.width)]
      (each [index width (ipairs widths)]
        (let [item (. f.status.items index)] (when item (tset item :width width))))
      (barlib.status-resize f.status 0 (- f.height frame.STATUS-HEIGHT) f.width frame.STATUS-HEIGHT))
    (set f.status-width f.width)
    (update-status f)))

(fn set-window-minimum [width]
  "Mindestmaß des Hauptfensters: frame.WINDOW-MINIMUM in dp, umgerechnet in die Einheiten
  des Systems über das Verhältnis von Fenster- zu Oberflächenbreite (Skalierung und Bildschirmdichte)."
  (let [(window-width _) (engine.window-size)
        [min-width min-height] frame.WINDOW-MINIMUM]
    ;; Ohne Fenster (--headless) ist die Fensterbreite 0; dann gibt es nichts zu begrenzen.
    (when (and window-width (> window-width 0) width (> width 0))
      (let [ratio (/ window-width width)]
        (engine.set-window-min-size (math.ceil (* min-width ratio)) (math.ceil (* min-height ratio)))))))

(fn sync-area [f]
  "Liest die Oberflächenmaße (dp) und die Skalierung je Schritt. Bei jeder Änderung von Breite, Höhe oder Skalierung
  werden Rahmen, Leisten, Konsole, Fenster und die Skripteditoren neu gesetzt; verglichen wird nicht nur die
  Breite, sonst bliebe eine reine Höhenänderung unsichtbar."
  (let [(width height) (surface-size)
        scale (engine.ui-scale)]
    ;; Das Mindestmaß gilt ab dem ersten Schritt und folgt jeder neuen Skalierung (eigener Merker: f.scale steht
    ;; beim Anlegen schon auf 1).
    (when (not= scale f.minimum-scale)
      (set f.minimum-scale scale)
      (set-window-minimum width))
    (when (or (not= width f.width) (not= height f.height) (not= scale f.scale))
      (set f.scale scale)
      (let [width-changed (not= width f.width)]
        (apply-layout f)
        ;; Eine fertige Statuszeile legt sich um, statt ihre elf Elemente je Breitenänderung neu zu bauen.
        (if f.status
            (when width-changed (resize-status f))
            (build-status f)))
      (code-ui.relayout f callbacks)
      (update-status f))))

;;; Rahmen, Leisten, Fenster

(fn adopt-splitter [f name key axis]
  "Nimmt die Teile einer `.ui`-Zeile als Teiler in die Liste des Moduls auf; die Lage kommt aus den Einstellungen.
  Der Teiler läuft im nativen Betrieb: Rahmen frei, im `body` eine Zeile/Spalte, erste Fläche mit festem Maß,
  Linie mit ihrer Stärke, zweite Fläche wächst; Mindestmaße stehen am Element, der Ausschnitt an beiden Flächen.
  Die Trefferzone (`.divider`) liegt als freies Kind hinter den Flächen über deren Kante. name ist der Name der
  `.ui`-Zeile (etwa \"splitter-main\"), key der Schlüssel der Einstellungen (:main)."
  (let [limits (. frame.minimums key)
        min-first (. limits 1)
        min-second (. limits 2)
        vertical (= axis :x)
        entry {:key key
               :root (. f.ids name)
               :body (. f.ids (.. name ".body"))
               :first (. f.ids (.. name ".first"))
               :gap (. f.ids (.. name ".gap"))
               :second (. f.ids (.. name ".second"))
               :divider (. f.ids (.. name ".divider"))
               :axis axis :position (. f.settings.splits key)
               :min-first min-first :min-second min-second :max-first nil
               :thickness frame.DIVIDER :hit frame.HIT :on-change "splitter" :native true :dragging false
               :active false :last-x nil :last-y nil :last-w nil :last-h nil}]
    ;; Der Rahmen ist frei; die Flächen verteilt das Layout in `body` (Zeile/Spalte).
    (engine.set-element-layout entry.root :free)
    (engine.set-element-layout entry.body :line)
    (engine.set-element-direction entry.body (if vertical :row :column))
    (engine.set-element-gap entry.body 0 0)
    (engine.set-element-padding entry.body 0 0 0 0)
    ;; Quer füllen beide Flächen; längs trägt die erste das feste Maß, die zweite den Rest.
    (engine.set-element-min-size entry.first (if vertical min-first 0) (if vertical 0 min-first))
    (engine.set-element-min-size entry.second (if vertical min-second 0) (if vertical 0 min-second))
    (engine.set-element-grow entry.second 1)
    (if vertical
        (engine.set-element-size entry.gap frame.DIVIDER -1)
        (engine.set-element-size entry.gap -1 frame.DIVIDER))
    (if vertical
        (engine.set-element-size entry.divider frame.HIT -1)
        (engine.set-element-size entry.divider -1 frame.HIT))
    ;; Der Zeiger folgt der Trennrichtung — oben/unten getrennte Flächen zeigen den senkrechten Zeiger,
    ;; links/rechts getrennte den waagerechten.
    (engine.set-element-pointer entry.divider {:hit true :drag true
                                               :cursor (if vertical :ew-resize :ns-resize)})
    ;; Die Trefferzone zeichnet nichts; die Linie im body trägt die Rolle :splitter.
    (engine.set-element-style entry.divider 0)
    (engine.set-element-style-property entry.divider 0 0 0 0 0)
    (engine.set-element-style-property entry.divider 2 0 0 0 0)
    (engine.set-element-clip entry.first true)
    (engine.set-element-clip entry.second true)
    (engine.set-element-focus entry.first {:focus-scope true})
    (engine.set-element-focus entry.second {:focus-scope true})
    (table.insert (. (layout.store) :splitters) entry)
    (tset f.splitters key entry)
    entry))

(fn nest-splitters [f]
  "Setzt die vier Teiler ineinander: Haupt → rechts (Mitte | Seitenleiste), in der Mitte unten (Ansicht über dem
  unteren Bereich), in der Seitenleiste Seite (Inspektor über der Textvorschau); so reichen Szenenbaum und Inspektor
  über die volle Höhe, wie in Godot. Die Zwischenflächen sind Stapel, damit der
  innere Teiler seine Fläche füllt; die eigentlichen Bereiche schneiden ihren Inhalt ab. Die erste Fläche des
  Hauptteilers ist der Szenenbaum selbst (kein Teiler mehr)."
  (let [main (. f.splitters :main)
        bottom (. f.splitters :bottom)
        right (. f.splitters :right)
        side (. f.splitters :side)]
    (each [_ wrapper (ipairs [main.second right.first right.second])]
      (engine.set-element-layout wrapper :stack)
      (engine.set-element-clip wrapper true))
    ;; Die Mitte (Ansicht über dem unteren Bereich) liegt über dem 3D-Bild: Ihre Zwischenfläche ist durchsichtig wie
    ;; die Ansicht selbst (editor_scene.build macht Ansicht und Hauptfläche durchsichtig), sonst deckte sie es ab.
    (engine.set-element-style-property right.first 0 0 0 0 0)
    (engine.set-element-parent right.root main.second)
    (engine.set-element-parent bottom.root right.first)
    (engine.set-element-parent side.root right.second)
    ;; Die sichtbaren Bereiche schneiden ihren Inhalt auf ihr Rechteck ab (Bildlauf bleibt, wo er steht).
    (each [_ pane (ipairs [main.first bottom.first bottom.second side.first side.second])]
      (engine.set-element-clip pane true))))


(fn shortcut-name [action]
  (.. "shortcut-" (tostring action)))

(fn shortcut-map [_f]
  "Aktion → Rückrufname für Menüpanels und die Wurzel (höchstens ein Kürzel je Schritt)."
  (let [mapping {}]
    (each [_ id (ipairs (keys.bound-commands))]
      (let [action (keys.action-of id)]
        (tset mapping action (shortcut-name action))))
    mapping))

(fn build-pane [f name title text]
  (let [surface (. f.pane-ids name)]
    ;; Der Bereichstitel steht in einem eigenen Kopfband (Stapel): So liegt die Zeile senkrecht mittig, und der
    ;; Platzhaltertext darunter beginnt an der Oberkante seines eigenen Rechtecks.
    (ui.build-under [:free {:id (.. name ".root") :rect [0 0 1 1]}
                      [:free {:id (.. name ".header") :layout :stack :rect [0 0 1 1]}
                       [:text {:id (.. name ".title") :text title :style :heading
                               :align-x :start :align-y :center :pointer {:ignore true}}]]
                      [:text {:id (.. name ".text") :text text :style :dim :size (ui-size) :wrap true
                              :focusable true :takes-arrows false :pointer {:hit true}}]]
                    {:parent surface :ids f.ids})
    (set (. f.placeholders name) (. f.ids (.. name ".text")))
    ;; Gleich das richtige Rechteck: ohne es misst der Text einmal auf 1 × 1 und bricht dort um.
    (place-pane f name)))

(fn pane-lines [f]
  (if f.project
      [[:scene-tree (t :app.side.scene) ""]
       [:view (t :app.frame.view) (t :app.frame.view_project)]
       [:inspector (t :app.frame.cmd_inspector) (t :app.frame.no_selection)]]
      [[:scene-tree (t :app.side.scene) (t :app.frame.no_project_dot)]
       ;; Ohne Projekt trägt die Startseite den Bereich.
       [:view (t :app.frame.start) ""]
       [:inspector (t :app.frame.cmd_inspector) (t :app.frame.no_project_dot)]]))

(fn view-hint [f]
  "Zweite Zeile des leeren Ansichtsbereichs mit Projekt: der Weg zu einer Szene samt Kürzel; gemerkt in
  f.view-hint-text für editor_empty.show-view."
  (set f.view-hint-text
       (when f.project
         (let [key (or (display-shortcut "file.open") "")
               key (if (= key "") (t :app.frame.cmd_open) key)]
           (if f.start-scene
               (t :app.frame.view_hint_start {:project f.project :scene f.start-scene :key key})
               (t :app.frame.view_hint {:project f.project :key key})))))
  f.view-hint-text)

(fn build-panes [f]
  (each [_ entry (ipairs (pane-lines f))]
    (build-pane f (. entry 1) (. entry 2) (. entry 3)))
  (empty.set-hint f :view (view-hint f))
  ;; Der untere Bereich trägt seine Reiter selbst (Projekt, Konsole); gebaut wird nur die Reiterleiste.
  (build-bottom f (ui-size)))

{:adopt-splitter adopt-splitter :apply-layout apply-layout :areas-context areas-context :build-bottom build-bottom :build-pane build-pane :build-panes build-panes :build-status build-status :ensure-search-tab ensure-search-tab :document-status document-status :nest-splitters nest-splitters :pane-lines pane-lines :view-hint view-hint :place-bars place-bars :place-bottom place-bottom :place-bottom-tabs place-bottom-tabs :place-documents place-documents :place-pane place-pane :place-status place-status :rebuild-console rebuild-console :set-pane-ids set-pane-ids :shortcut-map shortcut-map :shortcut-name shortcut-name :status-widths status-widths :step-faults step-faults :sync-area sync-area :update-status update-status}
