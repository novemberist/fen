;; Leiste der 3D-Ansicht des Editors: eine Zeile über dem Bild mit den
;; Gruppen Werkzeug, Raum und Einrasten, Navigation, Kamera und Darstellung. Jeder Knopf ist ein Befehl des Registers
;; (editor_commands); die Leiste ist nur eine zweite Sicht darauf, Menü und Palette bleiben vollständig. Hier steht die
;; Oberfläche (Knöpfe, Popover, Menüs, Statistik); Zustand und Befehle liegen in editor_scene.fnl, das den Zugang über
;; `configure` reicht (Tabelle `api`).
;;
;;   (viewbar.configure {:run (fn [id]) :snap (fn []) :set-snap (fn [on]) :set-step (fn [name value]) :speed (fn [])
;;                       :set-speed (fn [value]) :shown (fn [name]) :toggle-shown (fn [name]) :helper (fn [name])
;;                       :toggle-helper (fn [name]) :texts (fn [id])})
;;   (let [bar (viewbar.create f {:parent pane :rect [x y w h] :area [w h]})]
;;     (viewbar.refresh bar ctx)            ; Zustände der Knöpfe (nur bei geänderter Revision aufrufen)
;;     (viewbar.place bar [x y w h] parent) ; Lage und Elternteil
;;     (viewbar.remove bar))
;;
;; Phase 1 (nur Fennel im Editor): Werkzeug (Auswählen, Verschieben, Drehen, Skalieren), Raum, Einrasten mit
;; Schrittweiten, Kreisen/Fliegen/Gehen mit Schwerkraft, Auswahl einpassen, Kameramenü (Ansichten, alles einpassen,
;; Tempo), Raster und Anzeigen (Griffe, Umriss, Hilfslinien, Statistik). Orthografische Projektion, Drahtgitter und
;; „ohne Licht“ brauchen die Engine und stehen bis zum Bedarf eines Spiels nicht in der Leiste.
(local engine (require :engine))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local barlib (require :ui_widgets_window_bar))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local popups (require :ui_widgets_popups))
(local menus (require :ui_widgets_menus))
(local window (require :ui_widgets_window))
(local widgets-theme (require :ui_widgets_theme))
(local commands (require :editor_commands))
(local {: t} (require :lang))

(local ICON 16)         ; Symbol in dp
;; Eine Leistenrolle über allen Dokumenten. Die Knöpfe haben die Maße der übrigen Leisten (Skript, Material, Umgebung):
;; Symbolknöpfe `:toolbar-button-width` im Quadrat (18 × 18 mit 4 dp Luft in der 26er-Leiste), Abstand `:gap`, links
;; `:padding`.
(fn button-w [] (metrics.get :toolbar-button-width))
(fn button-h [] (metrics.get :toolbar-button-width))
(local ARROW-W 12)      ; Pfeilteil neben einem Knopf
(local ARROW-ICON 10)
(local GROUP-GAP 9)     ; Breite des Trenners zwischen den Gruppen

(local TOOLS [:tool.select :tool.move :tool.rotate :tool.scale])
(local STATS-REFRESH 15) ; Schritte zwischen zwei Aktualisierungen der Statistik

;; Zugang zum Zustand der Anwendung (kommt von editor_scene beim Laden; F5 setzt ihn neu).
(var api {})

(fn configure [table-of-functions]
  (set api table-of-functions)
  true)

(fn keytext [command]
  "Kürzeltext eines Befehls aus der Anwendung (Register oder Einzeltaste der Leiste); ohne Anmeldung keiner."
  (and api.shortcut (api.shortcut command)))

(fn tool [command symbol hint]
  {:symbol symbol :on-click "viewbar" :hint hint :shortcut (keytext command) :command command :width (button-w)
   :tool true :menu-text hint})

(fn button [command symbol hint]
  {:symbol symbol :on-click "viewbar" :hint hint :shortcut (keytext command) :command command :width (button-w)
   :menu-text hint})

(fn switch [command symbol hint]
  "Reiner Schalter (an/aus): „an“ ist eine neutrale Fläche der Leiter mit Rahmen, nicht der Akzent der Wahl."
  {:symbol symbol :on-click "viewbar" :hint hint :shortcut (keytext command) :command command :width (button-w)
   :switch true :menu-text hint})

(fn arrow [popover hint menu-text]
  {:symbol "chevron-down" :symbol-size ARROW-ICON :on-click "viewbar" :hint hint :menu-text menu-text
   :popover popover :width ARROW-W :gap-before 0})

(fn separator []
  {:kind :separator :width GROUP-GAP})

(fn items []
  "Einträge in der Folge der Wichtigkeit: was bei schmaler Ansicht zuerst in den Überlauf wandert, steht rechts.
  „Neue Entity“ sitzt im Kopf des Szenenbaums, nicht in dieser Leiste."
  [(tool "tool.select" "select" (t :app.viewbar.select))
   (tool "tool.move" "move" (t :app.viewbar.move))
   (tool "tool.rotate" "rotate-rings" (t :app.viewbar.rotate))
   (tool "tool.scale" "scale" (t :app.viewbar.scale))
   (separator)
   (switch "tool.local" "space-global" (t :app.viewbar.space))
   (switch "tool.snap" "snap" (t :app.viewbar.snap))
   (arrow :snap (t :app.viewbar.snap_steps_hint) (t :app.viewbar.snap_steps_menu))
   (separator)
   ;; Die Navigationsart ist eine Wahl (eins aus drei) wie das Werkzeug; sie trägt Akzent und Linie wie dort.
   (tool "view.orbit" "orbit-cam" (t :app.viewbar.orbit))
   (tool "view.fly" "fly" (t :app.viewbar.fly))
   (tool "view.walk" "walk" (t :app.viewbar.walk))
   (switch "view.gravity" "gravity" (t :app.viewbar.gravity))
   (separator)
   (button "scene.focus" "fit-selection" (t :app.viewbar.fit_selection))
   (arrow :camera (t :app.viewbar.camera_hint) (t :app.viewbar.camera_menu))
   (separator)
   (switch "view.raster" "grid-on" (t :app.viewbar.grid))
   {:symbol "eye" :on-click "viewbar" :hint (t :app.viewbar.show_hint) :popover :show
    :menu-text (t :app.viewbar.show_menu) :width (button-w)}])

(fn scaled [size]
  (math.floor (+ 0.5 (* size (engine.ui-scale)))))

(fn command-of [record]
  (and record record.item record.item.command))

(fn set-icon [record name]
  "Wechselt das Symbol eines Knopfs (der Raum zeigt den Zustand, in den ein Klick wechselt, nicht den jetzigen)."
  (when (and record record.icon (not= record.symbol name))
    (let [visual (engine.element-visual record.icon)]
      (when (and visual (engine.set-box-symbol visual name (scaled ICON)))
        (set record.symbol name)))))

;;; Zustandssprache: Eine Wahl (Werkzeug, Navigationsart: eins aus mehreren) trägt die Rolle :choice, ein Schalter
;;; (an/aus) die Rolle :button-flat. Beide zeigen „gewählt/an“ gleich: die neutrale Stufe `:toggle` mit dem Akzent am Symbol (`:symbol-on-toggle`), keine
;;; Akzentfläche in der Leiste (Akzent nur für Auswahl und Fokus). Beides kommt aus dem Thema; keine eigene Linie, kein
;;; eigener Rand.

(fn mark-tool [record on]
  (when (not= record.marked on)
    (set record.marked on)
    (engine.set-element-style record.root (window.role-of :choice))
    (when (and record.icon (engine.element? record.icon))
      (engine.set-element-style record.icon (window.role-of :symbol-on-toggle))
      (engine.set-element-selected record.icon on))))

(fn mark-switch [record on]
  (when (not= record.marked on)
    (set record.marked on)
    (engine.set-element-style record.root (window.role-of :button-flat))
    (basic.set-selected record on)
    (when (and record.icon (engine.element? record.icon))
      (engine.set-element-style record.icon (window.role-of :symbol-on-toggle))
      (engine.set-element-selected record.icon on))))

(fn refresh [bar ctx]
  "Zustände aller Knöpfe aus dem Register: gewählt (an), gesperrt, Symbol des Raums. Bauarbeit nur bei Änderung."
  (each [command record (pairs bar.records)]
    (when (not= (type command) :string) nil)
    (let [item record.item]
      (when (and item item.command)
        (if item.tool
            (let [on (commands.checked? item.command ctx)]
              (mark-tool record on)
              (basic.set-selected record on))
            item.switch
            (mark-switch record (commands.checked? item.command ctx))
            (basic.set-selected record (commands.checked? item.command ctx)))
        (basic.set-enabled record (commands.enabled? item.command ctx)))))
  (let [space (. bar.records "tool.local")]
    (when space
      (set-icon space (if (= ctx.scene-space :local) "space-local" "space-global"))))
  bar)

;;; Aufbau

(fn create [f options]
  "Baut die Leiste unter options.parent: :rect [x y Breite Höhe] (Höhe `:toolbar-height`), :area [Breite Höhe]."
  (let [list (items)
        toolbar (barlib.toolbar {:parent options.parent :rect options.rect :area options.area :items list
                                 :icon-size ICON :button-height (button-h) :button-width (button-w) :skip-separators true
                                 ;; Überlauf als Knopf „⋮“ in voller Knopfbreite wie
                                 ;; das Menü der Werkzeugleiste in Unity.
                                 :overflow-width (button-w)
                                 :overflow-symbol "more"})
        bar {:toolbar toolbar :records {} :parent options.parent :f f :stats-step 0}]
    (engine.set-element-style toolbar.root (window.role-of :toolbar))
    (engine.set-element-clip toolbar.root true)
    (ui.note-name toolbar.root "viewbar")
    (ui.note-name toolbar.overflow.root "viewbar.overflow")
    (each [index item (ipairs list)]
      (when (not= item.kind :separator)
        (let [record (. toolbar.buttons index)]
          (set record.item item)
          (when item.command
            (tset bar.records item.command record)
            (ui.note-name record.root (.. "viewbar." item.command)))
          (when item.popover
            (tset bar.records (.. "popover:" (tostring item.popover)) record)
            (ui.note-name record.root (.. "viewbar.popover." (tostring item.popover)))))))
    bar))

(fn alive? [bar]
  "Ob die Leiste samt Wurzel noch im Elementspeicher steht. Ein gelöstes Szenenfenster nimmt seine Leiste mit; wird es
  angedockt, ist sie fort, und der nächste Aufbau baut sie neu."
  (and bar bar.toolbar bar.toolbar.root (engine.element? bar.toolbar.root)))

(fn place [bar rect parent]
  "Setzt Lage und Elternteil; die Leiste rechnet ihre Knöpfe bei geänderter Größe selbst neu. Ohne lebende Wurzel
  bleibt sie stehen; der Aufrufer baut sie dann neu (place-bar in editor_scene)."
  (when (alive? bar)
    (let [root bar.toolbar.root]
      (when (and parent (not= (engine.element-parent root) parent))
        (engine.set-element-parent root parent))
      (engine.set-element-rect root (. rect 1) (. rect 2) (. rect 3) (. rect 4))
      (engine.set-element-hidden root false)
      ;; rect ist das eben gesetzte Rechteck; die Leiste liest es nicht noch einmal.
      (barlib.toolbar-layout bar.toolbar rect)
      (when (and bar.stats bar.stats.root (engine.element? bar.stats.root) parent
                 (not= (engine.element-parent bar.stats.root) parent))
        (engine.set-element-parent bar.stats.root parent))))
  bar)

(fn hide [bar parent]
  "Verbirgt die Leiste (und ihre Statistik) und hängt sie an parent zurück. Das muss vor dem Entfernen eines gelösten
  Fensters geschehen: Die Leiste hängt in dessen Inhalt und ginge sonst mit."
  (when (alive? bar)
    (let [root bar.toolbar.root
          stats (and bar.stats bar.stats.root)]
      (when (and parent (engine.element-parent root) (not= (engine.element-parent root) parent))
        (engine.set-element-parent root parent))
      (engine.set-element-hidden root true)
      (when (and stats (engine.element? stats))
        (when (and parent (engine.element-parent stats) (not= (engine.element-parent stats) parent))
          (engine.set-element-parent stats parent))
        (engine.set-element-hidden stats true)))))

(fn close-popover [bar]
  (when (and bar bar.popover)
    (let [entry bar.popover]
      (when entry.open (popups.close entry nil))
      (popups.remove entry))
    (set bar.popover nil)))

(fn remove [bar]
  (when bar
    (close-popover bar)
    (when bar.stats (when (engine.element? bar.stats.root) (engine.remove-element bar.stats.root)))
    (when (engine.element? bar.toolbar.root) (engine.remove-element bar.toolbar.root))))

;;; Popover: Einrasten

;; Maße aus `ui_metrics`: Feldhöhe, Abstand und Innenabstand des
;; Themas, die Beschriftungsspalte mit dem Platz für die längste Beschriftung.
(fn popover-metrics []
  (let [field (metrics.get :field-height)
        gap (metrics.get :gap)
        pad (metrics.get :padding)]
    {: field : gap : pad :step (+ field gap) :label-w 100 :field-w 100}))

(fn row-y [m py index] (+ py m.pad (* index m.step)))

(fn popover-height [m rows] (+ (* 2 m.pad) (* rows m.field) (* (- rows 1) m.gap)))

(fn popover-width [m] (+ (* 2 m.pad) m.label-w m.gap m.field-w))

(fn open-snap [bar anchor]
  "Popover des Einrastens: an/aus und die drei Schrittweiten (Verschieben in Metern, Drehen in Grad, Skalieren)."
  (close-popover bar)
  (let [f bar.f
        m (popover-metrics)
        width (popover-width m) height (popover-height m 5)
        entry (popups.open {:anchor anchor :area [f.width f.height] :size [width height] :content []
                            :panel-style :popup :panel-layout :free :name "viewbar.snap"
                            :watches [:basic :form]})
        panel entry.panel
        (px py) (engine.element-rect panel)
        (on move angle scale) (api.snap)
        font (widgets-theme.sans-font)
        body (metrics.get :font-body)
        field-x (+ px m.pad m.label-w m.gap)]
    (set bar.popover entry)
    (basic.check {:parent panel :rect [(+ px m.pad) (row-y m py 0) (- width (* 2 m.pad)) m.field]
                  :text (t :app.viewbar.snap_with_key {:key (or (keytext "tool.snap") "")}) :checked on
                  :on-change "viewbar-snap-on"})
    (basic.label {:parent panel :rect [(+ px m.pad) (row-y m py 1) (- width (* 2 m.pad)) m.field]
                  :text (t :app.viewbar.step_title) :role :dim})
    (each [index spec (ipairs [{:name (t :app.viewbar.step_move) :value move :min 0.01 :max 1000 :step 0.05
                                :callback "viewbar-snap-move"}
                               {:name (t :app.viewbar.step_rotate) :value angle :min 1 :max 180 :step 1
                                :callback "viewbar-snap-rotate"}
                               {:name (t :app.viewbar.step_scale) :value scale :min 0.01 :max 10 :step 0.01
                                :callback "viewbar-snap-scale"}])]
      (let [y (row-y m py (+ index 1))]
        (basic.label {:parent panel :rect [(+ px m.pad) y m.label-w m.field] :text spec.name})
        ;; Zahlenfelder wie Godot: ▴▾ ohne Leiste. Die Schranken der Schrittweiten sind technisch (Verschieben bis
        ;; 1000 m), eine Leiste darüber stünde fast leer; die drei Felder sehen gleich aus.
        (form.number {:parent panel :rect [field-x y m.field-w m.field] :value spec.value :min spec.min
                      :max spec.max :step spec.step :on-change spec.callback :font font :size body :arrows :spin})))
    entry))

;;; Popover: Tempo

(fn open-speed [bar anchor]
  (close-popover bar)
  (let [f bar.f
        m (popover-metrics)
        width (popover-width m) height (popover-height m 1)
        entry (popups.open {:anchor anchor :area [f.width f.height] :size [width height] :content []
                            :panel-style :popup :panel-layout :free :name "viewbar.tempo"
                            :watches [:basic :form]})
        panel entry.panel
        (px py) (engine.element-rect panel)
        font (widgets-theme.sans-font)
        body (metrics.get :font-body)]
    (set bar.popover entry)
    (basic.label {:parent panel :rect [(+ px m.pad) (row-y m py 0) m.label-w m.field] :text (t :app.viewbar.speed_label)})
    (form.number {:parent panel :rect [(+ px m.pad m.label-w m.gap) (row-y m py 0) m.field-w m.field] :value (api.speed)
                  :min 0.5 :max 40 :step 0.5 :on-change "viewbar-speed" :font font :size body
                  ;; Zahlenfelder wie Godot: Tempo hat einen echten Bereich, also die Leiste.
                  :arrows :bar})
    entry))

;;; Menüs: Kamera und Anzeigen

(local VIEWS [["view.front" :front] ["view.back" :back] ["view.right" :right] ["view.left" :left]
              ["view.top" :top] ["view.bottom" :bottom]])

(local HELPERS [[:bodies :helper_bodies] [:zones :helper_zones] [:nav :helper_nav] [:probes :helper_probes]
                [:lights :helper_lights] [:shadows :helper_shadows] [:hit-zones :helper_hit_zones]
                [:paths :helper_paths] [:senses :helper_senses] [:rooms :helper_rooms]
                [:contacts :helper_contacts]])

(fn open-menu [bar anchor menu-items action]
  (close-popover bar)
  (let [f bar.f
        (x y _ h) (engine.element-rect anchor)]
    (menus.context {:point [x (+ y h)] :area [f.width f.height] :items menu-items
                    :font (. f.fonts :body) :size (metrics.get :font-body) :on-action action
                    :band-under true})))

(local PROJECTIONS ["view.3d" "view.ortho-top" "view.ortho-front" "view.ortho-side" "view.quad"])

(fn camera-items [ctx]
  "Kameramenü wie das Ansichtsmenü des Viewports in Godot: Projektion und Teilung (3D, oben, vorn, seitlich, vier),
  dann die Blickrichtungen, Einpassen und Tempo. Beschriftung und Haken aus dem Register."
  (let [result []]
    (each [_ id (ipairs PROJECTIONS)]
      (let [command (commands.find id)]
        (when command
          (table.insert result {:id id :label command.label :shortcut (keytext id)
                                :enabled (commands.enabled? id ctx) :checked (commands.checked? id ctx)}))))
    (table.insert result {:separator true})
    (each [_ view (ipairs VIEWS)]
      (table.insert result {:id (. view 1) :label (t (.. "app.viewbar.view_" (tostring (. view 2)))) :shortcut (keytext (. view 1))
                            :enabled (commands.enabled? (. view 1) ctx)}))
    (table.insert result {:separator true})
    (table.insert result {:id "scene.focus" :label (t :app.viewbar.fit_selection) :shortcut (keytext "scene.focus")
                          :enabled (commands.enabled? "scene.focus" ctx)})
    (table.insert result {:id "view.fit-all" :label (t :app.viewbar.fit_all) :shortcut (keytext "view.fit-all")
                          :enabled (commands.enabled? "view.fit-all" ctx)})
    (table.insert result {:separator true})
    (table.insert result {:id "tempo" :label (t :app.viewbar.speed_menu)})
    result))

(fn show-items [ctx]
  (let [helpers []]
    (each [_ helper (ipairs HELPERS)]
      (table.insert helpers {:id (.. "helper:" (tostring (. helper 1))) :label (t (.. "app.viewbar." (tostring (. helper 2))))
                             :checked (api.helper (. helper 1))}))
    [{:id "view.gizmo" :label (t :app.viewbar.show_gizmo) :checked (api.shown :gizmo)}
     {:id "view.selection-outline" :label (t :app.viewbar.show_outline) :checked (api.shown :outline)}
     {:label (t :app.viewbar.show_helpers) :items helpers}
     {:id "view.stats" :label (t :app.viewbar.show_stats) :checked (api.shown :stats)}
     {:separator true}
     {:id "view.raster" :label (t :app.viewbar.grid) :shortcut (keytext "view.raster") :checked (= ctx.scene-grid true)}]))

(fn command-ids [ctx]
  "Kennungen aller Befehle, die die Leiste zeigt: Knöpfe, Kameramenü und Anzeigen (für die Prüfung, dass jeder Befehl
  in Menü oder Leiste einen Platz hat). Bauarbeit, nicht je Schritt."
  (let [result []
        add (fn add [list]
              (each [_ item (ipairs list)]
                (when (and item.command (commands.find item.command)) (table.insert result item.command))
                (when (and item.id (commands.find item.id)) (table.insert result item.id))
                (when item.items (add item.items))))]
    (add (items))
    (add (camera-items ctx))
    (add (show-items ctx))
    result))

(fn open-popover [bar item record ctx]
  "Knopf mit Pfeil oder „Anzeigen“: öffnet Popover oder Menü am Knopf."
  (let [kind item.popover]
    (if (= kind :snap) (open-snap bar record.root)
        (= kind :camera) (open-menu bar record.root (camera-items ctx) "viewbar-camera")
        (open-menu bar record.root (show-items ctx) "viewbar-show"))))

;;; Statistik: ein kleines Feld oben links im Bild

(fn stats-create [bar parent font size]
  (let [ids {}
        root (ui.build-under [:box {:id "view.stats" :style :popup :layout :stack :rect [0 0 260 22]
                                     :pointer {:ignore true} :hidden true}
                               [:text {:id "view.stats.text" :text "" :style :body :font font :size size
                                       :margin [8 0 8 0] :align-y :center :pointer {:ignore true}}]]
                              {:parent parent :ids ids})]
    (set bar.stats {:root root :text (. ids "view.stats.text")})
    bar.stats))

(fn stats-place [bar view-rect]
  (let [stats bar.stats]
    (when (and stats stats.root (engine.element? stats.root))
      (engine.set-element-rect stats.root (+ (. view-rect 1) 8) (+ (. view-rect 2) 8) 330 22))))

(fn stats-text []
  (t :app.viewbar.stats {:ms (string.format "%.1f" (engine.frame-time :frame))
                         :entities (string.format "%d" (engine.frame-count :entities))
                         :visible (string.format "%d" (engine.frame-count :visible))
                         :batches (string.format "%d" (engine.frame-count :batches))
                         :triangles (string.format "%d" (engine.stream-stat :triangles))}))

(fn stats-step [bar on]
  "Zeigt oder verbirgt das Feld und frischt es alle STATS-REFRESH Schritte auf (ein Text, kein Tabellenbau)."
  (let [stats bar.stats]
    (when (and stats (engine.element? stats.root))
      (engine.set-element-hidden stats.root (not on))
      (when on
        (set bar.stats-step (+ bar.stats-step 1))
        (when (>= bar.stats-step STATS-REFRESH)
          (set bar.stats-step 0)
          (engine.set-element-text stats.text (stats-text)))))))

;;; Rückrufe

(fn clicked [bar record ctx]
  "Klick auf einen Knopf: ein Befehl des Registers oder ein Popover/Menü."
  (let [item record.item]
    (when item
      (if item.popover (open-popover bar item record ctx)
          item.command (api.run item.command)))))

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (let [keys (icollect [_ view (ipairs VIEWS)] (.. "app.viewbar.view_" (tostring (. view 2))))]
    (each [_ helper (ipairs HELPERS)] (table.insert keys (.. "app.viewbar." (tostring (. helper 2)))))
    keys))

{: configure : create : place : hide : remove : refresh : clicked : open-speed : open-snap : close-popover
 : stats-create : stats-place : stats-step : items : command-ids : alive? : label-keys}
