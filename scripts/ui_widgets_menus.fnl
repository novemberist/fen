;; Menüs auf dem Popup-Gerüst und den Grundelementen: Menüleiste, Menü und Untermenü, Kontextmenü und Menüknopf.
;; Das Panel selbst baut ui_widgets_menu_panel; das Popup (eigene Wurzel, Hintergrund, Klemmen, Escape, Schließen)
;; kommt aus ui_widgets_popups. Die Menüleiste öffnet ihre Menüs in einem Popup mit durchlässigem Hintergrund, damit
;; der Zeiger weiter über die Titel wandern und das Menü wechseln kann; Kontextmenü und Menüknopf sperren den
;; Hintergrund wie jedes Popup.
;;
;;   (local menus (require :ui_widgets_menus))
;;   (local leiste (menus.bar {:root root :routes routes :root-name :haupt :parent root
;;                             :rect [40 40 600 34] :font fonts.body :size 13 :on-action "menue-aktion"
;;                             :items [{:label "Datei" :items [{:id "neu" :label "Neu" :shortcut "Strg+N"}]}]}))
;;   (menus.button {:root root :routes routes :root-name :haupt :parent root :rect [40 100 140 34]
;;                  :text "Optionen" :items [...] :font fonts.body :on-action "menue-aktion"})
;;   (menus.context {:point [300 300] :items [...] :area [1280 720] :font fonts.body :on-action "menue-aktion"})
;;
;; Rückrufe sind Namen: (callback id eintrag) aus der Tabelle, die ui.step bekommt (F5). Tasten: Pfeile, Eingabe,
;; Leertaste, Home/Ende, Escape; Kürzel lösen wie sonst aus (die Menüleiste schließt dabei). Ein offenes Menü liegt in
;; engine.state.ui-widgets-menus und übersteht F5.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local popups (require :ui_widgets_popups))
(local panel (require :ui_widgets_menu_panel))
(local model (require :ui_widgets_menu_model))
(local metrics (require :ui_metrics))
(local pointer-units (require :ui_pointer_units))
(local theme (require :ui_theme))

(local KEY-RETURN 40)
(local KEY-ESCAPE 41)
(local KEY-SPACE 44)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local KEY-PAGE-UP 75)
(local KEY-PAGE-DOWN 78)

(fn store []
  "Zustand der Menüs in engine.state (F5): Leisten, Knöpfe und offene Menüs."
  (when (not engine.state.ui-widgets-menus)
    (set engine.state.ui-widgets-menus
         {:bars [] :buttons [] :entries {} :buttons-by-element {} :counter 0}))
  engine.state.ui-widgets-menus)

(fn next-counter []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    state.counter))

(fn step-number [] (engine.raw.engine_step_number))

(fn inside? [element root]
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn units-option []
  (if (= (engine.ui-units) :dp) :dp nil))

(fn call-action [menu item callbacks]
  (let [name menu.on-action
        callback (and name callbacks (. callbacks name))]
    (when callback (callback item.id item))))

;; --- Panels und Untermenüs ---

(fn child-panels [menu]
  "Liste der Panels des Menüs: Hauptpanel und offene Untermenüs."
  (let [result [menu.main]]
    (var current menu.main.child)
    (while current
      (table.insert result current)
      (set current current.child))
    result))

(fn panel-of [menu element]
  "Panel, in dem element liegt, oder nil."
  (var found nil)
  (each [_ record (ipairs (child-panels menu)) &until found]
    (when (inside? element record.panel) (set found record)))
  found)

(fn deepest [record]
  (var current record)
  (while current.child (set current current.child))
  current)

(fn select-index [record index]
  (panel.select-row record index)
  (when (> index 0) (panel.reveal record index))
  index)

(fn holder-of [root target]
  "Panel, dessen Untermenü target ist, oder nil."
  (var current root)
  (var found nil)
  (while (and current (. current :child) (not found))
    (if (= (. current :child) target)
        (set found current)
        (set current (. current :child))))
  found)

(fn move-active [record direction]
  (let [index (model.step record.plan.items record.active direction)]
    (when (> index 0) (select-index record index))
    index))

(fn close-child [menu record]
  (let [child record.child]
    (when child
      (set record.child nil)
      (for [i (length menu.entry.panels) 1 -1]
        (when (= (. menu.entry.panels i) child.panel) (table.remove menu.entry.panels i)))
      (when (engine.element? child.panel) (engine.remove-element child.panel)))))

(fn open-child [menu record index pointer]
  "Öffnet das Untermenü der Zeile index; pointer: vom Zeiger geöffnet (im Standardthema ohne gewählte Zeile)."
  (let [row (. record.rows index)]
    (if (or (not row) (not row.item.items))
        nil
        (do
          (when (and record.child (not= record.child.parent-index index)) (close-child menu record))
          (when (not record.child)
            (let [prefix (.. record.prefix ".u" (tostring index) "-" (tostring (next-counter)))
                  plan (panel.plan row.item.items {:prefix prefix :font menu.font :size menu.size
                                                   :area menu.area :max-height menu.max-height
                                                   :band-under menu.style-options.band-under
                                                   :item-role menu.style-options.item-role
                                                   :band-role menu.style-options.band-role
                                                   :arrows menu.style-options.arrows})
                  host (engine.element-parent menu.entry.panel)
                  child (panel.build-under plan host {:ids menu.entry.ids :routes menu.entry.routes})]
              (set child.parent-index index)
              (table.insert menu.entry.panels child.panel)
              (let [(rx ry rw _rh) (engine.element-rect row.box)
                    x (model.submenu-x rx rw plan.width (. menu.area 1) 8)
                    y (model.submenu-y (- ry 4) plan.height (. menu.area 2) 8)]
                (engine.set-element-rect child.panel x y plan.width plan.height)
                (panel.layout child))
              (set record.child child)
              (let [first (if (and pointer (theme.standard?) (not menu.style-options.band-role)) 0
                              (model.first-selectable plan.items))]
                (when (> first 0) (select-index child first)))))
          record.child))))

(fn mark-open [bar-record]
  "Färbt den Titel des offenen Menüs (Rolle :menu-title ausgewählt). Kasten und Beschriftung tragen die Auswahl; die
  Beschriftung nimmt damit die helle Textfarbe der Rolle auf dem Akzent (übrige Rollen auf Akzent im Adwaita-Thema),
  sonst stünde dunkler Text auf dem blauen Akzent."
  (let [index (if (and bar-record.open bar-record.index) bar-record.index 0)]
    (when (not= bar-record.marked index)
      (set bar-record.marked index)
      (each [i title (ipairs bar-record.titles)]
        (let [on (= i index)]
          (engine.set-element-selected title.box on)
          (when title.label (engine.set-element-selected title.label on)))))))

(fn open-submenu [menu index]
  "Öffnet das Untermenü der Zeile index im Hauptpanel (für Spielwiesen und Werkzeuge)."
  (open-child menu menu.main index))

(fn text-input-off [menu]
  "Tippen zum Suchen (:on-type): Der Textbetrieb, den das Menü eingeschaltet hat, endet mit ihm, solange kein Feld ihn hält."
  (when menu.text-input
    (set menu.text-input false)
    (let [text-state engine.state.ui-text]
      (when (not (and text-state text-state.active))
        (engine.set-text-input false)))))

(fn menu-closed [menu]
  "Räumt ein geschlossenes Menü auf; ein Druck am Auslöser wird beim nächsten Ereignis verworfen."
  (when (and menu (not menu.closed))
    (set menu.closed true)
    (text-input-off menu)
    (tset (. (store) :entries) menu.root nil)
    (let [host menu.host]
      (when (and host (= host.open menu))
        (set host.open nil)
        (when (not menu.programmatic)
          ;; Ob das Menü durch Überfahren aufging; ein Druck auf seinen Titel öffnet es dann wieder (watch-bar).
          (set host.suppress {:step (step-number) :hover (= menu.by-hover true)})
          (when menu.index (tset host.suppress :index menu.index)))
        (when (= host.kind :bar) (mark-open host))))))

(fn close-all [menu callbacks programmatic]
  "Schließt das Menü samt Untermenüs; programmatic unterdrückt das Nachklingen eines Drucks am Auslöser."
  (when (and menu (not menu.closed))
    (set menu.programmatic (not= programmatic false))
    (popups.close menu.entry callbacks)
    (popups.remove menu.entry)
    (menu-closed menu)))

;; --- Öffnen ---

(fn style-options [options]
  "Die Optionen des Aussehens, die plan weiterreicht (Auswahlband unter dem Text, Rolle der Zeilen, Überlaufpfeile)."
  {:band-under options.band-under :item-role options.item-role :band-role options.band-role
   ;; Überlaufpfeile sind Vorgabe; ein Menü, das höher ist als die Fläche, wird
   ;; nie still abgeschnitten (Pfeile oben und unten, Rad, Tasten). :overflow-arrows false schaltet sie ab.
   :arrows (not= false options.overflow-arrows)})

(fn open-popup [options]
  "Öffnet ein Menü als Popup. options: :anchor oder :rect, :items, :area, :font, :size, :max-height, :on-action,
  :backdrop, :place, :kind, :host, :index; für Anwendungsstile :band-under, :item-role, :band-role, :overflow-arrows
  (siehe ui_widgets_menu_panel), :width (feste Breite), :check false (ohne Hakenspalte); :active (Zeile, die beim
  Öffnen gewählt ist); :pointer (mit dem Zeiger geöffnet: im Standardthema keine Zeile gewählt); :on-type
  (Rückrufname: Getipptes schließt das Menü und geht als Text an den Rückruf, wie das Tippen im Hinzufügen-Menü von
  Blender; ohne die Angabe schließt Getipptes das Menü nicht)."
  (let [prefix (.. "menue-" (tostring (next-counter)))
        area options.area
        max-height (or options.max-height (- (. area 2) 16))
        plan (panel.plan options.items {:prefix prefix :font options.font :size options.size
                                        :area area :max-height max-height
                                        :width options.width :check options.check
                                        :band-under options.band-under :item-role options.item-role
                                        :band-role options.band-role :arrows (not= false options.overflow-arrows)})
        popup-options {:anchor options.anchor :rect options.rect :area area
                       :size [plan.width plan.height] :content plan.content :name prefix
                       :panel-style :menu :panel-layout :free :panel-takes-arrows true
                       :backdrop options.backdrop :outside :any :escape false :watch :menu
                       :panel-shortcuts options.shortcuts :ignore-press options.ignore-press
                       :place options.place}
        _ (when options.units (tset popup-options :units options.units))
        entry (popups.open popup-options)
        main (panel.attach plan entry {})
        menu {:root entry.root :entry entry :main main :area area :font options.font :size options.size
              :max-height max-height :on-action options.on-action :kind options.kind
              :host options.host :index options.index :closed false
              :style-options (style-options options)
              :on-type options.on-type :opened-step (step-number)}]
    ;; Tippen zum Suchen braucht den Textbetrieb (sonst liefert das Fenster keine Zeichen, nur Tasten).
    (when options.on-type
      (set menu.text-input true)
      (engine.set-text-input true))
    (tset (. (store) :entries) entry.root menu)
    (engine.set-element-pointer entry.panel {:hit true :wheel true})
    (panel.layout main)
    (engine.focus-element entry.panel)
    ;; Ein mit dem Zeiger geöffnetes Menü (:pointer) hebt im Standardthema keine Zeile hervor, bis der Zeiger eine
    ;; überfährt oder eine Taste wählt (wie Godot, Unity, Unreal und Blender); über die Tastatur oder vom Programm
    ;; geöffnet steht die erste Zeile gewählt. Menüs mit eigener Bandrolle (Anwendungsstil) und die Adwaita-Themen
    ;; behalten die erste Zeile.
    (let [first (or options.active
                    (if (and options.pointer (theme.standard?) (not options.band-role)) 0 (model.first-selectable plan.items)))]
      (when (> first 0) (select-index main first)))
    menu))

(fn activate [menu record callbacks]
  (let [row (. record.rows record.active)]
    (when (and row (model.selectable? row.item))
      (if row.item.items
          (open-child menu record record.active)
          (do
            (call-action menu row.item callbacks)
            (close-all menu callbacks true))))))

;; --- Menüleiste ---

(fn title-style [options] (or options.title-role :menu-title))

(fn bar-description [options]
  "Titel der Leiste: ein Kasten mit der Rolle :menu-title (Hover und Auswahl) und sein Text in derselben Rolle. Die
  Rolle gleicht vorerst dem Knopf und ist der Platz, an dem ein Thema Titel flacher stellen kann; die Höhe der Leiste
  muss dem Innenabstand so viel Platz lassen, dass der Text seine volle Höhe bekommt (sonst rechnete das Layout die
  Schrift herunter, etwa mit :menu-item bei 22 Höhe)."
  (let [prefix options.prefix
        root [:box {:id (.. prefix ".bar") :style :toolbar :layout :line :dir :row :gap 0
                    :rect options.rect}]]
    ;; Titel über die volle Höhe brauchen eine Leiste ohne Innenabstand.
    (when options.title-full-height (tset root 2 :padding [0 0 0 0]))
    (each [index item (ipairs options.items)]
      (let [title-id (.. prefix ".t" (tostring index))
            label-id (.. title-id ".label")
            props {:id title-id :style (title-style options) :layout :line :dir :row :align :center
                   :justify :center :pointer {:hit true} :focusable true :takes-arrows true}]
        (when item.width (tset props :width item.width))
        ;; Das offene Titelband läuft über die volle Höhe der Leiste.
        (when options.title-full-height (tset props :height (. options.rect 4)))
        (table.insert root
                      [:box props
                       [:text {:id label-id :text item.label :style (title-style options)
                               :font (or options.font 0) :size (or options.size (metrics.get :font-body))
                               :padding 0 :align-y :center}]])
        ))
    root))

(fn bar [options]
  "Menüleiste: Titel, Hover wechselt das offene Menü, Klick und Tastatur öffnen. options: :root :routes
  :root-name :parent :rect :items :font :size :area :on-action. Für Anwendungsstile: :title-role (Rolle der Titel,
  ohne Hover-Fläche, gewählt als Band), :title-full-height (Titel über die volle Höhe der Leiste) und die Optionen
  des Menüs aus open-popup (:band-under :item-role :band-role :overflow-arrows). Liefert den Eintrag."
  (let [opts (or options {})
        name (or opts.name (.. "leiste-" (tostring (next-counter))))
        prefix (.. name "-" (tostring (next-counter)))
        description (bar-description {:prefix prefix :rect (or opts.rect [0 0 600 (metrics.get :toolbar-height)])
                                      :items (or opts.items []) :font opts.font :size opts.size
                                      :title-role opts.title-role :title-full-height opts.title-full-height})
        ids (or opts.ids {})
        routes (or opts.routes {:shortcuts {} :edits {}})]
    (ui.build-under description {:parent opts.parent :ids ids :routes routes})
    (widgets.ensure-root (or opts.root-name :haupt) opts.root routes {:watch :menu-bar})
    (let [area (or opts.area
                   (let [(_ _ rw rh) (engine.element-rect opts.root)] [rw rh]))
          titles []
          by-element {}
          record {:kind :bar :name name :prefix prefix :root opts.root :routes routes
                  :box (. ids (.. prefix ".bar")) :ids ids :by-element by-element :titles titles
                  :items (model.normalize (or opts.items []))
                  :font opts.font :size opts.size :area area :on-action opts.on-action
                  :shortcuts opts.shortcuts :index 1 :open nil :suppress nil :marked 0
                  :style-options (style-options opts)}]
      (each [index item (ipairs (or opts.items []))]
        (let [title-id (.. prefix ".t" (tostring index))
              label-id (.. title-id ".label")]
          (table.insert titles {:box (. ids title-id) :label (. ids label-id) :item item})
          (when (. ids title-id) (tset by-element (. ids title-id) index))
          (when (. ids label-id) (tset by-element (. ids label-id) index))))
      (table.insert (. (store) :bars) record)
      record)))

(fn open-bar [bar-record index pointer hover]
  "Öffnet das Menü des Titels index; pointer: mit dem Zeiger geöffnet (Druck, Überfahren), dann ohne gewählte Zeile;
  hover: durch Überfahren eines anderen Titels bei offenem Menü."
  (let [title (. bar-record.titles index)
        item (. bar-record.items index)]
    (when (and title item)
      (when bar-record.open (close-all bar-record.open nil true))
      ;; Die Kürzel der Leiste bleiben stehen; das Panel trägt dieselben. Löste es eines aus, verbraucht das den Schritt
      ;; für alle Wurzeln (ui_focus.shortcuts), also läuft der Rückruf genau einmal.
      (let [menu (open-popup {:anchor title.box :area bar-record.area :items item.items
                              :font bar-record.font :size bar-record.size :on-action bar-record.on-action
                              :shortcuts bar-record.shortcuts :backdrop :ignore :place {:side :below :gap (metrics.get :gap-small) :align :left}
                              :kind :bar :host bar-record :index index :units (units-option) :pointer pointer
                              :band-under bar-record.style-options.band-under :item-role bar-record.style-options.item-role
                              :band-role bar-record.style-options.band-role
                              :overflow-arrows bar-record.style-options.arrows})]
        (set menu.by-hover (= hover true))
        (set bar-record.index index)
        (set bar-record.open menu)
        (mark-open bar-record)
        menu))))

(fn switch-bar [bar-record direction]
  (let [count (length bar-record.items)]
    (when (> count 0)
      (let [index (+ (% (+ bar-record.index direction count -1) count) 1)]
        (when bar-record.open (close-all bar-record.open nil true))
        (set bar-record.open nil)
        (open-bar bar-record index)))))

(fn title-index [bar-record target]
  (var current target)
  (var found 0)
  (for [_ 1 (engine.element-count) &until (or (> found 0) (not current))]
    (let [index (. bar-record.by-element current)]
      (if index (set found index) (set current (engine.element-parent current)))))
  found)

(fn focus-title [bar-record index]
  (let [title (. bar-record.titles index)]
    (when title (engine.focus-element title.box))))

(fn bar-focus-index [bar-record]
  "Titelindex unter dem Fokus der Leiste oder der offene Index."
  (let [focused (engine.focused-element)
        index (and focused (title-index bar-record focused))]
    (or (and (> (or index 0) 0) index) bar-record.index 1)))

(fn suppressed? [host]
  (let [suppress host.suppress
        current (step-number)]
    (when (and suppress (> current (+ suppress.step 1)))
      (set host.suppress nil))
    (and host.suppress (<= current (+ host.suppress.step 1)) host.suppress)))

(fn watch-bar [root-entry callbacks]
  "Wächter der Menüleiste: Hover wechselt, Druck öffnet, Tasten bedienen, Kürzel schließen."
  (let [state (store)]
    (each [_ bar-record (ipairs state.bars)]
      (when (= bar-record.root root-entry.root)
        (when (and bar-record.open (or (not bar-record.open.entry.open)
                                        (not (engine.element? bar-record.open.root))))
          (set bar-record.open nil)
          (mark-open bar-record))
        (when (and bar-record.close-after-shortcut bar-record.open)
          (set bar-record.close-after-shortcut nil)
          (close-all bar-record.open callbacks true))
        (when bar-record.open
          (each [i title (ipairs bar-record.titles)]
            (when (and (not= i bar-record.index)
                       (= (bit.band (engine.element-state title.box) 1) 1))
              (open-bar bar-record i true true))))
        (for [index 1 (engine.ui-event-count)]
          (let [(kind target _related button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)
                place (title-index bar-record target)]
            (if (= kind :pointer-enter)
                (when (and (> place 0) bar-record.open (not= place bar-record.index))
                  (open-bar bar-record place true true))
                (= kind :press)
                (when (and (> place 0) (= button 1))
                  (let [suppress (suppressed? bar-record)]
                    ;; Ein Druck auf den Titel, dessen Menü das Überfahren eben geöffnet hat, meint „dieses Menü“ und
                    ;; lässt es offen (sonst sähe, wer auf einen anderen Titel klickt, kein Menü). Nur ein Druck auf den
                    ;; Titel eines mit Druck geöffneten Menüs schließt es (Umschalten wie in VS Code und Windows).
                    (if (and suppress (= suppress.index place) (not suppress.hover))
                        (set bar-record.suppress nil)
                        (do (set bar-record.suppress nil)
                            (open-bar bar-record place true)))))
                (= kind :key)
                (when (> place 0)
                  (if (or (= key KEY-DOWN) (= key KEY-RETURN) (= key KEY-SPACE))
                      (when (not bar-record.open) (open-bar bar-record place))
                      (= key KEY-LEFT)
                      (do (focus-title bar-record (+ (% (+ place (length bar-record.items) -2)
                                                       (length bar-record.items)) 1))
                          (when bar-record.open (open-bar bar-record (bar-focus-index bar-record))))
                      (= key KEY-RIGHT)
                      (do (focus-title bar-record (+ (% place (length bar-record.items)) 1))
                          (when bar-record.open (open-bar bar-record (bar-focus-index bar-record))))))
                (= kind :shortcut)
                (when bar-record.open (set bar-record.close-after-shortcut true))
                nil)))))))

;; --- Menüknopf ---

(fn button-description [options]
  (let [prefix options.prefix
        box-id (.. prefix ".box")
        label-id (.. prefix ".label")
        arrow-id (.. prefix ".arrow")
        by-element {}
        label [:text {:id label-id :text (or options.text "") :style :button
                      :font (or options.font 0) :size (or options.size (metrics.get :font-body)) :padding 0 :align-y :center}]
        ;; Der Pfeil des Menüknopfs ist `chevron-down` aus der Winkelfamilie.
        arrow [:box {:id arrow-id :style :symbol :width (metrics.get :number-step-symbol)
                     :height (metrics.get :number-step-symbol) :symbol "chevron-down"
                     :symbol-size (metrics.get :number-step-symbol) :align-y :center :pointer {:ignore true}}]
        box [:box {:id box-id :style :button :layout :line :dir :row :align :center :justify :center :gap (metrics.get :gap)
                   :rect options.rect :pointer {:hit true} :focusable true :takes-arrows true}
             label arrow]]
    (tset by-element box-id true)
    (tset by-element label-id true)
    (tset by-element arrow-id true)
    (values box by-element)))

(fn button [options]
  "Menüknopf: Knopf mit Pfeil öffnet das Menü unten oder oben. options: :root :routes :root-name :parent
  :rect :text :items :font :size :area :on-action."
  (let [opts (or options {})
        name (or opts.name (.. "knopf-" (tostring (next-counter))))
        prefix (.. name "-" (tostring (next-counter)))
        description (button-description {:prefix prefix :rect (or opts.rect [0 0 140 34])
                                         :text opts.text :font opts.font :size opts.size})
        ids (or opts.ids {})
        routes (or opts.routes {:shortcuts {} :edits {}})]
    (ui.build-under description {:parent opts.parent :ids ids :routes routes})
    (widgets.ensure-root (or opts.root-name :haupt) opts.root routes {:watch :menu-button})
    (let [area (or opts.area (let [(_ _ rw rh) (engine.element-rect opts.root)] [rw rh]))
          record {:kind :button :name name :root opts.root :routes routes
                  :box (. ids (.. prefix ".box")) :label (. ids (.. prefix ".label"))
                  :arrow (. ids (.. prefix ".arrow"))
                  :font opts.font :size opts.size :area area :on-action opts.on-action
                  :items (model.normalize (or opts.items [])) :open nil :suppress nil}]
      (each [_ element (ipairs [(. ids (.. prefix ".box")) (. ids (.. prefix ".label"))
                               (. ids (.. prefix ".arrow"))])]
        (when element (tset (. (store) :buttons-by-element) element record)))
      (table.insert (. (store) :buttons) record)
      record)))

(fn open-button [button-record pointer]
  (let [menu (open-popup {:anchor button-record.box :area button-record.area :items button-record.items
                          :pointer pointer
                          :font button-record.font :size button-record.size
                          :on-action button-record.on-action :kind :button :host button-record
                          :index 1 :units (units-option) :ignore-press button-record.box})]
    (set button-record.open menu)
    menu))

(fn button-of [target]
  (var current target)
  (var found nil)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (. (. (store) :buttons-by-element) current)
        (set found (. (. (store) :buttons-by-element) current))
        (set current (engine.element-parent current))))
  found)

(fn watch-button [root-entry callbacks]
  "Wächter der Menüknöpfe: Klick und Tasten öffnen das Menü, ein Nachklang nach dem Schließen wird verworfen."
  (let [state (store)]
    (each [_ button-record (ipairs state.buttons)]
      (when (= button-record.root root-entry.root)
        (when (and button-record.open (or (not button-record.open.entry.open)
                                          (not (engine.element? button-record.open.root))))
          (set button-record.open nil))
        (for [index 1 (engine.ui-event-count)]
          (let [(kind target _related button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)
                record (and target (button-of target))]
            (when (= record button-record)
              (if (= kind :press)
                  (when (= button 1)
                    (let [suppress (suppressed? button-record)]
                      (if suppress
                          (set button-record.suppress nil)
                          (if button-record.open
                              (close-all button-record.open callbacks true)
                              (open-button button-record true)))))
                  (= kind :key)
                  (when (and (not button-record.open)
                             (or (= key KEY-DOWN) (= key KEY-RETURN) (= key KEY-SPACE)))
                    (open-button button-record))
                  (= kind :shortcut)
                  (when button-record.open (close-all button-record.open callbacks true))
                  nil))))))))

;; --- Kontextmenü ---

(fn context [options]
  "Kontextmenü am Zeiger: modal, außen und mit Escape schließt es, eine Aktion genau einmal. options: :point
  [x y] :items :area :font :size :on-action :max-height;
  :on-type (Tippen zum Suchen, open-popup); :keyboard true (über die Tastatur geöffnet: erste Zeile gewählt)."
  (let [opts (or options {})
        point (or opts.point [0 0])]
    (open-popup {:rect [(. point 1) (. point 2) 0 0] :area (or opts.area [1280 720]) :items opts.items
                 :font opts.font :size opts.size :on-action opts.on-action :kind :context
                 ;; Ein Kontextmenü kommt vom Zeiger (Rechtsklick); :keyboard true wählt die erste Zeile.
                 :pointer (not opts.keyboard)
                 :max-height opts.max-height :units (units-option)
                 :band-under opts.band-under :item-role opts.item-role :band-role opts.band-role
                 :overflow-arrows opts.overflow-arrows :on-type opts.on-type
                 :place {:gap 0 :side (or opts.side :below) :align :left}})))

;; --- Ereignisse im geöffneten Menü ---

(fn handle-key [menu key callbacks]
  (let [record (deepest menu.main)
        row (. record.rows record.active)
        bar-menu? (and (= menu.kind :bar) menu.host)]
    (if (= key KEY-ESCAPE)
        (if (= record menu.main)
            (close-all menu callbacks true)
            (let [parent (holder-of menu.main record)]
              (when parent (close-child menu parent))))
        (or (= key KEY-UP) (= key KEY-DOWN))
        (let [direction (if (= key KEY-UP) -1 1)]
          (move-active record direction))
        (= key KEY-HOME)
        (select-index record (model.first-selectable record.plan.items))
        (= key KEY-END)
        (select-index record (model.last-selectable record.plan.items))
        (= key KEY-PAGE-UP)
        (panel.scroll-by record -5)
        (= key KEY-PAGE-DOWN)
        (panel.scroll-by record 5)
        (or (= key KEY-RETURN) (= key KEY-SPACE))
        (if (and row row.item.items)
            (open-child menu record record.active)
            (activate menu record callbacks))
        (= key KEY-RIGHT)
        (if (and row row.item.items)
            (open-child menu record record.active)
            (when (and (= record menu.main) bar-menu?)
              (switch-bar menu.host 1)))
        (= key KEY-LEFT)
        (if (not= record menu.main)
            (let [parent (holder-of menu.main record)]
              (when parent (close-child menu parent)))
            (when bar-menu? (switch-bar menu.host -1)))
        nil)))

(fn handle-pointer-enter [menu target]
  (let [record (panel-of menu target)]
    (when record
      (let [index (panel.row-of record target)]
        (when (> index 0)
          (let [row (. record.rows index)]
            (when (not row.item.separator)
              (select-index record index)
              (if row.item.items
                  (when (or (not record.child) (not= record.child.parent-index index))
                    (open-child menu record index true))
                  (when record.child (close-child menu record))))))))))

(fn handle-click [menu target callbacks]
  (let [record (panel-of menu target)]
    (when record
      (let [index (panel.row-of record target)
            arrow (panel.arrow-of record target)]
        ;; Ein Klick auf einen Überlaufpfeil rollt um 36 dp.
        (when (not= arrow 0)
          (panel.scroll-pixels record (* arrow panel.ARROW-STEP)))
        (when (> index 0)
          (let [row (. record.rows index)]
            (when (model.selectable? row.item)
              (select-index record index)
              (if row.item.items
                  (open-child menu record index true)
                  (do (call-action menu row.item callbacks)
                      (close-all menu callbacks true))))))))))

(fn handle-wheel [menu target _button _dx _dy _wx wy]
  (let [record (panel-of menu target)]
    (when record
      (panel.scroll-by record (* -3 (or wy 0))))))

(fn refresh-panels [menu]
  (each [_ record (ipairs (child-panels menu))] (panel.layout record)))

(fn pointer-in-panels? [menu]
  "Ob der Zeiger über einem Panel des offenen Menüs steht. Der Ort kommt in der Einheit der Elementrechtecke
  (`ui_pointer_units.pointer-in-units`); `mouse-canvas` allein taugt nur für die Zeichenfläche, und mit dp-Elementen
  läge der Punkt bei jedem Fenster, das nicht 720 hoch ist, neben dem Panel."
  (let [(mx my) (pointer-units.pointer-in-units)]
    (var found false)
    (each [_ p (ipairs menu.entry.panels) &until found]
      (let [(x y w h) (engine.element-rect p)]
        (when (and (>= mx x) (< mx (+ x w)) (>= my y) (< my (+ y h))) (set found true))))
    found))

(fn printable [text]
  "Die druckbaren Zeichen eines Getippten (Steuerzeichen fort); nur Leerraum zählt nicht als Suchtext."
  (let [(kept) (string.gsub (or text "") "[%z\1-\31\127]" "")]
    (when (string.find kept "%S") kept)))

(fn typed-to-search [menu callbacks]
  "Tippen im offenen Menü (:on-type): Das Menü schließt, der Rückruf bekommt den Text (der Aufrufer öffnet die Suche
  damit). Getipptes aus dem Schritt, in dem das Menü aufging, gehört dem Auslöser (Umschalt+A)."
  (when (and menu.on-type (> (step-number) menu.opened-step))
    (let [text (printable (engine.typed-text))]
      (when text
        ((. (require :ui_text) :consume-typed))
        (let [name menu.on-type
              callback (and callbacks (. callbacks name))]
          (close-all menu callbacks true)
          (when callback (callback text)))))))

(fn watch-menu [root-entry callbacks]
  "Wächter eines Menü-Popups: Lage und Schließen (popups.check), dann Tasten, Zeiger, Rad und Kürzel."
  (let [menu (. (. (store) :entries) root-entry.root)]
    (when menu
      (when (and menu.entry.open menu.entry.pass-through (engine.mouse-pressed? :left)
                 (not (pointer-in-panels? menu)))
        (popups.close menu.entry callbacks))
      (popups.check root-entry callbacks)
      (if (not menu.entry.open)
          (do (popups.remove menu.entry) (menu-closed menu))
          (do
          (refresh-panels menu)
          (typed-to-search menu callbacks)
          (for [index 1 (engine.ui-event-count) &until (or menu.closed (not menu.entry.open))]
            (let [(kind target _related button _x _y _dx _dy wx wy key _mods) (engine.ui-event index)]
              (if (= kind :key)
                  (handle-key menu key callbacks)
                  (= kind :pointer-enter)
                  (handle-pointer-enter menu target)
                  (= kind :click)
                  (when (= button 1) (handle-click menu target callbacks))
                  (= kind :wheel)
                  (handle-wheel menu target button nil nil wx wy)
                  nil))))))))

(widgets.set-watch :menu watch-menu)
(widgets.set-watch :menu-bar watch-bar)
(widgets.set-watch :menu-button watch-button)

{:bar bar :button button :context context :open-popup open-popup :store store :handle-key handle-key
 :open-bar open-bar :open-button open-button :open-submenu open-submenu :close-all close-all
 :entry-of (fn [root] (. (. (store) :entries) root))}
