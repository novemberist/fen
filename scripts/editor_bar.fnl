;; Kopfleiste des Editors (eine Zeile): Menüs links, die Spielgruppe in der Mitte, bei eigener Fensterleiste rechts
;; die Fensterknöpfe. Eine
;; Werkzeugleiste darunter (Suche, Rückgängig, Wiederholen, Speichern) gibt es nicht: Dieselben Befehle
;; stehen in den Menüs Ansicht, Bearbeiten und Datei, mit Kürzeln (Strg+Umschalt+P, Strg+Z, Strg+Y oder
;; Strg+Umschalt+Z, Strg+S). Der Rahmen (editor.fnl) ruft `build`, `place` und `step`; hier liegt, was an der Leiste
;; hängt, damit editor.fnl unter der Grenze von 200 lokalen Namen bleibt.
;;
;; Spielgruppe mittig (Mitte der Fensterbreite), damit „Stoppen“ nicht neben „Schließen“ liegt; reicht die Breite
;; nicht, rückt sie nach rechts, bis sie neben den Menütiteln Platz hat, und überdeckt sie nie. Solange ein Spiel läuft,
;; trägt sie vor „Stoppen“ zusätzlich Pause und Einzelschritt; ihre linke Kante bleibt
;; dabei, wo die Gruppe ohne sie steht, damit „Spielen“ nicht unter dem Zeiger wegspringt. Die Leiste trägt keinen
;; Titel mehr (Projekt und Datei nennt die Statuszeile, Ungespeichertes der Punkt am Reiter); den Titel für das System
;; (Taskleiste, Fensterwechsel) setzt weiter `title` in project.game.
;;
;; Eigene Fensterleiste (window-decoration = own): Die Menüleiste ist zugleich die Leiste des Fensters. Die freie
;; Fläche links und rechts der Spielgruppe zieht das Fenster (zwei Ziehflächen, ein Doppelklick auf einer maximiert),
;; rechts folgen Minimieren, Maximieren und Schließen aus denselben Bausteinen wie der Kopf der internen Fenster
;; (ui_widgets_window: title-button, Rolle :headerbar). Dazu kommt eine Kante von 1 dp, weil das System ohne eigene
;; Leiste keinen Schatten zeichnet. Mit dem Rahmen des Systems fehlen Knöpfe, Kante und Ziehflächen; die Spielgruppe
;; steht ebenso mittig in der Menüleiste. Alles liegt in einer eigenen Wurzel über dem Rahmen (f.frame-bar), damit das
;; native Layout des Rahmens nichts davon setzt.
(local engine (require :engine))
(local {: t} (require :lang))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local window (require :ui_widgets_window))
(local barlib (require :ui_widgets_window_bar))
(local frame (require :editor_frame))
(local keys (require :editor_keys))

(local FRAME-BORDER 6)   ; Rand der Größenänderung in dp


;;; Spielgruppe

(fn play-items [running]
  "Die Spielgruppe sitzt mittig in der Kopfleiste (Godot: Spielen/Pause/Stopp rechts; mittig, damit „Stoppen“ nicht
  neben „Schließen“ liegt). Mit running (ein Spiel läuft) zusätzlich Pause und
  Einzelschritt vor „Stoppen“ (Godot: Pause, Unity: Play, Pause, Step)."
  (let [items [{:symbol "play" :on-click "tool" :hint (t :app.bar.play) :command "scene.play"}
               {:symbol "play-scene" :on-click "tool" :hint (t :app.bar.play_scene) :command "scene.play-scene"}]]
    (when running
      ;; ↻ Neu starten neben den Startknöpfen (kein Ersatz des Knopfes: der Startknopf mit der Akzentfläche zeigt,
      ;; was der Neustart wiederholt: Projekt oder Szene, am Ort des Starts).
      (table.insert items {:symbol "reload" :on-click "tool" :hint (t :app.bar.restart) :command "play.restart"})
      (table.insert items {:symbol "pause" :on-click "tool" :hint (t :app.bar.pause) :command "play.pause"})
      (table.insert items {:symbol "skip-forward" :on-click "tool" :hint (t :app.bar.step) :command "play.step"}))
    (table.insert items {:symbol "stop" :on-click "tool" :hint (t :app.bar.stop) :command "scene.stop"})
    items))

(fn sizes []
  "Maße der Spielgruppe: Symbolknöpfe wie in jeder Leiste der Kopf- und Leistenhöhe:
  `:toolbar-button-width` (18) im Quadrat mit Symbolen `:icon-size` (16)."
  {:icon-size (metrics.get :icon-size) :button-height (metrics.get :toolbar-button-width)
   :button-width (metrics.get :toolbar-button-width)})

(fn with-shortcuts [items]
  "Kürzeltexte der Knöpfe aus dem Register (editor_keys), nicht je Leiste getippt."
  (each [_ item (ipairs items)]
    (when item.command (set item.shortcut (keys.display-text item.command))))
  items)

;; Farbsignal der Spielgruppe: „Projekt spielen“ grün, „Stoppen“ rot, wie das grüne Dreieck und
;; das rote Quadrat in Unreal; gesperrt gedämpft wie jedes Symbol (Stoppen also erst rot, wenn ein Spiel läuft). Der
;; Nebenweg (Szene spielen) bleibt neutral, damit nur ein Knopf leuchtet; der laufende Knopf trägt die
;; Akzentfläche.
(local SIGNAL-ROLES {"scene.play" :symbol-go "scene.stop" :symbol-stop})

(fn register-tools [f toolbar items]
  "Merkt die Knöpfe einer Werkzeugleiste je Befehl (Zustände) und je Wurzel (Klick)."
  (each [index item (ipairs items)]
    (when (not= item.kind :separator)
      (let [record (. toolbar.buttons index)
            signal (. SIGNAL-ROLES item.command)]
        (when (and signal record.icon (engine.element? record.icon))
          (set record.signal-role signal)
          (engine.set-element-style record.icon (window.role-of signal)))
        ;; Namen für den Befehlskanal (find/click #werkzeug.<Befehl>); ohne Kanal tut note-name nichts.
        (ui.note-name record.root (.. "tool." item.command))
        (tset f.tool-buttons item.command record)
        (tset f.tool-commands record.root item.command)))))

(fn mark-running [record running]
  "Solange ein Spiel läuft, trägt der Knopf „Projekt spielen“ die Akzentfläche (Rolle :button-primary, das Symbol
  darauf hell); sonst ist er ein flacher Werkzeugknopf. Der Wechsel setzt Rolle und Symbolrolle, nur bei Änderung."
  (when (not= record.running running)
    (set record.running running)
    (engine.set-element-style record.root (window.role-of (if running :button-primary :button-flat)))
    (when (and record.icon (engine.element? record.icon))
      (engine.set-element-style record.icon (window.role-of (if running :symbol-on-accent
                                                                (or record.signal-role :symbol-on-toggle)))))))

;;; Lage

(fn play-width [count]
  "Breite der Spielgruppe: count Knöpfe (Vorgabe drei; sechs, solange ein Spiel läuft), Abstände von 4 und der
  Innenabstand der Leiste an beiden Seiten."
  (let [n (or count 3)]
    (+ (* n (. (sizes) :button-width)) (* 4 (- n 1)) (* 2 (metrics.get :padding)))))

(var menu-right-cache nil)

(fn menu-right [f]
  "Rechte Kante des letzten Menütitels in dp (0 ohne Leiste): dort beginnt die freie Fläche der Leiste. Je Schritt
  einmal gelesen; die Titelbreiten hängen nur an der Leistenbreite und den Einträgen."
  (let [titles (and f.bar f.bar.titles)
        last (and titles (> (length titles) 0) (. titles (length titles)))
        handle (and last last.box)
        key [(engine.step-number) f.width handle]]
    (var same? (and menu-right-cache (= menu-right-cache.handle handle)
                    (= (length key) (length menu-right-cache.key))))
    (when same?
      (for [i 1 (length key)] (when (not= (. key i) (. menu-right-cache.key i)) (set same? false))))
    (if same?
        menu-right-cache.right
        (let [right (if (and handle (engine.element? handle))
                        (let [(x _ w _) (engine.element-rect handle)] (+ x w))
                        0)]
          (set menu-right-cache {:key key :handle handle :right right})
          right))))

(fn play-x-of [width menu-end]
  "Linke Kante der Spielgruppe: mittig in der Fensterbreite; reicht der Platz links nicht, rückt sie nach rechts bis
  hinter die Menütitel (menu-end, rechte Kante des letzten Menütitels samt Abstand) und überdeckt sie nie."
  (math.max (math.floor (/ (- width (play-width)) 2)) (math.ceil (or menu-end 0))))

(fn group-x [f bar width count]
  "Linke Kante der Spielgruppe mit count Knöpfen und ob sie zwischen Menütitel und Fensterknöpfe passt."
  (let [free-x (+ (menu-right f) (metrics.get :gap))
        limit (- (if bar.own
                     (let [(min-x) (window.title-button-rects width
                                                              (math.floor (/ (- frame.MENU-HEIGHT
                                                                                (window.header-height)) 2))
                                                              3)]
                       min-x)
                     width)
                 (metrics.get :gap))
        group-width (play-width count)
        anchor (play-x-of width free-x)
        x (if (<= (+ anchor group-width) limit) anchor (math.max (math.ceil free-x) (- limit group-width)))]
    (values x (<= (+ x group-width) limit))))

(var play-group nil)

(fn place [f]
  "Setzt Spielgruppe, Knöpfe, Kante und Ziehflächen für die jetzige Größe (beim Layout und je Größenwechsel). Passt die
  siebenteilige Gruppe eines laufenden Spiels nicht, fällt sie auf die vierteilige zurück; passt sie wieder, kehren
  Pause und Einzelschritt zurück (Menü und Kürzel gelten immer)."
  (let [bar f.frame-bar]
    (when (and bar (engine.element? bar.root) bar.playing)
      (let [(_ fits) (group-x f bar f.width 6)
            compact (not fits)]
        (when (not= (and bar.compact true) compact)
          (set bar.compact compact)
          (when (engine.element? bar.play.root) (engine.remove-element bar.play.root))
          (set bar.play (play-group f bar.root (not compact))))))
    (when (and bar (engine.element? bar.root))
      (let [width f.width
            height f.height
            maximized (engine.window-maximized?)
            fullscreen (engine.fullscreen?)
            free-x (+ (menu-right f) (metrics.get :gap))
            count (length bar.play.items)
            group-width (play-width count)
            ;; Rechte Grenze: die Fensterknöpfe (eigene Leiste) beziehungsweise der Rand. Passt die Gruppe nicht mehr
            ;; zwischen Menütitel und diese Grenze (sehr schmales Fenster, große Schrift), fehlt sie, statt etwas zu
            ;; überdecken; die Befehle bleiben im Menü Spielen.
            limit (- (if bar.own
                         (let [(min-x) (window.title-button-rects width
                                                                  (math.floor (/ (- frame.MENU-HEIGHT
                                                                                    (window.header-height)) 2))
                                                                  3)]
                           min-x)
                         width)
                     (metrics.get :gap))
            ;; Linke Kante wie ohne Pause und Einzelschritt; reicht der Platz für die längere Gruppe nicht, rückt sie
            ;; nach links, nie über die Menütitel.
            anchor (play-x-of width free-x)
            play-x (if (<= (+ anchor group-width) limit) anchor (math.max (math.ceil free-x) (- limit group-width)))
            play-shown (<= (+ play-x group-width) limit)
            play-end (if play-shown (+ play-x group-width) free-x)
            play-rect [play-x 0 group-width frame.MENU-HEIGHT]]
        (engine.set-element-rect bar.root 0 0 width height)
        (engine.set-element-hidden bar.play.root (not play-shown))
        (set bar.play-shown play-shown)
        (engine.set-element-rect bar.play.root (. play-rect 1) (. play-rect 2) (. play-rect 3) (. play-rect 4))
        (set bar.play.area [width height])
        ;; Das Rechteck der Spielgruppe wird gerade gesetzt; die Leiste braucht es nicht zu lesen.
        (barlib.toolbar-layout bar.play play-rect)
        (when bar.own
          (let [top (math.floor (/ (- frame.MENU-HEIGHT (window.header-height)) 2))
                (min-x) (window.title-button-rects width top 3)]
            (engine.set-element-rect bar.edge 0 0 width height)
            (engine.set-element-hidden bar.edge (or maximized fullscreen))
            (window.place-title-button bar.close.root bar.close.icon width top 1)
            (window.place-title-button bar.maximize.root bar.maximize.icon width top 2)
            (window.place-title-button bar.minimize.root bar.minimize.icon width top 3)
            (window.set-title-symbol bar.maximize (if maximized "window-restore" "window-maximize"))
            ;; Zwei Ziehflächen um die Spielgruppe: links von den Menütiteln bis vor die Gruppe, rechts von der Gruppe
            ;; bis vor die Fensterknöpfe. Die Gruppe selbst zieht nicht, ihre Knöpfe nehmen den Klick; ein Doppelklick
            ;; auf einer Ziehfläche maximiert. Der Rand gehört der Größenänderung.
            ;; Ohne sichtbare Spielgruppe (zu schmal) ist es eine Fläche von den Menütiteln bis vor die Knöpfe.
            (set bar.drags (if play-shown
                               [[free-x 0 (math.max 0 (- play-x free-x)) frame.MENU-HEIGHT]
                                [play-end 0 (math.max 0 (- min-x play-end)) frame.MENU-HEIGHT]]
                               [[free-x 0 (math.max 0 (- min-x free-x)) frame.MENU-HEIGHT]]))
            (set bar.drag-count (engine.set-window-drag-areas bar.drags))
            (engine.set-window-resize-border FRAME-BORDER)))
        (set bar.placed [width height maximized free-x])))))

;;; Bau

(set play-group (fn [f root running]
  "Baut die Spielgruppe (mit running auch Pause und Einzelschritt) und merkt ihre Knöpfe je Befehl."
  (let [size (sizes)
        width (engine.ui-width)
        height (engine.ui-height)
        items (with-shortcuts (play-items running))
        play (barlib.toolbar {:parent root :rect [(play-x-of width 0) 0 (play-width (length items)) frame.MENU-HEIGHT]
                              :area [width height] :items items :icon-size size.icon-size
                              :button-height size.button-height :button-width size.button-width
                              :even-gap true})]
    ;; Die Spielgruppe liegt auf der Fläche der Kopfleiste: ohne eigene Füllung und Unterkante.
    (engine.set-element-style-property play.root 0 0 0 0 0)
    (engine.set-element-style-property play.root 10 0 0 0 0)
    (set f.tool-buttons {})
    (set f.tool-commands {})
    (register-tools f play items)
    play)))

(fn set-playing [f running]
  "Läuft ein Spiel, trägt die Spielgruppe Pause und Einzelschritt; endet es, fallen sie wieder fort. Baut die Gruppe
  nur bei einem Wechsel neu (Bauarbeit, aus dem Neubau der Menüzustände). true, wenn neu gebaut wurde."
  (let [bar f.frame-bar
        running (and running true)]
    (when (and bar (engine.element? bar.root) (not= (and bar.playing true) running))
      (set bar.playing running)
      (set bar.compact nil)
      (when (engine.element? bar.play.root) (engine.remove-element bar.play.root))
      (set bar.play (play-group f bar.root running))
      (place f)
      true)))

(fn clicked [action]
  "Rückruf für ui.step: action bei einem Klick der linken Taste."
  (fn [_ kind _ _ button]
    (when (and (= kind :click) (= button 1)) (action))
    (= kind :click)))

(fn install-callbacks [callbacks]
  (tset callbacks "window-minimize" (clicked (fn [] (engine.minimize-window))))
  (tset callbacks "window-maximize" (clicked (fn [] (engine.toggle-maximize-window))))
  ;; Wie der Knopf des Systems, mit Rückfrage bei ungespeicherten Dokumenten (editor_quit.fnl).
  (tset callbacks "window-close"
        (clicked (fn [] ((. (require :editor_quit) :request) (. (require :engine) :state :editor))))))

(fn build [f _options]
  "Eigene Wurzel über dem Rahmen: Spielgruppe immer (mittig in der Kopfleiste); Knöpfe und Kante nur bei eigener
  Fensterleiste."
  (let [width (engine.ui-width)
        height (engine.ui-height)
        own (engine.own-window-frame?)
        (root ids routes)
        (ui.build [:free {:owner :window :layer 4 :rect [0 0 width height] :units :dp}])]
    (window.add-root :window-bar root routes)
    (let [running (= (and f.play f.play.phase) :running)
          play (play-group f root running)
          bar {:root root :routes routes :own own :play play :playing running}]
      (when own
        (let [close (window.title-button {:parent root :symbol "window-close" :routes routes
                                          :on-click "window-close"})
              maximize (window.title-button {:parent root :symbol "window-maximize" :routes routes
                                              :on-click "window-maximize"})
              minimize (window.title-button {:parent root :symbol "window-minimize" :routes routes
                                             :on-click "window-minimize"})]
          (set bar.close close) (set bar.maximize maximize) (set bar.minimize minimize)
          (ui.note-name close.root "window-close")
          (ui.note-name maximize.root "window-maximize")
          (ui.note-name minimize.root "window-minimize")
          ;; Die Menüleiste ist zugleich Fensterleiste: dieselbe Fläche wie der Kopf interner Fenster.
          ;; Ecken 0; die Kante der Rolle bleibt: Ihre Unterkante trennt die Kopfleiste vom Inhalt.
          (when f.bar.box
            (engine.set-element-style f.bar.box (window.role-of :headerbar))
            (engine.set-element-style-property f.bar.box 3 0 0 0 0))
          ;; Die Kante zuletzt, damit sie über Leiste und Knöpfen liegt; sie nimmt keine Treffer.
          (let [edge (engine.element :box root)]
            (engine.set-element-style edge (window.role-of :window))
            (engine.set-element-style-property edge 0 0 0 0 0)
            (engine.set-element-style-property edge 3 0 0 0 0)
            (engine.set-element-style-property edge 9 0 0 0 0)
            (set bar.edge edge))))
      (set f.frame-bar bar)
      (place f)
      bar)))

;;; Schritt

(fn step [f]
  "Doppelklick auf eine Ziehfläche (eigene Fensterleiste), Neulage bei Maximieren und geänderten Menütiteln (die
  Spielgruppe weicht ihnen aus, auch mit dem Rahmen des Systems)."
  (let [bar f.frame-bar]
    (when (and bar bar.placed)
      (when (and bar.own (engine.window-double-clicked?))
        (engine.toggle-maximize-window))
      (when (or (not= (engine.window-maximized?) (. bar.placed 3))
                (not= (+ (menu-right f) (metrics.get :gap)) (. bar.placed 4)))
        (place f)))))

{: mark-running : build : place : step : install-callbacks : play-items : sizes : play-width : play-x-of : menu-right
 : set-playing}
