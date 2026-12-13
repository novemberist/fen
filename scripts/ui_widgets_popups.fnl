;; Popup-Gerüst. Ein Popup ist eine eigene Wurzel mit einem hintergrundfüllenden, modalen Element (ein Klick
;; daneben schließt) und einem Panel an einem Anker; dessen Lage folgt dem sichtbaren Rechteck des Ankers je Schritt
;; (element-rect liefert den Bildlauf mit) und wird an die Fläche der Wurzel geklemmt. Der Fokus geht beim Öffnen ins
;; Popup; beim Schließen nimmt der Fokus das Rückkehrziel wieder (die modale Region verschwindet).
;;
;;   (local popups (require :ui_widgets_popups))
;;   (let [entry (popups.open {:anchor ids.knopf :area [1280 720] :size [200 120]
;;                             :content [[:text {:id "menue.eintrag" :text "Öffnen"}]]})]
;;     … (popups.close entry))
;;   ;; je Schritt einmal, statt direkt: (ui.step callbacks) ruft den Wächter (:popup).
;;
;; Die offenen Popups liegen in engine.state (F5); der Wächter ist in ui_widgets angemeldet, damit dieses Modul
;; ui_widgets einbinden kann und nicht umgekehrt.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local place (require :ui_widgets_place))
(local move (require :ui_widgets_move))

(local ESCAPE 41)
(local DEFAULT-SIZE [240 160])

(fn popup-state []
  (let [state (widgets.store)]
    (when (not state.popups) (set state.popups []))
    state.popups))

(fn next-name []
  (let [state (widgets.store)]
    (set state.popup-counter (+ (or state.popup-counter 0) 1))
    (.. "popup-" state.popup-counter)))

(fn inside? [element root]
  "Ob element in der Wurzel root liegt (Kette der Eltern)."
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn inside-panels? [element entry]
  "Ob element in einem der Panels des Popups liegt (Hauptpanel und Untermenüs)."
  (var belongs false)
  (each [_ panel (ipairs (or entry.panels [entry.panel])) &until belongs]
    (when (inside? element panel) (set belongs true)))
  belongs)

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn position [entry]
  "Setzt die Lage des Panels: nach einem Zug (oder ausdrücklichem :position) an den geführten Ort, sonst aus dem
  sichtbaren Rechteck des Ankers (oder dem ausdrücklichen Rechteck). Beides wird an die Fläche geklemmt."
  (if entry.dragged
      (let [(x y) (move.place (. entry.dragged 1) (. entry.dragged 2) (. entry.size 1) (. entry.size 2)
                              (. entry.area 1) (. entry.area 2))]
        (tset entry.dragged 1 x)
        (tset entry.dragged 2 y)
        (engine.set-element-rect entry.panel x y (. entry.size 1) (. entry.size 2))
        :dragged)
      (let [(ax ay aw ah) (if (= (type entry.anchor) :table)
                                (values (. entry.anchor 1) (. entry.anchor 2) (. entry.anchor 3) (. entry.anchor 4))
                                (engine.element-rect entry.anchor))]
        (let [(x y side) (place.at [ax ay aw ah] entry.size (. entry.area 1) (. entry.area 2) entry.place)]
          (engine.set-element-rect entry.panel x y (. entry.size 1) (. entry.size 2))
          side))))

(fn move-step [entry dx dy]
  "Ein Ziehschritt: Pixel-Deltas in Einheiten umrechnen, Ort führen (wie die Fenster), an die Fläche klemmen."
  (let [scale (unit-scale)
        (x y _ _) (engine.element-rect entry.panel)
        (nx ny) (move.step x y (/ dx scale) (/ dy scale)
                           (. entry.size 1) (. entry.size 2) (. entry.area 1) (. entry.area 2))]
    (set entry.dragged [nx ny])
    (position entry)))

(fn mention-close [entry callbacks]
  "Ruft den Rückruf :on-close (Name in callbacks oder Funktion) mit den Werten eines Ereignisses."
  (let [on-close entry.on-close]
    (when on-close
      (let [callback (if (= (type on-close) :function) on-close (. (or callbacks {}) on-close))]
        (when callback
          (callback entry.root :close entry.root nil 0 0 0 0 0 0 0 0 0))))))

(fn close [entry callbacks]
  "Schließt das Popup: Das Panel verschwindet (hidden), die Wurzel fällt aus der Wurzelliste, der Fokus nimmt
  das Rückkehrziel wieder. Der Rückruf :on-close (Name oder Funktion) wird mit den Werten eines Ereignisses gerufen."
  (when entry.open
    (set entry.open false)
    ;; Getipptes dieses Schritts gehörte dem Popup (Palette, Suchmenü).
    ((. (require :ui_text) :consume-typed))
    (engine.set-element-hidden entry.root true)
    (widgets.remove-root entry.name)
    (mention-close entry callbacks)))

(fn open [options]
  "Öffnet ein Popup. options:
    :anchor   Kennung des Ankers, an dem es steht (oder :rect [x y w h])
    :rect     ausdrückliches Ankerrechteck (etwa der Zeiger eines Kontextmenüs)
    :area     Fläche der Wurzel [Breite Höhe] in Einheiten der Oberfläche (Pflicht)
    :size     Maße des Panels [Breite Höhe] (Vorgabe 240 × 160)
    :content  ui-Beschreibungen als Kinder des Panels
    :name     Name der Wurzel (Vorgabe popup-N)
    :on-close Rückrufname oder Funktion, wenn es durch Klick daneben oder Escape schließt
    :place    :gap, :margin, :side, :align (wie ui_widgets_place)
    :units    Einheit der Wurzel (:canvas/:dp/:pixels, Vorgabe wie ui)
    :watch    Name des Wächters statt :popup (Menüs)
    :watches  weitere Wächter der Wurzel neben dem Popup-Wächter (etwa :basic für Knöpfe im Inhalt)
    :panel-style :panel-layout :panel-takes-arrows  Aussehen und Anordnung des Panels (Menüs)
    :backdrop :modal (Vorgabe, Sperre) oder :ignore (Klicks gehen darunter hindurch)
    :outside  :backdrop (Vorgabe, nur der Hintergrund) oder :any (jeder Druck außerhalb der Panels)
    :escape   ob Escape am Fokusziel schließt (Vorgabe an)
    :movable  ziehbar; :drag-handle nennt das Element, an dem gezogen wird (etwa eine Kopfzeile)
    :position [x y] setzt den Ort ausdrücklich (etwa aus den Einstellungen); sonst steht das Popup am Anker
    :on-move  Rückrufname nach jedem Ziehschritt (Eintrag, :drag/:release)
  Liefert den Eintrag; er steht in der Wurzelliste und wird von (ui.step callbacks) bedient."
  (let [opts (or options {})
        name (or opts.name (next-name))
        prefix name
        area (assert opts.area "ui_widgets_popups: area fehlt")
        size (or opts.size DEFAULT-SIZE)
        anchor (or opts.anchor opts.rect)
        _ (assert anchor "ui_widgets_popups: Anker fehlt")
        root-props {:owner :window :layer 7 :rect [0 0 (. area 1) (. area 2)]}
        panel-props {:id (.. prefix ".panel") :layout (or opts.panel-layout :stack)
                     :rect [0 0 (. size 1) (. size 2)]
                     :focusable true :focus-scope true
                     :style (or opts.panel-style :popup)}
        ;; Der Hintergrund füllt die Wurzel und ist die modale Region. Das Panel ist sein Kind: Eine modale Region
        ;; sperrt ihre Geschwister, also muss der Inhalt darin liegen (sonst wäre er für Fokus und Tasten gesperrt).
        ;; Das Panel ist ein Kasten: Nur er trägt Fläche, Radius und den Schatten der Rolle :popup (ein free-Element
        ;; hat kein Aussehen).
        panel [:box panel-props]
        backdrop-props {:id (.. prefix ".backdrop") :rect [0 0 (. area 1) (. area 2)]}
        _ (when (not= opts.backdrop :ignore)
            (tset backdrop-props :pointer {:modal true :hit true}))
        ;; Damit sich etwa die Befehlspalette vom Fenster darunter abhebt, legt :backdrop-dim einen dunklen Schleier
        ;; unter das Panel (Deckkraft in linear, etwa 0.4); ohne die Angabe bleibt der Hintergrund durchsichtig.
        backdrop-kind (if opts.backdrop-dim :box :free)
        _ (when opts.backdrop-dim
            (tset backdrop-props :color [0 0 0 opts.backdrop-dim]))
        backdrop [backdrop-kind backdrop-props
                  panel]]
    (when opts.units (tset root-props :units opts.units))
    (when opts.panel-takes-arrows (tset panel-props :takes-arrows true))
    (when opts.panel-shortcuts (tset panel-props :shortcuts opts.panel-shortcuts))
    (each [_ child (ipairs (or opts.content []))] (table.insert panel child))
    (let [tree [:free root-props backdrop]
          (root ids routes) (ui.build tree)
          panel-id (. ids (.. prefix ".panel"))
          backdrop-id (. ids (.. prefix ".backdrop"))
          entry {:name name :root root :panel panel-id :backdrop backdrop-id :anchor anchor
                 :area area :size size :place (or opts.place {}) :routes routes :open true
                 :on-close opts.on-close :ids ids :panels [panel-id] :escape (not= opts.escape false)
                 :outside (or opts.outside :backdrop) :pass-through (= opts.backdrop :ignore)
                 :ignore-press opts.ignore-press
                 ;; Ziehbar an einem Griff (Kopfzeile oder Rand); :position setzt den Ort ausdrücklich.
                 ;; Der Griff darf als Name (aus der Beschreibung) oder als Kennung kommen.
                 :movable (= opts.movable true)
                 :drag-handle (and opts.drag-handle
                                   (or (. ids (tostring opts.drag-handle)) opts.drag-handle))
                 :on-move opts.on-move :dragging false
                 :dragged (and opts.position [(. opts.position 1) (. opts.position 2)])}]
      (table.insert (popup-state) entry)
      ;; Der Popup-Wächter (oder der genannte) steht zuerst; weitere Wächter stehen additiv daneben.
      (let [watches [(or opts.watch :popup)]]
        (each [_ watch-name (ipairs (or opts.watches []))]
          (when (not= watch-name (. watches 1))
            (table.insert watches watch-name)))
        (widgets.add-root name root routes {:watches watches}))
      (position entry)
      (engine.focus-element panel-id)
      entry)))

(fn entry-of [root]
  "Offener Eintrag zu einer Wurzelkennung oder nil."
  (let [popups (popup-state)]
    (var found nil)
    (for [i 1 (length popups) &until found]
      (when (= (. popups i :root) root) (set found (. popups i))))
    found))

(fn all []
  "Alle offenen Popups (Liste; nicht verändern)."
  (popup-state))

(fn check [root-entry callbacks]
  "Wächter je Schritt (aus ui_widgets): Lage nachführen; Klick auf den Hintergrund, Escape oder (bei :outside :any)
  jeder Druck außerhalb der Panels schließt."
  (let [entry (entry-of root-entry.root)]
    (when (and entry entry.open)
      (if (and (not= (type entry.anchor) :table) (not (engine.element? entry.anchor)))
          (close entry callbacks)
          (do
            (position entry)
            (let [count (engine.ui-event-count)]
              (for [i 1 count &until (not entry.open)]
                (let [(kind target _related button _x _y dx dy _wx _wy key _mods) (engine.ui-event i)]
                  (when (and entry.movable entry.drag-handle (= kind :press) (= button 1)
                             (engine.element? entry.drag-handle) (inside? target entry.drag-handle))
                    (set entry.dragging true))
                  (when (and entry.open entry.movable entry.dragging (= kind :drag-move))
                    (move-step entry dx dy)
                    (when entry.on-move
                      (let [callback (and callbacks (. callbacks entry.on-move))]
                        (when callback (callback entry :drag)))))
                  (when (and entry.movable entry.dragging (or (= kind :release) (= kind :drag-end)))
                    (set entry.dragging false)
                    (when entry.on-move
                      (let [callback (and callbacks (. callbacks entry.on-move))]
                        (when callback (callback entry :release)))))
                  (when (and (= kind :press) (= button 1) (= target entry.backdrop))
                    (close entry callbacks))
                  (when (and entry.open (= kind :press) (= entry.outside :any)
                             (not (inside-panels? target entry))
                             (not= target entry.ignore-press))
                    (close entry callbacks))
                  (when (and entry.open entry.escape (= kind :key) (= key ESCAPE) (inside? target entry.root))
                    (close entry callbacks))))))))))

(fn remove [entry]
  "Entfernt ein geschlossenes Popup samt Wurzel aus dem Speicher."
  (when (engine.element? entry.root) (engine.remove-element entry.root))
  (let [popups (popup-state)]
    (for [i (length popups) 1 -1]
      (when (= (. popups i :root) entry.root) (table.remove popups i))))
  (widgets.remove-root entry.name))

(widgets.set-watch :popup check)

{:open open :close close :check check :remove remove :all all :entry-of entry-of}
