;; Teiler, Register und ausklappbarer Abschnitt auf den Fenster-Hilfen aus ui_widgets_window. Der Teiler rechnet
;; die Mindestmaße und das anteilige Schrumpfen; die Flächen der beiden Seiten und der Griff sind freie Kästen, ihr
;; freier Inhalt wandert beim Ziehen mit. Register sind eine Reiterleiste mit gleich breiten Reitern und je einer
;; freien Seite; Tasten links/rechts/home/end wählen mit Umlauf und überspringen deaktivierte Reiter. Ein
;; ausklappbarer Abschnitt schaltet seinen freien Inhalt über den Kopf mit Pfeil.
;;
;;   (local layout (require :ui_widgets_window_layout))
;;   (local split (layout.splitter {:parent root :rect [40 500 480 150] :axis :x :position 200}))
;;   (local register (layout.tabs {:parent root :rect [560 340 320 200] :items [{:text "A"} {:text "B"}]}))
;;   (local section (layout.disclosure {:parent root :rect [900 340 300 180] :text "Mehr"}))
;;
;; Der Inhalt der Seiten, Flächen und des Abschnitts wird frei unter dem jeweiligen Element platziert.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local window (require :ui_widgets_window))
(local metrics (require :ui_metrics))
(local rect-source (require :ui_widgets_rect))
(local typo (require :ui_typo))
(local widgets-theme (require :ui_widgets_theme))
(local tab-mark (require :ui_tab_mark))
;; Bildlaufleisten an der Kante der Nachbarflächen bleiben bedienbar; der Teiler kürzt dort seine
;; Trefferzone. Das Modul führt die Leisten in einem Register (`store`), ohne den Teiler zu kennen.
(local scrollbar (require :ui_widgets_scrollbar))

(local KEY-SPACE 44)
(local KEY-RETURN 40)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)

(fn symbol-pixels [size]
  "Rastergröße eines Symbols von size dp: mal Skalierung, wenn die Oberfläche in dp rechnet (Symbole zeichnet die Engine
  1:1 in ihrer Rastergröße, ohne Strecken)."
  (math.floor (+ 0.5 (* size (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)))))

(fn store []
  (when (not engine.state.ui-widgets-window-layout)
    (set engine.state.ui-widgets-window-layout
         {:splitters [] :tabs [] :disclosures [] :step -1 :counter 0}))
  engine.state.ui-widgets-window-layout)

(fn next-prefix [kind]
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. kind "-" state.counter)))

(fn rect-of [id] (rect-source.rect id))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn set-place [id x y w h]
  (engine.set-element-rect id x y w h)
  (rect-source.forget-element id))

(fn inside? [element root] (window.inside? element root))

(fn call [name callbacks entry result]
  (when name
    (let [callback (and callbacks (. callbacks name))]
      (when callback (callback entry result)))))

;; --- Teiler ---

(fn arrange [extent thickness position min-first min-second max-first]
  "Anteile eines Teilers: erste Fläche, Griff, zweite Fläche. Bei zu kleinem Platz schrumpfen beide Mindestmaße im
  gleichen Verhältnis; max-first begrenzt die erste Fläche."
  (let [available (math.max 0 (- extent thickness))
        total (+ min-first min-second)
        scale (if (and (> total 0) (< available total)) (/ available total) 1)
        low (math.floor (* min-first scale))
        high (math.min (- available (math.floor (* min-second scale))) (or max-first math.huge))
        first (math.max low (math.min high position))]
    (values first (math.min thickness extent) (math.max 0 (- available first)))))

(fn set-native-position [entry position extent]
  "Setzt die Lage eines Teilers im nativen Betrieb: Die erste Fläche bekommt ein festes Maß, die Linie ihre Stärke,
  die zweite den Rest (grow 1); die Mindestmaße stehen am Element. Rechnet nichts nach; das native Layout verteilt
  die Flächen. extent ist die verfügbare Ausdehnung des Teilers."
  (let [(first _divider _second) (arrange extent entry.thickness position entry.min-first entry.min-second
                                          entry.max-first)
        vertical (= entry.axis :x)]
    (set entry.position first)
    (if vertical
        (engine.set-element-size entry.first first -1)
        (engine.set-element-size entry.first -1 first))
    entry))

(fn splitter-hit [entry]
  "Breite der Trefferzone: mindestens die Linie, sonst das Maß aus dem Thema (7)."
  (math.max entry.thickness (or entry.hit entry.thickness)))

(fn bar-near? [bars pane x1 x2 y1 y2]
  "Liegt eine sichtbare Bildlaufleiste unter pane und schneidet ihr Rechteck [x1 x2 y1 y2]? Die Spur liest ihre Lage
  aus dem gemerkten Rechteck des Balkens (`track-rect`, im selben Schritt von der Leiste gesetzt), nicht aus dem
  Elementspeicher: Der Teiler fragt das bei jedem Zugschritt."
  (var found false)
  (when bars
    (for [i 1 (length bars) &until found]
      (let [bar (. bars i)]
        (when (and bar.visible (engine.element? bar.track) (window.inside? bar.track pane))
          (let [(tx ty tw th) (if bar.track-rect
                                  (values (table.unpack bar.track-rect))
                                  (rect-of bar.track))]
            (when (and (< tx x2) (> (+ tx tw) x1) (< ty y2) (> (+ ty th) y1))
              (set found true)))))))
  found)

(fn splitter-pads [entry fx fy fw fh sx sy sw sh]
  "Überstand der Trefferzone über die Nachbarflächen je Seite. Liegt dort eine Bildlaufleiste der Fläche, bleibt sie
  bedienbar: Die Zone endet an ihr (0 statt des halben Überstands). Ohne Überstand (Linie so breit wie die Zone) ergibt
  sich 0/0. Die Flächenrechtecke kommen vom Aufrufer (eine Lesung je Fläche)."
  (let [pad (math.max 0 (math.floor (/ (- (splitter-hit entry) entry.thickness) 2)))
        vertical (= entry.axis :x)
        line-left (if vertical (+ fx fw) (+ fy fh))
        line-right (+ line-left entry.thickness)
        bars (and (> pad 0) (. (scrollbar.store) :bars))
        left (if vertical
                 (if (bar-near? bars entry.first (- line-left pad) line-left fy (+ fy fh)) 0 pad)
                 (if (bar-near? bars entry.first fx (+ fx fw) (- line-left pad) line-left) 0 pad))
        right (if vertical
                  (if (bar-near? bars entry.second line-right (+ line-right pad) sy (+ sy sh)) 0 pad)
                  (if (bar-near? bars entry.second sx (+ sx sw) line-right (+ line-right pad)) 0 pad))]
    (values left right)))

(fn place-hit-at [entry rx ry rw rh fx fy fw fh sx sy sw sh]
  "Setzt die Trefferzone mittig über die Linie aus gegebenen Rechtecken (Rahmen, erste, zweite Fläche). Sie liegt als
  freies Kind hinter den Flächen und damit in Zeichen- und Trefferreihenfolge über ihnen; der Zeiger trifft den
  Teiler vor dem Inhalt der Nachbarflächen. Die Linie selbst steht im Fluss (`entry.gap`), die Zone ist durchsichtig."
  (let [vertical (= entry.axis :x)
        line-left (if vertical (+ fx fw) (+ fy fh))
        (left right) (splitter-pads entry fx fy fw fh sx sy sw sh)
        span (+ entry.thickness left right)]
    (if vertical
        (set-place entry.divider (- line-left left) ry span rh)
        (set-place entry.divider rx (- line-left left) rw span))
    entry))

(fn place-hit [entry]
  "Trefferzone aus gelesenen Rechtecken (Rahmen, Flächen)."
  (let [(rx ry rw rh) (rect-of entry.root)
        (fx fy fw fh) (rect-of entry.first)
        (sx sy sw sh) (rect-of entry.second)]
    (place-hit-at entry rx ry rw rh fx fy fw fh sx sy sw sh)))

(fn panes-visible? [entry]
  "Ob beide Flächen sichtbar sind; nur dann gilt die Lage des Teilers für ihre Maße."
  (and (engine.element? entry.first) (not (engine.element-hidden? entry.first))
       (engine.element? entry.second) (not (engine.element-hidden? entry.second))))

(fn panes-at [entry rx ry rw rh]
  "Rechtecke der beiden Flächen aus dem Rahmen und der Lage (`arrange`, dieselbe Rechnung wie
  `set-native-position`); Reihenfolge x y Breite Höhe der ersten, dann der zweiten Fläche."
  (let [vertical (= entry.axis :x)
        extent (if vertical rw rh)
        (first divider second) (arrange extent entry.thickness entry.position
                                        entry.min-first entry.min-second entry.max-first)]
    (if vertical
        (values rx ry first rh (+ rx first divider) ry second rh)
        (values rx ry rw first rx (+ ry first divider) rw second))))

(fn place-hit-auto [entry rx ry rw rh]
  "Trefferzone, ohne die Flächen zu lesen, solange beide sichtbar sind (sonst wie `place-hit`). Der Rahmen kommt vom
  Aufrufer, der ihn ohnehin kennt. Ist die Zone verborgen, geschieht nichts; ihre Lage folgt beim nächsten Layout."
  (when (not (engine.element-hidden? entry.divider))
    (if (panes-visible? entry)
        (let [(fx fy fw fh sx sy sw sh) (panes-at entry rx ry rw rh)]
          (place-hit-at entry rx ry rw rh fx fy fw fh sx sy sw sh))
        (place-hit entry))))

(fn place-body-at [entry rx ry rw rh]
  "Der Rahmen des Teilers ist frei; die Flächen liegen in `body` (Zeile/Spalte im nativen Betrieb) und werden vom
  Layout verteilt. Bei jeder Größenänderung folgt der body dem Rahmen."
  (set-place entry.body rx ry rw rh)
  entry)

(fn root-rect [entry expected]
  "Rahmenrechteck des Teilers: das bekannte des Aufrufers (aus dem Layout der Anwendung) oder gelesen."
  (if expected
      (values (. expected 1) (. expected 2) (. expected 3) (. expected 4))
      (rect-of entry.root)))

(fn splitter-layout [entry expected]
  "Setzt die beiden Flächen, die Linie und die Trefferzone. expected (freiwillig) ist das bekannte Rahmenrechteck
  (Rechteck des Teilers aus dem Layout der Anwendung, etwa `entry.root-rect` des letzten Syncs); dann wird der Rahmen
  nicht gelesen. Im nativen Betrieb verteilt das Layout die Flächen (Inhalte mit eigenem Layout folgen); sonst
  wandert der freie Inhalt der Flächen mit."
  (if entry.native
      (let [(x y w h) (root-rect entry expected)
            extent (if (= entry.axis :x) w h)]
        (set-native-position entry entry.position extent)
        (place-body-at entry x y w h)
        (engine.ui-layout)
        (place-hit-auto entry x y w h))
      (let [(x y w h) (root-rect entry expected)
            vertical (= entry.axis :x)
            extent (if vertical w h)
            (first divider second) (arrange extent entry.thickness entry.position
                                            entry.min-first entry.min-second entry.max-first)
            (fx fy _ _) (rect-of entry.first)
            (sx sy _ _) (rect-of entry.second)]
        (set entry.position first)
        (place-body-at entry x y w h)
        (if vertical
            (do
              (set-place entry.first x y first h)
              (set-place entry.gap (+ x first) y divider h)
              (set-place entry.second (+ x first divider) y second h))
            (do
              (set-place entry.first x y w first)
              (set-place entry.gap x (+ y first) w divider)
              (set-place entry.second x (+ y first divider) w second)))
        (let [(nfx nfy _ _) (rect-of entry.first)
              (nsx nsy _ _) (rect-of entry.second)]
          (window.shift-descendants entry.first (- nfx fx) (- nfy fy))
          (window.shift-descendants entry.second (- nsx sx) (- nsy sy)))
        (place-hit entry)))
  entry)

(fn splitter-mark [entry]
  "Färbt die Linie nach dem Zustand der Trefferzone: Ruhe :splitter, Überfahren und Ziehen :splitter-active. Der
  Zeiger liegt auf der Zone über den Flächen, nicht auf der Linie. Ein Zustandslesen je Teiler und Schritt."
  (let [state (and (engine.element? entry.divider) (engine.element-state entry.divider))
        active (or entry.dragging (and state (not= 0 (bit.band state 3))))]
    (when (not= active entry.active)
      (set entry.active active)
      (when (engine.element? entry.gap)
        (var role (if active entry.active-role entry.normal-role))
        (when (not role)
          (set role (or (engine.style-role (if active :splitter-active :splitter)) 0))
          (if active (set entry.active-role role) (set entry.normal-role role)))
        (engine.set-element-style entry.gap role))))
  entry)

(fn splitter-sync [entry expected]
  "Führt Rahmen, Trefferzone und die tätige Linie nach, wenn sich die Lage geändert hat. Ohne Änderung kostet der
  Schritt vier Zahlenvergleiche. expected (freiwillig) ist das erwartete Rahmenrechteck aus dem Layout der
  Anwendung; damit entfällt die Lesung des Rahmens, und der Ereignisbehandler merkt es als `entry.root-rect` für den
  Zug (der Rahmen wandert beim Ziehen nicht). Die Linie trägt die Ruherolle :splitter, beim Überfahren oder
  Ziehen :splitter-active (der Zeiger liegt auf der Trefferzone über den Flächen, nicht auf der Linie)."
  (let [(rx ry rw rh) (root-rect entry expected)]
    (when expected (set entry.root-rect expected))
    (when (or (not= rx entry.last-x) (not= ry entry.last-y) (not= rw entry.last-w) (not= rh entry.last-h))
      (set entry.last-x rx)
      (set entry.last-y ry)
      (set entry.last-w rw)
      (set entry.last-h rh)
      (place-body-at entry rx ry rw rh)
      (engine.ui-layout)
      (place-hit-auto entry rx ry rw rh)))
  (let [state (and (engine.element? entry.divider) (engine.element-state entry.divider))
        active (or entry.dragging (and state (not= 0 (bit.band state 3))))]
    (when (not= active entry.active)
      (set entry.active active)
      (when (engine.element? entry.gap)
        ;; Die Rolle schaltet die Linie um; die Nummern kommen einmal aus dem Stilvorrat.
        (var role (if active entry.active-role entry.normal-role))
        (when (not role)
          (set role (or (engine.style-role (if active :splitter-active :splitter)) 0))
          (if active (set entry.active-role role) (set entry.normal-role role)))
        (engine.set-element-style entry.gap role))))
  entry)

(fn forget-entry [entry]
  "Nimmt die Elemente eines Teilers aus dem Lesecache (nach einem Layout ohne `set-place` sind ihre Rechtecke alt).
  Nur diese Elemente, damit die übrigen Leser des Rahmens ihren Cache behalten."
  (each [_ key (ipairs [:root :body :first :second :gap :divider])]
    (let [element (. entry key)]
      (when element (rect-source.forget-element element)))))

(fn sync-splitters [areas]
  "Führt alle Teiler nach (Rahmen, Zone, tätige Linie); das Layout läuft nur, wenn sich eine Lage änderte. areas
  (freiwillig) ist die Tabelle der Bereiche aus dem Layout der Anwendung (je `entry.key` ein `:rect`); dann wird der
  Rahmen nicht gelesen."
  (let [state (store)]
    (for [i 1 (length state.splitters)]
      (let [entry (. state.splitters i)]
        (when (engine.element? entry.root)
          (forget-entry entry)
          (splitter-sync entry (and areas entry.key (. areas entry.key)))))))
  nil)

(fn place-hits []
  "Setzt nur die Trefferzonen neu (nach einem Layout, das die Flächen ohne neuen Rahmen verteilt hat)."
  (let [state (store)]
    (for [i 1 (length state.splitters)]
      (let [entry (. state.splitters i)]
        (when (and (engine.element? entry.root) (not (engine.element-hidden? entry.root)))
          (forget-entry entry)
          (place-hit entry)))))
  nil)

(fn splitter-create [options]
  "Teiler. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht), :axis :x (nebeneinander) oder :y
  (übereinander), :position (Größe der ersten Fläche), :min-first, :min-second, :max-first, :thickness (Breite der
  Linie im Layout, Vorgabe 1), :hit (Breite der Trefferzone, Vorgabe 7), :first-role/:second-role (Vorgabe :panel),
  :on-change (Rückrufname). Liefert :root, :body, :first, :gap (die Linie), :second, :divider (die Trefferzone)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 150]))
        axis (or opts.axis :x)
        _ (assert (or (= axis :x) (= axis :y)) "ui_widgets_window_layout: Achse x oder y")
        native (= opts.native true)
        thickness (or opts.thickness (or (metrics.get :splitter-width) 1))
        hit (or opts.hit (or (metrics.get :splitter-hit) 7))
        prefix (next-prefix :splitter)
        ids {}
        tree [:free {:id (.. prefix ".root") :rect [x y w h]}
              [:free {:id (.. prefix ".body") :rect [x y w h]
                      :layout (if native :line :free)
                      :dir (if (= axis :x) :row :column)}
               [:box {:id (.. prefix ".first") :style (or opts.first-role :panel)}]
               ;; Die Linie: ein eigenes Element im Fluss, mit der Rolle :splitter (Stileigenschaft 15).
               [:box {:id (.. prefix ".gap") :style :splitter :pointer {:ignore true}}]
               [:box {:id (.. prefix ".second") :style (or opts.second-role :panel)}]]
              ;; Die Trefferzone liegt hinter den Flächen in der Zeichen- und Trefferfolge und zeichnet nichts.
              [:box {:id (.. prefix ".divider")
                     :pointer {:hit true :drag true :cursor (if (= axis :x) :ew-resize :ns-resize)}
                     ;; Der Griff ist per Tastatur erreichbar (Pfeile verschieben ihn); der Zeiger fokussiert
                     ;; ihn beim Druck.
                     :focusable true :takes-arrows true}]]
        root (ui.build-under tree {:parent opts.parent :ids ids})
        entry {:root root :body (. ids (.. prefix ".body"))
               :first (. ids (.. prefix ".first")) :gap (. ids (.. prefix ".gap"))
               :second (. ids (.. prefix ".second"))
               :divider (. ids (.. prefix ".divider")) :axis axis
               :position (or opts.position 200) :min-first (or opts.min-first 60)
               :min-second (or opts.min-second 60) :max-first opts.max-first
               :thickness thickness :hit hit :on-change opts.on-change
               :native native :dragging false :active false :offset 0 :press 0
               :last-x nil :last-y nil :last-w nil :last-h nil}]
    ;; Die Trefferzone zeichnet nichts: keine Rolle, keine Füllung, keine Kante.
    (engine.set-element-style entry.divider 0)
    (engine.set-element-style-property entry.divider 0 0 0 0 0)
    (engine.set-element-style-property entry.divider 2 0 0 0 0)
    (when entry.native
      (engine.set-element-grow entry.second 1)
      (engine.set-element-clip entry.first true)
      (engine.set-element-clip entry.second true))
    (if (= axis :x)
        (engine.set-element-size entry.gap thickness -1)
        (engine.set-element-size entry.gap -1 thickness))
    (table.insert (. (store) :splitters) entry)
    (splitter-layout entry)
    (splitter-sync entry)
    entry))

(fn splitter-handler [entry callbacks]
  ;; Ohne Rechteckabfrage: der Zug rechnet nur mit den Deltas; die Lage setzt splitter-layout. Den Rahmen nimmt es
  ;; aus `entry.root-rect` (zuletzt vom Sync aus dem Layout der Anwendung), weil er beim Ziehen stehen bleibt; ohne
  ;; diese Angabe liest es ihn selbst.
  (splitter-mark entry)
  (let [vertical (= entry.axis :x)]
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button _x _y dx dy _wx _wy key) (engine.ui-event index)]
        (when (and target (= target entry.divider))
          (if (= kind :press)
              (when (= button 1)
                (set entry.dragging true))
              (= kind :drag-move)
              (when entry.dragging
                (let [scale (unit-scale)
                      travel (if vertical (/ dx scale) (/ dy scale))]
                  (set entry.position (+ entry.position travel))
                  (splitter-layout entry entry.root-rect)
                  (call entry.on-change callbacks entry :drag)))
              (= kind :release)
              (when (and (= button 1) entry.dragging)
                (set entry.dragging false)
                (call entry.on-change callbacks entry :release))
              (= kind :drag-end)
              (when entry.dragging
                (set entry.dragging false)
                (call entry.on-change callbacks entry :release))
              (= kind :key)
              (when (or (= key KEY-LEFT) (= key KEY-UP) (= key KEY-RIGHT) (= key KEY-DOWN))
                (let [step (if (or (= key KEY-LEFT) (= key KEY-UP)) -10 10)]
                  (set entry.position (+ entry.position step))
                  (splitter-layout entry entry.root-rect)
                  (call entry.on-change callbacks entry :key)))
              nil)))))
  entry)

;; --- Register ---

(fn place-mark [entry]
  "Gestaltungssystem: Akzentlinie oben am gewählten Reiter (ui_tab_mark); ohne Linie im Thema ohne Wirkung."
  (let [tab (. entry.tabs entry.selected)]
    (when (and tab entry.mark)
      (let [(tx ty tw _th) (rect-of tab)]
        (tab-mark.place entry.mark tx ty tw)))))

(fn place-foot [entry]
  ":foot: Der gewählte Reiter läuft mit seiner Fläche :foot Bildpunkte tief in die Seite (offener Fuß)."
  (let [tab (. entry.tabs entry.selected)]
    (when (and tab entry.foot (engine.element? entry.foot))
      (let [(tx ty tw th) (rect-of tab)]
        (set-place entry.foot (+ tx 1) (+ ty th (- entry.foot-size 1)) (math.max 1 (- tw 2)) entry.foot-size)
        (engine.set-element-hidden entry.foot false)))))

(fn tab-widths [entry w]
  "Breiten der Reiter: gleich breit (Vorgabe, :variant :segment mit gemeinsamer Naht) oder nach Inhalt (:fit)."
  (let [count (length entry.tabs)
        widths []]
    (if entry.fit
        (each [index _ (ipairs entry.tabs)]
          (table.insert widths (. entry.fit-widths index)))
        (for [index 1 count]
          (let [left (math.floor (/ (* (- index 1) w) count))
                right (math.floor (/ (* index w) count))]
            (table.insert widths (math.max 1 (+ (- right left) (if (< index count) (or entry.overlap 0) 0)))))))
    widths))

(fn tabs-place [entry]
  "Verteilt Reiter und Beschriftungen gleichmäßig über die Leiste und legt die Seiten darunter; rechnet nur bei
  geänderter Größe neu. :fit setzt jeden Reiter so breit wie sein Inhalt und lässt sie einander um
  :overlap Bildpunkte überdecken (gemeinsame Naht)."
  (let [count (length entry.tabs)
        (x y w h) (rect-of entry.root)
        strip-h entry.tab-height]
    (when (or (not= entry.last-width w) (not= entry.last-height h))
      (set entry.last-width w)
      (set entry.last-height h)
      (set-place entry.strip x y w strip-h)
      (set-place entry.body x (+ y strip-h) w (math.max 1 (- h strip-h)))
      (if (or entry.fit entry.seam)
          (let [widths (tab-widths entry w)]
            (var left x)
            (for [index 1 count]
              (let [width (. widths index)]
                (set-place (. entry.tabs index) left y width strip-h)
                (set-place (. entry.lines index) left y width strip-h)
                (set-place (. entry.pages index) x (+ y strip-h) w (math.max 1 (- h strip-h)))
                (set left (+ left width (- (or entry.overlap 0)))))))
          (for [index 1 count]
            (let [left (+ x (math.floor (/ (* (- index 1) w) count)))
                  right (+ x (math.floor (/ (* index w) count)))]
              (set-place (. entry.tabs index) left y (math.max 1 (- right left 1)) strip-h)
              (set-place (. entry.lines index) left y (math.max 1 (- right left 1)) strip-h)
              (set-place (. entry.pages index) x (+ y strip-h) w (math.max 1 (- h strip-h))))))
      (when entry.foot (place-foot entry))
      (place-mark entry)))
  entry)

(fn tab-select [entry index callbacks]
  "Wählt einen Reiter (deaktivierte werden übergangen) und zeigt genau seine Seite."
  (let [count (length entry.items)]
    (when (> count 0)
      (let [wanted (if (< index 1) count (if (> index count) 1 index))
            item (. entry.items wanted)]
        (when item.enabled
          (set entry.selected wanted)
          (for [i 1 count]
            (let [tab (. entry.tabs i)
                  label (. entry.labels i)
                  icon (. entry.icons i)
                  page (. entry.pages i)
                  on (= i wanted)]
              (engine.set-element-selected tab on)
              (engine.set-element-selected label on)
              (when (and icon entry.tint-symbols)
                ;; Das Symbol des gewählten Reiters trägt seine eigene Tönung (Rolle :selected-symbol-role) oder
                ;; den Akzent der Rolle :symbol.
                (engine.set-element-selected icon on)
                (when entry.selected-symbol-role
                  (engine.set-element-style icon (if on entry.selected-symbol-role entry.symbol-role))))
              (engine.set-element-hidden page (not on))))
          (when entry.foot (place-foot entry))
          (place-mark entry)
          (call entry.on-change callbacks entry wanted)
          (when callbacks (engine.focus-element entry.strip))))))
  entry)

(fn tab-neighbour [entry direction]
  "Nächster aktivierter Reiter in Richtung -1/+1 mit Umlauf, oder nil."
  (let [count (length entry.items)]
    (when (> count 0)
      (var index entry.selected)
      (var found nil)
      (for [_ 1 count &until found]
        (set index (+ 1 (% (+ index direction -1) count)))
        (when (. entry.items index :enabled) (set found index)))
      found)))

(fn tabs-create [options]
  "Register. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht), :items (Liste aus {:text :symbol :enabled}),
  :selected (Vorgabe 1), :tab-height (Vorgabe 34), :on-change (Rückrufname). Liefert :root, :strip, :tabs, :labels,
  :pages; jede Seite ist eine freie Fläche für den Inhalt. Für Anwendungsstile, alles Optionen: :fit (Breite nach
  Inhalt: Text plus :tab-padding, Vorgabe 24, plus Symbol), :overlap
  (Naht in Bildpunkten, bei :fit Vorgabe 1), :tint-symbols (das Symbol des gewählten Reiters wird getönt, Rolle
  :selected-symbol-role), :foot (offener Fuß: der gewählte Reiter läuft so viele Bildpunkte, Vorgabe 2, in die Seite),
  :variant :segment (gleich breit, gewählter Reiter in der Auswahlfarbe der Rolle, gemeinsame 1-Bildpunkt-Naht, nur die
  äußeren Ecken rund), :tab-role, :strip-role, :page-role (Rollennamen der Anwendung)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 320 200]))
        items (or opts.items [])
        _ (assert (> (length items) 0) "ui_widgets_window_layout: Register ohne Reiter")
        selected (math.max 1 (math.min (length items) (or opts.selected 1)))
        tab-height (or opts.tab-height (metrics.get :tab-height))
        prefix (next-prefix :register)
        ids {}
        segment (= opts.variant :segment)
        tab-role (or opts.tab-role :tab-page)
        strip-role (or opts.strip-role :tab-strip-page)
        tree [:free {:id (.. prefix ".root") :rect [x y w h]}
              [:box {:id (.. prefix ".strip") :rect [x y w tab-height] :style strip-role
                     :pointer {:hit true} :focusable true :takes-arrows true}]
              [:free {:id (.. prefix ".body") :rect [x (+ y tab-height) w (math.max 1 (- h tab-height))]}]]
        tab-elements []]
    (each [_ item (ipairs items)]
      (let [index (+ (length tab-elements) 1)
            tab-id (.. prefix ".tab" index)
            line-id (.. prefix ".line" index)
            label-id (.. prefix ".label" index)
            icon-id (.. prefix ".icon" index)
            enabled (not= item.enabled false)
            symbol (or item.symbol "")
            tab [:box {:id tab-id :style tab-role :pointer {:hit true :disabled (not enabled)}}]
            line [:free {:id line-id :layout :line :gap (metrics.get :gap) :align :center :justify :center}]
            label [:text {:id label-id :style (if enabled tab-role :dim) :text (or item.text "")
                          :padding 0 :align-x :center :align-y :center :pointer {:ignore true}}]]
        ;; Eine Rolle der Anwendung nennt Schrift und Größe selten; dann gelten die des Themas.
        (when opts.tab-role
          (tset label 2 :font (widgets-theme.sans-font))
          (tset label 2 :size (metrics.get :font-body)))
        (when (> (length symbol) 0)
          (table.insert line [:box {:id icon-id :style :symbol :symbol symbol :symbol-size (metrics.get :icon-size-small)
                                    :width (metrics.get :icon-size-small) :height (metrics.get :icon-size-small) :pointer {:ignore true}}]))
        (table.insert line label)
        (table.insert tab line)
        (table.insert tree tab)
        (table.insert tab-elements {:id tab-id :line line-id :label label-id :icon icon-id
                                    :symbol symbol :enabled enabled :text (or item.text "")})))
    (when opts.foot
      (table.insert tree [:box {:id (.. prefix ".foot") :style tab-role :selected true :hidden true
                                :pointer {:ignore true}}]))
    (let [root (ui.build-under tree {:parent opts.parent :ids ids})
          entry {:root root :strip (. ids (.. prefix ".strip")) :body (. ids (.. prefix ".body"))
                 :items [] :tabs [] :lines [] :labels [] :icons [] :pages [] :selected selected
                 :tab-height tab-height :on-change opts.on-change
                 :fit opts.fit :seam segment :overlap (or opts.overlap (if (or opts.fit segment) 1 0))
                 :tint-symbols opts.tint-symbols :selected-symbol-role (and opts.selected-symbol-role
                                                                          (engine.style-role opts.selected-symbol-role))
                 :symbol-role (engine.style-role :symbol)
                 :foot (. ids (.. prefix ".foot")) :foot-size (if opts.foot (if (= opts.foot true) 2 opts.foot) 0)}]
      (each [_ element (ipairs tab-elements)]
        (let [page (engine.element :box entry.body)]
          (engine.set-element-style page (or (engine.style-role (or opts.page-role :panel)) 0))
          (engine.set-element-pointer page {:hit true})
          (table.insert entry.items {:enabled element.enabled :text element.text})
          (table.insert entry.tabs (. ids element.id))
          (table.insert entry.lines (. ids element.line))
          (table.insert entry.labels (. ids element.label))
          (table.insert entry.icons (if (> (length element.symbol) 0) (. ids element.icon) false))
          (table.insert entry.pages page)))
      ;; Gestaltungssystem: eine Akzentlinie je Register, über den Reitern (nicht im Segmentstil, der die Wahl als
      ;; Fläche zeigt).
      ;; Mit eigenen Rollen der Anwendung (:tab-role) bleibt der Reiter, wie die Anwendung ihn zeichnet.
      (when (and (not segment) (not opts.tab-role)) (set entry.mark (tab-mark.create entry.root)))
      (when entry.foot
        ;; Der Fuß hat keinen Verlauf und keinen Rand: nur die Fläche des gewählten Reiters.
        (engine.set-element-style-property entry.foot 11 0 0 0 0)
        (engine.set-element-style-property entry.foot 2 0 0 0 0))
      (when opts.fit
        ;; Breite nach Inhalt: gemessener Text, Symbol samt Abstand und Rand (:tab-padding, Vorgabe 24).
        (set entry.fit-widths [])
        (each [index element (ipairs tab-elements)]
          (let [label (. entry.labels index)
                size (or (engine.element-font-size label) (metrics.get :font-body))
                font (or (engine.element-font label) 0)
                text-width (engine.text-width element.text size font)
                symbol-width (if (> (length element.symbol) 0)
                                 (+ (metrics.get :icon-size-small) (metrics.get :gap)) 0)]
            (table.insert entry.fit-widths (math.ceil (+ text-width symbol-width (or opts.tab-padding 24)))))))
      (when segment
        ;; Nur die äußeren Ecken sind rund; die Naht teilen sich zwei Reiter (Rand der Rolle, Überdeckung 1).
        (let [count (length entry.tabs)
              radius (or opts.radius 3)]
          (each [index tab (ipairs entry.tabs)]
            (let [left (if (= index 1) radius 0)
                  right (if (= index count) radius 0)]
              (engine.set-element-style-property tab 3 left right right left)))))
      (table.insert (. (store) :tabs) entry)
      (tabs-place entry)
      (tab-select entry selected nil)
      entry)))

(fn tabs-handler [entry callbacks]
  (let [count (length entry.tabs)]
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target _related button _x _y _dx _dy _wx _wy key) (engine.ui-event index)]
        (when target
          (if (= kind :click)
              (when (= button 1)
                (var chosen nil)
                (for [i 1 count &until chosen]
                  (when (and (. entry.items i :enabled) (inside? target (. entry.tabs i)))
                    (set chosen i)))
                (when chosen (tab-select entry chosen callbacks)))
              (and (= kind :key) (= target entry.strip))
              (when (or (= key KEY-LEFT) (= key KEY-RIGHT) (= key KEY-UP) (= key KEY-DOWN)
                        (= key KEY-HOME) (= key KEY-END))
                (let [wanted (if (= key KEY-HOME) 1
                                 (if (= key KEY-END) count
                                     (tab-neighbour entry (if (or (= key KEY-LEFT) (= key KEY-UP)) -1 1))))]
                  (when wanted (tab-select entry wanted callbacks))))
              nil)))))
  entry)

;; --- Ausklappbarer Abschnitt ---

(fn disclosure-symbol [entry]
  (let [visual (engine.element-visual entry.icon)]
    (when visual
      (engine.set-box-symbol visual (if entry.expanded "tree-open" "tree-closed") (symbol-pixels (metrics.get :icon-size-small))))))

(fn disclosure-place [entry]
  (let [(x y w h) (rect-of entry.root)
        head entry.header-height]
    (set-place entry.header x y w head)
    (set-place entry.icon (+ x (metrics.get :field-inset)) (+ y (math.floor (/ (- head (metrics.get :icon-size-small)) 2))) (metrics.get :icon-size-small) (metrics.get :icon-size-small))
    ;; Die Beschriftung ist eine Zeile; ihr Rechteck ist die Zeilenbox, senkrecht mittig im Kopf.
    (let [label-x (+ x (metrics.get :field-inset) (metrics.get :icon-size-small) (metrics.get :gap))
          label-w (math.max 1 (- w (+ (metrics.get :field-inset) (metrics.get :icon-size-small) (metrics.get :gap) (metrics.get :field-inset))))
          size (or (engine.element-font-size entry.label) (metrics.get :font-body))
          (lx ly lw lh) (typo.line-rect label-x y label-w head size)]
      (set-place entry.label lx ly lw lh))
    (set-place entry.body x (+ y head) w (math.max 1 (- h head))))
  entry)

(fn disclosure-toggle [entry callbacks expanded]
  (set entry.expanded (= expanded true))
  (engine.set-element-hidden entry.body (not entry.expanded))
  (disclosure-symbol entry)
  (call entry.on-change callbacks entry entry.expanded)
  entry)

(fn disclosure-create [options]
  "Ausklappbarer Abschnitt. options: :parent (Pflicht), :rect [x y Breite Höhe] (Pflicht), :text,
  :expanded (Vorgabe aus), :header-height (Vorgabe 30), :on-change (Rückrufname). Liefert :root, :header,
  :icon, :label, :body; der Inhalt wird frei unter :body platziert."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 280 120]))
        header-height (or opts.header-height (metrics.get :disclosure-height))
        prefix (next-prefix :section)
        ids {}
        expanded (= opts.expanded true)
        tree [:free {:id (.. prefix ".root") :rect [x y w h]}
              [:box {:id (.. prefix ".header") :style :disclosure :pointer {:hit true}
                     :focusable true}]
              [:box {:id (.. prefix ".icon") :style :symbol :pointer {:ignore true}}]
              [:text {:id (.. prefix ".label") :style :disclosure :text (or opts.text "")
                      :align-x :start :align-y :center :pointer {:ignore true}}]
              [:box {:id (.. prefix ".body") :style :panel :hidden (not expanded)
                     :pointer {:hit true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids})
        entry {:root root :header (. ids (.. prefix ".header")) :icon (. ids (.. prefix ".icon"))
               :label (. ids (.. prefix ".label")) :body (. ids (.. prefix ".body"))
               :expanded expanded :header-height header-height :on-change opts.on-change}]
    (engine.set-element-hidden entry.body (not entry.expanded))
    (disclosure-symbol entry)
    (disclosure-place entry)
    (table.insert (. (store) :disclosures) entry)
    entry))

(fn disclosure-handler [entry callbacks]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button _x _y _dx _dy _wx _wy key) (engine.ui-event index)]
      (when target
        (if (= kind :click)
            (when (and (= button 1) (= target entry.header))
              (disclosure-toggle entry callbacks (not entry.expanded)))
            (= kind :key)
            (when (and (= target entry.header) (or (= key KEY-SPACE) (= key KEY-RETURN)))
              (disclosure-toggle entry callbacks (not entry.expanded)))
            nil))))
  entry)

(fn layout-handler [_entry callbacks]
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (let [splitters state.splitters
            tabs state.tabs
            disclosures state.disclosures
            bars (scrollbar.store)]
        ;; Eine Bildlaufleiste kam oder ging (etwa im Skripteditor): Trefferzonen neu, damit eine Bahn
        ;; an der Kante dem Balken gehört, auch wenn sie erst nach dem Layout des Rahmens erschien. Selten (nur bei
        ;; einem Wechsel der Sichtbarkeit), nicht je Schritt.
        (when bars.changed
          (set bars.changed false)
          (for [i 1 (length splitters)]
            (let [entry (. splitters i)]
              (when (and (engine.element? entry.root) entry.divider (engine.element? entry.divider)
                         (panes-visible? entry))
                (place-hit entry)))))
        (for [i 1 (length splitters)]
          (let [entry (. splitters i)]
            ;; Kein `splitter-sync` je Schritt: Rahmen und Zone setzt die Anwendung nach dem Layout
            ;; (`sync-splitters`/`place-hits`); hier zählen nur Ereignisse und die Färbung der Linie.
            (when (engine.element? entry.root) (splitter-handler entry callbacks))))
        (for [i 1 (length tabs)]
          (let [entry (. tabs i)]
            (when (engine.element? entry.root)
              (tabs-place entry)
              (tabs-handler entry callbacks))))
        (for [i 1 (length disclosures)]
          (let [entry (. disclosures i)]
            (when (engine.element? entry.root) (disclosure-handler entry callbacks))))
        ;; Abgeräumte Teiler, Register und Aufklapper (ein Neubau ihres Widgets, etwa der Ressourcenliste) fallen
        ;; danach aus den Listen; sonst wüchsen sie mit jedem Neubau.
        (for [i (length splitters) 1 -1]
          (when (not (engine.element? (. splitters i :root))) (table.remove splitters i)))
        (for [i (length tabs) 1 -1]
          (when (not (engine.element? (. tabs i :root))) (table.remove tabs i)))
        (for [i (length disclosures) 1 -1]
          (when (not (engine.element? (. disclosures i :root))) (table.remove disclosures i))))))
  nil)

(window.add-handler layout-handler)

{:store store :arrange arrange :set-native-position set-native-position
 :splitter splitter-create :splitter-create splitter-create :splitter-layout splitter-layout
 :splitter-sync splitter-sync :splitter-mark splitter-mark :sync-splitters sync-splitters
 :place-hits place-hits :place-hit place-hit
 :tabs tabs-create :tabs-create tabs-create :tab-select tab-select :tab-neighbour tab-neighbour :tabs-place tabs-place
 :disclosure disclosure-create :disclosure-create disclosure-create
 :disclosure-toggle disclosure-toggle :disclosure-place disclosure-place}
