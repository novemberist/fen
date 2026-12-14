;; Achsenkreuz oben rechts in der perspektivischen 3D-Ansicht der Szene (wie Godot). Drei Achsen X rot, Y grün, Z blau mit runden Köpfen und Buchstaben, die negativen
;; als blasse Kreise ohne Buchstaben; das Kreuz zeigt die Lage der Achsen im Bild der Kamera und zeichnet Vorderes über
;; Hinterem. Ein Klick auf einen Kopf führt den Befehl der Achsenansicht aus (view.front … view.bottom, dieselben
;; Befehle wie Ziffernblock und Kameramenü), Ziehen an einem Kopf kreist die Kamera um ihr Ziel wie die mittlere Taste.
;;
;; Das Kreuz ist für den Zeiger durchlässig (eine Zeichnung mit :pointer {:ignore true}): Der Treffertest der Elemente
;; meldet darüber weiter das 3D-Bild, Griff, Rad, Kamerataste und Fokusabgabe wirken dort wie überall im Bild. Die Köpfe
;; trifft dieses Modul selbst aus der Lage des Zeigers; editor_scene fragt `taken?`, bevor es den Strahl schickt.
;;
;;   (axes.scene-step s record ui font over free feel)  ; je Schritt der Szenenansicht; liefert einen Befehl oder nil
;;   (axes.finish s record)                             ; am Ende des Schritts: Köpfe legen, bei Änderung zeichnen
;;   (axes.taken? s)                                     ; ob ein Druck auf einem Kopf läuft (dann keine Auswahl)
;;   (axes.head-of s name)                               ; Bildlage (dp) eines Kopfs ("X+" … "Z-") für Drehbücher
;;
;; Je Schritt entsteht keine Tabelle und keine Closure: Lage, Köpfe und Zeichnung werden nur bei Änderung gerechnet,
;; in feste Felder des Zustands und der Köpfe.
(local engine (require :engine))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local theme (require :ui_theme))
(local camera-math (require :viewport_camera))
(local scene-edit (require :scene_edit))
(local split (require :editor_views))
(local cam (require :editor_scene_camera))

;; Maße in dp: Kantenlänge des Kreuzes (Godot 80), Durchmesser der Köpfe (Godot 16; hier 14 wie der Auftrag), Abstand
;; zum Rand des Bildes, Strichbreite der Achsen. Ein Zug gilt als Ziehen statt Klick ab DRAG-START dp Weg.
(local SIZE 80)
(local HEAD 14)
(local INSET 6)
(local LINE 2)
(local DRAG-START 3)
;; Mittelpunkt bis Kopfmitte: so weit, dass ein Kopf ganz im Quadrat liegt.
(local REACH (- (/ SIZE 2) (/ HEAD 2) 1))
;; Treffer eines Kopfs: sein Halbmesser und 1 dp.
(local HIT (+ (/ HEAD 2) 1))

;; Je Achse: Rolle der Achsfarbe im Thema, Buchstabe, Befehl für den positiven und den negativen Kopf. +X blickt von
;; rechts (das Auge steht auf +X), +Y von oben, +Z von vorn (Godot: Kopf +X = Ansicht rechts, +Y = oben, +Z = vorn).
(local AXES [{:index 1 :role "axis-x" :letter "X" :plus "view.right" :minus "view.left"}
             {:index 2 :role "axis-y" :letter "Y" :plus "view.top" :minus "view.bottom"}
             {:index 3 :role "axis-z" :letter "Z" :plus "view.front" :minus "view.back"}])

;; Ersatzfarben (linear) ohne geladenes Thema; sonst gelten die Achsfarben des Inspektors (Rollen :axis-x …).
(local FALLBACK {"axis-x" [0.85 0.04 0.05 1] "axis-y" [0.03 0.64 0.20 1] "axis-z" [0.12 0.37 0.85 1]})

(fn axis-value [role]
  "Achsfarbe des Themas: der gemerkte Wert [r g b a] der Textfarbe der Rolle (dieselbe Tabelle, solange das Thema sie
  nicht neu setzt) oder der Ersatz."
  (or (theme.value-of role 0 4) (. FALLBACK role)))

(fn ensure-heads [state]
  "Legt die sechs Köpfe neben dem Geometriecache der Ansicht ab. Beide überstehen F5 gemeinsam."
  (when (not state.heads)
    (let [heads []]
      (each [_ axis (ipairs AXES)]
        (table.insert heads {:axis axis :sign 1 :command axis.plus :name (.. axis.letter "+")
                             :rank (* 2 axis.index) :x 0 :y 0 :depth 0})
        (table.insert heads {:axis axis :sign -1 :command axis.minus :name (.. axis.letter "-")
                             :rank (+ 1 (* 2 axis.index)) :x 0 :y 0 :depth 0}))
      (set state.heads heads)
      (set state.hx nil))))

(fn behind? [a b]
  "Sortierung von hinten nach vorn; bei gleicher Tiefe die feste Folge (x, y, z; positiv vor negativ), damit das Bild
  nicht von der Sortierung abhängt. Eine Funktion des Moduls, keine Closure je Aufruf."
  (if (not= a.depth b.depth) (> a.depth b.depth) (< a.rank b.rank)))

(fn component [i x y z]
  (if (= i 1) x (= i 2) y z))

(fn layout-heads [state eye target]
  "Lage der sechs Köpfe im Bild (dp) und ihre Tiefe aus der Blickbasis der Kamera, nur wenn sich Kamera oder Rechteck
  geändert haben. Die Weltachse e_i liegt im Bild bei (rechts_i, oben_i) mit rechts = voraus × Welt-oben wie
  viewport_camera; y der Oberfläche wächst nach unten, die Tiefe ist voraus_i (positiv: vom Betrachter weg)."
  (when (not (and (= state.hx state.x) (= state.hy state.y)
                  (= state.ex (. eye 1)) (= state.ey (. eye 2)) (= state.ez (. eye 3))
                  (= state.tx (. target 1)) (= state.ty (. target 2)) (= state.tz (. target 3))))
    (set state.hx state.x) (set state.hy state.y)
    (set state.ex (. eye 1)) (set state.ey (. eye 2)) (set state.ez (. eye 3))
    (set state.tx (. target 1)) (set state.ty (. target 2)) (set state.tz (. target 3))
    (set state.layout (+ (or state.layout 0) 1))
    (let [dx (- (. target 1) (. eye 1)) dy (- (. target 2) (. eye 2)) dz (- (. target 3) (. eye 3))
          len (math.max 1e-6 (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
          fx (/ dx len) fy (/ dy len) fz (/ dz len)
          flat (math.max 1e-6 (math.sqrt (+ (* fx fx) (* fz fz))))
          rx (/ (- fz) flat) rz (/ fx flat)
          ux (- (* 0 fz) (* rz fy)) uy (- (* rz fx) (* rx fz)) uz (- (* rx fy) (* 0 fx))
          cx (+ state.x (/ SIZE 2)) cy (+ state.y (/ SIZE 2))]
      (each [_ head (ipairs state.heads)]
        (let [i head.axis.index s head.sign]
          (set head.x (+ cx (* s REACH (component i rx 0 rz))))
          (set head.y (- cy (* s REACH (component i ux uy uz))))
          (set head.depth (* s (component i fx fy fz)))))
      (table.sort state.heads behind?))))

(fn head-at [state x y]
  "Kopf unter dem Punkt (x, y) in dp (der vorderste, wenn sich Köpfe decken) oder nil. Rechnet mit der gelegten Lage."
  (var found nil)
  (for [i (length state.heads) 1 -1 &until found]
    (let [head (. state.heads i)
          dx (- x head.x) dy (- y head.y)]
      (when (<= (+ (* dx dx) (* dy dy)) (* HIT HIT))
        (set found head))))
  found)

;;; Zeichnung

(fn disc [d x y diameter]
  (let [r (/ diameter 2)]
    (engine.set-drawing-radius d r r r r)
    (engine.drawing-rect d (- x r) (- y r) diameter diameter)))

(fn draw-head [d state head cx cy size font]
  (let [color (axis-value head.axis.role)
        hovered (= state.hover head.name)
        ;; Überfahren: 35 % zu Weiß.
        lift (if hovered 0.35 0)
        r (+ (. color 1) (* lift (- 1 (. color 1))))
        g (+ (. color 2) (* lift (- 1 (. color 2))))
        b (+ (. color 3) (* lift (- 1 (. color 3))))
        ring (if hovered 1 0.8)
        fill (if hovered 0.55 0.3)]
    (if (> head.sign 0)
        (do
          ;; Achse vom Mittelpunkt bis an den Kopf, dann der Kopf mit dem Buchstaben (dunkel wie in Godot).
          (engine.set-drawing-radius d 0 0 0 0)
          (engine.set-drawing-border d 0 0 0 0 0)
          (engine.set-drawing-color d r g b 1)
          (engine.drawing-line d cx cy head.x head.y LINE)
          (disc d head.x head.y HEAD)
          (let [width (engine.text-width head.axis.letter size font)]
            (engine.set-drawing-font d font size)
            (engine.set-drawing-color d 0 0 0 0.92)
            (engine.drawing-text d (- head.x (/ width 2)) (- head.y (* 0.6 size)) head.axis.letter)))
        (do
          ;; Negative Achse: blasser Kreis mit Ring in der Achsfarbe, ohne Buchstaben und ohne Strich.
          (engine.set-drawing-border d 1 r g b ring)
          (engine.set-drawing-color d r g b fill)
          (disc d head.x head.y HEAD)
          (engine.set-drawing-border d 0 0 0 0 0)))))

(fn draw [state]
  "Zeichnet das Kreuz neu, wenn sich Lage der Köpfe, Hervorhebung, Ziehen, Achsfarben, Schrift oder Schriftgröße seit
  dem letzten Mal geändert haben. Die Achsfarben vergleicht es an der Tabelle, die das Thema für die Rolle gemerkt hat:
  Jedes Setzen eines Stilwerts legt dort eine neue an (ui_theme.put)."
  (let [d state.drawing
        size (metrics.get :font-body)
        font (or state.font 0)
        cx-color (axis-value "axis-x") cy-color (axis-value "axis-y") cz-color (axis-value "axis-z")]
    (when (and d (not (and (= state.drawn-layout state.layout) (= state.drawn-hover state.hover)
                           (= state.drawn-active state.active) (= state.drawn-size size) (= state.drawn-font font)
                           (= state.drawn-cx cx-color) (= state.drawn-cy cy-color) (= state.drawn-cz cz-color))))
      (set state.drawn-layout state.layout) (set state.drawn-hover state.hover) (set state.drawn-active state.active)
      (set state.drawn-size size) (set state.drawn-font font)
      (set state.drawn-cx cx-color) (set state.drawn-cy cy-color) (set state.drawn-cz cz-color)
      (let [cx (+ state.x (/ SIZE 2))
            cy (+ state.y (/ SIZE 2))]
        (engine.begin-drawing d)
        ;; Überfahren oder Ziehen: eine blasse Scheibe hinter dem Kreuz (wie Godot).
        (when (or state.hover state.active)
          (engine.set-drawing-border d 0 0 0 0 0)
          (engine.set-drawing-color d 1 1 1 (or (and state.active 0.07) 0.04))
          (disc d cx cy SIZE))
        (each [_ head (ipairs state.heads)]
          (draw-head d state head cx cy size font))
        (engine.end-drawing d))
      true)))

;;; Lage

(fn hide [state]
  (when (and state.element (engine.element? state.element) (not state.hidden))
    (engine.set-element-hidden state.element true))
  (set state.hidden true)
  (set state.shown false)
  (set state.hover nil)
  (set state.pressed nil)
  (set state.active nil))

(fn place-rect [state view-x view-y view-w view-h]
  "Rechte obere Ecke des Ansichtsrechtecks; false, wenn das Kreuz nicht hineinpasst."
  (if (and (>= view-w (+ SIZE (* 2 INSET))) (>= view-h (+ SIZE (* 2 INSET))))
      (do (set state.x (- (+ view-x view-w) INSET SIZE))
          (set state.y (+ view-y INSET))
          true)
      false))

(fn locate [state ui-state record]
  "Lage des Kreuzes (state.x, state.y in dp) aus dem 3D-Rechteck und der Teilung; gerechnet nur, wenn sich das
  Rechteck (eine neue Tabelle bei jeder Änderung, editor_scene.place) oder die Teilung geändert hat. Liefert, ob das
  Kreuz steht: im Einzelbild in der Ecke des Bilds, bei vier Ansichten in der von Platz 1, orthografisch nicht."
  (let [rect (and ui-state ui-state.viewport-rect)
        mode (if record (scene-edit.view-mode record) :single)]
    (when (not (and (= state.view rect) (= state.mode mode)))
      (set state.view rect)
      (set state.mode mode)
      (set state.fits
           (if (not rect) false
               (= mode :single) (place-rect state (. rect 1) (. rect 2) (. rect 3) (. rect 4))
               (= mode :quad) (let [first (. (split.quad-rects rect) 1)]
                                (place-rect state (. first 1) (. first 2) (. first 3) (. first 4)))
               false)))
    state.fits))

(fn place [state parent font]
  "Legt die Zeichnung unter parent (das 3D-Element) an oder auf state.x, state.y um. Ein Element, das mit seinem
  Elternteil fortgenommen wurde (Neubau der Ansicht, F5), entsteht neu."
  (set state.font font)
  (when (not (and state.element (engine.element? state.element) (= (engine.element-parent state.element) parent)))
    (when (and state.element (engine.element? state.element)) (engine.remove-element state.element))
    (set state.element (ui.build-under [:drawing {:id "view.axes" :rect [state.x state.y SIZE SIZE]
                                                  :pointer {:ignore true}}]
                                       {:parent parent :ids {}}))
    (set state.drawing (engine.element-visual state.element))
    (set state.placed-x state.x) (set state.placed-y state.y)
    (set state.drawn-layout nil)
    (set state.hidden false))
  (when (not (and (= state.placed-x state.x) (= state.placed-y state.y)))
    (set state.placed-x state.x) (set state.placed-y state.y)
    (engine.set-element-rect state.element state.x state.y SIZE SIZE))
  (when state.hidden
    (set state.hidden false)
    (engine.set-element-hidden state.element false))
  (set state.shown true))

;;; Zeiger

(fn step [state over x y pressed down free]
  "Zeiger über dem Bild (over), Lage in dp, linke Taste (pressed: in diesem Schritt, down: gehalten), free: ein Druck
  würde hier wirken (kein Griff unter dem Zeiger, kein Griffzug, keine Kamerataste). Hervorgehoben wird nur, was ein
  Druck träfe. Liefert :click und den Befehl des Kopfs, :drag (Zug läuft) oder nil."
  (let [head (when (and over free (not state.active)) (head-at state x y))]
    (set state.hover (and head (not state.pressed) head.name))
    (when (and pressed head (not state.pressed))
      (set state.pressed head)
      (set state.press-x x)
      (set state.press-y y)
      (set state.hover head.name))
    (if (not state.pressed)
        nil
        (not down)
        ;; Loslassen: ohne Zug auf demselben Kopf ist es ein Klick.
        (let [was state.pressed
              was-drag state.active
              now (when (and over (not was-drag)) (head-at state x y))]
          (set state.pressed nil)
          (set state.active nil)
          (when (and (not was-drag) (= now was))
            (values :click was.command)))
        (do
          (when (and (not state.active)
                     (> (+ (^ (- x state.press-x) 2) (^ (- y state.press-y) 2)) (* DRAG-START DRAG-START)))
            (set state.active :drag)
            (set state.hover nil))
          (when state.active :drag)))))

(fn scene-step [s record ui-state font over free feel]
  "Je Schritt der Szenenansicht (editor_scene.step, vor Kamera, Griff und Strahl). ui-state nil: Ansicht ruht (kein
  Kreuz). over: Zeiger über dem 3D-Bild (over-viewport, das Kreuz ist durchlässig). free: siehe step. Ziehen an einem
  Kopf kreist die Kamera um ihr Ziel wie die mittlere Taste (feel: Empfindlichkeit). Liefert den Befehl eines
  geklickten Kopfs oder nil."
  (when (not s.axes) (set s.axes {:shown false :hidden true}))
  (let [state s.axes
        parent (and ui-state ui-state.viewport)]
    (if (not (and parent (engine.element? parent) (not (engine.element-hidden? parent)) (locate state ui-state record)))
        (do (hide state) nil)
        (let [camera record.camera
              scale (math.max (engine.ui-scale) 1e-6)
              (px py) (engine.mouse-position)
              x (/ px scale) y (/ py scale)]
          (place state parent font)
          (ensure-heads state)
          ;; Der Zeiger trifft die Köpfe, wie sie zuletzt gezeichnet wurden (das Bild, das der Nutzer sieht); nur ein
          ;; neu gelegtes Kreuz bekommt seine Lage sofort.
          (when (or (not= state.hx state.x) (not= state.hy state.y))
            (layout-heads state camera.eye camera.target))
          (let [(what command) (step state over x y (engine.mouse-pressed? :left) (engine.mouse-down? :left) free)]
            (when (= what :drag)
              (let [(dx dy) (engine.mouse-motion)]
                (when (or (not= dx 0) (not= dy 0))
                  (let [(ex ey ez) (camera-math.orbit camera.eye camera.target (* dx 0.01 feel) (* dy 0.01 feel))]
                    (cam.apply-eye record ex ey ez)))))
            (when (= what :click) command))))))

(fn finish [s record]
  "Am Ende des Schritts der Szenenansicht, nach Befehl, Kamerabedienung und Griff: Köpfe nach der Kamera dieses
  Schritts legen und bei Änderung zeichnen. So zeigt das Bild die Kamera, die es auch zeichnet."
  (let [state s.axes]
    (when (and state state.shown record)
      (layout-heads state record.camera.eye record.camera.target)
      (draw state))))

(fn taken? [s]
  "Ob ein Druck auf einem Kopf läuft; dann wählt der Strahl nichts."
  (and s.axes s.axes.pressed true))

(fn head-of [s name]
  "Bildlage (dp) und Tiefe eines Kopfs (\"X+\" … \"Z-\") in der zuletzt gelegten Lage; für Drehbücher."
  (let [heads (and s.axes s.axes.heads)]
    (when heads
      (var found nil)
      (each [_ head (ipairs heads) &until found]
        (when (= head.name name) (set found head)))
      (when found (values found.x found.y found.depth)))))

{: scene-step : finish : taken? : head-of : SIZE : HEAD : INSET : REACH : AXES}
