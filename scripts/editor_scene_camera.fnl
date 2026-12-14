;; Kamerabewegung der Szenenansicht — Auge und Ziel setzen, Verschieben, Zoomen und der Geher (unsichtbarer
;; Kapselkörper) des Gehmodus. Reine Rechnung auf dem Datensatz der Vorschau (scene_edit) und dem Zustand `s` der
;; Ansicht; keine Oberfläche. Aus editor_scene.fnl ausgegliedert (Grenze von 200 Locals je Lua-Datei), Verhalten gleich.
;;
;;   (cam.apply-eye record x y z) (cam.apply-target record x y z) (cam.pan record dx dy) (cam.zoom record wheel)
;;   (cam.walk-step record s) (cam.drop-walker s) (cam.walker-place s) (cam.walker-position s)
;;   (cam.input f record s over mx my recenter feel)   ; Bedienung je Schritt, für Szene und Reiter des Modells
(local engine (require :engine))
(local scene-edit (require :scene_edit))
(local camera-math (require :viewport_camera))
(local {: t} (require :lang))

(fn apply-eye [record ex ey ez]
  (let [eye record.camera.eye target record.camera.target]
    (set (. eye 1) ex) (set (. eye 2) ey) (set (. eye 3) ez)
    ;; Eine Ansicht außerhalb der Welt (Reiter des Modells auf seiner Bühne, editor_model) gibt die Kamera selbst weiter;
    ;; Kreisen, Verschieben, Zoomen, Fliegen und Ansichten rechnen für sie mit genau diesen Funktionen.
    ;; Im Isoliermodus steht die Kamera im Raum der Wurzel; scene_edit rechnet sie in die Welt. Mit einer
    ;; gewählten Ansicht setzt scene_edit alle Plätze (Platz 1 kann dann orthografisch sein).
    (if record.apply-camera (record.apply-camera record)
        (or record.iso-frame (not= (scene-edit.view-mode record) :single))
        (scene-edit.apply-camera record)
        (engine.set-viewport-camera ex ey ez (. target 1) (. target 2) (. target 3)))))

(fn apply-target [record tx ty tz]
  (let [eye record.camera.eye target record.camera.target]
    (set (. target 1) tx) (set (. target 2) ty) (set (. target 3) tz)
    (if record.apply-camera (record.apply-camera record)
        (or record.iso-frame (not= (scene-edit.view-mode record) :single))
        (scene-edit.apply-camera record)
        (engine.set-viewport-camera (. eye 1) (. eye 2) (. eye 3) tx ty tz))))

(fn forward-of [record]
  (let [e record.camera.eye t record.camera.target
        dx (- (. t 1) (. e 1)) dy (- (. t 2) (. e 2)) dz (- (. t 3) (. e 3))
        len (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))]
    (if (< len 1e-6) (values 0 0 -1) (values (/ dx len) (/ dy len) (/ dz len)))))

(fn pan [record dx dy]
  (let [(fx fy fz) (forward-of record)
        rx (- fz) rz fx
        rlen (math.sqrt (+ (* rx rx) (* rz rz)))
        (rx ry rz) (if (< rlen 1e-6) (values 1 0 0) (values (/ rx rlen) 0 (/ rz rlen)))
        (ux uy uz) (values (- (* ry fz) (* rz fy)) (- (* rz fx) (* rx fz)) (- (* rx fy) (* ry fx)))
        e record.camera.eye t record.camera.target
        ;; Meter je Bildpunkt des Zugs: in der Szene fest 0,01; der Reiter des Modells nennt ihn nach Abstand und Bild
        ;; (record.pan-scale), damit ein Ball von 5 cm und eine Stadt gleich dem Zeiger folgen.
        k (or record.pan-scale 0.01)
        mx (* (- dx) k) my (* dy k)]
    (set (. e 1) (+ (. e 1) (* mx rx) (* my ux)))
    (set (. e 2) (+ (. e 2) (* mx ry) (* my uy)))
    (set (. e 3) (+ (. e 3) (* mx rz) (* my uz)))
    (set (. t 1) (+ (. t 1) (* mx rx) (* my ux)))
    (set (. t 2) (+ (. t 2) (* mx ry) (* my uy)))
    (set (. t 3) (+ (. t 3) (* mx rz) (* my uz)))
    (apply-eye record (. e 1) (. e 2) (. e 3))
    (apply-target record (. t 1) (. t 2) (. t 3))))

(fn zoom [record wheel]
  (let [e record.camera.eye t record.camera.target
        factor (math.pow 0.88 wheel)
        dx (- (. e 1) (. t 1)) dy (- (. e 2) (. t 2)) dz (- (. e 3) (. t 3))
        distance (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))
        ;; Kleinster Abstand: in der Szene 0,2 m, im Reiter des Modells nach seiner Größe (record.min-distance).
        wanted (math.max (or record.min-distance 0.2) (* distance factor))
        scale (if (> distance 1e-6) (/ wanted distance) 1)]
    (apply-eye record (+ (. t 1) (* dx scale)) (+ (. t 2) (* dy scale)) (+ (. t 3) (* dz scale)))))

;; Fliegen und Gehen: Tempo in Metern je Sekunde, ein fester Schritt (1/60 s); Umschalt verdreifacht, das Rad
;; ändert das Tempo in Fliegen und Gehen.
;;
;; Gehen: Der Geher ist ein echter, unsichtbarer Kapselkörper mit `body_set_character` — dieselbe Einrichtung,
;; die die Spielfigur der Engine benutzt. Er fällt mit der Schwerkraft bis auf die Kollision der Szene (feste Körper,
;; Kollisionsnetze, Gelände), läuft darauf mit Stufenhöhe und Hangbegrenzung, springt mit der Leertaste und steht mit
;; den Augen EYE-HEIGHT über seinen Füßen (eine Bodenabfrage, die das Auge sofort auf Augenhöhe setzte,
;; wäre ein Flugmodus ohne Fallen). Die Geschwindigkeit setzt das Skript (wie `controllers.fnl`), die Kollision rechnet die
;; Physik. Schwerkraft aus lässt Q/E steigen und sinken statt des Falls.
(local TICK (/ 1 60))
(local EYE-HEIGHT 1.7)
(local SPEED-MIN 0.5)
(local SPEED-MAX 40)
(local SPEED-FAST 3)
;; Maße des Gehers wie bei der Spielfigur (controllers.fnl): Kapsel, Stufe, Hang, Sprung, Luftsteuerung.
(local WALK-HEIGHT 1.8)
(local WALK-RADIUS 0.35)
(local WALK-STEP-HEIGHT 0.35)
(local WALK-MAX-SLOPE 42)
(local JUMP-SPEED 4.6)
(local AIR-CONTROL 2)

(fn walker-alive? [s]
  (and s.walker s.walker (engine.alive? s.walker)))

(fn walker-place [s]
  (when (walker-alive? s) (engine.slot s.walker)))

(fn drop-walker [s]
  "Räumt den Geher ab (Verlassen des Gehmodus, Szenenwechsel)."
  (when (walker-alive? s) (engine.despawn s.walker))
  (set s.walker nil)
  s)

(fn ensure-walker [record s]
  "Legt den Geher bei Bedarf an: unsichtbarer Kapselkörper an der Stelle des Auges (Füße unter dem Auge). Bleibt er
  beim Wechsel der Szene nicht am Leben, entsteht er neu."
  (when (not (walker-alive? s))
    (let [eye record.camera.eye
          x (. eye 1) feet (- (. eye 2) EYE-HEIGHT) z (. eye 3)
          entity (engine.spawn "assets/editor/models/uv_cube.obj")]
      (when (and entity (>= entity 0))
        (engine.set-visible entity false)
        (engine.set-shadow-cast entity false)
        (engine.set-position entity x (+ feet (* 0.5 WALK-HEIGHT)) z)
        (engine.body-capsule entity WALK-RADIUS WALK-HEIGHT)
        (engine.set-character entity WALK-STEP-HEIGHT WALK-MAX-SLOPE)
        (engine.set-velocity entity 0 0 0)
        (engine.set-gravity-scale entity (if s.gravity 1 0))
        (set s.walker entity))))
  s.walker)

(fn walker-position [s]
  (let [place (walker-place s)]
    (when place
      (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place)
              (. engine.velocity-x place) (. engine.velocity-y place) (. engine.velocity-z place)))))

(fn eye-from-walker [record s]
  "Setzt Auge und Blickziel aus der Körperlage: Auge Augenhöhe über den Füßen, Blickrichtung und -abstand wie zuvor
  (die Neigung bleibt damit erhalten)."
  (let [(px py pz) (walker-position s)]
    (when px
      (let [e record.camera.eye t record.camera.target
            dx (- (. t 1) (. e 1)) dy (- (. t 2) (. e 2)) dz (- (. t 3) (. e 3))
            len (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))
            (ux uy uz) (if (< len 1e-6) (values 0 0 -1) (values (/ dx len) (/ dy len) (/ dz len)))
            distance (math.max len 0.5)
            eye-y (+ (- py (* 0.5 WALK-HEIGHT)) EYE-HEIGHT)]
        (apply-eye record px eye-y pz)
        (apply-target record (+ px (* ux distance)) (+ eye-y (* uy distance)) (+ pz (* uz distance))))))
  record)

(fn walk-step [record s]
  "Ein Schritt des Gehers: Geschwindigkeit aus der Eingabe (relativ zur Blickrichtung), Sprung am Boden, Schwerkraft
  an/aus; danach folgt die Kamera dem Körper. Die Physik bewegt und kollidiert den Körper im nächsten Schritt."
  (ensure-walker record s)
  (let [place (walker-place s)]
    (when place
      (engine.set-gravity-scale s.walker (if s.gravity 1 0))
      (let [forward (if (engine.key-down? :w) 1 (if (engine.key-down? :s) -1 0))
            side (if (engine.key-down? :d) 1 (if (engine.key-down? :a) -1 0))
            rise (if (engine.key-down? :e) 1 (if (engine.key-down? :q) -1 0))
            fast (or (engine.key-down? :lshift) (engine.key-down? :rshift))
            pace (* s.speed (if fast SPEED-FAST 1))
            (fx _ fz) (forward-of record)
            flen (math.sqrt (+ (* fx fx) (* fz fz)))
            (fx fz) (if (< flen 1e-6) (values 0 -1) (values (/ fx flen) (/ fz flen)))
            rx (- fz) rz fx
            size (math.sqrt (+ (* side side) (* forward forward)))
            (wx wz) (if (> size 0)
                         (let [k (/ pace (math.max 1 size))]
                           (values (* k (+ (* side rx) (* forward fx))) (* k (+ (* side rz) (* forward fz)))))
                         (values 0 0))
            grounded (engine.grounded? s.walker)
            grip (if grounded 1 (math.min 1 (* AIR-CONTROL TICK)))
            vx (. engine.velocity-x place)
            vz (. engine.velocity-z place)]
        (tset engine.velocity-x place (+ vx (* grip (- wx vx))))
        (tset engine.velocity-z place (+ vz (* grip (- wz vz))))
        (if s.gravity
            (when (and grounded (engine.key-pressed? :space))
              (tset engine.velocity-y place JUMP-SPEED))
            (tset engine.velocity-y place (* rise pace)))
        (eye-from-walker record s))))
  record)


;;; Bedienung (rechte Taste fliegen, mittlere kreisen, Umschalt+mittlere verschieben, Rad zoomen)

(fn message [text]
  ;; Erst hier eingebunden: editor_app_state bindet über seine Teile auch diese Datei ein (Kreis beim Laden).
  (let [callback (. (. (require :editor_app_state) :callbacks) "document-message")]
    (when callback (callback text))))

(fn camera-keys [s record]
  "WASD in Fliegen; nur solange die rechte Taste die Maus führt (kein Tippen in Feldern). Gehen bewegt den Körper
  in walk-step, unabhängig von der rechten Taste. s ist der Zustand der Ansicht (Szene oder Modellreiter)."
  (let [forward (if (engine.key-down? :w) 1 (if (engine.key-down? :s) -1 0))
        side (if (engine.key-down? :d) 1 (if (engine.key-down? :a) -1 0))
        rise (if (engine.key-down? :e) 1 (if (engine.key-down? :q) -1 0))
        fast (or (engine.key-down? :lshift) (engine.key-down? :rshift))
        step (* s.speed (if fast SPEED-FAST 1) TICK)]
    (when (and (= s.nav :fly) (or (not= forward 0) (not= side 0) (not= rise 0)))
      (let [(ex ey ez tx ty tz) (camera-math.fly record.camera.eye record.camera.target
                                                  (* side step) (* rise step) (* forward step))]
        (apply-eye record ex ey ez)
        (apply-target record tx ty tz)))))

(fn speed-wheel [s wheel]
  ;; Grenzen des Tempos: in der Szene fest, im Reiter des Modells nach seiner Größe (s.speed-min, s.speed-max).
  (let [speed (math.max (or s.speed-min SPEED-MIN) (math.min (or s.speed-max SPEED-MAX) (* s.speed (^ 1.2 wheel))))]
    (set s.speed speed)
    (message (t :app.scene.speed_message {:speed (string.format "%.1f" speed)}))))


(fn ctrl-down? []
  (or (engine.key-down? :lctrl) (engine.key-down? :rctrl)))

(fn input [f record s over mx my recenter feel]
  "Kamerabedienung im Ansichtsfenster (aus editor_scene hierher, damit Szene und Modellreiter denselben Code fahren).
  Rechte Taste hält und sieht um; aus dem Kreisen startet sie sofort den Flugmodus (Godot), Loslassen führt zurück.
  Das Kontextmenü öffnet nur Strg+rechte Taste auf der Auswahl.
  Gemeinsam für die Szene und den Reiter des Modells (editor_model, eigene Bühne): s ist der Zustand der Ansicht
  (camera-drag, nav, speed), over/mx/my der Zeiger über ihrem Bild, record trägt die Kamera (apply-eye)."
  (let [;; Platz unter dem Zeiger und seine Ansicht (1: 3D; 2 bis 4: oben, vorn, seitlich, orthografisch).
        place (if over (let [p (engine.viewport-at mx my)] (if (and (= (type p) :number) (> p 0)) p 1)) 1)
        direction (scene-edit.view-direction record place)]
    (when (and (> direction 1) over (not s.camera-drag) (engine.mouse-pressed? :middle))
      (set s.camera-drag :view-pan)
      (set s.camera-place place)
      (set s.camera-direction direction))
    (when (and (= direction 1) (engine.mouse-pressed? :right) over (not s.camera-drag)
               ;; Strg+rechte Taste auf der Auswahl gehört dem Kontextmenü (editor_scene.step).
               (not (and (ctrl-down?) record.selected (= (scene-edit.key-at record mx my) record.selected))))
      (set s.camera-drag :look)
      ;; „Rechte Maustaste halten“ fliegt sofort; der vorige Modus kommt beim Loslassen zurück.
      (when (= s.nav :orbit)
        (set s.nav-restore :orbit)
        (set s.nav :fly)))
    (when (and (= direction 1) (engine.mouse-pressed? :middle) over (not s.camera-drag))
      (set s.camera-drag (if (engine.key-down? :lshift) :pan :orbit)))
    (when s.camera-drag
      (let [held (if (= s.camera-drag :look) (engine.mouse-down? :right) (engine.mouse-down? :middle))]
        (if (not held)
            (do
              (set s.camera-drag nil)
              (when s.nav-restore
                (set s.nav s.nav-restore)
                (set s.nav-restore nil)
                ;; Nach dem Flug mit der rechten Taste liegt das Kreizzentrum wieder vor der Kamera.
                (when (= s.nav :orbit) (recenter f record))))
            (let [(dx dy) (engine.mouse-motion)]
              (if (= s.camera-drag :view-pan)
                  (let [(_ _ _ _ _ _ _ _ _ _ _ _ vh) (engine.viewport-camera s.camera-place)]
                    (scene-edit.ortho-pan record s.camera-direction dx dy vh))
                  (= s.camera-drag :orbit)
                  (let [(ex ey ez) (camera-math.orbit record.camera.eye record.camera.target
                                                      (* dx 0.01 feel) (* dy 0.01 feel))]
                    (apply-eye record ex ey ez))
                  (= s.camera-drag :pan) (pan record dx dy)
                  (= s.camera-drag :look)
                  (do
                    ;; Umsehen: Zug nach rechts dreht den Blick nach rechts, Zug nach unten nach unten.
                    (let [(tx ty tz) (camera-math.look record.camera.eye record.camera.target
                                                       (* dx 0.01 feel) (* -0.01 dy feel))]
                      (apply-target record tx ty tz))
                    (when (or (= s.nav :fly) (= s.nav :walk)) (camera-keys s record))))))))
    (when (and over (or (not s.camera-drag) (= s.camera-drag :look)))
      (let [wheel (engine.mouse-wheel)]
        (when (not= wheel 0)
          ;; Tempo nur während des Fliegens/Gehens mit gehaltener rechter Taste; sonst zoomt das Rad zum
          ;; Orbit-Zentrum (nach dem Fliegen bleibt das Tempo nicht am Rad hängen).
          (if (and (= s.camera-drag :look) (or (= s.nav :fly) (= s.nav :walk)))
              (speed-wheel s wheel)
              (> direction 1) (scene-edit.ortho-zoom record direction wheel)
              (zoom record wheel)))))))


{: input : apply-eye : apply-target : forward-of : pan : zoom : walker-place : drop-walker : walker-position : walk-step : TICK : EYE-HEIGHT : SPEED-MIN : SPEED-MAX : SPEED-FAST : WALK-HEIGHT}
