;; Drehbuch zur mitgelieferten Steuerung und zu Fahrzeugen: Eine Figur (controllers.figure) geht mit gehaltener Taste W
;; in Blickrichtung (+z), springt mit der Leertaste und steht still, solange set-control sie anhält; die freie Kamera
;; (spectator) fliegt mit W in Blickrichtung. Ein Fahrzeug (vehicles) fährt mit Gas los, folgt drive-to und fährt
;; nach restore-vehicle weiter wie gespeichert. Tasten kommen über engine.control-key. Am Ende steht eine Zeile mit
;; dem Ergebnis.
(local engine (require :engine))
(local {: position} (require :things))
(local controllers (require :controllers))
(local vehicles (require :vehicles))

(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "figure_control: FEHLER: " text)))))

(fn hold [key on] (engine.control-key (engine.input-code :key key) on))

(fn box [x y z hx hy hz dynamic?]
  (let [entity (engine.spawn "assets/models/ball.obj")]
    (engine.set-position entity x y z)
    (engine.body-box entity hx hy hz dynamic?)
    entity))

(controllers.bind-defaults)

(fn _G.init []
  (box 0 -0.5 0 60 0.5 60 false)
  (let [body (engine.spawn "assets/models/ball.obj")]
    (engine.set-position body 0 1 0)
    (set state.figure (controllers.figure body {:capture-mouse false})))
  (set state.car (vehicles.vehicle (box 20 1 0 0.8 0.3 1.5 true) {})))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (if state.camera (controllers.step state.camera dt) (controllers.step state.figure dt))
  (when (< tick 120) (vehicles.drive state.car 1 0 0))
  (vehicles.step-vehicles)
  (when (= tick 40)
    (let [(x _ z) (position state.figure)]
      (check "die Figur steht still auf dem Boden" (and (engine.grounded? state.figure.entity) (< (math.abs z) 0.05)))
      (set state.start-x x))
    (hold :w true))
  (when (= tick 100)
    (hold :w false)
    (let [(x _ z) (position state.figure)]
      (check "mit W geht sie in Blickrichtung +z" (and (> z 2) (< (math.abs (- x state.start-x)) 0.1))))
    (engine.press-input :key :space))
  (when (= tick 110)
    (let [(_ y _) (position state.figure)]
      (check "die Leertaste lässt sie springen" (> y 1.2))))
  (when (= tick 120)
    (let [(_ _ z) (position state.car)]
      (check "das Fahrzeug fährt mit Gas vorwärts" (and (> (vehicles.speed state.car) 3) (> z 3)))
      (set state.saved (vehicles.capture-vehicle state.car))
      (set state.car-z z)))
  (when (= tick 150)
    (controllers.set-control state.figure false)
    (let [(_ _ z) (position state.figure)] (set state.z z))
    (hold :w true))
  (when (= tick 180)
    (let [(_ _ z) (position state.figure)]
      (check "mit angehaltener Steuerung geht sie nicht" (< (math.abs (- z state.z)) 0.05)))
    (hold :w false)
    (set state.camera (controllers.spectator {:x 0 :y 3 :z 0 :capture-mouse false}))
    (hold :w true))
  (when (= tick 210)
    (let [(cx _ cz) (engine.camera-position)]
      (check "die freie Kamera fliegt mit W in Blickrichtung +z" (and (> cz 2) (< (math.abs cx) 0.01))))
    (hold :w false))
  (when (and (> tick 120) (< tick 200)) (vehicles.drive-to state.car 40 (+ state.car-z 30) {:pace 5}))
  (when (= tick 200)
    (let [(x _ z) (position state.car)]
      (check "drive-to lenkt auf das Ziel zu" (and (> x 21) (> z (+ state.car-z 5))))
      (check "restore-vehicle gelingt" (vehicles.restore-vehicle state.car state.saved))
      (let [(_ _ back) (position state.car)]
        (check "danach steht es am gespeicherten Ort" (< (math.abs (- back state.car-z)) 0.01)))))
  (when (= tick 201)
    (check "und fährt mit dem gespeicherten Tempo weiter" (> (vehicles.speed state.car) 3)))
  (when (= tick 212)
    (print (if (= failed 0) (.. "figure_control: alle " passed " Prüfungen bestanden")
               (.. "figure_control: " failed " Fehler")))
    (engine.quit)))
