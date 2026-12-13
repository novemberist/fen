;; Fahrzeuge: ein Aufbau auf gefederten Rädern, der Gas, Bremse und Lenkung folgt.
;;
;;   (local {: vehicle : drive : step-vehicles} (require :vehicles))
;;   (set state.car (vehicle chassis {:track 1.6 :wheelbase 2.8 :radius 0.35}))   ; in init; chassis: Entity oder Thing
;;   (drive state.car throttle steer brake)        ; in update: Gas -1 bis 1, Lenkung -1 (rechts) bis 1 (links), Bremse 0 bis 1
;;   (step-vehicles)                               ; in update: stellt die Räder ins Bild
;;   (speed state.car)                             ; Tempo nach vorn
;;
;; Der Aufbau ist ein beweglicher Quader (body-box); vehicle lässt ihn frei drehen und setzt die Räder darunter.
;; Vorn ist +z. Die Räder sind keine Körper, sondern Federn mit Reifen: Sie tragen den Aufbau, führen ihn seitlich,
;; treiben und bremsen ihn. Ein Vehicle ist ein Thing: (position state.car) und alles aus things.fnl gilt für seinen
;; Aufbau.
;;
;; Einstellungen (alle freiwillig):
;;   track, wheelbase   Spurweite und Radstand (Vorgabe 1.6 und 2.6); daraus entstehen vier Räder
;;   wheels             statt dessen eigene Räder: Liste von {:at [x y z] :steers true :drives true}
;;   radius, travel     Radius der Räder und Federweg (Vorgabe 0.35 und 0.3)
;;   height             wie tief die Aufhängepunkte unter der Mitte des Aufbaus liegen (Vorgabe 0.2)
;;   drive              :all (Vorgabe), :front oder :rear
;;   frequency, damping Federung: Schwingungen je Sekunde (1 weich, 3 hart; Vorgabe 1.6) und Dämpfung (Vorgabe 0.7)
;;   acceleration, braking, top-speed   Vorgabe 6, 12 und 30
;;   grip, grip-forward, lean           Haftung quer und längs, Angriffshöhe der Reifenkräfte (siehe engine)
;;   steering           größter Lenkwinkel in Grad (Vorgabe 32); bei hohem Tempo lenkt drive von selbst weniger ein
;;   wheel-model        Modell für die Räder im Bild (Vorgabe: eine flachgedrückte Kugel), wheel-width ihre Breite
;;
;; Fahren nach Wegpunkten (für Spieler-Hilfen und KI):
;;   (drive-to car x z {:pace 5 :stop true})   ein Schritt auf (x, z) zu mit Tempo pace; mit stop langsamer
;;                                  werdend bis zum Halt. Liefert Entfernung und Winkel zum Ziel.
;;   (set leg (drive-along car points leg {:pace 5 :reach 4 :loop false}))
;;                                  ein Schritt entlang points (Liste von [x y z]); leg ist der Punkt, auf den es
;;                                  zufährt (ab 1). Liefert den nächsten; größer als die Zahl der Punkte heißt
;;                                  angekommen (es bremst dann). Den Stand trägt allein leg (eine Zahl).
;;
;; Spielstand: Den Aufbau (Ort, Lage, Tempo, Drehung) trägt der Abzug seiner Entity (snapshots.fnl); was das
;; Fahrzeug darüber hinaus von Schritt zu Schritt mitführt (Gas, Lenkwinkel, Bremse, Drehwinkel der Räder, Takt der
;; Reifen), ist sein Stand:
;;   (capture-vehicle car)        der Stand als schlichte Tabelle {:state Zahlen :body Abzug der Entity}
;;   (restore-vehicle car stand)  über das Fahrzeug, das wie beim Start neu angelegt ist: Es fährt weiter wie
;;                                gespeichert. Wahr, wenn es gelang; sonst bleibt das Fahrzeug, wie es ist.
;;   (vehicle-of entity)          das Vehicle zu einer Entity (Kennung oder Thing) oder nil
;; Fahrzeuge an Objekten einer Szene nimmt snapshots.capture von selbst mit (Eintrag vehicles); beim Laden muss es
;; das Fahrzeug geben, bevor der Abzug darüberkommt. Nicht im Stand: die Einstellungen von oben (sie kommen vom
;; Anlegen) und die Entities der Räder (step-vehicles stellt sie im selben Schritt wieder hin).
(import-macros {: generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local fixed-result (require :engine_buffers))
(local read-buffer (fixed-result :vehicle_state "void (*)(int)" engine.raw.engine_vehicle_state))
(local {: Thing : position} (require :things))
(local ct (require :component_types))

;; Ein Fahrzeug: sein Aufbau, seine Nummer in der Engine, die Entities seiner Räder und sein größter Lenkwinkel.
(mutable-struct Vehicle Thing [entity id wheels steering])

(generic drive [car & rest])
(generic speed [car])
(generic drive-to [car x z options])
(generic drive-along [car points leg options])

(local all (or (rawget _G :__engine-vehicles)
               (let [fresh []]
                 (rawset _G :__engine-vehicles fresh)
                 fresh)))

(engine.on-clear :vehicles (fn [] (engine.empty-table all)))

(fn vehicle [chassis options]
  "Macht den Quader-Körper von chassis zum Aufbau eines Fahrzeugs und liefert ein Vehicle; nil, wenn es nicht geht."
  (let [o (or options {})
        entity (if (= (type chassis) :table) chassis.entity chassis)
        _ (engine.set-turning entity true)
        id (engine.vehicle entity)]
    (when id
      (let [half-track (/ (or o.track 1.6) 2)
            half-base (/ (or o.wheelbase 2.6) 2)
            height (- (or o.height 0.2))
            radius (or o.radius 0.35)
            travel (or o.travel 0.3)
            front? (not= o.drive :rear)
            rear? (not= o.drive :front)
            places (or o.wheels
                       [{:at [half-track height half-base] :steers true :drives front?}
                        {:at [(- half-track) height half-base] :steers true :drives front?}
                        {:at [half-track height (- half-base)] :steers false :drives rear?}
                        {:at [(- half-track) height (- half-base)] :steers false :drives rear?}])
            wheels []]
        (each [_ place (ipairs places)]
          (engine.add-wheel id (. place.at 1) (. place.at 2) (. place.at 3) radius travel
                                    (= place.steers true) (not= place.drives false))
          (let [wheel (engine.spawn (or o.wheel-model "assets/models/ball.obj"))]
            ;; Die Kugel hat den Durchmesser 1: breit wie der Reifen, hoch und lang wie sein Durchmesser.
            (engine.set-stretch wheel (or o.wheel-width 0.28) (* 2 radius) (* 2 radius))
            ;; Das Rad hängt nicht am Aufbau, gehört aber zu seiner Szene (material_users.fnl).
            (ct.inherit wheel entity)
            (table.insert wheels wheel)))
        (engine.set-vehicle-suspension id (or o.frequency 1.6) (or o.damping 0.7))
        (engine.set-vehicle-engine id (or o.acceleration 6) (or o.braking 12) (or o.top-speed 30))
        (engine.set-vehicle-grip id (or o.grip 1.4) (or o.grip-forward 1.2) (or o.lean 0.6))
        (let [car (Vehicle entity id wheels (or o.steering 32))]
          (table.insert all car)
          car)))))

(method drive [(car Vehicle) throttle steer brake]
  "Gas von -1 bis 1, Lenkung von -1 (rechts) bis 1 (links), Bremse von 0 bis 1. Je schneller der Wagen, desto
  weniger weit schlagen die Räder ein: Bei vollem Tempo bleibt ein Viertel des Lenkwinkels."
  (let [pace (if (= (length car.wheels) 0) 0 (math.min 1 (/ (math.abs (engine.vehicle-speed car.id)) 25)))]
    (engine.control-vehicle car.id (or throttle 0) (* (or steer 0) car.steering (- 1 (* 0.75 pace))) (or brake 0))))

(method speed [(car Vehicle)]
  (engine.vehicle-speed car.id))

(fn heading [car]
  "Die waagerechte Richtung, in die das Fahrzeug zeigt (+z seines Aufbaus), als x z."
  (let [q (engine.body-orientation car.entity)
        x (* 2 (+ (* (. q 0) (. q 2)) (* (. q 3) (. q 1))))
        z (- 1 (* 2 (+ (* (. q 0) (. q 0)) (* (. q 1) (. q 1)))))
        reach (math.max 1e-4 (math.sqrt (+ (* x x) (* z z))))]
    (values (/ x reach) (/ z reach))))

(method drive-to [(car Vehicle) x z options]
  "Ein Schritt auf (x, z) zu: lenkt dorthin (voll ab 30 Grad Abweichung), hält das Tempo pace (Vorgabe 5; ab 45
  Grad Abweichung stetig langsamer bis auf drei Zehntel ab 108 Grad, damit es eng wendet) und wird mit stop vor dem
  Ziel langsamer bis zum Halt. Liefert die waagerechte Entfernung zum Ziel und den Winkel dorthin (Bogenmaß, positiv
  links). options: pace, stop."
  (let [{: pace : stop} (or options {})
        (px _ pz) (position car)
        dx (- x px)
        dz (- z pz)
        distance (math.sqrt (+ (* dx dx) (* dz dz)))
        (fx fz) (heading car)
        ;; Positiv, wenn das Ziel links liegt (+x bei Fahrt nach +z).
        angle (math.atan2 (- (* fz dx) (* fx dz)) (+ (* fx dx) (* fz dz)))
        steer (math.max -1 (math.min 1 (/ angle (math.rad 30))))
        cruise (or pace 5)
        turning (* cruise (math.max 0.3 (math.min 1 (- 1 (/ (- (math.abs angle) (math.rad 45)) (math.rad 90))))))
        ;; Mit stop: zum Ziel hin langsamer, einen Meter davor bremsen.
        wanted (if stop (math.min turning (* 0.5 (math.max 0 (- distance 0.5)))) turning)
        now (speed car)]
    (if (and stop (< wanted 0.25))
        (drive car 0 steer 1)
        (> now (+ wanted 1))
        (drive car 0 steer (math.min 1 (/ (- now wanted) 3)))
        (drive car (math.max -1 (math.min 1 (* 0.5 (- wanted now)))) steer 0))
    (values distance angle)))

(method drive-along [(car Vehicle) points leg options]
  "Ein Schritt entlang points (Liste von [x y z]): fährt auf den Punkt leg zu (ab 1) und nimmt den nächsten, sobald
  es näher als reach (Vorgabe 4) ist oder den Punkt näher als doppelt so weit querab oder hinter sich hat (sonst
  kreiste es um einen Punkt innerhalb seines Wendekreises); mit loop nach dem letzten wieder den ersten, sonst hält
  es am letzten (stop; angekommen, wenn es bis 2 davor steht).
  Liefert die Nummer des Punkts für den nächsten Schritt; größer als die Zahl der Punkte heißt angekommen, und es
  bremst. options: pace (Vorgabe 5), reach, loop."
  (let [o (or options {})
        count (length points)
        reach (or o.reach 4)
        at (math.max 1 (or leg 1))]
    (if (or (= count 0) (> at count))
        (do (drive car 0 0 1) at)
        (let [last? (and (= at count) (not o.loop))
              point (. points at)
              (distance angle) (drive-to car (. point 1) (. point 3) {:pace o.pace :stop last?})
              passed (and (not last?) (> (math.abs angle) (math.rad 90)) (< distance (* 2 reach)))]
          ;; Am letzten Punkt angekommen ist es, wenn es dort (bis 2) steht.
          (if (and (> distance (if last? 2 reach)) (not passed))
              at
              last?
              (if (< (math.abs (speed car)) 0.3) (+ count 1) at)
              (< at count)
              (+ at 1)
              1)))))

;; Die Zahlenreihe, in die die Engine den Stand schreibt und aus der sie ihn liest (immer dieselbe Adresse), und
;; ihre feste Länge vor den drei Zahlen je Rad (src/physics/bodies_vehicles.f90, vehicle_state).
(local state-buffer (read-buffer -1))
(local state-head 6)
(local state-limit (+ state-head (* 3 8)))

(fn vehicle-of [entity]
  "Das Vehicle zu einer Entity (Kennung oder Thing), oder nil."
  (let [wanted (if (= (type entity) :table) entity.entity entity)]
    (var found nil)
    (each [_ car (ipairs all) &until found]
      (when (and (= car.entity wanted) (engine.alive? car.entity)) (set found car)))
    found))

(fn capture-vehicle [car bare]
  "Der Stand des Fahrzeugs als schlichte Tabelle für einen Spielstand: state (Zahlen: Fassung, Zahl der Räder, Gas,
  Lenkwinkel, Bremse, Takt der Reifen, je Rad Drehwinkel, Federlänge, steht auf) und body (der Abzug des Aufbaus
  aus snapshots.fnl; mit bare ohne ihn, für Abzüge von Szenen, die die Entity schon unter ihrem Namen führen).
  nil, wenn es das Fahrzeug nicht mehr gibt."
  (read-buffer car.id)
  (when (not= (. state-buffer 0) 0)
    (let [numbers []
          data {:state numbers}]
      (for [index 0 (- (+ state-head (* 3 (. state-buffer 1))) 1)]
        (tset numbers (+ index 1) (. state-buffer index)))
      (when (not bare)
        (set data.body ((. (require :snapshots) :capture) car.entity)))
      data)))

(fn restore-vehicle [car data]
  "Setzt das Fahrzeug auf einen Stand aus capture-vehicle: erst seinen Aufbau (wenn der Stand dessen Abzug trägt),
  dann Gas, Lenkung, Bremse und Räder. Das Fahrzeug ist dafür angelegt wie beim Start (dieselben Räder). Wahr, wenn
  es gelang; passt der Stand nicht (keine Tabelle, andere Zahl von Rädern, andere Fassung, keine Zahl oder keine
  endliche darin), bleibt das Fahrzeug, wie es ist, und der Aufbau auch."
  (let [numbers (and (= (type data) :table) data.state)
        count (if (= (type numbers) :table) (length numbers) 0)]
    (var fits (and (>= count state-head) (<= count state-limit)))
    (when fits
      ;; Gegen das Fahrzeug, wie es jetzt dasteht, vorab geprüft (Fassung, Zahl der Räder, jede Zahl in den Grenzen
      ;; der Engine): So wird der Aufbau nicht versetzt, wenn die Engine den Stand danach ablehnen würde.
      (read-buffer car.id)
      (set fits (and (= (. state-buffer 0) (. numbers 1)) (= (. state-buffer 1) (. numbers 2))
                     (= count (+ state-head (* 3 (. state-buffer 1))))))
      (for [index 1 count &until (not fits)]
        (let [value (. numbers index)]
          ;; Eine Zahl, die keine ist, besteht den Vergleich nicht.
          (when (not (and (= (type value) :number) (< (math.abs value) 1e6)))
            (set fits false)))))
    (if (not fits)
        false
        (do
          ;; Erst der Aufbau, dann das Fahrzeug darauf.
          (when data.body ((. (require :snapshots) :restore) car.entity data.body))
          (for [index 1 count]
            (tset state-buffer (- index 1) (. numbers index)))
          (engine.raw.engine_vehicle_restore car.id)))))

(fn step-vehicles []
  "Stellt die Räder aller Fahrzeuge ins Bild; einmal je update. Fahrzeuge, deren Aufbau es nicht mehr gibt,
  verschwinden samt ihren Rädern."
  (for [index (length all) 1 -1]
    (let [car (. all index)]
      (if (engine.alive? car.entity)
          (each [number wheel (ipairs car.wheels)]
            (let [w (engine.vehicle-wheel car.id (- number 1))]
              (engine.set-position wheel (. w 0) (. w 1) (. w 2))
              (engine.set-rotation wheel (. w 3) (. w 4) (. w 5))))
          (do
            (each [_ wheel (ipairs car.wheels)]
              (ct.set-owner wheel nil)
              (when (engine.alive? wheel) (engine.despawn wheel)))
            (table.remove all index))))))

{: Vehicle : vehicle : drive : speed : drive-to : drive-along : step-vehicles : vehicle-of : capture-vehicle
 : restore-vehicle}
