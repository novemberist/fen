;; Drehbuch zu Movern (movers.fnl): Ein Aufzug pendelt von selbst (:loop) und nimmt eine Kiste mit, eine Schiebetür
;; (:door) geht auf, wenn das Gegenüber nahe kommt, und wieder zu, wenn es geht; eine Tür mit :mode :switch fährt
;; auf go, verschlossen fährt sie heim und go tut nichts; ihr Stand (capture-mover) trägt das Schloss in einen frisch
;; angelegten Mover. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local {: position : set-position} (require :things))
(local movers (require :movers))

(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "movers: FEHLER: " text)))))

(fn ball [x y z]
  (let [entity (engine.spawn "assets/models/ball.obj")]
    (engine.set-position entity x y z)
    entity))

(fn y-of [what] (let [(_ y) (position what)] y))
(fn x-of [what] (let [(x) (position what)] x))

(fn _G.init []
  (engine.body-box (ball 0 -0.5 0) 60 0.5 60 false)
  (set state.lift (movers.mover (ball 0 0.15 0) {:by [0 4 0] :speed 4 :pause 0.5 :half [1.2 0.15 1.2]}))
  (set state.crate (ball 0 0.8 0))
  (engine.body-box state.crate 0.4 0.4 0.4 true)
  (set state.door (movers.mover (ball 10 1.2 0) {:by [1.6 0 0] :mode :door :range 3 :half [0.8 1.2 0.1]}))
  (set state.visitor (ball 10 1 20))
  (set state.gate (movers.mover (ball 20 1.2 0) {:by [0 0 2] :mode :switch :speed 4 :half [0.8 1.2 0.1]})))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (movers.step-movers dt state.visitor)
  (when (= tick 30)
    (check "der Aufzug fährt von selbst hinauf" (> (y-of state.lift) 1.5))
    (check "die Kiste fährt mit" (> (y-of state.crate) (+ (y-of state.lift) 0.3)))
    (check "die Tür ist zu, solange niemand nahe ist" (< (x-of state.door) 10.01))
    (set-position state.visitor 10 1 2)
    (check "go fährt die Schalttür" (movers.go state.gate :there)))
  (when (= tick 95)
    (check "die Tür geht auf, wenn jemand nahe ist" (and (> (x-of state.door) 11.5) (movers.passable? state.door)))
    (let [(_ _ z) (position state.gate)]
      (check "die Schalttür ist am Ziel" (> z 1.9)))
    (check "der Aufzug kehrt nach der Pause um" (< (y-of state.lift) 3.9))
    (set-position state.visitor 10 1 20)
    (movers.lock state.gate)
    (check "verschlossen: go tut nichts" (and (movers.locked? state.gate) (not (movers.go state.gate :there)))))
  (when (= tick 160)
    (check "ohne Gegenüber geht die Tür wieder zu" (< (x-of state.door) 10.1))
    (let [(_ _ z) (position state.gate)]
      (check "verschlossen fährt die Schalttür heim" (< z 0.05)))
    (set state.saved (movers.capture-mover state.gate))
    (engine.despawn state.gate.entity)
    (set state.gate (movers.mover (ball 20 1.2 0) {:by [0 0 2] :mode :switch :speed 4 :half [0.8 1.2 0.1]}))
    (check "restore-mover gelingt" (movers.restore-mover state.gate state.saved))
    (check "der neue Mover ist verschlossen wie gespeichert" (movers.locked? state.gate))
    (print (if (= failed 0) (.. "movers: alle " passed " Prüfungen bestanden")
               (.. "movers: " failed " Fehler")))
    (engine.quit)))
