;; Drehbuch zur Wegfindung der NPCs (npcs.fnl): navigate tastet einen Boden mit einer Wand ab, go-to findet den Weg um
;; die Wand herum und der NPC kommt an (arrived); ein Ziel in einem geschlossenen Hof hat keinen Weg; halt hält einen
;; NPC an, der schlendert (wander). Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local {: position} (require :things))
(local npcs (require :npcs))

(local state {:widest 0})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "npc_paths: FEHLER: " text)))))

(fn wall [x z hx hz]
  (let [entity (engine.spawn "assets/models/ball.obj")]
    (engine.set-position entity x 1 z)
    (engine.body-box entity hx 1 hz false)))

(fn _G.init []
  (let [ground (engine.spawn "assets/models/ball.obj")]
    (engine.set-position ground 0 -0.5 0)
    (engine.body-box ground 20 0.5 20 false))
  ;; Die Wand quer zwischen Start und Ziel, dazu ein geschlossener Hof um (12, 12).
  (wall 0 0 0.25 5)
  (wall 12 10 3 0.25)
  (wall 12 14 3 0.25)
  (wall 9 12 0.25 2)
  (wall 15 12 0.25 2)
  (set state.floors (npcs.navigate 0 0 19))
  (set state.walker (npcs.npc {:x -5 :y 1 :z 0 :graph false}))
  (set state.stroller (npcs.npc {:x -10 :y 1 :z -10 :graph false})))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (npcs.step-npcs dt)
  (let [(_ _ z) (position state.walker)]
    (set state.widest (math.max state.widest (math.abs z))))
  (when (= tick 2)
    (check "navigate findet begehbaren Boden" (and state.floors (> state.floors 0)))
    (check "zum Ziel hinter der Wand gibt es einen Weg" (npcs.go-to state.walker 5 0 nil {:pace :run}))
    (check "in den geschlossenen Hof nicht" (not (npcs.go-to state.stroller 12 12)))
    (npcs.wander state.stroller 4))
  (when (= tick 150)
    (let [(x _ z) (position state.stroller)]
      (set state.stroll [x z])
      (check "der Schlendernde hat sich bewegt" (> (+ (math.abs (+ x 10)) (math.abs (+ z 10))) 0.2)))
    (npcs.halt state.stroller))
  (when (= tick 420)
    (let [(x _ z) (position state.walker)]
      (check "der NPC ist angekommen" state.walker.arrived)
      (check "am Ziel" (< (+ (math.abs (- x 5)) (math.abs z)) 0.8))
      (check "um die Wand herum, nicht hindurch" (> state.widest 5)))
    (let [(x _ z) (position state.stroller)
          [sx sz] state.stroll]
      (check "nach halt steht der Schlendernde" (< (+ (math.abs (- x sx)) (math.abs (- z sz))) 1)))
    (print (if (= failed 0) (.. "npc_paths: alle " passed " Prüfungen bestanden")
               (.. "npc_paths: " failed " Fehler")))
    (engine.quit)))
