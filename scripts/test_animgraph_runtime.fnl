;; Drehbuch zu Animationsgraphen zur Laufzeit (animation_graphs.fnl) an der Testfigur assets/models/walker.glb: Eine
;; Zustandsmaschine wechselt nach dem Parameter speed (Stehen, Gehen, Laufen) und meldet die Wechsel, ein Auslöser
;; führt in einen Sprung, der nach seinem Ende (after=end) ins Stehen übergeht; die Pose folgt dem Ablauf; der Stand
;; (capture, restore) trägt Zustand und Parameter auf eine zweite Figur, suspend hält den Graphen an; ein Graph mit
;; Fehler wird abgelehnt. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local graphs (require :animation_graphs))

(local model "assets/models/walker.glb")
(local walk-text
  (.. "animgraph 1\nparameter speed number\nparameter jump trigger\n"
      "graph main\n  node m machine=Bew\n  wire m output\n"
      "machine Bew\n  state Stehen clip=Stehen\n  state Gehen clip=Gehen\n  state Laufen clip=Laufen\n"
      "  state Springen clip=Springen loop=false\n"
      "  transition from=* to=Springen when=\"jump\" fade=0.1\n"
      "  transition from=Springen to=Stehen after=end fade=0.1\n"
      "  transition from=Stehen to=Laufen when=\"speed > 3\" fade=0.18\n"
      "  transition from=Stehen to=Gehen when=\"speed > 0.4\" fade=0.18\n"
      "  transition from=Gehen to=Laufen when=\"speed > 3\" fade=0.18\n"
      "  transition from=Gehen to=Stehen when=\"speed <= 0.4\" fade=0.18\n"
      "  transition from=Laufen to=Stehen when=\"speed <= 0.4\" fade=0.18\n"))
(local state {:changes []})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "animgraph_runtime: FEHLER: " text)))))

(fn walker [x]
  (let [entity (engine.spawn model)]
    (engine.set-position entity x 0 0)
    entity))

(fn leg-height [entity]
  (engine.node-position entity "Bein links")
  (. engine.node-values 13))

(fn _G.init []
  (check "der Graph wird angelegt" (graphs.define-graph "build/tmp/walk.animgraph" walk-text))
  (check "ein Graph mit Fehler wird abgelehnt"
         (not (graphs.define-graph "build/tmp/broken.animgraph" "animgraph 9\n" {:quiet true})))
  (set state.one (walker 0))
  (set state.two (walker 3))
  (check "die Figur bekommt den Graphen" (graphs.set-animation-graph state.one "build/tmp/walk.animgraph")))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (graphs.step-animation-graphs dt)
  (graphs.each-animation-state-change
   (fn [entity machine from to] (when (= entity state.one) (table.insert state.changes (.. from ">" to)))))
  (when (= tick 2)
    (check "die erste Wahl ist Stehen" (= (graphs.animation-state state.one :Bew) "Stehen"))
    (set state.still (leg-height state.one))
    (graphs.set-animation-parameter state.one :speed 1.2))
  (when (= tick 30)
    (check "mit speed 1,2 geht sie" (= (graphs.animation-state state.one :Bew) "Gehen"))
    (check "die Pose folgt dem Ablauf" (> (math.abs (- (leg-height state.one) state.still)) 0.001))
    (graphs.set-animation-parameter state.one :speed 5))
  (when (= tick 40)
    (check "mit speed 5 läuft sie" (= (graphs.animation-state state.one :Bew) "Laufen"))
    (check "die Wechsel werden gemeldet" (= (table.concat state.changes " ") "Stehen>Gehen Gehen>Laufen"))
    (set state.saved (graphs.capture-animation-graph state.one))
    (check "restore trägt den Stand auf eine zweite Figur" (graphs.restore-animation-graph state.two state.saved))
    (check "mit Zustand und Parameter"
           (and (= (graphs.animation-state state.two :Bew) "Laufen") (= (graphs.animation-parameter state.two :speed) 5)))
    (graphs.suspend-animation-graph state.two)
    (graphs.set-animation-parameter state.two :speed 0)
    (graphs.trigger-animation state.one :jump))
  (when (= tick 42)
    (check "der Auslöser führt in den Sprung" (= (graphs.animation-state state.one :Bew) "Springen"))
    (graphs.set-animation-parameter state.one :speed 0))
  (when (= tick 200)
    (check "nach dem Ende des Sprungs steht sie" (= (graphs.animation-state state.one :Bew) "Stehen"))
    (check "die angehaltene Figur bleibt in ihrem Zustand" (= (graphs.animation-state state.two :Bew) "Laufen"))
    (graphs.resume-animation-graph state.two))
  (when (= tick 230)
    (check "nach resume wechselt auch sie" (= (graphs.animation-state state.two :Bew) "Stehen"))
    (print (if (= failed 0) (.. "animgraph_runtime: alle " passed " Prüfungen bestanden")
               (.. "animgraph_runtime: " failed " Fehler")))
    (engine.quit)))
