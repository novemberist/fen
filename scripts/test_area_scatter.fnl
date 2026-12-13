;; Drehbuch zum Streuen aus Szenen (areas.fnl): Eine Entity mit der Komponente scatter verteilt Kugeln über ihren
;; Rahmen, nur wo ein Strahl von oben Boden trifft; mit ground nur auf dieser einen Entity. Gleicher seed ergibt
;; dieselbe Zahl, release räumt die Schichten ab. Die Datei schreibt das Drehbuch nach build/tmp/area_scatter/. Am
;; Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local scenes (require :scenes))
(local areas (require :areas))

(local directory "build/tmp/area_scatter")
(local path (.. directory "/meadow.scene"))
(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "area_scatter: FEHLER: " text)))))

;; Der Boden deckt x von -10 bis 0 (Kugel von Durchmesser 1, gestreckt), ein Fels x von 20 bis 30. Fläche A liegt ganz
;; über dem Boden, B zur Hälfte, C über Boden und Fels, darf aber nur auf den Boden.
(local text
       (.. "scene 1\n"
           "entity 0000000000d1 \"Boden\"\n  transform position=-5,-0.5,0 scale=10,1,20\n"
           "  model path=assets/models/ball.obj\n  body kind=static shape=box\n"
           "entity 0000000000d2 \"Fels\"\n  transform position=25,-0.5,0 scale=10,1,20\n"
           "  model path=assets/models/ball.obj\n  body kind=static shape=box\n"
           "entity 0000000000d3 \"A\"\n  transform position=-5,1,0 scale=8,1,8\n"
           "  scatter path=assets/models/ball.obj count=200 seed=3\n"
           "entity 0000000000d4 \"B\"\n  transform position=0,1,0 scale=8,1,8\n"
           "  scatter path=assets/models/ball.obj count=200 seed=3\n"
           "entity 0000000000d5 \"C\"\n  transform position=10,1,0 scale=40,1,8\n"
           "  scatter path=assets/models/ball.obj count=200 seed=3 ground=0000000000d1\n"))

(fn counts [instance]
  (icollect [_ layer (ipairs instance.greenery)] (engine.scatter-count layer)))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (let [handle (assert (io.open path :wb))]
    (handle:write text)
    (handle:close))
  (set state.meadow (scenes.instantiate path {:camera false :lights false})))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 2)
    (let [[a b c] (counts state.meadow)]
      (set state.first [a b c])
      (check "drei Schichten" (= (length state.meadow.greenery) 3))
      (check "über ganzem Boden stehen alle 200" (= a 200))
      (check "zur Hälfte über Boden etwa die Hälfte" (and b (> b 60) (< b 140)))
      ;; C reicht von -10 bis 30: ein Viertel über dem Boden, ein Viertel über dem Fels, der nicht zählt.
      (check "mit ground nur auf dieser Entity" (and c (> c 20) (< c 80)))
      (check "die Flächen selbst stehen nicht als Entity in der Welt" (= nil (scenes.find state.meadow "A")))
      (scenes.release state.meadow)
      (check "release räumt die Schichten ab" (= 0 (length (or state.meadow.greenery []))))
      (set state.meadow (scenes.instantiate path {:camera false :lights false}))))
  (when (= tick 4)
    (let [again (counts state.meadow)]
      (check "gleicher seed, gleiche Zahlen" (= (table.concat again " ") (table.concat state.first " "))))
    ;; Unmittelbar mit scatter-over, ohne Szene: über dem Fels allein.
    (let [(layers placed) (areas.scatter-over "assets/models/ball.obj" {} [20 -5 30 5] 2 50 7 -1)]
      (check "scatter-over legt eine Schicht an und stellt alle auf" (and (= (length layers) 1) (= placed 50)))
      (each [_ layer (ipairs layers)] (engine.remove-scatter layer)))
    (scenes.release state.meadow)
    (print (if (= failed 0) (.. "area_scatter: alle " passed " Prüfungen bestanden")
               (.. "area_scatter: " failed " Fehler")))
    (engine.quit)))
