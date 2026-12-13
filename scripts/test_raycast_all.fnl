;; Drehbuch für raycast-all, den Strahl mit allen Treffern (für Durchschlag): ein Schuss entlang +z durch drei Wände
;; verschiedener Dicke und Untergründe. Geprüft werden Zahl, Reihenfolge, Entfernung, Dicke und Untergrund je Treffer,
;; die rohen Felder (zehn Zahlen je Treffer), der Vergleich mit raycast, ignore und die Ausschlussliste. Am Ende steht
;; eine Zeile mit dem Ergebnis.
(local engine (require :engine))

(local BALL "assets/models/ball.obj")
(local kept {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "raycast_all: FEHLER: " text)))))

(fn near? [a b] (and (= (type a) :number) (< (math.abs (- a b)) 0.001)))

(fn wall [z depth surface]
  "Eine unbewegliche Wand quer zum Strahl, Vorderseite bei z, so dick wie depth; das Modell bleibt unsichtbar."
  (let [entity (engine.spawn BALL)]
    (engine.set-visible entity false)
    (engine.set-position entity 0 1 (+ z (* 0.5 depth)))
    (engine.body-box entity 2 2 (* 0.5 depth) false)
    (engine.set-body-surface entity surface)
    entity))

(fn _G.init []
  (set kept.walls [(wall 2 0.5 1) (wall 5 1 2) (wall 9 0.25 3)]))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 2)
    (let [[a b c] kept.walls
          count (engine.raycast-all 0 1 0 0 0 1 100)]
      (check "drei Treffer" (= count 3))
      (let [(entity distance _x _y z _nx _ny nz back? surface thickness) (engine.all-ray-hit 1)]
        (check "erst die vordere Wand" (= entity a))
        (check "in Entfernung 2" (near? distance 2))
        (check "am Punkt z = 2" (near? z 2))
        (check "Normale dem Strahl entgegen" (near? nz -1))
        (check "von außen getroffen" (not back?))
        (check "Untergrund der Wand" (= surface 1))
        (check "Dicke 0,5" (near? thickness 0.5)))
      (let [(entity distance _ _ _ _ _ _ _ surface thickness) (engine.all-ray-hit 2)]
        (check "dann die mittlere Wand" (and (= entity b) (near? distance 5) (= surface 2) (near? thickness 1))))
      (let [(entity distance _ _ _ _ _ _ _ surface thickness) (engine.all-ray-hit 3)]
        (check "zuletzt die hintere Wand" (and (= entity c) (near? distance 9) (= surface 3) (near? thickness 0.25))))
      ;; Die rohen Felder: zehn Zahlen je Treffer, die Dicke an der Stelle 9.
      (check "rohe Entfernung des zweiten Treffers" (near? (. engine.all-ray-hits 10) 5))
      (check "rohe Dicke des dritten Treffers" (near? (. engine.all-ray-hits 29) 0.25))
      (check "rohe Entity des dritten Treffers" (= (. engine.all-ray-entities 2) c))
      (check "kein vierter Treffer" (= nil (engine.all-ray-hit 4)))
      (check "kein Treffer 0" (= nil (engine.all-ray-hit 0)))
      (check "Platz für mehr Treffer" (>= (engine.max-ray-hits) 3))
      (check "raycast nennt den ersten" (= (engine.raycast 0 1 0 0 0 1 100) a))
      (check "raycast und raycast-all sind sich über die Entfernung einig" (near? (. engine.ray-hit 0) 2))))
  (when (= tick 3)
    (let [[a b c] kept.walls]
      (check "ignore lässt die vordere Wand aus" (and (= (engine.raycast-all 0 1 0 0 0 1 100 a) 2)
                                                      (= (engine.all-ray-hit 1) b)))
      (engine.set-query-exclusions [a b])
      (check "die Ausschlussliste lässt zwei Wände aus" (and (= (engine.raycast-all 0 1 0 0 0 1 100 :listed) 1)
                                                             (= (engine.all-ray-hit 1) c)))
      (engine.set-query-exclusions nil)
      (check "kurz vor der mittleren Wand nur ein Treffer" (= (engine.raycast-all 0 1 0 0 0 1 4.5) 1))
      (check "an allen vorbei kein Treffer" (= (engine.raycast-all 5 1 0 0 0 1 100) 0))))
  (when (= tick 4)
    (print (if (= failed 0)
               (.. "raycast_all: alle " passed " Prüfungen bestanden")
               (.. "raycast_all: " failed " Fehler")))
    (engine.quit)))
