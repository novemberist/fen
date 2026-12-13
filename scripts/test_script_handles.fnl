;; Drehbuch zu Kennungen und zur Regel „mit nil geschieht nichts“ der Skript-API: Kennungen überleben das Ausmustern
;; ihres Platzes nicht, eine vergangene Kennung tut nichts, ein fehlender Klang liefert nil, Setzer mit nil tun nichts;
;; dazu Bühnen mit Namen und das Leeren der Welt. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))

(local BALL "assets/models/ball.obj")
(local kept {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "script_handles: FEHLER: " text)))))

(fn _G.init []
  (set kept.ball (engine.spawn BALL))
  (engine.set-position kept.ball 1 2 3))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 1)
    (let [ball kept.ball
          place (engine.slot ball)]
      (check "die Kennung gilt" (engine.alive? ball))
      (check "der Platz trägt die Lage" (= (. engine.position-y place) 2))
      (engine.despawn ball)
      (check "nach despawn gilt sie nicht mehr" (not (engine.alive? ball)))
      (check "slot einer vergangenen Kennung ist nil" (= nil (engine.slot ball)))
      (let [again (engine.spawn BALL)]
        (check "derselbe Platz bekommt eine neue Kennung" (and (= (engine.slot again) place) (not= again ball)))
        ;; Eine vergangene Kennung darf den neuen Bewohner nicht treffen.
        (engine.set-position ball 9 9 9)
        (check "die alte Kennung versetzt den neuen Bewohner nicht" (not= (. engine.position-y place) 9))
        (set kept.again again))))
  (when (= tick 2)
    ;; Mit nil geschieht nichts: Setzer und Entfernen auf nil liefern nil, statt abzubrechen.
    (check "set-light-color mit nil" (= nil (engine.set-light-color nil 1 0 0)))
    (check "remove-light mit nil" (= nil (engine.remove-light nil)))
    (check "stop-sound mit nil" (= nil (engine.stop-sound nil)))
    (check "remove-emitter mit nil" (= nil (engine.remove-emitter nil)))
    (check "play-sound mit nil" (= nil (engine.play-sound nil)))
    (check "eine fehlende Klangdatei liefert nil" (= nil (engine.sound "assets/missing.wav")))
    (let [light (engine.light 0 3 0 10)]
      (check "ein Licht bekommt eine Nummer" (= (type light) :number))
      (engine.remove-light light)))
  (when (= tick 3)
    (check "eine Entity steht in der Welt" (= nil (engine.entity-stage kept.again)))
    (check "auf die Bühne :inventory" (engine.set-entity-stage kept.again :inventory))
    (check "die Bühne heißt wieder :inventory" (= :inventory (engine.entity-stage kept.again)))
    (check "zurück in die Welt" (engine.set-entity-stage kept.again :world))
    (check "Bühne einer vergangenen Kennung ist nil" (= nil (engine.entity-stage -1))))
  (when (= tick 4)
    (engine.clear-world)
    (check "nach clear-world gibt es keine Entity mehr" (= 0 (engine.entity-count)))
    (check "die Kennung von vorher gilt nicht mehr" (not (engine.alive? kept.again))))
  (when (= tick 5)
    (print (if (= failed 0)
               (.. "script_handles: alle " passed " Prüfungen bestanden")
               (.. "script_handles: " failed " Fehler")))
    (engine.quit)))
