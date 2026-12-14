;; Drehbuch zu Zeitleisten zur Laufzeit (timelines.fnl): Eine Zeitleiste über einer Szene aus Zeilen dreht ein Tor in
;; 2 s linear um 90 Grad (nach 60 Schritten 45), versetzt eine Kiste im Schritt ihres Schlüssels und meldet eine Marke
;; einmal; start=script wartet auf play-timeline, seek springt ohne Marke, stop hält an, am Ende ohne Schleife bleibt
;; sie stehen; ihr Stand (capture, restore) setzt Zeit und Lauf. Die Szene schreibt das Drehbuch nach
;; build/tmp/timelines/. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local scenes (require :scenes))
(local timelines (require :timelines))

(local directory "build/tmp/timelines")
(local scene-path (.. directory "/yard.scene"))
(local timeline-path (.. directory "/yard.timeline"))
(local state {:marks 0})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "timelines: FEHLER: " text)))))

(fn near? [a b] (and a (< (math.abs (- a b)) 1e-3)))
(fn gate [] (. state.yard.by-id :gate))
(fn turn [] (math.deg (. engine.rotation-y (engine.slot (gate)))))
(fn crate-x [] (. engine.position-x (engine.slot (. state.yard.by-id :crate))))

(fn ball [id x]
  (.. "entity " id "\n  transform position=" x ",0.5,0\n  model path=assets/models/ball.obj\n"))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (let [handle (assert (io.open scene-path :wb))]
    (handle:write (.. "scene 1\n" (ball "gate" 0) (ball "crate" 3)))
    (handle:close))
  (set state.yard (scenes.instantiate scene-path {:camera false}))
  (check "die Zeitleiste wird gelesen"
         (timelines.define-timeline timeline-path
                                    (.. "timeline 1\nlength 2\n"
                                        "track gate transform.rotation\n  key at=0 value=0,0,0 ease=linear\n"
                                        "  key at=2 value=0,90,0\n"
                                        "track crate transform.position\n  key at=0 value=3,0.5,0 ease=step\n"
                                        "  key at=1 value=5,0.5,0\n"
                                        "marker at=1.5 name=Knall\n")))
  (check "das Tor bekommt sie" (timelines.timeline (gate) timeline-path {:scene state.yard :start :script})))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (timelines.step-timelines dt)
  (timelines.each-timeline-marker (fn [_ name] (when (= name "Knall") (set state.marks (+ state.marks 1)))))
  (when (= tick 5)
    (check "start=script wartet" (and (not (timelines.timeline-playing? (gate))) (near? (turn) 0)))
    (timelines.play-timeline (gate)))
  (when (= tick 35)
    (check "vor dem Schlüssel steht die Kiste" (near? (crate-x) 3)))
  (when (= tick 65)
    (check "nach 60 Schritten steht das Tor bei 45 Grad" (near? (turn) 45))
    (check "im Schritt des Schlüssels springt die Kiste" (near? (crate-x) 5)))
  (when (= tick 100)
    (check "die Marke kam einmal" (= state.marks 1))
    (timelines.seek-timeline (gate) 0.5)
    (check "seek setzt sofort" (and (near? (turn) 22.5) (near? (crate-x) 3)))
    (set state.saved (timelines.capture-timeline (gate)))
    (timelines.stop-timeline (gate)))
  (when (= tick 110)
    (check "stop hält an" (and (not (timelines.timeline-playing? (gate))) (near? (timelines.timeline-time (gate)) 0.5)))
    (check "restore setzt Zeit und Lauf" (timelines.restore-timeline (gate) state.saved))
    (check "danach läuft sie wieder" (timelines.timeline-playing? (gate))))
  (when (= tick 200)
    (check "am Ende ohne Schleife angehalten" (not (timelines.timeline-playing? (gate))))
    (check "das Tor steht bei 90 Grad" (near? (turn) 90))
    (check "die Marke kam ein zweites Mal, nach seek nicht doppelt" (= state.marks 2))
    (print (if (= failed 0) (.. "timelines: alle " passed " Prüfungen bestanden")
               (.. "timelines: " failed " Fehler")))
    (engine.quit)))
