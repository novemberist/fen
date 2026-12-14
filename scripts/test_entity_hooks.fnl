;; Drehbuch zu Verhalten an Entities (entity_scripts.fnl) und Zeitgebern (timers.fnl): Eine Szene aus Zeilen trägt das
;; Verhalten TestHookProbe (scripts/test_hook_probe.fnl); die Engine ruft ready einmal, update je Schritt, enter und
;; leave an der Zone derselben Entity, touch bei Berührung und einen eigenen Haken über deliver; ein Fehler in update
;; legt nur dieses eine Verhalten still. Zeitgeber: after, every mit cancel, once-when mit Frist und Ersatz, benannte
;; Aufgaben über einen Spielstand (capture-timers, restore-timers). Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local {: set-position} (require :things))
(local scenes (require :scenes))
(local zones (require :zones))
(local entity-scripts (require :entity_scripts))
(local timers (require :timers))
(local saves (require :saves))

(local directory "build/tmp/entity_hooks")
(local path (.. directory "/hooks.scene"))
(local state {:fired {} :ticks 0 :gave-up false})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "entity_hooks: FEHLER: " text)))))

(fn probe [name] (. (scenes.find state.yard name) :counts))

(timers.define-task :note (fn [data] (table.insert state.fired data.what)))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (let [handle (assert (io.open path :wb))]
    (handle:write (.. "scene 1\n"
                      "entity 0000000000e1 \"Wache\"\n  transform position=0,1,0 scale=4,2,4\n  zone\n"
                      "  touch radius=0.6\n  TestHookProbe\n"
                      "entity 0000000000e2 \"Kaputt\"\n  transform position=20,1,0\n  TestHookProbe limit=3\n"))
    (handle:close))
  (set state.yard (scenes.instantiate path {:camera false :lights false}))
  (set state.ball (engine.spawn "assets/models/ball.obj"))
  (engine.set-radius state.ball 0.5)
  (zones.watch state.ball true)
  (set-position state.ball 10 1 0))

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (timers.step-timers dt)
  (when (= tick 2)
    (check "ready kam einmal" (= (. (probe "Wache") :ready) 1))
    (check "update läuft je Schritt" (>= (. (probe "Wache") :update) 1))
    (set-position state.ball 0 1 0)
    (timers.after 0.5 (fn [] (set state.after tick)))
    (set state.every (timers.every 0.25 (fn [] (set state.ticks (+ state.ticks 1)))))
    (timers.once-when (fn [] false) 0.5 (fn [] (set state.ran true)) (fn [] (set state.gave-up tick)))
    (timers.once-when (fn [] (= tick 20)) 1 (fn [] (set state.seen tick)))
    (timers.after 2 :note {:what "gespeichert"}))
  (when (= tick 6)
    (check "enter an der Zone derselben Entity" (= (. (probe "Wache") :enter) 1))
    (check "touch bei Berührung" (> (or (. (probe "Wache") :touch) 0) 0))
    (set-position state.ball 10 1 0)
    (entity-scripts.deliver (scenes.find state.yard "Wache") "probe-ping" 7))
  (when (= tick 10)
    (check "leave beim Verlassen" (= (. (probe "Wache") :leave) 1))
    (check "ein eigener Haken über deliver" (= (. (probe "Wache") :ping) 7))
    (check "ein Fehler legt nur dieses Verhalten still"
           (and (= (. (probe "Kaputt") :update) 3) (> (. (probe "Wache") :update) 8))))
  (when (= tick 40)
    (check "once-when läuft, sobald die Bedingung gilt" (= state.seen 20))
    (check "nach der Frist läuft der Ersatz, die Aufgabe nicht" (and (= state.gave-up 32) (not state.ran)))
    (check "after nach genau 30 Schritten" (= state.after 32))
    (check "every lief alle 15 Schritte" (= state.ticks 2))
    (check "cancel bricht ab" (timers.cancel state.every))
    (let [(snapshot missing) (timers.capture-timers)]
      (set state.saved (saves.decode (saves.encode snapshot 1)))
      (check "im Stand fehlen nur die Zeitgeber mit Funktionen" (= missing 0)))
    (timers.restore-timers [])
    (timers.restore-timers state.saved))
  (when (= tick 100)
    (check "die benannte Aufgabe aus dem Spielstand wartet noch" (= (table.concat state.fired " ") ""))
    (check "every bleibt abgebrochen" (= state.ticks 2)))
  (when (= tick 125)
    (check "die benannte Aufgabe läuft nach dem Laden zur gespeicherten Zeit" (= (table.concat state.fired " ") "gespeichert"))
    (scenes.release state.yard)
    (print (if (= failed 0) (.. "entity_hooks: alle " passed " Prüfungen bestanden")
               (.. "entity_hooks: " failed " Fehler")))
    (engine.quit)))
