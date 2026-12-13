;; Drehbuch zu Welten mit Nachladen: Eine Szenendatei als Welt in Kacheln von 10 Einheiten; stream stellt um den
;; Punkt auf, je Aufruf höchstens per-step Kacheln, settle alles auf einmal; was sich weit entfernt, wird abgeräumt und
;; kommt mit dem Gedächtnis der Welt zurück (verschobene Kugel liegt, wo sie lag, eingesammelte bleibt fort). Dazu der
;; Abzug der Welt (snapshots) über eine frisch geöffnete. Die Datei schreibt das Drehbuch nach build/tmp/world_stream/.
;; Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local {: position : set-position : despawn : alive? : entity-count} (require :things))
(local worlds (require :worlds))
(local scenes (require :scenes))
(local snapshots (require :snapshots))

(local directory "build/tmp/world_stream")
(local path (.. directory "/land.scene"))
(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "world_stream: FEHLER: " text)))))

(fn ball [id name x extra]
  (.. "entity " id " \"" name "\"\n  transform position=" x ",0.5,5\n  model path=assets/models/ball.obj\n" (or extra "")))

(fn standing? [name]
  (let [found (scenes.find state.world name)]
    (and (not= found nil) (alive? found))))

(fn near-x? [name x]
  (let [(px) (position (scenes.find state.world name))]
    (and px (< (math.abs (- px x)) 0.001))))

(fn open []
  (worlds.world path {:cell 10 :radius 1 :per-step 1 :camera false :lights false}))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (let [handle (assert (io.open path :wb))]
    (handle:write (.. "scene 1\n" (ball "0000000000c1" "Nah" 5) (ball "0000000000c2" "Nachbar" 15)
                      (ball "0000000000c3" "Fern" 105) (ball "0000000000c4" "Immer" 205 "  stream always=true\n")))
    (handle:close))
  (set state.before (entity-count))
  (set state.world (open)))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 1)
    (check "die Welt ist offen" (not= state.world nil))
    (check "was immer steht, steht vor dem ersten stream" (standing? "Immer"))
    (check "Kacheln stehen erst nach stream" (not (standing? "Nah")))
    (worlds.stream state.world 5 5)
    (check "ein stream stellt eine Kachel auf, die nächste zuerst" (and (standing? "Nah") (not (standing? "Nachbar")))))
  (when (= tick 2)
    (worlds.stream state.world 5 5)
    (check "der nächste stream holt die Nachbarkachel" (standing? "Nachbar"))
    (check "die ferne Kachel steht nicht" (not (standing? "Fern")))
    (set-position (scenes.find state.world "Nah") 7 0.5 5)
    (despawn (scenes.find state.world "Nachbar"))
    (worlds.settle state.world 105 5))
  (when (= tick 3)
    (check "nach settle steht die ferne Kachel sofort" (standing? "Fern"))
    (check "die entfernten Kacheln sind abgeräumt" (and (not (standing? "Nah")) (= nil (scenes.find state.world "Nah"))))
    (worlds.settle state.world 5 5))
  (when (= tick 4)
    (check "zurück: die verschobene Kugel liegt, wo das Spiel sie ließ" (near-x? "Nah" 7))
    (check "die eingesammelte bleibt fort" (not (standing? "Nachbar")))
    (check "die ferne ist wieder abgeräumt" (not (standing? "Fern")))
    (set state.saved (snapshots.capture state.world))
    (scenes.release state.world)
    (check "release räumt die ganze Welt ab" (= (entity-count) state.before))
    (set state.world (open))
    (snapshots.restore state.world state.saved)
    (worlds.settle state.world 5 5))
  (when (= tick 5)
    (check "der Abzug trägt das Gedächtnis in die neue Welt"
           (and (near-x? "Nah" 7) (not (standing? "Nachbar")) (standing? "Immer")))
    (scenes.release state.world)
    (print (if (= failed 0) (.. "world_stream: alle " passed " Prüfungen bestanden")
               (.. "world_stream: " failed " Fehler")))
    (engine.quit)))
