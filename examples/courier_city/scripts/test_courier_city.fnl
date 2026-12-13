;; Drehbuch für Courier City: lädt das Spiel und spielt nach festem Ablauf, Schritt für Schritt. Geprüft werden
;; Titelmenü, Beginn einer Runde, Zustellung (Punkte, Zeit, neues Ziel), Pause, Ende der Runde mit Bestleistung und
;; der Neubeginn. Die Pfeiltaste hoch ist vom Start an gedrückt: Die Figur läuft, und die Welt lädt um sie nach (stream).
;; Am Ende steht eine Zeile mit dem Ergebnis.
(local {: start-round} (require :courier_city))

(var entities 0)
(var time-at-pause 0)
(var first-target nil)
(var center-cells nil)
(var walk-z 0)
(var passed 0)
(var failed 0)
(var tick 0)

(fn loaded-keys []
  "Die Schlüssel der Kacheln, die in der Welt stehen."
  (collect [key _ (pairs state.world.loaded)] (values key true)))

(fn z-of [walker]
  (let [(_ _ z) (position walker)] z))

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "courier_city_check: FEHLER (Schritt " tick "): " text)))))

(local game-init _G.init)
(fn _G.init []
  (game-init)
  ;; Wie eine gehaltene Taste am Gerät, für den ganzen Lauf.
  (engine.control-key (engine.input-code :key :up) true)
  (let [round state.round]
    (check "zu Beginn steht das Titelmenü" (and (= round.phase :title) (open?)))
    (check "die Figur der Stadt ist die Spielfigur" (not= state.figure nil))
    (check "ein Ziel steht schon" (and round.target (alive? round.target)))))

;; Je Schritt: was zu prüfen ist und was danach geschieht; läuft vor dem update des Spiels.
(local script
  {5 (fn []
       (let [round state.round]
         (check "hinter dem Titelmenü läuft die Zeit nicht" (= round.time 45))
         (back)
         (start-round)
         (set entities (entity-count))
         (set first-target round.target)
         (set center-cells (loaded-keys))
         (set walk-z (z-of state.figure))
         (check "Runde begonnen" (and (= round.phase :playing) (= round.score 0) (not (open?))))
         (check "das Ziel liegt an einer Kreuzung, nicht unter der Figur"
                (and (= 0 (% round.target.x 60)) (= 0 (% round.target.z 60))
                     (or (not= round.target.x 0) (not= round.target.z 0))))))
   35 (fn []
        (let [round state.round
              walker state.figure]
          (check "die Zeit läuft" (and (< round.time 44.6) (> round.time 44.4)))
          (check "die Figur steht auf der Straße" (grounded? walker))
          (check "mit der Pfeiltaste läuft die Figur" (> (math.abs (- (z-of walker) walk-z)) 1))
          ;; Zum Ziel versetzen; die Welt muss dort stehen, sonst fällt die Figur.
          (settle state.world round.target.x round.target.z)
          (set-position walker round.target.x 1.2 round.target.z)
          (set-velocity walker 0 0 0)))
   38 (fn []
        (let [round state.round]
          (check "zugestellt: ein Paket" (= round.score 1))
          (check "zugestellt: Zeit dazu" (> round.time 55))
          (check "zugestellt: neues Ziel, das alte ist entfernt"
                 (and (not= round.target first-target) (not (alive? first-target)) (alive? round.target)))
          (check "das neue Ziel liegt woanders"
                 (or (not= round.target.x first-target.x) (not= round.target.z first-target.z)))
          (set-paused true)
          (open :pause)
          (set time-at-pause round.time)))
   50 (fn []
        (let [round state.round]
          (check "in der Pause steht die Zeit" (= round.time time-at-pause))
          (back)
          (set-paused false)))
   60 (fn []
        (let [round state.round
              walker state.figure]
          (check "nach der Pause läuft sie weiter" (< round.time time-at-pause))
          (check "auch am neuen Ort hat die Figur Boden" (grounded? walker))
          (let [now (loaded-keys)]
            (check "fern der Mitte sind deren Kacheln abgeräumt"
                   (accumulate [dropped false key _ (pairs center-cells)] (or dropped (not (. now key)))))
            (check "um die Figur sind neue Kacheln geladen"
                   (accumulate [added false key _ (pairs now)] (or added (not (. center-cells key))))))
          (set round.time 0.02)))
   63 (fn []
        (let [round state.round]
          (check "Zeit um: Runde beendet, Menü offen" (and (= round.phase :over) (open?)))
          (check "Bestleistung gemerkt" (= round.best 1))
          (back)
          (start-round)))
   64 (fn []
        (let [round state.round
              walker state.figure]
          (let [(x _ z) (position walker)]
            (check "neue Runde in der Stadtmitte" (and (= round.phase :playing) (= round.score 0) (< (math.abs x) 1)
                                                       (< (math.abs z) 1))))
          (check "die Bestleistung bleibt" (= round.best 1))
          (check "dieselbe Runde beginnt mit demselben Ziel" (and (= round.target.x first-target.x)
                                                                 (= round.target.z first-target.z)))
          (set walk-z (z-of walker))))
   90 (fn []
        (let [round state.round
              walker state.figure]
          (check "es bleibt bei einem Ziel und einer Figur" (< (math.abs (- (entity-count) entities)) 400))
          (check "die Figur steht" (grounded? walker))
          (check "die Figur läuft auch in der neuen Runde" (> (math.abs (- (z-of walker) walk-z)) 1)))
        (print (if (= failed 0)
                   (.. "courier_city_check: alle " passed " Prüfungen bestanden")
                   (.. "courier_city_check: " failed " Fehler"))))})

(local game-update _G.update)
(fn _G.update [dt time]
  (set tick (+ tick 1))
  (let [action (. script tick)]
    (when action (action)))
  (game-update dt time))
