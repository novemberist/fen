;; Prüfskript für Crystal Hunt: lädt das Spiel und spielt nach festem Drehbuch, Schritt für Schritt.
;; Geprüft werden Berührungen über die Kollisionen der Engine, Entfernen und neues Anlegen von Entities,
;; der Wechsel der Welle, das Spielende, die Feldprüfung der Typen und der Kamerawechsel mit C (Szenenkamera, hinter
;; der Figur, zurück). Am Ende steht eine Zeile mit dem Ergebnis.
(require :crystal_hunt)

(var entities-at-start 0)
(var score-at-end 0)
(var passed 0)
(var failed 0)
(var tick 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "crystal_hunt_check: FEHLER (Schritt " tick "): " text)))))

(fn first-of [the-type]
  "Der erste Körper dieses Typs im Spiel."
  (. (members the-type) 1))

(fn move-player-onto [body]
  (let [player state.game.player]
    (set-position player.entity
                         (. engine.position-x (slot body.entity))
                         (. engine.position-y (slot player.entity))
                         (. engine.position-z (slot body.entity)))))

(fn hud-element [name]
  "Das Element #name der Anzeige assets/ui/hud.ui."
  (. engine.state.ui-game.ids name))

(fn hud-text [name]
  (engine.element-text (hud-element name)))

(fn camera-at? [x y z]
  "Ob die Kamera der Engine an diesem Ort steht (Kamera der Szene: Entity camera in scenes/arena.scene)."
  (let [(cx cy cz) (engine.camera-position)]
    (< (+ (math.abs (- cx x)) (math.abs (- cy y)) (math.abs (- cz z))) 0.001)))

(fn centered? [name]
  "Ob das Element #name der Anzeige mittig auf der Fläche steht (auf einen Bildpunkt)."
  (let [(x y w h) (engine.element-rect (hud-element name))]
    (and (< (math.abs (- (+ x (* 0.5 w)) (* 0.5 (engine.ui-width)))) 1)
         (< (math.abs (- (+ y (* 0.5 h)) (* 0.5 (engine.ui-height)))) 1))))

(fn press-c [on]
  (engine.control-key (engine.input-code :key :c) on))

(fn camera-behind-player? []
  "Ob die Kamera der Figur folgt: nicht an der Kamera der Szene, sondern wenige Meter hinter und über ihr."
  (let [(cx cy cz) (engine.camera-position)
        (x y z) (position state.game.player)
        distance (math.sqrt (+ (* (- cx x) (- cx x)) (* (- cy y) (- cy y)) (* (- cz z) (- cz z))))]
    (and (not (camera-at? 0 7 8.5)) (> cy y) (> distance 3) (< distance 6))))

(fn count-of [the-type]
  (. (members the-type) :count))

;; Die Typen kommen aus dem Spiel; über ihren Namen sind sie in der Registratur der Typen zu finden.
(local Crystal (. (rawget _G :__engine-types) :types :Crystal))
(local Ghost (. (rawget _G :__engine-types) :types :Ghost))

;; Je Schritt: was zu prüfen ist und was danach geschieht; läuft vor dem update des Spiels.
(local script
  {1 (fn []
       (set entities-at-start (entity-count))
       (check "Start: acht Kristalle und zwei Geister" (and (= (count-of Crystal) 8) (= (count-of Ghost) 2)))
       (check "Start: Boden, Spieler und zehn Körper als Entities" (= entities-at-start 12))
       (check "Start: die Kamera der Szene steht" (camera-at? 0 7 8.5))
       ;; camera ohne fov: die Vorgabe des Schemas (51,5662°) ergibt genau den Öffnungswinkel der Engine ohne Angabe,
       ;; 0,9 im Bogenmaß.
       (check "Start: Kamera ohne fov hat 0,9 im Bogenmaß" (< (math.abs (- (math.rad (engine.camera-lens)) 0.9)) 1e-6))
       (check "Start: die Anzeige aus hud.ui nennt den Stand" (= (hud-text :status) "Punkte: 0   Leben: 3   Welle: 1"))
       (check "Start: „Spiel vorbei“ verborgen" (engine.element-hidden? (hud-element :message)))
       ;; Ein Tippfehler im Feldnamen ist ein Fehler mit Typ und Feld, kein neues Feld.
       (let [(ok message) (pcall #(set state.game.player.points 5))]
         (check "Player hat kein Feld points" (and (not ok) (not= nil (string.find (tostring message)
                                                                                    "Player hat kein Feld points" 1 true)))))
       (move-player-onto (first-of Crystal)))
   4 (fn []
       (let [player state.game.player]
         ;; Liegen zwei Kristalle dicht beieinander, sammelt der Spieler beide; deshalb gilt die Summe.
         (check "Kristall berührt: Punkte" (>= player.score 10))
         (check "Kristall berührt: Punkte und übrige Kristalle ergeben zusammen 80"
                (= (+ player.score (* 10 (count-of Crystal))) 80))
         (check "Kristall berührt: seine Entity ist entfernt" (= (entity-count) (+ 4 (count-of Crystal))))
         (check "Leben unverändert" (= player.lives 3))
         (move-player-onto (first-of Ghost))))
   7 (fn []
       (let [player state.game.player]
         (check "Geist berührt: ein Leben weniger" (= player.lives 2))
         (check "Geist berührt: Spieler zurück in der Mitte"
                (< (math.abs (. engine.position-x (slot player.entity))) 0.01))))
   40 (fn []
        (let [game state.game
              player game.player]
          (check "alle Kristalle gesammelt: zweite Welle" (= player.wave 2))
          (check "zweite Welle: ein Geist mehr" (= (count-of Ghost) 3))
          (check "zweite Welle: Punkte und übrige Kristalle ergeben zusammen 160"
                 (= (+ player.score (* 10 (count-of Crystal))) 160))
          (check "der neue Geist erscheint nicht auf dem Spieler" (= player.lives 2))
          (check "Entities: Boden, Spieler und alle Körper, freie Plätze wiederverwendet"
                 (and (= (entity-count) (+ 2 (+ (count-of Crystal) (count-of Ghost)))) (<= (entity-count) 13)))
          (set player.lives 1)
          (move-player-onto (first-of Ghost))))
   44 (fn []
        (check "letztes Leben verloren" (= state.game.player.lives 0))
        (check "Spielende: „Spiel vorbei“ steht" (not (engine.element-hidden? (hud-element :message))))
        ;; Die Meldung steht mittig in jeder Fenstergröße (hud.ui: anchor=center).
        (check "Spielende: „Spiel vorbei“ mittig (1280 × 720)" (centered? :message))
        (engine.set-window-size 960 720)
        (set score-at-end state.game.player.score)
        (move-player-onto (first-of Crystal)))
   47 (fn []
        (check "Spielende: „Spiel vorbei“ mittig nach 960 × 720"
               (and (< (engine.ui-width) 1280) (centered? :message))))
   48 (fn []
        (check "nach dem Spielende zählt nichts mehr" (= state.game.player.score score-at-end))
        (check "vor C steht die Kamera der Szene" (camera-at? 0 7 8.5))
        (press-c true))
   49 (fn [] (press-c false))
   51 (fn []
        (check "C: die Kamera folgt der Figur" (camera-behind-player?))
        (press-c true))
   52 (fn [] (press-c false))
   54 (fn []
        (check "C noch einmal: wieder die Kamera der Szene" (camera-at? 0 7 8.5)))
   60 (fn []
        (check "nach dem Spielende zählt nichts mehr, auch zehn Schritte später" (= state.game.player.score score-at-end))
        (print (if (= failed 0)
                   (.. "crystal_hunt_check: alle " passed " Prüfungen bestanden")
                   (.. "crystal_hunt_check: " failed " Fehler"))))})

;; Die übrigen sieben Kristalle nacheinander einsammeln, alle drei Schritte einen.
(fn collect-rest []
  (when (and (>= tick 10) (<= tick 28) (= 1 (% tick 3)) (first-of Crystal) (= state.game.player.wave 1))
    (move-player-onto (first-of Crystal))))

;; Ohne Tasten und mit fester Schrittweite: Das Drehbuch soll nicht von der Laufzeit abhängen.
(local game-update _G.update)
(fn _G.update [_dt time]
  (set tick (+ tick 1))
  (collect-rest)
  (let [action (. script tick)]
    (when action (action)))
  (game-update 0.016 time))
