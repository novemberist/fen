;; Hauptskript: lädt Modelle und steuert die Kugel mit der Tastatur.
;;   Pfeil links/rechts  drehen          Pfeil hoch/runter  vor und zurück
;;   Q / E               hoch und runter  W / S              neigen
;;   C                   Kamera wechseln: fest oder hinter der Kugel
;; Im Entwicklungsmodus lädt F5 diese Datei und die Module der Engine neu; die Szene bleibt dabei erhalten.
(local {: chase : key-down? : key-pressed? : move-forward : move-up : pitch : set-camera : set-position : set-scale : spawn : state : turn : set-environment-value}
       (require :things))

;; Stellschrauben zum Ausprobieren mit F5.
(local move-speed 2.0)
(local turn-speed 2.2)
(local spin 0.6)

;; Läuft einmal beim Start, nicht beim Neuladen.
(fn _G.init []
  (set-environment-value :background :color 0.004 0.010 0.030)
  (set-camera 0 2.2 5.0 0 0 0)
  (set state.player (spawn "assets/models/ball.obj"))
  ;; Ein glTF-Modell aus Kugeln mit verschiedenen Glanzkarten.
  (set state.spinner (spawn "assets/models/speculars.gltf"))
  (set-scale state.spinner 0.3)
  (set-position state.spinner 1.8 -0.2 -0.8))

;; Läuft jeden Frame: hier keine Tabellen und keine Closures erzeugen.
(fn _G.update [dt _time]
  (let [player state.player]
    (when (key-down? :left) (turn player (* turn-speed dt)))
    (when (key-down? :right) (turn player (- (* turn-speed dt))))
    (when (key-down? :up) (move-forward player (* move-speed dt)))
    (when (key-down? :down) (move-forward player (- (* move-speed dt))))
    (when (key-down? :q) (move-up player (* move-speed dt)))
    (when (key-down? :e) (move-up player (- (* move-speed dt))))
    (when (key-down? :w) (pitch player (* turn-speed dt)))
    (when (key-down? :s) (pitch player (- (* turn-speed dt))))
    (when (key-pressed? :c)
      (set state.follow (not state.follow))
      (when (not state.follow) (set-camera 0 2.2 5.0 0 0 0)))
    (when state.follow (chase player 4.0 1.5)))
  (turn state.spinner (* spin dt)))
