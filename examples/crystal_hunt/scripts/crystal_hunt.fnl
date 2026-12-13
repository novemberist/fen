;; Crystal Hunt: ein kleines Spiel als Probe für die Skript-API und die Typen aus types.fnl. Alle Engine-Funktionen
;; kommen aus things.fnl und nehmen die Structs des Spiels selbst, nicht deren Entity-Nummern.
;;   Pfeiltasten  drehen und laufen     C  Kamera wechseln     R  neu starten     F5  Skript neu laden
;; Sammle alle Kristalle einer Welle und weiche den Geistern aus; mit jeder Welle kommt ein Geist dazu.
;; Start: ./run.sh examples/crystal_hunt
;; Dieses Skript enthält nur Verhalten. Was zu Beginn steht (Hintergrund, Kamera, Boden mit den Regeln der Arena,
;; Spielfigur, Startmarke, Ecken der Geister), steht in der Startszene scenes/arena.scene (start-scene in project.game);
;; was im Spiel entsteht und vergeht (Kristalle, Geister), stellt dieses Skript aus den Vorlagen prefabs/crystal.scene
;; und prefabs/ghost.scene auf; die Anzeige steht in assets/ui/hud.ui, der Titel in project.game. Größen, Modelle,
;; Berührungskreise und Tempi stehen als Komponenten in diesen Dateien, nicht hier: Der Editor zeigt und ändert sie.
;; Das Skript liest sie nur.

;; Die Zahl der Ecken, aus denen Geister kommen (arena.scene nennt ghost-corner-1 bis -4).
(local corner-count 4)

;; Alles, was sich im Spiel bewegt, ist ein Body. Was ein Body pro Frame tut und was bei einer Berührung
;; passiert, entscheiden die Methoden weiter unten nach seinem Typ. Body steht unter Thing; damit nehmen die
;; Funktionen der Engine einen Body an.
(abstract Body Thing)
;; Die Spielfigur steht in scenes/arena.scene (Zeile Player); ihre Felder haben ein Schema: Die Szenendatei meldet
;; Tippfehler und falsche Werte mit Zeile, was sie nicht nennt, hat die Vorgabe. Die Leben zu Beginn einer Runde sind
;; die Vorgabe von lives.
(component Player Body "Die Spielfigur mit dem Stand der laufenden Runde." :icon "figure"
  [lives :integer 3 "Leben; zu Beginn jeder Runde die Vorgabe" {:min 0 :label "Leben"}]
  [score :integer 0 "Punkte der Runde" {:min 0 :label "Punkte"}]
  [wave :integer 1 "Welle der Runde" {:min 1 :label "Welle"}]
  [move-speed :number 3.0 "Lauftempo in Metern je Sekunde" {:min 0 :unit "m/s" :label "Lauftempo"}]
  [turn-speed :number 2.6 "Drehtempo im Bogenmaß je Sekunde" {:min 0 :unit "rad/s" :label "Drehtempo"}])
;; Kristalle und Geister entstehen aus Vorlagen (prefabs/); ihr Modell, ihre Größe und ihr Berührungskreis stehen dort.
(component Crystal Body "Ein Kristall zum Einsammeln." :icon "star"
  [value :integer 10 "Punkte, die er bringt" {:min 0 :label "Punkte"}]
  [spin :number 1.5 "Drehtempo im Bogenmaß je Sekunde" {:unit "rad/s" :label "Drehtempo"}]
  [scene :runtime "Die aufgestellte Vorlage (zum Entfernen)"])
(component Ghost Body "Ein Geist, der auf die Spielfigur zuschwebt."
  [speed :number 1.1 "Schwebetempo in Metern je Sekunde" {:min 0 :unit "m/s" :label "Schwebetempo"}]
  [spin :number 0.8 "Drehtempo im Bogenmaß je Sekunde" {:unit "rad/s" :label "Drehtempo"}]
  [home-x :runtime "Ecke, in die er nach einem Treffer zurückkehrt"]
  [home-y :runtime "wie home-x"]
  [home-z :runtime "wie home-x"]
  [scene :runtime "Die aufgestellte Vorlage (zum Entfernen)"])
;; Die Regeln der Arena: Komponente am Boden in scenes/arena.scene.
(component Arena Thing "Die Arena: Größe und Regeln der Wellen." :icon "terrain"
  [half-size :number 4.2 "Halbe Kantenlänge der spielbaren Fläche in Metern" {:min 0 :unit "m" :label "Halbe Kantenlänge"}]
  [crystals-per-wave :integer 8 "Kristalle je Welle" {:min 1 :label "Kristalle je Welle"}]
  [max-ghosts :integer 5 "Höchstzahl der Geister" {:min 0 :label "Höchstzahl Geister"}]
  [crystal-height :number 0.3 "Höhe der Kristalle über dem Boden" {:min 0 :unit "m" :label "Höhe der Kristalle"}])

(fn random-spot []
  (* state.game.arena.half-size (- (* 2 (math.random)) 1)))

(fn spawn-prefab [path id]
  "Stellt eine Vorlage auf und gibt ihre Szene und das Thing ihrer Wurzel zurück. Die Szene bleibt am Thing (scene), damit
  remove-body sie abräumt."
  (let [scene (assert (instantiate path {:lights false :camera false :environment false})
                      (.. "Vorlage nicht ladbar: " path))
        thing (assert (. scene.by-id id) (.. path ": Entity " id " fehlt"))]
    (set thing.scene scene)
    thing))

(fn show-status [game]
  (let [player game.player]
    (set-text :status (.. "Punkte: " player.score "   Leben: " player.lives "   Welle: " player.wave))
    (show :message (<= player.lives 0))))

(fn remove-body [body]
  "Entfernt den Körper samt seiner aufgestellten Vorlage."
  (release body.scene))

(fn spawn-crystals [game]
  (let [(_ floor-height) (position game.arena)]
    (for [_ 1 game.arena.crystals-per-wave]
      (let [crystal (spawn-prefab "prefabs/crystal.scene" "crystal")]
        (set-position crystal (random-spot) (+ floor-height game.arena.crystal-height) (random-spot))))))

(fn farthest-corner [player]
  "Die Ecke, die am weitesten vom Spieler entfernt ist: Dort erscheint ein neuer Geist, nicht auf dem Spieler."
  (var best nil)
  (var best-distance -1)
  (each [_ corner (ipairs state.game.corners)]
    (let [(x _ z) (position player)
          dx (- (. corner 1) x)
          dz (- (. corner 3) z)
          distance (+ (* dx dx) (* dz dz))]
      (when (> distance best-distance)
        (set best corner)
        (set best-distance distance))))
  best)

(fn spawn-ghost [game corner]
  (let [ghost (spawn-prefab "prefabs/ghost.scene" "ghost")]
    (set ghost.home-x (. corner 1))
    (set ghost.home-y (. corner 2))
    (set ghost.home-z (. corner 3))
    (set-position ghost ghost.home-x ghost.home-y ghost.home-z)))

(fn place-player [game]
  (let [start game.start]
    (set-position game.player (. start 1) (. start 2) (. start 3))
    (set-heading game.player 0)))

(fn start-wave [game wave]
  "Neue Kristalle; ab der zweiten Welle kommt jeweils ein Geist dazu."
  (set game.player.wave wave)
  (spawn-crystals game)
  (when (> wave 1)
    (play-sound (sound "assets/sounds/fanfare.wav") 0.8))
  (when (and (> wave 1) (<= (+ wave 1) game.arena.max-ghosts))
    (spawn-ghost game (farthest-corner game.player)))
  (show-status game))

(fn reset [game]
  "Räumt alles ab und beginnt mit der ersten Welle."
  (each-member :Crystal remove-body)
  (each-member :Ghost remove-body)
  (let [player game.player]
    (set player.lives (. Player.schema.by-name :lives :default))
    (set player.score 0)
    (place-player game))
  (spawn-ghost game (. game.corners 1))
  (spawn-ghost game (. game.corners 2))
  (start-wave game 1))

;; --- Verhalten pro Frame -------------------------------------------------------------------------------

(generic act [body player dt])

(method act [(crystal Crystal) player dt]
  (turn crystal (* crystal.spin dt)))

(method act [(ghost Ghost) (player Player) dt]
  ;; Geister schweben geradewegs auf den Spieler zu.
  (let [(x y z) (position ghost)
        (target-x _ target-z) (position player)
        dx (- target-x x)
        dz (- target-z z)
        gap (math.max 0.001 (math.sqrt (+ (* dx dx) (* dz dz))))
        step (/ (* ghost.speed dt) gap)]
    (set-position ghost (+ x (* dx step)) y (+ z (* dz step)))
    (turn ghost (* ghost.spin dt))))

;; --- Berührungen ---------------------------------------------------------------------------------------
;; Die Engine meldet Paare, deren Kugeln sich überlappen; each-touch liefert sie als Bodies. touch wird für beide
;; Reihenfolgen aufgerufen, und die Methoden unten greifen, wenn der Spieler vorn steht.

(generic touch [a b game])

(method touch [(player Player) (crystal Crystal) game]
  (set player.score (+ player.score crystal.value))
  (play-sound-at (sound "assets/sounds/pickup.wav") (position crystal))
  (remove-body crystal)
  (set game.crystals-left (- game.crystals-left 1))
  (show-status game))

(fn return-home [ghost]
  (set-position ghost ghost.home-x ghost.home-y ghost.home-z))

(method touch [(player Player) (ghost Ghost) game]
  (set player.lives (- player.lives 1))
  (play-sound (sound "assets/sounds/hit.wav"))
  (place-player game)
  ;; Alle Geister zurück in ihre Ecken, damit der Spieler Luft bekommt.
  (each-member :Ghost return-home)
  (show-status game))

(method touch [(a Body) (b Body) game]
  nil)

(fn on-touch [a b]
  (let [game state.game]
    (when (> game.player.lives 0)
      (touch a b game)
      ;; Die erste Richtung kann einen der beiden schon entfernt haben.
      (when (and (alive? a) (alive? b))
        (touch b a game)))))

;; --- Ablauf --------------------------------------------------------------------------------------------

(fn steer [player arena dt]
  (when (key-down? :left) (turn player (* player.turn-speed dt)))
  (when (key-down? :right) (turn player (- (* player.turn-speed dt))))
  (when (key-down? :up) (move-forward player (* player.move-speed dt)))
  (when (key-down? :down) (move-forward player (- (* player.move-speed dt))))
  ;; In der Arena bleiben.
  (let [(x y z) (position player)
        limit arena.half-size]
    (set-position player (math.max (- limit) (math.min limit x)) y (math.max (- limit) (math.min limit z)))))

;; Läuft einmal beim Start, nicht beim Neuladen.
(fn _G.init []
  (math.randomseed 1)
  ;; Die Anzeige aus der Datei; ihre Texte setzt show-status.
  (hud "assets/ui/hud.ui")
  ;; Hintergrund, Kamera, Boden und Spielfigur stellt die Startszene auf. by-id führt von der Kennung der Datei zum
  ;; Struct der Figur; Startmarke und Ecken sind Marken ohne Modell (by-id gibt ihren Knoten mit position).
  (let [arena-scene (assert (start-scene) "Startszene nicht ladbar (start-scene in project.game)")
        by-id arena-scene.by-id
        game {:scene arena-scene
              :player (. by-id "player")
              :arena (. by-id "ground")
              :start (. by-id "start" :position)
              :corners (fcollect [index 1 corner-count]
                         (. by-id (.. "ghost-corner-" index) :position))
              :crystals-left 0}]
    (set state.game game)
    (reset game)
    (set game.crystals-left game.arena.crystals-per-wave)))

(var step-dt 0)
;; Rückrufe der Anzeige für step-ui: Crystal Hunt hat keine Menüs (einmal angelegt, nicht je Schritt).
(local no-callbacks {})
(fn act-body [body]
  (act body state.game.player step-dt))

;; Läuft jeden Frame: hier keine Tabellen und keine Closures erzeugen.
(fn _G.update [dt _time]
  (let [game state.game
        player game.player]
    ;; Die Anzeige folgt der Fenstergröße.
    (step-ui no-callbacks)
    (when (key-pressed? :r)
      (reset game)
      (set game.crystals-left game.arena.crystals-per-wave))
    (when (key-pressed? :c)
      (set state.follow (not state.follow))
      ;; Zurück zur Kamera der Szene (Entity camera in scenes/arena.scene).
      (when (not state.follow) (look-through game.scene)))
    (when (> player.lives 0)
      (each-touch on-touch)
      (steer player game.arena dt)
      (set step-dt dt)
      (each-member :Crystal act-body)
      (each-member :Ghost act-body)
      (when (<= game.crystals-left 0)
        (set game.crystals-left game.arena.crystals-per-wave)
        (start-wave game (+ player.wave 1))))
    (when state.follow (chase player 4.5 2.2))))
