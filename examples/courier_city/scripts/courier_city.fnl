;; Courier City: ein kleines Spiel als Prüfstein dafür, dass die Schichten der Engine zusammenpassen: eine große
;; Welt, die um die Figur nachgeladen wird (worlds), die mitgelieferte Steuerung (controllers), Anzeigen und Menüs
;; (ui_game: Anzeigen aus assets/ui/hud.ui, Menüs als Liste) und räumlicher Klang.
;; Bring Pakete zu ihrem Ziel, bevor die Zeit abläuft. Das Ziel ist ein Kristall an einer Kreuzung; er brummt, und
;; unten steht, wie weit und in welcher Richtung er liegt. Jede Zustellung bringt Zeit zurück.
;;   WASD/Pfeile gehen   Maus blickt   Umschalt läuft   Leertaste springt   V Ansicht   Escape Pause
;; Start: ./run.sh examples/courier_city        Drehbuch: scripts/test_courier_city.fnl

(bind-defaults)
(bind :pause [:key :escape] [:pad :start])

;; Stellschrauben zum Ausprobieren mit F5.
(local start-time 45)        ; Sekunden zu Beginn
(local bonus-time 14)        ; Sekunden je Zustellung
(local most-time 60)
(local reach 3)              ; so nah muss man dem Ziel kommen
(local pitch 60)             ; Abstand der Kreuzungen in der Stadt
(local farthest 6)           ; Kreuzungen bis zum Stadtrand, von der Mitte gezählt

;; Die Figur der Stadtdatei trägt den Typ Walker; das Ziel ist ein Parcel. Round ist der Stand einer Runde.
(struct Walker Thing [entity])
(struct Parcel Thing [entity x z])
(mutable-struct Round [phase score time best seed target])

(fn next-random [round limit]
  "Eine Zahl von 0 bis limit - 1. Eigene Folge statt math.random: So spielt das Drehbuch immer dieselbe Runde."
  (dice.roll round limit))

(fn nearest-crossing [value]
  (math.max (- farthest) (math.min farthest (math.floor (+ (/ value pitch) 0.5)))))

(fn place-target [round]
  "Stellt das nächste Ziel an eine Kreuzung ein bis zwei Blöcke von der Figur entfernt."
  (when round.target (despawn round.target))
  (let [(x _ z) (position state.figure)
        column (nearest-crossing x)
        row (nearest-crossing z)]
    (var target-column column)
    (var target-row row)
    (while (and (= target-column column) (= target-row row))
      (set target-column (math.max (- farthest) (math.min farthest (+ column (next-random round 5) -2))))
      (set target-row (math.max (- farthest) (math.min farthest (+ row (next-random round 5) -2)))))
    (let [parcel (Parcel (spawn "assets/models/beacon.obj") (* pitch target-column) (* pitch target-row))]
      ;; Eine Nadel, die über die Dächer ragt: So sieht man das Ziel auch, wenn Häuser davorstehen.
      ;; (Das Modell ist 0,9 hoch und steht mit dem Fuß im Ursprung.)
      (set-scale parcel 4)
      (set-stretch parcel 1 16 1)
      (set-position parcel parcel.x 0 parcel.z)
      ;; Das Ziel brummt; man hört, in welcher Richtung es liegt. Die Schleife endet mit der Entity.
      (set-sound-range (play-sound-on (sound "assets/sounds/hum.wav") parcel 0.8 true) 8 150)
      (set round.target parcel))))

(fn show-score [round]
  (set-text :score (.. "Pakete: " round.score "   Bestleistung: " round.best)))

(fn show-hint [round]
  "Entfernung und Richtung zum Ziel, aus Sicht der Figur."
  (let [walker state.figure
        (x _ z) (position walker)
        dx (- round.target.x x)
        dz (- round.target.z z)
        distance (math.sqrt (+ (* dx dx) (* dz dz)))
        sin-yaw (math.sin walker.yaw)
        cos-yaw (math.cos walker.yaw)
        ahead (- (+ (* dx sin-yaw) (* dz cos-yaw)))
        aside (- (* dx cos-yaw) (* dz sin-yaw))
        direction (if (> ahead (* 2 (math.abs aside))) "voraus"
                      (< ahead (* -2 (math.abs aside))) "hinter dir"
                      (and (> aside 0) (> ahead 0)) "rechts voraus"
                      (> aside 0) "rechts hinten"
                      (> ahead 0) "links voraus"
                      "links hinten")]
    (set-text :hint (.. "Ziel: " (math.floor distance) " m " direction))))

(fn start-round []
  "Beginnt eine Runde in der Stadtmitte."
  (let [round state.round
        walker state.figure]
    (settle state.world 0 0)
    (set-position walker 0 1.2 0)
    (set-velocity walker 0 0 0)
    (set round.phase :playing)
    (set round.score 0)
    (set round.time start-time)
    (set round.seed 7)
    (place-target round)
    (show-score round)
    (show-hint round)
    (show :result false)
    (set-paused false)))

(fn finish-round [round]
  (set round.phase :over)
  (let [record? (> round.score round.best)]
    (when record? (set round.best round.score))
    (play-sound (sound (if record? "assets/sounds/fanfare.wav" "assets/sounds/hit.wav")) 0.8)
    (set-text :result (.. round.score (if (= round.score 1) " Paket" " Pakete") " zugestellt"
                                    (if record? " - Bestleistung!" "")))
    (show :result true)
    (show-score round)
    (set-paused true)
    (open :over)))

(fn deliver [round]
  (set round.score (+ round.score 1))
  (set round.time (math.min most-time (+ round.time bonus-time)))
  (play-sound (sound "assets/sounds/pickup.wav") 0.9)
  (place-target round)
  (show-score round)
  (show-hint round))

(fn play [round dt]
  "Ein Schritt der laufenden Runde."
  (let [walker state.figure]
    (when (pressed? :view)
      (set-view walker (if (= walker.view :first-person) :third-person :first-person)))
    (step walker dt)
    (let [(x _ z) (position walker)
          dx (- round.target.x x)
          dz (- round.target.z z)]
      (stream state.world x z)
      (turn round.target (* 1.5 dt))
      (set round.time (- round.time dt))
      (set-value :time (/ (math.max round.time 0) most-time))
      (set state.ticks (+ state.ticks 1))
      (if (< (+ (* dx dx) (* dz dz)) (* reach reach)) (deliver round)
          (<= round.time 0) (finish-round round)
          (= 0 (% state.ticks 10)) (show-hint round)))))

(fn resume []
  (back)
  (set-paused false))

;; Rückrufe der Menüs nach ihrem Namen (:action); die Tabelle geht in jedem Schritt an step-ui, so gilt nach F5
;; die neue Fassung.
(local callbacks {:again (fn [] (back) (start-round))
                  :resume resume
                  :volume (fn [value] (set-master-volume value))
                  :quit (fn [] (quit))})

(fn build-interface []
  (hud "assets/ui/hud.ui")
  (menu :title {:title "Courier City"
                :items [{:text "Losgehen" :action :again}
                        {:text "Lautstärke" :value 0.8 :action :volume}
                        {:text "Beenden" :action :quit}]})
  (menu :pause {:title "Pause"
                :items [{:text "Weiter" :action :resume :back true}
                        {:text "Lautstärke" :value 0.8 :action :volume}
                        {:text "Neu beginnen" :action :again}
                        {:text "Beenden" :action :quit}]})
  (menu :over {:title "Die Zeit ist um"
               :items [{:text "Noch einmal" :action :again}
                       {:text "Beenden" :action :quit}]}))

(fn adopt [city]
  "Macht die Figur der Welt zur Spielfigur; läuft nach dem Öffnen und nach jedem Neuladen der Datei (F6)."
  (let [before state.figure
        walker (find city "Figur")]
    (when walker
      (set state.figure (figure walker {:view (and before before.view) :yaw (and before before.yaw)
                                        :pitch (and before before.pitch) :run-speed 12})))))

(fn _G.init []
  ;; Himmel, Umgebungslicht, Dunst, Schatten, Leuchten und Belichtung (samt Adaption) stehen in scenes/city.environment.
  (let [(ok why) (engine.set-environment "scenes/city.environment")]
    (when (not ok) (print (.. "Umgebung: " why))))
  (set-dynamic-light true)
  (set-camera-lens 60 0.2 1200)
  (set-master-volume 0.8)
  ;; Escape gehört dem Pausenmenü; beendet wird über die Menüs.
  (set-escape-quits false)
  (set state.ticks 0)
  (set state.world (world "assets/scenes/city.glb" {:cell 60 :radius 4 :on-reload adopt}))
  (adopt state.world)
  (set state.round (Round :title 0 start-time (or (and state.round state.round.best) 0) 7 nil))
  (build-interface)
  (settle state.world 0 0)
  (place-target state.round)
  (show-score state.round)
  ;; Ein Schritt ohne Zeit stellt die Kamera hinter die Figur, bevor das Titelmenü erscheint; sonst fährt sie
  ;; erst mit den ersten Schritten der Runde aus der Figur heraus.
  (set state.figure.reach state.figure.distance)
  (step state.figure 0)
  ;; Die Stadt steht schon; gespielt wird erst nach dem Titelmenü.
  (set-paused true)
  (open :title))

(fn _G.update [dt time]
  (let [round state.round]
    ;; Erst die Oberfläche: Solange ein Menü offen ist, ruht das Spiel; die Taste, die es schließt, sieht es nicht.
    (if (step-ui callbacks) nil
        (pressed? :pause) (do (set-paused true) (open :pause))
        (= round.phase :playing) (play round dt))))

{: start-round : Parcel : Round}
