;; Drehbuch zu Anzeigen und Menüs im Spiel (ui_game.fnl): eine Anzeige aus assets/ui/hud.ui über die ganze Fläche,
;; set-text, set-value und show nach #name; ein Spielmenü als Liste (Knopf, Regler, Schalter, Auswahl, Text) mit
;; Tastatur, Gamepad und Maus, Stapel aus open und back, Escape löst den Eintrag mit :back aus, die Eingabe des Spiels
;; ruht, solange ein Menü offen ist, und der Fang der Maus kommt zurück; zuletzt ordnet die Anzeige sich bei 4:3 neu an.
;; Die Gruppe macht im Schritt 20 ein Bild (Menü über der Anzeige). Eine vorgetäuschte Eingabe ist zwei Schritte später
;; ausgewertet (sie wirkt im nächsten Schritt, ui.step läuft in update). Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local game-ui (require :ui_game))
(local actions (require :actions))

(var passed 0)
(var failed 0)
(local state {:calls [] :reopened 0})

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "ui_game: FEHLER: " text)))))

(fn note [name value extra] (table.insert state.calls [name value extra]))
(fn last-call [] (. state.calls (length state.calls)))
(fn record [name] (. engine.state.ui-game-menus.menus name))
(fn selected [name] (. (record name) :selected))
(fn item [name index] (. (record name) :items index))
(fn hud-id [name] (. engine.state.ui-game.ids name))
(fn near [a b] (and a (< (math.abs (- a b)) 0.51)))

(local callbacks {:start (fn [] (note :start))
                  :volume (fn [value] (note :volume value))
                  :shadows (fn [on] (note :shadows on))
                  :quality (fn [index name] (note :quality index name))
                  :options (fn [] (game-ui.open :options))
                  :resume (fn [] (note :resume) (game-ui.back))})

(fn _G.init []
  (actions.bind :pause [:key :escape] [:pad :start])
  (game-ui.hud "assets/ui/hud.ui")
  (game-ui.menu :main {:title "Hauptmenü"
                       :items [{:text "Starten" :action :start}
                               {:text "Lautstärke" :value 0.5 :action :volume}
                               {:text "Schatten" :checked true :action :shadows}
                               {:text "Qualität" :choices ["niedrig" "mittel" "hoch"] :choice 2 :action :quality}
                               {:text "Optionen" :action :options}
                               {:text "Fassung 1.0"}
                               {:text "Weiter" :action :resume :back true}]})
  (game-ui.menu :options {:title "Optionen" :items [{:text "Zurück ohne Eintrag" :action :start}]})
  (game-ui.set-text :score "Punkte: 7")
  (game-ui.set-value :health 0.5)
  (check "zu Beginn ist kein Menü offen" (not (game-ui.open?)))
  (check "die Anzeige füllt die Fläche"
         (let [(x y w h) (engine.element-rect (. engine.state.ui-game :huds 1 :root))]
           (and (= x 0) (= y 0) (= w 1280) (= h 720))))
  (engine.capture-mouse true)
  (game-ui.open :main)
  (check "das Menü ist offen" (and (game-ui.open? :main) (not (game-ui.open? :options))))
  (check "offen ist die Maus frei" (not (engine.mouse-captured?)))
  (check "der erste wählbare Eintrag ist gewählt" (= (selected :main) 1)))

;; Je Schritt: was zu prüfen ist, und welche Eingabe danach kommt.
(local script
  {2 (fn []
       (let [(x _ w h) (engine.element-rect (hud-id :score))]
         (check "Text oben links mit Abstand 24" (and (near x 24) (> w 50) (near h 26))))
       (let [(x y w) (engine.element-rect (hud-id :health))]
         (check "Balken oben rechts mit Abstand 24" (and (near (+ x w) (- 1280 24)) (near y 24) (near w 200))))
       (let [(_ _ fw) (engine.element-rect (hud-id :health.fill))]
         (check "halber Balken: Füllung halb so breit wie innen" (near fw 98)))
       (let [(_ y _ h) (engine.element-rect (hud-id :hint))]
         (check "Hinweis unten mit Abstand 28" (near (+ y h) (- 720 28))))
       (check "verborgener Text bleibt verborgen" (engine.element-hidden? (hud-id :result)))
       (engine.press-input :key :down))
   4 (fn []
       (check "Pfeil runter wählt den Regler" (= (selected :main) 2))
       (engine.press-input :key :right))
   6 (fn []
       (check "rechts stellt den Regler um einen Schritt" (near (* 10 (. (item :main 2) :value)) 6))
       (check "der Rückruf bekommt den Wert" (let [[name value] (last-call)] (and (= name :volume) (near (* 10 value) 6))))
       (engine.press-input :pad :dpad-down))
   8 (fn []
       (check "Steuerkreuz runter wählt den Schalter" (= (selected :main) 3))
       (engine.press-input :pad :south))
   10 (fn []
        (check "Süd schaltet um" (let [[name on] (last-call)] (and (= name :shadows) (= on false))))
        (engine.press-input :key :s))
   12 (fn []
        (check "S wählt die Auswahl" (= (selected :main) 4))
        (engine.press-input :key :right))
   14 (fn []
        (check "rechts wählt den nächsten Namen"
               (let [[name index text] (last-call)] (and (= name :quality) (= index 3) (= text "hoch"))))
        (engine.press-input :key :up))
   22 (fn []
        (engine.press-input :key :escape))
   24 (fn []
        (check "Escape löst den Eintrag mit :back aus" (let [[name] (last-call)] (= name :resume)))
        (check "das Menü ist zu" (not (game-ui.open?)))
        (check "im Schritt des Schließens sieht das Spiel Escape nicht" (= state.reopened 0))
        (check "der Fang der Maus ist zurück" (engine.mouse-captured?))
        (engine.press-input :key :escape))
   26 (fn []
        (check "ohne Menü öffnet Escape die Pause" (and (= state.reopened 1) (game-ui.open? :main)))
        (check "die Wahl von vorher bleibt" (= (selected :main) 3))
        (game-ui.open :options)
        (check "ein Untermenü liegt darüber, das darunter ist verborgen"
               (and (game-ui.open? :options) (engine.element-hidden? (. (record :main) :root))))
        (engine.press-input :pad :east))
   28 (fn []
        (check "Ost schließt das Untermenü" (and (not (game-ui.open? :options)) (game-ui.open? :main)))
        (let [(x y w h) (engine.element-rect (. (record :main) :rows 1))]
          (engine.control-pointer (+ x (* 0.25 w)) (+ y (* 0.5 h)))))
   30 (fn []
        (check "die Maus wählt beim Überfahren" (= (selected :main) 1))
        (engine.control-button 1 true))
   31 (fn [] (engine.control-button 1 false))
   33 (fn []
        (check "ein Klick löst aus" (let [[name] (last-call)] (= name :start)))
        (engine.control-release)
        (game-ui.close :main)
        (check "close schließt" (not (game-ui.open?)))
        (game-ui.set-value :health 0.25)
        (game-ui.show :result true)
        (engine.set-window-size 960 720))
   36 (fn []
        (check "bei 4:3 füllt die Wurzel die neue Fläche"
               (let [(_ _ w h) (engine.element-rect (. engine.state.ui-game :huds 1 :root))] (and (near w 960) (near h 720))))
        (let [(x _ w) (engine.element-rect (hud-id :health))]
          (check "der Balken bleibt am rechten Rand" (near (+ x w) (- 960 24))))
        (let [(_ _ fw) (engine.element-rect (hud-id :health.fill))]
          (check "ein Viertel Balken" (near fw 49)))
        (let [(x _ w) (engine.element-rect (hud-id :center))]
          (check "die Mitte bleibt in der Mitte" (near (+ x (* 0.5 w)) 480)))
        (check "der verborgene Text ist zu sehen" (not (engine.element-hidden? (hud-id :result))))
        (print (if (= failed 0)
                   (.. "ui_game: alle " passed " Prüfungen bestanden")
                   (.. "ui_game: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))})

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  ;; Wie ein Spiel: erst die Oberfläche, dann die Pausetaste.
  (if (game-ui.step-ui callbacks) nil
      (actions.pressed? :pause) (do (set state.reopened (+ state.reopened 1))
                                    (game-ui.open :main)))
  (let [action (. script tick)]
    (when action (action))))
