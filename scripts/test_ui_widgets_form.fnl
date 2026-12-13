;; Drehbuch der Formularfelder: Zahlenfeld (Pfeilknopf, getippter Wert mit Eingabe, Grenze), Regler (Taste),
;; Auswahlfeld (Popup, Pfeil und Eingabe) und Textfeld (Escape stellt den Stand beim Fokussieren wieder her). Eingaben
;; über den Befehlskanal. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local ui (require :ui))
(local theme (require :ui_theme))
(local form (require :ui_widgets_form))
(local popups (require :ui_widgets_popups))

(local state engine.state)
(var passed 0)
(var failed 0)
(var tick 0)
(local seen {:number [] :slider [] :choice [] :field []})

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "ui_widgets_form: FEHLER: " text)))))

(fn last [list] (. list (length list)))

(fn point-at [element]
  (let [(x y w h) (engine.element-rect element)]
    (engine.control-pointer (+ x (/ w 2)) (+ y (/ h 2)))))

(fn key [name down]
  (engine.control-key (engine.input-code :key name) down))

(local callbacks
  {:number-changed (fn [_ value] (table.insert seen.number value))
   :slider-changed (fn [_ value] (table.insert seen.slider value))
   :choice-changed (fn [_ value] (table.insert seen.choice value))
   :field-changed (fn [_ value] (table.insert seen.field value))})

(fn _G.init []
  (set state.fonts (theme.use :dark))
  (let [(root _ routes) (ui.build [:free {:owner :window :units :dp :layer 4 :rect [0 0 1280 720] :style :window}])]
    (form.add-root :main root routes)
    (set state.number (form.number {:parent root :rect [40 40 200 32] :value 1 :min 0 :max 10 :step 1
                                    :on-change "number-changed"}))
    (set state.slider (form.slider {:parent root :rect [40 100 240 24] :value 0.5 :min 0 :max 1 :step 0.1
                                    :on-change "slider-changed"}))
    (set state.choice (form.choice {:parent root :rect [40 150 200 32] :area [1280 720] :value "a"
                                    :items [{:id "a" :label "Alpha"} {:id "b" :label "Beta"} {:id "c" :label "Gamma"}]
                                    :on-change "choice-changed"}))
    (set state.field (form.text-field {:parent root :rect [40 210 240 32] :text "Start" :on-change "field-changed"}))))

(fn type-number [text]
  (engine.set-element-text state.number.field "")
  (engine.type-text text))

(fn _G.update [_dt]
  (set tick (+ tick 1))
  (case tick
    1 (point-at state.number.plus)
    2 (engine.control-button 1 true)
    3 (engine.control-button 1 false)
    5 (do (check "Pfeil erhöht den Wert" (= (last seen.number) 2))
          (engine.focus-element state.number.field))
    7 (do (check "Zahlenfeld hat den Fokus" (= (engine.focused-element) state.number.field))
          (type-number "7"))
    8 (key :return true)
    9 (key :return false)
    11 (do (check "Eingabe übernimmt den getippten Wert" (= (last seen.number) 7))
           (engine.focus-element state.number.field))
    12 (type-number "40")
    13 (key :return true)
    14 (key :return false)
    15 (check "Ein Wert über der Grenze bleibt draußen"
              (and (= state.number.state.value 7) (= (engine.element-text state.number.field) "7")))
    16 (point-at state.slider.thumb)
    17 (engine.control-button 1 true)
    18 (engine.control-button 1 false)
    19 (key :right true)
    20 (key :right false)
    22 (check "Taste rechts schiebt den Regler" (and (last seen.slider) (> (last seen.slider) 0.5)))
    23 (point-at state.choice.root)
    24 (engine.control-button 1 true)
    25 (engine.control-button 1 false)
    27 (do (check "Auswahl öffnet ein Popup" (> (length (popups.all)) 0))
           (key :down true))
    28 (key :down false)
    29 (key :return true)
    30 (key :return false)
    32 (do (check "Pfeil und Eingabe wählen den nächsten Eintrag" (= (last seen.choice) "b"))
           (check "Popup ist zu" (= (length (popups.all)) 0))
           (point-at state.field.field))
    33 (engine.control-button 1 true)
    34 (engine.control-button 1 false)
    35 (engine.type-text "X")
    37 (do (check "Feld nimmt Getipptes" (not= (engine.element-text state.field.field) "Start"))
           (key :escape true))
    38 (key :escape false)
    40 (check "Escape stellt den Stand beim Fokussieren her" (= (engine.element-text state.field.field) "Start"))
    42 (do (engine.control-release)
           (if (= failed 0)
               (print (.. "ui_widgets_form: alle " passed " Prüfungen bestanden"))
               (print (.. "ui_widgets_form: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))
    _ nil)
  (ui.step callbacks))
