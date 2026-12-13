;; Drehbuch zu Untertiteln (sequences.fnl über ui_caption.fnl): eine Abfolge aus drei Schritten (langer Text mit
;; Sprecher, Pause ohne Text, Text nach Zeit) zeigt je Schritt Text und Umbruch am unteren Rand, schaltet nach der Zeit
;; weiter, advance beendet sie, skip bricht eine zweite ab. Danach ein Schritt an eigenem Ort mit Fläche und Rand,
;; ein Schritt ohne die Fläche der Abfolge und einer unten mit Fläche; zuletzt ein on-done, das die Welt leert und
;; sofort eine neue Abfolge startet.
;; Die Gruppe macht im Schritt 40 ein Bild (Untertitel mit Fläche oben links). Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local {: sequence : step-sequences : playing? : advance : skip} (require :sequences))
(local ui (require :ui))

(var passed 0)
(var failed 0)
(local state {})

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "sequences: FEHLER: " text)))))

(fn steps []
  [{:speaker "Zentrale" :text "Die Brücke wird um Mitternacht gesprengt, haltet euch bis dahin bedeckt." :seconds 0.3
    :on-start (fn [] (set state.started (+ 1 (or state.started 0))))}
   {:seconds 0.2}
   {:text "Viel Glück." :seconds 10}])

(fn _G.init []
  (set state.first (sequence (steps) {:width 400 :size 20 :on-done (fn [skipped] (set state.first-done [skipped]))}))
  (let [it state.first]
    (check "die Abfolge läuft und zeigt den ersten Text mit Sprecher"
           (and (playing? it) (= it.at 1) it.caption.visible (= state.started 1)
                (= (it.caption.text:sub 1 10) "Zentrale: ")))
    (check "der lange Text ist umbrochen wie im Layout"
           (and (> it.caption.lines 2) (= it.caption.lines (length (ui.wrap it.caption.text 20 400)))))))

(local script
  {2 (fn []
       ;; Ohne Fläche steht der Text unten mittig, 70 über dem Rand, so breit wie der Umbruch.
       (let [(x y width height) (engine.element-rect state.first.caption.label)]
         (check "der Untertitel steht unten mittig am Rand"
                (and (= x (* 0.5 (- (engine.ui-width) 400))) (= width 400)
                     (= (+ y height) (- (engine.ui-height) 70)) (>= height (* 3 20))))))
   25 (fn []
        (check "nach seiner Zeit folgt die Pause ohne Text, ausgeblendet"
               (and (= state.first.at 2) (not state.first.caption.visible))))
   35 (fn []
        (check "danach der dritte Schritt, wieder sichtbar in einer Zeile"
               (and (= state.first.at 3) state.first.caption.visible (= state.first.caption.text "Viel Glück.")
                    (= state.first.caption.lines 1)))
        (advance state.first)
        (check "weiter über den letzten Schritt hinaus beendet sie, nicht übersprungen"
               (and (not (playing? state.first)) state.first-done (= (. state.first-done 1) false)
                    (not state.first.caption.visible)))
        (set state.second (sequence (steps) {:width 400 :size 20
                                             :on-done (fn [skipped] (set state.second-done [skipped]))}))
        (check "eine zweite Abfolge teilt sich die Anzeige der ersten" (= state.second.caption state.first.caption))
        (skip state.second)
        (check "überspringen beendet sofort" (and (not (playing? state.second)) (= (. state.second-done 1) true)))
        (set state.third
             (sequence [{:speaker "Funk" :text "Gruppe zwei ist an der Brücke, wir warten auf euer Zeichen."
                         :seconds 0.2 :anchor :top-left :x 40 :y 30 :width 300 :size 22 :panel [0.3 0.05 0.05 0.8]
                         :padding 6}
                        {:text "Ende." :seconds 10 :panel false}]
                       {:width 400 :size 20 :panel [0 0 0 0.6] :padding 12}))
        (let [caption state.third.caption]
          (check "ein Schritt mit eigenen Angaben hat eine eigene Anzeige an seinem Ort, mit Fläche"
                 (and (not= caption state.third.home) (= caption.anchor :top-left) caption.back (= caption.padding 6)
                      caption.visible))
          (set state.own caption)))
   37 (fn []
        ;; Der Text steht, wo er ohne Fläche stünde; die Fläche ragt um den Rand darüber hinaus.
        (let [(x y width) (engine.element-rect state.own.label)
              (bx by bwidth) (engine.element-rect state.own.back)]
          (check "Text an seinem Ort, die Fläche um den Rand größer"
                 (and (= x 40) (= y 30) (= width 300) (= bx 34) (= by 24) (= bwidth 312)))))
   55 (fn []
        (check "panel false nimmt dem Schritt die Fläche, die eigene Anzeige ist aus"
               (and (= state.third.at 2) (= state.third.caption state.first.caption) (= state.third.caption.back nil)
                    state.third.caption.visible (not state.own.visible)))
        ;; Unten mit Fläche: Der Text steht wie ohne sie 70 über dem Rand, die Fläche ragt nach unten darüber hinaus.
        (skip state.third)
        (set state.fourth (sequence [{:text "Unten mit Fläche." :seconds 10 :anchor :bottom :width 300 :size 22
                                      :panel [0 0 0 0.6] :padding 8}]
                                    {:width 400 :size 20}))
        (set state.low state.fourth.caption))
   57 (fn []
        (let [(x y width height) (engine.element-rect state.low.label)
              (bx by bwidth bheight) (engine.element-rect state.low.back)]
          (check "unterer Untertitel mit Fläche: Text mittig 70 über dem Rand, die Fläche um den Rand größer"
                 (and state.low.back (= x (* 0.5 (- (engine.ui-width) 300))) (= width 300)
                      (= (+ y height) (- (engine.ui-height) 70)) (= bx (- x 8)) (= by (- y 8))
                      (= bwidth (+ width 16)) (= bheight (+ height 16)))))
        (skip state.fourth)
        ;; Das on-done der einzigen laufenden Abfolge leert die Welt und startet sofort eine neue; diese muss weiter
        ;; laufen und im nächsten Durchgang weitergeschaltet werden.
        (skip state.third)
        (set state.ending
             (sequence [{:text "Alt." :seconds 0}]
                       {:on-done (fn [_]
                                   (engine.clear-world)
                                   (set state.reborn (sequence [{:text "Neu." :seconds 0}] {})))}))
        (step-sequences 0)
        (check "die im on-done gestartete Abfolge läuft" (and state.reborn (playing? state.reborn)))
        (step-sequences 0)
        (check "sie wird im nächsten Durchgang weitergeschaltet"
               (and state.reborn (not (playing? state.reborn)) (= state.reborn.at 2)))
        (print (if (= failed 0)
                   (.. "sequences: alle " passed " Prüfungen bestanden")
                   (.. "sequences: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))})

(var tick 0)
(fn _G.update [dt]
  (set tick (+ tick 1))
  (step-sequences dt)
  (let [action (. script tick)]
    (when action (action))))
