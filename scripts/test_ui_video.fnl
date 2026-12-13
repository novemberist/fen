;; Drehbuch zu Video in der Oberfläche: ui.build legt einen Kasten mit :video an (assets/videos/test.avi), play-video
;; lässt es laufen, die Zeit des Videos schreitet mit den Schritten fort, pause-video hält es an. Die Gruppe macht im
;; Schritt 20 ein Bild und prüft, dass der Kasten Videobild zeigt und nicht seine Farbe. Zuletzt schließt remove-video
;; das Video; der Kasten bleibt und zeigt danach seine Farbe (Bild am Ende). Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local ui (require :ui))

(var passed 0)
(var failed 0)
(local state {})

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "ui_video: FEHLER: " text)))))

(fn _G.init []
  (set state.video (engine.video "assets/videos/test.avi"))
  (check "das Video öffnet" (not= state.video nil))
  (let [(w h) (engine.video-size state.video)]
    (check "das Video hat ein Bild" (and (> w 0) (> h 0))))
  (let [(root ids) (ui.build [:free {:owner :world :layer 2 :rect [0 0 1280 720]}
                              [:box {:id :film :rect [10 10 320 240] :color [1 0 0 1] :video state.video}]])]
    (set state.root root)
    (set state.box (. ids :film)))
  (check "der Kasten steht" (engine.element? state.box))
  (check "ohne play-video steht es still" (not (engine.video-playing? state.video)))
  (engine.play-video state.video false))

(local script
  {10 (fn []
        (check "es läuft" (engine.video-playing? state.video))
        (set state.time (engine.video-time state.video))
        (check "seine Zeit schreitet fort" (> state.time 0)))
   20 (fn []
        (engine.pause-video state.video)
        (check "pause-video hält es an" (not (engine.video-playing? state.video)))
        (set state.paused (engine.video-time state.video)))
   24 (fn []
        (check "angehalten bleibt die Zeit stehen"
               (= (engine.video-time state.video) state.paused))
        (engine.remove-video state.video))
   28 (fn []
        (check "nach dem Schließen ist das Video weg, der Kasten bleibt"
               (and (= (engine.video-duration state.video) 0) (engine.element? state.box)))
        (print (if (= failed 0)
                   (.. "ui_video: alle " passed " Prüfungen bestanden")
                   (.. "ui_video: " failed " von " (+ passed failed) " Prüfungen gescheitert"))))})

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (let [action (. script tick)]
    (when action (action))))
