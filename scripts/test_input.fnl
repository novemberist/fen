;; Drehbuch für die Eingabe der Skript-API ohne echte Geräte: Tasten und Maustasten über den Befehlskanal
;; (control-key, control-button, control-release), ein Druck aus dem Skript (press-input), dazu last-pressed,
;; input-name und die Namen der Tasten. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))

(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok
      (set passed (+ passed 1))
      (do (set failed (+ failed 1))
          (print (.. "input_check: FEHLER: " text)))))

(fn fails-with [text action]
  (let [(ok message) (pcall action)]
    (and (not ok) (not= (string.find (tostring message) text 1 true) nil))))

(fn _G.init []
  (engine.set-camera 0 0 5 0 0 0))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 1)
    (check "vorher ist nichts gedrückt" (and (not (engine.key-down? :space)) (not (engine.mouse-down? :right))))
    (engine.control-key (engine.input-code :key :space) true)
    (engine.control-button 3 true))
  (when (= tick 2)
    (check "die Taste ist unten" (engine.key-down? :space))
    (check "und im ersten Schritt neu gedrückt" (engine.key-pressed? :space))
    (check "die rechte Maustaste ist unten" (engine.mouse-down? :right))
    (check "und neu gedrückt" (engine.mouse-pressed? :right))
    (let [(kind id) (engine.last-pressed 1)]
      (check "last-pressed nennt zuerst die Taste" (and (= kind :key) (= id :space))))
    (let [(kind id) (engine.last-pressed 2)]
      (check "dann die Maustaste" (and (= kind :mouse) (= id :right)))))
  (when (= tick 3)
    (check "die Taste bleibt unten" (engine.key-down? :space))
    (check "ist aber nicht mehr neu" (not (engine.key-pressed? :space)))
    (check "in diesem Schritt kam nichts Neues" (= nil (engine.last-pressed 1)))
    (engine.control-release))
  (when (= tick 4)
    (check "nach control-release ist die Taste oben" (not (engine.key-down? :space)))
    (check "und die Maustaste" (not (engine.mouse-down? :right)))
    (engine.press-input :key :return))
  (when (= tick 5)
    (check "press-input drückt einen Schritt lang" (engine.key-pressed? :return))
    (let [(kind id) (engine.last-pressed 1)]
      (check "last-pressed nennt den Druck aus dem Skript" (and (= kind :key) (= id :return)))))
  (when (= tick 6)
    (check "danach ist er vorbei" (not (engine.key-down? :return)))
    (check "Name einer Taste" (= (engine.input-name :key :space) "space"))
    (check "Name einer Maustaste" (= (engine.input-name :mouse :left) "mouse-left"))
    (check "Name einer Achse mit Richtung" (= (engine.input-name :pad-axis :left-x -1) "pad-left-x-"))
    (check "ein unbekannter Tastenname ist ein Fehler" (fails-with "unbekannte" #(engine.key-down? :keine-taste)))
    (check "eine unbekannte Maustaste ist ein Fehler" (fails-with "Maustaste" #(engine.mouse-down? :daumen)))
    (print (if (= failed 0)
               (.. "input_check: alle " passed " Prüfungen bestanden")
               (.. "input_check: " failed " Fehler")))
    (engine.quit)))
