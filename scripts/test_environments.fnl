;; Drehbuch zu Umgebungen (environments.fnl über engine.set-environment): Eine Datei .environment wird aktiv, eine
;; zweite blendet in einer Sekunde über (Zahlen und Farben gleiten in festen Schritten, Wahrheitswerte wechseln am
;; Anfang), set-environment-value setzt ein Feld, das danach nicht mehr überblendet; ein Spielstand (capture, restore)
;; stellt den Stand her, eine fehlerhafte Datei ändert nichts. Geprüft wird auch, was die Schicht der Engine zuletzt
;; geschickt hat. Die Dateien schreibt das Drehbuch nach build/tmp/environments/. Am Ende steht eine Zeile mit dem
;; Ergebnis.
(local engine (require :engine))
(local environments (require :environments))
(local saves (require :saves))

(local directory "build/tmp/environments")
(local dim (.. directory "/dim.environment"))
(local bright (.. directory "/bright.environment"))
(local broken (.. directory "/broken.environment"))
(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "environments: FEHLER: " text)))))

(fn write [path text]
  (let [handle (assert (io.open path :wb))]
    (handle:write text)
    (handle:close)))

(fn near? [a b] (and a (< (math.abs (- a b)) 0.0001)))

(fn ambient-red [] (let [(red) (engine.environment-value :ambient :color)] red))
(fn sent-red [] (. environments.state.applied :ambient :color 1))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory))
  (write dim "environment 1\nambient color=0.1,0.1,0.1\nsun shadows=true\n")
  (write bright "environment 1\nambient color=0.9,0.5,0.5\nsun shadows=false\nbloom strength=0.3\n")
  (write broken "environment 1\nambient color=rot\n")
  (check "die erste Umgebung wird aktiv" (engine.set-environment dim)))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 1)
    (check "ihr Wert gilt sofort" (near? (ambient-red) 0.1))
    (check "und ist der Engine geschickt" (near? (sent-red) 0.1))
    (check "environment-path nennt die Datei" (= (engine.environment-path) dim))
    (check "die zweite blendet über" (engine.set-environment bright 1)))
  (when (= tick 31)
    (let [red (ambient-red)]
      (check "nach einer halben Sekunde liegt der Wert dazwischen" (and red (> red 0.4) (< red 0.6))))
    (check "die Engine bekommt den Zwischenwert" (near? (sent-red) (ambient-red)))
    (check "Wahrheitswerte wechseln am Anfang" (= false (engine.environment-value :sun :shadows)))
    (check "set-environment-value setzt ein Feld" (engine.set-environment-value :bloom :strength 0.7)))
  (when (= tick 70)
    (check "nach dem Übergang gilt die zweite Datei" (near? (ambient-red) 0.9))
    (check "das gesetzte Feld blendet nicht mehr über" (near? (engine.environment-value :bloom :strength) 0.7))
    (set state.saved (saves.decode (saves.encode (engine.environment-capture) 1)))
    (let [(ok why) (engine.set-environment broken)]
      (check "eine fehlerhafte Datei wird abgelehnt, mit Grund" (and (not ok) (= (type why) :string))))
    (check "und ändert nichts" (and (near? (ambient-red) 0.9) (= (engine.environment-path) bright)))
    (engine.set-environment nil)
    (check "nil stellt die Vorgabe her" (and (near? (ambient-red) 0.25) (= nil (engine.environment-path)))))
  (when (= tick 71)
    (check "restore übernimmt den Spielstand als Schnitt" (environments.restore state.saved))
    (check "mit Wert, gesetztem Feld und Pfad"
           (and (near? (ambient-red) 0.9) (near? (engine.environment-value :bloom :strength) 0.7)
                (= (engine.environment-path) bright)))
    (check "und schickt ihn der Engine" (near? (sent-red) 0.9))
    (print (if (= failed 0) (.. "environments: alle " passed " Prüfungen bestanden")
               (.. "environments: " failed " Fehler")))
    (engine.quit)))
