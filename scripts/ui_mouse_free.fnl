;; Maus frei für Oberflächen der Spiele: Das Spielmenü (ui_widgets_game_menu) und andere Anzeigen brauchen die Maus
;; frei, solange sie stehen. Jede meldet sich hier an und ab; frei wird die Maus mit der ersten Anmeldung (gemerkt, ob
;; sie gefangen war), gefangen wird sie wieder erst, wenn keine mehr steht, und nur, wenn sie es vor der ersten war. So
;; entscheidet, wer die Maus zuletzt braucht, und nach allen ist sie wie vorher, gleich in welcher Reihenfolge die
;; Anzeigen beginnen und enden.
;;
;;   (local mouse-free (require :ui_mouse_free))
;;   (mouse-free.hold :game-menu)       ; Maus frei (mehrfach mit demselben Namen: wirkt einmal)
;;   (mouse-free.release :game-menu)    ; letzte Abmeldung: gefangen, wenn sie es vorher war
;;
;; Zustand in _G (F5-fest). Fängt das Spiel die Maus selbst, während jemand angemeldet ist, bleibt sie gefangen, bis
;; sich jemand Neues anmeldet (das gibt sie wieder frei); die letzte Abmeldung stellt den Stand vor der ersten her.
(local engine (require :engine))

(local S (or (rawget _G :__engine-mouse-free)
             (let [fresh {:holders {} :count 0 :captured false}]
               (rawset _G :__engine-mouse-free fresh)
               fresh)))

(fn hold [who]
  "Meldet who an: die Maus ist frei, solange eine Anmeldung steht."
  (when (not (. S.holders who))
    ;; Gemerkt wird nur vor der ersten Anmeldung; frei wird die Maus bei jeder neuen (hat das Spiel sie bei stehender
    ;; Anzeige wieder gefangen, gibt das Spielmenü sie beim Öffnen frei).
    (when (= S.count 0) (set S.captured (engine.mouse-captured?)))
    (engine.capture-mouse false)
    (tset S.holders who true)
    (set S.count (+ S.count 1))))

(fn release [who]
  "Meldet who ab; mit der letzten Abmeldung wird die Maus gefangen, wenn sie es vor der ersten Anmeldung war."
  (when (. S.holders who)
    (tset S.holders who nil)
    (set S.count (- S.count 1))
    (when (= S.count 0)
      (when S.captured (engine.capture-mouse true))
      (set S.captured false))))

(fn held? [who]
  "Ob who angemeldet ist (ohne Angabe: ob irgendwer)."
  (if (= who nil) (> S.count 0) (= true (. S.holders who))))

{: hold : release : held?}
