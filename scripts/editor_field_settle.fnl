;; Getipptes im fokussierten Feld vor dem Schließen übernehmen: Beenden und jedes Schließen eines Reiters gehen durch
;; `after`. Trägt das Feld Getipptes, verliert es erst den Fokus (es übernimmt einen gültigen Wert wie bei einem Klick
;; daneben); die Handlung folgt zwei Schritte später. Sonst läuft sie sofort. Ein Neuladen dazwischen verwirft sie.
;;
;;   (settle.install (fn [] (typed-field?)))   ; beim Laden: ob das fokussierte Feld Getipptes trägt
;;   (settle.after (fn [] (close-it)))         ; true, wenn die Handlung sofort lief (liefert ihr Ergebnis als zweites)
;;   (settle.step)                             ; je Schritt
(local engine (require :engine))

;; So viele Schritte braucht ein verlassenes Feld höchstens, bis sein Wert im Dokument steht.
(local STEPS 2)
(var typed? (fn [] false))
(var left 0)
(var waiting [])

(fn install [probe] (set typed? probe))

(fn after [action]
  (if (> left 0) (do (table.insert waiting action) false)
      (typed?) (do (engine.release-focus)
                   (set left STEPS)
                   (table.insert waiting action)
                   false)
      (values true (action))))

(fn step []
  (when (> left 0)
    (set left (- left 1))
    (when (= left 0)
      (let [actions waiting]
        (set waiting [])
        (each [_ action (ipairs actions)] (action))))))

{: install : after : step}
