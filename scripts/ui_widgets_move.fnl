;; Gemeinsame Rechnung für das Verschieben schwebender Flächen — das Fenster und das Popup der
;; Befehlspalette ziehen an derselben Stelle. Reine Rechnung ohne Engine; Pixel-Deltas eines Schritts kommen als
;; Zahlen herein, der Aufrufer rechnet sie mit seiner Einheit (dp: durch `engine.ui-scale` geteilt) um.
;;
;;   (move.step x y dx dy fläche-breite fläche-höhe breite höhe rand)   → neuer Ort, an die Fläche geklemmt
;;   (move.place x y breite höhe fläche-breite fläche-höhe rand)         → Ort, an die Fläche geklemmt
;;
;; rand ist eine Zahl (rundum) oder [oben rechts unten links]: Ein schwebendes Fenster bleibt unter der eigenen
;; Leiste des Hauptfensters und im erreichbaren Bereich, wie in Godot und Unity.
;; Ein Ort außerhalb wird hereingezogen; ist die Fläche kleiner als die schwebende Fläche, bleibt sie oben/links
;; stehen und ragt hinaus (der Aufrufer schneidet ab).
(local DEFAULT-MARGIN 0)

(fn clamp [value low high]
  (math.min (math.max value low) high))

(fn edges [margin]
  "Rand als oben, rechts, unten, links; eine Zahl gilt rundum."
  (if (= (type margin) :table)
      (values (or (. margin 1) 0) (or (. margin 2) 0) (or (. margin 3) 0) (or (. margin 4) 0))
      (let [value (or margin DEFAULT-MARGIN)]
        (values value value value value))))

(fn axis [value size limit low high]
  "Ort auf einer Achse: [value, value+size] liegt mit den Rändern low und high in [0, limit]."
  (let [low (or low 0)
        high (- limit size (or high 0))]
    (if (< high low)
        (math.max 0 low)
        (clamp value low high))))

(fn place [x y width height area-width area-height margin]
  (let [(top right bottom left) (edges margin)]
    (values (axis x width area-width left right)
            (axis y height area-height top bottom))))

(fn step [x y dx dy width height area-width area-height margin]
  "Ort nach einem Ziehschritt: Deltas addieren (wie die Fenster; `dx`/`dy` gelten je Ereignis), dann klemmen."
  (place (+ x (or dx 0)) (+ y (or dy 0)) width height area-width area-height margin))

{:clamp clamp :axis axis :edges edges :place place :step step}
