;; Lage eines Popups an seinem Anker, geklemmt an die Fläche der Wurzel. Reine Rechnung ohne Engine: Der Anker
;; kommt als sichtbares Rechteck herein (element-rect liefert den Bildlauf mit), die Fläche als Maße der Wurzel.
;;
;;   (place.at [x y w h] [width height] area-width area-height {:gap 4 :margin 8 :side :auto})
;;     → x, y, Seite (:below, :above oder :clamped)
;;
;; Bevorzugt steht das Popup unter dem Anker, sonst darüber, sonst geklemmt an den Rand. Waagerecht richtet es sich am
;; Anker aus (:align :left Vorgabe, :right für Menüs am rechten Rand) und wird an der Fläche geklemmt.
(local DEFAULT-GAP 4)
(local DEFAULT-MARGIN 8)

(fn clamp-value [start size limit margin]
  "Verschiebt start so, dass [start, start+size] mit dem Rand margin in [0, limit] liegt."
  (let [low margin
        high (- limit size margin)]
    (if (< high low)
        ;; Kleiner als die Fläche: oben/links festhalten, der Rest ragt hinaus (der Aufrufer schneidet ab).
        (math.max 0 low)
        (math.min (math.max start low) high))))

(fn clamp [x y width height area-width area-height margin]
  "Klemmt das Rechteck an die Fläche; liefert x, y."
  (values (clamp-value x width area-width margin)
          (clamp-value y height area-height margin)))

(fn at [anchor size area-width area-height options]
  "Lage des Popups der Maße size an anchor [x y w h] in der Fläche area-width × area-height.
  options: :gap (Abstand zum Anker), :margin (Rand der Fläche), :side (:auto, :below, :above), :align (:left, :right)."
  (let [opts (or options {})
        gap (or opts.gap DEFAULT-GAP)
        margin (or opts.margin DEFAULT-MARGIN)
        (ax ay aw ah) (values (. anchor 1) (. anchor 2) (. anchor 3) (. anchor 4))
        width (. size 1)
        height (. size 2)
        below (+ ay ah gap)
        above (- ay height gap)
        side (if (= opts.side :below)
                 :below
                 (if (= opts.side :above)
                     :above
                     (if (<= (+ below height) (- area-height margin))
                         :below
                         (if (>= above margin) :above :clamped))))
        wanted-y (if (= side :above) above below)
        wanted-x (if (= opts.align :right) (- (+ ax aw) width) ax)
        (x y) (clamp wanted-x wanted-y width height area-width area-height margin)]
    (values x y side)))

{:at at :clamp clamp :clamp-value clamp-value :DEFAULT-GAP DEFAULT-GAP :DEFAULT-MARGIN DEFAULT-MARGIN}
