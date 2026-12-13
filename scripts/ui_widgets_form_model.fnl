;; Reine Rechnung der Formulare. Regleranteil, Ziehen mit Wert, XY-Fläche, Kurvenpunkte, Farbumrechnung
;; (linear ↔ Hex/HSV) und das Rollen der Marke ins Bild. Ohne Engine.
;;
;;   (model.fraction [x y w h] 30 3 :x)                 → 0.3   (Anteil im Rechteck, geklemmt)
;;   (model.slider-value 0.5 0 10 0.25)                 → 5
;;   (model.xy-value [x y w h] 60 40)                   → 0.6, 0.6 (x nach rechts, y nach oben)
;;   (model.reveal-offset 0 220 100 400 24 430 400)     → 36 (Marke unten sichtbar machen)
;;
;; Farben sind linear (vier Zahlen 0 bis 1, wie ui :color); Hex ist sRGB, wie color_math.fnl es führt.
(local color-math (require :color_math))
(local drag (require :ui_widgets_drag))

(fn clamp [value low high]
  (math.max low (math.min high value)))

(fn clamp-unit [value]
  (clamp value 0 1))

(fn quantize [value step low high]
  "Rastet value auf ein Raster step (0: nicht), geklemmt auf low bis high."
  (let [snapped (if (and step (> step 0)) (* step (math.floor (+ 0.5 (/ value step)))) value)]
    (clamp snapped low high)))

(fn fraction [rect x axis]
  "Anteil 0 bis 1 eines Punkts im Rechteck [x y w h] entlang :x (Vorgabe) oder :y (nach oben größer)."
  (let [(rx ry rw rh) (table.unpack rect)
        extent (if (= axis :y) rh rw)
        offset (if (= axis :y) (- (+ ry rh) x) (- x rx))]
    (clamp-unit (if (> extent 0) (/ offset extent) 0))))

(fn position [rect value axis]
  "Umkehrung von fraction: Punkt in Einheiten im Rechteck."
  (let [(rx ry rw rh) (table.unpack rect)]
    (if (= axis :y)
        (+ ry (- rh (* rh (clamp-unit value))))
        (+ rx (* rw (clamp-unit value))))))

(fn slider-value [fraction-value low high step]
  "Wert eines Regleranteils; gerastet und geklemmt."
  (quantize (+ low (* (- high low) (clamp-unit fraction-value))) step low high))

(fn slider-fraction [value low high]
  (if (= high low) 0 (clamp-unit (/ (- value low) (- high low)))))

(fn number-drag [value dx options modifiers]
  "Ziehen am Zahlenfeld: ui_widgets_drag.step mit dem Schritt als Maß; :scale bestimmt den Wert je Bildpunkt."
  (drag.step value dx 0 (or options {}) (or modifiers {})))

(fn knob-arc [value low high center]
  "Anteile des Bogens eines Drehreglers. Liefert von, bis und den Anteil des Werts (alle 0 bis 1); der Bogen
  läuft vom Minimum (center nil) oder von center bis zum Wert, bei einem Wert unter center rückwärts."
  (let [f (slider-fraction value low high)
        origin (if (= center nil) 0 (slider-fraction center low high))]
    (values (math.min f origin) (math.max f origin) f)))

(fn knob-drag [raw dy range pixels factor low high]
  "Neuer Rohwert nach einem Ziehschritt dy (Bildpunkte, nach unten positiv): nach oben mehr, über pixels Bildpunkte läuft
  der ganze Bereich range, factor ist fein (0,1) oder grob (10); geklemmt auf low bis high."
  (clamp (+ raw (* (- dy) (/ range pixels) factor)) low high))

(fn xy-value [rect x y]
  "(values x y) eines Punkts in der Fläche: x nach rechts, y nach oben, beide 0 bis 1."
  (values (fraction rect x :x) (fraction rect y :y)))

(fn reveal-offset [offset caret-top caret-height view-top view-height inset maximum]
  "Neuer Bildlauf, damit die Marke im sichtbaren Bereich [view-top, view-top + view-height] liegt. caret-top rechnet
  den Bildlauf schon ein. Liefert den auf 0 bis maximum geklemmten Versatz."
  (let [pad (or inset 0)
        top (+ view-top pad)
        bottom (- (+ view-top view-height) pad)
        wanted (if (< caret-top top)
                    (- offset (- top caret-top))
                    (> (+ caret-top caret-height) bottom)
                    (+ offset (- (+ caret-top caret-height) bottom))
                    offset)]
    (clamp wanted 0 (math.max 0 (or maximum wanted)))))

(fn srgb-channel [c]
  (let [value (clamp c 0 1)]
    (if (<= value 0.0031308) (* 12.92 value) (- (* 1.055 (^ value (/ 1 2.4))) 0.055))))

(fn linear-channel [c]
  (let [value (clamp c 0 1)]
    (if (<= value 0.04045) (/ value 12.92) (^ (/ (+ value 0.055) 1.055) 2.4))))

(fn bytes-of [color]
  "(values r g b a) als ganze Zahlen 0 bis 255 aus einer linearen Farbe."
  (let [byte (fn [c] (math.floor (+ 0.5 (* 255 (srgb-channel c)))))]
    (values (byte (. color 1)) (byte (. color 2)) (byte (. color 3))
            (math.floor (+ 0.5 (* 255 (clamp-unit (or (. color 4) 1))))))))

(fn linear-from-bytes [red green blue alpha]
  "(values r g b a) linear aus ganzen Zahlen 0 bis 255."
  (values (linear-channel (/ red 255)) (linear-channel (/ green 255)) (linear-channel (/ blue 255))
          (/ (or alpha 255) 255)))

(fn hex-of [color]
  "Hex-Schreibweise \"RRGGBB\" (sRGB) einer linearen Farbe."
  (let [(r g b _) (bytes-of color)]
    (string.format "%02X%02X%02X" r g b)))

(fn color-of-hex [text alpha]
  "Lineare Farbe [r g b a] aus \"RRGGBB\" oder \"#RGB\"; nil, wenn der Text keine Farbe ist."
  (let [number (color-math.parse-hex (or text ""))]
    (when number
      (let [(r g b) (color-math.rgb-components number)]
        [(linear-channel r) (linear-channel g) (linear-channel b) (or alpha 1)]))))

(fn hsv-of [color]
  "(values h s v) einer linearen Farbe; über sRGB wie der Farbwähler."
  (let [(r g b _) (bytes-of color)]
    (color-math.rgb-to-hsv (/ r 255) (/ g 255) (/ b 255))))

(fn color-of-hsv [h s v alpha]
  "Lineare Farbe aus h, s, v (0 bis 1)."
  (let [(r g b) (color-math.hsv-components h s v)]
    [(linear-channel r) (linear-channel g) (linear-channel b) (or alpha 1)]))

(fn color-text [color]
  "Text des Farbfelds: Hex mit führendem Doppelkreuz."
  (.. "#" (hex-of color)))

;; --- Kurve ---

(fn curve-position [rect point]
  "(values x y) eines Kurvenpunkts (x und y 0 bis 1) im Rechteck."
  (let [(rx ry rw rh) (table.unpack rect)]
    (values (+ rx (* rw (clamp-unit point.x)))
            (+ ry (* rh (- 1 (clamp-unit point.y)))))))

(fn curve-coordinates [rect x y]
  "(values x y) 0 bis 1 zu einem Punkt im Rechteck."
  (values (fraction rect x :x) (fraction rect y :y)))

(fn curve-nearest [points rect x y tolerance]
  "Nummer des nächsten Punkts im Abstand tolerance (Einheiten) oder 0."
  (var found 0)
  (var nearest (* (or tolerance 8) (or tolerance 8)))
  (each [index point (ipairs (or points []))]
    (let [(px py) (curve-position rect point)
          dx (- x px)
          dy (- y py)
          distance (+ (* dx dx) (* dy dy))]
      (when (< distance nearest)
        (set nearest distance)
        (set found index))))
  found)

(fn polyline [rect points samples mode sampler]
  "Punkte einer Kurve als Folge [x y x y …] für die Zeichnung. mode :line verbindet die Punkte; sampler liefert den
  Wert an einer Zeit (für :curves und :steps)."
  (let [(rx ry rw rh) (table.unpack rect)
        positions []]
    (each [_ point (ipairs (or points []))]
      (table.insert positions (+ rx (* rw (clamp-unit point.x))))
      (table.insert positions (+ ry (* rh (- 1 (clamp-unit point.y))))))
    (when (and (= mode :line) (> (length positions) 3))
      ;; Nur die Stützpunkte; die Zeichnung verbindet sie mit Strecken.
      positions)
    (if (= mode :line)
        positions
        (let [count (math.max 2 (or samples 32))
              result []]
          (for [index 0 count]
            (let [fraction (/ index count)
                  value (sampler fraction)]
              (table.insert result (+ rx (* rw fraction)))
              (table.insert result (+ ry (* rh (- 1 (clamp-unit value)))))))
          result))))

{: clamp : clamp-unit : quantize : fraction : position : slider-value : slider-fraction : number-drag : knob-arc : knob-drag
 : xy-value : reveal-offset
 : srgb-channel : linear-channel : bytes-of : linear-from-bytes : hex-of : color-of-hex : hsv-of : color-of-hsv
 : color-text
 : curve-position : curve-coordinates : curve-nearest : polyline}
