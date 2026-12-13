;; Ziehen mit Wert für Regler, Zahlenfeld, Teiler und Fensterecke. Reine Rechnung ohne Engine auf den
;; Pixel-Deltas der Zieh-Ereignisse (dx, dy aus ui.step): Der Aufrufer merkt den Wert von Schritt zu Schritt.
;;
;;   (drag.step 0.5 4 0 {:scale 0.005 :min 0 :max 1 :step 0.01})          → 0.52
;;   (drag.step 0.5 4 0 {:scale 0.005 :min 0 :max 1} {:shift true})       → 0.502 (fein)
;;   (drag.fraction 0.25 40 200)                                          → 0.45
;;
;; :axis :x (Vorgabe) nimmt dx, :y nimmt dy; :invert dreht die Richtung (waagerecht links, senkrecht nach oben
;; größer). :scale ist der Wert je Bildpunkt, :step rastet auf ein Raster (0: nicht), :fine und :coarse sind die
;; Faktoren für Umschalter und Strg (Vorgabe 0.1 und 10).
(local DEFAULT-FINE 0.1)
(local DEFAULT-COARSE 10)

(fn clamp [value low high]
  (let [low (or low value)
        high (or high value)]
    (math.min (math.max value low) high)))

(fn raster [value step]
  (if (and step (> step 0))
      (* step (math.floor (+ 0.5 (/ value step))))
      value))

(fn step [value dx dy options modifiers]
  "Neuer Wert nach einem Ziehschritt. options: :axis, :invert, :scale, :min, :max, :step, :fine, :coarse.
  modifiers: :shift (fein), :ctrl (grob)."
  (let [opts (or options {})
        mods (or modifiers {})
        axis (if (= opts.axis :y) dy dx)
        direction (if opts.invert (- axis) axis)
        factor (if mods.shift (or opts.fine DEFAULT-FINE)
                   (if mods.ctrl (or opts.coarse DEFAULT-COARSE) 1))
        moved (+ value (* direction (or opts.scale 1) factor))
        grated (raster moved (or opts.step 0))]
    (clamp grated opts.min opts.max)))

(fn fraction [value delta extent options]
  "Anteil eines Teilers oder einer Fensterecke: value plus delta geteilt durch extent, geklemmt auf :min/:max
  (Vorgabe 0 und 1)."
  (let [opts (or options {})
        moved (+ value (if (= extent 0) 0 (/ delta extent)))]
    (clamp moved (or opts.min 0) (or opts.max 1))))

;; Ein Zug beginnt mit einem festen Wert und einer festen Rasterung; dieselbe Rechnung trägt Regler, Zahlenfeld und
;; Fensterecke. Der Anfang ist nur eine Tabelle, kein Zustand mit Kennungen.
(fn begin [value options]
  "Anfang eines Zugs: Wert und Angaben, die bis zum Loslassen gelten."
  {:value value :options (or options {})})

{:step step :fraction fraction :begin begin}
