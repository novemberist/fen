;; Zeigerorte in der Einheit der Elementrechtecke (Vorgabe der Oberfläche: dp, Bildpunkte oder 720er-Zeichenfläche).
;;
;; `engine.mouse-canvas` liefert den Ort in der 720 hohen Zeichenfläche, die Rechtecke der Elemente stehen in der
;; Einheit der Oberfläche (dp = Fensterbildpunkte / Skalierung). Beide stimmen nur überein, wenn das Fenster genau
;; 720 hoch ist und die Skalierung 1; sonst hielte etwa ein Menü einen Druck auf einen Eintrag für „außerhalb“.
;;
;; Wer einen Zeigerort mit `engine.element-rect`, einem Kastenrechteck oder einer dp-Lage vergleicht, rechnet ihn
;; hierüber um. Wer ihn an die Engine gibt, die die Zeichenfläche erwartet (`engine.pick`, `engine.view-ray`,
;; `engine.viewport-at`, `set-box-rect`), nimmt weiter `engine.mouse-canvas`.
;;
;;   (local pointer-units (require :ui_pointer_units))
;;   (pointer-units.pointer-in-units)       ; Zeigerort in Elementeinheit
;;   (pointer-units.canvas-to-units x y)    ; Ort der Zeichenfläche in Elementeinheit
;;   (pointer-units.unit-scale)             ; Bildpunkte je Elementeinheit
(local engine (require :engine))

(fn window-pixels []
  "Breite und Höhe des Fensters in Bildpunkten."
  (engine.window-pixels))

(fn unit-scale []
  "Bildpunkte je Einheit der Elementrechtecke: dp die Skalierung des Fensters, Bildpunkte 1, die 720er-Zeichenfläche
  Fensterhöhe durch 720."
  (let [units (engine.ui-units)]
    (if (= units :dp)
        (math.max (or (engine.ui-scale) 1) 1e-6)
        (= units :pixels) 1
        (let [(_ h) (window-pixels)] (/ (math.max 1 h) 720.0)))))

(fn pointer-in-units []
  "Zeigerort in der Einheit der Elementrechtecke."
  (let [scale (unit-scale)
        (px py) (engine.mouse-position)]
    (values (/ (or px 0) scale) (/ (or py 0) scale))))

(fn canvas-to-units [x y]
  "Ort in Einheiten der 720er-Zeichenfläche (etwa x/y eines `engine.ui-event`) in der Einheit der Elementrechtecke."
  (let [scale (unit-scale)
        (_ h) (window-pixels)
        k (/ (math.max 1 h) 720.0)]
    (values (/ (* x k) scale) (/ (* y k) scale))))

{: pointer-in-units : canvas-to-units : unit-scale : window-pixels}
