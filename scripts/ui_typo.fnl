;; Typografie der Oberfläche als gemeinsame Rechnung.
;;
;; Drei Schriftgrößen tragen das ganze Thema (`ui_metrics`): :font-body für fast alles, :font-heading nur für
;; Bereichstitel, :font-mono für Code und Konsole. Ein einzeiliger Text steht in seinem Kasten senkrecht mittig;
;; gemessen wird die Zeilenbox, nicht die Tinte. Die Zeilenbox eines einzeiligen Texts ist so hoch wie seine
;; Schriftgröße (natives Layout: die erste Zeile beansprucht die Schriftgröße, weitere den Zeilenabstand).
;;
;; Diese Datei ist reine Rechnung ohne Engine: Sie liefert die Zeilenlage und die Prüfung des Orakels. Die
;; Widgetmodule setzen damit ausdrückliche Rechtecke (etwa Reiter und Bereichstitel), deren Eltern nicht vom nativen
;; Layout geführt werden; wo ein Stapel oder eine Zeile führt, genügt `:align-y :center`.
;;
;;   (typo.centered-y 40 24 10)             → 47   (Zeile 10 hoch, in 24 mittig, ab y 40)
;;   (typo.line-rect 12 40 200 24 10)       → 12 47 200 10
;;   (typo.centered? 47 10 40 24 1)         → true

(fn line-height [size]
  "Höhe der Zeilenbox eines einzeiligen Texts in Einheiten; das native Layout nimmt die Schriftgröße."
  size)

(fn centered-y [y height size]
  "Oberkante einer Zeilenbox der Höhe size, senkrecht mittig in einem Kasten y..y+height. Ganze Einheiten, damit
  die Lage wiederholbar bleibt."
  (+ y (math.floor (/ (- height (line-height size)) 2))))

(fn line-rect [x y width height size]
  "Rechteck x, y, Breite, Höhe einer einzeiligen Zeile, senkrecht mittig im Kasten [x y width height]. Ist die
  Schrift höher als der Kasten (etwa ohne Thema mit der Vorgabeschrift 28), bleibt das alte volle Rechteck: Ein
  negatives y schnitte die Zeile an und änderte Oberflächen ohne Thema."
  (if (<= size height)
      (values x (centered-y y height size) width (line-height size))
      (values x y width height)))

(fn centered? [line-y size box-y box-height tolerance]
  "Ob die Mitte der Zeilenbox (line-y, Höhe size) höchstens tolerance von der Kastenmitte abweicht."
  (<= (math.abs (- (+ line-y (/ (line-height size) 2)) (+ box-y (/ box-height 2))))
      (or tolerance 1)))

(fn single-line? [text]
  "Ob ein Text in einer Zeile steht (nicht leer, ohne ausdrücklichen Zeilenwechsel)."
  (and (= (type text) :string) (> (length text) 0) (not (text:find "\n" 1 true))))

{:line-height line-height :centered-y centered-y :line-rect line-rect
 :centered? centered? :single-line? single-line?}
