;; Reine Rechnung der Farbrampe, ohne Engine. Eine Rampe sind 2 bis 8 streng aufsteigende Punkte [Wert R G B] wie in
;; den Rezepten der prozeduralen Texturen, Werte 0 bis 1. Jede Funktion
;; liefert eine neue Liste; die Quelle der Daten bleibt beim Aufrufer.
(local MIN-STOPS 2)
(local MAX-STOPS 8)
;; Kleinster Abstand zweier Punkte: „streng aufsteigend“ überlebt das Schreiben mit drei Stellen.
(local MIN-GAP 0.002)

(fn clamp [value low high]
  (math.max low (math.min high value)))

(fn copy [stops]
  (let [result []]
    (each [_ stop (ipairs stops)]
      (table.insert result [(. stop 1) (. stop 2) (. stop 3) (. stop 4)]))
    result))

(fn valid? [stops]
  "Ob die Liste eine Rampe im Sinn der Rezepte ist."
  (var ok (and (>= (length stops) MIN-STOPS) (<= (length stops) MAX-STOPS)))
  (for [index 1 (length stops)]
    (let [value (. stops index 1)]
      (when (or (< value 0) (> value 1)) (set ok false))
      (when (and (> index 1) (<= value (. stops (- index 1) 1))) (set ok false))))
  ok)

(fn hsv-of [r g b]
  (let [high (math.max r g b) low (math.min r g b) d (- high low)
        s (if (> high 0) (/ d high) 0)]
    (if (<= d 0) (values 0 s high)
        (let [h (/ (if (= high r) (/ (- g b) d) (= high g) (+ 2 (/ (- b r) d)) (+ 4 (/ (- r g) d))) 6)]
          (values (if (< h 0) (+ h 1) h) s high)))))

(fn rgb-of [h s v]
  (let [channel (fn [offset]
                  (let [k (- (math.abs (- (% (+ (* h 6) offset) 6) 3)) 1)]
                    (math.max 0 (math.min 1 (* v (- 1 (* s (- 1 (math.max 0 (math.min 1 k))))))))))]
    (values (channel 0) (channel 4) (channel 2))))

(fn mix-stops [a b f style]
  "Farbe zwischen zwei Punkten nach Übergang (linear, constant, ease) und Farbraum (rgb, hsv) wie der Rezeptkern."
  (let [mode (and style style.interpolation)
        f (case mode "constant" (if (>= f 1) 1 0) "ease" (* f f (- 3 (* 2 f))) _ f)]
    (if (and style (= style.space "hsv"))
        (let [(ha sa va) (hsv-of (. a 2) (. a 3) (. a 4))
              (hb sb vb) (hsv-of (. b 2) (. b 3) (. b 4))
              ha (if (> (- hb ha) 0.5) (+ ha 1) ha)
              hb (if (> (- ha hb) 0.5) (+ hb 1) hb)
              h (+ ha (* f (- hb ha)))]
          (rgb-of (- h (math.floor h)) (+ sa (* f (- sb sa))) (+ va (* f (- vb va)))))
        (values (+ (. a 2) (* f (- (. b 2) (. a 2))))
                (+ (. a 3) (* f (- (. b 3) (. a 3))))
                (+ (. a 4) (* f (- (. b 4) (. a 4))))))))

(fn sample [stops t style]
  "Farbe an der Stelle t (zwischen den Punkten nach style {:interpolation :space}, ohne linear in RGB; außen der
  nächste): r g b."
  (let [count (length stops)
        first (. stops 1)
        last (. stops count)]
    (if (<= t (. first 1))
        (values (. first 2) (. first 3) (. first 4))
        (>= t (. last 1))
        (values (. last 2) (. last 3) (. last 4))
        (do
          (var at 2)
          (while (> t (. stops at 1)) (set at (+ at 1)))
          (let [a (. stops (- at 1))
                b (. stops at)
                f (/ (- t (. a 1)) (- (. b 1) (. a 1)))]
            (mix-stops a b f style))))))

(fn insert [stops t]
  "Neuer Punkt an t mit der Farbe, die dort schon steht; nil, wenn es zu viele würden oder der Platz belegt ist. Liefert
  Liste und Nummer des neuen Punkts."
  (if (>= (length stops) MAX-STOPS)
      nil
      (let [result (copy stops)
            value (clamp t 0 1)
            (r g b) (sample stops value)]
        (var at (+ 1 (length result)))
        (for [index (length result) 1 -1]
          (when (> (. result index 1) value) (set at index)))
        (let [before (. result (- at 1))
              after (. result at)]
          (if (or (and before (< (- value (. before 1)) MIN-GAP))
                  (and after (< (- (. after 1) value) MIN-GAP)))
              nil
              (do
                (table.insert result at [value r g b])
                (values result at)))))))

(fn move [stops index t]
  "Versetzt einen Punkt; er bleibt zwischen seinen Nachbarn (die Reihenfolge wechselt nie). Werte bleiben im Rahmen
  0 bis 1; passt der Mindestabstand nicht (etwa bei schon engeren Nachbarn), bleibt der Punkt stehen. Liefert die
  neue Liste."
  (let [result (copy stops)
        before (. result (- index 1))
        after (. result (+ index 1))
        low (clamp (if before (+ (. before 1) MIN-GAP) 0) 0 1)
        high (clamp (if after (- (. after 1) MIN-GAP) 1) 0 1)]
    (when (<= low high)
      (tset (. result index) 1 (clamp t low high)))
    result))

(fn remove [stops index]
  "Nimmt einen Punkt heraus; nil, wenn nur noch zwei da sind."
  (if (<= (length stops) MIN-STOPS)
      nil
      (let [result (copy stops)]
        (table.remove result index)
        result)))

(fn recolor [stops index r g b]
  (let [result (copy stops)
        stop (. result index)]
    (tset stop 2 r)
    (tset stop 3 g)
    (tset stop 4 b)
    result))

(fn hit [stops width x slop]
  "Nummer des Punkts, dessen Griff (x in Einheiten der Leiste der Breite width) am nächsten liegt, oder nil."
  (var best nil)
  (var distance slop)
  (for [index 1 (length stops)]
    (let [at (* (. stops index 1) width)
          gap (math.abs (- x at))]
      (when (<= gap distance)
        (set best index)
        (set distance gap))))
  best)

{: copy : valid? : sample : insert : move : remove : recolor : hit :MIN-STOPS MIN-STOPS :MAX-STOPS MAX-STOPS :MIN-GAP MIN-GAP}
