;; Kurven aus Punkten mit Zeit und Wert zwischen 0 und 1: Punkt setzen, Wert auslesen, kopieren, einfügen, löschen,
;; Zeit ausschneiden, spiegeln, verschieben, vermenschlichen und Vorlagen erzeugen. Alles auf Daten, ohne Zeichnen,
;; Maus und Klang; rein, ohne Engine.
;;
;; Ein Modell: points (nach x geordnet), selected (Nummer des gewählten Punkts, 0: keiner), mode (:line, :steps,
;; :curves), Raster (grid-x Spalten; snap-x und snap-y rasten ein, 0: aus), extent (Zahl der Stufen bei fixed-x),
;; selection (ein Zeitbereich first..last, active) mit dem Zeiger cursor.
;; Die Zufallsvorlagen laufen mit eigenem Startwert (Park-Miller): gleicher Startwert, gleiche Kurve; die Funktionen
;; liefern den nächsten Startwert zurück.
(import-macros {: mutable-struct} :types-macros)

(mutable-struct CurvePoint [x y tension])
(mutable-struct CurveSelection [first last anchor cursor active])
(mutable-struct CurveModel [points selected mode grid-x snap-x snap-y extent fixed-x selection])
(mutable-struct CurveClipboard [points span])

(fn clamp [value low high]
  (math.max low (math.min high value)))

(fn clamp-unit [value]
  (math.max 0 (math.min 1 value)))

(fn curve-model [points mode]
  "Modell zu points (Vorgabe leer) in der Art mode (Vorgabe :line). :steps rastet auf die Punkte ein: Zahl der
  Spalten und Stufen ist die Zahl der Punkte minus 1, die Zeit ist fest."
  (let [given (or points [])
        steps (= mode :steps)
        columns (if steps (math.max 1 (- (length given) 1)) 8)]
    (CurveModel given 0 (or mode :line) columns 0 0 (if steps columns 1000) steps (CurveSelection 0 0 0 0 false))))

(fn before? [a b]
  (< a.x b.x))

(fn snap [value step]
  (if (> step 0) (* step (math.floor (+ 0.5 (/ value step)))) value))

(fn curve-add [model x y]
  "Punkt bei (x, y) setzen: eingerastet und auf 0 bis 1 begrenzt; liegt an der Zeit schon ein Punkt, ändert er
  seinen Wert. Der Punkt wird gewählt und zurückgegeben."
  (let [step (if model.fixed-x (/ 1 (math.max 1 model.extent)) model.snap-x)
        value (clamp-unit (snap y model.snap-y))]
    (var raw x)
    (if (and model.fixed-x (= model.extent 0)) (set raw 0)
        (> step 0) (set raw (snap x step)))
    (var point nil)
    (local time (clamp-unit raw))
    (each [_ candidate (ipairs model.points)]
      (when (< (math.abs (- candidate.x time)) 0.000001) (set point candidate)))
    (if point
        (set point.y value)
        (do (set point (CurvePoint time value 0))
            (table.insert model.points point)
            (table.sort model.points before?)))
    (each [index candidate (ipairs model.points)]
      (when (= candidate point) (set model.selected index)))
    point))

(fn curve-move [model index x y]
  "Punkt index auf (x, y) setzen: eingerastet, y auf 0 bis 1, x zwischen den Nachbarn (bei fixed-x unverändert)."
  (let [point (. model.points index)]
    (when point
      (let [low (if (> index 1) (. model.points (- index 1) :x) 0)
            high (if (< index (length model.points)) (. model.points (+ index 1) :x) 1)]
        (when (not model.fixed-x)
          (set point.x (clamp (snap x model.snap-x) low high)))
        (set point.y (clamp-unit (snap y model.snap-y)))))
    point))

(fn curve-value [model index fraction]
  "Wert im Stück von Punkt index zu index + 1 an der Stelle fraction (0 bis 1). Nach Art: :steps hält den Wert,
  :curves legt einen weichen Hermite-Verlauf durch die Punkte, :line läuft gerade oder (tension ungleich 0) mit
  Krümmung."
  (let [point (. model.points index)
        following (. model.points (+ index 1))]
    (if (not following) point.y
        (= model.mode :steps) point.y
        (= model.mode :curves)
        (let [previous (. model.points (math.max 1 (- index 1)))
              after (. model.points (math.min (length model.points) (+ index 2)))
              u fraction
              u2 (* u u)
              u3 (* u2 u)
              m1 (* 0.5 (- following.y previous.y))
              m2 (* 0.5 (- after.y point.y))]
          (clamp-unit (+ (* (+ (* 2 u3) (* -3 u2) 1) point.y)
                         (* (+ u3 (* -2 u2) u) m1)
                         (* (+ (* -2 u3) (* 3 u2)) following.y)
                         (* (- u3 u2) m2))))
        (let [easing (if (= (or point.tension 0) 0) fraction (^ fraction (^ 2 (* point.tension 4))))]
          (+ point.y (* (- following.y point.y) easing))))))

(fn curve-sample [model x]
  "Wert der Kurve an der Zeit x (0 bis 1). Vor dem ersten und nach dem letzten Punkt gilt dessen Wert; ohne
  Punkte 0."
  (let [count (length model.points)]
    (if (= count 0) 0
        (<= x (. model.points 1 :x)) (. model.points 1 :y)
        (>= x (. model.points count :x)) (. model.points count :y)
        (do
          (var index 1)
          (while (and (< index (- count 1)) (>= x (. model.points (+ index 1) :x)))
            (set index (+ index 1)))
          (let [left (. model.points index :x)
                right (. model.points (+ index 1) :x)]
            (curve-value model index (/ (- x left) (math.max 0.000001 (- right left)))))))))

(fn bounds [model]
  (if model.selection.active
      (values model.selection.first model.selection.last)
      (values 0 1)))

(fn inside? [point first last]
  (and (>= point.x (- first 0.000001)) (<= point.x (+ last 0.000001))))

(fn curve-copy [model]
  "Zwischenablage mit tiefen Kopien der Punkte im gewählten Zeitbereich (ohne Auswahl: alle), Zeiten ab 0."
  (let [(first last) (bounds model)
        points []]
    (each [_ point (ipairs model.points)]
      (when (inside? point first last)
        (table.insert points (CurvePoint (- point.x first) point.y point.tension))))
    (CurveClipboard points (- last first))))

(fn curve-delete [model]
  "Punkte im gewählten Zeitbereich (ohne Auswahl: alle) löschen."
  (let [(first last) (bounds model)]
    (for [index (length model.points) 1 -1]
      (when (inside? (. model.points index) first last)
        (table.remove model.points index)))
    (set model.selected 0)))

(fn curve-paste [model clipboard mode]
  "Zwischenablage ab selection.cursor einfügen. mode: :replace (ersetzt die Punkte im überdeckten Bereich),
  :insert (schiebt spätere Punkte nach hinten, was über 1 hinausgeht, fällt weg), :continuous (wiederholt, solange
  der nächste Beginn vor 1 liegt, und ersetzt alles dahinter)."
  (when (and clipboard (> (length clipboard.points) 0))
    (let [start model.selection.cursor
          span (math.max (/ 1 (math.max 1 model.extent)) clipboard.span)
          stop (math.min 1 (+ start clipboard.span))]
      (for [index (length model.points) 1 -1]
        (let [point (. model.points index)]
          (if (and (= mode :insert) (>= point.x start))
              (do (set point.x (+ point.x span))
                  (when (> point.x 1) (table.remove model.points index)))
              (and (not= mode :insert) (>= point.x start) (or (= mode :continuous) (<= point.x stop)))
              (table.remove model.points index))))
      (var offset start)
      (var again true)
      (while again
        (each [_ point (ipairs clipboard.points)]
          (let [time (+ offset point.x)]
            (when (<= time 1)
              (let [added (curve-add model time point.y)]
                (set added.tension point.tension)))))
        (set offset (+ offset span))
        (set again (and (= mode :continuous) (< offset 1))))
      (table.sort model.points before?)
      (set model.selected 0))))

(fn curve-cut-time [model]
  "Den gewählten Zeitbereich samt Punkten herausschneiden; spätere Punkte rücken auf. Ohne Auswahl nichts."
  (when model.selection.active
    (let [first model.selection.first
          last model.selection.last]
      (curve-delete model)
      (each [_ point (ipairs model.points)]
        (when (> point.x last) (set point.x (- point.x (- last first)))))
      (set model.selection.active false))))

(fn curve-random [seed]
  "(values zufall nächster-startwert), Park-Miller: zufall liegt in (0, 1)."
  (let [following (% (* seed 48271) 2147483647)]
    (values (/ following 2147483647) following)))

(fn curve-transform [model kind seed]
  "Punkte im gewählten Zeitbereich (ohne Auswahl: alle) umformen. kind: :flip-x (Zeit spiegeln, Krümmung
  umkehren), :flip-y (Werte spiegeln), :left und :right (um einen Schritt rollen), :humanize (Werte um bis zu
  ±0,05 verwackeln). Liefert den nächsten Startwert."
  (let [(first last) (bounds model)
        span (- last first)]
    (var current (or seed 137))
    (each [_ point (ipairs model.points)]
      (when (inside? point first last)
        (if (= kind :flip-x)
            (do (set point.x (+ first last (- point.x)))
                (set point.tension (- point.tension)))
            (= kind :flip-y)
            (set point.y (- 1 point.y))
            (and (or (= kind :left) (= kind :right)) (> span 0))
            (let [step (if model.fixed-x (/ 1 (math.max 1 model.extent)) (/ span (math.max 1 model.grid-x)))]
              (set point.x (+ first (% (+ (- point.x first) (if (= kind :left) (- step) step)) span))))
            (= kind :humanize)
            (let [(random following) (curve-random current)]
              (set current following)
              (set point.y (clamp-unit (+ point.y (* (- random 0.5) 0.1))))))))
    (table.sort model.points before?)
    (for [index (length model.points) 2 -1]
      (when (< (math.abs (- (. model.points index :x) (. model.points (- index 1) :x))) 0.000001)
        (table.remove model.points index)))
    (set model.selected 0)
    current))

(fn curve-generate [model kind seed]
  "Den gewählten Zeitbereich (ohne Auswahl: alles) durch eine Vorlage ersetzen: :linear (Vorgabe, steigend),
  :exponential (Quadrat), :sine (ein Sinus um 0,5), :random. Liefert den nächsten Startwert."
  (let [(first last) (bounds model)
        count (if model.fixed-x (math.max 1 model.extent) (math.min 512 (math.max 2 model.grid-x)))]
    (var current (or seed 137))
    (curve-delete model)
    (for [index 0 count]
      (let [fraction (/ index count)
            time (+ first (* (- last first) fraction))]
        (var value fraction)
        (if (= kind :exponential) (set value (* fraction fraction))
            (= kind :sine) (set value (+ 0.5 (* 0.5 (math.sin (* fraction math.pi 2)))))
            (= kind :random) (let [(random following) (curve-random current)]
                               (set value random)
                               (set current following)))
        (curve-add model time value)))
    (set model.selected 0)
    current))

{: CurvePoint : CurveSelection : CurveModel : CurveClipboard : curve-model : curve-add : curve-move : curve-value
 : curve-sample : curve-copy : curve-delete : curve-paste : curve-cut-time : curve-transform : curve-generate}
