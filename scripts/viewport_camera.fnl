;; Kamera des Rechtecks: fliegen, gehen, umsehen und kreisen als reine Funktionen über eye und target, ohne
;; Engine-Zustand und ohne Eingabe. Die Bedienung (welche Taste was tut) ist Sache des Aufrufers über Aktionen
;; (actions.fnl); diese Funktionen rechnen nur, damit das Drehbuch sie gegen eine unabhängige Rechnung prüfen kann.
;; Achsen: rechtshändig, y oben, Blick entlang -z. eye und target sind [x y z]; alle Winkel im Bogenmaß.

(fn normalize [x y z]
  (let [len (math.sqrt (+ (* x x) (* y y) (* z z)))]
    (if (> len 1e-6)
        (values (/ x len) (/ y len) (/ z len))
        (values 0 0 1))))

;; Rechte Bildachse zu einer Blickrichtung: rechts = voraus × welt-oben (0,1,0) = (-fz, 0, fx). Mit
;; (fz, 0, -fx), der linken Achse, flöge D nach links und die Orbit-Achse zeigte gespiegelt.
(fn right-of [fx fy fz]
  (normalize (- fz) 0 fx))

;; Die Neigung bleibt knapp unter dem Pol. Erreichte der Blick genau 90° (Kamera senkrecht über oder unter dem
;; Ziel), kippte die rechte Achse um und das Kreisen sprang auf die andere Seite. 89,5° lässt fast den ganzen Weg und
;; hält die Achse eindeutig. Gilt für Kreisen und Umsehen.
(local MAX-ELEVATION (/ (* 89.5 math.pi) 180))

(fn clamp-elevation [x y z]
  "Begrenzt die Neigung des Vektors (x y z) auf ±MAX-ELEVATION; Länge und waagerechte Richtung bleiben. Liefert
  x y z."
  (let [horizontal (math.sqrt (+ (* x x) (* z z)))
        radius (math.sqrt (+ (* x x) (* y y) (* z z)))]
    (if (or (< radius 1e-6) (= horizontal 0))
        ;; Genau senkrecht: Die waagerechte Richtung ist unbestimmt; es bleibt bei +z als Rückfall.
        (let [signed (if (< y 0) -1 1)]
          (values 0 (* signed radius (math.sin MAX-ELEVATION)) (* radius (math.cos MAX-ELEVATION))))
        ;; LuaJIT: `math.atan` mit zwei Argumenten ist kein atan2 (das zweite Argument wird verworfen);
        ;; deshalb `math.atan2` (mit `math.atan y horizontal` griffe die Grenze praktisch nie).
        (let [elevation (math.atan2 y horizontal)]
          (if (<= (math.abs elevation) MAX-ELEVATION)
              (values x y z)
              (let [signed (if (< y 0) -1 1)
                    flat (/ (* radius (math.cos MAX-ELEVATION)) horizontal)]
                (values (* x flat) (* signed radius (math.sin MAX-ELEVATION)) (* z flat))))))))

;; Eine Drehung über den Pol kehrt die waagerechte Richtung um. Eine Grenze (MAX-ELEVATION), die erst *nach* der
;; Drehung kappt, hielte den Winkel zwar unter 90°, aber: Ein Schritt von 89,5° auf 92° landet gespiegelt, und
;; das Kappen bei 89,5° lässt den Blick dann auf der anderen Seite stehen („klappt über dem Zentrum um“). Deshalb
;; wird die *Drehung* begrenzt: Die Neigung wächst höchstens bis ±MAX-ELEVATION, ein weiterer Zug darüber
;; hinaus dreht gar nicht mehr. Waagerechte Richtung und Abstand bleiben dabei unverändert.
(fn elevation-of [x y z]
  (math.atan2 y (math.sqrt (+ (* x x) (* z z)))))

(fn limited-pitch [x y z pitch]
  "Anteil von pitch, der die Neigung von (x y z) nicht über ±MAX-ELEVATION treibt."
  (let [elevation (elevation-of x y z)
        goal (math.max (- MAX-ELEVATION) (math.min MAX-ELEVATION (+ elevation pitch)))]
    (- goal elevation)))

;; Blickbasis der Kamera: voraus, rechts, oben.
(fn basis [eye target]
  (let [(fx fy fz) (normalize (- (. target 1) (. eye 1)) (- (. target 2) (. eye 2)) (- (. target 3) (. eye 3)))
        (rx ry rz) (right-of fx fy fz)
        ;; oben = rechts × voraus
        ux (- (* ry fz) (* rz fy))
        uy (- (* rz fx) (* rx fz))
        uz (- (* rx fy) (* ry fx))]
    (values fx fy fz rx ry rz ux uy uz)))

(fn fly [eye target move-right move-up move-forward]
  "Fliegen: eye und target gemeinsam um move-right, move-up und move-forward entlang der eigenen Achsen versetzen."
  (let [(fx fy fz rx ry rz ux uy uz) (basis eye target)]
    (values (+ (. eye 1) (* rx move-right) (* ux move-up) (* fx move-forward))
            (+ (. eye 2) (* ry move-right) (* uy move-up) (* fy move-forward))
            (+ (. eye 3) (* rz move-right) (* uz move-up) (* fz move-forward))
            (+ (. target 1) (* rx move-right) (* ux move-up) (* fx move-forward))
            (+ (. target 2) (* ry move-right) (* uy move-up) (* fy move-forward))
            (+ (. target 3) (* rz move-right) (* uz move-up) (* fz move-forward)))))

(fn ground [eye target move-right move-forward]
  "Gehen: eye und target waagerecht versetzen (entlang der Blickrichtung ohne Neigung); ihre Höhe und ihr Abstand
  bleiben. Liefert eye und target (sechs Werte)."
  (let [dx (- (. target 1) (. eye 1))
        dz (- (. target 3) (. eye 3))
        (fx _fy fz) (normalize dx 0 dz)
        (rx _ry rz) (right-of fx 0 fz)
        mx (+ (* rx move-right) (* fx move-forward))
        mz (+ (* rz move-right) (* fz move-forward))]
    (values (+ (. eye 1) mx) (. eye 2) (+ (. eye 3) mz)
            (+ (. target 1) mx) (. target 2) (+ (. target 3) mz))))

(fn look [eye target yaw pitch]
  "Umsehen: target um eye drehen, yaw nach rechts, pitch nach oben (Zug nach unten ist negatives pitch). Liefert das
  neue target (drei Werte); eye bleibt stehen. Für die rechte Maustaste in Fliegen und Gehen."
  (let [tx (- (. target 1) (. eye 1))
        ty (- (. target 2) (. eye 2))
        tz (- (. target 3) (. eye 3))
        distance (math.sqrt (+ (* tx tx) (* ty ty) (* tz tz)))
        (fx fy fz) (normalize tx ty tz)
        cy (math.cos yaw) sy (math.sin yaw)
        ;; Die Drehung um die Hochachse nimmt
        ;; die *waagerechte* Blickachse (−fz, 0, fx), nicht die normierte rechte Bildachse (−fz, 0, fx)/h. Mit der
        ;; normierten Achse wüchse der Zuschlag um 1/cos(Neigung): Bei 89,5° Neigung (waagerechter Anteil 0,87 %)
        ;; drehte schon ein Mausschritt von 1,4° den Azimut um 70°, und das Bild kippte mit. Als Drehung des ganzen
        ;; Vektors um die Hochachse bleibt die Neigung erhalten, und der Azimut rückt genau um yaw weiter.
        fx2 (- (* fx cy) (* fz sy))
        fy2 fy
        fz2 (+ (* fz cy) (* fx sy))
        (r2x r2y r2z) (right-of fx2 fy2 fz2)
        (ux uy uz) (values (- (* r2y fz2) (* r2z fy2))
                          (- (* r2z fx2) (* r2x fz2))
                          (- (* r2x fy2) (* r2y fx2)))
        ;; Nur so weit neigen, wie die Grenze es zulässt; kein Durchschwingen über den Pol.
        turn (limited-pitch fx2 fy2 fz2 pitch)
        cp (math.cos turn) sp (math.sin turn)
        (dx dy dz) (values (+ (* fx2 cp) (* ux sp))
                           (+ (* fy2 cp) (* uy sp))
                           (+ (* fz2 cp) (* uz sp)))]
    (values (+ (. eye 1) (* dx distance))
            (+ (. eye 2) (* dy distance))
            (+ (. eye 3) (* dz distance)))))

(fn orbit [eye target yaw pitch]
  "Kreisen: eye um target drehen. yaw ist der Zug nach rechts (die Szene folgt dem Zeiger, wie in Blender), pitch
  der Zug nach unten (die Kamera hebt sich). Liefert das neue eye (drei Werte)."
  (let [dx (- (. eye 1) (. target 1))
        dy (- (. eye 2) (. target 2))
        dz (- (. eye 3) (. target 3))
        ;; yaw um y mit umgekehrtem Vorzeichen: x' = x cos yaw - z sin yaw, z' = x sin yaw + z cos yaw. Bei
        ;; eye = target + (0,0,d) rückt eye damit nach -x (Bild links), die Szene wandert nach rechts.
        cy (math.cos yaw) sy (math.sin yaw)
        rx2 (- (* dx cy) (* dz sy))
        ry2 dy
        rz2 (+ (* dx sy) (* dz cy))
        ;; rechte Achse des gedrehten Blicks (Blickrichtung ist -Versatz): rechts = forward × oben
        (ax ay az) (normalize (- rz2) 0 rx2)
        ;; Die Drehung wird an der Neigungsgrenze gekappt, statt erst das Ergebnis zu kappen. Ein Zug über
        ;; den Pol hinaus dreht dann nicht weiter; die waagerechte Richtung bleibt, statt auf die andere Seite
        ;; umzuklappen (auch beim Fortsetzen über die Grenze, nicht nur bei einem einzelnen großen Schritt).
        turn (limited-pitch rx2 ry2 rz2 pitch)
        ;; pitch: Versatz um die Achse (ax,ay,az) drehen
        cp (math.cos turn) sp (math.sin turn)
        dot (+ (* ax rx2) (* ay ry2) (* az rz2))
        cx (- (* ay rz2) (* az ry2))
        cy2 (- (* az rx2) (* ax rz2))
        cz (- (* ax ry2) (* ay rx2))
        nx (+ (* rx2 cp) (* cx sp) (* ax dot (- 1 cp)))
        ny (+ (* ry2 cp) (* cy2 sp) (* ay dot (- 1 cp)))
        nz (+ (* rz2 cp) (* cz sp) (* az dot (- 1 cp)))
        ;; Die Neigung bleibt knapp unter dem Pol, damit Bild und rechte Achse nicht umklappen.
        (ox oy oz) (clamp-elevation nx ny nz)]
    (values (+ (. target 1) ox) (+ (. target 2) oy) (+ (. target 3) oz))))


;;; Orthografische Ansichten: Platz 2 oben (Blick −y, Bild rechts +x, oben −z), 3 vorn (−z, rechts +x, oben
;;; +y), 4 seitlich (−x, rechts −z, oben +y) — dieselbe Wahl wie set-viewport-ortho der Engine. Die Richtung steht
;;; fest, verschoben werden Augpunkt und Ziel gemeinsam, gezoomt wird über die Ausschnitthöhe. Für die
;;; Szenenansicht (scene_edit, dort im Raum der isolierten Wurzel).

(local ORTHO-DIRECTIONS {2 [0 1 0] 3 [0 0 1] 4 [1 0 0]})
(local ORTHO-AXES {2 [[1 0 0] [0 0 -1]] 3 [[1 0 0] [0 1 0]] 4 [[0 0 -1] [0 1 0]]})

(fn ortho-view [place target radius far]
  "Orthografische Kamera eines Platzes auf target; height ist der sichtbare Ausschnitt in Metern (Zoom)."
  (let [direction (or (. ORTHO-DIRECTIONS place) [0 1 0])
        radius (math.max (or radius 0.5) 0.5)
        distance (+ 12 (* 3 radius))
        at [(. target 1) (. target 2) (. target 3)]]
    {:eye [(+ (. at 1) (* (. direction 1) distance))
           (+ (. at 2) (* (. direction 2) distance))
           (+ (. at 3) (* (. direction 3) distance))]
     :target at
     :height (math.max 1 (* 2.6 radius))
     :near 0.1 :far far}))

(fn ortho-axes [place]
  "Rechts und oben im Bild einer ortho-Ansicht, in deren eigenem Raum (Welt oder Wurzel)."
  (let [axes (or (. ORTHO-AXES place) (. ORTHO-AXES 3))]
    (values (. axes 1) (. axes 2))))

{: fly : ground : look : orbit : clamp-elevation : MAX-ELEVATION : ortho-view : ortho-axes}
