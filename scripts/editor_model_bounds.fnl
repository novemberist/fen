;; Was der Reiter eines Modells zeigt und wie groß es ist (editor_model.fnl). Ohne Zustand und ohne Oberfläche; läuft
;; beim Bau des Reiters und beim Rahmen, nie je Schritt.
;;
;;   (local model-bounds (require :editor_model_bounds))
;;   (let [(shown hidden) (model-bounds.read-nodes "assets/models/kiste.glb")] …)  ; Knoten wie der Szenenlader
;;   (model-bounds.rest-box shown)            ; Hüllquader [lx ly lz hx hy hz] der Knoten in Ruhe, Raum des Modells
;;   (model-bounds.posed-box entity shown)    ; derselbe für die Pose der Entity (Modell mit Gerüst), sonst nil
;;   (model-bounds.box-distance box fx fy fz tan-x tan-y)  ; Abstand, in dem der Quader ins Bild passt
;;
;; Eine glb, die zugleich Szene ist (city.glb), trägt Knoten, die der Szenenlader nie in die Welt stellt: Flächen,
;; Messpunkte, Auslöser (scenes.surface-properties?) und Fernfassungen (Mesh *_lodN, scenes.link-details). Als ein Modell
;; gezeichnet, deckte der Quader „Lichtgitter“ (probes, 960 × 36 × 960 m) die Stadt zu.
(local engine (require :engine))
(local {: t} (require :lang))

(local HIDDEN-PROPERTIES [:probes :scatter :decal :terrain :ladder :zone])

(fn detail? [node] (and node.mesh-name (node.mesh-name:match "_lod%d$") true))

(fn hidden-node? [node]
  "Ob der Szenenlader den Knoten nicht aufstellt: Fernfassung oder Fläche (dieselbe Regel wie scenes.fnl)."
  (or (detail? node)
      (accumulate [found false _ key (ipairs HIDDEN-PROPERTIES) &until found] (not= nil (. node.properties key)))))

(fn read-nodes [model]
  "Die Knoten mit Netz, die die Szene zeigen würde, und die übrigen ({:names Flächen, :details Zahl der Fernfassungen,
  :nodes alle Namen, :below Namen der Knoten mit Netz unter einem von ihnen}; nil, wenn nichts wegfällt). Ohne Zeile
  „Szene geladen“ (quiet); nil für Dateien ohne Knoten. Der Szenenlader lässt nur den Knoten selbst weg, nicht seine
  Kinder (:below steht deshalb in den gezeigten)."
  (let [nodes (engine.scene-nodes model 0 0 0 0 0 0 1 1 1 true)
        shown []
        gone {}
        hidden {:names [] :details 0 :nodes [] :below {}}]
    (each [index node (ipairs (or nodes []))]
      (let [own (and (= node.kind :mesh) (hidden-node? node))
            under (and node.parent (. gone node.parent))]
        (when (or own under) (tset gone index true))
        (when (= node.kind :mesh)
          (when (and under (not own)) (tset hidden.below node.name true))
          (if own
              (do (table.insert hidden.nodes node.name)
                  (if (detail? node)
                      (set hidden.details (+ hidden.details 1))
                      (table.insert hidden.names node.name)))
              (table.insert shown node)))))
    (when nodes
      (values shown (when (> (length hidden.nodes) 0) hidden)))))

(fn without-below [shown hidden]
  "Die gezeigten Knoten ohne die unter einem weggelassenen (ein Modell mit Abläufen blendet den ganzen Unterbaum aus)."
  (icollect [_ node (ipairs shown)] (when (not (. hidden.below node.name)) node)))

(fn hidden-text [hidden]
  "„n Knoten nicht gezeigt: Lichtgitter, Fernfassungen“"
  (let [parts []]
    (for [i 1 (math.min 3 (length hidden.names))] (table.insert parts (. hidden.names i)))
    (when (> (length hidden.names) 3) (table.insert parts "…"))
    (when (> hidden.details 0) (table.insert parts (t :app.model.hidden_details {:count hidden.details})))
    (t :app.model.hidden_nodes {:count (+ (length hidden.names) hidden.details) :names (table.concat parts ", ")})))

;;; Hüllquader: je Knoten der Quader seines Netzes (scene-nodes: bounds-center, bounds-half im Raum des Netzes) unter
;;; der Lage des Knotens, als Quader der Achsen des Modells: Mitte M · c, halbe Kante je Achse Σ |M_ij| · h_j.

(fn grow [box cx cy cz hx hy hz]
  (tset box 1 (math.min (. box 1) (- cx hx))) (tset box 4 (math.max (. box 4) (+ cx hx)))
  (tset box 2 (math.min (. box 2) (- cy hy))) (tset box 5 (math.max (. box 5) (+ cy hy)))
  (tset box 3 (math.min (. box 3) (- cz hz))) (tset box 6 (math.max (. box 6) (+ cz hz))))

(fn empty-box [] [math.huge math.huge math.huge (- math.huge) (- math.huge) (- math.huge)])

(fn finished [box] (when (< (. box 1) math.huge) box))

(fn add-transformed [box m c h]
  "m: Matrix als Zeilen [[a b c tx] …] (drei Zeilen); c, h Mitte und halbe Kanten im Raum des Netzes."
  (let [[r1 r2 r3] m
        place (fn [r] (+ (* (. r 1) (. c 1)) (* (. r 2) (. c 2)) (* (. r 3) (. c 3)) (. r 4)))
        reach (fn [r] (+ (math.abs (* (. r 1) (. h 1))) (math.abs (* (. r 2) (. h 2))) (math.abs (* (. r 3) (. h 3)))))]
    (grow box (place r1) (place r2) (place r3) (reach r1) (reach r2) (reach r3))))

(fn rest-matrix [node]
  "Lage des Knotens aus scene-nodes: Ort, Drehung im Bogenmaß wie set-rotation (erst z, dann x, dann y: Ry · Rx · Rz),
  Streckung je Achse."
  (let [[ax ay az] node.rotation
        [sx sy sz] node.scale
        [px py pz] node.position
        (cos-x sin-x) (values (math.cos ax) (math.sin ax))
        (cos-y sin-y) (values (math.cos ay) (math.sin ay))
        (cos-z sin-z) (values (math.cos az) (math.sin az))
        ;; Rx · Rz
        a [[cos-z (- sin-z) 0] [(* cos-x sin-z) (* cos-x cos-z) (- sin-x)] [(* sin-x sin-z) (* sin-x cos-z) cos-x]]
        ;; Ry · (Rx · Rz)
        r (fn [i j] (case i
                      1 (+ (* cos-y (. a 1 j)) (* sin-y (. a 3 j)))
                      2 (. a 2 j)
                      3 (+ (* (- sin-y) (. a 1 j)) (* cos-y (. a 3 j)))))]
    [[(* (r 1 1) sx) (* (r 1 2) sy) (* (r 1 3) sz) px]
     [(* (r 2 1) sx) (* (r 2 2) sy) (* (r 2 3) sz) py]
     [(* (r 3 1) sx) (* (r 3 2) sy) (* (r 3 3) sz) pz]]))

(fn rest-box [nodes]
  "Hüllquader der Knoten in der Lage der Datei; nil ohne Knoten mit Quader."
  (let [box (empty-box)]
    (each [_ node (ipairs (or nodes []))]
      (when (and node.bounds-half node.bounds-center)
        (add-transformed box (rest-matrix node) node.bounds-center node.bounds-half)))
    (finished box)))

(fn posed-box [entity nodes]
  "Hüllquader der Knoten in der Pose der Entity (node-position, node-values; die Entity steht ungedreht am Ursprung der Bühne). nil,
  wenn ein Knoten nicht im Gerüst steht (Modell ohne Abläufe) oder es keinen gibt. Teile mit Haut über Knochen zählen
  mit der Lage ihres Knotens (Ruhepose), wie Godot den Quader eines Netzes nimmt."
  (let [box (empty-box)
        v engine.node-values]
    (var ok (> (length (or nodes [])) 0))
    (each [_ node (ipairs (or nodes [])) &until (not ok)]
      (if (and node.bounds-half node.bounds-center (engine.node-position entity node.name))
          (add-transformed box [[(. v 0) (. v 4) (. v 8) (. v 12)] [(. v 1) (. v 5) (. v 9) (. v 13)]
                                [(. v 2) (. v 6) (. v 10) (. v 14)]]
                           node.bounds-center node.bounds-half)
          (set ok false)))
    (when ok (finished box))))

(fn sphere-of [box]
  "Kugel um den Quader: Mitte und halbe Diagonale (ab 0,001 mm)."
  (let [[lx ly lz hx hy hz] box]
    [(* 0.5 (+ lx hx)) (* 0.5 (+ ly hy)) (* 0.5 (+ lz hz))
     (math.max 1e-6 (* 0.5 (math.sqrt (+ (^ (- hx lx) 2) (^ (- hy ly) 2) (^ (- hz lz) 2)))))]))

(fn box-distance [box fx fy fz tan-x tan-y]
  "Abstand des Auges von der Mitte des Quaders entlang der Blickrichtung (fx fy fz, normiert, Weltsenkrechte oben), in
  dem jede Ecke im Bild liegt: |x| ≤ (d + z) · tan-x und |y| ≤ (d + z) · tan-y (tan-x, tan-y: Tangens des halben
  Winkels, der gefüllt werden soll). Mindestens so weit, dass die nächste Ecke vor dem Auge liegt."
  (let [[lx ly lz hx hy hz] box
        [cx cy cz] (sphere-of box)
        ;; rechts = vorn × oben, oben = rechts × vorn (wie preview-stage.project)
        rl (math.sqrt (+ (* fz fz) (* fx fx)))
        (rx ry rz) (if (> rl 1e-9) (values (/ (- fz) rl) 0 (/ fx rl)) (values 1 0 0))
        (ux uy uz) (values (- (* ry fz) (* rz fy)) (- (* rz fx) (* rx fz)) (- (* rx fy) (* ry fx)))]
    (var need 0)
    (each [_ x (ipairs [lx hx])]
      (each [_ y (ipairs [ly hy])]
        (each [_ z (ipairs [lz hz])]
          (let [dx (- x cx) dy (- y cy) dz (- z cz)
                across (math.abs (+ (* dx rx) (* dy ry) (* dz rz)))
                up (math.abs (+ (* dx ux) (* dy uy) (* dz uz)))
                depth (+ (* dx fx) (* dy fy) (* dz fz))]
            (set need (math.max need (- (/ across tan-x) depth) (- (/ up tan-y) depth) (* -1.05 depth)))))))
    need))

{: read-nodes : without-below : hidden-text : rest-box : posed-box : sphere-of : box-distance : hidden-node? : rest-matrix}
