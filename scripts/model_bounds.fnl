;; Rahmen einer ganzen Modelldatei im Raum der Datei (Ursprung der Datei = Ursprung der Entity), für
;; `model path=datei.glb` ohne #Knoten in Szenendateien. Ohne Engine: Die Knoten liefert der Aufrufer (nodes-of, wie
;; engine.scene-nodes an der Identität), so lässt es sich mit erfundenen Knoten prüfen.
;;
;;   (local model-bounds (require :model_bounds))
;;   (local cache {})
;;   (local functions (model-bounds.reader-functions cache (fn [path] (engine.scene-nodes path 0 0 0 0 0 0 1 1 1 true))))
;;   ;; functions.model-node und functions.model-bounds gehören in jeden Leser von scene_nodes.document-nodes.
;;
;; Je Netzknoten kommen die acht Ecken seines Rahmens (bounds-center ± bounds-half, im Raum des Netzes) mit seiner
;; Lage in der Datei (position, rotation, scale; engine.scene-nodes verkettet die Eltern schon) in den Raum der Datei;
;; der Rahmen der Datei ist der achsenparallele Quader um alle (wie Mesh.bounds nach TransformBounds in Unity). Bei
;; schräg gedrehten Knoten ist er etwas größer als das Netz. Gehäutete Netze zählen mit ihrem Rahmen der Ruhepose.
(local scene-nodes (require :scene_nodes))

(fn corner-hull [m center half low high]
  "Erweitert low/high um die acht Ecken des Quaders center ± half nach der Matrix m (Spalten 1–3 Achsen, 10–12 Ort)."
  (for [i 0 7]
    (let [x (+ (. center 1) (if (= (% i 2) 0) (- (. half 1)) (. half 1)))
          y (+ (. center 2) (if (= (% (math.floor (/ i 2)) 2) 0) (- (. half 2)) (. half 2)))
          z (+ (. center 3) (if (< i 4) (- (. half 3)) (. half 3)))
          p [(+ (* (. m 1) x) (* (. m 4) y) (* (. m 7) z) (. m 10))
             (+ (* (. m 2) x) (* (. m 5) y) (* (. m 8) z) (. m 11))
             (+ (* (. m 3) x) (* (. m 6) y) (* (. m 9) z) (. m 12))]]
      (for [k 1 3]
        (tset low k (math.min (. low k) (. p k)))
        (tset high k (math.max (. high k) (. p k)))))))

(fn file-box [nodes]
  "nodes: Knoten einer Datei an der Identität. Liefert center und half (je drei Zahlen) des Quaders um alle Netze,
  oder nil ohne Netz."
  (let [low [math.huge math.huge math.huge]
        high [(- math.huge) (- math.huge) (- math.huge)]]
    (each [_ node (ipairs (or nodes []))]
      (when (and (= node.kind :mesh) node.bounds-half node.bounds-center)
        (corner-hull (scene-nodes.matrix-of node.position node.rotation node.scale)
                     node.bounds-center node.bounds-half low high)))
    (when (<= (. low 1) (. high 1))
      (values [(/ (+ (. low 1) (. high 1)) 2) (/ (+ (. low 2) (. high 2)) 2) (/ (+ (. low 3) (. high 3)) 2)]
              [(/ (- (. high 1) (. low 1)) 2) (/ (- (. high 2) (. low 2)) 2) (/ (- (. high 3) (. low 3)) 2)]))))

(fn gltf? [path]
  (let [lower (path:lower)]
    (or (not= nil (lower:find "%.glb$")) (not= nil (lower:find "%.gltf$")))))

(fn model-file [cache nodes-of path]
  "Je Pfad einmal gelesen: {:by-name {name knoten} :center :half} (center und half nil ohne Netz)."
  (or (. cache path)
      ;; Nur glTF hat Knoten; eine .obj fragt die Engine gar nicht erst (sie meldete sonst „Szene nicht ladbar“).
      (let [nodes (or (and (gltf? path) (nodes-of path)) [])
            by-name {}]
        (each [_ node (ipairs nodes)]
          (when (= (. by-name node.name) nil) (tset by-name node.name node)))
        (let [(center half) (file-box nodes)
              entry {: by-name : center : half}]
          (tset cache path entry)
          entry))))

(fn reader-functions [cache nodes-of]
  "model-node (Knoten einer glb nach Namen) und model-bounds (Rahmen der ganzen Datei: center, half oder nil) für
  einen Leser von scene_nodes; beide aus demselben Lesen je Pfad. cache leert der Leser, wann er will."
  {:model-node (fn [path name] (. (model-file cache nodes-of path) :by-name name))
   :model-bounds (fn [path] (let [entry (model-file cache nodes-of path)] (values entry.center entry.half)))})

(fn body-offset [node turning?]
  "Formversatz eines Körpers am Knoten node (Entity mit Skalierung 1, die Größe des Knotens steckt in node.scale):
  die Mitte des Modells im Raum der Entity, drei Werte. Ohne Mitte (bounds-center 0) 0 0 0, damit Körper ohne
  Versatz den Weg der Körperwelt ohne Formversatz gehen; Reste unter einem Millionstel der Größe ebenso. Ein frei drehender
  Körper (turning?) nimmt bounds-center × scale (seine Lage spin übernimmt die ganze Drehung); jeder andere die
  Mitte in der Welt (node.center) zurückgedreht um die Hochachse, denn die Körperwelt dreht den Versatz nur um sie:
  So liegt die Form auch an einem geneigten Knoten um die Mitte des Bilds."
  (let [b (or node.bounds-center [0 0 0])
        s (or node.scale [1 1 1])
        half (or node.bounds-half [0 0 0])
        tiny (* 1e-6 (math.max 1 (math.abs (* (. half 1) (. s 1))) (math.abs (* (. half 2) (. s 2)))
                              (math.abs (* (. half 3) (. s 3)))))
        clean (fn [v] (if (< (math.abs v) tiny) 0 v))]
    (if (and (= (. b 1) 0) (= (. b 2) 0) (= (. b 3) 0))
        (values 0 0 0)
        (or turning? (not node.center))
        (values (clean (* (. b 1) (. s 1))) (clean (* (. b 2) (. s 2))) (clean (* (. b 3) (. s 3))))
        (let [p (or node.position [0 0 0])
              yaw (. (or node.rotation [0 0 0]) 2)
              dx (- (. node.center 1) (. p 1))
              dy (- (. node.center 2) (. p 2))
              dz (- (. node.center 3) (. p 3))
              c (math.cos yaw)
              sn (math.sin yaw)]
          (values (clean (- (* c dx) (* sn dz))) (clean dy) (clean (+ (* sn dx) (* c dz))))))))

(fn model-center [node]
  "Mitte des Modells am Knoten node in der Welt (drei Werte), um die Bereiche (zone, ladder, terrain, decal,
  scatter), das Wegnetz und die Messpunkte liegen: node.center, die Mitte des Rahmens mit Lage, Drehung und Größe des
  Knotens. Ohne Mitte (bounds-center 0 oder kein center) die Position selbst, damit Bereiche um den Ursprung Zahl
  für Zahl gleich bleiben; Reste unter einem Millionstel der Größe ebenso (wie body-offset)."
  (let [p (or node.position [0 0 0])
        b node.bounds-center
        c node.center]
    (if (or (not b) (not c) (and (= (. b 1) 0) (= (. b 2) 0) (= (. b 3) 0)))
        (values (. p 1) (. p 2) (. p 3))
        (let [s (or node.scale [1 1 1])
              half (or node.bounds-half [0 0 0])
              tiny (* 1e-6 (math.max 1 (math.abs (* (. half 1) (. s 1))) (math.abs (* (. half 2) (. s 2)))
                                    (math.abs (* (. half 3) (. s 3)))))
              shift (fn [k] (let [d (- (. c k) (. p k))] (if (< (math.abs d) tiny) 0 d)))
              dx (shift 1) dy (shift 2) dz (shift 3)]
          ;; Nur Reste: die Position selbst (auch eine -0 bleibt, wie sie ist).
          (if (and (= dx 0) (= dy 0) (= dz 0))
              (values (. p 1) (. p 2) (. p 3))
              (values (+ (. p 1) dx) (+ (. p 2) dy) (+ (. p 3) dz)))))))

{: file-box : model-file : reader-functions : body-offset : model-center}
