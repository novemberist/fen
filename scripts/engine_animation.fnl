;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Bewegungsabläufe,
;; Ebenen, Ereignisse, Verformungen, Knoten im Gerüst (Ort, Ausblenden, Anhängen, Folgen, gehaltene Posen).
;; Engine-Seite: src/engine/api_animation.f90.
(local c (require :engine_c))
(local {: made : text} (require :engine_base))

;; Ereignisse in Bewegungsabläufen seit dem letzten Schritt: Einträge 0 bis (animation-event-count) - 1.
(local event-entities (c.engine_animation_event_array 0))
(local event-kinds (c.engine_animation_event_array 1))

(fn each-animation-event [callback]
  "Ruft callback mit Entity und Art jedes Ereignisses in einem Bewegungsablauf auf, das seit dem letzten Schritt
  überschritten wurde (die Art ist eine Nummer, animation-event-kind nennt sie zum Namen). callback sollte eine vorab
  angelegte Funktion sein."
  (for [i 0 (- (c.engine_animation_event_count) 1)]
    (callback (. event-entities i) (. event-kinds i))))

(fn play [entity name loop? fade]
  "Startet den Bewegungsablauf mit diesem Namen (loop? nil oder true: endlos; false: einmal) und liefert seine
  Nummer; 0, wenn das Modell der Entity keinen solchen Ablauf hat. Ohne fade beginnt er sofort und von vorn. Mit
  fade (Sekunden) geht die Pose weich aus dem bisherigen Ablauf in den neuen über; läuft der gewünschte schon,
  geschieht nichts, der Aufruf darf dann in jedem Schritt stehen."
  (let [animation (c.engine_animation_find entity name)]
    (when (> animation 0)
      (if fade
          (c.engine_animation_blend entity animation (not= loop? false) fade)
          (c.engine_animation_play entity animation (not= loop? false))))
    animation))

(fn animation-name [entity animation]
  "Name des Bewegungsablaufs (bei einem aus einer Animationsquelle übernommenen Ablauf <Quelle>/<Ablauf>) oder nil,
  wenn es ihn nicht gibt."
  (let [name (text (c.engine_animation_name entity (or animation 0)))]
    (when (and name (not= name "")) name)))

(fn animation-source [entity animation]
  "Name der Animationsquelle eines übernommenen Ablaufs (Dateiname ohne Endung) oder nil bei den eigenen Abläufen des
  Modells und wenn es den Ablauf nicht gibt."
  (let [source (text (c.engine_animation_source entity (or animation 0)))]
    (when (and source (not= source "")) source)))

(fn animation-node-keys [entity animation node]
  "Die Schlüsselzeiten (Sekunden, aufsteigend, ohne doppelte) des Knotens mit der Nummer node (ab 0, wie in
  node-name) im Ablauf animation (ab 1): Ort, Drehung und Größe zusammen. Leer ohne Ablauf, Knoten oder Kanal. Legt eine
  Liste an: für Werkzeuge, nicht je Schritt."
  (let [count (c.engine_animation_node_keys entity (or animation 0) (or node 0))
        out []]
    (when (> count 0)
      (let [times (c.engine_animation_node_key_values)]
        (for [i 0 (- count 1)]
          (table.insert out (. times i)))))
    out))

;; Wegspur eines Ablaufs (Zeile root der <Quelle>.clips). Die Adresse des Ergebnisfelds ist fest; einmal geholt.
(var root-values nil)
(fn root-result [found]
  (when (= found 1)
    (when (not root-values) (set root-values (c.engine_animation_root_values)))
    (values (. root-values 0) (. root-values 1) (. root-values 2) (. root-values 3))))

(fn animation-root-delta [entity animation from to loop]
  "Weg der Wegspur des Ablaufs animation (ab 1) von der Zeit from bis to (Sekunden im Ablauf; mit loop über
  Runden): dx dy dz im Raum des Modells, wie er zur Zeit from blickt (Blick entlang +z), und die Gier dyaw (Bogenmaß).
  nil, wenn der Ablauf keinen Weg aus der Pose nimmt. Legt nichts an (je Schritt)."
  (root-result (c.engine_animation_root_delta entity (or animation 0) (or from 0) (or to 0) (not= loop false))))

(fn animation-root-at [entity animation seconds loop]
  "Wohin die Wegspur des Ablaufs nach seconds Sekunden ab seinem Anfang führt: x y z im Raum des Modells und die
  Gier; loop (Vorgabe true) zählt Runden, false hält am Ende an. nil ohne Spur. Für KI und Wegfindung (clip-destination)."
  (root-result (c.engine_animation_root_at entity (or animation 0) (or seconds 0) (not= loop false))))

;; Wertkurven eines Ablaufs (Zeilen curve der <Quelle>.clips).
(fn animation-curve-names [entity animation]
  "Die Namen der Wertkurven des Ablaufs animation (ab 1) in ihrer Folge (Nummer = Stelle, für
  animation-curve-value); leer ohne Ablauf oder Kurven. Legt eine Liste an: einmal je Ablauf, nicht je Schritt."
  (let [count (c.engine_animation_curve_count entity (or animation 0))]
    (fcollect [i 1 count] (text (c.engine_animation_curve_name entity (or animation 0) i)))))

(fn animation-curve-at [entity animation name seconds]
  "Wert der Wertkurve name des Ablaufs animation (ab 1) zur Zeit seconds (Sekunden im Ablauf; linear zwischen den
  Schlüsseln, außen gehalten) oder nil, wenn der Ablauf die Kurve nicht hat. Sucht den Namen über die Texte der Engine
  (keine Tabelle); im Graphen je Schritt animation_graphs.animation-curve."
  (let [count (c.engine_animation_curve_count entity (or animation 0))]
    (var found nil)
    (for [i 1 count &until found]
      (when (= (text (c.engine_animation_curve_name entity (or animation 0) i)) name) (set found i)))
    (when found (c.engine_animation_curve_value entity (or animation 0) found (or seconds 0)))))

(fn animation-root-motion [entity animation]
  "Was der Ablauf aus der Pose nimmt: Tabelle {:x :y :z :turn} (Wahrheitswerte) oder nil ohne Weg aus der Pose."
  (let [mask (c.engine_animation_root_motion entity (or animation 0))]
    (when (> mask 0)
      {:x (not= 0 (% mask 2)) :y (not= 0 (% (math.floor (/ mask 2)) 2)) :z (not= 0 (% (math.floor (/ mask 4)) 2))
       :turn (>= mask 8)})))

(fn find-morph [entity name]
  "Nummer der Verformung (Morph-Target) mit diesem Namen im Modell der Entity, oder nil."
  (let [number (c.engine_morph_find entity name)]
    (when (> number 0) number)))

(fn set-morph [entity which weight]
  "Hält das Gewicht einer Verformung fest: which ist ihr Name oder ihre Nummer (ab 1), weight 0 unverformt bis 1
  ganz verformt. Ohne weight gilt wieder, was der Bewegungsablauf vorgibt. Einen Namen, den das Modell nicht hat,
  übergeht die Funktion."
  (let [number (if (= (type which) :string) (find-morph entity which) which)]
    (when number
      (c.engine_set_morph entity number (or weight 0) (not= weight nil)))))

(local node-values (c.engine_node_matrix_values))

(fn node-position [entity node]
  "Der Ort des Knotens mit diesem Namen im Gerüst der Entity in der Welt (x, y, z), oder nil, wenn es ihn nicht
  gibt. Die ganze Matrix steht danach in engine.node-values (16 Zahlen ab 0, spaltenweise)."
  (when (c.engine_node_matrix entity node)
    (values (. node-values 12) (. node-values 13) (. node-values 14))))

(fn attach-node [child parent node x y z turn-x turn-y turn-z]
  "Hängt child an den Knoten node im Gerüst von parent (eine Waffe in die Hand). x, y, z und die Drehwinkel (im
  Bogenmaß) sind seine Lage im Raum des Knotens; ohne Angabe sitzt es genau im Knoten."
  (c.engine_attach_node child parent node (or x 0) (or y 0) (or z 0) (or turn-x 0) (or turn-y 0) (or turn-z 0)))

(local reach-states [:leads :held :circle :lost])

(fn reach [figure node target ?o]
  "Führt den Knoten node im Gerüst von figure an ein Ziel (die Hand an einen Punkt): Die Kette aus ihm, seinem
  Elternknoten und dessen Elternknoten stellt sich nach jeder Pose so, dass er im Ziel liegt. target ist eine Entity
  (dann liegt das Ziel in ihrem Raum, mit :node name im Raum dieses Knotens ihres Gerüsts, um :offset [x y z]
  versetzt) oder nil (dann nennt :point [x y z] einen Ort in der Welt). Weitere Einstellungen: :pole [x y z] (die
  Richtung im Raum des Modells, zu der der Ellbogen zeigt; sonst bleibt er auf der Seite der Pose), :weight (0 bis
  1, Vorgabe 1), :turn (Anteil, zu dem node die Drehung des Ziels annimmt, Vorgabe 0) mit :angles [x y z] (Drehung
  des Ziels in seinem Raum, Bogenmaß), :soft (weiches Stück vor der vollen Streckung, Vorgabe 0.05), :middle und
  :root (Namen, wenn die Kette nicht aus den beiden Elternknoten besteht). Wahr, wenn die Führung steht. Läuft
  beim Einrichten, nicht je Schritt."
  (let [o (or ?o {})
        place (or (if target o.offset o.point) [])
        angles (or o.angles [])
        made? (c.engine_reach figure node (or o.middle "") (or o.root "") (or target -1) (or o.node "")
                              (or (. place 1) 0) (or (. place 2) 0) (or (. place 3) 0)
                              (or (. angles 1) 0) (or (. angles 2) 0) (or (. angles 3) 0))]
    (when made?
      (when o.weight (c.engine_reach_set_weight figure node o.weight))
      (when o.pole (c.engine_reach_set_pole figure node (. o.pole 1) (. o.pole 2) (. o.pole 3)))
      (when o.turn (c.engine_reach_set_facing figure node o.turn))
      (when o.soft (c.engine_reach_set_softness figure node o.soft)))
    made?))

(fn reach-weight [figure node]
  "Das Gewicht der Führung am Knoten node, oder nil, wenn es sie nicht gibt."
  (let [weight (c.engine_reach_weight figure node)]
    (when (>= weight 0) weight)))

(fn reach-distance [figure node]
  "Wie weit der geführte Knoten in diesem Schritt von seinem Ziel liegt; nil, wenn es die Führung nicht gibt oder
  sie ruht."
  (let [gap (c.engine_reach_distance figure node)]
    (when (>= gap 0) gap)))

(fn reach-shown-distance [figure node]
  "Für Prüfungen: der größte Abstand zwischen Knoten und Ziel in den Bildern seit dem letzten Aufruf, gemessen an
  dem, was gezeichnet wurde; nil, wenn seither kein Bild beide zeigte."
  (let [gap (c.engine_reach_shown_distance figure node)]
    (when (>= gap 0) gap)))

(fn reach-state [figure node]
  "Was die Führung am Knoten node tut: :leads (sie führt), :held (sie ruht, weil die Pose gehalten ist), :circle
  (sie ruht, weil ihr Ziel an der Kette selbst hängt), :lost (ihr Ziel fehlt); nil, wenn es sie nicht gibt."
  (. reach-states (c.engine_reach_state figure node)))

(fn model-nodes [entity]
  "Die Knoten im Gerüst des Modells der Entity als Liste von Tabellen (Eltern vor Kindern): name, parent (Stelle in
  der Liste oder nil) und properties (Schlüssel zu Text: die frei benannten Eigenschaften des Knotens aus der Datei,
  Schlüssel mit Bindestrich wie bei scene-nodes). Leer ohne bewegtes Modell. Läuft beim Anlegen, nicht je Schritt."
  (let [nodes []]
    (for [index 0 (- (c.engine_node_count entity) 1)]
      (let [parent (c.engine_node_parent entity index)
            node {:name (or (text (c.engine_node_name entity index)) "")
                  :parent (when (>= parent 0) (+ parent 1))
                  :properties {}}
            lines (text (c.engine_node_properties entity index))]
        (when lines
          (each [key value (lines:gmatch "([^=\n]+)=([^\n]*)")]
            (tset node.properties (key:gsub "_" "-") value)))
        (table.insert nodes node)))
    nodes))

;; Blender exportiert diese Eigenschaften als Texte; die Schlüssel werden in model-nodes vereinheitlicht.
(fn grip-vector [text]
  (when (= (type text) :string)
    (let [(a b c) (text:match "^%s*([^%s]+)%s+([^%s]+)%s+([^%s]+)%s*$")
          x (tonumber a) y (tonumber b) z (tonumber c)]
      (when (and x y z (= x x) (= y y) (= z z)
                 (< (math.abs x) math.huge) (< (math.abs y) math.huge) (< (math.abs z) math.huge))
        (values x y z)))))

(fn attach-grip [child parent name]
  "Hängt child an den gleichnamigen Knoten von parent: grip-position und grip-turn am Knoten von child nennen
  Versatz und Drehung im Raum des Halterknotens (je drei Zahlen als Text, Drehung im Bogenmaß).
  Wahr erst nach tatsächlicher Bindung; bei Selbstbindung, fehlenden Knoten, schlechten Eigenschaften oder vollem
  Bindungsvorrat falsch und die bisherige Bindung unverändert. Nicht je Schritt."
  (var attached false)
  (when (and child parent (not= child parent) (= (type name) :string) (c.engine_node_matrix parent name))
    (each [_ node (ipairs (model-nodes child)) &until attached]
      (when (= node.name name)
        (let [(x y z) (grip-vector node.properties.grip-position)
              (ax ay az) (grip-vector node.properties.grip-turn)]
          (when (and x ax)
            (set attached (c.engine_try_attach_node child parent name x y z ax ay az)))))))
  attached)

{:pose-transition-capacity c.engine_pose_transition_capacity
 :pose-transition c.engine_pose_transition
 :restore-pose-transition c.engine_pose_transition_restore
 : attach-grip : play
 :stop-animation (fn [entity] (c.engine_animation_play entity 0 false))
 :play-animation c.engine_animation_play
 :find-animation c.engine_animation_find
 :animation-count c.engine_animation_count
 : animation-name
 : animation-source
 : animation-node-keys
 : animation-root-delta
 : animation-root-at
 : animation-root-motion
 :animation-pace c.engine_animation_pace
 : animation-curve-names
 : animation-curve-at
 :animation-curve-value c.engine_animation_curve_value
 :animation-duration c.engine_animation_duration
 :animation-time c.engine_animation_time
 :animation-boundary c.engine_animation_boundary_time
 :set-animation-boundary c.engine_animation_boundary
 :set-animation-time c.engine_animation_set_time
 :set-animation-speed c.engine_animation_set_speed
 :current-animation c.engine_animation_current
 :add-animation-event (fn [entity animation seconds name]
                        (made (c.engine_animation_event_add entity animation seconds name)))
 :animation-event-kind c.engine_animation_event_kind
 :animation-event-count c.engine_animation_event_count
 : each-animation-event
 : find-morph
 : set-morph
 :morph-count c.engine_morph_count
 : node-position
 : node-values
 ;; Einzelne Knoten eines Modells ausblenden, je Entity: die starren Teile am Knoten und an allem darunter, im
 ;; Bild und in der Schattenkarte. Wahr, wenn es Gerüst und Knoten gibt.
 :set-node-visible (fn [entity node visible] (c.engine_node_set_visible entity node (not= visible false)))
 ;; true oder false; nil ohne Gerüst oder Knoten. Gefragt ist der Knoten selbst, nicht seine Elternknoten.
 :node-visible? (fn [entity node]
                  (let [state (c.engine_node_visible entity node)]
                    (when (>= state 0) (= state 1))))
 : attach-node
 ;; Wie attach-node, mit Erfolgsmeldung: false ohne Gerüst, Knoten oder Platz; die bisherige Bindung bleibt dann.
 :try-attach-node (fn [child parent node x y z turn-x turn-y turn-z]
                    (c.engine_try_attach_node child parent node (or x 0) (or y 0) (or z 0)
                                              (or turn-x 0) (or turn-y 0) (or turn-z 0)))
 ;; Die Umkehrung: Ein Knoten im Gerüst von figure folgt einer anderen Entity (einem Glied); gelöst bleibt die Pose stehen.
 :drive-node c.engine_drive_node
 :release-node c.engine_release_node
 :release-nodes c.engine_release_nodes
 ;; Der Weg zurück zum Ablauf: Die gehaltene Pose geht über seconds Sekunden in den laufenden Ablauf über.
 :release-pose (fn [figure seconds] (c.engine_release_pose figure (or seconds 0)))
 ;; Stellt figure an den Ort, um die Hochachse auf yaw gedreht; ihre gehaltene Pose bleibt in der Welt stehen.
 :place-under-pose (fn [figure x y z yaw] (c.engine_place_under_pose figure x y z (or yaw 0)))
 :pose-held? c.engine_pose_held
 ;; Hält die Pose des Augenblicks fest (ohne Glied); release-pose blendet danach aus ihr in das, was dann gilt.
 :keep-pose c.engine_pose_keep
 ;; Die Hand an einen Punkt führen (eine Kette aus zwei Knochen, benannt nach ihrem Endknoten).
 : reach
 :set-reach-weight c.engine_reach_set_weight
 :set-reach-pole (fn [figure node x y z] (c.engine_reach_set_pole figure node (or x 0) (or y 0) (or z 0)))
 :set-reach-turn c.engine_reach_set_facing
 :set-reach-softness c.engine_reach_set_softness
 :set-reach-point c.engine_reach_set_point
 : reach-weight
 : reach-distance
 : reach-shown-distance
 : reach-state
 :reach-count c.engine_reach_count
 :release-reach c.engine_release_reach
 :release-reaches c.engine_release_reaches
 : model-nodes}
