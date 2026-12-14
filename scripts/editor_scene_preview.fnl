;; Vorschau der Komponenten in der Szenenansicht (Szenenreiter). Für die gewählte Entity zeichnet
;; die Ansicht, was die Felder ihrer Komponenten bedeuten, als Hilfslinien: Kapsel der Spielfigur und des NPC,
;; Reichweite eines Gegenstands, Endlage und Weg eines Movers, Ziel, Rundgang oder Umkreis eines NPC, Reichweiten der
;; Komponente audio, Bereich und begehbare Zellen eines Wegnetzes. Was je Komponente gezeichnet wird, steht nicht hier,
;; sondern als Angabe :preview im Kopf ihrer Form component (Spielkomponenten, auch die eines Projekts) oder in
;; component_preview.ENGINE (Komponenten der Engine); dieser Teil prüft die Angabe (das Spiel legt sie ungeprüft ab),
;; liest Werte und Lage und zeichnet über die Debug-Linien der Engine. Gezeigt wird nur die Auswahl (wie die Gizmos in
;; Godot und Unity); das Wegnetz zusätzlich, solange „Anzeigen → Hilfslinien → Wegnetz“ an ist.
;;
;; Werte: in dieser Sitzung gesetzt (values, eine Liste unverändert), sonst aus der Datei (texts, nach dem Schema
;; gelesen), sonst die Vorgabe; so folgt die Vorschau jedem Feld im Inspektor und Strg+Z sofort. Lage und Drehung der
;; Laufzeit-Entity (folgt dem Griff schon beim Ziehen), ohne Entity die des Knotens.
;;
;; Wegnetz wie das Spiel (scene_navigation): immer die erste Marke mit navigation (eine weitere gewählt: nur ihr Rahmen
;; blass und die Meldung des Spiels), Bereich aus scene_navigation.plan, dann start-nav und je Schritt eine Portion
;; (advance-nav, wie im Spiel), am Ende die Leitern der Szene (areas.ladders, vor keep), die Türen der Mover
;; (movers.door-box aus den Feldern der Datei) und keep. Bis dahin zeigt die Ansicht das bisherige Netz und die
;; Statuszeile, wie weit der Bau ist. Neu gebaut wird nach jeder Änderung des Dokuments, aber erst, wenn keine
;; Maustaste gehalten ist (ein
;; Zahlenfeld schreibt beim Ziehen je Schritt, der Griff erst beim Loslassen). Ohne Marke wird das Netz geleert. Die
;; Zellen zeigt die Debug-Ansicht :nav um die Mitte des Blicks (set-debug-nav-area; was sie aus Kostengründen nicht zeigt,
;; begrenzt ein weißer Doppelrahmen).
;;
;; Ruhelage: Eine Figur mit PlayerFigure oder Npc und einem Modell mit Abläufen, aber ohne Zeile animation, bekommt im
;; Editor den mitgelieferten Graphen (assets/animations/player.animgraph, Stehpose idle), wie ihn das Spiel nimmt;
;; passt er nicht zum Modell, meldet der Editor es einmal wie das Spiel.
;;
;;   (preview.draw record helper-nav)   ; je Schritt in der Ansicht; liefert eine Meldung oder nil
;;   (preview.counts)                   ; was der letzte Schritt gezeichnet hat: {:line :box :sphere :point :cells :sum}
;;   (preview.nav-builds)               ; Zahl der fertigen Bauten des Wegnetzes und Fortschritt des laufenden (0 bis 1)
(local engine (require :engine))
(local {: t} (require :lang))
(local model (require :ui_widgets_editor_model))
(local scene-edit (require :scene_edit))
(local ct (require :component_types))
(local cv (require :component_values))
(local shapes (require :component_preview))
(local navigation (require :scene_navigation))
(local graphs (require :animation_graphs))
(local areas (require :areas))
(local model-bounds (require :model_bounds))

;; Mitgelieferter Graph der Figuren (player_figure.fnl, npcs.fnl).
(local FIGURE-GRAPH "assets/animations/player.animgraph")

;; Zähler des letzten Schritts (sum: Summe der Quadrate der Lagen und Maße ohne Farben, ändert sich mit jedem Feld,
;; das die Formen bewegt oder größer macht) und Stand des Wegnetzes; übersteht F5 nicht absichtlich.
(local counted {:line 0 :box 0 :sphere 0 :point 0 :cells 0 :sum 0})
(local nav {:signature nil :builds 0 :shown false})
;; Entities, denen die Vorschau den Graphen der Ruhelage gegeben hat, mit ihrem Modell.
(local posed {})
;; Figuren, die die Vorschau aufrecht gestellt hat (Neigung wie im Spiel, editor-small-17).
(local uprighted {})
;; Einmalige Meldungen (Schlüssel) und Meldungen, die noch auszugeben sind (eine je Schritt).
(local told {})
(local pending [])
;; Geprüfte Angaben :preview je Schema (schwach): true oder der Grund.
(local checked (setmetatable {} {:__mode :k}))

(fn tell [key text]
  (when (not (. told key))
    (tset told key true)
    (table.insert pending text)))

(fn line [a b c d e f r g bl]
  (engine.draw-line a b c d e f r g bl 0))

(fn tilted-box [x y z hx hy hz yaw pitch roll r g b]
  "Kanten eines Quaders mit der ganzen Drehung (Folge z, x, y wie die Entity)."
  (let [(cy sy) (values (math.cos yaw) (math.sin yaw))
        (cx sx) (values (math.cos pitch) (math.sin pitch))
        (cz sz) (values (math.cos roll) (math.sin roll))
        corner (fn [u v w]
                 ;; z, dann x, dann y
                 (let [x1 (- (* cz u) (* sz v)) y1 (+ (* sz u) (* cz v)) z1 w
                       y2 (- (* cx y1) (* sx z1)) z2 (+ (* sx y1) (* cx z1)) x2 x1
                       x3 (+ (* cy x2) (* sy z2)) z3 (+ (- (* sy x2)) (* cy z2))]
                   (values (+ x x3) (+ y y2) (+ z z3))))]
    (each [_ [a b2] (ipairs [[[-1 -1 -1] [1 -1 -1]] [[1 -1 -1] [1 -1 1]] [[1 -1 1] [-1 -1 1]] [[-1 -1 1] [-1 -1 -1]]
                             [[-1 1 -1] [1 1 -1]] [[1 1 -1] [1 1 1]] [[1 1 1] [-1 1 1]] [[-1 1 1] [-1 1 -1]]
                             [[-1 -1 -1] [-1 1 -1]] [[1 -1 -1] [1 1 -1]] [[1 -1 1] [1 1 1]] [[-1 -1 1] [-1 1 1]]])]
      (let [(ax ay az) (corner (* hx (. a 1)) (* hy (. a 2)) (* hz (. a 3)))
            (bx by bz) (corner (* hx (. b2 1)) (* hy (. b2 2)) (* hz (. b2 3)))]
        (line ax ay az bx by bz r g b)))))

(fn emit [kind a b c d e f g h i j k l]
  (tset counted kind (+ 1 (. counted kind)))
  (set counted.sum (+ counted.sum
                      (case kind
                        :line (+ (* a a) (* b b) (* c c) (* d d) (* e e) (* f f))
                        :box (+ (* a a) (* b b) (* c c) (* d d) (* e e) (* f f) (* g g) (* (or k 0) (or k 0))
                                (* (or l 0) (or l 0)))
                        :sphere (+ (* a a) (* b b) (* c c) (* d d))
                        :point (+ (* a a) (* b b) (* c c) (* d d))
                        _ 0)))
  (case kind
    :line (line a b c d e f g h i)
    :box (if (and (= (or k 0) 0) (= (or l 0) 0))
             (engine.draw-box a b c d e f g h i j 0)
             (tilted-box a b c d e f g k l h i j))
    :sphere (engine.draw-sphere a b c d e f g 0)
    :point (engine.draw-point a b c d e f g 0)))

(fn schema-field [name field]
  (if (: name :match "^%u")
      (let [schema (ct.schema-of name)] (and schema (. schema.by-name field)))
      (cv.field-of name field)))

(fn value-of [entry name field]
  "Der Wert eines Felds: gesetzt (eine Liste unverändert), sonst der Text der Datei nach dem Schema gelesen, sonst die
  Vorgabe."
  (let [given (. entry.values field)
        text (or (. entry.texts field) (. entry.texts (pick-values 1 (field:gsub "-" "_"))))
        spec (schema-field name field)]
    (if (not= given nil) given
        (and (= (type text) :string) (not= text "") spec)
        (let [read (cv.from-text spec text)]
          (if (= read nil) spec.default read))
        (and spec (not= spec.default nil)) spec.default
        nil)))

(fn node-of [record key]
  (var found nil)
  (each [_ node (ipairs (or (and record.instance record.instance.nodes) [])) &until found]
    (when (= node.key key) (set found node)))
  found)

(fn place-of [record key node]
  "Lage für die Formen: Ort und Drehung der Laufzeit-Entity (sonst des Knotens), Rahmen mal Skalierung, ob ein Modell
  da ist, Boden darunter."
  (let [entity (scene-edit.entity-of-key record key)
        slot (and entity (engine.alive? entity) (engine.slot entity))
        position (or (and node node.position) [0 0 0])
        rotation (or (and node node.rotation) [0 0 0])
        bounds (or (and node node.bounds-half) [0.5 0.5 0.5])
        ;; Die Größe der Laufzeit-Entity folgt dem Skaliergriff schon im Zug (der Knoten erst am Ende); die Formen
        ;; zeichnen damit auch während des Zugs die neue Hülle (Rahmen der Reflexionsprobe). Sonst gilt der Knoten.
        scale (if (and slot (engine.gizmo-dragging?))
                  [(. engine.stretch-x slot) (. engine.stretch-y slot) (. engine.stretch-z slot)]
                  (or (and node node.scale) [1 1 1]))
        properties (or (and node node.properties) {})]
    {:x (if slot (. engine.position-x slot) (. position 1))
     :y (if slot (. engine.position-y slot) (. position 2))
     :z (if slot (. engine.position-z slot) (. position 3))
     :pitch (if slot (. engine.rotation-x slot) (. rotation 1))
     :yaw (if slot (. engine.rotation-y slot) (. rotation 2))
     :roll (if slot (. engine.rotation-z slot) (. rotation 3))
     :half [(* (. bounds 1) (math.abs (. scale 1))) (* (. bounds 2) (math.abs (. scale 2)))
            (* (. bounds 3) (math.abs (. scale 3)))]
     ;; 7.1 von components-uniform: die Kapsel von PlayerFigure und Npc wächst wie im Spiel mit dem geometrischen Mittel.
     :size (math.pow (math.abs (* (. scale 1) (. scale 2) (. scale 3))) (/ 1 3))
     ;; Mitte des Modells vom Ort aus (Formversatz wie scenes.add-body), nur wenn sie neben dem Ursprung liegt.
     ;; Netzkörper nehmen keinen Versatz (Körperwelt), ihre Formen bleiben am Ort.
     :offset (let [body properties.body
                   (ox oy oz) (if (and node (not= body "mesh") (not= body "guided-mesh"))
                                  (model-bounds.body-offset node false)
                                  (values 0 0 0))]
               (when (or (not= ox 0) (not= oy 0) (not= oz 0)) [ox oy oz]))
     ;; Wie npcs mit :settle: Boden unter der Mitte, höchstens 4 m tiefer, die eigene Entity ausgenommen.
     :ground (fn [x y z] (engine.floor-under x y z 4 (if slot entity nil)))}))

(fn resolver [record]
  "Kennung → Ort (x y z); nil, wenn das Dokument sie nicht kennt; false, wenn sie noch nicht aufgestellt ist."
  (let [data (and record.doc record.doc.data)]
    (fn [key]
      (if (not (and data data.by-key (. data.by-key key))) nil
          (let [(x y z) (scene-edit.key-position record key)]
            (if x (values x y z) false))))))

(fn label-of [name]
  (let [schema (if (: name :match "^%u") (ct.schema-of name) (cv.component name))]
    (or (and schema schema.label) name)))

;;; Angabe :preview einer Spielkomponente prüfen

(fn read-source [source]
  (let [path (if (= (type source) :string) (source:gsub "^@" "") nil)
        candidates (if path [path (pick-values 1 (engine.workspace-file path)) (engine.asset-file path)] [])]
    (var text nil)
    (each [_ file (ipairs candidates) &until text]
      (let [handle (and (= (type file) :string) (io.open file "rb"))]
        (when handle
          (set text (handle:read "*a"))
          (handle:close))))
    (values text path)))

(fn preview-line [source name]
  "Datei:Zeile der Angabe :preview der Form (component name …) oder nur die Datei."
  (let [(text path) (read-source source)
        start (and text (text:find (.. "(component " name) 1 true))
        at (and start (text:find ":preview" start true))]
    (if at
        (let [(_ breaks) (string.gsub (text:sub 1 at) "\n" "")] (.. path ":" (+ breaks 1)))
        (or path "?"))))

(fn usable-spec [name schema]
  "Die Formen der Komponente, geprüft; eine falsche Angabe einer Spielkomponente meldet sich einmal mit Datei und
  Zeile, und nur ihre Vorschau entfällt (Schema und Felder im Inspektor bleiben)."
  (let [spec (shapes.spec-of name schema)]
    (if (or (not spec) (not schema) (. shapes.ENGINE name)) spec
        (let [known (. checked schema)]
          (when (= known nil)
            (let [why (shapes.problem spec schema.by-name)]
              (tset checked schema (or why true))
              (when why
                (tell (.. "preview " name " " why)
                      (t :app.scene.preview_invalid {:where (preview-line schema.source name) :component name
                                                     :reason why})))))
          (when (= (. checked schema) true) spec)))))

;;; Wegnetz

(fn first-navigation [record]
  "Die erste Marke mit navigation (wie scene_navigation.settle)."
  (accumulate [found nil _ node (ipairs (or (and record.instance record.instance.nodes) [])) &until found]
    (let [p node.properties]
      (when (and p (not= p.navigation nil) (not= p.navigation false)) node))))

(fn announce-doors [record cell]
  "Meldet die Türen unter den Movern der Szene an wie movers.announce-doors im Spiel (derselbe Rahmen,
  movers.door-box), aus den Feldern der Datei und der Lage der Entity im Editor; eine verschlossene Tür gesperrt. Ohne
  Lauf der Mover steht jede Tür zu (wie im Spiel beim Anmelden). Merkt die Zahl der Türen (nav-doors)."
  (let [movers (require :movers)]
    (set nav.doors (accumulate [count 0 _ node (ipairs (or (and record.instance record.instance.nodes) []))]
      (let [(block _) (and node.key (model.block-of record.doc.data node.key))
            entry (and block block.by-component (. block.by-component :Mover))
            entity (and entry node.entity (engine.alive? node.entity) node.entity)
            place (and entity (engine.slot entity))]
        (if (not place) count
            (let [field (fn [name] (value-of entry :Mover name))
                  it {:entity entity :mode (tostring (or (field :mode) "loop"))
                      :swing (or (tonumber (field :swing)) 0) :dx (or (tonumber (field :dx)) 0)
                      :dy (or (tonumber (field :dy)) 0) :dz (or (tonumber (field :dz)) 0)
                      :home-x (. engine.position-x place) :home-y (. engine.position-y place)
                      :home-z (. engine.position-z place) :home-yaw (. engine.rotation-y place)}
                  ;; Wie scenes.arrive im Spiel: ohne eigenen Körper ein Rahmen aus Modell und Skalierung.
                  half (let [(hx hy hz) (engine.body-half entity)
                             bounds (or node.bounds-half [0.5 0.5 0.5])
                             scale (or node.scale [1 1 1])]
                         (if (> (+ hx hy hz) 0) [hx hy hz]
                             (or node.model (. (or node.properties {}) :model))
                             [(* (. bounds 1) (math.abs (. scale 1))) (* (. bounds 2) (math.abs (. scale 2)))
                              (* (. bounds 3) (math.abs (. scale 3)))]
                             [0 0 0]))
                  ;; Mitte wie im Spiel: mit Körper die Mitte des Blatts (movers.leaf-home), ohne die des Modells.
                  center (let [(hx hy hz) (engine.body-half entity)]
                           (when (= (+ hx hy hz) 0)
                             (let [(cx cy cz) (model-bounds.model-center node)] [cx cy cz])))
                  (x0 y0 z0 x1 y1 z1) (movers.door-box it cell half center)
                  made (and x0 (engine.nav-door x0 y0 z0 x1 y1 z1))
                  ;; -1: keine Verbindung im Rahmen.
                  id (and made (> made 0) made)]
              (when (and id (field :locked)) (engine.set-nav-door-locked id true))
              (if id (+ count 1) count))))))))

(fn start-nav [record node]
  "Beginnt das Wegnetz wie das Spiel (scene_navigation): Bereich und Einstellungen aus plan, ohne watch (der Editor führt
  nichts aus); gebaut wird in Portionen (nav-advance)."
  (let [(x z half options) (navigation.plan record.instance node)
        cells (engine.start-nav x z half options.cell options.top options.climb options.radius options.headroom false)]
    (set nav.options options)
    (set nav.record record)
    ;; Ein Rahmen ohne Fläche leert nur (start-nav liefert 0): nichts zu bauen.
    (set nav.building (> cells 0))
    (set nav.next-half (when (> cells 0) half))
    (when (= cells 0) (set nav.half nil))))

(fn nav-advance [cells]
  "Eine Portion des Wegnetzes (cells Zellen, sonst die Vorgabe); ist es fertig, im Sammelblock die Leitern der Szene,
  die Türen der Mover, dann keep (wie npcs.register-nav)."
  (when nav.building
    (let [state (engine.advance-nav cells)
          options nav.options]
      (when (= state 2)
        (engine.begin-nav-update)
        (each [_ ladder (ipairs areas.ladders)]
          (let [{: bottom : top} ladder]
            (engine.nav-ladder (. bottom 1) (. bottom 2) (. bottom 3) (. top 1) (. top 2) (. top 3))))
        (announce-doors nav.record options.cell)
        (when options.keep (engine.keep-nav (. options.keep 1) (. options.keep 2) (. options.keep 3)))
        (engine.end-nav-update)
        (set nav.building false)
        (set nav.half nav.next-half)
        (set nav.builds (+ nav.builds 1))))))

(fn empty-nav []
  "Leert das Netz für eine Szene ohne Marke."
  (engine.clear-nav)
  (set nav.building false)
  (set nav.doors 0)
  (set nav.half nil))

(fn view-ground [record level]
  "Der Punkt, den die Mitte der Ansicht auf der Höhe level trifft (Blickstrahl vom Auge durch das Ziel); blickt die
  Kamera nicht nach unten, das Ziel selbst."
  (let [camera (or record.camera {})
        [ex ey ez] (or camera.eye [0 10 10])
        [tx ty tz] (or camera.target [0 0 0])
        dy (- ty ey)]
    (if (< dy -1e-6)
        (let [k (/ (- level ey) dy)]
          (values (+ ex (* k (- tx ex))) level (+ ez (* k (- tz ez)))))
        (values tx level tz))))

(fn nav-step [record want helper]
  "Netz bauen, wenn es gezeigt werden soll, sich das Dokument seit dem letzten Bau geändert hat und keine Maustaste
  gehalten ist; ohne Marke leeren; Bereich und Debug-Ansicht :nav stellen."
  (let [first (when (or want helper) (first-navigation record))
        shown (if first true false)]
    (if first
        (when (not (engine.mouse-down? :left))
          (let [signature (.. (tostring record.path) "|" (tostring record.last-revision) "|" (tostring first.key))]
            (when (not= signature nav.signature)
              (set nav.signature signature)
              (start-nav record first)
              ;; Wie das Spiel: ein kleines Netz (bis 128 × 128 Zellen) steht sofort, ein größeres entsteht in Portionen.
              (nav-advance (* 2 128 128)))))
        (or want helper)
        (when (not= nav.signature :empty)
          (set nav.signature :empty)
          (empty-nav)))
    ;; Der laufende Bau geht auch während eines Zugs weiter; nur ein neuer beginnt erst nach dem Loslassen.
    (nav-advance)
    (when (not= shown (engine.debug-view? :nav))
      (engine.set-debug-view :nav shown))
    (if (and shown nav.half)
        (let [(x y z) (view-ground record (. first.position 2))]
          (engine.set-debug-nav-area x y z (* 1.5 nav.half)))
        (engine.set-debug-nav-area 0 0 0 0))
    (set nav.shown shown)))

;;; Ruhelage

(fn pose-message [node figure? model-path found wanted present]
  (let [who (if figure? (.. "Spielfigur '" (tostring node.name) "' (" model-path "): ")
                (.. "Npc an '" (tostring node.name) "': "))]
    (if (= (length present) 0)
        (.. who (if figure?
                    "das Modell hat keine Abläufe; die Figur steht in ihrer Ruhelage (ein Modell mit Abläufen nehmen)"
                    (.. "das Modell " model-path " hat keine Abläufe; der NPC steht in seiner Ruhelage"
                        " (ein Modell mit Abläufen nehmen)")))
        (.. who "Graph " FIGURE-GRAPH " nennt keinen Ablauf des Modells" (if figure? "" (.. " " model-path))
            "; erwartet: " (table.concat wanted ", ") "; vorhanden: " (table.concat present ", ")
            " (eigenen Graphen mit animation graph=… nennen)"))))

(fn pose-figures [record]
  "Ruhelage (siehe oben): mitgelieferter Graph für Figuren ohne Zeile animation; zurück, wenn die Bedingung entfällt."
  (each [_ node (ipairs (or (and record.instance record.instance.nodes) []))]
    ;; Der Editor stellt Spielkomponenten nicht auf (kein type am Knoten): Sie stehen im Block des Dokuments.
    (let [entity node.entity
          p (or node.properties {})
          (block _) (if node.key (model.block-of record.doc.data node.key) nil)
          by (and block block.by-component)
          figure? (and by (. by :PlayerFigure) true)
          figure (and by (or figure? (. by :Npc)) true)]
      ;; Aufrecht wie im Spiel: Von der Drehung gilt nur die um die Hochachse; die Neigung (x, z)
      ;; bleibt in der Datei, die Ansicht zeigt die Figur, wie sie im Spiel steht. Das Feld rotation trägt dafür ein
      ;; dauerhaftes Zeichen mit Hinweis (figure-tilt).
      ;; Fällt die Figur weg (Komponente entfernt), gilt wieder die ganze Drehung des Knotens: Das Nachziehen der Zeile
      ;; setzt die Lage einer bestehenden Entity nicht neu.
      (when (and (not figure) entity (. uprighted entity))
        (tset uprighted entity nil)
        (when (and (engine.alive? entity) (= (type node.rotation) :table) (not node.parent))
          (engine.set-rotation entity (. node.rotation 1) (. node.rotation 2) (. node.rotation 3))))
      ;; Eine Figur an einem Eltern (parent) bleibt, wie sie ist: Die Bindung setzte die Weltlage im nächsten Schritt
      ;; aus der lokalen zurück.
      (when (and figure entity (not node.parent) (engine.alive? entity))
        (tset uprighted entity true))
      (when (and figure entity (not node.parent) (engine.alive? entity))
        ((. (require :controllers) :upright) entity))
      (when (and entity (engine.alive? entity))
        (let [wanted (and figure node.used-model (= (. by :animation) nil)
                          (or (= p.animation nil) (= p.animation ""))
                          (or (= p.animation-graph nil) (= p.animation-graph "")))
              had (. posed entity)]
          (if (and wanted (not= had node.used-model))
              (let [(found expected present) (graphs.clip-coverage entity FIGURE-GRAPH)]
                (tset posed entity node.used-model)
                (if (and found (> found 0))
                    (graphs.set-animation-graph entity FIGURE-GRAPH)
                    (and found (= found 0))
                    (tell (.. "pose " (tostring node.name) " " node.used-model)
                          (pose-message node figure? node.used-model found expected (or present [])))))
              (and (not wanted) had)
              (do (when (not p.animation-graph) (graphs.clear-animation-graph entity))
                  (tset posed entity nil))))))))

(fn figure-tilt [record unit]
  "Die Neigung einer Figur aus der Datei (Drehung um x oder z in Grad, ungleich 0) oder nil: PlayerFigure und Npc
  stehen im Spiel aufrecht (controllers.upright), der Editor zeigt sie so wie das Spiel. Eine Figur mit parent bleibt,
  wie die Datei sagt (pose-figures rührt sie nicht an); ein Kind einer Vorlage ist keine Figur dieses Blocks. Die
  Szene zeigt am Feld rotation ein Zeichen, solange eine Neigung gilt. Ob eine Eltern
  gilt, entscheidet derselbe aufgestellte Knoten wie in pose-figures (`node.parent`): Eine Zeile parent mit einem
  Verweis, den die Szene nicht auflöst, hängt die Figur nicht an, sie steht aufrecht und trägt das Zeichen.
  Ohne aufgestellten Knoten zählt die Zeile."
  (when (and record unit record.doc)
    (let [(block inner) (model.block-of record.doc.data unit)
          by (and block (not inner) block.by-component)
          entry (and by (. by :transform))
          rotation (and entry (. entry.values :rotation))
          node (node-of record unit)
          attached (if node (not= nil node.parent) (not= nil (and by (. by :parent))))]
      (when (and by (not attached) (or (. by :PlayerFigure) (. by :Npc))
                 (= (type rotation) :table)
                 (> (+ (math.abs (or (. rotation 1) 0)) (math.abs (or (. rotation 3) 0))) 1e-6))
        rotation))))

;;; Schritt
(fn draw [record helper]
  "Zeichnet die Vorschau der Auswahl (siehe oben). helper: ob die Hilfslinie Wegnetz an ist. Liefert eine Meldung
  (ungültige Angabe :preview, Graph passt nicht, weitere Marke mit navigation, unbekannte Kennungen; jede einmal) oder
  nil."
  (each [kind (pairs counted)] (tset counted kind 0))
  ;; Auch nach einem Neuaufstellen (F6) bei gleicher Fassung (sonst stünden neue Entities geneigt).
  (when (or (not= nav.posed-record record) (not= nav.posed-revision record.last-revision)
            (not= nav.posed-structure (scene-edit.structure-version record)))
    (set nav.posed-record record)
    (set nav.posed-revision record.last-revision)
    (set nav.posed-structure (scene-edit.structure-version record))
    (pose-figures record))
  (let [key (and record record.selected)
        (block _) (and key (model.block-of record.doc.data key))
        node (and block (node-of record key))
        place (and block (place-of record key node))
        resolve (and block (resolver record))
        first (and block block.by-component block.by-component.navigation (first-navigation record))]
    (var notice nil)
    (when (and first node (not= first node))
      (set place.secondary true)
      (set notice (.. "navigation: '" (tostring node.name) "': ein zweites Wegnetz in der Szene gilt nicht (eines je"
                      " Szene; es gilt '" (tostring first.name) "')")))
    (when block
      (each [_ component (ipairs (or block.components []))]
        (let [name component.name
              spec (usable-spec name (when (name:match "^%u") (ct.schema-of name)))]
          (when spec
            (let [unknown (shapes.draw spec (fn [field] (value-of component name field)) place resolve emit)]
              (when (and unknown (not notice))
                (set notice (t :app.scene.preview_unknown {:component (label-of name)
                                                            :list (table.concat unknown ", ")}))))))))
    (nav-step record (> counted.cells 0) helper)
    ;; Während das Wegnetz in Portionen entsteht: wie weit, in Vierteln (die Meldung geht auch in die Konsole); die
    ;; Ansicht zeigt so lange das bisherige.
    (when (and nav.building (not notice))
      (set notice (t :app.scene.nav_progress {:percent (* 25 (math.floor (* 4 (engine.nav-progress))))})))
    (if (> (length pending) 0)
        (table.remove pending 1)
        (not= notice record.preview-notice)
        (do (set record.preview-notice notice) notice)
        nil)))

(fn counts [] counted)

(fn nav-builds [] (values nav.builds (engine.nav-progress)))

;; Zahl der Türen der Mover im zuletzt gebauten Wegnetz (für Drehbücher).
(fn nav-doors [] (or nav.doors 0))

{: draw : counts : nav-builds : nav-doors : figure-tilt}
