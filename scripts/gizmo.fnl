;; Griffe und Ziehen für ein Dokument: verbindet die Engine-Griffe (engine.gizmo-*) mit dem Dokumentmodell
;; (scripts/documents.fnl). Ein Zug ist eine Gruppe: `begin!` öffnet sie, jedes `gizmo-move` schreibt je Ziel einen
;; Befehl `set-field transform` (in der Gruppe ersetzt er den vorigen desselben Felds), `finish!` schließt die Gruppe
;; und lässt die Szene mit scenes.follow-documents nachziehen (schneller Weg während des Zugs, follow-documents am Ende). `cancel!`
;; nimmt die Gruppe zurück und stellt die Laufzeit her.
;;
;;   (local gizmo (require :gizmo))
;;   (local {: instantiate : open-document} (require :scenes))
;;   (local scene (instantiate "scenes/yard.scene"))
;;   (open-document "scenes/yard.scene")
;;   (gizmo.configure {:mode :translate :space :world :snap [true 0.5 15 0.1]})
;;   (gizmo.track! scene "kiste")
;;   (gizmo.show!)
;;   ;; je Schritt der Spiellogik:
;;   (gizmo.step!)
;;
;; Die Bezugsmatrix eines Ziels ist die Lage seiner Eltern in der Welt (ohne Eltern die Lage der Szene): Die Engine
;; rechnet daraus die lokale Lage für `set-field transform` (F5 des ECS-Entwurfs: Dateien halten die lokale Lage).
;; Ziele ohne Dokument bewegen nur die Laufzeit.
(local engine (require :engine))
(local documents (require :documents))
(local scenes (require :scenes))
(local scene-nodes (require :scene_nodes))

;; Ein Zustand je Sitzung, der F5 überlebt; die Zielliste baut der Editor bei Auswahlwechsel neu.
(local state (or (. _G.__engine-gizmo)
                 (let [fresh {:targets [] :active [] :docs [] :scenes [] :dragging false
                              :mode :translate :space :world :enabled true :move 0.5 :angle 15 :scale 0.1
                              :size 96 :viewport 0 :warned {}
                              ;; Ein Haken darf den Zug vor der ersten Bewegung sperren oder die
                              ;; Schreibbefehle ganz übernehmen (Aufnahme); `cancelled` zählt Abbrüche, damit der
                              ;; Aufrufer „abgebrochen“ von „losgelassen“ unterscheiden kann.
                              :hook-owns false :blocked false :cancelled 0}]
                   (rawset _G :__engine-gizmo fresh)
                   fresh)))
(set _G.__engine-gizmo state)

;; Die Felder, die ein Zug je Art schreibt.
(local mode-fields {:translate :position :rotate :rotation :scale :scale})

(fn in-list? [list value]
  (var found false)
  (each [_ entry (ipairs list) &until found] (when (= entry value) (set found true)))
  found)

(var show-targets nil) ; Vorwärtsverweis auf show!

(fn configure [options]
  "Art (:translate, :rotate, :scale), Raum (:world, :local), Größe in Bildpunkten, Raster [an Schrittweite Winkel
  Faktor] und das Element der Oberfläche, das das Ansichtsfenster ist."
  (let [o (or options {})]
    (when (not= o.mode nil) (set state.mode o.mode))
    (when (not= o.space nil) (set state.space o.space))
    ;; Isoliermodus: Raum :root mit festen Achsen (neun Zahlen, Spalten der Drehung der Wurzel); die Engine
    ;; rechnet und rastert im Rahmen dieser Achsen wie im lokalen Raum.
    (when (not= o.axes nil) (set state.axes (if (= (type o.axes) :table) o.axes nil)))
    (when (not= o.size nil) (set state.size o.size))
    (when (not= o.viewport nil) (set state.viewport o.viewport))
    (when (not= o.snap nil)
      (if (= (type o.snap) :table)
          (do
            (set state.enabled (not= (. o.snap 1) false))
            (when (not= (. o.snap 2) nil) (set state.move (. o.snap 2)))
            (when (not= (. o.snap 3) nil) (set state.angle (. o.snap 3)))
            (when (not= (. o.snap 4) nil) (set state.scale (. o.snap 4))))
          (set state.enabled (not= o.snap false))))
    ;; Der Editor versteckt die Griffe im Werkzeug „Auswählen“ und auf Wunsch (:hidden); ohne die Angabe zeigt show! sie.
    ;; Beim Wechsel zurück zeigt configure sie wieder, wenn Ziele da sind.
    (when (not= o.hidden nil)
      (let [was state.hidden]
        (set state.hidden (= o.hidden true))
        (when (not= was state.hidden)
          (if state.hidden
              (engine.gizmo-show false)
              (when (> (length state.targets) 0) (show-targets))))))
    (engine.set-gizmo-mode state.mode)
    (engine.set-gizmo-space (if (= state.space :root) :local state.space))
    (engine.set-gizmo-size state.size)
    (engine.set-gizmo-viewport-element state.viewport)
    (engine.set-gizmo-snap state.enabled state.move state.angle state.scale)
    true))

(fn node-of [scene key]
  "Der aufgestellte Knoten zu einer Kennung der Szenendatei."
  (var found nil)
  (each [_ node (ipairs (or scene.nodes [])) &until found]
    (when (= node.key key) (set found node)))
  found)

(fn bone-matrix [entity bone]
  "Die Weltlage des Knotens bone im Gerüst der Entity (wie scene-nodes.matrix-of: Spalten und Ort), oder nil."
  (when (and entity (engine.alive? entity) (engine.node-position entity bone))
    (let [v engine.node-values]
      [(. v 0) (. v 1) (. v 2) (. v 4) (. v 5) (. v 6) (. v 8) (. v 9) (. v 10) (. v 12) (. v 13) (. v 14)])))

(fn reference-of [scene node]
  "Die Bezugsmatrix einer lokalen Lage: die Weltlage der Eltern (ohne Eltern die Lage der Szene); hängt die Entity an
  einem Knoten des Gerüsts (parent node=), dessen Weltlage; an einem Ego-Modell die Kamera der Szene."
  (let [parent (or node.parent-node (and node.parent (. scene.nodes node.parent))
                   (and node.view-camera (. scene.nodes node.view-camera)))
        bone (and parent node.attached-bone (bone-matrix parent.entity node.attached-bone))
        o (or scene.options {})]
    (if bone bone
        parent
        (scene-nodes.matrix-of (or parent.position [0 0 0]) (or parent.rotation [0 0 0])
                               (or parent.scale [1 1 1]))
        (scene-nodes.matrix-of (or o.position [0 0 0]) (or o.rotation [0 0 0]) (or o.scale [1 1 1])))))

(fn parent-node [scene node]
  (or node.parent-node (and node.parent (. scene.nodes node.parent))))

(fn track! [scene key]
  "Meldet die Entity zur Kennung der Szenendatei als Ziel an (Bezugsmatrix aus ihren Eltern). Liefert das Ziel oder
  nil, wenn es den Knoten oder seine Entity nicht gibt."
  (let [node (node-of scene key)
        entity (and node node.entity)
        parent (and node (parent-node scene node))]
    (when (and entity (engine.alive? entity))
      (let [target {:entity entity :key key :scene scene :node node
                    :parent-entity (and parent parent.entity)
                    :reference (reference-of scene node)
                    :doc (documents.document-at scene.path)}]
        (table.insert state.targets target)
        target))))

(fn set-write-hook! [hook]
  "Ein Haken für alle Ziele (Aufnahme): Er bekommt Ziel, Art und die neun Zahlen der lokalen Lage und liefert
  wahr, wenn er den Schritt geschrieben hat; dann schreibt `write-commands!` den Befehl `set-field transform` nicht.
  Die Aufnahme des Editors schreibt so Schlüssel statt der Szene; ohne Haken
  bleibt jeder Weg wie zuvor."
  (set state.write-hook hook)
  hook)

(fn set-begin-hook! [hook]
  "Ein Haken vor der ersten Bewegung eines Zugs: Er bekommt die Ziele und die Art und liefert
  `:block` (der Zug beginnt nicht; bis zum Loslassen der Taste versucht es `step!` nicht erneut), `:write` (der Zug
  beginnt, aber die Schreibbefehle gehören dem Schreibhaken: keine Gruppe des Szenendokuments wird geöffnet) oder nil
  (der gewohnte Weg). Ohne Haken bleibt jeder Zug wie zuvor."
  (set state.begin-hook hook)
  hook)

(fn cancel-count []
  "Wie oft ein Zug abgebrochen wurde (Escape, rechte Taste, `clear-targets!`, `hide!`); der Aufrufer vergleicht den
  Stand beim Beginn und beim Ende seines Schritts."
  (or state.cancelled 0))

(fn world-position [entity]
  (let [place (engine.slot entity)]
    (when place
      (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place)))))

(fn world-rotation [entity]
  (let [place (engine.slot entity)]
    (when place
      (values (. engine.rotation-x place) (. engine.rotation-y place) (. engine.rotation-z place)))))

(fn gizmo-axes []
  "Die Achsen des Griffs: Weltachsen oder die der ersten Entity (Spalten ihrer Drehmatrix)."
  (if (and (= state.space :root) state.axes)
      (let [a state.axes]
        (values (. a 1) (. a 2) (. a 3) (. a 4) (. a 5) (. a 6) (. a 7) (. a 8) (. a 9)))
      (= state.space :world)
      (values 1 0 0 0 1 0 0 0 1)
      (let [first (. state.active 1)]
        (if (not first)
            (values 1 0 0 0 1 0 0 0 1)
            (let [(rx ry rz) (world-rotation first.entity)]
              (if (and rx ry rz)
                  (let [m (scene-nodes.matrix-of [0 0 0] [rx ry rz] [1 1 1])]
                    (values (. m 1) (. m 2) (. m 3) (. m 4) (. m 5) (. m 6) (. m 7) (. m 8) (. m 9)))
                  (values 1 0 0 0 1 0 0 0 1)))))))

(fn show! []
  "Setzt Drehpunkt, Achsen und Ziele am Griff und zeigt ihn. Der Drehpunkt ist die Mitte der Ziele; im Raum lokal sind
  die Achsen die der ersten Entity."
  (engine.clear-gizmo-targets)
  (set state.docs [])
  (set state.scenes [])
  (set state.active [])
  (var count 0)
  (var px 0)
  (var py 0)
  (var pz 0)
  (each [_ target (ipairs state.targets)]
    (when (engine.alive? target.entity)
      (let [(x y z) (world-position target.entity)]
        (set count (+ count 1))
        (set px (+ px x))
        (set py (+ py y))
        (set pz (+ pz z))
        (when (engine.add-gizmo-target target.entity target.reference)
          (table.insert state.active target))
        (when (and target.doc (not (in-list? state.docs target.doc))) (table.insert state.docs target.doc))
        (when (and target.scene (not (in-list? state.scenes target.scene))) (table.insert state.scenes target.scene)))))
  (when (> count 0)
    (engine.set-gizmo-pivot (/ px count) (/ py count) (/ pz count))
    (let [(ax ay az bx by bz cx cy cz) (gizmo-axes)]
      (engine.set-gizmo-axes ax ay az bx by bz cx cy cz))
    (engine.gizmo-show (not state.hidden))
    true))

(set show-targets show!)

(fn follow! []
  "Führt den Drehpunkt beim Verschieben mit der gezogenen Auswahl: die Mitte der Ziele, wie show! sie setzt, aber ohne
  die Ziele neu anzumelden oder die Szene nachzuziehen (der schnelle Laufzeitweg bleibt). Für Achsen- und Ebenenzüge
  ist der Versatz parallel zur Ebene, für die Mitte parallel zur Bildebene; die Gerade der Achse bleibt dieselbe, die
  Rechnung des Zugs also unberührt. Drehen und Skalieren behalten ihren Ursprung (der Aufrufer ruft es nur beim
  Verschieben)."
  (var count 0)
  (var px 0)
  (var py 0)
  (var pz 0)
  (each [_ target (ipairs state.active)]
    (when (engine.alive? target.entity)
      (let [(x y z) (world-position target.entity)]
        (when (and x y z)
          (set count (+ count 1))
          (set px (+ px x))
          (set py (+ py y))
          (set pz (+ pz z))))))
  (when (> count 0) (engine.set-gizmo-pivot (/ px count) (/ py count) (/ pz count)))
  true)

(fn warn! [key text]
  (when (not (. state.warned key))
    (tset state.warned key true)
    (print (.. "gizmo: " text))))

(fn write-commands! []
  "Schreibt je geändertem Ziel seinen Befehl in die offene Gruppe; in der Gruppe ersetzt er den vorigen desselben
  Felds. Hat der Beginn-Haken den Zug übernommen (`:write`), schreibt nur der
  Schreibhaken: Ohne dessen Antwort bleibt die Szene unberührt."
  (let [field (. mode-fields state.mode)]
    (each [index target (ipairs state.active)]
      (when (engine.gizmo-changed? index)
        (let [(x y z rx ry rz sx sy sz) (engine.gizmo-local index)]
          (if (and state.write-hook (state.write-hook target state.mode x y z rx ry rz sx sy sz))
              nil
              state.hook-owns nil
              (when (and target.doc target.key)
                (let [value (if (= field :position) [x y z]
                               (= field :rotation) [rx ry rz]
                               [sx sy sz])
                      (ok reason) (documents.replace target.doc
                                                     {:do :set-field :entity target.key :component :transform
                                                      :field field :value value})]
                  (when (not ok) (warn! target.key (.. target.key ": " (tostring reason))))))))))))

(fn resync! []
  "Bindet die Ziele nach einem scenes.follow-documents neu an ihre Eltern: place setzt die Weltlage aus dem Dokument, die
  Bindung hält sonst die alte lokale Lage und überschriebe sie im nächsten Schritt. Nach jedem follow im Editor rufen."
  (each [_ target (ipairs state.targets)]
    (when (and target.parent-entity (engine.alive? target.entity) (engine.alive? target.parent-entity))
      ;; Ein Kind am Knoten des Gerüsts bleibt am Knoten: Die Engine rechnet seine Lage je Schritt aus Knoten und
      ;; Versatz (scene_bindings bindet bei geändertem Versatz selbst neu); attach löste die Bindung an den Knoten.
      (let [node (or (and target.scene target.key (node-of target.scene target.key)) target.node)]
        (when (not (and node node.attached-bone))
          (engine.attach target.entity target.parent-entity)))))
  true)

(fn begin! []
  "Beginnt den Zug auf dem Teil unter dem Zeiger: Der Beginn-Haken darf ihn sperren oder die Schreibbefehle
  übernehmen; sonst Gruppe(n) öffnen."
  (let [claim (and state.begin-hook (state.begin-hook state.active state.mode))]
    (if (= claim :block)
        (do
          ;; Bis zum Loslassen nicht erneut fragen: Der Zeiger steht weiter über dem Griff.
          (set state.blocked true)
          false)
        (when (and (not state.blocked) (engine.gizmo-begin))
          (set state.dragging true)
          (set state.hook-owns (= claim :write))
          (when (not state.hook-owns)
            (each [_ doc (ipairs state.docs)] (documents.begin-group doc "gizmo")))
          true))))

(fn cancel! []
  "Bricht den Zug ab: Gruppe(n) zurücknehmen, Laufzeit der Ziele wiederherstellen. Der Abbruch wird gezählt, damit
  ein Schreiber mit eigener Gruppe (Aufnahme der Zeitleiste) seine Gruppe zurücknehmen kann, statt sie zu schließen."
  (when state.dragging
    (engine.gizmo-cancel)
    (set state.dragging false)
    (set state.cancelled (+ (or state.cancelled 0) 1))
    (let [owns state.hook-owns]
      (set state.hook-owns false)
      (when (not owns)
        (each [_ doc (ipairs state.docs)] (documents.cancel-group doc))))
    (show!)
    true))

(fn finish! []
  "Beendet den Zug: Gruppe(n) schließen, Szenen mit scenes.follow-documents nachziehen. Hat der
  Beginn-Haken die Schreibbefehle übernommen (`:write`), ist das Szenendokument unberührt: keine Gruppe zu schließen,
  kein Nachziehen."
  (when state.dragging
    (engine.gizmo-end)
    (set state.dragging false)
    (let [owns state.hook-owns]
      (set state.hook-owns false)
      (when (not owns)
        (each [_ doc (ipairs state.docs)] (documents.end-group doc))
        (each [_ scene (ipairs state.scenes)] (scenes.follow-documents scene))
        (resync!)))
    (show!)
    true))

(fn clear-targets! []
  "Nimmt alle Ziele weg (ein laufender Zug wird abgebrochen)."
  (when state.dragging (cancel!))
  (set state.targets [])
  (set state.active [])
  (engine.clear-gizmo-targets)
  true)

(fn hide! []
  "Nimmt den Griff weg; ein laufender Zug wird abgebrochen."
  (when state.dragging (cancel!))
  (engine.gizmo-show false)
  (engine.clear-gizmo-targets)
  (set state.docs [])
  (set state.scenes [])
  true)

(fn snap-inverted? []
  "Strg kehrt das Raster für diesen Schritt um."
  (or (engine.key-down? :lctrl) (engine.key-down? :rctrl)))

(fn step! []
  "Je Schritt der Spiellogik: beginnt auf Druck über einem Teil, führt den Zug und beendet ihn beim Loslassen;
  Escape oder die rechte Taste bricht ab. Ein gesperrter Zug (Beginn-Haken) wird bis zum Loslassen nicht
  erneut versucht."
  (if state.blocked
      (when (not (engine.mouse-down? :left)) (set state.blocked false))
      (if state.dragging
          (do
            (when (or (engine.mouse-pressed? :right) (engine.key-pressed? :escape)) (cancel!))
            (when state.dragging
              (let [moved (engine.gizmo-move (snap-inverted?))]
                (when (> moved 0)
                  (write-commands!)
                  ;; Beim Verschieben folgt der Rahmen der Auswahl; Drehen und Skalieren behalten den Ursprung.
                  (when (= state.mode :translate) (follow!))))
              (when (not (engine.mouse-down? :left)) (finish!))))
          (when (and (> (engine.gizmo-hover) 0) (engine.mouse-pressed? :left))
            (begin!))))
  state.dragging)

(fn dragging? [] state.dragging)

(fn targets [] state.targets)

{: configure : track! : set-write-hook! : set-begin-hook! : cancel-count
 : clear-targets! : show! : hide! : step! : dragging?
 : targets : resync! : follow! : begin! : finish! : cancel! : write-commands!}
