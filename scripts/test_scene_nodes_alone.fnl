;; Prüfskript für scene_nodes.fnl (Knotentabellen aus Szenendateien als Text). Läuft ohne Engine:
;;   (cd build/scripts && luajit test_scene_nodes_alone.lua)
;; Die glb-Knoten sind erfunden (ein reader wie der von scenes.fnl, ohne Datei). Geprüft werden: Folge der Knoten
;; (Dateifolge, Eltern davor), entity @Knoten ergänzt und überschreibt Eigenschaften, remove @Knoten ganz und je
;; Komponente, eigene Entitäten mit Kennung, jede Komponente der Engine als Eigenschaft, Lagen relativ zu Eltern und
;; zur Lage der Szene, Angehängtes zieht mit dem verschobenen Eltern mit, Modelle aus einem Knoten einer glb,
;; Meldungen mit Datei und Zeile, Fehler, Rechnen mit Matrizen. Am Ende steht eine Zeile mit dem Ergebnis.
(local st (require :scene_text))
(local sn (require :scene_nodes))

(var failures 0)
(var checks 0)

(fn check [label condition]
  (set checks (+ checks 1))
  (when (not condition)
    (set failures (+ failures 1))
    (when (<= failures 40) (print (.. "FEHLER: " label)))))

(fn near? [a b tolerance]
  (< (math.abs (- a b)) (or tolerance 1e-6)))

(fn near3? [a b tolerance]
  (and a b (near? (. a 1) (. b 1) tolerance) (near? (. a 2) (. b 2) tolerance) (near? (. a 3) (. b 3) tolerance)))

;; Eine erfundene glb wie engine.scene-nodes sie liefert (Eltern vor Kindern, Lagen in der Welt).
(fn arena []
  [{:name "Boden" :kind :mesh :model "a.glb#mesh0" :mesh-name "Block" :position [0 -0.25 0] :rotation [0 0 0]
    :scale [10 0.5 10] :forward [0 0 -1] :bounds-center [0 0 0] :bounds-half [0.5 0.5 0.5] :center [0 -0.25 0]
    :properties {:body "static"}}
   {:name "Kiste" :kind :mesh :model "a.glb#mesh1" :mesh-name "Kiste" :position [1 0.4 0] :rotation [0 0 0]
    :scale [1 1 1] :forward [0 0 -1] :bounds-center [0 0 0] :bounds-half [0.4 0.4 0.4] :center [1 0.4 0]
    :properties {:type "Crate" :body "dynamic" :mass "1.000000" :weight "1.000000"}}
   {:name "Karren" :kind :mesh :model "a.glb#mesh0" :mesh-name "Block" :position [0 0.3 -3] :rotation [0 0 0]
    :scale [1 1 1] :forward [0 0 -1] :bounds-center [0 0 0] :bounds-half [0.5 0.5 0.5] :center [0 0.3 -3]
    :properties {:type "Cart" :body "static" :ladung "Stroh"}}
   {:name "Ladung" :kind :mesh :model "a.glb#mesh1" :mesh-name "Kiste" :parent 3 :position [0 0.8 -3]
    :rotation [0 0 0] :scale [0.5 0.5 0.5] :forward [0 0 -1] :bounds-center [0 0 0] :bounds-half [0.4 0.4 0.4]
    :center [0 0.8 -3] :properties {:attach "true" :body "static"}}
   {:name "Sonne" :kind :light :position [0 0 0] :rotation [0 0 0] :scale [1 1 1] :forward [-0.5 -0.8 -0.3]
    :properties {} :light {:kind :sun :color [1 1 1] :intensity 2.8 :range 0 :inner 0 :outer 0.785}}
   {:name "Kamera" :kind :camera :position [0 8 10] :rotation [0 0 0] :scale [1 1 1] :forward [0 -0.6 -0.8]
    :properties {} :camera {:fov 0.87 :near 0.2 :far 60}}
   {:name "Pfosten" :kind :mesh :model "a.glb#mesh2" :mesh-name "Pfosten" :position [3 0.7 3] :rotation [0 0 0]
    :scale [1 1 1] :forward [0 0 -1] :bounds-center [0 0 0] :bounds-half [0.1 0.7 0.1] :center [3 0.7 3]
    :properties {:body "static" :visible "false" :farbe "rot"}}])

(fn make-reader [glbs]
  "Ein reader über erfundene glb (Pfad -> Funktion, die frische Knoten liefert). Die Lage der Szene verschiebt nur
  (für die Prüfung genügt das); calls zählt die Aufrufe je Pfad."
  (let [calls {}]
    {:calls calls
     :glb-nodes (fn [path position rotation scale]
                  (tset calls path (+ 1 (or (. calls path) 0)))
                  (let [make (. glbs path)]
                    (when make
                      (let [nodes (make)]
                        (each [_ node (ipairs nodes)]
                          (set node.position [(+ (. node.position 1) (. position 1)) (+ (. node.position 2) (. position 2))
                                              (+ (. node.position 3) (. position 3))]))
                        nodes))))
     :model-node (fn [path name]
                   (let [make (. glbs path)]
                     (when make
                       (var found nil)
                       (each [_ node (ipairs (make)) &until found]
                         (when (= node.name name) (set found node)))
                       found)))}))

(local reader (make-reader {"a.glb" arena "b.glb" (fn [] [{:name "Kiste" :kind :mesh :model "b.glb#mesh0"
                                                            :position [9 9 9] :rotation [0 0 0] :scale [1 1 1]
                                                            :forward [0 0 -1] :bounds-center [0 0 0]
                                                            :bounds-half [1 1 1] :properties {}}
                                                           {:name "Fass" :kind :mesh :model "b.glb#mesh1"
                                                            :position [5 0 5] :rotation [0 0 0] :scale [1 1 1]
                                                            :forward [0 0 -1] :bounds-center [0 0 0]
                                                            :bounds-half [0.3 0.5 0.3] :properties {}}])}))

(fn build [text options]
  (let [(document cause) (st.read-scene text "probe.scene")]
    (if (not document) (values nil cause)
        (let [(nodes problems) (sn.document-nodes document reader options)]
          (values nodes problems document)))))

(fn names [nodes]
  (let [parts []]
    (each [_ node (ipairs nodes)] (table.insert parts node.name))
    (table.concat parts ",")))

(fn by-name [nodes name]
  (var found nil)
  (each [index node (ipairs nodes) &until found]
    (when (= node.name name) (set found node)))
  found)

(fn index-of [nodes name]
  (var found nil)
  (each [index node (ipairs nodes) &until found]
    (when (= node.name name) (set found index)))
  found)

(fn has-problem? [problems pattern]
  (var found false)
  (each [_ line (ipairs problems)] (when (line:find pattern) (set found true)))
  found)

;;; Nur import: dieselben Knoten wie die glb, unverändert.

(let [(nodes problems) (build "scene 1\nimport a.glb\n")
      plain (arena)]
  (check "nur import: dieselben Knoten in derselben Folge" (= (names nodes) (names plain)))
  (check "nur import: keine Meldung" (= (length problems) 0))
  (check "nur import: Lagen unverändert (dieselben Zahlen)"
         (and (= (. (by-name nodes "Boden") :scale 1) 10) (= (. (by-name nodes "Ladung") :position 2) 0.8)))
  (check "nur import: Eltern bleiben" (= (. (by-name nodes "Ladung") :parent) 3))
  (check "nur import: Eigenschaften als Text unverändert" (= (. (by-name nodes "Kiste") :properties :mass) "1.000000"))
  (check "nur import: Schlüssel @Knoten" (= (. (by-name nodes "Kiste") :key) "@Kiste")))

;;; Folge: eigene Entitäten an ihrer Stelle in der Datei, herausgenommene fehlen.

(let [(nodes problems)
      (build (.. "scene 1\n"
                 "entity 000000000001 \"Erster\"\n  transform position=1,2,3\n"
                 "import a.glb\n"
                 "remove @Pfosten\n"
                 "entity 000000000002 \"Letzter\"\n  model path=a.glb#Kiste\n  body kind=dynamic mass=3\n"))]
  (check "Folge: Datei, glb, Datei" (= (names nodes) "Erster,Boden,Kiste,Karren,Ladung,Sonne,Kamera,Letzter"))
  (check "Folge: keine Meldung" (= (length problems) 0))
  (check "Folge: Eltern der glb neu gezählt" (= (. (by-name nodes "Ladung") :parent) 4))
  (let [first (by-name nodes "Erster")]
    (check "eigene Entity: Lage aus der Datei" (and (= (. first.position 1) 1) (= (. first.position 3) 3)))
    (check "eigene Entity: Marke ohne Modell" (and (= first.kind :empty) (= first.model nil)))
    (check "eigene Entity: Kennung als Schlüssel" (and (= first.key "000000000001") (= first.id "000000000001"))))
  (let [last (by-name nodes "Letzter")]
    (check "model path=glb#Knoten: Netz und Rahmen des Knotens"
           (and (= last.model "a.glb#mesh1") (= last.mesh-name "Kiste") (= (. last.bounds-half 1) 0.4) (= last.kind :mesh)))
    (check "body wird zu Eigenschaften" (and (= last.properties.body "dynamic") (= last.properties.mass 3)))))

;;; entity @Knoten ergänzt und überschreibt; remove @Knoten komponente.

(let [(nodes problems)
      (build (.. "scene 1\nimport a.glb\n"
                 "entity @Kiste\n  body mass=4 bounce=0.5\n  Crate weight=2\n  look cast-shadow=false billboard=none\n"
                 "entity @Boden\n  Floor grip=hoch\n  touch radius=0.25\n"
                 "remove @Pfosten look\n"
                 "remove @Karren Cart\n"
                 "remove @Sonne light\n"))]
  (check "überschreiben: keine Meldung" (= (length problems) 0))
  (let [crate (by-name nodes "Kiste")]
    (check "überschreiben: Feld aus der Datei vor der glb" (= crate.properties.mass 4))
    (check "überschreiben: neues Feld" (= crate.properties.bounce 0.5))
    (check "überschreiben: Rest aus der glb" (= crate.properties.body "dynamic"))
    (check "überschreiben: Spielkomponente setzt ihre Felder als Text" (and (= crate.properties.type "Crate")
                                                                         (= crate.properties.weight "2")))
    (check "look: Wahrheitswert, billboard none schaltet aus" (and (= (. crate.properties :cast-shadow) false)
                                                                  (= crate.properties.billboard false))))
  (let [floor (by-name nodes "Boden")]
    (check "Spielkomponente an einem Knoten ohne type" (and (= floor.properties.type "Floor")
                                                           (= floor.properties.grip "hoch")))
    (check "touch.radius" (= floor.properties.radius 0.25)))
  (check "remove @Pfosten look: visible fort, Körper bleibt"
         (and (= (. (by-name nodes "Pfosten") :properties :visible) nil)
              (= (. (by-name nodes "Pfosten") :properties :body) "static")))
  (check "remove @Karren Cart: kein type mehr" (= (. (by-name nodes "Karren") :properties :type) nil))
  (check "remove @Sonne light: kein Licht mehr" (and (= (. (by-name nodes "Sonne") :kind) :empty)
                                                    (= (. (by-name nodes "Sonne") :light) nil)))
  ;; Die glb selbst bleibt unberührt: Der reader liefert frische Tabellen, die Kopie der Eigenschaften genügt.
  (let [(again) (build "scene 1\nimport a.glb\n")]
    (check "überschreiben ändert keine anderen Lesungen" (= (. (by-name again "Kiste") :properties :mass) "1.000000"))))

;;; Komponenten der Engine als Eigenschaften und Lichter, Kameras.

(let [(nodes problems)
      (build (.. "scene 1\n"
                 "entity 0000000000a1 \"Strahler\"\n  transform position=0,3,0 rotation=-90,0,0\n"
                 "  light kind=spot color=1,0.5,0.25 power=40 range=12 inner=20 outer=35\n"
                 "entity 0000000000a2 \"Blick\"\n  transform position=0,2,5\n  camera fov=60 near=0.05 far=500\n"
                 "entity 0000000000a3 \"Probe\"\n  reflection-probe\n"
                 "entity 0000000000a4 \"Wiese\"\n  scatter path=gras.glb count=40 ground=0000000000a5\n"
                 "entity 0000000000a5 \"Hügel\"\n  terrain path=hill.png tiles=8\n"
                 "entity 0000000000a6 \"Leiter\"\n  ladder exit=+z\n  zone shape=sphere\n  stream always=true\n"
                 "entity 0000000000a7 \"Fahne\"\n  model path=fahne.glb lod=2 draw-distance=25\n  animation clip=Wehen speed=2 loop=false\n"
                 "entity 0000000000a8 \"Haus\"\n  scene path=haus.scene\n"
                 "entity 0000000000a9 \"Gitter\"\n  probes spacing=2.5\n"))]
  (let [spot (by-name nodes "Strahler")]
    (check "light: Art, Farbe, Stärke, Winkel im Bogenmaß"
           (and (= spot.kind :light) (= spot.light.kind "spot") (= (. spot.light.color 2) 0.5)
                (= spot.light.intensity 40) (= spot.light.range 12) (near? spot.light.inner (math.rad 20))
                (near? spot.light.outer (math.rad 35))))
    (check "light: Blickrichtung aus der Drehung (nach unten)" (near3? spot.forward [0 -1 0] 1e-6)))
  (let [eye (by-name nodes "Blick")]
    (check "camera: Öffnungswinkel im Bogenmaß" (and (= eye.kind :camera) (near? eye.camera.fov (math.rad 60) 1e-6)
                                                    (near? eye.camera.near 0.05) (= eye.camera.far 500))))
  (let [probe (by-name nodes "Probe")]
    (check "reflection-probe: Kennzeichen ohne eigenes Feld"
           (= (. probe.properties :reflection-probe) true)))
  (check "scatter: Verweis auf eine Kennung nennt den Namen"
         (and (= (. (by-name nodes "Wiese") :properties :scatter) "gras.glb")
              (= (. (by-name nodes "Wiese") :properties :ground) "Hügel")))
  (check "terrain" (= (. (by-name nodes "Hügel") :properties :terrain) "hill.png"))
  (let [ladder (by-name nodes "Leiter")]
    (check "ladder, zone, stream" (and (= ladder.properties.ladder "+z") (= ladder.properties.zone "sphere")
                                       (= ladder.properties.always true)))
    (check "eigene Entity: Rahmen ein Würfel mit Kante 1" (near3? ladder.bounds-half [0.5 0.5 0.5])))
  (let [flag (by-name nodes "Fahne")]
    (check "model path=datei: ganzes Modell, lod und draw-distance" (and (= flag.model "fahne.glb") (= flag.kind :mesh)
                                                                (= flag.properties.lod 2) (= flag.properties.draw-distance 25))))
  (check "scene: geschachtelte Szene" (= (. (by-name nodes "Haus") :properties :scene) "haus.scene"))
  (check "probes" (= (. (by-name nodes "Gitter") :properties :probes) 2.5))
  (let [flag (by-name nodes "Fahne")]
    (check "animation: Ablauf, Tempo und Schleife kommen als Eigenschaften an (keine Meldung)"
           (and (= flag.properties.animation "Wehen") (= flag.properties.animation-speed 2)
                (= flag.properties.animation-loop false) (= (length problems) 0)))))

;;; Lagen: relativ zu Eltern, zur Lage der Szene; Angehängtes zieht mit.

(let [(nodes problems)
      (build (.. "scene 1\n"
                 "entity 0000000000b1 \"Mutter\"\n  transform position=1,0,0 rotation=0,90,0\n"
                 "entity 0000000000b2 \"Kind\"\n  parent entity=0000000000b1\n  transform position=0,0,-1\n"
                 "entity 0000000000b3 \"Enkel\"\n  parent entity=0000000000b2\n  transform position=0,1,0 scale=2,2,2\n"))]
  (check "Eltern: keine Meldung" (= (length problems) 0))
  (let [child (by-name nodes "Kind")
        grandchild (by-name nodes "Enkel")]
    (check "Kind: Lage relativ zur Mutter (gedreht)" (near3? child.position [0 0 0] 1e-6))
    (check "Kind: erbt die Drehung" (near3? child.rotation [0 (math.rad 90) 0] 1e-6))
    (check "Kind: Elternstelle und attach" (and (= child.parent 1) (= child.properties.attach true)))
    (check "Enkel: über zwei Glieder" (and (near3? grandchild.position [0 1 0] 1e-6) (near3? grandchild.scale [2 2 2] 1e-6)
                                           (= grandchild.parent 2)))))

(let [(nodes problems)
      (build (.. "scene 1\n"
                 "entity 0000000000c2 \"Kind\"\n  parent entity=0000000000c1\n  transform position=0,1,0\n"
                 "entity 0000000000c1 \"Mutter\"\n  transform position=5,0,0\n"))]
  (check "Eltern nach dem Kind in der Datei: das Kind rückt dahinter (stabil)" (= (names nodes) "Mutter,Kind"))
  (check "Kind hinter der Mutter: Stelle stimmt" (= (. (by-name nodes "Kind") :parent) 1))
  (check "Kind hinter der Mutter: Lage" (near3? (. (by-name nodes "Kind") :position) [5 1 0] 1e-6)))

(let [(nodes problems) (build "scene 1\nentity 0000000000d1 \"Ding\"\n  transform position=1,0,0\n"
                              {:position [10 0 0] :rotation [0 0 0] :scale [1 1 1]})]
  (check "Lage der Szene verschiebt eigene Entitäten" (near3? (. nodes 1 :position) [11 0 0] 1e-6)))

(let [(nodes problems)
      (build (.. "scene 1\nimport a.glb\n"
                 "entity @Karren\n  transform position=2,0.3,-3\n"
                 "entity @Kiste\n  transform rotation=0,45,0\n"
                 "entity 0000000000e1 \"Auf dem Karren\"\n  parent entity=@Karren\n  transform position=0,1,0\n"))]
  (check "@Knoten verschoben: keine Meldung" (= (length problems) 0))
  (check "@Knoten: neue Lage" (near3? (. (by-name nodes "Karren") :position) [2 0.3 -3] 1e-6))
  (check "angehängter Knoten zieht mit seinem Eltern mit" (near3? (. (by-name nodes "Ladung") :position) [2 0.8 -3] 1e-6))
  (check "@Knoten: nur die Drehung neu, Ort aus der glb"
         (and (near3? (. (by-name nodes "Kiste") :position) [1 0.4 0] 1e-6)
              (near3? (. (by-name nodes "Kiste") :rotation) [0 (math.rad 45) 0] 1e-6)))
  (check "eigene Entity an @Knoten: hinter der glb, Lage relativ"
         (and (> (index-of nodes "Auf dem Karren") (index-of nodes "Karren"))
              (= (. (by-name nodes "Auf dem Karren") :parent) (index-of nodes "Karren"))
              (near3? (. (by-name nodes "Auf dem Karren") :position) [2 1.3 -3] 1e-6))))

(let [(nodes problems)
      (build "scene 1\nentity 0000000000f1 \"Vorn\"\n  parent entity=@Karren\nimport a.glb\n")]
  (check "eigene Entity vor import mit Eltern aus der glb: rückt hinter den Eltern"
         (and (= (length problems) 0) (= (. nodes 1 :name) "Boden")
              (= (index-of nodes "Vorn") (+ 1 (index-of nodes "Karren"))))))

;;; Meldungen und Fehler.

(let [(nodes problems)
      (build (.. "scene 1\nimport a.glb\n"
                 "entity @Karren\n  parent entity=000000000301\n"
                 "entity 000000000301 \"Ring\"\n  parent entity=@Ladung\n"))]
  (check "Kreis über eine Bindung der glb: Meldung, alles steht"
         (and (has-problem? problems "Kreis über die Eltern") (= (length nodes) 8))))

(let [(nodes problems)
      (build (.. "scene 1\nimport a.glb\n"
                 "entity @Gibtsnicht\n  body kind=static\n"
                 "remove @Auchnicht\n"
                 "remove @Kiste transform\n"
                 "remove @Boden Crate\n"
                 "entity 000000000101 \"Waise\"\n  parent entity=@Pfosten\n"
                 "remove @Pfosten\n"
                 "entity @Karren\n  Cart\n  Wagen achsen=2\n"
                 "entity 000000000102 \"Falsch\"\n  model path=a.glb#Sonne\n"))]
  (check "Meldung: Block an unbekanntem Knoten, mit Zeile"
         (has-problem? problems "^probe%.scene:3: entity @Gibtsnicht: keinen solchen Knoten"))
  (check "Meldung: remove an unbekanntem Knoten" (has-problem? problems "^probe%.scene:5: remove @Auchnicht"))
  (check "Meldung: transform nicht herausnehmbar" (has-problem? problems "^probe%.scene:6: transform lässt sich nicht"))
  (check "Meldung: Spielkomponente fehlt am Knoten" (has-problem? problems "^probe%.scene:7: Knoten Boden hat die Spielkomponente Crate nicht"))
  (check "Meldung: Eltern herausgenommen" (has-problem? problems "^probe%.scene:9: parent%.entity: @Pfosten steht nicht"))
  (check "zweite Spielkomponente in node.games, die erste bleibt type"
         (let [games (. (by-name nodes "Karren") :games)]
           (and (= (. (by-name nodes "Karren") :properties :type) "Cart") (= (length games) 2)
                (= (. games 1 :name) "Cart") (= (. games 2 :name) "Wagen") (= (. games 2 :texts :achsen) "2")
                (= (. games 2 :line) 13))))
  (check "Meldung: Modellknoten ohne Netz" (has-problem? problems "^probe%.scene:15: model%.path: a%.glb#Sonne"))
  (check "Meldungen: sechs" (= (length problems) 6))
  (check "Meldungen: alles Übrige steht" (and nodes (by-name nodes "Waise") (not (by-name nodes "Pfosten"))
                                             (= (. (by-name nodes "Waise") :parent) nil))))

(let [(nodes cause) (build "scene 1\nimport fehlt.glb\n")]
  (check "Fehler: glb unter import nicht ladbar, mit Zeile"
         (and (= nodes nil) (= cause "probe.scene:2: import fehlt.glb lässt sich nicht laden"))))

(let [(nodes problems) (build "scene 1\nimport a.glb\nimport b.glb\nentity @Kiste\n  body mass=7\nentity @Fass\n  look visible=false\n")]
  (check "zwei import: Doppelter Name gemeldet, @Knoten meint den ersten"
         (and (has-problem? problems "Knoten Kiste steht mehrfach") (= (. nodes 2 :properties :mass) 7)
              (= (. nodes 8 :name) "Kiste") (= (. nodes 8 :properties :mass) nil)))
  (check "zwei import: Knoten der zweiten glb" (= (. (by-name nodes "Fass") :properties :visible) false)))

;;; Vorlagen: Exemplare, Überschreibung je Feld, remove, geschachtelt, Kreis, Tiefe, Fehler.

(fn make-template-reader [texts]
  "Ein reader wie oben, der dazu Vorlagen aus texts (Pfad -> Text) liest; reads zählt das Lesen je Pfad."
  (let [made (make-reader {"a.glb" arena})
        reads {}]
    (set made.reads reads)
    (set made.scene-document (fn [path]
                               (tset reads path (+ 1 (or (. reads path) 0)))
                               (let [text (. texts path)]
                                 (if text (st.read-scene text path) (values nil (.. path ": lässt sich nicht öffnen"))))))
    made))

(local lamp-text
       (.. "scene 1\n# Lampe: Pfosten (Wurzel), Licht und Birne darüber.\n"
           "entity lampe \"Lampe\"\n  model path=a.glb#Pfosten\n  body kind=dynamic\n  extras farbe=rot hoehe=2\n"
           "entity licht \"Licht\"\n  parent entity=lampe\n  transform position=0,1.5,0\n"
           "  light kind=point color=1,0.6,0.25 power=120\n"
           "entity birne\n  parent entity=lampe\n  transform position=0,1.4,0\n  model path=a.glb#Kiste\n"))

(fn prefab-build [text texts]
  (let [reader (make-template-reader texts)
        (document cause) (st.read-scene text "probe.scene")]
    (if (not document) (values nil cause)
        (let [(nodes problems templates) (sn.document-nodes document reader {})]
          (values nodes problems templates reader document)))))

(fn by-key [nodes key]
  (accumulate [found nil _ node (ipairs nodes) &until found] (when (= node.key key) node)))

(fn keys-of [nodes]
  (table.concat (icollect [_ node (ipairs nodes)] node.key) ","))

(local three-lamps
       (.. "scene 1\n"
           "entity lampe-1\n  transform position=-3,0,0\n  prefab lampe.scene\n"
           "entity lampe-2 \"Grüne Lampe\"\n  prefab lampe.scene\n  override licht light color=0,1,0\n"
           "  extras farbe=gruen\n  body mass=5\n"
           "entity lampe-3\n  transform position=3,0,0\n  prefab lampe.scene\n  remove birne\n"
           "entity kiste\n  parent entity=lampe-1/birne\n  transform position=0,1,0\n"))

(let [(nodes problems templates reader document) (prefab-build three-lamps {"lampe.scene" lamp-text})]
  (check "Vorlage: Exemplare in Dateifolge, Kennungen Block/Kind, remove nimmt die Birne heraus"
         (and nodes (= (keys-of nodes) (.. "lampe-1,lampe-1/licht,lampe-1/birne,lampe-2,lampe-2/licht,lampe-2/birne,"
                                           "lampe-3,lampe-3/licht,kiste"))))
  (check "Vorlage: keine Meldung, auch nicht für body ohne kind im Exemplar (die Pflicht erfüllt die Vorlage)"
         (and nodes (= (length problems) 0) (= document.problem-count 0)))
  (check "Vorlage: einmal gelesen, Pfad als dritter Wert" (and nodes (= (. reader.reads "lampe.scene") 1)
                                                               (= (table.concat templates ",") "lampe.scene")))
  (when nodes
    (let [root (by-key nodes "lampe-1")
          light (by-key nodes "lampe-1/licht")
          green (by-key nodes "lampe-2/licht")
          other (by-key nodes "lampe-2")]
      (check "Vorlage: Wurzel an der Lage des Blocks, Kind relativ dazu, angehängt"
             (and (near3? root.position [-3 0 0]) (near3? light.position [-3 1.5 0])
                  (= light.parent (index-of nodes "Lampe")) (= light.properties.attach true)
                  (= (. nodes light.parent :key) "lampe-1")))
      (check "Vorlage: Namen aus der Vorlage, der Block benennt die Wurzel um"
             (and (= root.name "Lampe") (= light.name "Licht") (= other.name "Grüne Lampe")
                  (= (. (by-key nodes "lampe-1/birne") :name) "lampe-1/birne")))
      (check "Vorlage: Wurzel weiß ihre Vorlage, Kinder nicht"
             (and (= root.prefab "lampe.scene") (= light.prefab nil) (= root.id "lampe-1") (= light.id "lampe-1/licht")))
      (check "Vorlage: override je Feld (Farbe überschrieben, Stärke aus der Vorlage)"
             (and (near3? light.light.color [1 0.6 0.25]) (near3? green.light.color [0 1 0])
                  (near? green.light.intensity 120) (near? light.light.intensity 120)))
      (check "Vorlage: Zeilen des Blocks überschreiben die Wurzel je Feld"
             (and (= other.properties.farbe "gruen") (= other.properties.hoehe "2") (= other.properties.mass 5)
                  (= other.properties.body "dynamic") (= root.properties.farbe "rot") (= root.properties.mass nil)))
      (check "Vorlage: Modell der Wurzel aus der Vorlage" (and (= root.model "a.glb#mesh2") (= root.kind :mesh)))
      (check "Vorlage: Verweis der Szene auf ein Kind eines Exemplars"
             (= (. nodes (. (by-key nodes "kiste") :parent) :key) "lampe-1/birne")))))

(let [(nodes problems _ _ document) (prefab-build "scene 1\nentity q\n  body mass=2\n  prefab lampe.scene\n"
                                                  {"lampe.scene" lamp-text})
      plain (st.read-scene "scene 1\nentity q\n  body mass=2\n" "ohne.scene")]
  (check "Pflichtfeld vor der Zeile prefab: keine Meldung; ohne prefab weiter gemeldet"
         (and nodes (= (length problems) 0) (= document.problem-count 0) (= (. (by-key nodes "q") :properties :mass) 2)
              (= plain.problem-count 1) (= (. plain.problems 1) "ohne.scene:3: body.kind fehlt (Pflicht)"))))

;; Die Vorlage ändert Farbe und Stärke: zwei Exemplare bekommen beides, das überschriebene nur die Stärke.
(let [changed (lamp-text:gsub "color=1,0.6,0.25 power=120" "color=0.2,0.4,1 power=300")
      (nodes problems) (prefab-build three-lamps {"lampe.scene" changed})]
  (check "Vorlage geändert: Exemplare ohne Überschreibung nehmen alles, das überschriebene behält seine Farbe"
         (and nodes (near3? (. (by-key nodes "lampe-1/licht") :light :color) [0.2 0.4 1])
              (near3? (. (by-key nodes "lampe-3/licht") :light :color) [0.2 0.4 1])
              (near3? (. (by-key nodes "lampe-2/licht") :light :color) [0 1 0])
              (near? (. (by-key nodes "lampe-2/licht") :light :intensity) 300))))

(let [text (.. "scene 1\nentity l\n  prefab lampe.scene\n  remove licht light\n  remove birne model\n"
               "  remove lampe extras\n  remove fehlt\n  override nix light power=1\n  remove l\n"
               "  remove birne/x\n  remove lampe body\n  remove lampe camera\n")
      (nodes problems) (prefab-build text {"lampe.scene" lamp-text})]
  (check "remove einer Komponente: Licht, Modell, freie Eigenschaften, Körper"
         (and nodes (= (. (by-key nodes "l/licht") :kind) :empty) (= (. (by-key nodes "l/licht") :light) nil)
              (= (. (by-key nodes "l/birne") :model) nil) (= (. (by-key nodes "l") :properties :farbe) nil)
              (= (. (by-key nodes "l") :properties :body) nil)))
  (check "remove und override ins Leere, die Wurzel: Meldungen mit Zeile"
         (and nodes (has-problem? problems "^probe%.scene:7: remove fehlt: keine solche Entity in der Vorlage lampe%.scene")
              (has-problem? problems "^probe%.scene:8: override nix: keine solche Entity")
              (has-problem? problems "^probe%.scene:9: remove l: keine solche Entity")
              (has-problem? problems "^probe%.scene:10: remove birne/x: keine solche Entity")
              (has-problem? problems "^probe%.scene:12: remove lampe camera: die Entity hat diese Komponente nicht"))))
(let [(nodes problems) (prefab-build "scene 1\nentity l\n  prefab lampe.scene\n  remove lampe\n"
                                     {"lampe.scene" lamp-text})]
  (check "remove der Wurzel über ihre Kennung: Meldung, alles bleibt"
         (and nodes (= (length nodes) 3) (has-problem? problems "^probe%.scene:4: remove lampe: das ist die Wurzel"))))

;; Geschachtelt: ein Wagen mit einer Laterne (Exemplar der Lampe), die der Wagen dimmt; die Szene färbt sie blau.
(local cart-text
       (.. "scene 1\nentity wagen \"Wagen\"\n  model path=a.glb#Boden\n"
           "entity laterne\n  parent entity=wagen\n  transform position=0,2,0\n  prefab lampe.scene\n"
           "  override licht light power=50\n  remove birne\n"
           "entity schild\n  parent entity=laterne/licht\n  transform position=0,0.5,0\n"))
(let [(nodes problems templates reader)
      (prefab-build (.. "scene 1\nentity wagen-1\n  transform position=10,0,0\n  prefab wagen.scene\n"
                        "  override laterne/licht light color=0,0,1\n  override laterne/lampe extras farbe=blau\n")
                    {"lampe.scene" lamp-text "wagen.scene" cart-text})]
  (check "geschachtelt: Kennungen außen/innen/Kind, Folge der Vorlage"
         (and nodes (= (keys-of nodes) "wagen-1,wagen-1/laterne,wagen-1/laterne/licht,wagen-1/schild")
              (= (length problems) 0)))
  (check "geschachtelt: Vorlagen je einmal gelesen, beide Pfade"
         (and nodes (= (table.concat templates ",") "wagen.scene,lampe.scene") (= (. reader.reads "lampe.scene") 1)))
  (when nodes
    (let [light (by-key nodes "wagen-1/laterne/licht")]
      (check "geschachtelt: außen gewinnt (Farbe der Szene), Mitte vor innen (Stärke des Wagens)"
             (and (near3? light.light.color [0 0 1]) (near? light.light.intensity 50)))
      (check "geschachtelt: Lagen über alle Ebenen, Eltern über übersetzte Verweise"
             (and (near3? light.position [10 3.5 0]) (= (. nodes light.parent :key) "wagen-1/laterne")
                  (= (. nodes (. (by-key nodes "wagen-1/laterne") :parent) :key) "wagen-1")
                  (= (. nodes (. (by-key nodes "wagen-1/schild") :parent) :key) "wagen-1/laterne/licht")
                  (near3? (. (by-key nodes "wagen-1/schild") :position) [10 4 0])))
      (check "geschachtelt: override über den Kennungspfad der Wurzel des inneren Exemplars"
             (= (. (by-key nodes "wagen-1/laterne") :properties :farbe) "blau"))
      (check "geschachtelt: auch die innere Wurzel weiß ihre Vorlage"
             (and (= (. (by-key nodes "wagen-1") :prefab) "wagen.scene")
                  (= (. (by-key nodes "wagen-1/laterne") :prefab) "lampe.scene"))))))

;; Fehler: Kreis, zu tief, keine Vorlage, zwei Wurzeln, import, Wurzel als Exemplar.
(fn nest [name next]
  (.. "scene 1\nentity w\nentity k\n  parent entity=w\n  prefab " next "\n"))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab a.scene\n"
                                  {"a.scene" (nest "a" "b.scene") "b.scene" (nest "b" "a.scene")})]
  (check "Kreis über Vorlagen: abgewiesen mit Datei, Zeile und Kette"
         (and (= nodes nil) (= cause "b.scene:5: Kreis über Vorlagen: probe.scene -> a.scene -> b.scene -> a.scene"))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab probe.scene\n" {"probe.scene" (nest "p" "probe.scene")})]
  (check "Kreis über die Szene selbst" (and (= nodes nil) (= cause "probe.scene:3: Kreis über Vorlagen: probe.scene -> probe.scene"))))
(fn chain-texts [count]
  (let [texts {}]
    (for [index 1 count]
      (tset texts (.. "t" index ".scene")
            (if (< index count) (nest index (.. "t" (+ index 1) ".scene")) "scene 1\nentity w\n")))
    texts))
(let [(nodes) (prefab-build "scene 1\nentity x\n  prefab t1.scene\n" (chain-texts 8))]
  (check "Tiefe 8 geht (die innerste Wurzel mit acht Gliedern)"
         (and nodes (by-key nodes "x/k/k/k/k/k/k/k") (= (length nodes) 8))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab t1.scene\n" (chain-texts 9))]
  (check "Tiefe 9 abgewiesen mit Kette"
         (and (= nodes nil) (= cause (.. "t8.scene:5: prefab t9.scene: Vorlagen tiefer als 8 geschachtelt (probe.scene -> "
                                         "t1.scene -> t2.scene -> t3.scene -> t4.scene -> t5.scene -> t6.scene -> "
                                         "t7.scene -> t8.scene -> t9.scene)")))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab fehlt.scene\n" {})]
  (check "Vorlage fehlt: Fehler mit Zeile"
         (and (= nodes nil) (= cause "probe.scene:3: prefab fehlt.scene: fehlt.scene: lässt sich nicht öffnen"))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab zwei.scene\n" {"zwei.scene" "scene 1\nentity a\nentity b\n"})]
  (check "zwei Wurzeln: Fehler"
         (and (= nodes nil) (= cause "probe.scene:3: prefab zwei.scene: zwei.scene: 2 Entitäten ohne parent (a, b); die Wurzel einer Vorlage ist genau eine"))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab g.scene\n" {"g.scene" "scene 1\nimport a.glb\nentity a\n"})]
  (check "Vorlage mit import: Fehler" (and (= nodes nil) (cause:find "eine Vorlage bindet keine glb ein" 1 true))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab v.scene\n"
                                  {"v.scene" "scene 1\nentity a\n  prefab lampe.scene\n" "lampe.scene" lamp-text})]
  (check "Wurzel als Exemplar: Fehler" (and (= nodes nil) (cause:find "die Wurzel a ist selbst ein Exemplar" 1 true))))
(let [(nodes cause) (prefab-build "scene 1\nentity x\n  prefab kaputt.scene\n" {"kaputt.scene" "scene 1\nentity a\nentity a\n"})]
  (check "Vorlage, die sich nicht lesen lässt: Fehler mit ihrer Zeile"
         (and (= nodes nil) (= cause "probe.scene:3: prefab kaputt.scene: kaputt.scene:3: entity a steht schon in Zeile 2"))))
(let [(nodes problems) (prefab-build (.. "scene 1\nentity x\n  prefab m.scene\nentity y\n  prefab m.scene\n"
                                         "entity z\n  prefab m.scene\n")
                                     {"m.scene" "scene 1\nentity a\n  light colr=1\n"})]
  (check "Meldung aus der Vorlage einmal, mit ihrer Datei und Zeile"
         (and nodes (= (length problems) 1) (= (. problems 1) "m.scene:3: light: Feld colr gibt es nicht"))))
(let [(nodes cause) (build "scene 1\nentity 000000000201 \"V\"\n  prefab prefab.scene\n")]
  (check "ohne reader.scene-document: Fehler statt still nichts"
         (and (= nodes nil) (cause:find "Vorlagen lassen sich hier nicht lesen" 1 true))))

;;; Lesbare Kennungen, freie Eigenschaften (extras), Einstellungen der Szene (environment).

(let [(nodes problems)
      (build (.. "scene 1\n"
                 "import a.glb\n"
                 "entity @Kiste\n  extras ziel=Tor\n"
                 "entity @Karren\n  extras ladung=Heu ladung_art=Ballen\n"
                 "remove @Pfosten extras\n"
                 "entity spieler \"Spieler\"\n  transform position=0,1,0 scale=0.5\n"
                 "  environment path=night.environment\n"
                 "entity hand-1\n  parent entity=spieler\n  transform position=1,0,0\n"
                 "entity zweite\n  environment path=nebel.environment\n"))]
  (let [box (by-name nodes "Kiste")
        cart (by-name nodes "Karren")
        player (by-name nodes "Spieler")
        hand (by-name nodes "hand-1")]
    (check "lesbare Kennung: Schlüssel und Name" (and player (= player.key "spieler") (= player.id "spieler")))
    (check "lesbare Kennung: parent, Lage relativ, gleichmäßige Größe als eine Zahl"
           (and hand (near3? player.scale [0.5 0.5 0.5]) (near3? hand.position [0.5 1 0])
                (= (. nodes hand.parent) player)))
    (check "extras an @Knoten: als Text in properties" (= box.properties.ziel "Tor"))
    (check "extras an @Knoten überschreibt eine Eigenschaft der glb (auch ein Feld ihrer Spielkomponente)"
           (= cart.properties.ladung "Heu"))
    (check "extras: Unterstrich wird Bindestrich wie in glb" (= (. cart.properties :ladung-art) "Ballen"))
    (check "remove @Knoten extras: freie Eigenschaften fort, die der Engine bleiben"
           (let [post (by-name nodes "Pfosten")]
             (and (= post.properties.body "static") (= post.properties.visible "false") (= post.properties.farbe nil))))
    (check "environment: Werte nach Schema am Knoten"
           (and player.environment (= player.environment.path "night.environment")))
    (check "environment: eine zweite wird gemeldet"
           (has-problem? problems "probe%.scene:15: zweite Entity mit environment %(es gilt die in Zeile 10%)"))))
(let [(nodes problems)
      (build (.. "scene 1\nentity marke\n  Gate locked=true\n  extras locked=false hinweis=x\n"))]
  (let [mark (by-name nodes "marke")]
    (check "extras gegen die Spielkomponente im selben Block: es gilt die Spielkomponente, mit Meldung"
           (and (= mark.properties.locked "true") (= mark.properties.hinweis "x")
                (has-problem? problems "probe%.scene:4: extras%.locked: nennt auch die Spielkomponente Gate")))))

;;; Matrizen: Zerlegen gibt die Winkel zurück, Kehrwert mal Matrix ergibt die Einheit.

(var seed 12345)
(fn random []
  (set seed (% (* seed 16807) 2147483647))
  (/ seed 2147483647))

(var bad 0)
(for [_ 1 500]
  (let [rotation [(* (- (random) 0.5) 3) (* (- (random) 0.5) 6) (* (- (random) 0.5) 6)]
        scale [(+ 0.2 (* 3 (random))) (+ 0.2 (* 3 (random))) (+ 0.2 (* 3 (random)))]
        position [(* 10 (random)) (* 10 (random)) (* 10 (random))]
        m (sn.matrix-of position rotation scale)
        (p r s) (sn.decompose m)
        again (sn.matrix-of p r s)
        unit (sn.multiply (sn.inverse m) m)]
    (var good (and (near3? p position 1e-9) (near3? s scale 1e-9)))
    (for [index 1 12]
      (when (not (near? (. again index) (. m index) 1e-9)) (set good false)))
    (for [index 1 12]
      (let [expected (if (or (= index 1) (= index 5) (= index 9)) 1 0)]
        (when (not (near? (. unit index) expected 1e-9)) (set good false))))
    (when (not good) (set bad (+ bad 1)))))
(check (.. "Matrizen: 500 zufällige Lagen zerlegt und zurück, Kehrwert (" bad ")") (= bad 0))

(if (= failures 0)
    (print (.. "scene_nodes_check: alle " checks " Prüfungen bestanden"))
    (do
      (print (.. "scene_nodes_check: " failures " von " checks " Prüfungen gescheitert"))
      (os.exit 1)))
