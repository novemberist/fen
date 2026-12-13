;; Was eine Szene aus Flächen macht statt aus Objekten: Ein Objekt mit einer dieser Eigenschaften steht nicht selbst
;; in der Welt, sondern gibt mit seinem Rahmen vor, wo etwas entsteht: Bewuchs (scatter), ein Decal (decal), ein
;; Gelände aus einer Höhenkarte (terrain), eine Leiter (ladder), eine Zone (zone). Aufgerufen wird das von scenes.fnl
;; beim Aufstellen und Abräumen einer Szene; instance ist deren Scene, nodes sind ihre Knoten.
;; Dazu das Verteilen von Bewuchs selbst (scatter-kinds, scatter-over).
(local engine (require :engine))
(local types (require :types))
(local zones (require :zones))
;; Bereiche liegen um die Mitte des Modells (node.center), nicht um seinen Ursprung; ohne Versatz ist das die
;; Position.
(local {: model-center} (require :model_bounds))

;; Leitern aus Szenen, mit Fuß und oberem Ende für die Wegfindung: navigate (npcs.fnl) legt sie nach dem Abtasten
;; dort an (ein neues Abtasten vergisst Leitern). Je Eintrag die Nummer der Leiter in der Physik und die beiden Enden.
(local ladders (or (rawget _G :__engine-ladders)
                   (let [fresh []]
                     (rawset _G :__engine-ladders fresh)
                     fresh)))

(engine.on-clear :areas (fn [] (engine.empty-table ladders)))

(fn forget-ladder [id]
  (engine.remove-ladder id)
  (for [k (length ladders) 1 -1]
    (when (= (. ladders k :id) id) (table.remove ladders k))))

(fn clear-after-greenery [instance]
  "Räumt ab, was beim Aufstellen nach dem Bewuchs entsteht: Bewuchs selbst, Decals, Zonen und Leitern."
  (each [_ layer (ipairs (or instance.greenery []))]
    (engine.remove-scatter layer))
  (set instance.greenery [])
  (each [_ id (ipairs (or instance.decals []))]
    (engine.remove-decal id))
  (set instance.decals [])
  (each [_ it (ipairs (or instance.zones []))]
    (zones.remove it))
  (set instance.zones [])
  (each [_ id (ipairs (or instance.ladders []))]
    (forget-ladder id))
  (set instance.ladders []))

(fn clear-areas [instance]
  "Räumt ab, was keinen Zustand im Spiel hat und beim Aufstellen neu entsteht: Gelände, Bewuchs, Decals, Zonen
  und Leitern (beim Abräumen einer Szene)."
  (each [_ id (ipairs (or instance.terrains []))]
    (engine.remove-terrain id))
  (set instance.terrains [])
  (clear-after-greenery instance))

;; Richtungen, in die man oben von einer Leiter aussteigt.
(local exits {"+x" [1 0] "-x" [-1 0] "+z" [0 1] "-z" [0 -1]})

(fn ladder-nodes [instance nodes]
  "Leitern: Jedes Objekt mit der Eigenschaft ladder wird zu einer Leiter in seinem Rahmen (achsenparallel, die Drehung
  zählt nicht); die Oberseite liegt am besten etwas über dem Boden, auf dem man oben aussteigt. Der Wert nennt die
  Richtung dorthin (+x, -x, +z oder -z); dann geht auch die Wegfindung darüber, mit dem Fuß 0,4 vor der Leiter und
  dem Ende 0,5 hinter ihr auf dem Boden oben. Das Objekt selbst steht nicht in der Welt."
  (each [_ id (ipairs (or instance.ladders []))]
    (forget-ladder id))
  (set instance.ladders [])
  (each [_ node (ipairs nodes)]
    (let [p node.properties]
      (when (and p.ladder node.bounds-half)
        (let [(x y z) (model-center node)
              half-x (* (. node.bounds-half 1) (math.abs (. node.scale 1)))
              half-y (* (. node.bounds-half 2) (math.abs (. node.scale 2)))
              half-z (* (. node.bounds-half 3) (math.abs (. node.scale 3)))
              id (engine.ladder (- x half-x) (- y half-y) (- z half-z) (+ x half-x) (+ y half-y) (+ z half-z))
              exit (. exits p.ladder)]
          (table.insert instance.ladders id)
          (when exit
            (let [[dx dz] exit
                  depth (+ (math.abs (* dx half-x)) (math.abs (* dz half-z)))
                  entry {: id
                         :bottom [(- x (* dx (+ depth 0.4))) (+ (- y half-y) 0.1) (- z (* dz (+ depth 0.4)))]
                         :top [(+ x (* dx (+ depth 0.5))) (+ y half-y) (+ z (* dz (+ depth 0.5)))]}]
              (table.insert ladders entry)
              ;; Steht das Gitter schon, gleich dort.
              (engine.nav-ladder (. entry.bottom 1) (. entry.bottom 2) (. entry.bottom 3)
                                 (. entry.top 1) (. entry.top 2) (. entry.top 3)))))))))

(fn terrain-nodes [instance nodes]
  "Gelände: Jedes Objekt mit der Eigenschaft terrain (Pfad einer Höhenkarte) wird zu einem Gelände in seinem Rahmen:
  Grundfläche und Höhe wie die des Objekts, die Unterseite ist die Höhe 0 der Karte. Dazu texture (Bild auf dem
  Boden), tiles (wie oft gekachelt) und detail. Das Objekt selbst steht nicht in der Welt. Läuft vor dem Bewuchs,
  der darauf stehen soll."
  (each [_ id (ipairs (or instance.terrains []))]
    (engine.remove-terrain id))
  (set instance.terrains [])
  (each [_ node (ipairs nodes)]
    (let [p node.properties]
      (when (and p.terrain node.bounds-half)
        (let [half-y (* (. node.bounds-half 2) (math.abs (. node.scale 2)))
              (x y z) (model-center node)
              id (engine.terrain p.terrain x (- y half-y) z
                                        (* 2 (. node.bounds-half 1) (math.abs (. node.scale 1)))
                                        (* 2 (. node.bounds-half 3) (math.abs (. node.scale 3)))
                                        (* 2 half-y) (or p.texture "") (or (tonumber p.tiles) 1)
                                        (or (tonumber p.detail) 0))]
          (when id (table.insert instance.terrains id)))))))

(fn zone-nodes [instance nodes]
  "Zonen: Jedes Objekt mit der Eigenschaft zone wird zu einer Zone in seinem Rahmen (zones.fnl): ein Quader mit
  seiner Drehung um die Hochachse, mit zone = sphere eine Kugel um seine Mitte, mit zone = mesh die Form seines
  Modells in seiner ganzen Lage (jeder Teil ein konvexer Teilraum; ohne Modell keine Zone). type nennt ein Struct unter
  Zone, die übrigen Eigenschaften stehen in dessen properties. Das Objekt selbst steht nicht in der Welt."
  (each [_ it (ipairs (or instance.zones []))]
    (zones.remove it))
  (set instance.zones [])
  (each [_ node (ipairs nodes)]
    (let [p node.properties]
      (when (and p.zone node.bounds-half (or (not= p.zone "mesh") p.model node.model
                                              (print (.. "Szene: Zone '" node.name
                                                         "' mit shape=mesh hat kein Modell (model path=…)"))))
        (let [half [(* (. node.bounds-half 1) (math.abs (. node.scale 1)))
                    (* (. node.bounds-half 2) (math.abs (. node.scale 2)))
                    (* (. node.bounds-half 3) (math.abs (. node.scale 3)))]
              ;; Mit Verhalten ist type dessen Komponentenart, kein Struct unter Zone.
              named (and p.type (not ((. (require :entity_scripts) :behavior?) p.type)) (types.find-type p.type))
              shape-model (when (= p.zone "mesh") (or p.model node.model))
              ;; Netzzonen nehmen das Modell in der Lage des Knotens (Ursprung), alle anderen liegen um seine Mitte.
              (x y z) (if shape-model
                          (values (. node.position 1) (. node.position 2) (. node.position 3))
                          (model-center node))
              it (zones.zone {: x : y : z
                              : half :yaw (. node.rotation 2)
                              :model shape-model :rotation (when shape-model node.rotation)
                              :scale (when shape-model node.scale)
                              :radius (when (= p.zone "sphere") (math.max (. half 1) (. half 2) (. half 3)))
                              :name node.name :properties p :type (when (and named named.fields) named)})]
          (when (and p.type (not ((. (require :entity_scripts) :behavior?) p.type)) (not (and named named.fields)))
            (print (.. "Szene: Zone '" node.name "' nennt den Typ " p.type ", den kein Skript als Struct angelegt hat")))
          (set node.zone-id (and it it.id))
          (when it (table.insert instance.zones it)))))))

(local decal-told {})
(local decal-materials (require :decal_materials))

(fn decal-nodes [instance nodes]
  "Decals: Jedes Objekt mit der Eigenschaft decal (Pfad einer .material mit surface domain=decal) wird
  zu einem Decal in seinem Quader; das Bild fällt entlang seiner y-Achse (in Blender die z-Achse: ein flacher Quader
  auf dem Boden projiziert nach unten). Dazu far und angle; Mischart und Aussehen stehen im Material.
  Das Objekt selbst steht nicht in der Welt."
  (each [_ id (ipairs (or instance.decals []))]
    (engine.remove-decal id))
  (set instance.decals [])
  (each [_ node (ipairs nodes)]
    (let [p node.properties]
      (when (and p.decal node.bounds-half (not (p.decal:match "%.material$")))
        ;; Ein Bild nennt die Komponente nicht; ein Material mit einem Knoten sample ersetzt es.
        (when (not (. decal-told p.decal))
          (tset decal-told p.decal true)
          (print (.. "Szene: decal " p.decal ": Decals nennen eine .material "
                     "(surface domain=decal, Bild über einen Knoten sample)"))))
      (when (and p.decal node.bounds-half (p.decal:match "%.material$"))
        (let [look (decal-materials.look p.decal)
              id (and look (decal-materials.make look {:far (tonumber p.far) :angle (tonumber p.angle)}))
              (x y z) (model-center node)]
          (when id
            (engine.place-decal id x y z
                                (. node.rotation 1) (. node.rotation 2) (. node.rotation 3)
                                (* 2 (. node.bounds-half 1) (math.abs (. node.scale 1)))
                                (* 2 (. node.bounds-half 2) (math.abs (. node.scale 2)))
                                (* 2 (. node.bounds-half 3) (math.abs (. node.scale 3))))
            (table.insert instance.decals id)))))))

(fn scatter-kinds [path]
  "Die Arten, die eine Datei zum Verteilen anbietet: Enthält eine glTF-Datei mehrere Objekte (in Blender eine
  Collection von Pflanzen, als eine Datei exportiert), ist jedes eine Art, mit ihrem Anteil in der Eigenschaft
  weight (Vorgabe 1) und, wenn gewünscht, eigenen min-scale, max-scale, slope, align und far. Liefert eine
  Liste von {:model :weight :properties}; für ein einzelnes Modell eine Liste mit ihm allein. Wo die Objekte in der
  Datei stehen, spielt keine Rolle; ihr Ursprung ist der Fuß der Pflanze."
  (let [kinds []
        nodes (and (or (path:match "%.glb$") (path:match "%.gltf$")) (engine.scene-nodes path 0 0 0 0 0 0 1 1 1))]
    (each [_ node (ipairs (or nodes []))]
      (when (and node.model (not node.detail-of))
        (table.insert kinds {:model node.model :weight (math.max 0 (or (tonumber node.properties.weight) 1))
                             :properties node.properties})))
    (if (> (length kinds) 1) kinds [{:model path :weight 1 :properties {}}])))

(fn kind-layer [kind number settings]
  "Legt die Schicht für eine Art an (die number-te der Datei) und stellt sie ein: settings sind die Einstellungen der
  Fläche (far, min-scale, max-scale, slope, align, mask, clumps, clump-strength, feather, variation, foot,
  foot-height, low, high, min-slope), die gleichnamigen Eigenschaften der Art gehen ihnen vor. Liefert
  die Schicht oder nil."
  (let [p kind.properties
        layer (engine.scatter-layer kind.model (or (tonumber p.far) settings.far 60))]
    (when layer
      (engine.set-scatter-look layer (or (tonumber p.min-scale) settings.min-scale 0.8)
                               (or (tonumber p.max-scale) settings.max-scale 1.2)
                               (or (tonumber p.slope) settings.slope 40)
                               (if (not= p.align nil) (= p.align "true") (= settings.align true)))
      (when settings.mask (engine.set-scatter-mask layer settings.mask))
      (let [clumps (or (tonumber p.clumps) settings.clumps)]
        (when clumps
          (engine.set-scatter-clumps layer clumps (or (tonumber p.clump-strength) settings.clump-strength 0.8))))
      ;; Jede Art hat ihre Büschel woanders: Sonst häuften sich die Steine dort, wo das Gras dicht steht.
      (engine.set-scatter-spread layer (or (tonumber p.feather) settings.feather 0) (* 37.7 (- number 1))
                                 (* 91.3 (- number 1)))
      (engine.set-scatter-nature layer (or (tonumber p.variation) settings.variation 0.5)
                                 (or (tonumber p.foot) settings.foot 0.35)
                                 (or (tonumber p.foot-height) settings.foot-height 0.25))
      (engine.set-scatter-band layer (or (tonumber p.low) settings.low -1e30) (or (tonumber p.high) settings.high 1e30)
                               (or (tonumber p.min-slope) settings.min-slope 0))
      layer)))

(fn scatter-layers [path settings amount seed]
  "Legt für jede Art, die die Datei anbietet, eine eingestellte Schicht an, noch ohne Exemplare. Liefert eine Liste
  von {:layer :count :seed}: so viele Exemplare (ihr Anteil an amount) mit eigener Zufallsfolge, damit nicht alle
  Arten an denselben Stellen stehen."
  (let [kinds (scatter-kinds path)
        layers []]
    (var total 0)
    (each [_ kind (ipairs kinds)]
      (set total (+ total kind.weight)))
    (each [number kind (ipairs kinds)]
      (when (and (> kind.weight 0) (> total 0))
        (let [layer (kind-layer kind number settings)]
          (when layer
            (table.insert layers {: layer :count (math.floor (+ 0.5 (* amount (/ kind.weight total))))
                                  :seed (+ seed (* 7919 (- number 1)))})))))
    layers))

(fn fill-layers [layers area top ground]
  "Verteilt in die Schichten aus scatter-layers über die Fläche area (x0 z0 x1 z1). Liefert die Zahl der Exemplare."
  (var placed 0)
  (each [_ entry (ipairs layers)]
    (set placed (+ placed (engine.fill-scatter entry.layer (. area 1) (. area 2) (. area 3) (. area 4) top entry.count
                                               entry.seed ground))))
  placed)

(fn scatter-over [path settings area top amount seed ground]
  "Verteilt, was die Datei anbietet (ein Modell oder mehrere Arten nach ihren Anteilen), über die Fläche area
  (x0 z0 x1 z1). Liefert die Liste der Schichten und die Zahl aller Exemplare."
  (let [entries (scatter-layers path settings amount seed)
        placed (fill-layers entries area top ground)]
    (values (icollect [_ entry (ipairs entries)] entry.layer) placed)))

(fn scatter-plan [node index]
  "Was ein Objekt mit der Eigenschaft scatter verteilt (siehe scatter-nodes), als Tabelle {:path :settings :area
  :top :amount :seed :ground}; ground ist der Name des Objekts, auf dem allein etwas stehen darf. nil für andere."
  (let [p node.properties]
    (when (and p.scatter node.bounds-half)
      (let [(x y z) (model-center node)
            half-x (* (. node.bounds-half 1) (math.abs (. node.scale 1)))
            half-y (* (. node.bounds-half 2) (math.abs (. node.scale 2)))
            half-z (* (. node.bounds-half 3) (math.abs (. node.scale 3)))]
        {:path p.scatter
         :settings {:far (tonumber p.far) :min-scale (tonumber p.min-scale)
                    :max-scale (tonumber p.max-scale) :slope (tonumber p.slope)
                    :align (= p.align "true") :mask p.mask
                    :clumps (tonumber p.clumps) :clump-strength (tonumber p.clump-strength)
                    :feather (tonumber p.feather) :variation (tonumber p.variation)
                    :foot (tonumber p.foot) :foot-height (tonumber p.foot-height)
                    :low (tonumber p.low) :high (tonumber p.high)
                    :min-slope (tonumber p.min-slope)}
         :area [(- x half-x) (- z half-z) (+ x half-x) (+ z half-z)]
         :top (+ y half-y)
         :amount (or (tonumber p.count) (* 4 half-x half-z (or (tonumber p.density) 1)))
         :seed (or (tonumber p.seed) index)
         :ground p.ground}))))

(fn scatter-nodes [instance nodes]
  "Bewuchs und Kleinkram: Jedes Objekt mit der Eigenschaft scatter (Pfad eines Modells oder einer Datei mit
  mehreren Arten, siehe scatter-kinds) gibt die Fläche vor, über die verteilt wird; es selbst steht nicht in der
  Welt. Dazu count oder density (je Flächeneinheit), far, min-scale, max-scale, slope, align, mask (Bild als
  Dichtekarte), clumps und clump-strength (Büschel), feather (Strecke, über die der Bewuchs zum Rand hin ausdünnt),
  variation und foot (Farbunterschiede und dunkler Fuß), low, high und min-slope (nur in diesen Höhen, nur an
  Hängen), seed und ground (Name des Objekts, auf dem allein etwas stehen darf). Läuft, wenn alle Körper
  der Szene und die Gelände stehen: Die Höhe kommt von deren Kollision."
  ;; Vor dem Verteilen fort, was erst danach entsteht, nicht aber die eben angelegten Gelände.
  (clear-after-greenery instance)
  (each [index node (ipairs nodes)]
    (let [plan (scatter-plan node index)]
      (when plan
        (let [ground (and plan.ground (. instance.by-name plan.ground))
              ground-entity (if (= (type ground) :number) ground
                                ground ground.entity)
              entries (scatter-layers plan.path plan.settings plan.amount plan.seed)]
          (fill-layers entries plan.area plan.top (or ground-entity -1))
          (each [_ entry (ipairs entries)]
            (table.insert instance.greenery entry.layer)))))))

{: ladders : ladder-nodes : clear-areas : terrain-nodes : decal-nodes : zone-nodes : scatter-nodes
 : scatter-kinds : scatter-over : scatter-plan : scatter-layers : fill-layers}
