;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Modelle und ihre
;; Teile (Materialien), Detailstufen, Laden im Hintergrund und Freigeben, Platzhalter für die Ferne, Szenendateien.
;; Engine-Seite: src/engine/api_models.f90, api_far.f90, api_scenes.f90, für das Vorabladen api_entities.f90.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))
;; Native Ergebnisfelder mit fester Adresse, ohne neue Zeigerobjekte je Abfrage.
(local read-scene-node-values (fixed-result :scene_node_values "void (*)(int, int, float, float, float, float, float, float, float, float, float)" c.engine_scene_node_values))
(local read-model-color (fixed-result :model_color "void (*)(const char *)" c.engine_model_color))
(local read-part-material (fixed-result :part_material "void (*)(const char *, int)" c.engine_model_part_material))
(local {: text} (require :engine_base))

;; Teile eines Modells: je Material einer, bei bewegten Modellen je Knoten und Material. Wo eine Funktion einen Teil
;; nimmt, ist das seine Nummer (ab 1), der Name eines Materials (alle Teile damit) oder nil für alle; sie liefert die
;; Zahl der gemeinten Teile.
(local sampler-channels {:color 0 :normal 1 :surface 2 :specular 3 :specular-color 4 :emission 5})
(fn set-model-map-sampler [path material channel options]
  "Vor dem Laden je Teilkarte {:anisotropy 2|4|8|16}; nil nimmt die Regel zurück, false sperrt eine Modellregel."
  (let [code (. sampler-channels channel)]
    (if (or (= code nil) (not= (type path) :string)
            (and (not= material nil) (not= (type material) :string))
            (and (not= options nil) (not= options false)
                 (or (not= (type options) :table)
                     (not (or (= options.anisotropy 2) (= options.anisotropy 4)
                              (= options.anisotropy 8) (= options.anisotropy 16))))))
        (do (print "Teilkarten-Sampler: Karte oder :anisotropy ungültig; alter Stand bleibt.") false)
        (do
          (var valid true)
          (when (= (type options) :table)
            (each [key _ (pairs options)]
              (when (not= key :anisotropy) (set valid false))))
          (if (not valid)
              (do (print "Teilkarten-Sampler: unbekanntes Feld; alter Stand bleibt.") false)
              (c.engine_set_model_map_sampler path (or material "") code (= options nil)
                (if (= (type options) :table) options.anisotropy 0)))))))

(local map-fields {:color true :normal true :orm true :occlusion true :rough true :metal true :emission true
                   :packed true})
(fn set-model-maps [path material maps]
  "Vor dem Laden Karten je Material aus Bilddateien {:color :normal :orm :occlusion :rough :metal :emission};
  occlusion/rough/metal packt die Engine zu einer Oberflächenkarte (statt orm). packed true: Die
  Oberflächenkarte ist schon gepackt (R Verdeckung, G Rauheit, B Metall, A Emissionsmaske) wie der gebackene Satz und
  läuft im Modus 2 (ohne Oberflächenkarte: Meldung, false). Material nil: das ganze Modell; maps nil nimmt den Satz
  zurück. Unbekannte Felder oder Werte der falschen Art: Meldung, false."
  (if (or (not= (type path) :string) (and (not= material nil) (not= (type material) :string))
          (and (not= maps nil) (not= (type maps) :table)))
      (do (print "Karten: Pfad, Material oder Satz ungültig; alter Stand bleibt.") false)
      (do
        (var valid true)
        (each [key value (pairs (or maps {}))]
          (when (not (. map-fields key)) (set valid false))
          (when (and (= key :packed) (not= (type value) :boolean)) (set valid false))
          (when (and (not= key :packed) (not= (type value) :string)) (set valid false)))
        (if (not valid)
            (do (print "Karten: unbekanntes Feld oder kein Pfad; alter Stand bleibt.") false)
            (let [m (or maps {})]
              (c.engine_set_model_maps path (or material "") (= maps nil) (or m.color "") (or m.normal "")
                                       (or m.orm "") (or m.occlusion "") (or m.rough "") (or m.metal "")
                                       (or m.emission "") (= m.packed true)))))))

(fn set-model-two-sided [path material both]
  "Vor dem Laden zweiseitig je Material: true, false (auch gegen doubleSided der Datei), nil nimmt die Regel
  zurück. Material nil: das ganze Modell."
  (if (or (not= (type path) :string) (and (not= material nil) (not= (type material) :string))
          (and (not= both nil) (not= (type both) :boolean)))
      (do (print "Zweiseitig: Pfad, Material oder Wert ungültig; alter Stand bleibt.") false)
      (c.engine_set_model_two_sided path (or material "") (= both nil) (= both true))))

(fn set-model-blend-rule [path material mode]
  "Vor dem Laden die Mischart je Material (:opaque :alpha :add :multiply :multiply2 :multiply-add
  :screen); der Teil lädt, als setzte set-model-blend sie gleich danach, und die Prüfungen beim Laden sehen sie
  (:scene-depth verlangt :alpha oder :add). nil nimmt die Regel zurück. Material nil: das ganze Modell."
  (if (or (not= (type path) :string) (and (not= material nil) (not= (type material) :string))
          (and (not= mode nil) (not= (type mode) :string)))
      (do (print "Mischart: Pfad, Material oder Art ungültig; alter Stand bleibt.") false)
      (c.engine_set_model_blend_rule path (or material "") (= mode nil) (or mode ""))))

(fn model-part-two-sided [model part]
  "Was die Modelldatei für den Teil (ab 1) zu zweiseitig sagt (ohne Regel); nil ohne Modell oder Teil."
  (let [value (c.engine_model_part_two_sided model part)]
    (when (>= value 0) (= value 1))))

(fn for-parts [action target part value]
  (if (= (type part) :string)
      (action target 0 part (or value ""))
      (action target (or part 0) "" (or value ""))))

(fn model-part [model material]
  "Nummer des ersten Teils mit dem Material dieses Namens, oder nil."
  (let [number (c.engine_model_part_find model material)]
    (when (> number 0) number)))

(fn set-model-blend [model part mode]
  "Wie Teile ins Bild gemischt werden: :add addiert (leuchtet selbst, ohne Tiefe und Schatten), :alpha mischt
  durchsichtig, :opaque deckt; :multiply, :multiply2, :multiply-add und :screen verrechnen RGB mit dem HDR-Ziel.
  nil gilt wieder wie in der Datei."
  (for-parts c.engine_model_set_blend model part mode))

;; Mischart je Entity; die Arten als Zahl wie entity_blend_mode (1 opaque … 7 screen).
(local entity-blend-names [:opaque :alpha :add :multiply :multiply2 :multiply-add :screen])
(local entity-blend-codes (collect [code name (ipairs entity-blend-names)] (values name code)))
;; Meldungen einmal je Text (ein Aufruf im update meldete sonst jeden Schritt).
(local entity-blend-told {})

(fn entity-part [entity part]
  (if (= (type part) :number) (when (and (= part (math.floor part)) (>= part 1)) part)
      (= (type part) :string)
      (let [model (text (c.engine_entity_model entity))
            number (if (= model "") 0 (c.engine_model_part_find model part))]
        (when (> number 0) number))))

(fn set-entity-blend [entity part mode]
  "Mischart von Teilen dieser einen Entity, mit denselben Arten wie set-model-blend (:opaque, :alpha, :add,
  :multiply, :multiply2, :multiply-add, :screen); andere Entities desselben Modells bleiben. part: Teilnummer ab 1,
  Materialname (alle Teile damit) oder 0/nil für alle Teile. mode nil nimmt die eigene Art zurück, dann gilt wieder
  die des Modells. Liefert true oder false (unbekannte Entity, Teil oder Art; dann ändert sich nichts)."
  (let [ok (and (or (= mode nil) (. entity-blend-codes mode))
                (if (= (type part) :string)
                    (c.engine_set_entity_blend entity 0 part (if mode (tostring mode) ""))
                    (c.engine_set_entity_blend entity (or part 0) "" (if mode (tostring mode) ""))))]
    (when (not ok)
      (let [line (.. "Mischart der Entity: " (if (. entity-blend-codes (or mode :opaque))
                                                  (.. "kein Teil " (tostring part) " an Entity " (tostring entity))
                                                  (.. "unbekannte Art " (tostring mode) " ("
                                                      (table.concat entity-blend-names ", ") " oder nil)"))
                     "; alter Stand bleibt.")]
        (when (not (. entity-blend-told line))
          (tset entity-blend-told line true)
          (print line))))
    (= ok true)))

(fn entity-blend [entity part]
  "Die eigene Mischart der Entity für einen Teil (Nummer ab 1 oder Materialname: der erste Teil damit) als
  Schlüsselwort, nil ohne eigene Art (es gilt die des Modells) oder ohne Teil."
  (let [p (entity-part entity part)
        code (if p (c.engine_entity_blend_mode entity p) -1)]
    (when (> code 0) (. entity-blend-names code))))

(fn entity-blends [entity]
  "Alle eigenen Mischarten der Entity als Liste [teil art]; leer ohne Angabe. Für Spielstände und Abzüge."
  (let [result []]
    (when (> (c.engine_entity_blend_mode entity 0) 0)
      (for [part 1 (c.engine_model_part_count (text (c.engine_entity_model entity)))]
        (let [code (c.engine_entity_blend_mode entity part)]
          (when (> code 0) (table.insert result [part (. entity-blend-names code)])))))
    result))

(fn set-model-texture [model part path]
  "Tauscht die Farbtextur von Teilen gegen das Bild aus einer Datei, für alle Entities mit dem Modell; nil als Pfad
  stellt das Bild der Datei wieder her."
  (for-parts c.engine_model_set_texture model part path))

(fn set-model-part-map [model part channel source]
  "Gibt Teilen ein Bild als Karte (:color, :normal, :surface, :emission): eine Bilddatei oder ein eingebettetes Bild
  `<Datei>#image<N>` (wie model-part-map es nennt); nil stellt die Karte der Datei wieder her. Normalen und Oberfläche
  liest der Shader als Zahlen, die Oberfläche gepackt wie in der Datei (R Verdeckung, G Rauheit, B Metall). Für die
  Vorschau des Materialeditors: Ein glb-Material zeigt auf einem fremden Körper dieselben Bilder wie am Modell."
  (if (= (type part) :string)
      (c.engine_model_set_part_map model 0 part (tostring channel) (or source ""))
      (c.engine_model_set_part_map model (or part 0) "" (tostring channel) (or source ""))))

(fn set-model-environment [model part path strength mode]
  "Umgebungskarte für Teile: ein Bild als Kugelkarte an der Spiegelrichtung, strength die Stärke (Vorgabe 1), mode
  :add (Vorgabe: kommt als Glanz dazu) oder :double (beleuchtete Farbe mal Bild mal 2). nil als Pfad stellt die Karte
  der Datei wieder her."
  (if (= (type part) :string)
      (c.engine_model_set_environment model 0 part (or path "") (or strength 1) (or mode ""))
      (c.engine_model_set_environment model (or part 0) "" (or path "") (or strength 1)
                                      (or mode ""))))

(fn set-model-unlit [model part on]
  "Grundfarbe ohne Licht und Materialdunst; true an, false aus, nil stellt die Datei wieder her."
  (let [value (if (= on nil) -1 on 1 0)]
    (if (= (type part) :string)
        (c.engine_model_set_unlit model 0 part value)
        (c.engine_model_set_unlit model (or part 0) "" value))))

(fn set-model-diffuse [model part name]
  "Diffusmodell des direkten Lichts für Teile (Nummer ab 1, Materialname oder nil für alle): dieselben Namen wie
  set-diffuse-model; nil nimmt die eigene Wahl zurück, dann gilt das Modell der Welt. Liefert die Zahl der Teile."
  (let [chosen (if (= name nil) "" (tostring name))
        count (if (= (type part) :string)
                  (c.engine_model_set_diffuse model 0 part chosen)
                  (c.engine_model_set_diffuse model (or part 0) "" chosen))]
    (when (< count 0)
      (error (.. "unbekanntes Diffusmodell: " chosen) 2))
    count))

(fn set-model-specular [model part factor red green blue]
  "Glanzanteil des Nichtmetalls für Teile: factor von 0 (kein Glanz, nur die stumpfe Farbe) bis 1 (die üblichen
  4 %), dahinter freiwillig die Farbe des Glanzes (Vorgabe 1 1 1). nil als factor stellt wieder her, was die Datei
  sagt."
  (if (= (type part) :string)
      (c.engine_model_set_specular model 0 part (or factor -1) (or red 1) (or green 1) (or blue 1))
      (c.engine_model_set_specular model (or part 0) "" (or factor -1) (or red 1) (or green 1)
                                   (or blue 1))))

;; Setzer je Teil. part ist eine Nummer ab 1, ein Materialname oder nil für alle; nil als Wert stellt die Datei
;; wieder her (die Engine nimmt dafür einen negativen Wert).
(fn part-call1 [action model part a]
  (if (= (type part) :string) (action model 0 part a) (action model (or part 0) "" a)))
(fn part-call2 [action model part a b]
  (if (= (type part) :string) (action model 0 part a b) (action model (or part 0) "" a b)))
(fn part-call3 [action model part a b c]
  (if (= (type part) :string) (action model 0 part a b c) (action model (or part 0) "" a b c)))
(fn part-call4 [action model part a b c d]
  (if (= (type part) :string)
      (action model 0 part a b c d)
      (action model (or part 0) "" a b c d)))

(fn set-model-base-color [model part red green blue alpha]
  "Grundfarbe von Teilen (0 bis 1, Deckkraft als vierter Wert; nil als Wert: wie die Datei)."
  (part-call4 c.engine_model_set_base_color model part (or red -1) (or green -1) (or blue -1)
             (or alpha (if (or (= red nil) (= green nil) (= blue nil)) -1 1))))

(fn set-model-metal [model part value]
  "Metallanteil von Teilen, 0 bis 1; nil stellt die Datei wieder her."
  (part-call1 c.engine_model_set_metal model part (or value -1)))

(fn set-model-roughness [model part value]
  "Rauheit von Teilen, 0 bis 1; nil stellt die Datei wieder her."
  (part-call1 c.engine_model_set_roughness model part (or value -1)))

(fn set-model-emission [model part red green blue]
  "Eigenleuchten von Teilen; nil als Wert stellt die Datei wieder her."
  (part-call3 c.engine_model_set_emission model part (or red -1) (or green -1) (or blue -1)))

(fn set-model-normal-strength [model part value]
  "Stärke der Normalenkarte von Teilen; nil stellt die Datei wieder her."
  (part-call1 c.engine_model_set_normal_strength model part (or value -1)))

(fn set-model-occlusion-strength [model part value]
  "Stärke der Verdeckung aus der Oberflächenkarte (Kanal R) von Teilen, 0 bis 1; nil stellt die Datei wieder her."
  (part-call1 c.engine_model_set_occlusion_strength model part (or value -1)))

(fn set-model-sway [model part value]
  "Wiegen im Wind von Teilen (der Knoten wind am Eckpunkt-Ausgang einer .material setzt
  es): Anteil der Höhe, um den sich die Spitze im Sturm neigt; nil oder 0 steht still."
  (part-call1 c.engine_model_set_sway model part (or value 0)))

(fn set-model-alpha-cutoff [model part value]
  "Alphaschwelle zum Ausstanzen von Teilen, 0 bis 1 (0 stanzt nicht aus); :dither rastert Alpha statt einer Schwelle
  (Mischart dither); nil stellt die Datei wieder her."
  (part-call1 c.engine_model_set_alpha_cutoff model part (if (= value :dither) 2 (or value -1))))

(fn set-model-part-uv-scroll [model part u v]
  "Lässt Teile mit (u, v) Kacheln pro Sekunde wandern. Teilnummer ab 1, Materialname oder nil für alle. Ein
  fehlendes u stellt die Modelldatei wieder her, fehlendes v bedeutet 0. Liefert die Zahl der gesetzten Teile."
  (let [reset (= nil u)]
    (if (or (not= (type model) :string)
            (and (not= part nil) (not= (type part) :string)
                 (not (and (= (type part) :number) (<= 1 part 2147483647) (= part (math.floor part)))))
            (and (not reset) (or (not= (type u) :number) (and (not= v nil) (not= (type v) :number)))))
        0
        (part-call3 c.engine_model_set_part_uv_scroll model part reset (or u 0) (if reset 0 (or v 0))))))

(fn set-model-part-scatter [model part amount red green blue]
  "Streuung unter der Oberfläche je Teil; nil als amount stellt die Datei wieder her."
  (part-call4 c.engine_model_set_part_scatter model part (or amount -1) (or red -1) (or green -1) (or blue -1)))

(fn set-model-part-coat [model part strength roughness]
  "Klarlack je Teil; nil als strength stellt die Datei wieder her."
  (part-call2 c.engine_model_set_part_coat model part (or strength -1) (or roughness 0.05)))

(fn set-model-part-grain [model part strength turn-degrees]
  "Gerichteter Glanz je Teil; nil als strength stellt die Datei wieder her."
  (part-call2 c.engine_model_set_part_grain model part (or strength -1) (or turn-degrees 0)))

(fn set-model-part-sheen [model part red green blue]
  "Samtglanz je Teil; nil als Wert stellt die Datei wieder her."
  (part-call3 c.engine_model_set_part_sheen model part (or red -1) (or green -1) (or blue -1)))

(local blend-names {0 :opaque 1 :masked 2 :translucent 3 :additive 4 :multiply 5 :multiply2 6 :multiply-add 7 :screen
                    8 :dither})

(fn model-part-material [model part]
  "Werte eines Teils als Tabelle, wirksam (:base :metal :roughness :normal-strength :occlusion-strength
  :emission :alpha-cutoff :scatter :coat :sheen) und aus der Datei (:file-base, :file-metal, :file-roughness,
  :file-normal-strength, :file-occlusion-strength, :file-emission, :file-alpha-cutoff, :file-scatter, :file-coat,
  :file-sheen), Glanzanteil :specular und :file-specular je [r g b Faktor], Mischart :blend und :file-blend (:opaque
  :masked :dither :translucent :additive :multiply :multiply2 :multiply-add :screen, die Namen von surface blend=), Wiegen im
  Wind :sway. nil ohne gültigen Teil."
  (let [v (read-part-material model part)]
    (when (> (. v 48) 0)
      {:base [(. v 0) (. v 1) (. v 2) (. v 3)]
       :metal (. v 4) :roughness (. v 5) :normal-strength (. v 6) :occlusion-strength (. v 7)
       :emission [(. v 8) (. v 9) (. v 10)] :alpha-cutoff (. v 11)
       :scatter [(. v 12) (. v 13) (. v 14) (. v 15)] :coat [(. v 16) (. v 17) (. v 18) (. v 19)]
       :sheen [(. v 20) (. v 21) (. v 22) (. v 23)]
       :file-base [(. v 24) (. v 25) (. v 26) (. v 27)]
       :file-metal (. v 28) :file-roughness (. v 29) :file-normal-strength (. v 30)
       :file-occlusion-strength (. v 31) :file-emission [(. v 32) (. v 33) (. v 34)]
       :file-alpha-cutoff (. v 35) :file-scatter [(. v 36) (. v 37) (. v 38) (. v 39)]
       :file-coat [(. v 40) (. v 41) (. v 42) (. v 43)] :file-sheen [(. v 44) (. v 45) (. v 46) (. v 47)]
       :specular [(. v 49) (. v 50) (. v 51) (. v 52)] :file-specular [(. v 53) (. v 54) (. v 55) (. v 56)]
       ;; Die Mischart, wirksam und aus der Datei.
       :blend (. blend-names (. v 57)) :file-blend (. blend-names (. v 58))
       :sway (. v 59)})))

(fn set-model-rules-live [model on]
  "Nimmt Regeln (Programme, Karten, Sampler) für dieses geladene Modell an, bis rebuild-model sie anwendet."
  (c.engine_model_rules_live model (if on true false)))

(fn rebuild-model [model]
  "Baut ein geladenes Modell an Ort und Stelle neu; Nummer und Entities bleiben."
  (c.engine_model_rebuild model))

(fn set-texture [entity part path]
  "Wie set-model-texture, nur für diese Entity; nil als Pfad nimmt den Tausch zurück."
  (for-parts c.engine_entity_set_texture entity part path))

(fn prepare-model-collision [path position]
  "Registriert den Kollisionsvorbau einer festen Geländeinstanz vor dem Vorladen."
  (c.engine_model_prepare_collision path (. position 1) (. position 2) (. position 3)))

;; Automatische Detailstufen: Wunsch und Schwelle je Modell stehen in <Modell>.model (model_files.fnl).
(fn model-detail-triangles [path level]
  "Dreiecke der automatischen Stufe level (ohne Angabe oder 0: des feinen Modells); nil, wenn es sie nicht
  gibt."
  (let [count (c.engine_model_detail_triangles path (or level 0))]
    (if (>= count 0) count nil)))

(fn model-detail-error [path level]
  "Abweichung der automatischen Stufe level in Einheiten des Modells; nil, wenn es sie nicht gibt."
  (let [size (c.engine_model_detail_error path level)]
    (if (>= size 0) size nil)))

;; Szenenbeschreibungen lesen. Das läuft beim Laden, nicht pro Frame, und darf Tabellen anlegen.

(fn scene-nodes [path x y z rotation-x rotation-y rotation-z scale-x scale-y scale-z quiet]
  "Liest die Knoten der Szenendatei path, als stünde die Szene an der angegebenen Stelle, und liefert sie als Liste
  von Tabellen (Eltern vor Kindern); nil, wenn die Datei nicht ladbar ist. Angelegt wird nichts. Jeder Knoten hat
  name, parent (Stelle in der Liste oder nil), kind (:empty :mesh :light :camera), position, rotation, scale,
  forward (je drei Zahlen) und properties (Schlüssel zu Text); je nach Art dazu model, mesh-name, bounds-center, bounds-half, center (Mitte des Modells in der Welt),
  light (kind, color, intensity, range) oder camera (fov im Bogenmaß, near, far). Mit quiet ohne die Zeile „Szene
  geladen“ (internes Lesen wie der Rahmen einer ganzen Modelldatei); Fehler stehen trotzdem in der Ausgabe."
  (let [scene (if quiet (c.engine_scene_read path) (c.engine_scene_load path))]
    (when (>= scene 0)
      (let [nodes []
            kinds [:empty :mesh :light :camera]
            light-kinds [:point :sun :spot]]
        (for [index 0 (- (c.engine_scene_node_count scene) 1)]
          (let [v (read-scene-node-values scene index x y z rotation-x rotation-y rotation-z scale-x scale-y scale-z)
                parent (c.engine_scene_node_parent scene index)
                node {:name (or (text (c.engine_scene_node_name scene index)) "")
                      :parent (when (>= parent 0) (+ parent 1))
                      :kind (. kinds (+ 1 (c.engine_scene_node_kind scene index)))
                      :position [(. v 0) (. v 1) (. v 2)]
                      :rotation [(. v 3) (. v 4) (. v 5)]
                      :scale [(. v 6) (. v 7) (. v 8)]
                      :forward [(. v 9) (. v 10) (. v 11)]
                      :properties {}}]
            (when (= node.kind :mesh)
              (set node.bounds-center [(. v 12) (. v 13) (. v 14)])
              (set node.center [(. v 27) (. v 28) (. v 29)])
              (set node.bounds-half [(. v 15) (. v 16) (. v 17)]))
            (when (= node.kind :light)
              (set node.light {:kind (. light-kinds (. v 23)) :color [(. v 18) (. v 19) (. v 20)]
                               :intensity (. v 21) :range (. v 22)
                               :inner (. v 30) :outer (. v 31)}))
            (when (= node.kind :camera)
              (set node.camera {:fov (. v 24) :near (. v 25) :far (. v 26)}))
            ;; Erst jetzt die Texte: Jeder Aufruf überschreibt den vorigen, und v ist oben schon ausgelesen.
            (when (= node.kind :mesh)
              (set node.model (text (c.engine_scene_node_model scene index)))
              (set node.mesh-name (text (c.engine_scene_node_mesh_name scene index))))
            (for [property 0 (- (c.engine_scene_node_property_count scene index) 1)]
              (let [key (text (c.engine_scene_node_property_key scene index property))]
                ;; Schlüssel mit Bindestrich, wie alle Namen in Skripten; in Blender darf beides stehen.
                (tset node.properties (key:gsub "_" "-") (text (c.engine_scene_node_property_value scene index property)))))
            (table.insert nodes node)))
        nodes))))

(fn scene-version [path]
  "Zählt, wie oft die Szenendatei im laufenden Programm neu gelesen wurde; -1, wenn sie nicht ladbar ist."
  (c.engine_scene_version (c.engine_scene_load path)))

{: set-model-map-sampler
 : set-model-maps
 : set-model-two-sided
 : set-model-blend-rule
 : model-part-two-sided
 :set-model-detail c.engine_model_set_detail
 :set-detail-fade c.engine_set_detail_fade
 : prepare-model-collision
 :set-detail-tolerance c.engine_set_detail_tolerance
 :model-detail-count c.engine_model_detail_count
 : model-detail-triangles
 : model-detail-error
 :set-model-scatter c.engine_model_set_scatter
 :set-model-coat c.engine_model_set_coat
 :set-model-sheen c.engine_model_set_sheen
 :set-model-uv-scroll c.engine_model_set_uv_scroll
 : set-model-part-uv-scroll
 :model-parts c.engine_model_part_count
 :model-part-name (fn [model part] (text (c.engine_model_part_name model part)))
 :model-part-file-map (fn [model part channel]
                        "Bild der Karte channel (:color :normal :surface :emission), das die glb selbst nennt, auch unter einer Kartenregel; sonst nil."
                        (let [name (text (c.engine_model_part_file_map model part (tostring channel)))]
                          (when (> (length name) 0) name)))
 :model-part-map (fn [model part channel]
                   "Bild der Karte channel (:color :normal :surface :emission :specular :specular-color) laut Modelldatei, sonst nil."
                   (let [name (text (c.engine_model_part_map model part (tostring channel)))]
                     (when (> (length name) 0) name)))
 :image-preview (fn [source path size] (c.engine_image_preview source path (or size 96)))
 :model-extent (fn [model]
                 "Mitte x, y, z und Radius der Hüllkugel eines geladenen Modells (Raum des Modells); nil ohne Modell."
                 (let [radius (c.engine_model_extent model 4)]
                   (when (> radius 0)
                     (values (c.engine_model_extent model 1) (c.engine_model_extent model 2)
                             (c.engine_model_extent model 3) radius))))
 :set-model-surface (fn [model material surface]
                      (c.engine_model_set_surface model (or material "") (or surface -1)))
 : model-part
 : set-model-blend
 : set-entity-blend
 : entity-blend
 : entity-blends
 : set-model-texture
 : set-model-part-map
 : set-model-environment
 : set-model-unlit
 : set-model-diffuse
 : set-model-specular
 ;; Materialwerte je Teil (Leser und Setzer) und Regeln an geladenen Modellen neu anwenden.
 : model-part-material
 : set-model-base-color
 : set-model-metal
 : set-model-roughness
 : set-model-emission
 : set-model-normal-strength
 : set-model-occlusion-strength : set-model-sway
 : set-model-alpha-cutoff
 : set-model-part-scatter
 : set-model-part-coat
 : set-model-part-grain
 : set-model-part-sheen
 : set-model-rules-live
 : rebuild-model
 :material-reload-allowed? c.engine_model_reload_allowed
 :model-open (fn [path building]
               "Öffnet einen Materialkandidaten. Liefert Erfolg und als zweiten Wert, ob ein Ladefehler bereits gemeldet ist."
               (let [status (c.engine_model_open_status path (if building true false))]
                 (values (= status 1) (= status -1))))
 :model-close (fn [path keep] (c.engine_model_close path (if keep true false)))
 :model-round-path (fn [slot] (text (c.engine_model_round_path slot)))
 :model-round-begin c.engine_model_round_begin
 :model-due? c.engine_model_due
 :model-environment-due? c.engine_model_environment_due
 :set-model-file-environment (fn [model material path strength mode]
                               (c.engine_model_set_file_environment model (or material "") (or path "") (or strength 1) (or mode "")))
 :model-can-reset? c.engine_model_can_reset
 :model-decide c.engine_model_decide
 :model-round-end c.engine_model_round_end
 :model-generation c.engine_model_generation
 :model-part-derived? c.engine_model_part_derived
 : set-texture
 :set-node-billboard (fn [model node mode]
                       ;; mode: :full, :view, :upright (oder true), false schaltet ab.
                       (c.engine_model_set_node_billboard model node (if (= mode :full) 2 (= mode :view) 3 mode 1 0)))
 :set-model-grain c.engine_model_set_grain
 :model-color (fn [path] (let [v (read-model-color path)] (values (. v 0) (. v 1) (. v 2))))
 :asset-file (fn [path] (text (c.engine_asset_file path)))
 ;; Was beim letzten Anwenden der <Datei>.clips nicht passte ("" ohne Befund), etwa ein ungespiegelter Ablauf.
 :model-clip-edits-report (fn [path] (text (c.engine_model_clip_edits_report path)))
 :asset-canonical (fn [path] (text (c.engine_asset_canonical path)))
 ;; Laden im Hintergrund, Halten und Freigeben.
 :set-preload-frame-budget c.engine_set_preload_frame_budget
 :preload-frame-budget c.engine_preload_frame_budget
 :preload c.engine_preload
 :preload-pending c.engine_preload_pending
 :model-ready? c.engine_model_ready
 :model-valid? c.engine_model_valid
 :hold-model c.engine_model_hold
 :drop-model c.engine_model_drop
 :release-unused-models c.engine_release_unused_models
 ;; Platzhalter für die Ferne.
 :far-begin c.engine_far_begin
 :far-box c.engine_far_box
 :far-finish c.engine_far_finish
 : scene-nodes
 : scene-version}
