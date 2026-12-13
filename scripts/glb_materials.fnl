;; Das glb-Glied der Materialkette: Mischart, Alpha-Faktor und Schwelle eines glTF-Materials, gelesen nur aus dem
;; JSON-Teil der Datei, ohne Engine. Die glb ist das unterste Glied der Kette glb → Elternmaterial → Abweichungen
;; (material_chain.mixing): Ohne Feld `surface blend` gilt ihre Mischart, in Spiel, Editor, Vorschau und Werkzeug
;; gleich, auch bevor die Engine das Modell geladen hat.
;;
;;   (local glb-materials (require :glb_materials))
;;   (glb-materials.link-of "/abs/kiste.glb" "Holz")          ; {:blend :alpha :cutoff} oder nil
;;   (glb-materials.link-of "/abs/level.glb" "Glas" 6)        ; nur Mesh 6 (Modellname level.glb#mesh6)
;;   (glb-materials.mesh-of "level.glb#mesh6@lod1")           ; 6, ohne Zusatz nil
;;   (glb-materials.forget)                                    ; Vorrat leeren (materials.reapply, F6)
;;
;; Regeln wie der Lader (src/assets/gltf_loader.f90, add_primitive und visit_node; src/assets/models.f90 beim Übernehmen
;; der Teile; api_models.blend_code): `extras.blend == "add"` → additive (geht alphaMode vor), sonst BLEND →
;; translucent, MASK → masked (Schwelle alphaCutoff auf 1e-3..1 begrenzt wie der Lader, Vorgabe 0,5), sonst
;; opaque. :alpha ist immer baseColorFactor[4] (Vorgabe 1), wie file_base_color(4) der Engine, auch bei opaque.
;; Gezählt werden nur Materialien, die ein Dreiecksprimitiv der geladenen Netze nennt: mit Mesh-Nummer nur dieses Mesh,
;; sonst die Knoten der Szene (scene, Vorgabe 0) samt Kindern, ohne Szenen die Knoten, die kein anderer als Kind nennt.
;; Zwei so gezählte gleichnamige Materialien mit verschiedenem Glied, Unlesbares, ein Kreis oder ein Verweis ins Leere
;; (der Lader scheitert dann): kein Glied. OBJ und andere Formate haben keins.
(local json (require :json_text))

;; Obergrenze des JSON-Teils (Bytes): Ein Kopf, der mehr verspricht, gilt als unlesbar.
(local JSON-MOST (* 64 1024 1024))
;; Wie MAX_NODE_DEPTH in gltf_loader.f90.
(local DEPTH-MOST 64)
(local MODE-TRIANGLES 4)

(fn u32 [text at]
  (let [(a b c d) (text:byte at (+ at 3))]
    (+ a (* 256 b) (* 65536 c) (* 16777216 d))))

(fn json-text [path]
  "Größe der Datei und ihr JSON-Teil, oder nil. glb: Kopf 20 Bytes, die Länge des JSON-Abschnitts geprüft gegen die
  Dateigröße und JSON-MOST, dann nur dieser Abschnitt; .gltf: der ganze Text (höchstens JSON-MOST)."
  (let [file (and path (io.open path "rb"))]
    (when file
      (let [size (file:seek "end")
            _ (file:seek "set" 0)
            head (or (file:read 20) "")
            body (when size
                   (if (= (head:sub 1 4) "glTF")
                       ;; Wie gltf_file.f90 gilt Version 2 mit einem nicht leeren JSON-Abschnitt in der Datei.
                       (when (and (= (length head) 20) (= (head:sub 17 20) "JSON") (= (u32 head 5) 2))
                         (let [count (u32 head 13)]
                           (when (and (> count 0) (<= count JSON-MOST) (<= (+ 20 count) size))
                             (file:read count))))
                       (when (<= size JSON-MOST)
                         (.. head (or (file:read (math.max 0 (- size (length head)))) "")))))]
        (file:close)
        (when body (values size body))))))

(fn number-or [value fallback]
  (if (= (type value) :number) value fallback))

(fn object? [value]
  (and (= (type value) :table) (not (json.array? value)) (not= value json.null)))

(fn array-elements [value]
  (if (json.array? value) value []))

(fn link-of-material [material]
  "Das Glied eines glTF-Materials (Tabelle aus materials[])."
  (let [extras (and (object? material.extras) material.extras)
        pbr (and (object? material.pbrMetallicRoughness) material.pbrMetallicRoughness)
        factor (and pbr (json.array? pbr.baseColorFactor) (= (length pbr.baseColorFactor) 4) pbr.baseColorFactor)
        ;; Ohne baseColorFactor 1; ein Eintrag, der keine Zahl ist (null), liest read_numbers als 0.
        alpha (if factor (number-or (. factor 4) 0) 1)
        mode material.alphaMode]
    (if (and extras (= extras.blend "add")) {:blend "additive" : alpha}
        (= mode "BLEND") {:blend "translucent" : alpha}
        (= mode "MASK") {:blend "masked" : alpha
                          :cutoff (math.min (math.max (number-or material.alphaCutoff 0.5) 1e-3) 1)}
        {:blend "opaque" : alpha})))

(fn same-link? [a b]
  (and (= a.blend b.blend) (= a.alpha b.alpha) (= a.cutoff b.cutoff)))

(fn element [list index]
  "Das Element index (ab 0) eines JSON-Felds, sonst nil."
  (when (and (json.array? list) (= (type index) :number) (<= 0 index (- (length list) 1))
             (= index (math.floor index)))
    (. list (+ index 1))))

(fn links-of [doc mesh]
  "Je Materialname das Glied (false: zwei verschiedene) der Primitive, die der Lader liest; nil, wenn er scheitert."
  (let [links {}
        materials doc.materials
        meshes doc.meshes
        nodes (array-elements doc.nodes)]
    (var good true)
    (fn add-mesh [given]
      (if (= given nil)
          (set good false)
          (when (object? given)
            (each [_ primitive (ipairs (array-elements given.primitives))]
              (when (and (object? primitive) (= (number-or primitive.mode MODE-TRIANGLES) MODE-TRIANGLES))
                (let [material (element materials primitive.material)
                      name (and (object? material) material.name)]
                  (when (and (= (type name) :string) (not= name ""))
                    (let [link (link-of-material material)
                          known (. links name)]
                      (if (= known nil) (tset links name link)
                          (and known (not (same-link? known link))) (tset links name false))))))))))
    (let [visited {}]
      (fn visit [index depth]
        (let [node (element nodes index)]
          (if (or (= node nil) (> depth DEPTH-MOST) (. visited index))
              (set good false)
              (do
                (tset visited index true)
                (when (object? node)
                  (when (and (not= node.mesh nil) (not= node.mesh json.null))
                    (add-mesh (element meshes node.mesh)))
                  (each [_ child (ipairs (array-elements node.children)) &until (not good)]
                    (visit child (+ depth 1))))))))
      (if mesh
          (add-mesh (element meshes mesh))
          (let [scene (element doc.scenes (number-or doc.scene 0))]
            (if (not= scene nil)
                (when (object? scene)
                  (each [_ index (ipairs (array-elements scene.nodes)) &until (not good)]
                    (visit index 0)))
                ;; Ohne Szene: alle Knoten, die kein anderer Knoten als Kind nennt.
                (let [child {}]
                  (each [_ node (ipairs nodes)]
                    (each [_ index (ipairs (array-elements (and (object? node) node.children)))]
                      (when (not= nil (element nodes index))
                        (tset child index true))))
                  (for [index 0 (- (length nodes) 1) &until (not good)]
                    (when (not (. child index)) (visit index 0))))))))
    (when good links)))

(local cache {})

(fn size-of [path]
  (let [file (io.open path "rb")]
    (when file
      (let [size (file:seek "end")]
        (file:close)
        size))))

(fn read-links [path mesh stamp]
  "Die Glieder je Name einer Datei und Netzauswahl; false: unlesbar. Gemerkt je Pfad, Größe und Stand: stamp (etwa die
  Änderungszeit, vom Aufrufer mit Engine) oder ohne ihn der JSON-Teil selbst, damit eine gleich
  große Änderung nicht im Vorrat hängen bleibt. Mit stabilem Stempel bleiben nur die Glieder gespeichert."
  (let [(size json-part) (if (= stamp nil) (json-text path) (size-of path))
        key (if mesh (.. "mesh" mesh) "")
        known (. cache path)
        same (and known (= known.size size)
                  (if (= stamp nil) (and json-part (= known.json json-part)) (= known.stamp stamp)))
        record (if same known {: size : stamp :json json-part :links {}})]
    (if (not size) (do (tset cache path nil) false)
        (not= (. record.links key) nil) (. record.links key)
        (let [body (or json-part (select 2 (json-text path)))
              (ok doc) (if body (pcall json.decode body) (values false nil))
              result (or (and ok (object? doc) (links-of doc mesh)) false)]
          (tset record.links key result)
          (tset cache path record)
          result))))

(fn glb-file? [path]
  (let [extension (and (= (type path) :string) (path:match "%.([^./]+)$"))
        lower (and extension (string.lower extension))]
    (or (= lower "glb") (= lower "gltf"))))

(fn link-of [path material mesh stamp]
  "Das Glied {:blend :alpha :cutoff} des Materials material der Datei path (physischer Pfad einer .glb oder .gltf;
  mesh: nur dieses Mesh, ab 0), oder nil. :cutoff nur bei masked. stamp: Stand der Datei (Änderungszeit), sonst
  vergleicht der Vorrat den JSON-Teil."
  (when (and (glb-file? path) (= (type material) :string) (not= material ""))
    (let [links (read-links path mesh stamp)
          link (and links (. links material))]
      (when link link))))

(fn plain-model [model]
  "Der Modellname ohne Zusatz einer Detailstufe (@lod1 … @lod9 am Ende, wie plain_model_path)."
  (pick-values 1 (model:gsub "@lod[1-9]$" "")))

(fn mesh-of [model]
  "Die Nummer des Mesh aus einem Modellnamen datei.glb#mesh<N> wie model_reader.f90: @lod1..9 am Ende fällt weg, dann
  zählt nur eine ganze Zahl hinter dem letzten #mesh; sonst nil (dann lädt der Lader alle Netze)."
  (when (= (type model) :string)
    (let [plain (plain-model model)
          rest (plain:match ".*#mesh(.*)$")
          digits (and rest (rest:match "^%s*(%d+)%s*$"))]
      (when digits (tonumber digits)))))

(fn forget []
  (each [key (pairs cache)] (tset cache key nil)))

{: link-of : mesh-of : plain-model : forget : glb-file?}
