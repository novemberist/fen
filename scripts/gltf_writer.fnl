;; glTF 2.0 schreiben, ohne Engine (setzt json_text und keys voraus, für Zahlenfelder FFI; läuft unter LuaJIT allein).
;; Ein Dokument sammelt die Listen der Datei (nodes, meshes, accessors …) und einen Binärteil; daraus wird eine glb
;; (Binärteil als BIN-Abschnitt) oder eine .gltf (Binärteil als data:-URI). Gedacht für jedes Werkzeug, das glTF
;; ausgibt: den Export von Szenen (gltf_export.fnl) und Netze aus Zahlenfeldern (etwa Pflanzen aus einem Rezept, die
;; in asset.extras Pfad und Prüfsumme ihres Rezepts tragen).
;;
;;   (local gw (require :gltf_writer))
;;   (local doc (gw.document {:generator "tool" :extras {:recipe "birke.txt"}}))
;;   (let [position (gw.float-accessor doc [0 0 0 1 0 0 0 1 0] 3 {:bounds true :target gw.ARRAY_BUFFER})
;;         indices (gw.index-accessor doc [0 1 2])
;;         mesh (gw.add doc :meshes {:primitives (gw.array [{:attributes {:POSITION position} :indices indices}])})]
;;     (gw.add-root doc (gw.add doc :nodes {:name "Blatt" :mesh mesh})))
;;   (gw.encode-glb doc)                     ; die Bytes der glb als Lua-Text
;;
;; Aus einer anderen glTF übernehmen (copier): Netze mit ihren Accessoren, Materialien, Texturen und Bildern, entweder
;; eingebettet (Bytes in den eigenen Binärteil kopiert) oder als Verweis (ein Puffer mit relativer URI auf die
;; Quelldatei, die bufferViews zeigen in deren Binärteil; nichts wird kopiert). Was die Engine an einer Datei aus
;; Blender anders liest als die Spezifikation (doubleSided nur bei BLEND und MASK), schreibt der copier als
;; Material-Eigenschaft two_sided dazu, damit die Kopie gleich aussieht.
;;
;; Indizes in den Listen zählen ab 0 wie in glTF. Gleiche Eingaben geben Byte für Byte dieselbe Datei.
(local json (require :json_text))
(local (has-ffi ffi) (pcall require :ffi))

(local ARRAY_BUFFER 34962)
(local ELEMENT_ARRAY_BUFFER 34963)
(local FLOAT 5126)
(local UNSIGNED_SHORT 5123)
(local UNSIGNED_INT 5125)
;; Grenze der Engine und der meisten Leser für eine glb.
(local glb-limit 2147483647)

(local array json.array)

;;; Bytes

(fn u32 [n]
  (string.char (% n 256) (% (math.floor (/ n 256)) 256) (% (math.floor (/ n 65536)) 256)
               (% (math.floor (/ n 16777216)) 256)))

(fn read-u32 [bytes at]
  (let [(a b c d) (string.byte bytes at (+ at 3))]
    (when d (+ a (* b 256) (* c 65536) (* d 16777216)))))

(fn padding [size multiple]
  (% (- multiple (% size multiple)) multiple))

(fn pack [numbers ctype]
  "Ein Zahlenfeld als Bytes (Little Endian wie auf x86-64): ctype float, uint16_t oder uint32_t."
  (assert has-ffi "gltf_writer: Zahlenfelder brauchen FFI")
  (let [count (length numbers)
        buffer (ffi.new (.. ctype "[?]") (math.max count 1))]
    (for [index 1 count] (tset buffer (- index 1) (. numbers index)))
    (ffi.string buffer (* count (ffi.sizeof ctype)))))

(local base64-alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(fn base64 [bytes]
  (let [parts []
        size (length bytes)]
    (for [at 1 size 3]
      (let [(a b c) (string.byte bytes at (+ at 2))
            n (+ (* a 65536) (* (or b 0) 256) (or c 0))]
        (table.insert parts (.. (base64-alphabet:sub (+ 1 (math.floor (/ n 262144))) (+ 1 (math.floor (/ n 262144))))
                                (base64-alphabet:sub (+ 1 (% (math.floor (/ n 4096)) 64)) (+ 1 (% (math.floor (/ n 4096)) 64)))
                                (if b (base64-alphabet:sub (+ 1 (% (math.floor (/ n 64)) 64)) (+ 1 (% (math.floor (/ n 64)) 64)))
                                    "=")
                                (if c (base64-alphabet:sub (+ 1 (% n 64)) (+ 1 (% n 64))) "=")))))
    (table.concat parts)))

;;; Dokument

(fn document [options]
  "Ein leeres Dokument. options: generator (Text in asset.generator), extras (Tabelle für asset.extras), copyright."
  (let [options (or options {})
        asset {:version "2.0" :generator (or options.generator "Fortran Game Engine")}]
    (when options.copyright (set asset.copyright options.copyright))
    (when options.extras (set asset.extras options.extras))
    {:json {: asset} :bin [] :bin-size 0 :buffers [] :views [] :used {} :required {} :roots (array [])}))

(fn add [doc list value]
  "Hängt value an die Liste list der Datei (:nodes, :meshes, :materials …) und liefert seinen Index (ab 0)."
  (when (not (. doc.json list)) (tset doc.json list (array [])))
  (let [entries (. doc.json list)]
    (table.insert entries value)
    (- (length entries) 1)))

(fn add-root [doc node]
  "Nimmt den Knoten mit dem Index node unter die Wurzeln der Szene."
  (table.insert doc.roots node))

(fn use-extension [doc name required]
  "Trägt eine Erweiterung in extensionsUsed ein, mit required auch in extensionsRequired."
  (tset doc.used name true)
  (when required (tset doc.required name true)))

(fn bin-buffer [doc]
  "Der Puffer des eigenen Binärteils (wird beim ersten Gebrauch angelegt)."
  (when (not doc.bin-handle)
    (table.insert doc.buffers {:bin true})
    (set doc.bin-handle (length doc.buffers)))
  doc.bin-handle)

(fn add-buffer [doc entry]
  "Ein Puffer außerhalb des Binärteils (entry mit uri und byteLength); liefert einen Griff für view-of."
  (table.insert doc.buffers {: entry})
  (length doc.buffers))

(fn view-of [doc handle offset size options]
  "Ein bufferView im Puffer handle (von add-buffer oder bin-buffer); liefert seinen Index."
  (let [options (or options {})
        view {:buffer handle :byteOffset offset :byteLength size}]
    (when options.stride (set view.byteStride options.stride))
    (when options.target (set view.target options.target))
    (table.insert doc.views view)
    (- (length doc.views) 1)))

(fn view [doc bytes options]
  "Legt bytes in den eigenen Binärteil (auf vier Bytes ausgerichtet) und liefert den Index des bufferView. options:
  target (ARRAY_BUFFER, ELEMENT_ARRAY_BUFFER), stride."
  (let [handle (bin-buffer doc)
        pad (padding doc.bin-size 4)]
    (when (> pad 0) (table.insert doc.bin (string.rep "\0" pad)))
    (let [offset (+ doc.bin-size pad)]
      (table.insert doc.bin bytes)
      (set doc.bin-size (+ offset (length bytes)))
      (view-of doc handle offset (length bytes) options))))

(fn float-accessor [doc numbers width options]
  "Ein Accessor aus Zahlen einfacher Genauigkeit: numbers flach, width je Element (1 SCALAR bis 4 VEC4). options:
  bounds (min und max eintragen, Pflicht für POSITION), target, normalized."
  (let [options (or options {})
        count (/ (length numbers) width)
        kinds {1 "SCALAR" 2 "VEC2" 3 "VEC3" 4 "VEC4"}
        accessor {:bufferView (view doc (pack numbers "float") {:target options.target}) :componentType FLOAT
                  : count :type (. kinds width)}]
    (assert (= count (math.floor count)) "float-accessor: Zahl der Werte passt nicht zur Breite")
    (when options.bounds
      (let [low [] high [] box (ffi.new "float[1]")]
        (for [axis 1 width]
          (var a math.huge)
          (var b (- math.huge))
          (for [index axis (length numbers) width]
            ;; Grenzen der gespeicherten Zahlen einfacher Genauigkeit, nicht der übergebenen.
            (tset box 0 (. numbers index))
            (let [value (. box 0)]
              (set a (math.min a value))
              (set b (math.max b value))))
          (tset low axis a)
          (tset high axis b))
        (set accessor.min (array low))
        (set accessor.max (array high))))
    (when options.normalized (set accessor.normalized true))
    (add doc :accessors accessor)))

(fn index-accessor [doc numbers]
  "Ein Accessor für Dreiecksindizes (16 Bit, wenn alle passen, sonst 32 Bit)."
  (var largest 0)
  (each [_ v (ipairs numbers)] (set largest (math.max largest v)))
  (let [short (< largest 65535)]
    (add doc :accessors {:bufferView (view doc (pack numbers (if short "uint16_t" "uint32_t"))
                                           {:target ELEMENT_ARRAY_BUFFER})
                         :componentType (if short UNSIGNED_SHORT UNSIGNED_INT) :count (length numbers)
                         :type "SCALAR"})))

(fn add-light [doc light]
  "Ein Licht nach KHR_lights_punctual (type, color, intensity, range, spot); liefert seinen Index."
  (use-extension doc "KHR_lights_punctual" false)
  (when (not doc.json.extensions) (set doc.json.extensions {}))
  (when (not doc.json.extensions.KHR_lights_punctual)
    (set doc.json.extensions.KHR_lights_punctual {:lights (array [])}))
  (let [lights doc.json.extensions.KHR_lights_punctual.lights]
    (table.insert lights light)
    (- (length lights) 1)))

(fn finish [doc bin-uri]
  "Das JSON der Datei: Puffer in fester Folge (eigener Binärteil zuerst, so verlangt es glb), bufferViews mit den
  Nummern dieser Folge, Szene und Erweiterungen. bin-uri: für .gltf die Adresse des Binärteils."
  (let [out {}
        order {}
        buffers (array [])]
    (each [key value (pairs doc.json)] (tset out key value))
    (when (and doc.bin-handle (> doc.bin-size 0))
      (let [entry {:byteLength doc.bin-size}]
        (when bin-uri (set entry.uri bin-uri))
        (table.insert buffers entry)
        (tset order doc.bin-handle (- (length buffers) 1))))
    (each [handle buffer (ipairs doc.buffers)]
      (when buffer.entry
        (table.insert buffers buffer.entry)
        (tset order handle (- (length buffers) 1))))
    (when (> (length buffers) 0) (set out.buffers buffers))
    (when (> (length doc.views) 0)
      (set out.bufferViews
           (array (icollect [_ v (ipairs doc.views)]
                    (let [copy {}]
                      (each [key value (pairs v)] (tset copy key value))
                      (set copy.buffer (. order v.buffer))
                      copy)))))
    (when (not out.scenes)
      (set out.scenes (array [{:nodes doc.roots}]))
      (set out.scene 0))
    (let [used (icollect [name (pairs doc.used)] name)
          required (icollect [name (pairs doc.required)] name)]
      (table.sort used)
      (table.sort required)
      (when (> (length used) 0) (set out.extensionsUsed (array used)))
      (when (> (length required) 0) (set out.extensionsRequired (array required))))
    out))

(fn encode-glb [doc]
  "Die Datei als glb (Bytes als Lua-Text)."
  (let [text (json.encode (finish doc nil))
        text (.. text (string.rep " " (padding (length text) 4)))
        bin (table.concat doc.bin)
        bin (.. bin (string.rep "\0" (padding (length bin) 4)))
        total (+ 12 8 (length text) (if (> (length bin) 0) (+ 8 (length bin)) 0))]
    (assert (<= total glb-limit) "gltf_writer: glb über 2 GiB")
    (.. "glTF" (u32 2) (u32 total) (u32 (length text)) "JSON" text
        (if (> (length bin) 0) (.. (u32 (length bin)) "BIN\0" bin) ""))))

(fn encode-gltf [doc]
  "Die Datei als .gltf (JSON-Text), der Binärteil als data:-URI darin."
  (let [bin (table.concat doc.bin)]
    (.. (json.encode (finish doc (when (> (length bin) 0)
                                    (.. "data:application/octet-stream;base64," (base64 bin)))))
        "\n")))

;;; Lesen einer glTF-Datei (für den copier und den Rückweg)

(fn read-container [bytes]
  "Zerlegt eine glb oder .gltf: das gelesene JSON, den Binärteil (oder nil) und die Stelle, an der er in der Datei
  beginnt (ab 0); nil und die Ursache, wenn es keine ist."
  (if (not= (type bytes) :string) (values nil "keine Datei")
      (= (bytes:sub 1 4) "glTF")
      (let [total (read-u32 bytes 9)
            json-size (read-u32 bytes 13)]
        (if (or (not total) (not json-size) (> total (length bytes)) (not= (bytes:sub 17 20) "JSON")
                (> (+ 20 json-size) (length bytes)))
            (values nil "glb: Kopf oder Abschnitt JSON beschädigt")
            (let [(value cause) (json.decode (bytes:sub 21 (+ 20 json-size)))
                  bin-at (+ 21 json-size)
                  bin-size (read-u32 bytes bin-at)]
              (if (not value) (values nil cause)
                  (and bin-size (= (bytes:sub (+ bin-at 4) (+ bin-at 7)) "BIN\0"))
                  (values value (bytes:sub (+ bin-at 8) (+ bin-at 7 bin-size)) (+ bin-at 7))
                  (values value nil nil)))))
      (let [(value cause) (json.decode bytes)]
        (if value (values value nil nil) (values nil cause)))))

(fn visit-order [gltf]
  "Die Nummern der Knoten (ab 0) in der Folge, in der die Engine sie liest (scene_source.f90): die Wurzeln der Szene
  scene (sonst 0), jeweils der Knoten vor seinen Kindern; ohne Szenen alle, die kein Knoten als Kind nennt. Dazu je
  Knoten der Eltern (Nummer oder nil)."
  (let [order []
        parents {}
        nodes (or gltf.nodes [])
        scene (and gltf.scenes (. gltf.scenes (+ 1 (or gltf.scene 0))))]
    (fn visit [index parent depth]
      (let [node (. nodes (+ index 1))]
        (when (and node (< depth 64) (< (length order) (length nodes)))
          (table.insert order index)
          (tset parents index parent)
          (each [_ child (ipairs (or node.children []))] (visit child index (+ depth 1))))))
    (if scene
        (each [_ root (ipairs (or scene.nodes []))] (visit root nil 0))
        (let [child {}]
          (each [_ node (ipairs nodes)]
            (each [_ c (ipairs (or node.children []))] (tset child c true)))
          (for [index 0 (- (length nodes) 1)]
            (when (not (. child index)) (visit index nil 0)))))
    (values order parents)))

;;; Übernehmen aus einer anderen glTF

(fn deep-copy [value]
  (if (= (type value) :table)
      (let [copy (if (json.array? value) (array []) {})]
        (each [key item (pairs value)] (tset copy key (deep-copy item)))
        copy)
      value))

(fn extension-names [value found]
  "Sammelt die Namen aller Erweiterungen in einem kopierten Teilbaum."
  (when (= (type value) :table)
    (each [key item (pairs value)]
      (when (and (= key "extensions") (= (type item) :table))
        (each [name (pairs item)] (tset found name true)))
      (extension-names item found)))
  found)

(fn relative-path [from-directory target]
  "Der Weg von einem Verzeichnis zu einer Datei, beide relativ zum selben Ort (oder beide absolut), mit /."
  (let [split (fn [path] (icollect [part (path:gmatch "[^/]+")] (when (not= part ".") part)))
        from (split from-directory)
        to (split target)]
    (var common 0)
    (while (and (< common (length from)) (< common (- (length to) 1)) (= (. from (+ common 1)) (. to (+ common 1))))
      (set common (+ common 1)))
    (let [parts []]
      (for [_ (+ common 1) (length from)] (table.insert parts ".."))
      (for [index (+ common 1) (length to)] (table.insert parts (. to index)))
      (table.concat parts "/"))))

(fn directory-of [path]
  (or (path:match "^(.*)/[^/]*$") "."))

(local image-types {:png "image/png" :jpg "image/jpeg" :jpeg "image/jpeg" :webp "image/webp" :ktx2 "image/ktx2"})

(fn copier [doc options]
  "Übernimmt Teile anderer glTF-Dateien in doc. options: embed (wahr: Bytes kopieren, sonst Verweis), output (Pfad der
  Datei, die entsteht: Verweise gelten relativ zu ihr), files ({:read (fn [pfad] bytes)}: liest ausgelagerte Puffer
  und Bilder; Pfade relativ zum selben Ort wie output). Liefert {:mesh (fn [source nummer]) …}; eine Quelle ist,
  was (load-source files pfad) liefert. Jedes Teil wird je Quelle einmal übernommen."
  (let [embed options.embed
        out-directory (directory-of (or options.output "."))
        files options.files
        notes (or options.notes [])
        cache {}]
    (fn note [text] (table.insert notes text))
    (fn cached [source kind index make]
      (let [key (.. source.path "\0" kind "\0" index)]
        (when (= (. cache key) nil) (tset cache key (make)))
        (. cache key)))
    (fn source-buffer [source index]
      "Bytes und Griff eines Puffers der Quelle: eingebettet die Bytes, als Verweis Griff und Versatz."
      (cached source :buffer index
              (fn []
                (let [buffer (. source.json.buffers (+ index 1))
                      uri (and buffer buffer.uri)]
                  (if (not buffer) {:missing true}
                      (and (not uri) source.bin)
                      (if embed {:bytes source.bin}
                          {:handle (add-buffer doc {:uri (relative-path out-directory source.path)
                                                    :byteLength source.size})
                           :shift source.bin-at})
                      (not uri) {:missing true}
                      (= (uri:sub 1 5) "data:")
                      ;; In die Quelle eingebettet: derselbe Puffer, ob eingebettet oder als Verweis.
                      {:handle (add-buffer doc {:uri uri :byteLength buffer.byteLength}) :shift 0}
                      (let [path (.. (directory-of source.path) "/" uri)]
                        (if embed
                            (let [bytes (files.read path)]
                              (if bytes {: bytes} {:missing true}))
                            {:handle (add-buffer doc {:uri (relative-path out-directory path)
                                                      :byteLength buffer.byteLength})
                             :shift 0})))))))
    (fn copy-view [source index]
      (cached source :view index
              (fn []
                (let [v (. source.json.bufferViews (+ index 1))
                      buffer (and v (source-buffer source v.buffer))
                      options {:stride v.byteStride :target v.target}]
                  (if (or (not buffer) buffer.missing)
                      (do (note (.. source.path ": Puffer fehlt (Teil nicht übernommen)")) nil)
                      buffer.bytes
                      (let [first (+ 1 (or v.byteOffset 0))]
                        (view doc (buffer.bytes:sub first (+ first v.byteLength -1)) options))
                      (view-of doc buffer.handle (+ buffer.shift (or v.byteOffset 0)) v.byteLength options))))))
    (fn copy-accessor [source index]
      (cached source :accessor index
              (fn []
                (let [accessor (deep-copy (. source.json.accessors (+ index 1)))]
                  (when accessor.bufferView (set accessor.bufferView (copy-view source accessor.bufferView)))
                  (when accessor.sparse
                    (set accessor.sparse.indices.bufferView (copy-view source accessor.sparse.indices.bufferView))
                    (set accessor.sparse.values.bufferView (copy-view source accessor.sparse.values.bufferView)))
                  (add doc :accessors accessor)))))
    (fn copy-image [source index]
      (cached source :image index
              (fn []
                (let [image (deep-copy (. source.json.images (+ index 1)))
                      uri image.uri]
                  (if image.bufferView (set image.bufferView (copy-view source image.bufferView))
                      (and uri (not= (uri:sub 1 5) "data:"))
                      (let [path (.. (directory-of source.path) "/" uri)
                            kind (. image-types (string.lower (or (uri:match "%.([^./]+)$") "")))]
                        (if (not embed) (set image.uri (relative-path out-directory path))
                            (let [bytes (and kind (files.read path))]
                              (if bytes
                                  (do (set image.uri nil)
                                      (set image.mimeType kind)
                                      (set image.bufferView (view doc bytes {})))
                                  (do (note (.. path ": Bild nicht eingebettet (bleibt Verweis)"))
                                      (set image.uri (relative-path out-directory path))))))))
                  (add doc :images image)))))
    (fn copy-texture [source index]
      (cached source :texture index
              (fn []
                (let [texture (deep-copy (. source.json.textures (+ index 1)))]
                  (when texture.sampler
                    (set texture.sampler (cached source :sampler texture.sampler
                                                 #(add doc :samplers (deep-copy (. source.json.samplers
                                                                                   (+ texture.sampler 1)))))))
                  (when texture.source (set texture.source (copy-image source texture.source)))
                  ;; Erweiterungen mit eigenem Bild (KHR_texture_basisu, EXT_texture_webp): source darin.
                  (each [_ extension (pairs (or texture.extensions {}))]
                    (when (and (= (type extension) :table) (= (type extension.source) :number))
                      (set extension.source (copy-image source extension.source))))
                  (add doc :textures texture)))))
    (fn remap-textures [value source]
      (when (= (type value) :table)
        (each [key item (pairs value)]
          (if (and (= (type key) :string) (key:find "Texture$") (= (type item) :table) (= (type item.index) :number))
              (do (set item.index (copy-texture source item.index)) (remap-textures item source))
              (remap-textures item source)))))
    (fn copy-material [source index]
      (cached source :material index
              (fn []
                (let [material (deep-copy (. source.json.materials (+ index 1)))
                      generator (or (and source.json.asset source.json.asset.generator) "")]
                  (remap-textures material source)
                  ;; Die Engine nimmt doubleSided einer Datei aus Blender nur bei BLEND und MASK ernst; die Kopie ist
                  ;; keine Datei aus Blender mehr, also steht es als two_sided dabei.
                  (when (and (generator:find "Blender") (= material.doubleSided true)
                             (not (or (= material.alphaMode "BLEND") (= material.alphaMode "MASK")))
                             (not (and material.extras (not= material.extras.two_sided nil))))
                    (when (not material.extras) (set material.extras {}))
                    (set material.extras.two_sided false))
                  (add doc :materials material)))))
    (fn copy-mesh [source index]
      (cached source :mesh index
              (fn []
                (let [mesh (deep-copy (. source.json.meshes (+ index 1)))
                      found (extension-names mesh {})]
                  (each [_ primitive (ipairs (or mesh.primitives []))]
                    (let [attributes {}]
                      (each [name accessor (pairs (or primitive.attributes {}))]
                        ;; Ohne Haut (die übernimmt der Export nicht) wären Gelenke und Gewichte ohne Sinn.
                        (when (not (or (name:find "^JOINTS_") (name:find "^WEIGHTS_")))
                          (tset attributes name (copy-accessor source accessor))))
                      (set primitive.attributes attributes))
                    (when primitive.indices (set primitive.indices (copy-accessor source primitive.indices)))
                    (when primitive.material (set primitive.material (copy-material source primitive.material)))
                    (each [_ target (ipairs (or primitive.targets []))]
                      (each [name accessor (pairs target)] (tset target name (copy-accessor source accessor))))
                    (let [draco (and primitive.extensions primitive.extensions.KHR_draco_mesh_compression)]
                      (when draco (set draco.bufferView (copy-view source draco.bufferView)))))
                  (each [_ material (ipairs (or source.json.materials []))] (extension-names material found))
                  (let [required {}]
                    (each [_ name (ipairs (or source.json.extensionsRequired []))] (tset required name true))
                    (each [name (pairs found)]
                      (when (not= name "KHR_lights_punctual") (use-extension doc name (. required name)))))
                  (add doc :meshes mesh)))))
    {:mesh copy-mesh :material copy-material :notes notes}))

(fn load-source [files path]
  "Eine glTF-Datei als Quelle für den copier: {:path :json :bin :bin-at :size}; nil und die Ursache."
  (let [bytes (files.read path)]
    (if (not bytes) (values nil (.. path ": lässt sich nicht lesen"))
        (let [(gltf bin bin-at) (read-container bytes)]
          (if (not gltf) (values nil (.. path ": " bin))
              {: path :json gltf : bin : bin-at :size (length bytes)})))))

{: document : add : add-root : use-extension : add-buffer : view-of : view : float-accessor : index-accessor
 : add-light : encode-glb : encode-gltf : read-container : visit-order : copier : load-source : relative-path
 : directory-of : base64 : array : ARRAY_BUFFER : ELEMENT_ARRAY_BUFFER}
