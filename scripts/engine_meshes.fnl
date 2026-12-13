;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Netz aus dem
;; Skript. Engine-Seite: src/engine/api_meshes.f90; Schicht: scripts/meshes.fnl. Die Felder sind
;; float* auf Speicher der Engine (feste Adressen bis zur nächsten Fassung); FFI prüft keine Grenzen.
(local c (require :engine_c))
(local ffi (require :ffi))
(local bit (require :bit))
(local {: text} (require :engine_base))

;; Bits von mesh_update (api_meshes.f90), als Schlüssel oder Zahl.
(local bits {:positions 1 :normals 2 :uvs 4 :tangents 8 :recompute-normals 16})

(fn code [what]
  (if (= what nil) 0
      (= (type what) :number) what
      (or (. bits what) (error (.. "update-mesh: unbekannter Schlüssel " (tostring what)) 3))))

(fn mesh-error [] (text (c.engine_mesh_error)))

(fn array [model which]
  (let [address (c.engine_mesh_array model which)]
    (when (not= address nil) address)))

(fn present [value] (when (>= value 0) value))

{:mesh (fn [name count materials]
         "Netz aus dem Skript unter engine/mesh/<name>: count Eckpunkte, je Materialname (Liste oder Text mit |) ein
         Teil. Liefert den Modellpfad oder nil und den Grund."
         (let [model (.. "engine/mesh/" name)
               names (if (= (type materials) :table) (table.concat materials "|") (or materials "default"))]
           (if (>= (c.engine_mesh_create model count names) 0)
               model
               (values nil (mesh-error)))))
 :edit-mesh (fn [model]
              "Macht ein geladenes Modell bearbeitbar; Eckpunktzahl oder nil und der Grund."
              (let [count (c.engine_mesh_edit model)]
                (if (>= count 0) count (values nil (mesh-error)))))
 :mesh-positions (fn [model]
                   "Liefert das Feld der Eckpunktlagen eines bearbeitbaren Netzes. Drei Zahlen je Eckpunkt ab Index 0;
                   nil, wenn es das Netz nicht gibt. Die Adresse gilt bis zur nächsten Fassung."
                   (array model 0))
 :mesh-normals (fn [model]
                 "Liefert das Feld der Normalen eines bearbeitbaren Netzes. Drei Zahlen je Eckpunkt ab Index 0;
                 nil, wenn es das Netz nicht gibt."
                 (array model 1))
 :mesh-uvs (fn [model]
             "Liefert das Feld der Texturkoordinaten eines bearbeitbaren Netzes. Zwei Zahlen je Eckpunkt ab Index 0;
             nil, wenn es das Netz nicht gibt."
             (array model 2))
 :mesh-tangents (fn [model]
                  "Liefert das Feld der Tangenten eines bearbeitbaren Netzes. Vier Zahlen je Eckpunkt ab Index 0;
                  nil, wenn das Netz keine Tangenten hat."
                  (array model 3))
 :mesh-count (fn [model] (present (c.engine_mesh_info model 0)))
 :mesh-part-count (fn [model] (present (c.engine_mesh_info model 1)))
 :mesh-serial (fn [model] (present (c.engine_mesh_info model 2)))
 :mesh-triangle-count (fn [model] (present (c.engine_mesh_info model 3)))
 :mesh-render-count (fn [model] (present (c.engine_mesh_info model 4)))
 :mesh-part (fn [model part]
              "Erster benutzter Eckpunkt (ab 0) und Zahl bis zum letzten des Teils part (ab 1)."
              (let [first (c.engine_mesh_part model part 0)]
                (when (>= first 0)
                  (values first (c.engine_mesh_part model part 1)))))
 :set-mesh-triangles (fn [model part indices count]
                       "indices: ffi-Feld aus int32_t (ab 0), count Indizes. Wahr oder nil und der Grund."
                       (if (c.engine_mesh_set_triangles model part (ffi.cast "unsigned char*" indices) count)
                           true
                           (values nil (mesh-error))))
 :update-mesh (fn [model a b d e f]
                "Was sich geändert hat: Zahl (Bits) oder bis zu fünf Schlüssel :positions :normals :uvs :tangents
                :recompute-normals; wirkt vor dem nächsten Bild."
                (c.engine_mesh_update model (bit.bor (code a) (code b) (code d) (code e) (code f))))
 :mesh-error mesh-error
 :release-mesh c.engine_mesh_release}
