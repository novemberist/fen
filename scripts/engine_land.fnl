;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Landschaft und
;; Effekte: Gelände, Bewuchs, Decals, Partikel. Engine-Seite: src/engine/api_terrain.f90, api_scatter.f90,
;; api_decals.f90, api_effects.f90; Schichten darüber: scripts/terrains.fnl, greenery.fnl, decals.fnl, effects.fnl.
(local c (require :engine_c))
(local {: made : height-or-nil} (require :engine_base))
;; Arbeitsbereich der Parameter (material_program_params), für set-decal-material.
(local params (c.engine_material_program_params))

(fn set-decal-material [decal o]
  "Das Aussehen eines Decals aus einer übersetzten .material (bequem über decals.fnl und
  decal_materials.fnl). o: :program (Kennung), :texture (Satz), :maps [{:path :numeric} …] (Programmkarten 1 und 2),
  :rough, :metal, :emission [r g b], :writes (Bits 1 Farbe, 2 Rauheit und Metall, 4 Normale, 8 leuchtet), :params
  (bis vier Vierer). Liefert true oder false."
  (for [k 0 15] (tset params k 0))
  (each [n quad (ipairs (or o.params []))]
    (when (<= n 4)
      (for [k 1 4] (tset params (+ (* 4 (- n 1)) (- k 1)) (or (. quad k) 0)))))
  (let [first (or (. (or o.maps []) 1) {})
        second (or (. (or o.maps []) 2) {})
        glow (or o.emission [0 0 0])
        ;; Mehrere Dateien je Platz (Schichtbild) als Liste; die Engine nimmt sie mit | getrennt.
        joined (fn [path] (if (= (type path) :table) (table.concat path "|") (or path "")))]
    (c.engine_decal_set_material decal (or o.program 0) (or o.texture 0) (joined first.path) (= first.numeric true)
                                 (joined second.path) (= second.numeric true) (or o.rough 1) (or o.metal 0)
                                 (. glow 1) (. glow 2) (. glow 3) (or o.writes 1))))

{;; Gelände aus einer Höhenkarte (bequemer über scripts/terrains.fnl).
 :terrain (fn [...] (made (c.engine_terrain_create ...)))
 :terrain-height (fn [land x z] (height-or-nil (c.engine_terrain_height land x z)))
 :remove-terrain c.engine_terrain_remove
 ;; Bewuchs (bequemer über scripts/greenery.fnl).
 :scatter-layer (fn [model far] (made (c.engine_scatter_create model far)))
 :set-scatter-look c.engine_scatter_set_look
 :fill-scatter c.engine_scatter_fill
 :remove-scatter c.engine_scatter_remove
 :set-scatter-mask c.engine_scatter_set_mask
 :set-scatter-clumps c.engine_scatter_set_clumps
 :scatter-count c.engine_scatter_count
 :set-scatter-nature c.engine_scatter_set_nature
 :set-scatter-spread c.engine_scatter_set_spread
 :set-scatter-band c.engine_scatter_set_band
 :set-scatter-part c.engine_scatter_set_part
 :remove-scatter-part c.engine_scatter_remove_part
 :decal-texture (fn [texture] (made (c.engine_decal_texture texture)))
 :turn-decal c.engine_decal_turn
 :release-unused-decal-images c.engine_release_unused_decal_images
 :decal-count c.engine_decal_count
 :decal-serial c.engine_decal_serial
 :decal-model-entity (fn [path after] (made (c.engine_decal_model_entity path (or after -1))))
 ;; Decals (bequemer über scripts/decals.fnl).
 :decal (fn [image] (made (c.engine_decal_create image)))
 :place-decal c.engine_decal_place
 :set-decal-color c.engine_decal_set_color
 :set-decal-look c.engine_decal_set_look
 :remove-decal c.engine_decal_remove
 :set-decal-material set-decal-material
 ;; Partikel: Quellen anlegen und einstellen (bequemer über scripts/effects.fnl).
 :emitter c.engine_emitter_create
 :remove-emitter c.engine_emitter_remove
 :set-emitter-position c.engine_emitter_set_position
 :set-emitter-box c.engine_emitter_set_box
 :set-emitter-follow c.engine_emitter_set_follow
 :set-emitter-rate c.engine_emitter_set_rate
 :set-emitter-velocity c.engine_emitter_set_velocity
 :set-emitter-life c.engine_emitter_set_life
 :set-emitter-forces c.engine_emitter_set_forces
 :set-emitter-wind c.engine_emitter_set_wind
 :set-emitter-size c.engine_emitter_set_size
 :set-emitter-color c.engine_emitter_set_color
 :set-emitter-look c.engine_emitter_set_look
 :set-emitter-collision c.engine_emitter_set_collision
 :set-emitter-shape c.engine_emitter_set_shape
 :set-emitter-image (fn [emitter path] (c.engine_emitter_set_image emitter (or path "")))
 :set-emitter-middle c.engine_emitter_set_middle
 :burst c.engine_emitter_burst
 :particle-count c.engine_particle_count
 :emitter-room c.engine_emitter_room
 :particle-strikes c.engine_particle_strikes}
