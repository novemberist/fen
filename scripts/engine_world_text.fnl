;; Teil des Moduls engine: Text in der 3D-Welt (Engine-Seite src/engine/api_world_texts.f90). Ein Welttext ist ein Text in einer SDF-Schrift (font-sdf) mit einer
;; Größe in Metern je Zeile: fest im Raum (Schild), zur Kamera gedreht oder aufrecht, frei oder an einer Entity; oder in
;; fester Bildgröße (Bildpunkte je Zeile, für Markierungen).
(local c (require :engine_c))
(local {: made : code-of} (require :engine_base))

(local modes {:fixed 0 :face 1 :upright 2 :screen 3})

(fn set-world-text-mode [text mode]
  "Art des Welttexts: :fixed (fest im Raum, Vorgabe), :face (zur Kamera gedreht, parallel zum Bild), :upright
  (aufrecht, nur um die Hochachse zur Kamera gedreht) oder :screen (zur Kamera, in fester Bildgröße: die Größe ist
  dann in Bildpunkten je Zeile des fertigen Bilds, gleich wie weit der Text weg ist)."
  (c.engine_world_text_set_mode text (code-of modes mode "Art eines Welttexts")))

(fn set-world-text-color [text red green blue alpha]
  "Farbe (linear) und Deckkraft (Vorgabe 1)."
  (c.engine_world_text_set_color text red green blue (or alpha 1)))

(fn set-world-text-entity [text entity]
  "Hängt den Text an entity (Ort danach im Raum der Entity); nil löst ihn wieder. Wahr, wenn er danach hängt."
  (c.engine_world_text_set_entity text (or entity -1)))

(fn set-world-text-fade [text near far]
  "Ausblenden nach der Entfernung zur Kamera in Metern, von near bis far; ohne far aus."
  (c.engine_world_text_set_fade text (or near 0) (or far 0)))

(fn apply [text options]
  (let [o options]
    (when o.size (c.engine_world_text_set_size text o.size))
    (when o.color (let [[r g b a] o.color] (set-world-text-color text r g b a)))
    (when o.brightness (c.engine_world_text_set_brightness text o.brightness))
    (when o.mode (set-world-text-mode text o.mode))
    (when o.entity (set-world-text-entity text o.entity))
    (when o.at (let [[x y z] o.at] (c.engine_world_text_set_position text x y z)))
    (when o.rotation (let [[x y z] o.rotation] (c.engine_world_text_set_rotation text x y z)))
    (when o.anchor (let [[x y] o.anchor] (c.engine_world_text_set_anchor text x y)))
    (when o.weight (c.engine_world_text_set_weight text o.weight))
    (when (not= o.through-walls nil) (c.engine_world_text_set_through_walls text o.through-walls))
    (when (not= o.lit nil) (c.engine_world_text_set_lit text o.lit))
    (when o.fade (let [[near far] o.fade] (set-world-text-fade text near far)))
    (when (= o.visible false) (c.engine_world_text_set_visible text false))))

(fn world-text [font text options]
  "Legt einen Text in der Welt an und liefert seine Kennung oder nil (font ist keine SDF-Schrift, kein Platz).
  options (nur beim Anlegen, alle wahlweise): :size Meter je Zeile (1; mit :screen Bildpunkte), :color [r g b a]
  linear (weiß), :brightness (1, Lichteinheiten der Engine), :lit (beleuchtet wie Partikel), :mode
  :fixed/:face/:upright/:screen, :at [x y z] (an einer Entity in deren Raum), :rotation [x y z] im Bogenmaß (nur
  :fixed), :entity Träger, :anchor [x y] (0..1, Vorgabe Mitte), :weight in Geviert, :through-walls, :fade [nah fern]
  in Metern, :visible."
  (let [id (made (c.engine_world_text_create (or font 0) (or text "")))]
    (when (and id options) (apply id options))
    id))

{: world-text
 :remove-world-text c.engine_world_text_remove
 :set-world-text-text c.engine_world_text_set_text
 :set-world-text-font c.engine_world_text_set_font
 :set-world-text-size c.engine_world_text_set_size
 : set-world-text-color
 :set-world-text-brightness c.engine_world_text_set_brightness
 :set-world-text-position c.engine_world_text_set_position
 :set-world-text-rotation c.engine_world_text_set_rotation
 : set-world-text-mode
 : set-world-text-entity
 :set-world-text-anchor c.engine_world_text_set_anchor
 :set-world-text-weight c.engine_world_text_set_weight
 :set-world-text-through-walls c.engine_world_text_set_through_walls
 : set-world-text-fade
 :set-world-text-visible c.engine_world_text_set_visible
 :set-world-text-lit c.engine_world_text_set_lit
 :world-text-count c.engine_world_text_count
 :world-text-width c.engine_world_text_width
 :world-text-height c.engine_world_text_height}
