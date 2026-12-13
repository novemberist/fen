;; Teil von engine: prozedurale Textursätze (src/engine/api_textures.f90); kein Zustand je Frame angelegt.
(local c (require :engine_c))
(local ffi (require :ffi))
(local {: fill-recipe} (require :texture_transfer))

(fn integer-in-range? [value low high]
  (and (= (type value) :number) (>= value low) (<= value high) (= value (math.floor value))))

(fn make-texture [recipe]
  "Erzeugt einen periodischen Textursatz aus einer Fennel-Tabelle: width/height (2..2048), seed, nodes und ramp.
  Knoten: value/perlin/simplex/worley/f2/difference/edge, brick/tile/hex/checker/stripes/dots/wood/marble,
  mix/multiply/curve/constant/radial. alpha-node wählt Alpha (ohne Angabe 1); radial hat einen weichen Kreisrand. period zählt ganze Zellen; mode fbm/ridged/turbulence, octaves 1..8, warp ±4.
  seed am Knoten (0..16777215, nur Rauschen und Muster) streut ihn unabhängig von seinem Platz; ohne nach dem Platz.
  Rampenpunkte [Wert Rot Grün Blau] mit linearen Farben; Start 0, Ende 1. roughness/metal sind Wertepaare.
  Gleicher Inhalt liefert dieselbe Kennung; nil bei ungültigen Werten oder voller Grenze. Bis remove-texture gültig."
  (let [width (or recipe.width 256)
        height (or recipe.height recipe.width 256)
        seed (or recipe.seed 1)]
    (if (and (integer-in-range? width 2 2048) (integer-in-range? height 2 2048)
             (integer-in-range? seed -2147483648 2147483647))
        (do (fill-recipe recipe)
            (let [id (c.engine_make_texture width height seed (# recipe.nodes) (# recipe.ramp))]
              (when (> id 0) id)))
        (do (print "Prozedurale Textur: Größe oder Startwert außerhalb des ganzzahligen Bereichs.") nil))))

(fn bake-texture [recipe path options]
  "Backt alle Karten samt set.json in einen relativen Projektordner ohne Symlinks. options kann width/height
  überschreiben; sRGB für Austausch, lineare Farbbytes für bildpunktgleichen Rückweg. Liefert Erfolg."
  (let [width (or (and options options.width) recipe.width 256)
        height (or (and options options.height) recipe.height recipe.width 256)
        seed (or recipe.seed 1)]
    (if (and (integer-in-range? width 2 2048) (integer-in-range? height 2 2048)
             (integer-in-range? seed -2147483648 2147483647))
        (do (fill-recipe recipe)
            (c.engine_bake_texture width height seed (# recipe.nodes) (# recipe.ramp) path))
        false)))

(fn load-texture-set [path]
  "Lädt den gebackenen Satz im Ordner path (set.json); nil bei Fehlern. Mit set-model-textures zuweisen und
  remove-texture freigeben. Gleiche lineare Farbe, Normalen, Oberfläche und Emission wie das Rezept."
  (let [id (c.engine_load_texture_set path)] (when (> id 0) id)))

(fn set-model-textures [model material texture]
  "Weist einen Satz einem Materialnamen, Teil ab 1 oder nil für alle Teile des Modells zu; nil als Satz setzt
  den vorherigen Stand zurück. Liefert die Zahl der Teile. Albedo/Normalen/Rauheit/Metall werden gemeinsam getauscht;
  Höhen-AO liegt im R-Kanal der Oberfläche, die Emissionsmaske im A-Kanal; beide wirken nur mit diesem Satz."
  (if (= (type material) :string)
      (c.engine_model_set_textures model 0 material (or texture 0))
      (c.engine_model_set_textures model (or material 0) "" (or texture 0))))

(fn remove-texture [texture]
  "Gibt den gemeinsam gecachten Satz frei und setzt alle damit belegten Modellmaterialien zurück; andere
  Nutzer derselben Kennung verlieren ebenfalls diesen Satz; lebende Decals halten ihn bis zum letzten Abräumen.
  world-clear allein gibt ihn wie Modelle nicht frei, führt aber vorgemerkte Decal-Freigaben aus."
  (when texture (c.engine_remove_texture texture)))

(fn save-texture [texture channel path]
  "Speichert eine Karte als PNG: albedo, height (R/G 16 Bit), normal, roughness, metal, ao, surface, emission,
  dazu orm (R Verdeckung, G Rauheit, B Metall, A 255), glow (Eigenleuchten nach sRGB, A 255) und value (Alpha der
  Albedo als Grau, A 255). Albedo und glow werden zur Anzeige nach sRGB umgerechnet. Ziel unter build/NAME.png,
  W/NAME.png unter der Schreibwurzel oder ein Projektpfad unter dem Arbeitsbereich bzw. Spiel-/Anwendungsordner; Ordner müssen bestehen.
  Liefert true oder nil und den Grund (fehlende Karte, abgewiesenes Ziel, Schreibfehler)."
  (if (not texture) (values nil "save-texture: ohne Satzkennung")
      ;; C liest den Pfad nur bis zum ersten NUL; ein Lua-Text mit NUL schriebe sonst still eine andere Datei.
      (and (= (type path) :string) (path:find (string.char 0) 1 true))
      (values nil "save-texture: Ziel mit NUL-Zeichen")
      (let [reason (ffi.string (c.engine_texture_save texture channel path))]
        (if (= reason "") true (values nil reason)))))

(fn set-terrain-textures [land texture]
  "Tauscht den Satz aller Stücke eines Geländes einschließlich Fernfassungen; nil setzt den vorherigen Stand
  zurück. land ist die Kennung aus engine.terrain (bei terrains.Terrain dessen id). Liefert die Zahl der Teile."
  (if land (c.engine_terrain_set_textures land (or texture 0)) 0))

(fn material-png-state [path side force]
  "Prüft ein deckendes Kanal-PNG der angegebenen Kantenlänge und liefert SHA-256 oder den Dateifehler. force liest auch bei gleichem Stempel neu."
  (if (or (not= (type path) :string) (path:find (string.char 0) 1 true)
          (not= :number (type side)) (not (and (>= side 16) (<= side 2048) (= side (math.floor side)))))
      "ungültiger Bildpfad oder ungültige Kantenlänge"
      (ffi.string (c.engine_material_png_state path side (or force false)))))

{: material-png-state : bake-texture : load-texture-set : set-terrain-textures : make-texture : set-model-textures : remove-texture : save-texture
 :texture-count c.engine_texture_count :texture-bytes c.engine_texture_bytes}
