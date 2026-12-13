;; Teil von engine: gemeinsamer Höhenvertrag (src/engine/api_heights.f90); Bildwirkung nur mit set-model-parallax.
(local c (require :engine_c))
(local empty {})
(local unit-uv [1 1])
(local zero-uv [0 0])
(local file-fields {:encoding true :wrap true})
(local recipe-fields {:wrap true})
(local allowed {:height true :scale true :midlevel true :uv-scale true :uv-offset true})
(fn reject [message]
  (print (.. "Höhe: " message))
  false)
(fn options-known? [options fields]
  (var ok true)
  (each [key _ (pairs options)] (when (not (. fields key)) (set ok false)))
  ok)
(fn height-map [path options]
  "Lädt eine eigene lineare PNG-Zahlenkarte; encoding r8/rg16, wrap true/false. Keine Bildwirkung."
  (let [o (or options empty)]
    (if (not= (type o) :table)
        (do (reject "Dateioptionen brauchen eine Tabelle") nil)
        (let [encoding (or o.encoding :r8)]
          (if (and (options-known? o file-fields)
                   (or (= encoding :r8) (= encoding :rg16))
                   (or (= o.wrap nil) (= (type o.wrap) :boolean)))
              (c.engine_height_map path (if (= encoding :r8) 0 1) (not= o.wrap false))
              (do (reject "ungültige Dateioptionen") nil))))))
(fn texture-height [texture options]
  "Übernimmt die Float-Höhe unabhängig vom Textursatz; wrap ist standardmäßig true."
  (let [o (or options empty)]
    (if (and (= (type o) :table) (options-known? o recipe-fields)
             (or (= o.wrap nil) (= (type o.wrap) :boolean)))
        (c.engine_texture_height texture (not= o.wrap false))
        (do (reject "ungültige Rezeptoptionen") nil))))
(fn finite-range? [v low high]
  (and (= (type v) :number) (>= v low) (<= v high)))
(fn pair? [v low high]
  (and (= (type v) :table) (= (# v) 2)
       (finite-range? (. v 1) low high) (finite-range? (. v 2) low high)))
(fn set-model-height [path material options]
  "Vollständige Regel vor/nach Laden; Materialname oder nil für Modell. nil vererbt, false sperrt.
  height ist eine Höhenkennung, scale 0..1 Weltmeter (0 aus), midlevel 0..1 (hier 0,5).
  uv-scale [0,001..1024] und uv-offset [-1024..1024]; keine Verfahrensaktivierung."
  (if (or (= options nil) (= options false))
      (c.engine_set_model_height path (or material "") (= options nil) false 0 0 0.5 1 1 0 0)
      (if (not= (type options) :table)
          (reject "Zuweisung braucht eine Tabelle, false oder nil")
          (let [o options scale (or o.scale 0) midlevel (or o.midlevel 0.5)
                uv-scale (or o.uv-scale unit-uv) uv-offset (or o.uv-offset zero-uv)]
            (if (and (options-known? o allowed)
                     (finite-range? o.height 1 2147483647) (= o.height (math.floor o.height))
                     (finite-range? scale 0 1) (finite-range? midlevel 0 1)
                     (pair? uv-scale 0.001 1024) (pair? uv-offset -1024 1024))
                (c.engine_set_model_height path (or material "") false true o.height scale midlevel
                                          (. uv-scale 1) (. uv-scale 2) (. uv-offset 1) (. uv-offset 2))
                (reject "ungültige Zuweisung; alter Stand bleibt"))))))
(local parallax-fields {:min-steps true :max-steps true :fade-start true :fade-end true})
(fn steps? [v] (and (= (type v) :number) (= v (math.floor v)) (>= v 4) (<= v 32)))
(fn set-model-parallax [path material options]
  "Parallax (POM) für ein Modell oder Material (nil: ganzes Modell). true schaltet mit Vorgaben ein, eine Tabelle
  {:min-steps 8 :max-steps 32 :fade-start 8 :fade-end 15} mit eigenen Werten, false sperrt, nil nimmt die Regel
  zurück (dann gilt extras.parallax der Datei). Die Höhe kommt aus set-model-height (midlevel 1 für Vertiefungen)."
  (if (= options nil)
      (c.engine_set_model_parallax path (or material "") true false 8 32 8 15)
      (= options false)
      (c.engine_set_model_parallax path (or material "") false false 8 32 8 15)
      (let [o (if (= options true) empty options)]
        (if (not= (type o) :table)
            (reject "Parallax braucht true, eine Tabelle, false oder nil")
            (let [low (or o.min-steps 8) high (or o.max-steps 32)
                  start (or o.fade-start 8) finish (or o.fade-end 15)]
              (if (and (options-known? o parallax-fields) (steps? low) (steps? high) (<= low high)
                       (finite-range? start 0 1000) (finite-range? finish 0 1000) (< start finish))
                  (c.engine_set_model_parallax path (or material "") false true low high start finish)
                  (reject "ungültige Parallaxangabe; alter Stand bleibt")))))))
{:material-file-height c.engine_material_file_height : height-map : texture-height : set-model-height : set-model-parallax
 :parallax-part-count c.engine_parallax_part_count :parallax-texture-bytes c.engine_parallax_texture_bytes
 :derived-height-map c.engine_derived_height_map
 :remove-height-map c.engine_remove_height_map
 :height-map-sample c.engine_height_map_sample
 :height-map-count c.engine_height_map_count :height-map-bytes c.engine_height_map_bytes}
