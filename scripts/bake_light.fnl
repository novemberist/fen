;; Stellt eine Szene auf, damit die Engine ihr indirektes Licht vorberechnen kann (Option --bake-light des
;; Hauptprogramms): mit der Sonne und den Lichtern der Datei, dem Himmel der Engine in seinen Vorgabefarben und ohne
;; gleichmäßiges Umgebungslicht. Das Gitter der Messpunkte gibt das Objekt mit der Eigenschaft probes vor. Die Szene
;; steht in der Option --bake-scene (Skript-API bake_scene). Die Engine schreibt die bestellten Produkte am Laufende.
(local engine (require :engine))
(local {: instantiate} (require :scenes))

(fn _G.init []
  (engine.set-environment-value :sky :on true)
  (engine.set-environment-value :ambient :color 0 0 0)
  ;; Die Szene des Backlaufs; ohne sie gibt es nichts aufzustellen.
  (let [path (engine.bake-scene)
        instance (and path (instantiate path {:camera false :baking true}))]
    (if instance
        (print (.. "bake_light: Szene aufgestellt: " path))
        (error (.. "bake_light: Szene nicht ladbar: " (tostring path))))))


(fn _G.update [dt time] nil)
