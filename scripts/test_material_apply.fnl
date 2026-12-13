;; Drehbuch zum Anwenden von Materialdateien: Eine .material im Ordner des Modells (<modell>.materials/<Material>)
;; setzt die Werte seines Teils, materials.reapply führt eine geänderte Datei nach. Decal-Materialien (surface
;; domain=decal) werden übersetzt (Werte, Programm aus dem Graphen, Mischart multiply), legen Decals an und folgen
;; ihrer geänderten Datei; eine Datei ohne domain=decal wird abgelehnt. Modell und Dateien legt das Drehbuch unter
;; build/tmp/material_apply/ an. Am Ende steht eine Zeile mit dem Ergebnis.
(local engine (require :engine))
(local materials (require :materials))
(local decal-materials (require :decal_materials))

(local directory "build/tmp/material_apply")
(local model (.. directory "/plate.gltf"))
(local material-file (.. directory "/plate.materials/Glut.material"))
(local puddle (.. directory "/puddle.material"))
(local stain (.. directory "/stain.material"))
(local plain (.. directory "/plain.material"))
(local state {})
(var passed 0)
(var failed 0)

(fn check [text ok]
  (if ok (set passed (+ passed 1))
      (do (set failed (+ failed 1)) (print (.. "material_apply: FEHLER: " text)))))

(fn write [path text]
  (let [handle (assert (io.open path :wb))]
    (handle:write text)
    (handle:close)))

(fn copy [from to]
  (let [handle (assert (io.open from :rb))
        text (handle:read :*a)]
    (handle:close)
    (write to text)))

(fn near? [a b] (and a (< (math.abs (- a b)) 0.001)))

(fn part-values []
  (engine.model-part-material model (engine.model-part model "Glut")))

(fn puddle-text [rough]
  (.. "material 1\nsurface domain=decal base=0.12,0.13,0.14 rough=" rough " metal=0\n"
      "node shape sample path=assets/textures/stain.png\nnode alpha split channel=w\n"
      "wire shape alpha.in\nwire alpha surface.opacity\n"))

(fn _G.init []
  (os.execute (.. "mkdir -p " directory "/plate.materials"))
  (copy "assets/models/glow_plain.gltf" model)
  (copy "assets/models/pane.bin" (.. directory "/pane.bin"))
  (write material-file "material 1\nsurface base=0.2,0.4,0.6 rough=0.3 metal=1\n")
  (write puddle (puddle-text "0.05"))
  (write stain (.. "material 1\nsurface domain=decal blend=multiply\nnode picture sample path=assets/textures/stain.png\n"
                   "wire picture surface.base\n"))
  (write plain "material 1\nsurface base=1,0,0\n")
  (set state.plate (engine.spawn model))
  (set state.decals (engine.decal-count)))

(var tick 0)
(fn _G.update [_dt]
  (set tick (+ tick 1))
  (when (= tick 2)
    (let [found (part-values)
          [row] (materials.report model)]
      (check "die Datei im Ordner des Modells gilt für den Teil"
             (and row (= row.material "Glut") (= row.file material-file) (= row.why :model)))
      (check "ihre Werte stehen am Teil"
             (and found (near? found.roughness 0.3) (near? found.metal 1) (near? (. found.base 1) 0.2)
                  (near? (. found.base 2) 0.4) (near? (. found.base 3) 0.6))))
    (let [look (decal-materials.look puddle)]
      (set state.puddle look)
      (check "das Decal-Material wird übersetzt" (and look (near? look.rough 0.05) (not look.multiply)))
      (check "mit Programm aus dem Graphen" (and look (not= nil look.program)))
      (check "Farbe und Rauheit wirken auf die Fläche (writes 1 und 2)" (and look (= look.writes 3)))
      (let [id (decal-materials.make look {:far 40})]
        (set state.id id)
        (check "make legt ein Decal an" (and id (= (engine.decal-count) (+ state.decals 1))))
        (check "path-of nennt seine Datei" (= (decal-materials.path-of id) puddle))
        (engine.place-decal id 0 0 0 0 0 0 2 1 2)))
    (check "blend=multiply dunkelt ab" (?. (decal-materials.look stain) :multiply))
    (check "ohne domain=decal kein Decal-Material" (= nil (decal-materials.look plain)))
    (write material-file "material 1\nsurface base=0.2,0.4,0.6 rough=0.8 metal=1\n")
    (write puddle (puddle-text "0.5"))
    (materials.reapply))
  (when (= tick 4)
    (let [found (part-values)]
      (check "reapply führt die geänderte Datei am Teil nach" (and found (near? found.roughness 0.8))))
    (check "und das lebende Decal folgt seiner Datei" (near? (?. (decal-materials.look puddle) :rough) 0.5))
    (check "das Decal lebt weiter unter seiner Nummer" (= (decal-materials.path-of state.id) puddle))
    (print (if (= failed 0) (.. "material_apply: alle " passed " Prüfungen bestanden")
               (.. "material_apply: " failed " Fehler")))
    (engine.quit)))
