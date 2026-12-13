;; Decals: Bilder, die auf die Welt projiziert werden (Flecken, Risse, Reifenspuren, Markierungen, Plakate).
;;
;;   (local {: decal} (require :decals))
;;   (local {: release} (require :scenes))
;;   (set state.oil (decal {:image "assets/textures/stain.png" :at [2 0 3] :size [3 3] :multiply true}))
;;   (decal {:image "assets/textures/marking.png" :at [0 0 6] :size [2 2] :turn 90})       ; auf den Boden gemalt
;;   (decal {:image "plakat.png" :at [4 1.5 -2] :rotation [90 0 0] :size [1 1.4]})         ; an eine Wand
;;   (release state.oil)
;;
;; Ein Decal ist ein Quader: Sein Bild liegt in der Ebene seiner x- und z-Achse und wird entlang seiner y-Achse auf
;; alles gelegt, was in ihm liegt; ohne Drehung also von oben auf den Boden. Es folgt Stufen und Kanten, und was
;; steiler steht als :angle erlaubt (Vorgabe 72 Grad; etwa die Seite einer Kiste), bleibt frei.
;; Zwei Arten: übermalen (Vorgabe; das Bild nimmt das Licht der Szene an) und abdunkeln (:multiply true; die Farbe
;; des Bildes wird mit dem Untergrund malgenommen).
;; Statt eines Bildes nennt :material eine .material mit `surface domain=decal` (wie ein
;; Decal-Material in Unreal); Mischart, Farbe, Deckkraft, Eigenleuchten und, vor dem Licht, Rauheit, Metall und Normale
;; der Fläche darunter kommen dann daraus (:color färbt zusätzlich, :multiply gilt nicht).
;;   (decal {:material "assets/decals/puddle.material" :at [0 0 4] :size [3 2]})
(import-macros {: method : struct} :types-macros)
(local engine (require :engine))
(local {: release} (require :scenes))
(local decal-materials (require :decal_materials))

;; Ein aufgestelltes Decal: seine Nummer in der Engine.
(struct Decal [id])

(fn decal [o]
  "Stellt ein Decal auf und liefert es. Genau o.image (Datei), o.texture (prozeduraler Satz, Farbe samt Alpha) oder
  o.material (.material mit surface domain=decal),
  o.at (Mitte), dazu, alle freiwillig: size (Breite und
  Länge, Vorgabe 1 1), depth (wie tief die Projektion reicht, Vorgabe 0.6), turn (Drehung um die Projektionsachse in
  Grad), rotation (Winkel um x, y, z in Grad, für Wände und Decken; ersetzt turn), color (rot grün blau Deckkraft),
  multiply, far (Sichtweite) und angle (steilste Fläche in Grad, auf die es noch fällt, Vorgabe 72; mit 90 auch
  auf Flächen längs der Projektion, etwa die Stirn einer Stufe: Dort zieht sich das Bild zu Streifen)."
  (assert (= 1 (+ (if o.image 1 0) (if o.texture 1 0) (if o.material 1 0)))
          "Decal braucht genau image, texture oder material")
  ;; Farbe (Basis mal Tönung) und Mischart eines Decals mit Material setzt make, damit F6 sie nachführen kann.
  (let [look (when o.material (decal-materials.look o.material))
        id (if o.material (and look (decal-materials.make look {:tint o.color :far o.far :angle o.angle}))
               o.texture (engine.decal-texture o.texture)
               (engine.decal o.image))]
    (when id
      (let [size (or o.size [1 1])
            rotation (or o.rotation [0 (or o.turn 0) 0])
            tint (or o.color [1 1 1 1])
            ;; Je fehlendem Anteil 1.
            color (icollect [k value (ipairs [1 1 1 1])] (* value (or (. tint k) 1)))]
        (engine.place-decal id (. o.at 1) (. o.at 2) (. o.at 3)
                            (math.rad (. rotation 1)) (math.rad (. rotation 2)) (math.rad (. rotation 3))
                            (. size 1) (or o.depth 0.6) (. size 2))
        (when (not look)
          (engine.set-decal-color id (. color 1) (. color 2) (. color 3) (. color 4))
          (engine.set-decal-look id (= o.multiply true) (or o.far 0) (or o.angle 0)))
        (Decal id)))))

(method release [(mark Decal)]
  (engine.remove-decal mark.id))

{: Decal : decal}
