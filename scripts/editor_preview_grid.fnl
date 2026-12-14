;; Gitter am Boden der Modellansicht (wie die Vorschau der Importeinstellungen in Godot und der Static-Mesh-Editor in
;; Unreal): das Modell `assets/editor/models/preview_grid.obj` (je Richtung 41 Linien im Abstand 1, Breite 0,04, von
;; oben und unten sichtbar) auf der Bühne des Modells, unbeleuchtet grau. Die Karte seines Materials
;; (`preview_grid_fade.png`) blendet es nach außen weich ab: innen voll, am Kreis durch die Mitten der Ränder
;; durchsichtig (Godot und Unreal blenden ihr Gitter in der Ferne ab; die Bühne kennt kein Gitter im Shader, deshalb um
;; die Mitte des Modells). Linien der Welt (draw-line) treffen eine Bühne nicht; deshalb ein Modell. Die Größe der
;; Entity ist die Schrittweite (1, 2 oder 5 mal eine Zehnerpotenz nach der Größe des Modells), damit ein Ball von 5 cm
;; und eine Stadt von 1 km dasselbe Bild des Gitters bekommen. Eine Datei statt eines Netzes aus dem Skript: Sie lädt
;; wie jedes Modell (keine eigene Zeile „Erzeugte Modelle geladen“ in der Ausgabe eines Laufs).
;;
;;   (local grid (require :editor_preview_grid))
;;   (let [(entity reach) (grid.spawn cx y cz radius)] (preview-stage.add p entity))   ; despawn räumt ab
(local engine (require :engine))

(local MODEL "assets/editor/models/preview_grid.obj")
;; Linien je Seite der Mitte in der Datei; der Schritt teilt den Durchmesser der Hüllkugel in höchstens STEPS.
(local LINES 20)
(local STEPS 10)
;; Unbeleuchtetes Grau (linear), auf dunklem und hellem Grund zu sehen.
(local COLOR [0.32 0.32 0.32])

(fn step-for [radius]
  "Schrittweite: 1, 2 oder 5 mal eine Zehnerpotenz, höchstens ein Zehntel des Durchmessers der Hüllkugel; das Gitter
  (je Seite LINES Schritte, außen abgeblendet) reicht damit weit über die Grundfläche des Modells hinaus."
  (let [wanted (/ (* 2 (math.max radius 1e-6)) STEPS)
        base (^ 10 (math.floor (math.log10 wanted)))
        ratio (/ wanted base)]
    (* base (if (< ratio 2) 1 (< ratio 5) 2 5))))

(fn floor-height [box sphere]
  "Höhe des Bodens: y = 0 des Modells, wenn das Modell diese Ebene schneidet (wie die Szene und Godot); sonst seine
  Unterkante, damit ein Modell fern von y = 0 einen Boden im Bild hat. box ist der Hüllquader [lx ly lz hx hy hz]
  oder nil, sphere [cx cy cz r] die Hüllkugel, falls es keinen Quader gibt."
  (let [low (if box (. box 2) (- (. sphere 2) (. sphere 4)))
        high (if box (. box 5) (+ (. sphere 2) (. sphere 4)))]
    (if (and (<= low 0) (>= high 0)) 0 low)))

(fn spawn [cx y cz radius]
  "Legt das Gitter für ein Modell mit dieser Mitte (x, z), dieser Bodenhöhe und diesem Halbmesser an und liefert die
  Entity und die Reichweite des Gitters um seine Mitte (nil, wenn es nicht entsteht). Die Mitte rastet auf den Schritt,
  damit eine Linie durch den Ursprung läuft."
  (let [entity (engine.spawn MODEL)]
    (when (and entity (>= entity 0))
      (let [step (step-for radius)
            [r g b] COLOR]
        (engine.set-model-unlit MODEL nil true)
        (engine.set-model-base-color MODEL nil r g b 1)
        (engine.set-model-blend MODEL nil :alpha)
        (engine.set-shadow-cast entity false)
        (engine.set-scale entity step)
        ;; Ein Tausendstel des Halbmessers unter dem Boden: Flächen des Modells genau dort (Straßen der Stadt) liegen
        ;; darüber, statt mit den Linien zu flimmern.
        (engine.set-position entity (* step (math.floor (+ (/ cx step) 0.5))) (- y (* 0.001 radius))
                             (* step (math.floor (+ (/ cz step) 0.5))))
        (values entity (* LINES step))))))

{: spawn : step-for : floor-height : LINES : STEPS : MODEL}
