;; Bodenraster der Szenenansicht (Anzeigen → Raster): Linien in der Ebene y = 0 um das Blickziel, im Isoliermodus in
;; der Ebene der isolierten Wurzel. Aus editor_scene.fnl ausgegliedert (Grenze von 200 lokalen Namen je Lua-Datei).
;; editor_scene ruft je Schritt:
;;
;;   (grid.draw-grid record)   (grid.draw-root-grid record)
(local engine (require :engine))
(local scene-edit (require :scene_edit))

;; Bodenraster aus Hilfslinien (dezent): 1 m Teilung, jede fünfte Linie kräftiger, die Weltachsen leicht getönt; es folgt
;; dem Blickziel in Schritten von 5 m, damit es nirgends endet. Je Schritt neu gezeichnet (Linien leben einen Schritt).
(local GRID-HALF 20)

(fn draw-grid [record]
  (let [t record.camera.target
        cx (* 5 (math.floor (+ 0.5 (/ (. t 1) 5))))
        cz (* 5 (math.floor (+ 0.5 (/ (. t 3) 5))))
        x0 (- cx GRID-HALF) x1 (+ cx GRID-HALF) z0 (- cz GRID-HALF) z1 (+ cz GRID-HALF)]
    (for [i (- GRID-HALF) GRID-HALF]
      (let [x (+ cx i) z (+ cz i)
            major-x (= (% x 5) 0) major-z (= (% z 5) 0)]
        ;; Linie bei fester x: läuft entlang z
        (if (= x 0)
            (engine.draw-line x 0 z0 x 0 z1 0.02 0.05 0.16 0)
            (let [v (if major-x 0.07 0.032)] (engine.draw-line x 0 z0 x 0 z1 v v v 0)))
        (if (= z 0)
            (engine.draw-line x0 0 z x1 0 z 0.16 0.03 0.03 0)
            (let [v (if major-z 0.07 0.032)] (engine.draw-line x0 0 z x1 0 z v v v 0)))))))

(fn root-line [record x0 y0 z0 x1 y1 z1 r g b]
  (let [(ax ay az) (scene-edit.from-root record x0 y0 z0)
        (bx by bz) (scene-edit.from-root record x1 y1 z1)]
    (engine.draw-line ax ay az bx by bz r g b 0)))

(fn draw-root-grid [record]
  "Dasselbe Raster in der Ebene y = 0 der isolierten Wurzel; die Achsen der Wurzel sind getönt."
  (let [t record.camera.target
        cx (* 5 (math.floor (+ 0.5 (/ (. t 1) 5))))
        cz (* 5 (math.floor (+ 0.5 (/ (. t 3) 5))))
        x0 (- cx GRID-HALF) x1 (+ cx GRID-HALF) z0 (- cz GRID-HALF) z1 (+ cz GRID-HALF)]
    (for [i (- GRID-HALF) GRID-HALF]
      (let [x (+ cx i) z (+ cz i)
            vx (if (= (% x 5) 0) 0.07 0.032) vz (if (= (% z 5) 0) 0.07 0.032)]
        (if (= x 0) (root-line record x 0 z0 x 0 z1 0.02 0.05 0.16) (root-line record x 0 z0 x 0 z1 vx vx vx))
        (if (= z 0) (root-line record x0 0 z x1 0 z 0.16 0.03 0.03) (root-line record x0 0 z x1 0 z vz vz vz))))))

{: draw-grid : draw-root-grid}
