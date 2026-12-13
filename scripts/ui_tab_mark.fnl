;; Gestaltungssystem: die Akzentlinie des gewählten Reiters. Ein Reiterstil für Dokumentreiter, die Reiter des unteren
;; Bereichs und die Register in Fenstern: Ruhe flach auf dem Band in gedämpfter Schrift, Hover hellt nur die Fläche auf,
;; gewählt trägt die Fläche des Inhalts und oben eine Linie von `:tab-mark-height` dp (2) im Akzent (Rolle `:tab-mark`),
;; wie Godot und VS Code.
;;
;; Die Linie ist ein eigener Kasten (die Stileigenschaften zeichnen keine einseitige farbige Kante). `create` legt ihn
;; unter einem Elternteil an, `place` setzt ihn über einen Reiter; ohne Maß (0, die Adwaita-Themen) und ohne Rolle
;; entsteht nichts, jedes Bild dort bleibt gleich.
(local engine (require :engine))
(local metrics (require :ui_metrics))

(fn height []
  (let [(ok value) (pcall metrics.get :tab-mark-height)]
    (if (and ok value) value 0)))

(fn create [parent]
  "Kasten der Akzentlinie unter parent (verborgen, ohne Treffer); nil, wenn das Thema keine Linie vorsieht."
  (let [role (and (> (height) 0) (engine.style-role "tab-mark"))]
    (when role
      (let [id (engine.element :box parent)]
        (when id
          (engine.set-element-style id role)
          (engine.set-element-pointer id {:ignore true})
          (engine.set-element-hidden id true)
          id)))))

(fn place [mark x y w]
  "Setzt die Linie oben über den Reiter (x y Breite); x nil verbirgt sie."
  (when (and mark (engine.element? mark))
    (if x
        (do (engine.set-element-rect mark x y (math.max 1 w) (height))
            (engine.set-element-hidden mark false))
        (engine.set-element-hidden mark true))))

{: create : place : height}
