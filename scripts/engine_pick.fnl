;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen): Strahl aus dem Zeiger, Auswahl in der Szene
;; und Hervorheben der Auswahl. Engine-Seite src/engine/api_pick.f90.
;; Die Ergebnisse liegen in Puffern mit fester Adresse: keine Tabelle und kein neues Zeigerobjekt je Abfrage.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))
(local {: made} (require :engine_base))

(local read-ray (fixed-result :view_ray "void (*)(float, float, int)" c.engine_view_ray))
(local read-hits (fixed-result :pick_hits "void (*)(void)" c.engine_pick_hits))
(local read-entities (fixed-result :pick_entities "void (*)(void)" c.engine_pick_entities))
(local read-parts (fixed-result :pick_parts "void (*)(void)" c.engine_pick_parts))
(local read-kinds (fixed-result :pick_kinds "void (*)(void)" c.engine_pick_kinds))

;; 0 nimmt das aktive viewport-Rechteck, sonst das ganze Fenster; 1 immer das Fenster.
(local spaces {:viewport 0 :window 1})

;; Zahl der Treffer der letzten Abfrage: Die Leser greifen nur auf 1 bis zu dieser Zahl
;; zu, sonst läsen sie vor den Puffer (i = 0) oder alte Treffer dahinter. `ray-count` gilt für die Einzelheiten eines
;; Strahls (pick-hit, -part, -kind; eine Rechteckauswahl schreibt sie nicht und setzt sie auf 0),
;; `entity-count` für pick-entity (Strahl oder Rechteck).
(local counts {:ray 0 :entity 0})

(fn within? [i count]
  (and (= (type i) :number) (= i (math.floor i)) (>= i 1) (<= i count)))

(fn space-code [space]
  (or (. spaces space) 0))

(fn view-ray [x y space]
  "Strahl aus einem Punkt der Zeichenfläche (wie mouse-values: 720 hoch, y nach unten) durch die Kamera: Standort
  x, y, z, Richtung x, y, z (Länge 1) und ob der Punkt im Rechteck der Kamera lag. space :viewport (Vorgabe; das
  aktive Rechteck, sonst das Fenster) oder :window (immer das ganze Fenster). Ohne viewport-Rechteck ist beides
  dasselbe. Der Stand des Schritts, nicht die fürs Bild gemischte Kamera."
  (let [ray (read-ray x y (space-code space))]
    (values (. ray 0) (. ray 1) (. ray 2) (. ray 3) (. ray 4) (. ray 5) (= (. ray 6) 1))))

(fn count-ray [count]
  (set counts.ray count)
  (set counts.entity count)
  count)

(fn scene-pick [ox oy oz dx dy dz max-distance ignore]
  "Abfrage gegen die Szene entlang eines Strahls: feste Körper, Entities ohne Körper (Hüllquader, dann die Dreiecke
  ihres Modells). Liefert die Zahl der Treffer (höchstens (max-pick-hits)), nach Entfernung geordnet, bei gleicher
  Entfernung nach Platz. Die Treffer liest (pick-hit i), (pick-part i) und (pick-kind i); max-distance ist die Reichweite in Metern (Vorgabe 1000), ignore
  eine Entity, die nicht zählt."
  (count-ray (c.engine_scene_pick ox oy oz dx dy dz (or max-distance 1000) (or ignore -1))))

(fn pick [x y max-distance ignore space]
  "Wie view-ray und scene-pick zusammen: der Strahl aus dem Punkt der Zeichenfläche (space wie bei view-ray) und die
  Zahl der Treffer. Danach lesen (pick-hit i) und Verwandte die Liste."
  (count-ray (c.engine_scene_pick_at x y (space-code space) (or max-distance 1000) (or ignore -1))))

(fn pick-box [x0 y0 x1 y1 space]
  "Rechteckauswahl in Einheiten der Zeichenfläche (720 hoch, y nach unten): die Zahl der sichtbaren Entities, deren
  Hüllquader im Bild das Rechteck schneidet (höchstens 1024). Ihre Kennungen liest (pick-entity i) oder roh
  (pick-entities); space wie bei view-ray."
  (let [count (c.engine_pick_box x0 y0 x1 y1 (space-code space))]
    (set counts.ray 0)
    (set counts.entity count)
    count))

(fn pick-entity [i]
  "Die Kennung des i-ten Treffers der letzten Abfrage (i ab 1), oder nil (auch außerhalb 1 bis Trefferzahl)."
  (when (within? i counts.entity)
    (let [entities (read-entities)
          handle (. entities (- i 1))]
      (made handle))))

(fn pick-hit [i]
  "Der i-te Treffer (i ab 1) des letzten scene-pick als Werte, ohne eine Tabelle anzulegen: entity distance x y z
  nx ny nz part kind. Die Normale zeigt dem Strahl entgegen; part ist die Teilnummer des Modelldreiecks (0:
  keine), kind 1 fester Körper, 2 Modell.
  Außerhalb 1 bis Trefferzahl des letzten Strahls: nil."
  (when (within? i counts.ray)
   (let [entities (read-entities)
        hits (read-hits)
        parts (read-parts)
        kinds (read-kinds)
        at (* 7 (- i 1))
        index (- i 1)
        handle (. entities index)
        entity (if (>= handle 0) handle nil)]
    (values entity (. hits at) (. hits (+ at 1)) (. hits (+ at 2)) (. hits (+ at 3)) (. hits (+ at 4))
            (. hits (+ at 5)) (. hits (+ at 6)) (. parts index) (. kinds index)))))

(fn pick-part [i]
  "Die Teilnummer des i-ten Treffers des letzten scene-pick (0: kein Modelldreieck)."
  (when (within? i counts.ray) (. (read-parts) (- i 1))))

(fn pick-kind [i]
  "Die Art des i-ten Treffers des letzten scene-pick: 1 fester Körper, 2 Modell."
  (when (within? i counts.ray) (. (read-kinds) (- i 1))))

(fn set-entity-highlight [entity value]
  "Markiert die Entity für das Hervorheben im Bild: 0 nimmt die Markierung zurück, 1 bis 8 sind die Farben der
  Auswahl. Der Umriss zeichnet über der Szene und unter den Fenstern der Oberfläche: die Silhouette eines starren
  Modells, sonst sein Hüllquader (bewegte Modelle, große Netze)."
  (c.engine_set_entity_highlight entity (or value 0)))

(fn entity-highlight [entity]
  "Die Markierung der Entity (0: keine)."
  (c.engine_entity_highlight entity))

{:view-ray view-ray
 :scene-pick scene-pick
 :pick pick
 :pick-box pick-box
 :pick-entity pick-entity
 :pick-hit pick-hit
 :pick-part pick-part
 :pick-kind pick-kind
 :pick-entities read-entities
 :pick-hits read-hits
 :pick-parts read-parts
 :pick-kinds read-kinds
 :max-pick-hits c.engine_pick_capacity
 :pick-capacity c.engine_pick_capacity
 :set-entity-highlight set-entity-highlight
 :entity-highlight entity-highlight}
