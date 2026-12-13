;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Zonen und
;; Wegfindung (Gitter, Wege, Deckung, Türen, Leitern im Gitter). Engine-Seite: src/engine/api_zones.f90, api_nav.f90;
;; Schichten darüber: scripts/zones.fnl, scripts/npcs.fnl.
(local c (require :engine_c))
(local {: made : height-or-nil} (require :engine_base))

;; Wegpunkte liegen in einem festen Feld; nur ihr Inhalt wechselt mit der Suche.
(local path-points (c.engine_nav_points))
(fn get-path-points []
  "Die Wegpunkte der letzten Suche: je drei Zahlen (x, Höhe des Bodens, z), ohne den Anfang, der letzte ist das Ziel. Gilt bis zur nächsten Suche."
  path-points)

;; Zonen: die Liste, die zones-at füllt, und die Meldungen dieses Schritts (je drei Zahlen: Entity, Zone, 1 betreten
;; oder 0 verlassen), Einträge 0 bis (zone-event-count) - 1.
(local zone-list (c.engine_zone_list))
(local zone-events (c.engine_zone_events))

;; Bodenabfrage beim Aufstellen; der Trefferpuffer ist derselbe wie bei raycast.
(local floor-hit (c.engine_raycast_hit))
(fn floor-under [x y z depth ignore]
  "Höhe des Bodens unter dem Ort, höchstens depth tief (Vorgabe 4): zuerst Wegfindung, sonst Strahl nach unten.
  nil ohne Treffer. ignore ist freiwillig die eigene Entity, etwa beim Aufstellen einer vorhandenen Kapsel."
  (let [limit (or depth 4)
        floor (height-or-nil (c.engine_nav_height x y z))]
    (when (>= limit 0)
      (if (and floor (<= floor y) (>= floor (- y limit))) floor
          (>= (c.engine_raycast x y z 0 -1 0 limit (or ignore -1)) 0) (. floor-hit 2)))))

{: floor-under : zone-list : zone-events
 :zone-event-count c.engine_zone_event_count
 :zone-box (fn [x y z half-x half-y half-z yaw] (c.engine_zone_box x y z half-x half-y half-z (or yaw 0)))
 :zone-sphere c.engine_zone_sphere
 :zone-mesh (fn [path x y z turn-x turn-y turn-z scale-x scale-y scale-z]
              (c.engine_zone_mesh path x y z (or turn-x 0) (or turn-y 0) (or turn-z 0) (or scale-x 1) (or scale-y 1)
                                  (or scale-z 1)))
 :remove-zone c.engine_remove_zone
 :set-zone-position c.engine_zone_set_position
 :zone-contains? c.engine_zone_contains
 :zones-at c.engine_zones_at
 :watch-zones (fn [entity on] (c.engine_zone_watch entity (not= on false)))
 ;; Wegfindung (bequemer über scripts/npcs.fnl).
 :set-nav-character-kind (fn [entity kind]
                           "Meldet die Kapsel für den Radiusvergleich an: kind :npc oder :figure; die Steuerungen tun es selbst."
                           (let [code (if (= kind :npc) 1 (= kind :figure) 2 0)]
                             (c.engine_nav_character_kind entity code)))
 :begin-nav-update c.engine_nav_update_begin
 :end-nav-update c.engine_nav_update_end
 :build-nav c.engine_nav_build
 :start-nav (fn [x z half cell top climb radius headroom watch]
              "Beginnt das Gitter wie build-nav, ohne es schon abzutasten: advance-nav baut es in Portionen, das
              bisherige gilt bis zum Austausch. watch: Kommen oder gehen danach unbewegliche Körper im Bereich, entsteht
              es ab der ersten betroffenen Zeile neu. Liefert die Zellen je Seite."
              (c.engine_nav_start x z half (or cell 0.5) (or top 60) (or climb 0.4) (or radius 0.5) (or headroom 1.8)
                                  (= watch true)))
 :clear-nav (fn [] "Leert die Wegfindung (kein Gitter; nav-version steigt)." (c.engine_nav_start 0 0 0 0 0 0 0 0 false))
 :advance-nav (fn [cells]
                "Rückt das Gitter, das entsteht, um höchstens cells Zellen vor (Vorgabe der Engine: 24576). Liefert 0
                (nichts zu tun), 1 (baut), 2 (eben übernommen nach start-nav: Türen, Leitern, keep anmelden) oder 3
                (eben übernommen; Türen, Leitern und keep des alten gelten weiter)."
                (c.engine_nav_advance (or cells 0)))
 :nav-progress c.engine_nav_progress
 ;; Zellen je Seite des geltenden Gitters, 0 ohne (nav-version zählt auch das Leeren mit).
 :nav-cells c.engine_nav_cells
 :follow-nav (fn [x z rows]
               "Lässt das Gitter mit dem Punkt (x, z) wandern (abgetastet wird mit advance-nav je Schritt). Liefert
               true, solange ein Auftrag läuft."
               (when (not= rows nil)
                 (error (.. "follow-nav nimmt seit dem Bau in Portionen nur x und z; das Budget kommt aus"
                            " (engine.advance-nav [Zellen]) je Schritt") 2))
               (= (c.engine_nav_follow x z) 1))
 :nav-version c.engine_nav_version
 :find-path (fn [from-x from-y from-z to-x to-y to-z door-cost]
              "Sucht den kürzesten Weg zwischen zwei Orten und liefert die Zahl seiner Wegpunkte. Bei 0 gibt es
              keinen Weg. Gibt der Puffer nur einen Teilweg aus, meldet path-held? die nötige Folgesuche.
              Mit door-cost geht er auch durch geschlossene Türen, jede um so viel Weg teurer."
              (if door-cost
                  (c.engine_nav_path_doors from-x from-y from-z to-x to-y to-z door-cost)
                  (c.engine_nav_path from-x from-y from-z to-x to-y to-z)))
 :path-door (fn [point] (let [door (c.engine_nav_path_door point)] (when (> door 0) door)))
 :nav-visible? c.engine_nav_visible
 :find-cover c.engine_nav_cover
 :nav-door (fn [min-x min-y min-z max-x max-y max-z]
             (let [door (c.engine_nav_door min-x min-y min-z max-x max-y max-z)] (when (> door 0) door)))
 :set-nav-door-open c.engine_nav_door_set_open
 :nav-door-open? c.engine_nav_door_open
 ;; Verschlossen: zu, nicht zu öffnen, und kein Weg führt hindurch, auch nicht für Figuren, die Türen öffnen.
 :set-nav-door-locked c.engine_nav_door_set_locked
 :nav-door-locked? c.engine_nav_door_locked
 :nav-ladder (fn [bottom-x bottom-y bottom-z top-x top-y top-z]
               (made (c.engine_nav_ladder bottom-x bottom-y bottom-z top-x top-y top-z)))
 :remove-nav-ladder c.engine_nav_ladder_remove
 :path-points get-path-points
 :nav-height (fn [x y z] (height-or-nil (c.engine_nav_height x y z)))
 :nav-closest-point (fn [x y z reach]
                     "Der nächste Punkt auf begehbarem Boden zu (x, y, z), höchstens reach Meter entfernt (Vorgabe 4):
                     x, Höhe des Bodens, z; nil, wenn es keinen gibt."
                     (let [found (c.engine_nav_closest_point x y z (or reach 4))]
                       (when (= (. found 0) 1) (values (. found 1) (. found 2) (. found 3)))))
 :keep-nav c.engine_nav_keep
 :path-held? c.engine_nav_path_held}
