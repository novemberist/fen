;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Entities, ihre
;; Lage in den Arrays der Engine, Berührungen. Engine-Seite: src/engine/api_entities.f90.
;;
;; Eine Entity ist für Skripte eine Kennung: eine Zahl, die gilt, solange es die Entity gibt. Wird die Entity
;; entfernt, erkennt jede Funktion ihre Kennung als ungültig, auch wenn ihr Platz längst neu vergeben ist. Die
;; Arrays der Engine sind nach Plätzen geordnet; (slot entity) liefert den Platz zu einer Kennung oder nil, wenn
;; es die Entity nicht mehr gibt. Alle Funktionen hier tun bei einer ungültigen Kennung nichts. Modelle blicken in
;; ihrer Ausgangslage entlang +z; Winkel sind im Bogenmaß.
;; Alles hier darf jeden Frame aufgerufen werden: Es entstehen keine Tabellen und keine Closures.
(local c (require :engine_c))
(local {: slot : layer-mask : layer-list} (require :engine_base))

;; Zeiger auf die Arrays der Engine. Index ist der Platz der Entity, also (slot entity), nicht die Kennung selbst.
;; Skripte dürfen sie direkt lesen und schreiben, etwa in Schleifen über sehr viele Entities. Die Zeiger wechseln
;; ihren Speicher nie; andere Teile (engine_view.fnl, engine_bodies.fnl) halten dieselben Adressen unter eigenen
;; lokalen Namen, damit kein Zugriff je Schritt über eine Tabelle geht.
(local position-x (c.engine_entity_array 0))
(local position-y (c.engine_entity_array 1))
(local position-z (c.engine_entity_array 2))
(local rotation-x (c.engine_entity_array 3))
(local rotation-y (c.engine_entity_array 4))
(local rotation-z (c.engine_entity_array 5))
(local scale (c.engine_entity_array 6))
(local radius (c.engine_entity_array 7))
(local stretch-x (c.engine_entity_array 8))
(local stretch-y (c.engine_entity_array 9))
(local stretch-z (c.engine_entity_array 10))

;; Paare von Entities, deren Kugeln sich zu Beginn dieses Frames überlappen: Einträge 0 bis (contact-count) - 1.
(local contact-a (c.engine_contact_array 0))
(local contact-b (c.engine_contact_array 1))

(fn spawn [model-path]
  "Erzeugt eine Entity mit dem Modell aus der OBJ-Datei im Ursprung und liefert ihre Nummer."
  (c.engine_spawn model-path))

(fn set-position [entity x y z]
  "Setzt den Ort einer Entity in Weltkoordinaten. Ohne Wirkung, wenn es die Entity nicht mehr gibt."
  (let [place (slot entity)]
    (when place
      (tset position-x place x)
      (tset position-y place y)
      (tset position-z place z))))

(fn set-scale [entity factor]
  "Setzt die gleichmäßige Skalierung einer Entity, ein Faktor für alle Achsen."
  (let [place (slot entity)]
    (when place (tset scale place factor))))

(fn set-rotation [entity x y z]
  "Drehwinkel im Bogenmaß. Bei geführten Plattformen zählt eine Gieränderung bis einschließlich 0,5 rad je Schritt beim Absprung als Drehung. Für kleinere Winkelsprünge fehlt eine eigene Kennzeichnung."
  (let [place (slot entity)]
    (when place
      (tset rotation-x place x)
      (tset rotation-y place y)
      (tset rotation-z place z))))

(fn set-stretch [entity x y z]
  "Streckt die Entity je Achse, zusätzlich zur Skalierung; für Wände und Platten aus einem Würfel."
  (let [place (slot entity)]
    (when place
      (tset stretch-x place x)
      (tset stretch-y place y)
      (tset stretch-z place z))))

(fn set-radius [entity size]
  "Kugelradius für die Kollisionsprüfung (vor der Skalierung); 0 nimmt die Entity davon aus."
  (let [place (slot entity)]
    (when place (tset radius place size))))

(fn each-contact [callback]
  "Ruft callback mit den beiden Entities jedes Paars auf, das sich in diesem Frame berührt. callback sollte eine
  vorab angelegte Funktion sein, damit pro Frame keine neue entsteht."
  (for [i 0 (- (c.engine_contact_count) 1)]
    (callback (. contact-a i) (. contact-b i))))

(fn turn [entity angle]
  "Dreht um die Hochachse; positive Winkel drehen von oben gesehen gegen den Uhrzeigersinn."
  (let [place (slot entity)]
    (when place (tset rotation-y place (+ (. rotation-y place) angle)))))

(fn pitch [entity angle]
  "Neigt um die Querachse."
  (let [place (slot entity)]
    (when place (tset rotation-x place (+ (. rotation-x place) angle)))))

(fn move-forward [entity distance]
  "Bewegt in Blickrichtung der Entity (bestimmt durch die Drehung um die Hochachse)."
  (let [place (slot entity)]
    (when place
      (let [heading (. rotation-y place)]
        (tset position-x place (+ (. position-x place) (* distance (math.sin heading))))
        (tset position-z place (+ (. position-z place) (* distance (math.cos heading))))))))

(fn move-up [entity distance]
  "Bewegt die Entity um distance nach oben, negative Werte nach unten."
  (let [place (slot entity)]
    (when place (tset position-y place (+ (. position-y place) distance)))))

(fn distance [a b]
  "Abstand zwischen zwei Entities; nil, wenn es eine der beiden nicht mehr gibt."
  (let [from (slot a)
        to (slot b)]
    (when (and from to)
      (let [dx (- (. position-x from) (. position-x to))
            dy (- (. position-y from) (. position-y to))
            dz (- (. position-z from) (. position-z to))]
        (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))))

(fn ground-distance [a b]
  "Abstand zwischen zwei Entities ohne die Höhe, also auf dem Boden gemessen; nil, wenn es eine nicht mehr gibt."
  (let [from (slot a)
        to (slot b)]
    (when (and from to)
      (let [dx (- (. position-x from) (. position-x to))
            dz (- (. position-z from) (. position-z to))]
        (math.sqrt (+ (* dx dx) (* dz dz)))))))

(fn entity-drawn-age [entity]
  "Zeit in Sekunden seit dem letzten Bild, in dem die Entity nach dem Abschneiden gezeichnet wurde (Zeit der
  Spiellogik, feste Schritte); nil, solange sie seit ihrem Erscheinen in keinem Bild war oder es sie nicht mehr gibt."
  (when entity
    (let [age (c.engine_entity_drawn_age entity)]
      (when (>= age 0) age))))

(fn set-billboard [entity mode]
  "Lässt die Entity sich im Bild immer der Kamera zudrehen (flache Bäume, Büsche, Lichtschein): mode :upright dreht
  nur um die Hochachse, :full ganz zum Auge, :view parallel zur Bildebene (Quer- und Hochachse der Kamera, auch
  seitlich im Bild und bei geneigter Kamera); nil oder false stellt es ab. Die Vorderseite des Modells ist +z."
  (c.engine_set_billboard entity (if (= mode :upright) 1 (= mode :full) 2 (= mode :view) 3 (= mode true) 1 0)))

{: spawn
 :despawn c.engine_despawn
 :alive? c.engine_is_alive
 :set-occluder (fn [entity kind]
   "Markiert einen blickdichten Modellrahmen: :self gezeichnet ohne Ausblendband, :proxy auch unsichtbar, false aus."
   (var code 0)
   (if (= kind :self) (set code 1) (= kind :proxy) (set code 2))
   (c.engine_set_occluder entity code))
 :occluder? c.engine_occluder
 :set-occlusion-culling (fn [on] (c.engine_set_occlusion_culling (not= on false)))
 :occlusion-culling? c.engine_occlusion_culling
 :set-visible c.engine_set_visible
 :set-model c.engine_entity_set_model
 :entity-count c.engine_entity_count
 :entity-drawn-age entity-drawn-age
 :entity-capacity c.engine_entity_capacity
 : slot
 : set-position
 : set-scale
 : set-radius
 : set-rotation
 : set-stretch
 : position-x : position-y : position-z
 : rotation-x : rotation-y : rotation-z
 : scale
 : radius
 : stretch-x : stretch-y : stretch-z
 : turn
 : pitch
 : move-forward
 : move-up
 : distance
 : ground-distance
 :attach c.engine_attach
 :detach c.engine_detach
 ;; Die Entity folgt der Kamera, mit Lage und Drehung (Bogenmaß) im Raum der Kamera (x rechts, y oben, Blick -z).
 :attach-camera (fn [entity x y z turn-x turn-y turn-z]
                  (c.engine_attach_camera entity (or x 0) (or y 0) (or z 0) (or turn-x 0) (or turn-y 0) (or turn-z 0)))
 : each-contact
 : contact-a : contact-b
 :contact-count c.engine_contact_count
 : set-billboard
 :set-shadow-cast (fn [entity on] (c.engine_set_shadow_cast entity (not= on false)))
 :set-shadow-receive (fn [entity on] (c.engine_set_shadow_receive entity (not= on false)))
 ;; Lichtebenen der Entity als Folge von Ebenen 1 bis 8; nil stellt die Vorgabe [1] wieder her.
 :set-entity-light-layers (fn [entity layers]
                            (when entity
                              (c.engine_set_entity_light_layers
                                entity (if (= layers nil) 1 (layer-mask layers "set-entity-light-layers")))))
 :entity-light-layers (fn [entity] (when entity (layer-list (c.engine_entity_light_layers entity))))
 ;; POV-Modell vor der Welttiefe (Erste-Person-Hände); eigener Durchgang nach der Szene, nur im Spielbild.
 :set-view-model (fn [entity on] (c.engine_set_view_model entity (not= on false)))
 :view-model c.engine_view_model
 ;; Himmelsmodell vor der Szene, nur der Drehung der Kamera folgend (true, false oder nil ohne Entity).
 :set-sky-model (fn [entity on] (c.engine_set_sky_model entity (not= on false)))
 :sky-model (fn [entity]
              "Ob die Entity als Himmelsmodell gezeichnet wird; nil, wenn es sie nicht mehr gibt."
              (let [on (c.engine_sky_model entity)] (when (>= on 0) (= on 1))))}
