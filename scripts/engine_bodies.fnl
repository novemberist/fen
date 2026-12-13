;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): feste Körper,
;; Strahlen, Gelenke, Glieder der Gliederpuppen, Leitern, Fahrzeuge. Engine-Seite: src/engine/api_physics.f90,
;; api_puppets.f90, api_vehicles.f90.
(local c (require :engine_c))
(local ffi (require :ffi))
(local fixed-result (require :engine_buffers))
;; -2 heißt in der Engine „die zuletzt gesetzte Ausschlussliste“ (set-query-exclusions); Kennungen sind nie negativ.
(local listed -2)
;; Native Ergebnisfelder mit fester Adresse, ohne neue Zeigerobjekte je Abfrage.
(local read-body-half (fixed-result :body_half "void (*)(int)" c.engine_body_half))
(local read-body-offset (fixed-result :body_offset "void (*)(int)" c.engine_body_offset))
(local read-body-center (fixed-result :body_center "void (*)(int)" c.engine_body_center))
(local read-body-orientation (fixed-result :body_orientation "void (*)(int)" c.engine_body_orientation))
(local read-vehicle-wheel (fixed-result :vehicle_wheel "void (*)(int, int)" c.engine_vehicle_wheel))
(local read-vehicle-state (fixed-result :vehicle_state "void (*)(int)" c.engine_vehicle_state))
(local read-node-box (fixed-result :node_box "void (*)(int, const char *)" c.engine_node_box))
(local {: slot : made} (require :engine_base))

;; Zeiger auf Arrays der Engine, Index ist der Platz der Entity: die Geschwindigkeiten der Körper und, für body-half,
;; die Skalierung (dieselbe Adresse wie scale in engine_entities.fnl, hier unter eigenem lokalen Namen).
(local scale (c.engine_entity_array 6))
(local velocity-x (c.engine_body_array 0))
(local velocity-y (c.engine_body_array 1))
(local velocity-z (c.engine_body_array 2))
(local ray-hit (c.engine_raycast_hit))
(local all-ray-hits (c.engine_raycast_all_hits))
(local all-ray-entities (c.engine_raycast_all_entities))
;; Zahl der Treffer des letzten raycast-all: all-ray-hit liest nur 1 bis zu ihr (sonst vor den Puffer bei i = 0 oder
;; alte Treffer dahinter).
(local all-ray-count {:n 0})

(fn set-body-impacts [entity minimum]
  "Schaltet Aufprallmeldungen für den frei drehenden Körper ein (Mindesttempo in m/s); false oder nil schaltet aus."
  (var threshold -1)
  (when (and minimum (not= minimum false)) (set threshold minimum))
  (c.engine_body_set_impacts entity threshold))

(fn impact [index]
  "Meldung index ab 1 als Werte ohne Tabelle: body other speed x y z nx ny nz surface part; ungültig nil.
  Die Normale zeigt vom Getroffenen zum Körper, part ist die Dreiecknummer ab 1, sonst 0."
  (when (and (>= index 1) (<= index (c.engine_impact_count)))
    (let [at (- index 1)
          body (c.engine_impact_field at 0)
          other (c.engine_impact_field at 1)
          surface (c.engine_impact_field at 2)
          part (c.engine_impact_field at 3)
          hit (c.engine_impact_values at)]
      (values body other (. hit 0) (. hit 1) (. hit 2) (. hit 3) (. hit 4) (. hit 5) (. hit 6) surface part))))

(fn each-impact [callback]
  "Ruft eine vorab angelegte Funktion mit den Werten jeder Aufprallmeldung des letzten Schritts auf (wie impact).
  Kein Verbrauch: mehrmaliges Lesen liefert dieselbe Liste; clear-world im Rückruf beendet das Lesen."
  (let [count (c.engine_impact_count)]
    (for [index 1 count]
      (when (<= index (c.engine_impact_count)) (callback (impact index))))))

;; Feste Körper: Sie durchdringen einander nicht. Bewegliche fallen und werden geschoben; ein Skript steuert sie über
;; ihre Geschwindigkeit, nicht über den Ort.
(fn body-sphere [entity size dynamic?]
  "Macht die Entity zu einem festen Körper in Kugelform. dynamic? ohne Angabe: beweglich; false: unbeweglich."
  (c.engine_body_set_sphere entity size (not= dynamic? false)))

(fn body-box [entity half-x half-y half-z dynamic?]
  "Fester Körper als Quader mit halben Kantenlängen. dynamic? ohne Angabe: unbeweglich (Boden, Wand); true: beweglich."
  (c.engine_body_set_box entity half-x half-y half-z (= dynamic? true)))

(fn body-capsule [entity radius height dynamic?]
  "Fester Körper als aufrechte Kapsel; height ist die ganze Höhe. dynamic? ohne Angabe: beweglich."
  (c.engine_body_set_capsule entity radius height (not= dynamic? false)))

(fn joint-ball [entity other x y z]
  "Kugelgelenk am Punkt x, y, z der Welt zwischen den Körpern zweier Entities (other nil: mit der Welt)."
  (let [joint (c.engine_joint_ball entity (if (= (type other) :table) other.entity (or other -1)) x y z)]
    (when (>= joint 0) joint)))

(fn joint-hinge [entity other x y z axis-x axis-y axis-z]
  "Scharnier am Punkt x, y, z um die Achse axis (other nil: mit der Welt)."
  (let [joint (c.engine_joint_hinge entity (if (= (type other) :table) other.entity (or other -1))
                                    x y z axis-x axis-y axis-z)]
    (when (>= joint 0) joint)))

(fn joint-cone [entity other x y z axis-x axis-y axis-z swing twist]
  "Kegelgelenk am Punkt x, y, z: Die Achse axis der Entity schwenkt höchstens swing Grad von ihrer Richtung beim
Anlegen weg, und die Entity dreht sich um sie höchstens twist Grad nach beiden Seiten (other nil: mit der Welt;
swing oder twist nil: ohne diese Grenze)."
  (let [joint (c.engine_joint_cone entity (if (= (type other) :table) other.entity (or other -1))
                                   x y z axis-x axis-y axis-z (or swing 180) (or twist -1))]
    (when (>= joint 0) joint)))

(fn set-joint-cone [joint swing twist tilt-x tilt-z]
  "Grenzen eines Kegelgelenks in Grad (nil: ohne diese Grenze); tilt-x und tilt-z kippen die Kegelachse im Raum der
anderen Entity um deren x- und z-Achse."
  (c.engine_joint_set_cone joint (or swing 180) (or twist -1) (or tilt-x 0) (or tilt-z 0)))

;; Gliederpuppen: Glieder an Knoten einer Figur und die Gelenke zwischen ihnen. Die Schicht darüber ist puppets.fnl.
(local limb-shapes {:capsule 0 :box 1})
(local joint-kinds {:ball 1 :hinge 2 :cone 3})

(fn limb [figure node shape mass]
  "Legt am Knoten node im Gerüst von figure ein Glied an: eine unsichtbare Entity mit einem frei drehenden Körper in
  den Maßen des Quaders am Knoten (node-box; shape :capsule, die Vorgabe, oder :box) und der Masse mass (Vorgabe 1),
  mit dem Schwung aus dem Bewegungsablauf. Der Knoten folgt danach dem Glied. Liefert die Entity des Glieds oder nil."
  (let [entity (c.engine_limb figure node (or (. limb-shapes (or shape :capsule)) 0) (or mass 1))]
    (when (>= entity 0) entity)))

(fn node-box [figure node]
  "Der Quader am Knoten node im Raum des Knotens (um die starren Teile, die an ihm hängen; Maße eines Glieds):
  untere Ecke x y z, obere Ecke x y z; nil, wenn es ihn nicht gibt."
  (let [box (read-node-box figure node)]
    (when (> (. box 6) 0)
      (values (. box 0) (. box 1) (. box 2) (. box 3) (. box 4) (. box 5)))))

(local hinge-values (c.engine_hinge_values))

(fn hinge-from-clips [figure node parent reference x y z]
  "Misst Achse und Anschläge aus den Abläufen; fünf Werte xyz/low/high (Grad), nil ohne messbare Drehung.
  reference: Ablaufnummer, sonst Ruhelage. xyz: feste Achse, sonst Hauptachse bestimmen. Nur beim Einrichten."
  (when (c.engine_hinge_from_clips figure node parent (or reference 0) (or x 0) (or y 0) (or z 0))
    (values (. hinge-values 0) (. hinge-values 1) (. hinge-values 2) (. hinge-values 3) (. hinge-values 4))))

(fn limb-joint [figure node parent kind axis-x axis-y axis-z reference]
  "Gelenk zwischen den Gliedern an den Knoten node und parent von figure, am Ursprung von node: kind :ball, :hinge
  oder :cone (Vorgabe); axis im Raum des Knotens node (Scharnier: Drehachse; Kegelgelenk: Richtung des Glieds;
  Vorgabe 0 1 0). Die Grenzen (set-joint-limits, set-joint-cone) gelten gegenüber der Ruhelage des Gerüsts, mit
  reference (Nummer eines Bewegungsablaufs) gegenüber dessen Anfang. Liefert die Nummer des Gelenks oder nil."
  (let [joint (c.engine_limb_joint figure node parent (or (. joint-kinds (or kind :cone)) 3)
                                   (or axis-x 0) (or axis-y 1) (or axis-z 0) (or reference 0))]
    (when (>= joint 0) joint)))

(fn body-mesh [entity]
  "Unbeweglicher Körper aus den Dreiecken des Modells, so wie die Entity gerade steht. Liefert, ob es gelang."
  (c.engine_body_set_mesh entity))

(fn body-guided-mesh [entity]
  "Geführter Körper aus den Dreiecken des Modells: beweglich ohne Masse, geht mit Ort, jeder Drehung (auch Nicken
  und Rollen) und Größe der Entity mit; Figuren und Strahlen sehen dieselben Dreiecke. Liefert, ob es gelang."
  (c.engine_body_set_guided_mesh entity))

(fn set-character [entity step-height max-slope narrow-steps]
  "Macht den Körper zur Spielfigur. Vorgaben: Stufen bis 0,35, begehbar bis 45 Grad. narrow-steps: true erlaubt
  Trittflächen schmaler als die Kapsel, false nimmt das zurück, nil lässt die Wahl, wie sie ist."
  (c.engine_body_set_character entity (or step-height 0.35) (or max-slope 45))
  (when (not= narrow-steps nil)
    (c.engine_body_set_narrow_steps entity narrow-steps)))

(fn set-velocity [entity x y z]
  "Setzt die Geschwindigkeit des Körpers einer Entity je Achse. Ohne Wirkung, wenn es die Entity nicht mehr gibt."
  (let [place (slot entity)]
    (when place
      (tset velocity-x place x)
      (tset velocity-y place y)
      (tset velocity-z place z))))

(fn ignore-value [ignore]
  "Der Zahlenwert für die Engine: :listed meint die Ausschlussliste, sonst die Entity oder -1."
  (if (= ignore :listed) listed (or ignore -1)))

(fn set-query-exclusions [handles]
  "Ausschlussliste für Anfragen mit ignore :listed: bis 64 Entitykennungen; nil oder eine leere Folge hebt sie auf.
  Die Liste gilt bis zur nächsten Angabe, einmal je Anfragegruppe; erst die Anfrage löst sie auf, vergangene
  Kennungen schließen nichts aus. Ausgeschlossen sind alle Körper und Zonen dieser Entities, vor dem Formschnitt,
  vor der Wahl des nächsten Treffers und vor der Begrenzung der gespeicherten Treffer."
  (let [count (if handles (math.min (length handles) 64) 0)]
    (if (= count 0)
        (c.engine_query_exclusions_set 0 nil)
        (let [packed (ffi.new "int[?]" count)]
          (each [i handle (ipairs handles)]
            (when (<= i count) (tset packed (- i 1) (or handle -1))))
          (c.engine_query_exclusions_set count (ffi.cast "unsigned char *" packed))))))

(fn raycast [x y z dx dy dz max-distance ignore]
  "Nächster fester Körper entlang des Strahls: liefert seine Entity oder nil. Einzelheiten des Treffers stehen danach
  in ray-hit: [0] Entfernung, [1..3] Punkt, [4..6] Normale, [7] Untergrund der Fläche (sonst des Körpers). (ray-part) nennt den Modellteil, sonst 0. ignore ist eine Entity, die
  nicht zählt, oder :listed für die Ausschlussliste (set-query-exclusions)."
  (let [entity (c.engine_raycast x y z dx dy dz max-distance (ignore-value ignore))]
    (when (>= entity 0) entity)))

(fn raycast-body [entity x y z dx dy dz max-distance]
  "Prüft nur den Körper dieser Entity: 1 Treffer, 0 kein Treffer, -1 kein Körper (auch eine vergangene Kennung).
  Der Treffer steht danach in ray-hit wie bei raycast ([0] Entfernung, [1..3] Punkt, [4..6] Normale,
  [7] Untergrund); der Weganteil ist die Entfernung durch die Länge der Richtung. Dieselben Formen wie raycast,
  auch Netz und gedrehter Körper, mit dem Stand des Schritts; beginnt der Strahl in einer Kugel, Kapsel oder einem
  Quader, gibt es keinen Treffer, und ein Treffer genau an der Endgrenze zählt."
  (c.engine_raycast_body entity x y z dx dy dz max-distance))

(fn raycast-all [x y z dx dy dz max-distance ignore]
  "Alle Treffer entlang des Strahls in der Reihenfolge der Entfernung, für Durchschlag: liefert ihre Zahl (höchstens
  (max-ray-hits), darüber bleiben die nächsten). Je fester Körper ein Treffer am Eintritt mit der Dicke bis zum
  Austritt. Die Treffer liest (all-ray-hit i) oder, wer es roh will, die Felder: all-ray-entities [i] die Entity und
  all-ray-hits ab [10 i]: [0] Entfernung, [1..3] Punkt, [4..6] Normale (dem Strahl entgegen), [7] 1 für eine von
  innen getroffene Fläche, [8] Untergrund, [9] Dicke (-1: nicht bestimmbar); i ab 0.
  (all-ray-part i) nennt den Modellteil des i-ten Treffers (ab 1), sonst 0.
  ignore ist eine Entity, die nicht zählt, oder :listed für die Ausschlussliste."
  (let [count (c.engine_raycast_all x y z dx dy dz max-distance (ignore-value ignore))]
    (set all-ray-count.n count)
    count))

(fn all-ray-hit [i]
  "Der i-te Treffer (ab 1) des letzten raycast-all als Werte, ohne eine Tabelle anzulegen: entity distance x y z
  nx ny nz back? surface thickness. back? ist wahr für eine von innen getroffene Fläche (der Strahl beginnt
  im Körper, oder ein Dreieck eines Netzes von hinten ohne Eintritt davor); thickness ist dann nil, ebenso bei
  einzelnen Flächen und offenen Netzen. Außerhalb 1 bis Trefferzahl: nil."
  (when (and (= (type i) :number) (= i (math.floor i)) (>= i 1) (<= i all-ray-count.n))
   (let [at (* 10 (- i 1))
        depth (. all-ray-hits (+ at 9))
        thickness (if (>= depth 0) depth nil)]
    (values (. all-ray-entities (- i 1)) (. all-ray-hits at) (. all-ray-hits (+ at 1)) (. all-ray-hits (+ at 2))
            (. all-ray-hits (+ at 3)) (. all-ray-hits (+ at 4)) (. all-ray-hits (+ at 5)) (. all-ray-hits (+ at 6))
            (= (. all-ray-hits (+ at 7)) 1) (. all-ray-hits (+ at 8)) thickness))))

{: set-body-impacts : impact : each-impact
 :impact-count c.engine_impact_count
 :max-impacts c.engine_impact_capacity
 :impact-dropped c.engine_impact_dropped
 :capsule-clear-hit (fn []
                      "Letztes Hindernis als Werte: Entity, Eindringtiefe, Normale x/y/z, Dreieck; -1 ohne Hindernis."
                      (let [hit (c.engine_capsule_clear_hit)]
                        (values (c.engine_capsule_clear_body) (. hit 0) (. hit 1) (. hit 2) (. hit 3) (. hit 4))))
 :capsule-clear? (fn [x y z radius height ignore group]
                    "Ob die aufrechte Kapsel am Ort frei ist (y: Mitte); ignore: eigene Entity, group: eigene Gliedergruppe."
                    (c.engine_capsule_clear x y z radius height (or ignore -1) (or group 0)))
 : body-sphere
 : body-box
 : body-capsule
 : body-mesh
 : body-guided-mesh
 : set-character
 : set-velocity
 : velocity-x : velocity-y : velocity-z
 : raycast
 : raycast-body
 : set-query-exclusions
 :ray-part c.engine_raycast_part
 :all-ray-part (fn [i] (c.engine_raycast_all_part (- i 1)))
 :ground-part c.engine_body_ground_part
 :ground-body (fn [entity] (made (c.engine_body_ground_body entity)))
 : ray-hit
 : raycast-all
 : all-ray-hit
 : all-ray-hits
 : all-ray-entities
 :max-ray-hits c.engine_raycast_all_capacity
 :remove-body c.engine_body_remove
 :set-mass c.engine_body_set_mass
 :set-body-material c.engine_body_set_material
 ;; :geometric (Vorgabe, auch nil), :average oder :multiply; die höhere Regel eines Paars gilt.
 :set-body-friction-combine (fn [entity rule]
                              (c.engine_body_set_friction_combine
                                entity
                                (if (or (= rule nil) (= rule :geometric)) 0
                                    (= rule :average) 1
                                    (= rule :multiply) 2
                                    (error (.. "set-body-friction-combine: unbekannte Regel " (tostring rule))))))
 :set-gravity-scale c.engine_body_set_gravity_scale
 :set-body-wind c.engine_body_set_wind
 :set-gravity c.engine_set_gravity
 :set-bounce-threshold c.engine_set_bounce_threshold
 :set-rolling c.engine_body_set_rolling
 :set-turning c.engine_body_set_turning
 :set-spin c.engine_body_set_spin
 :apply-impulse c.engine_body_apply_impulse
 :body-orientation read-body-orientation
 :body-half (fn [entity]
              ;; Halbe Kantenlängen des Körpers in der Welt (mit der Größe der Entity), ungedreht; 0 0 0 ohne Körper.
              (let [half (read-body-half entity)
                    place (slot entity)
                    size (if place (. scale place) 1)]
                (values (* size (. half 0)) (* size (. half 1)) (* size (. half 2)))))
 :grounded? c.engine_body_grounded
 :set-active-area c.engine_set_active_area
 :held? c.engine_body_held
 ;; Untergründe: eine Nummer je Körper (Holz, Stein: was sie bedeutet, legt das Spiel fest).
 :set-body-surface c.engine_body_set_surface
 :body-surface c.engine_body_surface
 :ground-surface (fn [entity] (let [surface (c.engine_body_ground_surface entity)] (when (>= surface 0) surface)))
 ;; Spielfiguren stehen auf dem Körper bis zu dieser Neigung in Grad (steile Treppen); 0 oder nil: keine eigene.
 :set-body-walkable-slope (fn [entity degrees] (c.engine_body_set_walkable_slope entity (or degrees 0)))
 :body-walkable-slope c.engine_body_walkable_slope
 ;; Gruppen: Glieder stoßen nicht aneinander und schlafen, wachen und ruhen nur gemeinsam (0: keine Gruppe).
 :set-body-ccd c.engine_body_set_ccd
 ;; Formversatz: die Form um diesen Punkt im Raum der Entity statt um ihren Ort (Szenen setzen ihn aus dem Modell).
 :set-body-offset c.engine_body_set_offset
 :body-offset (fn [entity] (let [o (read-body-offset entity)] (values (. o 0) (. o 1) (. o 2))))
 ;; Mitte der Form in der Welt (Ort plus Formversatz); ohne Versatz der Ort, nil für eine Entity, die es nicht gibt.
 :body-center (fn [entity]
                (when (slot entity)
                  (let [o (read-body-center entity)] (values (. o 0) (. o 1) (. o 2)))))
 :body-ccd? c.engine_body_ccd
 ;; Poseziel eines Körpers ohne Masse (Ort der Entity, Lage als Quaternion); das letzte vor einem Schritt gilt.
 :move-body-to c.engine_body_move_to
 ;; Spielfigur sofort um einen Weg bewegen; Bits 1 Seite, 2 oben, 4 unten, -1 ohne Figur.
 :move-figure c.engine_body_move_figure
 :set-body-group c.engine_body_set_group
 :body-group c.engine_body_group
 :asleep? c.engine_body_asleep
 :set-body-limits (fn [entity speed spin] (c.engine_body_set_limits entity (or speed 0) (or spin 0)))
 :set-body-damping (fn [entity linear angular] (c.engine_body_set_damping entity (or linear 0) (or angular 0.1)))
 :set-body-inertia (fn [entity factor floor] (c.engine_body_set_inertia entity (or factor 1) (or floor 0)))
 : joint-ball
 : joint-hinge
 : joint-cone
 : set-joint-cone
 :set-joint-friction c.engine_joint_set_friction
 :remove-joint c.engine_joint_remove
 :set-joint-limits c.engine_joint_set_limits
 :set-joint-spring c.engine_joint_set_spring
 :set-joint-motor c.engine_joint_set_motor
 : hinge-from-clips
 :puppet-partial c.engine_puppet_partial
 :puppet-spring c.engine_puppet_spring
 :puppet-delay c.engine_puppet_delay
 : limb
 : limb-joint
 : node-box
 ;; Leitern: Quader, in denen Spielfiguren klettern statt zu fallen (Anbindung in controllers.fnl und npcs.fnl).
 :ladder c.engine_ladder
 :remove-ladder c.engine_ladder_remove
 :climbing? c.engine_body_climbing
 :vehicle (fn [entity] (made (c.engine_vehicle_create entity)))
 :add-wheel c.engine_vehicle_add_wheel
 :set-vehicle-suspension c.engine_vehicle_set_suspension
 :set-vehicle-engine c.engine_vehicle_set_engine
 :set-vehicle-grip c.engine_vehicle_set_grip
 :control-vehicle c.engine_vehicle_control
 :vehicle-wheel read-vehicle-wheel
 :vehicle-speed c.engine_vehicle_speed
 :vehicle-state read-vehicle-state
 :restore-vehicle c.engine_vehicle_restore
 :remove-vehicle c.engine_vehicle_remove}
