;; Zonen: Bereiche im Raum ohne Bild und ohne Kollision, die wissen, was in ihnen liegt. Für Auslöser, Ziele,
;; Sperrgebiete, Klang- und Lichtbereiche, Sektoren.
;;
;;   (local {: zone : watch : step-zones : entered : left : inside? : zones-at : Zone} (require :zones))
;;   (set state.gate (zone {:x 4 :y 1 :z 0 :half [2 1 3] :name "Tor"}))     ; Quader; mit :radius eine Kugel
;;   (zone {:model "zonen/becken.glb" :x 0 :y 0 :z 0 :rotation [0 1.2 0]})  ; Netz: jeder Teil ein konvexer Teilraum
;;   (watch state.figure)                     ; wessen Betreten und Verlassen gemeldet wird
;;   (step-zones)                             ; in update: ruft entered und left für die Meldungen dieses Schritts
;;   (inside? state.gate state.figure)        ; oder (inside? zone x y z)
;;
;; Was beim Betreten und Verlassen geschieht, legt ein Spiel über eigene Typen und Methoden fest:
;;   (mutable-struct Goal Zone [id name properties reached])
;;   (method entered [(goal Goal) who] (set goal.reached true))
;;   (zone {:x 0 :y 1 :z -8 :radius 2 :type Goal})
;; Ohne eigenen Typ ist eine Zone ein Region; für sie tun entered und left nichts, und ein Spiel fragt mit inside?.
;;
;; In Szenen: ein Objekt mit der Eigenschaft zone (box, oder sphere für eine Kugel) wird zur Zone in seinem Rahmen,
;; mit zone = mesh zur Zone in der Form seines Modells (zone shape=mesh und model path=… in einer .scene);
;; type nennt wie bei allen Objekten den Typ (ein Struct unter Zone), weitere Eigenschaften stehen in properties.
;; Das Objekt selbst steht nicht in der Welt.
;;
;; Gemeldet wird für Entities, die mit watch angemeldet sind; ihr Ort ist ihr Ursprung. Die Meldungen entstehen zu
;; Beginn jedes Schritts nach den festen Körpern, wie die Berührungen. who ist das Thing der Entity, wenn sie eines
;; hat (thing-of), sonst ihre Kennung.
(import-macros {: abstract : generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local types (require :types))
(local {: Thing : entity-of : position : thing-of} (require :things))

(abstract Zone)
;; Die Zone ohne eigenes Verhalten: Nummer in der Engine, Name und, aus Szenen, die Eigenschaften des Objekts.
(mutable-struct Region Zone [id name properties])

(generic entered [zone who])
(generic left [zone who])
(generic inside? [zone who & rest])
(generic watch [who & rest])

(method entered [(zone Zone) who] nil)
(method left [(zone Zone) who] nil)

;; Alle Zonen nach ihrer Nummer; die Tabelle überlebt F5.
(local shared (or (rawget _G :__engine-zones)
                  (let [fresh {:by-id {} :off {}}]
                    (rawset _G :__engine-zones fresh)
                    fresh)))

;; Abgemeldete Entities (watch … false): Kennung → true. Die Engine meldet beim Abmelden kein Verlassen; wer Paare aus
;; Betreten führt, fragt deshalb watching? (control=false meldet nicht ab).
(when (not shared.off) (set shared.off {}))

(engine.on-clear :zones (fn [] (set shared.by-id {}) (set shared.off {})))

(fn adopt [it]
  "Nimmt eine Zone (ein Struct unter Zone mit dem Feld id) in die Liste, über die step-zones sie findet."
  (when (and it it.id) (tset shared.by-id it.id it))
  it)

(fn zone [options]
  "Legt eine Zone an und liefert sie, oder nil, wenn kein Platz ist: x, y, z (Mitte), half (drei halbe Kantenlängen)
  und yaw (Drehung um die Hochachse im Bogenmaß) für einen Quader oder radius für eine Kugel; mit model (Pfad eines
  starren Modells) die Form des Modells, jeder Teil ein konvexer Teilraum, gelegt an x, y, z mit rotation (drei
  Winkel im Bogenmaß, sonst yaw) und scale (drei Zahlen); dazu name, properties und type (ein Struct unter Zone,
  dessen Felder mit id, name, properties beginnen; Vorgabe Region)."
  (let [half (or options.half [1 1 1])
        turn (or options.rotation [0 (or options.yaw 0) 0])
        size (or options.scale [1 1 1])
        id (if options.model
               (engine.zone-mesh options.model (or options.x 0) (or options.y 0) (or options.z 0) (. turn 1) (. turn 2)
                                 (. turn 3) (. size 1) (. size 2) (. size 3))
               options.radius
               (engine.zone-sphere (or options.x 0) (or options.y 0) (or options.z 0) options.radius)
               (engine.zone-box (or options.x 0) (or options.y 0) (or options.z 0) (. half 1) (. half 2) (. half 3)
                                (or options.yaw 0)))]
    (when id
      ;; Felder, die ein eigener Typ über die drei ersten hinaus hat, beginnen leer.
      (let [the-type (or options.type Region)
            arguments [id (or options.name "") (or options.properties {})]]
        (adopt (the-type (unpack arguments 1 (length the-type.fields))))))))

(fn remove [it]
  "Entfernt die Zone."
  (when (and it it.id)
    (engine.remove-zone it.id)
    (tset shared.by-id it.id nil)
    (set it.id nil)))

(method inside? [(it Zone) (who Thing)]
  (let [(x y z) (position who)]
    (and it.id x (engine.zone-contains? it.id x y z))))
(method inside? [(it Zone) (x types.Number) y z]
  (and it.id (engine.zone-contains? it.id x y z)))

(method watch [(who Thing) on]
  (let [entity (entity-of who)]
    (tset shared.off entity (when (= on false) true))
    (engine.watch-zones entity on)))
(method watch [(entity types.Number) on]
  (tset shared.off entity (when (= on false) true))
  (engine.watch-zones entity on))
;; Mit nil geschieht nichts, wie überall, wo etwas nicht angelegt werden konnte.
(method watch [(nobody types.Nil) on] nil)
(method inside? [(it Zone) (nobody types.Nil)] false)

(fn watching? [entity]
  "Ob die Entity (Kennung) nicht mit (watch … false) abgemeldet ist."
  (not (. shared.off entity)))

(fn zones-at [x y z]
  "Die Zonen, in denen der Punkt liegt, als neue Liste (nicht für jeden Schritt gedacht; dafür inside?)."
  (let [found []]
    (for [i 0 (- (engine.zones-at x y z) 1)]
      (let [it (. shared.by-id (. engine.zone-list i))]
        (when it (table.insert found it))))
    found))

(fn step-zones []
  "Ruft für jede Meldung dieses Schritts entered oder left der Zone auf. In update aufrufen."
  (for [i 0 (- (engine.zone-event-count) 1)]
    (let [entity (. engine.zone-events (* 3 i))
          it (. shared.by-id (. engine.zone-events (+ (* 3 i) 1)))]
      (when it
        (if (= (. engine.zone-events (+ (* 3 i) 2)) 1)
            (entered it (or (thing-of entity) entity))
            (left it (or (thing-of entity) entity)))))))

{: Zone : Region : zone : adopt : remove : entered : left : inside? : watch : watching? : zones-at : step-zones}
