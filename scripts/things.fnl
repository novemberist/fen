;; Die Engine-Funktionen als generische Funktionen: Sie nehmen statt einer Entity-Nummer auch ein Struct, das eine
;; Entity trägt, und wählen ihre Methode nach dessen Typ. Ein Skript kann eigene Methoden für seine Typen ergänzen.
;;
;;   (import-macros {: abstract : struct : generic : method} :types-macros)
;;   (local {: Thing : spawn : add-component : set-position : grounded? : each-touch} (require :things))
;;
;;   (struct Crate Thing [entity weight])            ; ein Struct unter Thing braucht das Feld entity
;;   (local crate (add-component (spawn "assets/editor/models/uv_cube.obj") Crate {:weight 3}))
;;   (set-position crate 0 2 0)                      ; dieselbe Funktion wie (set-position 17 0 2 0)
;;   (method grounded? [(c Crate)] true)             ; eigene Methode für den eigenen Typ
;;
;; Regeln:
;; - Jede Funktion hier, die eine Entity erwartet, nimmt eine Nummer oder ein Thing. Gewählt wird nach diesem
;;   Argument; die übrigen werden durchgereicht (siehe types.fnl zu &).
;; - Die Komponentenregistratur merkt Things unter ihrer Entity; thing-of findet die erste, each-touch liefert
;;   Paare von Things statt von Nummern. despawn vergisst es wieder. Das Verzeichnis überlebt F5.
;; - Komponenten der Spiele (Makro component, component_types.fnl): Eine Entity kann mehrere haben, je Art eine.
;;   thing-of liefert die erste, (component-of e Gate) jede; add-component legt eine an (Felder nach Namen, fehlende mit
;;   der Vorgabe des Schemas), remove-component nimmt sie ab; (members :Gate), each-member, each-with laufen über alle
;;   einer Art in Anlegefolge, ohne Tabellen anzulegen.
;; - Was keine Entity betrifft (Tasten, Kamera, Licht, Beschriftungen), steht unverändert auch hier; ein Skript
;;   braucht dann nur dieses eine Modul.
;; - Die Namen der generischen Funktionen gelten über alle Skripte: Ein Skript ergänzt Methoden mit method, legt
;;   aber keine eigene generische Funktion desselben Namens an.
(import-macros {: abstract : mutable-struct : generic : method} :types-macros)
(local engine (require :engine))
(local types (require :types))
(local components (require :component_types))
(local tags (require :tags))
(local entity-audio (require :entity_audio))

(abstract Thing)
;; Das Feld entity trägt hier die Ansichtskennung, keinen Platz in der Welt; niemals als Weltkomponente anmelden.
(mutable-struct View Thing [entity source node right up ahead pitch yaw]
  "Legt eine Nebenansicht als Thing an; entity ist ihre Ansichtskennung. Gewöhnlich legt view sie an.")

;; Komponenten der Spiele (component_types.fnl): Listen je Art und Komponenten je Entity; leben mit der Entity.
(engine.on-clear :components components.clear)
(components.set-alive-check engine.alive?)
;; Tags (tags.fnl): Verzeichnis je Etikett; despawn und Weltleeren räumen auf.
(engine.on-clear :tags tags.clear)
(tags.set-alive-check engine.alive?)

(generic entity-of [thing])
(method entity-of [(entity types.Number)]
  "Liefert die Entity-Kennung zu einer Kennung oder einem Thing."
  entity)
(method entity-of [(thing Thing)] thing.entity)

;; Aus einer Funktion der Engine, die eine Entity und weitere Argumente nimmt, werden zwei Methoden: eine für Nummern,
;; eine für Things. Die weiteren Argumente gehen durch, wie der Aufruf sie nennt.
(fn lift [name f]
  (let [dispatcher (types.generic name 1 true)]
    (types.method dispatcher [types.Number] (fn [entity ...] (f entity ...)))
    (types.method dispatcher [Thing] (fn [thing ...] (f thing.entity ...)))
    ;; Mit nil geschieht nichts: Was nicht angelegt werden konnte, lässt sich gefahrlos weiter ansprechen.
    (types.method dispatcher [types.Nil] (fn [] nil))
    dispatcher))

;; Alles, was die Engine sonst kann, steht unverändert zur Verfügung.
(local things {})
(each [name value (pairs engine)]
  (tset things name value))

(each [name action (pairs {:remove-view engine.remove-view
                          :set-view-camera engine.set-view-camera
                          :set-view-camera-up engine.set-view-camera-up
                          :set-view-direction engine.set-view-direction
                          :set-view-lens engine.set-view-lens
                          :set-view-roll engine.set-view-roll
                          :set-view-size engine.set-view-size
                          :set-view-visible engine.set-view-visible
                          :view-position engine.view-position
                          :view-target engine.view-target
                          :view-direction engine.view-direction
                          :view-lens engine.view-lens
                          :view-roll engine.view-roll
                          :view-size engine.view-size
                          :view-visible? engine.view-visible?
                          :view-count engine.view-count
                          :view-stage engine.view-stage
                          :set-view-light engine.set-view-light
                          :set-view-environment engine.set-view-environment
                          :set-view-samples engine.set-view-samples
                          :view-samples engine.view-samples
                          :save-view engine.save-view
                          :view-save-state engine.view-save-state
                          :step-view engine.step-view
                          :alive? engine.alive?
                          :set-occluder engine.set-occluder
                          :occluder? engine.occluder?
                          :set-visible engine.set-visible
                          :set-billboard engine.set-billboard
                          :set-shadow-cast engine.set-shadow-cast
                          :set-shadow-receive engine.set-shadow-receive
                          :set-entity-light-layers engine.set-entity-light-layers
                          :entity-light-layers engine.entity-light-layers
                          :set-view-model engine.set-view-model
                          :view-model? engine.view-model
                          :set-sky-model engine.set-sky-model
                          :sky-model? engine.sky-model
                          :set-entity-stage engine.set-entity-stage
                          :entity-stage engine.entity-stage
                          :set-position engine.set-position
                          :set-scale engine.set-scale
                          :set-radius engine.set-radius
                          :set-stretch engine.set-stretch
                          :set-rotation engine.set-rotation
                          :detach engine.detach
                          :turn engine.turn
                          :pitch engine.pitch
                          :move-forward engine.move-forward
                          :move-up engine.move-up
                          :chase engine.chase
                          :play engine.play
                          :node-position engine.node-position
                          :set-node-visible engine.set-node-visible
                          :set-texture engine.set-texture
                          :set-entity-material-clock engine.set-entity-material-clock
                          :entity-material-clock engine.entity-material-clock
                          :entity-material-clock-routes engine.entity-material-clock-routes
                          :set-entity-material-params engine.set-entity-material-params
                          :clear-entity-material-params engine.clear-entity-material-params
                          :entity-material-param engine.entity-material-param
                          :entity-material-params engine.entity-material-params
                          :set-entity-material-extra engine.set-entity-material-extra
                          :clear-entity-material-extra engine.clear-entity-material-extra
                          :entity-material-extra engine.entity-material-extra
                          :entity-material-extras engine.entity-material-extras
                          :set-entity-blend engine.set-entity-blend
                          :entity-blend engine.entity-blend
                          :entity-blends engine.entity-blends
                          :node-visible? engine.node-visible?
                          :find-morph engine.find-morph
                          :set-morph engine.set-morph
                          :morph-count engine.morph-count
                          :add-animation-event engine.add-animation-event
                          :stop-animation engine.stop-animation
                          :play-animation engine.play-animation
                          :find-animation engine.find-animation
                          :animation-count engine.animation-count
                          :animation-name engine.animation-name
                          :animation-source engine.animation-source
                          :animation-root-delta engine.animation-root-delta
                          :animation-root-at engine.animation-root-at
                          :animation-root-motion engine.animation-root-motion
                          :animation-pace engine.animation-pace
                          :animation-curve-names engine.animation-curve-names
                          :animation-curve-value engine.animation-curve-value
                          :animation-curve-at engine.animation-curve-at
                          :animation-duration engine.animation-duration
                          :animation-time engine.animation-time
                          :set-animation-time engine.set-animation-time
                          :set-animation-speed engine.set-animation-speed
                          :body-sphere engine.body-sphere
                          :body-box engine.body-box
                          :body-capsule engine.body-capsule
                          :body-mesh engine.body-mesh
                          :body-guided-mesh engine.body-guided-mesh
                          :set-character engine.set-character
                          :remove-body engine.remove-body
                          :set-mass engine.set-mass
                          :set-body-material engine.set-body-material
                          :set-gravity-scale engine.set-gravity-scale
                          :set-body-wind engine.set-body-wind
                          :set-rolling engine.set-rolling
                          :set-turning engine.set-turning
                          :set-body-impacts engine.set-body-impacts
                          :set-spin engine.set-spin
                          :apply-impulse engine.apply-impulse
                          :body-orientation engine.body-orientation
                          :body-half engine.body-half
                          :joint-ball engine.joint-ball
                          :joint-hinge engine.joint-hinge
                          :joint-cone engine.joint-cone
                          :grounded? engine.grounded?
                          :climbing? engine.climbing?
                          :held? engine.held?
                          :set-body-surface engine.set-body-surface
                          :body-surface engine.body-surface
                          :set-body-walkable-slope engine.set-body-walkable-slope
                          :body-walkable-slope engine.body-walkable-slope
                          :release-node engine.release-node
                          :set-reach-weight engine.set-reach-weight
                          :set-reach-pole engine.set-reach-pole
                          :set-reach-turn engine.set-reach-turn
                          :set-reach-softness engine.set-reach-softness
                          :set-reach-point engine.set-reach-point
                          :reach-weight engine.reach-weight
                          :reach-distance engine.reach-distance
                          :reach-shown-distance engine.reach-shown-distance
                          :reach-state engine.reach-state
                          :reach-count engine.reach-count
                          :release-reach engine.release-reach
                          :release-reaches engine.release-reaches
                          :release-nodes engine.release-nodes
                          :release-pose engine.release-pose
                          :place-under-pose engine.place-under-pose
                          :pose-held? engine.pose-held?
                          :set-body-filter engine.set-body-filter
                          :body-filter engine.body-filter
                          :raycast-body engine.raycast-body
                          :set-body-ccd engine.set-body-ccd
                          :body-ccd? engine.body-ccd?
                          :set-body-offset engine.set-body-offset
                          :body-offset engine.body-offset
                          :body-center engine.body-center
                          :move-body-to engine.move-body-to
                          :move-figure engine.move-figure
                          :set-body-group engine.set-body-group
                          :body-group engine.body-group
                          :asleep? engine.asleep?
                          :set-body-limits engine.set-body-limits
                          :set-body-inertia engine.set-body-inertia
                          :set-body-damping engine.set-body-damping
                          :set-body-friction-combine engine.set-body-friction-combine
                          :hinge-from-clips engine.hinge-from-clips
                          :puppet-partial engine.puppet-partial
                          :puppet-spring engine.puppet-spring
                          :puppet-delay engine.puppet-delay
                          :animation-boundary engine.animation-boundary
                          :set-animation-boundary engine.set-animation-boundary
                          :limb engine.limb
                          :limb-joint engine.limb-joint
                          :node-box engine.node-box
                          :model-nodes engine.model-nodes
                          :ground-part engine.ground-part
                          :ground-body engine.ground-body
                          :ground-surface engine.ground-surface
                          :pose-transition engine.pose-transition
                          :restore-pose-transition engine.restore-pose-transition
                          :set-nav-character-kind engine.set-nav-character-kind
                          :set-velocity engine.set-velocity
                          :set-model engine.set-model})]
  (tset things name (lift name action)))

;; --- Lesen: mehrere Werte auf einmal, ohne Tabelle ---

(local position-x engine.position-x)
(local position-y engine.position-y)
(local position-z engine.position-z)
(local rotation-y engine.rotation-y)
(local velocity-x engine.velocity-x)
(local velocity-y engine.velocity-y)
(local velocity-z engine.velocity-z)
(local slot engine.slot)

(generic position [thing])
(method position [(e types.Number)]
  "Liefert den Ort einer Entity oder eines Things (x, y, z). Gibt es die Entity nicht mehr, nil."
  (let [place (slot e)]
    (when place
      (values (. position-x place) (. position-y place) (. position-z place)))))
(method position [(t Thing)] (position t.entity))

(generic velocity [thing])
(method velocity [(e types.Number)]
  "Liefert die Geschwindigkeit des Körpers einer Entity oder eines Things (x, y, z). Gibt es die Entity
  nicht mehr, nil."
  (let [place (slot e)]
    (when place
      (values (. velocity-x place) (. velocity-y place) (. velocity-z place)))))
(method velocity [(t Thing)] (velocity t.entity))

(generic heading [thing])
(method heading [(e types.Number)]
  "Liefert die Drehung um die Hochachse im Bogenmaß; nil, wenn es die Entity nicht mehr gibt."
  (let [place (slot e)]
    (when place (. rotation-y place))))
(method heading [(t Thing)] (heading t.entity))

(generic set-heading [thing & rest])
(method set-heading [(e types.Number) angle]
  "Setzt die Drehung um die Hochachse im Bogenmaß; die Drehung um die anderen Achsen bleibt."
  (let [place (slot e)]
    (when place (tset rotation-y place angle))))
(method set-heading [(t Thing) angle] (set-heading t.entity angle))

;; --- Zwei Beteiligte: gewählt wird nach beiden ---

(generic distance [a b])
(method distance [a b] (engine.distance (entity-of a) (entity-of b)))

(generic ground-distance [a b])
(method ground-distance [a b] (engine.ground-distance (entity-of a) (entity-of b)))

(generic attach [child parent])
(method attach [child parent] (engine.attach (entity-of child) (entity-of parent)))
(fn attach-node [child parent node x y z turn-x turn-y turn-z]
  "Hängt child an den Knoten node im Gerüst von parent; beide dürfen Things oder Entities sein."
  (engine.attach-node (entity-of child) (entity-of parent) node x y z turn-x turn-y turn-z))
(fn attach-grip [child parent node]
  "Wie engine.attach-grip; Gegenstand und Halter dürfen Things oder Entities sein."
  (if (and child parent) (engine.attach-grip (entity-of child) (entity-of parent) node) false))
(fn drive-node [figure node limb]
  "Der Knoten node im Gerüst von figure folgt von nun an limb; beide dürfen Things oder Entities sein. Wahr, wenn
  es beide, das Gerüst und den Knoten gibt."
  (if (and figure limb) (engine.drive-node (entity-of figure) node (entity-of limb)) false))
(fn reach [figure node target options]
  "Führt den Knoten node im Gerüst von figure an ein Ziel (siehe engine.reach); figure und target dürfen Things
  oder Entities sein, target auch nil (dann nennt :point einen Ort in der Welt)."
  (if figure (engine.reach (entity-of figure) node (when target (entity-of target)) options) false))

(generic play-sound-on [sound-id thing & rest])
(method play-sound-on [sound-id thing volume loop?]
  (engine.play-sound-on sound-id (entity-of thing) volume loop?))

(fn view [width height options]
  "Eine Nebenansicht als View unter Thing; ihre Kennung im Feld entity ist keine Welt-Entity. options wie engine.view
  ({:stage name}: zeigt die Bühne statt der Welt)."
  (let [id (engine.view width height options)]
    (when id (View id nil nil 0 0 0 0 0))))

(fn set-box-view [box feed]
  "Der Kasten zeigt feed (View oder Kennung); nil stellt das vorige Bild wieder her."
  (var id nil)
  (when feed (set id (entity-of feed)))
  (engine.set-box-view box id))

(fn follow-view [source feed node right up ahead pitch yaw]
  "Hängt feed (View oder Kennung) an source (Entity oder Thing), optional am Modellknoten node.
  Versatz rechts/hoch/voraus, Neigung und zusätzlicher Schwenk im Bogenmaß; folgt automatisch am Schrittende.
  nil als source löst das Folgen; eine entfernte Entity oder ein fehlender Knoten schaltet die Ansicht aus."
  (when feed
    (var source-id nil)
    (when source (set source-id (entity-of source)))
    (when (types.isa? feed View)
      (set feed.source source-id)
      (set feed.node node)
      (set feed.right (or right 0)) (set feed.up (or up 0)) (set feed.ahead (or ahead 0))
      (set feed.pitch (or pitch 0)) (set feed.yaw (or yaw 0)))
    (engine.follow-view source-id (entity-of feed) node right up ahead pitch yaw)))

;; --- Verzeichnis der Things ---

(fn thing-of [entity]
  "Die erste Komponente der lebenden Entity, oder nil."
  (components.first-of entity))

(generic despawn [thing])
(method despawn [(e types.Number)]
  (components.forget e)
  (tags.forget e)
  (engine.despawn e))
(method despawn [(t Thing)] (despawn t.entity))

(fn each-touch [callback]
  "Ruft callback mit den beiden Things jedes Paars auf, das sich in diesem Frame berührt und von dem beide
  als Komponenten angemeldet sind. callback sollte eine vorab angelegte Funktion sein."
  (for [i 0 (- (engine.contact-count) 1)]
    (let [a (thing-of (. engine.contact-a i))
          b (thing-of (. engine.contact-b i))]
      (when (and a b) (callback a b)))))

(fn add-component [what the-type fields]
  "Legt an der Entity (Kennung oder Thing) eine Komponente der Art the-type (Typ oder Name) an: fields nennt Felder
  nach Namen; mit Schema geprüft (Fehler bei unbekannten oder ungültigen), fehlende mit ihrer Vorgabe. Hat die Entity
  noch kein Thing, wird es dieses (thing-of). Liefert die Komponente."
  (components.add (entity-of what) the-type fields))

(fn remove-component [thing]
  "Nimmt die Komponente ab; thing-of liefert danach die erste verbliebene."
  (components.leave thing))

(fn component-of [what the-type]
  "Die Komponente der Art the-type (Typ oder Name; auch ein abstrakter Typ darüber) an der Entity oder nil."
  (let [entity (entity-of what)] (when entity (components.component-of entity the-type))))

(fn components-of [what]
  "Alle Komponenten der Entity in Anlegefolge (eine Liste, die nicht verändert werden darf)."
  (components.components-of (entity-of what)))

(set things.add-component add-component)
(set things.remove-component remove-component)
(set things.component-of component-of)
(set things.components-of components-of)
(set things.members components.members)
(set things.each-member components.each-member)
(set things.each-with components.each-with)
;; Tags (tags.fnl): über things wie alles hier mit Nummer oder Thing (tags.fnl selbst kennt nur Nummern).
(set things.tagged tags.tagged)
(set things.each-tagged tags.each-tagged)
(set things.has-tag? (fn [what tag]
                       "Ob die Entity (Kennung oder Thing) das Tag trägt."
                       (tags.has-tag? (entity-of what) tag)))
(set things.tags-of (fn [what]
                       "Liefert die Tags der Entity (Kennung oder Thing) in Anlegefolge; die Liste nicht ändern."
                       (tags.tags-of (entity-of what))))
(set things.add-tag (fn [what tag]
                       "Gibt der Entity (Kennung oder Thing) ein Tag. Wahr, wenn es neu war; ein ungültiges Tag ist ein
                       Skriptfehler."
                       (tags.add-tag (entity-of what) tag)))
(set things.remove-tag (fn [what tag]
                          "Nimmt der Entity (Kennung oder Thing) ein Tag. Wahr, wenn sie es trug."
                          (tags.remove-tag (entity-of what) tag)))
(set things.View View)
(set things.view view)
(set things.set-box-view set-box-view)
(set things.follow-view follow-view)
(set things.Thing Thing)
(set things.entity-of entity-of)
(set things.position position)
(set things.velocity velocity)
(set things.heading heading)
(set things.set-heading set-heading)
(set things.distance distance)
(set things.ground-distance ground-distance)
(set things.play-sound-on play-sound-on)

;; Klang der Komponente audio (entity_audio.fnl): ein Klang je Entity, Feinsteuerung über audio-voice und set-sound-*.
(set things.play-audio (fn [what]
                          "Startet den Klang der Komponente audio an der Entity neu und liefert die Stimme. nil ohne
                          Komponente oder wenn der Klang nicht ladbar ist."
                          (entity-audio.play-audio (entity-of what))))
(set things.stop-audio (fn [what]
                          "Beendet den Klang der Komponente audio an der Entity; true, wenn eine Stimme lief."
                          (entity-audio.stop-audio (entity-of what))))
(set things.pause-audio (fn [what]
                           "Hält den Klang der Komponente audio an der Entity an; resume-audio setzt ihn fort."
                           (entity-audio.pause-audio (entity-of what))))
(set things.resume-audio (fn [what]
                            "Setzt den angehaltenen Klang der Entity fort. Lief keiner mehr, startet er neu."
                            (entity-audio.resume-audio (entity-of what))))
(set things.audio-voice (fn [what]
                           "Liefert die Stimme des Klangs der Entity. Ohne Komponente, ohne Start oder nach dem Ende
                           nil."
                           (entity-audio.audio-voice (entity-of what))))
(set things.attach attach)
(set things.attach-node attach-node)
(set things.attach-grip attach-grip)
(set things.drive-node drive-node)
(set things.reach reach)
(set things.thing-of thing-of)
(set things.despawn despawn)
(set things.each-touch each-touch)
things

;; set-viewport, viewport-camera, set-viewport-ortho und viewport-at sind Engine-Singletons.
;; Ihre Plätze sind keine Entity-Kennungen; deshalb werden sie nicht als Thing-Methoden gehoben.
