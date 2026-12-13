;; Mitgelieferte Steuerung für eine Spielfigur: gehen, laufen, springen, dazu die Kamera aus ihren Augen (Ego) oder
;; hinter ihr (Verfolger). Die Figur ist ein Körper in Kapselform; Schrägen, Stufen und Wände übernimmt die Physik
;; der Engine (body-capsule, set-character).
;;
;;   (local {: bind-defaults : figure : step : set-view} (require :controllers))
;;   (bind-defaults)                                               ; Vorgabe-Belegung, einmal am Anfang des Skripts
;;   (set state.figure (figure entity {:view :third-person}))      ; in init; entity oder Thing; liefert eine Figure
;;   (step state.figure dt)                                        ; in update, jeden Schritt
;;   (set-view state.figure :first-person)
;; Zum Besichtigen einer Szene ohne Figur gibt es die freie Kamera:
;;   (set state.camera (spectator {:x 0 :y 2 :z 5 :speed 6}))   ; liefert einen Spectator
;;   (step state.camera dt)        ; WASD/Pfeile fliegen in Blickrichtung, Q und E sinken und steigen, Umschalt eilt
;; Mit einem eigenen Modell und Bewegungsabläufen statt der Kapsel:
;;   (figure player {:model "assets/models/walker.glb"
;;                   :animations {:idle "Stehen" :walk "Gehen" :run "Laufen" :jump "Springen"}})
;; Das Modell hängt an der Kapsel (Ursprung zwischen den Füßen, Blick entlang +z); step wählt je nach Bewegung den
;; Ablauf und blendet weich hinüber. figure.body ist die Entity des Modells.
;; Eine Figure ist ein Thing: Alles aus things.fnl nimmt sie an Stelle ihrer Entity, etwa (position state.figure).
;; step und set-view sind generische Funktionen; ein Spiel kann eigene Methoden für eigene Typen ergänzen.
;;
;; Der Körper sitzt in der Mitte der Entity: Das Modell der Figur hat seinen Ursprung auf halber Höhe, oder der
;; Körper gehört einer unsichtbaren Entity, an der das Modell hängt (attach).
;;
;; Einstellungen (alle freiwillig; hinterher über (configure figure {…}) änderbar, die schlichten auch als Felder):
;;   view          :third-person (Vorgabe) oder :first-person
;;   radius, height            Kapsel (0,35 und 1,8)
;;   speed, run-speed          Tempo beim Gehen und Laufen (4,5 und 7,5)
;;   jump-speed                Tempo nach oben beim Absprung (5; 0 schaltet Springen ab)
;;   air-control               wie schnell die Figur in der Luft noch lenkt, als Rate je Sekunde (2)
;;   step-height, max-slope    Stufenhöhe und begehbare Neigung in Grad (0,35 und 45)
;;   narrow-steps              true: Trittflächen dürfen schmaler als die Kapsel sein (Vorgabe aus)
;;   eye-height                Augenhöhe über den Füßen (1,6)
;;   distance                  Abstand der Verfolgerkamera (4,5); Wände zwischen ihr und der Figur holen sie näher
;;   yaw, pitch                Blickrichtung zu Beginn im Bogenmaß (yaw 0 blickt entlang +z, positiv nach links: wie
;;                             die Drehung einer Entity um die Hochachse und face am Npc); ohne yaw blickt sie, wohin
;;                             ihre Entity gedreht ist (rotation-y, Vorderseite +z; eine geneigte vorher mit upright
;;                             aufrichten), ohne pitch leicht nach unten (-0,25)
;;   capture-mouse             false lässt den Mauszeiger frei
;;   climb-speed               Tempo auf einer Leiter (2,5)
;;   paces                     für welches Tempo die Abläufe gemacht sind, etwa {:walk 1.4 :run 4 :sneak 0.9 :crawl 0.5};
;;                             ohne Angabe gilt das Tempo der Figur in dieser Gangart. Der Ablauf läuft im Verhältnis
;;                             des wirklichen Tempos am Boden dazu: Wer gegen eine Wand läuft, tritt nicht auf der Stelle.
;;   graph                     der Animationsgraph, der die Abläufe wählt: ohne Angabe (oder true) mit :animations der
;;                             mitgelieferte assets/animations/figure.animgraph, ein Pfad: ein eigener Graph mit denselben
;;                             Parametern; :animations ersetzt die Rollen (idle, walk, aim, …) im Graphen, :nodes die
;;                             Knoten (upper: Oberkörper, sonst lean-node). false: keiner, das Spiel wählt mit play
;;                             (animation_graphs.fnl)
;;   scale                     Größe des Modells (:model), gleichmäßig; die Kapsel kommt weiter aus radius und height
;;
;; Leitern (engine.ladder, in Szenen die Eigenschaft ladder): Auf einer Leiter steigt die Figur mit :move-y vorwärts
;; hinauf und rückwärts hinab, seitwärts und vorwärts bewegt sie sich langsam weiter (vorwärts geht es oben auf den
;; Boden, seitwärts von der Leiter herunter), rückwärts nicht; Springen gibt es dort nicht. Von oben steigt sie
;; rückwärts über die Kante ein. Unten am Boden geht sie rückwärts ganz normal von der Leiter weg. Der Ablauf dabei
;; ist animations.climb, sonst der fürs Stehen.
;;
;; Haltungen: (set-stance figure :crouch) duckt die Figur, :prone legt sie hin, :stand richtet sie auf; die Kapsel
;; wird dabei niedriger (zwei Drittel der Höhe geduckt, liegend so hoch wie breit), die Augen sinken mit, und sie
;; geht langsamer. Aufrichten geht nur, wo darüber Platz ist; set-stance liefert, ob es geklappt hat. step schaltet
;; mit den Aktionen :crouch und :prone um. Abläufe dafür nennt animations unter crouch, sneak (geduckt gehen), prone
;; und crawl; fehlt einer, gilt der fürs Stehen oder Gehen.
;;
;; Lehnen (Ego-Ansicht): (set-lean figure wert) mit -1 (ganz links) bis 1 (ganz rechts) gibt vor, wie weit sich die
;; Figur zur Seite lehnt; der Wert bleibt, bis er neu gesetzt wird, ein Spiel setzt ihn je Schritt aus seinen eigenen
;; Aktionen (bind-defaults belegt dafür nichts). step führt figure.lean weich nach: Der Blickpunkt wandert zur Seite
;; und etwas nach unten, die Kamera neigt sich mit (set-camera-roll). Die Kapsel bleibt stehen. Wände begrenzen die
;; Weite: Drei Strahlen von der Körperachse auf Augenhöhe zum Blickpunkt (einer mittig, je einer eine halbe Kopfbreite
;; davor und dahinter) halten ihn 0,22 vor allem Festen. Näher als 0,12 kommt er nie; dazwischen wird es zügig enger
;; und gemächlich wieder weiter, statt zu springen, damit das Bild an einer Kante weder ruckt noch zittert. Geduckt
;; lehnt sie sich weniger weit, liegend gar nicht; nach einem Wechsel der Haltung läuft der Wert weich auf die neue
;; Grenze. In der Verfolgeransicht bleibt die Kamera, wie sie ist (sie sieht ohnehin
;; um die Ecke, und geneigt um die Figur zu kreisen verwirrt); der Stand des Lehnens gilt dort trotzdem.
;; Mit lean-node (der Name des Knotens, ab dem sich das Modell neigt, etwa der Rumpf; ohne Angabe oder nil bleibt das
;; Modell aufrecht) neigt eine Figur mit Modell ihren Oberkörper mit, so weit, dass der Kopf beim Blickpunkt liegt
;; (Parameter lean des Animationsgraphen, Knoten upper; der Winkel folgt aus dem Weg zur Seite und der Höhe der Augen
;; über dem Knoten, genauer mit lean-head, dem Namen des Kopfknotens: dann aus dessen Abstand vom Knoten in der
;; Pose). Was dort sonst läuft (Gehen, Zielen des Spiels), neigt sich mit. Solange sie sich so lehnt, blickt die Figur
;; auch in der Verfolgeransicht in Blickrichtung. Was am Oberkörper hängt (eine Waffe in der Hand), neigt sich mit.
;; Einstellungen: lean-reach (Weite zur Seite, 0,45), lean-drop (so viel sinkt der Blickpunkt dabei, 0,08),
;; lean-roll (Neigung der Kamera in Grad, 8), lean-speed (Tempo: Anteile der vollen Weite je Sekunde, 4).
;; Lesbar: figure.lean (nachgeführter Wert), figure.lean-free (Anteil der Weite, den Wände lassen, 0 bis 1),
;; figure.lean-shift (Weg des Blickpunkts zur Seite in Einheiten, rechts positiv).
;;
;; Blick setzen und stoßen: (look-at figure x y z) richtet den Blick auf einen Ort, (set-look figure yaw pitch)
;; setzt ihn als Winkel (Bogenmaß, wie die Einstellungen yaw und pitch): für Drehbücher und Zwischensequenzen.
;; figure.yaw und figure.pitch bleiben lesbar; ein Spiel muss sie nicht schreiben. (kick figure hoch seite
;; rückkehr) ist ein Stoß, etwa der Rückstoß einer Waffe: Der Blick springt sofort um hoch nach oben und um seite
;; zur Seite (Bogenmaß; seite positiv dreht nach links, wie yaw) und kehrt über rückkehr Sekunden (Vorgabe 0,25)
;; gleichmäßig zurück; mit rückkehr 0 bleibt er, wo der Stoß ihn hinträgt. Die Maus gilt dabei weiter: Was der
;; Spieler in dieser Zeit steuert, kommt dazu. Steuert er dem Stoß entgegen, zählt das als Rückkehr, so weit noch
;; etwas zurückzukehren ist (der Blick fällt nicht doppelt; was er darüber hinaus zieht, gilt wie immer); mehrere
;; Stöße summieren sich, die Rückkehr beginnt mit jedem neu.
;; look-at und set-look beenden eine laufende Rückkehr. Gilt in beiden Ansichten.
;;
;; Auge am Knoten (Ego-Ansicht mit eigenem Körper): Mit eye-node (dem Namen eines Knotens des Modells, etwa des
;; Kopfs) sitzt die Kamera aus den eigenen Augen an diesem Knoten statt über der Mitte der Kapsel, und das eigene
;; Modell bleibt sichtbar (Hände, Waffe). step setzt sie jeden Schritt aus der Pose dieses Schritts dorthin, wo der
;; Knoten nach dem Schritt steht (das Modell folgt der Kapsel erst nach dem Skript; step rechnet das ein, die Kamera
;; hinkt dem Kopf nicht nach). In festen Schritten liegt sie im Bild genau am Knoten; zwischen zwei Schritten
;; (Zeitlupe, freie Bildrate) mischt das Bild Kamera und Modell je für sich, dann weicht sie um höchstens den Weg
;; ab, den der Knoten im Modell in einem Schritt zurücklegt (Millimeter beim Gehen).
;; Einstellungen: eye-node; eye-shift [rechts hoch voraus] (Versatz vom Knoten: rechts quer zum Blick, hoch
;; senkrecht, voraus entlang des Blicks samt Neigung; etwa um aus dem eigenen Helm herauszukommen); eye-follow
;; (:all, Vorgabe: Das Auge folgt dem Knoten ganz, auch seinem Wippen im Ablauf; :height: nur seiner Höhe, im
;; Grundriss bleibt es über der Mitte der Kapsel; :smooth: es folgt geglättet, mit der Rate eye-rate je Sekunde,
;; Vorgabe 12); lens (eigener senkrechter Öffnungswinkel in Grad für die Ego-Ansicht; beim Wechsel in die
;; Verfolgeransicht kommt der vorige zurück); show-body (false: mit unsichtbarem Körper beginnen).
;; (show-body figure an) blendet den eigenen Körper in der Ego-Ansicht aus und ein (von außen ist er immer zu
;; sehen); das Auge bleibt am Knoten. Lehnen: Mit lean-node neigt sich das Modell, und das Auge am Kopf geht mit;
;; ohne lean-node wandert das Auge wie sonst um figure.lean-shift zur Seite. Haltungen und alles, was den Knoten
;; bewegt (Parameter pitch des Graphen), wirken von selbst. Gibt es den Knoten nicht, gilt die Kamera wie ohne
;; eye-node (figure.eye-found sagt es). Grenze: Die Strahlen des Lehnens gehen von der Achse der Kapsel aus; ein
;; Auge, das weit vor ihr sitzt, kann einer Wand näher kommen als die 0,12.
;;
;; Mit figure.face-view (ein Feld, das das Spiel setzt, etwa solange gezielt wird) blickt die Figur auch in der
;; Verfolgeransicht in Blickrichtung der Kamera statt dorthin, wohin sie geht.
;;
;; Aktionen, die step abfragt: :move-x, :move-y, :jump, :run, :crouch, :prone, dazu der Blick über :look-x, :look-y
;; (Bewegung je Schritt, für die Maus) und :turn-x, :turn-y (Rate je Sekunde, für den Stick). Wer bind-defaults nicht ruft,
;; belegt sie selbst.
;; step erzeugt keine Tabellen und keine Closures.
(import-macros {: abstract : generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local {: Thing : position} (require :things))
(local {: bind : bind-axis : down? : pressed? : value : mouse-gain} (require :actions))
(local graphs (require :animation_graphs))
(local ct (require :component_types))
;; Der mitgelieferte Animationsgraph der Figur (:graph true): wählt die Abläufe wie die if-Kette in step.
(local default-graph "assets/animations/figure.animgraph")
(local {: slot : position-x : position-y : position-z : rotation-y : velocity-x : velocity-y : velocity-z : ray-hit}
       engine)

(local full-turn (* 2 math.pi))
;; Der Blick endet kurz vor senkrecht, sonst kippt die Kamera über.
(local pitch-limit 1.45)
;; So nah darf die Verfolgerkamera an eine Wand, und so nah höchstens an die Figur.
(local wall-gap 0.25)
(local nearest 0.4)

;; Character: der abstrakte Typ über Figure und Npc (npcs.fnl), Figuren mit Beinen, die gehen, blicken und
;; Haltungen kennen. Beide sind konkret und endgültig; eigene Figuren eines Spiels legen einen Typ darunter an und
;; ergänzen Methoden (face, set-stance, go-to …), oder hängen ein Verhalten neben die Figur.
(abstract Character Thing)

;; eye-turn bleibt unbenutzt als Feldplatz für Figuren, die ein Neuladen überleben; starting kommt dahinter.
(mutable-struct Figure Character [entity radius height speed run-speed jump-speed air-control step-height max-slope
                              eye-offset distance yaw pitch eye reach view body animations air-time
                              stance tall eye-height face-view climb-speed paces last-x last-z
                              lean-wish lean lean-free lean-shift lean-reach lean-drop lean-roll lean-speed roll
                              lean-node lean-tilt lean-head
                              kick-up kick-side kick-left
                              eye-node eye-follow eye-rate eye-right eye-up eye-ahead eye-lens lens-was shown
                              eye-x eye-y eye-z eye-found eye-turn starting
                              narrow-steps graph root-motion
                              control]
  "Legt die Steuerung einer Spielfigur an; entity ist ihre Kapsel. Gewöhnlich legt figure sie an.")

;; Je Haltung: Anteil der Höhe im Stehen, Anteil des Tempos, Augenhöhe als Anteil der Augenhöhe im Stehen, Anteil der
;; Weite beim Lehnen.
(local stances {:stand [1 1 1 1] :crouch [0.67 0.45 0.62 0.7] :prone [0.39 0.2 0.2 0]})
;; Lehnen: so viel Abstand hält der Blickpunkt von allem Festen, und so viel mindestens (darunter schnitte die nahe
;; Ebene der Kamera in die Wand); so weit vor und hinter der Körperachse laufen die beiden äußeren Strahlen (eine
;; halbe Kopfbreite); so schnell (Anteile der Weite je Sekunde) nimmt eine Wand die Weite und gibt sie wieder frei.
(local lean-gap 0.22)
(local lean-least 0.12)
(local lean-head 0.12)
(local lean-squeeze 6)
(local lean-release 3)
;; Weiter als bis zu diesem Sinus neigt sich der Oberkörper nie (64 Grad).
(local lean-steepest 0.9)

;; Über diese Zeit kehrt der Blick nach einem Stoß zurück, wenn kick keine nennt.
(local kick-return 0.25)

;; Sichtbare Modelle der Figuren nach ihrer Entity; so bekommt eine Figur, die neu eingerichtet wird (F5, F6),
;; ihr Modell zurück statt ein zweites.
(local bodies (or (rawget _G :__engine-figure-bodies)
                  (let [fresh {}]
                    (rawset _G :__engine-figure-bodies fresh)
                    fresh)))
(engine.on-clear :controllers (fn [] (engine.empty-table bodies)))
;; So lange in der Luft, bevor die Figur als springend gilt: Über Stufen und Kanten setzt sie nur kurz ab.
(local air-grace 0.12)

;; Gemeinsamer Blickbefehl; npcs.fnl ergänzt die Methode für Npc.
(generic face [who & rest])
(generic step [what & rest])
(generic set-stance [who stance])

;; Freie Kamera: Ort, Blickrichtung und Tempo; sie fliegt durch alles hindurch.
(mutable-struct Spectator [x y z yaw pitch speed]
  "Legt eine freie Kamera aus Ort, Blickwinkeln und Tempo an. Gewöhnlich legt spectator sie an.")
(generic set-view [figure & rest])
;; Steuerung anhalten und übergeben; player_figure.fnl ergänzt die Methode für PlayerFigure, npcs.fnl die für Npc.
(generic set-control [who on])

(fn bind-defaults []
  "Belegt die Aktionen der Steuerung: WASD oder Pfeile und linker Stick, Maus und rechter Stick für den Blick,
  Leertaste springt, Umschalt läuft, V wechselt die Ansicht (:view, vom Spiel abzufragen)."
  (bind :jump [:key :space] [:pad :south])
  (bind :run [:key :lshift] [:pad :left-stick])
  (bind :view [:key :v] [:pad :north])
  (bind :crouch [:key :c] [:pad :east])
  (bind :prone [:key :x] [:pad :right-stick])
  (bind-axis :move-x [:keys :a :d] [:keys :left :right] [:pad-axis :left-x])
  (bind-axis :move-y [:keys :s :w] [:keys :down :up] [:pad-axis :left-y -1])
  (bind-axis :rise [:keys :q :e] [:pad-buttons :left-shoulder :right-shoulder])
  (bind-axis :look-x [:mouse-x -0.0025])
  (bind-axis :look-y [:mouse-y -0.0025])
  (bind-axis :turn-x [:pad-axis :right-x -2.8])
  (bind-axis :turn-y [:pad-axis :right-y -2.0]))

(method set-view [(figure Figure) view]
  "Wechselt zwischen :first-person und :third-person. Aus den eigenen Augen ist die Figur nicht zu sehen."
  (when (not (or (= view :first-person) (= view :third-person)))
    (error (.. "set-view: unbekannte Ansicht " (tostring view)) 2))
  (set figure.view view)
  (set figure.reach nearest)
  ;; Hat die Figur ein eigenes Modell, bleibt ihre Kapsel immer unsichtbar. Aus den eigenen Augen ist das Modell
  ;; nur zu sehen, wenn die Figur es so will (figure.shown: Auge am Knoten, show-body).
  (if figure.body
      (do
        (engine.set-visible figure.entity false)
        (engine.set-visible figure.body (or (= view :third-person) figure.shown)))
      (engine.set-visible figure.entity (= view :third-person)))
  ;; Der eigene Öffnungswinkel der Ego-Ansicht; wer keinen nennt, ruft hier nichts.
  (when figure.eye-lens
    (let [(angle near far) (engine.camera-lens)]
      (if (= view :first-person)
          (do
            (when (not figure.lens-was) (set figure.lens-was angle))
            (engine.set-camera-lens figure.eye-lens near far))
          (when figure.lens-was
            (engine.set-camera-lens figure.lens-was near far)
            (set figure.lens-was nil))))))

(fn show-body [figure on]
  "Blendet den eigenen Körper der Figur in der Ego-Ansicht ein (on wahr) oder aus; in der Verfolgeransicht ist er
  immer zu sehen. Ohne eigenes Modell geschieht nichts."
  (set figure.shown (if on true false))
  (when figure.body
    (engine.set-visible figure.body (or (= figure.view :third-person) figure.shown))))

(fn figure [thing options]
  "Macht die Entity (oder das Thing) zur Spielfigur und liefert ihre Steuerung: eine Tabelle, die das Spiel in
  engine.state aufbewahrt und jeden Schritt an step gibt."
  (let [o (or options {})
        entity (if (= (type thing) :number) thing thing.entity)
        height (or o.height 1.8)
        speed (or o.speed 4.5)
        jump (or o.jump-speed 5)
        place (slot entity)
        result (Figure entity (or o.radius 0.35) height speed (or o.run-speed 7.5) jump
                       (or o.air-control 2) (or o.step-height 0.35) (or o.max-slope 45)
                       (- (or o.eye-height 1.6) (* 0.5 height)) (or o.distance 4.5)
                       (or o.yaw (if place (. rotation-y place) 0)) (or o.pitch -0.25)
                       (if place (. position-y place) 0) nearest :third-person nil o.animations 0
                       :stand height (or o.eye-height 1.6) false (or o.climb-speed 2.5) o.paces nil nil
                       0 0 1 0 (or o.lean-reach 0.45) (or o.lean-drop 0.08) (math.rad (or o.lean-roll 8))
                       (or o.lean-speed 4) 0 o.lean-node 0 o.lean-head
                       0 0 0
                       o.eye-node (or o.eye-follow :all) (or o.eye-rate 12)
                       (or (and o.eye-shift (. o.eye-shift 1)) 0) (or (and o.eye-shift (. o.eye-shift 2)) 0)
                       (or (and o.eye-shift (. o.eye-shift 3)) 0) o.lens nil
                       (if (and o.eye-node (not= o.show-body false)) true false) nil nil nil false nil false
                       o.narrow-steps
                       (graphs.graph-for o.graph o.animations default-graph) (= o.root-motion true) nil)]
    (when (and o.settle place)
      (let [x (. position-x place) y (. position-y place) z (. position-z place)
            floor (engine.floor-under x y z o.depth entity)]
        (when floor
          (engine.set-position entity x (+ floor (* 0.5 height)) z)
          (set result.eye (. position-y place)))))
    (engine.body-capsule entity result.radius result.height)
    (engine.set-nav-character-kind entity :figure)
    (engine.set-character entity result.step-height result.max-slope result.narrow-steps)
    ;; Ein eigenes Modell statt der Kapsel: Es hängt an ihr, mit dem Ursprung (zwischen den Füßen) an ihrem Fuß.
    (when (and o.model place)
      (let [known (. bodies entity)
            body (if (and known (engine.alive? known)) known (engine.spawn o.model))]
        (when (not= body known)
          (engine.set-position body (. position-x place) (- (. position-y place) (* 0.5 height)) (. position-z place))
          (engine.set-rotation body 0 (. rotation-y place) 0)
          ;; :scale (PlayerFigure mit skalierter Entity): die Größe des Modells, bevor attach die Lage festhält.
          (when o.scale (engine.set-scale body o.scale))
          (engine.attach body entity)
          (tset bodies entity body)
          ;; Schon vor dem ersten Schritt die Haltung zeigen, auch hinter einem pausierten Titelmenü.
          ;; Der Animationsgraph wählt die Abläufe; bis zum ersten Schritt steht seine Uhr (die erste Wahl gilt dann
          ;; ohne Überblenden). Der Oberkörper (upper) ist lean-node, wenn :nodes ihn nicht nennt.
          (when result.graph
            (let [nodes (collect [k v (pairs (or o.nodes {}))] (values k v))]
              (when (and o.lean-node (= nodes.upper nil)) (set nodes.upper o.lean-node))
              (graphs.set-animation-graph body result.graph {:animations o.animations : nodes :driven true}))))
        ;; Auch gestürzt, also von der Kapsel gelöst, gehört das Modell zu ihrer Szene (material_users.fnl).
        (ct.inherit body entity)
        (set result.body body)))
    (set-view result (or o.view :third-person))
    (when (not= o.capture-mouse false) (engine.capture-mouse true))
    result))

(fn stance-height [tall radius stance]
  "Höhe der Kapsel in dieser Haltung; nie niedriger, als sie breit ist."
  (math.max (* 2 radius) (* tall (. stances stance 1))))

(fn upright [entity]
  "Stellt eine Figur aufrecht: Von der Drehung der Entity bleibt nur die um die Hochachse, gemessen an der Richtung,
  in die ihre Vorderseite (+z) zeigt. Liefert true, wenn sie geneigt war (um x oder z); dann meldet der Aufrufer."
  (let [place (slot entity)]
    (when place
      (let [x (. engine.rotation-x place)
            z (. engine.rotation-z place)]
        (when (or (not= x 0) (not= z 0))
          (let [y (. rotation-y place)
                cx (math.cos x)
                ;; Spalte z der Drehung (Gier, Nick, Roll): ihre waagerechte Richtung ist die Blickrichtung.
                heading (if (< (math.abs cx) 1e-6) y (math.atan2 (* (math.sin y) cx) (* (math.cos y) cx)))]
            (engine.set-rotation entity 0 heading 0)
            (< (* cx (math.cos z)) (- 1 1e-6))))))))

(fn fit-capsule [entity body radius old new step-height max-slope narrow-steps]
  "Gibt der Kapsel der Entity die Höhe new statt old, die Füße bleiben, wo sie sind; body ist das Modell, das an ihr
  hängt, oder nil. Soll sie höher werden und ist darüber kein Platz, geschieht nichts. Liefert, ob es geklappt hat."
  (let [place (slot entity)]
    (when place
      (let [x (. position-x place)
            y (. position-y place)
            z (. position-z place)
            blocked (and (> new old) (engine.raycast x y z 0 1 0 (- new (* 0.5 old)) entity))]
        (when (not blocked)
          (engine.body-capsule entity radius new)
          (engine.set-character entity step-height max-slope narrow-steps)
          (engine.set-position entity x (+ y (* 0.5 (- new old))) z)
          ;; Das Modell hängt mit dem Ursprung am Fuß der Kapsel; der liegt jetzt anders zu ihrer Mitte.
          (when body
            (engine.detach body)
            (engine.set-position body x (- y (* 0.5 old)) z)
            ;; Angehängtes folgt erst nach dem Skript: Seine vorige Drehung darf nicht in die neue Bindung eingehen.
            (engine.set-rotation body 0 (. rotation-y place) 0)
            (engine.attach body entity))
          true)))))

(method set-stance [(figure Figure) stance]
  "Haltung der Figur: :stand, :crouch oder :prone. Liefert, ob sie sie eingenommen hat (Aufrichten braucht Platz)."
  (when (not (. stances stance))
    (error (.. "set-stance: unbekannte Haltung " (tostring stance)) 2))
  (let [new (stance-height figure.tall figure.radius stance)]
    (if (= stance figure.stance)
        true
        (fit-capsule figure.entity figure.body figure.radius figure.height new figure.step-height figure.max-slope figure.narrow-steps)
        (do
          (set figure.height new)
          (set figure.stance stance)
          (set figure.eye-offset (- (* figure.eye-height (. stances stance 3)) (* 0.5 new)))
          true)
        false)))

;; Einstellungen, die configure unverändert in das gleichnamige Feld der Figur schreibt (step liest sie je Schritt).
(local plain-settings [:speed :run-speed :jump-speed :air-control :climb-speed :distance])

(fn configure [figure options]
  "Ändert Einstellungen einer laufenden Figur; options hat die Schlüssel von figure, was es nicht nennt, bleibt. Wirkt
  ab dem nächsten Schritt, ohne Blick, Haltung, Tempo oder Lage anzutasten: radius und height setzen die Kapsel neu
  (Füße bleiben; in der Hocke gilt der Anteil der Haltung), eye-height die Augen, step-height, max-slope, narrow-steps
  die Physik der Figur, view die Ansicht, capture-mouse den Zeiger. Was eine Kapsel braucht, die größer wird, als
  über ihr Platz ist, geschieht nicht. Liefert false nur dann (alles Übrige gilt), sonst true. Ein größerer
  Halbmesser prüft keinen Platz zur Seite (die Physik schiebt die Kapsel aus einer Wand). pitch und yaw sind der
  Blick zu Beginn: set-look."
  (each [_ key (ipairs plain-settings)]
    (let [value (. options key)]
      (when (not= value nil) (tset figure key value))))
  (when (not= options.narrow-steps nil) (set figure.narrow-steps options.narrow-steps))
  (when (not= options.step-height nil) (set figure.step-height options.step-height))
  (when (not= options.max-slope nil) (set figure.max-slope options.max-slope))
  (when (not= options.eye-height nil) (set figure.eye-height options.eye-height))
  (var fitted true)
  (local character? (or (not= options.step-height nil) (not= options.max-slope nil) (not= options.narrow-steps nil)))
  (if (or (not= options.radius nil) (not= options.height nil))
      (let [radius (or options.radius figure.radius)
            tall (or options.height figure.tall)
            new (stance-height tall radius figure.stance)]
        (if (fit-capsule figure.entity figure.body radius figure.height new figure.step-height figure.max-slope
                         figure.narrow-steps)
            (do (set figure.radius radius)
                (set figure.tall tall)
                (set figure.height new))
            (do (set fitted false)
                ;; Die Kapsel bleibt; Stufen und Neigung gelten trotzdem.
                (when character?
                  (engine.set-character figure.entity figure.step-height figure.max-slope figure.narrow-steps)))))
      character?
      (engine.set-character figure.entity figure.step-height figure.max-slope figure.narrow-steps))
  ;; Die Augen über der Mitte der Kapsel, wie set-stance sie setzt (nur wenn Augenhöhe oder Kapsel sich ändern).
  (when (or (not= options.eye-height nil) (not= options.radius nil) (not= options.height nil))
    (set figure.eye-offset (- (* figure.eye-height (. stances figure.stance 3)) (* 0.5 figure.height))))
  (when (and options.view (not= options.view figure.view))
    (set-view figure options.view)
    ;; Angehalten ist der eigene Körper auch aus den eigenen Augen zu sehen (set-control).
    (when (and figure.body (= figure.control false)) (engine.set-visible figure.body true)))
  (when (not= options.capture-mouse nil) (engine.capture-mouse (not= options.capture-mouse false)))
  fitted)

(fn set-lean [figure wish]
  "Wie weit sich die Figur zur Seite lehnen soll: -1 ganz links, 0 aufrecht, 1 ganz rechts. Bleibt bis zum nächsten
  Aufruf; step führt figure.lean weich nach."
  (set figure.lean-wish (math.max -1 (math.min 1 (or wish 0)))))

(fn set-look [figure yaw pitch]
  "Setzt den Blick der Figur als Winkel im Bogenmaß: yaw um die Hochachse (0 blickt entlang +z, positiv nach links,
  wie die Drehung einer Entity), pitch nach oben (begrenzt kurz vor senkrecht). Ohne einen der Werte bleibt er. Eine
  laufende Rückkehr nach einem Stoß (kick) endet."
  (when yaw (set figure.yaw yaw))
  (when pitch (set figure.pitch (math.max (- pitch-limit) (math.min pitch-limit pitch))))
  (set figure.kick-up 0)
  (set figure.kick-side 0)
  (set figure.kick-left 0))

(fn look-at [figure x y z]
  "Richtet den Blick der Figur auf den Ort (x, y, z), vom Augpunkt über der Mitte ihrer Kapsel aus. Wahr, wenn es
  ging (falsch: Es gibt die Figur nicht mehr, oder der Ort ist ihr Augpunkt)."
  (let [place (slot figure.entity)]
    (if (not place)
        false
        (let [dx (- x (. position-x place))
              dy (- y (+ (. position-y place) figure.eye-offset))
              dz (- z (. position-z place))
              flat (math.sqrt (+ (* dx dx) (* dz dz)))]
          (if (and (< flat 1e-6) (< (math.abs dy) 1e-6))
              false
              (do
                ;; Senkrecht über oder unter ihr bleibt die Richtung im Grundriss, wie sie ist.
                (set-look figure (and (>= flat 1e-6) (math.atan2 dx dz)) (math.atan2 dy flat))
                true))))))

(method face [(figure Figure) target other]
  "Richtet den Blick der Figur waagerecht sofort in eine Richtung (aus den eigenen Augen dreht sie sich mit): ein
  Winkel wie am Npc, wie yaw und wie die Drehung einer Entity (Bogenmaß, 0 entlang +z, positiv nach links), ein Ort
  (x, z), [x z], {:x :z} oder ein Thing. Die Neigung bleibt; nil tut nichts. Liefert die Richtung (figure.yaw) im
  Bereich (-π, π], oder nil ohne gültiges Ziel."
  (let [place (slot figure.entity)
        kind (type target)]
    (when (and place (not= target nil))
      (if (and (= kind :number) (= other nil))
          ;; Im Bereich (-π, π], auch für Winkel außerhalb (etwa eine gelesene Drehung über π).
          (do (set-look figure (math.atan2 (math.sin target) (math.cos target)) nil)
              figure.yaw)
          (let [pitch figure.pitch
                y (+ (. position-y place) figure.eye-offset)]
            (var x nil)
            (var z nil)
            (if (= kind :number)
                (do (set x target) (set z other))
                (and (= kind :table) (not= target.entity nil))
                (let [(tx _ tz) (position target)] (set x tx) (set z tz))
                (= kind :table)
                (do (set x (or (. target 1) target.x)) (set z (or (. target 2) target.z))))
            (when (and x z (look-at figure x y z))
              (set-look figure nil pitch)
              ;; Im Bereich (-π, π]: auch für ein Ziel genau über oder unter der Figur, wo look-at den Blick im
              ;; Grundriss lässt.
              (math.atan2 (math.sin figure.yaw) (math.cos figure.yaw))))))))

(fn kick [figure up side back]
  "Ein Stoß auf den Blick (Rückstoß): sofort um up nach oben und um side zur Seite (Bogenmaß; side positiv dreht
  nach links), danach kehrt der Blick über back Sekunden (Vorgabe 0.25) zurück; mit back 0 bleibt er. Die Eingabe
  des Spielers gilt währenddessen weiter (step)."
  (let [before figure.pitch
        pitch (math.max (- pitch-limit) (math.min pitch-limit (+ before (or up 0))))
        turn (or side 0)
        time (if (= back nil) kick-return back)]
    (set figure.pitch pitch)
    (set figure.yaw (+ figure.yaw turn))
    (when (> time 0)
      ;; Gemerkt wird, was wirklich dazukam (an der Grenze des Blicks weniger).
      (set figure.kick-up (+ figure.kick-up (- pitch before)))
      (set figure.kick-side (+ figure.kick-side turn))
      (set figure.kick-left time))))

(fn settle-kick [figure dt turned raised]
  "Ein Schritt der Rückkehr nach einem Stoß. turned und raised sind die Eingabe des Spielers in diesem Schritt: Was
  dem Stoß entgegensteuert, zählt als Rückkehr, statt den Blick unter seinen Ausgangspunkt zu ziehen."
  (let [up figure.kick-up
        side figure.kick-side]
    (when (< (* up raised) 0)
      (set figure.kick-up (if (> up 0) (math.max 0 (+ up raised)) (math.min 0 (+ up raised)))))
    (when (< (* side turned) 0)
      (set figure.kick-side (if (> side 0) (math.max 0 (+ side turned)) (math.min 0 (+ side turned)))))
    (let [share (math.min 1 (/ dt figure.kick-left))
          back-up (* figure.kick-up share)
          back-side (* figure.kick-side share)]
      (set figure.pitch (math.max (- pitch-limit) (math.min pitch-limit (- figure.pitch back-up))))
      (set figure.yaw (- figure.yaw back-side))
      (set figure.kick-up (- figure.kick-up back-up))
      (set figure.kick-side (- figure.kick-side back-side))
      (set figure.kick-left (- figure.kick-left dt))
      ;; Fertig: die Zeit ist um, oder der Spieler hat alles ausgeglichen.
      (when (or (<= figure.kick-left 1e-9) (>= share 1) (and (= figure.kick-up 0) (= figure.kick-side 0)))
        (set figure.kick-up 0)
        (set figure.kick-side 0)
        (set figure.kick-left 0)))))

(fn eye-camera [figure place x z fx fz dx dy dz dt]
  "Setzt die Kamera an den Knoten figure.eye-node des eigenen Modells (Ego-Ansicht). Die Lage des Knotens kommt aus
  der Pose dieses Schritts im Raum des Modells und wird dorthin gelegt, wo das Modell nach dem Schritt steht: an den
  Fuß der Kapsel, gedreht wie sie (jetzt steht es noch, wo die Kapsel vor dem Schritt war). Liefert, ob es den
  Knoten gab; sonst setzt der Aufrufer die Kamera wie ohne ihn."
  (let [body figure.body
        spot (slot body)
        (nx ny nz) (engine.node-position body figure.eye-node)]
    (if (not (and spot nx))
        (do
          (set figure.eye-found false)
          false)
        (let [was (. rotation-y spot)
              sin-was (math.sin was)
              cos-was (math.cos was)
              bx (- nx (. position-x spot))
              bz (- nz (. position-z spot))
              ;; Im Raum des Modells: rechts, hoch, voraus (ohne dessen Drehung um die Hochachse).
              raw-x (- (* bx cos-was) (* bz sin-was))
              raw-y (- ny (. position-y spot))
              raw-z (+ (* bx sin-was) (* bz cos-was))
              follow figure.eye-follow
              ;; fit-capsule hängt das Modell ohne eigene Drehung an die Kapsel.
              now (. rotation-y place)
              sin-now (math.sin now)
              cos-now (math.cos now)
              foot (- (. position-y place) (* 0.5 figure.height))]
          (set figure.eye-found true)
          (if (= follow :smooth)
              (let [share (if figure.eye-x (math.min 1 (* figure.eye-rate dt)) 1)]
                (set figure.eye-x (+ (or figure.eye-x raw-x) (* share (- raw-x (or figure.eye-x raw-x)))))
                (set figure.eye-y (+ (or figure.eye-y raw-y) (* share (- raw-y (or figure.eye-y raw-y)))))
                (set figure.eye-z (+ (or figure.eye-z raw-z) (* share (- raw-z (or figure.eye-z raw-z))))))
              (= follow :height)
              (do
                (set figure.eye-x 0)
                (set figure.eye-y raw-y)
                (set figure.eye-z 0))
              (do
                (set figure.eye-x raw-x)
                (set figure.eye-y raw-y)
                (set figure.eye-z raw-z)))
          (let [lx figure.eye-x
                lz figure.eye-z
                ;; Ohne lean-node bleibt das Modell beim Lehnen aufrecht: Dann wandert das Auge wie sonst zur Seite.
                shift (if figure.lean-node 0 figure.lean-shift)
                share (if (= figure.lean-reach 0) 0 (/ shift figure.lean-reach))
                right (+ figure.eye-right shift)
                ahead figure.eye-ahead
                ex (+ x (* lx cos-now) (* lz sin-now) (- (* fz right)) (* ahead dx))
                ey (+ foot figure.eye-y figure.eye-up (- (* figure.lean-drop share share)) (* ahead dy))
                ez (+ z (- (* lz cos-now) (* lx sin-now)) (* fx right) (* ahead dz))]
            (engine.set-camera ex ey ez (+ ex dx) (+ ey dy) (+ ez dz))
            true)))))

(fn lean-room [entity x y z ux uy uz reach]
  "Wie weit es vom Punkt (x, y, z) in Richtung (ux, uy, uz) frei ist: die Entfernung des ersten festen Körpers, ohne
  Treffer bis reach eine große Zahl."
  (if (engine.raycast x y z ux uy uz reach entity)
      (. ray-hit 0)
      1e9))

(fn head-span [body head side pivot ahead heading]
  "Wie weit der Knoten head in der Pose vom Punkt (side, pivot, ahead) entfernt ist, quer zur Blickrichtung des Modells (heading) gemessen: der Radius, mit
  dem eine Neigung um die Längsachse den Kopf zur Seite trägt. nil ohne den Knoten."
  (let [(hx hy hz) (engine.node-position body head)]
    (when hx
      (let [dx (- hx side)
            dy (- hy pivot)
            dz (- hz ahead)
            along (+ (* dx (math.sin heading)) (* dz (math.cos heading)))]
        (math.sqrt (math.max 0 (- (+ (* dx dx) (* dy dy) (* dz dz)) (* along along))))))))

(fn lean-body [figure heading]
  "Neigt den Oberkörper des Modells der Figur zum Stand ihres Lehnens (figure.lean-shift): ab dem Knoten
  figure.lean-node um den Winkel, der den Kopf (auf Augenhöhe über dem Knoten; mit figure.lean-head dieser
  Knoten) so weit zur Seite bringt wie den Blickpunkt. heading ist die Drehung der Figur; quer
  zu ihr zählt der Weg. Der Winkel ist der Parameter lean des Animationsgraphen und gilt im selben Schritt."
  (let [body figure.body
        shift figure.lean-shift]
    (if (= shift 0)
        (set figure.lean-tilt 0)
        (let [(side pivot ahead) (engine.node-position body figure.lean-node)]
          (when pivot
            (let [span (or (and figure.lean-head (head-span body figure.lean-head side pivot ahead heading))
                           (- figure.eye pivot))
                  above (math.max 0.2 span)
                  ;; Das Modell blickt entlang seiner Drehung; aus den eigenen Augen ist das die Blickrichtung.
                  aside (* shift (math.cos (- figure.yaw heading)))
                  tilt (math.asin (math.max (- lean-steepest) (math.min lean-steepest (/ aside above))))]
              (set figure.lean-tilt tilt)))))
    (graphs.set-animation-parameter body :lean figure.lean-tilt)
    (graphs.apply-animation-parameters body)))

(fn natural-pace [paces gait fallback]
  "Das Tempo, für das der Ablauf der Gangart gait gemacht ist: aus paces, sonst fallback."
  (or (and paces (. paces gait)) fallback))

(fn follow-root [body place dt grounded]
  "Mischt den Weg der Wurzel des letzten Schritts (animation_graphs.root-motion) in die Geschwindigkeit der
  Kapsel am Platz place: waagerecht (1 − share) · bisher + Weg / dt, gedreht wie die Kapsel (Modelle blicken +z);
  senkrecht nur am Boden und nur mit Weg in y (ein Stoß nach oben, danach Schwerkraft: die Höhe eines Bogens folgt die
  Kapsel nicht); die Gier dreht die Kapsel mit. Liefert dyaw oder nil."
  (let [(dx dy dz dyaw share) (graphs.root-motion body)]
    (when (and share (> dt 0))
      (let [turn (. rotation-y place)
            c (math.cos turn)
            s (math.sin turn)
            keep (- 1 (math.min 1 share))]
        (tset velocity-x place (+ (* keep (. velocity-x place)) (/ (+ (* dx c) (* dz s)) dt)))
        (tset velocity-z place (+ (* keep (. velocity-z place)) (/ (- (* dz c) (* dx s)) dt)))
        (when (and grounded (not= dy 0))
          (tset velocity-y place (+ (* keep (. velocity-y place)) (/ dy dt))))
        (when (not= dyaw 0)
          (tset rotation-y place (+ turn dyaw)))
        dyaw))))

(fn control-value [on name] (if on (value name) 0))
(fn control-down? [on name] (and on (down? name)))
(fn control-pressed? [on name] (and on (pressed? name)))

(method set-control [(figure Figure) on]
  "Hält die Steuerung der Figur an (on false oder nil) oder übergibt sie wieder (true). Angehalten liest step keine Eingabe
  (Gehen, Laufen, Springen, Ducken, Blick) und setzt die Kamera nicht (das Spiel führt sie); die Figur bleibt Körper der
  Welt wie ohne Tastendruck: Sie bremst am Boden, fällt, wird getragen und geschoben, der Graph geht in die Ruhe. Blick
  und Haltung bleiben, wie sie waren; beim Übernehmen setzt der nächste Schritt die Kamera von dort. Angehalten ist der
  eigene Körper auch in der Ego-Ansicht zu sehen. Liefert on."
  (let [control (if on true false)
        was (not= figure.control false)]
    (when (and (not control) (not= figure.roll 0))
      ;; Die Neigung des Lehnens gehört der Kamera der Figur, nicht der des Spiels.
      (set figure.roll 0)
      (engine.set-camera-roll 0))
    ;; Aus den eigenen Augen ist der Körper sonst unsichtbar; angehalten sieht die Kamera des Spiels ihn von außen
    ;; (Tod, Zuschauer). Beim Übernehmen gilt wieder, was Ansicht und show-body sagen (ein show-body des Spiels bleibt).
    (when (and figure.body (not= control was))
      (engine.set-visible figure.body (or (not control) (= figure.view :third-person) figure.shown)))
    (set figure.control control)
    control))

(method step [(figure Figure) dt]
  "Ein Schritt der Steuerung: Eingabe lesen, Figur bewegen, Kamera setzen."
  (let [entity figure.entity
        place (slot entity)
        ;; Mit angehaltener Steuerung (set-control) liest der Schritt keine Eingabe und führt die Kamera nicht;
        ;; die Figur bleibt Körper der Welt (wie ohne Tastendruck).
        on (not= figure.control false)]
    (when (control-pressed? on :crouch)
      (set-stance figure (if (= figure.stance :crouch) :stand :crouch)))
    (when (control-pressed? on :prone)
      (set-stance figure (if (= figure.stance :prone) :stand :prone)))
    (when place
      ;; Ist der Blick je Bild an, nennt die Steuerung der Engine in jedem Schritt neu die Empfindlichkeit, die ihr
      ;; Schritt für die Maus wirklich anwendet (die freigegebenen Quellen der Blickachse, Vorzeichen eingeschlossen),
      ;; und die Neigungsgrenze. Dann dreht sich das Bild zwischen zwei Schritten schon mit der Maus, der Schritt
      ;; verbraucht sie trotzdem. Ist die Aktion gesperrt (respect-ui, Menü), ist sie 0; eine ausgesetzte Steuerung
      ;; nennt nichts, dann gilt ihre Angabe nicht mehr und das Bild springt nicht zurück.
      (when (and on (engine.camera-look-per-frame?))
        (let [(gain-x _) (mouse-gain :look-x)
              (_ gain-y) (mouse-gain :look-y)]
          (engine.set-camera-look-sensitivity gain-x gain-y pitch-limit)))
      (set figure.yaw (+ figure.yaw (control-value on :look-x) (* dt (control-value on :turn-x))))
      (set figure.pitch (math.max (- pitch-limit)
                                  (math.min pitch-limit (+ figure.pitch (control-value on :look-y) (* dt (control-value on :turn-y))))))
      ;; Nach einem Stoß (kick) kehrt der Blick zurück; wer nie gestoßen wird, kommt hier nicht vorbei.
      (when (> figure.kick-left 0)
        (settle-kick figure dt (+ (control-value on :look-x) (* dt (control-value on :turn-x))) (+ (control-value on :look-y) (* dt (control-value on :turn-y)))))
      ;; Vorn ist (fx, fz) entlang des Blicks, rechts (−fz, fx).
      (let [fx (math.sin figure.yaw)
            fz (math.cos figure.yaw)
            right (control-value on :move-x)
            ahead (control-value on :move-y)
            size (math.sqrt (+ (* right right) (* ahead ahead)))
            upright (= figure.stance :stand)
            pace (if (and upright (control-down? on :run)) figure.run-speed (* figure.speed (. stances figure.stance 2)))
            ;; Schräg ist nicht schneller als geradeaus.
            factor (if (> size 1) (/ pace size) pace)
            wish-x (* factor (- (* ahead fx) (* right fz)))
            wish-z (* factor (+ (* right fx) (* ahead fz)))
            grounded (engine.grounded? entity)
            ;; Auf der Leiter, außer wer unten steht und rückwärts geht.
            climbing (and (engine.climbing? entity) (not (and grounded (<= ahead 0))))
            ;; Am Boden folgt die Figur der Eingabe sofort, in der Luft nur allmählich.
            grip (if (or grounded climbing) 1 (math.min 1 (* figure.air-control dt)))
            ;; Auf der Leiter geht es langsam zur Seite und nach vorn (oben auf den Boden), nicht zurück (sonst
            ;; verließe, wer hinabsteigt, die Leiter); hinauf und hinab mit dem Tempo des Kletterns.
            share (/ (* 0.4 figure.climb-speed) (math.max factor 0.1))
            forward (math.max ahead 0)
            goal-x (if climbing (* share factor (- (* forward fx) (* right fz))) wish-x)
            goal-z (if climbing (* share factor (+ (* right fx) (* forward fz))) wish-z)
            vx (. velocity-x place)
            vz (. velocity-z place)]
        (tset velocity-x place (+ vx (* grip (- goal-x vx))))
        (tset velocity-z place (+ vz (* grip (- goal-z vz))))
        (when climbing
          (tset velocity-y place (* figure.climb-speed (math.max -1 (math.min 1 ahead)))))
        (when (and grounded upright (not climbing) (> figure.jump-speed 0) (control-pressed? on :jump))
          (tset velocity-y place figure.jump-speed))
        ;; Der Bewegungsablauf folgt dem, was die Figur tut: Der Animationsgraph wählt und blendet über; die
        ;; Steuerung setzt nur seine Parameter.
        (when (and figure.body figure.graph)
          (set figure.air-time (if grounded 0 (+ figure.air-time dt)))
          (let [body figure.body
                ;; Mit :root-motion setzt follow-root die Geschwindigkeit selbst; aus ihr
                ;; gelesen, hielte sich das Gehen ohne Eingabe für immer. Dann zählt der Wunsch der Eingabe (wie npcs).
                speed (if figure.root-motion
                          (math.sqrt (+ (* goal-x goal-x) (* goal-z goal-z)))
                          (math.sqrt (+ (* vx vx) (* vz vz))))
                here-x (. position-x place)
                here-z (. position-z place)
                step-x (- here-x (or figure.last-x here-x))
                step-z (- here-z (or figure.last-z here-z))
                moved (if (> dt 0) (/ (math.sqrt (+ (* step-x step-x) (* step-z step-z))) dt) speed)
                low-pace (* figure.speed (. stances figure.stance 2))
                p figure.paces]
            (set figure.starting false)
            (set figure.last-x here-x)
            (set figure.last-z here-z)
            (graphs.set-animation-parameter body :speed speed)
            ;; Mit :root-motion ist der Weg der des Ablaufs: das gewollte Tempo, nicht der Weg seit dem letzten Schritt.
            (graphs.set-animation-parameter body :pace (if figure.root-motion speed (math.min moved speed)))
            (graphs.set-animation-parameter body :air-time figure.air-time)
            (graphs.set-animation-parameter body :air-grace air-grace)
            (graphs.set-animation-parameter body :run-gate (* 0.5 (+ figure.speed figure.run-speed)))
            (graphs.set-animation-parameter body :climbing (if climbing true false))
            (graphs.set-animation-parameter body :stance figure.stance)
            (graphs.set-animation-parameter body :walk-pace (natural-pace p :walk figure.speed))
            (graphs.set-animation-parameter body :run-pace (natural-pace p :run figure.run-speed))
            (graphs.set-animation-parameter body :sneak-pace (natural-pace p :sneak low-pace))
            (graphs.set-animation-parameter body :crawl-pace (natural-pace p :crawl low-pace))
            (graphs.advance-animation-graph body dt)
            ;; Mit :root-motion folgt die Kapsel dem Weg der Wurzel (Unity „Apply Root Motion“): Der Anteil
            ;; share der Pose, der Weg trägt, ersetzt die Eingabe; die Physik bleibt zuständig (Stufen, Wände).
            (when figure.root-motion
              (let [dyaw (follow-root body place dt grounded)]
                ;; Die Gier des Ablaufs (turn=y) geht auch in den Blick, wo die Blickrichtung die Figur dreht (eigene
                ;; Augen, face-view); in der Verfolgeransicht dreht die Eingabe sie in die Gehrichtung.
                (when (and dyaw (or (= figure.view :first-person) figure.face-view))
                  (set figure.yaw (+ figure.yaw dyaw)))))))
        ;; Die Figur blickt, wohin sie geht (Modelle blicken entlang +z); aus den eigenen Augen, wohin sie sieht.
        (if (= figure.view :first-person)
            (tset rotation-y place figure.yaw)
            (or figure.face-view (and figure.lean-node figure.body (not= figure.lean 0)))
            ;; Beim Zielen blickt sie auch von außen gesehen dorthin, wohin die Kamera sieht, und geht seitwärts.
            (let [current (. rotation-y place)
                  gap (- (% (+ (- figure.yaw current) math.pi) full-turn) math.pi)]
              (tset rotation-y place (+ current (* gap (math.min 1 (* 14 dt))))))
            (when (> size 0.1)
              (let [target (math.atan2 wish-x wish-z)
                    current (. rotation-y place)
                    gap (- (% (+ (- target current) math.pi) full-turn) math.pi)]
                (tset rotation-y place (+ current (* gap (math.min 1 (* 12 dt))))))))
        (let [x (. position-x place)
              z (. position-z place)
              level (+ (. position-y place) figure.eye-offset)
              gap (- level figure.eye)
              cos-pitch (math.cos figure.pitch)
              dx (* fx cos-pitch)
              dy (math.sin figure.pitch)
              dz (* fz cos-pitch)]
          ;; Die Augenhöhe folgt Stufen weich, damit das Bild beim Steigen nicht ruckt; Fallen und Springen sofort.
          (set figure.eye (if (and grounded (< (math.abs gap) 0.6))
                              (+ figure.eye (* gap (math.min 1 (* 18 dt))))
                              level))
          ;; Lehnen: den Wert nachführen, die Weite an Wänden begrenzen, Blickpunkt und Neigung daraus. Ohne Lehnen
          ;; bleibt dieser Teil unberührt.
          (when (or (not= figure.lean 0) (not= figure.lean-wish 0))
            (let [wish (* figure.lean-wish (. stances figure.stance 4))
                  pace (* figure.lean-speed dt)
                  lean (if (> wish figure.lean)
                           (math.min wish (+ figure.lean pace))
                           (math.max wish (- figure.lean pace)))
                  ;; Weich an beiden Enden: Die Kurve läuft bei -1 und 1 flach aus.
                  eased (* lean (- 1.5 (* 0.5 lean lean)))
                  aside (* figure.lean-reach eased)
                  down (* figure.lean-drop eased eased)
                  away (math.sqrt (+ (* aside aside) (* down down)))]
              (set figure.lean lean)
              (if (< away 1e-4)
                  (do
                    (set figure.lean-free 1)
                    (set figure.lean-shift 0))
                  (let [ux (/ (* (- fz) aside) away)
                        uy (/ (- down) away)
                        uz (/ (* fx aside) away)
                        ;; Waagerecht nach vorn, für die beiden Strahlen neben dem mittleren.
                        ax (* fx lean-head)
                        az (* fz lean-head)
                        reach (+ away lean-gap)
                        clear (math.min (lean-room entity x figure.eye z ux uy uz reach)
                                        (lean-room entity (+ x ax) figure.eye (+ z az) ux uy uz reach)
                                        (lean-room entity (- x ax) figure.eye (- z az) ux uy uz reach))
                        room (math.max 0 (math.min 1 (/ (- clear lean-gap) away)))
                        ;; Zum gewünschten Abstand hin zügig enger und gemächlich weiter, nie sprunghaft; näher als
                        ;; der Mindestabstand aber nie, auch nicht für einen Schritt.
                        eased-free (if (< room figure.lean-free)
                                       (math.max room (- figure.lean-free (* lean-squeeze dt)))
                                       (math.min room (+ figure.lean-free (* lean-release dt))))
                        free (math.min eased-free (math.max 0 (/ (- clear lean-least) away)))
                        shift (* aside free)]
                    (set figure.lean-free free)
                    (set figure.lean-shift shift)))))
          ;; Das Modell neigt den Oberkörper mit, wenn die Figur einen Knoten dafür nennt; wer nie lehnt, ruft nichts.
          (when (and figure.body figure.lean-node
                     (or (not= figure.lean-shift 0) (not= figure.lean-tilt 0)))
            (lean-body figure (. rotation-y place)))
          ;; Die Neigung der Kamera folgt dem Lehnen nur aus den eigenen Augen; gesetzt wird sie nur, wenn sie sich
          ;; ändert (wer nie lehnt, ruft set-camera-roll nie).
          (let [share (if (= figure.lean-reach 0) 0 (/ figure.lean-shift figure.lean-reach))
                roll (if (= figure.view :first-person) (* figure.lean-roll share) 0)]
            (when (and on (not= roll figure.roll))
              (set figure.roll roll)
              (engine.set-camera-roll roll)))
          (if (not on)
              nil
              (and (= figure.view :first-person) figure.eye-node figure.body
                   (eye-camera figure place x z fx fz dx dy dz dt))
              nil
              (and (= figure.view :first-person) (not= figure.lean-shift 0))
              (let [shift figure.lean-shift
                    share (/ shift figure.lean-reach)
                    ex (- x (* fz shift))
                    ey (- figure.eye (* figure.lean-drop share share))
                    ez (+ z (* fx shift))]
                (engine.set-camera ex ey ez (+ ex dx) (+ ey dy) (+ ez dz)))
              (= figure.view :first-person)
              (engine.set-camera x figure.eye z (+ x dx) (+ figure.eye dy) (+ z dz))
              (let [struck (engine.raycast x figure.eye z (- dx) (- dy) (- dz) (+ figure.distance wall-gap) entity)
                    free (if struck (math.max nearest (- (. ray-hit 0) wall-gap)) figure.distance)
                    ;; Heran sofort, damit nie eine Wand vor der Figur steht; zurück gemächlich.
                    reach (if (< free figure.reach) free
                              (+ figure.reach (* (- free figure.reach) (math.min 1 (* 5 dt)))))]
                (set figure.reach reach)
                (engine.set-camera (- x (* dx reach)) (- figure.eye (* dy reach)) (- z (* dz reach))
                                   x figure.eye z))))))))

(fn spectator [options]
  "Eine freie Kamera zum Besichtigen: x, y, z (Ort), yaw, pitch (Blick im Bogenmaß; yaw 0 blickt entlang +z, positiv
  nach links, wie an der Figur), speed (Vorgabe 6)."
  (let [o (or options {})]
    (when (not= o.capture-mouse false) (engine.capture-mouse true))
    (Spectator (or o.x 0) (or o.y 2) (or o.z 0) (or o.yaw 0) (or o.pitch 0) (or o.speed 6))))

(method step [(camera Spectator) dt]
  "Ein Schritt der freien Kamera: Eingabe lesen, fliegen, Kamera setzen."
  (set camera.yaw (+ camera.yaw (value :look-x) (* dt (value :turn-x))))
  (set camera.pitch (math.max (- pitch-limit)
                              (math.min pitch-limit (+ camera.pitch (value :look-y) (* dt (value :turn-y))))))
  (let [fx (math.sin camera.yaw)
        fz (math.cos camera.yaw)
        cos-pitch (math.cos camera.pitch)
        dx (* fx cos-pitch)
        dy (math.sin camera.pitch)
        dz (* fz cos-pitch)
        pace (* dt camera.speed (if (down? :run) 4 1))
        ahead (* pace (value :move-y))
        aside (* pace (value :move-x))]
    (set camera.x (+ camera.x (* ahead dx) (- (* aside fz))))
    (set camera.y (+ camera.y (* ahead dy) (* pace (value :rise))))
    (set camera.z (+ camera.z (* ahead dz) (* aside fx)))
    (engine.set-camera camera.x camera.y camera.z (+ camera.x dx) (+ camera.y dy) (+ camera.z dz))))

{: Character : Figure : Spectator : bind-defaults : figure : spectator : step : set-view : set-stance : fit-capsule : stance-height
 : follow-root : upright : set-control
 : stances : set-lean : set-look : look-at : face : kick : show-body
 : configure}
