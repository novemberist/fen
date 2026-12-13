;; Gliederpuppen: Eine Figur mit bewegtem Modell fällt als Kette gelenkig verbundener Körper zu Boden, behält dabei
;; den Schwung ihrer Bewegung, nimmt einen Stoß auf, bleibt liegen und kostet dann nichts mehr.
;;
;;   (local {: puppet : collapse : settled? : freeze : rise : step-puppets} (require :puppets))
;;   (local {: release} (require :scenes))
;;   (set state.doll (puppet figure))            ; figure: die Entity mit dem Modell (oder ein Thing); noch fällt nichts
;;   (collapse state.doll [0 0 150] [x y z])     ; umschalten vom Ablauf auf die Puppe, mit einem Stoß am Ort x y z
;;   (collapse state.doll [0 0 150] [x y z] {:clip "Sterben" :after 0.4}) ; erst Ablauf, dann Puppe und Stoß
;;   (flinch state.doll "Unterarm links" [0 0 3] [x y z] {:time 0.35}) ; kurzer Treffer, die Figur bleibt stehen
;;   (step-puppets dt)                           ; in update: friert ein, was eine Weile ruhig liegt
;;   (settled? state.doll)                       ; liegt sie ruhig?
;;   (freeze state.doll)                         ; sofort einfrieren
;;   (rise state.doll)                           ; sie steht wieder auf, lose oder eingefroren; step-puppets führt es
;;                                               ; zu Ende, danach folgt sie wieder ihrem Ablauf und kann erneut fallen
;;   (release state.doll)                        ; die Puppe aufgeben: Glieder und Gelenke gehen, die Pose bleibt stehen
;;
;; Welche Knoten Glieder werden, steht als Daten: zuerst in den Eigenschaften der Knoten aus der Datei (in Blender
;; eigene Eigenschaften des Objekts), sonst in einer Vorlage nach Knotennamen (human, für Figuren wie walker.glb). Was
;; die Datei sagt, hat Vorrang vor der Vorlage. Knoten, die es im Modell nicht gibt oder die keinen Quader haben (leere
;; Knoten, siehe engine.node-box), werden übergangen; eine unbekannte Eigenschaft in einer Vorlage ist ein Fehler, in
;; einer Datei eine Zeile im Terminal.
;;
;; Die Eigenschaften eines Glieds:
;;   limb          true: Der Knoten wird ein Glied (in der Vorlage ist jeder Eintrag eines; false in der Datei nimmt
;;                 einen Knoten aus)
;;   shape         :capsule (Vorgabe; entlang der längsten Achse des Quaders am Knoten) oder :box
;;   joint         Gelenk zum nächsten Glied über ihm im Gerüst: :cone (Vorgabe), :hinge oder :ball
;;   swing, twist  Kegelgelenk: Schwenk aus der Ruhelage und Verdrehung in Grad (Vorgabe 60 und 30)
;;   tilt          Kegelgelenk: [um-x um-z], die Kegelachse im Raum des Körpers des Elternglieds gekippt (Grad)
;;   axis          :from-clips: Scharnierachse aus Abläufen. Sonst [x y z] im Raum des Knotens: Scharnierachse
;;                 (Vorgabe 1 0 0), beim Kegelgelenk die Richtung des Glieds (Vorgabe: vom Gelenk zur Mitte des Quaders)
;;   limits        :from-clips: Anschläge aus den Abläufen, mit margin Grad Spielraum (Vorgabe 5)
;;   low, high     Scharnier: Anschläge in Grad, 0 ist die Ruhelage des Gerüsts
;;   friction      Gelenkreibung statt der Vorgabe der Puppe (siehe unten)
;;   weight        Faktor auf die Masse, die das Glied nach seinem Volumen bekäme (Vorgabe 1)
;;   parent        Name des Knotens des Elternglieds, wenn es nicht das nächste Glied über ihm im Gerüst sein soll
;;
;; Einstellungen für (puppet figure einstellungen), alle freiwillig:
;;   mass          Gesamtmasse (Vorgabe 75), nach Volumen auf die Glieder verteilt; benachbarte höchstens 1 : 8
;;   template      Vorlage für Knoten ohne Angaben in der Datei (Vorgabe human); false: nur die Datei
;;   friction      Gelenkreibung als Anteil des Moments, mit dem die Schwerkraft das Glied an seinem Gelenk dreht,
;;                 wenn es waagerecht absteht (Vorgabe 0.25)
;;   speed, spin   Grenzen der Glieder: Tempo (Vorgabe 12) und Drehung in Bogenmaß pro Sekunde (Vorgabe 30)
;;   grip, bounce  Reibung und Rückprall der Glieder (Vorgabe 0.8 und 0)
;;   inertia       Faktor auf die Trägheit der Glieder gegen Drehen (Vorgabe 2: ruhiger)
;;   round         jede Trägheit eines Glieds ist mindestens dieser Anteil seiner größten (Vorgabe 0.5; 0: wie die
;;                 Form es ergibt): Dünne Glieder drehen sonst um ihre eigene Achse fast ohne Widerstand
;;   drag, spin-drag  Dämpfung der Glieder: der Anteil ihres Tempos und ihrer Drehung, den sie je Sekunde verlieren
;;                 (Vorgabe 0.3 und 3)
;;   freeze        nach so vielen Sekunden Schlaf friert die Puppe von selbst ein (Vorgabe 3; false: nie, sie bleibt
;;                 lose, lässt sich schieben und nimmt Stöße auf, bis jemand freeze ruft)
;;   patience      spätestens so viele Sekunden nach dem Umschalten friert sie ein, auch ohne zu schlafen, sobald
;;                 kein Glied schneller ist als 0,5 m/s (Vorgabe 12; false: nie; mit freeze false gilt sie nur,
;;                 wenn sie ausdrücklich genannt ist). Manche Lage kommt nicht zur Ruhe
;;   reference     Name eines Bewegungsablaufs, dessen Anfang die Bezugspose der Gelenke ist (Winkel 0 der Anschläge,
;;                 Achse der Kegel); ohne Angabe die Ruhelage des Gerüsts. Für Dateien, deren Ruhelage keine
;;                 brauchbare Haltung ist (walker.glb ruht in der letzten Pose seines letzten Ablaufs)
;;
;;   impacts       Mindesttempo der Aufprallmeldungen je Glied (m/s); ohne Angabe oder false: aus
;;
;;   rise          Einstellungen fürs Aufstehen (siehe unten), wenn (rise doll) keine eigenen nennt
;;
;; Aufstehen: (rise doll einstellungen) stellt die Figur unter das Becken der Liegenden (ihr erstes Glied), mit der
;; Blickrichtung, die sich aus dessen Lage ergibt, wählt den Ablauf nach der Lage (liegt sie auf dem Rücken oder auf
;; dem Bauch) und lässt die Pose von der, in der sie liegt, in diesen Ablauf übergehen (engine.release-pose), ohne
;; Sprung. Ist der Ablauf zu Ende, folgt der fürs Stehen, und die Puppe ist wieder :posed. Liefert die Lage (:back
;; oder :front) oder nil, wenn sie nicht liegt. Einstellungen, alle freiwillig:
;;   back, front   Namen der Abläufe aus Rücken- und aus Bauchlage (Vorgabe "Aufstehen Rücken", "Aufstehen Bauch").
;;                 Sie beginnen liegend mit dem Becken über dem Ursprung des Modells, auf dem Rücken mit dem Kopf
;;                 nach -z, auf dem Bauch mit dem Kopf nach +z
;;   after         der Ablauf danach, in Schleife (Vorgabe "Stehen"; false: keiner)
;;   blend         Dauer des Übergangs aus der liegenden Pose in den Ablauf, in Sekunden (Vorgabe 0.6)
;; Hat das Modell den Ablauf für die Lage nicht, geht die Pose geradewegs in den Ablauf after über (dann über
;; wenigstens eine Sekunde): Die Figur richtet sich auf wie ein Brett, steht am Ende aber richtig.
;;
;; Ein Puppet ist ein Thing: entity ist die Figur, (position doll) ihr Ort (der ihres ersten Glieds, des Beckens).
;; Hängt die Figur an einer anderen Entity (an der Kapsel einer Spielfigur), löst collapse sie; die Kapsel räumt
;; weg, wer sie angelegt hat. Eingefroren hat die Puppe keine Körper mehr: Sie lässt sich nicht mehr schieben und
;; steht niemandem im Weg.
;;
;; Spielstand: (snapshots.capture doll) liefert den Abzug der Figur samt der Pose, in der sie liegt (snapshots.fnl);
;; (snapshots.restore doll abzug) legt ihn über eine frisch angelegte Puppe: Sie liegt danach eingefroren da, auch
;; wenn sie beim Speichern lose war, und kann aufstehen. Wer erst die Figur zurücksetzt (auch mit dem Abzug einer
;; Szene) und dann (puppet figure) ruft, bekommt ebenfalls eine eingefrorene Puppe.
;;
;; Animationsgraph: Hat die Figur einen (Spielfigur, NPCs), ruht er, sobald die Puppe übernimmt (collapse, rise):
;; Der Ablauf seines Zielzustands läuft in play weiter, die Glieder nehmen dessen Schwung mit, Aufstehen und der Ablauf
;; danach laufen über play. Zurück gibt ihn animation_graphs.resume-animation-graph (npcs.revive tut das).
(import-macros {: generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local graphs (require :animation_graphs))
(local {: Thing} (require :things))
(local ct (require :component_types))
(local {: release} (require :scenes))
(local {: sorted-keys} (require :keys))

;; entity: die Figur. plan: die Glieder als Liste von Beschreibungen (Eltern vor Kindern). limbs: je Eintrag von
;; plan die Entity des Glieds oder false. joints: die Nummern der Gelenke. group: die Gruppe der Körperwelt.
;; stage: :posed (Ablauf), :collapsing (wartet auf die Ablaufgrenze), :loose (fällt oder liegt), :frozen,
;; :rising (steht auf), :flinching und :returning (kurzer Ausschlag). transition trägt dabei Wurzel, Restzeit,
;; Federwerte, Blendzeit und Elternanker. calm: Sekunden
;; Schlaf am Stück; awake: wie lange sie zuletzt wach war; age: Sekunden seit dem Umschalten. rising: beim Aufstehen
;; die Nummer des Ablaufs dafür (oder false) und after die des Ablaufs danach. transition: ausstehender
;; Übergang (clip, after, impulse, at), sonst false.
(mutable-struct Puppet Thing [entity plan limbs joints group stage calm awake age options rising after transition])

(generic flinch [doll & rest])
(generic collapse [doll & rest])
(generic settled? [doll])
(generic freeze [doll])
(generic rise [doll & rest])

;; Vorlage für Figuren mit den Knotennamen der Testfiguren, ohne Angaben in der Datei: der Walker (Becken, Kopf,
;; Arme, Beine; ohne Knie und Ellbogen) und Figuren mit Ober- und Unterarm, Ober- und Unterschenkel.
(local human
  {"Becken" {:shape :box}
   "Rumpf" {:shape :box :joint :cone :swing 30 :twist 25}
   "Kopf" {:shape :box :joint :cone :swing 40 :twist 45}
   "Arm links" {:joint :cone :swing 100 :twist 60 :tilt [-20 55]}
   "Arm rechts" {:joint :cone :swing 100 :twist 60 :tilt [-20 -55]}
   "Bein links" {:joint :cone :swing 60 :twist 25 :tilt [-30 10]}
   "Bein rechts" {:joint :cone :swing 60 :twist 25 :tilt [-30 -10]}
   "Oberarm links" {:joint :cone :swing 100 :twist 60 :tilt [-20 55]}
   "Oberarm rechts" {:joint :cone :swing 100 :twist 60 :tilt [-20 -55]}
   "Unterarm links" {:joint :hinge :axis [1 0 0] :low -140 :high 0}
   "Unterarm rechts" {:joint :hinge :axis [1 0 0] :low -140 :high 0}
   "Oberschenkel links" {:joint :cone :swing 60 :twist 25 :tilt [-30 10]}
   "Oberschenkel rechts" {:joint :cone :swing 60 :twist 25 :tilt [-30 -10]}
   "Unterschenkel links" {:joint :hinge :axis [1 0 0] :low 0 :high 140}
   "Unterschenkel rechts" {:joint :hinge :axis [1 0 0] :low 0 :high 140}})

;; Was eine Beschreibung nennen darf, und wie der Text aus einer Datei zu lesen ist.
(local known {:limb :flag :shape :name :joint :name :swing :number :twist :number :tilt :numbers :axis :numbers
              :low :number :high :number :friction :number :weight :number :parent :text :limits :name :margin :number})
(fn finite? [value]
  (and (= (type value) :number) (= value value) (< (math.abs value) math.huge)))

(local shapes {:capsule true :box true})
(local joints {:cone true :hinge true :ball true})

;; Alle Puppen und die Nummern der Gruppen. Die Gruppen zählen von oben herab, damit sie denen eines Spiels, das von
;; 1 an zählt, nicht in die Quere kommen; freie Nummern werden wiederverwendet.
(local all (or (rawget _G :__engine-puppets)
               (let [fresh {:list [] :free [] :next 131072}]
                 (rawset _G :__engine-puppets fresh)
                 fresh)))

(engine.on-clear :puppets (fn []
                            (engine.empty-table all.list)
                            (engine.empty-table all.free)
                            (when all.pending (engine.empty-table all.pending))
                            (set all.next 131072)))

(fn take-group []
  (if (> (length all.free) 0)
      (table.remove all.free)
      (let [group all.next]
        (set all.next (- all.next 1))
        group)))

(fn read-value [key text]
  "Der Wert einer Eigenschaft aus der Datei (Text) in der Art, die known für key nennt."
  (case (. known key)
    :flag (and (not= text "false") (not= text "0") (not= text ""))
    :number (tonumber text)
    :numbers (if (= text "from-clips") :from-clips (icollect [number (text:gmatch "[^%s,]+")] (tonumber number)))
    :name (text:lower)
    _ text))

(fn check-entry [name entry]
  "Bricht mit einer Meldung ab, wenn die Beschreibung etwas nennt, das es nicht gibt."
  (each [key value (pairs entry)]
    (when (not (. known key))
      (error (.. "puppets: unbekannte Eigenschaft " (tostring key) " am Glied „" name "“") 0))
    (when (and (= key :shape) (not (. shapes value)))
      (error (.. "puppets: unbekannte Form " (tostring value) " am Glied „" name "“ (capsule, box)") 0))
    (when (and (= key :joint) (not (. joints value)))
      (error (.. "puppets: unbekanntes Gelenk " (tostring value) " am Glied „" name "“ (cone, hinge, ball)") 0))))

(fn describe [node template]
  "Die Beschreibung des Glieds an einem Knoten: die der Vorlage, darüber die Eigenschaften aus der Datei. nil, wenn
  der Knoten kein Glied ist."
  (let [given (and template (. template node.name))
        entry {}]
    (var limb? (not= given nil))
    (when given
      (check-entry node.name given)
      (each [key value (pairs given)]
        (tset entry key value)))
    (each [key text (pairs node.properties)]
      (if (= key :limb)
          (set limb? (read-value :limb text))
          (. known key)
          (tset entry key (read-value key text))))
    (when limb?
      ;; Unbekanntes an einem Glied aus der Datei ist kein Fehler (ein Objekt in Blender trägt auch anderes), aber
      ;; eine Zeile wert: Meist ist es ein Tippfehler. Kommt das Glied aus der Vorlage, gehören die Eigenschaften des
      ;; Knotens einem anderen und bleiben still.
      ;; Nach Namen geordnet, damit die Ausgabe in jedem Lauf dieselbe ist.
      (when (not given)
        (each [_ key (ipairs (sorted-keys node.properties))]
          (when (and (not (. known key)) (not= key :billboard))
            (print (.. "puppets: Eigenschaft " key " am Knoten „" node.name "“ kenne ich nicht")))))
      (check-entry node.name entry)
      (set entry.name node.name)
      entry)))

(fn make-plan [figure template reference]
  "Die Glieder der Figur als Liste von Beschreibungen, Eltern vor Kindern; jede nennt in above die Stelle ihres
  Elternglieds in der Liste (das nächste Glied über ihr im Gerüst, oder das mit dem Namen aus parent)."
  (let [nodes (engine.model-nodes figure)
        plan []
        place {}]
    (each [index node (ipairs nodes)]
      (let [entry (describe node template)]
        ;; Ein Knoten ohne Quader (ein leerer Knoten) hat keine Maße für ein Glied.
        (when (and entry (engine.node-box figure node.name))
          (let [(lx ly lz hx hy hz) (engine.node-box figure node.name)
                a (* 0.5 (- hx lx)) b (* 0.5 (- hy ly)) c (* 0.5 (- hz lz))
                long (math.max a b c)
                radius (* 0.5 (- (+ a b c) long))]
            (set entry.volume (if (= entry.shape :box) (* 8 a b c)
                                  (+ (* math.pi radius radius 2 (math.max (- long radius) 0.001))
                                     (* (/ 4 3) math.pi radius radius radius)))))
          (var above nil)
          (var cursor node.parent)
          (while (and cursor (not above))
            (set above (. place cursor))
            (set cursor (. nodes cursor :parent)))
          (table.insert plan entry)
          (tset place index (length plan))
          (set entry.above above))))
    ;; Ein ausdrücklich genanntes Elternglied.
    (each [_ entry (ipairs plan)]
      (when entry.parent
        (each [index other (ipairs plan)]
          (when (= other.name entry.parent) (set entry.above index)))))
    ;; Nur ausdrücklich angeforderte Scharniere werden gemessen. Das Ergebnis bleibt im Plan; connect liest Zahlen.
    (each [_ entry (ipairs plan)]
      (when (or (= entry.axis :from-clips) (= entry.limits :from-clips))
        (when (or (not= entry.joint :hinge) (not entry.above))
          (error (.. "puppets: from-clips braucht ein Scharnier mit Elternglied an „" entry.name "“") 0))
        (let [fixed (if (= entry.axis :from-clips) nil (or entry.axis [1 0 0]))
              (x y z low high) (engine.hinge-from-clips figure entry.name (. plan entry.above :name)
                                        (or reference 0) (and fixed (. fixed 1)) (and fixed (. fixed 2)) (and fixed (. fixed 3)))
              margin (or entry.margin 5)]
          (when (not x)
            (error (.. "puppets: keine Drehachse in den Abläufen an „" entry.name "“") 0))
          (when (or (not (finite? margin)) (< margin 0))
            (error "puppets: margin muss eine endliche, nicht negative Gradzahl sein" 0))
          (set entry.axis [x y z])
          (when (= entry.limits :from-clips)
            (set entry.low (- low margin))
            (set entry.high (+ high margin)))
          (print (string.format "puppets: Scharnier %s axis %.6f %.6f %.6f low %.3f high %.3f Grad"
                                entry.name x y z (or entry.low low) (or entry.high high))))))
    plan))

(var restore-transition nil)

(fn puppet [figure options]
  "Bereitet die Figur (Entity oder Thing mit bewegtem Modell) als Gliederpuppe vor und liefert ein Puppet; noch
  fällt nichts (collapse). nil, wenn das Modell keine Glieder hergibt."
  (let [entity (if (= (type figure) :table) figure.entity figure)
        o (or options {})
        plan (make-plan entity (if (= o.template false) nil (or o.template human))
                        (and o.reference (engine.find-animation entity o.reference)))]
    (when (> (length plan) 0)
      ;; Eine Figur, deren Pose schon steht (aus einem Spielstand zurückgelesen), ist eine eingefrorene Puppe.
      (let [doll (Puppet entity plan [] [] 0 (if (engine.pose-held? entity) :frozen :posed) 0 0 0 o false false false)]
        (table.insert all.list doll)
        (when (and all.pending (. all.pending entity))
          (restore-transition entity (. all.pending entity))
          (tset all.pending entity nil))
        doll))))

(fn volume [limb entry]
  "Rauminhalt des Körpers eines Glieds."
  (let [(half-x half-y half-z) (engine.body-half limb)]
    (if (= entry.shape :box)
        (* 8 half-x half-y half-z)
        ;; Kapsel: Radius, halbe Strecke, Radius.
        (+ (* math.pi half-x half-x 2 half-y) (* (/ 4 3) math.pi half-x half-x half-x)))))

(fn share-mass [doll partial?]
  "Verteilt die Gesamtmasse nach dem Volumen der Glieder; wo ein Glied weniger als ein Achtel seines Nachbarn am
  Gelenk wöge, bekommt es dieses Achtel. Liefert die Massen je Glied."
  (let [masses []]
    (var total 0)
    (var scale-volume 1)
    (when partial?
      (each [index entry (ipairs doll.plan)]
        (when (and (. doll.limbs index) (> entry.volume 1e-12))
          (set scale-volume (/ (volume (. doll.limbs index) entry) entry.volume)))))
    (each [index entry (ipairs doll.plan)]
      (let [limb (. doll.limbs index)
            mass (if limb (* (volume limb entry) (or entry.weight 1))
                     partial? (* entry.volume scale-volume (or entry.weight 1)) 0)]
        (tset masses index mass)
        (set total (+ total mass))))
    (for [_ 1 4]
      (each [index entry (ipairs doll.plan)]
        (let [above entry.above]
          (when (and above (> (. masses index) 0) (> (. masses above) 0))
            (tset masses index (math.max (. masses index) (/ (. masses above) 8)))
            (tset masses above (math.max (. masses above) (/ (. masses index) 8)))))))
    (var sum 0)
    (each [_ mass (ipairs masses)]
      (set sum (+ sum mass)))
    (each [index mass (ipairs masses)]
      (tset masses index (* mass (/ (or doll.options.mass 75) (math.max sum 1e-9)))))
    masses))

(fn connect [doll index entry masses]
  "Das Gelenk des Glieds an der Stelle index zu seinem Elternglied, mit Grenzen und Reibung."
  (let [o doll.options
        limb (. doll.limbs index)
        kind (or entry.joint :cone)
        (lx ly lz hx hy hz) (engine.node-box doll.entity entry.name)
        ;; Vom Gelenk (dem Ursprung des Knotens) zur Mitte des Glieds.
        cx (* 0.5 (+ lx hx))
        cy (* 0.5 (+ ly hy))
        cz (* 0.5 (+ lz hz))
        reach (math.sqrt (+ (* cx cx) (* cy cy) (* cz cz)))
        axis (or entry.axis (if (= kind :hinge) [1 0 0] (> reach 1e-6) [(/ cx reach) (/ cy reach) (/ cz reach)] [0 1 0]))
        reference (and o.reference (engine.find-animation doll.entity o.reference))
        joint (engine.limb-joint doll.entity entry.name (. doll.plan entry.above :name) kind
                                 (. axis 1) (. axis 2) (. axis 3) reference)]
    (when joint
      (table.insert doll.joints joint)
      (if (= kind :cone)
          (engine.set-joint-cone joint (or entry.swing 60) (or entry.twist 30)
                                 (or (and entry.tilt (. entry.tilt 1)) 0) (or (and entry.tilt (. entry.tilt 2)) 0))
          (and (= kind :hinge) (or entry.low entry.high))
          (engine.set-joint-limits joint (or entry.low -180) (or entry.high 180)))
      ;; Reibung: ein Anteil des Moments, mit dem die Schwerkraft das waagerecht abstehende Glied am Gelenk dreht.
      (engine.set-joint-friction joint (or entry.friction
                                           (* (or o.friction 0.25) (. masses index) 9.81 (math.max reach 0.05)))))))

(fn nearest-limb [doll x y z]
  "Das Glied, dessen Mitte dem Ort am nächsten liegt."
  (var best nil)
  (var best-distance math.huge)
  (each [_ limb (ipairs doll.limbs)]
    (when (and limb (not (and (= doll.stage :flinching) (= limb doll.transition.anchor))))
      (let [place (engine.slot limb)
            dx (- (. engine.position-x place) x)
            dy (- (. engine.position-y place) y)
            dz (- (. engine.position-z place) z)
            distance (+ (* dx dx) (* dy dy) (* dz dz))]
        (when (< distance best-distance)
          (set best limb)
          (set best-distance distance)))))
  best)

(fn push [doll impulse at]
  "Ein Stoß (Masse mal Geschwindigkeit) am Ort at auf das nächste Glied; ohne Ort auf die Mitte des ersten."
  (let [limb (if at (nearest-limb doll (. at 1) (. at 2) (. at 3)) (. doll.limbs (if (= doll.stage :flinching) doll.transition.root 1)))]
    (when limb
      (let [place (engine.slot limb)]
        (engine.apply-impulse limb (. impulse 1) (. impulse 2) (. impulse 3)
                              (if at (. at 1) (. engine.position-x place)) (if at (. at 2) (. engine.position-y place))
                              (if at (. at 3) (. engine.position-z place)))))))

(fn loosen [doll impulse at]
  "Schaltet vom Bewegungsablauf auf die Puppe um: Jedes Glied bekommt seinen Körper mit dem Schwung, den es im
  Ablauf gerade hat, und von da an führt die Physik. Mit impulse [x y z] kommt ein Stoß (Masse mal Geschwindigkeit)
  dazu, am Ort at [x y z] (auf das nächste Glied; ohne Ort auf das Becken). Auf eine Puppe, die schon fällt oder
  liegt, wirkt nur der Stoß; eine eingefrorene rührt sich nicht mehr. Eine, die gerade aufsteht, fällt aus der
  Pose, die sie dabei hat (ohne Schwung aus dem Ablauf). Liefert, ob sie jetzt lose ist."
  (when (or (= doll.stage :posed) (= doll.stage :rising) (= doll.stage :flinching) (= doll.stage :returning))
    ;; Die Puppe übernimmt: Ein Animationsgraph ruht, play führt den Ablauf weiter (Schwung der Glieder).
    (graphs.suspend-animation-graph doll.entity)
    (when (or (= doll.stage :flinching) (= doll.stage :returning))
      ;; Erst die aktuelle Teilpose übernehmen; vorhandene Körper und ihr Schwung bleiben erhalten.
      (engine.puppet-partial doll.entity "")
      (each [_ joint (ipairs doll.joints)] (engine.remove-joint joint))
      (engine.empty-table doll.joints)
      (each [_ limb (ipairs doll.limbs)]
        (when limb (engine.set-gravity-scale limb 1)))
      (set doll.transition false))
    (let [o doll.options
          figure doll.entity]
      (when (= doll.group 0) (set doll.group (take-group)))
      (each [index entry (ipairs doll.plan)]
        (when (not (. doll.limbs index))
          (tset doll.limbs index (or (engine.limb figure entry.name (or entry.shape :capsule) 1) false))))
      ;; Erst jetzt lösen: Die Glieder haben die Bewegung dessen mitbekommen, woran die Figur hing.
      (when engine.attached-pairs
        ;; Die Szene, zu der sie jetzt gehört, bleibt auch der Liegenden (material_users.fnl).
        ;; Prüfungen ohne Engine kennen attached-pairs nicht.
        (let [parents (collect [child parent (string.gmatch (engine.attached-pairs) "(%-?%d+) (%-?%d+)")]
                        (values (tonumber child) (tonumber parent)))]
          (ct.inherit figure figure (fn [entity] (. parents entity)))))
      (engine.detach figure)
      (let [masses (share-mass doll)]
        (each [index entry (ipairs doll.plan)]
          (let [limb (. doll.limbs index)]
            (when limb
              (engine.set-mass limb (. masses index))
              (engine.set-body-material limb (or o.bounce 0) (or o.grip 0.8))
              (engine.set-body-limits limb (or o.speed 12) (math.deg (or o.spin 30)))
              (engine.set-body-inertia limb (or o.inertia 2) (or o.round 0.5))
              (engine.set-body-damping limb (or o.drag 0.3) (or o.spin-drag 3))
              (engine.set-body-group limb doll.group)
              (when (and o.impacts (not= o.impacts false)) (engine.set-body-impacts limb o.impacts)))))
        ;; Gelenke von der Wurzel her: Die Körperwelt löst sie in dieser Reihenfolge.
        (each [index entry (ipairs doll.plan)]
          (when (and (. doll.limbs index) entry.above (. doll.limbs entry.above))
            (connect doll index entry masses))))
      (set doll.calm 0)
      (set doll.awake 0)
      (set doll.age 0)
      (set doll.stage :loose)))
  (when (and (= doll.stage :loose) impulse)
    (push doll impulse at))
  (= doll.stage :loose))

(fn copy-vector [vector]
  (when vector [(. vector 1) (. vector 2) (. vector 3)]))

(method collapse [(doll Puppet) impulse at given]
  "Ohne given sofort. Mit {:clip Name :after Sekunden} läuft dieser Ablauf von vorn mit Tempo 1
  bis after (einschließlich Ereignissen), dann übernimmt die Puppe seinen gemessenen Schwung und den Stoß.
  Das Modell bleibt am Trefferort, die Spielfigurkapsel geht. Liefert, ob sie bereits lose ist."
  (if (and given (= doll.stage :posed))
      (let [figure doll.entity
            clip (and (= (type given.clip) :string) (engine.find-animation figure given.clip))
            after given.after]
        (when (or (not clip) (<= clip 0) (not (finite? after)) (< after 0)
                   (> after (engine.animation-duration figure clip)))
          (error "puppets: collapse braucht einen vorhandenen clip und after zwischen 0 und seiner Dauer" 0))
        ;; Ein Animationsgraph ruht, der Sterbeablauf kommt über play (nichts überdeckt die gemessene Pose).
        (graphs.suspend-animation-graph figure)
        (engine.play figure given.clip false)
        (engine.set-animation-speed figure 1)
        (when (engine.puppet-delay figure after)
          (set doll.transition {:clip given.clip :after (engine.animation-boundary figure) :impulse (copy-vector impulse) :at (copy-vector at)})
          (set doll.stage :collapsing)
          (when (= after 0)
            (set doll.stage :posed)
            (loosen doll impulse at)
            (engine.set-animation-speed figure 0)
            (set doll.transition false)))
        (= doll.stage :loose))
      (= doll.stage :collapsing)
      false
      (loosen doll impulse at)))

(fn puppet-of [entity]
  "Die vorbereitete Puppe an dieser Entity, oder nil."
  (var found nil)
  (each [_ doll (ipairs all.list) &until found]
    (when (= doll.entity entity) (set found doll)))
  found)

(fn capture-transition [entity]
  "Nur während des neuen Übergangs: schlichte Kopie für den Entity-Abzug (auch in Szenen und NPC-Spielständen)."
  (let [doll (puppet-of entity)
        transition (if doll (and (= doll.stage :collapsing) doll.transition)
                       (and all.pending (. all.pending entity)))]
    (when transition
      {:clip transition.clip :after transition.after :impulse (copy-vector transition.impulse)
       :at (copy-vector transition.at)})))

(fn vector? [vector]
  (or (= vector nil) (and (= (type vector) :table) (= (length vector) 3)
                          (finite? (. vector 1)) (finite? (. vector 2)) (finite? (. vector 3)))))

(set restore-transition (fn [entity data]
  "Stellt nur den ausstehenden Übergang zurück; Pose und Ablaufzeit kommen zuerst aus dem Entity-Abzug.
  Ist die Puppe noch nicht angelegt, merkt die Schicht den Stand bis puppet. Alte Abzüge bleiben unverändert."
  (let [doll (puppet-of entity)
        clip (and (= (type data) :table) (= (type data.clip) :string) (engine.find-animation entity data.clip))]
    (when all.pending (tset all.pending entity nil))
    (when doll
      (set doll.transition false)
      (when (= doll.stage :collapsing) (set doll.stage :posed)))
    (when (and clip (> clip 0) (= clip (engine.current-animation entity))
               (finite? data.after) (>= data.after 0) (>= data.after (- (engine.animation-time entity) 1e-6))
               (<= data.after (engine.animation-duration entity clip)) (vector? data.impulse) (vector? data.at))
      (let [copy {:clip data.clip :after data.after :impulse (copy-vector data.impulse) :at (copy-vector data.at)}]
        (when (engine.puppet-delay entity data.after)
          (engine.set-animation-speed entity 1)
          (set copy.after (engine.animation-boundary entity))
          (if doll
              (do (set doll.transition copy) (set doll.stage :collapsing))
              (do
                (when (not all.pending) (set all.pending {}))
                (tset all.pending entity copy)))
          true))))))

(method settled? [(doll Puppet)]
  "Ob die Puppe ruhig liegt: eingefroren, oder alle Glieder schlafen (sie schlafen nur gemeinsam ein)."
  (if (= doll.stage :frozen)
      true
      (= doll.stage :loose)
      (do
        (var asleep true)
        (each [_ limb (ipairs doll.limbs)]
          (when (and limb (not (engine.asleep? limb))) (set asleep false)))
        asleep)
      false))

(fn dismantle [doll]
  "Gelenke und Körper gehen; die Pose bleibt stehen, wie sie in diesem Schritt ist."
  ;; Erst alle Knoten auf einmal lösen: So wird die ganze Pose festgehalten, solange noch jedes Glied zählt.
  (when (engine.alive? doll.entity) (engine.release-nodes doll.entity))
  (each [_ joint (ipairs doll.joints)]
    (engine.remove-joint joint))
  (each [index limb (ipairs doll.limbs)]
    (when (and limb (engine.alive? limb)) (engine.despawn limb))
    (tset doll.limbs index nil))
  (engine.empty-table doll.joints)
  (when (> doll.group 0)
    (table.insert all.free doll.group)
    (set doll.group 0)))

(fn below? [doll index root]
  "Ob das Glied index im Teilbaum root liegt (Eltern aus dem vorbereiteten Plan)."
  (var cursor index)
  (while (and cursor (not= cursor root)) (set cursor (. doll.plan cursor :above)))
  (= cursor root))

(fn common-root [doll first second]
  (var root first)
  (while (and root (not (below? doll second root))) (set root (. doll.plan root :above)))
  root)

(fn end-flinch [doll blend]
  "Körper entfernen und nur den betroffenen Teilbaum in die laufende Animation zurückgeben."
  (dismantle doll)
  (engine.release-pose doll.entity blend)
  (set doll.stage (if (> blend 0) :returning :posed))
  (when (= blend 0) (set doll.transition false)))

(method flinch [(doll Puppet) node impulse at given]
  "Kurzer physikalischer Ausschlag ab node (Gliedname). time 0,35 s, blend 0,12 s, stiffness 90 1/s²,
  damping 14 1/s. Weitere Treffer verlängern die Restzeit und addieren den Stoß; andere Äste vereinigen sich.
  Liefert false ohne Glied oder ohne am Rumpf hängenden gemeinsamen Teilbaum."
  (when (and (engine.alive? doll.entity) (or (= doll.stage :posed) (= doll.stage :flinching) (= doll.stage :returning)))
    (let [o (or given {})
          seconds (or o.time 0.35) blend (or o.blend 0.12)
          stiffness (or o.stiffness 90) damping (or o.damping 14)]
      (each [_ value (ipairs [seconds blend stiffness damping])]
        (when (or (not (finite? value)) (< value 0)) (error "puppets: flinch braucht endliche, nicht negative Einstellungen" 0)))
      (when (<= seconds 0) (error "puppets: flinch time muss positiv sein" 0))
      (var hit nil)
      (each [index entry (ipairs doll.plan)] (when (= entry.name node) (set hit index)))
      (let [active (or (= doll.stage :flinching) (= doll.stage :returning))
            root (and hit (if active (common-root doll doll.transition.root hit) hit))
            parent (and root (. doll.plan root :above))]
        (when parent
          (let [old (and active doll.transition)
                same (and (= doll.stage :flinching) (= old.root root))]
            (when (not same)
              (when (not (engine.puppet-partial doll.entity (. doll.plan root :name)))
                (error "puppets: kein Platz für die Teilpose" 0))
              (when (= doll.group 0) (set doll.group (take-group)))
              (each [_ joint (ipairs doll.joints)] (engine.remove-joint joint))
              (engine.empty-table doll.joints)
              ;; Auch nicht beteiligte Planstellen belegen: ipairs darf vor dem ersten Teilglied nicht enden.
              (each [index _ (ipairs doll.plan)]
                (when (= (. doll.limbs index) nil) (tset doll.limbs index false)))
              (each [index entry (ipairs doll.plan)]
                (when (or (= index parent) (below? doll index root))
                  (when (not (. doll.limbs index))
                    (tset doll.limbs index (or (engine.limb doll.entity entry.name (or entry.shape :capsule) 1) false)))))
              (let [masses (share-mass doll true)]
                (each [index entry (ipairs doll.plan)]
                  (let [limb (. doll.limbs index)]
                    (when limb
                      (engine.set-mass limb (if (= index parent) 0 (. masses index)))
                      (engine.set-gravity-scale limb 0)
                      (engine.set-body-group limb doll.group)
                      (engine.set-body-material limb (or doll.options.bounce 0) (or doll.options.grip 0.8))
                      (engine.set-body-limits limb (or doll.options.speed 12) (math.deg (or doll.options.spin 30)))
                      (engine.set-body-inertia limb (or doll.options.inertia 2) (or doll.options.round 0.5))
                      (engine.set-body-damping limb 0 0.1)
                      (when doll.options.impacts (engine.set-body-impacts limb doll.options.impacts)))))
                (each [index entry (ipairs doll.plan)]
                  (when (and (below? doll index root) (. doll.limbs index) entry.above (. doll.limbs entry.above))
                    (connect doll index entry masses)))))
            (set doll.transition {: root :remaining (+ seconds (if old (or old.remaining 0) 0))
                                  : blend : stiffness : damping :anchor (. doll.limbs parent)})
            (set doll.stage :flinching)
            (when (not same) (engine.puppet-spring doll.entity 0 0 (/ 1 60)))
            (when impulse (push doll impulse at))
            true))))))

(fn capture-flinch [entity]
  "Ein Spielstand merkt nur, dass eine kurze Trefferreaktion lief; nach Laden gilt die Animation."
  (let [doll (puppet-of entity)]
    (and doll (or (= doll.stage :flinching) (= doll.stage :returning)) true)))

(fn cancel-flinch [entity]
  "Vor dem Laden einer Entity auch ihre Teilkörper aufgeben, selbst beim Laden über eine Szene."
  (let [doll (puppet-of entity)]
    (when (and doll (capture-flinch entity)) (end-flinch doll 0))))

(method freeze [(doll Puppet)]
  "Friert eine lose Puppe ein: Gelenke und Körper gehen, die Pose bleibt stehen.
  Sie kostet danach nichts mehr, lässt sich aber auch nicht mehr schieben."
  (when (= doll.stage :loose)
    (dismantle doll)
    (set doll.stage :frozen)))

;; Vorgaben fürs Aufstehen.
(local rise-defaults {:back "Aufstehen Rücken" :front "Aufstehen Bauch" :after "Stehen" :blend 0.6})
;; So lange dauert der Übergang wenigstens, wenn das Modell keinen Ablauf zum Aufstehen hat.
(local plain-blend 1)

(fn setting [given doll key]
  "Eine Einstellung fürs Aufstehen: aus dem Aufruf, sonst aus den Einstellungen der Puppe, sonst die Vorgabe."
  (let [own doll.options.rise
        value (if (and given (not= (. given key) nil)) (. given key)
                  (and own (not= (. own key) nil)) (. own key)
                  (. rise-defaults key))]
    value))

(fn lie [doll]
  "Wie die Figur liegt, an ihrem ersten Glied (dem Becken) abgelesen: die Lage (:back, wenn seine Vorderseite nach
  oben zeigt, sonst :front), sein Ort x y z und die Richtung, in die sie nach dem Aufstehen blickt (Bogenmaß)."
  (let [(x y z) (engine.node-position doll.entity (. doll.plan 1 :name))
        m engine.node-values
        ;; Die y-Achse des Knotens zeigt zum Kopf, die z-Achse nach vorn.
        (up-x up-z front-x front-y front-z) (values (. m 4) (. m 6) (. m 8) (. m 9) (. m 10))
        side (if (> front-y 0) :back :front)
        flat (math.sqrt (+ (* up-x up-x) (* up-z up-z)))
        ;; Auf dem Rücken setzt sie sich zu den Füßen hin auf, auf dem Bauch stemmt sie sich zum Kopf hin hoch.
        sign (if (= side :back) -1 1)
        ;; Steht das Becken fast aufrecht (sie sitzt, lehnt, hängt), zeigt seine Vorderseite die Richtung.
        heading (if (> flat 0.3)
                    (math.atan2 (* sign up-x) (* sign up-z))
                    (math.atan2 front-x front-z))]
    (values side x y z heading)))

(method rise [(doll Puppet) given]
  "Die liegende Puppe steht wieder auf, ob lose oder eingefroren: Glieder und Gelenke gehen, die Figur wird unter
  ihr Becken gestellt und blickt, wohin es zeigt, und ihre Pose geht aus der, in der sie liegt, in den Ablauf zum
  Aufstehen über (nach Lage: back oder front). step-puppets führt es zu Ende: Danach läuft der Ablauf after, die
  Puppe ist wieder :posed und kann erneut fallen. given: Einstellungen (back, front, after, blend), sonst die der
  Puppe unter rise. given.x/y/z wählen freiwillig einen zuvor geprüften Aufstehplatz (y: Boden). Liefert die Lage, aus der sie aufsteht (:back oder :front), oder nil, wenn sie nicht liegt."
  (when (and (or (= doll.stage :loose) (= doll.stage :frozen)) (engine.alive? doll.entity)
             (engine.pose-held? doll.entity))
    ;; Erst die Körper weg: Die Pose bleibt dabei stehen, und der Strahl nach dem Boden trifft kein eigenes Glied.
    (dismantle doll)
    ;; Aufstehen läuft über play (ein Animationsgraph der Figur ruht schon, seit sie fiel, oder ab hier).
    (graphs.suspend-animation-graph doll.entity)
    (let [figure doll.entity
          (side x y z heading) (lie doll)
          ;; Der Boden unter dem Becken; ohne Treffer liegt es so hoch über ihm wie ein liegendes.
          ground (if (engine.raycast x (+ y 0.3) z 0 -1 0 3 figure) (. engine.ray-hit 2) (- y 0.1))
          wanted (setting given doll side)
          after (setting given doll :after)
          clip (if wanted (engine.find-animation figure wanted) 0)
          next (if after (engine.find-animation figure after) 0)
          blend (setting given doll :blend)]
      (engine.set-animation-boundary figure -1)
      (engine.place-under-pose figure x ground z heading)

      (engine.place-under-pose figure (or (and given given.x) x) (or (and given given.y) ground)
                               (or (and given given.z) z) heading)
      (if (> clip 0)
          (engine.play figure wanted false)
          (> next 0)
          (engine.play figure after true)
          (engine.raw.engine_animation_play figure 0 false))
      (engine.set-animation-speed figure 1)
      (engine.release-pose figure (if (> clip 0) blend (math.max blend plain-blend)))
      (set doll.rising (if (> clip 0) clip false))
      (set doll.after (if (> next 0) after false))
      (set doll.stage :rising)
      side)))

(fn finish-rise [doll]
  "Ob das Aufstehen zu Ende ist: Die Pose kommt wieder ganz aus dem Ablauf, und der zum Aufstehen ist durch (oder
  jemand hat inzwischen einen anderen gestartet). Dann folgt der Ablauf danach, und die Puppe ist wieder :posed."
  (let [figure doll.entity]
    (when (and (not (engine.pose-held? figure))
               (or (not doll.rising)
                   (not= (engine.current-animation figure) doll.rising)
                   (>= (engine.animation-time figure) (- (engine.animation-duration figure doll.rising) 1e-4))))
      (when (and doll.rising doll.after (= (engine.current-animation figure) doll.rising))
        (engine.play figure doll.after true 0.2))
      (set doll.rising false)
      (set doll.after false)
      (set doll.stage :posed))))

(fn restore [doll numbers]
  "Setzt die Figur der Puppe auf einen Abzug aus snapshots.capture (snapshots.restore ruft das für ein Puppet): Was
  sie an Gliedern und Gelenken hat, geht vorher; liegt im Abzug eine Pose, ist sie danach eingefroren (auch wenn sie
  beim Speichern lose war), sonst folgt sie wieder ihrem Ablauf. Liefert, ob der Abzug passte."
  (when (or (= doll.stage :loose) (> (length doll.joints) 0))
    (dismantle doll))
  (let [ok ((. (require :snapshots) :restore) doll.entity numbers)]
    (when ok
      (set doll.rising false)
      (set doll.after false)
      (set doll.calm 0)
      (set doll.awake 0)
      (when (not doll.transition)
        (set doll.stage (if (engine.pose-held? doll.entity) :frozen :posed))))
    ok))

(fn capture-rise [doll]
  "Ergänzung beim Speichern einer aufstehenden Puppe: Ablauf danach und Quellpose samt exakter Übergangsuhr.
  Nur auf ausdrücklichen Aufruf; legt beim Speichern Tabellen an."
  (when (= doll.stage :rising)
    (let [buffer (engine.pose-transition doll.entity)
          count (+ 4 (* 12 (. buffer 1)))
          numbers []]
      (when (= (. buffer 0) 1)
        (for [index 0 (- count 1)] (tset numbers (+ index 1) (. buffer index)))
        {: numbers :rising doll.rising :after doll.after}))))

(fn restore-rise [doll data]
  "Setzt nach dem Entity-Abzug den laufenden Übergang zurück, ohne rise neu zu beginnen. Falsch bei fremdem Stand."
  (when (and (= (type data) :table) (= (type data.numbers) :table)
             (or (= data.rising false) (and (= (type data.rising) :number) (> data.rising 0)))
             (or (= data.after false) (= (type data.after) :string)))
    (let [numbers data.numbers
          count (length numbers)]
      (when (and (>= count 4) (<= count (engine.pose-transition-capacity)) (= (type (. numbers 2)) :number)
                 (= count (+ 4 (* 12 (. numbers 2))))
                 (<= count (+ 4 (* 12 (length (engine.model-nodes doll.entity))))))
        (var valid true)
        (each [_ number (ipairs numbers)]
          (when (or (not= (type number) :number) (not= number number) (>= (math.abs number) 1e6))
            (set valid false)))
        (when valid
          (let [buffer (engine.pose-transition doll.entity)]
            (for [index 1 count] (tset buffer (- index 1) (. numbers index)))
            (when (engine.restore-pose-transition doll.entity count)
              (set doll.rising data.rising)
              (set doll.after data.after)
              (set doll.stage :rising)
              true)))))))

(method release [(doll Puppet)]
  "Gibt die Puppe auf: Was die Schicht angelegt hat (Glieder, Gelenke), geht; die Figur bleibt mit der Pose stehen,
  die sie gerade hat."
  (when (or (= doll.stage :flinching) (= doll.stage :returning))
    (engine.puppet-partial doll.entity "")
    (set doll.transition false))
  (when (= doll.stage :collapsing)
    (engine.set-animation-boundary doll.entity -1)
    (engine.set-animation-speed doll.entity 0)
    (set doll.transition false))
  (dismantle doll)
  (set doll.stage :frozen)
  (each [index candidate (ipairs all.list)]
    (when (= candidate doll) (table.remove all.list index))))

(fn slow? [doll]
  "Ob kein Glied schneller ist als ein halber Meter je Sekunde."
  (var slow true)
  (for [index 1 (length doll.plan)]
    (let [limb (. doll.limbs index)
          place (and limb (engine.slot limb))]
      (when place
        (let [x (. engine.velocity-x place)
              y (. engine.velocity-y place)
              z (. engine.velocity-z place)]
          (when (> (+ (* x x) (* y y) (* z z)) 0.25) (set slow false))))))
  slow)

;; So lange nach dem Umschalten friert eine Puppe spätestens ein.
(local patience 12)

(fn patience-of [options]
  "Nach wie vielen Sekunden die Puppe spätestens einfriert, oder false: nie. Wer das Einfrieren abschaltet
  (freeze false), bekommt auch diese Frist nur, wenn er sie nennt."
  (if (= options.patience false) false
      options.patience options.patience
      (= options.freeze false) false
      patience))

(fn set-puppet-impacts [doll minimum]
  "Schaltet Aufpralle für alle Glieder ein (Mindesttempo in m/s; false oder nil: aus), auch vor collapse."
  (set doll.options.impacts minimum)
  (each [_ limb (ipairs doll.limbs)]
    (when limb (engine.set-body-impacts limb minimum))))

(fn each-impact [doll callback]
  "Aufpralle dieser Puppe: callback doll node limb other speed x y z nx ny nz surface part.
  node ist der gespeicherte Knotenname; callback wird vorab angelegt, beim Lesen entstehen keine Tabellen."
  (let [count (engine.impact-count)]
    (for [index 1 count]
      (when (<= index (engine.impact-count))
        (let [(body other speed x y z nx ny nz surface part) (engine.impact index)]
          (each [at limb (ipairs doll.limbs)]
            (when (= body limb)
              (callback doll (. doll.plan at :name) limb other speed x y z nx ny nz surface part))))))))

(fn step-puppets [dt]
  "Einmal je update: Lose Puppen, die lange genug schlafen, frieren ein; wer aufsteht, kommt an; Puppen, deren
  Figur es nicht mehr gibt, räumen ihre Glieder ab."
  (for [index (length all.list) 1 -1]
    (let [doll (. all.list index)]
      (if (not (engine.alive? doll.entity))
          (release doll)
          (= doll.stage :collapsing)
          (when (>= (engine.animation-time doll.entity) doll.transition.after)
            (let [transition doll.transition]
              (set doll.stage :posed)
              (loosen doll transition.impulse transition.at)
              (engine.set-animation-speed doll.entity 0)
              (set doll.transition false)))
          (= doll.stage :flinching)
          (do
            (set doll.transition.remaining (- doll.transition.remaining dt))
            (if (<= doll.transition.remaining 0)
                (end-flinch doll doll.transition.blend)
                (engine.puppet-spring doll.entity doll.transition.stiffness doll.transition.damping dt)))
          (= doll.stage :returning)
          (when (not (engine.pose-held? doll.entity))
            (set doll.transition false)
            (set doll.stage :posed))
          (= doll.stage :rising)
          (finish-rise doll)
          (= doll.stage :loose)
          (do
            (set doll.age (+ doll.age dt))
            (if (and (patience-of doll.options) (>= doll.age (patience-of doll.options)) (slow? doll))
                (freeze doll)
                (settled? doll)
                (do
                  (set doll.awake 0)
                  (set doll.calm (+ doll.calm dt))
                  (when (and (not= doll.options.freeze false) (>= doll.calm (or doll.options.freeze 3)))
                    (freeze doll)))
                ;; Schlafende sehen von Zeit zu Zeit kurz nach, ob sie noch aufliegen, und sind so lange wach: Das
                ;; zählt weiter als Schlaf. Erst wer länger wach bleibt, ist wieder unruhig.
                (do
                  (set doll.awake (+ doll.awake dt))
                  (if (> doll.awake 0.2)
                      (set doll.calm 0)
                      (set doll.calm (+ doll.calm dt))))))))))

;; Türsicherung: lose Körper und eingefrorene Glieder, ohne neue Körper oder Posewechsel.
(fn obstructs-box? [x y z yaw hx hy hz padding]
  "Ob eine lose oder eingefrorene Puppe den erweiterten Türquader berührt. Konservative Hüllen:
  Glieder als Kugeln, eingefrorene Glieder als ihre Quader im Raum der Tür. Keine Tabellen je Schritt."
  (let [c (math.cos yaw) s (math.sin yaw)
        ex (+ hx padding) ey (+ hy padding) ez (+ hz padding)]
    (var blocked false)
    (each [_ doll (ipairs all.list)]
      (when (and (not blocked) (engine.alive? doll.entity)
                 (or (= doll.stage :loose) (= doll.stage :frozen)))
        (each [index entry (ipairs doll.plan)]
          (when (not blocked)
            (let [limb (. doll.limbs index)]
              (if (and (= doll.stage :loose) limb (engine.alive? limb))
                  (let [place (engine.slot limb)
                        dx (- (. engine.position-x place) x)
                        dy (- (. engine.position-y place) y)
                        dz (- (. engine.position-z place) z)
                        (a b d) (engine.body-half limb)
                        ;; Umschließt Quader und Kapsel in jeder Drehung.
                        radius (+ a b d)]
                    (when (and (<= (math.abs (- (* c dx) (* s dz))) (+ ex radius))
                               (<= (math.abs dy) (+ ey radius))
                               (<= (math.abs (+ (* s dx) (* c dz))) (+ ez radius)))
                      (set blocked true)))
                  (= doll.stage :frozen)
                  (let [(lx ly lz ux uy uz) (engine.node-box doll.entity entry.name)]
                    (when (and lx (engine.node-position doll.entity entry.name))
                      (let [m engine.node-values]
                        (var low-x math.huge) (var low-y math.huge) (var low-z math.huge)
                        (var high-x (- math.huge)) (var high-y (- math.huge)) (var high-z (- math.huge))
                        (for [corner 0 7]
                          (let [a (if (= (% corner 2) 0) lx ux)
                                b (if (= (% (math.floor (/ corner 2)) 2) 0) ly uy)
                                d (if (< corner 4) lz uz)
                                dx (- (+ (* (. m 0) a) (* (. m 4) b) (* (. m 8) d) (. m 12)) x)
                                dy (- (+ (* (. m 1) a) (* (. m 5) b) (* (. m 9) d) (. m 13)) y)
                                dz (- (+ (* (. m 2) a) (* (. m 6) b) (* (. m 10) d) (. m 14)) z)
                                px (- (* c dx) (* s dz)) pz (+ (* s dx) (* c dz))]
                            (set low-x (math.min low-x px)) (set high-x (math.max high-x px))
                            (set low-y (math.min low-y dy)) (set high-y (math.max high-y dy))
                            (set low-z (math.min low-z pz)) (set high-z (math.max high-z pz))))
                        (when (and (<= low-x ex) (>= high-x (- ex))
                                   (<= low-y ey) (>= high-y (- ey))
                                   (<= low-z ez) (>= high-z (- ez)))
                          (set blocked true)))))))))))
    blocked))

{: Puppet : puppet : collapse : settled? : freeze : rise : lie : restore : step-puppets : human : obstructs-box? : set-puppet-impacts : each-impact : puppet-of : capture-transition : restore-transition : capture-rise : restore-rise : flinch : capture-flinch : cancel-flinch}
