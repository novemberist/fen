;; Was sich im Level von selbst bewegt und Figuren mitnimmt oder aufhält: Plattformen, Aufzüge, Schiebetüren.
;; Ein Mover pendelt auf gerader Strecke zwischen seinem Ausgangsort und einem zweiten Ort. Er ist ein geführter
;; Körper (Quader ohne Masse): Er schiebt, was im Weg steht, und lässt sich selbst von nichts aufhalten. Eine
;; Spielfigur, die auf ihm steht, fährt mit.
;;
;;   (local {: mover : go : toggle : step-movers} (require :movers))
;;   (set state.lift (mover platte {:by [0 5 0] :speed 2 :pause 1.5 :half [1.2 0.15 1.2]}))   ; in init
;;   (set state.door (mover blatt {:by [1.6 0 0] :mode :door :range 3 :half [0.8 1.2 0.1]}))
;;   (step-movers dt state.figure)          ; in update: bewegt alle; Türen richten sich nach der Figur
;;   (go state.gate :there)   (go state.gate :home)   (toggle state.gate)         ; für :mode :switch
;;
;; Drehtür: statt by der Winkel swing in Grad und die Angel hinge (x und z vom Ort der Entity aus, in ihrem eigenen
;; Raum; liegt die Form um den Ort, ist das die Mitte des Blatts), speed dann in Grad je Sekunde (Vorgabe 140):
;;   (mover blatt {:swing 100 :hinge [-0.6 0] :mode :door :range 2.5 :half [0.6 1.1 0.06]})
;; Eine Drehtür mit :mode :door schwingt immer von der Figur weg, von welcher Seite sie auch kommt.
;; Einstellungen: by (Strecke, drei Zahlen), speed (Vorgabe 2), pause (Halt an den Enden, Vorgabe 1), half (halbe
;; Kantenlängen des Körpers; ohne die Angabe bleibt der Körper, den die Entity schon hat), mesh (true statt half:
;; der Körper ist das Netz des Modells und geht mit, engine.body-guided-mesh; für Blätter mit Aussparungen), mode:
;;   :loop    pendelt von selbst (Vorgabe)
;;   :door    fährt auf, wenn die Figur näher als range (Vorgabe 3) an seinem Ausgangsort ist, sonst zu
;;   :switch  fährt nur auf go oder toggle
;;
;; In Blender: type = Mover, body = dynamic, mass = 0 (oder body = guided-mesh), dazu dx, dy, dz (Strecke) und nach
;; Wunsch speed, pause, mode, range, locked, fixed_swing und stay_open. Solche Objekte nimmt step-movers von selbst mit.
;; In Blender für Drehtüren: swing, hinge-x, hinge-z.
;;
;; :puppet-stop true hält vor losen und eingefrorenen Puppen an (Vorgabe false).
;; Konservative Hüllen können das Blatt etwas vor der sichtbaren Berührung stoppen; Ziel bleibt bestehen.
;; Zwei Einstellungen für Türen, beide Vorgabe false, in Blender fixed_swing = true und stay_open = true:
;;   :fixed-swing true   Die Drehtür schwingt immer in die Richtung aus swing und hinge, wer sie auch öffnet und von
;;                       welcher Seite (für Türen, hinter denen auf der anderen Seite die Wand steht). Das Blatt
;;                       schiebt wie jeder Mover, was in seinem Schwenkbereich steht, und hält für niemanden an: Eine
;;                       Spielfigur dort wird zur Seite gedrückt. NPCs, die die Tür auf ihrem Weg öffnen lassen
;;                       (npcs.fnl), bleiben deshalb außerhalb des Schwenkbereichs stehen, bis sie offen ist
;;                       (in-swing?); wer schon darin steht, wird geschoben, niemand tritt zurück.
;;   :stay-open true     Eine Tür mit :mode :switch bleibt nach admit offen, statt nach der Haltezeit zu schließen;
;;                       zu geht sie mit (go tür :home), toggle oder lock. Für :door und :loop ohne Wirkung.
;;
;; Türen und die Wegfindung: Ein Mover mit :mode :door oder :switch, der waagerecht fährt oder schwingt, meldet seinen
;; Durchgang als Tür der Wegfindung an (engine.nav-door), sobald es ein Gitter gibt (npcs.navigate ruft announce-doors).
;; Die Tür der Wegfindung ist offen, solange das Blatt fast ganz offen steht. NPCs planen ihren Weg auch durch
;; geschlossene Türen und lassen sich öffnen: (admit tür wer sekunden) hält sie so lange offen (eine Drehtür
;; schwingt von dem weg, der kommt, außer mit :fixed-swing) und schließt eine :switch-Tür danach wieder (außer mit
;; :stay-open). (door-mover nummer) findet den Mover zu einer Tür der Wegfindung. (passable? tür) sagt, ob ein Mover
;; so weit offen steht, dass sein Durchgang als offen gilt (ab 85 %); danach richten sich die Wegfindung und der Schall
;; durch Räume.
;;
;; Einen Spalt öffnen: (open-to tür anteil tempo wer) fährt einen Mover mit :mode :switch auf einen Anteil seines Wegs
;; oder Schwenks (0 zu, 1 ganz offen) und lässt ihn dort stehen; tempo (freiwillig) gilt nur für diese Fahrt (Einheiten
;; oder Grad je Sekunde wie speed), wer (freiwillig, ein Thing) bestimmt bei einer Drehtür ohne feste Richtung, von
;; wem sie wegschwingt, wenn sie dabei aus dem geschlossenen Stand aufgeht. Als offen gilt sie erst ab 85 %
;; (passable?, Wegfindung, Schall): Durch einen Spalt sieht und schießt man (der Körper des Blatts steht, wo man es
;; sieht), aber kein NPC plant hindurch; wer durch will, lässt sie mit admit ganz öffnen, im gewöhnlichen Tempo.
;; go, toggle, admit und lock gelten danach wie immer und mit dem gewöhnlichen Tempo (toggle schließt eine Tür, die
;; einen Spalt offen steht). open-to beendet eine laufende Haltezeit von admit; verschlossen und für Mover mit
;; :mode :door oder :loop tut es nichts und liefert false. Ziel und Tempo stehen im Spielstand.
;;
;; Schloss: (lock tür) verschließt einen Mover, (unlock tür) schließt ihn auf, (locked? tür) fragt danach; aus einer
;; Szene die Eigenschaft locked = true. Verschlossen fährt er zu seinem Ausgangsort und bleibt dort: go, toggle und
;; admit tun nichts und liefern false (sonst true), eine Tür mit :mode :door öffnet für niemanden, und die Wegfindung
;; führt keinen Weg hindurch (engine.set-nav-door-locked). Das gilt für jeden Aufrufer, auch für das Skript des
;; Spiels: go und toggle sind dieselben Funktionen, die eine Figur am Türgriff auslöst, und eine Tür, die offen
;; steht, während die Wegfindung sie für gesperrt hält, wäre ein zweiter Stand neben dem ersten. Wer sie trotzdem
;; bewegen will (der Schlüssel passt, eine Zwischensequenz), schließt vorher auf. NPCs, die zu einem Ziel unterwegs
;; sind, planen bei jedem Ver- und Aufschließen neu; wer keinen Weg mehr hat, bleibt stehen und geht los, sobald
;; aufgeschlossen ist.
;; Spielstand: Der Stand eines Movers (Ziel, Fortschritt und Richtung des Schwenks, Halt an den Enden, Haltezeit von
;; admit, Schloss, Stand seiner Tür in der Wegfindung) steht im Abzug seiner Szene oder Welt (snapshots.capture,
;; snapshots.restore): für jeden Mover, dessen Entity ein Objekt der Szene ist, ob er aus der Datei kommt (type =
;; Mover) oder ob das Skript das Objekt mit mover dazu gemacht hat. Beim Laden muss es den Mover schon geben, wenn
;; der Abzug darüberkommt: Sein Ausgangsort ist der Ort, an dem er angelegt wurde (also erst aufstellen und mover
;; rufen, dann snapshots.restore). Für Mover ohne Szene:
;;   (capture-mover tür)          sein Stand als schlichte Tabelle für saves.fnl, samt dem Abzug seiner Entity (body)
;;   (restore-mover tür stand)    über den frisch am Ausgangsort angelegten Mover; wahr, wenn es gelang
;; Nicht im Stand: die Einstellungen (Strecke, Tempo, mode, range, fixed-swing, stay-open: Sie kommen aus der Datei
;; oder vom Anlegen) und wer die Tür gerade offen hält (opener); die Richtung, in die sie für ihn schwingt, steht
;; darin. (mover-of entity) findet den Mover zu einer Entity.
;; Grenzen: Gedreht wird nur um die Hochachse; ein Mover geht durch Wände und Boden hindurch und hält für nichts an.
(import-macros {: abstract : component : generic : method} :types-macros)
(local engine (require :engine))
(local notes (require :component_notes))
(local bit (require :bit))
(local {: Thing : position : set-velocity : body-box : set-mass : alive? : members : component-of} (require :things))
(local scenes (require :scenes))
(local entity-scripts (require :entity_scripts))

;; Strecke (dx, dy, dz) und Einstellungen; home ist der Ausgangsort, target das Ende, zu dem er gerade will
;; (0 Ausgangsort, 1 das andere), wait die Zeit, die er dort noch hält.
;; Für Drehtüren: swing ist der Winkel in Grad, um den das Blatt aufschwingt (0: es fährt geradeaus), hinge-x und
;; hinge-z der Ort der Angel vom Ort der Entity aus, in ihrem eigenen Raum (mit Formversatz liegt die Mitte des
;; Blatts daneben: leaf-home, lever-x); home-yaw die Drehung im Ausgangsort und progress, wie weit es gerade offen ist
;; (0 bis 1).
;; Für die Wegfindung: nav-door ist die Nummer seiner Tür dort (oder nil), passable ihr letzter gemeldeter Stand;
;; hold die Zeit, die ihn jemand noch offen hält (admit), opener, wer. locked: verschlossen.
;; fixed-swing: Die Drehtür schwingt immer in die Richtung ihrer Daten (sense steht dann bei geschlossenem Blatt
;; auf 1). stay-open: Eine :switch-Tür schließt nach Ablauf von hold nicht von selbst.
;; pace: das Tempo der laufenden Fahrt, wenn open-to eines genannt hat, sonst nil (dann gilt speed).
;; born-locked: ob er verschlossen angelegt wurde (für das Gedächtnis einer Welt: Was noch so dasteht wie aus der
;; Datei, braucht dort keinen Eintrag).
;; motion: letzte Fahrtrichtung; denied: ausstehende Ablehnungen; events: Bits der Meldungen dieses Schritts.
;; Neue Felder kommen ans Ende: Szenen füllen die Felder nach Namen, mover nach der Reihenfolge.
;; Movable: der abstrakte Typ über Mover. Mover ist konkret und endgültig; wer eigene Türen baut, legt einen Typ
;; unter Movable an und ergänzt Methoden (go, toggle, moved …), oder hängt ein Verhalten neben den Mover.
(abstract Movable Thing)
;; Mover ist eine Komponente mit Schema (Zeile `Mover mode=door dx=1.6` in einer Szene, Inspektor im Editor);
;; mover und Szenen füllen die Felder gleich. Kein Feld steht im Spielstand der Komponenten ({:save false}): Den Stand
;; einer Tür tragen capture-mover und der Eintrag movers im Abzug der Szene, die auch die Tür der Wegfindung und den
;; Körper nachführen; die Einstellungen kommen aus der Datei.
(component Mover Movable "Plattform, Aufzug, Schiebe- oder Drehtür: fährt zwischen ihrem Ort und einem zweiten hin und her und nimmt mit, was auf ihr steht."
  :icon "move" :label "Mover"
  ;; Vorschau im Editor: Strecke mit Pfeil und Endlage, bei einer Drehtür der Bogen um die Angel (zur anderen Seite
  ;; blasser, wenn sie vor dem Kommenden aufschwingt), bei door die Reichweite.
  :preview [{:shape "move" :offset ["dx" "dy" "dz"] :when {:field "swing" :values [0]}}
            {:shape "swing" :angle "swing" :hinge ["hinge-x" "hinge-z"]
             :both [{:field "fixed-swing" :values [false]} {:field "mode" :values ["door" "switch"]}]}
            {:shape "sphere" :radius "range" :when {:field "mode" :values ["door"]}}]
  ;; Gruppen im Inspektor.
  :groups [[motion "Bewegung" mode dx dy dz speed pause range]
           [swing "Drehtür" swing hinge-x hinge-z fixed-swing]
           [door "Tür" locked stay-open puppet-stop]]
  [dx :number 0 "Strecke zum zweiten Ort entlang x der Entity (mit ihr um die Hochachse gedreht)" {:unit "m" :label "Strecke x" :save false}]
  [dy :number 0 "Strecke zum zweiten Ort aufwärts" {:unit "m" :label "Strecke y" :save false}]
  [dz :number 0 "Strecke zum zweiten Ort entlang z der Entity (mit ihr um die Hochachse gedreht)" {:unit "m" :label "Strecke z" :save false}]
  [speed :number 0 "Tempo in Metern je Sekunde, bei Drehtüren in Grad je Sekunde; 0: von selbst, 2 m/s oder 140 Grad/s" {:min 0 :label "Tempo" :save false}]
  [pause :number 1 "Halt an den Enden, bevor es weitergeht" {:unit "s" :min 0 :label "Halt" :save false :only {:field "mode" :values ["loop"]}}]
  [mode :enum "loop" "loop pendelt von selbst, door öffnet vor der Spielfigur, switch fährt auf Befehl (go, toggle, admit)" {:choices ["loop" "door" "switch"] :aliases {":loop" "loop" ":door" "door" ":switch" "switch"} :label "Art" :save false}]
  [range :number 3 "door: so nah muss die Spielfigur an den Ausgangsort kommen, damit die Tür öffnet" {:unit "m" :min 0 :label "Reichweite" :save false :only {:field "mode" :values ["door"]}}]
  [home-x :runtime "Ausgangsort x" {:save false}]
  [home-y :runtime "Ausgangsort y" {:save false}]
  [home-z :runtime "Ausgangsort z" {:save false}]
  [target :runtime "Ziel: 0 Ausgangsort, 1 das andere Ende, dazwischen ein Spalt (open-to)" {:save false}]
  [wait :runtime "Restzeit des Halts" {:save false}]
  [swing :angle 0 "Drehtür: Winkel, um den das Blatt aufschwingt; 0 fährt geradeaus" {:unit "Grad" :label "Schwenk" :save false}]
  [hinge-x :number 0 "Drehtür: Ort der Angel vom Ursprung der Entity (ihrem Ort) aus, entlang ihrer x-Achse, in Metern (nicht skaliert)" {:unit "m" :label "Angel x" :save false :only {:field "swing" :except [0]}}]
  [hinge-z :number 0 "Drehtür: Ort der Angel vom Ursprung der Entity (ihrem Ort) aus, entlang ihrer z-Achse, in Metern (nicht skaliert)" {:unit "m" :label "Angel z" :save false :only {:field "swing" :except [0]}}]
  [home-yaw :runtime "Drehung im Ausgangsort" {:save false}]
  [progress :runtime "Wie weit eine Drehtür offen steht (0 bis 1)" {:save false}]
  [sense :runtime "Richtung des Schwenks (1 oder -1)" {:save false}]
  [nav-door :runtime "Nummer der Tür in der Wegfindung" {:save false}]
  [passable :runtime "Letzter gemeldeter Stand dieser Tür" {:save false}]
  [hold :runtime "Zeit, die admit sie noch offen hält" {:save false}]
  [opener :runtime "Wer sie gerade offen hält" {:save false}]
  [locked :boolean false "Verschlossen: bleibt am Ausgangsort, bis unlock sie aufschließt" {:aliases {"1" true "1.0" true "0" false "0.0" false} :label "Verschlossen" :save false}]
  [fixed-swing :boolean false "Drehtür schwingt immer in die Richtung aus Schwenk und Angel, wer auch kommt" {:aliases {"1" true "1.0" true "0" false "0.0" false} :label "Feste Richtung" :save false :only {:field "mode" :values ["door" "switch"]}}]
  [stay-open :boolean false "switch: bleibt nach admit offen, statt nach der Haltezeit zu schließen" {:aliases {"1" true "1.0" true "0" false "0.0" false} :label "Bleibt offen" :save false :only {:field "mode" :values ["switch"]}}]
  [born-locked :runtime "Ob sie verschlossen angelegt wurde" {:save false}]
  [pace :runtime "Tempo der laufenden Fahrt aus open-to" {:save false}]
  [motion :runtime "Letzte Fahrtrichtung" {:save false}]
  [denied :runtime "Ausstehende Ablehnungen" {:save false}]
  [events :runtime "Meldungen dieses Schritts (Bits)" {:save false}]
  [puppet-stop :boolean false "Hält vor losen und eingefrorenen Gliederpuppen an" {:aliases {"1" true "1.0" true "0" false "0.0" false} :label "Hält vor Puppen" :save false}])

(generic moved [mover event])
(method moved [(it Movable) event]
  "Wird gerufen, wenn ein Mover etwas meldet. Das Ereignis ist :opening, :closing, :arrived, :closed oder
  :denied; Methoden je Typ reagieren darauf, die Vorgabe tut nichts."
  nil)

;; Meldungen laufen erst in step-movers; abgewiesene Befehle ändern keine Fahrt.
(fn denied [it]
  (set it.denied (+ (or it.denied 0) 1))
  false)

(fn note-motion [it direction arrived]
  (let [before (or it.motion 0)]
    (set it.motion direction)
    (when (and (not= direction 0) (not= direction before))
      (let [flag (if (> direction 0) 1 2)]
        (set it.events (bit.bor (or it.events 0) flag))))
    (when (and arrived (not= before 0))
      (set it.events (bit.bor (or it.events 0) 4))
      (when (= it.target 0) (set it.events (bit.bor it.events 8))))))

(fn tell [it event]
  "Eine Meldung: erst die generische Funktion moved, dann der Haken moved an den Verhalten derselben Entity in
  Zeilenfolge ((moved self mover event)); ohne Verhalten an der Entity ein Nachschlagen. Hat die Methode die
  Entity entfernt, ruft deliver keines ihrer Verhalten mehr (es fragt je Exemplar, ob die Entity lebt)."
  (moved it event)
  (entity-scripts.deliver it.entity :moved it event)
  (when (= event :arrived)
    (entity-scripts.note-unheard it.entity :arrived :moved "eine Tür meldet :arrived im Haken (moved self mover event)")))

(fn send-moved [it flags count]
  "Erst nach der ganzen Rechnung melden: Eine Methode darf den nächsten Befehl geben oder die Entity entfernen."
  (for [_ 1 count]
    (when (alive? it) (tell it :denied)))
  (when (and (alive? it) (not= (bit.band flags 1) 0)) (tell it :opening))
  (when (and (alive? it) (not= (bit.band flags 2) 0)) (tell it :closing))
  (when (and (alive? it) (not= (bit.band flags 4) 0)) (tell it :arrived))
  (when (and (alive? it) (not= (bit.band flags 8) 0)) (tell it :closed)))

(generic go [mover where])
(generic toggle [mover])
(generic admit [mover who seconds])
(generic lock [mover])
(generic unlock [mover])
(generic locked? [mover])
(generic open-to [mover & rest])

;; Alle Mover, die es gibt; die Liste überlebt F5. by-entity: der Mover zu einer Kennung. places: die Nummer der Tür
;; der Wegfindung zu einem Ausgangsort; wird ein Mover abgeräumt und am selben Ort wieder aufgestellt (Kachel einer
;; Welt, Laden eines Spielstands), übernimmt er die Tür seines Vorgängers, statt eine zweite anzumelden.
(local shared (or (rawget _G :__engine-movers)
                  (let [fresh {:all [] :by-door {}}]
                    (rawset _G :__engine-movers fresh)
                    fresh)))
(when (not shared.by-entity) (set shared.by-entity {}))
(when (not shared.places) (set shared.places {}))
;; lines: Mover aus Szenen (Schlüssel schwach), :body wenn er seinen Körper selbst angelegt hat (F6, retire).
(when (not shared.lines) (set shared.lines (setmetatable {} {:__mode :k})))
;; Ob ein Spielskript step-movers selbst ruft, führt entity_scripts (claim :movers; gilt bis zum nächsten Weltleeren,
;; überlebt F5). Ein Stand von davor (F5) gibt sein Merkmal dorthin.
(when shared.script-step (entity-scripts.claim :movers))
(set shared.script-step nil)

(engine.on-clear :movers (fn []
                           (set shared.all [])
                           (set shared.by-door {})
                           (set shared.by-entity {})
                           (set shared.places {})
                           (set shared.scene-line nil)
                           (set shared.lines (setmetatable {} {:__mode :k}))
                           (set shared.door-line nil)
                           (set shared.cell nil)))

;; Wie weit ein Blatt offen stehen muss, damit seine Tür in der Wegfindung als offen gilt.
(local passable-from 0.85)

(fn leaf-offset [it]
  "Wo die Mitte des Körpers vom Ort der Entity aus liegt, in ihren Achsen (Formversatz mal Größe, body-shape): bei
  einem Modell, dessen Ursprung nicht in der Mitte liegt (eine Tür mit Ursprung an der Angel), die Mitte des Blatts.
  0 0 0 ohne Versatz."
  (let [(ox oy oz) (engine.body-offset it.entity)]
    (if (and (= ox 0) (= oy 0) (= oz 0))
        (values 0 0 0)
        (let [place (engine.slot it.entity)
              size (if place (. engine.scale place) 1)]
          (values (* size ox) (* size oy) (* size oz))))))

(fn leaf-home [it]
  "Mitte des Blatts im Ausgangsort, in der Welt: der Ausgangsort, um die Drehung dort um den Formversatz verschoben
  (wie die Körperwelt); ohne Versatz genau der Ausgangsort. Die Tür der Wegfindung, door-between, die Reichweite von
  door und die Seite des Blatts rechnen von hier. Dazu als vierten und fünften Wert den Versatz ox oz (Achsen der
  Entity), damit Aufrufer ihn nicht ein zweites Mal holen."
  (let [(ox oy oz) (leaf-offset it)]
    (if (and (= ox 0) (= oy 0) (= oz 0))
        (values it.home-x it.home-y it.home-z ox oz)
        (let [c (math.cos it.home-yaw)
              s (math.sin it.home-yaw)]
          (values (+ it.home-x (* c ox) (* s oz)) (+ it.home-y oy) (+ it.home-z (- (* c oz) (* s ox))) ox oz)))))

;; Liegt die Angel mit Versatz näher an der Mitte des Blatts, gilt sie als in der Mitte: Rahmen aus Modellen sind
;; selten genau symmetrisch (eine Klinke), und die Zahl der Datei trifft den Versatz aus der Körperwelt nicht bitgenau.
(local lever-slack 1e-3)

(fn lever-of [it ox]
  "Angel einer Drehtür entlang x, von der Mitte des Blatts aus (hinge-x zählt vom Ort der Entity, ox ist der Versatz
  aus leaf-offset): 0 heißt, das Blatt dreht um seine Mitte. Ohne Versatz genau hinge-x."
  (if (= ox 0)
      it.hinge-x
      (let [lever (- it.hinge-x ox)]
        (if (< (math.abs lever) lever-slack) 0 lever))))

(fn lever-x [it]
  (let [(ox) (leaf-offset it)]
    (lever-of it ox)))

(fn door-box [it cell half center]
  "Der Rahmen des Durchgangs, den ein Mover als Tür der Wegfindung anmeldet (sechs Zahlen: Ecke unten, Ecke oben),
  oder nil, wenn er keine Tür ist (loop, senkrecht, ohne Körper). it braucht entity, mode, swing, dx, dy, dz, home-x,
  home-y, home-z und home-yaw; cell ist die Zellengröße des Gitters. Der Rahmen liegt um die Mitte des Blatts
  (leaf-home), oder um center [x y z], wenn es angegeben ist. Die halben Kanten nimmt er vom Körper, oder aus half
  [x y z], wenn es angegeben ist: Der Editor führt Mover nicht aus und hat deshalb keinen Körper, den scenes.arrive
  anlegte (Türverbindungen im Wegnetz der Szenenansicht, editor_scene_preview; dort kommt center aus dem Modell).
  half und center sind eigene Argumente, weil der Struct Mover keine solchen Felder hat."
  (when (and (not= it.mode :loop)
             (or (not= it.swing 0) (and (= it.dy 0) (or (not= it.dx 0) (not= it.dz 0)))))
    (let [(half-x half-y half-z) (if half
                                     (values (. half 1) (. half 2) (. half 3))
                                     (engine.body-half it.entity))
          cos-yaw (math.abs (math.cos it.home-yaw))
          sin-yaw (math.abs (math.sin it.home-yaw))
          ;; Der Rahmen des gedrehten Blatts; quer dazu so dick, dass sicher eine Reihe von Verbindungen darin liegt.
          thick (* 0.55 (or cell 0.5))
          reach-x (math.max thick (+ (* cos-yaw half-x) (* sin-yaw half-z)))
          reach-z (math.max thick (+ (* sin-yaw half-x) (* cos-yaw half-z)))]
      (when (> (+ half-x half-z) 0)
        (let [(cx cy cz) (if center
                             (values (. center 1) (. center 2) (. center 3))
                             (leaf-home it))]
          (values (- cx reach-x) (- cy half-y 0.5) (- cz reach-z)
                  (+ cx reach-x) (+ cy half-y) (+ cz reach-z)))))))

(fn announce [it]
  "Meldet den Durchgang des Movers als Tür der Wegfindung an, wenn er eine ist und es ein Gitter gibt."
  (when (and (not it.nav-door) (> (engine.nav-cells) 0))
    (let [(x0 y0 z0 x1 y1 z1) (door-box it shared.cell)]
      (when x0
        (let [place (string.format "%.2f:%.2f:%.2f" it.home-x it.home-y it.home-z)
              known (. shared.places place)
              owner (and known (. shared.by-door known))
              ;; Die Tür eines Vorgängers am selben Ort, den es nicht mehr gibt: Ein zweites Anmelden bekäme keine
              ;; Verbindungen mehr, und die alte Tür bliebe für immer in ihrem letzten Stand.
              inherited (and known (or (not owner) (not (engine.alive? owner.entity))) known)
              id (or inherited (engine.nav-door x0 y0 z0 x1 y1 z1))]
          (when id
            (set it.nav-door id)
            (tset shared.by-door id it)
            (tset shared.places place id)
            (if inherited
                (do
                  (engine.set-nav-door-locked id it.locked)
                  (set it.passable (engine.nav-door-open? id)))
                (do
                  (set it.passable false)
                  (when it.locked (engine.set-nav-door-locked id true))))))))))

(fn announce-doors [cell]
  "Nach einem neuen Gitter der Wegfindung (npcs.navigate): alle Türen neu anmelden. cell ist die Zellengröße."
  (set shared.cell (or cell 0.5))
  (set shared.by-door {})
  (set shared.places {})
  (each [_ it (ipairs shared.all)]
    (set it.nav-door nil)
    (when (engine.alive? it.entity) (announce it))))

(fn announce-new []
  "Nach einem Neubau, der Türen und Nummern des alten Gitters übernommen hat (carry): die Mover anmelden, die noch keine
  Tür der Wegfindung haben (etwa aus einer Kachel, die erst danach kam)."
  (each [_ it (ipairs shared.all)]
    (when (and (not it.nav-door) (engine.alive? it.entity)) (announce it))))

(fn door-mover [id]
  "Der Mover zu einer Tür der Wegfindung, oder nil."
  (. shared.by-door id))

(fn doors? []
  "Ob irgendein Mover als Tür der Wegfindung angemeldet ist."
  (not= (next shared.by-door) nil))

;; So nah muss eine gerade Strecke an der Mitte eines Durchgangs vorbeiführen, damit sie als Weg hindurch gilt, und
;; so weit darf ihre Höhe von der des Blatts abweichen.
(local through 0.6)
(local through-height 2)

(fn door-between [ax az bx bz y]
  "Die Tür der Wegfindung (ihre Nummer), durch deren Durchgang die gerade Strecke von (ax, az) nach (bx, bz) in der
  Höhe y führt, sonst false: für Wege, die nicht die Wegfindung gesucht hat (npcs.go-along). Gefunden werden nur
  Türen, die bei der Wegfindung angemeldet sind; von mehreren die, die dem Anfang der Strecke am nächsten liegt."
  (let [dx (- bx ax)
        dz (- bz az)
        long (+ (* dx dx) (* dz dz))]
    (var found false)
    (var least 2)
    (for [index 1 (length shared.all)]
      (let [it (. shared.all index)]
        (when it.nav-door
          (let [(cx cy cz) (leaf-home it)
                px (- cx ax)
                pz (- cz az)
                ;; Der Punkt der Strecke, der der Tür am nächsten liegt (0: Anfang, 1: Ende).
                along (if (> long 1e-9) (math.max 0 (math.min 1 (/ (+ (* px dx) (* pz dz)) long))) 0)
                gap-x (- px (* along dx))
                gap-z (- pz (* along dz))]
            (when (and (< (math.abs (- cy y)) through-height)
                       (< (+ (* gap-x gap-x) (* gap-z gap-z)) (* through through)) (< along least))
              (set least along)
              (set found it.nav-door))))))
    found))

(fn report [it open]
  "Hält die Tür der Wegfindung auf dem Stand des Blatts."
  (when (and it.nav-door (not= it.passable open))
    (set it.passable open)
    (engine.set-nav-door-open it.nav-door open)))

(fn prepare [it]
  "Füllt aus, was nicht angegeben wurde, merkt sich den Ausgangsort und nimmt den Mover in die Liste."
  (let [(x y z) (position it)]
    (set it.dx (or (tonumber it.dx) 0))
    (set it.dy (or (tonumber it.dy) 0))
    (set it.dz (or (tonumber it.dz) 0))
    (set it.swing (or (tonumber it.swing) 0))
    (set it.hinge-x (or (tonumber it.hinge-x) 0))
    (set it.hinge-z (or (tonumber it.hinge-z) 0))
    (set it.home-yaw (let [place (engine.slot it.entity)] (if place (. engine.rotation-y place) 0)))
    (set it.progress 0)
    (set it.sense 1)
    ;; Tempo: Einheiten je Sekunde, bei Drehtüren Grad je Sekunde.
    (set it.speed (let [given (tonumber it.speed)] (if (and given (> given 0)) given (if (= it.swing 0) 2 140))))
    (set it.pause (or (tonumber it.pause) 1))
    (set it.mode (if (= (type it.mode) :string) (it.mode:gsub "^:" "") (or it.mode :loop)))
    (set it.range (or (tonumber it.range) 3))
    (set it.home-x x)
    (set it.home-y y)
    (set it.home-z z)
    (set it.target (if (= it.mode :loop) 1 0))
    (set it.wait it.pause)
    (set it.hold 0)
    (set it.opener nil)
    (set it.nav-door nil)
    ;; Aus einer Szene kommt locked als Wahrheitswert oder als Zahl.
    (set it.locked (or (= it.locked true) (= it.locked 1)))
    (set it.fixed-swing (or (= it.fixed-swing true) (= it.fixed-swing 1)))
    (set it.stay-open (or (= it.stay-open true) (= it.stay-open 1)))
    ;; nil lässt auch direkt gespeicherte Mover-Structs ohne neue Angabe bytegleich.
    (set it.puppet-stop (if (or (= it.puppet-stop true) (= it.puppet-stop 1)) true nil))
    (set it.born-locked it.locked)
    (set it.pace nil)
    (set it.motion 0)
    (set it.denied 0)
    (set it.events 0)
    (table.insert shared.all it)
    (tset shared.by-entity it.entity it)
    (announce it)
    it))

(fn mover [thing options]
  "Macht die Entity (oder das Thing) zu einem Mover; die Einstellungen stehen im Kopf dieser Datei."
  (let [o (or options {})
        entity (if (= (type thing) :number) thing thing.entity)
        by (or o.by [0 0 0])
        hinge (or o.hinge [0 0])
        it (Mover entity (. by 1) (. by 2) (. by 3) o.speed o.pause o.mode o.range nil nil nil nil nil
                  o.swing (. hinge 1) (. hinge 2) nil nil nil nil nil nil nil (= o.locked true)
                  (= o.fixed-swing true) (= o.stay-open true) nil nil nil nil nil o.puppet-stop)]
    (if o.mesh
        (engine.body-guided-mesh entity)
        o.half
        (do
          (body-box it (. o.half 1) (. o.half 2) (. o.half 3) true)
          (set-mass it 0)))
    (prepare it)))

;; Meldungen zu Movern aus Szenen, die so nichts tun: einmal je Zeile der Szenendatei, aus glb einmal je Art (die erste
;; Entity wird genannt; component_notes). told: Hinweise einmal je Lauf.
(local told {})

(fn tell-once [kind name text where]
  "Einmal je Zeile der Szenendatei (where: Datei:Zeile), ohne Zeile einmal je Art (component_notes)."
  (notes.note (.. "Mover " kind) where (.. "Mover an '" (tostring name) "'") text))

;; Aus einer Szene (Zeile `Mover …` oder type = Mover in einer glb). Der Körper kommt von body und mass des Objekts;
;; ein Mover ist immer ein geführter Körper: Fehlt body an einem Objekt mit Modell, wird er ein geführter Quader im
;; Rahmen des Modells (wie body kind=dynamic mass=0), und ein beweglicher Körper ohne mass bekommt die Masse 0
;; (sonst fiele er); eine genannte andere Masse wird gemeldet und ebenso 0. Strecke (dx, dz) und Angel gelten in den
;; Achsen der Entity, um ihre Hochachse gedreht; mover aus dem Skript nimmt die Strecke in Weltachsen.
;; Was so nichts tun kann (kein Körper, body=static, keine Strecke, an einem Elternteil, ein zweiter Mover an
;; derselben Entity), meldet die Engine einmal je Art. scene-line: ob ein Mover aus einer Szenendatei kam (die Engine
;; schreitet dann von selbst, unten).
(method scenes.arrive [(it Mover) node instance]
  (let [properties (or node.properties {})
        entity it.entity
        name node.name
        where (notes.where-of node instance :Mover)
        tell (fn [kind text] (tell-once kind name text where))
        first (and entity (component-of entity Mover))
        kind properties.body
        mass (tonumber properties.mass)]
    (if (not entity) nil
        (and first (not= first it))
        (tell :twice "zwei Mover an einer Entity; es gilt nur der erste (nur einer je Entity)")
        (do
          (if (= kind nil)
              (if (or properties.model node.model)
                  (let [half (or node.bounds-half [0.5 0.5 0.5])
                        scale (or node.scale [1 1 1])]
                    (engine.body-box entity (* (. half 1) (math.abs (. scale 1))) (* (. half 2) (math.abs (. scale 2)))
                                     (* (. half 3) (math.abs (. scale 3))) true)
                    ;; Formversatz wie scenes.add-body: der Quader um die Mitte des Modells.
                    (engine.set-body-offset entity ((. (require :model_bounds) :body-offset) node false))
                    (engine.set-mass entity 0))
                  (tell :bare "weder Modell noch body: ohne Körper bewegt er sich nicht (model ergänzen)"))
              (or (= kind "static") (= kind "mesh"))
              (tell :static (.. "body kind=" kind " bewegt sich nicht (body weglassen oder kind=dynamic,"
                                          " für ein Netz kind=guided-mesh)"))
              (and (= kind "dynamic") (not= mass 0))
              (do
                (when mass
                  (tell :mass (.. "mass=" (tostring properties.mass) " gilt nicht: ein Mover ist ein geführter"
                                            " Körper und hat die Masse 0")))
                (engine.set-mass entity 0)))
          (when node.attached-parent
            (tell :parent "hängt an einem Elternteil (parent) und fährt deshalb nicht; die Tür als eigene Entity ohne parent anlegen"))
          (when (and (= (tonumber it.dx) 0) (= (tonumber it.dy) 0) (= (tonumber it.dz) 0) (= (tonumber it.swing) 0))
            (tell :still "weder Strecke (dx, dy, dz) noch Schwenk (swing): steht still"))
          ;; Strecke in den Achsen der Entity: um ihre Drehung um die Hochachse in die Welt (wie die Angel in prepare).
          (let [place (engine.slot entity)
                yaw (if place (. engine.rotation-y place) 0)]
            (when (and yaw (not= yaw 0))
              (let [x (or (tonumber it.dx) 0)
                    z (or (tonumber it.dz) 0)
                    c (math.cos yaw)
                    s (math.sin yaw)]
                (set it.dx (+ (* c x) (* s z)))
                (set it.dz (+ (- (* s x)) (* c z))))))
          (when node.games (set shared.scene-line true))
          ;; Für F6: Mover aus Szenen, :body wenn er seinen Körper selbst angelegt hat.
          (tset shared.lines it {: instance :body (and (= kind nil) (or properties.model node.model) true)})
          (prepare it)
          (when (= it.mode "door") (set shared.door-line true))))))

(method go [(it Mover) where]
  "Schickt den Mover zu einem Ende: :home (oder 0) zum Ausgangsort, :there (oder 1) zum anderen. Wahr, wenn er es
  annimmt; ein verschlossener bleibt, wo er ist (false)."
  (if it.locked
      (denied it)
      (do
        (set it.target (if (or (= where :there) (= where 1)) 1 0))
        (set it.pace nil)
        (set it.wait 0)
        ;; Eine Tür, die offen bleibt, schließt auf Befehl sofort, auch wenn sie gerade jemand offen hält: Sonst
        ;; ginge der Befehl verloren, weil sie nach der Haltezeit nicht von selbst zufährt.
        (when (and it.stay-open (= it.target 0))
          (set it.hold 0)
          (set it.opener nil))
        true)))

(method toggle [(it Mover)]
  "Schickt den Mover zum anderen Ende; aus einem Spalt (open-to) zum Ausgangsort.
  Wahr, wenn er es annimmt; ein verschlossener bleibt, wo er ist (false)."
  (go it (- 1 it.target)))

(method admit [(it Mover) who seconds]
  "Öffnet die Tür für who und hält sie seconds Sekunden (Vorgabe 3) offen; danach schließt sie wieder (eine Tür mit
  :mode :door, sobald auch die Figur fort ist; eine mit stay-open bleibt offen). Wahr, wenn sie öffnet; eine
  verschlossene tut es nicht (false)."
  (if it.locked
      (denied it)
      (do
        (set it.hold (math.max it.hold (or seconds 3)))
        (set it.opener who)
        (set it.target 1)
        (set it.pace nil)
        (set it.wait 0)
        true)))

(method lock [(it Mover)]
  "Verschließt den Mover: Er fährt zu seinem Ausgangsort und bleibt dort, bis unlock ihn aufschließt."
  (when (not it.locked)
    (set it.locked true)
    (set it.hold 0)
    (set it.opener nil)
    (set it.target 0)
    (set it.pace nil)
    (set it.wait 0)
    (when it.nav-door (engine.set-nav-door-locked it.nav-door true))))

(method unlock [(it Mover)]
  "Schließt den Mover auf; er bleibt zu, bis ihn jemand öffnet."
  (when it.locked
    (set it.locked false)
    (when it.nav-door (engine.set-nav-door-locked it.nav-door false))))

(method locked? [(it Mover)]
  "Ob der Mover verschlossen ist."
  it.locked)

;; Abstand, den in-swing? über die Reichweite des Blatts und den Radius der Figur hinaus verlangt.
(local swing-margin 0.1)

(fn in-swing? [it x z radius]
  "Ob ein Ort im Grundriss im Schwenkbereich einer Drehtür mit fester Richtung liegt: auf der Seite, in die das Blatt
  schwingt, und näher an der Angel, als das Blatt reicht (dazu radius, Vorgabe 0.3, und eine Handbreit). Für jeden
  anderen Mover false. NPCs warten damit vor einer Tür, die ihnen entgegenschwingt."
  (if (or (not it.fixed-swing) (= it.swing 0))
      false
      ;; Blatt und Seite zählen von der Mitte des Blatts (Formversatz), die Angel vom Ort der Entity.
      (let [(cx _ cz ox oz) (leaf-home it)
            lever (lever-of it ox)]
        (if (= lever 0)
            false
            (let [cos-home (math.cos it.home-yaw)
                  sin-home (math.sin it.home-yaw)
                  ;; Auf welcher Seite des geschlossenen Blatts der Ort liegt (wie comer in advance).
                  side (+ (* sin-home (- x cx)) (* cos-home (- z cz)))]
              (if (<= (* side lever it.swing it.sense) 0)
                  false
                  (let [(half-x _ half-z) (engine.body-half it.entity)
                        pivot-x (+ it.home-x (* cos-home it.hinge-x) (* sin-home it.hinge-z))
                        pivot-z (+ it.home-z (- (* sin-home it.hinge-x)) (* cos-home it.hinge-z))
                        ;; Die fernste Ecke des Blatts von der Angel aus.
                        far-x (+ (math.abs lever) (or half-x 0))
                        far-z (+ (math.abs (- it.hinge-z oz)) (or half-z 0))
                        reach (+ (math.sqrt (+ (* far-x far-x) (* far-z far-z))) (or radius 0.3) swing-margin)
                        from-x (- x pivot-x)
                        from-z (- z pivot-z)]
                    (< (+ (* from-x from-x) (* from-z from-z)) (* reach reach)))))))))

(fn sense-for [it comer]
  "In welche Richtung (1 oder -1) eine Drehtür von comer wegschwingt: Auf welcher Seite des geschlossenen Blatts er
  steht, entscheidet."
  (let [(nx _ nz) (position comer)
        ;; Seite des geschlossenen Blatts und Angel von seiner Mitte aus (Formversatz).
        (cx _ cz ox) (leaf-home it)
        side (+ (* (math.sin it.home-yaw) (- nx cx)) (* (math.cos it.home-yaw) (- nz cz)))
        away (if (< (* side (lever-of it ox)) 0) 1 -1)]
    (if (< it.swing 0) (- away) away)))

(method open-to [(it Mover) share speed who]
  "Fährt einen Mover mit :mode :switch auf den Anteil share seines Wegs oder Schwenks (0 bis 1) und lässt ihn dort
  stehen. speed (freiwillig): das Tempo dieser Fahrt statt seines eigenen. who (freiwillig, ein Thing): Eine Drehtür
  ohne feste Richtung, die dabei aus dem geschlossenen Stand aufgeht, schwingt von ihm weg. Wahr, wenn er es
  annimmt; ein verschlossener und einer mit anderem mode bleiben, wie sie sind (false)."
  (if (or it.locked (not= it.mode :switch))
      (denied it)
      (let [wanted (or share 0)
            part (if (= wanted wanted) (math.max 0 (math.min 1 wanted)) 0)]
        (set it.target part)
        (set it.pace (if (and speed (> speed 0)) speed nil))
        (set it.wait 0)
        ;; Der Befehl gilt vor einer laufenden Haltezeit; wer durch will, fordert im nächsten Schritt neu an.
        (set it.hold 0)
        (set it.opener nil)
        (when (and who (> part 0) (not= it.swing 0) (not it.fixed-swing) (= it.progress 0) (not= (lever-x it) 0)
                   (alive? who))
          (set it.sense (sense-for it who)))
        true)))

;; Nur mit freiwilliger Sicherung wird die Puppenschicht geladen und befragt.
(fn puppet-blocked? [it x y z gx gy gz yaw angle]
  (if it.puppet-stop
      (let [(hx hy hz) (engine.body-half it.entity)
            ;; Der Quader liegt um die Mitte des Blatts (Formversatz), gx gy gz ist der Ort der Entity.
            (ox oy oz) (leaf-offset it)
            c (math.cos yaw)
            s (math.sin yaw)
            dx (- gx x) dy (- gy y) dz (- gz z)
            ;; Vom Ort aus gemessen reicht das Blatt bis zur fernsten Ecke um seine Mitte.
            rx (+ (math.abs ox) hx)
            rz (+ (math.abs oz) hz)
            ;; Vom Endquader aus um den ganzen Weg erweitern: auch schnelle Fahrten und Schwenks erfassen.
            padding (+ 0.005 (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))
                       (* (math.sqrt (+ (* rx rx) (* rz rz))) (math.abs angle)))]
        (if (and (= ox 0) (= oy 0) (= oz 0))
            ((. (require :puppets) :obstructs-box?) gx gy gz yaw hx hy hz padding)
            ((. (require :puppets) :obstructs-box?) (+ gx (* c ox) (* s oz)) (+ gy oy) (+ gz (- (* c oz) (* s ox))) yaw
                                                    hx hy hz padding)))
      false))

(fn pace-of [it]
  "Das Tempo der laufenden Fahrt: aus open-to, sonst speed; ist speed 0 oder fehlt es (F6 hat die Angabe aus der Zeile
  genommen oder auf 0 gesetzt), die Vorgabe wie in prepare."
  (or it.pace (and it.speed (> it.speed 0) it.speed) (if (= it.swing 0) 2 140)))

(fn advance [it dt near]
  "Ein Schritt für einen Mover: Ziel bestimmen, dann mit seinem Tempo dorthin, zuletzt genau auf den Punkt."
  (let [(x y z) (position it)
        total (math.sqrt (+ (* it.dx it.dx) (* it.dy it.dy) (* it.dz it.dz)))]
    (when (= it.mode :door)
      (if near
          (let [(nx ny nz) (position near)
                ;; Gemessen an der Mitte des Blatts im Ausgangsort (ohne Formversatz der Ausgangsort selbst).
                (cx cy cz) (leaf-home it)
                ax (- nx cx)
                ay (- ny cy)
                az (- nz cz)]
            (set it.target (if (< (+ (* ax ax) (* ay ay) (* az az)) (* it.range it.range)) 1 0)))
          (set it.target 0)))
    ;; Wen jemand eingelassen hat (admit), der bleibt so lange offen.
    (when (> it.hold 0)
      (set it.hold (- it.hold dt))
      (if (> it.hold 0)
          (set it.target 1)
          (do
            (set it.opener nil)
            (when (and (= it.mode :switch) (not it.stay-open))
              (set it.target 0)
              (set it.pace nil)))))
    ;; Verschlossen: zum Ausgangsort und dort bleiben, wer auch kommt.
    (when it.locked (set it.target 0))
    (if (and (not= it.swing 0) (> dt 0))
        ;; Drehtür: Das Blatt schwingt um seine Angel. Sein Mittelpunkt läuft auf einem Kreisbogen (als
        ;; Geschwindigkeit, damit es schiebt, was im Weg steht), seine Drehung wird gesetzt.
        (let [place (engine.slot it.entity)
              comer (or it.opener (and (= it.mode :door) near))
              ;; Mit fester Richtung gilt bei geschlossenem Blatt die der Daten; ein offenes behält seinen Sinn,
              ;; bis es zu ist (ein Spielstand kann ihn anders gesetzt haben), damit es nicht springt.
              _ (when (and it.fixed-swing (= it.progress 0)) (set it.sense 1))
              _ (when (and (not it.fixed-swing) comer (= it.progress 0) (= it.target 1) (not= (lever-x it) 0))
                  ;; Eine Tür, die von selbst aufgeht, schwingt von dem weg, der kommt.
                  (set it.sense (sense-for it comer)))
              step (/ (* (pace-of it) dt) (math.abs it.swing))
              gap (- it.target it.progress)
              next-progress (+ it.progress (math.max (- step) (math.min step gap)))
              ;; Die Angel steht fest: vom Ausgangsort aus um ihren Versatz, gedreht wie das Blatt dort.
              cos-home (math.cos it.home-yaw)
              sin-home (math.sin it.home-yaw)
              pivot-x (+ it.home-x (* cos-home it.hinge-x) (* sin-home it.hinge-z))
              pivot-z (+ it.home-z (- (* sin-home it.hinge-x)) (* cos-home it.hinge-z))
              yaw (+ it.home-yaw (* (math.rad it.swing) it.sense next-progress))
              cos-yaw (math.cos yaw)
              sin-yaw (math.sin yaw)
              goal-x (- pivot-x (* cos-yaw it.hinge-x) (* sin-yaw it.hinge-z))
              goal-z (+ (- pivot-z (- (* sin-yaw it.hinge-x))) (- (* cos-yaw it.hinge-z)))
              blocked (puppet-blocked? it x y z goal-x y goal-z yaw
                                       (* (math.rad it.swing) (- next-progress it.progress)))
              progress (if blocked it.progress next-progress)]
          (when (and (= it.mode :loop) (= gap 0))
            (set it.wait (- it.wait dt))
            (when (<= it.wait 0)
              (set it.target (- 1 it.target))
              (set it.wait it.pause)))
          ;; Ankunft im Schwenk gilt in diesem Schritt; ein ganz kurzer Weg meldet auch den Beginn.
          (note-motion it (if (> progress it.progress) 1 (< progress it.progress) -1 0) false)
          (set it.progress progress)
          (report it (>= progress passable-from))
          (if blocked
              (set-velocity it 0 0 0)
              (do
                (when place (tset engine.rotation-y place yaw))
                (set-velocity it (/ (- goal-x x) dt) 0 (/ (- goal-z z) dt))))
          (when (= progress it.target) (note-motion it 0 true)))
        (or (<= total 0) (<= dt 0))
        (set-velocity it 0 0 0)
        (let [ux (/ it.dx total)
              uy (/ it.dy total)
              uz (/ it.dz total)
              ;; Wo er auf seiner Strecke steht, gemessen am wirklichen Ort.
              along (+ (* (- x it.home-x) ux) (* (- y it.home-y) uy) (* (- z it.home-z) uz))
              left (- (* it.target total) along)
              arrived (< (math.abs left) 0.0005)]
          ;; Die Körperwelt fährt erst nach dem Skript: Ankunft erst am tatsächlich erreichten Ort melden.
          (when arrived (note-motion it 0 true))
          (report it (>= along (* passable-from total)))
          (when (and arrived (= it.mode :loop))
            (set it.wait (- it.wait dt))
            (when (<= it.wait 0)
              (set it.target (- 1 it.target))
              (set it.wait it.pause)))
          (if arrived
              (set-velocity it 0 0 0)
              ;; Das letzte Stück so langsam, dass er genau ankommt.
              (let [pace (math.max (- (/ (math.abs left) dt)) (math.min (/ (math.abs left) dt) (pace-of it)))
                    signed (if (< left 0) (- pace) pace)
                    blocked (puppet-blocked? it x y z (+ x (* ux signed dt)) (+ y (* uy signed dt))
                                             (+ z (* uz signed dt)) it.home-yaw 0)]
                (if blocked
                    (set-velocity it 0 0 0)
                    (set-velocity it (* ux signed) (* uy signed) (* uz signed)))
                (note-motion it (if blocked 0 (> signed 0) 1 (< signed 0) -1 0) false)))))))

(fn passable? [it]
  "Ob der Mover so weit offen steht, dass sein Durchgang als offen gilt: ab 85 % seines Wegs oder Schwenks, dieselbe
  Schwelle wie für seine Tür in der Wegfindung. Für alles, was nach dem Stand einer Tür fragt (etwa Schall)."
  (if (not= it.swing 0)
      (>= it.progress passable-from)
      (let [total (math.sqrt (+ (* it.dx it.dx) (* it.dy it.dy) (* it.dz it.dz)))
            (x y z) (position it)]
        (and (> total 0) (not= x nil)
             (>= (+ (* (- x it.home-x) (/ it.dx total)) (* (- y it.home-y) (/ it.dy total))
                    (* (- z it.home-z) (/ it.dz total)))
                 (* passable-from total))))))

(fn free-door [it]
  "Öffnet und entriegelt die Tür der Wegfindung eines Movers, der fort ist, solange sie noch ihm gehört (kein
  Nachfolger am selben Ort hat sie übernommen): Sonst plant ein NPC hindurch und wartet für immer davor."
  (when (and it.nav-door (= (. shared.by-door it.nav-door) it))
    (engine.set-nav-door-locked it.nav-door false)
    (engine.set-nav-door-open it.nav-door true)
    (tset shared.by-door it.nav-door nil))
  (set it.nav-door nil))

(fn retire [it]
  "Die Zeile Mover ist fort (F6), die Entity lebt: Tür der Wegfindung frei, Körper anhalten; einen Körper, den
  der Mover selbst angelegt hat, abnehmen."
  (free-door it)
  (if (. shared.lines it :body)
      (engine.remove-body it.entity)
      (set-velocity it 0 0 0))
  (tset shared.lines it nil))

(fn renewed-away? [it]
  "Ob ein Mover aus einer Szenendatei mit seiner Entity verschwand, während seine Szene weiterlebt (F6 hat die Entity
  neu angelegt, ohne Zeile Mover). Eine abgeräumte Szene (Kachel einer Welt) hat keine Entities mehr; ihre Türen
  bleiben im letzten Stand für den Nachfolger am selben Ort."
  (let [line (. shared.lines it)
        instance (and line line.instance)]
    (and instance (= (type instance.entities) :table) (> (length instance.entities) 0))))

(fn line-gone? [it]
  "Ob ein Mover aus einer Szenendatei seine Zeile verloren hat (F6): Er ist nicht mehr die Komponente seiner Entity."
  (and (. shared.lines it) (not= (component-of it.entity Mover) it)))

(fn step-all [dt near]
  "Ein Schritt aller Mover; merkt nicht, wer ruft (step-movers oder der Automatismus in step-along)."
  (var index 1)
  (while (<= index (length shared.all))
    (let [it (. shared.all index)
          live (alive? it)
          gone (and live (line-gone? it))]
      (when gone (retire it))
      (if (and live (not gone))
          (do
            (let [count (or it.denied 0)]
              (set it.denied 0)
              (set it.events 0)
              (advance it dt near)
              (let [flags it.events]
                (set it.events 0)
                (send-moved it flags count)))
            (set index (+ index 1)))
          ;; Seine Entity gibt es nicht mehr (Szene abgeräumt) oder seine Zeile (F6): aus der Liste.
          (do
            (when (and (not live) (renewed-away? it)) (free-door it))
            (tset shared.lines it nil)
            (when (= (. shared.by-entity it.entity) it) (tset shared.by-entity it.entity nil))
            (table.remove shared.all index))))))

(fn mover-of [entity]
  "Der Mover zu einer Entity (Kennung oder Thing), oder nil."
  (let [it (. shared.by-entity (if (= (type entity) :table) entity.entity entity))]
    (when (and it (engine.alive? it.entity)) it)))

(fn untouched? [it]
  "Ob der Mover dasteht, wie er angelegt wurde: Dann braucht das Gedächtnis einer Welt keinen Eintrag für ihn.
  Einer, der von selbst pendelt, ist es nie."
  (and (not= it.mode :loop) (= it.target 0) (= it.progress 0) (= it.sense 1) (<= it.hold 0)
       (= it.locked it.born-locked) (= (or it.motion 0) 0) (= (or it.denied 0) 0)))

(fn capture-mover [it bare]
  "Der Stand des Movers als schlichte Tabelle für einen Spielstand: target (auch ein Anteil aus open-to), pace (das
  Tempo dieser Fahrt, nur wenn gesetzt), progress, sense, wait, hold, locked,
  open (der Stand seiner Tür in der Wegfindung) und body (der Abzug seiner Entity aus snapshots.fnl; mit bare
  ohne ihn, für Abzüge von Szenen, die die Entity schon unter ihrem Namen führen)."
  (let [;; Hält ihn jemand offen, für den er im nächsten Schritt erst aufschwingt, steht die Richtung für diesen
        ;; schon im Stand: Wer es war, kommt nicht mit.
        pending (and (not= it.swing 0) (not it.fixed-swing) (not it.locked) it.opener (> it.hold 0) (= it.progress 0)
                     (not= (lever-x it) 0) (alive? it.opener))
        data {:target it.target :progress it.progress :sense (if pending (sense-for it it.opener) it.sense)
              :wait it.wait :hold (math.max 0 it.hold) :locked it.locked :open (= it.passable true)}]
    ;; Das Tempo einer Fahrt aus open-to; ohne sie hat der Stand den Eintrag nicht.
    (when it.pace (set data.pace it.pace))
    ;; Nur laufende oder ausstehende Meldungen brauchen einen Stand.
    (when (not= (or it.motion 0) 0) (set data.motion it.motion))
    (when (> (or it.denied 0) 0) (set data.denied it.denied))
    (when (not bare)
      (set data.body ((. (require :snapshots) :capture) it.entity)))
    data))

(fn restore-mover [it data]
  "Setzt den Mover auf einen Stand aus capture-mover: erst seine Entity (wenn der Stand ihren Abzug trägt), dann
  seine eigenen Felder, zuletzt seine Tür in der Wegfindung. Der Mover ist dafür frisch an seinem Ausgangsort
  angelegt. Was im Stand fehlt oder keine Zahl ist, bleibt, wie es ist. Wahr, wenn data ein Stand ist."
  (if (not= (type data) :table)
      false
      (do
        (when data.body ((. (require :snapshots) :restore) it.entity data.body))
        ;; Ein Anteil zwischen den Enden (open-to) gilt nur für Mover mit Schalter; sonst eines der Enden.
        (when (and (= (type data.target) :number) (= data.target data.target))
          (set it.target (if (= it.mode :switch) (math.max 0 (math.min 1 data.target))
                             (>= data.target 0.5) 1
                             0)))
        (set it.pace (if (and (= (type data.pace) :number) (> data.pace 0) (< data.pace math.huge)) data.pace nil))
        (when (= (type data.progress) :number) (set it.progress (math.max 0 (math.min 1 data.progress))))
        (when (= (type data.sense) :number) (set it.sense (if (< data.sense 0) -1 1)))
        (when (= (type data.wait) :number) (set it.wait data.wait))
        (when (= (type data.hold) :number) (set it.hold (math.max 0 data.hold)))
        (set it.opener nil)
        (set it.motion (if (or (= data.motion 1) (= data.motion -1)) data.motion 0))
        (set it.denied (if (and (= (type data.denied) :number) (>= data.denied 0)
                               (< data.denied math.huge)) (math.floor data.denied) 0))
        (when (= (type data.locked) :boolean)
          (set it.locked data.locked)
          (when it.nav-door (engine.set-nav-door-locked it.nav-door data.locked)))
        ;; Die Tür der Wegfindung auf den Stand des Blatts; ohne Gitter gilt er, sobald sie angemeldet ist (advance
        ;; meldet ihn im nächsten Schritt).
        (report it (and (= data.open true) (not it.locked)))
        true)))


(fn step-movers [dt near]
  "Bewegt alle Mover um einen Schritt. near: die Figur (oder ein anderes Thing), nach der sich Türen richten. Ein
  Spiel, das dies selbst ruft, behält den Takt: Die Engine schreitet dann nicht von selbst (Mover aus Zeilen einer
  Szene bis zum nächsten Weltleeren)."
  (entity-scripts.claim :movers)
  (step-all dt near))

;; Ein Spielskript ruft step-movers selbst; hat es das nie getan (eine Szene nur mit Skripten an Entities), läuft der
;; Schritt von selbst mit, sonst stünde jede Tür. Wer es je selbst gerufen hat (auch nur außerhalb seines Pausenmenüs),
;; behält dafür die Kontrolle für den ganzen Lauf; Mover aus Zeilen einer Szene schreitet die Engine nach einem
;; Weltleeren wieder selbst (self-step), bis das Spiel erneut ruft.
;; Eine Tür mit mode=door richtet sich dabei nach der Spielfigur der Szene (die erste Komponente PlayerFigure).
;; Mover aus einer Szenendatei schreiten auch in einer Szene ohne ein einziges Verhalten (eine Plattform, eine Tür:
;; nur Zeilen), über step-always; mit Verhalten schreitet step-along, der zweite Weg tritt dann zurück.
(fn scene-figure []
  "Die Spielfigur der Szene (erstes PlayerFigure-Exemplar), nach der sich Türen mit mode=door richten, oder nil. Gibt
  es keine, aber eine Tür mode=door aus einer Szene, einmal ein Hinweis."
  (let [list (members :PlayerFigure)]
    (if (> list.count 0) (. list 1)
        (do
          (when (and shared.door-line (not told.figure))
            (set told.figure true)
            (print (.. "Hinweis: Mover mit mode=door öffnen vor der Spielfigur der Szene (PlayerFigure); diese Szene hat"
                       " keine. Ein Spielskript mit eigener Figur ruft (step-movers dt figur)."))
            (io.flush))
          nil))))

(entity-scripts.step-along :movers
                           (fn [dt]
                             (set shared.stepped true)
                             ;; Schreitet alle Mover, auch die aus dem Code: ruht nach dem ersten eigenen Aufruf
                             ;; für den ganzen Lauf (Zeilen einer Szene schreitet nach dem Weltleeren self-step).
                             (when (not (entity-scripts.claimed-ever? :movers))
                               (step-all dt (scene-figure)))))

;; Selbstlauf (entity_scripts.self-step): ruht, sobald ein Spielskript step-movers rief; nach step-along nicht doppelt.
(entity-scripts.self-step :movers
                          (fn [dt]
                            (if shared.stepped
                                (set shared.stepped false)
                                (when shared.scene-line (step-all dt (scene-figure))))))

{: announce-new : moved : Movable : Mover : mover : go : toggle : admit : open-to : lock : unlock : locked? : in-swing? : passable? : step-movers
 : announce-doors : door-box : door-mover : doors? : door-between : mover-of : untouched? : capture-mover : restore-mover
 : leaf-home}
