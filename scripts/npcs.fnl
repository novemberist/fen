;; Figuren, die sich selbst bewegen (NPCs): Sie finden ihren Weg über ein Gitter, das die Engine aus der unbeweglichen
;; Kollision der Szene ableitet, gehen ihn als Spielfigur (Kapsel mit Stufen und Schrägen, wie die Figur des
;; Spielers) und zeigen dabei die passenden Bewegungsabläufe.
;;
;;   (local {: navigate : npc : go-to : wander : follow : halt : step-npcs} (require :npcs))
;;   (navigate x z 40)                           ; in init, nachdem die Szene steht: Boden im Umkreis abtasten
;;   (set state.guard (npc {:x 3 :y 1 :z -4 :model "assets/models/walker.glb"
;;                          :animations {:idle "Stehen" :walk "Gehen" :run "Laufen" :jump "Springen"}}))
;;   (go-to state.guard 10 -2)                   ; geht dorthin; wahr, wenn es einen Weg gibt
;;   (go-to state.guard 10 -2 4.5)               ; dasselbe mit Höhe: ins Stockwerk, dessen Boden unter 4.5 liegt
;;   (go-to state.guard 10 -2 nil {:face 1.57})  ; und dort in diese Richtung blicken (Bogenmaß, 0 blickt entlang +z);
;;                                               ; {:face [x z]} blickt zu einem Ort
;;   (wander state.guard 12)                     ; schlendert im Umkreis um seinen jetzigen Ort, mit Pausen
;;   (follow state.guard state.figure 2.5)       ; folgt einem Thing und hält diesen Abstand
;;   (go-along state.guard [[3 0 -4] [3 0 2] [8 0 2]] {:face [9 2]})   ; geht diese Orte der Reihe nach ab
;;   (halt state.guard)                          ; bleibt stehen
;;   (set-control state.guard false)             ; Steuerung abgeben: nur Physik und Spiel bewegen ihn; true übernimmt
;;   (face state.guard 1.57)                     ; dreht sich im Stand weich in diese Richtung (Bogenmaß, 0: entlang +z)
;;   (face state.guard 4 -2)   (face state.guard [4 -2])   (face state.guard state.figure)   ; … zu einem Ort, einem Thing
;;   (set-pace state.guard :run)                 ; rennt von nun an (run-speed), (set-pace state.guard :walk) geht wieder
;;   (go-to state.guard 10 -2 nil {:pace :run})  ; dasselbe als Angabe am Befehl (auch an go-along)
;;   (step-npcs dt)                              ; in update: bewegt alle
;;   (engine.follow-nav x z) (engine.advance-nav)   ; in update, große Welten: das Gitter wandert mit der Figur
;;   state.guard.arrived                         ; wahr, sobald ein Ziel aus go-to erreicht ist
;;
;; navigate nimmt als vierten Wert Einstellungen: cell (Größe einer Zelle, Vorgabe 0.5), top (Höhe, aus der
;; abgetastet wird, Vorgabe 60), climb (Stufe, die eine Figur noch geht, Vorgabe 0.4), radius (Abstand von Wänden und
;; Kanten, Vorgabe 0.5), headroom (Platz, den eine Figur nach oben braucht, Vorgabe 1.8), keep (ein Ort [x y z]:
;; Nur was von dort zu Fuß erreichbar ist, bleibt begehbar; Dächer und Tischplatten fallen weg). Das Gitter kennt
;; mehrere Böden übereinander (Stockwerke, Brücken, unter Dächern); wo ein Ort gemeint ist, wählt die Höhe den
;; Boden: den höchsten, der nicht über ihr liegt. In Gebäuden braucht es feine Zellen, damit Türen offen bleiben:
;; {:cell 0.25 :radius 0.3} lässt eine Tür von einem Meter passieren.
;; Nach Änderungen am Level (eine Wand kommt dazu) ruft man navigate neu auf. Türen, Kisten und andere Figuren kennt
;; das Gitter nicht: Sie sind beweglich; Figuren schieben einander beiseite.
;; Leitern (engine.ladder für die Physik, engine.nav-ladder für die Wegfindung, in Szenen die Eigenschaft ladder für
;; beides): Führt der Weg über eine Leiter, steigt der NPC hinauf, bis er oben aussteigt, oder hinab, ohne sich dabei
;; von der Leiter zu entfernen; der Ablauf ist animations.climb, sonst der fürs Stehen.
;; Wege am Gitter vorbei: (go-along who orte einstellungen) schickt den NPC über eine Folge von Orten, die das Spiel
;; nennt (Kontrollpunkte einer Mission, ein Weg aus den Daten eines Levels), statt die Wegfindung suchen zu lassen.
;; Ein Ort ist [x y z] oder {:x :y :z}; y ist die Höhe des Bodens dort (ein Ort gilt erst auf seiner Höhe als
;; erreicht, auf einen Meter genau). Er geht von Ort zu Ort in gerader Linie; ob dazwischen etwas steht, prüft
;; niemand. Am letzten Ort ist er angekommen (who.arrived) und blickt nach face wie bei go-to. Einstellungen: face,
;; from (die Nummer des ersten Orts, Vorgabe 1), approach (true: zum ersten Ort über die Wegfindung, wenn sie einen
;; Weg dorthin kennt). (go-along who nil einstellungen) nimmt die zuletzt genannte Folge wieder auf, beim ersten Ort,
;; den er noch nicht erreicht hatte (who.route-at; nach dem Ankommen der letzte). Türen der Wegfindung, durch deren
;; Durchgang eine Strecke führt, lässt er öffnen und wartet davor wie auf gesuchten Wegen; Leitern steigt er, wenn
;; zwei Orte nacheinander an ihrem Fuß und an ihrem Ende liegen. Kommt er nicht voran, versucht er es über die
;; Wegfindung zum nächsten Ort und geht von dort die Folge weiter; kennt sie keinen Weg, bleibt es bei der geraden
;; Linie. Wandert die Wegfindung mit (follow-nav), plant er solche Wege nicht neu.
;; Im Stand drehen: (face who ziel) gibt dem NPC eine Blickrichtung, in die er sich weich dreht, sobald und solange
;; er steht: ein Winkel, ein Ort (zwei Zahlen x z, [x z] oder {:x :z}) oder ein Thing (dessen Ort im Augenblick des
;; Aufrufs: Wer einem bewegten Ziel nachsehen soll, ruft face je Schritt; das legt nichts an). Sie gilt, bis er sie
;; erreicht hat oder einen neuen Befehl bekommt (go-to, go-along, wander, follow, halt löschen sie; (face who nil)
;; auch); „bleib stehen und sieh dorthin“ ist also (halt who) und dann (face who ziel). Wer gerade geht, blickt,
;; wohin er geht, und dreht sich nach dem Stehenbleiben. Liefert den Winkel oder nil.
;; Tempo: (set-pace who :run) lässt ihn mit run-speed gehen und den Laufablauf zeigen, (set-pace who :walk) wieder mit
;; seinem Gehtempo; es gilt, bis es anders gesetzt wird, auch über neue Befehle hinweg. (pace-of who) sagt, was gilt.
;; Geduckt und liegend bleibt er langsam (der Anteil der Haltung gilt für beide).
;; Jeder NPC würfelt aus seiner eigenen Folge (who.seed, beim Schlendern); ihr Anfangswert ist seine Nummer in der
;; Reihenfolge des Anlegens oder die Einstellung seed (etwa aus dice.seed-for nummer folge: verrührt, ohne
;; Zusammenhang zwischen den ersten Würfen benachbarter Nummern).
;; Mit :puppet (true oder die Einstellungen aus puppets.fnl) bekommt der NPC für sein Modell eine Gliederpuppe
;; (who.puppet): Sie liegt bereit, bis jemand sie fallen lässt (collapse, etwa wenn eine Figur außer Gefecht ist). Das
;; Spiel ruft dann in update auch (step-puppets dt).
;; (retire who) nimmt einen NPC aus dem Betrieb (kein Körper, kein Schritt mehr), (revive who) nimmt ihn wieder
;; hinein: Die Kapsel bekommt ihren Körper zurück, und zwar dort, wo sein Modell steht, wenn es als Puppe gefallen
;; und wieder aufgestanden ist (puppets.rise).
;; (set-control who false) gibt die Steuerung ab (dieselbe Funktion wie für die Spielfigur, controllers.fnl; das
;; Feld control setzen wirkt ebenso): Er bleibt Körper der Welt und im Betrieb, aber sein Schritt schreibt weder Tempo noch
;; Drehung, Weg, Stillstandsuhr oder Parameter des Graphen (der Graph läuft mit den zuletzt gesetzten weiter). Physik
;; und Spiel bewegen ihn (ein Sprungfeld setzt sein Tempo). Befehle in dieser Zeit (go-to, halt, face …) merkt er;
;; (set-control who true) übernimmt wieder: Er plant vom jetzigen Ort neu und dreht sich weich weiter.
;; Grenzen: höchstens sechs Böden übereinander und 512 Zellen je Seite. Gedacht für eine überschaubare Zahl von
;; Figuren, nicht für Mengen.
(import-macros {: generic : method : component} :types-macros)
(local engine (require :engine))
(local notes (require :component_notes))
;; Die Adresse bleibt auch bei neuem Gitter und clear-world fest; F5 liest das Modul neu.
(local path-points (engine.path-points))
(local {: Thing : position : alive? : component-of : members} (require :things))
(local scenes (require :scenes))
(local {: Character : set-stance : fit-capsule : stance-height : stances : face : follow-root : upright : set-control}
       (require :controllers))
(local entity-scripts (require :entity_scripts))
(local graphs (require :animation_graphs))
(local ct (require :component_types))
;; Der mitgelieferte Animationsgraph der NPCs (Vorgabe mit :animations): wählt Abläufe, Tempo und Oberkörper.
(local default-graph "assets/animations/npc.animgraph")
;; Der mitgelieferte Figurengraph mit Namensalternativen (auch Vorgabe von PlayerFigure): Vorgabe für NPCs aus Zeilen.
(local player-graph "assets/animations/player.animgraph")

(fn natural-pace [paces gait fallback]
  "Das Tempo, für das der Ablauf der Gangart gait gemacht ist: aus paces, sonst fallback."
  (or (and paces (. paces gait)) fallback))
(local {: ladders} (require :areas))
(local movers (require :movers))
(local puppets (require :puppets))
;; chance: eine Zahl von 0 bis 0,999 aus der festen Folge je NPC (Stand in who.seed); so verhält sich eine Szene jedes
;; Mal gleich.
(local {: chance} (require :dice))

;; Ein NPC ist ein Thing (seine Kapsel). body ist sein sichtbares Modell, path die Wegpunkte (je drei Zahlen
;; hintereinander), count ihre Zahl, at der nächste (doors: je Wegpunkt die Tür der Wegfindung auf dem Weg dorthin
;; oder false); mode sagt, was er vorhat (:idle :go :wander :follow).
;; wish-x und wish-z sind die Geschwindigkeit, die er gerade will; rank ist seine Nummer in der Reihenfolge des
;; Anlegens, und wer einem mit kleinerer Nummer im Weg steht, weicht für yield-time Sekunden vor yield-to zurück.
;; puppet ist die Gliederpuppe seines Modells (puppets.fnl) oder nil.
;; Für Wege am Gitter vorbei (go-along, mode :along): route sind die genannten Orte (je drei Zahlen hintereinander),
;; route-count ihre Zahl, route-at der nächste, den er noch nicht erreicht hat (nach dem letzten: route-count + 1),
;; route-shift, um wie viel die Nummern in path denen in route voraus sind (path beginnt dann mit einem Stück über
;; die Wegfindung). walk-speed: solange er rennt (set-pace), sein Gehtempo; sonst nil. Neue Felder kommen ans Ende
;; (Ausnahme control: vor speed, damit der Inspektor es zuerst zeigt; npc ist der einzige Aufruf nach Stellen).
;; Npc ist eine Komponente mit Schema (Zeile `Npc task=wander` in einer Szene, Inspektor im Editor); npc füllt die
;; Felder nach Stellen. Die Einstellungen der Zeile (task, goal,
;; waypoints, loop) stehen am Ende; npc aus dem Skript lässt sie nil. Kein Feld steht im Spielstand der
;; Komponenten ({:save false}): Den Stand eines NPC trägt capture-npc, für NPCs aus Szenen als Eintrag npcs im Abzug
;; der Szene (snapshots.fnl), der auch Kapsel, Modell, Weg und Türen nachführt.
(component Npc Character "Figur, die selbst geht: steht, schlendert, folgt, geht zu einem Ziel oder einen Rundgang ab; den Weg findet sie über das Wegnetz der Szene (navigation)."
  :icon "walk" :label "NPC"
  ;; Vorschau im Editor: die Kapsel (die Lage sind die Füße, auf dem Boden darunter wie :settle) mit einem Pfeil in
  ;; Blickrichtung, Ziel, Rundgang oder Umkreis je Aufgabe.
  :preview [{:shape "capsule" :radius "radius" :height "height" :origin "feet" :settle true :facing true}
            {:shape "target" :entity "goal" :when {:field "task" :values ["go" "follow"]}}
            {:shape "route" :entities "waypoints" :loop "loop" :when {:field "task" :values ["patrol"]}}
            {:shape "circle" :radius "range" :when {:field "task" :values ["wander"]}}]
  ;; Gruppen im Inspektor (Inspektor v2): Aufgabe zuerst, Folge frei vom Struct.
  :groups [[task "Aufgabe" task goal waypoints loop range distance]
           [movement "Bewegung" speed run-speed]
           [capsule "Kapsel" height radius]]
  [body :runtime "Das sichtbare Modell (eigene Entity an der Kapsel)" {:save false}]
  [animations :runtime "Rollen der Abläufe (idle, walk, run …) zu Namen im Modell" {:save false}]
  ;; Vor speed, damit der Inspektor es wie bei PlayerFigure zuerst zeigt (npc füllt nach Stellen, einziger Aufruf).
  [control :boolean true "Die mitgelieferte Steuerung führt den NPC (Aufgabe, Weg, Tempo, Drehung, Abläufe); aus: Er bleibt Körper der Welt, nur Physik und Spiel bewegen ihn (Sprungfeld, Rückstoß, Zwischensequenz), Aufgabe und Weg bleiben gemerkt. Zur Laufzeit: controllers.set-control" {:label "Steuerung" :save false}]
  [speed :number 1.6 "Gehtempo" {:unit "m/s" :min 0 :label "Tempo" :save false}]
  [run-speed :number 4.5 "Lauftempo (set-pace :run)" {:unit "m/s" :min 0 :label "Lauftempo" :save false}]
  [mode :runtime "Was er gerade tut (:idle :go :wander :follow :along)" {:save false}]
  [path :runtime "Wegpunkte, je drei Zahlen" {:save false}]
  [count :runtime "Zahl der Wegpunkte" {:save false}]
  [at :runtime "Nächster Wegpunkt" {:save false}]
  [arrived :runtime "Am Ziel" {:save false}]
  [home-x :runtime "Mitte des Schlenderns x" {:save false}]
  [home-z :runtime "Mitte des Schlenderns z" {:save false}]
  [range :number 10 "wander: Umkreis um den Ort, an dem er beginnt" {:unit "m" :min 0 :label "Umkreis" :save false :only {:field "task" :values ["wander"]}}]
  [target :runtime "Wem er folgt" {:save false}]
  [distance :number 2 "follow: so nah kommt er dem Ziel" {:unit "m" :min 0 :label "Abstand" :save false :only {:field "task" :values ["follow"]}}]
  [wait :runtime "Restzeit der Pause" {:save false}]
  [stuck :runtime "Zeit ohne Vorankommen" {:save false}]
  [last-x :runtime "Ort im letzten Schritt x" {:save false}]
  [last-z :runtime "Ort im letzten Schritt z" {:save false}]
  [air-time :runtime "Zeit in der Luft" {:save false}]
  [seed :runtime "Stand seiner Zufallsfolge" {:save false}]
  [height :number 1.8 "Höhe der Kapsel im Stehen" {:unit "m" :min 0.2 :label "Höhe" :save false}]
  [rank :runtime "Nummer in der Reihenfolge des Anlegens" {:save false}]
  [wish-x :runtime "Gewollte Geschwindigkeit x" {:save false}]
  [wish-z :runtime "Gewollte Geschwindigkeit z" {:save false}]
  [yield-to :runtime "Wem er ausweicht" {:save false}]
  [yield-time :runtime "Restzeit des Ausweichens" {:save false}]
  [radius :number 0.3 "Halbmesser der Kapsel" {:unit "m" :min 0.05 :label "Halbmesser" :save false}]
  [tall :runtime "Höhe im Stehen" {:save false}]
  [stance :runtime "Haltung" {:save false}]
  [goal-x :runtime "Gemerktes Ziel x" {:save false}]
  [goal-y :runtime "Gemerktes Ziel y" {:save false}]
  [goal-z :runtime "Gemerktes Ziel z" {:save false}]
  [doors :runtime "Türen der Wegfindung je Wegpunkt" {:save false}]
  [paces :runtime "Tempo, für das die Abläufe gemacht sind" {:save false}]
  [face :runtime "Blick nach dem Ankommen" {:save false}]
  [facing :runtime "Blick, in den er sich dreht" {:save false}]
  [puppet :runtime "Gliederpuppe des Modells" {:save false}]
  [route :runtime "Orte von go-along, je drei Zahlen" {:save false}]
  [route-count :runtime "Zahl der Orte" {:save false}]
  [route-at :runtime "Nächster Ort" {:save false}]
  [route-shift :runtime "Versatz zwischen path und route" {:save false}]
  [walk-speed :runtime "Gehtempo, solange er rennt" {:save false}]
  [starting :runtime "Erste Wahl des Ablaufs steht aus" {:save false}]
  [graph :runtime "Animationsgraph" {:save false}]
  [root-motion :runtime "Weg aus dem Ablauf" {:save false}]
  [task :enum "stand" "Was er von selbst tut: stand steht, wander schlendert im Umkreis, follow folgt dem Ziel, go geht zum Ziel, patrol geht die Wegpunkte ab" {:choices ["stand" "wander" "follow" "go" "patrol"] :label "Aufgabe" :save false}]
  [goal :entity nil "go, follow: das Ziel (eine Marke oder Entity der Szene)" {:label "Ziel" :save false :only {:field "task" :values ["go" "follow"]}}]
  [waypoints :list [] "patrol: die Wegpunkte in Folge (Marken oder Entities der Szene; in der Datei Kennungen mit Komma, etwa p1,p2,p3)" {:items "entity" :label "Wegpunkte" :save false :only {:field "task" :values ["patrol"]}}]
  [loop :boolean false "patrol: nach dem letzten Wegpunkt von vorn" {:label "Wiederholen" :save false :only {:field "task" :values ["patrol"]}}]
  [called :runtime "Name der Entity in der Szene (für Meldungen)" {:save false}]
  [aim :runtime "Ziel aus goal: eine Entity oder ein Ort [x y z]" {:save false}]
  [stops :runtime "Orte aus waypoints, je [x y z]" {:save false}]
  [begun :runtime "Ob die Aufgabe aus der Szene begonnen hat (false: steht aus; nil: NPC aus dem Skript)" {:save false}]
  [leg :runtime "patrol über das Wegnetz: der Wegpunkt, zu dem er gerade geht" {:save false}]
  [released :runtime "Ob die Steuerung im letzten Schritt abgegeben war (dann plant er beim Übernehmen neu)" {:save false}]
  [crossing :runtime "Der Wegpunkt am Ende der Leiter, die er gerade nimmt (bis dahin plant er nicht neu), sonst nil" {:save false}])

;; Hinter dem & folgen x, z, y und die Einstellungen: mehr Werte, als der Dispatch zählt.
(generic go-to [who & rest])
(generic go-along [who & rest])
(generic wander [who range])
(generic follow [who target distance])
(generic halt [who])
(generic set-pace [who pace])
(generic retire [who])
(generic revive [who & rest])

(local shared (or (rawget _G :__engine-npcs)
                  (let [fresh {:all []}]
                    (rawset _G :__engine-npcs fresh)
                    fresh)))
(fn finite? [x]
  (and (= (type x) :number) (= x x) (< (math.abs x) math.huge)))

;; Für Gegenverkehr erst bei Bedarf je NPC-Schritt aufbauen. Leere Spalten und Zellen werden wiederverwendet.
(local traffic {:grid {} :columns [] :buckets [] :ready false})

(when (not shared.last-rank)
  (set shared.last-rank (accumulate [rank 0 _ npc (ipairs shared.all)] (math.max rank npc.rank))))
(engine.on-clear :npcs (fn []
                        (set shared.all [])
                        (set traffic.ready false)
                        (set shared.last-rank 0)
                        (set shared.version nil)
                        (set shared.scene-line nil)))
;; So nah an einem Wegpunkt gilt er als erreicht, wenn er auch auf dessen Höhe steht (nicht ein Stockwerk darunter).
(local reached 0.45)
(local reached-height 1.0)
;; Wer so lange nicht vorankommt und einen anderen NPC vor sich hat, der ihm entgegenwill, lässt ihm den Vortritt:
;; Er geht für eine Weile dessen Weg mit (auf einer Treppe also zurück), bis Platz zum Ausweichen ist.
(local yield-after 0.4)
(local yield-for 2.5)
(local yield-reach 1.5)
;; Tempo auf einer Leiter, hinauf und hinab, und der Anteil davon, mit dem es oben nach vorn geht.
(local climb-speed 2.2)
(local climb-ahead 0.4)
;; Liegen zwei Wegpunkte weiter übereinander, führt eine Leiter zwischen ihnen.
(local rung-rise 0.6)
(local full-turn (* 2 math.pi))
;; Türen (movers.fnl): So viel Weg ist eine geschlossene Tür teurer als ein offener Durchgang; so nah davor lässt
;; ein NPC sie öffnen, und so nah wartet er, bis sie offen ist; so lange hält sie für ihn.
(local door-cost 3)
(local door-ask 2.5)
(local door-wait 1.3)
(local door-hold 3)

(fn register-nav [options]
  "Meldet am eben gebauten Gitter im Sammelblock die Leitern der Szenen, die Türen der Mover und keep an (options wie
  bei navigate). Liefert die Zahl begehbarer Böden danach. navigate ruft es nach build-nav, scene_navigation nach dem
  Bau in Portionen."
  (let [o (or options {})]
    (engine.begin-nav-update)
    ;; Die Leitern der Szenen (areas.fnl); vor keep, damit erreichbar bleibt, was nur über sie zu erreichen ist.
    (each [_ ladder (ipairs ladders)]
      (let [{: bottom : top} ladder]
        (engine.nav-ladder (. bottom 1) (. bottom 2) (. bottom 3) (. top 1) (. top 2) (. top 3))))
    ;; Die Türen unter den Movern (movers.fnl) werden Türen der Wegfindung.
    (movers.announce-doors (or o.cell 0.5))
    (when o.keep
      (engine.keep-nav (. o.keep 1) (. o.keep 2) (. o.keep 3)))
    (engine.end-nav-update)))

(fn navigate [x z half options]
  "Tastet den Boden um (x, z) im Umkreis half ab und liefert die Zahl begehbarer Böden."
  (let [o (or options {})
        found (engine.build-nav x z half (or o.cell 0.5) (or o.top 60) (or o.climb 0.4) (or o.radius 0.5)
                                (or o.headroom 1.8))
        finished (register-nav o)]
    ;; Ohne keep gilt der Rückgabewert von build-nav, nicht der der Registrierung.
    (if o.keep finished found)))

(fn npc [options]
  "Legt einen NPC an. options: x, y, z (Ort seiner Mitte) oder thing (eine vorhandene Entity als Kapsel), model und
  animations (wie bei controllers.figure), speed (Vorgabe 1.6), run-speed (Vorgabe 4.5), height (Vorgabe 1.8), paces
  (für welches Tempo die Abläufe gemacht sind, wie bei controllers.figure), puppet (true oder Einstellungen für
  puppets.puppet: Das Modell bekommt eine Gliederpuppe, die in who.puppet bereitliegt), graph (der Animationsgraph:
  ohne Angabe mit animations der mitgelieferte assets/animations/npc.animgraph, ein Pfad ein eigener, false keiner;
  wie bei controllers.figure), nodes (Ersetzungen der Knoten des Graphen, etwa {:upper \"Rumpf\"}), seed (Anfangswert seiner
  Zufallsfolge; Vorgabe seine Nummer), scale (gleichmäßige Größe des Modells; Vorgabe 1), control (false: beginnt mit
  abgegebener Steuerung, wie set-control). Das Modell blickt zu Beginn wie die Kapsel (ihre Drehung um die Hochachse)."
  (let [o (or options {})
        height (or o.height 1.8)
        entity (if o.thing
                   (if (= (type o.thing) :number) o.thing o.thing.entity)
                   (let [capsule (engine.spawn "assets/models/ball.obj")]
                     (engine.set-position capsule (or o.x 0) (or o.y 1) (or o.z 0))
                     capsule))
        body (when o.model (engine.spawn o.model))
        place (engine.slot entity)
        rank (+ shared.last-rank 1)
        _ (set shared.last-rank rank)
        who (Npc entity body o.animations (not= o.control false) (or o.speed 1.6) (or o.run-speed 4.5) :idle [] 0 1 false
                 0 0 0 nil 0 0 0 0 0 0 (or o.seed rank) height
                 rank 0 0 nil 0 (or o.radius 0.3) height :stand nil nil nil [] o.paces nil nil nil
                 [] 0 1 0 nil false (graphs.graph-for o.graph o.animations default-graph) (= o.root-motion true)
                 nil nil nil nil nil nil nil nil nil nil nil)]
    (when (and o.settle place)
      (let [x (. engine.position-x place) y (. engine.position-y place) z (. engine.position-z place)
            floor (engine.floor-under x y z o.depth entity)]
        (when floor (engine.set-position entity x (+ floor (* 0.5 height)) z))))
    (engine.body-capsule entity (or o.radius 0.3) height)
    (engine.set-nav-character-kind entity :npc)
    (engine.set-character entity 0.35 45)
    (when body
      ;; Das Modell hängt an der Kapsel, mit dem Ursprung (zwischen den Füßen) an ihrem Fuß.
      (engine.set-visible entity false)
      (engine.set-position body (. engine.position-x place) (- (. engine.position-y place) (* 0.5 height))
                           (. engine.position-z place))
      ;; Das Modell blickt wie die Kapsel (auch einer gedrehten Entity aus der Szene) und hat seine Größe, bevor
      ;; attach die Lage zur Kapsel festhält; danach folgt es ihr nur noch (Angehängtes übernimmt nichts Spätere).
      (engine.set-rotation body 0 (. engine.rotation-y place) 0)
      (when o.scale (engine.set-scale body o.scale))
      (engine.attach body entity)
      ;; Auch gestürzt, also von der Kapsel gelöst, gehört das Modell zu ihrer Szene (material_users.fnl).
      (ct.inherit body entity)
      ;; Wie bei Figure: sofort Stehen zeigen, die Uhr beginnt erst im ersten advance.
      ;; Der Animationsgraph wählt die Abläufe; seine Uhr steht bis zum ersten advance.
      (when who.graph
        (graphs.set-animation-graph body who.graph {:animations o.animations :nodes o.nodes :driven true}))
      ;; Die Gliederpuppe liegt nur bereit; nil, wenn das Modell keine Glieder hergibt.
      (when o.puppet
        (set who.puppet (puppets.puppet body (when (= (type o.puppet) :table) o.puppet)))))
    (table.insert shared.all who)
    (set traffic.ready false)
    who))

(fn take-path [who x z y]
  "Sucht den Weg vom Ort des NPC nach (x, z) und merkt ihn sich; wahr, wenn es einen gibt. y wählt das Stockwerk
  des Ziels; ohne y ist es das, auf dem er steht."
  (let [(px py pz) (position who)
        ;; Gibt es Türen, geht der Weg auch durch geschlossene; ohne sie bleibt die Suche, wie sie war.
        with-doors (movers.doors?)
        ;; Vor dem Aufruf bestimmt: Als Argument übersetzte Fennel die Abfrage in eine Funktion je Aufruf.
        cost (if with-doors door-cost nil)
        count (engine.find-path px py pz x (or y py) z cost)]
    (for [index 0 (- (* 3 count) 1)]
      (tset who.path (+ index 1) (. path-points index)))
    (for [index 1 count]
      (tset who.doors index (or (and with-doors (engine.path-door (- index 1))) false)))
    (set who.count count)
    (set who.at 1)
    (set who.crossing nil)
    (set who.stuck 0)
    (> count 0)))

(fn next-door [who]
  "Die nächste Tür der Wegfindung auf dem Rest des Wegs, oder false."
  (var found false)
  (var index who.at)
  (while (and (not found) (<= index who.count))
    (set found (. who.doors index))
    (set index (+ index 1)))
  found)

(method set-pace [(who Npc) pace]
  "Tempo des NPC: :run (er geht mit run-speed und zeigt den Laufablauf) oder :walk (wieder sein Gehtempo). Gilt, bis
  es anders gesetzt wird. Liefert pace."
  (if (= pace :run)
      (when (not who.walk-speed)
        (set who.walk-speed who.speed)
        (set who.speed who.run-speed))
      (= pace :walk)
      (when who.walk-speed
        (set who.speed who.walk-speed)
        (set who.walk-speed nil))
      (error (.. "set-pace: unbekanntes Tempo " (tostring pace) " (:walk oder :run)") 2))
  pace)

(fn pace-of [who]
  "Das Tempo, das set-pace dem NPC zuletzt gegeben hat: :run oder :walk."
  (if who.walk-speed :run :walk))

(method face [(who Npc) target other]
  "Gibt dem NPC eine Blickrichtung, in die er sich im Stand weich dreht: target ist ein Winkel (Bogenmaß, 0 blickt
  entlang +z), mit other zusammen ein Ort (x und z), eine Liste [x z] oder Tabelle {:x :z}, oder ein Thing (sein Ort
  jetzt). nil löscht sie. Liefert den Winkel, oder nil, wenn es keinen gibt."
  (let [place (engine.slot who.entity)
        kind (type target)]
    (var angle nil)
    (when place
      (let [x (. engine.position-x place)
            z (. engine.position-z place)]
        (if (and (= kind :number) (= other nil))
            (set angle target)
            (= kind :number)
            (set angle (math.atan2 (- target x) (- other z)))
            (and (= kind :table) (not= target.entity nil))
            (let [(tx _ tz) (position target)]
              (when tx (set angle (math.atan2 (- tx x) (- tz z)))))
            (= kind :table)
            (set angle (math.atan2 (- (or (. target 1) target.x) x) (- (or (. target 2) target.z) z))))))
    (set who.facing angle)
    angle))

(fn clear-yield [who]
  (set who.yield-to nil)
  (set who.yield-time 0))

(method go-to [(who Npc) x z y options]
  "Schickt den NPC zu diesem Ort. Wahr, wenn es einen Weg gibt; dann wird who.arrived wahr, sobald er da ist. y wählt
  das Stockwerk (der höchste Boden, der nicht über y liegt); ohne y bleibt er auf seinem. options (freiwillig): face,
  die Blickrichtung nach dem Ankommen (Bogenmaß) oder ein Ort [x z], zu dem er sich dann dreht; pace (:run oder
  :walk, wie set-pace)."
  (clear-yield who)
  (set who.arrived false)
  (set who.face (and options options.face))
  (set who.facing nil)
  (when (and options options.pace) (set-pace who options.pace))
  ;; Das Ziel bleibt gemerkt, bis er ankommt: Wandert die Wegfindung mit (follow-nav), plant er neu, auch wenn es
  ;; jetzt noch keinen Weg gab, weil das Ziel jenseits des Gitters lag.
  (set who.goal-x x)
  (set who.goal-y y)
  (set who.goal-z z)
  (let [found (take-path who x z y)]
    (set who.mode (if found :go :idle))
    found))

(fn lay-route [who from approach]
  "Legt den Weg des NPC aus seiner Folge von Orten (who.route) ab dem Ort from; mit approach vorweg das Stück über
  die Wegfindung von seinem Ort zu diesem ersten Ort, wenn sie eines kennt. Wahr, wenn es etwas zu gehen gibt."
  (let [route who.route
        total who.route-count
        first (math.max 1 (math.min from total))
        base (* 3 (- first 1))]
    (var lead 0)
    (var limit total)
    (when (and approach (> total 0))
      (when (take-path who (. route (+ base 1)) (. route (+ base 3)) (+ (. route (+ base 2)) 0.5))
        (set lead who.count)))
    (var from-x (. engine.position-x (engine.slot who.entity)))
    (var from-z (. engine.position-z (engine.slot who.entity)))
    (when (> lead 0)
      (set from-x (. who.path (- (* 3 lead) 2)))
      (set from-z (. who.path (* 3 lead))))
    (for [index first limit]
      (let [source (* 3 (- index 1))
            number (+ lead 1 (- index first))
            target (* 3 (- number 1))
            x (. route (+ source 1))
            y (. route (+ source 2))
            z (. route (+ source 3))]
        (tset who.path (+ target 1) x)
        (tset who.path (+ target 2) y)
        (tset who.path (+ target 3) z)
        ;; Eine Tür der Wegfindung, durch deren Durchgang diese Strecke führt: Er lässt sie öffnen wie auf jedem Weg.
        (tset who.doors number (movers.door-between from-x from-z x z y))
        (set from-x x)
        (set from-z z)))
    (set who.count (if (> total 0) (+ lead 1 (- limit first)) 0))
    (set who.at 1)
    (set who.stuck 0)
    (set who.route-shift (- (+ lead 1) first))
    (> who.count 0)))

(method go-along [(who Npc) points options]
  "Schickt den NPC über diese Orte, der Reihe nach und in gerader Linie von einem zum nächsten, ohne die Wegfindung
  zu fragen. points: eine Liste von [x y z] oder {:x :y :z} (y: die Höhe des Bodens am Ort); nil nimmt die zuletzt
  genannte Folge wieder auf, beim ersten Ort, den er noch nicht erreicht hatte. options (freiwillig): face (die
  Blickrichtung am letzten Ort wie bei go-to), from (Nummer des ersten Orts, Vorgabe 1), approach (true: zum ersten
  Ort über die Wegfindung, wenn sie einen Weg kennt), store (true: die Folge nur merken, ohne loszugehen). Wahr, wenn
  es Orte gibt; who.arrived wird wahr am letzten."
  (if (not (engine.slot who.entity))
      false
      (do
        (var first (or (and options options.from) 1))
        (if points
            (let [route who.route]
              (for [index 1 (length points)]
                (let [point (. points index)
                      base (* 3 (- index 1))]
                  (tset route (+ base 1) (or (. point 1) point.x))
                  (tset route (+ base 2) (or (. point 2) point.y))
                  (tset route (+ base 3) (or (. point 3) point.z))))
              (set who.route-count (length points)))
            ;; Wieder aufnehmen: Wer schon angekommen war, geht zum letzten Ort zurück.
            (when (not (and options options.from))
              (set first (math.min who.route-at who.route-count))))
        (set who.route-at (math.max 1 first))
        (if (and options options.store)
            ;; Nur merken: Was er gerade tut, bleibt; ein späteres (go-along who nil …) nimmt die Folge auf.
            (> who.route-count 0)
            (do
              (clear-yield who)
              (set who.arrived false)
              (set who.face (and options options.face))
              (set who.facing nil)
              (when (and options options.pace) (set-pace who options.pace))
              ;; Kein gemerktes Ziel: Ein neues Gitter der Wegfindung (follow-nav) plant diesen Weg nicht neu.
              (set who.goal-x nil)
              (let [found (lay-route who first (and options options.approach))]
                (set who.mode (if found :along :idle))
                found))))))

(method wander [(who Npc) range]
  "Lässt den NPC im Umkreis range um seinen jetzigen Ort schlendern: ein Ziel, eine Pause, das nächste."
  (clear-yield who)
  (set who.goal-x nil)
  (set who.face nil)
  (set who.facing nil)
  (let [(x _ z) (position who)]
    (set who.home-x x)
    (set who.home-z z)
    (set who.range (or range 10))
    (set who.wait 0)
    (set who.count 0)
    (set who.mode :wander)))

(method follow [(who Npc) target distance]
  "Lässt den NPC einem Thing folgen; näher als distance (Vorgabe 2) kommt er nicht."
  (clear-yield who)
  (set who.goal-x nil)
  (set who.face nil)
  (set who.facing nil)
  (set who.target target)
  (set who.distance (or distance 2))
  (set who.wait 0)
  (set who.count 0)
  (set who.mode :follow))

(method set-stance [(who Npc) stance]
  "Haltung des NPC: :stand, :crouch oder :prone (wie bei der Spielfigur). Liefert, ob er sie eingenommen hat."
  (when (not (. stances stance))
    (error (.. "set-stance: unbekannte Haltung " (tostring stance)) 2))
  (let [new (stance-height who.tall who.radius stance)]
    (if (= stance who.stance)
        true
        (fit-capsule who.entity who.body who.radius who.height new 0.35 45)
        (do
          (set who.height new)
          (set who.stance stance)
          true)
        false)))

(method halt [(who Npc)]
  "Hält den NPC an: Er gibt Ziel und Weg auf und bleibt stehen."
  (clear-yield who)
  (set who.goal-x nil)
  (set who.target nil)
  (set who.face nil)
  (set who.facing nil)
  (set who.mode :idle)
  (set who.count 0))

(fn release-control [who]
  (when (not who.released)
    (set who.released true)
    (set who.wish-x 0)
    (set who.wish-z 0)))

(method set-control [(who Npc) on]
  "Gibt die Steuerung des NPC ab (on false oder nil) oder übernimmt sie wieder (true); wie das Feld control.
  Abgegeben bleibt er Körper der Welt und im Betrieb (Schwerkraft, Berührungen, Sicht anderer; Zonen meldet ein NPC ohnehin nicht), sein Schritt
  schreibt aber weder Tempo noch Drehung, Wegfortschritt, Stillstandsuhr oder Parameter des Graphen: Physik und Spiel
  bewegen ihn mit dem Tempo, das er hat oder das ihm jemand setzt. Aufgabe, Ziel und Weg bleiben gemerkt, Befehle in
  dieser Zeit (go-to, halt, face …) gelten beim Übernehmen; dann plant er vom jetzigen Ort neu. Liefert on als
  Wahrheitswert."
  (set who.control (if on true false))
  (when (not who.control) (release-control who))
  who.control)

(method retire [(who Npc)]
  "Nimmt den NPC aus dem Betrieb: Er wird nicht mehr bewegt und wählt keine Abläufe mehr, bleibt aber, wo und wie er
  ist (eine Figur, die außer Gefecht ist). Sein Körper verschwindet, damit ihn niemand vor sich herschiebt."
  (halt who)
  (engine.set-velocity who.entity 0 0 0)
  (engine.remove-body who.entity)
  (set traffic.ready false)
  (var index 1)
  (while (<= index (length shared.all))
    (if (= (. shared.all index) who)
        (table.remove shared.all index)
        (set index (+ index 1)))))

(method revive [(who Npc)]
  "Nimmt einen NPC wieder in Betrieb, den retire herausgenommen hat: Seine Kapsel bekommt ihren Körper zurück, er
  steht (Haltung :stand) und wird wieder bewegt. Hat er eine Gliederpuppe, die gefallen war, steht die Kapsel
  danach dort, wo sein Modell jetzt steht, blickt wie dieses, und das Modell hängt wieder an ihr. Liefert, ob er
  wieder im Betrieb ist (falsch: Er war es schon, oder es gibt ihn nicht mehr)."
  (var listed false)
  (each [_ other (ipairs shared.all)]
    (when (= other who) (set listed true)))
  (let [entity who.entity
        body who.body
        place (engine.slot entity)
        lying (and body who.puppet (engine.slot body))]
    (if (or listed (not place))
        false
        (do
          (when lying
            ;; Das Modell steht mit dem Ursprung zwischen den Füßen; die Kapsel kommt darüber.
            (engine.detach body)
            (engine.set-position entity (. engine.position-x lying) (+ (. engine.position-y lying) (* 0.5 who.height))
                                 (. engine.position-z lying))
            (tset engine.rotation-y place (. engine.rotation-y lying)))
          (engine.body-capsule entity who.radius who.height)
          (engine.set-nav-character-kind entity :npc)
          (engine.set-character entity 0.35 45)
          (engine.set-velocity entity 0 0 0)
          (when lying (engine.attach body entity))
          (set who.stuck 0)
          (set who.air-time 0)
          (set who.last-x (. engine.position-x place))
          (set who.last-z (. engine.position-z place))
          (table.insert shared.all who)
          (set traffic.ready false)
          ;; Wer liegend außer Gefecht ging (ohne Puppe), richtet sich auf.
          (set-stance who :stand)
          ;; Ruhte sein Animationsgraph (umgefallen, Gliederpuppe), übernimmt er wieder und blendet aus der Pose von play.
          (when body (graphs.resume-animation-graph body))
          true))))

(fn decide [who dt]
  "Was ein schlendernder oder folgender NPC als Nächstes will."
  (set who.wait (- who.wait dt))
  (if (= who.mode :wander)
      (when (and (>= who.at (+ who.count 1)) (<= who.wait 0))
        ;; Angekommen und die Pause ist um: ein neues Ziel im Umkreis. Findet sich kein Weg, gleich noch einmal.
        (let [a (chance who)
              b (chance who)
              ;; NPCs aus einer Zeile (begun nicht nil) würfeln im Kreis (Umkreis = Abstand, gleichmäßig über die
              ;; Fläche); NPCs aus dem Skript je Achse im Quadrat ±range (damit Bilder bestehender Spiele bleiben).
              circle (not= who.begun nil)
              turn (* full-turn a)
              reach (* who.range (math.sqrt b))
              x (if circle (+ who.home-x (* reach (math.cos turn))) (+ who.home-x (* who.range (- (* 2 a) 1))))
              z (if circle (+ who.home-z (* reach (math.sin turn))) (+ who.home-z (* who.range (- (* 2 b) 1))))
              (_ y _) (position who)]
          ;; Nach einer erfolglosen Suche hält eine je NPC versetzte Frist die Last vom nächsten Schritt fern.
          (if (and (take-path who x z)
                   (< (math.abs (- (. who.path (- (* 3 who.count) 1)) (- y (* 0.5 who.height)))) reached-height))
              (set who.wait (+ 1.5 (* 3 (chance who))))
              (do (set who.count 0)
                  (set who.wait (+ (/ 1 30) (* (/ 1 200) (% who.rank 7))))))))
      (= who.mode :follow)
      ;; Auf einer Leiter geht er sie erst zu Ende, bis zum Wegpunkt an ihrem Ende, dann plant er neu (wie die
      ;; Verbindungen in Godot, Unity und Unreal): Ein Weg ab der Mitte der Leiter begänne wieder
      ;; an ihrem Fuß, und oben über der Kante stünde er noch über dem Boden davor.
      (if (not (and who.target (alive? who.target)))
          (halt who)
          (when (and (<= who.wait 0) (not (and (= who.crossing who.at) (<= who.at who.count))))
            (let [(tx ty tz) (position who.target)
                  (x y z) (position who)
                  dx (- tx x)
                  dz (- tz z)]
              (set who.wait 0.5)
              ;; Nah genug ist er erst auf demselben Stockwerk: Unter dem Ziel zu stehen, zählt nicht.
              (if (or (> (+ (* dx dx) (* dz dz)) (* who.distance who.distance)) (> (math.abs (- ty y)) reached-height))
                  (take-path who tx tz ty)
                  (set who.count 0)))))))

(fn index-traffic []
  "Ordnet die Liste beim ersten Bedarf in Zellen von einem Meter ein. Die Einträge behalten ihre Listenplätze."
  (each [x column (pairs traffic.grid)]
    (each [z bucket (pairs column)]
      (for [index 1 (length bucket)] (tset bucket index nil))
      (tset column z nil))
    (tset traffic.grid x nil))
  (var columns 0)
  (var buckets 0)
  (each [index other (ipairs shared.all)]
    (let [place (engine.slot other.entity)
          x (and place (. engine.position-x place))
          z (and place (. engine.position-z place))]
      (when (and (finite? x) (finite? z))
        (let [i (math.floor x)
              j (math.floor z)]
          (var column (. traffic.grid i))
          (when (not column)
            (set columns (+ columns 1))
            (set column (or (. traffic.columns columns) {}))
            (tset traffic.columns columns column)
            (tset traffic.grid i column))
          (var bucket (. column j))
          (when (not bucket)
            (set buckets (+ buckets 1))
            (set bucket (or (. traffic.buckets buckets) []))
            (tset traffic.buckets buckets bucket)
            (tset column j bucket))
          (table.insert bucket index)))))
  (set traffic.ready true))

(fn gives-precedence? [who other x y z wish-x wish-z]
  (let [place (and other (< other.rank who.rank) (engine.slot other.entity))]
    (when place
      (let [dx (- (. engine.position-x place) x)
            dz (- (. engine.position-z place) z)]
        (and (< (+ (* dx dx) (* dz dz)) 1)
             (< (math.abs (- (. engine.position-y place) y)) reached-height)
             (> (+ (* dx wish-x) (* dz wish-z)) 0)
             (< (+ (* dx other.wish-x) (* dz other.wish-z)) 0))))))

(fn oncoming [who x y z wish-x wish-z]
  "Der letzte NPC in Listenfolge mit Vortritt, der dicht davor steht und entgegenwill; sonst nil."
  (when (and (finite? x) (finite? z))
    (when (not traffic.ready) (index-traffic))
    (let [i (math.floor x)
          j (math.floor z)]
      (var found nil)
      (var last 0)
      (for [ix -1 1]
        (let [column (. traffic.grid (+ i ix))]
          (when column
            (for [iz -1 1]
              (let [bucket (. column (+ j iz))]
                (when bucket
                  (each [_ index (ipairs bucket)]
                    (let [other (. shared.all index)]
                      (when (and (> index last) (gives-precedence? who other x y z wish-x wish-z))
                        (set found other)
                        (set last index))))))))))
      found)))

(fn give-way [who place dt]
  "Solange der NPC einem anderen den Vortritt lässt: dessen Geschwindigkeit, oder nil, wenn es vorbei ist. Danach
  sucht er seinen Weg neu."
  (set who.yield-time (- who.yield-time dt))
  (let [other who.yield-to
        ahead (and other (engine.slot other.entity))
        dx (if ahead (- (. engine.position-x ahead) (. engine.position-x place)) 100)
        dz (if ahead (- (. engine.position-z ahead) (. engine.position-z place)) 100)]
    (when (or (<= who.yield-time 0) (> (+ (* dx dx) (* dz dz)) (* yield-reach yield-reach)))
      (set who.yield-time 0)
      (set who.yield-to nil)
      (set who.stuck 0)
      (when (> who.count 0)
        (if (= who.mode :along)
            ;; Ein Weg am Gitter vorbei: zurück zum nächsten Ort der Folge, über die Wegfindung, wenn sie kann.
            (lay-route who who.route-at true)
            (let [goal (* 3 (- who.count 1))]
              (take-path who (. who.path (+ goal 1)) (. who.path (+ goal 3)) (+ (. who.path (+ goal 2)) 0.5))))))
    other))

(fn advance [who dt]
  "Ein Schritt für einen NPC: entscheiden, zum nächsten Wegpunkt gehen, sich drehen, den Ablauf wählen."
  (let [place (engine.slot who.entity)]
    (when place
      (when (or (= who.mode :wander) (= who.mode :follow)) (decide who dt))
      (let [x (. engine.position-x place)
            z (. engine.position-z place)
            moving (and (not= who.mode :idle) (<= who.at who.count))
            ;; Geduckt und liegend geht es langsamer.
            pace (* who.speed (. stances who.stance 2))]
        (var wish-x 0)
        (var wish-z 0)
        (var climbing false)
        (var waiting false)
        ;; Das wirkliche Tempo am Boden: der Weg seit dem letzten Schritt.
        (var moved 0)
        (when (> dt 0)
          (let [step-x (- x who.last-x)
                step-z (- z who.last-z)]
            (set moved (/ (math.sqrt (+ (* step-x step-x) (* step-z step-z))) dt))))
        (when moving
          (let [base (* 3 (- who.at 1))
                dx (- (. who.path (+ base 1)) x)
                dz (- (. who.path (+ base 3)) z)
                away (math.sqrt (+ (* dx dx) (* dz dz)))
                feet (- (. engine.position-y place) (* 0.5 who.height))
                level (< (math.abs (- (. who.path (+ base 2)) feet)) reached-height)
                last (= who.at who.count)
                ;; Ein folgender NPC hält schon vor dem letzten Wegpunkt Abstand.
                near (if (and last (= who.mode :follow)) who.distance reached)]
            (if (and (< away near) level)
                (do
                  (set who.at (+ who.at 1))
                  ;; Auf einem Weg am Gitter vorbei: merken, welcher Ort der Folge der nächste ist.
                  (when (= who.mode :along)
                    (set who.route-at (math.max who.route-at (- who.at who.route-shift))))
                  (when (and last (or (= who.mode :go) (= who.mode :along)))
                    (set who.arrived true)
                    ;; Angekommen: die gewünschte Blickrichtung einnehmen (eine Zahl, oder zu einem Ort hin).
                    (when who.face
                      (set who.facing (if (= (type who.face) :number)
                                          who.face
                                          (math.atan2 (- (. who.face 1) x) (- (. who.face 2) z)))))
                    (set who.goal-x nil)
                    (set who.mode :idle)))
                (> away 0.01)
                (do
                  (set wish-x (* pace (/ dx away)))
                  (set wish-z (* pace (/ dz away)))))
            ;; Eine geschlossene Tür auf dem Weg: aus der Nähe öffnen lassen und davor warten, bis sie offen ist.
            ;; Die Tür steht beim Wegpunkt hinter ihr; der davor kann schon dicht vor dem Blatt liegen. Deshalb gilt
            ;; die nächste Tür auf dem ganzen Rest des Wegs.
            (let [door (next-door who)
                  leaf (and door (not (engine.nav-door-open? door)) (movers.door-mover door))]
              (when leaf
                (let [(door-x _ door-z) (movers.leaf-home leaf)
                      gap-x (- door-x x)
                      gap-z (- door-z z)
                      apart (+ (* gap-x gap-x) (* gap-z gap-z))
                      ;; Eine Drehtür mit fester Richtung, die ihm entgegenschwingt: Er bleibt außerhalb ihres
                      ;; Schwenkbereichs stehen (und lässt von dort öffnen), statt sich vom Blatt schieben zu lassen.
                      sweep (movers.in-swing? leaf x z who.radius)]
                  (when (or sweep (< apart (* door-ask door-ask)))
                    (movers.admit leaf who door-hold)
                    (when (or sweep (< apart (* door-wait door-wait)))
                      (set waiting true)
                      (set wish-x 0)
                      (set wish-z 0))))))
            ;; Auf einer Leiter: Ob es hinauf oder hinab geht, sagt der Abschnitt des Wegs (vom vorigen Wegpunkt zu
            ;; diesem), nicht die Höhe der Füße, die oben über dem Ziel liegen müssen, um auszusteigen.
            (when (engine.climbing? who.entity)
              ;; base gilt für den Wegpunkt vor dem Erhöhen von at oben: Die Frage nach
              ;; einem vorigen Wegpunkt muss dazu passen, sonst liest sie beim ersten den Index -1.
              (let [from (if (> base 0) (. who.path (- base 1)) feet)
                    rise (- (. who.path (+ base 2)) from)]
                (if (> rise rung-rise)
                    (do
                      (set climbing true)
                      (set who.crossing who.at)
                      (tset engine.velocity-y place climb-speed)
                      (set wish-x (* wish-x (/ (* climb-ahead climb-speed) (math.max pace 0.1))))
                      (set wish-z (* wish-z (/ (* climb-ahead climb-speed) (math.max pace 0.1)))))
                    (and (< rise (- rung-rise)) (not (engine.grounded? who.entity)))
                    (do
                      (set climbing true)
                      (set who.crossing who.at)
                      (tset engine.velocity-y place (- climb-speed))
                      (set wish-x 0)
                      (set wish-z 0)))))
            ;; Kommt er nicht voran (eine Kiste, eine andere Figur im Weg), sucht er nach einer Weile neu; auf der
            ;; Leiter kommt er voran, auch wenn er sich im Grundriss kaum bewegt.
            (let [step-x (- x who.last-x)
                  step-z (- z who.last-z)]
              (set who.stuck (if (and (not climbing) (not waiting) (< (+ (* step-x step-x) (* step-z step-z)) (* 0.25 pace dt pace dt)))
                                 (+ who.stuck dt)
                                 0))
              (when (> who.stuck 1.2)
                (if (= who.mode :along)
                    ;; Ein Weg am Gitter vorbei: zum nächsten Ort der Folge über die Wegfindung, wenn sie einen Weg
                    ;; kennt, und von dort die Folge weiter; sonst bleibt es bei der geraden Linie.
                    (lay-route who who.route-at true)
                    (let [goal (* 3 (- who.count 1))]
                      ;; Die Höhe des Ziels ist die seines Bodens; etwas darüber wählt denselben wieder.
                      (take-path who (. who.path (+ goal 1)) (. who.path (+ goal 3)) (+ (. who.path (+ goal 2)) 0.5))))))))
        (when (and moving (<= who.yield-time 0) (> who.stuck yield-after))
          (let [other (oncoming who x (. engine.position-y place) z wish-x wish-z)]
            (when other
              (set who.yield-to other)
              (set who.yield-time yield-for))))
        (when (> who.yield-time 0)
          (let [other (give-way who place dt)]
            (when who.yield-to
              (set wish-x other.wish-x)
              (set wish-z other.wish-z))))
        (set who.wish-x wish-x)
        (set who.wish-z wish-z)
        (set who.last-x x)
        (set who.last-z z)
        (tset engine.velocity-x place wish-x)
        (tset engine.velocity-z place wish-z)
        ;; Er blickt, wohin er geht (Modelle blicken entlang +z).
        (when (> (+ (* wish-x wish-x) (* wish-z wish-z)) 0.01)
          (let [aim (math.atan2 wish-x wish-z)
                now (. engine.rotation-y place)
                gap (- (% (+ (- aim now) math.pi) full-turn) math.pi)]
            (tset engine.rotation-y place (+ now (* gap (math.min 1 (* 8 dt)))))))
        ;; Nach dem Ankommen dreht er sich in die verlangte Richtung und bleibt dann so.
        (when (and who.facing (not moving))
          (let [now (. engine.rotation-y place)
                gap (- (% (+ (- who.facing now) math.pi) full-turn) math.pi)]
            (if (< (math.abs gap) 0.02)
                (do
                  (tset engine.rotation-y place who.facing)
                  (set who.facing nil))
                (tset engine.rotation-y place (+ now (* gap (math.min 1 (* 8 dt))))))))
        (when (and who.body who.graph)
          (set who.air-time (if (engine.grounded? who.entity) 0 (+ who.air-time dt)))
          ;; Der Animationsgraph wählt die Abläufe; hier stehen nur seine Parameter.
          (let [speed (math.sqrt (+ (* wish-x wish-x) (* wish-z wish-z)))
                walking (or who.walk-speed who.speed)
                body who.body]
            (set who.starting false)
            (graphs.set-animation-parameter body :speed speed)
            ;; Mit :root-motion ist der Weg der des Ablaufs; das Tempo kommt aus dem Wunsch.
            (graphs.set-animation-parameter body :pace (if who.root-motion speed (math.min moved speed)))
            (graphs.set-animation-parameter body :air-time who.air-time)
            (graphs.set-animation-parameter body :run-gate (* 0.5 (+ walking who.run-speed)))
            (graphs.set-animation-parameter body :climbing (if climbing true false))
            (graphs.set-animation-parameter body :stance who.stance)
            (graphs.set-animation-parameter body :walk-pace (natural-pace who.paces :walk walking))
            (graphs.set-animation-parameter body :run-pace (natural-pace who.paces :run who.run-speed))
            (graphs.set-animation-parameter body :sneak-pace
                                            (natural-pace who.paces :sneak (* who.speed (. stances :crouch 2))))
            (graphs.set-animation-parameter body :crawl-pace
                                            (natural-pace who.paces :crawl (* who.speed (. stances :prone 2))))
            (graphs.advance-animation-graph body dt)
            ;; Mit :root-motion folgt die Kapsel dem Weg der Wurzel wie bei Figure (controllers.follow-root).
            (when who.root-motion
              (follow-root body place dt (engine.grounded? who.entity)))))))))

(fn draw-path [who]
  "Zeichnet den Rest des Wegs eines NPCs als Linien (Debug-Ansicht :paths): von ihm zum nächsten Wegpunkt und
  weiter bis zum Ziel, das ein Kreuz bekommt."
  (let [place (engine.slot who.entity)]
    (when (and place (not= who.mode :idle) (<= who.at who.count))
      (var from-x (. engine.position-x place))
      (var from-y (+ (- (. engine.position-y place) (* 0.5 who.height)) 0.1))
      (var from-z (. engine.position-z place))
      (for [index who.at who.count]
        (let [base (* 3 (- index 1))
              x (. who.path (+ base 1))
              y (+ (. who.path (+ base 2)) 0.1)
              z (. who.path (+ base 3))]
          (engine.draw-line from-x from-y from-z x y z 1 0.85 0.2)
          (set from-x x)
          (set from-y y)
          (set from-z z)))
      (engine.draw-point from-x from-y from-z 0.4 1 0.85 0.2))))

(fn rest [who]
  "Ein NPC, der ruht (festgehalten außerhalb des aktiven Bereichs): steht in seiner Haltung, statt auf der Stelle
  weiterzugehen."
  (when (and who.body who.graph)
    ;; Stehen in der Haltung (das Tempo der Abläufe gilt dann neu, 1 im Stehen).
    (set who.starting false)
    (graphs.set-animation-parameter who.body :speed 0)
    (graphs.set-animation-parameter who.body :pace 0)
    (graphs.set-animation-parameter who.body :stance who.stance)
    (graphs.advance-animation-graph who.body 0)))

(fn replan []
  "Die Wegfindung hat ein neues Gitter (nav-version ist gestiegen, etwa weil sie mitwandert): Wer zu einem Ziel
  unterwegs ist oder keinen Weg dorthin fand, sucht den Weg neu; wer schlendert oder folgt, tut es ohnehin bald."
  (each [_ who (ipairs shared.all)]
    ;; Nur lebende: Ein NPC, dessen Entity fort ist (F6, release, despawn), steht noch in der Liste, bis step-all ihn
    ;; im selben Schritt aussortiert; go-to fände für ihn keinen Ort.
    ;; Abgegebene nicht (sie planen beim Übernehmen ohnehin neu; abgegeben schreibt er weder Weg noch Uhr).
    (when (and who.goal-x (not who.arrived) (not= who.control false) (alive? who))
      ;; Die Blickrichtung für das Ankommen bleibt dabei, ohne eine Tabelle anzulegen.
      (let [face who.face]
        (go-to who who.goal-x who.goal-z who.goal-y)
        (set who.face face)))))

;; --- Steuerung abgeben und übernehmen ---

(fn hand-off [who dt]
  "Ein Schritt mit abgegebener Steuerung: Tempo, Drehung, Weg, Stillstandsuhr und Parameter des Graphen bleiben, wie
  Physik und Spiel sie haben. Beim ersten Mal ist sein Wunsch 0, damit kein anderer NPC ihm noch ausweicht. Der Graph
  rückt mit den zuletzt gesetzten Parametern vor (Parameter und Auslöser des Spiels gelten), ohne Weg aus dem Ablauf."
  (release-control who)
  (when (and who.body who.graph)
    (graphs.advance-animation-graph who.body dt)))

;; Einmal je Lauf: Fand ein NPC nach dem Übernehmen vom jetzigen Ort keinen Weg zu seinem Ziel.
(var told-landing false)

(fn take-back [who]
  "Der erste Schritt nach dem Übernehmen: vom jetzigen Ort aus weiter, ohne Rückgriff auf den Ort vor dem Abgeben.
  Wer zu einem Ziel unterwegs war, sucht den Weg neu (ein Ziel aus go-to wie replan, ein Weg am Gitter vorbei über
  die Wegfindung zum nächsten Ort der Folge, sonst zum Ende des Wegs); wer schlendert oder folgt, wählt neu. Der Weg
  seit dem letzten Schritt zählt nicht als Gehen (Stillstandsuhr, Tempo des Ablaufs), Ausweichen ist vorbei."
  (set who.released nil)
  (let [place (engine.slot who.entity)]
    (when place
      (set who.last-x (. engine.position-x place))
      (set who.last-z (. engine.position-z place))
      (set who.stuck 0)
      (clear-yield who)
      (if (and who.goal-x (not who.arrived))
          ;; Wie replan: die Blickrichtungen bleiben, ohne eine Tabelle anzulegen.
          (let [face who.face
                facing who.facing]
            (when (and (not (go-to who who.goal-x who.goal-z who.goal-y)) (not told-landing)
                       (> (engine.nav-cells) 0))
              ;; Wie walk-to: einmal, verständlich; das Spiel erkennt es an who.mode :idle mit gemerktem goal-x.
              (set told-landing true)
              (print (.. "Npc an '" (tostring (or who.called who.entity)) "': nach dem Übernehmen kein Weg vom jetzigen"
                         " Ort zum Ziel (neben dem Wegnetz gelandet?); er bleibt stehen, bis ein neuer Befehl oder ein"
                         " neues Netz kommt (weitere nennt die Engine nicht einzeln)"))
              (io.flush))
            (set who.face face)
            (set who.facing facing))
          (= who.mode :along)
          (when (> who.route-count 0) (lay-route who who.route-at true))
          (= who.mode :wander)
          ;; Das Stück zum alten Ziel fällt weg; nach der Pause wählt er ein neues im Umkreis.
          (set who.count 0)
          (= who.mode :follow)
          (do (set who.count 0) (set who.wait 0))
          ;; Ein Weg ohne gemerktes Ziel (Felder vom Spiel gesetzt): zu seinem Ende.
          (and (not= who.mode :idle) (<= who.at who.count))
          (let [goal (* 3 (- who.count 1))]
            (take-path who (. who.path (+ goal 1)) (. who.path (+ goal 3)) (+ (. who.path (+ goal 2)) 0.5)))))))

;; --- NPCs aus Szenen (Zeile Npc) ---

;; Meldungen zu NPCs aus Szenen, die so nichts tun können: beim Aufstellen einmal je Zeile (component_notes), im Lauf
;; einmal je Art (die erste Entity wird genannt).
(local told {})

(fn tell-once [kind name text where]
  "Einmal je Zeile der Szenendatei (where: Datei:Zeile), ohne Zeile einmal je Art (component_notes)."
  (notes.note (.. "Npc " kind) where (.. "Npc an '" (tostring name) "'") text))

(fn ground-of [aim]
  "Ort eines Ziels als x y z: eine Entity (lebend) oder ein Ort [x y z]; sonst nil."
  (if (= (type aim) :number)
      (when (engine.alive? aim) (position aim))
      (= (type aim) :table)
      (values (. aim 1) (. aim 2) (. aim 3))
      nil))

(fn walk-to [who x y z what]
  "Schickt einen NPC aus einer Zeile über das Wegnetz zu (x, y, z) (Ziel + 0,5: die Höhe wählt dessen Boden) und
  meldet einmal, wenn der Ort nicht erreichbar ist. what nennt den Ort in der Meldung. Wahr, wenn es einen Weg gibt."
  (let [found (go-to who x z (+ y 0.5))
        last (* 3 who.count)
        ;; Liegt das Ziel nicht auf dem Netz, endet der Weg an der nächsten begehbaren Zelle: Das ist nicht das Ziel,
        ;; wenn sie mehr als einen Meter daneben oder ein Stockwerk tiefer liegt.
        off (and found (> last 0)
                 (or (> (math.abs (- (. who.path (- last 1)) y)) reached-height)
                     (> (+ (^ (- (. who.path (- last 2)) x) 2) (^ (- (. who.path last) z) 2)) 1)))]
    (when (and (> (engine.nav-cells) 0) (not found))
      (tell-once :unreachable who.called (.. what " ist auf dem Wegnetz nicht erreichbar: kein Weg dorthin, er bleibt"
                                            " stehen")))
    (when off
      (tell-once :off-net who.called (.. what " liegt nicht auf dem Wegnetz: er geht bis zur nächsten Stelle des Netzes")))
    found))

(fn next-leg [who]
  "patrol über das Wegnetz: zum Wegpunkt who.leg."
  (let [[x y z] (. who.stops who.leg)]
    (walk-to who x y z (.. "der Wegpunkt " who.leg))))

(fn begin-task [who]
  "Beginnt die Aufgabe aus der Zeile (task)."
  (set who.begun true)
  (when (= who.mode :idle)
    (let [task who.task
          name who.called
          netless (= (engine.nav-cells) 0)]
      (when (and netless (or (= task "wander") (= task "follow") (= task "go")))
        (tell-once :no-net name (.. "task=" task " braucht ein Wegnetz; die Szene hat keines (Zeile navigation an einer"
                                    " Marke, deren Rahmen den Boden umfasst)")))
      (if (= task "wander")
          (wander who who.range)
          (= task "follow")
          (if (= (type who.aim) :number)
              (follow who who.aim who.distance)
              ;; Ohne goal hat arrive es schon gemeldet; hier nur eine Marke ohne Entity (der Ort steht still).
              (and (= (type who.goal) :string) (not= who.goal "") who.aim)
              (tell-once :follow-what name (.. "task=follow braucht als goal eine Entity; " (tostring who.goal)
                                               " ist eine Marke ohne Modell")))
          (= task "go")
          (let [(x y z) (ground-of who.aim)]
            (when x (walk-to who x y z (.. "das Ziel " (tostring who.goal)))))
          (= task "patrol")
          (if (= (length who.stops) 0)
              (tell-once :no-stops name "task=patrol ohne gültige Wegpunkte (waypoints=p1,p2,…): steht still")
              netless
              ;; Ohne Netz gerade Linien von Ort zu Ort (wie go-along aus dem Code).
              (go-along who who.stops)
              ;; Mit Netz jeder Abschnitt über die Wegfindung (um Wände herum): Wegpunkt für Wegpunkt.
              (do (set who.leg 1) (next-leg who)))))))

(fn begin [who]
  "Beginnt die Aufgabe aus der Zeile (task), im ersten Schritt nach dem Aufstellen, in dem das Wegnetz der Szene steht
  (scene_navigation baut es in Portionen; bis dahin wartet die Aufgabe still, begun bleibt falsch). Ein Verhalten
  hatte in ready Gelegenheit, selbst einen Befehl zu geben (dann bleibt es bei diesem)."
  (when (not ((. (require :scene_navigation) :pending?)))
    (begin-task who)))

(fn patrol-arrived [who]
  "Nach dem Ankommen eines NPC mit patrol über das Wegnetz: zum nächsten Wegpunkt (wahr, dann meldet sich kein
  arrived), sonst nil (der letzte: arrived wie bei go-along)."
  (when (and who.leg (= who.task "patrol") (= who.mode :idle) (< who.leg (length who.stops)))
    (set who.leg (+ who.leg 1))
    (next-leg who)
    true))

(fn line-of [node instance]
  "„datei:zeile: “ der Zeile Npc eines Knotens aus einer Szenendatei, sonst „“."
  (var line nil)
  (each [_ game (ipairs (or node.games [])) &until line]
    (when (= game.name :Npc) (set line game.line)))
  (if (and line instance (= (type instance.path) :string)) (.. instance.path ":" line ": ") ""))

(fn find-in [instance key]
  "Was die Szene unter der Kennung (sonst dem Namen) key führt: eine Entity, ein Ort [x y z] (Marke ohne Entity) oder
  nil."
  (let [found (and instance (= (type key) :string) (not= key "")
                   (or (and instance.by-id (. instance.by-id key)) (and instance.by-name (. instance.by-name key))))]
    (if (= (type found) :number) found
        (and (= (type found) :table) (= (type found.entity) :number)) found.entity
        (and (= (type found) :table) (= (type found.position) :table))
        [(. found.position 1) (. found.position 2) (. found.position 3)]
        nil)))

;; Aus einer Szene (Zeile `Npc task=wander` oder type = Npc in einer glb): Die Entity wird die Kapsel, ihr Modell
;; ein eigenes Exemplar daran (wie npc mit :thing und :model); die Füße stehen auf dem Boden unter ihrem Ort. Abläufe
;; kommen aus animation graph= der Entity, sonst aus dem mitgelieferten Figurengraphen (wie bei PlayerFigure: übliche
;; Ablaufnamen als Alternativen); passt kein Name, meldet es sich einmal (clip-coverage). Ziel und Wegpunkte
;; werden hier aufgelöst, die Aufgabe beginnt im ersten Schritt (begin). Im Editor geschieht nichts (das Modell
;; steht, wie es in der Datei steht). scene-line: ob ein NPC aus einer Szenendatei kam (die Engine schreitet dann von
;; selbst, unten).
(method scenes.arrive [(it Npc) node instance]
  (let [entity it.entity
        name node.name
        where (notes.where-of node instance :Npc)
        tell (fn [kind text] (tell-once kind name text where))
        first (and entity (component-of entity Npc))]
    (if (or (not entity) (not (entity-scripts.running?))) nil
        (and first (not= first it))
        (tell :twice "zwei Npc an einer Entity; es gilt nur der erste (nur einer je Entity)")
        (let [properties (or node.properties {})
              model node.used-model
              graph-path (let [g properties.animation-graph] (when (and (= (type g) :string) (not= g "")) g))
              animated (> (engine.animation-count entity) 0)
              ;; Ohne Abläufe im Modell kein Graph: Er fände nichts (gemeldet unten).
              graph (if (not animated) nil graph-path graph-path player-graph)
              place (engine.slot entity)
              ;; 7.1 von components-uniform: Die Skalierung der Entity (gleichmäßig; ungleichmäßig ihr geometrisches
              ;; Mittel, gemeldet) vergrößert Modell und Kapsel, wie Unity und Unreal die Kapsel mit dem Objekt skalieren.
              [sx sy sz] (if (= (type node.scale) :table) node.scale [1 1 1])
              size (let [f (math.pow (math.abs (* sx sy sz)) (/ 1 3))] (if (> f 0) f 1))
              height (* size (or it.height 1.8))]
          (when (or (> (math.abs (- sx sy)) 1e-6) (> (math.abs (- sx sz)) 1e-6))
            (tell :scale (.. "ungleichmäßige Skalierung der Entity; für Modell und Kapsel gilt ihr geometrisches Mittel "
                             (string.format "%.3g" size) " (gleichmäßig skalieren oder radius und height setzen)")))
          (when (not model)
            (tell :no-model "ohne model ist der NPC unsichtbar (nur seine Kapsel geht)"))
          (when (and model (not animated))
            (tell (.. "none " model) (.. "das Modell " model " hat keine Abläufe; der NPC steht in seiner Ruhelage"
                                                   " (ein Modell mit Abläufen nehmen)")))
          (when node.attached-parent
            (tell :parent "hängt an einem Elternteil (parent); ein NPC geht nur als eigene Entity ohne parent"))
          ;; Der Ort der Datei sind die Füße: die Mitte der Kapsel darüber, dann auf den Boden darunter (settle).
          (when place
            (engine.set-position entity (. engine.position-x place) (+ (. engine.position-y place) (* 0.5 height))
                                 (. engine.position-z place)))
          ;; Ein NPC steht aufrecht; von der Drehung der Entity gilt nur die um die Hochachse (eine Neigung
          ;; meldet sich einmal, wie bei PlayerFigure). Das Modell blickt dann so, wie der Editor es zeigt.
          (when (upright entity)
            (tell :tilt "die Neigung der Entity (rotation um x und z) gilt nicht: ein NPC steht aufrecht, es gilt nur die Drehung um die Hochachse"))
          ;; Den Graphen trägt das Modell an der Kapsel; die Entity selbst wird unsichtbar.
          (graphs.clear-animation-graph entity)
          ;; npc setzt die Größe des Modells vor dem Anhängen, sonst ginge sie im ersten Schritt verloren.
          (let [fresh (npc {:thing entity :model model :graph (or graph false) :speed it.speed
                            :run-speed it.run-speed :radius (* size it.radius) :height height :settle true
                            :scale (when (> (math.abs (- size 1)) 1e-6) size)})]
            ;; Das Exemplar der Szene ist der NPC: alle Felder aus dem frisch angelegten, an seine Stelle in der Liste.
            (each [_ field (ipairs Npc.fields)]
              (when (and (not= field :entity) (not (. Npc.schema.by-name field))) (tset it field (. fresh field))))
            ;; Mit Skalierung tragen radius und height zur Laufzeit die wirksamen Maße (Haltungen, Wege rechnen damit).
            (when (not= size 1)
              (set it.radius fresh.radius)
              (set it.height fresh.height))
            (tset shared.all (length shared.all) it)
            ;; Findet der Graph keinen Ablauf des Modells (andere Namen), einmal mit beiden Listen (wie PlayerFigure).
            (when (and fresh.body graph)
              (let [(found wanted present) (graphs.clip-coverage fresh.body graph)]
                (if (= found nil)
                    (tell (.. "graph " graph) (.. "Graph " graph " lässt sich nicht laden (" (tostring wanted) ")"))
                    (= found 0)
                    (tell (.. "names " model " " graph)
                               (.. "Graph " graph " nennt keinen Ablauf des Modells " (tostring model) "; erwartet: "
                                   (table.concat wanted ", ") "; vorhanden: " (table.concat present ", ")
                                   " (eigenen Graphen mit animation graph=… nennen)"))))))
          (set it.called name)
          (set it.aim (find-in instance it.goal))
          (when (or (= it.task "go") (= it.task "follow"))
            (if (or (not= (type it.goal) :string) (= it.goal ""))
                ;; Eine unbekannte Kennung nimmt schon der Leser heraus (Meldung mit Datei und Zeile).
                (tell :no-goal (.. "task=" it.task " ohne gültiges goal (fehlt oder nennt keine Entity oder"
                                            " Marke der Szene): steht still"))
                (not it.aim)
                (tell :no-goal (.. "goal=" it.goal ": keine Entity oder Marke mit dieser Kennung"))))
          (let [stops []
                where (line-of node instance)]
            ;; Jede Kennung einzeln: eine Meldung je unbekannter (mit Datei und Zeile, wenn die Szene sie kennt).
            ;; waypoints ist eine Liste von Kennungen (Feldart list mit items entity); unbekannte nimmt schon der Leser
            ;; der Szenendatei heraus (Meldung mit Datei und Zeile), hier bleiben die einer glb.
            (each [_ key (ipairs (if (= (type it.waypoints) :table) it.waypoints []))]
              (let [(x y z) (ground-of (find-in instance key))]
                (if x (table.insert stops [x y z])
                    (when (not (. told (.. "stop:" where key)))
                      (tset told (.. "stop:" where key) true)
                      (print (.. where "Npc.waypoints: " key ": keine Entity oder Marke mit dieser Kennung (ausgelassen;"
                                 " an '" (tostring name) "')"))
                      (io.flush)))))
            (set it.stops stops))
          (set it.begun false)
          (set shared.scene-line true)))))

(fn step-all [dt]
  "Ein Schritt für alle NPCs (step-npcs, und von selbst für NPCs aus Szenen, unten)."
  (set traffic.ready false)
  (var index 1)
  (let [version (engine.nav-version)]
    (when (not= version shared.version)
      ;; Erst merken, dann neu planen: Ein Fehler beim Planen wiederholte sich sonst in jedem Schritt.
      (let [before shared.version]
        (set shared.version version)
        (when before (replan)))))
  (let [shown (engine.debug-view? :paths)]
    (while (<= index (length shared.all))
      (let [who (. shared.all index)]
        (if (alive? who)
            (do
              ;; Abgegeben schreitet er nicht (auch nicht ruhend); im ersten Schritt danach plant er neu.
              (when (and who.released (not= who.control false)) (take-back who))
              (if (= who.control false)
                  (hand-off who dt)
                  (engine.held? who.entity)
                  (rest who)
                  ;; Angekommen (who.arrived wird in diesem Schritt wahr): nach der ganzen Rechnung der Haken
                  ;; arrived an den Verhalten derselben Entity ((arrived self npc)); sonst nichts.
                  ;; Ein NPC aus einer Szene beginnt seine Aufgabe (task) im ersten Schritt; aus dem Skript nie. Vor
                  ;; dem Merken von arrived: Ein Befehl aus begin setzt es zurück, ein Ankommen danach meldet sich.
                  (let [was (do (when (= who.begun false) (begin who) (set traffic.ready false)) who.arrived)]
                    (advance who dt)
                    ;; patrol über das Wegnetz: ein Zwischenpunkt führt zum nächsten, ohne arrived.
                    (when (and who.arrived (not was) (not (patrol-arrived who)))
                      (entity-scripts.deliver who.entity :arrived who)
                      ;; Ein Skripthaken kann andere NPCs auch ohne eigenen Schritt versetzen.
                      (set traffic.ready false)
                      ;; patrol mit loop: nach dem letzten Wegpunkt von vorn, wenn kein Haken einen neuen Befehl gab.
                      (when (and who.loop (= who.task "patrol") who.arrived (= who.mode :idle) (alive? who))
                        (if who.leg
                            (do (set who.leg 1) (next-leg who))
                            (> who.route-count 0)
                            (go-along who nil {:from 1}))))))
              (when shown (draw-path who))
              ;; Ein Haken kann NPCs zurückziehen (retire nimmt sie aus der Liste): Weiter geht es mit dem, der jetzt
              ;; hinter who steht; ist who selbst oder einer davor fort, steht der nächste schon an dieser Stelle.
              (when (= (. shared.all index) who) (set index (+ index 1))))
            (do (table.remove shared.all index)
                (set traffic.ready false)))))))

(fn step-npcs [dt]
  "Bewegt alle NPCs um einen Schritt. Wer außerhalb des aktiven Bereichs steht (engine.set-active-area, Welten mit
  active), ruht: Seine Kapsel ist festgehalten, und er geht erst weiter, wenn er wieder darin liegt. Ein Spiel, das
  dies selbst ruft, behält den Takt: Die Engine schreitet dann bis zum nächsten Weltleeren (neues Level) nicht von
  selbst."
  (entity-scripts.claim :npcs)
  (step-all dt))

;; NPCs aus einer Szenendatei (Zeile Npc) gehen auch ohne Spielskript: Hat kein Skript seit dem letzten Weltleeren
;; step-npcs gerufen, schreitet die Engine sie am Ende jedes Schritts (step-always, auch ohne Verhalten an Entities),
;; nicht im Editor. Ohne Zeile Npc in einer Szene (scene-line) tut sie nichts: NPCs aus dem Code schreiten nur
;; über step-npcs.
;; Ob ein Spielskript step-npcs rief, führt entity_scripts (claim :npcs, bis zum Weltleeren); ein Stand von davor (F5)
;; gibt es dorthin.
(when shared.script-step (entity-scripts.claim :npcs))
(set shared.script-step nil)
(entity-scripts.self-step :npcs (fn [dt] (when shared.scene-line (step-all dt))))

(fn npc-of [entity]
  "Der NPC zu einer Entity (Kennung oder Thing), oder nil."
  (let [e (if (= (type entity) :table) entity.entity entity)]
    (var found nil)
    (for [index 1 (length shared.all) &until found]
      (when (= (. shared.all index :entity) e) (set found (. shared.all index))))
    (or found (and e (component-of e Npc)))))

;; --- Spielstand ---

;; Welche Felder eines Npc wohin gehören. Jedes Feld steht in genau einer der drei Listen: Wer dem Struct ein Feld
;; gibt, sagt hier, ob es in den Spielstand gehört.
;; plain: schlichte Werte, die capture-npc abschreibt und restore-npc zurückschreibt, mit ihrer Art (:number, :flag,
;;   :text; mit ? am Ende darf der Wert fehlen und ist dann nil).
;; special: Felder, die capture-npc und restore-npc einzeln behandeln (Entities als Abzug, Listen als Kopie, Verweise
;;   über Schlüssel).
;; fixed: was vom Anlegen kommt und beim Laden mit der Figur neu entsteht.
(local saved-fields
  {:plain {:speed :number :mode :text :count :number :at :number :arrived :flag :home-x :number :home-z :number
           :range :number :distance :number :wait :number :stuck :number :last-x :number :last-z :number
           :air-time :number :seed :number :rank :number :wish-x :number :wish-z :number :yield-time :number
           :goal-x :number? :goal-y :number? :goal-z :number? :facing :number? :route-count :number
           :route-at :number :route-shift :number :walk-speed :number? :starting :flag}
   ;; control und released stehen nur im Stand, wenn die Steuerung abgegeben ist: Stände ohne sie bleiben gleich.
   :special [:entity :body :path :doors :target :yield-to :stance :height :face :puppet :route :begun :leg :control
             :released :crossing]
   :fixed [:animations :run-speed :radius :tall :paces :graph :root-motion :task :goal :waypoints :loop :called
           :aim :stops]})
(local modes {:idle true :go true :wander true :follow true :along true})

(fn in-service? [who]
  "Ob der NPC im Betrieb ist (retire nimmt ihn heraus)."
  (var listed false)
  (for [index 1 (length shared.all) &until listed]
    (set listed (= (. shared.all index) who)))
  listed)

(fn numbers-of [list count]
  (let [copy []]
    (for [index 1 count]
      (tset copy index (. list index)))
    copy))

(fn door-at [saved y]
  "Die Tür der Wegfindung zu einem gespeicherten Eintrag {id x z}: dieselbe Nummer, wenn ihr Blatt am selben Ort
  steht, sonst die Tür, die jetzt dort steht, sonst false."
  (if (and (= (type saved) :table) (finite? saved.x) (finite? saved.z))
      (let [leaf (and (finite? saved.id) (movers.door-mover saved.id))]
        (if (and leaf (< (math.abs (- leaf.home-x saved.x)) 0.01) (< (math.abs (- leaf.home-z saved.z)) 0.01))
            saved.id
            (movers.door-between saved.x saved.z saved.x saved.z (if (finite? saved.y) saved.y y))))
      false))

(fn capture-npc [who key-of]
  "Der Stand eines NPC als schlichte Tabelle für einen Spielstand: was er vorhat und wie weit er ist (mode, Weg
  samt Türen, Fortschritt, Ziel, Blick, die Folge von go-along, Schlendern, Folgen, Ausweichen, Zufallsfolge), seine
  Haltung, ob er im Betrieb ist (retired), der Abzug seiner Kapsel (capsule) und seines Modells (body: mit Ablauf
  und, wenn es als Gliederpuppe liegt, der Pose; puppet nennt die Stufe der Puppe). key-of (thing -> Schlüssel oder
  nil) nennt für Verweise auf andere Things (wem er folgt, wem er ausweicht) einen Schlüssel, den das Laden
  wiederfindet. Nicht im Stand: Modell, Abläufe, run-speed, radius, Maße, paces (kommen vom Anlegen). nil, wenn es
  ihn nicht mehr gibt. Legt Tabellen an: nicht je Schritt rufen."
  (when (alive? who)
    (let [snapshots (require :snapshots)
          data {:retired (not (in-service? who)) :stance who.stance
                :capsule (snapshots.capture who.entity)
                :path (numbers-of who.path (* 3 who.count))
                :route (numbers-of who.route (* 3 who.route-count))
                :doors []}
          face who.face]
      ;; Was fehlen darf und fehlt, steht als false im Stand: So unterscheidet restore-npc „war leer“ von „steht
      ;; nicht im Stand“.
      (each [name (pairs saved-fields.plain)]
        (let [value (. who name)]
          (tset data name (if (= value nil) false value))))
      (for [index 1 who.count]
        (let [id (. who.doors index)
              leaf (and id (movers.door-mover id))]
          (tset data.doors index (if leaf {: id :x leaf.home-x :y leaf.home-y :z leaf.home-z} false))))
      (set data.face (if (= (type face) :table) [(. face 1) (. face 2)] (= face nil) false face))
      (when (and key-of who.target) (set data.target (key-of who.target)))
      (when (and key-of who.yield-to) (set data.yield-to (key-of who.yield-to)))
      (when (and who.body (engine.alive? who.body))
        (set data.body (snapshots.capture who.body)))
      (when who.puppet (set data.puppet who.puppet.stage))
      ;; Nur NPCs aus Szenen: ob ihre Aufgabe aus der Zeile schon begonnen hat; aus dem Skript fehlt der Eintrag.
      (when (not= who.begun nil) (set data.begun who.begun))
      (when who.leg (set data.leg who.leg))
      ;; Nur abgegeben (sonst fehlt der Eintrag).
      (when (= who.control false) (set data.control false))
      (when who.released (set data.released true))
      ;; Nur auf einer Leiter (sonst fehlt der Eintrag).
      (when who.crossing (set data.crossing who.crossing))
      data)))

(fn restore-npc [who data thing-of]
  "Setzt einen frisch angelegten NPC auf einen Stand aus capture-npc: erst Haltung und Betrieb (wer außer Gefecht
  war, verliert seinen Körper, ohne neu zu fallen), dann Kapsel und Modell aus ihren Abzügen (eine Gliederpuppe, die
  lag, liegt danach eingefroren in ihrer Pose), dann seine eigenen Felder. thing-of (Schlüssel -> Thing oder nil)
  löst Verweise auf. Was im Stand fehlt oder nicht die rechte Art hat, bleibt, wie es ist. Wahr, wenn data ein Stand
  ist und es den NPC gibt."
  (if (or (not= (type data) :table) (not (alive? who)))
      false
      (let [snapshots (require :snapshots)
            doll who.puppet
            (_ y _) (position who)]
        ;; Die Haltung, solange die Kapsel ihren Körper hat (fit-capsule passt ihn an); danach aus dem Betrieb.
        (when (and (= (type data.stance) :string) (. stances data.stance) (not= data.stance who.stance))
          (set-stance who data.stance))
        (if (= data.retired true)
            (when (in-service? who) (retire who))
            (when (not (in-service? who)) (revive who)))
        (snapshots.restore who.entity data.capsule)
        (when who.body
          (if (and doll (= (type data.puppet) :string) (not= data.puppet :posed))
              ;; Sie lag (oder stand gerade auf): Das Modell ist von der Kapsel gelöst und trägt seine Pose.
              (do
                (ct.inherit who.body who.entity)
                (engine.detach who.body)
                (snapshots.restore doll data.body))
              doll
              (snapshots.restore doll data.body)
              (snapshots.restore who.body data.body)))
        ;; Alte Stände stammen aus dem laufenden Betrieb; ihre restaurierte Pose braucht keine erste Auswahl.
        (set who.starting false)
        (each [name kind (pairs saved-fields.plain)]
          (let [value (. data name)]
            (if (= kind :number) (when (finite? value) (tset who name value))
                (= kind :number?) (if (finite? value) (tset who name value) (= value false) (tset who name nil))
                (= kind :flag) (when (= (type value) :boolean) (tset who name value))
                (= kind :text) (when (= (type value) :string) (tset who name value)))))
        (set shared.last-rank (math.max shared.last-rank who.rank))
        (when (not (. modes who.mode)) (set who.mode :idle))
        ;; Der Weg: nur so viele Punkte, wie der Stand wirklich trägt.
        (let [path (if (= (type data.path) :table) data.path [])
              count (math.max 0 (math.min (math.floor who.count) (math.floor (/ (length path) 3))))]
          (var sound true)
          (for [index 1 (* 3 count)]
            (when (not (finite? (. path index))) (set sound false)))
          (set who.count (if sound count 0))
          (for [index 1 (* 3 who.count)]
            (tset who.path index (. path index)))
          (for [index 1 who.count]
            (tset who.doors index (door-at (and (= (type data.doors) :table) (. data.doors index)) y)))
          (set who.at (math.max 1 (math.floor who.at))))
        (let [route (if (= (type data.route) :table) data.route [])
              count (math.max 0 (math.min (math.floor who.route-count) (math.floor (/ (length route) 3))))]
          (var sound true)
          (for [index 1 (* 3 count)]
            (when (not (finite? (. route index))) (set sound false)))
          (set who.route-count (if sound count 0))
          (for [index 1 (* 3 who.route-count)]
            (tset who.route index (. route index)))
          (set who.route-at (math.max 1 (math.floor who.route-at))))
        (when (= (type data.begun) :boolean) (set who.begun data.begun))
        ;; Fehlt control, war die Steuerung beim Speichern bei ihm.
        (set who.control (not= data.control false))
        (set who.released (if (= data.released true) true nil))
        (when (and (finite? data.leg) (>= data.leg 1) (<= data.leg (length (or who.stops []))))
          (set who.leg (math.floor data.leg)))
        (set who.crossing (if (and (finite? data.crossing) (>= data.crossing 1) (<= data.crossing who.count))
                              (math.floor data.crossing)
                              nil))
        ;; Ein Weg am Gitter vorbei ohne seine Folge gibt es nicht.
        (when (and (= who.mode :along) (= who.route-count 0)) (set who.mode :idle))
        (let [face data.face]
          (if (finite? face) (set who.face face)
              (and (= (type face) :table) (finite? (. face 1)) (finite? (. face 2))) (set who.face [(. face 1) (. face 2)])
              (= face false) (set who.face nil)))
        (set who.target (if (and thing-of (not= data.target nil)) (thing-of data.target) nil))
        (let [other (if (and thing-of (not= data.yield-to nil)) (thing-of data.yield-to) nil)
              entity (and (= (type other) :table) other.entity)]
          ;; Ausweichen geht nur vor einem NPC im Betrieb (der Schlüssel meint die Figur, zu der er gehört); sonst
          ;; ist es vorbei.
          (set who.yield-to nil)
          (when entity
            (for [index 1 (length shared.all) &until who.yield-to]
              (when (= (. shared.all index :entity) entity) (set who.yield-to (. shared.all index)))))
          (when (not who.yield-to) (set who.yield-time 0)))
        true)))

{: Character : Npc : navigate : register-nav : npc : go-to : go-along : wander : follow : halt : face : set-pace : pace-of : retire : revive : step-npcs : set-stance
 : set-control
 : capture-npc : restore-npc : in-service? : saved-fields : npc-of}
