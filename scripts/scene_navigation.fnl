;; Komponente navigation: das Wegnetz einer Szene aus einer Zeile, ohne Code. Ein Objekt mit der Eigenschaft
;; navigation (meist eine Marke) gibt mit seinem Rahmen den Bereich vor, in dem die Wegfindung den Boden abtastet:
;; Mitte des Modells (ohne Modell die Lage) und halbe Kantenlänge aus dem Rahmen (bounds-half mal scale; die längere
;; der beiden waagerechten Seiten), getastet wird von der Oberseite des Rahmens nach unten.
;;
;;   entity paths "Wegnetz"
;;     transform position=0,0,0 scale=40,20,40
;;     navigation cell=0.25 radius=0.3 keep=start
;;
;; scenes.fnl meldet die Zeile nach dem Aufstellen aller Knoten an (settle) und ab, wenn die Szene geht (forget).
;; Es gilt die erste Zeile der zuerst aufgestellten Szene, die noch steht (Kind-Szenen nach allen anderen); weitere
;; werden einmal gemeldet. Das Netz entsteht in Portionen je Schritt (engine.start-nav, engine.advance-nav im Läufer
;; :navigation), das alte gilt bis zum Austausch; ist es da, meldet npcs.register-nav Leitern, Türen der Mover
;; und keep an. Kommen oder gehen danach unbewegliche Körper im Bereich (Kacheln einer Welt), baut die Engine es ab
;; der ersten betroffenen Zeile neu (watch). NPCs aus Zeilen warten still auf das erste Netz (pending?). Ohne Zeile
;; navigation geschieht nichts (npcs.fnl wird nicht geladen, jedes Bild bleibt bitgleich). Im Editor wird kein Netz
;; gebaut (die Spiele schreiten dort nicht). follow=true: Das Netz wandert mit der Spielfigur der Szene (erstes
;; PlayerFigure-Exemplar, engine.follow-nav je Schritt), für Welten, die größer sind als ein Netz.
(local engine (require :engine))
(local entity-scripts (require :entity_scripts))
(local {: model-center} (require :model_bounds))

;; Höchstens so viele Zellen je Seite kennt das Gitter (nav_grid.f90).
(local most-cells 512)

(local shared (or (rawget _G :__engine-scene-navigation)
                  (let [fresh {}]
                    (rawset _G :__engine-scene-navigation fresh)
                    fresh)))
(fn reset []
  (set shared.owners [])
  (set shared.current nil)
  (set shared.ready nil)
  (set shared.follow nil))
(when (not shared.owners) (reset))
(engine.on-clear :scene-navigation reset)

(local told {})

(fn tell-once [kind text]
  (when (not (. told kind))
    (tset told kind true)
    (print (.. "navigation: " text))
    (io.flush)))

(fn number-of [value fallback]
  (let [n (tonumber value)]
    (if (and n (= n n)) n fallback)))

(fn flag [value]
  (or (= value true) (= value "true") (= value "1")))

(fn figure-place []
  "Ort der Spielfigur der Szene (erstes PlayerFigure-Exemplar) als x z, oder nil."
  (let [things (require :things)
        list (things.members :PlayerFigure)]
    (when (> list.count 0)
      (let [figure (. list 1)
            place (and figure figure.entity (engine.slot figure.entity))]
        (when place (values (. engine.position-x place) (. engine.position-z place)))))))

(fn keep-place [instance key]
  "Ort der Entity oder Marke mit der Kennung (sonst dem Namen) key als [x y z], oder nil."
  (let [found (and (= (type key) :string) (not= key "")
                   (or (and instance.by-id (. instance.by-id key)) (and instance.by-name (. instance.by-name key))))
        entity (if (= (type found) :number) found (and (= (type found) :table) found.entity))
        place (and entity (engine.slot entity))]
    (if place [(. engine.position-x place) (. engine.position-y place) (. engine.position-z place)]
        (and (= (type found) :table) (= (type found.position) :table))
        [(. found.position 1) (. found.position 2) (. found.position 3)]
        nil)))

(fn plan [instance node]
  "Bereich und Einstellungen des Wegnetzes aus der Zeile navigation an node (Kennzeichen und Felder in
  node.properties): x z half options, dazu die Kennung in keep, wenn es sie in der Szene nicht gibt. Gemeinsam für das
  Spiel (settle) und die Vorschau im Editor (component_preview, editor_scene_preview.fnl)."
  (let [p node.properties
        ;; Um die Mitte des Modells (model path=…), ohne Versatz die Position.
        (x y z) (model-center node)
        bounds (or node.bounds-half [0.5 0.5 0.5])
        scale (or node.scale [1 1 1])
        half-x (* (. bounds 1) (math.abs (. scale 1)))
        half-y (* (. bounds 2) (math.abs (. scale 2)))
        half-z (* (. bounds 3) (math.abs (. scale 3)))
        half (math.max half-x half-z)
        cell (math.max 0.05 (number-of p.navigation 0.5))
        keep-key p.navigation-keep
        keep (keep-place instance keep-key)]
    (values x z half
            {:cell cell :top (+ y half-y) :climb (number-of p.navigation-climb 0.4)
             :radius (number-of p.navigation-radius 0.5)
             :headroom (number-of p.navigation-headroom 1.8)
             :keep (when keep [(. keep 1) (+ (. keep 2) 0.5) (. keep 3)])}
            (when (and (= (type keep-key) :string) (not= keep-key "") (not keep)) keep-key))))

(var forget nil)

(fn ruling []
  "Die geltende Anmeldung: die erste, deren Szene kein Kind ist, sonst die erste."
  (or (accumulate [found nil _ owner (ipairs shared.owners) &until found] (when (not owner.nested) owner))
      (. shared.owners 1)))

;; So viel Arbeit gibt das Aufstellen der ersten Portion: Ein Netz bis 128 × 128 Zellen baut die Engine damit am
;; Stück (die Obergrenze aller Arbeit mit Abstand bis zwei Zellen, keep über alle Stockwerke und Türen), es steht
;; schon in ready und für den ersten Schritt der NPCs. Ein größeres baut die Engine nie am Stück; dann ist es eine
;; gewöhnliche Portion.
(local first-cells (* 14 128 128))

;; Je Schritt die Vorgabe der Engine (advance-nav ohne Zahl: 24576 Zellen, jede teure Stufe je Aufruf begrenzt;
;; Ziel rund 3 ms je Portion, Release, vier Threads). Ein 400²-Netz steht nach 82 Schritten.
(local step-cells nil)

(fn adopted [owner]
  "Das erste Netz der Anmeldung ist fertig: Leitern, Türen der Mover und keep anmelden, merken, melden."
  (let [npcs (require :npcs)
        found (npcs.register-nav owner.options)]
    (set shared.ready owner)
    (set shared.ladders (length (. (require :areas) :ladders)))
    ;; Was zuletzt gebaut wurde (Mitte, halbe Kante, Einstellungen): zum Nachsehen in Drehbüchern und Abzügen.
    (set shared.built {:x owner.x :z owner.z :half owner.half :options owner.options : found})
    ;; In einer Welt kommen die Kacheln erst nach und nach: Ein leeres erstes Netz ist dort kein Fehler.
    (when (and (= found 0) (not owner.world))
      (tell-once :empty (.. "'" (tostring owner.node.name) "': im Rahmen ist kein begehbarer Boden (Rahmen um den"
                            " Boden legen, Oberseite über ihm)")))))

(fn carried []
  "Neubau nach geänderter Kollision oder Mitwandern übernommen (carry): Türen und Leitern des alten gelten weiter; was
  seitdem dazukam (Mover einer neuen Kachel, Leitern einer neuen Szene), meldet sich jetzt an."
  (let [ladders (. (require :areas) :ladders)
        movers (require :movers)]
    (engine.begin-nav-update)
    (for [index (+ (or shared.ladders 0) 1) (length ladders)]
      (let [{: bottom : top} (. ladders index)]
        (engine.nav-ladder (. bottom 1) (. bottom 2) (. bottom 3) (. top 1) (. top 2) (. top 3))))
    (set shared.ladders (length ladders))
    (movers.announce-new)
    (engine.end-nav-update)))

(fn advance [cells]
  "Eine Portion des Netzes der geltenden Anmeldung und was danach anzumelden ist."
  (let [owner shared.current
        state (engine.advance-nav cells)]
    (if (= state 2) (adopted owner)
        (= state 3) (carried)
        ;; Kein Auftrag mehr, ohne dass dieser hier fertig wurde: Das Spiel hat das Netz selbst gebaut (navigate).
        (and (= state 0) (not= shared.ready owner)) (set shared.ready owner))))

(fn step [dt]
  "Läufer :navigation: Mitwandern (follow), dann eine Portion des Netzes."
  (when (and shared.current (entity-scripts.running?))
    (when shared.follow
      (let [(x z) (figure-place)]
        (if x
            (engine.follow-nav x z)
            (tell-once :follow-figure (.. "follow=true wandert mit der Spielfigur (PlayerFigure); die Szene hat keine,"
                                          " das Netz bleibt stehen")))))
    (advance step-cells)))

(fn rule []
  "Startet das Netz der geltenden Anmeldung, wenn sie gewechselt hat oder neu aufgestellt wurde (fresh); ohne
  Anmeldung wird die Wegfindung leer."
  (let [owner (ruling)]
    (if (not owner)
        (when shared.current
          (set shared.current nil)
          (set shared.ready nil)
          (set shared.follow nil)
          (engine.clear-nav))
        (or owner.fresh (not= owner shared.current))
        (let [p owner.node.properties
              (x z half options missing) (plan owner.instance owner.node)]
          (set owner.fresh nil)
          (when (> (/ (* 2 half) options.cell) most-cells)
            (tell-once :size (.. "'" (tostring owner.node.name) "': " (string.format "%.0f" (* 2 half)) " m bei Zellen von "
                                 (tostring options.cell) " m sind mehr als " most-cells " Zellen je Seite; das Netz wird"
                                 " kleiner (größere cell oder kleinerer Rahmen)")))
          (when missing
            (tell-once :keep (.. "keep=" missing " gibt es in der Szene nicht (ohne keep gebaut)")))
          (set owner.x x)
          (set owner.z z)
          (set owner.half half)
          (set owner.options options)
          (set shared.current owner)
          (set shared.follow (flag p.navigation-follow))
          (entity-scripts.step-always :navigation step)
          (if (= (engine.start-nav x z half options.cell options.top options.climb options.radius options.headroom true) 0)
              ;; Ein Rahmen ohne Fläche: kein Netz, nichts zu warten.
              (do (set shared.ready owner)
                  (tell-once :empty (.. "'" (tostring owner.node.name) "': der Rahmen hat keine Fläche (scale in x und z)")))
              (advance first-cells))))))

(fn carrier-node? [node]
  "Ob die Zeile navigation an node einem Träger gehört (Komponente Mover, beweglicher Körper). Ein Wegnetz, das mit
  seinem Träger fährt, gibt es nicht; die Zeile gilt dort nicht als Wegnetz der Szene."
  (let [body (?. node :properties :body)]
    (or (= body "dynamic") (= body "guided-mesh")
        (accumulate [found false _ game (ipairs (or node.games [])) &until found] (= game.name :Mover)))))

(fn settle [instance nodes options]
  "Meldet die erste Zeile navigation unter nodes für die Szene instance an (siehe oben; options von
  scenes.instantiate-nodes: nested für Kind-Szenen, all-nodes in Welten). Stellt dieselbe Szene neu auf (F6), baut
  das Netz neu, das alte gilt so lange; hat sie dann keine Zeile mehr, gilt die nächste. Liefert true, wenn instance
  eine Zeile hat."
  (var chosen nil)
  (each [_ node (ipairs nodes)]
    (let [p node.properties]
      (when (and p (not= p.navigation nil) (not= p.navigation false))
        (if (carrier-node? node)
            (tell-once :carrier (.. "'" (tostring node.name) "': navigation an einem Träger (Mover, beweglicher Körper)"
                                    " gilt nicht; ein Wegnetz fährt nicht mit (Zeile an eine Marke neben ihm setzen)"))
            chosen
            (tell-once :twice (.. "'" (tostring node.name) "': ein zweites Wegnetz in der Szene gilt nicht (eines je"
                                  " Szene; es gilt '" (tostring chosen.name) "')"))
            (set chosen node)))))
  (when (entity-scripts.running?)
    (if (not chosen)
        (forget instance)
        (let [o (or options {})
              before shared.current
              known (accumulate [found nil _ owner (ipairs shared.owners) &until found]
                      (when (= owner.instance instance) owner))
              owner (or known {: instance :nested (and o.nested true) :world (and o.all-nodes true)})]
          (set owner.node chosen)
          (set owner.fresh true)
          (when (not known) (table.insert shared.owners owner))
          (let [first (ruling)
                ;; Wer nicht gilt: die neue Anmeldung, oder die vorige, die sie verdrängt (eine Kind-Szene meldet
                ;; sich vor ihrer Elternszene an).
                loser (if (not= first owner) owner (and before (not= before owner) before))]
            (when loser
              (tell-once :other (.. "'" (tostring loser.node.name) "': ein zweites Wegnetz gilt nicht (eines zugleich;"
                                    " es gilt '" (tostring first.node.name) "')"))))
          (rule)
          true))))

(set forget
     (fn [instance]
       "Die Szene instance geht (scenes.release) oder hat keine Zeile mehr: Ihre Anmeldung entfällt; galt sie,
       übernimmt die nächste Szene mit einer Zeile, sonst wird die Wegfindung leer."
       (for [index (length shared.owners) 1 -1]
         (when (= (. shared.owners index :instance) instance)
           (table.remove shared.owners index)))
       (when shared.current (rule))))

(fn pending? []
  "Wahr, solange eine Zeile gilt, deren erstes Netz noch entsteht; in einer Welt auch, solange das Netz nach neuen
  Kacheln neu entsteht (ein NPC einer neuen Kachel fände sonst auf dem alten keinen Weg)."
  (and shared.current
       (or (not= shared.ready shared.current)
           (and shared.current.world (< (engine.nav-progress) 1)))
       true))

{: settle : forget : pending? : plan : figure-place}
