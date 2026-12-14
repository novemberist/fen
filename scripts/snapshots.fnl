;; Abzüge für Spielstände: der Zustand der Engine an Entities, den ein Spiel nicht selbst führt (Lage, Bewegung des
;; Körpers samt Drehung, Bewegungsablauf), als schlichte Listen von Zahlen, die saves.fnl speichern kann.
;;
;;   (local snapshots (require :snapshots))
;;   (local saves (require :saves))
;;   ;; Speichern: der Stand des Spiels (eigene Tabellen und Structs) und der Abzug der Szene.
;;   (saves.save "stand.txt" {:round round :scene (snapshots.capture state.scene)} 1)
;;   ;; Laden: die Szene wie beim Start aufstellen, dann den Abzug darüberlegen.
;;   (let [stand (saves.restore "stand.txt")]
;;     (release state.scene)
;;     (set state.scene (instantiate "assets/scenes/level.glb"))
;;     (snapshots.restore state.scene stand.scene))
;;
;; Ein Spielstand ist damit der Stand des Spiels und ein Abzug dessen, was sich seit dem Aufstellen verändert hat.
;; Alles, was aus Dateien kommt, entsteht beim Laden wie beim Start neu; darüber kommt der Abzug.
;;   (capture scene)          alle Objekte der Szene, die sich bewegen können, einen Ablauf spielen, ausgeblendet sind
;;                            oder woanders stehen als in der Datei, unter ihrem Namen; dazu, welche es nicht mehr gibt
;;                            (eingesammelt, zerstört), und dasselbe für geschachtelte Szenen
;;   (restore scene abzug)    setzt die Objekte zurück und entfernt, was beim Speichern schon fort war; liefert die
;;                            Zahl der zurückgesetzten Objekte und die Liste der Namen, die die Szene nicht mehr kennt
;;   (capture thing)          der Abzug einer einzelnen Entity (ein Thing oder eine Kennung) oder nil
;;   (restore thing abzug)    setzt sie zurück; wahr, wenn es gelang
;; Wiedererkannt werden Objekte einer Szene an ihrem Namen. Kommt ein Name in einer Szene doppelt vor (in Blender
;; nicht möglich, in anderen Werkzeugen schon), bleiben diese Objekte aus dem Abzug heraus und werden einmal genannt.
;; Was das Spiel selbst anlegt (Geschosse, Gegner aus dem Skript), legt es nach dem Laden selbst wieder an und setzt
;; es mit (restore thing abzug) auf seinen Abzug.
;; Kennungen: Eine Szene aus einer Szenendatei (.scene) führt ihre Objekte unter der Kennung der Datei
;; (eigene Kennung oder @Knoten der glb unter import; scenes.node-label), nicht unter dem Namen; der Abzug trägt dann
;; ids = 1 (Fassung der Schlüssel). So findet der Spielstand ein Objekt auch, nachdem sein Name in der Datei geändert
;; oder die Datei umsortiert wurde; gleiche Namen stören dort nicht. Entities des Skripts mit Kennung
;; (scenes.name-entity) stehen ebenso darin; nach dem Laden muss das Skript sie neu anlegen und benennen, bevor der
;; Abzug darüberkommt. Ein Abzug ohne ids (eine Szene ohne Kennungen) wird nach Namen gelesen.
;; Nennt ein Abzug mit Kennungen etwas, das die Szene nicht mehr hat, sagt restore das in einer Zeile.
;;   (capture world)          das Gedächtnis einer Welt (worlds.fnl) samt allem, was gerade steht
;;   (restore world abzug)    über eine frisch geöffnete Welt, vor oder nach settle
;; Gliederpuppen (puppets.fnl): Eine Figur, die als Puppe liegt, steht mit ihrer Pose im Abzug: hinter den Zahlen
;; der Entity je Knoten zwölf weitere (seine Lage gegenüber dem Elternknoten). Eine lose Puppe wird als das
;; gespeichert, was sie gerade ist, und liegt nach dem Laden als eingefrorene da (ohne Glieder, Gelenke und
;; Geschwindigkeiten); ihre Trefferzonen gelten, und sie kann aufstehen (rise).
;;   (capture doll)           der Abzug der Figur eines Puppet
;;   (restore doll abzug)     über die frisch angelegte Puppe: Sie liegt danach eingefroren, wie sie beim Speichern
;;                            lag (oder steht, wenn sie beim Speichern stand)
;; Steht die Figur in einer Szene, kommt ihre Pose mit dem Abzug der Szene; (puppet figure) danach erkennt die
;; liegende Figur als eingefrorene Puppe.
;; Türen, Aufzüge, Plattformen (movers.fnl): Zu jedem Objekt der Szene, das ein Mover ist (aus der Datei oder vom
;; Skript mit mover dazu gemacht), steht sein Stand unter movers im Abzug (Ziel, Fortschritt und Richtung des
;; Schwenks, Halt, Haltezeit, Schloss, Stand seiner Tür in der Wegfindung): Eine halb offene Tür fährt nach dem
;; Laden weiter, eine verschlossene bleibt verschlossen. Beim Laden muss es die Mover geben, bevor der Abzug
;; darüberkommt. Ohne Mover in der Szene hat der Abzug den Eintrag nicht.
;; Mover ohne Szene: capture-mover und restore-mover in movers.fnl.
;; NPCs aus Zeilen Npc (npcs.fnl): Zu jedem Objekt der Szene mit einer Zeile Npc steht sein Stand unter npcs im
;; Abzug (capture-npc: Weg, Aufgabe, ob sie begonnen hat, Modell); restore gibt ihn nach der Kapsel zurück. NPCs, die
;; ein Skript mit npc anlegt, stehen nicht darin (das Spiel speichert sie mit capture-npc). Ohne NPC aus einer Zeile
;; fehlt der Eintrag.
;; Fahrzeuge (vehicles.fnl): Zu jedem Objekt der Szene, dessen Entity der Aufbau eines Fahrzeugs ist, steht dessen
;; Stand unter vehicles im Abzug (Gas, Lenkung, Bremse, Räder): Es fährt nach dem Laden weiter wie gespeichert. Beim
;; Laden muss es das Fahrzeug geben, bevor der Abzug darüberkommt. Ohne Fahrzeug in der Szene hat der Abzug den
;; Eintrag nicht. Fahrzeuge ohne Szene: capture-vehicle und restore-vehicle
;; in vehicles.fnl.
;; Ebenso die vom Programm abweichenden Materialuhren einer Entity (set-entity-material-clock) als Feld
;; material-clocks, eine Liste [Stufe Uhrplatz Zieluhr]; ohne Wahl fehlt es.
;; Spielt die Entity einen Ablauf, steht sein Name als Feld animation-name neben der Nummer; restore löst über ihn auf,
;; wenn die Nummer inzwischen einen anderen Ablauf meint (geänderte Folge), alte Abzüge ohne Feld über die Nummer.
;; Ebenso der Stand des Animationsgraphen der Entity (animation_graphs.capture-animation-graph) als Feld
;; animation-graph (Oberkörper, Lehnen und Zielen stehen dort, nicht im Abzug der Engine).
;; Spielkomponenten mit Schema (Makro component) als Feld components: Art -> Liste je Vorkommen (Folge
;; der Zeilen), darin die Schemafelder, die von der Datei abweichen, und die schlichten Laufzeitfelder (Zahl, Text,
;; Wahrheitswert, Tabellen daraus); ein Laufzeitfeld mit einer Komponente als Verweis unter _refs (Kennung der Entity in
;; der Szene, Art, Vorkommen), aufgelöst, wenn alle Entities stehen. Auf nil gesetzte Laufzeitfelder stehen unter
;; _unset. Unbelegte Felder und andere Werte wie Funktionen fehlen. Eine einzelne Entity trägt alle Schemafelder.
;; Schlafstand schlaffähiger Körper als Feld sleep. Der Szenenabzug führt Laufzeitbindungen und Klangkomponenten
;; getrennt unter attachments und audios. Modell und Körperform kommen aus der Datei. Gelenke und Partikel fehlen.
(local engine (require :engine))
(local types (require :types))
(local {: Scene : file-components : entity-blend-mode : property-flag} (require :scenes))
(local {: stable-key : node-label} (require :scene_nodes))
(local ct (require :component_types))
(local c engine.raw)
(local attachment-buffer (when c.engine_attachment_snapshot (c.engine_attachment_snapshot 0)))
(local engine-text (when attachment-buffer (. (require :engine_base) :text)))
(local fixed-result (require :engine_buffers))
(local {: sorted-keys} (require :keys))
(local read-snapshot (fixed-result :entity_snapshot "void (*)(int)" c.engine_entity_snapshot))

(local size (c.engine_snapshot_size))
;; Die Zahlenreihe, in die die Engine schreibt und aus der sie liest; eine Kennung, die es nicht gibt, leert sie.
(local buffer (read-snapshot -1))
;; Die zweite Zahlenreihe: die gehaltene Pose der Entity des Abzugs, zwölf Zahlen je Knoten.
(local pose-buffer (c.engine_snapshot_pose))
(local pose-floats 12)
(local pose-limit 256)
(local sleep-size 8)
(local read-sleep (when c.engine_body_sleep_state
                    (fixed-result :body_sleep_state "void (*)(int)" c.engine_body_sleep_state)))
;; Stellen im Abzug (ab 1, siehe src/engine/api_snapshot.f90).
(local at-visible 12)
(local at-body 13)
(local at-animation 26)
;; Bis hierher prüft usable-numbers? auf endliche Zahlen (Ort bis Schleife des Ablaufs).
(local last-checked 29)
;; Zahl der Knoten der gehaltenen Pose (seit Fassung 2 der Engine; 0: keine).
(local at-pose 36)
(local at-version 1)
;; Ab dieser Abweichung vom Ort oder der Drehung in der Datei gilt ein Objekt als bewegt.
(local moved 1e-4)

(fn entity-of [what]
  (if (= (type what) :number) what (and what what.entity)))

(fn capture-clip-state [entity]
  "Liest nur den Grundablauf aus dem Abzug; die Zeitleistenvorschau braucht weder Körper- noch Spielzustand."
  (read-snapshot entity)
  (when (not= (. buffer 0) 0)
    (let [clip (. buffer (- at-animation 1))]
      (if (> clip 0)
          {:name (engine.animation-name entity clip) :time (. buffer at-animation)
           :speed (. buffer (+ at-animation 1)) :loop (> (. buffer (+ at-animation 2)) 0.5)}
          {:speed 1}))))

;; --- Spielkomponenten; capture-entity, restore-entity und restore-scene rufen nur diesen Block ---

;; Meldungen beim Speichern: einmal je Art und Feld und Speichervorgang (told, geleert vom äußersten capture).
(local told {})

(fn forget-told []
  (each [key (pairs told)] (tset told key nil)))

(fn problem-key [problem]
  ;; Einmal je Art und Feld (der Grund nennt den Wert); jede andere Meldung einmal.
  (or (problem:match "^([%w_]+%.[%w_-]+):") problem))

(fn tell-capture [problems]
  (each [_ problem (ipairs problems)]
    (let [key (problem-key problem)]
      (when (not (. told key))
        (tset told key true)
        (print (.. "Spielstand (Speichern): " problem "; weitere Entities nennt die Engine nicht einzeln"))))))

;; Meldungen beim Laden: ein Ladevorgang (restore einer Szene samt Kindern, restore einer Welt über alle Kacheln, eine
;; einzelne Entity) sammelt sie und nennt am Ende je Art und Feld eine Zeile mit der Zahl der Szenen oder Kacheln
;; (nie eine Zeile je Kachel). Eine Kachel, die aus ihrem Gedächtnis wieder aufgestellt wird, lädt still.
(var loading nil)

(fn begin-loading [quiet]
  "Beginnt einen Ladevorgang, wenn keiner läuft; wahr, wenn dieser Aufruf ihn begonnen hat."
  (when (not loading)
    (set loading {:problems {} :order [] :missing [] :shifted [] : quiet})
    true))

(fn note-loading [problems scene]
  (when (and loading (not loading.quiet))
    (each [_ problem (ipairs problems)]
      (let [key (problem-key problem)
            known (. loading.problems key)
            entry (or known {:text problem :scenes {} :count 0})]
        (when (not known)
          (tset loading.problems key entry)
          (table.insert loading.order key))
        (when (not (. entry.scenes scene))
          (tset entry.scenes scene true)
          (set entry.count (+ entry.count 1)))))))

(fn note-pending [which text]
  (when (and loading (not loading.quiet)) (table.insert (. loading which) text)))

(fn node-of [scene entity]
  "Der Knoten der Szene zu einer Entity (über ihre Kennung) oder nil: für einzelne Entities einer Szene (Kapsel eines
  NPC), damit auch sie nur Felder tragen, die von der Datei abweichen."
  (let [key (and (= (type scene) :table) (types.isa? scene Scene) scene.ids (. scene.ids entity))]
    (when key
      (accumulate [found nil _ node (ipairs (or scene.nodes [])) &until found]
        (when (and (= node.key key) (= node.entity entity)) node)))))

;; Die Mischart, die die Datei der Entity gibt (model blend=, Eigenschaft blend), für alle Teile; nil ohne oder
;; bei unbekanntem Wert (dann setzt das Aufstellen nichts).
(fn file-blend [node]
  (let [mode (entity-blend-mode (and node node.properties node.properties.blend))]
    (when mode mode)))

(fn blends-of [entity node]
  "Die eigenen Mischarten der Entity als Liste [teil art], wenn sie von dem abweichen, was die Datei ihr gibt
  (dann entstünden sie beim Aufstellen nicht von selbst); sonst nil. Eine leere Liste heißt: keine eigene Art, auch
  wenn die Datei eine nennt."
  (let [list (and engine.entity-blends (engine.entity-blends entity))
        mode (file-blend node)
        model (and mode engine.entity-model (engine.entity-model entity))
        parts (if model (c.engine_model_part_count model) 0)
        same (if mode
                 (and list (= (length list) parts)
                      (accumulate [all true _ [_ own] (ipairs list)] (and all (= own mode))))
                 (or (= list nil) (= (length list) 0)))]
    (when (and list (not same)) list)))

(fn restore-blends [entity numbers node]
  "Setzt die Mischarten der Entity auf die des Abzugs; ohne Feld auf die der Datei (alte Abzüge ebenso)."
  (when engine.set-entity-blend
    (let [explicit (= (type numbers.blends) :table)
          default (when (not explicit) (file-blend node))]
      ;; Eine Entity ohne Materialteile hat keine zurückzusetzende Mischart.
      (when (or default (> (c.engine_entity_blend_mode entity 0) 0))
        (engine.set-entity-blend entity 0 default))
      (when explicit
        (each [_ entry (ipairs numbers.blends)]
          (when (and (= (type entry) :table) (= (type (. entry 1)) :number) (= (type (. entry 2)) :string))
            (engine.set-entity-blend entity (. entry 1) (. entry 2))))))))

(fn component-list [entity node with-files]
  "Die Spielkomponenten mit Schema an der Entity in fester Folge, je {:thing :name :file}: erst die aus der Datei des
  Knotens (Zeilenfolge; file sind die Werte ihrer Zeile, nur mit with-files), dann die vom Skript (add-component) in
  Anlegefolge, ohne file."
  (let [result []
        present {}]
    (each [_ thing (ipairs (ct.components-of entity))] (tset present thing true))
    (each [_ entry (ipairs (if (and node (not node.named)) (file-components node) []))]
      (let [thing entry.thing
            name (ct.struct-name thing)]
        (when (and name (. present thing) (ct.schema-of name))
          (tset present thing false)
          (table.insert result {: thing : name :from-file true
                                :file (when with-files (ct.file-values name entry.texts))}))))
    (each [_ thing (ipairs (ct.components-of entity))]
      (let [name (ct.struct-name thing)]
        (when (and name (. present thing) (ct.schema-of name))
          (table.insert result {: thing : name}))))
    result))

(fn reference-of [scene thing]
  "Der Verweis eines Laufzeitfelds auf eine Komponente: Kennung ihrer Entity in der Szene, Art und Vorkommen an der
  Entity (rank fehlt für das erste); nil, wenn die Entity dort keine Kennung hat (andere oder geschachtelte Szene,
  vom Skript ohne name-entity); false, wenn das Struct keine angemeldete Komponente ist (eine Figur: ready baut sie)."
  (let [entity thing.entity
        name (ct.struct-name thing)]
    (var rank 0)
    (var found nil)
    (each [_ other (ipairs (ct.components-of entity)) &until found]
      (when (= (ct.struct-name other) name) (set rank (+ rank 1)))
      (when (= other thing) (set found rank)))
    (if (not found) false
        (let [ids (and (= (type scene) :table) (types.isa? scene Scene) scene.ids)
              key (and ids (. ids entity))]
          (when key {:ref key :kind name :rank (when (> found 1) found)})))))

(fn capture-components [entity node scene]
  "Die Felder der Spielkomponenten einer Entity für das Feld components: Art -> Liste je Vorkommen, so lang wie die
  Entity Vorkommen dieser Art hat (ein Vorkommen ohne Abweichung steht als {}; Laden prüft die Zahl); nil, wenn
  nichts zu sichern ist. Was nicht mitgeht, steht einmal je Art und Feld in der Ausgabe."
  (when (ct.first-of entity)
    (var result nil)
    (let [ranks {}
          files {}]
      (each [_ entry (ipairs (component-list entity node true))]
        (when entry.from-file (tset files entry.name (+ 1 (or (. files entry.name) 0))))
        (let [rank (+ 1 (or (. ranks entry.name) 0))
              (fields problems) (ct.capture-fields entry.thing entry.file reference-of scene)]
          (tell-capture problems)
          (tset ranks entry.name rank)
          (when fields
            (when (not result) (set result {}))
            (let [list (or (. result entry.name) (let [fresh []] (tset result entry.name fresh) fresh))]
              (tset list rank fields)))))
      (when result
        (each [name list (pairs result)]
          (for [index 1 (. ranks name)]
            (when (= (. list index) nil) (tset list index {})))
          ;; Vorkommen des Skripts (add-component) hinter denen der Datei: Laden vergleicht nur deren Zahl.
          (let [from-file (or (. files name) 0)]
            (when (< from-file (. ranks name)) (set list.file from-file))))))
    result))

(fn nth-component [entity kind rank]
  (var count 0)
  (var found nil)
  (each [_ thing (ipairs (ct.components-of entity)) &until found]
    (when (= (ct.struct-name thing) kind)
      (set count (+ count 1))
      (when (= count rank) (set found thing))))
  found)

(fn find-reference [scene reference gone]
  "Die Komponente, die ein Verweis aus dem Abzug nennt, in der Szene (by-id), oder nil. Beim Laden stehen alle
  Entities der Szene schon (instantiate); components-of räumt eine tote Entity aus. gone: Menge der Entities, die der
  Abzug als entfernt führt (gone-entities); ein Verweis auf eine davon ist nil, auch solange sie noch steht (die
  Quelle kann vor dem Ziel in der Datei stehen, und vor ready ist noch nichts entfernt)."
  (when (and (= (type reference) :table) (= (type reference.ref) :string) (= (type reference.kind) :string)
             (= (type scene) :table) (types.isa? scene Scene))
    (let [found (. scene.by-id reference.ref)
          found-type (types.type-of found)
          entity (if (= (type found) :number) found
                     (and found-type found-type.slots (. found-type.slots :entity)) found.entity
                     nil)
          rank (if (and (= (type reference.rank) :number) (>= reference.rank 1)) reference.rank 1)]
      (when (and (= (type entity) :number) (not (and gone (. gone entity))))
        (nth-component entity reference.kind rank)))))

(fn filled? [fields]
  (and (= (type fields) :table) (not= (next fields) nil)))

(fn restore-components [entity data node scene label quiet gone]
  "Legt die Felder aus dem Abzug über die Komponenten der Entity, je Art Vorkommen gegen Vorkommen, Verweise sofort
  (alle Entities der Szene stehen schon). Die Vorkommen aus der Datei zählen getrennt von denen des Skripts
  (add-component; Feld file der Liste, wenn es welche gab): Stimmt die Zahl der Vorkommen aus der Datei nicht mehr (eines
  kam dazu oder fiel weg), wird für diese Art nichts zugeordnet; fehlt ein Vorkommen des Skripts beim Laden
  noch, bekommt es nichts, die aus der Datei bekommen ihre Werte. Beides und Arten, die die Entity nicht mehr hat,
  stehen am Ende des Ladevorgangs in je einer Zeile. quiet: ohne Meldungen (erster Durchgang vor ready).
  gone: wie bei find-reference."
  (let [from-file {}
        from-script {}]
    (each [_ entry (ipairs (component-list entity node false))]
      (let [into (if entry.from-file from-file from-script)]
        (when (not (. into entry.name)) (tset into entry.name []))
        (table.insert (. into entry.name) entry.thing)))
    (each [_ name (ipairs (sorted-keys data))]
      (let [occurrences (. data name)
            files (or (. from-file name) [])
            scripted (or (. from-script name) [])]
        (when (= (type occurrences) :table)
          (let [saved-files (if (and (= (type occurrences.file) :number) (>= occurrences.file 0)
                                     (<= occurrences.file (length occurrences)))
                                occurrences.file
                                (length occurrences))]
            (if (and (= (length files) 0) (= (length scripted) 0))
                (when (and (not quiet) (accumulate [any false _ fields (ipairs occurrences)] (or any (filled? fields))))
                  (note-pending :missing (.. (tostring name) " an " (tostring label))))
                (not= saved-files (length files))
                (when (not quiet)
                  (note-pending :shifted (.. (tostring name) " an " (tostring label) " (" saved-files " im Abzug, "
                                             (length files) " in der Szene)")))
                (each [rank fields (ipairs occurrences)]
                  (let [thing (if (<= rank saved-files) (. files rank) (. scripted (- rank saved-files)))]
                    (if thing
                        (let [(problems references) (ct.restore-fields thing fields)]
                          (when (not quiet) (note-loading problems scene))
                          (each [_ [field reference] (ipairs references)]
                            (tset thing field (find-reference scene reference gone))))
                        (when (and (not quiet) (filled? fields))
                          (note-pending :missing (.. (tostring name) " " rank " an " (tostring label))))))))))))))

(fn finish-loading [started]
  "Beendet den Ladevorgang, den dieser Aufruf begonnen hat, und nennt, was er gesammelt hat."
  (when started
    (let [done loading]
      (set loading nil)
      (when (not done.quiet)
        (each [_ key (ipairs done.order)]
          (let [entry (. done.problems key)]
            (print (.. "Spielstand: " entry.text
                       (if (> entry.count 1) (.. " (in " entry.count " Szenen oder Kacheln)") "")
                       "; weitere Entities nennt die Engine nicht einzeln"))))
        (each [_ [list text] (ipairs [[done.missing " aus dem Abzug gibt es an ihren Entities nicht mehr (nicht angelegt): "]
                                      [done.shifted (.. " mit anderer Zahl von Vorkommen aus der Datei als beim Speichern"
                                                        " (Felder nicht zugeordnet): ")]])]
          (when (> (length list) 0)
            (let [shown (icollect [index item (ipairs list)] (when (<= index 5) item))]
              (print (.. "Spielstand: " (length list) (if (= (length list) 1) " Komponente" " Komponenten") text
                         (table.concat shown ", ")
                         (if (> (length list) 5) (.. " und " (- (length list) 5) " weitere") ""))))))))))

(fn capture-entity [what node scene]
  "Der Abzug einer Entity als Liste von Zahlen; nil, wenn es sie nicht (mehr) gibt. node und scene: der Knoten der
  Szene, aus dem sie stammt (Spielkomponenten nur mit Feldern, die von der Datei abweichen); ohne sie alle
  Schemafelder, Verweise über die Szene ihres Besitzers."
  (let [entity (entity-of what)]
    (when entity
      (read-snapshot entity)
      (when (not= (. buffer 0) 0)
        (let [numbers []]
          (for [index 0 (- size 1)]
            (tset numbers (+ index 1) (. buffer index)))
          ;; Die gehaltene Pose hängt dahinter.
          (for [index 0 (- (* pose-floats (. buffer (- at-pose 1))) 1)]
            (tset numbers (+ size index 1) (. pose-buffer index)))
          (when (and read-sleep (= (. numbers at-body) 2))
            (let [sleep (read-sleep entity)]
              (when (> (. sleep 0) 0)
                (set numbers.sleep (fcollect [index 0 (- sleep-size 1)] (. sleep index))))))
          (let [puppets (. package.loaded :puppets)
                transition (and puppets puppets.capture-transition (puppets.capture-transition entity))]
            (when transition (set numbers.collapse transition))
            (when (and puppets puppets.capture-flinch (puppets.capture-flinch entity)) (set numbers.flinch true)))
          ;; Der Name des Ablaufs neben seiner Nummer: Ändert sich die Folge der Abläufe
          ;; (.clips, neuer Export), findet restore ihn über den Namen statt still einen anderen zu spielen.
          (let [clip (. buffer (- at-animation 1))
                name (and (> clip 0) engine.animation-name (engine.animation-name entity clip))]
            (when name (set numbers.animation-name name)))
          ;; Nur abweichende Ziele, keine Kennungen oder globalen Uhrwerte. Ein nativer Aufruf je Entity liefert
          ;; genau diese Plätze.
          (let [routes (and engine.entity-material-clock-routes
                            (engine.entity-material-clock-routes entity))]
            (when (and (= (type routes) :table) (> (# routes) 0)) (set numbers.material-clocks routes)))
          ;; Die gesetzten Materialparameter dieser Entity (Teil, Vierer, Werte), keine Kennungen.
          (let [params (and engine.entity-material-params (engine.entity-material-params entity))]
            (when (and (= (type params) :table) (> (# params) 0)) (set numbers.material-params params)))
          ;; Die zusätzlichen Materialvierer dieser Entity (Teil, Vierer, Werte), ebenso ohne Kennungen.
          (let [extras (and engine.entity-material-extras (engine.entity-material-extras entity))]
            (when (and (= (type extras) :table) (> (# extras) 0)) (set numbers.material-extras extras)))
          ;; Die gesetzten Würfel-Programmkarten dieser Entity (Teil, Platz, Pfad), ebenso ohne Kennungen.
          (let [maps (and engine.entity-program-maps (engine.entity-program-maps entity))]
            (when (and (= (type maps) :table) (> (# maps) 0)) (set numbers.program-maps maps)))
          ;; Tags (tags.fnl): nur die zur Laufzeit geänderten; die aus der Datei entstehen beim Aufstellen neu.
          (let [tag-module (. package.loaded :tags)
                list (and tag-module tag-module.capture (tag-module.capture entity))]
            (when list (set numbers.tags list)))
          ;; Der Stand des Animationsgraphen (Zustände, Parameter, Zeiten der Spieler, Oberkörper, Neigen).
          (let [graphs (. package.loaded :animation_graphs)
                graph (and graphs graphs.capture-animation-graph (graphs.capture-animation-graph entity))]
            (when graph (set numbers.animation-graph graph)))
          ;; Felder der Spielkomponenten mit Schema (nur Abweichungen von der Datei und schlichte
          ;; Laufzeitfelder); ohne solche Komponenten fehlt das Feld.
          (let [owner (if node scene (ct.owner-of entity))
                file-node (or node (node-of owner entity))
                found (capture-components entity file-node owner)
                blends (blends-of entity file-node)]
            (when found (set numbers.components found))
            ;; Eigene Mischarten, nur wenn sie von der Datei abweichen.
            (when blends (set numbers.blends blends)))
          numbers)))))

(fn usable-numbers? [numbers]
  "Ob Ort, Drehung, Skalierung, Streckung, Körper und Ablauf (Stellen 2 bis 29) endliche Zahlen sind. Text und NaN dort
  werden nicht still zu 0, der Abzug gilt nicht (Stellen 12 bis 29: NaN im Tempo machte den
  Körper kaputt). Riesige endliche Zahlen klemmt die Engine; Pose und Fuß (ab Stelle 36) fängt ihr Leser ab."
  (var usable true)
  (for [index 2 (math.min last-checked (length numbers))]
    (let [value (. numbers index)]
      (when (or (not= (type value) :number) (not= value value) (not (< (math.abs value) math.huge)))
        (set usable false))))
  usable)

(fn pose-nodes [numbers]
  "Wie viele Knoten die gehaltene Pose im Abzug hat; 0 für keine und für Abzüge aus der Zeit davor. nil, wenn die
  Knotenzahl oder die Länge der Liste nicht passt."
  (let [version (. numbers at-version)
        stated (. numbers at-pose)]
    (when (and (= (type version) :number) (>= version 1) (< version math.huge) (= version (math.floor version)))
      (if (= version 1)
          (when (= (length numbers) size) 0)
          (when (and (= (type stated) :number) (>= stated 0) (<= stated pose-limit) (= stated (math.floor stated))
                     (= (length numbers) (+ size (* pose-floats stated))))
            (var complete true)
            (for [index (+ size 1) (length numbers) &until (not complete)]
              (set complete (= (type (. numbers index)) :number)))
            (when complete stated))))))

(fn restore-numbers [what numbers]
  "Setzt die Entity auf die Zahlen des Abzugs; wahr, wenn es gelang (es gibt sie, und der Abzug hat die Form, die diese
  Fassung der Engine kennt)."
  (let [entity (entity-of what)]
    (if (and entity (= (type numbers) :table) (pose-nodes numbers))
        (if (not (usable-numbers? numbers))
            (do
              (print (.. "Spielstand: der Abzug der Entity " (tostring entity)
                         " enthält einen Wert, der keine endliche Zahl ist; nichts zurückgesetzt"))
              false)
        (do
          (let [puppets (. package.loaded :puppets)]
            (when (and puppets puppets.cancel-flinch) (puppets.cancel-flinch entity)))
          (for [index 0 (- (length numbers) 1)]
            (let [value (. numbers (+ index 1))
                  number (if (= (type value) :number) value 0)]
              (if (< index size)
                  (tset buffer index number)
                  (tset pose-buffer (- index size) number))))
          ;; Mit Namen gilt die Nummer nur, wenn der Ablauf dort noch so heißt; sonst der erste dieses Namens, und gibt
          ;; es keinen, keiner (0). Ohne Namen (alte Abzüge) bleibt die Nummer.
          (let [name numbers.animation-name
                clip (. buffer (- at-animation 1))]
            (when (and (= (type name) :string) (> clip 0) (< clip 65536) engine.animation-name
                       (not= (engine.animation-name entity clip) name))
              (tset buffer (- at-animation 1) (c.engine_animation_find entity name))))
          (let [ok (c.engine_entity_restore entity)
                puppets (. package.loaded :puppets)]
            (when (and ok read-sleep (= (type numbers.sleep) :table) (= (length numbers.sleep) sleep-size))
              (let [sleep (read-sleep entity)]
                (for [index 1 sleep-size]
                  (let [value (. numbers.sleep index)]
                    (tset sleep (- index 1) (if (= (type value) :number) value (/ 0 0)))))
                (c.engine_body_restore_sleep entity)))
            (when (and ok puppets puppets.restore-transition)
              (puppets.restore-transition entity numbers.collapse))
            (when (and ok engine.set-entity-material-clock)
              ;; Auch alte Abzüge setzen die Wahl auf die Programmregel zurück.
              (each [_ stage (ipairs [:fragment :vertex])]
                (for [source 0 15] (engine.set-entity-material-clock entity stage source nil)))
              (when (= (type numbers.material-clocks) :table)
                (each [_ route (ipairs numbers.material-clocks)]
                  (when (= (type route) :table)
                    (engine.set-entity-material-clock entity (. route 1) (. route 2) (. route 3))))))
            ;; Auch alte Abzüge nehmen gesetzte Materialparameter zurück.
            (when (and ok engine.clear-entity-material-params)
              (engine.clear-entity-material-params entity)
              (when (and (= (type numbers.material-params) :table) engine.set-entity-material-params)
                (each [_ entry (ipairs numbers.material-params)]
                  (when (and (= (type entry) :table) (= (# entry) 6))
                    (engine.set-entity-material-params entity (. entry 1) (. entry 2) (. entry 3) (. entry 4)
                                                       (. entry 5) (. entry 6))))))
            ;; Ebenso die zusätzlichen Materialvierer; alte Abzüge ohne sie nehmen sie zurück.
            (when (and ok engine.clear-entity-material-extra)
              (engine.clear-entity-material-extra entity)
              (when (and (= (type numbers.material-extras) :table) engine.set-entity-material-extra)
                (each [_ entry (ipairs numbers.material-extras)]
                  (when (and (= (type entry) :table) (= (# entry) 6))
                    (engine.set-entity-material-extra entity (. entry 1) (. entry 2) (. entry 3) (. entry 4)
                                                      (. entry 5) (. entry 6))))))
            ;; Ebenso die Würfel-Programmkarten (Teil, Platz, Pfad); alte Abzüge ohne sie nehmen sie zurück.
            (when (and ok engine.clear-entity-program-map)
              (engine.clear-entity-program-map entity)
              (when (and (= (type numbers.program-maps) :table) engine.set-entity-program-map)
                (each [_ entry (ipairs numbers.program-maps)]
                  (when (and (= (type entry) :table) (= (# entry) 3)
                             (= (type (. entry 3)) :string))
                    (engine.set-entity-program-map entity (. entry 1) (. entry 2) (. entry 3))))))
            ;; Tags: nur gespeicherte Laufzeitänderungen; ohne Feld bleiben die Tags der Datei.
            (let [tag-module (. package.loaded :tags)]
              (when (and ok tag-module tag-module.restore (= (type numbers.tags) :table))
                (tag-module.restore entity numbers.tags)))
            ;; Der Animationsgraph kommt nach dem Abzug der Engine (sein Programm übernimmt die Pose); ohne Feld
            ;; bleibt ein laufender Graph, wie er ist (alte Spielstände).
            (let [graphs (. package.loaded :animation_graphs)]
              (when (and ok graphs graphs.restore-animation-graph (= (type numbers.animation-graph) :table)
                         (= (type numbers.animation-graph.path) :string))
                ;; Lässt sich der Graph nicht laden (Datei fort oder fehlerhaft), bleibt der laufende; der Grund steht
                ;; im Terminal.
                (let [(made reason) (graphs.restore-animation-graph entity numbers.animation-graph)]
                  (when (not made)
                    (print (.. "Spielstand: Animationsgraph nicht geladen, der bisherige bleibt: "
                               (tostring reason)))))))
            ok)))
        false)))

(fn restore-entity [what numbers node scene label gone]
  "Setzt die Entity auf den Abzug; wahr, wenn die Zahlen gelangen. Die Felder der Spielkomponenten
  kommen auch, wenn die Zahlen nicht passen (anderes Modell, andere Pose) oder fehlen (Abzug nur mit components):
  Sie hängen nicht daran. node, scene, label: aus restore-scene; ohne sie gelten die Szene des Besitzers und ihr
  Knoten. Ohne Feld components bleiben die Komponenten, wie sie sind (alte Spielstände). gone: wie bei
  find-reference."
  (let [entity (entity-of what)
        ok (restore-numbers what numbers)]
    (when (and ok entity)
      (restore-blends entity numbers (or node (node-of (ct.owner-of entity) entity))))
    (when (and entity (= (type numbers) :table) (= (type numbers.components) :table) (engine.alive? entity))
      (let [owner (if node scene (ct.owner-of entity))
            started (begin-loading false)]
        (restore-components entity numbers.components (or node (node-of owner entity)) owner (or label entity) false
                            gone)
        (finish-loading started)))
    ok))

(fn away? [node numbers tolerance]
  "Ob die Entity woanders steht, anders gedreht oder anders skaliert ist als in der Datei."
  (let [position (or node.position [0 0 0])
        rotation (or node.rotation [0 0 0])
        scale (or node.scale [1 1 1])]
    (or (> (math.abs (- (. numbers 2) (. position 1))) tolerance)
        (> (math.abs (- (. numbers 3) (. position 2))) tolerance)
        (> (math.abs (- (. numbers 4) (. position 3))) tolerance)
        (> (math.abs (- (. numbers 5) (. rotation 1))) tolerance)
        (> (math.abs (- (. numbers 6) (. rotation 2))) tolerance)
        (> (math.abs (- (. numbers 7) (. rotation 3))) tolerance)
        ;; Die Skalierung der Datei ist 1, die Streckung je Achse node.scale.
        (> (math.abs (- (. numbers 8) 1)) tolerance)
        (> (math.abs (- (. numbers 9) (. scale 1))) tolerance)
        (> (math.abs (- (. numbers 10) (. scale 2))) tolerance)
        (> (math.abs (- (. numbers 11) (. scale 3))) tolerance))))

(fn animation-clip [node]
  "Der Ablauf, den die Datei an diesem Knoten startet (Komponente animation), oder nil. Nur dann würde ein
  Stopp beim Aufstellen sonst wieder aufgehoben."
  (let [clip (and node.properties node.properties.animation)]
    (when (and clip (not= (tostring clip) "")) (tostring clip))))

(fn changed? [node numbers settled]
  ;; Eine Entity des Skripts hat keine Lage in der Datei: Ihr Abzug gilt immer.
  "Ob der Abzug etwas enthält, das beim Aufstellen aus der Datei nicht von selbst wieder entsteht. Mit settled
  zählt ein beweglicher Körper nur, wenn er mehr als einen Zentimeter von seinem Ort in der Datei liegt, sich
  gedreht hat oder noch in Bewegung ist: für das Gedächtnis einer Welt, in dem nicht jede unberührte Kiste stehen
  soll."
  (or node.named
      (> (. numbers at-animation) 0)
      ;; Ein gestoppter Ablauf (stop-animation setzt 0) entsteht beim Aufstellen nicht von selbst: Die Komponente
      ;; animation startet den genannten Ablauf dort wieder. Nur wo die Datei einen Ablauf nennt, sonst gäbe es
      ;; nichts zu starten und jeder Abzug trüge jede Figur mit Abläufen.
      (and (= (. numbers at-animation) 0) (not= (animation-clip node) nil))
      (not= (> (. numbers at-visible) 0.5)
            (not= (property-flag (and node.properties node.properties.visible)) false))
      ;; Eine Figur, die als Puppe liegt.
      (> (. numbers at-pose) 0)
      (not= numbers.material-clocks nil)
      ;; Eigene Materialparameter entstehen beim Aufstellen auch nicht von selbst.
      (not= numbers.material-params nil)
      ;; Ebenso die zusätzlichen Materialvierer.
      (not= numbers.material-extras nil)
      ;; Eine gesetzte Würfel-Programmkarte entsteht beim Aufstellen nicht von selbst.
      (not= numbers.program-maps nil)
      ;; Eine eigene Mischart, die von der der Datei abweicht.
      (not= numbers.blends nil)
      ;; Tags, die zur Laufzeit gegeben oder genommen wurden, entstehen beim Aufstellen nicht von selbst.
      (not= numbers.tags nil)
      ;; Ein Animationsgraph (Komponente animation.graph oder Figur) läuft in einem Zustand, den die Datei nicht nennt.
      (not= numbers.animation-graph nil)
      (if (and settled (= (. numbers at-body) 2))
          (or (away? node numbers 0.01)
              (> (+ (math.abs (. numbers 14)) (math.abs (. numbers 15)) (math.abs (. numbers 16))) 0.05)
              (< (math.abs (. numbers 20)) 0.9999))
          (or (= (. numbers at-body) 2) (away? node numbers moved)))))

(fn timelines-loaded []
  "Das Modul timelines, wenn eine Szene es geladen hat; sonst bleibt der Abzug, wie er ohne Zeitleisten ist."
  (. package.loaded :timelines))

(fn restore-audio-of [node data name]
  (let [audio (. package.loaded :entity_audio)]
    (when (and audio audio.restore-audio (or node.audio node.named))
      (audio.restore-audio node.entity (and name (= (type data.audios) :table) (. data.audios name))))))

(fn movers-loaded []
  "Das Modul movers, wenn das Spiel es benutzt; sonst gibt es keine Mover, und der Abzug bleibt, wie er ohne sie ist."
  (. package.loaded :movers))

(fn npcs-loaded []
  "Das Modul npcs, wenn das Spiel es benutzt; sonst gibt es keine NPCs aus Zeilen, und der Abzug bleibt, wie er ist."
  (. package.loaded :npcs))

(fn scene-npc [npcs entity]
  "Der NPC aus einer Zeile Npc an dieser Entity, oder nil. NPCs, die ein Skript mit npc anlegt, stehen nicht
  im Abzug der Szene (das Spiel speichert sie mit capture-npc)."
  (let [who (and npcs entity (npcs.npc-of entity))]
    (when (and who (not= who.begun nil)) who)))

(fn npc-keys [scene]
  "Für capture-npc: zu einem Thing oder einer Entity die Kennung in der Szene, oder nil."
  (fn [thing]
    (let [entity (if (= (type thing) :table) thing.entity thing)]
      (and entity scene.ids (. scene.ids entity)))))

(fn npc-things [scene npcs gone]
  "Für restore-npc: zu einer Kennung die Entity der Szene (ihr NPC, wenn sie einer ist), oder nil; nil auch für eine
  Entity, die der Abzug unter gone führt (gone-entities)."
  (fn [key]
    (let [found (and scene.by-id (. scene.by-id key))
          entity (if (= (type found) :number) found (and (= (type found) :table) found.entity))]
      (when (and entity (engine.alive? entity) (not (and gone (. gone entity))))
        (or (npcs.npc-of entity) entity)))))

(fn with-clock [data options]
  "Legt den Stand der Zeitgeber unter timers in einen Abzug."
  (let [timers (. package.loaded :timers)]
    (when (and timers (or (not= (type options) :table) (not= options.timers false)))
      (set data.timers (timers.capture-timers))))
  data)

(fn restore-heads [data options]
  "Stellt die Zeitgeber aus dem Abzug, bevor die Objekte kommen."
  (let [timers (. package.loaded :timers)]
    (when (and timers (= (type data) :table) data.timers (or (not= (type options) :table) (not= options.timers false)))
      (timers.restore-timers data.timers))))

(fn vehicles-loaded []
  "Das Modul vehicles, wenn das Spiel es benutzt; sonst gibt es keine Fahrzeuge, und der Abzug bleibt, wie er ist."
  (. package.loaded :vehicles))

(fn capture-vehicles [list result counts label]
  "Trägt unter result.vehicles den Stand jedes Fahrzeugs ein, dessen Aufbau ein Objekt der Szene ist und unter
  nodes steht (ein bewegliches Objekt steht dort immer; für das Gedächtnis einer Welt nur, wenn es nicht mehr
  dasteht wie in der Datei). Ohne Fahrzeug bleibt result, wie es ist."
  (let [vehicles (vehicles-loaded)]
    (when vehicles
      (each [_ node (ipairs list)]
        (let [name (label node)]
          (when (and node.entity (= (. counts name) 1) (. result.nodes name) (. result.nodes name 1))
            (let [car (vehicles.vehicle-of node.entity)
                  captured (and car (vehicles.capture-vehicle car true))]
              (when captured
                (when (not result.vehicles) (set result.vehicles {}))
                (tset result.vehicles name captured)))))))))

(fn restore-vehicles [list data counts label]
  "Setzt die Fahrzeuge an Objekten der Szene auf ihren Stand aus dem Abzug, nachdem ihre Entities zurückgesetzt
  sind: Der Stand gehört zu der Lage, die jetzt gilt."
  (let [vehicles (vehicles-loaded)]
    (when (and vehicles (= (type data.vehicles) :table))
      (each [_ node (ipairs list)]
        (let [name (label node)
              captured (and (= (. counts name) 1) node.entity (. data.vehicles name))
              car (and captured (engine.alive? node.entity) (vehicles.vehicle-of node.entity))]
          (when car (vehicles.restore-vehicle car captured)))))))

(fn by-name [node] node.name)

(fn named-of [scene]
  "Die Entities des Skripts mit Kennung (scenes.name-entity) oder nil; Prüfskripte geben ein Scene ohne das Feld."
  (let [slots (. (types.type-of scene) :slots)]
    (when (and slots slots.named) scene.named)))

(fn keyed? [scene]
  "Ob die Szene Objekte mit Kennung hat (aus einer Szenendatei oder von name-entity): Dann führt der Abzug sie unter
  der Kennung."
  (or (not= (next (or (named-of scene) {})) nil)
      (accumulate [found false _ node (ipairs (or scene.nodes [])) &until found] (not= (stable-key node) nil))))

(fn entries [scene]
  "Die Knoten der Szene und dahinter je Entity des Skripts mit Kennung (name-entity) ein Eintrag wie ein Knoten, in
  fester Folge."
  (if (= (next (or (named-of scene) {})) nil) (or scene.nodes [])
      (let [all []
            named (named-of scene)]
        (each [_ node (ipairs (or scene.nodes []))] (table.insert all node))
        (each [_ key (ipairs (sorted-keys named))]
          (let [entity (. named key)]
            (when (engine.alive? entity)
              (table.insert all {:name key :key key :id key :entity entity :named true}))))
        all)))

(fn name-counts [list label]
  (let [counts {}]
    (each [_ node (ipairs list)]
      (let [name (label node)]
        (when name
          (tset counts name (+ 1 (or (. counts name) 0))))))
    counts))

(fn gone-entities [list counts label data]
  "Die Entities der Knoten, die der Abzug unter gone führt (dieselbe Wahl wie das Entfernen in restore-scene: Label
  einmal in der Szene), als Menge; nil, wenn es keine gibt. Verweise darauf löst find-reference zu nil auf,
  unabhängig davon, ob die Quelle in der Datei vor oder hinter dem Ziel steht."
  (when (and (= (type data) :table) (= (type data.gone) :table))
    (var result nil)
    (each [_ node (ipairs list)]
      (let [name (label node)]
        (when (and name (= (. counts name) 1) (. data.gone name) node.entity)
          (when (not result) (set result {}))
          (tset result node.entity true))))
    result))

(fn capture-attachments [result list counts label]
  (when attachment-buffer
    (let [labels {}
          bound {}
          saved {}]
      (each [_ node (ipairs list)]
        (let [name (label node)]
          (when (and node.entity (= (. counts name) 1) (engine.alive? node.entity))
            (tset labels node.entity name))))
      (var index 1)
      (var more true)
      (while more
        (c.engine_attachment_snapshot index)
        (let [child (. attachment-buffer 0)
              parent (. attachment-buffer 1)
              name (. labels child)
              above (. labels parent)
              node (. attachment-buffer 3)]
          (set more (not= child -1))
          (when name
            (tset bound child parent)
            (when (and above (= (. attachment-buffer 2) 0))
              (let [bone (when (> node 0) (engine-text (c.engine_attachment_snapshot_node parent node)))]
                (when (or (= node 0) (and bone (not= bone "")))
                  (let [local-matrix []]
                    (for [column 1 12] (tset local-matrix column (. attachment-buffer (+ column 3))))
                    (tset saved name {:parent above : bone :matrix local-matrix})))))))
        (set index (+ index 1)))
      ;; Gelöste Bindungen aus der Datei bleiben beim Aufstellen gelöst.
      (each [_ node (ipairs list)]
        (let [name (and node.entity (. labels node.entity))]
          (when (and name node.attached-parent (not (. labels (. bound node.entity)))
                     (not= (. bound node.entity) node.attached-parent))
            (tset saved name false))))
      (when (next saved) (set result.attachments saved)))))

(fn restore-attachments [saved list counts label]
  (when (and attachment-buffer (= (type saved) :table))
    (let [entities {}
          pending []]
      (each [_ node (ipairs list)]
        (let [name (label node)]
          (when (and node.entity (= (. counts name) 1) (engine.alive? node.entity))
            (tset entities name node.entity)
            (when (= (. saved name) false) (engine.detach node.entity)))))
      (each [_ node (ipairs list)]
        (let [name (label node)
              child (. entities name)
              captured (. saved name)
              parent (and (= (type captured) :table) (. entities captured.parent))]
          (when (and child parent (or (= captured.bone nil)
                                      (and (= (type captured.bone) :string) (not (string.find captured.bone "\0" 1 true))))
                     (= (type captured.matrix) :table) (= (length captured.matrix) 12))
            (table.insert pending {: child : parent :captured captured}))))
      ;; Eine bestehende Dateibindung kann vorübergehend einen Kreis schließen. Sobald ihr Kind umgehängt
      ;; ist, darf die andere Bindung im nächsten Durchgang folgen. Echte Kreise bleiben abgewiesen.
      (var progress true)
      (while (and progress (> (length pending) 0))
        (set progress false)
        (var kept 0)
        (each [_ candidate (ipairs pending)]
          (let [{: child : parent : captured} candidate]
            (for [column 1 12]
              (let [value (. captured.matrix column)]
                (tset attachment-buffer (+ column 3) (if (= (type value) :number) value (/ 0 0)))))
            (if (c.engine_attachment_restore child parent (or captured.bone ""))
                (set progress true)
                (do (set kept (+ kept 1))
                    (tset pending kept candidate)))))
        (for [index (+ kept 1) (length pending)] (tset pending index nil))))))

(fn capture-scene [scene settled]
  "Der Abzug einer aufgestellten Szene: nodes (Name zu Zahlen), gone (Namen der Objekte, die es nicht mehr gibt),
  children (Name zu Abzug einer geschachtelten Szene); in einer Szene mit Kennungen stehen statt der Namen die
  Kennungen, und ids ist 1. settled: siehe changed?."
  (let [result {:nodes {} :gone {} :children {}}
        movers (movers-loaded)
        npcs (npcs-loaded)
        keyed (keyed? scene)
        label (if keyed node-label by-name)
        list (entries scene)
        counts (name-counts list label)]
    (when keyed (set result.ids 1))
    (each [_ node (ipairs list)]
      (let [name (label node)]
        ;; Erst :told prüfen (der zweite Doppelte): Sonst vergliche der Zweig danach :told mit einer Zahl
        ;; und bräche den Abzug jeder Szene mit doppeltem Namen ab.
        (if (= (. counts name) :told)
            nil
            (> (or (. counts name) 0) 1)
            (do
              (print (.. "snapshots: " (if keyed "die Kennung " "der Name ") name
                         " kommt in der Szene mehrfach vor; diese Objekte bleiben aus dem Abzug"))
              (tset counts name :told))
            (do
              ;; Nach F6 hat ein eingesammeltes Objekt keine Entity mehr, nur die Marke gone: Die Löschung gehört
              ;; trotzdem in den Abzug, sonst erscheint es beim Laden wieder.
              (when (or node.entity node.gone)
                (if (and node.entity (engine.alive? node.entity))
                    (let [numbers (capture-entity node.entity node scene)
                          it (and movers (movers.mover-of node.entity))]
                      ;; Sind die Felder der Spielkomponenten der einzige Grund, steht nur components im
                      ;; Abzug, ohne die Zahlen: Ort, Drehung und Ablauf folgen dann weiter der Datei.
                      (when numbers
                        (let [components numbers.components]
                          (set numbers.components nil)
                          (if (changed? node numbers settled)
                              (do (set numbers.components components) (tset result.nodes name numbers))
                              components
                              (tset result.nodes name {: components}))))
                      ;; Der Stand eines Movers; seine Entity steht (als beweglicher Körper) schon unter nodes.
                      (when (and it (not (and settled (movers.untouched? it))))
                        (when (not result.movers) (set result.movers {}))
                        (tset result.movers name (movers.capture-mover it true)))
                      ;; Der Stand einer Zeitleiste: Zeit, Lauf, geltende Streifen.
                      (let [timelines (timelines-loaded)
                            captured (and timelines (timelines.capture-timeline node.entity))]
                        (when captured
                          (when (not result.timelines) (set result.timelines {}))
                          (tset result.timelines name captured)))
                      (when (or node.audio node.named)
                        (let [module (. package.loaded :entity_audio)
                              captured (and module module.capture-audio (module.capture-audio node.entity))]
                          (when captured
                            (when (not result.audios) (set result.audios {}))
                            (tset result.audios name captured))))
                      ;; Der Stand eines NPC aus einer Zeile Npc: Weg, Aufgabe, Modell; seine Kapsel steht unter nodes.
                      (let [who (scene-npc npcs node.entity)]
                        (when who
                          (when (not result.npcs) (set result.npcs {}))
                          (tset result.npcs name (npcs.capture-npc who (npc-keys scene))))))
                    (tset result.gone name true)))
              (when (and node.child (types.isa? node.child Scene))
                (tset result.children name (capture-scene node.child settled)))))))
    (capture-vehicles list result counts label)
    (capture-attachments result list counts label)
    result))

(var restore-scene nil)
(set restore-scene (fn [scene data]
  "Legt den Abzug über die frisch aufgestellte Szene. Liefert die Zahl der zurückgesetzten Objekte und die Liste
  der Namen aus dem Abzug, die die Szene nicht mehr kennt (die Datei hat sich seit dem Speichern geändert)."
  (var count 0)
  (let [missing []
        seen {}
        movers (movers-loaded)
        npcs (npcs-loaded)
        ;; Ein Abzug mit ids führt seine Objekte unter ihrer Kennung, einer ohne unter ihrem Namen.
        keyed (and (= (type data) :table) (= (type data.ids) :number) (>= data.ids 1))
        label (if keyed node-label by-name)
        list (if keyed (entries scene) (or scene.nodes []))
        counts (name-counts list label)
        gone (gone-entities list counts label data)]
    (when (= (type data) :table)
      (each [_ node (ipairs list)]
        (let [name (label node)]
          (when (= (. counts name) 1)
            (tset seen name true)
            (when (and node.entity (engine.alive? node.entity))
              (if (and data.gone (. data.gone name))
                  (let [thing (or node.thing (and (not keyed) (. scene.by-name name)))]
                    ;; Über das Thing, wenn es eines gibt: Dann vergisst auch dessen Schicht es.
                    (if (and (= (type thing) :table) thing.entity)
                        ((. (require :things) :despawn) thing)
                        (engine.despawn node.entity)))
                  (let [numbers (and data.nodes (. data.nodes name))
                        captured (and movers (= (type data.movers) :table) (. data.movers name))
                        it (and captured (movers.mover-of node.entity))]
                    (when (and numbers (restore-entity node.entity numbers node scene name gone))
                      (set count (+ count 1)))
                    ;; Erst die Entity, dann der Mover: Sein Fortschritt gehört zu der Lage, die jetzt gilt.
                    (when it (movers.restore-mover it captured))
                    ;; Die Zeitleiste nach der Entity.
                    (let [timelines (timelines-loaded)
                          saved (and timelines (= (type data.timelines) :table) (. data.timelines name))]
                      (when saved (timelines.restore-timeline node.entity saved)))
                    (restore-audio-of node data name)
                    ;; Ein NPC aus einer Zeile Npc nach seiner Kapsel.
                    (let [walker (and (= (type data.npcs) :table) (. data.npcs name) (scene-npc npcs node.entity))]
                      (when walker (npcs.restore-npc walker (. data.npcs name) (npc-things scene npcs gone)))))))
            (when (and node.child (types.isa? node.child Scene) data.children (. data.children name))
              (let [(inner inner-missing) (restore-scene node.child (. data.children name))]
                (set count (+ count inner))
                (each [_ inner-name (ipairs inner-missing)]
                  (table.insert missing (.. name "/" inner-name))))))))
      ;; Nach dem Aufstellen aller Entities ihre Fahrzeuge und Elternbindungen zurückgeben.
      (restore-vehicles list data counts label)
      (restore-attachments data.attachments list counts label)
      (each [_ part (ipairs [:nodes :gone :movers :npcs :vehicles :timelines :audios :attachments])]
        (each [name (pairs (or (. data part) {}))]
          (when (not (. seen name))
            ;; Jeden Namen einmal, auch wenn er unter nodes und unter movers steht.
            (tset seen name true)
            (table.insert missing name)))))
    (table.sort missing)
    (values count missing))))

(local restore-scene-inner restore-scene)
(set restore-scene
     (fn [scene data quiet]
       ;; Ein Ladevorgang sammelt die Meldungen zu Feldern; quiet: still (Gedächtnis einer Kachel beim
       ;; Wiederaufstellen). Innerhalb eines laufenden Vorgangs (Welt, Kinder) zählt dieser mit.
       (let [started (begin-loading quiet)
             (ok count missing) (pcall restore-scene-inner scene data)]
         (finish-loading started)
         (when (not ok) (error count 0))
         (values count missing))))

(fn restore-fields-of [scene data]
  "Erster Durchgang vor ready (instantiate mit saved, Kachel mit Gedächtnis): Felder der Spielkomponenten und
  Klänge. Klänge ohne Stand beginnen wie in der Datei. restore danach legt den gesamten Abzug darüber."
  (let [data (if (= (type data) :table) data {})
        keyed (and (= (type data.ids) :number) (>= data.ids 1))
        label (if keyed node-label by-name)
        list (if keyed (entries scene) (or scene.nodes []))
        counts (name-counts list label)
        gone (gone-entities list counts label data)]
    (each [_ node (ipairs list)]
      (let [name (label node)
            unique (= (. counts name) 1)
            numbers (and unique (= (type data.nodes) :table) (. data.nodes name))]
        (when (and node.entity (engine.alive? node.entity) (not (and gone (. gone node.entity))))
          (when (and (= (type numbers) :table) (= (type numbers.components) :table))
            (restore-components node.entity numbers.components node scene name true gone))
          (restore-audio-of node data (and unique name)))
        (when (and node.child (types.isa? node.child Scene))
          (restore-fields-of node.child (and unique (= (type data.children) :table) (. data.children name))))))))

(fn world? [what]
  (= (. (types.type-of what) :name) :World))

(fn puppet? [what]
  (= (. (types.type-of what) :name) :Puppet))

(var capturing 0)

(fn capture [what options]
  "Der Abzug einer Szene, einer Welt (ihr Gedächtnis samt allem, was gerade steht) oder einer einzelnen Entity
  (Thing oder Kennung)."
  ;; Was beim Speichern nicht mitgeht, einmal je Art und Feld und Speichervorgang; ein capture darin (der Abzug
  ;; eines NPC-Modells) beginnt keinen neuen.
  (when (= capturing 0) (forget-told))
  (set capturing (+ capturing 1))
  (let [(ok result) (pcall (fn []
                             (if (types.isa? what Scene) (with-clock (capture-scene what) options)
                                 (world? what) (with-clock ((. (require :worlds) :capture) what) options)
                                 (capture-entity what))))]
    (set capturing (- capturing 1))
    (when (not ok) (error result 0))
    result))

(fn restore-world [what data]
  "Alle Kacheln einer Welt als ein Ladevorgang: eine Zeile je Art und Feld mit der Zahl der Kacheln."
  (let [started (begin-loading false)
        (ok count missing) (pcall (. (require :worlds) :restore) what data)]
    (finish-loading started)
    (when (not ok) (error count 0))
    (values count missing)))

(fn restore-whole [what data options world]
  (when world ((. (require :worlds) :validate-restore) what data))
  (restore-heads data options)
  (if world (restore-world what data) (restore-scene what data)))

(local shown-missing 10)

(fn tell-missing [scene data count missing]
  "Nennt in einer Zeile, welche Kennungen eines Abzugs die Szene nicht mehr hat (aus der Datei entfernt oder
  umbenannt); ein Abzug nach Namen bleibt still."
  (when (and (= (type data) :table) data.ids (= (type missing) :table) (> (length missing) 0))
    (let [shown (icollect [index name (ipairs missing)] (when (<= index shown-missing) name))]
      (print (.. "Spielstand: die Szene " (tostring scene.path) " hat " (length missing)
                 (if (= (length missing) 1) " Kennung" " Kennungen") " aus dem Abzug nicht mehr (nicht zurückgesetzt): "
                 (table.concat shown ", ")
                 (if (> (length missing) shown-missing) (.. " und " (- (length missing) shown-missing) " weitere") "")))))
  (values count missing))

(fn restore [what data options]
  "Legt den Abzug über eine frisch aufgestellte Szene oder eine frisch geöffnete Welt oder setzt eine einzelne
  Entity darauf zurück."
  (if (types.isa? what Scene) (let [(count missing) (restore-whole what data options false)]
                                (if (= count nil) (values count missing) (tell-missing what data count missing)))
      (world? what) (restore-whole what data options true)
      ;; Eine Puppe räumt vorher ihre Glieder ab und weiß danach, ob sie liegt.
      (puppet? what) ((. (require :puppets) :restore) what data)
      (restore-entity what data)))

{: capture : restore : size : capture-scene : restore-scene : restore-fields-of : capture-clip-state}
