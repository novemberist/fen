;; Abzug: der Zustand von Dingen als Text, in einem Befehl und einem Format. Zum Nachsehen beim Entwickeln, aus der
;; Konsole (F1), der REPL, aus Drehbüchern und ohne Fenster mit --report-at.
;;
;;   (local {: report : find-things : mark : changes : write-report} (require :reports))
;;   (report wache)                 ein Ding: ein Struct (Thing, Npc, Puppet, Mover, Vehicle, Scene, World,
;;                                  Zone, jedes andere Struct) oder die Kennung einer Entity
;;   (report :world)                die Welt in Zahlen, je Art eine Zeile
;;   (report :things)               alle Dinge, die die Skriptschichten kennen; ebenso :npcs :puppets :movers
;;                                  :vehicles :zones :lights :joints :scenes :worlds :ui :state :timers :particles
;;                                  :sound :greenery
;;   (report "walker")              alles, worauf der Text passt: dasselbe wie (report (find-things "walker"))
;;   (report liste)                 jedes Ding einer Liste; ein zweiter Wert begrenzt die Zahl (Vorgabe 40)
;;   (find-things "text")           Liste der Dinge, deren Typ, Name (Feld name oder Name in der Szene) oder
;;                                  Modellpfad den Text enthält (Groß- und Kleinschreibung gleich), nach Kennung
;;                                  geordnet; Entities ohne Struct als Kennung
;;   (mark :a)                      merkt sich unter diesem Namen den Stand aller Entities (entity_snapshot)
;;   (changes :a)                   was sich seitdem geändert hat: neue, entfernte und veränderte Entities, die
;;                                  am weitesten bewegten zuerst, höchstens 20 Zeilen (zweiter Wert: eine andere
;;                                  Grenze), danach „und n weitere“
;;   (write-report text name)       schreibt den Text nach build/reports/<name>.txt, liefert Pfad und Zeilenzahl
;; report, mark und changes liefern den Text und geben nichts aus; Konsole, REPL und --report-at zeigen ihn (lange
;; Abzüge gehen dort in eine Datei, das Terminal nennt Pfad und Zeilenzahl).
;;
;; Format: Zeilen „schlüssel wert …“. Jedes Ding beginnt mit einer Kopfzeile ohne Einrückung (Typ, Name, Kennung,
;; am Ende der Schritt der Spiellogik); was zu ihm gehört, steht darunter um zwei Leerzeichen je Ebene eingerückt.
;; Zahlen haben drei Stellen hinter dem Punkt, Zählungen keine; ja und nein für Wahrheitswerte. Der Text ist für
;; grep, diff und awk gemacht: Dieselbe Lage ergibt Byte für Byte denselben Text. Deshalb steht nichts darin, was
;; von Lauf zu Lauf schwankt (Zeiten, Speicher), und keine Folge kommt aus pairs über Textschlüssel.
;;
;; Eigene Typen eines Spiels: Jedes Struct hat von selbst einen Abzug (seine Felder; unter Thing dazu alles, was
;; die Engine zur Entity weiß). Wer mehr will, ergänzt eine Methode, die den Text liefert:
;;   (import-macros {: method} :types-macros)
;;   (method report [(crate Crate)] (.. (describe crate) "\n  inhalt " crate.weight))
;; describe ist der Abzug, den das Ding ohne eigene Methode hätte.
;;
;; Die Schicht bindet keine andere Skriptschicht ein: Sie liest deren Verzeichnisse (_G.__engine-…) und findet
;; deren Typen beim Namen (types.find-type). So lädt ein Abzug nichts, was das Spiel nicht selbst geladen hat, und
;; kostet nichts, solange ihn niemand ruft. Die Methoden der Typen der Engine entstehen deshalb beim ersten Aufruf,
;; bei dem es den Typ gibt (ensure), und stehen alle hier statt in der Schicht des Typs.
;; Geladen wird die Schicht nur auf Wunsch: Im Entwicklungsmodus stehen report, find-things, mark und changes in
;; Konsole und REPL als globale Namen bereit (scripts/dev_bootstrap.lua) und laden sie beim ersten Aufruf; ein Paket
;; (--release) lädt sie nicht.
;; Wer einer Schicht Felder gibt oder nimmt, führt die Methode hier nach.
(import-macros {: generic : method} :types-macros)
(local engine (require :engine))
(local types (require :types))
(local ffi (require :ffi))
(local c engine.raw)

(generic report [what & rest])

(local capacity (c.engine_entity_capacity))
(local handles (c.engine_entity_handles))
;; So viele Dinge nennt eine Liste einzeln, so viele Zeilen ein changes.
(local list-limit 40)
(local change-limit 20)
;; Unterschiede unter dieser Schwelle gelten nicht: Sie wären im Text mit drei Stellen nicht zu sehen.
(local tolerance 0.0005)

;; --- Bausteine für Text ---

(fn num [value]
  "Eine Zahl mit drei Stellen hinter dem Punkt; nie „-0.000“."
  (if (not= (type value) :number) (tostring value)
      (not= value value) "NaN"
      (= value math.huge) "+unendlich"
      (= value (- math.huge)) "-unendlich"
      (let [text (string.format "%.3f" value)]
        (if (= text "-0.000") "0.000" text))))

(fn whole [value]
  (if (= (type value) :number) (string.format "%d" value) (tostring value)))

(fn yes [flag] (if flag "ja" "nein"))

(fn triple [x y z] (.. (num x) " " (num y) " " (num z)))

(fn struct-type [value]
  "Der Typ eines Structs oder nil für alles andere."
  (let [the-type (types.type-of value)]
    (when (and the-type (not the-type.builtin?)) the-type)))

(fn get [thing key]
  "Das Feld eines Structs oder nil, wenn es das Feld nicht (mehr) gibt: Ein Abzug bricht nicht ab, weil eine
  Schicht ein Feld umbenannt hat."
  (let [the-type (struct-type thing)]
    (when (and the-type the-type.slots (. the-type.slots key))
      (. thing key))))

(fn sorted-keys [map]
  "Die Schlüssel einer Tabelle in fester Folge: Zahlen aufsteigend vor Texten, alles andere nach seinem Text."
  (let [keys []]
    (each [key (pairs map)] (table.insert keys key))
    (table.sort keys (fn [a b]
                       (let [ta (type a)
                             tb (type b)]
                         (if (= ta tb)
                             (if (or (= ta :number) (= ta :string)) (< a b) (< (tostring a) (tostring b)))
                             (= ta :number)))))
    keys))

(fn entity-text [entity]
  (if (not= (type entity) :number) "entity keine"
      (let [place (engine.slot entity)]
        (if place
            (string.format "entity %d (Platz %d, Generation %d)" entity place (math.floor (/ entity capacity)))
            (string.format "entity %d (gibt es nicht mehr)" entity)))))

(fn show [value]
  "Ein Wert in einer Zeile: Zahlen ohne Stellen, wenn sie ganz sind, Structs als Typ mit Kennung."
  (let [kind (type value)
        the-type (struct-type value)]
    (if (= value nil) "nil"
        (= kind :boolean) (yes value)
        (= kind :number) (if (and (= value (math.floor value)) (< (math.abs value) 1e9)) (whole value) (num value))
        (= kind :string) (if (or (value:find "[%s\"]") (= value "")) (string.format "%q" value) value)
        the-type (let [entity (get value :entity)
                       id (get value :id)]
                   (if (= (type entity) :number) (.. the-type.name " entity " (whole entity))
                       (= (type id) :number) (.. the-type.name " " (whole id))
                       the-type.name))
        (= kind :table) (let [count (accumulate [sum 0 _ _ (pairs value)] (+ sum 1))]
                          (.. "{" count (if (= count 1) " Eintrag}" " Einträge}")))
        (= kind :function) "fn"
        kind)))

(fn add-lines [out indent text]
  "Hängt die Zeilen eines Texts eingerückt an."
  (when text
    (each [line (text:gmatch "[^\n]+")]
      (table.insert out (.. indent line)))))

(fn entity-lines [out indent entity]
  "Was die Engine zur Entity weiß (api_report.f90), eingerückt."
  (let [text (and (= (type entity) :number) (engine.entity-report entity))]
    (if text
        (add-lines out indent text)
        (table.insert out (.. indent "entity gibt es nicht mehr")))
    ;; Ein Animationsgraph wählt die Abläufe statt play: Datei, Zustand jeder Maschine, ob er ruht.
    (let [graphs (. package.loaded :animation_graphs)
          saved (and text graphs graphs.capture-animation-graph (graphs.capture-animation-graph entity))]
      (when saved
        (let [paths (icollect [path (pairs saved.machines)] path)]
          (table.sort paths)
          (table.insert out (.. indent "graph " saved.path
                                (table.concat (icollect [_ path (ipairs paths)]
                                                (.. "  " path " " (tostring (. saved.machines path :current)))))
                                (if saved.suspended "  ruht" ""))))))))

(fn place-of [entity]
  "Ort der Entity als drei Zahlen oder nil."
  (let [place (and (= (type entity) :number) (engine.slot entity))]
    (when place
      (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place)))))

(fn place-text [entity]
  (let [(x y z) (place-of entity)]
    (if x (triple x y z) "fort")))

;; --- Verzeichnisse der Schichten (sie überleben F5 und stehen unter festen Namen in _G) ---

(fn registry [name key]
  (let [found (rawget _G name)]
    (if (and found key) (or (. found key) []) (or found []))))

(fn first-component [own]
  "Die erste Komponente eines Eintrags von __engine-components.by-entity: eine einzelne Komponente steht dort
  direkt, ab der zweiten eine Liste."
  (if (not own) nil
      (not= nil (. own :entity)) own
      (. own 1)))

(fn component-each [own callback]
  "Ruft callback mit jeder Komponente eines by-entity-Eintrags auf (Struct direkt oder Liste)."
  (when own
    (if (not= nil (. own :entity)) (callback own)
        (each [_ thing (ipairs own)] (callback thing)))))

(fn sorted-worlds []
  "Geöffnete Welten nach Pfad; bei gleichem Pfad nach Anlegefolge."
  (let [rows []
        found []]
    (each [index world (ipairs (registry :__engine-worlds))]
      (table.insert rows {: world : index :path (or (get world :path) "")}))
    (table.sort rows (fn [a b] (if (= a.path b.path) (< a.index b.index) (< a.path b.path))))
    (each [_ entry (ipairs rows)] (table.insert found entry.world))
    found))

(fn each-state-value [action]
  "Ruft action für jeden Wert in engine.state bis drei Ebenen tief, in fester Folge; so findet der Abzug Welten
  und Oberflächen, die kein Verzeichnis führt."
  (let [seen {}]
    (fn walk [value depth]
      (when (and (= (type value) :table) (not (. seen value)))
        (tset seen value true)
        (if (struct-type value)
            (action value)
            (when (< depth 3)
              (each [_ key (ipairs (sorted-keys value))]
                (walk (. value key) (+ depth 1)))))))
    (walk engine.state 0)))

(fn of-type [value name]
  (let [wanted (types.find-type name)]
    (and wanted (types.isa? value wanted))))

(fn each-scene [action]
  "Alle aufgestellten Szenen samt den geschachtelten und denen der Welten in engine.state."
  (let [seen {}]
    (fn visit [instance]
      (when (and instance (not (. seen instance)))
        (tset seen instance true)
        (action instance)
        (each [_ child (ipairs (or (get instance :children) []))]
          (visit child))))
    (each [_ instance (ipairs (registry :__engine-live-scenes))]
      (visit instance))
    (each [_ world (ipairs (sorted-worlds))]
      (visit (get world :base))
      (let [loaded (or (get world :loaded) {})]
        (each [_ key (ipairs (sorted-keys loaded))]
          (visit (. loaded key)))))))

;; Namen aus Szenen: Kennung der Entity zu ihrem Namen in der Datei. Gilt für einen Aufruf von report.
(var scene-names nil)
;; Wozu eine Entity gehört, die selbst kein Ding ist („body von Guard entity 38“); catalog füllt es.
(var owners {})

(fn name-of [thing entity]
  "Der Name eines Dings: sein Feld name, sonst der Name seiner Entity in einer Szene, sonst nil."
  (let [own (get thing :name)]
    (if (and (= (type own) :string) (not= own "")) own
        (= (type entity) :number)
        (do
          (when (not scene-names)
            (set scene-names {})
            (each-scene (fn [instance]
                          (each [name found (pairs (or (get instance :by-name) {}))]
                            (let [id (if (= (type found) :number) found (get found :entity))]
                              (when (= (type id) :number) (tset scene-names id name)))))))
          (. scene-names entity)))))

(fn catalog []
  "Alle Dinge, die die Skriptschichten kennen, je Entity einmal: Vorrang hat die erste angemeldete Komponente,
  danach die übrigen Schichten. Liefert eine Liste von
  {entity thing}, nach Kennung geordnet, und eine Liste der Dinge ohne Entity (Zonen)."
  (let [by-entity {}
        parts {}
        loose []]
    (fn part [entity owner label]
      (when (and (= (type entity) :number) (not (. parts entity)))
        (tset parts entity (.. label " von " (show owner)))))
    (fn take [thing]
      (let [entity (get thing :entity)]
        (when (and (= (type entity) :number) (engine.slot entity) (not (. by-entity entity)))
          (tset by-entity entity thing))
        ;; Was zu einem Ding gehört, ohne selbst eines zu sein: sichtbares Modell, Glieder, Räder.
        (part (get thing :body) (or (. by-entity entity) thing) "body")
        (each [index limb (ipairs (or (get thing :limbs) []))]
          (when limb (part limb thing (.. "limb " (show (. (get thing :plan) index :name))))))
        (when (of-type thing :Vehicle)
          (each [index wheel (ipairs (or (get thing :wheels) []))]
            (part wheel thing (.. "wheel " index))))))
    (let [components (registry :__engine-components :by-entity)]
      (each [_ entity (ipairs (sorted-keys components))] (take (first-component (. components entity)))))
    (each [_ who (ipairs (registry :__engine-npcs :all))] (take who))
    (each [_ it (ipairs (registry :__engine-movers :all))] (take it))
    (each [_ car (ipairs (registry :__engine-vehicles))] (take car))
    (each [_ doll (ipairs (registry :__engine-puppets :list))] (take doll))
    (each-state-value (fn [value] (when (of-type value :Thing) (take value))))
    (let [zones (registry :__engine-zones :by-id)]
      (each [_ id (ipairs (sorted-keys zones))] (table.insert loose (. zones id))))
    (let [list []]
      (each [_ entity (ipairs (sorted-keys by-entity))]
        (table.insert list {: entity :thing (. by-entity entity)}))
      (values list loose by-entity parts))))

;; --- Abzüge je Art: Jede Funktion hängt ihre Zeilen an out, die Kopfzeile zuerst ---

(fn head [out indent the-type name rest]
  (table.insert out (.. indent the-type (if name (.. " " (show name)) "") (if rest (.. "  " rest) ""))))

(fn fields-line [out indent thing skip]
  "Die eigenen Felder eines Structs in der Reihenfolge seiner Beschreibung."
  (let [the-type (struct-type thing)
        parts []]
    (each [_ field (ipairs (or (and the-type the-type.fields) []))]
      (when (not (and skip (. skip field)))
        (table.insert parts (.. field " " (show (. thing field))))))
    (when (> (length parts) 0)
      (table.insert out (.. indent "fields " (table.concat parts "  "))))))

(local thing-skip {:entity true :name true})

(fn describe-thing [thing out indent]
  (let [entity (get thing :entity)]
    (head out indent (. (struct-type thing) :name) (name-of thing entity) (entity-text entity))
    (entity-lines out (.. indent "  ") entity)
    (fields-line out (.. indent "  ") thing thing-skip)))

(fn describe-struct [thing out indent]
  "Ein Struct ohne Entity: Typ und Felder."
  (head out indent (. (struct-type thing) :name) (name-of thing nil) nil)
  (fields-line out (.. indent "  ") thing thing-skip))

(fn describe-entity [entity out indent]
  (head out indent "entity" (name-of nil entity)
        (.. (entity-text entity) (if (. owners entity) (.. "  " (. owners entity)) "")))
  (entity-lines out (.. indent "  ") entity))

(fn joint-lines [out indent joints]
  (each [_ joint (ipairs (or joints []))]
    (table.insert out (.. indent (or (engine.joint-report joint) (.. "joint " (whole joint) " gibt es nicht mehr"))))))

(fn puppet-lines [doll out indent]
  "Stufe, Glieder und Gelenke einer Gliederpuppe."
  (let [plan (or (get doll :plan) [])
        limbs (or (get doll :limbs) [])
        joints (or (get doll :joints) [])
        standing (accumulate [sum 0 index _ (ipairs plan)] (if (. limbs index) (+ sum 1) sum))]
    (table.insert out (.. indent "puppet stage " (tostring (get doll :stage)) "  Glieder " standing " von " (length plan)
                          "  Gelenke " (length joints) "  Gruppe " (whole (or (get doll :group) 0))
                          "  ruhig " (num (or (get doll :calm) 0)) " s  wach " (num (or (get doll :awake) 0))
                          " s  Alter " (num (or (get doll :age) 0)) " s"
                          (if (get doll :rising) (.. "  steht auf mit Ablauf " (show (get doll :rising))) "")))
    (each [index entry (ipairs plan)]
      (let [limb (. limbs index)
            place (and limb (engine.slot limb))]
        (when place
          (let [speed (math.sqrt (+ (^ (. engine.velocity-x place) 2) (^ (. engine.velocity-y place) 2)
                                    (^ (. engine.velocity-z place) 2)))]
            (table.insert out (.. indent "  limb " (show entry.name) "  entity " (whole limb) "  position "
                                  (place-text limb) "  Tempo " (num speed) "  "
                                  (if (engine.asleep? limb) "schläft" "wach")))))))
    (joint-lines out (.. indent "  ") joints)))

(fn describe-puppet [doll out indent]
  (let [entity (get doll :entity)]
    (head out indent (. (struct-type doll) :name) (name-of doll entity) (entity-text entity))
    (entity-lines out (.. indent "  ") entity)
    (puppet-lines doll out (.. indent "  "))))

(fn door-text [id]
  (if (not id) "keine Tür voraus"
      (.. "Tür " (whole id) " voraus ("
          (if (engine.nav-door-locked? id) "verschlossen" (engine.nav-door-open? id) "offen" "zu") ")")))

(fn npc-lines [who out indent with-body]
  "Vorhaben und Weg eines NPC; mit with-body dazu sein sichtbares Modell und seine Gliederpuppe."
  (let [path (or (get who :path) [])
        count (or (get who :count) 0)
        at (or (get who :at) 1)
        mode (get who :mode)
        (x y z) (place-of (get who :entity))
        goal-x (get who :goal-x)]
    (table.insert out (.. indent "npc mode " (tostring mode) "  stance " (tostring (get who :stance)) "  speed "
                          (num (get who :speed)) " run " (num (get who :run-speed)) "  angekommen "
                          (yes (get who :arrived)) "  Rang " (whole (or (get who :rank) 0))
                          (if goal-x (.. "  Ziel " (num goal-x) " " (show (get who :goal-y)) " " (num (get who :goal-z))) "")
                          ;; Nur, wenn gesetzt (set-pace, face): Sonst bleibt die Zeile, wie sie war.
                          (if (get who :walk-speed) (.. "  rennt (Gehtempo " (num (get who :walk-speed)) ")") "")
                          (if (get who :facing) (.. "  dreht sich nach " (num (get who :facing))) "")
                          ;; Nur, wenn abgegeben: Sonst bleibt die Zeile, wie sie war.
                          (if (= (get who :control) false) "  Steuerung abgegeben" "")))
    (when (= mode :follow)
      (table.insert out (.. indent "npc folgt " (show (get who :target)) " im Abstand " (num (get who :distance)))))
    (when (= mode :wander)
      (table.insert out (.. indent "npc schlendert um " (num (get who :home-x)) " " (num (get who :home-z)) " bis "
                            (num (get who :range)) "  wartet " (num (or (get who :wait) 0)) " s")))
    (if (and (not= mode :idle) (<= at count))
        (do
          ;; Rest des Wegs: vom Ort zum nächsten Wegpunkt und weiter bis zum Ziel.
          (var rest 0)
          (var from-x (or x (. path (+ (* 3 (- at 1)) 1))))
          (var from-z (or z (. path (+ (* 3 (- at 1)) 3))))
          (var door false)
          (let [doors (or (get who :doors) [])]
            (for [index at count]
              (let [base (* 3 (- index 1))
                    px (. path (+ base 1))
                    pz (. path (+ base 3))]
                (set rest (+ rest (math.sqrt (+ (^ (- px from-x) 2) (^ (- pz from-z) 2)))))
                (set from-x px)
                (set from-z pz)
                (when (not door) (set door (. doors index))))))
          (let [base (* 3 (- at 1))]
            (table.insert out (.. indent "path " at " von " count " Punkten  Rest " (num rest) "  nächster "
                                  (triple (. path (+ base 1)) (. path (+ base 2)) (. path (+ base 3))) "  "
                                  (door-text door) "  steckt " (num (or (get who :stuck) 0)) " s"))))
        (table.insert out (.. indent "path keiner")))
    (when (get who :yield-to)
      (table.insert out (.. indent "npc weicht aus vor " (show (get who :yield-to)) " noch "
                            (num (or (get who :yield-time) 0)) " s")))
    (when with-body
      (let [body (get who :body)
            doll (get who :puppet)]
        (if body
            (do
              (table.insert out (.. indent "body " (entity-text body)))
              (entity-lines out (.. indent "  ") body))
            (table.insert out (.. indent "body keins")))
        (if doll
            (puppet-lines doll out indent)
            (table.insert out (.. indent "puppet keine")))))))

(fn describe-npc [who out indent]
  (let [entity (get who :entity)]
    (head out indent (. (struct-type who) :name) (name-of who entity) (entity-text entity))
    (entity-lines out (.. indent "  ") entity)
    (npc-lines who out (.. indent "  ") true)))

(fn describe-mover [it out indent]
  (let [entity (get it :entity)
        deeper (.. indent "  ")
        door (get it :nav-door)]
    (head out indent (. (struct-type it) :name) (name-of it entity) (entity-text entity))
    (entity-lines out deeper entity)
    (table.insert out (.. deeper "mover mode " (tostring (get it :mode)) "  target " (show (get it :target))
                          "  progress " (num (or (get it :progress) 0)) "  wartet " (num (or (get it :wait) 0))
                          " s  hält " (num (or (get it :hold) 0)) " s  verschlossen " (yes (get it :locked))
                          (if (get it :pace) (.. "  Tempo dieser Fahrt " (num (get it :pace))) "")
                          (if (get it :opener) (.. "  offen für " (show (get it :opener))) "")))
    (table.insert out (.. deeper "mover Strecke " (triple (or (get it :dx) 0) (or (get it :dy) 0) (or (get it :dz) 0))
                          "  speed " (num (get it :speed)) "  swing " (num (or (get it :swing) 0)) "  sense "
                          (show (get it :sense)) "  home " (triple (or (get it :home-x) 0) (or (get it :home-y) 0)
                                                                 (or (get it :home-z) 0))
                          "  home-yaw " (num (or (get it :home-yaw) 0))))
    (if door
        (table.insert out (.. deeper "door " (whole door) "  in der Wegfindung "
                              (if (engine.nav-door-locked? door) "verschlossen" (engine.nav-door-open? door) "offen" "zu")
                              "  gemeldet " (yes (get it :passable))))
        (table.insert out (.. deeper "door keine")))))

(fn describe-vehicle [car out indent]
  (let [entity (get car :entity)
        deeper (.. indent "  ")
        wheels (or (get car :wheels) [])]
    (head out indent (. (struct-type car) :name) (name-of car entity) (entity-text entity))
    (entity-lines out deeper entity)
    (table.insert out (.. deeper "vehicle Nummer " (show (get car :id)) "  steering " (num (get car :steering))
                          "  Räder " (length wheels)))
    (each [index wheel (ipairs wheels)]
      (table.insert out (.. deeper "  wheel " index "  entity " (whole wheel) "  position " (place-text wheel))))))

(fn describe-figure [figure out indent]
  (let [entity (get figure :entity)
        deeper (.. indent "  ")
        body (get figure :body)]
    (head out indent (. (struct-type figure) :name) (name-of figure entity) (entity-text entity))
    (entity-lines out deeper entity)
    (table.insert out (.. deeper "figure stance " (tostring (get figure :stance)) "  view " (tostring (get figure :view))
                          "  yaw " (num (or (get figure :yaw) 0)) "  pitch " (num (or (get figure :pitch) 0))
                          "  speed " (num (get figure :speed)) " run " (num (get figure :run-speed)) "  in der Luft "
                          (num (or (get figure :air-time) 0)) " s"))
    ;; Lehnen nur, wenn die Figur sich lehnt oder lehnen soll.
    (when (or (not= (or (get figure :lean) 0) 0) (not= (or (get figure :lean-wish) 0) 0))
      (table.insert out (.. deeper "lean " (num (get figure :lean)) " (gewünscht " (num (get figure :lean-wish))
                            ")  zur Seite " (num (or (get figure :lean-shift) 0)) "  frei "
                            (num (or (get figure :lean-free) 1)) "  Neigung " (num (or (get figure :roll) 0)))))
    ;; Rückkehr nach einem Stoß (kick) und das Auge am Knoten nur, wenn es sie gibt.
    (when (> (or (get figure :kick-left) 0) 0)
      (table.insert out (.. deeper "kick hoch " (num (get figure :kick-up)) "  zur Seite " (num (get figure :kick-side))
                            "  noch " (num (get figure :kick-left)) " s")))
    (when (get figure :eye-node)
      (table.insert out (.. deeper "eye Knoten " (show (get figure :eye-node)) "  gefunden " (yes (get figure :eye-found))
                            "  folgt " (tostring (get figure :eye-follow)) "  Versatz "
                            (triple (or (get figure :eye-right) 0) (or (get figure :eye-up) 0) (or (get figure :eye-ahead) 0))
                            "  Körper sichtbar " (yes (get figure :shown))
                            (if (get figure :eye-lens) (.. "  lens " (num (get figure :eye-lens))) ""))))
    (when (= (type body) :number)
      (table.insert out (.. deeper "body " (entity-text body)))
      (entity-lines out (.. deeper "  ") body))))

(fn describe-zone [zone out indent]
  (let [id (get zone :id)
        deeper (.. indent "  ")]
    (head out indent (. (struct-type zone) :name) (name-of zone nil) (.. "zone " (show id)))
    (table.insert out (.. deeper (or (and (= (type id) :number) (engine.zone-report id)) "zone gibt es nicht mehr")))
    (fields-line out deeper zone {:id true :name true})))

(fn count-by-type [list]
  "Zählt Structs nach Typnamen und liefert „Crate 12, Guard 3“ in fester Folge."
  (let [counts {}]
    (each [_ thing (ipairs list)]
      (let [the-type (struct-type thing)
            name (if the-type the-type.name (type thing))]
        (tset counts name (+ 1 (or (. counts name) 0)))))
    (let [parts []]
      (each [_ name (ipairs (sorted-keys counts))]
        (table.insert parts (.. name " " (. counts name))))
      (if (> (length parts) 0) (table.concat parts ", ") "keine"))))

(fn scene-components [instance]
  "Komponenten dieser Szene aus der gemeinsamen Registratur; nur für den Abzug angelegt."
  (let [result []
        owners (registry :__engine-components :owners)
        components (registry :__engine-components :by-entity)]
    (each [_ entity (ipairs (sorted-keys components))]
      (when (and (= (. owners entity) instance) (engine.slot entity))
        (component-each (. components entity) (fn [thing] (table.insert result thing)))))
    result))

(fn scene-summary [instance]
  (let [entities (or (get instance :entities) [])
        alive (accumulate [sum 0 _ entity (ipairs entities)] (if (engine.slot entity) (+ sum 1) sum))]
    (.. "entities " (length entities) " (lebend " alive ")  things " (length (scene-components instance))
        "  lights " (length (or (get instance :lights) [])) "  children " (length (or (get instance :children) [])))))

(fn describe-scene [instance out indent limit]
  (let [deeper (.. indent "  ")
        things (scene-components instance)
        by-name (or (get instance :by-name) {})
        names (sorted-keys by-name)
        limit (or limit list-limit)]
    (head out indent (. (struct-type instance) :name) (or (get instance :path) "ohne Datei") nil)
    (table.insert out (.. deeper "scene " (scene-summary instance) "  Namen " (length names)))
    (table.insert out (.. deeper "types " (count-by-type things)))
    ;; Was unter einem Namen steht und ein Thing ist, je eine Zeile.
    (var shown 0)
    (var more 0)
    (each [_ name (ipairs names)]
      (let [found (. by-name name)]
        (when (and (struct-type found) (get found :entity))
          (if (< shown limit)
              (do
                (set shown (+ shown 1))
                (table.insert out (.. deeper "thing " (show name) "  " (show found) "  position "
                                      (place-text (get found :entity)))))
              (set more (+ more 1))))))
    (when (> more 0) (table.insert out (.. deeper "thing und " more " weitere")))
    (each [index child (ipairs (or (get instance :children) []))]
      (table.insert out (.. deeper "child " index "  " (show (or (get child :path) "ohne Datei")) "  "
                            (scene-summary child))))))

(fn world-lines [world out indent]
  "Stand einer Welt in Kacheln in drei Zeilen."
  (let [cells (or (get world :cells) {})
        loaded (or (get world :loaded) {})
        queue (or (get world :queue) [])
        memory (or (get world :memory) {})
        total (accumulate [sum 0 _ _ (pairs cells)] (+ sum 1))
        remembered (accumulate [sum 0 _ _ (pairs memory)] (+ sum 1))
        next-cell (. queue (length queue))]
    (table.insert out (.. indent "world Kachel " (num (get world :cell)) "  Radius " (show (get world :radius))
                          "  je Schritt " (show (get world :per-step)) "  um Kachel "
                          (if (get world :at-x) (.. (whole (get world :at-x)) ":" (whole (get world :at-z))) "keine")))
    (table.insert out (.. indent "world Kacheln " (whole (or (get world :loaded-count) 0)) " von " total " stehen"
                          "  Warteschlange " (length queue) (if next-cell (.. " (nächste " next-cell.key ")") "")
                          "  gewartet " (show (get world :waited)) "  Gedächtnis " remembered "  Bereich "
                          (yes (get world :area))))
    (let [base (get world :base)]
      (table.insert out (.. indent "world base " (if base (scene-summary base) "keine"))))))

(fn describe-world [world out indent limit]
  (let [deeper (.. indent "  ")
        loaded (or (get world :loaded) {})
        cells (or (get world :cells) {})
        keys (sorted-keys cells)
        waiting {}]
    (each [_ entry (ipairs (or (get world :queue) []))] (tset waiting entry.key true))
    (head out indent (. (struct-type world) :name) (or (get world :path) "ohne Datei") nil)
    (world-lines world out deeper)
    ;; Alle Portionen, auch außerhalb des Aufstellrings; keine Abfrage des Hintergrundthreads.
    (each [_ key (ipairs keys)]
      (let [cell (. cells key)]
        (var models 0)
        (var resident 0)
        (each [_ node (ipairs cell.nodes)]
          (let [model (or node.properties.model node.model)]
            (when model
              (set models (+ models 1))
              (when (engine.report-model-loaded? model) (set resident (+ resident 1))))))
        (table.insert out (.. deeper "cell " key
                              (if (. loaded key) (.. "  " (scene-summary (. loaded key))) "")
                              "  aufgestellt " (yes (. loaded key))
                              "  geladen " resident " von " models " Modellen"
                              "  angefordert " (yes cell.requested) "  wartend " (yes (. waiting key))))))))

;; --- Wahl der Beschreibung nach Typ ---

;; Typen der Engine beim Namen und ihre Beschreibung, das Speziellere nach dem Allgemeinen. Fehlt der Typ (seine
;; Schicht ist nicht geladen), entsteht die Methode, sobald es ihn gibt.
(local kinds [[:Thing describe-thing] [:Npc describe-npc] [:Puppet describe-puppet]
              [:Mover describe-mover] [:Vehicle describe-vehicle] [:Figure describe-figure] [:Zone describe-zone]
              [:Scene describe-scene] [:World describe-world]])

(fn step-text [] (.. "  Schritt " (whole (engine.step-number))))

(fn render [describer what extra]
  "Der Abzug eines Dings als Text: seine Zeilen, die Kopfzeile mit dem Schritt."
  (let [out []
        outermost (= scene-names nil)]
    (describer what out "" extra)
    ;; Das angemeldete Struct nennt seine Felder; der zweite Eintrag derselben Entity bleibt sichtbar.
    (let [entity (get what :entity)
          own (and entity (registry :__engine-components :by-entity))
          first (and own (first-component (. own entity)))]
      (when (and first (= what first) (not (of-type what :Npc)))
        (each [_ who (ipairs (registry :__engine-npcs :all))]
          (when (= (get who :entity) entity) (npc-lines who out "  " true)))))
    (when outermost (set scene-names nil))
    (when (. out 1) (tset out 1 (.. (. out 1) (step-text))))
    (table.concat out "\n")))

(local installed {})

(fn ensure []
  "Legt die Methoden für die Typen an, die es inzwischen gibt; wahr, wenn eine dazukam."
  (var added false)
  (each [_ [name describer] (ipairs kinds)]
    (when (not (. installed name))
      (let [the-type (types.find-type name)]
        (when the-type
          (tset installed name true)
          (set added true)
          (types.method report [the-type] (fn [what extra] (render describer what extra)))))))
  added)

(fn describe [what]
  "Der Abzug, den ein Ding ohne eigene Methode hat: für Methoden eines Spiels, die ihn ergänzen."
  (ensure)
  (var chosen nil)
  (each [_ [name describer] (ipairs kinds)]
    (when (of-type what name) (set chosen describer)))
  (render (or chosen (if (struct-type what) describe-struct (fn [value out] (table.insert out (show value))))) what))

;; Alles, wofür es keine speziellere Methode gibt: Structs ohne Abzug von hier und Typen, deren Schicht erst nach
;; dieser geladen wurde (dann entsteht die Methode jetzt, und die Wahl beginnt neu).
(method report [what extra]
  (if (ensure)
      (report what extra)
      (render (if (struct-type what) describe-struct (fn [value out] (table.insert out (show value)))) what)))

(method report [(nothing types.Nil)] (.. "nichts (nil)" (step-text)))

(method report [(entity types.Number)]
  (let [(_ _ _ parts) (catalog)]
    (set owners parts)
    (render describe-entity entity)))

(fn report-list [list limit title]
  "Die Abzüge einer Liste hintereinander, höchstens limit; eine Zeile nennt den Rest."
  (let [limit (or limit list-limit)
        parts []]
    (set scene-names nil)
    (name-of nil 0)
    (each [index item (ipairs list)]
      (when (<= index limit)
        (table.insert parts (report item))))
    (set scene-names nil)
    (when (> (length list) limit)
      (table.insert parts (.. "und " (- (length list) limit) " weitere")))
    (when (= (length list) 0)
      (table.insert parts (.. (or title "nichts") ": nichts" (step-text))))
    (table.concat parts "\n")))

(method report [(list types.Table) limit]
  (if (ensure)
      (report list limit)
      (report-list list limit)))

;; --- Suchen ---

(fn find-things [text]
  "Die Dinge, deren Typ, Name oder Modellpfad den Text enthält; ohne Text alle, die ein Struct haben."
  (let [(known loose by-entity) (catalog)
        wanted (string.lower (or text ""))
        found []]
    (fn fits? [thing entity]
      (let [the-type (struct-type thing)]
        (or (= wanted "")
            (and the-type (string.find (string.lower the-type.name) wanted 1 true))
            (let [name (name-of thing entity)]
              (and name (string.find (string.lower name) wanted 1 true)))
            (let [model (and entity (engine.entity-model entity))]
              (and model (string.find (string.lower model) wanted 1 true))))))
    (set scene-names nil)
    (if (= wanted "")
        (each [_ entry (ipairs known)] (table.insert found entry.thing))
        ;; Alle lebenden Entities, in der Folge ihrer Plätze: Was ein Struct hat, als Struct.
        (for [place 0 (- capacity 1)]
          (let [entity (. handles place)]
            (when (>= entity 0)
              (let [thing (. by-entity entity)]
                (when (fits? thing entity)
                  (table.insert found (or thing entity))))))))
    (each [_ zone (ipairs loose)]
      (when (fits? zone nil) (table.insert found zone)))
    (set scene-names nil)
    found))

;; --- Die Welt in Zahlen ---

(fn tally [list key]
  "Zählt die Werte eines Felds über eine Liste: „go 2, idle 1“."
  (let [counts {}]
    (each [_ item (ipairs list)]
      (let [value (key item)
            name (if (struct-type value) (. (struct-type value) :name) (tostring value))]
        (tset counts name (+ 1 (or (. counts name) 0)))))
    (let [parts []]
      (each [_ name (ipairs (sorted-keys counts))]
        (table.insert parts (.. name " " (. counts name))))
      (if (> (length parts) 0) (.. " (" (table.concat parts ", ") ")") ""))))

(fn report-world []
  (let [out [(.. "world" (step-text))]
        (known loose) (catalog)
        things (icollect [_ entry (ipairs known)] entry.thing)
        npcs (registry :__engine-npcs :all)
        puppets (registry :__engine-puppets :list)
        movers (registry :__engine-movers :all)
        vehicles (registry :__engine-vehicles)
        scenes (registry :__engine-live-scenes)
        worlds (sorted-worlds)
        (ex ey ez) (engine.camera-position)
        (tx ty tz) (engine.camera-target)]
    (add-lines out "  " (engine.world-report))
    ;; Die Neigung nur, wenn die Kamera geneigt ist: Abzüge ohne sie bleiben, wie sie waren.
    (table.insert out (.. "  camera position " (triple ex ey ez) "  target " (triple tx ty tz)
                          (if (= (engine.camera-roll) 0) "" (.. "  roll " (num (engine.camera-roll))))))
    (table.insert out (.. "  time Faktor " (num (engine.time-scale)) "  Pause der Entwicklung "
                          (yes (engine.time-paused?))))
    (table.insert out (.. "  things " (length things) "  nach Typ: " (count-by-type things)))
    (table.insert out (.. "  npcs " (length npcs) (tally npcs (fn [who] (get who :mode)))))
    (table.insert out (.. "  puppets " (length puppets) (tally puppets (fn [doll] (get doll :stage)))))
    (table.insert out (.. "  movers " (length movers)
                          (tally movers (fn [it] (if (get it :locked) "verschlossen"
                                                     (> (or (get it :progress) 0) 0.5) "offen"
                                                     "zu")))))
    (table.insert out (.. "  vehicles " (length vehicles) "  zones der Skripte " (length loose)))
    (table.insert out (.. "  scenes " (length scenes)))
    (each [index instance (ipairs scenes)]
      (when (<= index 8)
        (table.insert out (.. "    scene " (show (or (get instance :path) "ohne Datei")) "  " (scene-summary instance)))))
    (table.insert out (.. "  worlds " (length worlds)))
    (each [index world (ipairs worlds)]
      (when (<= index 4)
        (table.insert out (.. "    World " (show (or (get world :path) "ohne Datei"))))
        (world-lines world out "      ")))
    (table.concat out "\n")))

(fn numbered-report [title reader last]
  "Alles mit Nummer in der Engine (Lichter, Zonen, Gelenke, Fahrzeuge): je eines eine Zeile."
  (let [out []]
    (for [id 0 last]
      (let [line (reader id)]
        (when line (table.insert out (.. "  " line)))))
    (let [count (length out)]
      (while (> (length out) list-limit) (table.remove out))
      (when (> count list-limit) (table.insert out (.. "  und " (- count list-limit) " weitere")))
      (table.insert out 1 (.. title " " count (step-text)))
      (table.concat out "\n"))))

(fn report-state []
  "Was in engine.state steht, je Eintrag eine Zeile."
  (let [out [(.. "state" (step-text))]]
    (each [_ key (ipairs (sorted-keys engine.state))]
      (table.insert out (.. "  " (tostring key) " " (show (. engine.state key)))))
    (table.concat out "\n")))

(fn report-timers []
  "Zeitgeber (timers.fnl): je wartendem eine Zeile in der Reihenfolge des Anlegens, in der sie auch laufen."
  (let [shared (registry :__engine-timers)
        list (or shared.list [])
        clock (or shared.clock 0)
        timers (. package.loaded :timers)
        saved {}
        out []]
    (fn title [what] (if (= (type what) :string) what "fn"))
    ;; Keine zweite Datenprüfung: dieselbe Auswahl wie der Spielstand, ohne die Schicht neu zu laden.
    (when timers
      (each [_ entry (ipairs (. (timers.capture-timers) :timers))]
        (tset saved entry.id true)))
    (var lost 0)
    (var bad 0)
    (each [_ timer (ipairs list)]
      (when (= (get timer :state) :waiting)
        (let [kind (get timer :kind)
              at (get timer :at)
              run (get timer :run)
              check (get timer :check)
              late (get timer :late)
              data (get timer :data)
              ;; Im Spielstand steht nur, was beim Namen genannt ist.
              bare (or (not= (type run) :string) (= (type check) :function) (= (type late) :function))
              bad-data (and timers (not bare) (not (. saved (get timer :id))))]
          (when bare (set lost (+ lost 1)))
          (when bad-data (set bad (+ bad 1)))
          (table.insert out (.. "  timer " (whole (or (get timer :id) 0)) "  " (tostring kind)
                                (if (= kind :every) (.. " " (num (get timer :period))) "")
                                (if (= kind :when)
                                    (.. "  Bedingung " (title check)
                                        (if at
                                            (.. "  Frist in " (num (- at clock)) " s, dann "
                                                (if (= late :drop) "verfällt er" (or (= late nil) (= late :run)) "läuft er trotzdem"
                                                    (.. "läuft " (title late))))
                                            "  ohne Frist"))
                                    (.. "  fällig in " (num (- at clock)) " s"))
                                "  läuft " (title run)
                                (if (= data nil) "" (.. "  Daten " (show data)))
                                (if bare "  nicht im Spielstand (Funktion)"
                                    bad-data "  nicht im Spielstand (Daten)" ""))))))
    (table.insert out 1 (.. "timers " (length out) "  Uhr " (num clock) "  ohne Namen " lost
                            (if (> bad 0) (.. "  ungültige Daten " bad) "")
                            "  Aufgaben " (table.concat (sorted-keys (or shared.tasks {})) " ") (step-text)))
    (table.concat out "\n")))

(fn native-report [title reader]
  (.. title (step-text) "\n" (reader)))

(local named
  {:particles (fn [] (native-report "particles" engine.particles-report))
   :sound (fn [] (native-report "sound" engine.sound-report))
   :greenery (fn [] (native-report "greenery" engine.greenery-report))
   :physics engine.physics-report
   :guards engine.guard-report
   :world report-world
   :timers report-timers
   :things (fn [limit] (report-list (find-things "") limit "things"))
   :npcs (fn [limit] (report-list (registry :__engine-npcs :all) limit "npcs"))
   :puppets (fn [limit] (report-list (registry :__engine-puppets :list) limit "puppets"))
   :movers (fn [limit] (report-list (registry :__engine-movers :all) limit "movers"))
   :vehicles (fn [limit] (report-list (registry :__engine-vehicles) limit "vehicles"))
   :scenes (fn [limit] (report-list (registry :__engine-live-scenes) limit "scenes"))
   :worlds (fn [limit]
             (let [worlds (sorted-worlds)]
               (.. "worlds " (length worlds) (step-text)
                   (if (> (length worlds) 0) (.. "\n" (report-list worlds limit "worlds")) ""))))
   :ui engine.ui-report
   :zones (fn [] (numbered-report "zones" engine.zone-report 1023))
   :lights (fn [] (numbered-report "lights" engine.light-report 1023))
   :joints (fn [] (numbered-report "joints" engine.joint-report 4095))
   :state report-state})

(method report [(name types.String) limit]
  (ensure)
  (let [known (. named name)]
    (if known
        (known limit)
        (report-list (find-things name) limit (.. "find-things " (show name))))))

;; --- Merken und Vergleichen ---

(local marks (or (rawget _G :__engine-report-marks)
                 (let [fresh {}]
                   (rawset _G :__engine-report-marks fresh)
                   fresh)))

(local snapshot-size (c.engine_snapshot_size))
(local snapshot (c.engine_entity_snapshot -1))

(fn mark [name]
  "Merkt sich den Stand aller Entities unter diesem Namen (Vorgabe :a) und liefert eine Zeile dazu."
  (let [name (tostring (or name :a))
        entities []]
    (for [place 0 (- capacity 1)]
      (let [entity (. handles place)]
        (when (>= entity 0) (table.insert entities entity))))
    (let [count (length entities)
          numbers (ffi.new "float[?]" (math.max 1 (* count snapshot-size)))
          index {}]
      (each [position entity (ipairs entities)]
        (c.engine_entity_snapshot entity)
        (ffi.copy (+ numbers (* (- position 1) snapshot-size)) snapshot (* 4 snapshot-size))
        (tset index entity (- position 1)))
      (tset marks name {: entities : numbers : index :step (engine.step-number)})
      (.. "mark " name "  " count " Entities gemerkt" (step-text)))))

;; Stellen im Abzug einer Entity (ab 0; src/engine/api_snapshot.f90 zählt ab 1).
(fn differs? [old new first last]
  (var found false)
  (for [at first last]
    (when (> (math.abs (- (. old at) (. new at))) tolerance) (set found true)))
  found)

(fn change-line [entity old new by-entity]
  "Eine Zeile mit allem, was sich an der Entity geändert hat, und der Weg, den sie zurückgelegt hat; nil, wenn
  nichts. Zeiten innerhalb eines Ablaufs zählen nicht: Sonst stünde jede Figur darin, die atmet."
  (let [parts []
        thing (. by-entity entity)
        moved (math.sqrt (+ (^ (- (. new 1) (. old 1)) 2) (^ (- (. new 2) (. old 2)) 2) (^ (- (. new 3) (. old 3)) 2)))]
    (when (differs? old new 1 3)
      (table.insert parts (.. "position " (triple (. old 1) (. old 2) (. old 3)) " -> "
                              (triple (. new 1) (. new 2) (. new 3)) " (Weg " (num moved) ")")))
    (when (differs? old new 4 6)
      (table.insert parts (.. "rotation " (triple (. old 4) (. old 5) (. old 6)) " -> "
                              (triple (. new 4) (. new 5) (. new 6)))))
    (when (differs? old new 7 10)
      (table.insert parts (.. "scale " (num (. old 7)) " -> " (num (. new 7)) " stretch "
                              (triple (. new 8) (. new 9) (. new 10)))))
    (when (differs? old new 11 11)
      (table.insert parts (.. "sichtbar " (yes (> (. old 11) 0.5)) " -> " (yes (> (. new 11) 0.5)))))
    (when (differs? old new 12 12)
      (table.insert parts (.. "body Art " (whole (. old 12)) " -> " (whole (. new 12)))))
    (when (differs? old new 13 15)
      (table.insert parts (.. "velocity " (triple (. old 13) (. old 14) (. old 15)) " -> "
                              (triple (. new 13) (. new 14) (. new 15)))))
    (when (differs? old new 16 19) (table.insert parts "Lage gedreht"))
    (when (differs? old new 20 22)
      (table.insert parts (.. "angular -> " (triple (. new 20) (. new 21) (. new 22)))))
    (when (differs? old new 23 23)
      (table.insert parts (.. "Kehrwert der Masse " (num (. old 23)) " -> " (num (. new 23)))))
    (when (differs? old new 24 24)
      (table.insert parts (.. "Untergrund " (whole (. old 24)) " -> " (whole (. new 24)))))
    (when (or (differs? old new 25 25) (differs? old new 27 28))
      (table.insert parts (.. "animation " (whole (. old 25)) " -> " (whole (. new 25)) " Tempo " (num (. new 27)))))
    (when (or (differs? old new 29 30) (differs? old new 32 33))
      (table.insert parts (.. "layer " (whole (. old 30)) " -> " (whole (. new 30)) " Anteil " (num (. new 32)))))
    (when (differs? old new 35 35)
      (table.insert parts (.. "Pose gehalten " (whole (. old 35)) " -> " (whole (. new 35)) " Knoten")))
    (when (> (length parts) 0)
      (values (.. "  changed " (if thing (show thing) (.. "entity " (whole entity)))
                  (if (and (not thing) (. owners entity)) (.. " (" (. owners entity) ")") "")
                  (let [name (name-of thing entity)] (if name (.. " " (show name)) ""))
                  "  " (table.concat parts "  "))
              moved))))

(fn changes [name limit]
  "Was sich seit (mark name) an den Entities geändert hat, als Text."
  (let [name (tostring (or name :a))
        kept (. marks name)
        limit (or limit change-limit)]
    (if (not kept)
        (.. "changes " name ": kein Stand gemerkt; erst (mark :" name ")" (step-text))
        (let [(_ _ by-entity parts) (catalog)
              fresh []
              gone []
              changed []
              now {}]
          (var same 0)
          (set owners parts)
          (set scene-names nil)
          (for [place 0 (- capacity 1)]
            (let [entity (. handles place)]
              (when (>= entity 0)
                (tset now entity true)
                (let [position (. kept.index entity)]
                  (if (not position)
                      (table.insert fresh entity)
                      (do
                        (c.engine_entity_snapshot entity)
                        (let [(line moved) (change-line entity (+ kept.numbers (* position snapshot-size)) snapshot
                                                        by-entity)]
                          (if line
                              (table.insert changed {: line : moved : entity})
                              (set same (+ same 1))))))))))
          (each [_ entity (ipairs kept.entities)]
            (when (not (. now entity)) (table.insert gone entity)))
          ;; Das am weitesten Bewegte zuerst; bei gleichem Weg nach Kennung.
          (table.sort changed (fn [a b] (if (not= a.moved b.moved) (> a.moved b.moved) (< a.entity b.entity))))
          (let [out []
                step (engine.step-number)]
            (each [_ entity (ipairs fresh)]
              (let [thing (. by-entity entity)]
                (table.insert out (.. "  new " (if thing (show thing) (.. "entity " (whole entity)))
                                      (let [found (name-of thing entity)] (if found (.. " " (show found)) ""))
                                      (if (and (not thing) (. parts entity)) (.. " (" (. parts entity) ")") "")
                                      "  model " (tostring (engine.entity-model entity)) "  position "
                                      (place-text entity)))))
            (each [_ entity (ipairs gone)]
              (let [old (+ kept.numbers (* (. kept.index entity) snapshot-size))]
                (table.insert out (.. "  gone entity " (whole entity) "  zuletzt bei "
                                      (triple (. old 1) (. old 2) (. old 3))))))
            (each [_ entry (ipairs changed)]
              (table.insert out entry.line))
            (let [total (length out)]
              (while (> (length out) limit) (table.remove out))
              (when (> total limit) (table.insert out (.. "  und " (- total limit) " weitere")))
              (table.insert out 1 (.. "changes " name "  gegen Schritt " kept.step " (" (- step kept.step)
                                      " Schritte)  geändert " (length changed) "  neu " (length fresh) "  weg "
                                      (length gone) "  gleich " same (step-text))))
            (set scene-names nil)
            (table.concat out "\n"))))))

;; --- In eine Datei ---

(fn write-report [text name]
  "Schreibt den Text nach build/reports/<name>.txt (unter der Schreibwurzel) und liefert Pfad und Zeilenzahl;
  nil und eine Meldung, wenn der Name nicht taugt oder sich die Datei nicht schreiben lässt. Der Name besteht aus
  Buchstaben, Ziffern und . _ - /, ohne „..“."
  (let [name (tostring name)
        ;; Unter der Schreibwurzel (engine_paths aus src/script/scripting.f90).
        directory (.. (or (?. package.loaded :engine_paths :root) "build/") "reports")]
    (if (or (name:find "[^%w%._%-/]") (name:find ".." 1 true) (= name "") (= (name:sub 1 1) "/"))
        (values nil (.. "write-report: Der Name „" name "“ taugt nicht (Buchstaben, Ziffern und . _ - /)"))
        (directory:find "'" 1 true)
        (values nil "write-report: Die Schreibwurzel enthält ein Anführungszeichen")
        (let [path (.. directory "/" name ".txt")
              folder (path:match "^(.*)/[^/]*$")]
          (var file (io.open path :w))
          (when (not file)
            (os.execute (.. "mkdir -p '" folder "'"))
            (set file (io.open path :w)))
          (if (not file)
              (values nil (.. "write-report: " path " lässt sich nicht schreiben"))
              ;; Schreiben und Schließen prüfen: Über eine volle Platte oder die Grenze der Dateigröße meldet LuaJIT den
              ;; Fehler dort; ein halber Abzug wird entfernt statt als geschrieben genannt.
              (let [text (tostring text)
                    (_ breaks) (text:gsub "\n" "\n")
                    written (file:write text "\n")
                    closed (file:close)]
                (if (and written closed)
                    (values path (+ breaks 1))
                    (do (os.remove path)
                        (values nil (.. "write-report: " path " unvollständig geschrieben (Platte voll?)"))))))))))

{: report : describe : find-things : mark : changes : write-report : num}
