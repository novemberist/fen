;; Laufende Welt für den Editor: Der Szenenbaum des Editors zeigt beim Spielen auf Wunsch
;; die Entities des laufenden Spiels („Szene | Laufend“, wie Godot „Lokal | Remote“). Das Spiel antwortet über seinen
;; Befehlskanal mit der Kurzform tree (scripts/dev_bootstrap.lua); dieses Modul baut die Antwort. Nur lesend: Es ändert
;; nichts am Spiel und bindet nur engine und types ein, die jedes Spiel geladen hat; die Skriptschichten (Szenen,
;; Spielkomponenten) liest es wie reports.fnl über ihre Verzeichnisse unter _G, ohne sie zu laden.
;;
;;   (local running (require :running_tree))
;;   (running.answer "")          ; Liste aller lebenden Entities
;;   (running.answer "7 1234")    ; „same“, wenn sich die Liste seit Fassung 7 nicht geändert hat, dazu die Werte von 1234
;;
;; Antwort (Text, eine Zeile je Eintrag, Felder mit Tabulator getrennt):
;;   tree <fassung> <zahl> [same]          Kopf; mit same folgt keine Liste (der Fragende kennt diese Fassung)
;;   tree <fassung> <zahl> diff <von>      Kopf: nur die Unterschiede seit der Fassung von, die der Fragende kennt
;;   <kennung> <eltern> <name> <komponenten> <folge>   je Eintrag in der Folge der Plätze; eltern -1 ohne Anhängen,
;;                                         name leer ohne Namen, Komponenten mit Leerzeichen getrennt, folge der Platz
;;                                         (Ordnung unter Geschwistern); danach die Knoten der Szenen ohne Entity
;;                                         (Licht oder Marke ohne Modell) mit Kennungen ab 2^30
;;   +<zeile> / -<kennung>                 in einem diff: neue oder geänderte Zeile, entfernter Eintrag
;;   entity <kennung> [gone]               Werte der gewählten Entity, danach je Komponente
;;   c <komponente>                        und je Feld
;;   f <feld> <wert>
;; Die Fassung zählt hoch, sobald sich Liste, Namen, Eltern oder Komponenten ändern; Lage und Werte gehören nicht dazu
;; (sie stehen nur bei der gewählten Entity). So fragt der Editor im Takt, ohne bei Stillstand die ganze Liste zu
;; übertragen; nach einer Änderung bekommt er nur die geänderten Zeilen. Vertrag:
;; `docs/intern/editor-spielen.md`.
(local engine (require :engine))
(local types (require :types))
(local c engine.raw)

(local capacity (c.engine_entity_capacity))
(local handles (c.engine_entity_handles))
(local DEGREES (/ 180 math.pi))

;; Fassung, letzter Text und Prüfsumme der Liste. Sie liegen unter _G und überleben F5 im Spiel: Die Fassung zählt nie
;; von vorn, eine Nummer gehört so immer zu genau einem Text (sonst könnte dieselbe Nummer mit anderem Inhalt
;; fälschlich „same“ ergeben). Die Prüfsumme entscheidet nur, ob die Liste neu gebaut wird; ob die Fassung wächst,
;; entscheidet der Vergleich des Texts. Ein neuer Prozess beginnt bei 0; der Editor vergisst seine Fassung mit dem Ende
;; des Spiels.
;; Map (Kennung → Zeile) und order (Kennungen in Folge) der gültigen Fassung, history die letzten HISTORY Fassungen
;; für Unterschiede, mark die Marke des Prozesses, key-ids die Kennungen der Knoten ohne Entity je Exemplar und
;; Schlüssel, node-of Kennung → Knoten, shape die Knotenlisten der Exemplare, bare-lights deren Lichter.
(local state (or (rawget _G :__engine-running-tree) {:version 0 :text nil :count 0 :sum []}))
(fn process-mark []
  "Marke dieses Prozesses (Nummer des Prozesses und Startzeit): Der Editor erkennt an ihr ein neu gestartetes Spiel,
  dessen Fassungen wieder bei 0 beginnen (Neustart im selben Bild)."
  (let [ffi (require :ffi)]
    (pcall ffi.cdef "int getpid(void);")
    (let [(ok pid) (pcall (fn [] (ffi.C.getpid)))]
      (.. "p" (if ok (tostring pid) "0") "." (os.time)))))
(when (not state.mark)
  (set state.history [])
  (set state.mark (process-mark))
  (set state.instance-ids (setmetatable {} {:__mode :k}))
  (set state.next-instance 0)
  (set state.key-ids {})
  (set state.node-of {})
  (set state.next-node 0)
  (set state.shape [])
  (set state.bare-lights []))
;; Kennungen der Knoten ohne Entity beginnen hier (Kennungen der Entities liegen darunter, Platz und Generation in 30
;; Bit); so bleibt jede Kennung eine ganze Zahl, die die Kurzform als gewählte annimmt.
(local NODE-BASE 1073741824)
;; So viele Fassungen merkt sich das Kind für Unterschiede; wer eine ältere kennt, bekommt die ganze Liste.
(local HISTORY 4)
;; Feldtexte und Tabellen im Inspektor: so viele Zeichen und Einträge höchstens.
(local TEXT-LIMIT 80)
(local ITEM-LIMIT 3)
(rawset _G :__engine-running-tree state)

(fn registry [name key]
  (let [found (rawget _G name)]
    (if (and found key) (or (. found key) {}) (or found {}))))

(fn struct-type [value]
  (let [the-type (types.type-of value)]
    (when (and the-type (not the-type.builtin?)) the-type)))

(fn each-component [own callback]
  "Jede Spielkomponente eines Eintrags von __engine-components.by-entity (Struct direkt oder Liste)."
  (when own
    (if (not= nil (rawget own :entity)) (callback own)
        (struct-type own) (callback own)
        (each [_ thing (ipairs own)] (callback thing)))))

(fn each-scene [action]
  "Alle aufgestellten Szenen samt geschachtelten (wie reports.fnl)."
  (let [seen {}]
    (fn visit [instance]
      (when (and instance (not (. seen instance)))
        (tset seen instance true)
        (action instance)
        (each [_ child (ipairs (or (and (struct-type instance) instance.children) []))]
          (visit child))))
    (each [_ instance (ipairs (registry :__engine-live-scenes))]
      (visit instance))))

(fn clean [text]
  "Ein Feld der Antwort: ohne Tabulator und Zeilenumbruch."
  (pick-values 1 (string.gsub (tostring text) "[\t\r\n]" " ")))

(fn light-owners []
  "Die Entities, denen ein Punktlicht gehört (Szene oder Skript), als Menge: ein Aufruf für alle (6d; engine.light-of
  je Entity sucht jedes Mal alle Lichter ab und kostete bei 10.000 Entities 22 ms)."
  (let [found {}]
    (each [word (string.gmatch (engine.light-owners) "%d+")]
      (tset found (tonumber word) true))
    found))

(fn game-components [entity]
  "Die Spielkomponenten einer Entity in Anlegefolge (Structs)."
  (let [list []]
    (each-component (. (registry :__engine-components :by-entity) entity) (fn [thing] (table.insert list thing)))
    list))

(fn has-body? [entity]
  (let [(x y z) (engine.body-half entity)]
    (or (not= x 0) (not= y 0) (not= z 0))))

(fn has-light? [entity]
  (let [light (engine.light-of entity)]
    (and light (>= light 0))))

(fn component-names [entity lit]
  "Die Komponenten einer lebenden Entity, wie sie die Szenendatei nennen würde (ohne transform, die jede hat). Ein
  Licht aus der Liste der Lichter (lit, light-owners: auch eines, das das Skript an die Entity hängt)."
  (let [list []]
    (when (engine.entity-model entity) (table.insert list "model"))
    (when (has-body? entity) (table.insert list "body"))
    (when (. lit entity) (table.insert list "light"))
    (each [_ thing (ipairs (game-components entity))]
      (let [the-type (struct-type thing)]
        (when the-type (table.insert list the-type.name))))
    list))

(fn parents []
  "Kind → Eltern (Kennungen) aus der Liste der Anhängungen der Engine."
  (let [found {}]
    (each [child parent (string.gmatch (engine.attached-pairs) "(%-?%d+) (%-?%d+)")]
      (tset found (tonumber child) (tonumber parent)))
    found))

(local MODULUS 2147483647)

(fn instance-number [instance]
  "Nummer eines aufgestellten Exemplars (fest je Exemplar, schwache Schlüssel)."
  (or (. state.instance-ids instance)
      (do (set state.next-instance (+ state.next-instance 1))
          (tset state.instance-ids instance state.next-instance)
          state.next-instance)))

(fn node-entity [instance node]
  "Die Entity eines Knotens (auch ein Level über by-name), sonst nil."
  (if (= (type node.entity) :number) node.entity
      (let [named (and node.name instance.by-name (. instance.by-name node.name))]
        (when (= (type named) :number) named))))

;; Was nur Fläche oder Auslöser ist (wie scenes.set-up-node), steht im Baum nur als Vorfahre gezeigter Einträge.
(local AREA-KEYS [:probes :scatter :decal :water :terrain :ladder :zone :scene])

(fn bare-kind [instance node]
  "Art eines Knotens ohne Entity: :light, :marker (leer), :holder (Fläche, geschachtelte Szene: nur als Vorfahre);
  nil mit Entity, vom Spiel entfernt oder Detailstufe."
  (let [properties (or node.properties {})]
    (if (or (node-entity instance node) node.gone node.detail-of) nil
        node.light :light
        (or node.child (accumulate [hit false _ key (ipairs AREA-KEYS)] (or hit (not= nil (. properties key))))) :holder
        :marker)))

(fn bare-id [fresh instance node index]
  "Kennung eines Knotens ohne Entity: fest je Exemplar und Schlüssel des Knotens (Kennung der Datei, sonst Name, sonst
  Stelle), nicht je Tabelle; ein neu aufgestellter Knoten mit demselben Schlüssel behält sie. fresh sammelt die
  vergebenen für den nächsten Bau."
  (let [key (.. (instance-number instance) "/" (or node.key node.name (.. "#" index)))
        id (or (. fresh key) (. state.key-ids key)
               (do (set state.next-node (+ state.next-node 1))
                   (+ NODE-BASE state.next-node)))]
    (tset fresh key id)
    id))

(fn scene-facts [by-child]
  "Aus den aufgestellten Szenen: Kennung → Name (Name des Knotens, sonst die Kennung des Skripts: name-entity), die
  gezeigten Knoten ohne Entity {:id :parent :name :light} und Entity → Eltern aus der Datei (lifted). Gezeigt werden
  Lichter und Marken ohne Modell und, damit die Hierarchie der Datei stimmt, Knoten ohne Entity, die Eltern gezeigter
  Einträge sind; eine Entity ohne Anhängen der Engine, deren Elternknoten der Datei keine Entity hat, hängt darunter."
  (let [names {}
        info {}
        holder {}
        shown {}
        bare []
        lifted {}
        fresh {}
        node-of {}]
    (each-scene (fn [instance]
                  (each [_ node (ipairs (or instance.nodes []))]
                    (when node.child (tset holder node.child [instance node])))))
    (each-scene (fn [instance]
                  (let [everything (or (and instance.options instance.options.all-nodes) instance.nodes [])
                        outer (. holder instance)]
                    (each [index node (ipairs (or instance.nodes []))]
                      (let [up (and node.parent (. everything node.parent))]
                        (tset info node {: instance : index :up (or up (and outer (. outer 2)))
                                         :up-instance (if up instance (and outer (. outer 1)))}))))))
    (fn show [node]
      (var at node)
      (while (and at (not (. shown at)))
        (let [where (. info at)]
          (if (and where (not (node-entity where.instance at)) (not at.gone))
              (do (tset shown at true) (set at where.up))
              (set at nil)))))
    (each-scene (fn [instance]
                  (each [_ node (ipairs (or instance.nodes []))]
                    (let [entity (node-entity instance node)
                          where (. info node)]
                      (when (and (= (type node.entity) :number) node.name (not (. names node.entity)))
                        (tset names node.entity node.name))
                      (if entity
                          (let [up where.up]
                            (when (and up (= nil (. by-child entity)) (not up.gone)
                                       (not (node-entity where.up-instance up)))
                              (tset lifted entity up)
                              (show up)))
                          (let [kind (bare-kind instance node)]
                            (when (or (= kind :light) (= kind :marker)) (show node))))))
                  (each [key entity (pairs (or instance.named {}))]
                    (when (and (= (type entity) :number) (not (. names entity)))
                      (tset names entity key)))))
    (fn key-of [node]
      (let [where (. info node)]
        (or (node-entity where.instance node) (bare-id fresh where.instance node where.index))))
    (each-scene (fn [instance]
                  (each [_ node (ipairs (or instance.nodes []))]
                    (when (. shown node)
                      (let [where (. info node)
                            id (key-of node)
                            up where.up
                            light-id node.light-id]
                        (tset node-of id node)
                        (table.insert bare {: id :parent (if (and up (. info up)) (key-of up) -1)
                                            :name (or node.name "") : light-id
                                            ;; Ein Licht, das das Spiel entfernt hat, zählt nicht mehr (Sonne: ohne Nummer).
                                            :light (and node.light (or (not light-id)
                                                                       (>= (c.engine_light_stage light-id) 0)))}))))))
    (each [entity up (pairs lifted)] (tset lifted entity (key-of up)))
    (set state.key-ids fresh)
    (set state.node-of node-of)
    (values names bare lifted)))

(fn shape-changed? []
  "Ob sich die aufgestellten Szenen seit dem letzten Bau geändert haben (Aufstellen, Neuladen: neue Knotenliste), ohne
  Tabellen je Anfrage: die Knotenlisten der Exemplare der Reihe nach mit den gemerkten vergleichen."
  (var i 0)
  (var changed false)
  (each-scene (fn [instance]
                (set i (+ i 1))
                (when (not= (. state.shape i) instance.nodes) (set changed true))))
  (or changed (not= (length state.shape) i)))

(fn note-shape []
  (set state.shape [])
  (each-scene (fn [instance] (table.insert state.shape instance.nodes))))

(fn bare-lights []
  "Prüfsumme der Lichter gezeigter Knoten ohne Entity, die noch stehen (ein Aufruf je Licht, ohne Tabellen)."
  (var sum 0)
  (each [_ light (ipairs state.bare-lights)]
    (when (>= (c.engine_light_stage light) 0) (set sum (% (+ (* sum 31) light 1) MODULUS))))
  sum)


(fn signature [into]
  "Billige Prüfsumme dessen, was die Liste zeigt, ohne Tabellen je Entity und ohne Text (in der Pause
  steht der Sammler, und jede Liste wäre Müll): der Zähler der Engine (Anlegen, Entfernen, Anhängen, Lösen, Modell),
  die lebenden Kennungen mit Körper, die Spielkomponenten je Entity, Zahl der Szenen, ihrer Knoten und vergebenen
  Kennungen, der Text der Lichtbesitzer (6d; gleicher Text ist in Lua dieselbe Zeichenkette), ein Zähler neuer
  Knotenlisten der Szenen und die stehenden Lichter der Knoten ohne Entity. Schreibt die Zahlen in into; true, wenn sie sich gegenüber dem Inhalt von into geändert haben."
  (var bodies 0)
  (var living 0)
  (for [place 0 (- capacity 1)]
    (let [entity (. handles place)]
      (when (>= entity 0)
        (set living (% (+ (* living 31) entity 1) MODULUS))
        (when (has-body? entity) (set bodies (% (+ (* bodies 31) entity 1) MODULUS))))))
  (var parts 0)
  (each [entity own (pairs (registry :__engine-components :by-entity))]
    (let [n (if (or (not= nil (rawget own :entity)) (struct-type own)) 1 (length own))]
      (set parts (% (+ parts (* (+ entity 1) (+ n 7))) MODULUS))))
  (var scenes 0)
  (each-scene (fn [instance]
                (var named 0)
                (each [_ _ (pairs (or instance.named {}))] (set named (+ named 1)))
                (set scenes (% (+ (* scenes 31) (length (or instance.nodes [])) (* 1000 named) 1) MODULUS))))
  (when (shape-changed?)
    (note-shape)
    (set state.shape-count (+ (or state.shape-count 0) 1)))
  (let [current [(engine.entity-revision) living bodies parts scenes (engine.light-owners) state.shape-count
                 (bare-lights)]]
    (var changed false)
    (each [i v (ipairs current)]
      (when (not= (. into i) v) (set changed true) (tset into i v)))
    changed))

(fn build-list []
  "Alle Einträge als Zeilen: map (Kennung → Zeile), order (Kennungen in Folge: lebende Entities nach Platz, dann die
  Knoten ohne Entity) und ob sich etwas gegenüber der gültigen Fassung geändert hat."
  (let [by-child (parents)
        (by-name bare lifted) (scene-facts by-child)
        lit (light-owners)
        old (or state.map {})
        map {}
        order []]
    (var changed 0)
    (fn add [id line]
      (tset map id line)
      (table.insert order id)
      (when (not= (. old id) line) (set changed (+ changed 1))))
    (for [place 0 (- capacity 1)]
      (let [entity (. handles place)]
        (when (>= entity 0)
          (add entity (.. entity "\t" (or (. by-child entity) (. lifted entity) -1) "\t" (clean (or (. by-name entity) ""))
                          "\t" (table.concat (component-names entity lit) " ") "\t" place)))))
    (set state.bare-lights (icollect [_ node (ipairs bare)] node.light-id))
    (each [_ node (ipairs bare)]
      (add node.id (.. node.id "\t" node.parent "\t" (clean node.name) "\t" (if node.light "light" "") "\t" node.id)))
    (values map order (or (> changed 0) (not= (length order) (or state.count -1)) (not state.map)))))

(fn list-text []
  "Die Liste aller Einträge als Text (ohne Kopf) und ihre Zahl."
  (let [(map order) (build-list)
        lines (icollect [_ id (ipairs order)] (. map id))]
    (values (table.concat lines "\n") (length lines))))

(fn full-text []
  "Text der ganzen Liste der gültigen Fassung (erst, wenn ihn jemand braucht)."
  (when (not state.text)
    (set state.text (table.concat (icollect [_ id (ipairs state.order)] (. state.map id)) "\n")))
  state.text)

(fn known-version [version]
  (accumulate [found nil _ entry (ipairs state.history)]
    (or found (when (= entry.version version) entry))))

(fn diff-lines [before]
  "Die Unterschiede von der Fassung before zur gültigen: +Zeile für neue und geänderte Einträge (Folge der gültigen),
  -Kennung für entfernte (Folge der alten). nil, wenn die ganze Liste nicht länger wäre."
  (let [lines []
        now state.map
        limit (length state.order)]
    (each [_ id (ipairs state.order) &until (> (length lines) limit)]
      (let [line (. now id)]
        (when (not= (. before.map id) line) (table.insert lines (.. "+" line)))))
    (each [_ id (ipairs before.order) &until (> (length lines) limit)]
      (when (= nil (. now id)) (table.insert lines (.. "-" id))))
    (when (<= (length lines) limit) lines)))

(fn num [value]
  "Zahl mit drei Stellen, ohne „-0.000“."
  (let [text (string.format "%.3f" value)]
    (if (= text "-0.000") "0.000" text)))

(fn triple [x y z] (.. (num x) ", " (num y) ", " (num z)))

(fn degrees [radians]
  "Winkel in Grad, gefaltet auf -180 bis 180 (eine sich drehende Entity zählt sonst endlos hoch)."
  (let [value (% (* DEGREES radians) 360)]
    (if (> value 180) (- value 360) value)))

(fn capped [text limit]
  (if (> (length text) limit) (.. (text:sub 1 (- limit 1)) "…") text))

(fn short-value [value]
  "Ein Eintrag einer Tabelle, kurz: Zahl, Text (gekappt), Typname eines Structs, sonst die Art."
  (let [kind (type value)
        the-type (struct-type value)]
    (if (= kind :number) (if (= value (math.floor value)) (tostring value) (num value))
        (= kind :string) (capped value 20)
        (= kind :boolean) (if value "true" "false")
        the-type the-type.name
        (= kind :table) "{…}"
        kind)))

(fn field-value [value]
  "Ein Feld einer Spielkomponente als Text. Tabellen nie ganz: Zahl der Einträge und die ersten
  ITEM-LIMIT; Texte gekappt auf TEXT-LIMIT Zeichen."
  (let [kind (type value)
        the-type (struct-type value)]
    (if (= kind :number) (if (= value (math.floor value)) (tostring value) (num value))
        (= kind :string) (capped value TEXT-LIMIT)
        (= kind :boolean) (if value "true" "false")
        (= value nil) ""
        the-type (.. the-type.name (let [entity (rawget value :entity)] (if entity (.. " " (tostring entity)) "")))
        (= kind :table)
        (let [items []
              n (length value)]
          (var total 0)
          (each [key item (pairs value)]
            (set total (+ total 1))
            (when (< (length items) ITEM-LIMIT)
              (table.insert items (if (and (> n 0) (= (type key) :number)) (short-value item)
                                      (.. (short-value key) "=" (short-value item))))))
          (capped (.. "{" total ": " (table.concat items ", ") (if (> total ITEM-LIMIT) ", …" "") "}") TEXT-LIMIT))
        kind)))

(fn report-line [report key]
  "Die Zeile key … aus dem Abzug der Engine zu einer Entity (ohne das Schlüsselwort), sonst nil."
  (and report (string.match (.. "\n" report) (.. "\n" key " ([^\n]*)"))))

(fn node-detail [id lines]
  "Die Werte eines Knotens ohne Entity (Licht oder Marke): Lage aus der Szene, Licht aus dem Abzug der Engine."
  (let [node (. state.node-of id)]
    (if (or (not node) (= nil (. (or state.map {}) id)))
        (table.insert lines (.. "entity " id " gone"))
        (let [p (or node.position [0 0 0])
              r (or node.rotation [0 0 0])
              k (or node.scale [1 1 1])]
          (table.insert lines (.. "entity " id))
          (table.insert lines "c transform")
          (table.insert lines (.. "f position\t" (triple (. p 1) (. p 2) (. p 3))))
          (table.insert lines (.. "f rotation\t" (triple (degrees (. r 1)) (degrees (. r 2)) (degrees (. r 3)))))
          (table.insert lines (.. "f scale\t" (triple (. k 1) (. k 2) (. k 3))))
          (when node.light
            (table.insert lines "c light")
            (table.insert lines (.. "f kind\t" (clean (tostring (or node.light.kind "point")))))
            (when node.light-id
              (table.insert lines (.. "f state\t" (clean (or (engine.light-report node.light-id) ""))))))))))

(fn detail [entity lines]
  "Die Werte der gewählten Entity: Lage, Modell, Körper, Licht, Ablauf, Spielkomponenten."
  (let [place (and (< entity NODE-BASE) (engine.slot entity))]
    (if (>= entity NODE-BASE) (node-detail entity lines)
        (not place)
        (table.insert lines (.. "entity " entity " gone"))
        (let [report (engine.entity-report entity)
              size (. engine.scale place)]
          (table.insert lines (.. "entity " entity))
          (table.insert lines "c transform")
          (table.insert lines (.. "f position\t" (triple (. engine.position-x place) (. engine.position-y place)
                                                        (. engine.position-z place))))
          (table.insert lines (.. "f rotation\t" (triple (degrees (. engine.rotation-x place))
                                                        (degrees (. engine.rotation-y place))
                                                        (degrees (. engine.rotation-z place)))))
          (table.insert lines (.. "f scale\t" (triple (* size (. engine.stretch-x place)) (* size (. engine.stretch-y place))
                                                     (* size (. engine.stretch-z place)))))
          (let [model (engine.entity-model entity)]
            (when model
              (table.insert lines "c model")
              (table.insert lines (.. "f path\t" (clean model)))))
          (when (has-body? entity)
            (let [body (or (report-line report "body") "")
                  velocity (report-line report "velocity")]
              (table.insert lines "c body")
              ;; Art am Schlüssel velocity (nur bewegliche Körper tragen ihn), nicht am Wort der Zeile body.
              (table.insert lines (.. "f kind\t" (if velocity "dynamic" "static")))
              (table.insert lines (.. "f state\t" (clean body)))
              (when velocity (table.insert lines (.. "f velocity\t" (clean velocity))))))
          (when (has-light? entity)
            (table.insert lines "c light")
            (table.insert lines (.. "f state\t" (clean (or (engine.light-report (engine.light-of entity)) "")))))
          (let [animation (report-line report "animation")]
            (when animation
              (table.insert lines "c animation")
              (table.insert lines (.. "f state\t" (clean animation)))))
          (each [_ thing (ipairs (game-components entity))]
            (let [the-type (struct-type thing)]
              (when the-type
                (table.insert lines (.. "c " the-type.name))
                (each [_ field (ipairs (or the-type.fields []))]
                  (when (not= field :entity)
                    (table.insert lines (.. "f " field "\t" (clean (field-value (. thing field))))))))))))))

(local LARGEST 2147483647)

(fn number-arg [word]
  "Eine Angabe der Kurzform: - (keine), sonst eine ganze Zahl von 0 bis 2^31 - 1 ohne Vorzeichen; nil und false, wenn
  sie das nicht ist (1e+20 und -5 sind keine Kennungen)."
  (if (or (= word nil) (= word "") (= word "-")) (values nil true)
      (and (string.match word "^%d+$") (<= (length word) 10) (<= (tonumber word) LARGEST)) (values (tonumber word) true)
      (values nil false)))

(fn parse-args [rest]
  "Die Angaben der Kurzform tree: Fassung und Kennung (je eine Zahl oder -, beide freiwillig, durch Leerraum
  getrennt). Liefert beide (nil für -) und true, oder nil nil false bei falschen Angaben. Ein Muster für alle Wege
  (Kanal, Konsole, --report-at)."
  (let [words (icollect [word (string.gmatch (or rest "") "%S+")] word)]
    (if (> (length words) 2)
        (values nil nil false)
        (let [(known known-ok) (number-arg (. words 1))
              (chosen chosen-ok) (number-arg (. words 2))]
          (if (and known-ok chosen-ok) (values known chosen true) (values nil nil false))))))

(fn valid? [rest]
  "Ob rest gültige Angaben der Kurzform sind (parse-args)."
  (let [(_ _ ok) (parse-args rest)] ok))

(fn tree-request [text]
  "Ist text eine Anfrage tree (das Wort allein oder mit Leerraum dahinter)? Liefert dann die Angaben dahinter."
  (when (or (= text "tree") (string.match (or text "") "^tree%s"))
    (string.sub text 5)))

(fn refresh []
  "Prüft die Prüfsumme und stellt bei einer Änderung die Liste neu auf; eine neue Fassung nur, wenn sich eine Zeile
  geändert hat. Die Fassung kommt mit Zeilen und Folge in history (für Unterschiede)."
  (when (or (signature state.sum) (not state.map))
    (let [(map order changed) (build-list)]
      (when changed
        (set state.version (+ state.version 1))
        (set state.map map)
        (set state.order order)
        (set state.count (length order))
        (set state.text nil)
        (table.insert state.history {:version state.version : map : order})
        (when (> (length state.history) HISTORY) (table.remove state.history 1))))))

(fn answer [rest]
  "Die Antwort auf die Kurzform tree mit den Angaben rest: bekannte Fassung oder -, gewählte Entity oder - (beide
  freiwillig). Die Liste wird nur gebaut, wenn sich die Prüfsumme geändert hat; sonst gilt die gemerkte. Kennt der
  Fragende eine der letzten Fassungen, bekommt er nur die Unterschiede."
  (let [(known chosen ok) (parse-args rest)]
    (when (not ok) (error "Aufruf: tree [fassung|-] [kennung|-] (ganze Zahlen ab 0)" 0))
    (refresh)
    (let [count state.count
          same (= known state.version)
          before (and known (not same) (known-version known))
          changes (and before (diff-lines before))
          lines [(.. "tree " state.version " " count " " state.mark (if same " same" changes (.. " diff " known) ""))]]
      (if changes (each [_ line (ipairs changes)] (table.insert lines line))
          (and (not same) (> count 0)) (table.insert lines (full-text)))
      (when chosen (detail chosen lines))
      (table.concat lines "\n"))))

{: answer : list-text : valid? : parse-args : tree-request : field-value : NODE-BASE}
