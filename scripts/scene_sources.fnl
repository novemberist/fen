;; Quellen einer aufgestellten Szene: Szenendateien als Text (.scene) lesen und ihre Fassung merken, Knoten einer glb
;; für model path=…#Knoten, Meldungen des Lesers, und das Folgen einer aufgestellten Szene auf die Befehle an ihren
;; offenen Dokumenten (follow-documents). Ein eigenes Modul neben scenes.fnl wegen der Grenze von 200 lokalen Namen
;; je Lua-Datei. Die Namen für Skripte sind die von scenes (scenes.follow-documents, scenes.open-document,
;; scenes.text-nodes …); scenes ruft dieses Modul als sources.… und gibt beim Laden seine Helfer mit link herein
;; (deps). Zustand liegt in _G (Texte, übertragene Stände) und übersteht F5; F5 lädt beide Module neu, scenes ruft
;; link wieder.
;;
;;   (local sources (require :scene_sources))
;;   (sources.text-scene? path)   (sources.text-nodes path position rotation scale quiet)
;;   (sources.follow-documents level)
(local engine (require :engine))
(local {: sorted-keys} (require :keys))
(local scene-text (require :scene_text))
(local ct (require :component_types))
(local scripted (require :entity_scripts))
(local {: document-nodes : node-label} (require :scene_nodes))
(local model-bounds (require :model_bounds))
(local property-check (require :property_check))
(local documents (require :documents))
(local {: read-bounded} (require :text_lines))

;; Die aufgestellten Szenen (nur die obersten), dieselbe Tabelle wie live in scenes.fnl; überlebt F5.
(local live (or (rawget _G :__engine-live-scenes)
                (let [fresh []]
                  (rawset _G :__engine-live-scenes fresh)
                  fresh)))

;; Von scenes beim Laden gesetzt (link): Typen, Aufstellen und Abräumen einzelner Knoten. F5 lädt beide Module neu,
;; und scenes ruft link wieder.
(local deps {})
(fn known-type? [name] (deps.known-type? name))
(fn add-light [instance node existing old] (deps.add-light instance node existing old))
(fn renewed-whole? [node] (deps.renewed-whole? node))
(fn node-changed? [old node] (deps.node-changed? old node))
(fn discard-unused [previous] (deps.discard-unused previous))
(fn set-up-node [instance node options everything previous arrivals]
  (deps.set-up-node instance node options everything previous arrivals))
(fn keep-named [instance] (deps.keep-named instance))
(fn live-document [path] (deps.live-document path))
(fn instantiate-nodes [nodes options target previous] (deps.instantiate-nodes nodes options target previous))
(fn arrive [thing node instance] (deps.arrive thing node instance))

;;; Szenendateien als Text (.scene)

(fn text-scene? [path]
  "Ob path eine Szenendatei als Text ist (Endung .scene)."
  (and (= (type path) :string) (not= nil (path:find "%.scene$"))))

;; Je Szenendatei der zuletzt gelesene Text und wie oft er sich geändert hat (die Fassung für refresh und Welten);
;; überlebt F5.
(local texts (or (rawget _G :__engine-scene-texts)
                 (let [fresh {}]
                   (rawset _G :__engine-scene-texts fresh)
                   fresh)))

(fn file-text [path]
  (read-bounded (or (engine.asset-file path) path) scene-text.limits.bytes path))

(fn note-text [path text]
  "Merkt sich den Text einer Szenendatei; ist er anders als zuletzt, zählt ihre Fassung weiter."
  (let [known (. texts path)]
    (if (not known) (tset texts path {: text :version 1})
        (do
          (set known.last-error nil)
          (when (not= known.text text)
            (set known.text text)
            (set known.version (+ known.version 1)))))))

(fn text-version [path]
  "Wie oft die Szenendatei im laufenden Programm geändert gelesen wurde (ab 1); 0, wenn noch nie."
  (let [known (. texts path)] (if known known.version 0)))

(fn source-version [path]
  (if (text-scene? path) (text-version path) (engine.scene-version path)))

;; Knoten und Rahmen einer glb (model_bounds.fnl), für model path=datei.glb#Knoten und model path=datei.glb; gilt
;; für ein Lesen einer Szenendatei.
(var model-nodes {})
(local model-readers
       (model-bounds.reader-functions (setmetatable {} {:__index (fn [_ path] (. model-nodes path))
                                                       :__newindex (fn [_ path entry] (tset model-nodes path entry))})
                                      (fn [path] (engine.scene-nodes path 0 0 0 0 0 0 1 1 1 true))))

(fn read-with-scripts [text path]
  "Liest eine Szenendatei; nennt sie Skripte, die noch nicht geladen sind, zweimal: Erst danach kennt der Leser das Schema
  ihrer Komponenten (Zeile und Datei stehen dann in den Meldungen wie bei jeder anderen Komponente)."
  (let [(document cause) (scene-text.read-scene text path)]
    (if (and document (scripted.load-behaviors-of document path))
        (scene-text.read-scene text path)
        (values document cause))))

(local glb-reader
       {:glb-nodes (fn [path position rotation scale]
                     (engine.scene-nodes path (. position 1) (. position 2) (. position 3) (. rotation 1)
                                         (. rotation 2) (. rotation 3) (. scale 1) (. scale 2) (. scale 3)))
        ;; Vorlagen (prefab): gelesen wie eine Szenendatei, ihr Text gemerkt, damit F6 sie sieht.
        :scene-document (fn [path]
                          (let [(text read-cause) (file-text path)]
                            (if (not text) (values nil read-cause)
                                (let [(document cause) (read-with-scripts text path)]
                                  (when document (note-text path text))
                                  (values document cause)))))
        :model-node model-readers.model-node
        :model-bounds model-readers.model-bounds})

;; Höchstens so viele Meldungen einer Szenendatei stehen in der Ausgabe; der Rest wird gezählt.
(local shown-problems 10)

(fn report-problems [path document problems]
  (let [all []]
    (each [_ line (ipairs document.problems)] (table.insert all line))
    (each [_ line (ipairs problems)] (table.insert all line))
    (let [total (+ (length problems) document.problem-count)]
      (for [index 1 (math.min shown-problems (length all))]
        (print (.. "Szenendatei: " (. all index))))
      (when (> total shown-problems)
        (print (.. "Szenendatei: " path ": " (- total shown-problems) " weitere Meldungen"))))))

;; Ein Dokument, das start-scene schon gelesen hat (Komponente streaming suchen), nimmt das folgende Aufstellen derselben
;; Datei, ohne sie ein zweites Mal zu zerlegen: {path text document}, einmal.
(var held nil)

(fn text-nodes [path position rotation scale quiet]
  "Liest die Szenendatei path und liefert ihre Knotentabellen (wie engine.scene-nodes, als stünde die Szene an
  dieser Lage), das gelesene Dokument und die Pfade der Vorlagen darin; nil, wenn sie nicht ladbar ist (die Ursache
  steht mit Datei und Zeile in der Ausgabe). Meldungen (unbekannte Felder, Knoten, die keine glb kennt) stehen dort
  ebenso, außer mit quiet; ihr Inhalt fehlt in den Knoten."
  (let [(text read-cause) (file-text path)]
    (if (not text) (do (print (.. "Szenendatei: " read-cause)) nil)
        (do
          (let [kept held
                _ (set held nil)
                (document cause) (if (and kept (= kept.path path) (= kept.text text)) kept.document
                                     (read-with-scripts text path))]
            (if (not document) (do (print (.. "Szenendatei: " cause)) nil)
                (do
                  (set model-nodes {})
                  (let [(nodes problems templates) (document-nodes document glb-reader
                                                                   {:position (or position [0 0 0])
                                                                    :rotation (or rotation [0 0 0])
                                                                    :scale (or scale [1 1 1]) : known-type?})]
                    (set model-nodes {})
                    (if (not nodes) (do (print (.. "Szenendatei: " problems)) nil)
                        (do
                          (note-text path text)
                          (when (not quiet) (report-problems path document problems))
                          (values nodes document templates)))))))))))

;; Je Exemplar und Dokument (Pfad) der Stand (revision), bis zu dem übertragen ist; überlebt F5.
(local followed (or (rawget _G :__engine-followed-documents)
                    (let [fresh (setmetatable {} {:__mode :k})]
                      (rawset _G :__engine-followed-documents fresh)
                      fresh)))

;; Gezieltes Herstellen: Kennungen, die das nächste follow-documents als geändert überträgt, obwohl sich die
;; Datei nicht geändert hat. Nur für den laufenden Aufruf.
(local forced (setmetatable {} {:__mode :k}))

(fn followed-to? [instance path revision]
  "Ob das Exemplar und seine geschachtelten, soweit sie die Datei path enthalten, bis zum Stand revision ihres
  Dokuments übertragen sind (follow-documents)."
  (and (or (= (. instance.sources path) nil) (>= (or (. (or (. followed instance) {}) path) 0) revision))
       (accumulate [ok true _ child (ipairs (or instance.children []))]
         (and ok (followed-to? child path revision)))))

(fn own-save? [path text]
  "Ob text das ist, was documents.save zuletzt in die Datei path geschrieben hat und jedes aufgestellte Exemplar
  den Stand dieses Speicherns schon übertragen hat (follow-documents): dann ist es keine Änderung von außen, und F6
  stellt nicht noch einmal auf. Eine Änderung von außen danach ist wieder eine."
  (let [doc (documents.document-at path)]
    (and doc doc.saved-revision (= doc.disk text)
         (accumulate [ok true _ instance (ipairs live)] (and ok (followed-to? instance path doc.saved-revision))))))

(fn refresh-texts []
  "Liest jede schon gelesene Szenendatei neu; was sich geändert hat, bekommt eine neue Fassung (außer dem, was
  documents.save eben geschrieben hat und die Szenen schon tragen: das gilt als bekannt)."
  (each [_ path (ipairs (sorted-keys texts))]
    (let [text (file-text path)]
      (when (and text (not= text (. texts path :text)))
        (if (own-save? path text)
            (tset texts path :text text)
            (let [(document cause) (scene-text.read-scene text path)]
              (if document (note-text path text)
                  (when (not= cause (. texts path :last-error))
                    (tset texts path :last-error cause)
                    (print (.. "Szenendatei: " cause))))))))))

;; Eigenschaften in Knoten einer glb, die keine Komponente liest, je Datei einmal, auch
;; nach F6. Wie der Leser einer Szenendatei meldet das nur, es bricht nichts ab; eine glb hat keine Zeilennummern.
(local told-properties {})
;; Gemeinsame Grenze je Lauf für die Meldungen aller Dateien.
(local property-report {:limit 10 :shown 0 :rest 0})

(fn check-properties [path nodes]
  (when (not (. told-properties path))
    (tset told-properties path true)
    (each [_ line (ipairs (property-check.bounded-lines property-report path nodes))] (print line))))

(fn flush-properties []
  "Die eine Sammelzeile für Meldungen über der gemeinsamen Grenze, am Ende eines Ladevorgangs."
  (let [line (property-check.rest-line property-report)]
    (when line (print line))))

;;; Dokumente: Eine aufgestellte Szene folgt den Befehlen an ihrer Datei, Entity für Entity

(fn open-document [path]
  "Das Dokument der Szenendatei path (documents.fnl, Format :scene): schon offen dasselbe, sonst aus der Datei
  gelesen (Pfad wie bei instantiate, relativ zum Spiel). nil und die Ursache, wenn sie sich nicht lesen lässt."
  (documents.open-file :scene path engine.asset-file))

;; Vorlagen liest ein Aufstellen aus dem Dokument aus dem offenen Dokument, wenn es eins gibt, sonst aus der Datei.
;; Ein geschlossenes, nur für das Rückgängig gehaltenes Dokument (auch ein verworfenes) zählt nicht (live-document);
;; sonst läse das Aufstellen weiter den verworfenen Text.
(local document-reader
       {:glb-nodes glb-reader.glb-nodes :model-node glb-reader.model-node :model-bounds glb-reader.model-bounds
        :scene-document (fn [path]
                          (let [doc (live-document path)]
                            (if doc doc.data (glb-reader.scene-document path))))})

(fn nodes-of-document [instance data]
  "Die Knoten der Szene aus dem Stand des Dokuments data (statt aus der Datei), an der Lage des Exemplars; dazu die
  Pfade der Vorlagen. nil und die Ursache, wenn es sich nicht aufstellen lässt."
  (let [options (or instance.options {})
        scale (if (= (type options.scale) :number) [options.scale options.scale options.scale]
                  (or options.scale [1 1 1]))]
    (set model-nodes {})
    (scripted.load-behaviors-of data instance.path)
    (let [(nodes problems templates) (document-nodes data document-reader
                                                     {:position (or options.position [0 0 0])
                                                      :rotation (or options.rotation [0 0 0])
                                                      : scale : known-type?})]
      (set model-nodes {})
      ;; Die Knoten der glb hält sonst das Dokument fest, bis zum nächsten Übertragen.
      (each [_ entry (ipairs data.imports)] (set entry.nodes nil))
      (if nodes (values nodes templates) (values nil problems)))))

(fn area? [node]
  "Ob der Knoten nichts Eigenes in die Welt stellt, sondern eine Fläche, ein Gitter oder eine Fernfassung vorgibt."
  (let [p node.properties]
    (or node.detail-of p.probes p.scatter p.decal p.terrain p.ladder p.zone)))

(fn whole? [node]
  "Ob ein geänderter Knoten nur mit der ganzen Szene übertragen werden kann (Fläche, geschachtelte Szene,
  Kamera, Einstellungen der Szene, Wegnetz, Detailstufen von Hand)."
  (or (area? node) node.properties.scene (= node.kind :camera) node.environment
      ;; Das Wegnetz meldet scene_navigation.settle nur beim Aufstellen der ganzen Szene an.
      node.properties.navigation
      (and node.mesh-name (not= nil (node.mesh-name:find "_lod%d$")))))

(fn index-scene [instance]
  "Die Verzeichnisse eines Exemplars aus seinen Knoten, wie instantiate-nodes sie füllt: entities, children,
  by-name, by-id, ids, dazu die Kennungen des Skripts."
  (set instance.entities [])
  (set instance.children [])
  (set instance.by-name {})
  (set instance.by-id {})
  (set instance.ids {})
  (each [_ node (ipairs instance.nodes)]
    (if (and (area? node) (not node.entity)) nil
        node.properties.scene
        (let [child node.child]
          (when child
            (table.insert instance.children child)
            (tset instance.by-name node.name child)
            (when node.key (tset instance.by-id node.key child))))
        (let [entity node.entity
              thing node.thing
              gone node.gone]
          (when entity (table.insert instance.entities entity))
          (when entity (ct.set-owner entity instance))
          (when (not gone) (tset instance.by-name node.name (or thing entity node)))
          (when (and node.key (not gone)) (tset instance.by-id node.key (or thing entity node)))
          (when (and node.key entity (not gone)) (tset instance.ids entity node.key)))))
  (keep-named instance))

(fn below-any? [key prefixes]
  (var found false)
  (when key
    (each [_ prefix (ipairs prefixes) &until found]
      (set found (or (= key prefix) (= (key:sub 1 (+ (length prefix) 1)) (.. prefix "/"))))))
  found)

(fn renew-with [instance nodes]
  "Wie renew, aber mit gegebenen Knoten statt der Datei: das ganze Exemplar, Bekanntes bleibt."
  (let [previous {}]
    (each [_ node (ipairs (or instance.nodes []))]
      (set node.used nil)
      (let [label (node-label node)]
        (tset previous label (if (= (. previous label) nil) node false))))
    (each [_ id (ipairs instance.lights)]
      (deps.remove-scene-light instance id))
    (instantiate-nodes nodes instance.options instance previous)))

(fn drop-light [instance id identity]
  (when (and id (deps.remove-scene-light instance id identity))
    (for [index (length instance.lights) 1 -1]
      (when (= (. instance.lights index) id) (table.remove instance.lights index)))))

(fn follow-light [instance node old options]
  "Licht eines übertragenen Knotens: ein Punktlicht, das eins bleibt, behält seine Nummer und bekommt die neuen Werte;
  eins, das fortfällt, geht aus; ein neues kommt dazu."
  (let [lit (and (= node.kind :light) (not= options.lights false))
        id (and old old.light-id)
        identity (and old old.light-identity)]
    (if (and lit id (not= node.light.kind :sun) (deps.own-light? instance id identity)) (add-light instance node id old)
        (do
          (drop-light instance id identity)
          (when lit (add-light instance node))))))

(fn changed-keys [instance marks]
  "Was seit dem letzten Übertragen in den Dokumenten des Exemplars geändert ist: Kennungen der Szene als Menge,
  Kennungen von Exemplaren geänderter Vorlagen (alles darunter gilt als geändert) und die Dokumente mit ihrem Stand.
  Dazu die Kennungen aus reapply-ids (gezieltes Herstellen), auch ohne geänderte Datei. nil, wenn nichts."
  (let [keys {}
        prefixes []
        seen []]
    (each [_ path (ipairs (sorted-keys instance.sources))]
      (let [doc (and (text-scene? path) (live-document path))
            since (or (. marks path) 0)]
        (when (and doc (> doc.revision since))
          (table.insert seen [path doc.revision])
          (if (= path instance.path)
              (each [_ key (ipairs (documents.changed-since doc since))] (tset keys key true))
              (each [_ node (ipairs (or instance.nodes []))]
                (when (and (= node.prefab path) node.key) (table.insert prefixes node.key)))))))
    (let [wanted (. forced instance)]
      (when wanted (each [key (pairs wanted)] (tset keys key true))))
    (when (or (> (length seen) 0) (. forced instance)) (values keys prefixes seen))))

(var follow-children nil)

(fn follow-documents [instance]
  "Bringt ein aufgestelltes Exemplar einer Szenendatei auf den Stand ihrer offenen Dokumente (open-document; auch der
  Vorlagen darin), aber nur die Entitäten, die sich seit dem letzten Übertragen geändert haben (changed-at), und was an
  ihnen hängt: Körper, Modell, Lage, Thing, Licht wie beim Neuladen; neue entstehen, herausgenommene verschwinden.
  Alles andere bleibt unberührt, auch was das Spiel seither verändert hat. Was sich nur mit der ganzen Szene
  übertragen lässt (Flächen, geschachtelte Szenen, Kamera, Einstellungen der Szene), geht den Weg von renew. Liefert
  die Zahl der übertragenen Entitäten und :entities oder :whole; 0, wenn nichts zu tun war; nil und die Ursache, wenn
  sich der Stand nicht aufstellen lässt (dann bleibt alles, wie es war)."
  (let [marks (or (. followed instance) (let [fresh {}] (tset followed instance fresh) fresh))
        (keys prefixes seen) (changed-keys instance marks)]
    (if (not keys) (follow-children instance)
        (let [doc (or (?. instance :options :preview-document) (live-document instance.path))
              (data cause) (if doc doc.data (scene-text.read-scene (or (file-text instance.path) "") instance.path))
              (nodes templates) (when data (nodes-of-document instance data))]
          (if (not data) (values nil cause)
              (not nodes) (values nil templates)
              (let [old-by {}
                    affected {}
                    old-nodes (or instance.nodes [])]
                (var whole false)
                (var count 0)
                (each [_ node (ipairs old-nodes)]
                  (let [label (node-label node)]
                    (tset old-by label (if (= (. old-by label) nil) node false))))
                ;; Geändert: genannte Kennungen, alles unter geänderten Vorlagen, und wer an Geändertem hängt (Eltern
                ;; stehen vor ihren Kindern).
                (each [_ node (ipairs nodes)]
                  (when (or (and keys node.key (. keys node.key))
                            (and prefixes (below-any? node.key prefixes))
                            (and node.parent (. affected (. nodes node.parent))))
                    (tset affected node true)))
                (let [new-labels {}
                      removed []]
                  (each [_ node (ipairs nodes)]
                    (let [label (node-label node)
                          old (. old-by label)]
                      (tset new-labels label true)
                      (if (= old false) (set whole true)
                          (. affected node) (when (or (whole? node) (and old (whole? old))
                                                      ;; Eine Figur mit geänderter Zeile wird neu aufgestellt; wer
                                                      ;; sie nennt, mit ihr (renew-closure): über die ganze Szene.
                                                      (and old (renewed-whole? node) (node-changed? old node)))
                                              (set whole true))
                          (not old) (set whole true))))
                  (each [_ old (ipairs old-nodes)]
                    (let [label (node-label old)]
                      (when (not (. new-labels label))
                        (if (or (whole? old)
                                (not (or (and keys old.key (. keys old.key))
                                         (and prefixes (below-any? old.key prefixes)))))
                            (set whole true)
                            (table.insert removed old)))))
                  ;; Wer an einer herausgenommenen Entity hängt, ginge mit ihr: dann die ganze Szene.
                  (each [_ old (ipairs removed)]
                    (each [_ other (ipairs old-nodes)]
                      (when (and other.parent (= (. old-nodes other.parent) old)) (set whole true))))
                  (if whole
                      (do
                        (renew-with instance nodes)
                        (set count (length nodes)))
                      (let [base (or instance.options {})
                            ;; Gezieltes Herstellen: set-up-node setzt die Lage dieser Kennungen auch dann,
                            ;; wenn die Datei sie nicht geändert hat.
                            forced-ids (. forced instance)
                            options (if forced-ids
                                        (let [copy (collect [key value (pairs base)]
                                                     (when (not= key :reapply-ids) (values key value)))]
                                          (tset copy :reapply-ids forced-ids)
                                          copy)
                                        base)
                            previous {}
                            arrivals []
                            order []]
                        (each [_ node (ipairs nodes)]
                          (when (. affected node)
                            (let [old (. old-by (node-label node))]
                              (when old (set old.used nil) (tset previous (node-label node) old)))))
                        (each [_ old (ipairs removed)]
                          (set old.used nil)
                          (tset previous (node-label old) old)
                          (drop-light instance old.light-id old.light-identity))
                        (each [_ node (ipairs nodes)]
                          (if (. affected node)
                              (let [old (. previous (node-label node))]
                                (set count (+ count 1))
                                ;; Eltern stehen in order schon vor ihren Kindern (für attach einer neuen Entity).
                                (set-up-node instance node options order previous arrivals)
                                (follow-light instance node old options)
                                (table.insert order node))
                              (let [old (. old-by (node-label node))]
                                ;; Unverändert: der vorige Knoten mit allem, was an ihm hängt; nur die Stelle der
                                ;; Eltern gilt in der neuen Folge.
                                (set old.parent node.parent)
                                (set old.view-camera node.view-camera)
                                (table.insert order old))))
                        (set count (+ count (length removed)))
                        (discard-unused previous)
                        (set order.details-linked old-nodes.details-linked)
                        (set order.details-chosen old-nodes.details-chosen)
                        (set instance.nodes order)
                        (index-scene instance)
                        (each [_ arrival (ipairs arrivals)]
                          (arrive (. arrival 1) (. arrival 2) instance))
                        (scripted.run-ready)))
                  ;; Neu eingebundene Vorlagen zählen ab jetzt zur Fassung der Szene (F6, Welten).
                  (each [_ template (ipairs (or templates []))]
                    (when (= (. instance.sources template) nil)
                      (tset instance.sources template (text-version template))))
                  (each [_ [path revision] (ipairs (or seen []))] (tset marks path revision))
                  (values (+ count (follow-children instance)) (if whole :whole :entities)))))))))

(set follow-children
     (fn [instance]
       "Geschachtelte Szenen (Komponente scene) folgen ihren eigenen Dokumenten; liefert die Zahl ihrer übertragenen
       Entitäten."
       (accumulate [total 0 _ child (ipairs (or instance.children []))]
         (+ total (or (follow-documents child) 0)))))

(fn reapply-ids [instance ids]
  "Überträgt gezielt die Knoten dieser Kennungen aus dem offenen Dokument auf das Exemplar (Herstellen nach einer
  Vorschau), ohne die übrige Szene anzufassen: Lage, Drehung, Streckung, Licht und Sichtbarkeit aus der Datei,
  Körper und Modell, soweit die Datei sie ändert. Liefert wie follow-documents die Zahl und :entities oder :whole;
  drittens die Kennungen, die es nicht gibt. :whole heißt: Der Aufrufer stellt die ganze Szene neu auf."
  (if (not instance)
      (values 0 nil (or ids []))
      (let [previous (. forced instance)
            wanted {}
            missing []]
        (each [_ id (ipairs (or ids []))]
          (let [key (tostring id)]
            (if (. instance.by-id key)
                (tset wanted key true)
                (table.insert missing key))))
        (if (and (> (length missing) 0) (= (next wanted) nil))
            (values 0 nil missing)
            (do
              (tset forced instance wanted)
              (let [(ok count kind) (pcall follow-documents instance)]
                (tset forced instance previous)
                (if ok (values count kind missing) (error count 0))))))))

(fn streaming-document? [path]
  "Ob die Szenendatei path eine Entity mit der Komponente streaming hat; das gelesene Dokument bleibt für das
  Aufstellen (held). Falsch, wenn sie sich nicht lesen lässt (die Meldung kommt dann beim Aufstellen)."
  (let [text (file-text path)
        document (when text (read-with-scripts text path))]
    (when document
      (set held {: path : text : document})
      (var found false)
      (each [_ entity (ipairs document.entities) &until found]
        (when (. entity.by-component :streaming) (set found true)))
      found)))

(fn drop-held []
  "Vergisst das von streaming-document? gehaltene Dokument (start-scene nach dem Aufstellen)."
  (set held nil))

(fn link [given]
  "Nimmt die Helfer von scenes herein (beim Laden von scenes, auch nach F5)."
  (each [key value (pairs given)] (tset deps key value)))

{: link : text-scene? : file-text : text-version : source-version : text-nodes : refresh-texts : check-properties
 : flush-properties : streaming-document? : drop-held : open-document : document-reader : nodes-of-document : follow-documents
 : reapply-ids}
