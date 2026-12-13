;; Knotengruppen einbetten. Ohne Engine.
;;
;; Eine Nahtstelle für alle Aufrufer der Übersetzung: Vor `material_graph.compile` ersetzt das Einbetten jeden Aufruf
;; `node verw nodegroup path=…` durch die Knoten seiner Gruppe (`verw/n`; `/` kommt in Namen der Dateien nicht vor),
;; auf einer **Kopie**: Zeilenobjekte des Eingabedokuments bleiben unverändert, neue Zeilen tragen vollständige Teile
;; (`raw`), damit Schlüssel über `part.raw` sie lesen. Fehler der Übersetzung bildet `compile` auf das Material zurück:
;; an ein äußeres Kabel, aus dem das eingebettete entstand, sonst an den Aufrufknoten mit „in Titel (datei:zeile): …“.
;;
;;   (local groups (require :material_groups))
;;   (groups.compile document read options)  ; wie material_graph.compile, dazu out.groups, out.dead, out.switches, out.quiet
;;   (groups.expand document read options)   ; {:document … :identical true|nil …}: das eingebettete Dokument
;;   (groups.node-recipe document read id size [expanded])   ; expanded: (groups.expand document read), je Stand einmal
;;   (groups.node-program document read id port [expanded])
;;   (groups.text-reader text-of)            ; Leser aus (fn [pfad] text | nil, grund), je Pfad einmal gelesen
;;
;; read ist (fn [projektpfad] dokument | nil, grund) wie bei material_chain; das Dokument ist eine gelesene
;; `.nodegroup` (Format :nodegroup). Ohne Aufruf ist das Ergebnis von expand das Eingabedokument selbst und compile
;; dasselbe wie material_graph.compile (bitgleich per Bau, ohne out.groups).
(local mt (require :material_text))
(local mg (require :material_graph))
(local catalog (require :material_nodes))
(local lookup (require :material_lookup))
(local {: format-number} (require :text_lines))

;; Grenzen: Ebenen von Gruppen unter dem Material und eingebettete Knoten je Material. Beides ist ein
;; Fehler am Aufruf, der die Grenze überschreitet; der Rest des Materials wirkt.
(local MAX-DEPTH 8)
(local MAX-NODES 512)
;; Mit den Namen des Editors (Knoten Textur, Bildknoten, Eingang Textur), nicht den Arten der Datei.
(local TEXTURE-TARGET
       "Eine Textur geht nur in den Eingang Textur eines Bildknotens oder in einen Bildeingang einer Knotengruppe")

;;; Kleinigkeiten

(fn node-part [key]
  "Knoten und Anschluss eines Kabelziels `knoten.anschluss`; der Knoten darf `/` tragen (eingebettet)."
  (key:match "^(.*)%.([^.]+)$"))

(fn call? [node]
  (and (= node.kind "nodegroup") (not node.bad) (not node.gone)))

(fn field-text [parts key]
  "Der Text des Felds key in den Teilen einer Zeile, sonst nil."
  (accumulate [found nil _ part (ipairs parts) &until found]
    (when (= part.key key) part.value)))

(fn top-call [id]
  "Der Aufruf im Material, aus dem ein eingebetteter Name stammt (`verw/b1/x` → `verw`)."
  (or (id:match "^([^/]+)/") id))

(fn group-label [document path]
  "Titel der Gruppe (Zeile title), sonst der Dateistamm; dazu der Dateiname für Meldungen."
  (let [file (or (path:match "([^/]+)$") path)
        title (mt.line-of document "title")
        word (and title (not title.bad) (. title.parts 2))]
    (values (if (and word (not word.key) (not= word.value "")) word.value (or (file:match "^(.-)%.[^.]*$") file))
            file)))

;;; Graph als Liste von Knoten und Kabeln

(fn add-node [graph node]
  (table.insert graph.nodes node)
  (tset graph.by-id node.id node)
  node)

(fn graph-of [document]
  "Knoten (jede Zeile node mit Namen, auch ungültige: Kabel aus ihnen melden die Übersetzung) und gültige Kabel. Jeder
  Eintrag merkt seine Zeile (`source`) und deren Nummer; Teile werden geteilt, nie geändert."
  (let [graph {:nodes [] :by-id {} :wires [] :errors [] :embedded 0 :depth 0 :reach {} :spliced {} :failed {}
               :textures {} :dead [] :switched {} :group-output-wires []}]
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "node") line.key)
        (add-node graph {:id line.key :kind line.node-kind :parts line.parts :bad line.bad :line line.number
                         :trace "" :source line})))
    (each [_ line (ipairs document.lines)]
      (when (and (= line.name "wire") line.key (not line.bad))
        (table.insert graph.wires {:key line.key :from line.from :from-port line.from-port :line line.number
                                   :trace "" :source line})))
    graph))

(fn wire-at [graph key]
  (accumulate [found nil _ wire (ipairs graph.wires) &until found]
    (when (and (not wire.gone) (= wire.key key)) wire)))

(fn add-error [graph entry]
  (table.insert graph.errors entry))

(fn wire-error [graph wire reason]
  "Ein Fehler an einem Kabel des Graphen; das Kabel fällt weg."
  (add-error graph {:wire wire.key :node (node-part wire.key) :line wire.line :reason reason})
  (set wire.gone true))

(fn inner-errors [prefix entry]
  "Ein Fehler einer Gruppe (flat.errors) unter den eingebetteten Namen des Aufrufs (Vorsatz prefix), dazu die tieferen
  Ebenen, die er selbst trägt: [{:node :wire :reason}], je Ebene der Grund, wie ihn die Gruppe dort nennt."
  (let [named (fn [item]
                {:node (and item.node (.. prefix item.node)) :wire (and item.wire (.. prefix item.wire))
                 :reason item.reason})
        list [(named entry)]]
    (each [_ item (ipairs (or entry.inner []))] (table.insert list (named item)))
    list))

(fn drop-call [graph call reason]
  "Ein Aufruf, der nicht eingebettet werden kann: Fehler am Aufruf, er und seine Kabel fallen weg, der Rest wirkt."
  (add-error graph {:node call.id :line call.line :reason reason})
  (set call.gone true)
  (tset graph.failed call.id true)
  (each [_ wire (ipairs graph.wires)]
    (when (or (= wire.from call.id) (= (node-part wire.key) call.id))
      (set wire.gone true))))

;;; Werte der Eingänge

(fn clamp-number [value low high]
  (math.max (or low (- math.huge)) (math.min (or high math.huge) value)))

(fn constant-of [input text value hint]
  "Ein fester Wert für einen Eingang: {:value :text :vtype :hint}; text ist der Text der Datei, wo es ihn gibt."
  {: value :text (or text (if (= (type value) :table)
                              (table.concat (icollect [_ item (ipairs value)] (format-number item)) ",")
                              (format-number value)))
   :vtype input.type : hint})

(fn fits? [input value]
  (if (= input.type "number") (= (type value) :number)
      (and (= (type value) :table) (= (length value) 3)
           (= (type (. value 1)) :number) (= (type (. value 2)) :number) (= (type (. value 3)) :number))))

(fn input-spec [node]
  "Art, Vorgabe und Bereich eines group-input."
  (let [value (fn [name] (let [text (field-text node.parts name)] (and text (mt.typed text))))]
    {:id node.id :type (or (value "type") "number") :default (value "default")
     :default-text (field-text node.parts "default") :min (value "min") :max (value "max") :node node}))

;;; Eine Gruppe flach machen

(fn final-source [graph source]
  "Die Quelle eines Ausgangs nach allen Einbettungen (ein Ausgang kann aus einem später eingebetteten Aufruf kommen)."
  (var current source)
  (for [_ 1 (+ 1 (length graph.nodes)) &until (or (not current) current.const (not (. graph.spliced current.from)))]
    (let [call (. graph.spliced current.from)]
      (set current (. call.outputs (or current.from-port call.first)))))
  (when (and current (not current.const) (. graph.failed current.from)) (set current nil))
  current)

(var load-group nil)

(fn splice [ctx graph call flat]
  "Bettet die flache Gruppe flat für den Aufruf call in graph ein. Eingänge: Kabel am Aufruf → Feld → Vorgabe-Kabel →
  default; Ausgänge: Kabel aus `call.ausgang` kommen aus der Quelle von `ausgang.value`. Feste Werte
  bleiben bis zum Schluss Kabel mit :const (material: Feld des Ziels oder ein Knoten)."
  (let [prefix (.. call.id "/")
        frame (fn [line] (.. "in " flat.label " (" flat.file ":" (tostring line) "): "))
        fields {}
        field-consts {}
        input-memo {}
        output-memo {}]
    (each [index part (ipairs call.parts)]
      (when (and (> index 3) part.key) (tset fields part.key part.value)))
    ;; Felder und Kabel am Aufruf, die keinen Eingang treffen: Meldung, sie wirken nicht.
    (let [names (icollect [key (pairs fields)] key)]
      (table.sort names)
      (each [_ key (ipairs names)]
        (when (and (not= key "path") (not (. flat.inputs key)))
          (add-error graph {:node call.id :line call.line
                            :reason (.. "Feld " key ": " flat.label " hat keinen Eingang " key)}))))
    ;; Felder an Eingängen: vorab geprüft (Art, min/max), auch wenn kein Weg den Eingang liest.
    (let [names (icollect [key (pairs fields)] (when (. flat.inputs key) key))]
      (table.sort names)
      (each [_ id (ipairs names)]
        (let [input (. flat.inputs id)
              given (. fields id)
              value (mt.typed given)
              hint (.. prefix id)]
          (if (or (= input.type "image") (not (fits? input value)))
              (add-error graph {:node call.id :line call.line
                                :reason (.. "Feld " id ": "
                                            (if (= input.type "image") "ein Bild kommt über ein Kabel"
                                                (= input.type "number") "erwartet eine Zahl"
                                                "erwartet drei Zahlen mit Komma"))})
              (and (= input.type "number") (not= value (clamp-number value input.min input.max)))
              (do (add-error graph {:node call.id :line call.line
                                    :reason (.. "Feld " id ": erwartet " (tostring input.min) " bis "
                                                (tostring input.max))})
                  (tset field-consts id (constant-of input nil (clamp-number value input.min input.max) hint)))
              (tset field-consts id (constant-of input given value hint))))))
    (each [_ wire (ipairs graph.wires)]
      (let [(target port) (node-part wire.key)]
        (when (and (not wire.gone) (= target call.id) (not (. flat.inputs port)))
          (wire-error graph wire (.. flat.label " hat keinen Eingang " port)))))
    ;; Fehler in der Gruppe (verschachtelte Aufrufe) stehen am Aufruf, mit der Zeile in der Gruppe.
    ;; :inner trägt sie mit den eingebetteten Namen je Ebene für die Ebenen des Editors (level-of).
    (each [_ entry (ipairs flat.errors)]
      (add-error graph {:node call.id :line call.line :reason (.. (frame entry.line) entry.reason)
                        :inner (inner-errors prefix entry)}))
    (var source-of nil)
    (fn input-source [id]
      (let [known (. input-memo id)]
        (if (= known :open)
            (do (add-error graph {:node call.id :line call.line
                                  :reason (.. "Eingang " id " von " flat.label ": Vorgabe-Kabel im Kreis")})
                nil)
            known (if (= known :none) nil known)
            (let [input (. flat.inputs id)
                  node input.node
                  hint (.. prefix id)
                  outer (wire-at graph (.. call.id "." id))]
              (tset input-memo id :open)
              (let [result
                    (if node.bad
                        (do (add-error graph {:node call.id :line call.line
                                              :reason (.. "Eingang " id " von " flat.label " gilt nicht ("
                                                          flat.file ":" node.line ")")})
                            nil)
                        ;; Ein Bild (Knoten texture) nur in einen Eingang type=image: Sonst nähme ein
                        ;; Zahleneingang, der innen an sample.image liegt, die Textur still an.
                        (and outer (not= input.type "image") outer.from
                             (= (?. graph.by-id outer.from :kind) "texture"))
                        (do (wire-error graph outer TEXTURE-TARGET) nil)
                        outer
                        (if outer.const {:const outer.const}
                            ;; :blocked: Der Weg ging durch einen Eingang, der kein Bild ist. Kommt die
                            ;; Quelle erst später aus einem anderen Aufruf (Textur aus Gruppe A, B steht zuerst in der
                            ;; Datei), weist settle-textures sie am Ende ab.
                            {:from outer.from :from-port outer.from-port :outer (or outer.outer outer.key)
                             :through outer.through
                             :blocked (or outer.blocked (not= input.type "image"))})
                        (let [constant (. field-consts id)]
                          (if constant
                              {:const constant}
                              (let [default-wire (. flat.wire-by-key (.. id ".default"))]
                                (if default-wire (source-of default-wire)
                                    (= input.type "image")
                                    (do (add-error graph {:node call.id :line call.line :reason (.. "Bild fehlt: " id)})
                                        nil)
                                    (and (not= input.default nil) (fits? input input.default))
                                    (let [clamped (if (= input.type "number")
                                                      (clamp-number input.default input.min input.max)
                                                      input.default)]
                                      {:const (constant-of input (when (= clamped input.default) input.default-text)
                                                           clamped hint)})
                                    {:const (constant-of input nil (if (= input.type "number") 0 [0 0 0]) hint)})))))]
                (tset input-memo id (or result :none))
                result)))))
    (set source-of
         (fn [wire]
           (if wire.const
               {:const (let [c {}] (each [k v (pairs wire.const)] (tset c k v)) (set c.hint (.. prefix c.hint)) c)}
               ;; Ein inneres Kabel, das schon durch einen Eingang ohne Bild lief (verschachtelter Aufruf in der Gruppe),
               ;; behält :blocked, auch wenn der Eingang dieser Gruppe ein Bild ist.
               (. flat.inputs wire.from)
               (let [source (input-source wire.from)]
                 (if (and source (not source.const) (or wire.through (and wire.blocked (not source.blocked))))
                     (let [copy (collect [k v (pairs source)] k v)]
                       (set copy.blocked (or wire.blocked source.blocked))
                       (when wire.through (set copy.through (.. wire.through (or source.through ""))))
                       copy)
                     source))
               {:from (.. prefix wire.from) :from-port wire.from-port :blocked wire.blocked :through wire.through})))
    (fn output-source [id]
      (let [known (. output-memo id)]
        (if known (if (= known :none) nil known)
            (let [node (. flat.by-id id)
                  wire (. flat.wire-by-key (.. id ".value"))
                  result (if node.bad
                             (do (add-error graph {:node call.id :line call.line
                                                   :reason (.. "Ausgang " id " von " flat.label " gilt nicht ("
                                                               flat.file ":" node.line ")")})
                                 nil)
                             ;; Der Weg durch den Ausgang: Ein Fehler am Kabel dahinter nennt „in Gruppe (…)“.
                             wire (let [source (source-of wire)]
                                    (if (and source (not source.const))
                                        {:from source.from :from-port source.from-port :outer source.outer
                                         :blocked source.blocked
                                         :through (.. (frame node.line) (or source.through ""))}
                                        source))
                             ;; Ein Ausgang ohne Kabel liefert 0.
                             {:const {:value 0 :text "0" :vtype "number" :hint (.. prefix id)}})]
              (tset output-memo id (or result :none))
              result))))
    ;; Innere Knoten mit Vorsatz; Ein- und Ausgänge der Gruppe werden aufgelöst, nicht übernommen.
    (each [_ node (ipairs flat.nodes)]
      (when (and (not node.gone) (not= node.kind "group-input") (not= node.kind "group-output"))
        (add-node graph {:id (.. prefix node.id) :kind node.kind :parts node.parts :bad node.bad :line call.line
                         :trace (.. (frame node.line) node.trace) :owner call.id})))
    (each [_ wire (ipairs flat.wires)]
      (let [(target port) (node-part wire.key)
            node (. flat.by-id target)]
        (when (and (not wire.gone) node (not node.gone)
                   (not= node.kind "group-input") (not= node.kind "group-output"))
          (let [source (source-of wire)]
            (when source
              (table.insert graph.wires {:key (.. prefix target "." port) :from source.from
                                         :from-port source.from-port :const source.const :outer source.outer
                                         :blocked source.blocked :through source.through
                                         :line call.line :trace (.. (frame wire.line) wire.trace) :owner call.id}))))))
    ;; Die Kabel zu group-output verschwinden im flachen Dokument. Ihre Ziele bleiben für Fehler in der Ebene erhalten.
    (each [_ wire (ipairs flat.group-output-wires)]
      (let [final (final-source flat wire)
            source (and final (source-of final))]
        (when (and source source.from)
          (table.insert graph.group-output-wires {:key (.. prefix wire.key) :from source.from :from-port source.from-port}))))
    ;; Kabel aus dem Aufruf: aus der Quelle des Ausgangs (ohne Ausgangsnamen der erste group-output).
    (let [outputs {}]
      (each [_ output (ipairs flat.outputs)]
        (let [source (output-source output.id)]
          (tset outputs output.id source)
          (when (and source source.from)
            (table.insert graph.group-output-wires {:key (.. prefix output.id ".value")
                                                    :from source.from :from-port source.from-port}))))
      (each [_ wire (ipairs graph.wires)]
        (when (and (not wire.gone) (= wire.from call.id))
          (let [id (or wire.from-port (. flat.outputs 1 :id))]
            ;; Nur ein group-output ist ein Ausgang; ein Eingang oder innerer Knoten ist eine Meldung.
            (if (not (accumulate [hit false _ output (ipairs flat.outputs) &until hit] (= output.id id)))
                (wire-error graph wire (.. call.id ": " flat.label " hat keinen Ausgang " id))
                (let [source (. outputs id)]
                  (if (not source) (set wire.gone true)
                      source.const (do (set wire.const source.const) (set wire.from nil) (set wire.from-port nil)
                                       (set wire.changed true))
                      (do (set wire.from source.from) (set wire.from-port source.from-port)
                          (set wire.blocked (or wire.blocked source.blocked))
                          (set wire.through (.. (or wire.through "") (or source.through "")))
                          (set wire.changed true))))))))
      (let [record {: outputs :first (. flat.outputs 1 :id) :label flat.label :path flat.path}]
        (tset graph.spliced call.id record)
        (when ctx.previews
          ;; Der flache Graph verliert die inneren Aufrufknoten. Ihre Ausgangsquellen wandern durch dieselbe
          ;; Eingangsauflösung wie ein Kabel, auch bei Vorgaben und Verbindungen zu anderen Aufrufen.
          (when (not graph.preview-calls) (set graph.preview-calls {}))
          (tset graph.preview-calls call.id record)
          (each [id inner (pairs (or flat.preview-calls {}))]
            (let [ports {}]
              (each [port raw (pairs inner.outputs)]
                (let [final (final-source flat raw)]
                  (when final (tset ports port (source-of final)))))
              (tset graph.preview-calls (.. prefix id) {:outputs ports :first inner.first}))))))
    ;; Was noch an den Aufruf zeigt (Kabel in Eingänge, die die Gruppe nicht liest), fällt weg.
    (each [_ wire (ipairs graph.wires)]
      (when (= (node-part wire.key) call.id) (set wire.gone true)))
    (set call.gone true)
    (set graph.embedded (+ graph.embedded flat.size))
    (set graph.depth (math.max graph.depth flat.depth))
    (each [path (pairs flat.reach)] (tset graph.reach path true))
    (when flat.fragile (set graph.fragile true))))

(fn embed-calls [ctx graph stack]
  "Bettet jeden Aufruf in graph ein (stack: die Pfade der Gruppen darüber)."
  (each [_ call (ipairs (icollect [_ node (ipairs graph.nodes)] (when (call? node) node)))]
    (let [path (or (field-text call.parts "path") "")
          (flat reason fragile) (load-group ctx path stack)]
      (when fragile
        (set graph.fragile true)
        ;; Kreis und Tiefe brechen die ganze Gruppe darüber: Der Aufruf im Material fällt mit dem Weg als Grund.
        (when (and (not flat) (not graph.broken)) (set graph.broken {:line call.line : reason})))
      (if (not flat) (drop-call graph call reason)
          (> (+ graph.embedded flat.size) MAX-NODES)
          (drop-call graph call (.. "mehr als " MAX-NODES " eingebettete Knoten (" flat.label ": " flat.size
                                    ", vorher " graph.embedded ")"))
          (splice ctx graph call flat)))))

(fn read-group [ctx path]
  (let [known (. ctx.documents path)]
    (if known (values known.document known.reason)
        (let [(document cause) (if ctx.read (ctx.read path) (values nil "kein Leser für Knotengruppen"))
              reason (if (not document) (or cause "lässt sich nicht lesen")
                         (not= document.format :nodegroup) "ist keine Knotengruppe")
              entry {:document (when (not reason) document) : reason}]
          (tset ctx.documents path entry)
          (values entry.document entry.reason)))))

(fn build-group [ctx path stack document]
  (let [graph (graph-of document)
        inner (icollect [_ item (ipairs stack)] item)
        (label file) (group-label document path)]
    (table.insert inner path)
    (embed-calls ctx graph inner)
    (let [inputs {}
          outputs []
          wire-by-key {}]
      (each [_ node (ipairs graph.nodes)]
        (when (not node.gone)
          (case node.kind
            "group-input" (tset inputs node.id (input-spec node))
            "group-output" (table.insert outputs {:id node.id}))))
      (each [_ wire (ipairs graph.wires)]
        (when (not wire.gone) (tset wire-by-key wire.key wire)))
      (if graph.broken
          (values nil (.. "in " label " (" file ":" (tostring graph.broken.line) "): " graph.broken.reason) true)
          (= 0 (length outputs))
          (values nil (.. label " (" path ") hat keinen Ausgang (group-output)") graph.fragile)
          (let [size (accumulate [count 0 _ node (ipairs graph.nodes)]
                       (if (or node.gone (= node.kind "group-input") (= node.kind "group-output")) count (+ count 1)))]
            (tset graph.reach path true)
            (set graph.inputs inputs)
            (set graph.outputs outputs)
            (set graph.wire-by-key wire-by-key)
            (set graph.size size)
            (set graph.depth (+ graph.depth 1))
            (set graph.label label)
            (set graph.file file)
            (set graph.path path)
            graph)))))

(set load-group
     (fn [ctx given stack]
       "Die flache Gruppe am Pfad given oder nil, Grund und ob der Grund vom Weg dorthin abhängt (Kreis, Tiefe)."
       (let [path (lookup.project-path given)]
         (when path
           (when (not (. ctx.seen path))
             (tset ctx.seen path true)
             (table.insert ctx.groups path)))
         (var at nil)
         (each [index item (ipairs stack) &until at] (when (= item path) (set at index)))
         (if (not path) (values nil (.. "Knotengruppe " (tostring given) ": Pfad im Projekt erwartet"))
             at (values nil (.. "Kreis zwischen Knotengruppen: "
                                (table.concat (icollect [index item (ipairs stack)] (when (>= index at) item)) " → ")
                                " → " path)
                        true)
             (>= (length stack) MAX-DEPTH)
             (values nil (.. "mehr als " MAX-DEPTH " Ebenen von Knotengruppen (" path ")") true)
             (let [cached (. ctx.flat path)
                   reusable (and cached
                                 (<= (+ (length stack) cached.depth) MAX-DEPTH)
                                 (not (accumulate [hit false _ item (ipairs stack) &until hit] (. cached.reach item))))]
               (if reusable cached
                   (let [(document reason) (read-group ctx path)]
                     ;; Der Leser nennt den Pfad oft schon selbst („pfad: lässt sich nicht öffnen“): nicht doppelt.
                     (if (not document) (values nil (.. "Knotengruppe " path ": "
                                                        (if (= (reason:sub 1 (+ (length path) 2)) (.. path ": "))
                                                            (reason:sub (+ (length path) 3))
                                                            reason)))
                         (let [(flat cause fragile) (build-group ctx path stack document)]
                           (when (and flat (not flat.fragile)) (tset ctx.flat path flat))
                           (values flat cause (or fragile (and flat flat.fragile))))))))))))

;;; Ins Material: feste Werte, Kreise, Zeilen

(fn with-field [node key text]
  "Setzt ein Feld des Knotens (neue Teile; die alten bleiben unberührt)."
  (let [parts []]
    (var done false)
    (each [_ part (ipairs node.parts)]
      (if (= part.key key)
          (do (table.insert parts {:sep part.sep :raw (.. key "=" text) : key :value text}) (set done true))
          (table.insert parts part)))
    (when (not done) (table.insert parts {:sep " " :raw (.. key "=" text) : key :value text}))
    (set node.parts parts)
    (set node.changed true)))

(fn constant-node [constant]
  "Art und Felder eines Knotens, der einen festen Wert trägt, oder nil und Grund."
  (let [value constant.value
        in-range (fn [low high items] (accumulate [ok true _ item (ipairs items) &until (not ok)]
                                        (and (>= item low) (<= item high))))]
    (if (= constant.vtype "color") (values "color" [["color" constant.text]])
        (= constant.vtype "vector")
        (if (in-range -16 16 value)
            (values "combine-xyz" [["x" (format-number (. value 1))] ["y" (format-number (. value 2))]
                                   ["z" (format-number (. value 3))]])
            (values nil "erwartet je Achse -16 bis 16"))
        (and (>= value 0) (<= value 1)) (values "constant" [["value" constant.text]])
        (in-range -16 16 [value])
        (values "combine" [["x" constant.text] ["y" constant.text] ["z" constant.text] ["w" constant.text]])
        (values nil "erwartet -16 bis 16"))))

(fn settle-constants [graph pending]
  "Kabel mit festem Wert: als Feld des Ziels, wenn sein Eingang eines trägt und der Wert passt (wie von Hand), sonst
  aus einem Knoten mit diesem Wert (Name aus Aufruf und Eingang, je Name einer)."
  (each [_ wire (ipairs graph.wires)]
    (when (and (not wire.gone) wire.const)
      (let [constant wire.const
            (target port) (node-part wire.key)
            node (. graph.by-id target)
            input (and node (not node.gone) (catalog.input-of node.kind port))
            field (and input input.field (catalog.field-of node.kind input.field))]
        (if (and node node.gone) (set wire.gone true)
            (and field (not (catalog.field-problem field constant.value)))
            (do (with-field node input.field constant.text) (set wire.gone true))
            (let [known (. graph.by-id constant.hint)]
              (if known
                  (do (set wire.from constant.hint) (set wire.const nil) (set wire.changed true))
                  (let [(kind fields) (constant-node constant)]
                    (if (not kind)
                        (do (table.insert pending {:wire wire.key :node target :line wire.line
                                                   :reason (.. "fester Wert " constant.text ": " fields)})
                            (set wire.gone true))
                        ;; Knoten fester Werte zählen zur Grenze der eingebetteten Knoten.
                        (>= graph.embedded MAX-NODES)
                        (do (table.insert pending {:wire wire.key :node target :line wire.line
                                                   :reason (.. "mehr als " MAX-NODES " eingebettete Knoten (fester Wert "
                                                               constant.hint ")")})
                            (set wire.gone true))
                        (do (set graph.embedded (+ graph.embedded 1))
                            (add-node graph {:id constant.hint :kind kind :line wire.line :trace (or wire.trace "")
                                             :owner (top-call constant.hint)
                                             :parts (icollect [_ [key text] (ipairs fields)]
                                                      {:sep " " :raw (.. key "=" text) : key :value text})})
                            (set wire.from constant.hint) (set wire.const nil) (set wire.changed true)))))))))))

;;; Bilder als Kabel: texture → sample.image

(local TEXTURE-FIELDS {"path" true "space" true "name" true})

(fn take-texture [sample texture]
  "Setzt Pfad, Farbraum und Name des texture in sample ein; die eigenen Felder des sample gelten dann nicht (neue
  Teile, die alten bleiben unberührt)."
  (let [parts (icollect [_ part (ipairs sample.parts)]
                (when (not (and part.key (. TEXTURE-FIELDS part.key))) part))]
    (each [_ part (ipairs texture.parts)]
      (when (and part.key (. TEXTURE-FIELDS part.key))
        (table.insert parts {:sep " " :raw part.raw :key part.key :value part.value})))
    (set sample.parts parts)
    (set sample.changed true)))

(fn settle-textures [graph pending]
  "Jedes Kabel aus einem Knoten texture (auch durch Eingänge image von Gruppen hindurch, die das Einbetten schon
  aufgelöst hat) setzt Pfad, Farbraum und Name in das erreichte sample und fällt weg; jedes andere Ziel ist ein Fehler
  am Kabel. Danach fallen alle Knoten texture weg: Die Übersetzung sieht nur sample mit Feldern, wie von Hand."
  (let [textures (icollect [_ node (ipairs graph.nodes)] (when (and (= node.kind "texture") (not node.gone)) node))]
    (when (> (length textures) 0)
      (each [_ wire (ipairs graph.wires)]
        (let [source (and (not wire.gone) wire.from (. graph.by-id wire.from))]
          (when (and source (= source.kind "texture") (not source.gone))
            (let [(target port) (node-part wire.key)
                  node (. graph.by-id target)
                  ;; Kam das Bild durch den Ausgang einer Gruppe, nennt der Grund den Weg (wire.through).
                  fail (fn [reason]
                         (table.insert pending {:wire wire.key :node target :line wire.line :via wire :texture true
                                                :reason (.. (or wire.through "") reason)}))]
              (if source.bad (fail (.. "Der Knoten " wire.from " gilt nicht"))
                  ;; Durch einen Gruppeneingang, der kein Bild ist (Zahl, Farbe, Vektor).
                  wire.blocked (fail TEXTURE-TARGET)
                  (and node (not node.gone) (= node.kind "sample") (= port "image"))
                  (when (not node.bad) (take-texture node source))
                  (fail TEXTURE-TARGET))
              (set wire.gone true)))))
      (each [_ node (ipairs textures)]
        (tset graph.textures node.id (if node.bad :bad :live))
        (set node.gone true)))))

;;; Schalter beim Übersetzen

(fn switch-name [node]
  (let [text (field-text node.parts "name")] (if (and text (not= text "")) text "switch")))

(fn param-name [node]
  "Der Name, den ein Knoten des Materials in den Namensraum der Parameter trägt (Zahl, Farbe, Bild, Schalter), und
  seine Art als Wort für Meldungen; sonst nil."
  (case node.kind
    "param" (values (or (field-text node.parts "name") "value") "Zahl")
    "param-color" (values (or (field-text node.parts "name") "color") "Farbe")
    "switch" (values (switch-name node) "Schalter")
    (where (or "sample" "texture")) (let [name (field-text node.parts "name")]
                                      (when (and name (not= name "")) (values name "Bild")))
    _ nil))

(fn remove-node [graph node]
  "Ein Knoten fällt weg samt Kabeln von und zu ihm (die Zeile steht nicht im eingebetteten Dokument)."
  (set node.gone true)
  (each [_ wire (ipairs graph.wires)]
    (when (or (= wire.from node.id) (= (node-part wire.key) node.id)) (set wire.gone true))))

(fn resolve-switches [graph document]
  "Legt jeden Schalter fest (Zeile `param <name>=true|false` des zusammengelegten Dokuments, sonst value): Kabel aus ihm
  kommen aus der Quelle des gewählten Eingangs (ohne Kabel dort ein fester Wert 0), Knoten, die nur der andere Eingang
  liest, fallen weg (graph.dead). Vor dem Einbetten: Tote Aufrufe betten nicht ein, tote Knoten melden nichts und
  zählen nicht gegen Grenzen. Ein Name in zwei Arten (Zahl, Farbe, Bild, Schalter) ist ein Fehler am zweiten Knoten."
  (let [switches (icollect [_ node (ipairs graph.nodes)] (when (and (= node.kind "switch") (not node.gone)) node))]
    (when (> (length switches) 0)
      (let [line (mt.line-of document "param")
            line (when (and line (not line.bad)) line)
            told {}
            first-of {}
            names {}]
        ;; Namensraum in Zeilenfolge: der zweite Knoten eines Namens in einer anderen Art ist der Fehler.
        (each [_ node (ipairs graph.nodes)]
          (when (not node.bad)
            (let [(name kind) (param-name node)
                  first (and name (. first-of name))]
              (if (not name) nil
                  (not first) (tset first-of name {: kind : node})
                  (and (not= first.kind kind) (or (= kind "Schalter") (= first.kind "Schalter")))
                  (do (add-error graph {:node node.id :line node.line
                                        :reason (.. "Parameter " name " steht schon als " first.kind " im Material")})
                      (remove-node graph node)
                      (tset graph.failed node.id true))))))
        (each [_ node (ipairs switches)]
          (if node.bad
              (do (tset names (switch-name node) true)
                  (each [_ wire (ipairs graph.wires)]
                    (when (and (not wire.gone) (= wire.from node.id))
                      (wire-error graph wire (.. "Der Knoten " node.id " gilt nicht"))))
                  (remove-node graph node)
                  (tset graph.failed node.id true))
              (not node.gone)
              (let [name (switch-name node)
                    given (and line (mt.value-at document "param" name))
                    own (mt.typed (or (field-text node.parts "value") "false"))]
                (tset names name true)
                (when (and (not= given nil) (not= (type given) :boolean) (not (. told name)))
                  (tset told name true)
                  (add-error graph {:line line.number :reason (.. "param " name ": erwartet true oder false")}))
                (let [value (if (= (type given) :boolean) given (= own true))
                      pick (fn [port] (let [wire (wire-at graph (.. node.id "." port))]
                                        (when wire {:from wire.from :from-port wire.from-port :const wire.const})))]
                  (set node.value value)
                  (set node.chosen (pick (if value "true" "false")))
                  (set node.other (pick (if value "false" "true")))))))
        (let [switch-of (fn [id] (let [node (. graph.by-id id)]
                                   (when (and node (= node.kind "switch") (not node.gone)) node)))
              resolved (icollect [_ node (ipairs switches)] (when (not node.gone) node))
              limit (+ 1 (length graph.nodes))]
          ;; Kabel in Schalter fallen weg; die Quellen merkt der Schalter (chosen, other).
          (each [_ node (ipairs resolved)]
            (each [_ wire (ipairs graph.wires)]
              (when (= (node-part wire.key) node.id) (set wire.gone true))))
          ;; Kabel aus einem Schalter: aus der Quelle seines gewählten Eingangs, durch Ketten von Schaltern hindurch.
          (fn follow [start]
            "Die Quelle nach allen Schaltern ab start ({:from :from-port}) und ob ein Kreis dazwischen liegt."
            (var source start)
            (var steps 0)
            (while (and source source.from (switch-of source.from) (<= steps limit))
              (set steps (+ steps 1))
              (set source (. (switch-of source.from) :chosen)))
            (values source (> steps limit)))
          (each [_ node (ipairs resolved)]
            (let [(source cycle) (follow node.chosen)]
              (set node.final (if cycle {:cycle true} source))))
          (each [_ wire (ipairs graph.wires)]
            (when (and (not wire.gone) wire.from (switch-of wire.from))
              (let [(source cycle) (follow {:from wire.from :from-port wire.from-port})]
              (if cycle (wire-error graph wire "Schalter im Kreis")
                  (or (not source) (and (not source.from) (not source.const)))
                  (do (set wire.const {:value 0 :text "0" :vtype "number" :hint (top-call wire.from)})
                      (set wire.from nil) (set wire.from-port nil) (set wire.changed true))
                  source.const (do (set wire.const source.const) (set wire.from nil) (set wire.from-port nil)
                                   (set wire.changed true))
                  (do (set wire.from source.from) (set wire.from-port source.from-port) (set wire.changed true))))))
          ;; Tote Knoten: was nur der nicht gewählte Eingang liest (rückwärts von seiner Quelle aus, durch Schalter).
          (let [into {}
                candidate {}
                order []
                dead {}]
            (each [_ wire (ipairs graph.wires)]
              (when (and (not wire.gone) wire.from)
                (let [target (node-part wire.key)]
                  (when (not (. into target)) (tset into target []))
                  (table.insert (. into target) wire))))
            (var seed nil)
            (set seed (fn [id]
                        (let [node (. graph.by-id id)
                              switch (switch-of id)]
                          (if (not node) nil
                              switch (when (not (. candidate id))
                                       (tset candidate id true)
                                       (each [_ source (ipairs [switch.chosen switch.other])]
                                         (when (and source source.from) (seed source.from))))
                              (not (. candidate id))
                              (do (tset candidate id true)
                                  (table.insert order node)
                                  (each [_ wire (ipairs (or (. into id) []))] (seed wire.from)))))))
            (each [_ node (ipairs resolved)]
              (when (and node.other node.other.from) (seed node.other.from)))
            (var changed true)
            (while changed
              (set changed false)
              (each [_ node (ipairs order)]
                (when (not (. dead node.id))
                  (let [alive (accumulate [hit false _ wire (ipairs graph.wires) &until hit]
                                (and (not wire.gone) (= wire.from node.id)
                                     (not (. dead (node-part wire.key)))))]
                    (when (not alive) (tset dead node.id true) (set changed true))))))
            (each [_ node (ipairs order)]
              (when (. dead node.id)
                (remove-node graph node)
                (table.insert graph.dead node.id))))
          ;; Der Schalter selbst fällt weg; ein fester Wert 0 trägt seinen Namen (settle-constants).
          (each [_ node (ipairs resolved)]
            (tset graph.switched node.id (or node.final {:const {:value 0 :vtype "number" :text "0" :hint node.id}}))
            (set node.gone true)
            (tset graph.by-id node.id nil)))
        (table.sort graph.dead)
        (set graph.switch-names names)))))

(fn quiet-params [graph]
  "Namen der Parameter (Zahl, Farbe, Bild), deren Knoten alle tot sind: Ein Wert der Zeile `param` für sie ist keine
  Meldung (wie Unreal: blendet sie aus, Werte bleiben)."
  (let [alive {}
        quiet {}]
    (each [_ node (ipairs graph.nodes)]
      (when (not node.gone)
        (let [name (param-name node)] (when name (tset alive name true)))))
    (each [_ id (ipairs graph.dead)]
      (let [node (. graph.by-id id)
            name (and node (param-name node))]
        (when (and name (not (. alive name))) (tset quiet name true))))
    quiet))

(fn break-cycles [graph pending]
  "Ein Kreis im eingebetteten Graphen (etwa über ein gedachtes Kabel): Das schließende Kabel fällt weg, mit Grund."
  (let [into {}
        seen {}]
    (each [_ wire (ipairs graph.wires)]
      (when (and (not wire.gone) wire.from)
        (let [target (node-part wire.key)]
          (when (not (. into target)) (tset into target []))
          (table.insert (. into target) wire))))
    (var visit nil)
    (set visit (fn [id]
                 (tset seen id :open)
                 (each [_ wire (ipairs (or (. into id) []))]
                   (when (not wire.gone)
                     (case (. seen wire.from)
                       :open (do (table.insert pending {:wire wire.key :node id :line wire.line
                                                        :reason (.. "wire: " wire.from " nach " wire.key " schließt einen Kreis")})
                                 (set wire.gone true))
                       nil (visit wire.from)
                       _ nil)))
                 (tset seen id :done)))
    (each [_ wire (ipairs graph.wires)]
      (let [target (node-part wire.key)]
        (when (and (not wire.gone) (not (. seen target))) (visit target))))))

(fn new-line [document parts fields]
  (let [line {:kind :line :number fields.number :ending document.ending :indent "" :tail "" : parts
              :text (table.concat (icollect [_ part (ipairs parts)] (.. part.sep part.raw)))}]
    (each [key value (pairs fields)] (tset line key value))
    line))

(fn node-line [document node]
  (let [parts [{:sep "" :raw "node" :value "node"} {:sep " " :raw node.id :value node.id}
               {:sep " " :raw node.kind :value node.kind}]]
    (each [_ part (ipairs node.parts)]
      (when part.key (table.insert parts part)))
    (new-line document parts {:name "node" :key node.id :node-kind node.kind :bad node.bad :number node.line})))

(fn wire-line [document wire]
  (let [source (if wire.from-port (.. wire.from "." wire.from-port) wire.from)]
    (new-line document [{:sep "" :raw "wire" :value "wire"} {:sep " " :raw source :value source}
                        {:sep " " :raw wire.key :value wire.key}]
              {:name "wire" :key wire.key :from wire.from :from-port wire.from-port :number wire.line})))

(fn emit [document graph]
  "Die Zeilen des eingebetteten Dokuments: unveränderte Zeilen als dieselben Objekte, an der Stelle eines Aufrufs
  seine Knoten und Kabel, geänderte Zeilen neu; Kabel ohne Zeile (gedachtes Kabel) am Ende."
  (let [lines []
        by-source {}
        done {}]
    (each [_ node (ipairs graph.nodes)] (when node.source (tset by-source node.source node)))
    (each [_ wire (ipairs graph.wires)] (when wire.source (tset by-source wire.source wire)))
    (fn owned [id]
      (each [_ node (ipairs graph.nodes)]
        (when (and (= node.owner id) (not node.gone) (not (. done node)))
          (tset done node true)
          (table.insert lines (node-line document node))))
      (each [_ wire (ipairs graph.wires)]
        (when (and (= wire.owner id) (not wire.gone) (not (. done wire)))
          (tset done wire true)
          (table.insert lines (wire-line document wire)))))
    (each [_ line (ipairs document.lines)]
      (let [record (. by-source line)]
        (if (not record) (table.insert lines line)
            (do (tset done record true)
                (if (= line.name "node")
                    (if (or (. graph.spliced record.id) (. graph.failed record.id)) (owned record.id)
                        record.gone nil
                        record.changed (table.insert lines (node-line document record))
                        (table.insert lines line))
                    (if record.gone nil
                        record.changed (table.insert lines (wire-line document record))
                        (table.insert lines line)))))))
    (each [_ node (ipairs graph.nodes)]
      (when (and (not node.gone) (not (. done node))) (table.insert lines (node-line document node))))
    (each [_ wire (ipairs graph.wires)]
      (when (and (not wire.gone) (not (. done wire))) (table.insert lines (wire-line document wire))))
    (let [copy (collect [key value (pairs document)] key value)]
      (set copy.lines lines)
      copy)))

(fn without-switch-names [document graph]
  "Die Zeile `param` der Kopie ohne Schalternamen (die Zeile des Dokuments bleibt unberührt); ohne verbliebene Felder
  fällt sie weg."
  (when graph.switch-names
    (let [lines []]
      (each [_ line (ipairs document.lines)]
        (if (and (= line.name "param") (not line.bad)
                 (accumulate [hit false _ part (ipairs line.parts) &until hit]
                   (and part.key (. graph.switch-names part.key))))
            (let [parts (icollect [_ part (ipairs line.parts)]
                          (when (not (and part.key (. graph.switch-names part.key))) part))]
              (when (> (length parts) 1)
                (table.insert lines (new-line document parts {:name "param" :number line.number}))))
            (table.insert lines line)))
      (set document.lines lines)))
  document)

(fn check-group-outputs [graph domain]
  "Merkt ungültige Musterausgänge nach Quelle und das ursprüngliche Kabel jeder betroffenen Gruppenebene."
  (let [problems {}
        errors []]
    (each [_ wire (ipairs graph.group-output-wires)]
      (let [source (final-source graph wire)
            port (and source source.from-port)]
        (when port
          (let [node (. graph.by-id source.from)
                reason (and node (not node.gone)
                            (mg.image-output-problem domain
                              {:kind node.kind :bad node.bad :spec (. catalog.by-kind node.kind) :line {:parts node.parts}}
                              port))]
            (when reason
              (tset problems (.. source.from "." port) reason)
              (table.insert errors {:wire wire.key :node (node-part wire.key) : reason}))))))
    (set graph.group-output-problems problems)
    (set graph.group-output-errors errors)))

(fn group-output-problem [graph source]
  (when (and source source.from source.from-port)
    (. graph.group-output-problems (.. source.from "." source.from-port))))

(fn has-calls? [document]
  "Ob das Dokument einen gültigen Aufruf einer Knotengruppe trägt."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (and (= line.name "node") (= line.node-kind "nodegroup") (not line.bad))))

(fn has-textures? [document]
  "Ob das Dokument einen Knoten texture trägt (auch einen ungültigen: Kabel aus ihm meldet das Einbetten)."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (and (= line.name "node") (= line.node-kind "texture") (not= line.key nil))))

(fn has-switches? [document]
  "Ob das Dokument einen Schalter trägt (auch einen ungültigen: Kabel aus ihm meldet das Einbetten)."
  (accumulate [found false _ line (ipairs document.lines) &until found]
    (and (= line.name "node") (= line.node-kind "switch") (not= line.key nil))))

(fn expand [document read options]
  "Das Dokument mit eingebetteten Gruppen. Ohne gültigen Aufruf {:document document :identical true} (dasselbe
  Objekt); sonst {:document kopie :errors [im Material] :pending [vor der Rückabbildung] :groups [Pfade] :graph …}.
  options.extra {:from :from-port :to} ist das gedachte Kabel: Es steht vor dem Einbetten im Graphen."
  (if (not (or (has-calls? document) (has-textures? document) (has-switches? document)))
      {: document :identical true :errors [] :groups []}
      (let [opts (or options {})
            ctx {: read :documents {} :flat {} :seen {} :groups [] :previews (or opts.previews opts.level)}
            graph (graph-of document)
            pending []]
        (when opts.extra
          (let [wire (wire-at graph opts.extra.to)]
            (if wire
                (do (set wire.from opts.extra.from) (set wire.from-port opts.extra.from-port) (set wire.changed true)
                    ;; Wie material_graph: Das gedachte Kabel hat keine Zeile.
                    (set wire.line nil))
                (table.insert graph.wires {:key opts.extra.to :from opts.extra.from :from-port opts.extra.from-port
                                           :trace "" :extra true}))))
        ;; Schalter vor dem Einbetten: Tote Aufrufe betten nicht ein und melden nichts.
        (resolve-switches graph document)
        (embed-calls ctx graph [])
        (settle-textures graph pending)
        (settle-constants graph pending)
        (break-cycles graph pending)
        (check-group-outputs graph (mg.effective-domain document opts.domain))
        {:document (without-switch-names (emit document graph) graph) : graph :errors graph.errors : pending
         :groups ctx.groups :quiet (quiet-params graph)})))

;;; Übersetzen mit Rückabbildung

(fn local-names [graph reason]
  "Eingebettete Namen im Grund (`v/t/bad`) als Name in der Gruppe mit ihrer Stelle (`bad (in.nodegroup:3)`)."
  (reason:gsub "[%w_-]+/[%w_/-]*[%w_-]"
               (fn [name]
                 (let [node (. graph.by-id name)
                       short (name:match "([^/]+)$")
                       place (and node node.trace (accumulate [last nil spot (node.trace:gmatch "%(([^()]-:%d+)%)")] spot))]
                   (if (not node) nil
                       place (.. short " (" place ")")
                       short)))))

(fn map-error [ex raw]
  "Ein Fehler der Übersetzung des eingebetteten Dokuments als Fehler im Material."
  (let [graph ex.graph
        entry (let [copy (collect [key value (pairs raw)] key value)]
                (set copy.reason (pick-values 1 (local-names graph raw.reason)))
                (set copy.via nil)
                (set copy.texture nil)
                copy)
        (target) (and entry.wire (node-part entry.wire))
        ;; :via: das Kabel selbst, wenn es schon weggefallen ist (wire-at findet es dann nicht).
        cable (and target (or raw.via (wire-at graph entry.wire)))
        wire (and cable (target:find "/" 1 true) cable)
        node (and (not wire) entry.node (entry.node:find "/" 1 true) (. graph.by-id entry.node))]
    (when (and cable cable.through (= raw.reason (group-output-problem graph cable)))
      (set entry.reason (.. cable.through entry.reason)))
    (if wire
        (if wire.outer
            (let [outer (accumulate [found nil _ item (ipairs graph.wires) &until found]
                          (when (and item.source (= item.key wire.outer)) item))]
              {:wire wire.outer :node (node-part wire.outer) :line (and outer outer.line)
               :reason (.. (or wire.trace "") entry.reason)})
            {:node wire.owner :line wire.line :reason (.. (or wire.trace "") entry.reason)})
        node {:node node.owner :line node.line :reason (.. (or node.trace "") entry.reason)}
        (and entry.node (entry.node:find "/" 1 true))
        {:node (top-call entry.node) :line entry.line :reason entry.reason}
        (do
          ;; Grenze des Materials: Der Verursacher heißt wie sein Aufruf im Material; sein Weg durch die Gruppen steht
          ;; nicht im Satz, sondern in :owner-trace (beides nur für error-key).
          (when (and entry.owner (entry.owner:find "/" 1 true))
            (let [found (. graph.by-id entry.owner)]
              (set entry.owner (if found found.owner (top-call entry.owner)))
              (set entry.owner-trace (and found found.trace))))
          entry))))

(fn texture-problems [ex]
  "Die Fehler der Knoten texture (falsches Ziel, ungültige Quelle) eines Ergebnisses von expand, wie im
  Material (Rückabbildung)."
  (icollect [_ entry (ipairs (or ex.pending []))]
    (when entry.texture
      (let [mapped (map-error ex entry)]
        (set mapped.texture nil)
        mapped))))

(fn call-class [graph call classes]
  (var image (not= nil (next call.outputs)))
  (var vertex false)
  (var invalid false)
  (each [_ source (pairs call.outputs)]
    (let [final (final-source graph source)
          found (and final final.from (. classes final.from))]
      (when (group-output-problem graph final) (set invalid true))
      (when (not= found :image) (set image false))
      (when (= found :vertex) (set vertex true))))
  (if invalid :bad vertex :vertex image :image :live))

(fn remap [out ex]
  (let [errors []
        seen {}
        add (fn [entry]
              (let [key (.. (tostring entry.wire) "|" (tostring entry.node) "|" (tostring entry.line) "|" (tostring entry.owner) "|"
                             (tostring entry.owner-trace) "|" entry.reason)]
                (when (not (. seen key))
                  (tset seen key true)
                  (table.insert errors entry))))
        classes {}
        graph ex.graph]
    (each [_ entry (ipairs ex.errors)]
      (add (collect [key value (pairs entry)] (when (not= key :inner) (values key value)))))
    (each [_ entry (ipairs ex.pending)] (add (map-error ex entry)))
    (each [_ entry (ipairs out.errors)] (add (map-error ex entry)))
    (when out.notes (set out.notes (icollect [_ entry (ipairs out.notes)] (map-error ex entry))))
    (each [id class (pairs out.classes)]
      (when (not (id:find "/" 1 true)) (tset classes id class)))
    ;; Klasse des Aufrufs: ein Bild, wenn jeder Ausgang aus einem Bildknoten kommt; Eckpunkt mit wind; sonst live
    ;; (auch mit festen Werten).
    (each [id call (pairs graph.spliced)]
      (tset classes id (call-class graph call out.classes)))
    (each [id (pairs graph.failed)] (tset classes id :bad))
    ;; Knoten texture des Materials: eingesetzt in ihre sample, wirken also wie diese (live).
    (each [id class (pairs graph.textures)]
      (when (not (id:find "/" 1 true)) (tset classes id class)))
    (set out.errors errors)
    ;; Schalter: Klasse der gewählten Quelle; ohne Kabel der feste Wert 0 unter seinem Namen, live.
    (each [id source (pairs graph.switched)]
      (let [final (if source.from (final-source graph source) source)
            class (and final final.from (or (. classes final.from) (. out.classes final.from)))]
        ;; Ein Kreis nur aus Schaltern hat keine Quelle: ungültig.
        (tset classes id (if source.cycle :bad (or class (. out.classes id) :live)))))
    (set out.classes classes)
    (set out.groups ex.groups)
    (set out.dead graph.dead)
    (set out.switches (let [list (icollect [name (pairs (or graph.switch-names {}))] name)]
                        (table.sort list)
                        list))
    ;; Namen der Parameter, deren Knoten alle tot sind: Komponente und Namens-API schweigen dazu wie
    ;; die Zeile param der Datei.
    (set out.quiet (let [list (icollect [name (pairs (or ex.quiet {}))] name)]
                     (table.sort list)
                     list))
    out))

(fn local-name [prefix name]
  "Der Name in der Gruppe einer Ebene: `verw/b1/n` unter dem Vorsatz `verw/` ist `b1` (ein verschachtelter
  Aufruf), `verw/n` ist `n`; außerhalb des Vorsatzes nil."
  (when (and (= (type name) :string) (= (name:sub 1 (length prefix)) prefix))
    (let [rest (name:sub (+ (length prefix) 1))]
      (when (not= rest "") (or (rest:match "^([^/]+)/") rest)))))

(fn level-of [raw ex prefix]
  "Fehler und Klassen der Knoten einer Ebene (Editor): was die Übersetzung des eingebetteten Dokuments an
  Knoten und Kabeln unter prefix meldet, mit den Namen der Gruppe. Ein Kabel heißt wie in der Gruppe (`n.a`), wenn
  sein Ziel ein Knoten der Ebene ist; ein Fehler tiefer (verschachtelter Aufruf) steht an dessen Aufrufknoten. Was
  weder Knoten noch Kabel nennt (Grenze des Materials, :scope), steht in jeder Ebene ohne Ort."
  (let [errors []
        classes {}
        seen {}
        add (fn [entry]
              (let [wire-target (and entry.wire (node-part entry.wire))
                    wire-node (and wire-target (local-name prefix wire-target))
                    nested (and wire-node (not= (.. prefix wire-node) wire-target))
                    node (or (and wire-node (not nested) wire-node) (local-name prefix entry.node) wire-node)
                    wire (and wire-node (not nested) (.. wire-node "." (select 2 (node-part entry.wire))))]
                (when (or node (not (or entry.node entry.wire)))
                  (let [item {: wire : node :scope entry.scope :owner (local-name prefix entry.owner)
                              :reason (pick-values 1 (local-names ex.graph entry.reason))}
                        key (.. (tostring wire) "|" (tostring node) "|" (tostring item.owner) "|" item.reason)]
                    (when (not (. seen key))
                      (tset seen key true)
                      (table.insert errors item))))))]
    (each [_ entry (ipairs ex.pending)] (add entry))
    (each [_ entry (ipairs raw.errors)] (add entry))
    (each [_ entry (ipairs ex.graph.group-output-errors)] (add entry))
    ;; Fehler des Einbettens an verschachtelten Aufrufen (fehlende Gruppe, Feld ohne Eingang …): an dem Knoten, der auf
    ;; dieser Ebene liegt.
    (each [_ entry (ipairs ex.errors)]
      (each [_ item (ipairs (or entry.inner []))]
        (let [own (or (and item.wire (node-part item.wire)) item.node)
              name (local-name prefix own)]
          (when (and name (= (.. prefix name) own)) (add item)))))
    (each [id class (pairs raw.classes)]
      (let [name (local-name prefix id)]
        (when (and name (= (.. prefix name) id)) (tset classes name class))))
    (each [id call (pairs (or ex.graph.preview-calls {}))]
      (let [name (local-name prefix id)]
        (when (and name (= (.. prefix name) id))
          (tset classes name (call-class ex.graph call raw.classes)))))
    {: errors : classes}))

(fn call-preview [emit ex id port size]
  (let [chosen (. ex.graph.switched id)
        call (?. ex.graph :preview-calls id)
        start (if call (. call.outputs (or port call.first))
                  (and chosen (or chosen.from chosen.const)) chosen
                  {:from id :from-port port})
        source (final-source ex.graph start)
        switched (and source source.from (. ex.graph.switched source.from))
        final (if (and switched (or switched.from switched.const)) (final-source ex.graph switched) source)]
    (when (and final (not (group-output-problem ex.graph final)))
      (if final.const
          ;; Ein durchgereichter fester Gruppeneingang kann beim Einbetten direkt in ein Feld wandern.
          (let [c final.const v c.value
                color (if (= :table (type v)) [(. v 1) (. v 2) (. v 3) 1] [v v v 1])]
            {:program {:stage :fragment :constants [color] :code [[:const 0 :to 0]] :outputs [[:albedo 0]]}
             :channel (if (= c.vtype :number) :value :color) :output (or port (and call call.first) :out)})
          final.from (emit final.from final.from-port size)))))

(fn compile [document read options]
  "Wie material_graph.compile (gleiche options), mit eingebetteten Knotengruppen; dazu out.groups (besuchte Pfade samt
  fehlendem Glied), out.dead (Knoten des Materials, die ein Schalter entfernt hat) und out.switches (Namen der
  Schalter). Ohne Aufruf, Textur und Schalter genau material_graph.compile.
  options.level (Editor): ein Vorsatz wie `verw/` oder `verw/b1/`; dann nennt out.level {:errors :classes} die
  Knoten und Kabel dieser Ebene mit den Namen ihrer Gruppe (level-of)."
  (let [opts (or options {})
        ex (expand document read opts)]
    (if (and ex.identical (not opts.level)) (mg.compile document opts)
        ex.identical (let [copy (collect [key value (pairs opts)] key value)]
                       (set copy.level nil)
                       (let [out (mg.compile document copy)]
                         (set out.level {:errors (icollect [_ entry (ipairs out.errors)]
                                                   (when (not (or entry.node entry.wire)) entry))
                                         :classes {}})
                         out))
        (let [inner (collect [key value (pairs opts)] key value)]
          ;; Ein beschädigter Gruppenaufruf darf keinen unvollständigen Ersatzplan veröffentlichen.
          (local group-error (or (?. ex :errors 1) (?. ex :pending 1) (?. ex :graph :group-output-errors 1)))
          (when group-error (set inner.images false) (set inner.plan false))
          (set inner.extra nil)
          (set inner.level nil)
          (set inner.quiet-params ex.quiet)
          (let [raw (mg.compile ex.document inner)
                level (when opts.level (level-of raw ex opts.level))
                out (remap raw ex)]
            (when (and group-error opts.plan) (set out.plan-problem group-error.reason))
            (when out.preview-source
              (let [emit out.preview-source]
                (set out.preview-source (fn [id port size] (call-preview emit ex id port size)))))
            (set out.level level)
            out)))))

(fn call-source [ex id port]
  "Die Quelle des Ausgangs port (nil: der erste) eines eingebetteten Aufrufs, oder nil."
  (let [call (. ex.graph.spliced id)
        source (and call (. call.outputs (or port call.first)))]
    (final-source ex.graph source)))

(fn node-recipe [document read id size expanded]
  "Wie material_graph.node-recipe (Rezept und Kanal); für einen Aufruf das Kleinbild seines ersten Ausgangs. expanded: das Ergebnis von
  (expand document read) für viele Knoten desselben Stands (einmal je Aufbau der Fläche statt je Knoten)."
  (let [ex (or expanded (expand document read))]
    (if ex.identical (mg.node-recipe document id size)
        ;; Ein Schalter zeigt seine gewählte Quelle; ohne Kabel dort den festen Wert unter seinem Namen.
        (and (. ex.graph.switched id) (. ex.graph.switched id :from))
        (node-recipe document read (. ex.graph.switched id :from) size ex)
        (. ex.graph.spliced id) (let [source (call-source ex id nil)]
                                  (when (and source source.from (not (group-output-problem ex.graph source)))
                                    (mg.node-recipe ex.document source.from size)))
        (mg.node-recipe ex.document id size))))

(fn node-program [document read id port expanded]
  "Wie material_graph.node-program; für einen Aufruf das Programm des Ausgangs port (Vorgabe der erste). expanded wie
  bei node-recipe."
  (let [ex (or expanded (expand document read))]
    (if ex.identical (mg.node-program document id port)
        (and (. ex.graph.switched id) (. ex.graph.switched id :from))
        (let [source (. ex.graph.switched id)] (node-program document read source.from source.from-port ex))
        (. ex.graph.spliced id) (let [source (call-source ex id port)]
                                  (when (and source source.from (not (group-output-problem ex.graph source)))
                                    (mg.node-program ex.document source.from source.from-port)))
        (mg.node-program ex.document id port))))

(fn text-reader [text-of]
  "Ein Leser für expand und compile aus (fn [pfad] text | nil, grund) (Platte, offene Fassung im Editor); jede Gruppe
  wird je Leser einmal gelesen. Nach einer Änderung auf der Platte einen neuen Leser nehmen."
  (let [cache {}]
    (fn [path]
      (let [known (. cache path)]
        (if known (values known.document known.reason)
            (let [(text cause) (text-of path)
                  (document reason) (if text (mt.read-text text path {:format :nodegroup})
                                        (values nil (or cause "fehlt")))]
              (tset cache path {: document : reason})
              (values document reason)))))))

{: compile : expand : node-recipe : node-program : text-reader : has-calls? : has-textures? : texture-problems
 : MAX-DEPTH : MAX-NODES}
