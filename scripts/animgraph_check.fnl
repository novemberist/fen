;; Prüfung eines Animationsgraphen (Dokument aus animgraph_text.fnl), ohne Engine: Arten der Knoten und ihre Felder,
;; Verweise auf Blöcke, Zustände, Knoten und Parameter, Kreise (Blöcke und Kabel), Bedingungen. Ergebnis ist das
;; Modell (nur gültige Zeilen) und je Fund eine Meldung „datei:zeile: Grund“ in der gewählten Sprache; eine
;; gemeldete Zeile wirkt nicht.
;;
;;   (local check (require :animgraph_check))
;;   (local (model issues) (check.run document))   ; issues: [{:line n :key :args :text}]
(local at (require :animgraph_text))
(local conditions (require :animgraph_conditions))
(local say at.say)

;;; Knotensatz
;;
;; :inputs Eingänge mit Pose (je einer ein Kabel), :numbers Zahleneingänge (Feld gleichen Namens, Zahl oder Parameter,
;; oder eine Zeile value), :fields Feld → Art, :needs Pflichtfelder, :points 1 oder 2 (Mischraum: Punkte mit at).
(local kinds
  {:clip {:inputs [] :fields {:clip :clips :loop :bool :speed :numparam :at :param-number :range :pair} :needs [:clip]}
   :mix {:inputs [:a :b] :numbers [:weight] :fields {:weight :numparam}}
   :mask {:inputs [:base :layer] :numbers [:weight] :fields {:root :bone :except :bones :weight :numparam :fade :time}
          :needs [:root]}
   :add {:inputs [:base :add] :numbers [:weight] :fields {:weight :numparam}}
   :blend1d {:inputs [] :fields {:input :param-number :sync :bool} :needs [:input] :points 1}
   :blend2d {:inputs [] :fields {:input :param-pair :sync :bool} :needs [:input] :points 2}
   :oneshot {:inputs [:base :shot] :optional {:shot true}
             :fields {:clip :clips :trigger :trigger :fade :time :fade-out :time :mask :bone} :needs [:trigger]}
   :speed {:inputs [:in] :numbers [:rate] :fields {:rate :numparam :pace :numparam :natural :natural}}
   :machine {:inputs [] :fields {:machine :machine} :needs [:machine]}
   :tilt {:inputs [:in] :numbers [:lean :pitch] :fields {:root :bone :lean :numparam :pitch :numparam} :needs [:root]}})

(local state-fields {:clip :clips :loop :bool :speed :numparam :at :param-number :range :pair :pace :numparam
                     :graph :graph :machine :machine})
(local transition-fields {:from :state-from :to :state-to :when :condition :after :after :event :text :fade :time
                          :sync :sync})
(local parameter-types {:number true :boolean true :choice true :trigger true})

(fn member? [list value]
  (accumulate [found false _ item (ipairs list) &until found] (= item value)))

(fn split-bar [text]
  "Teile eines Werts mit |, ohne leere."
  (icollect [piece (string.gmatch (.. text "|") "([^|]*)|")] (when (not= piece "") piece)))

;;; Sammeln der Meldungen

(fn new-run [document]
  {: document :issues [] :model {:parameters {} :parameter-order [] :blocks {} :block-order [] :main nil}})

(fn issue [run line key args]
  "Eine Meldung zur Zeile line (nil: zur Datei, Zeile 1); die Zeile gilt nicht."
  (when line (set line.bad true))
  (let [number (or (and line line.number (> line.number 0) line.number) 1)
        text (.. (tostring run.document.name) ":" number ": " (say key args))]
    (table.insert run.issues {:line number : key :args (or args {}) : text})))

;;; Werte

(fn typed-field [run line part value-type context]
  "Der Wert eines Felds nach seiner Art oder nil (dann ist gemeldet). context: {:block :kind}."
  (let [text part.value
        params run.model.parameters
        model run.model
        number (tonumber text)
        param-of (fn [name wanted]
                   (let [p (. params name)]
                     (if (not p) (do (issue run line :param_unknown {:field part.key :name name}) nil)
                         (and wanted (not= p.type wanted))
                         (do (issue run line :param_type {:field part.key :name name :type p.type :wanted wanted}) nil)
                         name)))]
    (case value-type
      :bool (if (= text "true") true (= text "false") false
                (do (issue run line :want_bool {:field part.key}) nil))
      :number (if number number (do (issue run line :want_number {:field part.key}) nil))
      :time (if (and number (>= number 0)) number
                (do (issue run line :want_time {:field part.key}) nil))
      :pair (let [list (at.numbers text)]
              (if (and list (= (length list) 2)) list
                  (do (issue run line :want_pair {:field part.key}) nil)))
      :numparam (if number {:value number}
                    (let [name (param-of text :number)] (when name {:param name})))
      :natural (if number {:value number}
                   (= text "input") {:input true}
                   (let [name (param-of text :number)] (when name {:param name})))
      :param-number (param-of text :number)
      :param-pair (let [names (icollect [piece (string.gmatch (.. text ",") "([^,]*),")] piece)]
                    (if (not= (length names) 2) (do (issue run line :want_param_pair {:field part.key}) nil)
                        (let [a (param-of (. names 1) :number)
                              b (and a (param-of (. names 2) :number))]
                          (when b [a b]))))
      :trigger (param-of text :trigger)
      :clips (let [names (split-bar text)]
               (if (= (length names) 0) (do (issue run line :want_clip {:field part.key}) nil) names))
      :bone (if (= text "") (do (issue run line :want_bone {:field part.key}) nil) text)
      :bones (let [names (split-bar text)]
               (if (= (length names) 0) (do (issue run line :want_bone {:field part.key}) nil) names))
      :text (if (= text "") (do (issue run line :want_text {:field part.key}) nil) text)
      :sync (if (= text "phase") text (do (issue run line :want_sync {:field part.key}) nil))
      :after (if (= text "end") text
                 (and number (>= number 0)) number
                 (do (issue run line :want_after {:field part.key}) nil))
      (where (or :graph :machine))
      (let [block (. model.blocks text)]
        (if (not block) (do (issue run line :block_unknown {:field part.key :name text}) nil)
            (not= block.kind value-type) (do (issue run line :block_kind {:name text :kind block.kind :wanted value-type}) nil)
            text))
      (where (or :state-from :state-to))
      (let [states context.states]
        (if (and (= text "*") (= value-type :state-from)) text
            (= text "*") (do (issue run line :to_any) nil)
            (not (. states text)) (do (issue run line :state_unknown {:name text :block context.block}) nil)
            text))
      :condition (let [(clauses key args) (conditions.parse text)]
                   (if (not clauses) (do (issue run line key args) nil)
                       (let [(problem args) (conditions.check-clauses clauses params)]
                         (if problem (do (issue run line problem args) nil) clauses))))
      _ nil)))

(fn read-fields [run line schema context skip]
  "Liest die Felder einer Zeile nach schema (Feld → Art); Wörter ohne Feld hinter den skip Positionswörtern sind eine
  Meldung. Liefert die Tabelle der Werte oder nil, wenn ein Wert nicht passt (dann ist gemeldet)."
  (let [found {}]
    (var good true)
    (each [index part (ipairs line.parts)]
      (when (> index (+ 1 skip))
        (if (not part.key) (do (issue run line :word_without_field {:word part.raw}) (set good false))
            (let [value-type (. schema part.key)]
              (if (not value-type) (do (issue run line :field_unknown {:field part.key :line line.name}) (set good false))
                  (let [value (typed-field run line part value-type context)]
                    (if (= value nil) (set good false) (tset found part.key value))))))))
    (when good found)))

;;; Erste Runde: Parameter, Köpfe, Namen

(fn read-parameter [run line]
  (let [words (at.words-of line)
        name (. words 1)
        kind (. words 2)
        rest [(. words 3) (. words 4)]
        p {: name :type kind : line}]
    (if (accumulate [found false _ part (ipairs line.parts) &until found] (not= part.key nil))
        (issue run line :parameter_fields)
        (not kind) (issue run line :parameter_type_missing {:name name})
        (not (. parameter-types kind)) (issue run line :parameter_type_unknown {:name name :type kind})
        (= kind "choice")
        (let [words-list (and (. rest 1) (icollect [w (string.gmatch (.. (. rest 1) ",") "([^,]*),")] w))]
          (if (or (not words-list) (< (length words-list) 1) (member? words-list ""))
              (issue run line :choice_words {:name name})
              (and (. rest 2) (not (member? words-list (. rest 2))))
              (issue run line :choice_default {:name name :word (. rest 2)})
              (. words 5) (issue run line :parameter_extra {:name name})
              (do (set p.words words-list) (set p.default (or (. rest 2) (. words-list 1))))))
        (. rest 2) (issue run line :parameter_extra {:name name})
        (= kind "number")
        (let [value (if (. rest 1) (tonumber (. rest 1)) 0)]
          (if (= value nil) (issue run line :parameter_default {:name name :type kind})
              (set p.default value)))
        (= kind "boolean")
        (let [text (or (. rest 1) "false")]
          (if (and (not= text "true") (not= text "false")) (issue run line :parameter_default {:name name :type kind})
              (set p.default (= text "true"))))
        (= kind "trigger")
        (if (. rest 1) (issue run line :parameter_extra {:name name}) (set p.default false)))
    (when (not= p.default nil)
      (tset run.model.parameters name p)
      (table.insert run.model.parameter-order name))))

(fn first-round [run]
  (let [model run.model]
    (each [_ line (ipairs run.document.lines)]
      (when (= line.kind :line)
        (if line.unknown (issue run line :line_unknown {:line line.name})
            (= line.name "parameter") (read-parameter run line)
            (or (= line.name "graph") (= line.name "machine"))
            (let [block {:kind (if (= line.name "graph") :graph :machine) :name line.key : line
                         :nodes {} :node-order [] :inputs {} :numbers {} :wires {} :wired {} :state-lines 0 :broken-ids {}
                         :states {} :state-order [] :transitions []}]
              (tset model.blocks line.key block)
              (table.insert model.block-order line.key)
              (when (and (= block.kind :graph) (not model.main)) (set model.main line.key)))
            (and (= line.name "node") line.block)
            (let [block (. model.blocks line.block)
                  kind-part (. line.parts 3)
                  first-field (and kind-part kind-part.key)
                  kind (if (and kind-part (not kind-part.key)) kind-part.value
                           (or (= first-field "clip") (= first-field "machine")) first-field
                           nil)]
              (when (or (not kind) (not (. kinds kind))) (tset block.broken-ids line.key true))
              (if (not kind) (issue run line :node_kind_missing {:id line.key})
                  (not (. kinds kind)) (issue run line :node_kind_unknown {:id line.key :kind kind})
                  (do (tset block.nodes line.key {:id line.key : kind : line :points [] :skip (if first-field 1 2)})
                      (table.insert block.node-order line.key))))
            (and (= line.name "state") line.block)
            (let [block (. model.blocks line.block)]
              (set block.state-lines (+ block.state-lines 1))
              (tset block.states line.key {:name line.key : line})
              (table.insert block.state-order line.key)))))))

;;; Zweite Runde: Felder, Kabel, Werte, Punkte, Übergänge, Lagen

(fn read-node [run block node]
  (let [schema (. kinds node.kind)
        line node.line
        fields (read-fields run line schema.fields {:block block.name} node.skip)]
    (if (not fields) (set node.broken true)
        (do
          (set node.fields fields)
          (each [_ need (ipairs (or schema.needs []))]
            (when (and (= (. fields need) nil) (not node.broken))
              (issue run line :field_missing {:id node.id :field need})
              (set node.broken true)))
          (when (and (= node.kind "speed") fields.rate (or fields.pace fields.natural))
            (issue run line :speed_both {:id node.id})
            (set node.broken true))
          (when (and (= node.kind "speed") (not fields.pace) fields.natural)
            (issue run line :speed_natural {:id node.id})
            (set node.broken true))))))

(fn port-kind [node port]
  "Was der Anschluss port von node ist: :pose, :number oder nil."
  (let [schema (. kinds node.kind)]
    (if (member? schema.inputs port) :pose
        (member? (or schema.numbers []) port) :number
        nil)))

(fn read-block-line [run block line]
  (let [nodes block.nodes]
    (case line.name
      :wire
      (let [(target port) (line.key:match "^(.-)%.(.+)$")
            _ (tset block.wired line.key true)
            source (. nodes line.from)
            node (. nodes target)]
        (if (and (not source) (not (. block.broken-ids line.from)))
            (issue run line :wire_from_unknown {:id line.from :block block.name})
            (and (not node) (not= target "output") (not (. block.broken-ids target)))
            (issue run line :wire_to_unknown {:id target :block block.name})
            (and (= target "output") (not= port "in")) (issue run line :wire_output_port {:port port})
            (and node (not (port-kind node port))) (issue run line :wire_port_unknown {:kind node.kind :port port})
            (and node (= (port-kind node port) :number)) (issue run line :wire_number {:id target :port port})
            (and source (not line.bad) (or node (= target "output")))
            (do (tset block.inputs line.key line.from)
                (tset block.wires line.key line))))
      :value
      (let [(target port) (line.key:match "^(.-)%.(.+)$")
            node (. nodes target)
            p (. run.model.parameters line.parameter)]
        (if (not node) (when (not (. block.broken-ids target))
                         (issue run line :value_node_unknown {:id target :block block.name}))
            (not= (port-kind node port) :number) (issue run line :value_port {:kind node.kind :port port})
            (and node.fields (not= (. node.fields port) nil)) (issue run line :value_twice {:id target :port port})
            (not p) (issue run line :param_unknown {:field port :name line.parameter})
            (not= p.type "number") (issue run line :param_type {:field port :name line.parameter :type p.type
                                                                :wanted "number"})
            (tset block.numbers line.key {:param line.parameter})))
      :point
      (let [node (. nodes line.owner)]
        (when node
          (let [value-type (if (= node.kind "blend2d") :pair :number)
                fields (read-fields run line {:clip :clips :node :text :at value-type}
                                    {:block block.name} 0)]
            (when fields
              (let [at-value fields.at]
                (if (= at-value nil) (issue run line :point_at {:id node.id})
                    (= (not fields.clip) (not fields.node)) (issue run line :point_source {:id node.id})
                    (and fields.node (not (. nodes fields.node)))
                    (when (not (. block.broken-ids fields.node))
                      (issue run line :point_node_unknown {:id fields.node :block block.name}))
                    (table.insert node.points {:clip fields.clip :node fields.node :at at-value : line})))))))
      :layout
      (each [_ part (ipairs line.parts)]
        (when part.key
          (let [list (at.numbers part.value)]
            (if (not (and list (= (length list) 2))) (issue run line :layout_pair {:id part.key})
                (and (not (. nodes part.key)) (not (. block.states part.key)) (not= part.key "output")
                     (not= part.key "*"))
                (issue run line :layout_unknown {:id part.key :block block.name})))))
      _ nil)))

(fn read-state [run block state]
  (let [fields (read-fields run state.line state-fields {:block block.name} 1)]
    (if (not fields) (set state.broken true)
        (let [count (+ (if fields.clip 1 0) (if fields.graph 1 0) (if fields.machine 1 0))]
          (if (not= count 1) (do (issue run state.line :state_source {:name state.name}) (set state.broken true))
              (and (not fields.clip) (or (not= fields.loop nil) fields.speed fields.at fields.range fields.pace))
              (do (issue run state.line :state_clip_fields {:name state.name}) (set state.broken true))
              (set state.fields fields))))))

(fn read-transition [run block line index]
  (let [fields (read-fields run line transition-fields {:block block.name :states block.states} 0)]
    (when fields
      (if (not fields.from) (issue run line :field_missing {:id "transition" :field "from"})
          (not fields.to) (issue run line :field_missing {:id "transition" :field "to"})
          (and (not fields.when) (not fields.after) (not fields.event)) (issue run line :transition_when)
          (and (= fields.after "end")
               (or (= fields.from "*") (not (let [state (. block.states fields.from)]
                                               (and state state.fields state.fields.clip)))))
          (issue run line :after_end {:from fields.from})
          (table.insert block.transitions
                        {:from fields.from :to fields.to :when fields.when :after fields.after :event fields.event
                         :fade (or fields.fade 0) :sync fields.sync : index : line
                         :triggers (if fields.when (conditions.triggers fields.when run.model.parameters) [])})))))

(fn second-round [run]
  (let [model run.model]
    (each [_ name (ipairs model.block-order)]
      (let [block (. model.blocks name)]
        (each [_ id (ipairs block.node-order)]
          (let [node (. block.nodes id)]
            (read-node run block node)))
        (each [_ state-name (ipairs block.state-order)]
          (read-state run block (. block.states state-name)))
        ;; Kaputte Knoten und Zustände fallen heraus; Kabel zu ihnen melden nichts mehr (eine Meldung je Fehler).
        (each [id node (pairs block.nodes)]
          (when node.broken (tset block.broken-ids id true) (tset block.nodes id nil)))
        (set block.node-order (icollect [_ id (ipairs block.node-order)] (when (. block.nodes id) id)))
        (each [state-name state (pairs block.states)]
          (when state.broken (tset block.states state-name nil)))
        (set block.state-order (icollect [_ s (ipairs block.state-order)] (when (. block.states s) s)))))
    ;; Zeilen der Blöcke in Dateifolge (Punkte nach ihrem Knoten, Übergänge in Folge des Vorrangs).
    (let [counts {}]
      (each [_ line (ipairs run.document.lines)]
        (when (and (= line.kind :line) line.block (not line.unknown) (not= line.name "graph")
                   (not= line.name "machine") (not= line.name "node") (not= line.name "state"))
          (let [block (. model.blocks line.block)]
            (if (= line.name "transition")
                (let [n (+ (or (. counts line.block) 0) 1)]
                  (tset counts line.block n)
                  (read-transition run block line n))
                (read-block-line run block line))))))
    (let [layout (accumulate [found nil _ line (ipairs run.document.lines) &until found]
                   (when (and (= line.kind :line) (= line.name "layout") (not line.block)) line))]
      (when layout
        (each [index part (ipairs layout.parts)]
          (when (> index 1)
            (if (not= part.key "preview") (issue run layout :field_unknown {:field (or part.key part.raw) :line "layout"})
                (set model.preview part.value))))))))

;;; Dritte Runde: Kreise, Pflichteingänge, Ausgang, Mischräume, Neigen

(fn block-references [model block]
  "Die Verweise eines Blocks auf andere: [[ziel zeile ding]] (ding: Knoten oder Zustand, fällt bei einem Kreis heraus)."
  (let [found []]
    (each [_ id (ipairs block.node-order)]
      (let [node (. block.nodes id)]
        (when (= node.kind "machine") (table.insert found [node.fields.machine node.line node]))))
    (each [_ name (ipairs block.state-order)]
      (let [state (. block.states name)
            target (or state.fields.graph state.fields.machine)]
        (when target (table.insert found [target state.line state]))))
    found))

(fn block-cycles [run]
  (let [model run.model
        seen {}]
    (var visit nil)
    (set visit (fn [name]
                 (tset seen name :open)
                 (each [_ [target line thing] (ipairs (block-references model (. model.blocks name)))]
                   (when (not thing.broken)
                     (case (. seen target)
                       :open (do (issue run line :block_cycle {:from name :to target})
                                 (set thing.broken true))
                       nil (visit target)
                       _ nil)))
                 (tset seen name :done)))
    (each [_ name (ipairs model.block-order)]
      (when (not (. seen name)) (visit name)))
    ;; Was einen Kreis schloss, fällt heraus.
    (each [_ name (ipairs model.block-order)]
      (let [block (. model.blocks name)]
        (each [id node (pairs block.nodes)]
          (when node.broken (tset block.nodes id nil)))
        (set block.node-order (icollect [_ id (ipairs block.node-order)] (when (. block.nodes id) id)))
        (each [s state (pairs block.states)]
          (when state.broken (tset block.states s nil)))
        (set block.state-order (icollect [_ s (ipairs block.state-order)] (when (. block.states s) s)))))))

(fn sources-of [block node]
  "Die Knoten, aus denen node Posen bekommt: Kabel an seinen Eingängen und Punkte mit node=."
  (let [found []]
    (each [_ port (ipairs (. kinds node.kind :inputs))]
      (let [key (.. node.id "." port)
            from (. block.inputs key)]
        (when from (table.insert found [from (. block.wires key) key]))))
    (each [_ point (ipairs node.points)]
      (when point.node (table.insert found [point.node point.line nil point])))
    found))

(fn wire-cycles [run block]
  (let [seen {}]
    (var visit nil)
    (set visit (fn [id]
                 (tset seen id :open)
                 (let [node (. block.nodes id)]
                   (when node
                     (each [_ [from line key point] (ipairs (sources-of block node))]
                       (case (. seen from)
                         :open (do (issue run line :wire_cycle {:from from :to id})
                                   (if key (tset block.inputs key nil)
                                       (set point.node nil)))
                         nil (visit from)
                         _ nil))))
                 (tset seen id :done)))
    (each [_ id (ipairs block.node-order)]
      (when (not (. seen id)) (visit id)))
    ;; Punkte, deren Kabel einen Kreis schloss, fallen heraus.
    (each [_ id (ipairs block.node-order)]
      (let [node (. block.nodes id)]
        (set node.points (icollect [_ point (ipairs node.points)] (when (or point.clip point.node) point)))))))

(fn collinear? [points]
  "Ob alle Punkte eines Mischraums 2D auf einer Geraden liegen (dann gibt es kein Dreieck)."
  (let [a (. points 1 :at)]
    (var flat true)
    (for [i 2 (length points)]
      (for [j (+ i 1) (length points)]
        (let [b (. points i :at) c (. points j :at)
              cross (- (* (- (. b 1) (. a 1)) (- (. c 2) (. a 2))) (* (- (. b 2) (. a 2)) (- (. c 1) (. a 1))))]
          (when (> (math.abs cross) 1e-9) (set flat false)))))
    flat))

(fn check-graph [run block]
  (let [model run.model
        main? (= block.name model.main)]
    (wire-cycles run block)
    ;; Fehlt nur, was nie im Text stand: Ein Kabel, das selbst gemeldet ist, meldet den Ausgang nicht noch einmal.
    (when (not (. block.wired "output.in"))
      (issue run block.line :output_missing {:block block.name}))
    (set block.output (. block.inputs "output.in"))
    (each [_ id (ipairs block.node-order)]
      (let [node (. block.nodes id)
            schema (. kinds node.kind)]
        (each [_ port (ipairs schema.inputs)]
          (when (and (not (. block.wired (.. id "." port))) (not (and schema.optional (. schema.optional port))))
            (issue run node.line :input_missing {:id id :port port})))
        (when (= node.kind "oneshot")
          (let [shot (. block.inputs (.. id ".shot"))]
            (when (= (not node.fields.clip) (not shot)) (issue run node.line :oneshot_source {:id id}))))
        (when schema.points
          (let [seen {}]
            (if (= (length node.points) 0) (issue run node.line :points_missing {:id id})
                (= schema.points 1)
                (each [_ point (ipairs node.points)]
                  (when (. seen point.at) (issue run point.line :point_twice {:id id :at (tostring point.at)}))
                  (tset seen point.at true))
                (if (< (length node.points) 3) (issue run node.line :points_triangle {:id id})
                    (collinear? node.points) (issue run node.line :points_triangle {:id id})))))
        (when (= node.kind "tilt")
          (if (not main?) (issue run node.line :tilt_main {:id id})
              (each [_ key (ipairs (let [keys (icollect [key (pairs block.inputs)] key)] (table.sort keys) keys))]
                (when (= (. block.inputs key) id)
                  (let [(target) (key:match "^(.-)%.")
                        consumer (. block.nodes target)]
                    (when (not (or (= target "output") (and consumer (= consumer.kind "tilt"))))
                      (issue run node.line :tilt_end {:id id :to target})))))))))))

(fn check-machine [run block]
  (when (= block.state-lines 0) (issue run block.line :machine_empty {:block block.name})))

(fn run-check [document]
  "Prüft das Dokument; liefert das Modell und die Liste der Meldungen (auch in document.problems)."
  (each [_ line (ipairs document.lines)] (set line.bad nil))
  (let [run (new-run document)]
    (first-round run)
    (second-round run)
    (block-cycles run)
    (each [_ name (ipairs run.model.block-order)]
      (let [block (. run.model.blocks name)]
        (if (= block.kind :graph) (check-graph run block) (check-machine run block))))
    (when (not run.model.main) (issue run nil :no_graph))
    (each [index item (ipairs run.issues)] (set item.order index))
    (table.sort run.issues (fn [a b] (if (= a.line b.line) (< a.order b.order) (< a.line b.line))))
    (values run.model run.issues)))

(fn attach [document]
  "Prüft und legt die Meldungen in document.problems (Texte) und document.issues ab; liefert das Modell."
  (let [(model issues) (run-check document)]
    (set document.issues issues)
    (set document.problem-count (length issues))
    (set document.problems (icollect [index item (ipairs issues)] (when (<= index at.limits.problems) item.text)))
    model))

{: kinds : run-check :run run-check : attach : port-kind}
