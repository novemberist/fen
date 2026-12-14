;; Reiter des Animationsgraphen. Ist ein `.animgraph`-Dokument vorne, zeigt die Mitte oben eine Pfadleiste
;; („main › Bewegung“), darunter in voller Höhe die Knotenfläche mit einem Block der Datei (Mischbaum `graph` oder
;; Zustandsmaschine `machine`) und in ihrer Ecke rechts unten ein einklappbares Fenster mit einer Figur, die der Graph
;; live steuert. Rechts steht der Inspektor des Gewählten (Knoten, Zustand, Übergang, Parameter), darunter der Abschnitt
;; „Parameter“ mit den Werten der Vorschau (wie Godot).
;; Vergleich: Unity (Animator: Ebenen, Parameterliste, Any State), Unreal (AnimBP: State Machine, Doppelklick hinein,
;; Pfad oben), Godot (AnimationTree: Pfad über der Fläche, Parameter im Inspektor).
;;
;;   (local graph-ui (require :editor_animgraph))
;;   (graph-ui.install-callbacks callbacks frame-state)   ; beim Laden (F5), meldet auch die Dokumentart .animgraph an
;;   (graph-ui.leave f) (graph-ui.sync f) (graph-ui.step f) (graph-ui.place f)
;;
;; Der Text bleibt die Quelle: Jede Änderung ist ein Befehl des Formats :animgraph (animgraph_document.fnl) mit
;; Rückgängig; Fläche, Inspektor und Vorschau folgen der Revision. Die Werte im Abschnitt „Parameter“ gelten nur der
;; Vorschau.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local graph (require :ui_widgets_graph))
(local graph-model (require :ui_graph_model))
(local menus (require :ui_widgets_menus))
(local scrollbar (require :ui_widgets_scrollbar))
(local window (require :ui_widgets_window))
(local window-bar (require :ui_widgets_window_bar))
(local editor-widgets (require :ui_widgets_editor))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local at (require :animgraph_text))
(local check (require :animgraph_check))
(local graph-doc (require :animgraph_document))
(local graphs (require :animation_graphs))
(local frame-lib (require :editor_frame))
(local scene-ui (require :editor_scene))
(local preview-stage (require :editor_preview_stage))
(local {: t} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))

;; F5: Die Oberfläche hält Rückrufe des alten Skripts; eine neue Fassung dieses Moduls baut sie einmal neu.
(local code-version {})

(local STAGE :editor-animgraph)
(local TICK (/ 1 60))
(local ANY "*")
;; Der Eintritt (Unity: Entry) zeigt auf den Ausgangszustand, den ersten der Datei. „=“ geht in keinem Namen.
(local ENTRY "=entry")
(local OUTPUT "output")
;; Die Vorschau zeigt ohne `layout preview=` die Testfigur; ihre Animationen heißen anders als die Rollen der
;; mitgelieferten Graphen (idle, walk, …). Für sie gelten diese Ersetzungen wie :animations einer Figur der Steuerung.
(local DEFAULT-MODEL "assets/models/walker.glb")
(local DEFAULT-RENAME {:animations {:idle "Stehen" :walk "Gehen" :run "Laufen" :jump "Springen" :aim "Zielen"} ; lang-ok (Namen in walker.glb)
                       :nodes {:upper "Rumpf"}}) ; lang-ok (Namen in walker.glb)
;; Felder je Art in der Folge des Inspektors (check.kinds nennt sie ungeordnet).
(local NODE-FIELDS {:clip [:clip :loop :speed :at :range] :mix [:weight] :mask [:root :except :weight :fade]
                    :add [:weight] :blend1d [:input :sync] :blend2d [:input :sync]
                    :oneshot [:clip :trigger :fade :fade-out :mask] :speed [:rate :pace :natural] :machine [:machine]
                    :tilt [:root :lean :pitch]})
(local STATE-FIELDS [:clip :loop :speed :at :range :pace :graph :machine])
(local STATE-KINDS {:clip :clips :loop :bool :speed :numparam :at :param-number :range :pair :pace :numparam
                   :graph :graph :machine :machine})
(local TRANSITION-FIELDS [:from :to :when :after :event :fade :sync])
(local KIND-ORDER [:clip :mix :mask :add :blend1d :blend2d :oneshot :speed :machine :tilt])
;; Zahleneingänge: Vorgabe und Bereich der Wertzeile.
(local NUMBER-RANGES {:weight [0 1 0.01] :rate [0 3 0.01] :lean [-1.5 1.5 0.01] :pitch [-1.5 1.5 0.01]})
(local NUMBER-DEFAULTS {:mix {:weight 0.5} :mask {:weight 1} :add {:weight 1} :speed {:rate 1}
                        :tilt {:lean 0 :pitch 0}})
;; Eckfenster der Vorschau: Breite als Anteil der Fläche mit Grenzen, Seitenverhältnis, Abstand zum Rand.
(local PREVIEW-SHARE 0.3)
(local PREVIEW-MIN 160)
(local PREVIEW-MAX 320)
(local PREVIEW-MARGIN 8)
;; Abschnitt „Parameter“ unter dem Gewählten: so viel, wie er braucht, höchstens dieser Anteil des Inspektorbereichs,
;; aber mindestens so viele Zeilen; das Gewählte darüber nimmt den Rest (und rollt).
(local PARAMS-SHARE 0.45)
(local PARAMS-ROWS 8)
;; Raster der Zustände ohne layout (Weltmaß bei 100 %): Spaltenabstand, Zeilenabstand, Abstand zur Spalte des Eintritts.
(local GRID-X graph-model.GRID-X)
(local GRID-Y graph-model.GRID-Y)
(local GRID-LEFT 300)

(var frame-fn nil)
(fn frame [] (frame-fn))

(fn state [f]
  (or f.animgraph
      (let [fresh {:doc nil :revision -1 :code nil :at nil :root nil :surface nil :path-bar nil :params nil
                   :inspector nil :inspector-for nil :trail nil :selected nil :model nil :issues []
                   :structure nil :values {} :values-doc nil :params-key nil :preview nil :image nil :entity nil
                   :model-path nil :live nil :graph-ok false :reported nil :applied nil :edge-transitions {} :menu nil
                   :add-at nil :pick nil :collapsed {} :shown nil :corner nil :corner-closed false}]
        (set f.animgraph fresh)
        fresh)))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

(fn active-entry [f]
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (= entry.doc.format :animgraph) entry)))

(fn label-key [prefix name]
  (.. "app.animgraph." prefix "." (pick-values 1 (string.gsub (tostring name) "-" "_"))))

(fn kind-label [kind] (t (label-key "kind" kind)))
(fn field-label [name] (t (label-key "field" name)))

;;; Modell des Dokuments (geprüft je Revision)

(fn refresh-model [s doc]
  (let [(model issues) (check.run doc.data)]
    (set s.model model)
    (set s.issues (or issues []))
    model))

(fn issue-on [s line]
  "Der Grund der ersten Meldung zu dieser Zeile (ohne „datei:zeile:“), sonst nil."
  (accumulate [found nil _ item (ipairs s.issues) &until found]
    (when (and line (= item.line line.number))
      (or (item.text:match "^.-:%d+: (.*)$") item.text))))

(fn block-of [s name] (and s.model (. s.model.blocks name)))

(fn level [s] (. s.trail (length s.trail)))

(fn fix-trail [s]
  "Die Pfadleiste nach einer Änderung: Ebenen, deren Block es nicht mehr gibt, fallen weg; ohne Graph bleibt main."
  (let [main (or (and s.model s.model.main) "main")]
    (when (or (not s.trail) (= (length s.trail) 0) (not= (. s.trail 1 :block) main))
      (set s.trail [{:block main :path main}]))
    (var cut nil)
    (each [index item (ipairs s.trail) &until cut]
      (when (and (> index 1) (not (block-of s item.block))) (set cut index)))
    (when cut
      (for [i (length s.trail) cut -1] (table.remove s.trail i)))))

(fn level-kind [s]
  (let [block (block-of s (. (level s) :block))
        head (at.block-head s.doc.data (. (level s) :block))]
    (if block block.kind
        (and head (= head.name "machine")) :machine
        :graph)))

(fn parameters-of [s kind]
  "Namen der Parameter einer Art (oder aller) in Dateifolge."
  (icollect [_ name (ipairs (or (and s.model s.model.parameter-order) []))]
    (when (or (not kind) (= (. s.model.parameters name :type) kind)) name)))

(fn blocks-of [s kind]
  (icollect [_ name (ipairs (or (and s.model s.model.block-order) []))]
    (when (= (. s.model.blocks name :kind) kind) name)))

;;; Graph aus dem Text

(fn kind-of-line [line]
  "Die Art einer Zeile node: drittes Wort oder Kurzform clip=/machine=."
  (let [part (. line.parts 3)]
    (if (and part (not part.key)) part.value
        (and part (or (= part.key "clip") (= part.key "machine"))) part.key
        nil)))

(fn number-of [s block node port]
  "Was ein Zahleneingang trägt: {:param} (gebunden) oder {:value} (Zahl, Vorgabe der Art)."
  (let [field (and node.fields (. node.fields port))
        bound (and block (. block.numbers (.. node.id "." port)))]
    (or field bound {:value (or (. NUMBER-DEFAULTS node.kind port) 0)})))

(fn number-port [s block node port]
  (let [held (number-of s block node port)
        [low high step] (or (. NUMBER-RANGES port) [0 1 0.01])]
    {:id port :label (field-label port) :fixed true
     :value (if held.param {:kind :word :value held.param :tone :number}
                {:kind :number :value held.value :min (math.min low held.value) :max (math.max high held.value)
                 :step step})}))

(fn node-detail [node]
  (let [fields (or node.fields {})]
    (case node.kind
      :clip (table.concat (or fields.clip []) "|")
      :machine fields.machine
      :mask fields.root
      :tilt fields.root
      :oneshot fields.trigger
      :blend1d fields.input
      _ nil)))

(fn point-label [point]
  (.. (if point.clip (table.concat point.clip "|") (tostring point.node)) " @ "
      (if (= (type point.at) :table) (table.concat point.at ",") (tostring point.at))))

(fn graph-level [s b]
  "Knoten und Kabel eines Blocks graph: jede Zeile node (kaputte als Fehlerknoten mit Grund), der Ausgang, die Kabel."
  (let [document s.doc.data
        block (block-of s b)
        nodes []
        edges []]
    (each [_ line (ipairs (at.block-lines document b))]
      (when (= line.name "node")
        (let [id line.key
              node (and block (. block.nodes id))
              kind (or (and node node.kind) (kind-of-line line))
              spec (. check.kinds (tostring kind))]
          (if (not node)
              (table.insert nodes {:id id :title id :error (or (issue-on s line) (t :app.animgraph.broken))})
              (let [inputs []]
                (each [_ port (ipairs spec.inputs)]
                  (table.insert inputs {:id port :label (field-label port) :kind :pose}))
                (each [_ port (ipairs (or spec.numbers []))]
                  ;; Ein Tempo nach pace hat keine Rate (beides zugleich wäre eine Meldung).
                  (when (not (and (= port :rate) node.fields node.fields.pace))
                    (table.insert inputs (number-port s block node port))))
                (each [index point (ipairs node.points)]
                  (table.insert inputs {:id (.. "point." index) :label (point-label point) :kind :pose
                                        :fixed (not point.node)})
                  (when point.node
                    (table.insert edges {:from point.node :from-port "out" :to id :to-port (.. "point." index)})))
                (table.insert nodes {:id id :title id :badge (kind-label kind) :detail (node-detail node)
                                     : inputs :outputs [{:id "out" :label "" :kind :pose}]}))))))
    (table.insert nodes {:id OUTPUT :title (t :app.animgraph.output) :sink true
                         :inputs [{:id "in" :label "" :kind :pose}]})
    (each [_ line (ipairs (at.block-lines document b))]
      (when (= line.name "wire")
        (let [(target port) (line.key:match "^(.-)%.(.+)$")]
          (table.insert edges {:from line.from :from-port "out" :to target :to-port port :id line.key
                               :error (and line.bad true) :label (and line.bad (issue-on s line))}))))
    {: nodes : edges}))

(fn transition-label [line]
  (let [w (at.field-of line "when") a (at.field-of line "after") e (at.field-of line "event")]
    (if w w.value
        a (if (= a.value "end") (t :app.animgraph.after_end) (t :app.animgraph.after {:s a.value}))
        e (t :app.animgraph.event {:name e.value})
        "?")))

(fn state-badge [state]
  (let [fields (or state.fields {})]
    (if fields.graph (t :app.animgraph.state_graph)
        fields.machine (kind-label :machine)
        (t :app.animgraph.state_clip))))

(fn state-detail [state]
  (let [fields (or state.fields {})]
    (or fields.graph fields.machine (table.concat (or fields.clip []) "|"))))

(fn machine-level [s b]
  "Zustände als Kästen mit Griff, davor abgesetzt Eintritt und „Jeder Zustand“; Übergänge als Pfeile ohne Text wie in
  Unity und Unreal (die Bedingung steht im Inspektor und als Hinweis beim Überfahren), mehrere zwischen denselben zwei
  Zuständen als ein Pfeil mit „×n“."
  (let [document s.doc.data
        block (block-of s b)
        nodes [{:id ENTRY :title (t :app.animgraph.entry) :handle true :special true}
               {:id ANY :title (t :app.animgraph.any_state) :handle true :special true}]
        edges []
        pairs* {}
        first-state (accumulate [found nil _ line (ipairs (at.block-lines document b)) &until found]
                      (when (= line.name "state") line.key))]
    (when first-state
      (table.insert edges {:from ENTRY :to first-state :hint (t :app.animgraph.entry_hint)}))
    (set s.edge-transitions {})
    (each [_ line (ipairs (at.block-lines document b))]
      (when (= line.name "state")
        (let [state (and block (. block.states line.key))]
          (table.insert nodes (if state
                                  {:id line.key :title line.key :handle true :badge (state-badge state)
                                   :detail (state-detail state)}
                                  {:id line.key :title line.key :error (or (issue-on s line) (t :app.animgraph.broken))})))))
    (var index 0)
    (each [_ line (ipairs (at.block-lines document b))]
      (when (= line.name "transition")
        (set index (+ index 1))
        (let [from (at.field-of line "from") to (at.field-of line "to")
              a (and from from.value) z (and to to.value)]
          (when (and a z)
            (let [key (.. a "\0" z)
                  known (. pairs* key)]
              (if known
                  (do (set known.count (+ known.count 1))
                      (set known.hint (.. known.hint " · " (transition-label line)))
                      (table.insert (. s.edge-transitions known.id) index))
                  ;; Aus „Jeder Zustand“: ohne Linie (nur bei Hover oder Wahl), dafür ein Abzeichen am Ziel (nicht bei Fehlern).
                  (let [edge {:from a :to z :hint (transition-label line) :count 1 :id (tostring index)
                              :error (and line.bad true) :quiet (= a ANY)
                              ;; Ein fehlerhafter bleibt sichtbar (rote Kante mit Grund), sonst stünde der Fehler nirgends.
                              :latent (and (= a ANY) (not line.bad))}]
                    (tset pairs* key edge)
                    (tset s.edge-transitions edge.id [index])
                    (table.insert edges edge))))))))
    ;; Abzeichen „*“ (das Zeichen der Datei für „Jeder Zustand“), mit der Zahl, wenn mehrere Übergänge dorthin führen.
    (each [_ edge (ipairs edges)]
      (when edge.latent
        (each [_ node (ipairs nodes)]
          (when (= node.id edge.to)
            (set node.mark (if (> edge.count 1) (.. ANY " " edge.count) ANY))))))
    {: nodes : edges}))

(fn positions-of [s b]
  (let [result {}
        line (at.line-of s.doc.data (.. b "/layout"))]
    (when line
      (each [_ part (ipairs line.parts)]
        (when part.key
          (let [spot (at.numbers part.value)]
            (when (and spot (= (length spot) 2)) (tset result part.key spot))))))
    result))

(fn machine-grid [s b known]
  "Lagen der Zustände ohne Zeile layout: ein Raster (Spalten wie die Wurzel der Zahl), „Jeder Zustand“ links davor.
  Die feste Anordnung der Fläche stellte alle Zustände in eine Spalte hinter „Jeder Zustand“ (eine Kante von dort zu
  jedem), das passte schon bei zehn Zuständen nicht ins Bild."
  (let [names (icollect [_ line (ipairs (at.block-lines s.doc.data b))] (when (= line.name "state") line.key))
        columns (math.max 1 (math.ceil (math.sqrt (length names))))
        rows (math.ceil (/ (length names) columns))]
    ;; Zustände in einem Raster mit Luft für die Pfeile, rechts vom Eintritt; Eintritt und „Jeder Zustand“ in einer
    ;; eigenen Spalte links, durch einen breiten Abstand abgesetzt (wie Entry und Any State in Unity).
    (each [index name (ipairs names)]
      (when (not (. known name))
        (tset known name [(+ GRID-LEFT (* GRID-X (math.floor (/ (- index 1) rows)))) (* GRID-Y (% (- index 1) rows))])))
    (when (not (. known ENTRY)) (tset known ENTRY [0 0]))
    (when (not (. known ANY)) (tset known ANY [0 (* 1.5 GRID-Y)]))
    known))

(fn level-positions [s b]
  (let [known (positions-of s b)]
    (if (= (level-kind s) :machine) (machine-grid s b known) known)))

(fn level-graph [s]
  (let [b (. (level s) :block)]
    (if (= (level-kind s) :machine) (machine-level s b) (graph-level s b))))

;;; Vorschau: Figur auf eigener Bühne, der Graph aus dem Text des Dokuments

(fn preview-model [s]
  (let [wanted (and s.model s.model.preview)]
    (if (and wanted (> (length wanted) 0)) wanted DEFAULT-MODEL)))

(fn initial-values [s]
  "Werte der Vorschau: die bisherigen, solange Art und Wörter passen, sonst die Vorgabe der Datei."
  (let [out {}]
    (each [_ name (ipairs (parameters-of s))]
      (let [p (. s.model.parameters name)
            old (. s.values name)]
        (tset out name (if (and (not= old nil) (= (type old) (type p.default))
                                (or (not= p.type "choice") (accumulate [hit false _ w (ipairs p.words)] (or hit (= w old)))))
                           old p.default))))
    out))

(fn apply-graph [f]
  "Legt den Graphen aus dem jetzigen Text an der Figur neu an; die Werte der Vorschau bleiben. Nur wenn sich Text oder
  Figur geändert haben und keine Gruppe offen ist (sonst entstünde je Schritt eines Reglerzugs der
  Graph neu, die Figur begänne von vorn, und define-graph schriebe jede Meldung der Prüfung ins Terminal). Die Meldungen
  zeigt der Reiter selbst (Fehlerknoten); define-graph schweigt deshalb. Bei offener Gruppe merkt sie das Nachholen vor
  (s.apply-pending): Ein Zug im Inspektor schließt seine Gruppe ohne neue Revision, step holt es dann nach."
  (let [s (state f)
        entry (active-entry f)
        text (documents.text s.doc)
        wanted (.. (tostring s.entity) "|" text)
        open (and entry entry.doc.group)]
    (set s.apply-pending (and open true))
    (when (and s.entity (>= s.entity 0) s.model (not= wanted s.applied) (not open))
      (set s.applied wanted)
      (set s.graph-ok false)
      (graphs.clear-animation-graph s.entity)
      (let [key (.. "editor:" (tostring (session-lib.path entry)))
            (model reason) (graphs.define-graph key text {:quiet true})
            rename (if (= s.model-path DEFAULT-MODEL) DEFAULT-RENAME {})]
        (if (and model model.main)
            (let [params {}]
              (each [name value (pairs s.values)]
                (when (not= (. s.model.parameters name :type) "trigger") (tset params name value)))
              (let [(inst why) (graphs.set-animation-graph s.entity key {:animations rename.animations
                                                                         :nodes rename.nodes :params params
                                                                         :driven true})]
                (set s.graph-ok (and inst true))
                ;; Läuft sie wieder, meldet ein späterer Ausfall mit demselben Grund erneut.
                (when inst (set s.reported nil))
                (when (and (not inst) (not= why s.reported))
                  (set s.reported why)
                  (message (t :app.animgraph.no_preview {:cause (tostring why)})))))
            (when (not= reason s.reported)
              (set s.reported reason)
              (message (t :app.animgraph.no_preview {:cause (tostring (or reason (t :app.animgraph.no_main)))}))))))))

(fn apply-camera [s]
  (let [(cx cy cz radius) (engine.model-extent s.model-path)
        r (or radius 1)
        distance (/ r (* (math.sin (math.rad 25)) 0.9))
        yaw 0.6 pitch 0.2 cp (math.cos pitch)
        tx (or cx 0) ty (or cy 0) tz (or cz 0)]
    (preview-stage.set-camera s.preview [(+ tx (* distance cp (math.sin yaw))) (+ ty (* distance (math.sin pitch)))
                                         (+ tz (* distance cp (math.cos yaw)))]
                              [tx ty tz] 50 0.05 (* 20 (+ r 1)))))

(fn place-preview-image [s x y w h head]
  (let [width (math.max 1 (- w 2)) height (math.max 1 (- h head 1))]
    (engine.set-element-rect s.image (+ x 1) (+ y head) width height)))

(fn place-current-image [s]
  (when (and s.image s.corner)
    (let [(x y w h) (engine.element-rect s.corner.root)
          (_ _ _ head) (engine.element-rect s.corner.head)]
      (place-preview-image s x y w h head))))

(fn bind-preview-image [s]
  (when s.image
    (let [box (engine.element-visual s.image)]
      (engine.set-box-view box (and s.preview s.preview.view))
      (engine.set-box-image box nil)
      (engine.set-box-region box 0 0 0 0)
      (engine.set-box-filter box :smooth)
      (place-current-image s))))

(fn spawn-figure [f]
  (let [s (state f) path (preview-model s)]
    (when (not= path s.model-path)
      (when (and s.entity (>= s.entity 0))
        (graphs.clear-animation-graph s.entity)
        (engine.despawn s.entity))
      (set s.model-path path)
      (when (not s.preview)
        (set s.preview (preview-stage.open STAGE))
        (preview-stage.set-environment s.preview :studio))
      (set s.entity (engine.spawn path))
      (if (and s.entity (>= s.entity 0))
          (do (preview-stage.add s.preview s.entity)
              (engine.set-position s.entity 0 0 0)
              (apply-camera s))
          (message (t :app.animgraph.no_model {:path path})))
      (bind-preview-image s))))

;;; Anteile und laufender Zustand (nur solange die Vorschau läuft)

(fn smooth [x] (let [c (math.max 0 (math.min 1 x))] (* c c (- 3 (* 2 c)))))

(fn number-value [s held]
  (if held.param (let [v (. s.values held.param)] (if (= (type v) :number) v 0)) (or held.value 0)))

(fn graph-shares [s b path]
  "Anteil jedes Knotens an der Pose der Ebene: vom Ausgang rückwärts mit den Gewichten aus den Werten der Vorschau."
  (let [block (block-of s b)
        shares {}
        live s.live]
    (when block
      (var visit nil)
      (set visit (fn [id share]
                   (let [node (. block.nodes id)]
                     (when (and node (> share (or (. shares id) 0)))
                       (tset shares id share)
                       (let [w (fn [port] (math.max 0 (math.min 1 (number-value s (number-of s block node port)))))
                             from (fn [port] (. block.inputs (.. id "." port)))
                             go (fn [port value] (let [source (from port)] (when source (visit source value))))]
                         (case node.kind
                           :mix (do (go :a (* share (- 1 (w :weight)))) (go :b (* share (w :weight))))
                           (where (or :mask :add)) (do (go :base share) (go (if (= node.kind :mask) :layer :add)
                                                                            (* share (w :weight))))
                           :oneshot (let [shot (and live live.oneshots (. live.oneshots (.. path "/" id)))]
                                      (go :base share)
                                      (go :shot (* share (if shot (or shot.weight 0) 0))))
                           _ (go :in share))
                         (each [_ point (ipairs node.points)]
                           (when point.node (visit point.node share))))))))
      (let [source (. block.inputs "output.in")]
        (when source (visit source 1))))
    shares))

(fn machine-shares [s path]
  "Anteile der Zustände einer laufenden Zustandsmaschine: im Übergang geglättet zwischen Quelle und Ziel."
  (let [entry (and s.live s.live.machines (. s.live.machines path))
        shares {}]
    (when entry
      (if (and entry.previous (> (or entry.fade 0) 0))
          (let [x (smooth (/ (or entry.elapsed 0) entry.fade))]
            (tset shares entry.current x)
            (tset shares entry.previous (- 1 x)))
          (tset shares entry.current 1)))
    (values shares (and entry entry.current))))

(fn show-live [f]
  (let [s (state f)
        here (level s)]
    (when (and s.surface here)
      (if (not (and s.graph-ok s.live))
          (do (graph.set-shares s.surface {}) (graph.set-active s.surface []))
          (= (level-kind s) :machine)
          (let [(shares current) (machine-shares s here.path)]
            (graph.set-shares s.surface shares)
            (when (not= current s.shown-current)
              ;; Der Übergang, den die Vorschau nimmt, leuchtet auf: von dem Zustand davor, sonst aus „Jeder Zustand“.
              (let [entry (and s.live s.live.machines (. s.live.machines here.path))
                    before (or (and entry entry.previous) s.shown-current)]
                (when (and current before)
                  (when (not (graph.flash s.surface before current))
                    (graph.flash s.surface ANY current))))
              (set s.shown-current current)
              (graph.set-active s.surface (if current [current] []))))
          (do (graph.set-shares s.surface (graph-shares s here.block here.path))
              (when s.shown-current (set s.shown-current nil) (graph.set-active s.surface [])))))))

;;; Rechtecke

(fn area-rect [f]
  (let [(x y w h) (engine.element-rect (. f.pane-ids :view))
        head (or f.doc-band 0)]
    [x (+ y head) (math.max 1 w) (math.max 1 (- h head))]))

(fn layout [f]
  "Pfadleiste oben, darunter die Fläche in voller Höhe, ohne Band darunter."
  (let [[x y w h] (area-rect f)
        bar (metrics.get :toolbar-height)]
    {:bar [x y w bar] :graph [x (+ y bar) w (math.max 40 (- h bar))]}))

(fn corner-rect [f]
  "Das Eckfenster der Vorschau rechts unten in der Fläche (unter ihrer Leiste): Kopf und Bild, eingeklappt nur der Kopf.
  Liefert x y w h des Fensters und die Höhe des Kopfs."
  (let [s (state f)
        [gx gy gw gh] (. (layout f) :graph)
        top (+ gy (metrics.get :toolbar-height))
        room (math.max 1 (- gh (metrics.get :toolbar-height)))
        head (metrics.get :toolbar-height)
        w (math.floor (math.max 1 (math.min (- gw (* 2 PREVIEW-MARGIN))
                                            (math.max PREVIEW-MIN (math.min PREVIEW-MAX (* PREVIEW-SHARE gw))))))
        image (math.floor (math.min (* 0.75 w) (* 0.45 room) (math.max 1 (- room head (* 2 PREVIEW-MARGIN)))))
        h (if s.corner-closed head (+ head image))]
    (values (- (+ gx gw) PREVIEW-MARGIN w) (math.max top (- (+ top room) PREVIEW-MARGIN h)) w h head)))

;;; Pfadleiste

(fn remove-path-bar [s]
  (when (and s.path-bar (engine.element? s.path-bar.root)) (engine.remove-element s.path-bar.root))
  (set s.path-bar nil))

(fn build-path-bar [f]
  "„main › Bewegung › Gang“ wie die Pfadleiste des Isoliermodus; ein Glied springt auf seine Ebene."
  (let [s (state f)
        rects (layout f)
        [x y w h] rects.bar
        size (metrics.get :font-body)
        font (. f.fonts :body)
        gap (metrics.get :gap)
        pad (metrics.get :padding)
        bh (metrics.get :button-height)
        by (+ y (math.floor (/ (- h bh) 2)))
        root (engine.element :box s.root)
        bar {:root root :links []}]
    (remove-path-bar s)
    (engine.set-element-style root (window.role-of :toolbar))
    (engine.set-element-rect root x y w h)
    (engine.set-element-clip root true)
    (ui.note-name root "animgraph.path")
    (var cx (+ x pad))
    (each [depth item (ipairs s.trail)]
      (let [name item.block
            bw (+ (engine.text-width name size font) (* 2 pad))]
        (when (> depth 1)
          (let [sw (+ (engine.text-width "›" size font) gap)] ; lang-ok
            (basic.label {:parent root :rect [cx by (- sw gap) bh] :text "›" :role :dim}) ; lang-ok
            (set cx (+ cx sw))))
        (let [link (basic.toggle {:parent root :rect [cx by bw bh] :text name :selected (= depth (length s.trail))
                                  :on-click "animgraph-path"})]
          ;; Pfadglieder in der Leiste sind flach wie die übrigen Leistenknöpfe.
          (window-bar.flat-style link)
          (set link.animgraph-depth depth)
          (ui.note-name link.root (.. "animgraph.path." depth))
          (table.insert bar.links link))
        (set cx (+ cx bw gap))))
    (let [hint (t (if (= (level-kind s) :machine) :app.animgraph.level_machine :app.animgraph.level_graph))
          hw (+ (engine.text-width hint size font) pad)]
      (basic.label {:parent root :rect [(- (+ x w) pad hw) by hw bh] :text hint :role :dim}))
    (set s.path-bar bar)))

;;; Abschnitt „Parameter“ im Inspektorbereich (nach Godot: Werte der Parameter unter der Auswahl)

(fn parameter-lines [s]
  "Die Zeilen parameter in Dateifolge, auch fehlerhafte: Ein Parameter mit ungültiger Vorgabe fehlt im Modell, bleibt
  hier aber stehen und lässt sich wählen und berichtigen."
  (icollect [_ line (ipairs (or (and s.doc s.doc.data s.doc.data.lines) []))]
    (when (and (= line.kind :line) (= line.name "parameter") line.key) line)))

(fn parameter-info [line]
  "Name, Art, Wörter und Vorgabe einer Zeile parameter, wie sie im Text stehen."
  (let [words (at.words-of line)
        kind (. words 2)
        choice (= kind "choice")]
    {:name (. words 1) :type kind
     :words (when choice (icollect [w (string.gmatch (.. (or (. words 3) "") ",") "([^,]*),")] (when (not= w "") w)))
     :default (if choice (. words 4) (. words 3))}))

(fn params-key [s top h]
  (.. (table.concat (icollect [_ line (ipairs (parameter-lines s))]
                      (.. (table.concat (at.words-of line) " ") "!" (tostring (and (issue-on s line) true))))
                    "|")
      "@" (tostring top) "," (tostring h) "," (tostring (and s.selected (= s.selected.kind :parameter) s.selected.id))))

(fn remove-params [s]
  (when (and s.params (engine.element? s.params.root)) (engine.remove-element s.params.root))
  (set s.params nil)
  (set s.params-key nil))

(fn value-widget [f parent p value rect fallback]
  "Der Wert eines Parameters für die Vorschau: Zahlenfeld, Kästchen, Auswahl oder Knopf „Auslösen“."
  (case p.type
    ;; Zahlenfelder wie Godot: ▴▾; ±1000 ist nur eine technische Schranke, eine Leiste darüber sagte nichts.
    "number" (form.number {:parent parent :rect rect :value (if (= (type value) :number) value 0) :step 0.01
                           :min -1000 :max 1000 :on-change "animgraph-preview-value" :arrows :spin
                           ;; Nach einem Zug ohne Fokus davor: der Rollbereich der Parameter (Strg+Z ohne Klick).
                           :focus-fallback fallback})
    "boolean" (basic.check {:parent parent :rect rect :checked (= value true) :text "" :on-change "animgraph-preview-value"})
    "choice" (form.choice {:parent parent :rect rect :items p.words :value value :area [f.width f.height]
                           :on-change "animgraph-preview-value"})
    _ (basic.button {:parent parent :rect rect :text (t :app.animgraph.fire) :on-click "animgraph-fire"})))

(fn build-params [f rect]
  "Abschnitt „Parameter“: Kopf mit „+“, je Parameter eine Zeile mit dem Namen (Klick wählt ihn: Name, Art, Vorgabe stehen
  dann im Inspektor darüber) und dem Wert für die Vorschau (nicht in der Datei, wie die Parameter des AnimationTree im
  Inspektor von Godot). Ein fehlerhafter Parameter zeigt statt des Werts den Grund."
  (let [s (state f)
        [x y w h] rect
        head (metrics.get :inspector-row-height)
        row (metrics.get :inspector-row-height)
        fh (metrics.get :field-height)
        pad (metrics.get :padding)
        icon (metrics.get :toolbar-button-width)
        ;; Deckend und mit Zeiger: Darunter kann der Inspektor einer offenen Szene stehen (er bleibt für sie gebaut).
        root (ui.build-under [:box {:style :panel :rect [x y w h] :pointer {:hit true}}]
                             {:parent (. f.pane-ids :inspector) :ids {}})
        header (ui.build-under [:box {:style :section-header :rect [x y w head]}] {:parent root})
        inner-w (math.max 1 (- w (metrics.get :scrollbar-width)))
        viewport (ui.build-under [:box {:layout :scroll :color [0 0 0 0] :pointer {:hit true :wheel true}
                                        :rect [x (+ y head) inner-w (math.max 1 (- h head))]}]
                                 {:parent root})
        body (ui.build-under [:free {}] {:parent viewport})
        params {:root root :widgets {} :names {} : viewport : body
                :focus-fallback (form.area-fallback (fn [] viewport))}
        name-w (math.floor (* 0.42 (- inner-w (* 2 pad))))
        value-x (+ x pad name-w 4)
        value-w (math.max 1 (- (+ x inner-w) pad value-x))
        chosen (and s.selected (= s.selected.kind :parameter) s.selected.id)]
    (ui.note-name root "animgraph.parameter")
    ;; Abschnittskopf wie die Komponentenköpfe des Inspektors (Stufe „Abschnitt“).
    (basic.label {:parent header :rect [(+ x pad) y (- w (* 3 pad) icon) head] :text (t :app.animgraph.parameters)
                  :role :section-title})
    (let [add (basic.button {:parent header :rect [(- (+ x w) pad icon) (+ y (math.floor (/ (- head icon) 2))) icon icon]
                             :text "" :symbol "plus" :symbol-size (metrics.get :icon-size)
                             :on-click "animgraph-parameter-new"})]
      (basic.hint add (t :app.animgraph.add_parameter))
      (ui.note-name add.root "animgraph.parameter.new"))
    (let [lines (parameter-lines s)
          top (+ y head)]
      (when (= (length lines) 0)
        (basic.label {:parent body :rect [(+ x pad) top (- w (* 2 pad)) row] :text (t :app.animgraph.no_parameters)
                      :role :dim}))
      (each [index line (ipairs lines)]
        (let [info (parameter-info line)
              name info.name
              p (and s.model (. s.model.parameters name))
              cy (+ top (* (- index 1) row) (math.floor (/ (- row fh) 2)))
              button (window-bar.flat-style
                      (basic.button {:parent body :rect [(+ x pad) cy name-w fh] :text name
                                     :on-click "animgraph-parameter-choice"}))
              issue (issue-on s line)]
          ;; Der Name steht links wie die Beschriftungen des Inspektors (der Knopf mittet sonst).
          (let [row-part (and button.label (engine.element-parent button.label))]
            (when row-part (engine.set-element-align row-part :start :center)))
          (set button.animgraph-parameter name)
          (when (= chosen name) (basic.set-selected button true))
          (basic.hint button (t :app.animgraph.parameter_hint {:name name}))
          (ui.note-name button.root (.. "animgraph.parameter." name))
          (tset params.names name button)
          (if (or (not p) issue)
              (basic.label {:parent body :rect [value-x cy value-w fh] :text (or issue (t :app.animgraph.broken))
                            :role :dim :elide true})
              (let [value (value-widget f body p (. s.values name) [value-x cy value-w fh] params.focus-fallback)]
                (set value.animgraph-parameter name)
                (ui.note-name (or value.root value) (.. "animgraph.parameter." name ".value"))
                (tset params.widgets name value))))))
    (set params.scroll (scrollbar.attach {:target viewport :parent root}))
    (set s.params params)))

;;; Inspektor

(fn text-field [name] {:name name :type :text :default "" :label (field-label name)})

(fn enum-field [name choices default]
  {:name name :type :enum :choices choices :default (or default (. choices 1) "") :label (field-label name)})

(fn field-of-kind [s name kind default]
  (case kind
    :bool (enum-field name ["true" "false"] default)
    :time {:name name :type :number :min 0 :max 60 :step 0.01 :default 0 :label (field-label name)}
    :param-number (enum-field name (parameters-of s "number") "")
    :trigger (enum-field name (parameters-of s "trigger") "")
    :machine (enum-field name (blocks-of s :machine) "")
    :graph (enum-field name (blocks-of s :graph) "")
    _ (text-field name)))

(fn selected-units [s]
  "Die Einheiten des Gewählten in der Folge der Abschnitte des Inspektors."
  (let [here (level s)
        sel s.selected]
    (if (not sel) []
        (= sel.kind :node) [(.. here.block "/node " sel.id)]
        (= sel.kind :state) [(.. here.block "/state " sel.id)]
        (= sel.kind :parameter) [(.. "parameter " sel.id)]
        (= sel.kind :edge) (icollect [_ i (ipairs (or (. s.edge-transitions sel.id) []))]
                             (.. here.block "/transition " i))
        [])))

(fn node-plan [s unit]
  (let [line (at.line-of s.doc.data unit)
        kind (and line (kind-of-line line))
        schema (. check.kinds (tostring kind))]
    (when schema
      {:component unit
       :fields (icollect [_ name (ipairs (or (. NODE-FIELDS kind) []))]
                 (let [kind (. schema.fields name)]
                   (field-of-kind s name kind (when (and (= name :loop)) "true"))))})))

(fn state-plan [s unit]
  {:component unit
   :fields (icollect [_ name (ipairs STATE-FIELDS)] (field-of-kind s name (. STATE-KINDS name) (when (= name :loop) "true")))})

(fn transition-plan [s unit]
  (let [block (block-of s (. (level s) :block))
        states (or (and block block.state-order) [])
        from (doto (icollect [_ n (ipairs states)] n) (table.insert 1 ANY))]
    {:component unit
     :fields [(enum-field "from" from ANY) (enum-field "to" states) (text-field "when") (text-field "after")
              (text-field "event")
              {:name "fade" :type :number :min 0 :max 10 :step 0.01 :default 0 :label (field-label "fade")}
              (enum-field "sync" ["" "phase"] "")]}))

(fn parameter-plan [s unit]
  "Felder eines gewählten Parameters: Name (Eingabe benennt um, mit allen Verweisen), Art, Vorgabe nach der Art, bei
  einer Auswahl ihre Wörter. Werte liest das Format aus den Wörtern der Zeile (animgraph_document, Felder name, type,
  words, default)."
  (let [line (at.line-of s.doc.data unit)
        info (if line (parameter-info line) {:type "number"})
        default (case info.type
                  "number" {:name "default" :type :number :min -1000000 :max 1000000 :step 0.01 :default 0
                            :label (field-label "default")}
                  "boolean" (enum-field "default" ["false" "true"] "false")
                  "choice" (enum-field "default" (or info.words []) (. (or info.words []) 1))
                  _ nil)]
    (let [fields [(text-field "name") (enum-field "type" ["number" "boolean" "choice" "trigger"])]]
      (when (= info.type "choice") (table.insert fields (text-field "words")))
      (when default (table.insert fields default))
      {:component unit : fields})))

(fn parameter-command [s name field value]
  "set-parameter mit den übrigen Angaben aus der Zeile. Eine Vorgabe, die zur neuen Art oder zu den neuen Wörtern nicht
  passt, fällt weg (dann gilt die Vorgabe der Art) statt den Parameter ungültig zu machen."
  (let [line (at.line-of s.doc.data (.. "parameter " name))
        info (if line (parameter-info line) {:type "number"})
        ;; nil (Zurücksetzen ohne Ausgangswert) ändert das Feld nicht; nie durch tostring („nil“).
        kind (if (and (= field "type") (not= value nil)) value info.type)
        words (if (and (= field "words") (not= value nil))
                  (icollect [w (string.gmatch (.. (tostring value) ",") "([^,]*),")]
                    (let [trimmed (w:match "^%s*(.-)%s*$")] (when (not= trimmed "") trimmed)))
                  (or info.words ["a" "b"]))
        wanted (if (= field "default") (if (= value "") nil value)
                   (= field "type") nil
                   info.default)
        default (case kind
                  "trigger" nil
                  "number" (when wanted (tonumber wanted))
                  "boolean" (when (or (= wanted "true") (= wanted "false") (= wanted true) (= wanted false))
                              (tostring wanted))
                  "choice" (accumulate [hit nil _ w (ipairs words)] (or hit (when (= w (tostring wanted)) w)))
                  _ nil)]
    {:do :set-parameter : name :type kind :words (if (= kind "choice") (if (> (length words) 0) words ["a"]) nil)
     :default default}))

(local inspector-scheme
  {:plan (fn [_data _unit]
           (let [s (state (frame))
                 units (selected-units s)]
             (if (= (length units) 0)
                 []
                 (icollect [_ unit (ipairs units)]
                   (if (unit:find "/node ") (node-plan s unit)
                       (unit:find "/state ") (state-plan s unit)
                       (unit:find "^parameter ") (parameter-plan s unit)
                       (transition-plan s unit))))))
   :label (fn [_data _unit]
            (let [s (state (frame)) sel s.selected]
              (if (= sel.kind :edge) (t :app.animgraph.transition_title)
                  (= sel.kind :state) (.. sel.id " · " (t :app.animgraph.state))
                  (= sel.kind :parameter) (.. sel.id " · " (t :app.animgraph.parameter))
                  (let [line (at.line-of s.doc.data (.. (. (level s) :block) "/node " sel.id))]
                    (.. sel.id " · " (kind-label (and line (kind-of-line line))))))))
   :info (fn [component]
           (let [text (tostring component)
                 index (text:match "/transition (%d+)$")]
             {:label (if index (let [line (at.line-of (. (state (frame)) :doc :data) text)
                                     from (and line (at.field-of line "from")) to (and line (at.field-of line "to"))]
                                 (t :app.animgraph.transition_n {:n index :from (if from from.value "?")
                                                                 :to (if to to.value "?")}))
                         (or (text:match "^parameter (.+)$") (text:match "/node (.+)$") (text:match "/state (.+)$") text))
              :description ""}))
   :command (fn [kind component field given]
              (let [s (state (frame))
                    param (component:match "^parameter (.+)$")
                    ;; Zurücksetzen an einer Zeile des Parameters: der Wert beim Öffnen bzw. letzten Speichern (sonst
                    ;; käme nil an und würde zu „nil“ in der Datei).
                    value (if (and param (= kind :reset-field))
                              (documents.baseline-value s.doc component component field)
                              given)]
                (if (and param (= field "name"))
                    ;; Ohne Namen bleibt der alte (rename-parameter lehnt dann „doppelt“ ab), nie „nil“.
                    {:do :rename-parameter :from param :to (if (= value nil) param (tostring value))}
                    param
                    (let [command (parameter-command s param field value)
                          kept (documents.baseline-value s.doc component component "default")]
                      ;; Zurücksetzen der Wörter bringt auch die Vorgabe zurück, die mit den geänderten Wörtern wegfiel.
                      (when (and (= kind :reset-field) (= field "words") (= command.default nil) command.words kept)
                        (each [_ w (ipairs command.words)] (when (= w kept) (set command.default kept))))
                      command)
                    (and (= kind :set-field) (or (= value "") (= value nil)))
                    {:do :reset-field :line component : field}
                    (and (= kind :set-field) (= field "when") (component:find "/transition "))
                    {:do :set-condition :line component :value value}
                    {:do kind :line component : field : value})))
   ;; Abgelehnt (etwa ein Umbenennen auf einen vergebenen Namen): Grund in der Statuszeile; die Zeile des Inspektors
   ;; zeigt wieder den Wert der Datei (row-write), nicht den abgelehnten Namen.
   :on-reject (fn [reason]
                (message (t :app.animgraph.rejected {:cause (tostring reason)})))})

(fn inspector-rect [f]
  (let [(x y w h) (engine.element-rect (. f.pane-ids :inspector))
        pad (metrics.get :padding)
        head frame-lib.PANE-HEAD]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

(fn remove-inspector [s]
  (when s.inspector
    (editor-widgets.inspector-remove s.inspector)
    (set s.inspector nil)))

(fn selection-key [s units]
  "Was den Bau des Inspektors bestimmt: die Einheiten, die Ebene und beim Parameter seine Zeile (Art und Wörter ändern
  die Felder)."
  (.. (table.concat units ";") "|" (tostring (. (level s) :block)) "|"
      (let [sel s.selected
            line (and sel (= sel.kind :parameter) (at.line-of s.doc.data (.. "parameter " sel.id)))]
        (if line (table.concat (at.words-of line) " ") ""))))

(fn place-params [f force]
  "Abschnitt „Parameter“ unter dem Gewählten: Der Inspektor nimmt seine Inhaltshöhe bis auf das, was die Liste behält
  (PARAMS-SHARE, PARAMS-ROWS), die Parameter den Rest. Neu gebaut nur bei anderer Lage, anderen Parametern oder anderer Wahl."
  (let [s (state f)
        [x y w h] (inspector-rect f)
        used (if s.inspector
                 (let [(_ ry) (engine.element-rect s.inspector.root)
                       (_ vy) (engine.element-rect s.inspector.viewport)
                       ;; Unter dem Inhalt eine Zeile Luft (Rahmen und Rand des Inspektors).
                       wanted (+ (- vy ry) (or s.inspector.content-height 0) (metrics.get :inspector-row-height))
                       ;; Die Liste behält eine sinnvolle Höhe:
                       ;; was sie braucht, höchstens aber PARAMS-SHARE des Bereichs, mindestens PARAMS-ROWS Zeilen. Die
                       ;; Auswahl oben bekommt den Rest und rollt, wenn er nicht reicht.
                       row (metrics.get :inspector-row-height)
                       need (* row (+ 1 (math.max 1 (length (parameter-lines s)))))
                       keep (math.min need (math.max (* row (+ 1 PARAMS-ROWS)) (* PARAMS-SHARE h)))
                       fitted (math.floor (math.max (* 3 row) (math.min wanted (- h keep (metrics.get :gap)))))]
                   (when (= false (editor-widgets.set-rect s.inspector [x y w fitted]))
                     (remove-inspector s))
                   (+ fitted (metrics.get :gap)))
                 0)
        top (+ y used)
        rest (math.max 1 (- h used))
        key (params-key s top rest)]
    (when (or force (not= key s.params-key) (not (and s.params (engine.element? s.params.root))))
      (remove-params s)
      (build-params f [x top w rest])
      (set s.params-key key))))

(fn update-inspector [f force]
  "Oben das Gewählte (Knoten, Zustand, Übergänge, Parameter), darunter der Abschnitt „Parameter“ mit den Werten der
  Vorschau; ohne Wahl nur dieser Abschnitt."
  (let [s (state f) entry (active-entry f)
        units (selected-units s)
        key (selection-key s units)]
    (when (or force (not= key s.inspector-for) (= (length units) 0)) (remove-inspector s))
    (set s.inspector-for key)
    (scene-ui.hide-placeholder f :inspector)
    (when (and (> (length units) 0) (not s.inspector))
      (set s.inspector (editor-widgets.inspector
                        {:parent (. f.pane-ids :inspector) :rect (inspector-rect f) :doc entry.doc :unit "animgraph"
                         :scheme inspector-scheme :font (. f.fonts :body) :size (metrics.get :font-body)
                         :collapsed s.collapsed :area [f.width f.height] :on-tool "animgraph-tool"
                         :header-tools (fn [component _unit]
                                         (let [text (tostring component)]
                                           (if (text:find "/transition ")
                                               [{:id :up :symbol "arrow-up" :place :header
                                                 :hint (t :app.animgraph.priority_up)}
                                                {:id :down :symbol "arrow-down" :place :header
                                                 :hint (t :app.animgraph.priority_down)}]
                                               (text:find "^parameter ")
                                               [{:id :remove :symbol "delete" :place :menu
                                                 :label (t :app.animgraph.remove_parameter)}]
                                               [])))})))
    (place-params f force)))

;;; Aufbau, Abbau

(fn resting? [f]
  (or (and f.dock f.dock.active true)
      (and f.settings f.settings.panes (= false (. f.settings.panes :view)))))

(fn remove-ui [f]
  (let [s (state f)]
    (when s.menu (menus.close-all s.menu app-callbacks true) (set s.menu nil))
    (when (and s.entity (>= s.entity 0))
      (graphs.clear-animation-graph s.entity)
      (engine.despawn s.entity))
    (set s.entity nil)
    (set s.model-path nil)
    (set s.preview (preview-stage.close s.preview))
    (remove-inspector s)
    (remove-path-bar s)
    (remove-params s)
    (when (and s.root (engine.element? s.root)) (engine.remove-element s.root))
    (set s.root nil)
    (set s.surface nil)
    (set s.image nil)
    (set s.corner nil)
    (set s.doc nil)
    (set s.live nil)
    (set s.structure nil)
    (set s.applied nil)
    (scene-ui.show-placeholder f :inspector (t :app.scene.no_selection))
    (let [id (. f.ids "view.text")] (when id (engine.set-element-hidden id false)))
    true))

(local HOME-ZOOM graph-model.HOME-ZOOM)
(local VIEW-MARGIN 24)

(fn open-view [s]
  "Beim Öffnen einer Ebene einpassen, aber nicht unter 100 % (Schrift und Kästen bleiben lesbar). Passt es nicht, steht
  der Anfang links (Eintritt der Zustandsmaschine, sonst der linke Rand) senkrecht mittig, und man rollt."
  (graph.fit s.surface)
  (let [m (. s.surface :model)]
    (when (< (graph-model.zoom-of m) 1)
      (let [(_ _ w full) (engine.element-rect (. s.surface :view))
            (x0 y0 _ y1) (graph-model.bounds m)
            ;; Passt der Inhalt über das Eckfenster der Vorschau, steht er dort (die Ecke bleibt frei).
            reserved (. (or (. s.surface :reserve) [0 0]) 2)
            h (if (<= (+ (- y1 y0) (* 2 VIEW-MARGIN)) (- full reserved)) (- full reserved) full)
            anchor (or (. m.by-id ENTRY) (. m.by-id ANY))
            mid (if anchor (+ anchor.y (/ anchor.h 2)) (/ (+ y0 y1) 2))
            ;; Senkrecht: der Anfang mittig, aber nicht über den oberen Rand des Inhalts hinaus.
            pan-y (if (<= (+ (- y1 y0) (* 2 VIEW-MARGIN)) h)
                      (- (/ (- h (- y1 y0)) 2) y0)
                      (math.min (- VIEW-MARGIN y0) (- (/ h 2) mid)))]
        (graph.set-view s.surface HOME-ZOOM (- VIEW-MARGIN x0) pan-y)))))

(var rebuild-corner nil)

(fn build-surface [f]
  "Die Fläche der jetzigen Ebene (neu bei jedem Wechsel der Ebene: Mischbaum und Zustandsmaschine prüfen Kabel anders)."
  (let [s (state f)
        [x y w h] (. (layout f) :graph)
        machine (= (level-kind s) :machine)
        data (level-graph s)
        b (. (level s) :block)]
    (when (and s.surface (engine.element? s.surface.root)) (engine.remove-element s.surface.root))
    (set s.shown-current nil)
    (set s.surface
         (graph.create {:parent s.root :rect [x y w h] :graph data :positions (level-positions s b)
                        :font (. f.fonts :body) :typed (not machine) :acyclic (not machine) :allow-self machine :curves true
                        :kinds :theme :emphasis machine
                        :can-connect "animgraph-wire" :can-delete "animgraph-delete"
                        :on-connect "animgraph-connected" :on-disconnect "animgraph-disconnected" :on-delete "animgraph-deleted"
                        :on-add "animgraph-add" :add-label (t :app.animgraph.add) :add-symbol "plus"
                        :on-context "animgraph-context" :on-reject "animgraph-rejected" :on-activate "animgraph-enter"
                        :on-move "animgraph-move" :on-arrange "animgraph-arrange" :on-select "animgraph-choice"
                        :on-value "animgraph-value" :on-value-pick "animgraph-word"
                        :raster (= true (and f.settings f.settings.editor f.settings.editor.node-grid))
                        :on-raster "animgraph-raster"}))
    (set s.structure (.. b "|" (documents.text s.doc)))
    ;; Die Ecke des Vorschaufensters schon vor dem Einpassen freihalten (es entsteht erst danach oder kommt neu oben auf).
    (let [(cx cy) (corner-rect f)
          (vx vy vw vh) (engine.element-rect s.surface.view)]
      (graph.set-reserve s.surface (- (+ vx vw) cx) (- (+ vy vh) cy)))
    (open-view s)
    (build-path-bar f)
    ;; Das Eckfenster liegt über der Fläche: Nach einem Wechsel der Ebene kommt es wieder nach oben.
    (when (and s.corner rebuild-corner) (rebuild-corner f))))

(fn place-corner [f]
  "Legt das Eckfenster der Vorschau an seinen Platz: Kopf (Titel, Pfeil zum Einklappen) und Bild; eingeklappt oder bei
  ruhender Mitte ist die Bühnenansicht aus."
  (let [s (state f)
        c s.corner
        rest (resting? f)]
    (when (and c (engine.element? c.root))
      (let [(x y w h head) (corner-rect f)
            pad (metrics.get :padding)
            icon (metrics.get :toolbar-button-width)]
        (engine.set-element-rect c.root x y w h)
        (engine.set-element-rect c.head x y w head)
        (basic.set-rect c.title (+ x pad) y (- w (* 3 pad) icon) head)
        (basic.set-rect c.toggle (- (+ x w) pad icon) (+ y (math.floor (/ (- head icon) 2))) icon icon)
        (place-preview-image s x y w h head)
        ;; Einpassen und Öffnen sparen die Ecke aus (eingeklappt nur die Kopfzeile).
        (when s.surface
          (let [(vx vy vw vh) (engine.element-rect s.surface.view)]
            (graph.set-reserve s.surface (- (+ vx vw) x) (- (+ vy vh) y))))
        (engine.set-element-hidden s.image (or rest s.corner-closed))
        (let [visual (and c.toggle.icon (engine.element-visual c.toggle.icon))]
          (when visual
            (engine.set-box-symbol visual (if s.corner-closed "chevron-up" "chevron-down") (metrics.get :icon-size))))
        (basic.hint c.toggle (t (if s.corner-closed :app.animgraph.preview_open :app.animgraph.preview_close)))))
    (preview-stage.set-visible s.preview (not (or rest s.corner-closed)))))

(fn build-corner [f]
  "Das Eckfenster der Vorschau über der Fläche (wie die Vorschau im Inspektor von Unity, hier in der Ecke der Fläche):
  Es nimmt den Zeiger, damit ein Klick darauf nicht in die Fläche fällt."
  (let [s (state f)
        (x y w h head) (corner-rect f)
        root (ui.build-under [:box {:style :card :rect [x y w h] :pointer {:hit true}}] {:parent s.root :ids {}})
        header (ui.build-under [:box {:style :section-header :rect [x y w head]}] {:parent root})
        title (basic.label {:parent root :rect [x y w head] :text (t :app.animgraph.preview) :role :heading})
        toggle (basic.button {:parent root :rect [x y head head] :text "" :symbol "chevron-down"
                              :symbol-size (metrics.get :icon-size) :on-click "animgraph-preview-toggle"})]
    (ui.note-name root "animgraph.preview.window")
    (ui.note-name toggle.root "animgraph.preview.toggle")
    (set s.image (ui.build-under [:box {:rect [x (+ y head) w (- h head)] :pointer {:ignore true}
                                        :view (and s.preview s.preview.view)}]
                                 {:parent root :ids {}}))
    (ui.note-name s.image "animgraph.preview")
    (set s.corner {: root :head header : title : toggle})
    (bind-preview-image s)
    (place-corner f)))

(set rebuild-corner
     (fn [f]
       (let [s (state f)]
         (when (and s.corner (engine.element? s.corner.root)) (engine.remove-element s.corner.root))
         (set s.corner nil)
         (build-corner f))))

(fn build-ui [f]
  (let [s (state f)
        entry (active-entry f)]
    (when s.root (remove-ui f))
    ;; Werte der Vorschau und die letzte Meldung gehören zu einem Dokument: Nach einem Reiterwechsel gelten die Werte
    ;; des anderen Graphen nicht weiter, und eine gleiche Meldung bleibt nicht stumm.
    (when (not= s.values-doc entry.doc)
      (set s.values {})
      (set s.reported nil)
      (set s.values-doc entry.doc))
    (graph.add-root :frame f.root f.routes)
    (set s.doc entry.doc)
    (set s.code code-version)
    (set s.at entry.doc.at)
    (set s.revision entry.doc.revision)
    (set s.selected nil)
    (set s.trail nil)
    (refresh-model s entry.doc)
    (fix-trail s)
    (set s.param-names (icollect [_ line (ipairs (parameter-lines s))] line.key))
    (set s.values (initial-values s))
    (let [id (. f.ids "view.text")] (when id (engine.set-element-hidden id true)))
    (set s.root (ui.build-under [:free {:id "animgraph.root" :rect (area-rect f)}]
                                {:parent (. f.pane-ids :view) :ids {}}))
    (build-surface f)
    (build-corner f)
    (update-inspector f true)
    (spawn-figure f)
    (apply-graph f)
    true))

(fn place [f]
  (let [s (state f)]
    (when (and s.root (engine.element? s.root))
      (let [rects (layout f)
            [x y w h] (area-rect f)
            rest (resting? f)]
        (engine.set-element-rect s.root x y w h)
        (engine.set-element-hidden s.root rest)
        (graph.set-rect s.surface (table.unpack rects.graph))
        (build-path-bar f)
        (place-corner f)
        (when (and s.inspector (= false (editor-widgets.set-rect s.inspector (inspector-rect f))))
          (remove-inspector s))
        (update-inspector f (not s.inspector)))))
  true)

(fn follow-parameters [s]
  "Nach einer Revision: Steht an derselben Stelle der Parameterzeilen ein neuer Name und gibt es den alten nicht mehr,
  ist es ein Umbenennen (vorwärts, Rückgängig oder Wiederholen): Wahl und Wert der Vorschau ziehen mit.
  Ein sonst verschwundener gewählter Parameter fällt aus der Wahl."
  (let [now (icollect [_ line (ipairs (parameter-lines s))] line.key)
        before (or s.param-names [])
        present (collect [_ name (ipairs now)] (values name true))
        known (collect [_ name (ipairs before)] (values name true))]
    (when (= (length now) (length before))
      (each [index name (ipairs now)]
        (let [old (. before index)]
          (when (and (not= old name) (not (. present old)) (not (. known name)))
            (when (not= nil (. s.values old))
              (tset s.values name (. s.values old))
              (tset s.values old nil))
            (when (and s.selected (= s.selected.kind :parameter) (= s.selected.id old))
              (set s.selected {:kind :parameter :id name}))))))
    (when (and s.selected (= s.selected.kind :parameter) (not (. present s.selected.id)))
      (set s.selected nil))
    (set s.param-names now)))

(fn follow-document [f]
  "Neue Revision: Modell neu prüfen, Fläche (außer während eines Zugs), Parameter, Vorschau (nur bei neuem Text und ohne
  offene Gruppe)."
  (let [s (state f) entry (active-entry f)]
    (set s.revision entry.doc.revision)
    (refresh-model s entry.doc)
    (let [old (level s)]
      (fix-trail s)
      (when (not= old (level s)) (set s.selected nil)))
    (follow-parameters s)
    (set s.values (initial-values s))
    (when (not (graph.gesture s.surface))
      (let [b (. (level s) :block)
            structure (.. b "|" (documents.text s.doc))]
        (when (not= structure s.structure)
          (set s.structure structure)
          (graph.set-graph s.surface (level-graph s) (level-positions s b))
          (set s.shown-current nil)
          (build-path-bar f))))
    (spawn-figure f)
    (apply-graph f)
    (update-inspector f)))

(fn leave [f]
  (let [s (state f)]
    (when (and s.root (not (active-entry f)))
      (remove-ui f))))

(fn sync [f]
  (let [s (state f) entry (active-entry f)]
    (when entry
      (if (or (not s.root) (not (engine.element? s.root)) (not= s.doc entry.doc) (not= s.code code-version))
          (build-ui f)
          (when (not= s.revision entry.doc.revision)
            (follow-document f)))
      (let [rest (resting? f)]
        (when (not= s.shown rest)
          (set s.shown rest)
          (place f)))
      ;; Raster: Der Schalter einer anderen Knotenfläche (Material) gilt auch hier.
      (let [wanted (= true (and f.settings f.settings.editor f.settings.editor.node-grid))]
        (when (and s.surface (not= wanted s.surface.raster-on)) (graph.set-raster s.surface wanted)))))
  true)

(fn step [f]
  "Je Schritt: Änderungen in die Aktionsliste, ein aufgeschobenes Neuanlegen nachholen, dann ein Schritt des Graphen der
  Vorschau mit ihren Werten."
  (let [s (state f) entry (active-entry f)]
    (when (and entry s.root s.apply-pending (not entry.doc.group))
      (apply-graph f))
    (when (and entry s.root)
      (when (and s.at (< s.at entry.doc.at) (not entry.doc.group))
        (session-lib.note-change f.session entry s.at))
      (when (not entry.doc.group) (set s.at entry.doc.at))
      (let [id (. f.ids "view.text")]
        (when (and id (not (engine.element-hidden? id))) (engine.set-element-hidden id true)))
      (when (and s.graph-ok s.entity (not (resting? f)))
        (each [name value (pairs s.values)]
          (when (not= (. s.model.parameters name :type) "trigger")
            (graphs.set-animation-parameter s.entity name value)))
        (graphs.advance-animation-graph s.entity TICK)
        (set s.live (graphs.capture-animation-graph s.entity))
        (show-live f)
        (engine.request-redraw))))
  true)

;;; Befehle

(fn run-group [f label commands]
  "Mehrere Befehle als ein Schritt der Geschichte; abgelehnt steht der Grund in der Statuszeile."
  (let [s (state f) entry (active-entry f)]
    (when (and entry (> (length commands) 0))
      (session-lib.begin-group f.session entry label)
      (var good true)
      (each [_ command (ipairs commands) &until (not good)]
        (let [(units reason) (session-lib.run f.session entry command)]
          (when (not units)
            (set good false)
            (message (t :app.animgraph.rejected {:cause (tostring reason)})))))
      (if good (session-lib.end-group f.session entry) (session-lib.cancel-group f.session entry))
      (set s.at entry.doc.at)
      (follow-document f)
      good)))

(fn target-of [end]
  (if (= end.node OUTPUT) OUTPUT (.. end.node "." end.port)))

(fn clip-state? [s name]
  (let [block (block-of s (. (level s) :block))
        state* (and block (. block.states name))]
    (and state* state*.fields state*.fields.clip true)))

(fn connect-check [f data]
  (let [s (state f)]
    (if (= (level-kind s) :machine)
        (if (= data.to.node ANY) (values false (t :app.animgraph.to_any))
            (or (= data.to.node ENTRY) (= data.from.node ENTRY)) (values false (t :app.animgraph.entry_fixed))
            (= data.from.node data.to.node) (values false (t :app.animgraph.to_self))
            true)
        (if (and data.to.port (data.to.port:find "^point%.")) (values false (t :app.animgraph.points_inspector))
            true))))

(fn connect [f data]
  (let [s (state f)
        b (. (level s) :block)]
    (if (= (level-kind s) :machine)
        (run-group f (t :app.animgraph.transition_new)
                   [{:do :add-transition :block b
                     :fields [["from" data.from.node] ["to" data.to.node]
                              (if (clip-state? s data.from.node) ["after" "end"] ["after" 1])
                              ["fade" 0.2]]}])
        (let [commands []
              to (target-of data.to)]
          (when (and data.moved data.moved.id (not= data.moved.id (at.target-key to)))
            (table.insert commands {:do :remove-line :line (.. b "/wire " data.moved.id)}))
          (table.insert commands {:do :connect :block b :from data.from.node : to})
          (run-group f (t :app.animgraph.wire) commands)))))

(fn edge-commands [s edges]
  "Befehle, die Kanten entfernen: Kabel (Zeile wire) oder alle Übergänge einer Kante, von hinten nach vorn."
  (let [b (. (level s) :block)
        commands []
        indices []]
    (each [_ edge (ipairs edges)]
      (if (= (level-kind s) :machine)
          (each [_ i (ipairs (or (. s.edge-transitions (tostring edge.id)) []))] (table.insert indices i))
          (when edge.id (table.insert commands {:do :remove-line :line (.. b "/wire " edge.id)}))))
    (table.sort indices (fn [a z] (> a z)))
    (each [_ i (ipairs indices)] (table.insert commands {:do :remove-line :line (.. b "/transition " i)}))
    commands))

(fn delete-check [data]
  (if (accumulate [fixed false _ id (ipairs (or data.nodes [])) &until fixed] (or (= id ANY) (= id OUTPUT) (= id ENTRY)))
      (values false (t :app.animgraph.fixed_nodes))
      true))

(fn delete-items [f data]
  (let [s (state f)
        b (. (level s) :block)
        commands (edge-commands s (or data.edges []))]
    (each [_ id (ipairs (or data.nodes []))]
      (table.insert commands (if (= (level-kind s) :machine) {:do :remove-state :block b :name id}
                                 {:do :remove-node :block b : id})))
    (set s.selected nil)
    (run-group f (t :app.animgraph.delete) commands)))

(fn new-id [s prefix]
  (let [b (. (level s) :block)]
    (var n 1)
    (while (or (at.line-of s.doc.data (.. b "/node " prefix n)) (at.line-of s.doc.data (.. b "/state " prefix n)))
      (set n (+ n 1)))
    (.. prefix n)))

(fn kind-fields [s kind]
  (let [number (. (parameters-of s "number") 1)
        trigger (. (parameters-of s "trigger") 1)
        machine (. (blocks-of s :machine) 1)]
    (case kind
      :clip [["clip" "idle"]]
      :mask [["root" "upper"]]
      :tilt [["root" "upper"]]
      :speed [["rate" 1]]
      :machine (if machine [["machine" machine]] nil)
      :oneshot (if trigger [["clip" "idle"] ["trigger" trigger]] nil)
      :blend1d (if number [["input" number]] nil)
      :blend2d (let [names (parameters-of s "number")]
                 (if (>= (length names) 2) [["input" (.. (. names 1) "," (. names 2))]] nil))
      _ [])))

(fn add-item [f kind]
  (let [s (state f)
        b (. (level s) :block)
        spot (or s.add-at [0 0])
        x (math.floor (. spot 1)) y (math.floor (. spot 2))]
    (set s.menu nil)
    (if (= kind "state")
        (let [name (new-id s "state")]
          (when (run-group f (t :app.animgraph.add)
                           [{:do :add-state :block b : name :fields [["clip" "idle"]]}
                            {:do :set-layout :block b :id name : x : y}])
            (set s.selected {:kind :state :id name})
            (graph.select s.surface name)))
        (let [id (new-id s kind)
              fields (kind-fields s kind)
              commands [{:do :add-node :block b : id : kind :fields fields}]]
          (when (= kind "blend1d")
            (table.insert commands {:do :add-point :block b :node id :fields [["clip" "idle"] ["at" 0]]})
            (table.insert commands {:do :add-point :block b :node id :fields [["clip" "walk"] ["at" 1]]}))
          (when (= kind "blend2d")
            (each [_ p (ipairs [[0 0] [1 0] [0 1]])]
              (table.insert commands {:do :add-point :block b :node id
                                      :fields [["clip" "idle"] ["at" (.. (. p 1) "," (. p 2))]]})))
          (table.insert commands {:do :set-layout :block b : id : x : y})
          (when (run-group f (t :app.animgraph.add) commands)
            (set s.selected {:kind :node : id})
            (graph.select s.surface id))))
    (update-inspector f)))

(fn add-menu-items [s]
  (if (= (level-kind s) :machine)
      [{:id "state" :label (t :app.animgraph.state)}]
      (icollect [_ kind (ipairs KIND-ORDER)]
        {:id kind :label (kind-label kind) :enabled (not= nil (kind-fields s kind))})))

(fn open-add-menu [f spot keyboard]
  (let [s (state f)]
    (set s.add-at [spot.world-x spot.world-y])
    (set s.menu (menus.context {:point [spot.x spot.y] :area [f.width f.height] :items (add-menu-items s)
                                :font (. f.fonts :body) :size (metrics.get :font-body) :keyboard keyboard
                                :on-action "animgraph-new"}))))

(fn enterable [s id]
  "Der Block, in den ein Knoten oder Zustand führt (Zustandsmaschine, Teilgraph), sonst nil."
  (let [block (block-of s (. (level s) :block))]
    (when block
      (if (= block.kind :graph)
          (let [node (. block.nodes id)]
            (and node (= node.kind "machine") node.fields.machine))
          (let [st (. block.states id)
                fields (and st st.fields)]
            (and fields (or fields.graph fields.machine)))))))

(fn enter [f id]
  "Steigt in die Zustandsmaschine oder den Teilgraphen des Knotens id (Doppelklick, Kontextmenü)."
  (let [s (state f)
        target (enterable s id)]
    (when (and target (block-of s target))
      (table.insert s.trail {:block target :path (.. (. (level s) :path) "/" id)})
      (set s.selected nil)
      (build-surface f)
      (update-inspector f)
      true)))

(fn leave-to [f depth]
  (let [s (state f)]
    (when (< depth (length s.trail))
      (for [i (length s.trail) (+ depth 1) -1] (table.remove s.trail i))
      (set s.selected nil)
      (build-surface f)
      (update-inspector f))))

(fn open-context [f data]
  (let [s (state f)]
    (if (and (= data.kind :node) data.id)
        (do
          (set s.context-id data.id)
          (set s.menu (menus.context {:point [data.x data.y] :area [f.width f.height]
                                      :items [{:id "enter" :label (t :app.animgraph.enter)
                                               :enabled (not= nil (enterable s data.id))}
                                              {:id "delete" :label (t :app.animgraph.delete)
                                               :enabled (and (not= data.id ANY) (not= data.id OUTPUT)
                                                             (not= data.id ENTRY))}]
                                      :font (. f.fonts :body) :size (metrics.get :font-body)
                                      :on-action "animgraph-context-choice"})))
        (= data.kind :canvas)
        (open-add-menu f data false))))

(fn open-word-menu [f data]
  "Klick auf das Wort oder die Zahl eines Zahleneingangs: an einen Parameter binden oder eine Zahl nehmen."
  (let [s (state f)
        (x y) (engine.mouse-canvas)
        items (icollect [_ name (ipairs (parameters-of s "number"))] {:id (.. "param:" name) :label name})]
    (table.insert items {:separator true})
    (table.insert items {:id "number" :label (t :app.animgraph.as_number)})
    (set s.pick {:node data.node :port data.port})
    (set s.menu (menus.context {:point [x y] :area [f.width f.height] :items items
                                :font (. f.fonts :body) :size (metrics.get :font-body)
                                :on-action "animgraph-word-choice"}))))

(fn bind-port [f choice]
  (let [s (state f)
        pick s.pick
        b (. (level s) :block)
        unit (.. b "/node " pick.node)
        value-unit (.. b "/value " pick.node "." pick.port)
        param (choice:match "^param:(.+)$")
        node (. (or (block-of s b) {:nodes {}}) :nodes pick.node)
        commands []]
    (set s.menu nil)
    (when (at.line-of s.doc.data value-unit) (table.insert commands {:do :remove-line :line value-unit}))
    (table.insert commands {:do :set-field :line unit :field pick.port
                            :value (or param (. (or (and node (. NUMBER-DEFAULTS node.kind)) {}) pick.port) 0)})
    (run-group f (t :app.animgraph.bind) commands)))

(fn value-gesture [f data]
  (let [s (state f) entry (active-entry f)
        b (. (level s) :block)]
    (when entry
      (case data.phase
        :begin (session-lib.begin-group f.session entry (t :app.animgraph.drag))
        :change (session-lib.replace f.session entry {:do :set-field :line (.. b "/node " data.node) :field data.port
                                                      :value data.value})
        :end (do (session-lib.end-group f.session entry) (set s.at entry.doc.at) (follow-document f))
        :cancel (do (session-lib.cancel-group f.session entry) (set s.at entry.doc.at) (follow-document f))
        _ nil))))

(fn move-nodes [f list]
  (let [s (state f)
        b (. (level s) :block)]
    (run-group f (t :app.animgraph.move)
               (icollect [_ item (ipairs list)]
                 (when (and (not= item.id ANY) (not= item.id ENTRY))
                   {:do :set-layout :block b :id item.id :x (math.floor item.x) :y (math.floor item.y)})))))

(fn arrange [f]
  (let [s (state f)
        unit (.. (. (level s) :block) "/layout")]
    (when (at.line-of s.doc.data unit)
      (run-group f (t :app.animgraph.move) [{:do :remove-line :line unit}]))))

(fn select-from [f data]
  (let [s (state f)
        node (. (or data.nodes []) 1)
        edge (. (or data.edges []) 1)
        machine (= (level-kind s) :machine)]
    (set s.selected (if (and node (not= node ANY) (not= node OUTPUT) (not= node ENTRY)) {:kind (if machine :state :node) :id node}
                        (and edge edge.id machine) {:kind :edge :id (tostring edge.id)}
                        ;; Ein gewählter Parameter bleibt, wenn die Fläche nur meldet, dass sie nichts mehr wählt.
                        (and s.selected (= s.selected.kind :parameter)) s.selected
                        nil))
    (update-inspector f)))

(fn header-tool [f id component]
  (let [s (state f)
        text (tostring component)
        index (tonumber (or (text:match "/transition (%d+)$") ""))
        b (. (level s) :block)]
    (case id
      :up (when (and index (> index 1))
            (when (run-group f (t :app.animgraph.priority_up)
                             [{:do :move-transition :block b : index :to (- index 1)}])
              (when (and s.selected (= s.selected.kind :edge)) (set s.selected nil) (update-inspector f true))))
      :down (when index
              (when (run-group f (t :app.animgraph.priority_down)
                               [{:do :move-transition :block b : index :to (+ index 1)}])
                (when (and s.selected (= s.selected.kind :edge)) (set s.selected nil) (update-inspector f true))))
      :remove (let [name (text:match "^parameter (.+)$")]
                   (when name
                     (set s.selected nil)
                     (run-group f (t :app.animgraph.remove_parameter) [{:do :remove-line :line text}])
                     (update-inspector f true)))
      _ nil)))

(fn preview-change [f widget value]
  "Wert eines Parameters für die Vorschau (nicht in der Datei)."
  (let [s (state f)
        name widget.animgraph-parameter
        p (and name s.model (. s.model.parameters name))]
    (when p
      (tset s.values name (case p.type
                            "number" (or (tonumber value) 0)
                            "boolean" widget.state.selected
                            _ value)))))

(fn choose-parameter [f name]
  "Wählt einen Parameter: Name, Art und Vorgabe stehen im Inspektor; Knoten und Kanten der Fläche sind abgewählt."
  (let [s (state f)]
    (set s.selected {:kind :parameter :id name})
    (when s.surface (graph.select s.surface nil))
    (update-inspector f)))

(fn add-parameter [f]
  (let [s (state f)]
    (var n 1)
    (while (at.line-of s.doc.data (.. "parameter param" n)) (set n (+ n 1)))
    (when (run-group f (t :app.animgraph.add_parameter) [{:do :add-parameter :name (.. "param" n) :type "number"}])
      (choose-parameter f (.. "param" n)))))

(fn install [callbacks frame-state]
  (set frame-fn frame-state)
  ;; Dokumentart nach Endung: hier, damit das Format mit seinem Modul geladen ist (wie beim Umgebungsreiter).
  (let [f (frame-state)]
    (when f.session (tset f.session.formats ".animgraph" :animgraph)))
  (tset callbacks "animgraph-path" (fn [button _action] (leave-to (frame) button.animgraph-depth)))
  (tset callbacks "animgraph-wire" (fn [_record data] (connect-check (frame) data)))
  (tset callbacks "animgraph-delete" (fn [_record data] (delete-check data)))
  (tset callbacks "animgraph-connected" (fn [_record data] (connect (frame) data)))
  (tset callbacks "animgraph-disconnected"
        (fn [_record edge] (let [f (frame)] (run-group f (t :app.animgraph.delete) (edge-commands (state f) [edge])))))
  (tset callbacks "animgraph-deleted" (fn [_record data] (delete-items (frame) data)))
  (tset callbacks "animgraph-add" (fn [_record spot] (open-add-menu (frame) spot (not spot.button))))
  (tset callbacks "animgraph-new" (fn [id _entry] (add-item (frame) id)))
  (tset callbacks "animgraph-context" (fn [_record data] (open-context (frame) data)))
  (tset callbacks "animgraph-context-choice"
        (fn [id _entry]
          (let [f (frame) s (state f) target s.context-id]
            (set s.menu nil)
            (if (= id "enter") (enter f target)
                (= id "delete") (delete-items f {:nodes [target] :edges []})))))
  (tset callbacks "animgraph-rejected" (fn [_record reason] (message reason)))
  (tset callbacks "animgraph-enter" (fn [_record data] (enter (frame) data.id)))
  (tset callbacks "animgraph-move" (fn [_record list] (move-nodes (frame) list)))
  (tset callbacks "animgraph-arrange" (fn [_record _data] (arrange (frame))))
  (tset callbacks "animgraph-choice" (fn [_record data] (select-from (frame) data)))
  (tset callbacks "animgraph-value" (fn [_record data] (value-gesture (frame) data)))
  (tset callbacks "animgraph-word" (fn [_record data] (open-word-menu (frame) data)))
  (tset callbacks "animgraph-word-choice" (fn [id _entry] (bind-port (frame) id)))
  (tset callbacks "animgraph-tool" (fn [_record id component _unit] (header-tool (frame) id component)))
  ;; Abschnitt „Parameter“ und Eckfenster der Vorschau.
  (tset callbacks "animgraph-preview-value" (fn [widget value] (preview-change (frame) widget value)))
  (tset callbacks "animgraph-parameter-choice" (fn [button _action] (choose-parameter (frame) button.animgraph-parameter)))
  (tset callbacks "animgraph-parameter-new" (fn [_button _action] (add-parameter (frame))))
  (tset callbacks "animgraph-preview-toggle"
        (fn [_button _action]
          (let [f (frame) s (state f)]
            (set s.corner-closed (not s.corner-closed))
            (place-corner f))))
  ;; Raster der Knotenfläche: gemerkt in den Editor-Einstellungen (editor.knoten-raster), für alle Knoteneditoren.
  (tset callbacks "animgraph-raster"
        (fn [_record data]
          (let [f (frame) editor (and f.settings f.settings.editor)
                save (. app-callbacks "settings-save")]
            (when editor (set editor.node-grid data.on) (when save (save))))))
  (tset callbacks "animgraph-fire"
        (fn [button _action]
          (let [s (state (frame))]
            (when (and s.entity s.graph-ok) (graphs.trigger-animation s.entity button.animgraph-parameter)))))
  callbacks)

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (let [keys []
        add (fn [prefix name] (table.insert keys (label-key prefix name)))]
    (each [kind schema (pairs check.kinds)]
      (add "kind" kind)
      (each [_ port (ipairs (or schema.inputs []))] (add "field" port))
      (each [_ port (ipairs (or schema.numbers []))] (add "field" port)))
    (add "kind" :machine)
    (each [_ names (pairs NODE-FIELDS)] (each [_ name (ipairs names)] (add "field" name)))
    (each [_ name (ipairs STATE-FIELDS)] (add "field" name))
    (each [_ name (ipairs [:from :to :when :after :event :fade :sync])] (add "field" name))
    keys))

{: state : leave : sync : step : place :build build-ui :remove remove-ui :install-callbacks install
 : enter : leave-to : layout : level-graph : label-keys}
