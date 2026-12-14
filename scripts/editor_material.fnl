;; Materialeditor. Ist ein `.material`-Dokument vorne, ist die Mitte die Knotenfläche: der Oberflächenknoten mit den
;; Werten der Datei und der Materialknoten, der die Vorschau trägt (Kugel, Würfel, Tafel, drei Umgebungen, eigene
;; Kamera): Zug im Bild dreht, Rad zoomt die Kamera, die Ecke ändert die Größe. Die Werte des gewählten Knotens stehen
;; zusätzlich im Inspektor des Editors, in der Bedienung wie Blender: ein freier Eingang trägt seinen Wert in der Zeile,
;; ein Griffzug ist ein Schritt der Geschichte.
;;
;;   (local material-ui (require :editor_material))
;;   (material-ui.install-callbacks callbacks frame-state)   ; beim Laden (F5), wie scene-ui
;;   (material-ui.leave f)  (material-ui.sync f)  (material-ui.step f)  (material-ui.place f)
;;
;; Der Text bleibt die Quelle: Jede Änderung ist ein Befehl auf der Zeile des Dokuments (auch die Lagen, Zeile
;; `layout`); danach folgen Fläche, Inspektor und Vorschaumodell der Revision.
;;
;; glb-Material (wie eine Material Instance in Unreal): Gehört das Dokument zu einem Teil eines Modells
;; (editor_material_base.fnl), zeigt jede Zeile, was gilt: den Wert der Datei (überschrieben, mit Marke) oder den der glb
;; (geerbt, gedämpft); die Karten der glb stehen als Knoten mit Kleinbild davor. Zurücksetzen nimmt die Zeile aus der
;; Datei; der Körper „Modell“ zeigt das Material am Modell selbst.
;;
;; Teile: editor_material_values.fnl (Eingänge, was je Feld gilt, Shading-Modell, Mischart, Domäne),
;; editor_material_preview.fnl (Material am Vorschaukörper), editor_material_inspector.fnl (Inspektor).
;; editor_material_insert.fnl (Katalog, Hinzufügen-Menü, Suche, freie Stelle, Anlegen).
(local engine (require :engine))
(local ui (require :ui))
(local form-value (require :ui_widgets_form_value))
(local graph (require :ui_widgets_graph))
(local graph-model (require :ui_graph_model))
(local editor-widgets (require :ui_widgets_editor))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local mt (require :material_text))
(local mg (require :material_graph))
(local faults (require :editor_material_faults))
(local node-images (require :editor_material_node_images))
(local compiler (require :editor_material_compile))
(local lookup (require :material_lookup))
(local catalog (require :material_nodes))
(local ramp (require :ui_widgets_ramp))
(local base-lib (require :editor_material_base))
(local parts-lib (require :editor_material_parts))
(local thumbnail-lib (require :editor_material_thumbnails))
(local menus (require :ui_widgets_menus))
(local preview-stage (require :editor_preview_stage))
(local values-lib (require :editor_material_values))
(local preview-lib (require :editor_material_preview))
(local inspector-ui (require :editor_material_inspector))
(local node-list (require :editor_material_node_list))
(local drop-lib (require :editor_material_drop))
;; Ebenen der Knotengruppen, Pfadleiste, Gruppenreiter (editor_material_nodegroups.fnl).
(local nodegroups (require :editor_material_nodegroups))
(local group-convert (require :editor_material_group_convert))
(local insert-lib (require :editor_material_insert))
(local checker (require :editor_material_checker))
(local keys (require :editor_keys))
(local {: t} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))

;; F5: Die Oberfläche hält Rückrufe des alten Skripts; eine neue Fassung dieses Moduls baut sie einmal neu.
(local code-version {})

;; Der Vorschaukörper steht am Ursprung einer eigenen Bühne der Engine (editor_preview_stage.fnl): eigene Ansicht im
;; Fenster des Materialknotens, eigenes Licht aus den Umgebungsdateien des Editors, kein Licht, Schatten, Nebel und
;; keine Verdeckung der Welt; die Welt bleibt unberührt.
(local STAGE :editor-material)
;; Der Körper füllt das Bild: Anteil der kürzeren Seite und Radius der Hüllkugel je Körper.
(local BODY-RADIUS {:sphere 0.5 :cube 0.87 :plate 0.75})
(local BODY-PATHS {:sphere "assets/editor/models/preview_sphere.glb"
                   :cube "assets/editor/models/preview_cube.glb"
                   :plate "assets/editor/models/preview_board.glb"})
(local BODY-Y {:sphere 0.5 :cube 0.5 :plate 0.45 :model 0.5})
;; Schalter der Vorschau: je Körper und Umgebung Kennung, Name (Hinweis) und Symbol.
(local BODIES [[:sphere :app.material.body_sphere "sphere"] [:cube :app.material.body_cube "cube"]
               [:plate :app.material.body_plate "plane"]])
(local ENVIRONMENTS [[:studio :app.material.env_studio "light"] [:day :app.material.env_day "sun"]
                     [:night :app.material.env_night "moon"]])
;; Von Anfang an brauchbar groß; was die Datei in `layout` nennt, gilt davor.
(local WINDOW-W 300)
(local WINDOW-H 225)

;; Die Eingänge des Oberflächenknotens (SECTIONS) und die Namen der festen Knoten: editor_material_values.fnl.
(local {: SECTIONS : SURFACE : OUTPUT} values-lib)
;; Knoten „Karten“: ersetzt die Anzeigeknoten der glb.
(local maps-ui (require :editor_material_maps))

(var frame-fn nil)

(fn frame [] (frame-fn))

(fn state [f]
  (or f.material
      (let [fresh {:path nil :doc nil :revision -1 :root nil :viewport nil :surface nil :inspector nil :selected SURFACE
                   :toolbar [] :body :sphere :environment :studio
                   ;; Bühne der Vorschau (Ansicht und Sonne), Kasten des Bilds und sein Halter mit Ausschnitt.
                   :preview nil :image nil :image-clip nil
                   ;; Schachbrett unter dem Bild (Zeichnung im Halter, vor dem Kasten).
                   :checker nil
                   :yaw (. (thumbnail-lib.default-view 1 1) :yaw) :pitch (. (thumbnail-lib.default-view 1 1) :pitch) :entity nil :model nil :at nil
                   :value-entry nil :collapsed {} :ramps {} :programs {} :program-keys {} :program nil
                   ;; Erbe über das Elternmaterial (Zeile `parent`), Werte und zusammengelegtes Dokument.
                   :parent nil :effective nil
                   ;; Stand der Kette, damit eine Änderung am Elternmaterial sofort folgt.
                   :parent-stamp nil}]
        (set f.material fresh)
        fresh)))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

;;; Dokument und Werte

(fn root-entry [f]
  "Der Reiter vorn, wenn er ein Material oder eine Knotengruppe ist (Gruppenreiter)."
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (or (= entry.doc.format :material) (= entry.doc.format :nodegroup)) entry)))

(fn active-entry [f]
  "Der Eintrag, dessen Dokument die Fläche zeigt und bearbeitet: die gezeigte Ebene einer Knotengruppe, sonst
  der Reiter selbst. Vorschau, Erbe und Pfad gehören der Wurzel (root-entry)."
  (nodegroups.shown-entry f (root-entry f)))

(fn group-doc? [document]
  (and document (= document.format :nodegroup)))

(fn port-id [section field] (.. section.line "." field.name))

(fn split-port [id]
  (id:match "^([^.]+)%.(.+)$"))

(fn number-value [document line field]
  (let [value (mt.value-at document line field)]
    (when (= (type value) :number) value)))

(fn list-value [document line field]
  (let [value (mt.value-at document line field)]
    (when (= (type value) :table) value)))

;;; Graph aus dem Text

(fn port-of-field [s document section field]
  {:id (port-id section field) :label (t field.label)
   :state (values-lib.field-state s document section.line field.name)
   :value (if (= field.type :color)
              {:kind :color :value (values-lib.shown-value s document section field)}
              {:kind :number :value (values-lib.shown-value s document section field)
               :min field.min :max field.max :step field.step})})

(fn body-ids [s]
  "Die Körper der Vorschau; mit einer Quelle des Erbes zuerst das Modell selbst."
  (let [list []]
    (when s.base (table.insert list [:model :app.material.body_model "figure"]))
    (each [_ pair (ipairs BODIES)] (table.insert list pair))
    list))

(fn strip-of [s]
  "Schalter über der Vorschau als Symbolgruppen (wie Godots Vorschauknöpfe): Körper, Licht und rechts allein
  „Kamera zurücksetzen“; der Name steht im Hinweis."
  (let [cells []]
    (each [_ pair (ipairs (body-ids s))]
      (let [label (t (. pair 2))]
        (table.insert cells {:id (. pair 1) : label :hint label :symbol (. pair 3) :group :body
                             :on (= s.body (. pair 1))})))
    (each [_ pair (ipairs ENVIRONMENTS)]
      (let [label (t (. pair 2))]
        (table.insert cells {:id (. pair 1) : label :hint label :symbol (. pair 3) :group :light
                             :on (= s.environment (. pair 1))})))
    (let [label (t :app.material.recenter)]
      (table.insert cells {:id :camera : label :hint label :symbol "reset" :end true}))
    cells))

(fn label-of [prefix name]
  (t (.. "app.material." prefix "." (pick-values 1 (name:gsub "-" "_")))))

(fn number-row [node field]
  {:kind :number :value (mg.field-value node field.name) :min field.min :max field.max :step field.step})

(fn node-rows [node source]
  "Die Eingänge eines Knotens: erst die mit Kabel, dann die Felder am Knoten (Wertzeile ohne Anschluss)."
  (let [rows []
        taken {}]
    (each [_ port (ipairs node.spec.inputs)]
      (let [field (and port.field (catalog.field-of node.kind port.field))]
        (when field (tset taken field.name true))
        (when (or (not= node.kind "triplanar") (not= port.id "factor")
                  (and (= (mg.field-value node "space") "normal") (mg.second-normal-path node))
                  (?. source :wires (.. node.id ".factor")))
          (table.insert rows {:id port.id :label (label-of "field" port.id) :value (and field (number-row node field))}))))
    (each [_ field (ipairs node.spec.fields)]
      (when (and field.row (not (. taken field.name)))
        (case field.type
          :list (let [list (mg.field-value node field.name)]
                  (for [index 1 (if (= (mg.field-value node "dimensions") "3d") 3 2)]
                    (table.insert rows {:id (.. "field." field.name "." index) :fixed true
                                        :label (.. (label-of "field" field.name) " " (. ["X" "Y" "Z"] index))
                                        :value {:kind :number :value (. list index) :min field.min :max field.max :step 1}})))
          ;; Drei Zahlen (Mapping): je Achse eine Zeile wie in Blender.
          :vec (let [list (mg.field-value node field.name)]
                 (for [index 1 3]
                   (table.insert rows {:id (.. "field." field.name "." index) :fixed true
                                       :label (.. (label-of "field" field.name) " " (. ["X" "Y" "Z"] index))
                                       :value {:kind :number :value (. list index) :min field.min :max field.max
                                               :step field.step}})))
          :color (table.insert rows {:id (.. "field." field.name) :fixed true :label (label-of "field" field.name)
                                     :value {:kind :color :value (mg.field-value node field.name)}})
          _ (table.insert rows {:id (.. "field." field.name) :fixed true :label (label-of "field" field.name)
                                :value (number-row node field)}))))
    rows))

(fn output-rows [node]
  "Die Ausgänge eines Knotens; einer allein bleibt ohne Namen (bump heißt Normale), mehrere tragen ihren Namen."
  (let [list (catalog.outputs-of node.kind)]
    (if (= node.kind "bump") [{:id "out" :label (t :app.material.field.normal)}]
        (= (length list) 1) [{:id (. list 1 :id) :label ""}]
        (icollect [_ port (ipairs list)]
          {:id port.id :label (if (and (= node.spec.group :pattern) (= port.id "out"))
                                 (t :app.material.pattern_output) (label-of "output" port.id))}))))

(fn source-port [node-id port s first-port]
  "Der Ausgang für den Befehl connect: nur bei Arten mit mehreren Ausgängen, sonst nil (die Zeile nennt ihn nicht).
  `out` fällt nur weg, wenn er der erste Ausgang des Knotens auf der Fläche ist (s, freiwillig); ein
  Aufruf mit den Ausgängen farbe und out nannte sonst keinen. Beim neuen Aufruf liefert der Plan den ersten Ausgang."
  (let [node (and s s.surface (. s.surface.model.by-id node-id))
        first (or first-port (?. node :outputs 1 :id))]
    (when (and port (or (not= port "out") (and first (not= first "out")))) port)))

(fn wire-end [to]
  "Knoten und Anschluss des Ziels eines Kabels, wie die Fläche sie nennt."
  (let [(node port) (to:match "^(.-)%.(.+)$")]
    (values node (if (= node SURFACE) to port))))

(fn target-of [end]
  "Das Ziel eines Kabels im Text aus einem Ende der Fläche."
  (if (= end.node SURFACE) end.port (.. end.node "." end.port)))

;;; Aufruf einer Knotengruppe (minimal): Anschlüsse aus der Gruppe oder ein Fehlerknoten

(fn call-group [node read]
  "Ein- und Ausgänge der aufgerufenen Gruppe: {:title :inputs [{:id :type :default :min :max}] :outputs [id]} oder
  nil und der Grund (fehlende, unlesbare oder falsche Datei, Pfad außerhalb)."
  (let [part (and (not node.bad) (mt.field-of node.line "path"))
        path (and part (lookup.project-path part.value))
        (document reason) (if path (read path) (values nil (t :app.material.group_path_expected)))]
    (if (not document) (let [given (tostring (and part part.value))
                             text (tostring reason)]
                         ;; Der Leser nennt den Pfad meist schon selbst.
                         (values nil (if (text:find given 1 true) text (.. given ": " text))))
        (not= document.format :nodegroup) (values nil (t :app.material.not_nodegroup {: path}))
        (nodegroups.interface document path))))

(fn call-of [node]
  "Die aufgerufene Gruppe eines Knotens im Inspektor (derselbe Leser wie die Fläche dieses Stands), sonst nil."
  (let [s (state (frame))]
    (call-group node (or s.group-read (base-lib.group-reader (frame))))))

(fn call-rows [node group]
  "Je Eingang der Gruppe eine Zeile: Zahl und Farbe mit Wert (Feld am Aufruf überschrieben, sonst die Vorgabe der
  Gruppe gedämpft), Vektor und Bild nur als Anschluss."
  (icollect [_ input (ipairs group.inputs)]
    (let [part (mt.field-of node.line input.id)
          given (and part (mt.typed part.value))
          number? (= input.type "number")
          color? (= input.type "color")
          fits (if number? (= (type given) :number)
                   color? (and (= (type given) :table) (= (length given) 3)))
          default (if number? (if (= (type input.default) :number) input.default 0)
                      (if (= (type input.default) :table) input.default [0 0 0]))
          value (if fits given default)]
      {:id input.id :label input.id
       :state (when (or number? color?) (if fits :overridden :inherited))
       :value (if number? {:kind :number : value :min (or input.min (math.min 0 value))
                           :max (or input.max (math.max 1 value)) :step 0.01}
                  color? {:kind :color :value [(. value 1) (. value 2) (. value 3)]})})))

(fn node-title [node group source]
  (if group group.title
      (not node.spec) node.kind
      (or (= node.kind "sample") (= node.kind "texture"))
      (let [wire (and source (= node.kind "sample") (. source.wires (.. node.id ".image")))
            image (if wire (. source.by-id wire.from) node)
            path (and image image.spec (mg.field-value image "path"))
            file (and (= (type path) :string) (path:match "([^/]+)$"))
            title (label-of "kind" node.kind)]
        (if file (.. title ": " file) title))
      (or node.spec.param (= node.kind "switch"))
      (.. (label-of "kind" node.kind) ": " (tostring (mg.field-value node "name")))
      (label-of "kind" node.kind)))

(fn connected-map [document]
  "Die sichtbare Quelle eines wirksamen Oberflächenkabels, auch vor dem Absenken und hinter einem Schalter."
  (let [s (state (frame))
        out s.compiled
        source (mg.read-graph (or s.effective document))
        result {}]
    (each [_ wire (ipairs source.wire-list)]
      (let [field (wire.key:match "^surface%.(.+)$")]
        (when (and field (?. out :surface-wires field)
                   (or (and (not= field "opacity") (not= field "mask"))
                       (and (= field out.alpha.input) (= out.alpha.kind :live))))
          (let [node (. source.by-id wire.from)
                group (and node (= node.kind "nodegroup") (call-group node s.group-read))]
            (tset result field {:source (if node (node-title node group source)
                                            (= wire.from maps-ui.ID) (t :app.material.node_maps)
                                            wire.from)})))))
    result))

(fn maps-node? [id]
  "Der Knoten „Karten“: fest (nicht löschbar), keine Zeile node, Lage in layout wie jeder Knoten."
  (= id maps-ui.ID))

(fn shown-graph [s document]
  ;; Eine abgewiesene Elternkette lässt sich weiterhin an ihren lokalen Knoten reparieren.
  (if (or (group-doc? document) (?. s :parent :reason)) document s.effective))

(fn preview-row [class]
  (when (or (= class :live) (= class :image)) {}))

(fn display-node [node class fault group group-reason source]
  "fault: Grund am Knoten (editor_material_faults) oder nil. Ein Knoten mit Grund hat keine Bildzeile, ein Aufruf
  behält sie; ob sein Bild gelingt, entscheidet die verzögerte Auswertung (editor_material_node_images)."
  (if (= node.kind "nodegroup")
      (if group
          {:id node.id :title group.title : fault
           :badge (if (or fault (= class :bad)) (t :app.material.badge_error)
                      (t :app.material.badge_group))
           ;; Symbol „öffnen“ im Titel (Godot: Stift); Doppelklick und Eingabe ebenso.
           :title-symbol {:symbol "draw" :hint (t :app.material.group_open)}
           :inputs (call-rows node group)
           :outputs (icollect [_ id (ipairs group.outputs)]
                      ;; Ein Ausgang allein bleibt ohne Namen wie im Katalog.
                      {: id :label (if (= (length group.outputs) 1) "" id)})
           :preview (preview-row class)}
          {:id node.id :title (t :app.material.kind.nodegroup) :error (or fault group-reason)})
      node.spec
      {:id node.id :title (node-title node nil source) : fault
       :badge (if (or fault (= class :bad)) (t :app.material.badge_error)
                  (= class :image) (t :app.material.badge_baked)
                  (= class :live) (t :app.material.badge_live))
       :inputs (node-rows node source)
       :outputs (output-rows node)
       :outputs-first (= node.spec.group :pattern)
       :preview (when (not (or fault node.spec.color (= node.kind "texture"))) (preview-row class))
       :window (when (= node.kind "ramp") {:w 200 :h 62 :fixed true})}
      {:id node.id :title node.kind :error (t :app.material.unknown_kind)}))

(fn measure-added [s document id read]
  ;; Für die endgültige Lage genügt der noch unverkabelte Knoten; er muss nicht auf der Fläche liegen (Kopie).
  (let [node (. (mg.read-graph document) :by-id id)]
    (when node
      (let [class (if (mg.image-root? (mg.effective-domain s.effective) node) :image node.spec.class)
            (group reason) (when (= node.kind "nodegroup") (call-group node read))
            source (if (group-doc? document) (nodegroups.display-node node class nil {} read {})
                       (display-node node class nil group reason))]
        (graph.measure-node s.surface source)))))

(fn material-graph-of [document s]
  "Die Knoten der Datei: Oberfläche (Werte in den Zeilen), Material mit der Vorschau und alles aus dem Katalog.
  Die Kante Oberfläche → Material fehlt, wenn die Datei sie mit `output surface=false` getrennt nennt."
  (let [inputs []
        compiled s.compiled
        errors (faults.shown s)
        notes (faults.notes-by-wire s)
        shown (shown-graph s document)
        source (mg.read-graph shown)
        nodes []
        edges (if (mt.output-off? shown) [] [{:from SURFACE :from-port "out" :to OUTPUT :to-port "surface"}])
        ;; Eingänge mit Kabel (auch Fehlerkabel) und die ausgeblendeten ungelesenen.
        wired (collect [_ line (ipairs source.wire-list)] (values line.key true))
        hidden []
        read s.group-read
        calls {}]
    ;; Ungelesen und ohne Kabel steht ein Eingang nicht im Knoten (wie Godots ausgeschaltete Abschnitte); mit Kabel
    ;; bleibt er gedämpft stehen, damit das Kabel ein Ziel hat.
    (fn add-input [port]
      (if (and port.unused (not (. wired port.id)))
          (table.insert hidden port.label)
          (table.insert inputs port)))
    (each [_ section (ipairs SECTIONS)]
      (each [_ field (ipairs section.fields)]
        (when (or (= field.type :color) (= field.type :number))
          (let [port (port-of-field s document section field)]
            (set port.fixed (not (and (= section.line "surface") (. catalog.SURFACE-WIRES field.name))))
            ;; Shading-Modell: Was es nicht liest, steht gedämpft und ohne Wert (wie Unreal).
            ;; Mischart: Deckkraft, Maske und Schwelle nur, wo sie gelesen werden.
            (set port.unused (not (values-lib.reads? s document section.line field.name)))
            (add-input port)))))
    ;; Eckpunkt-Ausgang (Unreal World Position Offset): nur ein Kabel, kein Wert.
    (add-input {:id "surface.offset" :label (t :app.material.offset) :unused (values-lib.decal? s document)})
    ;; Knoten „Karten“: die Bilder, die gelten (Datei, Elternmaterial, glb), Ausgänge je Kanal.
    (let [node (maps-ui.node-of s document label-of)]
      (when node (table.insert nodes node)))
    (each [_ node (ipairs source.nodes)]
      (let [class (. compiled.classes node.id)
            (group group-reason) (when (= node.kind "nodegroup") (call-group node read))]
        (when group (tset calls node.id group))
        (table.insert nodes (display-node node class (. errors.by-node node.id) group group-reason source))))
    (each [_ line (ipairs source.wire-list)]
      (let [(to port) (wire-end line.key)
            reason (. errors.by-wire line.key)
            note (and (not reason) (. notes line.key))]
        (table.insert edges {:from line.from
                             :from-port (let [node (. source.by-id line.from)
                                              output (and node (catalog.output-of node.kind line.from-port))
                                              call (. calls line.from)]
                                          (if (= line.from maps-ui.ID) (or line.from-port "color")
                                              ;; Aufruf: der genannte Ausgang, ohne Namen der erste group-output.
                                              call (or line.from-port (. call.outputs 1) "out")
                                              output output.id "out"))
                             :to to :to-port port :id line.key
                             :error (and reason true) :note (and note true) :label (or reason note)})))
    (table.insert nodes {:id SURFACE :title (t :app.material.node_surface) : inputs :outputs [{:id "out" :label ""}]
                         ;; Eine gedämpfte Zeile nennt die Zahl der ausgeblendeten Eingänge, der Hinweis ihre Namen.
                         :rows (when (> (length hidden) 0)
                                 [{:text (t :app.material.unused {:n (length hidden)}) :symbol "eye-off"
                                   :hint (table.concat hidden ", ")}])
                         :badge (let [shading (if (values-lib.decal? s document) (t :app.material.domain.decal)
                                                  (t (.. "app.material.shading." (values-lib.shading-now s document))))
                                      blend (if (values-lib.decal? s document)
                                                (values-lib.decal-blend s document)
                                                (values-lib.blend-now s document))]
                                  (if (= blend "opaque") shading
                                      (.. shading " · " (t (.. "app.material.blend." blend)))))})
    (table.insert nodes
                  (let [size (list-value document "layout" "output-size")]
                    {:id OUTPUT :title (t :app.material.node_output) :sink true :fault errors.material
                     :inputs [{:id "surface" :label (t :app.material.output_input)}]
                     :strip (strip-of s)
                     :window {:w (if size (. size 1) WINDOW-W) :h (if size (. size 2) WINDOW-H)}}))
    {: nodes : edges}))

(fn graph-of [document s]
  "Die Knoten des gezeigten Dokuments: ein Material oder eine Knotengruppe (Ebene, Gruppenreiter)."
  (if (group-doc? document) (nodegroups.graph-of document s) (material-graph-of document s)))

(fn positions-of [document]
  "Die Lagen aus der Zeile layout; nennt die Datei keine, gilt die gerechnete Anordnung."
  (let [result {}
        line (mt.line-of document "layout")]
    (when line
      (each [_ part (ipairs line.parts)]
        (when (and part.key (not= part.key "output-size"))
          (let [spot (mt.numbers part.value)]
            (when (and spot (= (length spot) 2)) (tset result part.key spot))))))
    result))

(fn recompile [f s busy]
  "Bei einer Strukturänderung gehören die Fehler sofort zur neuen Fassung. Im Wertzug genügen die Portwerte."
  (let [shape (compiler.topology s.effective)
        stamp (base-lib.chain-stamp f s.group-chain)
        read (base-lib.group-reader f)
        changed (or (not busy) (not= s.compiled-shape shape) (not= s.compiled-prefix s.level-prefix)
                    (and (not= stamp s.group-stamp)
                         (accumulate [diff false _ path (ipairs s.group-chain.paths) &until diff]
                           (not= (compiler.topology (s.group-read path)) (compiler.topology (read path))))))]
    ;; Auch nach einer Strukturänderung warten Bildarbeit und Modellneuaufbau bis zum Loslassen.
    (set s.entry-group (and busy true))
    (when changed
      (set s.group-read read)
      (set s.compiled (compiler.compile s.effective read s.link s.level-prefix nil true))
      (set s.compiled-shape shape)
      (set s.compiled-prefix s.level-prefix)
      (set s.group-chain (when (and s.compiled.groups (> (length s.compiled.groups) 0))
                           {:paths s.compiled.groups})))
    (set s.group-stamp (if changed (base-lib.chain-stamp f s.group-chain) stamp))
    changed))

(local GROUP-INPUT-SHAPE ["type" "min" "max"])

(fn structure-of [document s]
  "Was einen neuen Graphen verlangt: Knoten, Kabel, Einteilung, Fehler; Werte nicht, die führen die Zeilen nach."
  (let [parts []]
    (let [layout (mt.line-of document "layout")]
      (when layout (table.insert parts layout.text)))
    (each [_ line (ipairs (. (shown-graph s document) :lines))]
      (when (or (= line.name "wire") (= line.name "layout") (= line.name "output")) (table.insert parts line.text))
      (when (= line.name "node")
        (let [name (mt.field-of line "name")
              path (and (or (= line.node-kind "sample") (= line.node-kind "texture")) (mt.field-of line "path"))]
          (when (= line.node-kind "triplanar")
            (let [space (mt.field-of line "space")
                  second (mt.field-of line "path-b")]
              (table.insert parts (or (?. space :value) "color"))
              (table.insert parts (if (and second (not= second.value "")) "two" "one"))))
          (when path (table.insert parts path.raw))
          (let [dimensions (mt.field-of line "dimensions")]
            (when dimensions (table.insert parts dimensions.raw)))
          (table.insert parts (.. line.key " " (tostring line.node-kind) " " (or (and name name.raw) "")))))
      ;; Art und Grenzen eines Gruppeneingangs bestimmen seine Wertzeile (Zahl oder Farbe); nur
      ;; der Wert (default) wird nachgeführt.
      (when (and (= line.name "node") (= line.node-kind "group-input"))
        (each [_ name (ipairs GROUP-INPUT-SHAPE)]
          (let [part (mt.field-of line name)]
            (table.insert parts (if part part.raw "-"))))))
    ;; Erbe: Welche Felder überschrieben sind und welche Karten der glb gelten, zeichnet die Fläche neu.
    (each [_ section (ipairs SECTIONS)]
      (each [_ field (ipairs section.fields)]
        (table.insert parts (tostring (values-lib.field-state s document section.line field.name)))))
    ;; Knoten „Karten“: welche Bilder gelten (auch abgesenkte Bildknoten).
    (table.insert parts (mg.signature (maps-ui.rows-of s document)))
    (table.insert parts (.. "shading " (values-lib.shading-now s document) " blend " (values-lib.blend-now s document)))
    (table.insert parts (or s.group-stamp ""))
    (table.insert parts (nodegroups.structure-key s))
    (table.insert parts (mg.signature s.compiled.surface-wires))
    (table.insert parts (mg.signature s.compiled.alpha))
    (.. (table.concat parts "\n") (mg.signature s.compiled.classes) (mg.signature s.compiled.errors))))

(fn status-reasons [f]
  "Gründe des Materials im Reiter vorn für Meldungszelle und Konsole; nil, solange die Übersetzung nicht zu ihm
  gehört (anderer Reiter, noch nicht gebaut) oder kein Material vorn ist (auch im Gruppenreiter)."
  (let [s f.material
        entry (and f.session (session-lib.active f.session))]
    (when (and s s.compiled entry (= entry.doc.format :material) (= s.root-doc entry.doc))
      (faults.root-reasons s))))

(fn report-errors [f s]
  "Meldezeile, jeder Text einmal: im Gruppenreiter die Fehler. Die Fehler eines Materials
  zeigt die Meldungszelle als Stand (status-reasons)."
  (let [root (root-entry f)
        reasons (if (and root (group-doc? root.doc) (= s.root-doc root.doc))
                    (icollect [_ item (ipairs s.compiled.errors)] item.reason)
                    [])
        text (table.concat reasons "; ")]
    (when (not= text s.reported)
      (set s.reported text)
      (when (> (length text) 0) (message text)))))

(fn place-ramps [f]
  "Die Rampen liegen im freien Fenster ihres Knotens; unter der Stufe 75 % reicht es nicht für Griffe und Farbfeld."
  (let [s (state f)
        at-home (>= (graph-model.zoom-of (. s.surface :model)) 0.75)]
    (each [id record (pairs s.ramps)]
      (let [(x y w h) (graph.screen-of-window s.surface id)
            (vx vy vw vh) (engine.element-rect (. s.surface :view))
            seen (and x (< x (+ vx vw)) (< y (+ vy vh)) (> (+ x w) vx) (> (+ y h) vy))]
        (engine.set-element-hidden record.root (not seen))
        (when seen (ramp.set-rect record x y w h (not at-home)))))))

(fn stops-list [node]
  (let [flat (mg.field-value node "stops") out []]
    (for [index 1 (/ (length flat) 4)]
      (let [at (* 4 (- index 1))]
        (table.insert out [(. flat (+ at 1)) (. flat (+ at 2)) (. flat (+ at 3)) (. flat (+ at 4))])))
    out))

(fn ramp-style-of [node]
  "Übergang und Farbraum der Rampe für die Leiste im Knoten; linear in RGB ist die Vorgabe (nil)."
  (let [mode (mg.field-value node "interpolation")
        space (mg.field-value node "space")]
    (when (or (not= mode "linear") (not= space "rgb"))
      {:interpolation mode :space space})))

(fn sync-ramps [f document]
  (let [s (state f)
        source (mg.read-graph (shown-graph s document))
        wanted {}]
    (each [_ node (ipairs source.nodes)]
      (when (= node.kind "ramp")
        (tset wanted node.id node)
        (if (. s.ramps node.id)
            (when (not s.ramp-group)
              (ramp.set-stops (. s.ramps node.id) (stops-list node))
              (ramp.set-style (. s.ramps node.id) (ramp-style-of node)))
            (let [(x y w h) (graph.screen-of-window s.surface node.id)
                  record (ramp.create {:parent s.surface.hit :rect [(or x 0) (or y 0) (or w 200) (or h 62)] :stops (stops-list node)
                                       :style (ramp-style-of node)
                                       :on-change "material-ramp" :on-drag "material-ramp-drag"
                                       :font (. f.fonts :body) :area [f.width f.height]})]
              (set record.material-node node.id)
              (tset s.ramps node.id record)))))
    (each [id record (pairs s.ramps)]
      (when (not (. wanted id))
        (engine.remove-element record.root)
        (tset s.ramps id nil)))
    (place-ramps f)))

(fn refresh-values [f s document]
  "Laufende Griffe lesen ihre Werte direkt. Die vorbereitete Übersetzung und die Bildplätze ruhen."
  (let [surface s.surface
        source (mg.read-graph (shown-graph s document))]
    (each [_ n (ipairs source.nodes)]
      (when (. surface.model.by-id n.id)
        (let [rows (if (= n.kind "group-input") [{:id "default" :value (nodegroups.input-value n)}]
                       (= n.kind "nodegroup") (let [group (call-group n s.group-read)]
                                                (and group (call-rows n group)))
                       n.spec (node-rows n source))]
          (each [_ port (ipairs (or rows []))]
            (when port.value (graph.set-port-value surface n.id port.id port.value.value))))))
    (each [_ section (ipairs SECTIONS)]
      (each [_ field (ipairs section.fields)]
        (when (or (= field.type :color) (= field.type :number))
          (graph.set-port-value surface SURFACE (port-id section field)
                                (values-lib.shown-value s document section field)))))
    (sync-ramps f document)))

(fn refresh-ports [f document rebuild translated]
  (let [s (state f) surface s.surface]
    (when surface
      (if (or (graph.gesture surface) (and s.entry-group (not translated)))
          (refresh-values f s document)
          (let [structure (structure-of document s)]
            (if (or rebuild (not= structure s.structure))
                (let [fresh (graph-of document s)]
                    (set s.structure structure)
                    ;; Die neuen Zeilen übernehmen im Zug die vorhandenen Bildbindungen desselben Knotens.
                    (when s.entry-group
                      (each [_ node (ipairs fresh.nodes)]
                        (when node.preview
                          (set node.preview.texture (?. surface.model.by-id node.id :preview :texture)))))
                    (graph.set-graph surface fresh (positions-of document))
                    (sync-ramps f document)
                    (inspector-ui.update-inspector f))
                (refresh-values f s document))))
      (report-errors f s))))

;;; Neue Fassung des Dokuments

(fn settle-root [f s root report]
  "Erbe, wirksames Dokument der Vorschau (s.effective) und Vorsatz der gezeigten Ebene für die Wurzel root: beim
  Material die Kette glb → Elternmaterial → Abweichungen, beim Gruppenreiter das Hüllmaterial oder das
  Material von „Vorschau in“. report: Gründe einer abgelehnten Kette in die Meldezeile."
  (if (nodegroups.group-root? root)
      (do (set s.parent nil)
          (set s.parent-stamp nil)
          (set s.effective (nodegroups.preview-document f s root))
          (set s.context-stamp (and root.preview-in (base-lib.chain-stamp f s.context-chain))))
      (do (set s.parent (base-lib.parent-of f root.doc.data))
          (set s.parent-stamp (base-lib.chain-stamp f s.parent))
          (when (and report s.parent s.parent.reason) (message s.parent.reason))
          (let [(merged reason) (base-lib.effective f s.path)]
            (when (and report (not merged) reason) (message reason))
            ;; Abgelehnte Kette: Die ganze Datei wirkt nicht, es gilt die glb (leeres Material) — nicht die eigenen
            ;; Abweichungen der Datei.
            (set s.effective (or merged (base-lib.empty-effective))))))
  (set s.root-revision root.doc.revision)
  (set s.level-prefix (nodegroups.level-prefix f s root)))

(fn show-elsewhere [f]
  "Vorschau und alle angewandten Teile zeigen den neuen Stand. Am Körper „Modell“ baut apply-values die anderen Teile mit;
  nur wenn es das tat, lässt refresh-touched dieses Modell aus. Sonst der Weg über alle Modelle, danach die Werte."
  (let [s (state f)
        beside (preview-lib.apply-values f)]
    (set s.follow-due nil)
    (parts-lib.refresh-touched f beside)
    (when (and (not beside) s.base (= s.model s.base.model))
      (preview-lib.apply-values f))))

(fn follow-document [f]
  "Nach jeder neuen Fassung: Zeilen der Fläche und Vorschaumodell. Ein Wertzug führt seine Portwerte nach, ein neues Kabel auch seine Fehler."
  (let [s (state f) entry (active-entry f) root (root-entry f)]
    (when entry
      (set s.revision entry.doc.revision)
      (var elsewhere s.follow-due)
      (let [busy (or entry.doc.group (and s.surface (graph.gesture s.surface)))
            ;; Ein anderes Elternmaterial (Wahl im Inspektor, Rückgängig) ändert Erbe und Vorgaben aller
            ;; Felder: Inspektor neu und die Teile der Szene wie bei follow-parent.
            parent-before (and s.parent s.parent.path)]
        ;; Die Vorschau zeigt das zusammengelegte Dokument (Kette glb → Elternmaterial → Abweichungen), die Fläche
        ;; den wirksamen Graphen (oder die gezeigte Gruppe); beides folgt jeder neuen Fassung.
        (settle-root f s root false)
        (refresh-ports f entry.doc.data false (recompile f s busy))
        (when (not= parent-before (and s.parent s.parent.path))
          (inspector-ui.remove-inspector s)
          (inspector-ui.update-inspector f)
          (set elsewhere true)))
      (if elsewhere (show-elsewhere f) (preview-lib.apply-values f)))))

(fn follow-parent [f]
  "Ein Elternmaterial hat sich geändert (gesichert, offen geändert oder auf der Platte): Vorschau, geerbte Werte und
  die Teile der Szene folgen sofort, ohne neuen Aufbau. Die Knoten der Fläche folgen dem wirksamen Graphen."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (settle-root f s (root-entry f) true)
      (let [busy (or entry.doc.group (graph.gesture s.surface))]
        (refresh-ports f entry.doc.data false (recompile f s busy)))
      (inspector-ui.remove-inspector s)
      (inspector-ui.update-inspector f)
      ;; Wie Kinder in der Szene: Alle hier angewandten Teile zeigen den neuen Stand sofort.
      (show-elsewhere f)
      true)))

;;; Bühne

(fn floating [f]
  "Das gelöste Fenster des aktiven Materials im Editorfenster oder nil."
  (let [entry (root-entry f)
        path (and entry (session-lib.path entry))]
    (and path f.dock f.dock.floating (. f.dock.floating path))))

(fn host-parent [f]
  "Wohin die Fläche gehört: in den Inhalt des gelösten Fensters, sonst in den Ansichtsbereich."
  (let [item (floating f)]
    (if (and item item.window item.window.content (engine.element? item.window.content))
        item.window.content
        (. f.pane-ids :view))))

(fn area-values [f]
  "Die Fläche unter dem Reiterband, im gelösten Fenster dessen Inhalt, als vier Werte (je Schritt ohne Tabelle)."
  (let [item (floating f)]
    (if (and item item.window item.window.content (engine.element? item.window.content))
        (let [(x y w h) (engine.element-rect item.window.content)]
          (values x y (math.max 1 w) (math.max 1 h)))
        (let [(x y w h) (engine.element-rect (. f.pane-ids :view))
              head-band (or f.doc-band 0)]
          (values x (+ y head-band) (math.max 1 w) (math.max 1 (- h head-band)))))))

(fn area-rect [f]
  "Die Fläche unter dem Reiterband, im gelösten Fenster dessen Inhalt."
  (let [(x y w h) (area-values f)] [x y w h]))

(fn body-path [s body]
  (if (= body :model) (and s.base s.base.model) (. BODY-PATHS body)))

(fn body-radius [s]
  (if (= s.body :model)
      (let [(_x _y _z radius) (engine.model-extent (body-path s :model))]
        (or radius 0.5))
      (. BODY-RADIUS s.body)))

(fn fitted-distance [s]
  "Abstand, bei dem die Hüllkugel des Körpers das Bild füllt, gleich wie schmal das Fenster ist. Die Vorgabe der
  Vorschaukamera steht in editor_material_thumbnails (default-view); die Kleinbilder nehmen dieselbe."
  (let [aspect (if (and s.image-w s.image-h (> s.image-h 0)) (/ s.image-w s.image-h) (/ WINDOW-W WINDOW-H))]
    (. (thumbnail-lib.default-view aspect (body-radius s)) :distance)))

(fn camera-spot [s]
  "Auge und Ziel der Vorschaukamera um die Mitte des Körpers (am Ursprung der Bühne)."
  (let [ty (. BODY-Y s.body)
        cp (math.cos s.pitch)
        distance (or s.distance (fitted-distance s))]
    (values [(* distance cp (math.sin s.yaw)) (+ ty (* distance (math.sin s.pitch))) (* distance cp (math.cos s.yaw))]
            [0 ty 0])))

(fn apply-camera [f]
  (let [s (state f)
        (eye target) (camera-spot s)]
    (preview-stage.set-camera s.preview eye target 50 0.05 1000)))

(fn set-environment [f name]
  "Studio, Tag oder Nacht: Licht aus der Umgebungsdatei des Editors; das Schlüssellicht ist die Sonne der Bühne. Die Welt bleibt, wie sie ist."
  (let [s (state f)]
    (set s.environment name)
    (preview-stage.set-environment s.preview name)
    (set f.revision (+ f.revision 1))
    name))

(fn spawn-body [f]
  (let [s (state f)
        path (body-path s s.body)]
    (when (and s.model (not= s.model path)) (preview-lib.release-program f s.model))
    (when (and s.entity (>= s.entity 0)) (engine.despawn s.entity))
    (set s.entity (engine.spawn path))
    (set s.model path)
    (when (>= s.entity 0)
      (preview-stage.add s.preview s.entity)
      ;; Das Modell selbst steht mit der Mitte seiner Hülle dort, wo die Vorschaukörper ihre Mitte haben.
      (let [(cx cy cz) (if (= s.body :model) (engine.model-extent path) (values 0 0 0))]
        (engine.set-position s.entity (- (or cx 0)) (- (. BODY-Y s.body) (or cy 0)) (- (or cz 0))))
      (preview-lib.apply-values f)
      (apply-camera f))))

(fn place-checker [s]
  "Nimmt das Schachbrett neu auf, wenn sich Lage, sichtbarer Teil oder Thema geändert haben. Die zuletzt
  gesehenen Farben bleiben gemerkt (wie die Knotenfläche, `ui_widgets_graph_draw.colors-of`); ein neues Thema ist eine
  neue Tabelle und zeichnet sofort neu."
  (let [themed (checker.themed)]
    (when themed (set s.checker-colors themed)))
  ;; Verglichen wird ohne neue Tabelle je Schritt; der Schlüssel entsteht nur beim Neuzeichnen.
  (let [old s.checker-key
        colors (or s.checker-colors false)
        changed (or (not old)
                    (not= s.image-x (. old 1)) (not= s.image-y (. old 2)) (not= s.image-w (. old 3))
                    (not= s.image-h (. old 4)) (not= s.view-x (. old 5)) (not= s.view-y (. old 6))
                    (not= s.view-w (. old 7)) (not= s.view-h (. old 8)) (not= colors (. old 9)))]
    (when (and s.image-seen changed)
      (set s.checker-key [s.image-x s.image-y s.image-w s.image-h s.view-x s.view-y s.view-w s.view-h colors])
      (set s.checker-rects
           (checker.draw (engine.element-visual s.checker) s.checker-colors s.image-x s.image-y s.image-w s.image-h
                         s.view-x s.view-y s.view-w s.view-h)))))

(fn place-image [f]
  "Der Kasten mit dem Bild der Bühne folgt dem Fenster des Materialknotens und behält seine Größe (die Ansicht folgt
  dem Kasten); der Halter schneidet am Rand der Fläche ab. Außer Sicht ist der Kasten verborgen und die Ansicht aus,
  dann kostet sie nichts. Rechnet nur bei geänderter Lage."
  (let [s (state f)
        (x y w h) (graph.screen-of-window s.surface OUTPUT)
        (vx vy vw vh) (engine.element-rect (. s.surface :view))]
    (when (or (not= x s.image-x) (not= y s.image-y) (not= w s.image-w) (not= h s.image-h)
              (not= vx s.view-x) (not= vy s.view-y) (not= vw s.view-w) (not= vh s.view-h))
      (set s.image-x x) (set s.image-y y) (set s.image-w w) (set s.image-h h)
      (set s.view-x vx) (set s.view-y vy) (set s.view-w vw) (set s.view-h vh)
      (let [seen (and (> (math.min (+ x w) (+ vx vw)) (math.max x vx))
                      (> (math.min (+ y h) (+ vy vh)) (math.max y vy)))]
        (set s.image-seen seen)
        (engine.set-element-rect s.image-clip vx vy (math.max 1 vw) (math.max 1 vh))
        (engine.set-element-rect s.image x y (math.max 1 w) (math.max 1 h))
        (engine.set-element-hidden s.image (not seen))
        ;; Das Schachbrett liegt im selben Rechteck unter dem Bild (gezeichnet in place-checker).
        (engine.set-element-rect s.checker x y (math.max 1 w) (math.max 1 h))
        (engine.set-element-hidden s.checker (not seen))
        (preview-stage.set-visible s.preview seen)
        (apply-camera f)))
    (place-checker s)))

;;; Aufbau und Abbau

(fn resting? [f]
  "Ob die Mitte gerade etwas anderes zeigt: Werkzeugreiter oder ausgeblendeter Ansichtsbereich. Ein gelöstes Material
  ruht nie (sein Fenster zeigt es)."
  (and (not (floating f))
       (or (and f.dock f.dock.active true)
           (and f.settings f.settings.panes (= false (. f.settings.panes :view))))))

(fn remove-ui [f closing-world]
  (let [s (state f)]
    ;; Ein offenes Menü „Auf glb zurücksetzen“ gehört zur Fläche und geht mit ihr.
    (when s.context-menu
      (menus.close-all s.context-menu app-callbacks true)
      (set s.context-menu nil))
    (when s.entity (engine.despawn s.entity))
    (set s.entity nil)
    (preview-lib.release-program f s.model closing-world)
    (set s.program-keys {})
    (set s.animated nil)
    (set s.entry-group nil)
    (set s.parent nil)
    (set s.parent-stamp nil)
    (set s.effective nil)
    (set s.ramps {})
    (set s.structure nil)
    (set s.model nil)
    (set s.preview (preview-stage.close s.preview))
    (inspector-ui.remove-inspector s)
    (node-list.remove f)
    (nodegroups.remove-bar s)
    (when s.camera-entry
      (set s.camera-entry.material-camera {:yaw s.yaw :pitch s.pitch :distance s.distance})
      (set s.camera-entry nil))
    (set s.root-doc nil)
    (set s.context nil)
    (set s.context-chain nil)
    (set s.context-stamp nil)
    (set s.lost-reported nil)
    (set s.group-read nil)
    (set s.group-chain nil)
    (set s.compiled-shape nil)
    (set s.compiled-prefix nil)
    (set s.group-stamp nil)
    (set s.level-prefix nil)
    (set s.link nil)
    (set s.base nil)
    (set s.model-file nil)
    (set s.model-stamp nil)
    (set s.material-path nil)
    (set s.glb nil)
    (set s.maps nil)
    (set s.compiled nil)
    (set s.reported nil)
    (set s.doc nil)
    (set s.wire-pending nil)
    (set s.file-drag nil)
    (node-images.close s.node-images s.surface)
    (set s.node-images nil)
    (when (and s.root (engine.element? s.root)) (engine.remove-element s.root))
    (set s.root nil)
    (set s.viewport nil)
    (set s.surface nil)
    (set s.image nil)
    (set s.checker nil)
    (set s.checker-key nil)
    (set s.image-clip nil)
    (set s.image-x nil)
    (inspector-ui.placeholder f (t :app.scene.no_selection))
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id false)))
    true))

(fn opening-view [surface]
  "Passt kleine Graphen ein. Bei großen Graphen bleibt der Ausgang im lesbaren Ausschnitt."
  (graph.fit surface)
  (let [m surface.model
        z 0.75
        output (. m.by-id OUTPUT)]
    (when (and output (< (graph-model.zoom-of m) z))
      (let [(_ _ w h) (engine.element-rect surface.view)
            index (accumulate [found 1 i step (ipairs m.zooms)] (if (= step z) i found))]
        (graph.set-view surface index
                        (- (math.max 8 (- w 16 (* output.w z))) (* output.x z))
                        (- (math.max 8 (/ (- h (* output.h z)) 2)) (* output.y z)))))))

(fn load-base [f document]
  "Liest Werte und Karten der glb, sobald das Modell geladen ist (der Körper „Modell“ lädt es), und zeigt sie: Zeilen,
  Knoten der Karten, Inspektor."
  (let [s (state f)]
    (when (and s.base (not s.glb) (engine.model-valid? s.base.model))
      (set s.glb (base-lib.values s.base))
      (set s.maps (base-lib.maps s.base))
      ;; Das Glied aus der Modelldatei gilt bereits in der Übersetzung. Jetzt folgen Karten und Werte des Körpers.
      (set s.structure nil)
      (refresh-ports f document true)
      (opening-view s.surface)
      (inspector-ui.remove-inspector s)
      (inspector-ui.update-inspector f))))

(fn surface-rects [f]
  "Rechteck der Pfadleiste direkt unter der Werkzeugleiste und Außenrechteck der gesamten Knotenfläche."
  (let [[x y w h] (area-rect f)
        toolbar (metrics.get :toolbar-height)
        bar (math.min (nodegroups.bar-height f (root-entry f)) (math.max 0 (- h toolbar 1)))]
    (values [x (+ y toolbar) w bar] [x y w h])))

(fn build-parts [f]
  (let [s (state f)
        entry (active-entry f)
        root (root-entry f)
        document entry.doc.data]
    (graph.add-root :frame f.root f.routes)
    ;; Pfad, Erbe und Vorschau gehören der Wurzel des Reiters; die Fläche zeigt die gezeigte Ebene.
    (set s.path (session-lib.path root))
    (let [camera (or root.material-camera (thumbnail-lib.default-view 1 1))]
      (set s.yaw camera.yaw) (set s.pitch camera.pitch)
      (set s.distance (and root.material-camera camera.distance)))
    (set s.shown-path (session-lib.path entry))
    ;; Erbe über das Elternmaterial (Zeile `parent`): Die Vorschau zeigt die Kette, die Zeilen zeigen je Feld, was
    ;; die Datei selbst nennt (überschrieben) oder was vom Elternmaterial bzw. aus der glb gilt (geerbt).
    (settle-root f s root true)
    ;; glb-Material: Quelle des Erbes (Modell, Material), ihre Werte und Karten; mit ihr zeigt die Vorschau das Modell.
    (set s.material-path (if (nodegroups.group-root? root) (?. s :context :material) s.path))
    (set s.base (if s.context s.context.base (base-lib.of f s.material-path)))
    ;; Das glb-Glied (Mischart der glb aus ihrem JSON-Teil, wie im Spiel), auch vor dem Laden des Modells.
    (set s.link (if s.context s.context.link (base-lib.link s.base)))
    (set s.model-file (and s.base (base-lib.model-file s.base.model)))
    (set s.model-stamp (and s.model-file (base-lib.disk-stamp s.model-file)))
    (set s.glb nil)
    (set s.maps nil)
    ;; Die Bühne erhält die Karten und Werte, sobald das Modell geladen ist.
    (when (and s.base (engine.model-valid? s.base.model))
      (set s.glb (base-lib.values s.base))
      (set s.maps (base-lib.maps s.base)))
    (recompile f s false)
    (set s.node-images (node-images.new))
    (if s.base (set s.body :model) (when (= s.body :model) (set s.body :sphere)))
    (set s.doc entry.doc)
    (set s.root-doc root.doc)
    (set s.camera-entry root)
    (set s.code code-version)
    (set s.at entry.doc.at)
    (set s.preview (preview-stage.open STAGE))
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id true)))
    (let [area (area-rect f)
          (bar-rect rect) (surface-rects f)
          (x y w h) (table.unpack rect)
          parent (host-parent f)]
      (set s.root (ui.build-under [:free {:id "material.root" :rect area}] {:parent parent :ids {}}))
      (set s.host parent)
      (set s.host-rect area)
      (set s.viewport s.root)
      (set s.surface
           (graph.create {:parent s.root :rect rect :header-space (. bar-rect 4) :graph (graph-of document s)
                          :positions (positions-of document)
                          :font (. f.fonts :body) :typed false
                          :can-connect "material-wire" :can-delete "material-delete"
                          :on-connect "material-connected" :on-disconnect "material-disconnected" :on-delete "material-deleted"
                          ;; Ein Kabel ins Leere öffnet die gefilterte Suche (editor_material_drop.fnl).
                          :on-connect-empty "material-empty-wire" :on-connect-empty-input "material-empty-wire"
                          :on-add "material-search" :add-label (t :app.material.add_button) :add-symbol "plus"
                          :on-context "material-context" :on-reject "material-rejected"
                          :on-move "material-move" :on-arrange "material-arrange" :on-select "material-choice"
                          :on-value "material-value" :on-value-pick "material-color"
                          :window-node OUTPUT :on-window "material-window" :on-resize "material-resize" :on-strip "material-switch"
                          ;; Doppelklick, Eingabe und Symbol im Titel öffnen eine Knotengruppe als Ebene.
                          :on-activate "material-open-group" :activate-key true
                          ;; Raster der Fläche: Schalter in der Leiste, Stand aus den Editor-Einstellungen.
                          :raster (= true (and f.settings f.settings.editor f.settings.editor.node-grid))
                          :on-raster "material-raster"}))
      ;; Das Bild der Bühne liegt über dem Grund der Fläche und unter ihren Zeichnungen: Das Fenster des
      ;; Materialknotens ist dort offen. Der Halter schneidet am Rand der Fläche ab (wie jeder Kasten).
      (set s.image-clip (ui.build-under [:free {:rect [x y w h] :pointer {:ignore true}}]
                                        {:parent (. s.surface :root) :before (. s.surface :view) :ids {}}))
      (engine.set-element-clip s.image-clip true)
      ;; Schachbrett unter dem Bild der Bühne (Durchsicht von Glas erkennbar, wie Godot und Blender).
      (set s.checker (ui.build-under [:drawing {:rect [x y 1 1] :pointer {:ignore true}}]
                                     {:parent s.image-clip :ids {}}))
      (set s.image (ui.build-under [:box {:rect [x y 1 1] :pointer {:ignore true}
                                          :view (and s.preview s.preview.view)}]
                                   {:parent s.image-clip :ids {}}))
      (engine.set-element-clip s.surface.hit true)
      (set s.structure (structure-of document s))
      (sync-ramps f document)
      (report-errors f s)
      (graph.select s.surface s.selected)
      ;; Knotenliste links statt des ruhenden Szenenbaums.
      (node-list.build f)
      ;; Eine gespeicherte Ebenenansicht hat Vorrang vor dem Startausschnitt.
      (opening-view s.surface)
      (nodegroups.restore-view s)
      (when s.swallow
        (graph.swallow-press s.surface s.swallow.x s.swallow.y)
        (set s.swallow nil))
      (nodegroups.build-bar f s.root bar-rect)
      (set s.image-x nil)
      (place-image f)
      (set s.shown nil)
      (set s.revision entry.doc.revision)
      (inspector-ui.update-inspector f)
      (set-environment f s.environment)
      (spawn-body f)
      (load-base f document))
    true))

(fn build-ui [f]
  "Baut die Ansicht des Materials. Scheitert ein Teil nach dem Anlegen der Bühnenansicht, baut sie alles Angelegte wieder
  ab (Ansicht, Körper, Elemente) und gibt den Fehler weiter; sonst bliebe die Ansicht liegen, und der nächste
  Aufbau legte eine zweite an."
  (let [s (state f)]
    (when s.root (remove-ui f))
    ;; Auch ohne Wurzel: Eine Ansicht aus einem Aufbau, der vor der Wurzel scheiterte.
    (when s.preview (set s.preview (preview-stage.close s.preview)))
    (let [(ok result) (pcall build-parts f)]
      (if ok
          result
          (do (remove-ui f)
              (error result 0))))))

(fn place [f]
  "Neue Fläche (Teiler, Fenster, Reiterband): alles folgt ohne Neubau. Die Szene setzt dabei Hintergrund und Rechteck
  zurück, deshalb steht dieser Aufruf hinter ihrem."
  (let [s (state f)]
    (when (and s.root (root-entry f) (engine.element? s.root))
      (let [area (area-rect f)
            (bar-rect rect) (surface-rects f)
            (x y w h) (table.unpack rect)
            rest (resting? f)
            parent (host-parent f)]
        ;; Gelöst und angedockt: Die Fläche hängt im Fenster oder in der Mitte.
        (when (not= (engine.element-parent s.root) parent)
          (engine.set-element-parent s.root parent))
        (set s.host parent)
        (set s.host-rect area)
        (engine.set-element-rect s.root (table.unpack area))
        (engine.set-element-hidden s.root rest)
        (set s.surface.header-space (. bar-rect 4))
        (graph.set-rect s.surface x y w h)
        (nodegroups.place-bar f bar-rect)
        (node-list.place f)
        (set s.image-x nil)
        (if rest
            (preview-stage.set-visible s.preview false)
            (place-image f))
        (when s.inspector
          (when (= false (editor-widgets.set-rect s.inspector (inspector-ui.inspector-rect f)))
            (inspector-ui.remove-inspector s)
            (inspector-ui.update-inspector f))))))
  true)

;;; Nachziehen, Lebenszyklus

(fn leave [f]
  "Vor dem Nachziehen der Szene: Ist kein Material mehr vorne, wird abgebaut (Bühne und Ansicht fort). Die
  Teile der Szene zeigen danach den Stand ihrer Dateien (eine geänderte Datei wirkt beim Wechsel durch, auch ein
  Elternmaterial)."
  (let [s (state f)]
    (when (and s.root (not (active-entry f)))
      (remove-ui f)
      (set s.follow-due nil)
      (parts-lib.refresh-touched f))))

(fn sync [f]
  "Baut die Ansicht für ein `.material`-Dokument auf; ein anderes Dokument oder ein neues Skript (F5) baut neu."
  (let [s (state f) entry (active-entry f) root (root-entry f)]
    (when entry
      ;; Eine andere Ebene (hinein, zurück) zeigt ein anderes Dokument und baut neu wie ein anderer Reiter.
      (if (or (not s.root) (not (engine.element? s.root)) (not= s.doc entry.doc) (not= s.root-doc root.doc)
              (not= s.code code-version))
          (build-ui f)
          (do
            ;; „Speichern unter“ und Umbenennen: dasselbe Dokument unter anderem Pfad. Auswahl und Ausschnitt bleiben.
            (when (not= s.path (session-lib.path root))
              (set s.path (session-lib.path root))
              (set s.shown-path (session-lib.path entry))
              (follow-document f))
            (when (or (not= s.revision entry.doc.revision) (not= s.root-revision root.doc.revision)
                      ;; Gruppenreiter mit „Vorschau in“: das gewählte Material hat sich geändert.
                      (and root.preview-in
                           (not= s.context-stamp (base-lib.chain-stamp f s.context-chain))))
              (follow-document f))
            ;; Eine Änderung am Elternmaterial (andere Datei, offene oder gesicherte Fassung) gilt sofort.
            (when (or (and s.parent (not= s.parent-stamp (base-lib.chain-stamp f s.parent)))
                      (and s.group-chain (not= s.group-stamp (base-lib.chain-stamp f s.group-chain))))
              (follow-parent f))
            (when (or (and (nodegroups.group-root? root) (not= s.material-path (?. s :context :material)))
                      (not= s.base (and s.material-path (?. f :material-bases s.material-path)))
                      (and s.model-file (not= s.model-stamp (base-lib.disk-stamp s.model-file))))
              (build-ui f))))
      ;; Strg+Z und Strg+Y lassen das Modell dieses Reiters aus (parts.after-history).
      (when s.follow-due (show-elsewhere f))
      (let [rest (resting? f)]
        (when (not= s.shown rest)
          (set s.shown rest)
          (place f)))))
  true)

(fn step [f]
  "Je Schritt: Änderungen des Inspektors in die Aktionsliste, dann die Kamera über Druck und Zug im Bild."
  (let [s (state f) entry (active-entry f)]
    (when entry
      ;; s.at gehört dem Dokument der zuletzt gebauten Fläche (s.doc). Wechselt die Ebene in einem
      ;; Rückruf dieses Schritts, ist entry schon die neue Ebene: Dann buchte die Kennung des alten Dokuments das Öffnen
      ;; als Bearbeitung der Gruppe und löschte den Wiederholteil. Der Neubau im nächsten Schritt setzt s.at.
      (when (= s.doc entry.doc)
        (when (and s.at (< s.at entry.doc.at) (not entry.doc.group))
          (session-lib.note-change f.session entry s.at))
        (when (not entry.doc.group) (set s.at entry.doc.at)))
      ;; Ein Griffzug ist zu Ende (Fläche, Inspektor, Wähler): Bilder der Bildknoten, Programm und Kleinbilder.
      (when (and (= s.doc entry.doc) s.surface (not entry.doc.group) (not (graph.gesture s.surface)))
        (when s.entry-group (follow-document f))
        (when (not (resting? f))
          (node-images.step s.node-images s.surface s.selected s.compiled.preview-source (or s.level-prefix ""))))
      ;; Eine laufende Uhr in der Vorschau braucht Bilder, auch wenn der Editor sonst nur bei Änderung zeichnet.
      (when s.animated (engine.request-redraw)))
    ;; Ein gelöstes Fenster bewegt oder größert sich, oder der Reiter wird gelöst oder angedockt: Die Fläche folgt.
    (when (and s.root (engine.element? s.root))
      ;; Je Schritt vier Werte statt einer Tabelle (s.host-rect setzt place).
      (let [(ax ay aw ah) (area-values f)
            old s.host-rect]
        (when (or (not= s.host (host-parent f)) (not old)
                  (not= ax (. old 1)) (not= ay (. old 2))
                  (not= aw (. old 3)) (not= ah (. old 4)))
          (place f))))
    ;; Escape im Suchfeld und im Zug der Knotenliste; ihr Rechteck folgt dem linken Bereich.
    (when (and s.root (engine.element? s.root)) (node-list.step f))
    ;; Ein Bild aus dem Projekt-Dock auf die Fläche (Hervorhebung der Zeile, Ablegen).
    (when (and entry s.root (engine.element? s.root)) (drop-lib.step f))
    ;; Verschieben und Zoomen der Fläche, Zug am Knoten, Ecke: Das Rechteck folgt im selben Schritt.
    (when (and s.root (engine.element? s.root) (not (resting? f)))
      (place-image f)
      (place-ramps f))
    true))

;;; Rückrufe

(fn node-field-command [node data]
  "Der Befehl zu einer Wertzeile eines Katalogknotens: Eingang mit Feld, Feld am Knoten oder ein Anteil von period."
  (let [input (catalog.input-of node.kind data.port)
        name (or (and input input.field) (data.port:match "^field%.([^.]+)"))
        index (tonumber (or (data.port:match "^field%.[^.]+%.(%d+)$") ""))
        field (catalog.field-of node.kind name)
        whole (or (= field.type :list) (= field.type :int))
        value (if whole (if (= (type data.value) :number) (math.floor (+ data.value 0.5)) data.value) data.value)]
    {:do :set-field :line (.. "node " data.node) :field name
     :value (if index
                (let [list (icollect [_ item (ipairs (mg.field-value node name))] item)]
                  (tset list index value)
                  list)
                value)}))

(fn node-command [document data]
  "Der Befehl zu einer Wertzeile der Fläche (Katalogknoten oder Aufruf einer Knotengruppe)."
  (let [node (. (mg.read-graph document) :by-id data.node)]
    (if (nodegroups.value-command node data)
        ;; Die Vorgabe eines group-input in seiner Wertzeile.
        (nodegroups.value-command node data)
        (= node.kind "nodegroup")
        ;; Aufruf einer Knotengruppe: Die Zeile heißt wie der Eingang, das Feld ist frei.
        (let [value data.value]
          {:do :set-field :line (.. "node " data.node) :field data.port
           :value (if (and (= (type value) :table) (> (length value) 3)) [(. value 1) (. value 2) (. value 3)] value)})
        (node-field-command node data))))

(fn write-value [f entry data]
  "Ein Wert aus einer Zeile der Fläche; abgelehnt: Die Zeile zeigt wieder den Stand der Datei, und es gibt eine Meldung."
  (let [command (if (= data.node SURFACE)
                    (let [(line field) (split-port data.port)
                          value data.value]
                      ;; Farben der Oberfläche haben drei Anteile (die Deckkraft steht in opacity).
                      {:do :set-field : line : field
                       :value (if (and (= (type value) :table) (> (length value) 3)) [(. value 1) (. value 2) (. value 3)] value)})
                    (node-command entry.doc.data data))
        (units reason) (session-lib.replace f.session entry command)]
    ;; Abgelehnt: nur die Meldung. Der einzige Aufrufer (value-gesture) ruft gleich danach follow-document, das mit dem
    ;; wirksamen Dokument übersetzt und die Zeilen nachführt (eine Übersetzung der eigenen Datei leerte s.reported,
    ;; und ein alter Fehler des Eltern-Graphen überschriebe die Meldung).
    (when (not units)
      (message (t :app.material.rejected {:cause (tostring reason)})))
    units))

(fn drop-if-glb [f entry line field]
  "Ein Zug, der auf dem Wert der glb endet, hinterlässt keine Abweichung: Die Angabe fällt noch in der Gruppe aus der
  Datei (ein Schritt der Geschichte)."
  (let [s (state f)
        value (mt.value-at entry.doc.data line field)]
    (when (and (not= value nil) (values-lib.same-as-glb? s line field value))
      (session-lib.run f.session entry {:do :reset-field :line line :field field}))))

(fn reset-to-glb [f line field]
  "„Auf glb zurücksetzen“: nimmt das Feld aus der Datei, ein Schritt; ohne Angabe geschieht nichts."
  (let [s (state f) entry (active-entry f)]
    (when (and entry (not= nil (mt.value-at entry.doc.data line field)))
      (let [(units reason) (session-lib.run f.session entry {:do :reset-field :line line :field field})]
        (when (not units) (message (t :app.material.rejected {:cause (tostring reason)})))
        (set s.at entry.doc.at)
        (follow-document f)
        units))))

(fn adopt-parent-graph [f entry]
  (let [commands (compiler.adoption f entry.path entry.doc.data)]
    (when commands
      (let [failure (accumulate [why nil _ command (ipairs commands) &until why]
                      (let [(ok reason) (session-lib.run f.session entry command)] (when (not ok) reason)))]
        (if failure (do (message (t :app.material.rejected {:cause (tostring failure)})) :failed)
            (do (message (t :app.material.graph_adopted)) :adopted))))))

(fn value-gesture [f data]
  "Griffzug in einer Zeile: Beginn öffnet die Gruppe, Ende schließt sie, Abbruch nimmt sie zurück; ein Schritt der
  Geschichte, gleich wie lange die Taste unten bleibt."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (case data.phase
        :begin (session-lib.begin-group f.session entry (t :app.material.drag))
        :change (do (when (or (= data.node SURFACE)
                              (not= :failed (adopt-parent-graph f entry)))
                      (write-value f entry data))
                    (follow-document f))
        :end (do (when (= data.node SURFACE)
                   (let [(line field) (split-port data.port)]
                     (drop-if-glb f entry line field)))
                 (session-lib.end-group f.session entry)
                 (set s.at entry.doc.at)
                 (follow-document f))
        :cancel (do (session-lib.cancel-group f.session entry)
                    (set s.at entry.doc.at)
                    (follow-document f))
        _ nil)
      (set f.revision (+ f.revision 1)))))

(fn pick-color [f data]
  "Klick auf ein Farbfeld: Der Wähler ist der der Inspektorzeile; so gilt für ihn derselbe Griffzug."
  (let [s (state f)
        surface? (= data.node SURFACE)
        call? (let [node (. (mg.read-graph (. (active-entry f) :doc :data)) :by-id data.node)]
                (and node (= node.kind "nodegroup")))
        ;; Aufruf einer Knotengruppe: Das Feld heißt wie der Anschluss, wie in node-command.
        (line field) (if surface? (split-port data.port)
                         call? (values (.. "node " data.node) data.port)
                         (values (.. "node " data.node) (data.port:match "^field%.(.+)$")))]
    (set s.selected data.node)
    (inspector-ui.update-inspector f)
    (let [row (and s.inspector (editor-widgets.find-row s.inspector line field))]
      (when row
        (form-value.open-color row.widget app-callbacks)))))

(fn layout-commands [s data]
  "Befehle, die die nur gerechneten Lagen der Knoten der Fläche in die Zeile layout schreiben, soweit sie in data fehlen."
  (icollect [_ node (ipairs (or (?. s :surface :model :nodes) []))]
    (when (= nil (mt.value-at data "layout" node.id))
      {:do :set-field :line "layout" :field node.id
       :value [(math.floor (+ node.x 0.5)) (math.floor (+ node.y 0.5))]})))

(fn plan-structure [f plan]
  "Vor einem Strukturwechsel: Graph des Elternmaterials übernehmen, danach die nur gerechneten Lagen aller Knoten (außer
  denen der glb) festschreiben. Sonst ordnete ein neuer oder verschobener Knoten die gerechneten Spalten neu, und
  Oberfläche und Ausgang sprängen zur Seite. Liefert nil oder den Grund: Dann geschieht nichts, statt einen eigenen
  Graphen anzulegen, der den des Elternmaterials verdrängte."
  (or (compiler.try-adoption f plan)
      (compiler.try-all plan (layout-commands (state f) plan.doc.data))))

(fn carry-out [f plan label]
  "Führt einen gelungenen Plan am Dokument aus und zieht die Fläche nach; liefert nil oder den Grund."
  (let [s (state f)
        reason (compiler.carry-out f.session plan label)]
    (set s.at plan.entry.doc.at)
    (follow-document f)
    (when (and plan.adopted (not reason)) (message (t :app.material.graph_adopted)))
    reason))

(fn rejected [reason]
  (when reason (message (t :app.material.rejected {:cause reason}))))

(fn move-nodes [f list]
  "Lagen stehen in der Datei: ein Zug ist ein Schritt der Geschichte. Lehnt das Dokument einen Befehl ab, bleibt alles, wie
  es war (zuerst an einer Kopie), und die Knoten liegen wieder an ihrer alten Stelle."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (let [plan (compiler.plan entry)
            moves (icollect [_ item (ipairs list)]
                    {:do :set-field :line "layout" :field item.id :value [(math.floor item.x) (math.floor item.y)]})
            reason (or (compiler.try-all plan (layout-commands s plan.doc.data))
                       (compiler.try-all plan moves true)
                       (carry-out f plan (t :app.material.move)))]
        (when reason
          ;; Das Dokument ist unverändert, die Fläche zeigt aber schon die gezogenen Lagen.
          (refresh-ports f entry.doc.data true true)
          (rejected reason))))))

(fn arrange [f]
  (let [s (state f) entry (active-entry f)]
    (when (and entry (mt.line-of entry.doc.data "layout"))
      (session-lib.run f.session entry {:do :remove-line :line "layout"})
      (set s.at entry.doc.at)
      (follow-document f))))

(fn group-run [f label commands]
  "Mehrere Befehle als ein Schritt der Geschichte, zuerst an einer Kopie."
  (let [entry (active-entry f)]
    (when entry
      (let [plan (compiler.plan entry)
            structural (accumulate [found false _ command (ipairs commands) &until found]
                         (or (= command.do :disconnect) (= command.do :remove-node)))]
        (rejected (or (and structural (compiler.try-adoption f plan))
                      (compiler.try-all plan commands)
                      (carry-out f plan label)))))))

(fn wire-commands [s data]
  (let [to (target-of data.to)
        old (?. data :moved :id)
        list []]
    (when (and old (not= old to)) (table.insert list {:do :disconnect :to old}))
    (table.insert list {:do :connect :from data.from.node
                        :from-port (source-port data.from.node data.from.port s data.from.first-port) : to})
    list))

(fn connect-check [f data given]
  "Ob das Kabel geht (sonst false und der Grund), am gezeigten Dokument oder am Plan given (compiler.plan).
  Als zweiten Wert dann die Übersetzung mit dem Kabel."
  (let [entry (or given (active-entry f))
        s (state f)
        group (and entry (group-doc? entry.doc.data))
        document s.effective
        to (target-of data.to)
        (line name) (split-port to)
        mixing (and document (compiler.mixing document s.link))
        surface (= data.to.node SURFACE)
        decal (and mixing (= mixing.domain "decal"))
        shading (and surface document (values-lib.shading-now s document))]
    (if (and entry (not group) (= data.from.node SURFACE) (= data.to.node OUTPUT)) true
        (or (not entry) (= data.from.node SURFACE) (= data.from.node OUTPUT) (= data.to.node OUTPUT))
        (values false (t :app.material.fixed_wires))
        (and surface decal
             (not (catalog.domain-reads? "decal" line name)))
        (values false (t :app.material.domain_unread))
        (and surface (not decal)
             (not (catalog.shading-reads? shading line name)))
        (values false (t :app.material.shading_unread
                         {:model (t (.. "app.material.shading." shading))}))
        (and surface (not decal)
             (not (catalog.blend-reads? mixing.blend line name)))
        (values false (t :app.material.blend_unread
                         {:mode (t (.. "app.material.blend." mixing.blend))}))
        (compiler.check-wire f s entry (wire-commands s data) to))))

(fn connect [f data]
  (if (and (= data.from.node SURFACE) (= data.to.node OUTPUT))
      ;; Wieder angeschlossen: Die Zeile `output surface=false` fällt; ohne sie gilt die Oberfläche.
      (when (mt.line-of (. (active-entry f) :doc :data) "output")
        (group-run f (t :app.material.wire) [{:do :reset-field :line "output" :field "surface"}]))
      ;; Ein Kabel ist ein Strukturwechsel wie Hinzufügen und Ablegen: Ein Kind ohne eigenen Graphen übernimmt zuerst
      ;; den des Elternmaterials (sonst verdrängte schon diese eine Zeile wire ihn ganz).
      (let [s (state f)
            entry (active-entry f)
            commands (wire-commands s data)]
        (when entry
          ;; Nur die Übernahme, ohne die Lagen: Ein Kabel schreibt keine Lagen fest. Ein abgelehntes Kabel nimmt auch
          ;; die Übernahme zurück: ganz oder gar nicht.
          (let [plan (compiler.plan entry)]
            (rejected (or (compiler.try-adoption f plan)
                          (compiler.try-all plan commands)
                          (carry-out f plan (t :app.material.wire)))))))))

(fn delete-check [data]
  (let [fixed (or (accumulate [found false _ id (ipairs (or data.nodes [])) &until found]
                    (or (= id SURFACE) (= id OUTPUT) (maps-node? id)))
                  (accumulate [found false _ edge (ipairs (or data.edges [])) &until found]
                    (not edge.id)))]
    (if fixed (values false (t :app.material.fixed_nodes)) true)))

(fn delete-items [f data]
  (let [commands []]
    (each [_ edge (ipairs (or data.edges []))]
      (table.insert commands {:do :disconnect :to edge.id}))
    (each [_ id (ipairs (or data.nodes []))]
      (table.insert commands {:do :remove-node : id}))
    (group-run f (t :app.material.delete) commands)))

(fn ramp-write [f record stops final]
  "Rampe: Ziehen ist eine Gruppe, das Loslassen schließt sie; Bildknoten folgen beim Loslassen."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (let [flat []]
        (each [_ stop (ipairs stops)]
          (each [_ item (ipairs stop)] (table.insert flat item)))
        (when (not s.ramp-group)
          (session-lib.begin-group f.session entry (t :app.material.drag))
          (adopt-parent-graph f entry)
          (set s.ramp-group true))
        (let [(units reason) (session-lib.replace f.session entry {:do :set-field :line (.. "node " record.material-node)
                                                                   :field "stops" :value flat})]
          (when (not units) (message (t :app.material.rejected {:cause (tostring reason)}))))
        (when final
          (session-lib.end-group f.session entry)
          (set s.ramp-group false)
          (set s.at entry.doc.at))
        (follow-document f)))))

(fn window-gesture [f data]
  "Zug im Bild dreht die Kamera, das Rad zoomt sie."
  (let [s (state f)]
    (if data.wheel
        (set s.distance (math.max 0.7 (math.min 24 (* (or s.distance (fitted-distance s)) (math.pow 0.88 data.wheel)))))
        (do
          (set s.yaw (- s.yaw (* data.dx 0.008)))
          (set s.pitch (math.max -1.35 (math.min 1.35 (+ s.pitch (* data.dy 0.008)))))))
    (apply-camera f)
    (set f.revision (+ f.revision 1))))

(fn resize-node [f data]
  "Die Größe steht wie die Lage in der Datei: ein Schritt der Geschichte."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (session-lib.run f.session entry {:do :set-field :line "layout" :field "output-size" :value [data.w data.h]})
      (set s.at entry.doc.at)
      (follow-document f))))

(fn strip-choice [f id]
  (let [s (state f)]
    (if (= id :camera)
        ;; „Kamera zurücksetzen“ nimmt die Vorgabe der Kleinbilder: Gierung, Neigung und der Abstand,
        ;; der die Bildgröße rahmt.
        (let [view (thumbnail-lib.default-view (/ (or s.image-w WINDOW-W) (math.max 1 (or s.image-h WINDOW-H)))
                                        (body-radius s))]
          (set s.yaw view.yaw) (set s.pitch view.pitch) (set s.distance nil)
          (apply-camera f))
        (body-path s id)
        (do (set s.body id) (set s.distance nil) (spawn-body f))
        (set-environment f id))
    (let [on {s.body true s.environment true}]
      (graph.set-strip s.surface OUTPUT on))
    (set f.revision (+ f.revision 1))))

(fn open-context [f data]
  "Rechtsklick: auf einem überschriebenen Eingang der Oberfläche „Auf glb zurücksetzen“, auf einem Knoten „In
  Knotengruppe umwandeln“ (ein nicht gewählter wird gewählt), im Leeren die Suche."
  (let [s (state f) entry (active-entry f)]
    (if (and entry (= data.id SURFACE) (or data.row data.port)
             (let [(line field) (split-port (or data.row data.port))]
               (= :overridden (values-lib.field-state s entry.doc.data line field))))
        (do
          (set s.reset-port (or data.row data.port))
          (set s.context-menu (menus.context {:point [data.x data.y] :area [f.width f.height]
                                              :items [{:id :reset :label (t :app.material.reset_glb)}]
                                              :font (. f.fonts :body) :size (metrics.get :font-body)
                                              :on-action "material-reset" :band-under true})))
        (= data.kind :canvas)
        (insert-lib.open-add-menu f data false)
        (and entry data.id (not= data.id SURFACE) (not= data.id OUTPUT) (not (maps-node? data.id)))
        (do
          (when (not (. s.surface.model.selected data.id)) (graph.select s.surface data.id))
          (set s.context-menu (menus.context {:point [data.x data.y] :area [f.width f.height]
                                              :items [{:id "material.group-nodes" :label (t :app.material.group_nodes)
                                                       :shortcut (keys.display-text "material.group-nodes")}]
                                              :font (. f.fonts :body) :size (metrics.get :font-body)
                                              :on-action "material-command" :band-under true}))))))

(fn install [callbacks frame-state]
  (set frame-fn frame-state)
  ;; Dokumentart der Knotengruppen auch in einer Sitzung, die eine ältere Fassung angelegt hat (F5
  ;; behält die Sitzung; wie Animationsgraph und Umgebung).
  (let [f (frame-state)]
    (when (and f f.session) (tset f.session.formats ".nodegroup" :nodegroup)))
  (tset callbacks "material-value" (fn [_record data] (value-gesture (frame) data)))
  (tset callbacks "material-color" (fn [_record data] (pick-color (frame) data)))
  (tset callbacks "material-move" (fn [_record list] (move-nodes (frame) list)))
  (tset callbacks "material-arrange" (fn [_record _data] (arrange (frame))))
  ;; Raster der Knotenfläche: gemerkt in den Editor-Einstellungen (editor.knoten-raster), für alle Knoteneditoren.
  (tset callbacks "material-raster"
        (fn [_record data]
          (let [f (frame) editor (and f.settings f.settings.editor)
                save (. app-callbacks "settings-save")]
            (when editor (set editor.node-grid data.on) (when save (save))))))
  (tset callbacks "material-choice"
        (fn [_record data]
          (let [f (frame) s (state f)]
            (set s.selected (. data.nodes 1))
            ;; Ein anderer Gruppenausgang im Gruppenreiter: das Hüllmaterial zeigt ihn.
            (when (nodegroups.hull-follows? f s) (follow-document f))
            (inspector-ui.update-inspector f))))
  (tset callbacks "material-wire" (fn [_record data] (connect-check (frame) data)))
  (tset callbacks "material-delete" (fn [_record data] (delete-check data)))
  (tset callbacks "material-connected" (fn [_record data] (connect (frame) data)))
  (tset callbacks "material-disconnected"
        (fn [_record edge]
          ;; Die feste Kante Oberfläche → Material trägt keine Kennung: Getrennt heißt sie `output surface=false`.
          (if (and (= edge.from SURFACE) (= edge.to OUTPUT))
              (group-run (frame) (t :app.material.wire)
                         [{:do :set-field :line "output" :field "surface" :value false}])
              (when edge.id (group-run (frame) (t :app.material.wire) [{:do :disconnect :to edge.id}])))))
  (tset callbacks "material-deleted" (fn [_record data] (delete-items (frame) data)))
  ;; Umschalt+A (Zeiger) und Knopf „Hinzufügen“ (unter dem Knopf, Knoten mittig): dasselbe Menü wie der Rechtsklick.
  (tset callbacks "material-search" (fn [_record spot] (insert-lib.open-add-menu (frame) spot (not spot.button))))
  (tset callbacks "material-typed" (fn [text] (insert-lib.open-search (frame) text)))
  ;; Kabel ins Leere (vom Ausgang oder vom freien Eingang) und die Wahl im gefilterten Menü.
  (tset callbacks "material-empty-wire" (fn [_record data] (drop-lib.open-wire-menu (frame) data)))
  (tset callbacks "material-wire-node" (fn [id _entry] (drop-lib.choose (frame) id)))
  (tset callbacks "material-context" (fn [_record data] (open-context (frame) data)))
  (tset callbacks "material-command"
        (fn [id _entry] ((. (require :editor_app_commands) :invoke) (frame) id)))
  (tset callbacks "material-reset"
        (fn [_id _entry]
          (let [f (frame) s (state f)]
            (set s.context-menu nil)
            (when s.reset-port
              (let [(line field) (split-port s.reset-port)]
                (when (and line field) (reset-to-glb f line field)))))))
  (tset callbacks "material-new"
        (fn [id _entry] (if (= id "search") (insert-lib.open-search (frame) "") (insert-lib.add-node (frame) id))))
  (tset callbacks "material-rejected" (fn [_record reason] (message reason)))
  (tset callbacks "material-ramp" (fn [record stops] (ramp-write (frame) record stops true)))
  (tset callbacks "material-ramp-drag" (fn [record stops] (ramp-write (frame) record stops false)))
  (tset callbacks "material-window" (fn [_record data] (window-gesture (frame) data)))
  (tset callbacks "material-resize" (fn [_record data] (resize-node (frame) data)))
  (tset callbacks "material-switch" (fn [_record data] (strip-choice (frame) data.id)))
  ;; Doppelklick, Eingabe oder Symbol im Titel auf einem Aufruf öffnet seine Knotengruppe als Ebene.
  (tset callbacks "material-open-group"
        (fn [_record data]
          (when (and (= data.kind :node) (nodegroups.enter (frame) data.id) data.symbol)
            ;; Der zweite Klick eines Doppelklicks auf den Stift fällt in die neue Ebene: dort nichts wählen.
            (tset (state (frame)) :swallow {:x data.x :y data.y}))))
  (nodegroups.install-callbacks callbacks frame)
  callbacks)

;; Helfer für die ausgegliederten Teile (Vorschau, Inspektor); F5 lädt alle neu und ruft dies wieder.
(preview-lib.install {: state :active-entry root-entry : message})
(nodegroups.install {: state : root-entry : message : label-of : display-node : call-group
                     : strip-of : list-value : OUTPUT : WINDOW-W : WINDOW-H})
(inspector-ui.install {: state : frame : active-entry : label-of : message : maps-node? : connected-map : call-of})
(group-convert.install {: state : active-entry : root-entry : message : plan-structure : carry-out : follow-document})
(insert-lib.install {: state : frame : active-entry : group-doc? : label-of : message : rejected : carry-out
                     : plan-structure : measure-added : resting?})
(node-list.install {: state :insert-groups insert-lib.insert-groups :add-node-centered insert-lib.add-node-centered
                    :drop-node insert-lib.drop-node})
(drop-lib.install {: state : active-entry : message : follow-document : measure-added :catalog-groups insert-lib.catalog-groups
                   : connect-check :free-spot insert-lib.free-spot :insert-groups insert-lib.insert-groups
                   :insert-kind insert-lib.insert-kind :call-target insert-lib.call-target : call-of
                   : resting? : source-port : target-of : maps-node? : plan-structure : carry-out
                   :boxes-of insert-lib.boxes-of :spot-of insert-lib.spot-of : SURFACE : OUTPUT})

{: state : leave : sync : step : place :build build-ui :remove remove-ui : root-entry
 :level-entry nodegroups.level-entry : status-reasons
 :install-callbacks install : set-environment : SECTIONS : BODY-PATHS : reset-to-glb}
