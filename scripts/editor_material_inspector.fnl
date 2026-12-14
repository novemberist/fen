;; Inspektor des Materialreiters: derselbe Inspektor wie in der Szene, über ein Schema mit den Abschnitten des
;; gewählten Knotens (Oberfläche je Zeile der Datei, Knoten des Katalogs, Karte der glb), samt Domäne, Shading-Modell
;; und Mischart. Aus editor_material.fnl ausgegliedert (Grenze von 200 lokalen Namen je Lua-Datei). editor_material ruft
;; install beim Laden; seine Helfer kommen über install (deps).
;;
;;   (inspector-ui.install {: state : frame : active-entry : label-of : message : maps-node?})
;;   (inspector-ui.update-inspector f)  (inspector-ui.remove-inspector s)  (inspector-ui.placeholder f text)
;;   (inspector-ui.inspector-rect f)
;;   (inspector-ui.install-callbacks callbacks frame-state)   ; Feld „Elternmaterial“, aus editor_app_wiring
(local engine (require :engine))
(local editor-widgets (require :ui_widgets_editor))
(local metrics (require :ui_metrics))
(local mt (require :material_text))
(local mg (require :material_graph))
(local catalog (require :material_nodes))
(local frame-lib (require :editor_frame))
(local scene-ui (require :editor_scene))
(local empty (require :editor_empty))
(local {: t} (require :lang))
(local documents (require :documents))
(local lookup (require :material_lookup))
(local parts (require :editor_material_parts))
(local nodegroups (require :editor_material_nodegroups))
(local faults (require :editor_material_faults))
(local {: SECTIONS : SURFACE : inherited-default : inherited-shading : shading-now : inherited-blend
        : blend-now : decal? : decal-blend : inherited-decal-blend : reads? : field-state : same-as-glb? : shading-default}
       (require :editor_material_values))

;; Von install gesetzt (editor_material): Zustand, Rahmen, offenes Dokument, Beschriftung, Meldezeile und die Frage
;; nach den Knoten der glb. F5 lädt beide Module neu und ruft install wieder.
(local deps {})
(fn state [f] (deps.state f))
(fn frame [] (deps.frame))
(fn active-entry [f] (deps.active-entry f))
(fn label-of [prefix name] (deps.label-of prefix name))
(fn message [text] (deps.message text))
(fn maps-node? [id] (deps.maps-node? id))
(local maps-ui (require :editor_material_maps))
(fn connected-map [data] (deps.connected-map data))
(fn call-of [node] (deps.call-of node))


;;; Inspektor: derselbe wie in der Szene, mit den Abschnitten des gewählten Knotens

(fn selected-node [f]
  "Der gewählte Knoten des Katalogs oder nil."
  (let [s (state f) entry (active-entry f)]
    (when (and entry s.selected)
      (. (mg.read-graph entry.doc.data) :by-id s.selected))))

(fn inspector-field [field kind]
  "Ein Katalogfeld als Inspektorfeld; kind (Art des Knotens) gibt Perioden ihr Raster (catalog.period-steps)."
  (case field.type
    :int {:name field.name :type :integer :min field.min :max field.max :step 1 :default field.default :label (label-of "field" field.name)}
    :number {:name field.name :type :number :min field.min :max field.max :step field.step :default field.default :label (label-of "field" field.name)}
    :color {:name field.name :type :color :default field.default :label (label-of "field" field.name)}
    :choice {:name field.name :type :enum :choices field.choices
             :labels (collect [_ value (ipairs field.choices)] value (label-of "choice" value))
             :default field.default :label (label-of "field" field.name)}
    ;; Perioden eines Musterknotens haben zwei Zahlen (Godots Vector2), Rauschen und Holz drei.
    ;; Ganze Zahlen (:whole), auf geraden Achsen in Zweierschritten (:steps), wie Godot und
    ;; Blender an ganzzahligen Eigenschaften: Ziehen und Pfeiltasten ergeben immer einen gültigen Wert.
    :list {:name field.name :type (if (= field.count 2) :vector2 :vector3) :min field.min :max field.max :step 1
           :whole true :steps (catalog.period-steps kind field.count)
           :default field.default :label (label-of "field" field.name)}
    :vec {:name field.name :type :vector3 :default field.default :label (label-of "field" field.name)}
    :path {:name field.name :type :asset :asset :image :default "" :label (label-of "field" field.name)}
    :word {:name field.name :type :text :default field.default :label (label-of "field" field.name)}
    ;; Stellung eines Schalters: ein Haken wie ein boolean-Feld einer Komponente.
    :bool {:name field.name :type :boolean :default field.default :label (label-of "field" field.name)
           :description (when (= field.name "bake") (t :app.material.field.bake_hint))}
    _ nil))

(local NOISE-HINTS {:period true :scale true :octaves true :gain true :warp true :mode true :dimensions true})

(fn planar-period? [node field]
  (and node node.spec (= node.spec.group :noise) (= field "period")
       (not= (mg.field-value node "dimensions") "3d")))

(fn seed-field? [node field]
  "Ob field der Startwert eines Musters ist: ein Feld des Katalogs, kein gleichnamiger Eingang eines Aufrufs."
  (and node (= field "seed") (not= nil (catalog.field-of node.kind "seed"))))

(fn name-seed [s node]
  "Der Startwert, der ohne das Feld gilt: aus dem Namen im eingebetteten Material (Vorsatz der gezeigten Gruppe)."
  (mg.name-seed (.. (or s.level-prefix "") node.id)))

(fn visible-field? [node name]
  (or (not= node.kind "triplanar")
      (case name
        "path-b" (or (= (mg.field-value node "space") "normal") (mg.second-normal-path node))
        "factor" (and (= (mg.field-value node "space") "normal") (mg.second-normal-path node))
        _ true)))

(fn node-inspector-field [s node field]
  (let [item (inspector-field field node.kind)]
    (when (and item (= field.name "path-b"))
      (set item.description (t :app.material.hint.path_b)))
    (when (and item (seed-field? node field.name))
      (set item.default (name-seed s node))
      (set item.derived true))
    (when (and item (= node.kind "normal-blend") (= field.name "mode"))
      (set item.label (t :app.material.field.normal_blending)))
    (when (and item (= node.spec.group :noise))
      (when (. NOISE-HINTS field.name)
        (set item.description (label-of "hint" field.name)))
      (when (= field.name "mode") (set item.label (t :app.material.field.fractal)))
      (when (planar-period? node field.name)
        (set item.type :vector2)
        (set item.stored-count field.count)
        (set item.default [(. field.default 1) (. field.default 2)])))
    item))

(fn call-fields [node]
  "Aufruf einer Knotengruppe: nach dem Pfad je Eingang Zahl oder Farbe der Gruppe als freies Feld,
  Vorgabe die der Gruppe (Vektor und Bild nur über Kabel). Ohne lesbare Gruppe nur der Pfad."
  (let [fields (icollect [_ field (ipairs node.spec.fields)]
                 ;; Der Pfad eines Aufrufs nimmt eine Knotengruppe an (Ablegen aus dem Dock, Wahl),
                 ;; kein Bild wie der Pfad eines Bildknotens.
                 (let [item (inspector-field field)]
                   (when (and item (= field.type :path)) (set item.asset :nodegroup))
                   item))
        group (call-of node)]
    (each [_ input (ipairs (or (and group group.inputs) []))]
      (case input.type
        "number" (table.insert fields {:name input.id :type :number :label input.id :step 0.01
                                       :min input.min :max input.max
                                       :default (if (= (type input.default) :number) input.default 0)})
        "color" (table.insert fields {:name input.id :type :color :label input.id
                                      :default (if (= (type input.default) :table) input.default [0 0 0])})))
    fields))

(fn component-node [data component]
  (let [id (component:match "^node (.+)$")]
    (when (and id data) (. (mg.read-graph data) :by-id id))))

(fn node-list-field? [node field]
  "Ob das Knotenfeld mehrere Zahlen speichert (Perioden, Mapping oder Vorgabe eines Gruppeneingangs)."
  (let [spec (and node node.spec (catalog.field-of node.kind field))]
    (and spec (or (= spec.type :list) (= spec.type :vec) (= spec.type :input-default)))))

(fn call-field? [node field]
  "Ob das Feld eines Gruppenaufrufs seine Vorgabe von der Gruppe erbt."
  (and node (= node.kind "nodegroup") (not= field "path")))

(fn surface-field [s section field wired]
  "Ein Feld der Oberfläche im Inspektor; seine Vorgabe ist der Wert der glb (was gilt, solange die Datei schweigt).
  Ein verkabelter Eingang trägt `:connected` (Quelle des Kabels): der Inspektor zeigt dann keine Zahl und kein Feld,
  sondern die Quelle, und lässt sich nicht ändern (wie Godot und Blender)."
  {:name field.name :type field.type :min field.min :max field.max :step field.step :asset (and (= field.type :asset) :image)
   :choices field.choices :default (inherited-default s section field) :label (t field.label)
   :connected (and (= section.line "surface") (. wired field.name))})

(fn maps-section [s wired]
  "Abschnitt „Karten“: je Kanal ein Bildfeld, die Graubilder eingeklappt (wie Godots Kanalwahl)."
  (accumulate [found nil _ section (ipairs SECTIONS) &until found]
    (when (= section.line "maps")
      {:component section.line :fields (maps-ui.section-fields s section surface-field wired)})))

(fn domain-field [s]
  "Feld der Domäne im Inspektor (Unreal „Material Domain“); Vorgabe die geerbte."
  {:name "domain" :type :enum :choices (catalog.domain-ids)
   :labels (collect [_ id (ipairs (catalog.domain-ids))] id (t (.. "app.material.domain." id)))
   :default (let [parent (and s s.parent s.parent.values (. s.parent.values "surface.domain"))]
              (if (catalog.domain-of parent) parent "surface"))
   :label (t :app.material.domain)})

(local MATERIAL "material")

(fn group-doc? [data]
  "Ob das gezeigte Dokument eine Knotengruppe ist (Ebene oder Gruppenreiter)."
  (and data (= data.format :nodegroup)))

;;; Parameter (nach Unreals Material Instance und Godots „Shader Parameters“): je Name eines Knotens param,
;;; param-color, sample name= oder texture name= eine Zeile, die in die Zeile `param` der Datei schreibt.

(local PARAMS "param")

(fn texture-used? [graph id]
  "Ob ein Kabel aus dem Knoten id kommt (texture)."
  (accumulate [found false _ wire (pairs graph.wires) &until found] (= wire.from id)))

(fn texture-wired-field? [data component field]
  "Ob field ein Feld path/space/name eines sample ist, an dessen Eingang image ein Kabel liegt: Dann gelten
  die Felder des texture, die eigenen sind gedämpft wie geerbte und tragen einen Hinweis."
  (let [id (and (= (type component) :string) (component:match "^node (.+)$"))]
    (and id (or (= field "path") (= field "space") (= field "name"))
         (let [line (mt.line-of data (.. "node " id))
               wire (mt.line-of data (.. "wire " id ".image"))]
           (and line (= line.node-kind "sample") wire (not wire.bad) true)))))

(fn param-entries [s data]
  "Die Parameter des Materials nach Namen, alphabetisch: [{:name :kind (:number :color :image) :node}]. Der Graph ist
  der eigene, sonst der des Elternmaterials (s.effective, dieselbe Kette wie die Übersetzung): So sieht eine Instanz
  ohne eigene Knoten die Parameter ihres Elternmaterials. Derselbe Name in mehreren Knoten zählt einmal; der erste
  gibt Art und Vorgabe (wie param-list)."
  (let [graph (mg.read-graph (if (mg.has-graph? data) data (or (and s s.effective) data)))
        by-name {}
        names []]
    (each [_ node (ipairs graph.nodes)]
      (when (and node.spec (not node.bad))
        ;; texture name= ist ein Bildparameter wie sample name=; ein sample mit Kabel am Eingang image nimmt
        ;; Name und Pfad des texture, sein eigener Name gilt nicht.
        (let [kind (if node.spec.param node.spec.param
                       ;; Nur ein verkabeltes texture ist ein Parameter (unbenutzt wirkt es nicht; `param x=` an seinem
                       ;; Namen meldet die Übersetzung wie jeden Namen ohne Knoten).
                       (= node.kind "texture") (when (texture-used? graph node.id) :image)
                       (and (= node.kind "sample") (not (. graph.wires (.. node.id ".image")))) :image
                       nil)
              name (and kind (mg.field-value node "name"))]
          (when (and (= (type name) :string) (not= name "") (not (. by-name name)))
            (tset by-name name {: name : kind : node})
            (table.insert names name)))))
    (table.sort names)
    (icollect [_ name (ipairs names)] (. by-name name))))

(fn param-fit [kind value]
  "value als Wert eines Parameters der Art kind, sonst nil: Zahl, Farbe (eine Zahl gilt als Grau, wie param-quad)
  oder Bildpfad."
  (case kind
    :number (when (= (type value) :number) value)
    :color (if (= (type value) :number) [value value value]
               (and (= (type value) :table) (>= (length value) 3)) [(. value 1) (. value 2) (. value 3)]
               nil)
    :image (when (and (= (type value) :string) (not= value "")) value)))

(fn param-inherited [s entry]
  "Was ohne eigene Angabe gilt: der Wert der Zeile `param` des Elternmaterials (samt dessen Eltern), sonst die Vorgabe
  des Knotens (Feld value, color oder path)."
  (let [chain (and s s.parent s.parent.chain)
        given (and chain (param-fit entry.kind (mt.value-at chain.merged PARAMS entry.name)))]
    (or given
        (param-fit entry.kind (mg.field-value entry.node (case entry.kind :number "value" :color "color" _ "path")))
        (case entry.kind :number 0 :color [1 1 1] _ ""))))

(fn param-field [s entry]
  "Die Inspektorzeile eines Parameters; Vorgabe ist der geerbte Wert (gedämpft, solange die Datei schweigt). Eine Zahl
  ohne Grenzen, nur mit dem Schritt des Knotens (▴▾ wie Godot), damit der Abschnitt keinen Wert abweist, den die Zeile
  `param` annimmt."
  (let [default (param-inherited s entry)
        number (catalog.field-of "param" "value")]
    (case entry.kind
      :number {:name entry.name :type :number :step number.step : default :label entry.name}
      :color {:name entry.name :type :color : default :label entry.name}
      _ {:name entry.name :type :asset :asset :image : default :label entry.name})))

(fn param-line-bad? [data]
  "Ob die eigene Zeile `param` ungültig ist (line.bad): dann gilt sie nicht (material_chain, Anwenden), ihre Werte sind
  keine Abweichung."
  (let [line (mt.line-of data PARAMS)] (and line line.bad true)))

(fn own-param [data name]
  "Der eigene Wert eines Parameters aus der Zeile `param`, nil ohne Angabe oder bei ungültiger Zeile."
  (when (not (param-line-bad? data)) (mt.value-at data PARAMS name)))

(fn stale-names [data entries]
  "Namen der eigenen Zeile `param`, die kein Knoten trägt (veraltet oder vertippt), in Dateifolge."
  (let [known (collect [_ entry (ipairs entries)] entry.name true)
        line (mt.line-of data PARAMS)]
    (icollect [_ part (ipairs (or (and line line.parts) []))]
      (when (and part.key (not (. known part.key))) part.key))))

(fn param-section [s data]
  "Abschnitt „Parameter“ oder nil, wenn das Material keinen Parameter kennt und die Zeile `param` keinen Namen nennt
  (dann bleibt der Inspektor ohne ihn). Ein Name der Zeile ohne Knoten steht als Text dahinter, mit Zeichen und Pfeil
  zum Entfernen (wie die Komponente param einer Entity, ui_widgets_editor_model)."
  (let [entries (param-entries s data)
        fields (icollect [_ entry (ipairs entries)] (param-field s entry))]
    (each [_ name (ipairs (stale-names data entries))]
      ;; Die Art folgt dem Wert, damit er sichtbar ist (ein Textfeld zeigt keine Zahl): Zahl, drei Zahlen, Bildpfad.
      (let [value (mt.value-at data PARAMS name)]
        (table.insert fields
                      (if (= (type value) :number) {: name :type :number :step 0.01 :default 0 :label name}
                          (= (type value) :table) {: name :type :color :default [1 1 1] :label name}
                          ;; Schaltername: als Haken unter den Namen ohne Knoten.
                          (= (type value) :boolean) {: name :type :boolean :default false :label name}
                          {: name :type :asset :asset :image :default "" :label name}))))
    (when (> (length fields) 0)
      {:component PARAMS : fields})))

;; Graubilder der Zeile maps, die neben orm nicht wirken (materials.map-set: es gilt orm).
(local GRAY-MAPS {"rough" true "metal" true "occlusion" true})

(fn maps-names? [document field]
  "Ob die gültige Zeile maps von document field nennt (eine ungültige wirkt nicht, wie in material_chain)."
  (let [line (and document (mt.line-of document "maps"))]
    (and line (not line.bad) (not= nil (mt.field-of line field)))))

(fn orm-wins? [data component name]
  "Ob das Graubild name neben orm steht und deshalb nicht wirkt (eigen oder geerbt). Gelesen am gezeigten Dokument data und am Elternmaterial (s.parent.chain.merged,
  nur gültige Zeile, nur ohne abgelehnte Kette), nicht am nachlaufenden s.effective: Sonst stimmte das Zeichen nach
  dem Eintragen oder Leeren eines Graubilds erst nach einem Wechsel."
  (let [s (and (= component "maps") (. GRAY-MAPS name) data (state (frame)))
        parent (and s s.parent (not s.parent.reason) s.parent.chain s.parent.chain.merged)
        has (fn [field] (or (maps-names? data field) (maps-names? parent field)))]
    (and s (has "orm") (has name))))

(fn param-mark [data component name]
  "Zeichen am Feld (:field-mark): ungültige Zeile `param` oder ein Name ohne Knoten; ein Feld eines sample, das aus dem
  Kabel am Eingang image kommt; ein Graubild neben orm (wirkt nicht)."
  (if (and data (texture-wired-field? data component name))
      {:symbol "image" :hint (t :app.material.from_texture_wire)}
      (orm-wins? data component name)
      {:symbol "warning" :hint (t :app.material.maps_orm_wins)}
      (and (= component PARAMS) data)
    (if (param-line-bad? data)
        (when (not= nil (mt.value-at data PARAMS name)) {:symbol "warning" :hint (t :app.material.param_bad)})
        (let [s (state (frame))
              known (accumulate [found false _ entry (ipairs (param-entries s data)) &until found] (= entry.name name))]
          (when (not known) {:symbol "warning" :hint (t :app.material.param_stale)})))))

(fn param-same? [s data field value]
  "Ob value dem geerbten Wert des Parameters field gleicht (dann gehört er nicht in die Datei, wie same-as-glb?)."
  (let [entry (accumulate [found nil _ item (ipairs (param-entries s data)) &until found]
                (when (= item.name field) item))
        inherited (and entry (param-inherited s entry))
        given (and entry (param-fit entry.kind value))
        near (fn [a b] (and (= (type a) :number) (= (type b) :number) (<= (math.abs (- a b)) 1e-4)))]
    (if (or (= inherited nil) (= given nil)) false
        (= entry.kind :number) (near inherited given)
        (= entry.kind :color) (and (near (. inherited 1) (. given 1)) (near (. inherited 2) (. given 2))
                                   (near (. inherited 3) (. given 3)))
        (= inherited given))))

;;; Elternmaterial (nach Unreal „Parent“ einer Material Instance und Unity „Parent“ einer Material Variant)

(fn parent-name [f path]
  "Der Anzeigename eines Elternmaterials: die Zeile title, sonst der Dateistamm."
  (let [title (parts.title-of f path)
        file (or (path:match "([^/]+)$") path)]
    (if (= title file) (or (file:match "^(.+)%.material$") file) title)))

(fn parent-field [data]
  "Das erste Feld des Abschnitts „Material“: das Elternmaterial (Zeile `parent path=`) mit Name oder „Keins“, rechts
  der Pfeil der Wahl und „Öffnen“. Eine Materialzeile (Art :material, wie die Teilzeile der Szene): ihr Wert kommt
  aus dem Plan, geschrieben wird über die Wahl (choose-parent), einen Zug aus dem Dock (:file-drop) oder „Keins“."
  (let [parent (mt.parent-path data)]
    {:name "parent" :type :material :asset :material :label (t :app.material.parent)
     :open-symbol "file" :open-hint (t :app.material.parent_open) :pick-hint (t :app.material.parent_choose)
     :material {: parent :shown (if parent (parent-name (frame) parent) (t :app.material.parent_none))}}))

(fn material-fields [s data]
  "Felder des Abschnitts „Material“: Domäne, Shading-Modell (Vorgabe das geerbte oder geratene) und Mischart. Ein Decal
  hat kein Shading-Modell und nur die Mischarten übermalen und abdunkeln."
  (if (decal? s data)
      [(parent-field data)
       (domain-field s)
       {:name "blend" :type :enum :choices ["translucent" "multiply"]
        :labels {"translucent" (t :app.material.blend.translucent) "multiply" (t :app.material.blend.multiply)}
        :default (inherited-decal-blend s) :label (t :app.material.blend)}]
      [(parent-field data)
       (domain-field s)
       {:name "shading" :type :enum :choices (catalog.shading-ids)
        :labels (collect [_ id (ipairs (catalog.shading-ids))] id (t (.. "app.material.shading." id)))
        :default (inherited-shading s data) :label (t :app.material.shading)}
       {:name "blend" :type :enum :choices (catalog.blend-ids)
        :labels (collect [_ id (ipairs (catalog.blend-ids))] id (t (.. "app.material.blend." id)))
        :default (inherited-blend s) :label (t :app.material.blend)}]))

(fn file-title [data]
  "Titel des Materials im Kopf: die Zeile title der Datei, sonst der Dateistamm (wie Godot den Namen der Ressource)."
  (let [line (mt.line-of data "title")
        part (and line line.parts (. line.parts 2))
        title (and part part.value)
        path (or (. (state (frame)) :path) "")
        stem (or (path:match "([^/]+)%.[^./]*$") (path:match "([^/]+)$") "")]
    (if (and (= (type title) :string) (not= title "")) title stem)))

(fn material-summary [s data]
  "Kurzzeile im Kopf: „Material · <Shading-Modell> · <Mischart>“; ein Decal „Decal · <Mischart>“. Mit Elternmaterial
  heißt das erste Wort „Instanz“ (Unreal: „Material Instance“ im Kopf); welches Elternmaterial, sagt das Feld
  darunter. So bleibt die Zeile kurz und wird im schmalen Inspektor nicht gekürzt, und sie liest keine andere Datei."
  (if (decal? s data)
      (.. (t :app.material.domain.decal) " · " (t (.. "app.material.blend." (decal-blend s data))))
      (.. (if (mt.parent-path data) (t :app.material.instance) (t :app.material.section_material))
          " · " (t (.. "app.material.shading." (shading-now s data)))
          " · " (t (.. "app.material.blend." (blend-now s data))))))

(fn node-summary [s node]
  "Zeigt die Berechnungsart des Knotens in der gewählten Sprache. Fehler aus derselben Quelle wie das Abzeichen
  auf der Fläche haben Vorrang."
  (let [;; In einer Gruppe gelten Klassen und Fehler der Ebene (out.level).
        compiled (or (and s.compiled s.compiled.level) s.compiled)
        class (and compiled compiled.classes (. compiled.classes node.id))
        error? (or (. (faults.shown s) :by-node node.id) (= class :bad))]
    (if error? (t :app.material.node_summary {:id node.id :class (t :app.material.badge_error)})
        (= class :image) (t :app.material.calculation_image)
        (= class :vertex) (t :app.material.calculation_vertex)
        (= class :live) (t :app.material.calculation_live)
        (label-of "kind" node.kind))))

(local inspector-scheme
  {:plan (fn [data _unit]
           (let [f (frame)
                 s (state f)
                 node (selected-node f)
                 wired (connected-map data)]
             (if (and node (= node.kind "nodegroup"))
                 [{:component (.. "node " node.id) :fields (call-fields node)}]
                 ;; Eingang einer Gruppe: Art, Vorgabe nach der Art, Grenzen.
                 (and node (= node.kind "group-input"))
                 [{:component (.. "node " node.id) :fields (nodegroups.input-fields node label-of)}]
                 (and node node.spec)
                 [{:component (.. "node " node.id)
                   :fields (icollect [_ field (ipairs node.spec.fields)]
                             (when (visible-field? node field.name) (node-inspector-field s node field)))}]
                 ;; Eine Gruppe ohne gewählten Knoten: im Gruppenreiter „Vorschau in“, in einer Ebene nur der Kopf.
                 (group-doc? data)
                 (nodegroups.plan f s data)
                 (maps-node? s.selected)
                 [(maps-section s wired)]
                 ;; Das Material selbst (keine Wahl, Oberfläche oder Ausgang; nach Godot): zuerst der Abschnitt
                 ;; „Material“ mit Domäne, Shading-Modell und Mischart (er schreibt über :line-of in die Zeile surface),
                 ;; dann nur was das Modell liest.
                 (let [plan [{:component MATERIAL :fields (material-fields s data)}]
                       params (param-section s data)]
                   ;; Unter „Material“ die Parameter, nur wenn das Material welche kennt.
                   (when params (table.insert plan params))
                   (each [_ section (ipairs SECTIONS)]
                     (let [fields (if (= section.line "maps")
                                      (if (reads? s data "maps" "color") (. (maps-section s wired) :fields) [])
                                      (icollect [_ field (ipairs section.fields)]
                                        (when (reads? s data section.line field.name)
                                          (surface-field s section field wired))))]
                       (when (> (length fields) 0)
                         (table.insert plan {:component section.line : fields}))))
                   plan))))
   ;; Erbe (glb-Material): geerbt gedämpft, überschrieben mit Marke; Zurücksetzen nimmt die Angabe aus der Datei.
   ;; Ein Parameter erbt immer: vom Elternmaterial oder von der Vorgabe seines Knotens.
   :field-state (fn [data _unit component field]
                  ;; Der Pfeil des Startwerts hängt allein an der Angabe in der Datei, auch in einer Gruppe; der
                  ;; Vergleich mit der gezeigten Zahl verlöre ihn, wenn man sie festschreibt (Toleranz 1e-6).
                  (if (and (= field "seed") (seed-field? (component-node data component) field))
                      (if (not= nil (mt.value-at data component field)) :overridden :inherited)
                      (group-doc? data) nil
                      (= component PARAMS)
                      (if (not= nil (own-param data field)) :overridden :inherited)
                      ;; Freies Feld eines Aufrufs: überschrieben, wenn der Aufruf es nennt, sonst die Vorgabe der
                      ;; Gruppe.
                      (call-field? (component-node data component) field)
                      (if (not= nil (mt.value-at data component field)) :overridden :inherited)
                      ;; Datei, Farbraum und Name eines sample mit Kabel an image kommen aus dem texture.
                      (texture-wired-field? data component field) :inherited
                      (field-state (state (frame)) data component field)))
   ;; Mit Elternmaterial führt Zurücksetzen auf dessen Wert zurück (wie „Revert“ über dem Elternmaterial in Unreal);
   ;; ein Parameter ohne Elternmaterial auf die Vorgabe seines Knotens, ein Startwert auf den des Namens.
   :reset-hint (fn [_unit component]
                 (let [s (state (frame))
                       entry (active-entry (frame))
                       node (component-node (and entry entry.doc.data) component)]
                   (if (seed-field? node "seed") (t :app.material.reset_seed)
                       (and s.parent s.parent.path) (t :app.material.reset_parent)
                       (= component PARAMS) (t :app.material.reset_param_node)
                       ;; Nur Aufrufe von Knotengruppen erben an einer Knotenzeile (Vorgabe der Gruppe).
                       (component:find "^node ") (t :app.material.reset_group)
                       (t :app.material.reset_glb))))
   ;; Der Abschnitt „Material“ schreibt in die Zeile surface (Lesen, Befehl, Zurücksetzen, Erbe, Nachschieben).
   :line-of (fn [component] (if (= component MATERIAL) "surface" component))
   :label (fn [data _unit]
            (let [f (frame)
                  node (selected-node f)]
              (if (and node node.spec) (label-of "kind" node.kind)
                  (maps-node? (. (state f) :selected)) (t :app.material.node_maps)
                  (group-doc? data) (nodegroups.group-title data (. (state f) :shown-path))
                  (file-title data))))
   :summary (fn [data _unit]
              (let [f (frame)
                    s (state f)
                    node (selected-node f)]
                (if (and node node.spec) (node-summary s node)
                    (maps-node? s.selected) (t :app.material.maps_summary)
                    (group-doc? data) (nodegroups.summary data)
                    (material-summary s data))))
   :symbol (fn [data _unit]
             (let [f (frame)
                   node (selected-node f)]
               (when (not (or (and node node.spec) (maps-node? (. (state f) :selected)) (group-doc? data)))
                 "material")))
   :info (fn [component]
           (var label (tostring component))
           (each [_ section (ipairs SECTIONS)]
             (when (= section.line component) (set label (t section.label))))
           (when (= component MATERIAL) (set label (t :app.material.section_material)))
           (when (= component PARAMS) (set label (t :app.material.section_params)))
           (when (= component "group") (set label (t :app.material.section_group)))
           (let [id (component:match "^node (.+)$")
                 node (and id (. (mg.read-graph (. (active-entry (frame)) :doc :data)) :by-id id))]
             (when (and node node.spec) (set label (label-of "kind" node.kind))))
           {: label :description ""})
   :command (fn [kind component field value]
              ;; Farben der Oberfläche haben drei Anteile; die Deckkraft steht in opacity und mask.
              (let [f (frame)
                    s (state f)
                    entry (active-entry f)
                    node (component-node (and entry entry.doc.data) component)
                    planar (planar-period? node field)
                    written (if (and (or (= component "surface") (= component PARAMS) (call-field? node field)
                                         ;; Vorgabe eines group-input (Farbe mit drei Anteilen).
                                         (and entry (group-doc? entry.doc.data) (= field "default")))
                                     (= (type value) :table)
                                     (> (length value) 3))
                                [(. value 1) (. value 2) (. value 3)]
                                ;; Das Vektorfeld liefert seine Zahlen als Text („8, 4“); ein Knotenfeld mit
                                ;; mehreren Zahlen (:list, :vec) nimmt sie als Liste, sonst wiese die Datei den Text ab.
                                (and (= (type value) :string) (node-list-field? node field)
                                     (> (length (or (mt.numbers value) [])) 1))
                                (let [parts (mt.numbers value)]
                                  ;; Bei 2D-Rauschen bearbeitet das Feld nur X/Y der gespeicherten drei Achsen.
                                  (when (and planar (= (length parts) 2))
                                    (table.insert parts (. (mg.field-value node field) 3)))
                                  parts)
                                value)]
                ;; Ein Wert gleich dem der glb ist keine Abweichung (samt Deckkraft): Er nimmt die Angabe aus der
                ;; Datei. Nicht im Zug, dort ersetzen sich die Befehle einer Gruppe; dessen Ende prüft :settle-field.
                ;; Ein geleertes Bildfeld der Zeile maps nimmt die Angabe heraus. Knoten speichern ihren eigenen Pfad.
                (if (and planar (= kind :reset-field))
                    (let [default (. (catalog.field-of node.kind field) :default)
                          z (. (mg.field-value node field) 3)]
                      (if (= z (. default 3))
                          {:do :reset-field :line component :field field}
                          {:do :set-field :line component :field field :value [(. default 1) (. default 2) z]}))
                    (and (= kind :set-field) (= written "")
                         (or (not (component:find "^node ")) (and (= (?. node :kind) "triplanar") (= field "path-b"))))
                    {:do :reset-field :line component :field field}
                    (and (= kind :set-field) entry (not entry.doc.group)
                         (not= nil (mt.value-at entry.doc.data component field))
                         (if (= component PARAMS)
                             (param-same? s entry.doc.data field written)
                             (same-as-glb? s component field written)))
                    {:do :reset-field :line component :field field}
                    {:do kind :line component :field field :value written})))
   ;; Erbe am Ende eines Zugs im Inspektor (Zahl, Farbwähler): steht das Feld dann auf dem glb-Wert, fällt es noch in
   ;; der Gruppe aus der Datei (derselbe Weg wie drop-if-glb der Fläche).
   :settle-field (fn [data _unit component field]
                   (let [s (state (frame))
                         value (mt.value-at data component field)]
                     (if (and (= component "surface") (= field "shading"))
                         ;; Wechsel des Modells: ist seine Stärke 0, bekommt sie in derselben Gruppe (ein Schritt, ein
                         ;; Rückgängig) die sichtbare Vorgabe.
                         (shading-default s data value)
                         ;; Erstes Bild: Metall 0, wenn niemand einen Wert nennt (glTF-Vorgabe 1, Godot 0).
                         (= component "maps")
                         (when (and (= (type value) :string) (> (length value) 0)) (maps-ui.metal-default s data field))
                         ;; Ein Parameter, der auf dem geerbten Wert endet, fällt aus der Zeile param.
                         (= component PARAMS)
                         (when (and (not= value nil) (param-same? s data field value))
                           {:do :reset-field :line component :field field})
                         (when (and (not= value nil) (same-as-glb? s component field value))
                           {:do :reset-field :line component :field field}))))
   ;; Auch nach einer Eingabe, nicht nur am Ende eines Zugs: der Wechsel des Modells ist eine Auswahl, kein Zug.
   :settle-writes true
   :on-reject (fn [reason] (message (t :app.material.rejected {:cause (tostring reason)})))})

;;; Elternmaterial schreiben

(fn parent-problem [f path]
  "Grund, warum path kein Elternmaterial des offenen Materials sein kann, sonst nil: keine Materialdatei, kein Pfad
  im Projekt, die eigene Datei, nicht lesbar, ein Kreis über mehrere Stufen (dieselbe Prüfung wie an der Teilzeile,
  `parts.parent-problem`). Zweiter Wert: ein Hinweis, wenn die Kette des gewählten Materials tiefer nicht gilt (die
  Wahl gilt trotzdem)."
  (let [own (lookup.project-path (or (. (state f) :path) ""))
        parent (lookup.project-path path)]
    (if (not (path:match "%.material$")) (t :app.material.parts_not_material {: path})
        (not parent) (t :app.material.parts_bad_parent {: path})
        (= parent own) (t :app.material.parts_self {:path parent})
        (not (parts.file-text f parent)) (t :app.material.parts_unreadable {:path parent})
        own (parts.parent-problem f own parent)
        nil)))

(fn set-parent [f path]
  "Schreibt die Zeile `parent path=…` des offenen Materials (path nil: nimmt sie heraus); ein Schritt der
  Dokumentgeschichte, der Reiter wird schmutzig. Danach legt der Materialreiter Kette, Erbe und Vorschau neu an
  (follow-document). Liefert true oder nil und den Grund; ein Hinweis zur Kette steht in der Statuszeile."
  (let [entry (active-entry f)
        doc (and entry entry.doc)
        current (and doc (mt.parent-path doc.data))
        (problem note) (if (and doc path) (parent-problem f path) (values nil nil))]
    (if (not doc) (values nil (t :app.material.parent_no_document))
        problem (values nil problem)
        doc.group (values nil (t :app.material.parent_busy))
        (= path nil)
        (if current
            (let [(units reason) (documents.run doc {:do :remove-line :line "parent" :keep-comment true})]
              (if units true (values nil reason)))
            true)
        (= (lookup.project-path current) (lookup.project-path path)) true
        (let [(units reason) (documents.run doc {:do :set-field :line "parent" :field "path"
                                                 :value (lookup.project-path path)})]
          (when (and units note) (message note))
          (if units true (values nil reason))))))

(fn choose-parent [f id]
  "Die Wahl im Suchmenü des Felds: „Keins“ nimmt die Zeile, ein Material setzt sie; eine Ablehnung steht in der
  Statuszeile, nichts wird geschrieben."
  (let [path (if (= id "none") nil
                 (and (= (type id) :string) (= (id:sub 1 5) "path:")) (id:sub 6)
                 :ignore)]
    (when (not= path :ignore)
      (let [(ok reason) (set-parent f path)]
        (when (not ok) (message (tostring reason)))))))

(fn open-parent-picker [f row]
  "Pfeil am Feld: das Suchmenü der Teilzeile (`parts.material-picker`) mit „Keins“ und den Materialien des Projekts
  samt Kleinbild und Ordner; die eigene Datei fehlt (sie wäre ihr eigener Elternteil). Tippen filtert."
  (let [s (state f)
        entry (active-entry f)
        parent (and entry (mt.parent-path entry.doc.data))
        own (lookup.project-path (or s.path ""))
        found (parts.entries-of f)
        items [{:id "none" :label (t :app.material.parent_none) :symbol "minus" :checked (not parent)}
               {:separator true}]]
    (each [_ item (ipairs found)]
      (when (not= (lookup.project-path item.path) own)
        (table.insert items {:id (.. "path:" item.path)
                             :label (or item.title (item.path:match "([^/]+)$"))
                             :shortcut item.group
                             :checked (and parent (= (lookup.project-path item.path) (lookup.project-path parent)))
                             :image-slot true :image item.thumb
                             :symbol (and (not item.thumb) "image")})))
    (when (and entry row row.material-box)
      (parts.material-picker f row.material-box items found (fn [id] (choose-parent f id))))))

(fn open-parent [f]
  "„Öffnen“ (und Doppelklick) am Feld: das Elternmaterial als Reiter; ohne Elternmaterial eine Meldung."
  (let [entry (active-entry f)
        parent (and entry (mt.parent-path entry.doc.data))
        open (. (. (require :editor_app_state) :callbacks) "document-open")]
    (if (not parent) (message (t :app.material.parent_none_open))
        open (open parent))))

(fn drop-parent [f row path]
  "Zug aus dem Dock auf das Feld „Elternmaterial“ (:file-drop) wirkt wie die Wahl; die Art (nur .material)
  hat der Inspektor schon geprüft. Andere Zeilen gehen den gewohnten Weg (nil)."
  (when (and row (= row.kind :material) row.field (= row.field.name "parent"))
    (let [(ok reason) (set-parent f path)]
      (if ok {:ok true} {:ok false :reason (tostring reason)}))))

(fn check-path [f row value]
  "Schreibhaken (:field-write), getippt und gezogen: Der Pfad eines Aufrufs, der einen Kreis schlösse, wird mit dem Grund
  abgewiesen; nil schreibt wie gewohnt."
  (let [entry (active-entry f)
        node (when (= row.name "path") (component-node (and entry entry.doc.data) row.component))
        problem (when (and node (= node.kind "nodegroup")) (nodegroups.cycle-problem f entry value))]
    (when problem {:ok false :reason problem})))

(fn inspector-rect [f]
  (let [(x y w h) (engine.element-rect (. f.pane-ids :inspector))
        pad (metrics.get :padding)
        head frame-lib.PANE-HEAD]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

(fn placeholder [f text hint]
  "Text im Inspektorbereich statt eines Inspektors (nach dem Verlassen der des Szenenbaums).
  Ohne Wahl zeigt der Materialreiter das Material, keinen Leertext."
  (let [id (. f.ids "inspector.text")]
    (when id
      (if text
          (do
            (scene-ui.show-placeholder f :inspector text)
            (empty.set-hint f :inspector hint))
          (engine.set-element-hidden id true)))))

(fn remove-inspector [s]
  (when s.inspector
    (editor-widgets.inspector-remove s.inspector)
    (set s.inspector nil)))

(fn plan-signature [data]
  "Was den Zeilenplan bestimmt (nicht die Werte): Abschnitte, Felder samt Art und die Quelle verkabelter Eingänge.
  Ändert sie sich, baut der Inspektor neu; ein Wert wechselt nur die Erbmarke am bestehenden Feld (sonst baute jeder
  Wechsel von geerbt auf überschrieben den Inspektor mitten im Zug neu, und die Undo-Gruppe schlösse)."
  (let [plan (inspector-scheme.plan data nil)
        parts []]
    (each [_ group (ipairs plan)]
      (table.insert parts (tostring group.component))
      (each [_ field (ipairs (or group.fields []))]
        (table.insert parts (.. (tostring field.name) ":" (tostring field.type) ":"
                                (tostring (and field.connected field.connected.source))
                                ;; Der Name des Elternmaterials steht im Plan, nicht in der Bindung.
                                (tostring (and field.material field.material.shown))
                                ;; Die Vorgabe eines Parameters (Elternmaterial oder Knoten) steht im Plan;
                                ;; ändert sie sich, zeigt die gedämpfte Zeile sonst den alten Wert.
                                ;; Ebenso der Startwert eines Musters: Dieselbe Gruppe unter einem anderen
                                ;; Aufruf hat einen anderen.
                                (if (or (= group.component PARAMS) field.derived)
                                    (let [d field.default]
                                      (if (= (type d) :table) (table.concat (icollect [_ x (ipairs d)] (tostring x)) ",")
                                          (tostring d)))
                                    "")))))
    (table.concat parts "\n")))

(fn shown-fault [s node]
  "Der Grund zum Gezeigten: der des gewählten Knotens, sonst (Material, Oberfläche, keine Wahl) die des Materials."
  (let [errors (faults.shown s)]
    (if (and node node.spec) (. errors.by-node node.id)
        (maps-node? s.selected) nil
        errors.material)))

(fn update-inspector [f]
  "Der Inspektor zeigt den gewählten Knoten; ohne Wahl, mit Oberfläche oder Ausgang das Material selbst (wie Godot);
  der Knoten „Karten“ seinen Abschnitt."
  (let [s (state f) entry (active-entry f)
        node (and entry (not= s.selected SURFACE) (selected-node f))
        shows (and entry true)
        ;; Was der Inspektor zeigt: ein Knoten, die Karte der glb oder das Material (keine Wahl, Oberfläche und Ausgang
        ;; sind dasselbe; ein Wechsel zwischen ihnen baut nicht neu).
        shown (if (and node node.spec) s.selected (maps-node? s.selected) s.selected MATERIAL)
        ;; Ein anderes Shading-Modell, eine andere Mischart oder ein anderer Zeilenplan (etwa ein neues Kabel) zeigt
        ;; andere Zeilen: neu bauen. Die Erbmarke allein gehört nicht dazu; sie folgt am bestehenden Feld.
        ;; Das Dokument gehört dazu: Zwei Materialien mit gleichem Plan teilen sonst den Inspektor des ersten.
        key (.. (tostring (and entry entry.doc)) "|" (tostring shown) "|" (if entry (.. (shading-now s entry.doc.data) "|" (blend-now s entry.doc.data)) "")
                "|" (if shows (plan-signature entry.doc.data) ""))]
    (when (not= s.inspector-for key) (remove-inspector s))
    (set s.inspector-for key)
    (if shows
        (when (not s.inspector)
          (placeholder f nil)
          (set s.inspector (editor-widgets.inspector {:parent (. f.pane-ids :inspector) :rect (inspector-rect f)
                                                      :doc entry.doc :unit "material" :scheme inspector-scheme
                                                ;; Echte Vorgaben im Schema.
                                                :reset-to-default true
                                                      ;; Feld „Elternmaterial“ (Wahl, Öffnen, Zug aus dem Dock);
                                                      ;; Asset-Felder nehmen Dateien aus dem Dock.
                                                      ;; Im Gruppenreiter ist die Materialzeile „Vorschau in“.
                                                      :on-material-pick (if (group-doc? entry.doc.data)
                                                                            "material-preview-in"
                                                                            "material-parent-choose")
                                                      :on-material-open (if (group-doc? entry.doc.data)
                                                                            "material-preview-in-open"
                                                                            "material-parent-open")
                                                      :file-drop (fn [row path] (drop-parent f row path))
                                                      ;; Der Pfad eines Aufrufs schließt keinen Kreis.
                                                      :field-write (fn [row raw value] (check-path f row value))
                                                      ;; Ungültige Zeile param, Name ohne Knoten.
                                                      :field-mark (fn [data _unit component name _occurrence]
                                                                    (param-mark data component name))
                                                      :font (. f.fonts :body) :size (metrics.get :font-body)
                                                      :collapsed s.collapsed :area [f.width f.height]})))
        (do (remove-inspector s)
            (placeholder f nil)))
    (when s.inspector (editor-widgets.set-fault s.inspector (shown-fault s node)))))

(fn install-callbacks [callbacks frame-state]
  (tset callbacks "material-parent-choose" (fn [row] (open-parent-picker (frame-state) row)))
  (tset callbacks "material-parent-open" (fn [_row] (open-parent (frame-state))))
  callbacks)

(fn install [given]
  (each [key value (pairs given)] (tset deps key value)))

{: install : install-callbacks : set-parent : choose-parent : update-inspector : remove-inspector : placeholder : inspector-rect :scheme inspector-scheme
 : param-mark}
