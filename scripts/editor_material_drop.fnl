;; Materialreiter: Knoten entstehen dort, wo etwas auf der Fläche losgelassen wird.
;;
;; Kabel ins Leere (Unreal: Pin ins Leere öffnet die nach Pin-Art gefilterte Palette; Godot VisualShader: Dialog
;;    „Knoten erstellen“; Unity Shader Graph: „Create Node“): Ein neues Kabel von einem Ausgang oder einem freien Eingang,
;;    auf freier Fläche losgelassen, öffnet die Suche am Ort des Loslassens (gefilterter Katalog und Knotengruppen).
;;    Die Wahl legt den Knoten an
;;    (vom Ausgang mit dem linken Rand am Zeiger, vom Eingang mit dem rechten) und verbindet den ersten passenden
;;    Anschluss: eine Gruppe, ein Schritt der Geschichte. Escape oder Klick daneben: nichts.
;; Bild auf die Knotenfläche (Godot VisualShader: Bild aus dem Dateisystem → Texture-Knoten; Unity: Sample-Knoten;
;;    Unreal: TextureSample): Ein Bild aus dem Projekt-Dock auf die Zeile Grundfarbe, Eigenleuchten oder Normale der
;;    Oberfläche legt `node image<n> sample path=… space=…` links neben die Oberfläche und verbindet es (ein belegter
;;    Eingang verliert sein altes Kabel, der alte Knoten bleibt); auf freier Fläche nur den Knoten, Kopf links oben am
;;    Zeiger, gewählt, ohne Kabel. Rauheit, Metall und Verdeckung gehen über die Karten (Zeile `maps`), eine
;;    `.material` über das Elternmaterial im Inspektor; beides nennt die Statuszeile, geschrieben wird nichts.
;;
;; Beide Wege laufen ganz an einer Kopie (compiler.plan): Lehnt die Prüfung des Kabels ab (Domäne, Shading-Modell,
;; Mischart, Übersetzer) oder bringt die Übersetzung einen neuen Fehler (dritte Karte, auch dieselbe Datei in anderem
;; Farbraum), bleibt das Dokument unberührt und die Statuszeile nennt den Grund; sonst bekommt es die fertige Folge.
(local engine (require :engine))
(local graph (require :ui_widgets_graph))
(local graph-model (require :ui_graph_model))
(local tiles (require :ui_widgets_data_tiles))
(local editor-drop (require :ui_widgets_editor_drop))
(local editor-model (require :ui_widgets_editor_model))
(local pointer-units (require :ui_pointer_units))
(local search-menu (require :ui_widgets_search_menu))
(local metrics (require :ui_metrics))
(local base-lib (require :editor_material_base))
(local mg (require :material_graph))
(local compiler (require :editor_material_compile))
(local catalog (require :material_nodes))
(local inspector-ui (require :editor_material_inspector))
(local nodegroups (require :editor_material_nodegroups))
(local {: t} (require :lang))

;; Helfer aus editor_material.fnl (state, active-entry, message, follow-document, catalog-groups, connect-check,
;; free-spot, resting?, source-port, target-of, maps-node?, plan-structure, carry-out, boxes-of, spot-of, measure-added,
;; SURFACE, OUTPUT); gesetzt über install beim Laden.
(local h {})

(fn install [helpers]
  (each [key value (pairs helpers)] (tset h key value))
  true)

;; Eingänge der Oberfläche, die ein Bild als Knoten nehmen, mit dem Farbraum des sample-Knotens.
(local IMAGE-TARGETS {"surface.base" "color" "surface.emission" "color" "surface.normal" "normal"})
;; Eingänge, deren Bilder über die Karten (Zeile maps) gehen.
(local MAP-TARGETS {"surface.rough" true "surface.metal" true "surface.occlusion" true})
;; Abstand eines Bildknotens links neben der Oberfläche (Einheiten der Fläche).
(local IMAGE-GAP 40)
;; Eingänge der Oberfläche, an die keine Farbe gehen kann (materialgraph.md: Rauheit, Metall, Deckkraft, Maske).
(local NUMBER-TARGETS {"surface.rough" true "surface.metal" true "surface.opacity" true "surface.mask" true})

(fn base-name [path]
  (or (string.match (or path "") "([^/]+)$") (or path "")))

;;; Gemeinsamer Kern: Knoten anlegen, verbinden, prüfen

(fn error-keys [f document plan]
  (let [out (compiler.trial f (h.state f) (or plan (h.active-entry f)) document)]
    (compiler.error-keys out)))

(fn new-error [f plan before document]
  (let [out (compiler.trial f (h.state f) plan document)]
    (compiler.new-error before out)))

(fn reveal [record id]
  "Liegt der neue Kasten nicht ganz in der Ansicht (links neben einer Oberfläche am Rand), rollt sie gerade so weit, dass
  er mit 16 Luft zu sehen ist (Zoom bleibt; wie reveal des Dialogreiters, aber ohne Mitte: der Rest bleibt, wo er war)."
  (let [m record.model
        node (. m.by-id id)]
    (when node
      (let [(_ _ w h) (engine.element-rect record.view)
            z (graph-model.zoom-of m)
            (x0 y0) (graph-model.to-screen m node.x node.y)
            x1 (+ x0 (* z node.w))
            y1 (+ y0 (* z node.h))
            dx (if (< x0 16) (- 16 x0) (> x1 (- w 16)) (math.min 0 (- w 16 x1)) 0)
            dy (if (< y0 16) (- 16 y0) (> y1 (- h 16)) (math.min 0 (- h 16 y1)) 0)]
        (when (or (not= dx 0) (not= dy 0))
          (graph.set-pan record (+ m.pan-x dx) (+ m.pan-y dy)))))))

(fn build [f plan spec]
  "Legt den Knoten von create im Plan an, verbindet und prüft ihn. Liefert die Kennung und nil oder den Grund der ersten
  Ablehnung. Die Übersetzung des Ausgangszustands läuft einmal, die des fertigen Stands einmal."
  (let [s (h.state f)
        document plan.doc.data
        ;; Eine Gruppe übernimmt keinen Graphen: Dort gilt der Stand vor dem Befehl, auch vor den festgeschriebenen
        ;; Lagen (ihre Zeile kann schon über die Lesegrenze führen).
        start (if (= document.format :nodegroup) plan.entry.doc.data document)
        before (when (not spec.unchecked) (pick-values 1 (error-keys f start plan)))
        id (mg.new-id document (or spec.base spec.kind))
        _ (set plan.selects id)
        [ax ay] spec.at
        commands [{:do :add-node : id :kind spec.kind}]]
    (each [_ [field value] (ipairs (or spec.fields []))]
      (table.insert commands {:do :set-field :line (.. "node " id) : field : value}))
    (table.insert commands {:do :set-field :line "layout" :field id :value [(math.floor ax) (math.floor ay)]})
    (when before
      (set plan.check (fn [data] (new-error f plan before data))))
    (var failure (compiler.try-all plan commands))
    ;; Die Größe kennt erst die Fläche: messen, dann die endgültige Lage im selben Schritt.
    (when (not failure)
      (let [model s.surface.model
            node (h.measure-added s document id (base-lib.group-reader f))
            surface (. model.by-id h.SURFACE)
            left (and surface (pick-values 1 (h.spot-of document surface)))]
        (when (and node (not= spec.anchor :corner))
          (let [y (if spec.row-y (- spec.row-y (/ graph-model.TITLE 2)) (- ay (/ node.h 2)))
                (x y) (case spec.anchor
                        :left (values ax y)
                        :right (values (- ax node.w) y)
                        :beside (let [x (- (or left ax) node.w IMAGE-GAP)
                                      ;; Wie der Knopf „Hinzufügen“: bevorzugt ganz sichtbar und links der
                                      ;; Oberfläche, sonst ganz sichtbar, sonst irgendwo.
                                      (vx vy vw vh) (engine.element-rect s.surface.view)
                                      (x0 y0) (graph.world-at s.surface vx vy)
                                      (x1 y1) (graph.world-at s.surface (+ vx vw -1) (+ vy vh -1))
                                      seen (and x0 x1 [x0 y0 (- x1 x0) (- y1 y0)])]
                                  (h.free-spot (h.boxes-of document model) x y node.w node.h left seen))
                        _ (values ax y))]
            (set failure (compiler.try-all plan [{:do :set-field :line "layout" :field id
                                                  :value [(math.floor (+ x 0.5)) (math.floor (+ y 0.5))]}]))))))
    ;; Kabel: der erste Versuch, den die Prüfung annimmt (Domäne, Shading-Modell, Mischart, Übersetzer).
    (var out nil)
    (when (and (not failure) spec.wires)
      (var first-reason nil)
      (var chosen nil)
      (each [_ try (ipairs (spec.wires id)) &until chosen]
        (let [(ok result) (h.connect-check f try.data plan)]
          (if ok (do (set chosen try) (set out result))
              (when (not first-reason) (set first-reason (tostring (or result "")))))))
      (if chosen
          (set failure (compiler.try-all plan [chosen.command]))
          (set failure (or first-reason (t :app.material.wire_none)))))
    (when (and (not failure) before)
      ;; Mit Kabel hat dessen Prüfung genau diesen Stand schon übersetzt.
      (set failure (if out (compiler.new-error before out) (new-error f plan before document))))
    (values id failure)))

(fn create [f spec]
  "Legt einen Knoten an und verbindet ihn, als eine Gruppe. spec: :kind, :base (Wort des Namens), :fields ([Feld Wert]),
  :at [wx wy] und :anchor (:corner Kopf links oben, :left linker Rand, :right rechter Rand, :beside links neben der
  Oberfläche auf Höhe von :row-y, ausweichend), :wires (fn [id] → Liste von Versuchen {:data :command}), :label.
  Der erste Versuch, dessen Prüfung (connect-check) gelingt, wird ausgeführt; ohne Versuche entsteht nur der Knoten.
  Danach: kein neuer Fehler der Übersetzung; :unchecked lässt diese Prüfung aus (freier Zug einer Knotengruppe: Eine mit
  Bildeingang meldet bis zum Kabel immer „Bild fehlt“). Alles läuft an einer Kopie; das Dokument bekommt nur die fertige
  Folge. Liefert die Kennung oder nil (Grund gemeldet)."
  (let [s (h.state f)
        entry (h.active-entry f)]
    (when (and entry s.surface (. catalog.by-kind spec.kind))
      (let [plan (compiler.plan entry)
            ;; Erst Graph des Elternmaterials und gerechnete Lagen; Name und Fehlerstand danach, sonst träfe der Name
            ;; einen übernommenen Knoten und dessen Fehler gälten als neu.
            structure (h.plan-structure f plan)
            (id failure) (if structure (values nil structure) (build f plan spec))
            reason (or failure (h.carry-out f plan (or spec.label (t :app.material.add))))]
        (if reason
            (do (h.message (t :app.material.create_rejected {:cause reason}))
                nil)
            (do (set s.selected id)
                (graph.select s.surface id)
                (reveal s.surface id)
                (inspector-ui.update-inspector f)
                id))))))

;;; Kabel ins Leere

(fn source-node [f id]
  "Der Knoten der Datei (nil für Oberfläche, Ausgang und den Knoten „Karten“)."
  (let [entry (h.active-entry f)
        node (and entry (. (mg.read-graph (if (= entry.doc.format :nodegroup) entry.doc.data (. (h.state f) :effective))) :by-id id))]
    (and node node.spec node)))

(fn source-kind [f id] (?. (source-node f id) :kind))

(fn wanted-kinds [f wire]
  "Was das Menü zeigt, als Prüfung je Art (statisch nach dem Katalog), oder nil und ein Grund, wenn nichts passt.
  wire: {:from {:node :port}} vom Ausgang oder {:to {:node :port}} vom freien Eingang."
  (if wire.from
      (let [kind (source-kind f wire.from.node)
            spec (and kind (. catalog.by-kind kind))]
        ;; Aus „Karten“ wie aus jedem live-Knoten: jede Art mit Eingang außer dem Eckpunkt-Ausgang.
        (if (h.maps-node? wire.from.node) (fn [other] (and (> (length other.inputs) 0) (not= other.class :vertex)))
            (not spec) (values nil nil)
            ;; Eine Normale (bump) geht nur an den Eingang Normale der Oberfläche, ein Eckpunkt-Ausgang (wind) nur an
            ;; Versatz: kein Menü, nur die Meldung.
            spec.normal (values nil (t :app.material.wire_normal_only))
            ;; Im Katalog geht eine Textur nur in den Eingang Textur eines Bildknotens.
            (= kind "texture") (fn [other] (= other.kind "sample"))
            (= spec.class :vertex) (values nil (t :app.material.wire_vertex_only))
            (fn [other] (and (> (length other.inputs) 0) (not= other.class :vertex)))))
      (let [node wire.to.node
            port wire.to.port]
        (if (= node h.OUTPUT) (values nil nil)
            (= port "surface.offset") (fn [other] (= other.class :vertex))
            ;; Am freien Eingang Textur eines Bildknotens nur der Knoten Textur, sonst nirgends (außer an einem
            ;; Gruppenaufruf, dessen Bildeingänge die Fläche nicht nach Art unterscheidet).
            (and (= port "image") (= (source-kind f node) "sample")) (fn [other] (= other.kind "texture"))
            (fn [other]
              (and (not= other.class :vertex)
                   (or (not= other.kind "texture") (= (source-kind f node) "nodegroup"))
                   (or (= port "surface.normal") (not other.normal))
                   (not (and (. NUMBER-TARGETS port) other.color))))))))

(fn group-ports [f wire]
  "Die Anschlussnamen einer Gruppe in Zeilenfolge, statisch nach Seite und Bildanschluss gefiltert."
  (if wire.from
      (let [texture? (= (source-kind f wire.from.node) "texture")]
        (fn [item]
          (icollect [_ input (ipairs item.inputs)]
            (when (= texture? (= input.type "image")) input.id))))
      (let [end wire.to
            node (source-node f end.node)
            call (when (= (?. node :kind) "nodegroup") (h.call-of node))
            image? (or (and (= (?. node :kind) "sample") (= end.port "image"))
                       (accumulate [found false _ input (ipairs (or (?. call :inputs) [])) &until found]
                         (and (= input.id end.port) (= input.type "image"))))]
        (when (and (not image?) (not= end.port "surface.offset"))
          (fn [item] item.outputs)))))

(fn menu-items [accept ports]
  "Die gefilterte Suche des Hinzufügen-Menüs; Abschnitte ohne Treffer fallen weg."
  (let [items []
        groups (if ports (h.insert-groups (fn [item] (> (length (ports item)) 0))) (h.catalog-groups))]
    (each [_ group (ipairs groups)]
      (let [kinds (icollect [_ item (ipairs group.kinds)]
                    (let [spec (. catalog.by-kind item.kind)]
                      (when (or (not spec) (accept spec)) item)))]
        (when (> (length kinds) 0)
          (table.insert items {:id (.. "group." group.id) :label group.label :header true})
          (each [_ item (ipairs kinds)]
            (table.insert items {:id item.kind :label item.label :keywords item.keywords})))))
    items))

(fn open-wire-menu [f wire]
  "Rückruf der Fläche für ein Kabel ins Leere (vom Ausgang :from, vom freien Eingang :to)."
  (let [s (h.state f)
        (accept reason) (wanted-kinds f wire)]
    (set s.wire-pending nil)
    (if (not accept)
        (when reason (h.message reason))
        (do
          (set s.add-menu nil)
          (set s.wire-pending wire)
          (set s.add-search (search-menu.open {:rect [wire.x wire.y 0 0] :area [f.width f.height]
                                               :items (menu-items accept (and (engine.workspace-directory) (group-ports f wire)))
                                               :placeholder (t :w.search_menu.placeholder)
                                               :font (. f.fonts :body) :size (metrics.get :font-body)
                                               :on-action "material-wire-node"}))))
    true))

(fn wire-tries [wire kind s ports]
  "Kabelversuche in Anschlussfolge. Beim neuen Aufruf ist der erste Ausgang noch nicht auf der Fläche."
  (fn [id]
    (icollect [_ socket (ipairs (or ports (if wire.from (. catalog.by-kind kind :inputs) (catalog.outputs-of kind))))]
      (let [port (if ports socket socket.id)
            first (and ports (. ports 1))]
        ;; Der neu angelegte Dreiplanar-Knoten hat noch keine zweite Karte.
        (if (and wire.from (= kind "triplanar") (= port "factor")) nil
            wire.from
            {:data {:from wire.from :to {:node id : port}}
             :command {:do :connect :from wire.from.node :from-port (h.source-port wire.from.node wire.from.port s)
                       :to (.. id "." port)}}
            {:data {:from {:node id : port :first-port first} :to wire.to}
             :command {:do :connect :from id :from-port (h.source-port id port s first) :to (h.target-of wire.to)}})))))

(fn choose [f kind]
  "Wahl im gefilterten Menü: Knoten anlegen und mit dem ersten passenden Anschluss verbinden (ein Schritt)."
  (let [s (h.state f)
        wire s.wire-pending]
    (set s.wire-pending nil)
    (set s.add-search nil)
    (when wire
      (h.insert-kind f kind
        (fn [f kind]
          (let [path (h.call-target kind)
                (problem document) (when path (nodegroups.call-problem f (h.active-entry f) path))
                ports (when document (let [filter (group-ports f wire)]
                                       (if filter (filter (nodegroups.interface document path)) [])))
                kind (if path "nodegroup" kind)]
            (if problem (do (h.message (t :app.material.create_rejected {:cause problem})) nil)
                (. catalog.by-kind kind)
                (create f {: kind :fields (when path [["path" path]]) :at [wire.world-x wire.world-y]
                           :anchor (if wire.from :left :right) :wires (wire-tries wire kind s ports)
                           :label (t :app.material.wire)}))))))))

;;; Bild aus dem Projekt-Dock

(fn row-target [s x y]
  "Der Eingang der Oberfläche unter dem Ort (Kennung wie surface.base), sonst nil."
  (let [hit (graph.hit-at s.surface x y)]
    (and hit (= hit.id h.SURFACE) hit.input)))

(fn over-surface? [f x y]
  "Ob der Ort auf der Fläche des vorderen Materials liegt: in der Ansicht unter der Leiste und als oberstes Element in
  der Wurzel des Materials (kein Menü, kein Fenster darüber, nicht der Inspektor)."
  (let [s (h.state f)]
    (and s.surface s.root (engine.element? s.root) (not (h.resting? f))
         (graph.world-at s.surface x y) (editor-drop.on-root? s.root x y) true)))

(fn image? [path] (= (editor-model.kind-of path) :image))

(fn drop-file [f path x y]
  "Ein Zug aus dem Dock endet bei x y auf der Fläche."
  (let [s (h.state f)
        kind (editor-model.kind-of path)
        info (engine.file-info path)]
    (if (and info (= info.kind :directory))
        (h.message (t :w.editor.drop_folder {:file (base-name path)}))
        (= kind :material)
        (h.message (t :app.material.drop_material {:file (base-name path)}))
        (= kind :nodegroup)
        ;; Auf freier Fläche ein Aufruf, Kopf am Zeiger wie beim Bild; abgewiesen wird nur der Kreis.
        (let [problem (if (row-target s x y) (t :app.material.drop_row {:file (base-name path)})
                          (nodegroups.call-problem f (h.active-entry f) path))
              (wx wy) (graph.world-at s.surface x y)]
          (if problem (h.message problem)
              wx (create f {:kind "nodegroup" :fields [["path" path]] :at [wx wy] :anchor :corner :unchecked true
                            :label (t :app.material.add)})))
        (not= kind :image)
        (h.message (t :app.material.drop_not_image {:file (base-name path)}))
        (let [target (row-target s x y)
              space (and target (. IMAGE-TARGETS target))]
          (if (and target (not space))
              (h.message (if (. MAP-TARGETS target) (t :app.material.drop_use_maps)
                             (t :app.material.drop_row {:file (base-name path)})))
              target
              (let [model s.surface.model
                    surface (. model.by-id h.SURFACE)
                    port (graph-model.port-of surface :in target)
                    row-y (+ surface.y surface.row-top (* (- port.index 1) graph-model.ROW) (/ graph-model.ROW 2))]
                (create f {:kind "sample" :base "image" :fields [["path" path] ["space" space]]
                           :at [surface.x row-y] :anchor :beside :row-y row-y :label (t :app.material.drop_image)
                           :wires (fn [id]
                                    ;; Ein belegter Eingang verliert sein altes Kabel (connect ersetzt die Zeile wie
                                    ;; :replaces); der alte Knoten bleibt stehen.
                                    [{:data {:from {:node id :port "out"} :to {:node h.SURFACE :port target}}
                                      :command {:do :connect :from id :to target}}])}))
              (let [(wx wy) (graph.world-at s.surface x y)]
                (when wx
                  (create f {:kind "sample" :base "image" :fields [["path" path]] :at [wx wy] :anchor :corner
                             :label (t :app.material.drop_image)}))))))))

(fn step [f]
  "Je Schritt, solange ein Material vorn ist: Hervorhebung der Zeile unter einem Zug aus dem Projekt-Dock, Ablegen am
  gemerkten Ort des Loslassens (`tiles.finished-drag`, gleich ob dieser Schritt vor oder nach der Kachelansicht lief)."
  (let [s (h.state f)
        payload (tiles.dragged-payload)
        path (and payload payload.path)]
    (when (and s.surface s.root (engine.element? s.root))
      (if path
          (let [(px py) (pointer-units.pointer-in-units)
                target (and (image? path) (over-surface? f px py) (row-target s px py))]
            (set s.file-drag {: payload})
            (graph.set-input-mark s.surface (and target (. IMAGE-TARGETS target) h.SURFACE) target))
          s.file-drag
          (let [drag s.file-drag
                finished (tiles.finished-drag)]
            (set s.file-drag nil)
            (graph.set-input-mark s.surface nil nil)
            (when (and finished (= finished.payload drag.payload) (not finished.cancelled)
                       (= (or finished.window 0) 0)
                       (over-surface? f finished.x finished.y))
              (drop-file f drag.payload.path finished.x finished.y)))))
    true))

{: install : error-keys : open-wire-menu : choose : step : drop-file : wanted-kinds : menu-items}
