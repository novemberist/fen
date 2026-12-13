;; Baum über der gemeinsamen Zeilenansicht. Knoten sind eine flache Vorordnung mit Tiefe; der Filter
;; (`tree_filter`, hierarchisch) zeigt Treffer samt Vorfahren und allen Kindern eines Treffers. Auf- und Zuklappen,
;; Marken, Symbole, Tastatur (links/rechts), Doppelklick und Ziehen; veränderte Daten meldet der Baum über benannte
;; Rückrufe, er ordnet sie nicht selbst um.
;;
;;   (local tree (require :ui_widgets_data_tree))
;;   (tree.add-root :haupt root routes)
;;   (local baum (tree.create {:parent root :rect [20 20 320 300]
;;                             :nodes [{:id "a" :label "Szene" :depth 0 :expanded true}
;;                                     {:id "a1" :label "Hof" :depth 1}]
;;                             :on-select "gewaehlt" :on-activate "geoeffnet"
;;                             :on-expand "aufgeklappt" :on-move "verschoben"}))
;;   (tree.set-filter baum "hof")   (tree.expand baum 1 true)
;;
;; Rückrufe: (callback baum knotenindex knoten mods), Doppelklick (… knotenindex knoten),
;; Aufklappen (… knotenindex aufgeklappt), Marke (… knotenindex markiert), Ziehen (… von nach) mit Knotenindizes.
;; Der Knotenindex zählt die Knoten in der Reihenfolge von :nodes (ab 1); die sichtbaren Zeilen ordnet der Filter neu.
(local engine (require :engine))
(local tree-filter (require :tree_filter))
(local data-view (require :ui_widgets_data_view))
(local data (require :ui_widgets_data))

(fn store []
  (when (not engine.state.ui-widgets-data-tree)
    (set engine.state.ui-widgets-data-tree {:records [] :counter 0}))
  engine.state.ui-widgets-data-tree)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "baum-" state.counter)))

(fn user-call [record name a b c d]
  (when name
    (if (= (type name) :function)
        (name record a b c d)
        (let [callback (and record.callbacks (. record.callbacks name))]
          (when callback (callback record a b c d))))))

(fn node-label [node index]
  (or (and node node.label) (and node node.id) (tostring index)))

(fn node-id [node index]
  (tostring (or (and node node.id) index)))

(fn entry-of [before after node index]
  "Filterknoten eines Knotens: aus before (Speicher des Baums), wenn Kennung, Beschriftung, Tiefe, Aufklappung und
  Freigabe gleich sind und der Nutzer ihn seither nicht umgeklappt hat, sonst neu. Trägt ihn in after ein."
  (let [id (node-id node index)
        label (node-label node index)
        depth (or node.depth 0)
        expanded (= node.expanded true)
        enabled (not= node.enabled false)
        keywords node.keywords
        known (. before node)
        entry (if (and known (= known.id id) (= known.label label) (= known.depth depth)
                       (= known.expanded expanded) (= known.enabled enabled) (= known.keywords keywords)
                       ;; Hat der Nutzer den Knoten seither auf- oder zugeklappt, gilt die Angabe.
                       (= (. known.entry :expanded) expanded))
                  known.entry
                  (tree-filter.tree-node id label depth expanded enabled keywords))]
    (tset after node (if (and known (= known.entry entry)) known
                         {:entry entry : id : label : depth : expanded : enabled : keywords}))
    entry))

(fn build-model [nodes record]
  "Filterbaum aus den Knotenangaben; Auswahl ab 1, hierarchischer Filter. Mit record: Ein Filterknoten wird für eine
  unveränderte Knotentabelle wiederverwendet (gleiche Kennung, Beschriftung, Tiefe, Aufklappung, Freigabe). Das Anlegen
  eines Filterknotens (Struct) kostete rund 14 µs; der Baum der laufenden Welt stellt bei 10.000
  Entities je neuer Fassung alle Knoten neu auf und gibt dieselben Tabellen weiter. Der Speicher hängt am Baum, nicht
  an der Knotentabelle, damit sich zwei Bäume keinen Filterknoten teilen."
  (let [entries []
        before (or (and record record.tree-nodes) {})
        after {}]
    (each [index node (ipairs (or nodes []))]
      (table.insert entries (entry-of before after node index)))
    (when record (set record.tree-nodes after))
    (tree-filter.tree-model entries 1 true)))

(fn current-node [record]
  "Knotenindex der Hauptzeile der Ansicht oder 0."
  (let [position (data.selected record.view)]
    (or (. record.present position) 0)))

(fn fill-row [row node source model index marks]
  (set row.label node.label)
  (set row.depth node.depth)
  (set row.enabled node.enabled)
  (set row.branch (tree-filter.tree-branch? model index))
  (set row.expanded (tree-filter.tree-expanded? model index))
  (set row.marked (= (. marks index) true))
  (set row.symbol (and source source.symbol))
  (set row.symbol-role (and source source.symbol-role))
  (set row.color (and source source.color))
  (set row.folder (and source source.folder))
  (set row.toggles (and source source.toggles))
  (set row.dim (and source source.dim))
  (set row.hit (and source source.hit))
  row)

(fn reused-presentation [record]
  "Mit :reuse-rows: wie presentation, aber Zeilenliste, Folge und je Filterknoten die Zeilentabelle
  bleiben; so legt ein Nachführen bei 10.000 Knoten keine 10.000 Tabellen an."
  (let [rows (or record.row-buffer [])
        present record.present
        cache (or record.row-cache (setmetatable {} {:__mode :k}))
        model record.model]
    (set record.row-buffer rows)
    (set record.row-cache cache)
    (var count 0)
    (each [_ index (ipairs model.visible)]
      (let [node (. model.nodes index)
            row (or (. cache node) (let [fresh {}] (tset cache node fresh) fresh))]
        (set count (+ count 1))
        (tset present count index)
        (tset rows count (fill-row row node (. record.nodes index) model index record.marks))))
    (for [i (length rows) (+ count 1) -1] (tset rows i nil))
    (for [i (length present) (+ count 1) -1] (tset present i nil))
    (data.set-rows record.view rows)
    count))

(fn presentation [record]
  "Baut die sichtbaren Zeilen aus dem Filterbaum; die Auswahl setzt der Aufrufer neu."
  (if record.reuse-rows
      (reused-presentation record)
      (let [rows []
            present []
            model record.model]
        (each [_ index (ipairs model.visible)]
          (let [node (. model.nodes index)
                source (. record.nodes index)]
            (table.insert present index)
            (table.insert rows {:label node.label :depth node.depth :enabled node.enabled
                                :branch (tree-filter.tree-branch? model index)
                                :expanded (tree-filter.tree-expanded? model index)
                                :marked (= (. record.marks index) true)
                                :symbol (and source source.symbol)
                                :symbol-role (and source source.symbol-role)
                                :color (and source source.color)
                                :folder (and source source.folder)
                                :toggles (and source source.toggles)
                                :dim (and source source.dim)
                                ;; Lage des Treffers im Text (nur mit :hit-role der Ansicht).
                                :hit (and source source.hit)})))
        (set record.present present)
        (data.set-rows record.view rows)
        (length rows))))

(fn present-position [record node-index]
  (var found 0)
  (each [position index (ipairs record.present) &until (> found 0)]
    (when (= index node-index) (set found position)))
  found)

(fn select-node [record node-index]
  (let [position (present-position record node-index)]
    (data-view.select-quietly record.view position)
    (when (> position 0) (data.scroll-to record.view position))
    position))

(fn rebuild [record]
  "Zeilen neu aufstellen und die vorher gewählte Zeile wiederfinden."
  (let [node (current-node record)]
    (presentation record)
    (when (> node 0) (select-node record node))
    record))

(fn set-filter [record query]
  "Filter anwenden (Groß-/Kleinschreibung gleich, Teiltext; Treffer mit Vorfahren und Kindern). Liefert die Zahl
  der sichtbaren Zeilen."
  (let [query (or query "")
        changed (tree-filter.tree-filter record.model query)]
    (set record.query query)
    (when changed (rebuild record))
    (length record.present)))

(fn expand [record node-index expanded]
  "Klappt einen Knoten auf oder zu. Liefert, ob es ein Zweig war."
  (let [node (. record.model.nodes (or node-index 0))]
    (if (and node (tree-filter.tree-branch? record.model node-index))
        (do (tree-filter.tree-expand record.model node-index expanded)
            (rebuild record)
            (user-call record record.on-expand node-index (= expanded true))
            true)
        false)))

(fn toggle [record node-index]
  (let [node (. record.model.nodes (or node-index 0))]
    (when (and node (tree-filter.tree-branch? record.model node-index))
      (expand record node-index (not (tree-filter.tree-expanded? record.model node-index))))))

(fn set-marked [record node-index marked]
  "Setzt die Marke eines Knotens (Stern in der Zeile)."
  (tset record.marks node-index (= marked true))
  (rebuild record)
  (user-call record record.on-mark node-index (= marked true))
  record)

(fn parent-index [record node-index]
  (let [model record.model
        depth (or (. model.nodes node-index :depth) 0)]
    (var parent (- node-index 1))
    (while (and (> parent 0) (>= (or (. model.nodes parent :depth) 0) depth))
      (set parent (- parent 1)))
    parent))

(fn move-left [record view mods _callbacks]
  (set record.callbacks view.callbacks)
  (let [node (current-node record)]
    (when (> node 0)
      (if (and (tree-filter.tree-branch? record.model node)
               (tree-filter.tree-expanded? record.model node))
          (expand record node false)
          (let [parent (parent-index record node)]
            (when (> parent 0)
              (select-node record parent)
              (user-call record record.on-select parent (. record.nodes parent) mods)))))))

(fn move-right [record view mods callbacks]
  (set record.callbacks view.callbacks)
  (let [node (current-node record)
        model record.model]
    (when (> node 0)
      (let [first-child (+ node 1)]
        (if (and (tree-filter.tree-branch? model node)
                 (not (tree-filter.tree-expanded? model node)))
            (expand record node true)
            (when (and (. model.nodes first-child)
                       (> (. model.nodes first-child :depth) (. model.nodes node :depth)))
              (select-node record first-child)
              (user-call record record.on-select first-child (. record.nodes first-child) mods)))))))

(fn on-select [record view row mods source]
  (set record.callbacks view.callbacks)
  (let [node-index (or (. record.present row) 0)
        node (. record.nodes node-index)]
    (when (> node-index 0)
      ;; Quelle der Wahl (:pointer, :pointer-right, :key, :program) als fünftes Argument.
      (user-call record record.on-select node-index node mods source))))

(fn on-activate [record view row _extra]
  (set record.callbacks view.callbacks)
  (let [node-index (or (. record.present row) 0)
        node (. record.nodes node-index)]
    (when (> node-index 0)
      (if (= record.activate-expands false)
          (user-call record record.on-activate node-index node)
          (and (tree-filter.tree-branch? record.model node-index)
               (not (tree-filter.tree-expanded? record.model node-index)))
          (expand record node-index true)
          (if (and (tree-filter.tree-branch? record.model node-index)
                   (tree-filter.tree-expanded? record.model node-index))
              (expand record node-index false)
              (user-call record record.on-activate node-index node))))))

(fn on-part [record view row part _callbacks]
  (set record.callbacks view.callbacks)
  (let [node-index (or (. record.present row) 0)]
    (when (> node-index 0)
      (if (= part :twisty)
          (toggle record node-index)
          (= part :mark)
          (set-marked record node-index (not (= (. record.marks node-index) true)))
          nil))))

(fn on-drop [record view from to _extra]
  (set record.callbacks view.callbacks)
  (let [from-node (or (. record.present from) 0)
        to-node (or (. record.present to) 0)]
    (when (and (> from-node 0) (> to-node 0) (not= from-node to-node))
      ;; Mit :drop-zones die Zone (:before, :after, :into) als drittes Argument.
      (user-call record record.on-move from-node to-node view.drop-zone))))

(fn on-drag-end [record view row _extra]
  (set record.callbacks view.callbacks)
  (let [node-index (or (. record.present row) 0)]
    (when (> node-index 0) (user-call record record.on-drag node-index (. record.nodes node-index)))))

(fn create [options]
  "Baut einen Baum. options: :parent :rect :nodes :row-height :font :size :selection :selected
  :filter (Anfangs-Suchtext) :mark (Vorgabe an) :icon (Vorgabe an) :drag (Vorgabe an), :toggles :dims
  (Umschalter und blasse Zeilen, `ui_widgets_data_view`) und :activate-expands (false: der Doppelklick klappt
  nicht, sondern meldet immer :on-activate) und die Rückrufe :on-select :on-activate :on-context :on-expand
  :on-move :on-drag :on-mark :on-toggle (… knotenindex knoten nummer). :drop-zones meldet an :on-move als drittes
  Argument die Zone der Zielzeile (:before, :after, :into). :hit-role hebt in Knoten mit :hit [von bis] den Treffer
  im Text hervor (ui_widgets_data_view). :reuse-rows hält
  Zeilentabellen je Filterknoten (für splice und commit bei sehr vielen Knoten)."
  (let [opts (or options {})
        record {:prefix (next-prefix) :nodes (or opts.nodes []) :model nil :present [] :marks {}
                :query "" :view nil :callbacks nil
                :on-select opts.on-select :on-activate opts.on-activate :on-context opts.on-context
                :on-expand opts.on-expand :on-move opts.on-move :on-drag opts.on-drag :on-mark opts.on-mark
                :on-toggle opts.on-toggle :activate-expands opts.activate-expands :reuse-rows opts.reuse-rows}]
    (each [index node (ipairs record.nodes)]
      (when (= node.marked true) (tset record.marks index true)))
    (set record.model (build-model record.nodes record))
    (let [view (data-view.create {:kind :baum :parent opts.parent :rect opts.rect
                                  :row-height opts.row-height :font opts.font :size opts.size
                                  :bar-width opts.bar-width :selection (or opts.selection :single)
                                  :selected (or opts.selected 0)
                                  :indent true :twisty true :twisty-symbol opts.twisty-symbol :icon (not= opts.icon false)
                                  :twisty-collapse opts.twisty-collapse
                                  :mark (not= opts.mark false) :drag (not= opts.drag false)
                                  :drop true :drop-zones opts.drop-zones :alt-updown opts.alt-updown :columns [{:grow 1}]
                                  :toggles opts.toggles :dims opts.dims :hit-role opts.hit-role
                                  :layout-epoch opts.layout-epoch})]
      (set record.view view)
      (set view.on-select (fn [v row mods source] (on-select record v row mods source)))
      (set view.on-activate (fn [v row extra] (on-activate record v row extra)))
      (set view.on-part (fn [v row part callbacks] (on-part record v row part callbacks)))
      (set view.on-context
           (fn [v row extra]
             (set record.callbacks v.callbacks)
             (let [node-index (or (. record.present row) 0)]
               (when (> node-index 0)
                 (user-call record record.on-context node-index (. record.nodes node-index) extra)))))
      (set view.on-toggle
           (fn [v row toggle]
             (set record.callbacks v.callbacks)
             (let [node-index (or (. record.present row) 0)]
               (when (> node-index 0)
                 (user-call record record.on-toggle node-index (. record.nodes node-index) toggle)))))
      (set view.on-drop (fn [v from to extra] (on-drop record v from to extra)))
      (set view.on-drag-end (fn [v row extra] (on-drag-end record v row extra)))
      (set view.on-left (fn [v mods callbacks] (move-left record v mods callbacks)))
      (set view.on-right (fn [v mods callbacks] (move-right record v mods callbacks)))
      (presentation record)
      (when opts.filter (set-filter record opts.filter))
      (when (> (or opts.selected 0) 0) (select-node record opts.selected)))
    ;; Bäume, deren Ansicht der Aufrufer samt Teilbaum entfernt hat (Neubau des Szenenbaums), fallen aus der Liste,
    ;; bevor der neue dazukommt; sonst wüchse sie mit jedem Neubau.
    (let [records (. (store) :records)]
      (for [index (length records) 1 -1]
        (let [other (. records index)
              root (and other.view other.view.root)]
          (when (not (and root (engine.element? root))) (table.remove records index))))
      (table.insert records record))
    record))

(fn set-nodes [record nodes]
  "Neue Knoten (gleiche Kennungen behalten ihre Marke und Auswahl, soweit es sie noch gibt)."
  (let [node (current-node record)]
    (set record.nodes (or nodes []))
    (set record.model (build-model record.nodes record))
    (presentation record)
    (when (> node 0) (select-node record node)))
  record)

(fn splice [record index remove-count inserted]
  "Nimmt ab dem Knotenindex index remove-count Knoten heraus und setzt die Knoten inserted (Liste,
  Tiefe und Aufklappung wie bei :nodes) dort ein, ohne den Baum neu aufzustellen; die übrigen Knoten behalten ihren
  Filterknoten. Marken rücken mit. Sichtbar wird es erst mit commit (mehrere splice, ein commit)."
  (let [nodes record.nodes
        model record.model
        cache (or record.tree-nodes {})
        added (length (or inserted []))]
    (set record.tree-nodes cache)
    (for [_ 1 remove-count]
      (let [node (table.remove nodes index)
            entry (table.remove model.nodes index)]
        (when node (tset cache node nil))
        (when entry (tset model.collapsed entry nil))))
    (each [k node (ipairs (or inserted []))]
      (let [at (+ index k -1)]
        (table.insert nodes at node)
        (table.insert model.nodes at (entry-of cache cache node at))))
    (when (next record.marks)
      (let [moved {}]
        (each [at marked (pairs record.marks)]
          (if (< at index) (tset moved at marked)
              (>= at (+ index remove-count)) (tset moved (+ at (- added remove-count)) marked)))
        (set record.marks moved))))
  record)

(fn renew [record index]
  "Der Knoten index hat eine neue Beschriftung, Tiefe oder Aufklappung (oder ein neues Symbol);
  sein Filterknoten folgt. Sichtbar mit commit."
  (let [node (. record.nodes index)
        cache (or record.tree-nodes {})]
    (set record.tree-nodes cache)
    (when node
      (let [model record.model
            old (. model.nodes index)
            entry (entry-of cache cache node index)]
        ;; Zugeklappt während einer Suche (nur für die Suche, am Filterknoten) bleibt es auch mit neuem Filterknoten.
        (when (and old (not= old entry) (not= nil (. model.collapsed old)))
          (tset model.collapsed entry (. model.collapsed old))
          (tset model.collapsed old nil))
        (tset model.nodes index entry))))
  record)

(fn commit [record]
  "Nach splice und renew die sichtbaren Zeilen neu aufstellen (Filter und Aufklappung gelten);
  die Wahl setzt der Aufrufer (ohne Rollen: ui_widgets_data_view.select-quietly). Liefert die Zahl der Zeilen."
  (tree-filter.tree-rebuild record.model)
  (presentation record))

(fn node-of [record node-index]
  (. record.nodes (or node-index 0)))

(fn edit-label [record node-index options]
  "Bearbeitet die Beschriftung des Knotens node-index direkt in der Zeile (ui_widgets_data_edit). Ist der
  Knoten durch den Filter verborgen, geschieht nichts (nil)."
  (let [position (present-position record node-index)]
    (when (> position 0)
      ((. (require :ui_widgets_data_edit) :begin) record.view position options))))

(fn editing? [record]
  (not= nil record.view.edit))

(fn remove [record]
  (data-view.remove record.view)
  (let [records (. (store) :records)]
    (for [index (length records) 1 -1]
      (when (= (. records index) record) (table.remove records index))))
  record)

(fn add-root [name root routes]
  (data-view.add-root name root routes))

{:add-root add-root :create create :set-filter set-filter :expand expand :toggle toggle
 :set-nodes set-nodes :set-marked set-marked :node-of node-of :remove remove
 :selected current-node :presentation presentation :select-node select-node :store store
 :edit-label edit-label :editing? editing? :splice splice :renew renew :commit commit}
