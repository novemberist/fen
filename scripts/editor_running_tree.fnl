;; Die laufende Welt im Szenenbaum. Solange ein Spiel läuft (eigenes Fenster oder im
;; Editor), trägt der Kopf des linken Bereichs den Umschalter „Szene | Laufend“ (Godot: „Lokal | Remote“ im Szenen-Dock,
;; Unity: Hierarchy im Play Mode, Unreal: Outliner im PIE). „Laufend“ zeigt die Entities des Spiels als Baum (Name,
;; Eltern, Komponenten) und die gewählte im Inspektor, nur lesend. Die Daten kommen über den Befehlskanal des Kindes
;; (Kurzform tree, scripts/running_tree.fnl), einmal je Sekunde; hält das Spiel, antwortet es mit demselben Stand und
;; der Baum steht. Nach einer Änderung schickt das Kind nur die geänderten Zeilen, und der Baum setzt Knoten ein, nimmt
;; sie heraus oder ändert ihre Beschriftung, statt neu aufzustellen. Die Wahl hängt an der Kennung der Entity, nicht am Platz. Endet das Spiel, fällt der Umschalter weg
;; und der Bereich zeigt wieder die Szene. Ohne laufendes Spiel entsteht nichts: jedes Bild bleibt, wie es war.
;;
;;   (local running (require :editor_running_tree))
;;   (running.step f)                ; je Schritt nach den Schritten der Bereiche
;;   (running.set-view f :running)   ; :scene oder :running (auch über die Knöpfe)
;;   (running.restrict f ctx)        ; Befehlskontext: in „Laufend“ wirken Szenen- und Bearbeiten-Befehle nicht
;;   (running.forget-ui f)           ; nach rebuild-ui: Elemente sind fort, die Ansicht baut sich neu
;;
;; Vertrag: `docs/intern/editor-spielen.md`. Rückrufe: running-view, running-select, running-expand, running-filter.
(local engine (require :engine))
(local {: t} (require :lang))
(local lang (require :lang))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local tree (require :ui_widgets_data_tree))
(local data-view (require :ui_widgets_data_view))
(local scrollbar (require :ui_widgets_scrollbar))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local areas (require :editor_areas))
(local side (require :editor_side))
(local client (require :channel_client))
(local model (require :ui_widgets_editor_model))
(local scene-edit (require :scene_edit))

;; Takt der Abfrage und Zeitgrenze einer Antwort (Wanduhr in ms; im Gleichschritt laufen Schritte schneller als 60 je
;; Sekunde). Felder der Modultabelle, damit eine Prüfung sie kürzen kann. cover-steps: so oft sieht der Schritt im
;; Inspektorbereich nach fremden Inhalten (Material, Pinsel …), außer nach einem Wechsel der Revision sofort.
(local limits {:interval-ms 1000 :answer-ms 20000 :cover-steps 10
               ;; Mehr geänderte Einträge in einer Antwort baut der Baum ganz neu auf (je eingesetztem Knoten sucht er
               ;; seine Stelle in der Liste; bei vielen ist der Neubau billiger).
               :splice-limit 64})

(fn now-ms [] (/ (engine.monotonic-ns) 1e6))

(fn store [f]
  (or f.running
      (let [fresh {:view :scene :ui nil :toggles nil :version nil :items {} :node-of {} :orphans {} :selected nil
                   :detail nil
                   :request nil :next-at 0 :collapsed {} :step nil :hidden {} :count 0 :problem nil
                   :filter ""}]
        (set f.running fresh)
        fresh)))

(fn running? [f]
  "Läuft ein Spiel, das antworten kann (mit Skript, also mit Kanal; kein Stopp angefordert)?"
  (let [play f.play]
    (and play (= play.phase :running) play.listen play.scriptable (not play.stopping) true)))

(fn inner-rect [f name]
  "Fläche unter dem Kopf eines Bereichs (wie editor_scene.inner-rect)."
  (let [(x y w h) (areas.pane-rect f name)
        pad (metrics.get :padding)
        head frame.PANE-HEAD]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

(fn same-rect? [a b]
  (and a b (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 3) (. b 3)) (= (. a 4) (. b 4))))

(fn alive? [id] (and id (engine.element? id) true))

;;; Umschalter im Kopf des linken Bereichs

(fn toggle-width [f text]
  (+ (engine.text-width text (metrics.get :font-body) (or (. f.fonts :body) 0)) (* 2 (metrics.get :padding)) 4))

(fn build-toggles [f state]
  (when (not state.toggles)
    (let [pane (. f.pane-ids :scene-tree)
          height (metrics.get :field-height)
          scene (basic.toggle {:parent pane :text (t :app.running.scene) :rect [0 0 60 height]
                               :group "running-view" :exclusive true :selected (= state.view :scene)
                               :on-click "running-view"})
          live (basic.toggle {:parent pane :text (t :app.running.running) :rect [0 0 60 height]
                              :group "running-view" :exclusive true :selected (= state.view :running)
                              :on-click "running-view"})]
      (ui.note-name scene.root "scene_tree.source.scene")
      (ui.note-name live.root "scene_tree.source.running")
      (basic.hint scene (t :app.running.scene_hint))
      (basic.hint live (t :app.running.running_hint))
      (set scene.view :scene)
      (set live.view :running)
      (engine.set-element-hidden scene.root true)
      (engine.set-element-hidden live.root true)
      (set state.toggles {:scene scene :running live :shown false :rect nil})))
  state.toggles)

(fn place-toggles [f state]
  "Rechts im Kopf, links neben dem „+“ (das in der Ansicht „Laufend“ verborgen ist und seinen Platz freigibt)."
  (let [toggles state.toggles
        (x y w) (areas.pane-rect f :scene-tree)
        height (metrics.get :field-height)
        gap (metrics.get :gap-small)
        a (toggle-width f (t :app.running.scene))
        b (toggle-width f (t :app.running.running))
        right (- (+ x w) frame.PANE-INSET (metrics.get :toolbar-button-width) (metrics.get :gap))
        top (+ y frame.PANE-PADDING (math.floor (/ (- frame.PANE-TITLE-HEIGHT height) 2)))
        rect [(- right b gap a) top (+ a gap b) height]]
    (when (not (same-rect? rect toggles.rect))
      (set toggles.rect rect)
      (engine.set-element-rect toggles.scene.root (- right b gap a) top a height)
      (engine.set-element-rect toggles.running.root (- right b) top b height)
      ;; Der Titel des Bereichs kürzt sich vor dem Umschalter.
      (side.set-title f (side.view f)))))

(fn show-toggles [f state shown]
  (let [toggles state.toggles]
    (when (and toggles (not= toggles.shown shown))
      (set toggles.shown shown)
      (engine.set-element-hidden toggles.scene.root (not shown))
      (engine.set-element-hidden toggles.running.root (not shown))
      (side.set-title f (side.view f)))))

;;; Baum

(fn component-title [name]
  (let [key (.. "schema." name ".label")]
    (if (lang.has? key) (t key) name)))

(fn label-of [entity]
  (let [name (if (= entity.name "") (t :app.running.unnamed {:id (tostring entity.handle)}) entity.name)]
    (if (= (length entity.components) 0)
        name
        (.. name " · " (table.concat (icollect [_ c (ipairs entity.components)] (component-title c)) ", ")))))

(fn symbol-of [entry]
  (let [(symbol) (model.node-symbol {:components (icollect [_ c (ipairs entry.components)] {:name c})
                                     :by-component {} :name entry.name :key entry.name} nil)]
    symbol))

(fn node-for [state entry]
  "Der Knoten eines Eintrags: derselbe Knoten, solange es die Kennung gibt; Beschriftung und Symbol nur neu, wenn der
  Eintrag neu ist (parse reicht für eine unveränderte Zeile denselben Eintrag weiter)."
  (let [known (. state.node-of entry.handle)]
    (if (and known (= known.entry entry))
        known
        (let [node (or known {:id (tostring entry.handle) :handle entry.handle})]
          (set node.entry entry)
          (set node.order entry.order)
          (set node.label (label-of entry))
          (set node.symbol (symbol-of entry))
          (tset state.node-of entry.handle node)
          node))))

(fn sorted-entries [state]
  "Alle Einträge in der Folge des Kindes (Platz, dann Knoten ohne Entity)."
  (let [list (icollect [_ entry (pairs state.items)] entry)]
    (table.sort list (fn [a b] (< a.order b.order)))
    list))

(fn preorder [entries]
  "Vorordnung der Einträge (in Folge): Kinder unter ihren Eltern, sonst oberste Ebene; liefert Einträge und Tiefen.
  Ohne Rekursion (tiefe Ketten); ein Kreis ist in der Engine ausgeschlossen, seen schützt trotzdem."
  (let [by-handle {}
        children {}
        roots []
        order []
        depths []]
    (each [_ entry (ipairs entries)] (tset by-handle entry.handle entry))
    (each [_ entry (ipairs entries)]
      (let [parent (. by-handle entry.parent)]
        (if (and parent (not= parent entry))
            (let [list (or (. children parent.handle) [])]
              (table.insert list entry)
              (tset children parent.handle list))
            (table.insert roots entry))))
    (let [stack []
          stack-depths []
          seen {}]
      (for [i (length roots) 1 -1]
        (table.insert stack (. roots i))
        (table.insert stack-depths 0))
      (while (> (length stack) 0)
        (let [entry (table.remove stack)
              depth (table.remove stack-depths)]
          (when (not (. seen entry.handle))
            (tset seen entry.handle true)
            (table.insert order entry)
            (table.insert depths depth)
            (let [kids (. children entry.handle)]
              (when kids
                (for [i (length kids) 1 -1]
                  (table.insert stack (. kids i))
                  (table.insert stack-depths (+ depth 1)))))))))
    (values order depths)))

(fn prune [state]
  "Knoten und Klappzustand nur für Kennungen, die es gibt (sonst wüchsen node-of und collapsed mit jedem
  ganzen Neubau, bei vielen wechselnden Entities ohne Grenze)."
  (each [id (pairs state.node-of)]
    (when (= nil (. state.items id)) (tset state.node-of id nil)))
  (each [id (pairs state.collapsed)]
    (when (= nil (. state.items id)) (tset state.collapsed id nil))))

(fn nodes-of [state]
  "Die Knoten des Baums in Vorordnung, ganz neu aufgestellt (erste Antwort, ganze Liste, viele Änderungen)."
  (prune state)
  (let [(order depths) (preorder (sorted-entries state))
        nodes []]
    (set state.orphans {})
    (each [i entry (ipairs order)]
      (let [node (node-for state entry)]
        (set node.depth (. depths i))
        (set node.expanded (not (. state.collapsed entry.handle)))
        (when (and (= node.depth 0) (not= entry.parent -1)) (tset state.orphans entry.handle true))
        (table.insert nodes node)))
    nodes))

(fn full-rows [state]
  "Für Drehbuch und Gegenprobe: je Knoten {:handle :depth :label :expanded} eines frisch ganz aufgestellten Baums."
  (let [(order depths) (preorder (sorted-entries state))]
    (icollect [i entry (ipairs order)]
      {:handle entry.handle :depth (. depths i) :label (label-of entry)
       :expanded (not (. state.collapsed entry.handle))})))

(fn index-of [nodes handle]
  (var found 0)
  (each [i node (ipairs nodes) &until (> found 0)]
    (when (= node.handle handle) (set found i)))
  found)

(fn select-quietly [record index]
  "Wählt den Knoten index ohne Rückruf und ohne den Baum zu rollen (tree.select-node rollte die Zeile
  ins Bild, und der Rollstand spränge bei jeder neuen Fassung). 0 nimmt die Wahl weg."
  (var position 0)
  (each [p node-index (ipairs record.present) &until (> position 0)]
    (when (= node-index index) (set position p)))
  (data-view.select-quietly record.view position))

(fn status-text [state]
  (if state.problem state.problem
      (not state.version) (t :app.running.waiting)
      (t :app.running.status {:count (tostring state.count) :step (tostring (or state.step "?"))})))

;;; Inspektor (nur lesen)

(fn clear-inspector [state]
  (let [view state.ui]
    (each [_ id (ipairs view.rows)]
      (when (engine.element? id) (engine.remove-element id)))
    (set view.rows [])
    (set view.note nil)
    (set view.values {})
    (set view.shape nil)))

(fn shape-of [state]
  "Kennzeichen des Aufbaus (Wahl, Komponenten und Felder): ändert er sich, baut der Inspektor neu, sonst nur die
  Werte."
  (let [detail state.detail]
    (.. (tostring state.selected) "|"
        (if (not detail) ""
            (.. detail.handle (if detail.gone "-" "") ":"
                (table.concat (icollect [_ section (ipairs detail.sections)]
                                (.. section.name "(" (table.concat (icollect [_ row (ipairs section.rows)] row.field) ",") ")"))
                              ";"))))))

(fn field-label [component field]
  (let [key (.. "app.running.field." field)]
    (if (lang.has? key) (t key) (model.field-label component {:name field}))))

(fn place-viewport [state]
  "Rollbereich unter Kopf und Hinweis, Leiste rechts."
  (let [view state.ui
        [x y w h] view.inspector-rect
        top (+ (metrics.get :title-height) (metrics.get :inspector-row-height))
        bar (metrics.get :scrollbar-width)]
    (set view.viewport-rect [x (+ y top) (math.max 1 (- w bar)) (math.max 1 (- h top))])
    (engine.set-element-rect view.viewport (table.unpack view.viewport-rect))))

(fn build-inspector [f state]
  "Baut die Zeilen des Inspektors für die gewählte Entity neu: Kopf (Name, „nur lesen“), darunter im Rollbereich je
  Komponente ein Abschnitt und je Feld eine Zeile; der volle Wert steht als Hinweis am Feld."
  (let [view state.ui
        detail state.detail
        [x y w _h] view.inspector-rect
        root view.inspector
        font (. f.fonts :body)
        size (metrics.get :font-body)
        pad (metrics.get :padding)
        title-h (metrics.get :title-height)
        head-h (metrics.get :section-header-height)
        row-h (metrics.get :inspector-row-height)
        bar (metrics.get :scrollbar-width)
        inner-w (- w bar)
        label-w (math.min (metrics.get :inspector-label-width) (math.floor (* 0.4 inner-w)))
        [vx vy] view.viewport-rect]
    (clear-inspector state)
    (set view.shape (shape-of state))
    (let [add (fn [record] (table.insert view.rows record.root) record)
          entity (and detail (. state.items detail.handle))
          title (if (not state.selected) (t :app.scene.no_selection)
                    (not detail) (t :app.running.loading)
                    detail.gone (t :app.running.gone)
                    entity (if (= entity.name "") (t :app.running.unnamed {:id (tostring entity.handle)}) entity.name)
                    (t :app.running.unnamed {:id (tostring detail.handle)}))]
      (add (basic.label {:parent root :rect [(+ x pad) y (- w (* 2 pad)) title-h] :text title :elide true
                         :font font :size size}))
      (when (and detail (not detail.gone))
        (let [note (add (basic.label {:parent root :rect [(+ x pad) (+ y title-h) (- w (* 2 pad)) row-h]
                                      :text (t :app.running.read_only) :role :dim :elide true :font font :size size}))]
          (ui.note-name note.root "running.inspector.read_only")
          (set view.note note))
        (var cursor vy)
        (each [_ section (ipairs detail.sections)]
          (let [header (ui.build-under [:box {:style :section-header :rect [vx cursor inner-w head-h]
                                              :pointer {:ignore true}}]
                                       {:parent view.body})]
            (table.insert view.rows header)
            (add (basic.label {:parent view.body :rect [(+ vx pad) cursor (- inner-w (* 2 pad)) head-h]
                               :text (component-title section.name) :role :section-title :elide true
                               :font font :size size}))
            (set cursor (+ cursor head-h))
            (each [_ row (ipairs section.rows)]
              (add (basic.label {:parent view.body :rect [(+ vx pad) cursor label-w row-h]
                                 :text (field-label section.name row.field) :role :dim :elide true :font font :size size}))
              (let [value (add (basic.label {:parent view.body
                                             :rect [(+ vx pad label-w) cursor (- inner-w (* 2 pad) label-w) row-h]
                                             :text row.value :elide true :font font :size size}))]
                (ui.note-name value.root (.. "running.value." section.name "." row.field))
                (basic.hint value row.value)
                (tset view.values (.. section.name "." row.field) {:record value :text row.value}))
              (set cursor (+ cursor row-h)))))
        (engine.set-element-min-size view.body inner-w (math.max 1 cursor))))))

(fn update-inspector [f state]
  "Neue Werte: bei gleichem Aufbau nur die Texte (und Hinweise), sonst neu bauen."
  (let [view state.ui]
    (if (not= (shape-of state) view.shape)
        (build-inspector f state)
        (each [_ section (ipairs (or (and state.detail state.detail.sections) []))]
          (each [_ row (ipairs section.rows)]
            (let [slot (. view.values (.. section.name "." row.field))]
              (when (and slot (not= slot.text row.value))
                (set slot.text row.value)
                (basic.set-text slot.record row.value)
                (basic.hint slot.record row.value))))))))

;;; Verdecken, was der Bereich sonst zeigt

(fn hide [state id]
  "Verbirgt ein Element, solange „Laufend“ gilt, und merkt es zum Zurückgeben."
  (when (and (alive? id) (not (engine.element-hidden? id)))
    (engine.set-element-hidden id true)
    (tset state.hidden id true)))

(fn pane-children [pane]
  "Die Kinder eines Elements (Vorordnung des Elementspeichers): erst das Element suchen, dann seinen Teilbaum lesen.
  Bauarbeit, nicht je Schritt (cover-pane ruft es nach einer neuen Revision oder alle limits.cover-steps)."
  (let [count (engine.element-count)
        found []]
    (var start nil)
    (for [i 1 count &until start]
      (when (= (engine.element-at i) pane) (set start i)))
    (when start
      (let [inside {pane true}]
        (var i (+ start 1))
        (var going true)
        (while (and going (<= i count))
          (let [id (engine.element-at i)
                parent (and id (engine.element-parent id))]
            (if (and parent (. inside parent))
                (do (tset inside id true)
                    (when (= parent pane) (table.insert found id)))
                (set going false)))
          (set i (+ i 1)))))
    found))

(fn cover-inspector-pane [f state]
  "Jeder Inhalt des Inspektorbereichs außer dem eigenen (Inspektor der Szene, des Materials,
  des Modells, Animationsgraphen, der Umgebung, Platzhalter) bleibt verborgen."
  (let [pane (. f.pane-ids :inspector)
        keep {(. f.ids "inspector.root") true}]
    (when state.ui (tset keep state.ui.inspector true))
    (each [_ id (ipairs (pane-children pane))]
      (when (not (. keep id)) (hide state id))))
  (hide state (. f.ids "inspector.text")))

(fn cover [f state]
  "Je Schritt: Baum des Dokuments, Leerzustand, „+“ und Platzhalter bleiben verborgen (ein Neubau der Szene legt neue
  Elemente an); den Inspektorbereich sieht cover-inspector-pane nach einer neuen Revision oder im Takt durch."
  (hide state (side.document-root f))
  (let [entry f.side-buttons]
    (when entry
      (hide state entry.empty)
      (hide state (. entry.plus :root))))
  (hide state (. f.ids "scene-tree.text"))
  (let [s f.scene
        inspector (and s s.ui s.ui.inspector)]
    (hide state (and inspector inspector.root)))
  (set state.cover-countdown (- (or state.cover-countdown 0) 1))
  (when (or (not= state.cover-revision f.revision) (<= state.cover-countdown 0))
    (set state.cover-revision f.revision)
    (set state.cover-countdown limits.cover-steps)
    (cover-inspector-pane f state)))

(fn uncover [f state]
  "Gibt die verborgenen Elemente zurück; side.apply stellt danach Baum, Leerzustand und „+“ neu ein."
  (each [id (pairs state.hidden)]
    (when (engine.element? id) (engine.set-element-hidden id false)))
  (set state.hidden {})
  (set state.cover-revision nil)
  ;; Ohne gemerkten Stand rechnet side.apply im nächsten Schritt alles neu (welcher Baum, ob „+“ und Leerzustand).
  (set f.side-scene-root false)
  (set f.side-view false)
  ;; Der Platzhalter des Inspektors gilt nur ohne Inspektor der Szene.
  (let [s f.scene
        inspector (and s s.ui s.ui.inspector)
        id (. f.ids "inspector.text")]
    (when (and id inspector (engine.element? inspector.root)) (engine.set-element-hidden id true))))

;;; Ansicht „Laufend“ auf- und abbauen

(fn layout-tree [view]
  "Filterfeld oben, Baum, Statuszeile unten im Rechteck des Baums."
  (let [[x y w h] view.tree-rect
        row (metrics.get :row-height)
        field (metrics.get :field-height)
        gap (metrics.get :gap)]
    (values [x y w field] [x (+ y field gap) w (math.max 1 (- h field gap row))] [x (+ y (- h row)) w row])))

(fn build-view [f state]
  (when (not state.ui)
    (let [tree-rect (inner-rect f :scene-tree)
          inspector-rect (inner-rect f :inspector)
          font (. f.fonts :body)
          size (metrics.get :font-body)
          nodes (nodes-of state)
          (filter-rect list-rect status-rect) (layout-tree {:tree-rect tree-rect})
          filter (form.text-field {:parent (. f.pane-ids :scene-tree) :rect filter-rect :text state.filter
                                   :placeholder (t :app.running.filter_placeholder) :font font :size size
                                   :on-change "running-filter"})
          record (tree.create {:parent (. f.pane-ids :scene-tree) :rect list-rect :nodes nodes
                               :font font :size size :mark false :drag false :filter state.filter :reuse-rows true
                               :on-select "running-select" :on-expand "running-expand"})
          status (basic.label {:parent (. f.pane-ids :scene-tree) :rect status-rect
                               :text (status-text state) :role :dim :elide true :font font :size size})
          inspector (ui.build-under [:box {:id "running.inspector" :style :panel :rect inspector-rect :clip true}]
                                    {:parent (. f.pane-ids :inspector) :ids {}})
          viewport (ui.build-under [:box {:layout :scroll :color [0 0 0 0] :pointer {:hit true :wheel true}}]
                                   {:parent inspector})
          body (ui.build-under [:free {}] {:parent viewport})]
      (tree.add-root :frame f.root f.routes)
      (ui.note-name record.view.root "running.tree")
      (ui.note-name status.root "running.status")
      (ui.note-name filter.root "running.filter")
      (set state.ui {:tree record :status status :filter filter :inspector inspector :viewport viewport :body body
                     :tree-rect tree-rect :inspector-rect inspector-rect :rows [] :values {} :shape nil
                     :status-text nil})
      (place-viewport state)
      (set state.ui.scroll (scrollbar.attach {:target viewport :parent inspector}))
      (select-quietly record (index-of nodes state.selected))
      ;; Die Szene beim Eintritt: Eine neue Wahl in der 3D-Ansicht führt zurück nach „Szene“.
      (let [current (scene-edit.current)]
        (set state.scene-record current)
        (set state.scene-selection (and current current.selected)))
      (build-inspector f state)))
  state.ui)

(fn destroy-view [f state]
  (let [view state.ui]
    (when view
      (when (alive? view.tree.view.root) (tree.remove view.tree))
      (each [_ id (ipairs [view.status.root view.filter.root view.inspector])]
        (when (alive? id) (engine.remove-element id)))
      (set state.ui nil)))
  (uncover f state))

(fn set-view [f view]
  "Wählt die Ansicht des linken Bereichs: :scene (Dokument) oder :running (laufendes Spiel, nur solange es läuft)."
  (let [state (store f)
        chosen (if (and (= view :running) (running? f)) :running :scene)]
    (when (not= chosen state.view)
      (set state.view chosen)
      (if (= chosen :running)
          (do (set state.next-at 0)
              (build-view f state)
              (cover f state))
          (destroy-view f state))
      (set f.revision (+ (or f.revision 0) 1)))
    (when state.toggles
      (basic.set-selected state.toggles.scene (= chosen :scene))
      (basic.set-selected state.toggles.running (= chosen :running)))
    chosen))

(fn forget-ui [f]
  "rebuild-ui (Sprache, Schrift, Thema) entfernt alle Elemente. Die Ansicht vergisst ihre Teile und
  baut sie im nächsten Schritt neu, wenn „Laufend“ gilt; Wahl, Fassung und Liste bleiben."
  (let [state f.running]
    (when state
      (set state.ui nil)
      (set state.toggles nil)
      (set state.hidden {})
      (set state.cover-revision nil))))

(fn restrict [f ctx]
  "In „Laufend“ wirken die Befehle der Szene und von Bearbeiten (Löschen, Duplizieren, Kopieren,
  Einfügen, Umbenennen, Rückgängig der Szene) nicht auf die verborgene Szene; sie sind gesperrt wie ohne Auswahl.
  Gewählt statt eines stillen Rückschaltens: Entf wirkte sonst auf eine Wahl, die man gerade nicht sieht."
  (let [state f.running]
    (when (and state (= state.view :running))
      (let [scene ctx.scene]
        (set ctx.scene nil)
        (set ctx.scene-key nil)
        (set ctx.scene-parent nil)
        (set ctx.running-view true)
        (when scene
          (set ctx.undo nil)
          (set ctx.redo nil)))))
  ctx)

;;; Antwort des Spiels

(fn read-entry [line]
  "Ein Eintrag aus einer Zeile der Liste: Kennung, Eltern, Name, Komponenten, Folge."
  (let [(handle parent name components order) (string.match line "^(%d+)\t(%-?%d+)\t([^\t]*)\t([^\t]*)\t(%d+)$")]
    (when handle
      {:handle (tonumber handle) :parent (tonumber parent) :name name :order (tonumber order) : line
       :components (icollect [word (string.gmatch components "%S+")] word)})))

(fn parse [state text summary]
  "Liest die Antwort der Kurzform tree: die ganze Liste, die Unterschiede seit der bekannten Fassung oder nur
  „same“, dazu die Werte der gewählten Entity. Liefert :full (state.items schon neu), bei Unterschieden [entfernte
  Kennungen, neue oder geänderte Einträge] (state.items noch unverändert), sonst nil."
  (var result nil)
  (var section nil)
  (var detail nil)
  (let [items state.items
        fresh {}
        removed []
        upserts []
        (version count mark tail) (string.match text "^tree (%d+) (%d+) (%S+)([^\n]*)")
        from (string.match (or tail "") "^ diff (%d+)$")
        kind (if (= tail " same") :same from :diff :full)]
    ;; Ein anderer Prozess (Neustart, auch im selben Bild) zählt seine Fassungen von vorn; was der Baum von
    ;; ihm zu kennen glaubt, gilt nicht. Ohne ganze Liste fragt er sofort neu (ohne Fassung).
    (when (and mark state.mark (not= mark state.mark))
      (set state.resets (+ (or state.resets 0) 1))
      (set state.version nil)
      (when (not= kind :full) (set state.next-at 0)))
    (when mark (set state.mark mark))
    ;; Unterschiede gelten nur gegen die Fassung, die der Baum hat (sonst wartet er auf die nächste ganze Antwort).
    (when (and version (or (= kind :full) (and state.version (or (= kind :same) (= (tonumber from) state.version)))))
      (set state.step (tonumber (string.match (or summary "") "Schritt (%d+)")))
      (set state.count (tonumber count))
      (var first true)
      (each [line (string.gmatch text "([^\n]*)\n?")]
        (let [head (string.sub line 1 1)]
          (if first (set first false)
              (string.match line "^entity ")
              (let [(handle gone) (string.match line "^entity (%-?%d+)( ?g?o?n?e?)$")]
                (set detail {:handle (tonumber handle) :gone (= gone " gone") :sections []}))
              (and detail (string.match line "^c "))
              (do (set section {:name (string.sub line 3) :rows []})
                  (table.insert detail.sections section))
              (and detail section (string.match line "^f "))
              (let [(field value) (string.match line "^f ([^\t]*)\t?(.*)$")]
                (table.insert section.rows {: field : value}))
              (= kind :full)
              (let [entry (read-entry line)]
                (when entry
                  (let [known (. items entry.handle)]
                    (tset fresh entry.handle (if (and known (= known.line line)) known entry)))))
              (and (= kind :diff) (= head "+"))
              (let [entry (read-entry (string.sub line 2))]
                (when entry
                  (let [known (. items entry.handle)]
                    (when (not (and known (= known.line entry.line))) (table.insert upserts entry)))))
              (and (= kind :diff) (string.match line "^%-%d+$"))
              (table.insert removed (tonumber (string.sub line 2))))))
      (when (not= kind :same)
        (set state.version (tonumber version))
        (if (= kind :full)
            (do (set state.items fresh)
                (set state.fulls (+ (or state.fulls 0) 1))
                (set result :full))
            (set result [removed upserts])))
      ;; Nur die Werte der noch gewählten Entity gelten (die Wahl kann sich während der Anfrage geändert haben).
      (set state.detail (when (and detail (= detail.handle state.selected)) detail))))
  result)

(fn subtree-end [nodes index]
  "Erster Index nach dem Teilbaum des Knotens index."
  (let [depth (. nodes index :depth)]
    (var j (+ index 1))
    (while (and (. nodes j) (> (. nodes j :depth) depth))
      (set j (+ j 1)))
    j))

(fn insert-position [nodes parent order]
  "Stelle und Tiefe eines Knotens mit der Folge order: unter den Kindern des Knotens parent (0: oberste Ebene) vor dem
  ersten mit größerer Folge, sonst am Ende des Teilbaums (dieselbe Stelle wie in preorder)."
  (var found nil)
  (if (> parent 0)
      (let [depth (+ (. nodes parent :depth) 1)]
        (var j (+ parent 1))
        (while (and (not found) (. nodes j) (>= (. nodes j :depth) depth))
          (let [node (. nodes j)]
            (when (and (= node.depth depth) (> node.order order)) (set found j)))
          (set j (+ j 1)))
        (values (or found j) depth))
      (do (each [j node (ipairs nodes) &until found]
            (when (and (= node.depth 0) (> node.order order)) (set found j)))
          (values (or found (+ (length nodes) 1)) 0))))

(fn apply-changes [state record removed upserts]
  "Führt den Baum stückweise nach. Ein Eintrag mit neuem Namen oder neuen Komponenten ändert nur
  seinen Knoten; ein entfernter oder umgehängter nimmt seinen Teilbaum heraus, und was davon noch lebt, kommt mit den
  neuen Einträgen wieder hinein, Eltern vor Kindern, je an die Stelle, die die Vorordnung ganz neu ergäbe."
  (let [items state.items
        nodes record.nodes
        moving {}
        pending {}]
    (var renewed 0)
    (var fits true)
    (each [_ id (ipairs removed)]
      (tset moving id true)
      (tset items id nil)
      (tset state.collapsed id nil)
      (tset state.orphans id nil))
    (each [_ entry (ipairs upserts)]
      (let [id entry.handle
            old (. items id)]
        (tset items id entry)
        (if (not old) (tset pending id entry)
            (or (not= old.parent entry.parent) (not= old.order entry.order)) (tset moving id true)
            (let [node (node-for state entry)
                  at (index-of nodes id)]
              ;; Aufklappung aus dem gemerkten Stand, sonst klappte ein zugeklappter Knoten beim Erneuern auf.
              (set node.expanded (not (. state.collapsed id)))
              (set renewed (+ renewed 1))
              (when (> at 0) (tree.renew record at))))))
    ;; Einträge, deren Eltern bisher fehlten (oberste Ebene), gehören unter einen neuen Eintrag.
    (each [id (pairs state.orphans)]
      (let [entry (. items id)]
        (when (and entry (. pending entry.parent)) (tset moving id true))))
    ;; Herausnehmen: Teilbäume der entfernten und umgehängten Knoten, von hinten (vordere Stellen bleiben gültig).
    ;; Die Arbeit wächst mit den herausgenommenen und eingesetzten Knoten (je Knoten eine Suche in der
    ;; Liste), nicht mit den Zeilen der Antwort: Ein umgehängter Eltern mit vielen Kindern ist eine Zeile. Über
    ;; limits.splice-limit baut der Aufrufer ganz neu (false; die Einträge sind schon nachgeführt).
    (let [starts []]
      (var work renewed)
      (each [_ (pairs pending)] (set work (+ work 1)))
      (each [i node (ipairs nodes)]
        (when (. moving node.handle)
          (table.insert starts i)
          (set work (+ work (- (subtree-end nodes i) i)))))
      (set state.last-work work)
      (set fits (<= work limits.splice-limit))
      (when fits
        (for [k (length starts) 1 -1]
          (let [i (. starts k)
                j (subtree-end nodes i)]
            (for [m i (- j 1)]
              (let [handle (. nodes m :handle)
                    entry (. items handle)]
                (if entry (tset pending handle entry) (tset state.node-of handle nil))))
            (tree.splice record i (- j i) nil)))))
    ;; Wieder einsetzen: Eltern vor Kindern; die Stelle hängt nur an der Folge, nicht an der Reihe des Einsetzens.
    (when fits
      (let [children {}
            stack []]
        (each [id entry (pairs pending)]
          (if (and (. pending entry.parent) (not= entry.parent id))
              (let [list (or (. children entry.parent) [])]
                (table.insert list entry)
                (tset children entry.parent list))
              (table.insert stack entry)))
        (while (> (length stack) 0)
          (let [entry (table.remove stack)
                parent (if (or (= entry.parent -1) (= entry.parent entry.handle)) 0 (index-of nodes entry.parent))
                (at depth) (insert-position nodes parent entry.order)
                node (node-for state entry)]
            (set node.depth depth)
            (set node.expanded (not (. state.collapsed entry.handle)))
            (tset state.orphans entry.handle (when (and (= parent 0) (not= entry.parent -1)) true))
            (tree.splice record at 0 [node])
            (each [_ kid (ipairs (or (. children entry.handle) []))]
              (table.insert stack kid))))))
    fits))

(fn refresh-tree [state changes]
  "Nachführen nach einer neuen Fassung: changes ist :full (ganz neu aufstellen) oder [entfernt geändert] (stückweise,
  6d; über limits.splice-limit Änderungen doch ganz neu). Die Wahl bleibt an der Kennung, solange es die Entity gibt.
  Ohne Rollen und ohne Rückruf."
  (let [view state.ui
        record view.tree]
    ;; Während des Nachführens meldet die Ansicht keine Wahl des Nutzers (refreshing); vorher die Wahl leeren, sonst
    ;; wählt der Baum den alten Index (eine andere Entity) und rollt dorthin.
    (set state.refreshing true)
    (data-view.select-quietly record.view 0)
    (if (and (not= changes :full) (apply-changes state record (. changes 1) (. changes 2)))
        (do (tree.commit record)
            (set state.spliced (+ (or state.spliced 0) 1)))
        (do (tree.set-nodes record (nodes-of state))
            (when (not= (or state.filter "") "") (tree.set-filter record state.filter))
            (set state.rebuilt (+ (or state.rebuilt 0) 1))))
    (let [index (index-of record.nodes state.selected)]
      (select-quietly record index)
      (when (= index 0)
        (set state.selected nil)
        (set state.detail nil)))
    (set state.refreshing false)))

(fn note-time [state part seconds]
  "Längste Dauer je Teil eines Neubaus in ms (parse, tree: Knoten und Baum, gc), für die Messung
  (bench_editor_running_tree)."
  (let [timing (or state.timing {})]
    (set state.timing timing)
    (tset timing part (math.max (or (. timing part) 0) (* 1000 seconds)))))

(fn ask [f state]
  (let [play f.play
        (request) (client.ask play.listen (.. "tree " (or state.version "-") " " (or state.selected "-")))]
    (set state.request (and request {: request :started (now-ms) :selected state.selected}))
    (set state.next-at (+ (now-ms) limits.interval-ms))))

(fn poll [f state]
  "Fragt die offene Anfrage ab, stellt im Takt (oder sofort nach einem Wechsel der Wahl) die nächste. Eine
  Fehlerantwort oder die Zeitgrenze lässt Baum und Inspektor stehen und nennt den Grund in der Statuszeile."
  (let [pending state.request]
    (if pending
        (let [(ok summary text) (client.poll pending.request)]
          (if (not= ok nil)
              (do (set state.request nil)
                  (if ok
                      (let [clock (now-ms)
                            t0 (os.clock)
                            changes (parse state text summary)]
                          (set state.problem nil)
                          (when changes
                            (let [t1 (os.clock)]
                              (refresh-tree state changes)
                              (note-time state :parse (- t1 t0))
                              (note-time state :tree (- (os.clock) t1)))
                            ;; Den Müll des Neubaus (Dutzende MB bei vielen Entities) holt der Schritt des Sammlers
                            ;; der Engine nach update ein: Er bemisst sich am Zuwachs (scripting.f90, collect_garbage).
                            ;; Takt nach Last: Kostet ein Neubau viel (sehr viele Entities, neue Fassung je Abfrage),
                            ;; folgt die nächste Abfrage frühestens nach dem 20-Fachen dieser Zeit (höchstens 5 % des
                            ;; Editors für den Baum).
                            (set state.next-at (math.max state.next-at (+ (now-ms) (* 20 (- (now-ms) clock))))))
                          ;; Wurde während der Anfrage anders gewählt, sofort nach den Werten der neuen fragen.
                          (when (not= pending.selected state.selected) (set state.next-at 0))
                          (update-inspector f state))
                      (set state.problem (t :app.running.failed {:text (tostring (or text summary ""))}))))
              (> (- (now-ms) pending.started) limits.answer-ms)
              (do (client.cancel pending.request)
                  (set state.request nil)
                  (set state.problem (t :app.running.timeout)))))
        (when (and (>= (now-ms) state.next-at) (client.listener f.play.listen))
          (ask f state)))))

;;; Schritt

(fn reset-data [state]
  "Beim Ende des Spiels (nur beim Übergang): offene Anfrage zurückziehen, Liste, Wahl, Klappzustand
  und Fassung vergessen."
  (when state.request (client.cancel state.request.request))
  (set state.request nil)
  (set state.version nil)
  (set state.mark nil)
  (set state.items {})
  (set state.node-of {})
  (set state.orphans {})
  (set state.collapsed {})
  (set state.selected nil)
  (set state.detail nil)
  (set state.problem nil)
  (set state.step nil))

(fn step [f]
  "Je Schritt: Umschalter zeigen, solange ein Spiel läuft; in der Ansicht „Laufend“ fragen, Baum und Inspektor
  nachführen. Ohne Spiel und ohne gebaute Teile kostet das einen Vergleich."
  (let [live (running? f)
        state (or f.running (and live (store f)))]
    (when state
      ;; Nach einem Neubau der Oberfläche sind die Elemente fort (auch ohne forget-ui, etwa nach F5).
      (when (and state.toggles (not (alive? state.toggles.scene.root))) (forget-ui f))
      (when (and state.ui (not (alive? state.ui.inspector))) (forget-ui f))
      (when live (build-toggles f state))
      (when state.toggles
        (show-toggles f state live)
        (when live (place-toggles f state)))
      (when (and (not live) (= state.view :running))
        (set-view f :scene))
      (when (and (not live) state.live) (reset-data state))
      (set state.live live)
      (when (and live (= state.view :running) (not state.ui))
        (build-view f state))
      (when (and live (= state.view :running) state.ui)
        ;; Eine neue Wahl in der 3D-Ansicht (Klick ins Bild) führt zurück nach „Szene“.
        ;; Nur eine neue Wahl in derselben aufgestellten Szene zählt; ein anderer Reiter vorn (Material) oder das
        ;; Wiederaufstellen der Szene setzt nur den Bezug neu.
        (let [current (scene-edit.current)
              chosen (and current current.selected)]
          (if (not= current state.scene-record)
              (do (set state.scene-record current)
                  (set state.scene-selection chosen))
              (not= chosen state.scene-selection)
              (set-view f :scene))))
      (when (and live (= state.view :running) state.ui)
        (cover f state)
        (let [view state.ui
              tree-rect (inner-rect f :scene-tree)
              inspector-rect (inner-rect f :inspector)]
          (when (not (same-rect? tree-rect view.tree-rect))
            (set view.tree-rect tree-rect)
            (let [(filter-rect list-rect status-rect) (layout-tree view)]
              (form.set-rect view.filter (table.unpack filter-rect))
              (data-view.set-rect view.tree.view list-rect)
              (basic.set-rect view.status (table.unpack status-rect))))
          (when (not (same-rect? inspector-rect view.inspector-rect))
            (set view.inspector-rect inspector-rect)
            (engine.set-element-rect view.inspector (table.unpack inspector-rect))
            (place-viewport state)
            (build-inspector f state)))
        (poll f state)
        (when state.ui
          (let [text (status-text state)]
            (when (not= text state.ui.status-text)
              (set state.ui.status-text text)
              (basic.set-text state.ui.status text))))))))

(fn install-callbacks [callbacks]
  (tset callbacks "running-view"
        (fn [record _action]
          (let [f (. engine.state :editor)]
            (when (and f record) (set-view f record.view)))))
  (tset callbacks "running-select"
        (fn [_record _index node _mods _source]
          (let [f (. engine.state :editor)
                state (and f f.running)]
            (when (and state node (not state.refreshing) (not= node.handle state.selected))
              (set state.selected node.handle)
              (set state.detail nil)
              (set state.next-at 0)
              (when state.ui (build-inspector f state))))))
  (tset callbacks "running-expand"
        (fn [record index expanded]
          (let [f (. engine.state :editor)
                state (and f f.running)
                node (tree.node-of record index)]
            ;; Während eines Filters gilt Auf- und Zuklappen nur für die Suche (wie im Szenenbaum); gemerkt wird es nicht.
            (when (and state node (= (or state.filter "") ""))
              (set node.expanded expanded)
              (tset state.collapsed node.handle (when (not expanded) true))))))
  (tset callbacks "running-filter"
        (fn [_field text]
          (let [f (. engine.state :editor)
                state (and f f.running)]
            (when state
              (set state.filter (or text ""))
              (when state.ui (tree.set-filter state.ui.tree state.filter)))))))

{: step : set-view : install-callbacks : limits : running? : store : restrict : forget-ui : pane-children : full-rows}
