;; Verweisfelder im Szenenreiter: Wähler, Pipette und Ablegen aus dem Szenenbaum für
;; Felder, die eine andere Entity oder Marke der Szene meinen (Art entity, Listen mit items entity). Das Feld selbst
;; baut der Inspektor (ui_widgets_editor_refs.fnl); hier stehen die Wege der Anwendung:
;;
;; - ▾ am Feld öffnet ein Suchmenü mit allen Zeilen des Szenenbaums (Name, Symbol und Kennung wie dort, eingerückt
;;   nach Tiefe; die Entity selbst und Zeilen import fehlen), das jetzige Ziel vorgewählt, oben „kein Ziel“ (nur an
;;   einem einzelnen Ziel). Die Wahl setzt das Ziel oder hängt an die Liste an.
;; - Die Pipette (Knopf gedrückt, solange sie wartet) nimmt beim nächsten Linksklick in die Szenenansicht die Entity
;;   unter dem Zeiger (wie die Auswahl, scene-edit.key-at). Sie endet bei Escape, jedem Klick außerhalb der Ansicht,
;;   einem Wechsel der Auswahl, des Reiters oder des Dokuments (Neuladen) und schreibt nur in das Dokument, in dem sie
;;   begann.
;; - Ein Zug aus dem Szenenbaum hebt das Verweisfeld unter dem Zeiger hervor und legt beim Loslassen dort ab.
;;
;; Ausgegliedert, weil editor_scene.fnl an der Grenze der lokalen Namen steht; editor_scene ruft install, step und
;; pipette-click, der Baum dropped, der Inspektor known?.
(local engine (require :engine))
(local {: t} (require :lang))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local scene-edit (require :scene_edit))
(local scene-tree (require :ui_widgets_editor_tree))
(local editor-widgets (require :ui_widgets_editor))
(local refs (require :ui_widgets_editor_refs))
(local search-menu (require :ui_widgets_search_menu))
(local pointer-units (require :ui_pointer_units))
(local metrics (require :ui_metrics))

;; Von install gesetzt: frame, state, message (aus editor_scene).
(local deps {})

(fn spec-of [row]
  (let [record (scene-edit.current)]
    {:component (tostring row.component) :name row.name :occurrence row.occurrence :unit row.unit
     :path (and record record.path) :doc (and record record.doc)}))

(fn row-of [f spec]
  "Die Zeile zu einer gemerkten Angabe im aktuellen Inspektor (nach einem Neubau ist es eine neue Zeile), nur im
  Dokument, in dem die Angabe entstand; sonst nil."
  (let [s (deps.state f)
        record (scene-edit.current)
        insp (and s.ui s.ui.inspector)
        row (and insp spec record (= record.path spec.path) (= record.doc spec.doc)
                 (editor-widgets.find-row insp spec.component spec.name spec.occurrence))]
    (when (and row (= row.unit spec.unit) (= row.doc spec.doc)) row)))

(fn known-ids [f]
  "Alle Kennungen der Zeilen des Szenenbaums (Knoten der glb, Kinder von Vorlagen), gemerkt je Stand des Baums."
  (let [s (deps.state f)
        tree (and s.ui s.ui.tree)
        stamp (and tree (.. (tostring tree.revision) ":" (tostring tree.structure) ":" (tostring tree.doc)))
        cache s.reference-known]
    (if (not tree) {}
        (and cache (= cache.stamp stamp)) cache.ids
        (let [ids {}]
          (each [_ node (ipairs (scene-tree.all-rows tree))]
            (when (and node.id (not node.import)) (tset ids node.id true)))
          (set s.reference-known {: stamp : ids})
          ids))))

(fn known? [key]
  "Ob es eine Kennung mit @ oder / in der Szene gibt (für ⚠ an der Zeile)."
  (let [f (deps.frame)]
    (and f (= true (. (known-ids f) key)))))

(fn target-name [record key]
  (let [data (and record record.doc record.doc.data)]
    (or (refs.key-text data key known?) key)))

(fn apply [f row key]
  "Setzt die Wahl in die Zeile (ein Befehl) und meldet sie in der Statuszeile; eine Entity zeigt nie auf sich selbst."
  (if (= key row.unit)
      (deps.message (t :w.editor.entity_self))
      (let [record (scene-edit.current)
            (units reason) (refs.choose row key)]
        (deps.message (if units
                          (t :app.scene.reference_set {:field (.. (tostring row.component) "." row.name)
                                                       :target (target-name record key)})
                          (t :app.scene.not_changed {:reason (tostring (or reason row.error ""))})))
        (values units reason))))

(fn menu-items [f row]
  (let [s (deps.state f)
        tree (and s.ui s.ui.tree)
        rows (if tree (scene-tree.all-rows tree) [])
        items (if (refs.single? row) [{:id "_none" :label (t :app.scene.reference_clear) :symbol "window-close"}] [])]
    (each [_ node (ipairs rows)]
      (when (and node.id (not node.import) (not= node.id row.unit))
        (table.insert items {:id node.id
                             :label (.. (string.rep "  " (or node.depth 0)) (or node.label node.id))
                             :symbol node.symbol :symbol-role node.symbol-role
                             :detail node.id :keywords node.id})))
    items))

(fn current-index [row items]
  "Die Nummer des jetzigen Ziels in der Liste des Menüs (nur an einem einzelnen Ziel), sonst nil."
  (let [value (and (refs.single? row) row.last-1)]
    (when (= (type value) :string)
      (accumulate [found nil index item (ipairs items) &until found] (when (= item.id value) index)))))

(fn open-menu [f row]
  (let [s (deps.state f)
        items (menu-items f row)]
    (if (= (length items) 0)
        (deps.message (t :app.scene.reference_none))
        (let [(mx my) (pointer-units.pointer-in-units)
              anchor (and row.ref-menu row.ref-menu.root)]
          (set s.reference-pending (spec-of row))
          (set s.reference-menu
               (search-menu.open {:anchor anchor :rect (when (not anchor) [mx my 0 0])
                                  :area [f.width f.height] :items items :symbols true :band-under true
                                  :selected (current-index row items)
                                  :placeholder (t :w.search_menu.placeholder)
                                  :font (. f.fonts :body) :size (metrics.get :font-body)
                                  :on-action "scene-reference-chosen"}))))))

(fn chosen [f key]
  (let [s (deps.state f)
        spec s.reference-pending]
    (set s.reference-pending nil)
    (when (and spec key)
      (let [row (row-of f spec)]
        (if (not row) (deps.message (t :app.scene.field_gone))
            (= key "_none") (do (row.resetter) (deps.message (t :app.scene.reference_cleared)))
            (apply f row key))))))

;;; Pipette

(fn press-pipette [row on]
  (when (and row row.ref-pipette (engine.element? row.ref-pipette.root))
    (basic.set-selected row.ref-pipette on)))

(fn stop-pipette [f why]
  "Beendet eine wartende Pipette; why ist der Schlüssel der Meldung oder nil (still)."
  (let [s (deps.state f)
        spec s.reference-pipette]
    (when spec
      (set s.reference-pipette nil)
      (press-pipette (row-of f spec) false)
      (when why (deps.message (t why))))))

(fn start-pipette [f row]
  (let [s (deps.state f)]
    (when s.reference-pipette (stop-pipette f nil))
    (set s.reference-pipette (spec-of row))
    (press-pipette row true)
    (deps.message (t :app.scene.reference_pipette))))

(fn over-view? [f]
  "Ob der Zeiger über der Szenenansicht steht (ohne den Reiterstreifen), in der Einheit der Elementrechtecke."
  (let [pane (. f.pane-ids :view)]
    (when (and pane (engine.element? pane))
      (let [(px py) (pointer-units.pointer-in-units)
            (x y w h) (engine.element-rect pane)
            strip (or f.doc-band 0)]
        (and (>= px x) (< px (+ x w)) (>= py (+ y strip)) (< py (+ y h)))))))

(fn pipette-click [f record mx my]
  "Ein Linksklick in die Szenenansicht bei wartender Pipette: nimmt die Entity unter dem Zeiger für das Feld (statt sie
  zu wählen). Liefert true, wenn der Klick der Pipette gehörte."
  (let [s (deps.state f)
        spec s.reference-pipette]
    (when spec
      (let [key (scene-edit.key-at record mx my)
            row (row-of f spec)]
        (stop-pipette f nil)
        (if (not row) (deps.message (t :app.scene.field_gone))
            (not key) (deps.message (t :app.scene.reference_missed))
            (apply f row key)))
      true)))

;;; Ziehen aus dem Baum: Hervorheben des annehmenden Felds

(fn tree-dragging? [f]
  (let [s (deps.state f)
        tree (and s.ui s.ui.tree)
        view (and tree tree.tree tree.tree.view)]
    (and view (> (or view.drag-row 0) 0))))

(fn drop-box [f]
  "Eine Fläche über dem annehmenden Feld (Rolle :selection, durchlässig), einmal je Inspektorbereich angelegt."
  (let [s (deps.state f)
        parent (. f.pane-ids :inspector)]
    (when (not (and s.reference-drop (engine.element? s.reference-drop)))
      (set s.reference-drop (ui.build-under [:box {:id "reference-drop" :style :selection :hidden true
                                                    :pointer {:ignore true}}]
                                            {:parent parent})))
    s.reference-drop))

(fn row-area [row]
  "Rechteck einer Verweiszeile vom oberen Rand der Beschriftung bis unter das Feld, mit ▾ und Pipette."
  (let [(x y w h) (engine.element-rect row.widget.root)
        (_ ly) (engine.element-rect (. row.label :root))
        top (math.min y ly)
        size (metrics.get :field-height)]
    (values x top (+ w (* 2 size)) (- (+ y h) top))))

(fn show-drop [f]
  (let [s (deps.state f)
        insp (and s.ui s.ui.inspector)
        dragging (tree-dragging? f)
        (px py) (pointer-units.pointer-in-units)
        ;; Nur, wenn das oberste Element unter dem Zeiger im Inspektor liegt (kein Fenster darüber).
        row (and dragging insp ((. (require :ui_widgets_editor_drop) :on-root?) insp.root px py)
                 (refs.row-under insp px py))]
    (when (or row s.reference-drop-shown)
      (let [box (drop-box f)]
        (if row
            (let [(x y w h) (row-area row)]
              (engine.set-element-rect box x y w h)
              (engine.set-element-hidden box false)
              (set s.reference-drop-shown true))
            (do (engine.set-element-hidden box true)
                (set s.reference-drop-shown false)))))))

(fn step [f]
  "Je Schritt: Pipette beenden, wenn ihr Anlass vorbei ist (Escape, Klick außerhalb der Ansicht, andere Auswahl,
  anderes Dokument); Feld unter einem Zug aus dem Baum hervorheben."
  (let [s (deps.state f)
        spec s.reference-pipette
        record (scene-edit.current)]
    (when spec
      (if (engine.key-pressed? :escape) (stop-pipette f :app.scene.reference_cancelled)
          (not (and record (= record.path spec.path) (= record.doc spec.doc) (= record.selected spec.unit)))
          (stop-pipette f :app.scene.reference_cancelled)
          (and (engine.mouse-pressed? :left) (not (over-view? f)))
          (stop-pipette f :app.scene.reference_cancelled)
          ;; Ein Neubau des Inspektors legt einen neuen Knopf an: gedrückt halten, solange sie wartet.
          (let [row (row-of f spec)]
            (if row (when (not (and row.ref-pipette row.ref-pipette.state.selected)) (press-pipette row true))
                (stop-pipette f :app.scene.reference_cancelled)))))
    (show-drop f)))

(fn dropped [f key]
  "Ein Zug aus dem Szenenbaum endet außerhalb des Baums: über einem Verweisfeld des Inspektors legt er die Kennung ab."
  (let [s (deps.state f)
        insp (and s.ui s.ui.inspector)
        (px py) (pointer-units.pointer-in-units)
        row (and insp ((. (require :ui_widgets_editor_drop) :on-root?) insp.root px py)
                 (refs.row-under insp px py))]
    (when s.reference-drop (engine.set-element-hidden s.reference-drop true) (set s.reference-drop-shown false))
    (when row (apply f row key))))

(fn pending? [f]
  "Ob eine Pipette wartet (für Drehbücher und die Statuszeile)."
  (not= nil (. (deps.state f) :reference-pipette)))

(fn install [callbacks given]
  (each [key value (pairs given)] (tset deps key value))
  (tset callbacks "scene-reference"
        (fn [_record row how]
          (let [f (deps.frame)]
            (when (and f row)
              (if (= how :pipette) (start-pipette f row) (open-menu f row))))))
  (tset callbacks "scene-reference-chosen" (fn [id _entry] (chosen (deps.frame) id))))

{: install : step : pipette-click : dropped : pending? : menu-items : chosen : known? : drop-box}
