;; Knotenliste im linken Bereich des Materialreiters, wie die Palette in Unreals
;; Materialeditor (Liste mit Suche, Zug auf die Fläche); Godots VisualShader hat keine, Unity Shader Graph zeigt links
;; das Blackboard. Sie ersetzt dort den ruhenden Szenenbaum, dessen Szene nicht aufgestellt und nicht zu sehen ist
;; (editor_side.fnl, document-root); der Reiter der Szene bringt den Baum unverändert zurück.
;;
;; Kopf „Knoten“ (editor_side), Suchfeld und Baum (Suchbaum) mit den Gruppen des Katalogs und ihren Arten aus derselben
;; Quelle wie Hinzufügen-Menü und Suche (`editor_material.insert-groups`: dazu die Knotengruppen des Projekts).
;; Doppelklick oder Eingabe setzt einen Knoten in die Mitte der sichtbaren Fläche, ein Zug auf die Fläche an die Lage
;; des Loslassens (beides ein Schritt, gewählt); Strg+F fokussiert das Suchfeld (editor_app_commands), Escape leert es
;; und gibt den Fokus an die Fläche, Escape im Zug bricht ab.
;;
;; Lebenszyklus am Materialreiter: build in dessen Aufbau, remove in dessen Abbau, place mit dessen Umlegen, step je
;; Schritt nach ui.step. Die Helfer kommen beim Laden über install (skript-muster.md, „Eine Datei teilen“).
(local engine (require :engine))
(local search (require :ui_widgets_data_search))
(local data-tree (require :ui_widgets_data_tree))
(local data-view (require :ui_widgets_data_view))
(local metrics (require :ui_metrics))
(local pointer-units (require :ui_pointer_units))
(local frame (require :editor_frame))
(local areas (require :editor_areas))
(local session-lib (require :editor_session))
(local {: t} (require :lang))

(local KEY-ESCAPE 41)

;; state insert-groups add-node-centered drop-node (editor_material.fnl)
(var helpers {})

(fn install [table-of-helpers]
  (set helpers table-of-helpers))

(fn record-of [f]
  (let [s f.material]
    (and s s.node-list)))

(fn root [f]
  "Wurzel der Knotenliste, solange ein Material vorn ist, sonst nil (editor_side.document-root)."
  (let [record (record-of f)
        id (and record record.search record.search.root)]
    (and id (engine.element? id) id)))

(fn list-values [f]
  "Fläche des Suchbaums im linken Bereich: unter dem Kopf, Suchfeld oben an der Inhaltskante (wie der Baum der
  Szene), seitlich der Rand des Bereichs (der Suchbaum rückt das Feld selbst um :padding ein). Vier Werte, keine
  Tabelle (je Schritt)."
  (let [(x y w h) (engine.element-rect (. f.pane-ids :scene-tree))
        pad (metrics.get :padding)]
    (values (+ x pad) (- (+ y frame.PANE-HEAD) pad) (math.max 1 (- w pad)) (math.max 1 (- h frame.PANE-HEAD)))))

(fn list-rect [f]
  (let [(x y w h) (list-values f)] [x y w h]))

(fn nodes-of []
  "Gruppen (aufgeklappt) und Arten des Katalogs als Knoten des Baums; die Kennung einer Art ist ihr Wort der Datei."
  (let [nodes []]
    (each [_ group (ipairs (helpers.insert-groups))]
      (table.insert nodes {:id (.. "group." group.id) :label group.label :depth 0 :expanded true})
      (each [_ item (ipairs group.kinds)]
        (table.insert nodes {:id (.. "kind." item.kind) :label item.label :depth 1 :kind item.kind
                             :keywords item.keywords})))
    nodes))

(fn first-kind [tree]
  "Knotenindex der ersten sichtbaren Art (Zeilenfolge nach dem Filter), sonst 0."
  (accumulate [found 0 _ index (ipairs tree.present) &until (> found 0)]
    (if (. tree.nodes index :kind) index 0)))

(fn signature [nodes]
  (table.concat (icollect [_ node (ipairs nodes)] (.. node.id "=" node.label)) "\n"))

(fn listing-of [f]
  "Die Tabelle, die jede Auffrischung des Projekt-Docks neu anlegt (nach Anlegen, Umbenennen, Löschen)."
  (and f.tree f.tree.listings))

(fn open-stamp [f]
  "Der Stand der offenen Knotengruppen als Zahl (Ladegeneration und Revision, je Schritt keine Tabelle), oder nil, solange
  bei einer eine Befehlsgruppe offen ist (Zug)."
  (var sum 0)
  (var held false)
  (each [_ entry (ipairs (session-lib.entries f.session))]
    (let [doc entry.doc]
      (when (= doc.format :nodegroup)
        (when doc.group (set held true))
        ;; Auch Öffnen und Schließen zählen: Nach „Verwerfen“ gilt wieder die Platte.
        (set sum (+ sum (* 65537 (+ (or doc.generation 0) 1)) doc.revision)))))
  (if held nil sum))

(fn follow-project [f record]
  "Nach einer Auffrischung des Projekt-Docks oder einer Änderung in einem offenen Reiter die Knotengruppen neu lesen;
  die Liste baut nur bei geänderten Zeilen neu. Kein Takt über die Platte: je Schritt zwei Vergleiche. Während einer offenen
  Befehlsgruppe bleibt beides vorgemerkt (record behält den alten Stand): Gelesen würde sonst deren Zwischenstand."
  (let [listing (listing-of f)
        stamp (open-stamp f)]
    (when (and stamp (or (not= listing record.listing) (not= stamp record.stamp)))
      (set record.listing listing)
      (set record.stamp stamp)
      (let [nodes (nodes-of)
            sign (signature nodes)]
        (when (not= sign record.signature)
          (set record.signature sign)
          (search.set-nodes record.search nodes))))))

(fn build [f]
  "Baut die Knotenliste in den linken Bereich (einmal je Aufbau des Materialreiters)."
  (let [s (helpers.state f)]
    (when (not s.node-list)
      (data-tree.add-root :frame f.root f.routes)
      (let [nodes (nodes-of)
            record {:cancelled false :listing (listing-of f) :stamp (open-stamp f) :signature (signature nodes)}
            (x y w h) (table.unpack (list-rect f))]
        (set record.search
             (search.create {:parent (. f.pane-ids :scene-tree) :rect [x y w h] : nodes
                             :placeholder (t :app.material.node_list_search)
                             :font (. f.fonts :body) :size (metrics.get :font-body) :area [f.width f.height]
                             :foot false :focus false :mark false :icon false :drag true :twisty-symbol true
                             :on-open (fn [_record _index node]
                                        (when (and node node.kind) (helpers.add-node-centered f node.kind)))
                             ;; Tippen filtert; die erste sichtbare Art ist gewählt, Eingabe setzt sie ein.
                             :on-filter (fn [search-record _count]
                                          (let [index (first-kind search-record.tree)]
                                            (when (> index 0) (data-tree.select-node search-record.tree index))))
                             ;; Losgelassen außerhalb der Liste: über der Fläche ein Knoten an der Lage des Zeigers.
                             :on-drag (fn [_tree _index node]
                                        (when (and node node.kind)
                                          (let [(px py) (pointer-units.pointer-in-units)]
                                            (helpers.drop-node f node.kind px py))))}))
        (set record.rect [x y w h])
        (set s.node-list record)
        (when (and s.node-query (not= s.node-query ""))
          (search.set-query record.search s.node-query))))))

(fn remove [f]
  (let [s (helpers.state f)
        record s.node-list]
    (when record
      ;; Der Suchtext bleibt für den nächsten Aufbau (anderes Material, F5).
      (set s.node-query record.search.query)
      (when (engine.element? record.search.root) (search.remove record.search))
      (set s.node-list nil))))

(fn place [f]
  "Folgt dem linken Bereich (Teilerzug, Größenwechsel); legt nur bei geändertem Rechteck um."
  (let [record (record-of f)]
    (when (and record (root f))
      (let [(x y w h) (list-values f)
            old record.rect]
        (when (or (not old) (not= x (. old 1)) (not= y (. old 2)) (not= w (. old 3)) (not= h (. old 4)))
          (set record.rect [x y w h])
          (search.set-rect record.search x y w h))))))

(fn shown? [f]
  "Ob die Liste wirklich zu sehen ist: gebaut, nicht verborgen und der linke Bereich offen (Bereich „Seitenleiste“ an,
  auch im ablenkungsfreien Modus; sonst bekäme ein unsichtbares Feld den Fokus und Tippen legte Knoten an)."
  (let [id (root f)
        pane (and f.splitters (. f.splitters :main) (. f.splitters :main :first))]
    (and id (not (engine.element-hidden? id))
         (areas.visible? f.settings :sidebar)
         (or (not pane) (not (engine.element-hidden? pane)))
         true)))

(fn focus-search [f]
  "Strg+F im Materialreiter: Fokus ins Suchfeld, Text ganz markiert. Liefert true nur, wenn die Liste zu sehen ist;
  sonst gilt Strg+F wie ohne sie."
  (let [record (record-of f)]
    (when (shown? f)
      (let [field record.search.field.field]
        (engine.focus-element field)
        (engine.set-text-edit field 0 (length (or (engine.element-text field) "")))
        true))))

(fn step [f]
  "Escape im Suchfeld oder im Baum leert die Suche und gibt den Fokus an die Fläche; Escape in einem Zug aus der
  Liste bricht ihn ab (kein Knoten). Rechteck nachführen, wenn der Bereich sich ohne Umlegen des Materials änderte."
  (let [record (record-of f)]
    (when (and record (root f))
      (place f)
      (follow-project f record)
      (let [search-record record.search
            field search-record.field.field
            view search-record.tree.view]
        (for [index 1 (engine.ui-event-count)]
          (let [(kind target _related _button _x _y _dx _dy _wx _wy key) (engine.ui-event index)]
            (when (and (= kind :key) (= key KEY-ESCAPE))
              (if (data-view.dragging? view)
                  (data-view.cancel-drag view)
                  (or (= target field) (= target view.viewport))
                  (let [s (helpers.state f)
                        surface s.surface]
                    (search.clear search-record)
                    (when (and surface surface.hit (engine.element? surface.hit))
                      (engine.focus-element surface.hit)))))))))))

{: install : root : build : remove : place : step : focus-search : shown?}
