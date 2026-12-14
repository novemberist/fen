;; Katalog und Einfügen des Materialreiters: Hinzufügen-Menü, Suche, Vorlage „Nach Höhe mischen“, freie Stelle für
;; neue Knoten, Anlegen eines Knotens (Knopf, Menü, Doppelklick, Zug aus der Knotenliste). Aus editor_material.fnl
;; ausgegliedert (Grenze der lokalen Namen).
;; editor_material ruft install beim Laden; seine Helfer kommen über install (deps).
;;
;;   (insert.install {: state : frame : active-entry : group-doc? : label-of : message : rejected : carry-out
;;                    : plan-structure : measure-added : resting?})
;;   (insert.add-node f kind)  (insert.add-node-centered f kind)  (insert.open-add-menu f spot keyboard)
;;   (insert.open-search f query)  (insert.catalog-groups)  (insert.insert-groups accept-group)
(local engine (require :engine))
(local graph (require :ui_widgets_graph))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local mt (require :material_text))
(local mg (require :material_graph))
(local compiler (require :editor_material_compile))
(local catalog (require :material_nodes))
(local search-menu (require :ui_widgets_search_menu))
(local base-lib (require :editor_material_base))
(local menus (require :ui_widgets_menus))
(local inspector-ui (require :editor_material_inspector))
(local nodegroups (require :editor_material_nodegroups))
(local new-ui (require :editor_new))
(local {: t} (require :lang))
(local {: SURFACE} (require :editor_material_values))

;; Von install gesetzt (editor_material). F5 lädt beide Module neu und ruft install wieder.
(local deps {})
(fn state [f] (deps.state f))
(fn frame [] (deps.frame))
(fn active-entry [f] (deps.active-entry f))
(fn group-doc? [document] (deps.group-doc? document))
(fn label-of [prefix name] (deps.label-of prefix name))
(fn message [text] (deps.message text))
(fn rejected [reason] (deps.rejected reason))
(fn carry-out [f plan label] (deps.carry-out f plan label))
(fn plan-structure [f plan] (deps.plan-structure f plan))
(fn measure-added [s document id read] (deps.measure-added s document id read))
(fn resting? [f] (deps.resting? f))

(fn install [helpers]
  (each [k v (pairs helpers)] (tset deps k v)))

(fn kind-label [spec]
  (label-of "kind" spec.kind))

(fn catalog-groups []
  "Die Gruppen des Katalogs mit ihren Arten in Menüfolge: eine Quelle für Hinzufügen-Menü, Suche und Knotenliste
  (eine Liste, drei Ansichten)."
  (let [entry (active-entry (frame))
        ;; In einer Gruppe fehlen die Arten, die add-node dort ablehnt (Parameter, Schalter …), dieselbe
        ;; Regel wie Leser und Befehle (material_text.format-node-problem).
        allowed? (fn [kind]
                   (or (not (and entry (group-doc? entry.doc.data)))
                       (not (mt.format-node-problem :nodegroup {:key "n" :node-kind kind :parts []}))))
        list (icollect [_ group (ipairs catalog.GROUPS)]
               (let [kinds (icollect [_ spec (ipairs (catalog.in-group group))]
                             ;; Gefunden auch über das Wort der Datei (perlin, wood-grain) und die Gruppe.
                             (when (allowed? spec.kind)
                               {:kind spec.kind :label (kind-label spec) :keywords (.. spec.kind " " (label-of "group" group))}))]
                 (when (> (length kinds) 0) {:id group :label (label-of "group" group) : kinds})))]
    ;; In einer Knotengruppe zuerst ihre Ein- und Ausgänge (Godot: „Input“/„Output“ der Gruppe).
    (when (and entry (group-doc? entry.doc.data))
      (table.insert list 1 {:id "group_io" :label (label-of "group" "group_io")
                            :kinds (icollect [_ kind (ipairs ["group-input" "group-output"])]
                                     {: kind :label (label-of "kind" kind)
                                      :keywords (.. kind " " (label-of "group" "group_io"))})}))
    list))

(fn call-target [kind]
  "Der Pfad hinter der Kennung `nodegroup:<Pfad>` (Eintrag des Abschnitts „Knotengruppen“), sonst nil."
  (and (= (type kind) :string) (kind:match "^nodegroup:(.+)$")))

(local HEIGHT-BLEND-PATH "materials/groups/height_blend")
(local HEIGHT-BLEND-SOURCE (.. "assets/" HEIGHT-BLEND-PATH ".nodegroup"))
(local height-blend-text (base-lib.read-at HEIGHT-BLEND-SOURCE))
(local height-blend
  (when height-blend-text
    (let [(document) (mt.read-text height-blend-text HEIGHT-BLEND-SOURCE {:format :nodegroup})]
      (when document (nodegroups.interface document HEIGHT-BLEND-SOURCE)))))

(fn height-blend-copy? [path]
  (when (and height-blend-text (or (= path (.. HEIGHT-BLEND-PATH ".nodegroup"))
                                   (path:match "^materials/groups/height_blend%-%d+%.nodegroup$")))
    (let [file (engine.workspace-file path)
          info (and file (engine.file-info file))]
      (and (= (?. info :kind) :file) (= info.size (length height-blend-text))
           (= (base-lib.read-at file) height-blend-text)))))

(fn insert-kind [f kind insert]
  "Ein Vorlageneintrag wird vor dem normalen Einfügen zum Projektaufruf. Fremde Dateien belegen nur ihren Namen."
  (if (not= kind :height-blend) (insert f kind)
      (let [entry (active-entry f)]
        (when (and entry height-blend (engine.workspace-directory))
          (var path nil)
          (var made nil)
          (var problem nil)
          (for [number 1 100 &until (or path problem)]
            (let [candidate (.. HEIGHT-BLEND-PATH (if (= number 1) "" (.. "-" number)) ".nodegroup")]
              (if (height-blend-copy? candidate) (set path candidate)
                  (not (or (session-lib.find-entry f.session candidate) (new-ui.exists? candidate)))
                  (let [(created reason taken) (new-ui.create-only candidate height-blend-text)]
                    (if created (do (set made created) (set path candidate))
                        (and taken (height-blend-copy? candidate)) (set path candidate)
                        (not taken) (set problem reason))))))
          (if path
              (let [id (insert f (.. "nodegroup:" path))]
                (when made
                  (if id (new-ui.refresh-project f) (new-ui.discard-created made)))
                id)
              (rejected (or problem (t :app.new.exists {:path HEIGHT-BLEND-PATH}))))))))

(fn insert-groups [accept-group]
  "Katalog und danach „Knotengruppen“ für Hinzufügen-Menü, Suche und Liste. accept-group filtert nur die Knotengruppen."
  (var offered-copy false)
  (let [list (catalog-groups)
        f (frame)
        entry (active-entry f)
        label (label-of "group" "nodegroups")
        kinds (icollect [_ item (ipairs (if entry (nodegroups.insertable f entry) []))]
                (let [copy (height-blend-copy? item.path)]
                  (when copy (set offered-copy true))
                  (when (or (not accept-group) (accept-group item))
                    {:kind (.. "nodegroup:" item.path) :label item.title
                     :keywords (.. item.path " " label (if copy " Höhe Height Blend" ""))})))]
    (when (and entry height-blend (engine.workspace-directory) (not offered-copy)
               (not (height-blend-copy? entry.path)) (or (not accept-group) (accept-group height-blend)))
      (table.insert kinds 1 {:kind :height-blend :label height-blend.title :keywords (.. label " Höhe Height Blend")}))
    (when (> (length kinds) 0)
      (table.insert list {:id "nodegroups" : label : kinds}))
    list))

(fn add-menu-items [groups]
  "Das Hinzufügen-Menü wie Umschalt+A in Blender: oben „Suchen …“, darunter je Gruppe des Katalogs ein Untermenü mit
  ihren Arten (groups wie insert-groups). Rechtsklick, Umschalt+A und der Knopf der Leiste zeigen dasselbe."
  (let [items [{:id "search" :label (t :app.material.add_search) :symbol "search"} {:separator true}]]
    (each [_ group (ipairs groups)]
      (table.insert items {:id (.. "group." group.id) :label group.label
                           :items (icollect [_ item (ipairs group.kinds)] {:id item.kind :label item.label})}))
    items))

(fn search-items [groups]
  "Dieselben Arten für die Suche: Kopfzeile je Gruppe, gefunden auch über das Wort der Datei (perlin, wood-grain)."
  (let [items []]
    (each [_ group (ipairs groups)]
      (table.insert items {:id (.. "group." group.id) :label group.label :header true})
      (each [_ item (ipairs group.kinds)]
        ;; Die Kopfzeile nennt die Gruppe; gefunden wird sie trotzdem (Schlüsselwort).
        (table.insert items {:id item.kind :label item.label :keywords item.keywords})))
    items))

(fn open-search [f query]
  "Die Suche über den ganzen Katalog an der Stelle des Menüs; query ist das schon Getippte. Aus dem Menü nimmt sie dessen
  Einträge: je Öffnen liest der Editor die Knotengruppen einmal, frisch beim nächsten."
  (let [s (state f)
        groups (or s.add-groups (insert-groups))
        spot (or s.add-spot {:x 0 :y 0})]
    (set s.add-menu nil)
    (set s.add-groups nil)
    (set s.add-search (search-menu.open {:rect [spot.x spot.y 0 0] :area [f.width f.height] :items (search-items groups)
                                         :placeholder (t :w.search_menu.placeholder) :query query
                                         :font (. f.fonts :body) :size (metrics.get :font-body)
                                         :on-action "material-new"}))))

(fn open-add-menu [f spot keyboard]
  "Das Hinzufügen-Menü an der Stelle spot ({:x :y :world-x :world-y}); der neue Knoten entsteht bei world-x/-y.
  keyboard: über Umschalt+A geöffnet (erste Zeile gewählt, wie ein Menü über die Tastatur)."
  (let [s (state f)]
    (set s.add-at [spot.world-x spot.world-y])
    (set s.wire-pending nil)
    (set s.add-free true)
    (set s.add-spot {:x spot.x :y spot.y})
    (set s.add-search nil)
    (set s.add-groups (insert-groups))
    (set s.add-menu (menus.context {:point [spot.x spot.y] :area [f.width f.height] :items (add-menu-items s.add-groups)
                                    :font (. f.fonts :body) :size (metrics.get :font-body)
                                    :keyboard keyboard :on-action "material-new" :on-type "material-typed"}))))

;; Luft zwischen einem neuen Knoten und den anderen, Rasterschritt der Suche nach einer freien Stelle
;; und wie weit sie sucht (Schritte je Richtung).
(local PLACE-GAP 16)
(local PLACE-STEP 16)
(local PLACE-RINGS 48)

(fn overlaps? [boxes x y w h]
  (accumulate [hit false _ [bx by bw bh] (ipairs boxes) &until hit]
    (and (< x (+ bx bw PLACE-GAP)) (< bx (+ x w PLACE-GAP)) (< y (+ by bh PLACE-GAP)) (< by (+ y h PLACE-GAP)))))

(fn fits-somewhere? [w h seen]
  "Ob ein Kasten w × h überhaupt ganz in die sichtbare Weltfläche passt (sonst bleibt eine freie Stelle, wie sie ist)."
  (let [[_ _ sw sh] seen] (and (<= w sw) (<= h sh))))

(fn free-spot [boxes x y w h left-of seen]
  "Linke obere Ecke für einen Kasten w × h nahe x y, der keinen Kasten aus boxes (die Hülle eines Knotens samt
  Vorschaufenster) mit PLACE-GAP Luft berührt. Gesucht wird in Rasterschritten um die Stelle: zuerst ganz in der
  sichtbaren Weltfläche seen ([x y w h]) und links von left-of (der Oberfläche, dorthin führen die Kabel), dann ganz
  sichtbar, dann überall; ohne freie Stelle im Umkreis bleibt x y. Die Stelle selbst gilt nur, wenn sie frei und
  (mit seen) ganz sichtbar ist (sonst landete ein Bildknoten links neben einer Oberfläche am Rand außer Sicht)."
  (if (and (not (overlaps? boxes x y w h))
           (or (not seen) (not (fits-somewhere? w h seen))
               (let [[sx sy sw sh] seen]
                 (and (>= x sx) (>= y sy) (<= (+ x w) (+ sx sw)) (<= (+ y h) (+ sy sh))))))
      (values x y)
      (let [best [nil nil nil]
            [sx sy sw sh] (or seen [-1e9 -1e9 2e9 2e9])]
        (for [ring 1 PLACE-RINGS &until (. best 1)]
          (for [i (- ring) ring]
            (for [j (- ring) ring]
              (when (or (= (math.abs i) ring) (= (math.abs j) ring))
                (let [cx (+ x (* i PLACE-STEP))
                      cy (+ y (* j PLACE-STEP))
                      d (+ (* i i) (* j j))]
                  (when (not (overlaps? boxes cx cy w h))
                    (let [inside (and (>= cx sx) (>= cy sy) (<= (+ cx w) (+ sx sw)) (<= (+ cy h) (+ sy sh)))
                          tier (if (and inside left-of (<= (+ cx w PLACE-GAP) left-of)) 1 inside 2 3)
                          old (. best tier)]
                      (when (or (not old) (< d (. old 3))) (tset best tier [cx cy d])))))))))
        (let [spot (or (. best 1) (. best 2) (. best 3))]
          (if spot (values (. spot 1) (. spot 2)) (values x y))))))

(fn spot-of [data node]
  "Lage eines Knotens der Fläche, wie sie mit data (Plan nach plan-structure) gilt: die festgeschriebene vor der gezeigten."
  (let [spot (mt.value-at data "layout" node.id)]
    (if (and (= (type spot) :table) (= (length spot) 2)) (values (. spot 1) (. spot 2))
        (values node.x node.y))))

(fn boxes-of [data model]
  "Die Kästen der Fläche, wie sie mit data liegen."
  (icollect [_ node (ipairs model.nodes)]
    (let [(x y) (spot-of data node)]
      [x y node.w node.h])))

(fn place-added [f plan kind target spot]
  "Legt den Knoten im Plan an: Art, Pfad des Aufrufs und Lage. spot: {:x :y :free}. Liefert die Kennung und nil oder den
  Grund des ersten abgelehnten Befehls."
  (let [s (state f)
        data plan.doc.data
        ;; Der Name erst nach der Übernahme des Elternmaterials (sonst träfe er einen übernommenen Knoten).
        id (mg.new-id data kind)
        commands [{:do :add-node : id : kind}]]
    (when target (table.insert commands {:do :set-field :line (.. "node " id) :field "path" :value target}))
    (table.insert commands {:do :set-field :line "layout" :field id :value [(math.floor spot.x) (math.floor spot.y)]})
    (let [refused (compiler.try-all plan commands)
          model (and s.surface s.surface.model)
          node (and model (not refused) (measure-added s data id (base-lib.group-reader f)))]
      (values id
              (or refused
                  (when node
                    (let [x (- spot.x (/ node.w 2))
                          y (- spot.y (/ node.h 2))
                          surface (. model.by-id SURFACE)
                          left (and surface (pick-values 1 (spot-of data surface)))
                          (vx vy vw vh) (engine.element-rect s.surface.view)
                          (x0 y0) (graph.world-at s.surface vx vy)
                          (x1 y1) (graph.world-at s.surface (+ vx vw -1) (+ vy vh -1))
                          seen (and x0 x1 [x0 y0 (- x1 x0) (- y1 y0)])
                          (px py) (if spot.free (free-spot (boxes-of data model) x y node.w node.h left seen) (values x y))]
                      (compiler.try-all plan [{:do :set-field :line "layout" :field id
                                               :value [(math.floor (+ px 0.5)) (math.floor (+ py 0.5))]}]))))))))

(fn add-catalog-node [f kind]
  "Ein Knoten der Art kind, gewählt, ein Schritt (Gruppe aus node und layout); `nodegroup:<Pfad>` ist ein Aufruf dieser
  Gruppe. s.add-at ist die Stelle, auf der die
  Mitte des Knotens liegen soll; mit s.add-free weicht er in
  Rasterschritten auf die nächste freie Stelle aus, bevorzugt links der Oberfläche (Doppelklick, Knopf, Menü; ein Zug
  legt genau unter den Zeiger). Die Größe kennt erst die Fläche: Sie misst den Knoten des Plans, dann folgt die
  endgültige Lage im selben Schritt. Alles läuft an einer Kopie; das Dokument bekommt nur die fertige Folge."
  (let [s (state f) entry (active-entry f)
        target (call-target kind)
        kind (if target "nodegroup" kind)
        problem (and entry target (nodegroups.call-problem f entry target))]
    (when problem (message problem))
    (when (and entry (not problem) (. catalog.by-kind kind))
      (let [[x y] (or s.add-at [0 0])
            spot {: x : y :free s.add-free}
            _ (set s.add-free nil)
            plan (compiler.plan entry)
            structure (plan-structure f plan)
            (id refused) (if structure (values nil structure) (place-added f plan kind target spot))
            reason (or refused (carry-out f plan (t :app.material.add)))]
        (if reason (do (rejected reason) nil)
            (do
              (set s.selected id)
              (graph.select s.surface id)
              (inspector-ui.update-inspector f)
              id))))))

(fn add-node [f kind]
  (let [s (state f)]
    (set s.add-menu nil)
    (set s.add-search nil)
    (insert-kind f kind add-catalog-node)))

(fn add-node-at [f kind wx wy free]
  "Ein Knoten der Art kind mit der Mitte an der Lage wx wy der Fläche (free: ausweichen), gewählt, ein Schritt."
  (let [s (state f)]
    (when (and s.surface wx wy)
      (set s.add-at [wx wy])
      (set s.add-free free)
      (add-node f kind)
      true)))

(fn add-node-centered [f kind]
  "(Doppelklick oder Eingabe in der Knotenliste): ein Knoten mitten in der sichtbaren Fläche, ausweichend wie
  der Knopf „Hinzufügen“."
  (let [s (state f)
        record s.surface]
    (when record
      (let [(vx vy vw vh) (engine.element-rect (. record :view))]
        (let [(wx wy) (graph.world-at record (+ vx (/ vw 2)) (+ vy (/ vh 2)))]
          (add-node-at f kind wx wy true))))))

(fn inside-element? [element ancestor]
  (var current element)
  (var found false)
  (for [_ 1 64 &until (or found (not current))]
    (if (= current ancestor) (set found true) (set current (engine.element-parent current))))
  found)

(fn drop-node [f kind x y]
  "Zug einer Art aus der Knotenliste, losgelassen bei x y (Einheiten der Oberfläche). Liegt dort die Fläche
  selbst (Element unter dem Zeiger in der Wurzel des Materials, Ort in der Ansicht unter der Leiste; kein Menü, kein
  Fenster darüber), entsteht der Knoten mit der Mitte unter dem Zeiger (`graph.world-at`), ohne Ausweichen; sonst, bei
  verdeckter Mitte nichts. Ein gelöster Reiter im Editorfenster nimmt ihn an."
  (let [s (state f)]
    (when (and s.surface (not (resting? f))
               (inside-element? (engine.hovered-element) s.root))
      (let [(wx wy) (graph.world-at s.surface x y)]
        (add-node-at f kind wx wy false)))))

{: install : catalog-groups : insert-groups : insert-kind : call-target : open-search : open-add-menu : free-spot
 : spot-of : boxes-of : add-node : add-node-at : add-node-centered : drop-node}
