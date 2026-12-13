;; Knotenfläche, gemeinsam für Materialeditor (Rezepte, Programme) und Animationseditor (Zustände). Eine Fläche
;; mit Verschieben und Zoomstufen, Knoten mit Titel und benannten Anschlüssen, Kabel, Ziehen von Knoten, Verbinden und
;; Lösen, Auswahl, Rechteckauswahl, Löschen, Anordnung auf Knopf. Sie kennt keine Materialien und keine Zustände und
;; ändert nie selbst Knoten oder Kanten: Jede Änderung ist ein Rückruf, der Aufrufer schreibt seinen Text und reicht den
;; neuen Stand mit set-graph herein. Rückgängig liegt deshalb beim Aufrufer. Nur Lagen und Ansicht gehören der Fläche.
;;
;;   (local graph (require :ui_widgets_graph))
;;   (graph.add-root :haupt root routes)
;;   (local g (graph.create {:parent root :rect [0 0 800 600] :graph daten :positions lagen
;;                           :can-connect "darf" :on-connect "verbunden" :on-disconnect "geloest"
;;                           :on-delete "geloescht" :on-move "versetzt" :on-select "gewaehlt"}))
;;   (graph.set-graph g neue-daten)
;;
;; Rückrufe sind Namen aus der Tabelle des Schritts (F5), alle mit (eintrag daten):
;;   :on-connect    {:from {:node :port} :to {:node :port} :replaces Kante|nil :moved Kante|nil}, ein Schritt der
;;                  Geschichte; :replaces saß bisher am Eingang, :moved ist das abgehobene Kabel
;;   :on-disconnect Kante (Quelldaten aus dem Graphen)
;;   :on-connect-empty {:from {:node :port} :x :y :world-x :world-y}: ein neues Kabel von einem Ausgang (oder Griff),
;;                  in der Ansicht auf freier Fläche losgelassen (kein Ziel, kein abgehobenes Kabel); nur mit der
;;                  Option, sonst geschieht dort nichts (wie Godots GraphEdit connection_to_empty)
;;   :on-connect-empty-input {:to {:node :port} :x :y :world-x :world-y}: ein neues Kabel von einem freien Eingang, in
;;                  der Ansicht auf freier Fläche losgelassen (ein abgehobenes Kabel bleibt :on-disconnect);
;;                  nur mit der Option
;;   :on-delete    {:nodes [Namen] :edges [Kanten]}
;;   :on-move       [{:id :x :y}] beim Loslassen; Lagen sind Editorzustand, kein Schritt der Geschichte
;;   :on-arrange    nil: „Anordnen“ hat alle Lagen verworfen
;;   :on-select     {:nodes [Namen] :edges [Kanten] :programmatic :row :row-node} (true: nur set-graph/select, keine
;;                  Eingabe; :row: Zeile aus :rows des Knotens :row-node unter dem Druck, nur ab :detail-zoom; nicht zu
;;                  verwechseln mit :row von :on-context, dem Eingang der Wertzeile)
;;   :on-activate   {:kind :node :id :row} beim Doppelklick; {:kind :node :id :symbol true} beim Klick auf das Symbol im
;;                  Titel (:title-symbol am Knoten, 8d-5a); {:kind :node :id :key true} bei Eingabe auf genau einem gewählten
;;                  Knoten, nur mit der Option :activate-key
;;   :on-context    {:kind :node|:edge|:port|:canvas :id :edge :port :row :x :y :world-x :world-y} bei Rechtsklick;
;;                  :row ist der Eingang, dessen Wertzeile unter dem Zeiger liegt (Zurücksetzen je Feld)
;;   :on-view       {:zoom :zoom-exact :pan-x :pan-y} nach Verschieben oder Zoom (Stufe, stufenloser Faktor, Lage)
;;   :on-reject     Grund (Text), wenn ein Kabel nicht abgelegt werden darf
;;   :on-add        {:x :y :world-x :world-y} bei Umschalt+A (Knoten hinzufügen) und mit :add-label (Text des Knopfs,
;;                  :add-symbol davor) beim Knopf der Leiste
;;                  ({:button true}, x y die linke untere Ecke des Knopfs, world die Mitte der Ansicht); das Menü baut der
;;                  Aufrufer
;;   :on-value      {:node :port :value :phase}, Zug am Wert einer Zeile: :begin, je Änderung :change, dann :end oder
;;                  :cancel (:value ist dann wieder der Anfangswert); der Aufrufer schreibt und klammert eine Gruppe
;;   :on-value-pick {:node :port :value}, Klick auf das Farbfeld oder das Wort einer Zeile; die Wahl öffnet der Aufrufer
;;   :window-node   beschränkt Fenstergesten auf den Knoten dieser Kennung (ohne Angabe alle Fenster)
;;   :on-window     {:node :dx :dy} Zug oder {:node :wheel} Rad im freien Fenster eines Knotens
;;   :on-resize     {:node :w :h} beim Loslassen der Ecke rechts unten; Escape bricht ab
;;   :on-strip      {:node :id} Klick auf einen Schalter der Zeile über dem Fenster
;;   :on-raster     {:on} nach dem Schalter „Raster“ der Leiste (der Aufrufer merkt die Einstellung); „Am Raster
;;                  ausrichten“ meldet die versetzten Knoten mit :on-move wie ein Zug
;; Prüfungen, die vorher fragen und (true) oder (false "Grund") liefern; ohne Angabe gilt nur die eingebaute Prüfung:
;;   :can-connect {:from :to :replaces}, einmal je neuem Ziel; :can-delete {:nodes :edges}
;; Maße und Stufen: ui_graph_model.fnl. Zeichnen: ui_widgets_graph_draw.fnl.
(local engine (require :engine))
(local bit (require :bit))
(local ui (require :ui))
(local actions (require :actions))
(local widgets (require :ui_widgets))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local window-bar (require :ui_widgets_window_bar))
(local metrics (require :ui_metrics))
(local model (require :ui_graph_model))
(local pointer-units (require :ui_pointer_units))
(local painter (require :ui_widgets_graph_draw))
(local widgets-theme (require :ui_widgets_theme))
(local {: t} (require :lang))

;; Fennel kennt kein cond; dieses Makro schreibt eine Bedingungsfolge als verschachteltes if (nur Übersetzung).
(macro cond [...]
  (let [forms [...]]
    (fn build [index]
      (if (> index (length forms))
          nil
          (if (= (- (length forms) index) 0)
              (. forms index)
              `(if ,(. forms index) ,(. forms (+ index 1)) ,(build (+ index 2))))))
    (build 1)))

;; Leiste über der Fläche (Zoom, Anordnen, Einpassen): Höhe und Innenabstände wie die übrigen Leisten über Dokumenten
;; (Gestaltungssystem): `:toolbar-height`, Knöpfe in `:button-height` mittig, links `:padding`, dazwischen `:gap`.
(fn bar-height [] (metrics.get :toolbar-height))

(fn symbol-bar? []
  "Im Standardthema (Editor) trägt die Leiste Symbolknöpfe wie die
  übrigen Leisten über Dokumenten; andere Themen behalten die Textknöpfe (Bilder bitgleich)."
  ((. (require :ui_theme) :standard?)))

(fn bar-parts [x y w add-width raster]
  "Rechtecke der Leiste (Anordnen, Einpassen, Zoom) für die Leiste mit der linken oberen Ecke x, y und der Breite w.
  Eine Leistenrolle: flache Werkzeugknöpfe vorn ab `:padding`. Im Standardthema sind es Symbolknöpfe in
  `:toolbar-button-width` und die Zoomangabe steht rechts am Rand wie in Blender und Unreal; sonst Textknöpfe mit der
  Zoomangabe gedämpft dahinter." (let [symbols (symbol-bar?)
        ;; Symbolknöpfe quadratisch in `:toolbar-button-width` (4 dp Luft in der Leiste).
        h (if symbols (metrics.get :toolbar-button-width) (metrics.get :button-height))
        top (+ y (math.floor (/ (- (bar-height) h) 2)))
        bw (if symbols (metrics.get :toolbar-button-width) 78)
        ;; Knopf „Hinzufügen“ (Materialgraph, :add-label) vorn wie das Menü „Add“ der Kopfzeile in Blender.
        add (+ x (metrics.get :padding))
        arrange (if add-width (+ add add-width (metrics.get :gap)) (+ x (metrics.get :padding)))
        fit (+ arrange bw (metrics.get :gap))
        ;; Raster (nur mit der Option :raster): Schalter und „Am Raster ausrichten“ hinter Einpassen, wie das
        ;; Einrasten in der Kopfzeile von Blender und Unreal.
        grid (+ fit bw (metrics.get :gap))
        align (+ grid bw (metrics.get :gap))
        last (if raster (+ align bw) (+ fit bw))]
    {:add (and add-width [add top add-width h])
     :arrange [arrange top bw h]
     :fit [fit top bw h]
     :raster [grid top bw h]
     :align [align top bw h]
     :zoom (if symbols
               [(math.max (+ last (metrics.get :padding)) (- (+ x (or w 0)) (metrics.get :padding) 48)) top 48 h]
               [(+ last (if raster 0 (- 78 bw)) (metrics.get :padding)) top 48 h])}))
(fn zoom-rect [rect]
  "Rechteck der Zoomangabe: im Standardthema senkrecht mittig in der Leiste (`ui_typo.line-rect`; `:align-y` wirkt in
  der freien Wurzel nicht, die Angabe stünde 6 dp über der Mitte der Knöpfe), sonst das Knopfrechteck."
  (if (symbol-bar?)
      (let [(x y w h) (table.unpack rect)]
        [((. (require :ui_typo) :line-rect) x y w h (metrics.get :font-body))])
      rect))

(local CONTENT 40000)
(local PORT-SLOP 7)
(local PAN-STEP 40)
(local START-PAN 16)
(local KEY-ESCAPE 41)
(local KEY-BACKSPACE 42)
(local KEY-DELETE 76)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-A 4)
(local KEY-RETURN 40)
(local KEY-KP-ENTER 88)
(local KEY-MINUS 45)
(local KEY-PLUS 46)
(local KEY-KP-MINUS 86)
(local KEY-KP-PLUS 87)

(fn mods []
  (or (actions.modifiers) 0))

(fn ctrl? [] (= 1 (bit.band (mods) 1)))

(fn shift? [] (= 2 (bit.band (mods) 2)))

(fn call [record name data callbacks]
  "Ruft den Rückruf des Namens record[name]; liefert dessen Werte."
  (let [callback (and callbacks (. record name) (. callbacks (. record name)))]
    (when callback (callback record data))))

(fn unit-scale []
  "Bildpunkte je Einheit der Elementrechtecke; die Knotenfläche und ihre Ereignisse stehen in dieser Einheit."
  (pointer-units.unit-scale))

(fn local-of [record x y]
  "Ereignisort (Einheit der Oberfläche) → relativ zur Ansicht."
  (let [(vx vy) (engine.element-rect record.view)]
    (values (- x vx) (- y vy))))

(fn world-of [record x y]
  (let [(sx sy) (local-of record x y)]
    (model.to-world record.model sx sy)))

(fn slop-world [record]
  (/ PORT-SLOP (model.zoom-of record.model)))

(fn measure-of [record]
  "Maß eines Texts bei Zoom 100 %. Dieselbe Schrift wie die Zeichnung bei 100 % (`painter.ui-font-of`; die Schriften
  liegen nach Pixelgröße im Vorrat, nicht nach Stufe)."
  (let [size (or record.font-size (metrics.get :font-body))
        (font _) (painter.ui-font-of record)]
    (fn [text] (engine.text-width text size font))))

(fn outer-shift [record]
  "Summe der Bildläufe äußerer Rollbereiche. Das sichtbare Rechteck der Ansicht enthält sie schon (die Elementleser
  addieren den Versatz), die Zeichnung bekommt ihn über die Uniform ihrer Vorfahren ein zweites Mal. Ohne Abzug läge
  sie um diesen Betrag neben den Treffern, sobald die Fläche in einem äußeren Rollbereich steckt."
  (var x 0)
  (var y 0)
  (var current (engine.element-parent record.view))
  (for [_ 1 (engine.element-count) &until (not current)]
    (when (engine.element-scroll? current)
      (set x (+ x (engine.element-scroll-x current)))
      (set y (+ y (engine.element-scroll-y current))))
    (set current (engine.element-parent current)))
  (values x y))

(fn apply-view [record]
  "Bildlauf nach der Verschiebung: nur Uniform, solange die Basis passt; sonst einmal neu aufnehmen."
  (let [(sx sy rebased) (model.view-scroll record.model)
        (vx vy) (engine.element-rect record.view)
        (ox oy) (outer-shift record)]
    (engine.set-element-scroll record.view (math.floor (+ 0.5 (- sx vx ox))) (math.floor (+ 0.5 (- sy vy oy))))
    (when (and record.raster-on (or rebased (not (painter.grid-covers? record))))
      (set record.dirty-grid true))
    (when rebased
      (set record.dirty-rest true)
      (set record.dirty-live true)
      (set record.dirty-over true))))

(fn update-zoom-label [record]
  (when record.zoom-label
    (engine.set-element-text record.zoom-label
                             (t :w.graph.zoom {:n (math.floor (+ 0.5 (* 100 (model.zoom-of record.model))))}))))

(fn view-changed [record]
  (apply-view record)
  (set record.view-dirty true))

(fn redraw-all [record]
  (when record.raster-on (set record.dirty-grid true))
  (set record.dirty-rest true)
  (set record.dirty-live true)
  (set record.dirty-over true))

;; Hinweis an Zeilen und Schaltern: erst nach dieser Zahl von Bildern unter dem Zeiger (wie Godots
;; Verzögerung der Tooltips, 0,5 s), damit er beim Überstreichen der Schalter nicht springt.
(local TIP-DELAY 30)

(fn drop-tip [record]
  "Nimmt den Hinweis einer Zeile oder eines Schalters zurück (beim Beginn eines Zugs: Er bliebe sonst stehen)."
  ;; Die Fläche eines Schalters (hover-cell) kann ohne Hinweis stehen: Sie folgt der Schwenkung nicht, der Hinweis schon.
  (when (or record.hover-tip record.hover-cell)
    (set record.hover-tip nil)
    (set record.hover-cell nil)
    (set record.hover-tip-node nil)
    (set record.hover-tip-shown false)
    (set record.dirty-over true)))

(fn say [record text]
  "Meldung unten links (ein Grund, warum etwas nicht geht); leer blendet sie aus."
  (when (engine.element? record.status)
    (engine.set-element-text record.status (or text ""))
    (engine.set-element-hidden record.status (or (= text nil) (= text "")))))

;; --- Hineinreichen ---

(fn set-graph [record graph positions]
  "Neuer Stand aus der Textquelle. Lagen (außer positions), Auswahl und Ansicht bleiben über die Namen."
  (model.set-graph record.model graph (measure-of record) positions)
  (set record.has-groups false)
  (each [_ node (ipairs record.model.nodes)]
    (when node.group (set record.has-groups true)))
  (set record.has-hints false)
  (set record.hover-edge nil)
  (set record.hover-tip nil)
  (set record.hover-cell nil)
  ;; Hinweise unter einem ruhenden Zeiger gelten für den neuen Stand.
  (set record.hover-tip-shown false)
  (set record.tip-zoom nil)
  (each [_ edge (ipairs record.model.edges)]
    (when edge.source.hint (set record.has-hints true)))
  ;; Hinweise an Zeilen (:rows) und Schaltern (:strip) eines Knotens.
  (set record.node-hints false)
  (each [_ node (ipairs record.model.nodes)]
    (each [_ list (ipairs [(or node.rows []) (or node.strip [])])]
      (each [_ item (ipairs list)]
        (when item.hint (set record.node-hints true))))
    (when (and node.title-symbol node.title-symbol.hint) (set record.node-hints true))
    ;; Grund am Knoten (:fault), Grundzeile eines Fehlerknotens, Bildzeile mit Hinweis.
    (when (or node.fault-tip node.error-tip node.preview-tip) (set record.node-hints true)))
  (set record.wire nil)
  (set record.marquee nil)
  (set record.mode nil)
  (set record.press nil)
  (set record.hover-node nil)
  (set record.hover-port nil)
  (set record.hover-focus nil)
  (set record.flashes [])
  (set record.model.live nil)
  (set record.select-dirty true)
  ;; Die Meldung nach set-graph kommt nicht von einer Eingabe (:programmatic).
  (set record.select-quiet true)
  (redraw-all record)
  record)

(fn set-active [record ids]
  "Hervorgehobene Knoten (etwa der laufende Zustand): nur die Überlagerung wird neu aufgenommen."
  (set record.active {})
  (each [_ id (ipairs (or ids []))] (tset record.active id true))
  (set record.dirty-over true)
  record)

(fn row-hit [record node wx wy]
  "Die Zeile aus :rows unter dem Ort als {:node :row}, nur wenn sie gezeichnet ist (ab :detail-zoom; darunter ist der
  Kasten nur ein Titel, ein Klick wählt den Knoten)."
  (let [row (and node (>= (model.zoom-of record.model) (or record.detail-zoom 0)) (model.row-at node wx wy))]
    (when row {:node node.id : row})))

(fn set-row-mark [record id row]
  "Markiert die Zeile row (aus :rows) im Kasten id in der Überlagerung (Dialogreiter: die gewählte Befehlszeile); nil
  nimmt die Marke. Nur bei einer Änderung wird die Überlagerung neu aufgenommen."
  (let [old record.row-mark]
    (when (not (and old id (= old.id id) (= old.row row)) )
      (when (or old id)
        (set record.row-mark (if (and id row) {: id : row} nil))
        (set record.dirty-over true))))
  record)

(fn set-input-mark [record id port-id]
  "Markiert den Eingang port-id im Kasten id in der Überlagerung (etwa Ziel eines Bilds aus dem Projekt-Dock), in
  derselben Form wie set-row-mark; nil nimmt die Marke. Nur bei einer Änderung wird die Überlagerung neu aufgenommen."
  (let [old record.input-mark]
    (when (not (and old id (= old.id id) (= old.port port-id)))
      (when (or old id)
        (set record.input-mark (if (and id port-id) {: id :port port-id} nil))
        (set record.dirty-over true))))
  record)

(fn flash [record from to]
  "Ein Übergang, den eine Vorschau gerade nimmt (Option :emphasis): alle Kanten von `from` nach `to` leuchten in der
  Akzentfarbe auf und klingen in 0,5 s ab (30 Schritte). Nur die Überlagerung wird neu aufgenommen. Liefert, ob es eine
  solche Kante gibt."
  (var found false)
  (each [_ edge (ipairs record.model.edges)]
    (when (and (= edge.from from) (= edge.to to))
      (set found true)
      (var known nil)
      (each [_ shot (ipairs record.flashes)] (when (= shot.edge edge) (set known shot)))
      (if known
          (set known.left painter.FLASH-STEPS)
          (table.insert record.flashes {: edge :left painter.FLASH-STEPS}))))
  (when found (set record.dirty-over true))
  found)

(fn set-shares [record shares]
  "Anteile je Knoten (Name → 0 bis 1, nil: keiner) als leiser Balken im Titel, etwa das Gewicht eines Knotens in
  einer laufenden Vorschau. Nur die Überlagerung wird neu aufgenommen, und nur, wenn sich ein Anteil geändert hat."
  (let [old (or record.shares {})]
    (var changed false)
    (each [id value (pairs (or shares {}))]
      (when (not= (. old id) value) (set changed true)))
    (each [id value (pairs old)]
      (when (not= (. (or shares {}) id) value) (set changed true)))
    (when changed
      (set record.shares (or shares {}))
      (set record.dirty-over true))
    changed))

(fn fit-around [record w h]
  "Einpassen mit einer freigehaltenen Ecke rechts unten (set-reserve, etwa ein Fenster des Aufrufers über der Fläche):
  Liegt der eingepasste Inhalt unter der Ecke, passt er links daneben oder darüber ein, je nachdem, was größer zeigt.
  Das Einpassen ist stufenlos; verglichen wird der Faktor, nicht die Stufe der Leiter."
  (let [m record.model
        [rw rh] (or record.reserve [0 0])]
    (model.fit m w h)
    (when (and (> rw 0) (> rh 0))
      (let [(x0 y0 x1 y1) (model.bounds m)]
        (when x0
          (let [(sx1 sy1) (model.to-screen m x1 y1)]
            (when (and (> sx1 (- w rw)) (> sy1 (- h rh)))
              (let [left-w (math.max 1 (- w rw))
                    top-h (math.max 1 (- h rh))]
                (model.fit m left-w h)
                (let [left-zoom (model.zoom-of m)]
                  (model.fit m w top-h)
                  (let [top-zoom (model.zoom-of m)]
                    ;; Gleiche Stufe: die breitere Fläche (links daneben, wenn die Ecke schmaler als hoch ist).
                    (when (or (> left-zoom top-zoom)
                              (and (<= (math.abs (- left-zoom top-zoom)) 1e-9)
                                   (>= (* left-w h) (* w top-h))))
                      (model.fit m left-w h))))))))))))

(fn set-reserve [record w h]
  "Freizuhaltende Ecke rechts unten der Ansicht (Einheiten der Oberfläche) für Einpassen; 0 0 nimmt sie zurück."
  (set record.reserve [(or w 0) (or h 0)])
  record)

(fn arrange [record callbacks]
  "„Neu anordnen“: verwirft die Lagen; die feste Anordnung gilt und alles kommt ins Bild."
  (model.reset-layout record.model)
  (let [(_ _ w h) (engine.element-rect record.view)]
    (fit-around record w h))
  (view-changed record)
  (update-zoom-label record)
  (redraw-all record)
  (call record :on-arrange nil callbacks)
  record)

(fn fit [record]
  (let [(_ _ w h) (engine.element-rect record.view)]
    (fit-around record w h))
  (view-changed record)
  (update-zoom-label record)
  (redraw-all record)
  record)

(fn show-raster [record]
  "Stand des Schalters „Raster“ und Sichtbarkeit von „Am Raster ausrichten“."
  (when record.raster-button
    (basic.set-selected record.raster-button record.raster-on)
    (when (and record.raster-button.icon (engine.element? record.raster-button.icon))
      (engine.set-element-selected record.raster-button.icon record.raster-on))
    (engine.set-element-hidden record.align-button.root (not record.raster-on))))

(fn set-raster [record on]
  "Raster ein oder aus (von außen, etwa aus den Einstellungen): Linien und Einrasten auf model.RASTER; aus bleibt jedes
  Bild wie ohne die Fähigkeit."
  (set record.raster-on (= on true))
  (model.set-raster record.model record.raster-on)
  (set record.dirty-grid true)
  (show-raster record)
  record)

(fn toggle-raster [record callbacks]
  (set-raster record (not record.raster-on))
  (call record :on-raster {:on record.raster-on} callbacks))

(fn snap-to-raster [record callbacks]
  "„Am Raster ausrichten“: alle Knoten auf das Raster; die Lagen gehen wie ein Zug an :on-move."
  (let [changed (model.snap-all record.model)]
    (redraw-all record)
    (when (> (length changed) 0)
      (call record :on-move changed callbacks))
    changed))

(fn set-view [record zoom-index pan-x pan-y exact-zoom]
  "Ansicht von außen setzen (Editorzustand je Dokument); eine Stufe der Leiter ersetzt den stufenlosen Stand des
  Einpassens. exact-zoom gibt den gespeicherten stufenlosen Faktor mit (etwa nach dem Einpassen beim Öffnen): Dann
  gilt er weiter statt der Stufe, der Zoom springt nicht."
  (set record.model.zoom-index zoom-index)
  (set record.model.zoom exact-zoom)
  (model.set-pan record.model pan-x pan-y)
  (view-changed record)
  (update-zoom-label record)
  (redraw-all record)
  record)

(fn set-pan [record pan-x pan-y]
  "Nur die Verschiebung setzen (etwa `reveal`: einen Knoten ins Bild rollen). Der stufenlose Faktor des Einpassens
  bleibt; `set-view` setzte die Leiterstufe, und der Zoom spränge."
  (model.set-pan record.model pan-x pan-y)
  (view-changed record)
  (update-zoom-label record)
  (redraw-all record)
  record)

(fn positions [record]
  "Die verschobenen Lagen (Name → [x y]) zum Ablegen in den Einstellungen."
  record.model.positions)

(fn set-rect [record x y w h]
  "Legt die Fläche um, ohne etwas neu aufzunehmen: Der Bildlauf nimmt den Versatz."
  (let [bar (+ (if record.toolbar (bar-height) 0) (or record.header-space 0))]
    (engine.set-element-rect record.root x y w h)
    (engine.set-element-rect record.back x (+ y bar) w (- h bar))
    (engine.set-element-rect record.view x (+ y bar) w (- h bar))
    (engine.set-element-rect record.hit x (+ y bar) w (- h bar))
    (engine.set-element-rect record.frame x (+ y bar) w (- h bar))
    (engine.set-element-rect record.status (+ x 6) (+ y h -18) (- w 12) 16)
    (when record.toolbar
      (let [parts (bar-parts x y w record.add-width record.raster-button)]
        (engine.set-element-rect record.bar x y w (bar-height))
        (when record.add-button (basic.set-rect record.add-button (table.unpack parts.add)))
        (when record.raster-button
          (basic.set-rect record.raster-button (table.unpack parts.raster))
          (basic.set-rect record.align-button (table.unpack parts.align)))
        (engine.set-element-rect record.zoom-label (table.unpack (zoom-rect parts.zoom)))
        (basic.set-rect record.arrange-button (table.unpack parts.arrange))
        (basic.set-rect record.fit-button (table.unpack parts.fit))))
    (engine.ui-layout)
    (apply-view record))
  record)

;; --- Lesen für Aufrufer und Prüfungen ---

(fn measure-node [record source]
  "Vermisst einen neu einzufügenden Knoten, bevor die gemeinsame Dokumentänderung endet."
  (model.measured-node record.model source (measure-of record)))

(fn visible-previews [record selected width height limit]
  "Sichtbare Knoten mit Bildzeile, Auswahl zuerst und dann in stabiler Modellfolge."
  (let [m record.model
        (left top) (model.to-world m 0 0)
        (right bottom) (model.to-world m width height)
        ids []
        add (fn [n]
              (when (and n n.preview (< n.x right) (< n.y bottom)
                         (> (+ n.x n.w) left) (> (+ n.y n.h) top))
                (table.insert ids n.id)))]
    (add (. m.by-id selected))
    (each [_ n (ipairs m.nodes) &until (>= (length ids) limit)]
      (when (not= n.id selected) (add n)))
    ids))

(fn set-node-preview [record id texture hint]
  "Wechselt die Textur einer vorhandenen Bildzeile, ohne Lage oder Eingabezustand zu ändern. hint: Hinweis
  beim Überfahren der Bildzeile, auch einer leeren (warum es kein Bild gibt); nil nimmt ihn."
  (let [node (. record.model.by-id id)]
    (when (and node node.preview (not= texture node.preview.texture))
      (set node.preview.texture texture)
      (set record.dirty-rest true)
      (set record.dirty-live true))
    (when (and node node.preview (not= hint (and node.preview-tip node.preview-tip.hint)))
      (set node.preview-tip (and hint {: hint :lines true}))
      (when hint (set record.node-hints true))
      ;; Ein stehender Hinweis dieser Bildzeile gälte sonst mit altem Text weiter.
      (when (= record.hover-tip-node node) (drop-tip record))
      (set record.tip-zoom nil))))

(fn screen-of-node [record id]
  "Mitte des Titels eines Knotens in Einheiten der Oberfläche."
  (let [node (. record.model.by-id id)]
    (when node
      (let [(vx vy) (engine.element-rect record.view)
            (sx sy) (model.to-screen record.model (+ node.x (/ node.w 2)) (+ node.y (/ model.TITLE 2)))]
        (values (+ vx sx) (+ vy sy))))))

(fn screen-of-port [record id side port-id]
  "Mitte eines Anschlusses in Einheiten der Oberfläche."
  (let [node (. record.model.by-id id)
        port (and node (model.port-of node side port-id))]
    (when port
      (let [(vx vy) (engine.element-rect record.view)
            (wx wy) (model.port-position node port)
            (sx sy) (model.to-screen record.model wx wy)]
        (values (+ vx sx) (+ vy sy))))))

(fn screen-of-value [record id port-id fraction]
  "Ort im Wert einer Zeile (fraction 0 links bis 1 rechts, Vorgabe Mitte) in Einheiten der Oberfläche."
  (let [node (. record.model.by-id id)
        port (and node (model.port-of node :in port-id))]
    (when port
      (let [(vx vy) (engine.element-rect record.view)
            (x y w h) (model.value-rect node port)
            (sx sy) (model.to-screen record.model (+ x (* w (or fraction 0.5))) (+ y (/ h 2)))]
        (values (+ vx sx) (+ vy sy))))))

(fn set-port-value [record id port-id value]
  "Neuer Wert einer Zeile von außen (Rückgängig, Inspektor), ohne set-graph: nur die Knoten werden neu aufgenommen."
  (let [node (. record.model.by-id id)
        port (and node (model.port-of node :in port-id))]
    (when (and port port.value)
      (set port.value.value value)
      (set record.dirty-rest true)
      true)))

(fn screen-of-world-of [record wx wy]
  (let [(vx vy) (engine.element-rect record.view)
        (sx sy) (model.to-screen record.model wx wy)]
    (values (+ vx sx) (+ vy sy))))

(fn select [record id]
  "Wählt genau diesen Knoten; nil wählt ab. Meldet :on-select im nächsten Schritt."
  (if id (model.select-only record.model id) (model.clear-selection record.model))
  (set record.select-dirty true)
  (set record.select-quiet true)
  (set record.dirty-rest true)
  record)

(fn gesture [record]
  "Der laufende Zug (:move, :wire, :value, …) oder nil; ein Aufrufer wartet damit mit set-graph."
  record.mode)

(fn screen-of-window [record id]
  "Das freie Fenster eines Knotens in Einheiten der Oberfläche: x y w h (ganze Einheiten wie die Zeichnung)."
  (let [node (. record.model.by-id id)]
    (when (and node node.window)
      (let [m record.model
            (vx vy) (engine.element-rect record.view)
            (x y w h) (model.window-rect node)
            (sx sy) (model.to-screen m x y)
            z (model.zoom-of m)]
        (values (math.floor (+ vx sx 0.5)) (math.floor (+ vy sy 0.5))
                (math.floor (+ (* z w) 0.5)) (math.floor (+ (* z h) 0.5)))))))

(fn screen-of-strip [record id cell-id]
  "Mitte eines Schalters in Einheiten der Oberfläche."
  (let [node (. record.model.by-id id)]
    (var found nil)
    (each [_ cell (ipairs (or (and node node.strip) []))]
      (when (= cell.id cell-id) (set found cell)))
    (when found
      (screen-of-world-of record (+ node.x found.x (/ found.w 2))
                          (let [step (or node.strip-row model.ROW)]
                            (+ node.y node.strip-top (* (- (or found.row 1) 1) step) (/ step 2)))))))

(fn screen-of-row [record id row]
  "Mitte der Zeile row (ab 1) aus :rows eines Knotens in Einheiten der Oberfläche."
  (let [node (. record.model.by-id id)]
    (when (and node node.rows (. node.rows row))
      (screen-of-world-of record (+ node.x (/ node.w 2)) (+ node.y node.rows-top (* (- row 1) model.ROW) (/ model.ROW 2))))))

(fn set-strip [record id on]
  "Stand der Schalter von außen: on ist Kennung → wahr; nur die Knoten werden neu aufgenommen."
  (let [node (. record.model.by-id id)]
    (when (and node node.strip)
      (each [_ cell (ipairs node.strip)] (set cell.on (= true (. on cell.id))))
      (set record.dirty-rest true))))

(fn screen-of-world [record wx wy]
  (let [(vx vy) (engine.element-rect record.view)
        (sx sy) (model.to-screen record.model wx wy)]
    (values (+ vx sx) (+ vy sy))))

(fn world-at [record x y]
  "Lage auf der Fläche unter dem Ort x y (Einheiten der Oberfläche), mit Zoom und Verschiebung; nil außerhalb der
  Ansicht (etwa zum Ablegen eines Knotens aus der Knotenliste des Materialreiters)."
  (let [(vx vy vw vh) (engine.element-rect record.view)]
    (when (and (>= x vx) (< x (+ vx vw)) (>= y vy) (< y (+ vy vh)))
      (world-of record x y))))

;; --- Züge ---

(fn value-gesture [record phase callbacks]
  (let [drag record.value-drag]
    (call record :on-value {:node drag.node.id :port drag.port.id :value drag.port.value.value : phase} callbacks)))

(fn notify-selection [record callbacks]
  "Meldet die Wahl; :programmatic, wenn sie seit der letzten Meldung nur von außen kam (set-graph, select), nicht aus
  einer Eingabe in der Fläche."
  (let [m record.model
        quiet (= record.select-quiet true)]
    (set record.select-quiet false)
    (let [hit (and (not quiet) record.select-row)]
      (set record.select-row nil)
      (call record :on-select {:nodes (model.selected-nodes m) :edges (model.selected-edges m) :programmatic quiet
                               :row (and hit hit.row) :row-node (and hit hit.node)}
            callbacks))))

(fn selection-changed [record]
  (set record.select-dirty true)
  (set record.select-quiet false)
  (set record.dirty-rest true))

(fn check-wire [record target callbacks]
  "Prüft ein neues Ziel: erst die Regeln des Modells (Kreis, Art), dann die Prüfung des Aufrufers."
  (let [m record.model
        wire record.wire
        start (model.endpoint wire.node wire.port)
        (ok from to) (model.check-connection m start target wire.replaces)]
    (if (not ok)
        (values false (t (.. "w.graph.reason." (tostring from))))
        (let [occupied (and (not to.multi) (not to.handle) (model.edge-into m to.node to.port))
              data {:from {:node from.node :port from.port} :to {:node to.node :port to.port}
                    :replaces (and occupied occupied.source)
                    :moved (and wire.replaces wire.replaces.source)}
              callback (and callbacks record.can-connect (. callbacks record.can-connect))]
          (set wire.data data)
          (if callback
              (let [(allowed reason) (callback record data)]
                (if allowed
                    (values true nil)
                    (values false (or reason (t :w.graph.reason.refused)))))
              (values true nil))))))

(fn update-wire [record x y callbacks]
  (let [wire record.wire
        m record.model
        (wx wy) (world-of record x y)
        wanted (if (= wire.port.side :out) :in :out)
        target (model.drop-target m wx wy (slop-world record) wanted)
        known wire.target
        same (or (and (= target nil) (= known nil))
                 (and target known (= target.node known.node) (= target.port known.port)))
        (sx sy) (local-of record x y)]
    (set wire.x wx)
    (set wire.y wy)
    ;; Ort in der Ansicht und Einheiten der Oberfläche: ob ein Loslassen ohne Ziel auf der Fläche lag (:on-connect-empty).
    (set wire.sx sx)
    (set wire.sy sy)
    (set wire.ux x)
    (set wire.uy y)
    (when (not same)
      (set wire.target target)
      (set wire.ok false)
      (set wire.reason nil)
      (when target
        (let [(ok reason) (check-wire record target callbacks)]
          (set wire.ok ok)
          (set wire.reason reason))))
    (say record (and target (not wire.ok) wire.reason))
    (set record.dirty-over true)))

(fn begin-wire [record node port]
  "Beginnt ein Kabel am Anschluss. Am belegten Eingang hebt der Zug das vorhandene Kabel ab: Das feste Ende ist dann der
  Ausgang, an dem es hängt, und die Kante bleibt unsichtbar, bis der Zug endet."
  (let [m record.model
        lifted (and (= port.side :in) (not port.multi) (model.edge-into m node.id port.id))]
    (if lifted
        (do
          (set record.wire {:node lifted.a :port lifted.pa :replaces lifted :x 0 :y 0})
          (set m.hidden-edge lifted)
          (set record.dirty-rest true))
        (set record.wire {:node node :port port :x 0 :y 0}))
    (drop-tip record)
    (set record.mode :wire)))

(fn empty-drop? [record wire]
  "Ob das Ende eines Zugs ohne Ziel in der Ansicht liegt (unter der Leiste, im sichtbaren Rechteck der Fläche)."
  (let [(_ _ w h) (engine.element-rect record.view)]
    (and (>= wire.sx 0) (< wire.sx w) (>= wire.sy 0) (< wire.sy h))))

(fn end-wire [record callbacks]
  (let [wire record.wire
        m record.model]
    (set record.wire nil)
    (set record.mode nil)
    (when m.hidden-edge
      (set m.hidden-edge nil)
      (set record.dirty-rest true))
    (set record.dirty-over true)
    (let [target wire.target
          source (and wire.replaces wire.replaces.source)]
      (cond
        ;; Abgelegt, wo es schon hing: nichts geschieht.
        (and target source (= target.node source.to) (= target.port source.to-port))
        (say record nil)
        (and target wire.ok)
        (do (say record nil) (call record :on-connect wire.data callbacks))
        target
        (do
          (say record wire.reason)
          (call record :on-reject wire.reason callbacks))
        source
        (do (say record nil) (call record :on-disconnect source callbacks))
        ;; Ohne Ziel auf freier Fläche (in der Ansicht, nicht auf der Leiste oder außerhalb): nur mit der Option.
        (and record.on-connect-empty (= wire.port.side :out) wire.sx (empty-drop? record wire))
        (do (say record nil)
            (call record :on-connect-empty {:from {:node wire.node.id :port wire.port.id} :x wire.ux :y wire.uy
                                            :world-x wire.x :world-y wire.y}
                  callbacks))
        ;; Vom freien Eingang ins Leere (eigene Option; :on-connect-empty liest :from ungeprüft).
        ;; Nur ein wirklich freier Eingang: auch ein :multi-Eingang mit Kabel meldet nichts.
        (and record.on-connect-empty-input (= wire.port.side :in) wire.sx (empty-drop? record wire)
             (not (model.edge-into m wire.node.id wire.port.id)))
        (do (say record nil)
            (call record :on-connect-empty-input {:to {:node wire.node.id :port wire.port.id} :x wire.ux :y wire.uy
                                                  :world-x wire.x :world-y wire.y}
                  callbacks))
        (say record nil)))))

(fn begin-move [record]
  (let [m record.model]
    (model.raise-selected m)
    (let [moving (model.begin-move m)
          live {}]
      (each [_ entry (ipairs moving)] (tset live entry.node.id true))
      (set m.live live)
      (drop-tip record)
      (set record.mode :move)
      (set record.dirty-rest true)
      (set record.dirty-live true))))

(fn end-move [record callbacks]
  ;; Ein Zug ist keine Wahl einer Zeile (:rows): die Zeile des Drucks reist nicht mit einer späteren Meldung.
  (set record.select-row nil)
  (let [m record.model
        changed (model.end-move m)]
    (set m.live nil)
    (set record.mode nil)
    (redraw-all record)
    (when (> (length changed) 0)
      (call record :on-move changed callbacks))))

(fn cancel-gesture [record callbacks]
  "Bricht den laufenden Zug ab (Escape, Abbruch durch die Engine); gemeldet wird nur das Ende eines Wertzugs."
  (let [m record.model]
    (case record.mode
      :resize (let [drag record.resize-drag]
                (model.resize-window m drag.node drag.w drag.h (measure-of record))
                (redraw-all record)
                (set record.resize-drag nil))
      :value (let [drag record.value-drag]
               (set drag.port.value.value drag.start)
               (set record.dirty-rest true)
               (value-gesture record :cancel callbacks)
               (set record.value-drag nil))
      :move (do (model.cancel-move m) (set m.live nil) (redraw-all record))
      :wire (do (set record.wire nil) (set m.hidden-edge nil) (say record nil) (redraw-all record))
      :marquee (do (set record.marquee nil) (set record.dirty-over true))
      _ nil)
    (set record.mode nil)
    (set record.press nil)))

(fn delete-selection [record callbacks]
  (let [m record.model
        data {:nodes (model.selected-nodes m) :edges (model.selected-edges m)}]
    (when (or (> (length data.nodes) 0) (> (length data.edges) 0))
      (let [check (and callbacks record.can-delete (. callbacks record.can-delete))
            (allowed reason) (if check (check record data) (values true nil))]
        (if allowed
            (do (say record nil) (call record :on-delete data callbacks))
            (say record (or reason (t :w.graph.reason.refused))))))))

(local SWALLOW-STEPS 30)
(local SWALLOW-REACH 6)

(fn swallow-press [record x y]
  "Der nächste linke Druck nahe x y (Einheiten der Oberfläche) innerhalb der Doppelklickzeit (30 Schritte wie die
  Ersatzregel) wird verschluckt: kein Wählen, kein Zug (hat der erste Klick eines Doppelklicks
  eine neue Fläche geöffnet, ist der zweite keine eigene Handlung)."
  (set record.swallow {:x x :y y :until (+ (engine.raw.engine_step_number) SWALLOW-STEPS)})
  record)

(fn swallowed? [record x y]
  (let [sw record.swallow]
    (set record.swallow nil)
    (and sw (<= (engine.raw.engine_step_number) sw.until)
         (<= (math.abs (- x sw.x)) SWALLOW-REACH) (<= (math.abs (- y sw.y)) SWALLOW-REACH))))

(fn press-left-now [record x y]
  (let [m record.model
        (wx wy) (world-of record x y)
        (kind node port) (model.hit m wx wy (slop-world record))
        additive (or (ctrl?) (shift?))]
    (say record nil)
    ;; :rows (Dialogreiter): die Zeile unter dem Druck reist mit der nächsten Meldung der Wahl (:row).
    (set record.select-row (and (= kind :node) (row-hit record node wx wy)))
    (set record.press {:x x :y y :wx wx :wy wy :kind kind :node node :port port
                       :value-port (and (= kind :node) (model.value-at m node wx wy))
                       :corner (and (= kind :node) (model.corner-at? node wx wy))
                       :strip (and (= kind :node) (model.strip-at node wx wy))
                       :window (and (= kind :node) (model.window-at? node wx wy) (or (not record.window-node) (= node.id record.window-node)))})
    (when (= kind :node)
      (if additive
          (do (model.toggle-node m node.id) (selection-changed record))
          (when (not (. m.selected node.id))
            (model.select-only m node.id)
            (selection-changed record))))
    (when (and (= kind :node) (model.raise-selected m))
      (set record.dirty-rest true))))

(fn press-left [record x y]
  (if (swallowed? record x y)
      (set record.press nil)
      (press-left-now record x y)))

(fn click-left [record]
  (let [m record.model
        press record.press
        additive (or (ctrl?) (shift?))]
    (when press
      ;; :rows: auch der Klick (nicht nur der Druck) meldet die Zeile, sonst wählte die zweite Meldung den Knoten.
      (when (= press.kind :node) (set record.select-row (row-hit record press.node press.wx press.wy)))
      (cond
        press.strip
        (call record :on-strip {:node press.node.id :id press.strip.id} record.callbacks-now)
        (and press.value-port (or (= press.value-port.value.kind :color) (= press.value-port.value.kind :word)))
        (call record :on-value-pick
              {:node press.node.id :port press.value-port.id :value press.value-port.value.value} record.callbacks-now)
        ;; 8d-5a: Symbol im Titel (Knotengruppe öffnen) meldet :on-activate mit :symbol, wie der Doppelklick.
        (= press.kind :title-symbol)
        (call record :on-activate {:kind :node :id press.node.id :symbol true :x press.x :y press.y}
              record.callbacks-now)
        (= press.kind :mark)
        ;; Abzeichen: wählt die verborgenen Kanten in den Knoten (Übergänge aus „Jeder Zustand“).
        (do
          (when (not additive) (model.clear-selection m))
          (each [_ edge (ipairs (or (. m.in-edges press.node.id) []))]
            (when edge.latent (tset m.selected-edges edge.key true)))
          (selection-changed record))
        (= press.kind :node)
        ;; Ein einfacher Klick in eine Mehrfachauswahl lässt nur diesen übrig; beim Druck blieb sie fürs Ziehen stehen.
        ;; :reselect (etwa im Dialogreiter): Ein Klick auf den schon allein gewählten Knoten meldet die Wahl
        ;; erneut (der Aufrufer hatte darin etwas Feineres gewählt, etwa eine Zeile).
        (if (and (not additive) (> (length (model.selected-nodes m)) 1))
            (do (model.select-only m press.node.id)
                (selection-changed record))
            (and (not additive) record.reselect)
            (selection-changed record))
        (= press.kind nil)
        ;; Nur gezeichnete Kanten (verborgene :latent zählen nicht).
        (let [edge (model.hit-edge m press.wx press.wy (/ model.EDGE-SLOP (model.zoom-of m)) record.edge-shown?)]
          (if edge
              (do (if additive (model.toggle-edge m edge) (model.select-edge-only m edge))
                  (selection-changed record))
              (when (not additive)
                (let [any (or (next m.selected) (next m.selected-edges))]
                  (when any
                    (model.clear-selection m)
                    (selection-changed record))))))
        nil))))

(fn hit-data [record x y]
  "Was unter dem Ort x y (Einheiten der Oberfläche) liegt, wie es :on-context meldet, dazu :input (Eingang, dessen
  ganze Zeile unter dem Ort liegt, nur ab :detail-zoom)."
  (let [m record.model
        (wx wy) (world-of record x y)
        (kind node port) (model.hit m wx wy (slop-world record))
        edge (and (not kind) (model.hit-edge m wx wy (/ model.EDGE-SLOP (model.zoom-of m)) record.edge-shown?))
        row (and node (model.value-at m node wx wy))
        input (and node (>= (model.zoom-of m) (or record.detail-zoom 0)) (model.input-at node wx wy))]
    {:kind (if (= kind :title-symbol) :node (or kind (and edge :edge) :canvas)) :id (and node node.id)
     :port (and port port.id)
     :row (and row row.id) :input (and input input.id)
     :side (and port port.side) :edge (and edge edge.source) :x x :y y :world-x wx :world-y wy}))

(fn hit-at [record x y]
  "Treffer unter dem Ort x y (Einheiten der Oberfläche) wie bei :on-context samt :input; nil außerhalb der Ansicht
  (etwa zum Ablegen eines Bilds auf eine Eingangszeile)."
  (let [(vx vy vw vh) (engine.element-rect record.view)]
    (when (and (>= x vx) (< x (+ vx vw)) (>= y vy) (< y (+ vy vh)))
      (hit-data record x y))))

(fn context-of [record x y callbacks]
  (call record :on-context (hit-data record x y) callbacks))

;; --- Ereignisse ---

(fn on-drag [record x y callbacks]
  (let [m record.model
        press record.press]
    (case record.mode
      :pan (do
             (model.set-pan m (+ record.pan.x (- x record.pan.at-x)) (+ record.pan.y (- y record.pan.at-y)))
             (view-changed record))
      :move (let [(wx wy) (world-of record x y)]
              (model.move-to m (- wx press.wx) (- wy press.wy))
              (set record.dirty-live true))
      :wire (update-wire record x y callbacks)
      :window (do
                (call record :on-window {:node press.node.id :dx (- x record.window-x) :dy (- y record.window-y)} callbacks)
                (set record.window-x x)
                (set record.window-y y))
      :resize (let [drag record.resize-drag
                    z (model.zoom-of m)]
                (model.resize-window m drag.node (+ drag.w (/ (- x press.x) z)) (+ drag.h (/ (- y press.y) z))
                                     (measure-of record))
                (redraw-all record))
      :value (let [drag record.value-drag
                   port drag.port
                   z (model.zoom-of m)
                   (_ _ width) (model.value-rect drag.node port)
                   value (model.value-dragged port.value drag.start (/ (- x drag.x) z) width)]
               (when (not= value port.value.value)
                 (set port.value.value value)
                 (set record.dirty-rest true)
                 (value-gesture record :change callbacks)))
      :marquee (let [(wx wy) (world-of record x y)]
                 (set record.marquee.x1 wx)
                 (set record.marquee.y1 wy)
                 (set record.dirty-over true))
      _ (when press
          (case press.kind
            :port (begin-wire record press.node press.port)
            :node (if press.corner
                      (do
                        (set record.mode :resize)
                        (set record.resize-drag {:node press.node :w press.node.window.w :h press.node.window.h}))
                      press.window
                      (do
                        (set record.mode :window)
                        (set record.window-x press.x)
                        (set record.window-y press.y))
                      (and press.value-port (= press.value-port.value.kind :number))
                      (do
                        (set record.mode :value)
                        (drop-tip record)
                        (set record.value-drag {:node press.node :port press.value-port :x press.x
                                                :start press.value-port.value.value})
                        (value-gesture record :begin callbacks))
                      (begin-move record))
            :mark nil
            :title-symbol nil
            _ (set record.mode :marquee))
          (when (= record.mode :marquee)
            (set record.marquee {:x0 press.wx :y0 press.wy :x1 press.wx :y1 press.wy :add (or (ctrl?) (shift?))}))
          (when record.mode (on-drag record x y callbacks))))))

(fn end-marquee [record]
  (let [q record.marquee
        m record.model]
    (set record.marquee nil)
    (set record.mode nil)
    (model.select-rect m q.x0 q.y0 q.x1 q.y1 q.add)
    (selection-changed record)
    (set record.dirty-over true)))

(fn on-key [record key callbacks]
  "Einzeltasten gehören dem Fokusziel: Mit Fokus in einem Textfeld kommt hier nichts an, sie ruhen also."
  (let [m record.model
        (_ _ w h) (engine.element-rect record.view)]
    (cond
      (= key KEY-ESCAPE)
      (if record.mode
          (cancel-gesture record callbacks)
          (let [any (or (next m.selected) (next m.selected-edges))]
            (when any
              (model.clear-selection m)
              (selection-changed record))))
      (or (= key KEY-DELETE) (= key KEY-BACKSPACE)) (delete-selection record callbacks)
      (and (= key KEY-A) (ctrl?)) (do (model.select-all m) (selection-changed record))
      (and (= key KEY-A) (shift?))
      (let [(mx my) (pointer-units.pointer-in-units)
            (wx wy) (world-of record mx my)]
        (call record :on-add {:x mx :y my :world-x wx :world-y wy} callbacks))
      (= key KEY-HOME) (fit record)
      ;; 8d-5a (:activate-key): Eingabe auf genau einem gewählten Knoten meldet :on-activate wie der Doppelklick
      ;; (Materialreiter: Knotengruppe öffnen). Ohne die Option geschieht nichts.
      (and record.activate-key (or (= key KEY-RETURN) (= key KEY-KP-ENTER)))
      (let [chosen (model.selected-nodes m)]
        (when (= (length chosen) 1)
          (call record :on-activate {:kind :node :id (. chosen 1) :key true} callbacks)))
      (= key KEY-LEFT) (do (model.pan-by m PAN-STEP 0) (view-changed record))
      (= key KEY-RIGHT) (do (model.pan-by m (- PAN-STEP) 0) (view-changed record))
      (= key KEY-UP) (do (model.pan-by m 0 PAN-STEP) (view-changed record))
      (= key KEY-DOWN) (do (model.pan-by m 0 (- PAN-STEP)) (view-changed record))
      (or (= key KEY-PLUS) (= key KEY-KP-PLUS))
      (when (model.zoom-step m 1 (/ w 2) (/ h 2))
        (view-changed record) (update-zoom-label record) (redraw-all record))
      (or (= key KEY-MINUS) (= key KEY-KP-MINUS))
      (when (model.zoom-step m -1 (/ w 2) (/ h 2))
        (view-changed record) (update-zoom-label record) (redraw-all record))
      nil)))

(fn handle [record kind target button key _dx _dy callbacks _step x y wheel-y under]
  (when (= target record.hit)
    (set record.callbacks-now callbacks)
    (case kind
      ;; Den Fokus gibt der linke Druck von selbst (ohne Rahmen).
      :press (do
               (case button
                 1 (press-left record x y)
                 2 (do
                     (set record.mode :pan)
                     (set record.pan {:x record.model.pan-x :y record.model.pan-y :at-x x :at-y y}))
                 _ nil))
      :drag-move (when (or (= button 1) (= button 2)) (on-drag record x y callbacks))
      :click (case button
               1 (click-left record)
               3 (context-of record x y callbacks)
               _ nil)
      :double-click (when (= button 1)
                      (let [(wx wy) (world-of record x y)
                            (found node) (model.hit record.model wx wy (slop-world record))]
                        (when (= found :node)
                          (call record :on-activate {:kind :node :id node.id
                                                     :row (let [hit (row-hit record node wx wy)] (and hit hit.row))}
                                callbacks))))
      :release nil
      :drag-end (case record.mode
                  :move (end-move record callbacks)
                  :wire (end-wire record callbacks)
                  :marquee (end-marquee record)
                  :pan (set record.mode nil)
                  :window (set record.mode nil)
                  :resize (let [node record.resize-drag.node]
                            (set record.resize-drag nil)
                            (set record.mode nil)
                            (call record :on-resize {:node node.id :w node.window.w :h node.window.h} callbacks))
                  :value (do (value-gesture record :end callbacks)
                             (set record.value-drag nil)
                             (set record.mode nil))
                  _ nil)
      :cancel (cancel-gesture record callbacks)
      :wheel (when (and wheel-y (not= wheel-y 0) (not record.mode))
               (let [(sx sy) (local-of record x y)
                     (wx wy) (world-of record x y)
                     (found node) (model.hit record.model wx wy 0)]
                 (if (and (= under target) (= found :node) (model.window-at? node wx wy)
                          (or (not record.window-node) (= node.id record.window-node)))
                  (call record :on-window {:node node.id :wheel wheel-y} callbacks)
                  (when (model.zoom-step record.model (if (> wheel-y 0) 1 -1) sx sy)
                   (view-changed record)
                   (update-zoom-label record)
                   (redraw-all record)))))
      :key (on-key record key callbacks)
      :pointer-leave (when (or record.hover-port record.hover-edge record.hover-tip record.hover-cell record.hover-focus
                               record.hover-mark)
                       (when (or record.hover-focus record.hover-mark)
                         (set record.hover-focus nil)
                         (set record.hover-mark nil)
                         (set record.hover-x nil)
                         (set record.dirty-rest true))
                       (set record.hover-port nil)
                       (set record.hover-node nil)
                       (set record.hover-edge nil)
                       (set record.hover-tip nil)
                       (set record.hover-cell nil)
                       (set record.hover-tip-shown false)
                       (set record.dirty-over true))
      _ nil)
    ;; Ein Mittelklick ohne Zug beendet die Verschiebung beim Loslassen.
    (when (and (= kind :release) (= record.mode :pan)) (set record.mode nil)))
  record)

;; --- Arbeit je Schritt: nur was sich geändert hat ---

(fn update-hover-inside [record]
  "Treffer unter dem Zeiger. Zoom, Schwenkung, ein neuer Graph und die Rückkehr in die Fläche (tip-zoom nil) ändern, was
  unter einem ruhenden Zeiger liegt: Dann folgen nur die Hinweise."
  (let [(mx my) (pointer-units.pointer-in-units)
        m record.model
        zoom (model.zoom-of m)
        moved (or (not= mx record.hover-x) (not= my record.hover-y))]
    (when (or moved (not= zoom record.tip-zoom) (not= m.pan-x record.tip-pan-x) (not= m.pan-y record.tip-pan-y))
      (set record.hover-x mx)
      (set record.hover-y my)
      (set record.tip-zoom zoom)
      (set record.tip-pan-x m.pan-x)
      (set record.tip-pan-y m.pan-y)
      (let [(wx wy) (world-of record mx my)
            (kind node port) (model.hit record.model wx wy (slop-world record))
            wanted (if (= kind :port) port nil)
            ;; Eine Kante mit :hint zeigt ihn beim Überfahren neben dem Zeiger (Bedingung eines Übergangs).
            edge (and (not kind) record.has-hints
                      (model.hit-edge record.model wx wy (/ model.EDGE-SLOP (model.zoom-of record.model))
                                      record.edge-shown?))
            ;; Abzeichen: zeigt die verborgenen Kanten in den Knoten und den Hinweis der ersten.
            mark (if (= kind :mark) node.id nil)
            marked (and mark (accumulate [found nil _ e (ipairs (or (. record.model.in-edges mark) [])) &until found]
                               (when (and e.latent e.source.hint) e)))
            hinted (or marked (and edge edge.source.hint edge))
            ;; Zeile oder Schalter mit :hint unter dem Zeiger (nur ab :detail-zoom, wie die Zeilen).
            ;; Der Grund (:fault) steht auch auf dem roten Titel, dort unabhängig von :detail-zoom (darunter
            ;; ist der Titel alles, was der Kasten zeigt).
            ;; nil statt false, sonst wiche er bei jeder Bewegung vom gemerkten nil ab (Überlagerung neu).
            tip (or (and (not hinted) (or (= kind :node) (= kind :title-symbol)) record.node-hints
                         (>= (model.zoom-of record.model) (or record.detail-zoom 0))
                         (model.hint-at node wx wy))
                    (and (not hinted) (= kind :node) record.node-hints (model.title-hint-at node wx wy))
                    nil)]
        ;; Hervorhebung, Abzeichen, Anschlussring und Schalterfläche (hover-cell) folgen nur dem bewegten Zeiger.
        (when moved
          ;; Der Hinweis kann nach einer Schwenkung schon nil sein: Die Fläche zeichnet ihren Wechsel selbst neu.
          (when (not= tip record.hover-cell) (set record.dirty-over true))
          (set record.hover-cell tip)
          (set record.hover-cell-node (and tip node))
          (when (not= mark record.hover-mark)
            (set record.hover-mark mark)
            (set record.dirty-rest true)
            (set record.dirty-over true))
          (when record.emphasis
            (let [focus (and node (or (= kind :node) (= kind :port)) node.id)]
              (when (not= focus record.hover-focus)
                (set record.hover-focus focus)
                (set record.dirty-rest true))))
          (when (not= wanted record.hover-port)
            (set record.hover-port wanted)
            (set record.hover-node (and wanted node))
            (set record.dirty-over true)))
        (when (or hinted record.hover-edge)
          (when (or (not= hinted record.hover-edge) hinted)
            (set record.hover-edge hinted)
            (set record.hover-wx wx)
            (set record.hover-wy wy)
            (set record.dirty-over true)))
        ;; Schwenkt die Fläche unter dem ruhenden Zeiger, bleibt der Hinweis beim Zeiger.
        (when (and tip (= tip record.hover-tip) (not moved))
          (set record.hover-wx wx)
          (set record.hover-wy wy)
          (set record.dirty-over true))
        ;; Der Hinweis einer Zeile oder eines Schalters steht still, solange der Zeiger auf ihr bleibt.
        (when (not= tip record.hover-tip)
          (set record.hover-tip tip)
          (set record.hover-tip-node (and tip node))
          (set record.hover-tip-shown false)
          (set record.hover-tip-wait TIP-DELAY)
          (set record.hover-wx wx)
          (set record.hover-wy wy)
          (set record.dirty-over true))))))

(fn update-hover [record]
  "Anschluss unter dem Zeiger hervorheben. Fragt das Modell nur, wenn sich der Zeiger bewegt hat."
  ;; Verlässt der Zeiger die Fläche, ohne dass ein Ereignis kommt (anderes Element darüber): Hervorhebung zurücknehmen.
  (let [inside (= (engine.hovered-element) record.hit)]
    (when (and (or record.hover-focus record.hover-mark) (not inside))
      (set record.hover-focus nil)
      (set record.hover-mark nil)
      (set record.hover-x nil)
      (set record.dirty-rest true))
    (when (and (or record.hover-tip record.hover-cell) (not inside))
      (drop-tip record)
      (set record.hover-x nil))
    ;; Außerhalb der Fläche gilt kein gemerkter Ort; bei der Rückkehr werden Hinweise neu bestimmt.
    (when (not inside) (set record.tip-zoom nil))
    (when (and (not record.mode) inside)
      (update-hover-inside record))))

(fn flush [record callbacks]
  (when record.select-dirty
    (set record.select-dirty false)
    (notify-selection record callbacks))
  (when record.view-dirty
    (set record.view-dirty false)
    (let [m record.model]
      ;; zoom ist die Leiterstufe, zoom-exact der stufenlose Faktor des Einpassens, der beim Wiederherstellen sonst
      ;; verlorenginge.
      (call record :on-view {:zoom m.zoom-index :zoom-exact m.zoom :pan-x m.pan-x :pan-y m.pan-y} callbacks)))
  (when record.dirty-grid
    (set record.dirty-grid false)
    (painter.draw-grid record))
  (when record.dirty-rest
    (set record.dirty-rest false)
    (painter.draw-rest record))
  (when record.dirty-live
    (set record.dirty-live false)
    (painter.draw-live record))
  (when record.dirty-over
    (set record.dirty-over false)
    (painter.draw-over record)))

(fn advance [records callbacks _step]
  (for [index 1 (length records)]
    (let [record (. records index)]
;; Ein Rückruf darf Widgets abräumen (Inspektor nach einer Wahl); die Liste wird dann kürzer.
      (when (and record (= record.kind :graph) (engine.element? record.root))
        (update-hover record)
        (when (and record.hover-tip (not record.hover-tip-shown))
          (set record.hover-tip-wait (- (or record.hover-tip-wait TIP-DELAY) 1))
          (when (<= record.hover-tip-wait 0)
            (set record.hover-tip-shown true)
            (set record.dirty-over true)))
        (when (> (length record.flashes) 0)
          (for [i (length record.flashes) 1 -1]
            (let [shot (. record.flashes i)]
              (set shot.left (- shot.left 1))
              (when (<= shot.left 0) (table.remove record.flashes i))))
          (set record.dirty-over true))
        ;; Ein neues Thema ist eine neue Farbtabelle; Knoten, Kabel, Raster und Überlagerung werden dann einmal neu
        ;; aufgenommen (sonst behielten sie die alten Farben bis zur nächsten Änderung).
        (when (not record.colors)
          (let [themed (widgets-theme.graph-colors)]
            (when (and themed record.seen-colors (not= themed record.seen-colors))
              (when record.raster-on (set record.dirty-grid true))
              (set record.dirty-rest true)
              (set record.dirty-live true)
              (set record.dirty-over true))))
        ;; Der Rahmen zeigt nur Fokus über die Tastatur; ein Klick lässt die Fläche ruhig (Bit 64: Fokus sichtbar).
        (form.focus-ring-visible record (and (= (engine.focused-element) record.hit)
                                             (not= 0 (bit.band (engine.element-state record.hit) 64))))
        (flush record callbacks)))))

;; --- Bau ---

(fn create [options]
  "Knotenfläche. options: :parent :rect :graph :positions :toolbar (Vorgabe true: Zeile mit Zoom, Anordnen, Einpassen)
  :acyclic (Vorgabe true) :typed (Vorgabe true) :allow-self :grid (Raster der Lagen, Vorgabe 8) :font :font-size :kinds (auch :theme: die Palette des Themas, Pose/Zahl/Wahrheitswert)
  :emphasis (Zustandsmaschine: Übergänge grau, am überfahrenen oder gewählten Zustand in der Akzentfarbe, die übrigen
  blasser; Kante mit :quiet dauerhaft blasser; `flash`)
  :background (false: keine eigene Grundfläche, der Aufrufer legt sie selbst, etwa um ein 3D-Bild herum)
  :raster (true oder false: Schalter „Raster“ und „Am Raster ausrichten“ in der Leiste, Anfangsstand; ohne Angabe gibt
  es beides nicht) :on-raster
  (Art → Farbe eines Anschlusses und seiner Kabel) :colors und die Rückrufnamen aus dem Dateikopf."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 640 480]))
        toolbar (not= opts.toolbar false)
        bar (+ (if toolbar (bar-height) 0) (or opts.header-space 0))
        add-width (when (and toolbar opts.add-label)
                    (+ (engine.text-width opts.add-label (metrics.get :font-body) opts.font) (* 2 (metrics.get :padding))
                       (if opts.add-symbol (+ (metrics.get :icon-size) (metrics.get :gap)) 0)))
        raster? (and toolbar (not= opts.raster nil))
        parts (bar-parts x y w add-width raster?)
        prefix (form.next-prefix :graph)
        ids {}
        id (fn [name] (.. prefix "." name))
        drawing-child (fn [name] [:drawing {:id (id name) :width CONTENT :height CONTENT :pointer {:ignore true}}])
        tree [:free {:id (id "root") :rect [x y w h]}
              [:box {:id (id "back") :style :view :rect [x (+ y bar) w (- h bar)] :pointer {:ignore true}
                     :hidden (= opts.background false)}]
              [:free {:id (id "view") :layout :scroll :rect [x (+ y bar) w (- h bar)]}
               ;; Raster (leer, solange es aus ist: Ohne Raster bleibt jedes Bild gleich).
               (drawing-child "grid")
               (drawing-child "frames")
               (drawing-child "wires")
               (drawing-child "wires-live")
               (drawing-child "nodes")
               (drawing-child "nodes-live")
               (drawing-child "over")]
              [:box {:id (id "hit") :rect [x (+ y bar) w (- h bar)] :color [0 0 0 0]
                     :pointer {:hit true :drag true :capture true :wheel true}
                     :focusable true :takes-arrows true}]
              [:box {:id (id "frame") :style :entry :color [0 0 0 0] :rect [x (+ y bar) w (- h bar)] :hidden true
                     :pointer {:ignore true}}]
              [:text {:id (id "status") :style :body :rect [(+ x 6) (+ y h -18) (- w 12) 16] :hidden true
                      :text "" :size (metrics.get :font-body) :pointer {:ignore true}}]
              [:box {:id (id "bar") :style :toolbar :rect [x y w (bar-height)] :hidden (not toolbar)
                     :pointer {:ignore true}}]
              [:text {:id (id "zoom") :style :dim :rect (zoom-rect parts.zoom) :align-y :center :hidden (not toolbar)
                      :text "" :size (metrics.get :font-body) :pointer {:ignore true}}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (form.routes-under opts.parent)})
        hit (. ids (id "hit"))
        record (form.store-record
                :graph prefix
                ;; Entf gehört der Fläche, wenn sie den Fokus hat (form.focus-takes-delete?): Ein Kürzel der Anwendung
                ;; auf derselben Taste ruht dann (sonst meldete es „gesperrt: Löschen“ nach jedem Entf).
                {:root root :hit hit :focus hit :takes-delete true
                 :back (. ids (id "back")) :view (. ids (id "view")) :frame (. ids (id "frame"))
                 :frames (. ids (id "frames")) :grid (. ids (id "grid")) :raster-on false :wires (. ids (id "wires")) :wires-live (. ids (id "wires-live"))
                 :nodes (. ids (id "nodes")) :nodes-live (. ids (id "nodes-live")) :over (. ids (id "over"))
                 :status (. ids (id "status")) :bar (. ids (id "bar")) :zoom-label (. ids (id "zoom"))
                 :elements {hit true}
                 :pointers {hit true}
                 :pointer-base {hit {:hit true :drag true :capture true :wheel true}}
                 :toolbar toolbar :header-space opts.header-space :add-width add-width
                 :model (model.new {:acyclic opts.acyclic :typed opts.typed :allow-self opts.allow-self :curves opts.curves
                                    :grid opts.grid :zooms opts.zooms :home-zoom opts.home-zoom})
                 :fonts {} :font opts.font :font-size opts.font-size :kinds opts.kinds :colors opts.colors
                 :detail-zoom opts.detail-zoom :reselect opts.reselect :activate-key opts.activate-key
                 :emphasis opts.emphasis :flashes []
                 :active {}
                 :stats {:rest 0 :live 0 :over 0}
                 :bridges (if toolbar [(.. prefix ".arrange") (.. prefix ".fit")] [])
                 :can-connect opts.can-connect :can-delete opts.can-delete
                 :on-add opts.on-add :on-connect opts.on-connect :on-disconnect opts.on-disconnect :on-delete opts.on-delete
                 :on-connect-empty opts.on-connect-empty :on-connect-empty-input opts.on-connect-empty-input
                 :on-move opts.on-move :on-arrange opts.on-arrange :on-select opts.on-select
                 :on-activate opts.on-activate :on-context opts.on-context :on-view opts.on-view
                 :on-reject opts.on-reject :on-value opts.on-value :on-value-pick opts.on-value-pick
                 :on-window opts.on-window :window-node opts.window-node :on-resize opts.on-resize :on-strip opts.on-strip
                 :on-raster opts.on-raster})]
    ;; Ob eine Kante mit :latent gerade zu sehen ist: gewählt, oder einer ihrer Knoten überfahren (mit :emphasis),
    ;; gewählt, oder das Abzeichen ihres Ziels überfahren. Eine Funktion je Fläche (Zeichnung und Treffer).
    (set record.edge-shown?
         (fn [edge]
           (let [m record.model]
             (or (not edge.latent)
                 (. m.selected-edges edge.key)
                 (= record.hover-mark edge.to)
                 (and record.hover-focus (or (= record.hover-focus edge.from) (= record.hover-focus edge.to)))
                 (. m.selected edge.from) (. m.selected edge.to)
                 false))))
    ;; Die Schrift bei 100 % misst die Knoten; die Stufe wird beim ersten Zeichnen wiederverwendet.
    (painter.ui-font-of record)
    (painter.colors-of record)
    (when toolbar
      ;; Flache Werkzeugknöpfe wie in den übrigen Leisten über Dokumenten (`ui_widgets_window_bar.flat-style`).
      (let [symbols (symbol-bar?)
            make (fn [rect text symbol click]
                   (let [button (window-bar.flat-style
                                 (basic.button (if symbols
                                                   {:parent root :rect rect :text "" :symbol symbol
                                                    :symbol-size (metrics.get :icon-size) :on-click click}
                                                   {:parent root :rect rect :text text :on-click click})))]
                     ;; Name im Hinweis wie an den Knöpfen der Ansichtsleiste.
                     (when symbols (basic.hint button text))
                     button))]
        (set record.arrange-button (make parts.arrange (t :w.graph.arrange) "grid" (.. prefix ".arrange")))
        (set record.fit-button (make parts.fit (t :w.graph.fit) "fit-all" (.. prefix ".fit")))
        ;; Namen für Befehlskanal und Drehbücher (`#knotenflaeche.anordnen`, `#knotenflaeche.einpassen`): Die
        ;; Symbolknöpfe tragen keinen Text mehr, über den ein Klick sie fände.
        (ui.note-name record.arrange-button.root "knotenflaeche.anordnen")
        (ui.note-name record.fit-button.root "knotenflaeche.einpassen")
        (when add-width
          (set record.add-button (window-bar.flat-style
                                  (basic.button {:parent root :rect parts.add :text opts.add-label
                                                 :symbol opts.add-symbol
                                                 :symbol-size (and opts.add-symbol (metrics.get :icon-size))
                                                 :on-click (.. prefix ".add")})))
          (ui.note-name record.add-button.root "knotenflaeche.hinzufuegen")
          (set record.bridge-add (.. prefix ".add"))
          (table.insert record.bridges record.bridge-add))
        (when raster?
          (set record.raster-button (make parts.raster (t :w.graph.raster) "snap" (.. prefix ".raster")))
          (set record.align-button (make parts.align (t :w.graph.align) "xy-point" (.. prefix ".align")))
          ;; Ein Befehl, kein Schalter: Fadenkreuz statt Rastersymbol (das läse sich wie „Raster zeigen“), Hinweis sagt was.
          (when (symbol-bar?) (basic.hint record.align-button (t :w.graph.align_hint)))
          (ui.note-name record.raster-button.root "knotenflaeche.raster")
          (ui.note-name record.align-button.root "knotenflaeche.ausrichten")
          (set record.bridge-raster (.. prefix ".raster"))
          (set record.bridge-align (.. prefix ".align"))
          (table.insert record.bridges record.bridge-raster)
          (table.insert record.bridges record.bridge-align)))
      (set record.bridge-arrange (.. prefix ".arrange"))
      (set record.bridge-fit (.. prefix ".fit")))
    (update-zoom-label record)
    (when raster? (set-raster record (= opts.raster true)) (set record.dirty-grid opts.raster))
    (set-graph record (or opts.graph {}) opts.positions)
    ;; Etwas Luft, damit der erste Knoten nicht an der Leiste klebt.
    (model.set-pan record.model START-PAN START-PAN)
    (apply-view record)
    record))

(fn add-from-button [record callbacks]
  "Knopf „Hinzufügen“: dasselbe :on-add wie Umschalt+A, das Menü unter dem Knopf, der neue Knoten mittig."
  (let [(bx by _bw bh) (engine.element-rect record.add-button.root)
        (vx vy vw vh) (engine.element-rect record.view)
        (wx wy) (world-of record (+ vx (/ vw 2)) (+ vy (/ vh 2)))]
    (call record :on-add {:x bx :y (+ by bh) :world-x wx :world-y wy :button true} callbacks)))

(fn ensure-bridges [record callbacks]
  "Die Knöpfe rufen über Namen; die Brücken liegen in der Tabelle des Schritts und entstehen einmal je Tabelle (F5).
  Die Tabelle wird am Eintrag gemerkt, damit sweep sie beim Entfernen abmelden kann (record.bridges)."
  (when (and callbacks record.bridge-arrange)
    (set record.callbacks callbacks)
    (when (not (. callbacks record.bridge-arrange))
      (tset callbacks record.bridge-arrange (fn [_] (arrange record callbacks)))
      (tset callbacks record.bridge-fit (fn [_] (fit record)))
      (when record.bridge-add
        (tset callbacks record.bridge-add (fn [_] (add-from-button record callbacks))))
      (when record.bridge-raster
        (tset callbacks record.bridge-raster (fn [_] (toggle-raster record callbacks)))
        (tset callbacks record.bridge-align (fn [_] (snap-to-raster record callbacks)))))))

(form.add-handler :graph handle)
(form.add-advance
 (fn [records callbacks step]
   (for [index 1 (length records)]
     (let [record (. records index)]
       (when (= record.kind :graph) (ensure-bridges record callbacks))))
   (advance records callbacks step)))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Knöpfe und Formulare auf."
  (widgets.ensure-root name root routes {:watches [:basic :form]})
  root)

{: add-root : create : set-row-mark : set-input-mark : set-raster : snap-to-raster : set-reserve : screen-of-window : screen-of-strip : screen-of-row : set-strip :TIP-DELAY TIP-DELAY : measure-node : set-node-preview : visible-previews : set-port-value : select : gesture : screen-of-value : set-graph : set-active : flash : set-shares : arrange : fit : set-view : set-pan : positions : set-rect
 : screen-of-node : screen-of-port : screen-of-world : world-at : hit-at : cancel-gesture : swallow-press}
