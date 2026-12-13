;; Daten bauen den nativen Elementspeicher mit Layout und Zeigerangaben.
;; build liefert Wurzelkennung und eine Namenstabelle. Beide darf das Spiel in engine.state über F5 behalten;
;; dieses Modul hält keine eigenen lebenden Bäume und muss beim Weltleeren keine Kennungen zurücksetzen.
(local engine (require :engine))
(local roots (require :ui_roots))
(local layout-props (require :ui_layout))
(local focus-props (require :ui_focus))
(local text-props (require :ui_text))
(local style-props (require :ui_style))
(local cells-props (require :ui_cells))
(local {: sorted-keys} (require :keys))
(local kinds {:free true :box true :text true :drawing true :viewport true :cells true})
(local known {:id true :rect true :owner true :layer true :text true :color true :radius true :font true :size true :pointer true :on-event true
              ;; Symbol aus assets/icons/ und die Pixelgröße seiner Rasterung.
              :symbol true :symbol-size true
              ;; Kleine Form (:triangle-left/-right/-down/-up, :check) mit Umriss, harter Kante, Einrückung, Strich.
              :form true :form-outline true :form-hard true :form-inset true :form-stroke true
              ;; Quellen eines Kastens ohne Dateibild: ein Video (set-box-video) und die Nebenansicht
              ;; (set-box-view). Die Angabe ist die Laufzeitkennung des Videos beziehungsweise der Ansicht.
              :video true :view true})
(local style-known style-props.known)

(fn finite-number? [value]
  (and (= (type value) :number) (= value value) (<= (math.abs value) 3.4028234e38)))

(fn numbers [entries count label]
  (assert (and (= (type entries) :table) (= (length entries) count))
          (.. "ui: " label " braucht " count " Zahlen"))
  (for [i 1 count]
    (assert (finite-number? (. entries i)) (.. "ui: " label " braucht endliche Zahlen"))))

(fn check-description [tree names seen root?]
  (assert (and (= (type tree) :table) (. kinds (. tree 1)))
          "ui: Art muss free, box, text, drawing, viewport oder cells sein")
  (assert (not (. seen tree)) "ui: Kreis oder mehrfach verwendete Beschreibung")
  (tset seen tree true)
  (let [props (. tree 2)]
    (assert (= (type props) :table) "ui: Eigenschaften als Tabelle an zweiter Stelle erforderlich")
    (each [_ key (ipairs (sorted-keys props))]
      (assert (or (. known key) (. style-known key) (. layout-props.known key) (. focus-props.known key)
                  (. text-props.known key) (. cells-props.known key))
              (.. "ui: unbekannte Eigenschaft " (tostring key))))
    (style-props.validate props)
    (layout-props.validate props)
    (focus-props.validate props)
    (text-props.validate props)
    (cells-props.validate props (. tree 1))
    (when props.text-edit
      (assert (= (. tree 1) :text) "ui: text-edit gehört an ein Textelement")
      (assert (or (= props.rotation nil) (= props.rotation :none))
              "ui: text-edit und rotation schließen sich aus (Marke und Auswahl folgen keiner Drehung)"))
    (when props.rotation
      (assert (= (. tree 1) :text) "ui: rotation gehört an ein Textelement"))
    (when props.shortcuts
      (assert (or root? props.focus-scope (and props.pointer props.pointer.modal))
              "ui: shortcuts gehören an einen Fokusbereich"))
    (when (not= props.on-event nil)
      (assert (= (type props.on-event) :string) "ui: on-event braucht einen Rückrufnamen"))
    (when props.pointer
      (assert (= (type props.pointer) :table) "ui: pointer braucht eine Tabelle")
      (each [key entry (pairs props.pointer)]
        (if (= key :cursor)
            (assert (. {:default true :text true :pointer true :ew-resize true :ns-resize true
                        :nwse-resize true :nesw-resize true :move true} entry) "ui: unbekannte Zeigerform")
            (do
              (assert (. {:hit true :ignore true :disabled true :drag true :drop true :modal true
                          :wheel true :capture true} key) "ui: unbekannte Zeigereigenschaft")
              (assert (= (type entry) :boolean) "ui: Zeigereigenschaft braucht Wahrheitswert")))))
    (when (not= props.id nil)
      (assert (= (type props.id) :string) "ui: id muss ein Text sein")
      (assert (not (. names props.id)) (.. "ui: doppelte id " props.id))
      (tset names props.id true))
    (when (not= props.owner nil)
      (assert root? "ui: owner gehört nur an die Wurzel")
      (assert (or (= props.owner :world) (= props.owner :window)) "ui: unbekannter Besitzer"))
    (when (not= props.layer nil)
      (assert root? "ui: layer gehört nur an die Wurzel")
      (assert (and (finite-number? props.layer) (>= props.layer 0) (<= props.layer 7)
                   (= props.layer (math.floor props.layer))) "ui: layer muss eine ganze Zahl von 0 bis 7 sein"))
    (when (not= props.text nil)
      (assert (and (= (. tree 1) :text) (= (type props.text) :string)) "ui: text gehört als Text an ein Textelement"))
    (when (not= props.rect nil)
      (numbers props.rect 4 "rect")
      (assert (and (>= (. props.rect 3) 0) (>= (. props.rect 4) 0)) "ui: rect braucht nicht negative Maße"))
    (when (not= props.color nil) (numbers props.color 4 "color"))
    (when (not= props.radius nil)
      (assert (and (finite-number? props.radius) (>= props.radius 0)) "ui: radius muss nicht negativ sein"))
    (when (not= props.size nil)
      (assert (and (finite-number? props.size) (> props.size 0)) "ui: size muss positiv sein"))
    (when (not= props.font nil)
      (assert (and (finite-number? props.font) (>= props.font 0) (<= props.font 2147483647)
                   (= props.font (math.floor props.font))) "ui: font muss eine Schriftkennung sein"))
    (when (not= props.symbol nil)
      (assert (and (= (. tree 1) :box) (= (type props.symbol) :string) (> (length props.symbol) 0))
              "ui: symbol gehört als Name an einen Kasten"))
    (when (not= props.symbol-size nil)
      (assert (and (finite-number? props.symbol-size) (>= props.symbol-size 8) (<= props.symbol-size 256)
                   (= props.symbol-size (math.floor props.symbol-size)))
              "ui: symbol-size muss eine ganze Zahl von 8 bis 256 sein"))
    (when (not= props.form nil)
      (assert (and (= (. tree 1) :box) (. {:triangle-left true :triangle-right true :triangle-down true
                                           :triangle-up true :check true} props.form))
              "ui: form (:triangle-left, :triangle-right, :triangle-down, :triangle-up, :check) gehört an einen Kasten")
      (assert (not props.symbol) "ui: form und symbol schließen sich aus"))
    (when (or props.form-outline props.form-hard props.form-inset props.form-stroke)
      (assert props.form "ui: form-outline, form-hard, form-inset und form-stroke gehören zu form")
      (assert (and (or (= props.form-inset nil) (and (finite-number? props.form-inset) (>= props.form-inset 0)))
                   (or (= props.form-stroke nil) (and (finite-number? props.form-stroke) (>= props.form-stroke 0))))
              "ui: form-inset und form-stroke brauchen endliche Zahlen ab 0"))
    (when (and props.symbol-size (not props.symbol))
      (assert false "ui: symbol-size gehört zu symbol"))
    ;; Video und Nebenansicht sind Quellen eines Kastens; ihre Kennungen vergibt die Engine zur Laufzeit.
    (each [_ [value label] (ipairs [[props.video "video"] [props.view "view"]])]
      (when (not= value nil)
        (assert (= (. tree 1) :box) (.. "ui: " label " gehört an einen Kasten"))
        (assert (and (finite-number? value) (>= value 0) (= value (math.floor value)))
                (.. "ui: " label " braucht eine ganze Kennung ab 0"))))
    (when (and props.symbol (not props.symbol-size) (not props.rect))
      (assert false "ui: symbol braucht symbol-size oder ein rect für die Vorgabe"))
    (for [i 3 (length tree)] (check-description (. tree i) names seen false))))

;; Namen für den Befehlskanal (--listen, Kurzform find #name): Im Entwicklungsmodus merkt sich build zu jeder Kennung
;; den Namen (id) aus der Beschreibung, in engine.state.ui-names. Tote Kennungen räumt ein Durchgang alle 4096 Einträge
;; weg. Ohne Entwicklungsmodus (--release) entsteht nichts; das Bild ändert der Bestand nie.
(local note-names? (not= nil (rawget _G :engine_listen_start)))
(var noted 0)

(fn note-name [id name]
  (when (and note-names? engine.state)
    (let [names (or (. engine.state :ui-names) (let [fresh {}] (tset engine.state :ui-names fresh) fresh))]
      (tset names id name)
      (set noted (+ noted 1))
      (when (> noted 4096)
        (set noted 0)
        (each [handle _ (pairs names)]
          (when (not (engine.element? handle)) (tset names handle nil)))))))

(fn fill-tree [tree parent ids made deferred routes neighbors unit-scale handles originals]
  (let [kind (. tree 1)
        props (. tree 2)
        id (assert (engine.element kind parent props.owner) "ui: Elementspeicher voll")]
    (table.insert made id)
    ;; Für ui_source_text: die Kennung zur Beschreibung, aus der das Element entstand (normalize kopiert die Tabellen).
    (when handles (tset handles (or (and originals (. originals tree)) tree) id))
    (when props.id (tset ids props.id id) (note-name id props.id))
    (when props.rect (engine.set-element-rect id (table.unpack props.rect)))
    (when props.layer (engine.set-element-layer id props.layer))
    (when props.pointer (engine.set-element-pointer id props.pointer))
    (when props.on-event (tset routes id props.on-event))
    ;; Stilrolle zuerst: Innenabstand, Schrift und Größe des Themas sind Vorgaben, ausdrückliche Angaben folgen.
    (style-props.apply id props (= parent nil))
    (layout-props.apply id props)
    (focus-props.apply id props routes neighbors)
    (text-props.apply id props routes)
    (when (= kind :cells) (cells-props.apply id props))
    (when props.scroll (table.insert deferred [id props.scroll]))
    (when (or (= kind :box) (= kind :text))
      (let [box (engine.element-visual id)]
        (when props.color
          (engine.set-box-color box (table.unpack props.color))
          ;; Ausdrückliche Farbe schlägt den Stil: bei text die Textfarbe, bei box die Füllung; ein Symbol ist
          ;; Tinte wie Text und nimmt die Textfarbe.
          (engine.set-element-style-property id (if (or (= kind :text) props.symbol props.form) 4 0)
                                            (table.unpack props.color)))
        (when props.radius
          ;; Ein Zahlenwert gilt für alle vier Ecken (wie set-box-radius); die Überschreibung trägt dieselben vier.
          (engine.set-box-radius box props.radius)
          (engine.set-element-style-property id 3 props.radius props.radius props.radius props.radius))
        (when (or props.font props.size)
          ;; Schrift und Größe vor dem Text: Bei einem Text ist die Schrift eine Layoutangabe, und ihre fehlende Hälfte
          ;; bleibt die Vorgabe der Stilrolle (set-element-font kennt „behalten“). Ein Kasten trägt Text nur über die
          ;; Kasten-API; dort setzt set-box-font den Pinsel.
          (when (= kind :box) (engine.set-box-font box props.font props.size))
          (engine.set-element-font id props.font props.size)
          (when props.font (engine.set-element-style-property id 6 props.font 0 0 0))
          (when props.size (engine.set-element-style-property id 7 props.size 0 0 0)))
        ;; Symbol als Form des Kastens; symbol-size oder ohne sie die Breite des Rechtecks, bei dp mal Skalierung (auch
        ;; symbol-size: die Engine zeichnet Symbole 1:1 in ihrer Rastergröße, ohne Strecken).
        (when props.symbol
          (let [pixels (math.min 256 (math.floor (+ 0.5 (* (or props.symbol-size (. props.rect 3)) unit-scale))))]
            (assert (engine.set-box-symbol box props.symbol pixels)
                    (.. "ui: Symbol nicht ladbar: " props.symbol))))
        ;; Quellen statt Dateibild. Die Ansicht liegt über einem Video wie eine Fläche über ihrem Bild; Ausschnitt,
        ;; Filter, Mischart und Ecken gelten unverändert.
        (when props.video (engine.set-box-video box props.video))
        (when props.view (engine.set-box-view box props.view))))
    (when props.form
      (assert (engine.set-box-form (engine.element-visual id) props.form
                                   {:outline props.form-outline :hard props.form-hard :inset props.form-inset
                                    :stroke props.form-stroke})
              (.. "ui: Form nicht setzbar: " (tostring props.form))))
    (when (= kind :text) (engine.set-element-text id (or props.text "")))
    ;; Zellraster: Farbe und Radius sind die Elementfläche hinter den Zellen; Schrift und Größe setzt schon
    ;; cells-props.apply. Die Stil-Überschreibung legt zugleich fest, dass eine Fläche gezeichnet wird.
    (when (= kind :cells)
      (when props.color
        (engine.set-element-style-property id 0 (table.unpack props.color))
        (engine.set-cells-background id true))
      (when props.radius
        (engine.set-element-style-property id 3 props.radius props.radius props.radius props.radius)
        (engine.set-cells-background id true))
      (when props.style
        (engine.set-cells-background id true)))
    (for [i 3 (length tree)] (fill-tree (. tree i) id ids made deferred routes neighbors unit-scale handles originals))
    id))

(fn build-under [description options]
  "Baut eine Beschreibung als Kind unter options.parent (vor options.before, nil: ans Ende). Die Tabellen options.ids,
  options.routes, options.neighbors und options.handles werden geteilt (für ui_source_text beim Neuladen); ui.build nutzt
  dieselbe Funktion ohne Eltern. Fokusnachbarn löst der Aufrufer mit finish-focus, wenn alle Teilbäume stehen."
  (let [opts (or options {})
        parent opts.parent
        ids (or opts.ids {})
        routes (or opts.routes {:shortcuts {} :edits {}})
        neighbors (or opts.neighbors [])
        deferred (or opts.deferred [])
        handles opts.handles
        originals {}
        made []
        normalized (layout-props.normalize description {} originals)
        unit-scale (or opts.unit-scale
                        (if (= (. normalized 2 :units) :dp) (engine.ui-scale)
                            (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)))]
    (check-description normalized ids {} (= parent nil))
    (let [(ok root) (pcall fill-tree normalized parent ids made deferred routes neighbors unit-scale handles originals)]
      (if ok
          (do
            (each [_ entry (ipairs deferred)]
              (engine.set-element-scroll (. entry 1) (. entry 2 1) (. entry 2 2)))
            (when parent (engine.set-element-parent root parent opts.before))
            root)
          (do
            (when (. made 1) (engine.remove-element (. made 1)))
            (error root 0))))))

(fn build [description handles]
  "Baut [art eigenschaften kind …], mit freier Platzierung oder nativen Layout-Eigenschaften.
  Liefert Wurzelkennung, Tabelle id → Kennung und Tabelle Kennung → Rückrufname.
  handles (freiwillig) merkt zu jeder Beschreibung die Kennung des Elements.
  :owner und :layer stehen nur an der Wurzel.
  Bei fehlerhaften Daten oder fehlendem Platz wird der angefangene Baum entfernt und ein Fehler gemeldet."
  (let [ids {}
        routes {:shortcuts {} :edits {}}
        neighbors []
        root (build-under description {:ids ids :routes routes :neighbors neighbors :handles handles
                                       :unit-scale (if (= (. description 2 :units) :dp)
                                                       (engine.ui-scale) 1)})]
    (let [(ok problem) (pcall focus-props.finish neighbors ids)]
      (if ok
          (values root ids routes)
          (do
            (engine.remove-element root)
            (error problem 0))))))

(fn layout [root width height]
  "Setzt die Fläche der Wurzel und führt nur schmutzige Teilbäume nach. Ergebnis: Zahl bearbeiteter Elemente."
  (engine.set-element-rect root 0 0 width height)
  (engine.ui-layout))

;; Keine Tabellen/Closures im Ereignisweg. Den Eltern vor dem Rückruf lesen; Entfernen wird danach geprüft.
;; routes enthält nur Namen und darf in engine.state bleiben; callbacks kommt aus dem neu geladenen Skript.
;; dispatch ist nur der Weg der Wurzelliste (ui_roots); Skripte rufen step.
(fn dispatch [root routes callbacks]
  "Leitet Ereignisse dieser Wurzel vom Ziel über parent weiter. Wahr beendet den Weg.
  Rückruf: current, Art, target, related, Taste, x, y, dx, dy, Rad-x, Rad-y, key, mods. Nur für die Wurzelliste;
  Skripte rufen step."
  (text-props.step root routes callbacks)
  (focus-props.shortcuts root routes)
  (let [limit (engine.element-count)]
    (var drag-field nil)
    (for [index 1 (engine.ui-event-count)]
      (let [(kind target related button x y dx dy wx wy key mods) (engine.ui-event index)]
        ;; Ziehen zum Auswählen endet mit dem Loslassen (auch außerhalb des Feldes).
        (when (or (= kind :release) (= kind :drag-end) (= kind :cancel))
          (when (text-props.drag-id) (text-props.end-drag)))
        (var ancestor target)
        (var belongs false)
        (for [_ 1 limit &until (or belongs (not ancestor))]
          (if (= ancestor root) (set belongs true) (set ancestor (engine.element-parent ancestor))))
        (when belongs
          (var current target)
          (var taken false)
          (for [_ 1 limit &until (or taken (not current))]
            (if (not (engine.element? current))
                (set current nil)
                (let [parent (engine.element-parent current)
                      entries (and routes.shortcuts (. routes.shortcuts target))
                      shortcut (and (= kind :shortcut) (= current target) entries (. entries key))
                      name (or (and shortcut (. shortcut 2)) (. routes current))
                      callback (and name (. callbacks name))]
                  (when (and (= current target) (. routes.edits current))
                    (if (and (= kind :press) (= button 1))
                        (text-props.press current x y routes)
                        (= kind :drag-move)
                        (do (text-props.drag-to current dx dy routes)
                            (set drag-field current))
                        (= kind :hold)
                        (when (not= current drag-field)
                          (text-props.drag-to current dx dy routes))))
                  (when callback (set taken (callback current kind target related button x y dx dy wx wy key mods)))
                  (if (= current root) (set current nil) (set current parent))))))))))

(fn step [callbacks]
  "Einmal je Schritt aufrufen, am Ende; bedient alle Wurzeln der Wurzelliste (ui_widgets.add-root): je Wurzel erst
  die Wächter der Widgetarten (etwa Popup), dann die Ereignisse dieser Wurzel. Bearbeitbare Textelemente bekommen
  Getipptes und den IME-Vorschlag dabei; ein Druck setzt ihre Marke. Tote Wurzeln fallen aus der Liste, ein zweiter
  Aufruf im selben Schritt tut nichts."
  (roots.run callbacks dispatch))

;; Umbruch wie das native Layout ·································································································
;; Die Zeilen sind die des Layouts (ui_text_layout%text_wrapped, derselbe Lauf wie text_fit bei :wrap true): Leerraum
;; zwischen Wörtern wird ein Leerzeichen, ausdrückliche Zeilenwechsel bleiben samt Einrückung, ein zu langes Wort wird
;; nicht geteilt, UTF-8-Zeichen nie an Bytes. Vorbereitung, nicht je Schritt.

(fn split-lines [text]
  "Zerlegt einen Text an seinen Zeilenwechseln; ein Text ohne Zeilenwechsel ergibt eine Zeile."
  (let [lines []]
    (each [line (string.gmatch (.. text "\n") "(.-)\n")]
      (table.insert lines line))
    lines))

(fn wrap [text size width font]
  "Bricht text in die Zeilen, die das native Layout bei :wrap true bei der Zeilenhöhe size und der Breite width bildet;
  font ist eine Schriftkennung (nil: die eingebaute Schrift). Liefert eine Liste von Zeilen. Dieselbe Rechnung wie das
  Layout: Unterschneidung, UTF-8- und Leerraumregeln stimmen überein. In der Engine rufen; Preis je Aufruf ist ein
  Text mit Zeilenwechseln und seine Zerlegung."
  (split-lines (engine.wrap-text (or font 0) text size width)))

{:build build :build-under build-under :note-name note-name :finish-focus focus-props.finish :layout layout
 :step step :wrap wrap
 :shortcuts focus-props.shortcuts
 :hit engine.ui-hit :events engine.ui-event-count :event engine.ui-event}
