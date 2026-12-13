;; Suchmenü (Befehlspalette). Ein Popup mit Suchfeld und gefilterten Einträgen; der Filter ist der des Suchbaums
;; (tree_filter.fnl, flacher Baum ohne Hierarchie): Groß- und Kleinschreibung gleich, Teiltext zählt, gesperrte Einträge
;; erscheinen, lassen sich aber nicht auslösen. Pfeile wandern, Eingabe löst den ersten gültigen Treffer aus, Escape
;; schließt und gibt den Fokus zurück; Tippen filtert im nächsten Schritt.
;;
;;   (local search (require :ui_widgets_search_menu))
;;   (search.open {:anchor ids.knopf :area [1280 720] :items [{:id "neu" :label "Neu"}]
;;                 :font fonts.body :on-action "palette-aktion"})
;;
;; Die Zeilen stehen wie im Menüpanel in Flächenkoordinaten (eigenes Zeilenfenster statt nativem Rollbereich, wie im
;; Menüpanel begründet); ein Filter blendet Zeilen aus, der Bildlauf verschiebt sie. Zustand (Treffer,
;; Auswahl, Wurzeln) liegt in engine.state und übersteht F5; Rückrufe sind Namen.
(local {: t} (require :lang))
(local engine (require :engine))
(local widgets (require :ui_widgets))
(local popups (require :ui_widgets_popups))
(local panel (require :ui_widgets_menu_panel))
(local model (require :ui_widgets_menu_model))
(local tree (require :tree_filter))
(local sizes (require :ui_metrics))
(local typo (require :ui_typo))
(local theme (require :ui_theme))
(local scrollbar (require :ui_widgets_scrollbar))
(local rect-source (require :ui_widgets_rect))
(local place (require :ui_widgets_place))

(fn band-under? [options]
  "Band unter den Zeilen: ausdrücklich (:band-under) oder im Standardthema immer (eine Auswahlfarbe)."
  (or (and options options.band-under) (theme.standard?)))

(fn band-description [prefix]
  "Auswahlband: im Standardthema die gewählte Listenzeile (`:selected-row`, `:accent-soft`) wie im Menüpanel, sonst
  der durchscheinende Akzent `:selection`."
  (if (theme.standard?)
      [:box {:id (panel.id prefix :highlight) :style :selected-row :selected true :rect [0 0 1 1]}]
      [:box {:id (panel.id prefix :highlight) :style :selection :rect [0 0 1 1]}]))

(local KEY-RETURN 40)
(local KEY-ESCAPE 41)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local KEY-PAGE-UP 75)
(local KEY-PAGE-DOWN 78)
(fn field-height [] (sizes.get :field-height))
(fn header-height [] (sizes.get :title-height))

(local MAX-ROWS 8)

(fn store []
  (when (not engine.state.ui-widgets-search-menu)
    (set engine.state.ui-widgets-search-menu {:entries {} :counter 0}))
  engine.state.ui-widgets-search-menu)

(fn next-counter []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    state.counter))

(fn units-option []
  (if (= (engine.ui-units) :dp) :dp nil))

(fn panel-width [items font area minimum]
  (let [(measure root) (panel.native-measure font (panel.row-text-size))
        least (or minimum 300)
        wanted (model.width items measure {:minimum least})]
    (when root (engine.remove-element root))
    (math.max (math.min least (- (. area 1) 32)) (math.min wanted (- (. area 1) 32)))))

(fn row-count [items options]
  (let [limit (or options.max-rows MAX-ROWS)
        wanted (or options.visible-rows limit)]
    (math.max 1 (math.min wanted (length items) limit))))

(fn fill-rows [options fixed]
  ":fill-height: so viele Zeilen, wie neben dem Anker bis zum Rand der Fläche passen (auf
  der Seite mit mehr Platz oder der in :place verlangten, mit Abstand und Rand aus :place wie ui_widgets_place.at),
  mindestens drei. fixed: Höhe des Panels ohne die Zeilen."
  (let [area (or options.area [1280 720])
        place-options (or options.place {})
        (ay ah) (if options.anchor
                    (let [(_ y _ h) (engine.element-rect options.anchor)] (values (or y 0) (or h 0)))
                    (values (or (and options.rect (. options.rect 2)) 0) (or (and options.rect (. options.rect 4)) 0)))
        gap (or place-options.gap place.DEFAULT-GAP)
        margin (or place-options.margin place.DEFAULT-MARGIN)
        below (- (. area 2) (+ ay ah gap) margin)
        above (- ay gap margin)
        room (- (case place-options.side :below below :above above _ (math.max below above)) fixed)]
    (math.max 3 (math.floor (/ room (model.row-height))))))

(fn content-description [prefix items font options]
  "Suchfeld und Zeilen als freie Kinder des Panels (Rechtecke setzt layout); eine ziehbare Kopfzeile, wenn das
  Suchmenü als bewegliche Befehlspalette geöffnet wird (Kopfzeile als Griff, wie die Werkzeugfenster)."
  (let [descriptions []]
    (when (and options options.movable)
      (table.insert descriptions [:box {:id (panel.id prefix :header) :style :headerbar
                                        :rect [0 0 100 (header-height)] :pointer {:hit true :drag true}}])
      (table.insert descriptions [:text {:id (panel.id prefix :title) :text (or (and options options.title) (t :w.search_menu.palette_title))
                                         :style :heading :padding 0 :align-x :start :align-y :center
                                         :rect [0 0 100 (header-height)] :pointer {:ignore true}}]))
    ;; Mit :field-box liegt ein Kasten der Rolle :entry hinter dem Suchfeld (die Palette des Editors nutzt ihn);
    ;; ohne ist das Feld nur Text.
    (when (and options options.field-box)
      (table.insert descriptions [:box {:id (panel.id prefix :field-box) :style :entry :rect [0 0 100 (field-height)]
                                        :pointer {:ignore true}}]))
    (table.insert descriptions [:text {:id (panel.id prefix :field) :text "" :style :entry :font font :size (sizes.get :font-body)
                                       :rect [0 0 100 (field-height)] :padding [(sizes.get :padding) (sizes.get :gap-small) (sizes.get :padding) (sizes.get :gap-small)]
                                       :align-y :center :focusable true :takes-arrows true :text-edit true}])
    ;; Gedämpfter Platzhalter über dem leeren Feld, wie beim Textfeld (ohne Option entsteht kein Element).
    (when (and options options.placeholder (not= options.placeholder ""))
      (table.insert descriptions [:text {:id (panel.id prefix :placeholder) :text options.placeholder :style :dim
                                         :font font :size (sizes.get :font-body)
                                         :rect [0 0 100 (field-height)]
                                         :padding [(sizes.get :padding) (sizes.get :gap-small) (sizes.get :padding) (sizes.get :gap-small)]
                                         :align-y :center :pointer {:ignore true}}]))
    ;; Mit :band-under liegt das Auswahlband deckend unter den Zeilen, die gewählte Zeile trägt dann den
    ;; SELECTED-Text ihrer Rolle; ohne die Angabe liegt es über den Zeilen.
    (let [band-under (band-under? options)]
      (when band-under
        (table.insert descriptions (band-description prefix)))
      (each [index item (ipairs items)]
        (if item.header
            ;; Kopfzeile einer Gruppe (Datei, Bearbeiten …, „Zuletzt benutzt“), gedämpft und ohne
            ;; Treffer; sie lässt sich nie wählen. Ohne :header-Einträge entsteht keine.
            (table.insert descriptions
                          [:box {:id (panel.row-id prefix index) :color [0 0 0 0] :rect [0 0 200 (model.row-height)]
                                 :layout :line :dir :row :align :center
                                 :padding [(sizes.get :padding) 0 (sizes.get :padding) 0] :pointer {:ignore true}}
                           [:text {:id (panel.part-id prefix index :label) :text item.label :style :dim :font font
                                   :size (sizes.get :font-body) :padding 0 :align-y :center :pointer {:ignore true}}]])
            (table.insert descriptions (panel.row-description prefix index item {:font font :size (sizes.get :font-body) :width 200
                                                                    :check (and options options.symbols true)}))))
      ;; Nr. 66, :scrollbar: unsichtbare Fläche des Zeilenfensters als Ziel der Bildlaufleiste (rechts daneben).
      (when (and options options.scrollbar)
        (table.insert descriptions [:box {:id (panel.id prefix :list) :color [0 0 0 0] :rect [0 0 1 1]}]))
      ;; Leerzustand: Kein Treffer zeigt einen gedämpften Hinweis statt einer leeren Fläche (nur mit :empty-text).
      (when (and options options.empty-text)
        (table.insert descriptions [:text {:id (panel.id prefix :empty) :text "" :style :dim :font font
                                           :size (sizes.get :font-body) :rect [0 0 100 (model.row-height)]
                                           :padding [(sizes.get :padding) 0 (sizes.get :padding) 0]
                                           :align-y :center :hidden true :pointer {:ignore true}}]))
      (when (not band-under)
        (table.insert descriptions (band-description prefix)))
      ;; Eine Zeile mit der Beschreibung des markierten Eintrags unter der Liste (nur mit
      ;; :describe; ohne die Angabe entsteht kein Element).
      (when (and options options.describe)
        (table.insert descriptions [:text {:id (panel.id prefix :description) :text "" :style :dim :font font
                                           :size (sizes.get :font-body) :rect [0 0 100 (model.row-height)]
                                           :padding [(sizes.get :padding) 0 (sizes.get :padding) 0]
                                           :align-y :center :pointer {:ignore true}}]))
      descriptions)))

(fn model-of [items]
  (let [nodes []]
    (each [_ item (ipairs items)]
      ;; :keywords (etwa der Name der Datei einer Komponente) findet die Suche mit, ohne dass er im Text steht.
      (table.insert nodes (tree.tree-node item.id (if item.keywords (.. item.label " " item.keywords) item.label)
                                          0 true (and item.enabled (not item.header)))))
    (tree.tree-model nodes 1 false)))

;;; Gruppen und unscharfe Suche. Nur mit :header-Einträgen oder :match :fuzzy; sonst gilt der Filter des Suchbaums
;;; (Teiltext).

(fn word-start? [text position]
  (or (= position 1)
      (let [before (string.sub text (- position 1) (- position 1))]
        (not= nil (string.find before "[%s%._%-/]")))))

(fn term-score [text term]
  "Bewertung eines Suchworts in text (beides klein): zusammenhängend vor verstreut, Wortanfang und früh vor spät.
  Verstreut heißt: alle Zeichen in dieser Folge (wie Strg+P in VS Code und Godots Schnellöffnen). nil: kein Treffer."
  (let [at (string.find text term 1 true)]
    (if at
        (+ 1000 (if (word-start? text at) 500 0) (- (math.min at 200)))
        (do (var position 0)
            (var gaps 0)
            (var ok true)
            (for [i 1 (length term) &until (not ok)]
              (let [found (string.find text (string.sub term i i) (+ position 1) true)]
                (if found
                    (do (when (> found (+ position 1)) (set gaps (+ gaps 1)))
                        (set position found))
                    (set ok false))))
            (when ok (math.max 1 (- 500 (* 20 gaps) (math.min position 200))))))))

(fn fuzzy-score [text query contiguous]
  "Summe der Wortbewertungen; jedes Wort (durch Leerraum getrennt) muss treffen. contiguous: nur zusammenhängend
  (Zusatztexte wie Pfade; verstreut über einen ganzen Pfad trifft fast alles)."
  (var total 0)
  (var ok true)
  (each [term (string.gmatch query "%S+") &until (not ok)]
    (let [score (term-score text term)]
      (if (and score (or (not contiguous) (>= score 1000))) (set total (+ total score)) (set ok false))))
  (and ok total))

(fn item-score [record index query]
  (let [item (. record.items index)
        label (. record.lower-labels index)]
    (if record.fuzzy
        ;; Treffer in der Beschriftung zählen doppelt vor Treffern im Zusatz (Pfad, Schlüsselwörter).
        (let [own (fuzzy-score label query)
              extra (and (. record.lower-extras index) (fuzzy-score (. record.lower-extras index) query true))]
          (if (and own extra) (math.max (* 2 own) extra) own (* 2 own) extra))
        ;; Ohne :match :fuzzy: jedes Wort als Teiltext (Reihenfolge der Wörter gleich), etwa „neu sz“ für „Neue Szene“.
        (let [text (.. label " " (or (. record.lower-extras index) ""))]
          (var ok true)
          (each [term (string.gmatch query "%S+") &until (not ok)]
            (when (not (string.find text term 1 true)) (set ok false)))
          (and ok 1)))))

(fn custom-filter [record query]
  "Stellt visible selbst auf: Treffer in ihrer Folge (mit :rank nach Bewertung), Kopfzeilen nur über Gruppen mit
  Treffern; ohne Suchtext alles."
  (let [m record.model
        visible m.visible
        lower (string.lower (or query ""))
        scores {}
        matched []]
    (for [i (length visible) 1 -1] (tset visible i nil))
    (each [index item (ipairs record.items)]
      (when (not item.header)
        (let [score (if (= lower "") 0 (item-score record index lower))]
          (when score
            (tset scores index score)
            (table.insert matched index)))))
    (if (and record.rank (not= lower ""))
        ;; Wie Godots Schnellöffnen und VS Code Strg+P: Name ohne Endung gleich der Eingabe zuerst,
        ;; dann nach Bewertung (Anfang vor Mitte), bei Gleichstand der kürzere Name, dann die Folge der Einträge.
        (let [wanted (or (lower:match "^%s*(.-)%s*$") lower)
              exact (fn [index] (let [label (. record.lower-labels index)]
                                  (or (= label wanted) (= (label:match "^(.+)%.[^.]*$") wanted))))]
          (each [_ index (ipairs matched)]
            (when (exact index) (tset scores index (+ (. scores index) 100000))))
          (table.sort matched (fn [a b]
                                (if (not= (. scores a) (. scores b)) (> (. scores a) (. scores b))
                                    (let [la (length (. record.lower-labels a))
                                          lb (length (. record.lower-labels b))]
                                      (if (not= la lb) (< la lb) (< a b))))))
          (each [_ index (ipairs matched)] (table.insert visible index)))
        (let [groups {}]
          (each [_ index (ipairs matched)]
            (let [head (. record.header-of index)] (when head (tset groups head true))))
          (each [index item (ipairs record.items)]
            (when (if item.header (. groups index) (. scores index))
              (table.insert visible index)))))
    (set m.query lower)
    (set m.first 0)
    (length matched)))

(fn visible? [m index]
  (var found false)
  (each [_ value (ipairs m.visible) &until found] (when (= value index) (set found true)))
  found)

(fn slot-of [m index]
  "Platz der Zeile unter den sichtbaren Treffern (ab 1; 0, wenn verborgen)."
  (var found 0)
  (each [position value (ipairs m.visible) &until (> found 0)]
    (when (= value index) (set found position)))
  found)

(fn result-height [record]
  "Höhe aller sichtbaren Treffer in Zeilen."
  (* (model.row-height) (length record.model.visible)))

(fn description-height [record]
  "Höhe der Beschreibungszeile samt Abstand darüber (0 ohne :describe)."
  (if record.description (+ (model.row-height) (sizes.get :gap-small)) 0))

(local ABBREVIATIONS {:bzw true :ca true :max true :min true :vgl true :usw true :inkl true :etc true :nr true
                       :evtl true :ggf true :sog true :bspw true :zb true :eg true :ie true :vs true})

(fn upper-start? [text at]
  "Ob bei at ein Großbuchstabe beginnt (ASCII oder Ä, Ö, Ü als UTF-8)."
  (let [two (text:sub at (+ at 1))]
    (or (not= nil (text:find "^%u" at)) (= two "\195\132") (= two "\195\150") (= two "\195\156"))))

(fn sentence-end? [text at]
  "Ob das Satzzeichen bei at einen Satz schließt: Leerzeichen und Großbuchstabe danach, davor ein Wort aus mindestens
  zwei Buchstaben, das keine bekannte Abkürzung ist („z. B.“, „max. 3“, „bzw.“ schließen keinen Satz)."
  (and (= (text:sub (+ at 1) (+ at 1)) " ")
       (upper-start? text (+ at 2))
       (let [word (or (: (text:sub 1 (- at 1)) :match "([^%s%p]+)$") "")]
         (and (> (length word) 1) (not (. ABBREVIATIONS (word:lower)))))))

(fn first-sentence [text]
  "Der erste Satz einer Beschreibung (sentence-end?), sonst die ganze erste Zeile: die Kurzbeschreibung wie Godots
  „brief description“ einer Klasse. Im Zweifel bleibt der Text länger; die Zeile kürzt ihn mit „…“."
  (let [line (or (: (or text "") :match "^([^\n]*)") "")]
    (var found nil)
    (var at (line:find "[%.!?]" 1))
    (while (and at (not found))
      (if (sentence-end? line at) (set found at) (set at (line:find "[%.!?]" (+ at 1)))))
    (if found (line:sub 1 found) line)))

(fn elided [text width font size]
  "Kürzt text am Ende mit „…“, bis er in width passt (Maß wie das native Layout, engine.text-width)."
  (if (<= (engine.text-width text size font) width)
      text
      (do
        (var low 0)
        (var high (length text))
        (while (< low high)
          (let [middle (math.floor (/ (+ low high 1) 2))
                prefix (text:sub 1 middle)]
            (if (<= (engine.text-width (.. prefix "…") size font) width)
                (set low middle)
                (set high (- middle 1)))))
        ;; Nicht mitten in einem UTF-8-Zeichen schneiden: Folgebytes am Ende zurücknehmen.
        (while (and (> low 0) (let [byte (text:byte (+ low 1))] (and byte (>= byte 0x80) (< byte 0xC0))))
          (set low (- low 1)))
        (.. (text:sub 1 low) "…"))))

(fn show-description [record inner-x inner-w]
  "Setzt Lage und Text der Beschreibungszeile: der erste Satz der Beschreibung des markierten Eintrags (:description),
  gekürzt auf die Breite; ohne Markierung oder Beschreibung leer. Nur bei geänderter Markierung oder Breite."
  (when record.description
    (let [(x y w h) (engine.element-rect record.entry.panel)
          top (- (+ y h) (panel.padding) (model.row-height))]
      (engine.set-element-rect record.description inner-x top inner-w (model.row-height))
      (when (or (not= record.described record.active) (not= record.described-width inner-w))
        (set record.described record.active)
        (set record.described-width inner-w)
        (let [item (and (> record.active 0) (. record.items record.active))
              text (first-sentence (and item item.description))
              pad (* 2 (sizes.get :padding))]
          (set record.description-text text)
          (engine.set-element-text record.description
                                   (elided text (math.max 1 (- inner-w pad)) record.font (sizes.get :font-body))))))))

(fn metrics [record]
  "Lage des Feldes und des Zeilenfensters im Panel: x, breite, feld-y, listen-y, listen-höhe. Die Kopfzeile der
  beweglichen Palette schiebt beides nach unten."
  (let [(x y w h) (engine.element-rect record.entry.panel)
        top (+ y (panel.padding) (or record.header-height 0))
        field-y top
        list-y (+ top (field-height) (sizes.get :gap))]
    (values (+ x (panel.padding)) (math.max 1 (- w (* 2 (panel.padding))))
            field-y list-y
            (math.max 1 (- (+ y h) (panel.padding) list-y (description-height record))))))

(fn refresh-placeholder [record]
  "Der Platzhalter steht nur über einem leeren Feld."
  (when record.placeholder
    (let [empty (= (or (engine.element-text record.field) "") "")
          hidden (not empty)]
      (when (not= record.placeholder-hidden hidden)
        (set record.placeholder-hidden hidden)
        (engine.set-element-hidden record.placeholder hidden)))))

(fn layout [record]
  "Setzt Suchfeld und sichtbare Zeilen in das Panel; nur bei geänderter Lage, Filter oder Bildlauf."
  (let [(x y w h) (engine.element-rect record.entry.panel)
        shown (length record.model.visible)]
    (when (or (not= record.laid-x x) (not= record.laid-y y) (not= record.laid-w w)
              (not= record.laid-h h) (not= record.laid-offset record.offset)
              (not= record.laid-shown shown))
      (set record.laid-x x)
      (set record.laid-y y)
      (set record.laid-w w)
      (set record.laid-h h)
      (set record.laid-offset record.offset)
      (set record.laid-shown shown)
      (let [(inner-x inner-w field-y list-y list-height) (metrics record)]
        (when record.header
          (engine.set-element-rect record.header x y w (or record.header-height 0))
          ;; Der Titel sitzt um den Innenabstand unter der Oberkante.
          (engine.set-element-rect record.title (+ x (panel.padding)) (+ y (panel.padding))
                                   (math.max 1 (- w (* 2 (panel.padding))))
                                   (math.max 1 (- (or record.header-height 0) (panel.padding)))))
        (when record.field-box
          (engine.set-element-rect record.field-box inner-x field-y inner-w (field-height)))
        ;; Gestaltungssystem (Raster): Mit Feldkasten (`:field-box`, die Palette des Editors) beginnen Text und Platzhalter
        ;; um den Feld-Einzug im Kasten und stehen senkrecht mittig (ein `:padding` am Text wirkt hier nicht). Ohne
        ;; Kasten gilt das Rechteck des Feldes (Spiele).
        (if record.field-box
            (let [inset (sizes.get :field-inset)
                  (tx ty tw th) (typo.line-rect (+ inner-x inset) field-y (math.max 1 (- inner-w (* 2 inset)))
                                                (field-height) (sizes.get :font-body))]
              (engine.set-element-rect record.field tx ty tw th)
              (when record.placeholder (engine.set-element-rect record.placeholder tx ty tw th)))
            (do
              (engine.set-element-rect record.field inner-x field-y inner-w (field-height))
              (when record.placeholder
                (engine.set-element-rect record.placeholder inner-x field-y inner-w (field-height)))))
        (when record.empty
          (engine.set-element-rect record.empty inner-x list-y inner-w (model.row-height)))
        (show-description record inner-x inner-w)
        ;; Nr. 66: Mit Bildlaufleiste werden die Zeilen um ihre Spur schmaler; die Leiste steht rechts am Zeilenfenster.
        (when record.list
          (engine.set-element-rect record.list inner-x list-y (math.max 1 (- inner-w record.bar-width)) list-height)
          (rect-source.forget-element record.list))
        (each [_ row (ipairs record.rows)]
          (let [slot (slot-of record.model row.index)
                row-top (+ list-y (- (* (- slot 1) (model.row-height)) record.offset))
                row-height (model.height-of row.item)
                shown (and (> slot 0)
                           (>= row-top (- list-y 0.01))
                           (<= (+ row-top row-height) (+ list-y list-height 0.01)))]
            (engine.set-element-rect row.box inner-x row-top (- inner-w (or record.bar-width 0)) row-height)
            (engine.set-element-hidden row.box (not shown))))
        (let [row (. record.rows record.active)
              slot (and row (slot-of record.model record.active))
              row-top (and row (> slot 0) (+ list-y (- (* (- slot 1) (model.row-height)) record.offset)))
              row-height (and row (model.height-of row.item))
              shown (and row row-top (>= row-top (- list-y 0.01))
                         (<= (+ row-top row-height) (+ list-y list-height 0.01)))]
          (when record.highlight
            (if shown
                (do (engine.set-element-rect record.highlight inner-x row-top (- inner-w (or record.bar-width 0))
                                             row-height)
                    (engine.set-element-hidden record.highlight false))
                (engine.set-element-hidden record.highlight true)))
          ;; Mit Band unter den Zeilen: Die gewählte Zeile trägt den SELECTED-Text ihrer Rolle (Text auf dem
          ;; Auswahlband bleibt voll lesbar).
          (when (and record.band-under (not= record.marked-active record.active))
            (let [mark (fn [index on]
                         (let [row (. record.rows index)]
                           (when row
                             (each [_ part (ipairs [row.label row.short row.arrow row.mark])]
                               (when (and part (engine.element? part))
                                 (engine.set-element-selected part on))))))]
              (when record.marked-active (mark record.marked-active false))
              (when (> record.active 0) (mark record.active true))
              (set record.marked-active record.active)))))))
  record)

(fn reveal [record index]
  (let [slot (slot-of record.model index)]
    (when (> slot 0)
      (let [(_ _ _ _ list-height) (metrics record)
            top (* (- slot 1) (model.row-height))
            height (model.height-of (. record.rows index :item))]
        (set record.offset (model.clamp-offset
                            (model.reveal record.offset top (+ top height) list-height)
                            (result-height record) list-height))
        (set record.laid-x nil)
        (layout record)))))

(fn build-record [plan entry options]
  "Eintrag des Suchmenüs: Zeilen, Modell, Auswahl und Bildlauf."
  (let [prefix plan.prefix
        ids entry.ids
        registered (panel.register plan ids entry.panel {})]
    {:root entry.root :entry entry :prefix prefix :items plan.items :rows registered.rows
     :plan plan :width plan.width :area options.area :on-action options.on-action
     :highlight (. ids (panel.id prefix :highlight))
     :header (. ids (panel.id prefix :header)) :title (. ids (panel.id prefix :title))
     :header-height (if options.movable (header-height) 0)
     :field (. ids (panel.id prefix :field)) :field-box (. ids (panel.id prefix :field-box))
     :model plan.model :active 0 :preferred options.selected
     :band-under (band-under? options) :marked-active nil
     :placeholder (. ids (panel.id prefix :placeholder)) :placeholder-hidden false
     :query nil :offset 0 :laid-x nil :laid-offset nil :laid-shown nil
     :by-element registered.by-element :closed false
     :empty (. ids (panel.id prefix :empty)) :empty-text options.empty-text
     :description (. ids (panel.id prefix :description)) :font options.font :described nil
     :list (. ids (panel.id prefix :list)) :bar-width 0}))

(fn prepare-custom [record options]
  "Merkt für die eigene Suche (Gruppen, unscharf) die kleingeschriebenen Texte und die Kopfzeile je Eintrag."
  (let [has-header (do (var found false)
                       (each [_ item (ipairs record.items) &until found] (when item.header (set found true)))
                       found)]
    (when (or has-header (= options.match :fuzzy))
      (set record.custom true)
      (set record.fuzzy (= options.match :fuzzy))
      (set record.rank (= options.rank true))
      (set record.lower-labels {})
      (set record.lower-extras {})
      (set record.header-of {})
      (var head nil)
      (each [index item (ipairs record.items)]
        (if item.header
            (set head index)
            (do (tset record.header-of index head)
                (tset record.lower-labels index (string.lower (or item.label "")))
                (let [extra (.. (or item.keywords "") " " (or item.detail ""))]
                  (when (not= extra " ") (tset record.lower-extras index (string.lower extra)))))))
      (custom-filter record ""))
    record))

(fn select-first [record]
  "Ersten sichtbaren, nicht gesperrten Treffer wählen; sonst keiner. Mit :selected (Nummer eines Eintrags, etwa das
  jetzige Ziel eines Verweisfelds) gilt bei leerem Suchtext dieser Eintrag, wenn er sichtbar und wählbar ist."
  (let [m record.model
        preferred (and record.preferred (= (or record.query "") "") record.preferred)]
    (var found 0)
    (when preferred
      (each [_ index (ipairs m.visible) &until (> found 0)]
        (let [node (. m.nodes index)]
          (when (and node node.enabled (= index preferred)) (set found index)))))
    (each [_ index (ipairs m.visible) &until (> found 0)]
      (let [node (. m.nodes index)]
        (when (and node node.enabled) (set found index))))
    (set m.selected (if (> found 0) found 1))
    (panel.select-row record record.active)
    (panel.select-row record found)
    (when (> found 0) (reveal record found))
    found))

(fn apply-filter [record]
  "Filter aus dem Suchfeld anwenden; blendet Zeilen aus und ordnet den Rest neu."
  (let [query (engine.element-text record.field)
        m record.model]
    (when (not= query record.query)
      (set record.query query)
      (let [count (if record.custom (custom-filter record query) (do (tree.tree-filter m query) (length m.visible)))]
        (when record.empty
          (engine.set-element-hidden record.empty (> count 0))
          (when (= count 0)
            (let [(text) (string.gsub record.empty-text "{query}" (fn [] (or query "")))]
              (engine.set-element-text record.empty text)))))
      (set record.offset 0)
      (set record.laid-x nil)
      (select-first record)
      (layout record))))

(fn move [record action]
  "Auswahl verschieben (flacher Baum), gesperrte Treffer überspringen."
  (let [m record.model
        count (length m.visible)]
    (when (> count 0)
      (var remaining count)
      (var found false)
      (while (and (> remaining 0) (not found))
        (tree.tree-move m action 1)
        (let [node (. m.nodes m.selected)]
          (set found (and node node.enabled))
          (set remaining (- remaining 1))))
      ;; Kein wählbarer Treffer in dieser Richtung (etwa Pfeil oben über einer Kopfzeile): die Wahl bleibt stehen.
      (when (and (not found) (> record.active 0))
        (set m.selected record.active)
        (set found true))
      (let [index (if found m.selected 0)]
        (panel.select-row record record.active)
        (panel.select-row record index)
        (when (> index 0) (reveal record index))
        index))))

(fn close [record callbacks]
  (when (not record.closed)
    (set record.closed true)
    ;; Nr. 66: Die Leiste sofort abmelden; sonst hielte eine wiedervergebene Kennung ihres Ziels sie am Leben.
    (when record.bar
      (scrollbar.detach record.bar)
      (set record.bar nil))
    (tset (. (store) :entries) record.root nil)
    (popups.close record.entry callbacks)
    (popups.remove record.entry)))

(fn activate [record callbacks]
  (let [index record.model.selected
        node (. record.model.nodes index)]
    (when (and node node.enabled (visible? record.model index))
      (let [callback (and record.on-action callbacks (. callbacks record.on-action))]
        (when callback (callback node.id node)))
      (close record callbacks))))

(fn row-of [record element]
  "Zeile zu einem Element (über die Elternkette) oder 0."
  (var current element)
  (var found 0)
  (for [_ 1 (engine.element-count) &until (or (> found 0) (not current))]
    (let [value (. record.by-element current)]
      (if value (set found value) (set current (engine.element-parent current)))))
  found)

(fn handle-key [record key callbacks]
  (if (= key KEY-ESCAPE)
      (close record callbacks)
      (or (= key KEY-UP) (= key KEY-DOWN))
      (let [action (if (= key KEY-UP) :up :down)]
        (move record action))
      (= key KEY-HOME)
      (move record :home)
      (= key KEY-END)
      (move record :end)
      (= key KEY-PAGE-UP)
      (move record :page-up)
      (= key KEY-PAGE-DOWN)
      (move record :page-down)
      (= key KEY-RETURN)
      (activate record callbacks)
      nil))

(fn handle-click [record target callbacks]
  (let [index (row-of record target)]
    (when (> index 0)
      (let [row (. record.rows index)]
        (when (and (model.selectable? row.item) (visible? record.model index))
          (set record.model.selected index)
          (panel.select-row record record.active)
          (panel.select-row record index)
          (activate record callbacks))))))

(fn follow-hover [record]
  "Mit :describe folgt die Markierung (und damit die Beschreibungszeile) der Zeile unter dem Zeiger, wie in den Menüs
  von Godot; nur wenn der Zeiger auf ein anderes Element wechselt, sodass Pfeiltasten danach weiter gelten."
  (when record.description
    (let [hovered (engine.hovered-element)]
      (when (not= hovered record.hovered)
        (set record.hovered hovered)
        (let [index (if hovered (row-of record hovered) 0)
              row (. record.rows index)]
          (when (and (> index 0) row (model.selectable? row.item) (visible? record.model index)
                     (not= index record.active))
            (set record.model.selected index)
            (panel.select-row record record.active)
            (panel.select-row record index)
            (layout record)))))))

(fn handle-wheel [record wy]
  (let [(_ _ _ _ list-height) (metrics record)]
    (set record.offset (model.clamp-offset (+ record.offset (* -3 (model.row-height) (or wy 0)))
                                           (result-height record) list-height))
    (set record.laid-x nil)
    (layout record)))

(fn watch-search [root-entry callbacks]
  "Wächter des Suchmenüs: Lage und Schließen (popups.check), Filter, Tasten, Klick und Rad."
  (let [record (. (. (store) :entries) root-entry.root)]
    (when record
      (popups.check root-entry callbacks)
      (if (not record.entry.open)
          (do (popups.remove record.entry) (close record callbacks))
          (do
            (layout record)
            (refresh-placeholder record)
            (apply-filter record)
            (follow-hover record)
            (for [index 1 (engine.ui-event-count) &until record.closed]
              (let [(kind target _related button _x _y _dx _dy _wx wy key _mods) (engine.ui-event index)]
                (if (= kind :key)
                    (handle-key record key callbacks)
                    (= kind :click)
                    (when (= button 1) (handle-click record target callbacks))
                    (= kind :wheel)
                    (handle-wheel record wy)
                    nil))))))))

(fn open [options]
  "Öffnet ein Suchmenü. options: :anchor oder :rect, :area, :items, :font, :size, :on-action, :visible-rows, :place;
  :placeholder ist der gedämpfte Text im leeren Suchfeld (ohne Angabe entsteht kein Platzhalter);
  dazu :movable (Kopfzeile als Griff), :title, :position [x y] und :on-move (Rückrufname); :symbols true zeigt
  das :symbol der Einträge vor ihrem Text. Einträge mit
  :header true sind Kopfzeilen einer Gruppe (gedämpft, nie wählbar, nur über Gruppen mit Treffern); :match :fuzzy
  sucht verstreut (alle Zeichen in Folge) und bewertet, :rank true ordnet die Treffer danach; :detail eines Eintrags
  steht gedämpft hinter der Beschriftung und wird mit durchsucht; :empty-text (mit {query}) füllt die leere Liste;
  :min-width und :max-rows setzen Breite und Zeilenzahl; :query steht beim Öffnen schon im Feld (Tippen im
  Hinzufügen-Menü öffnet die Suche mit dem ersten Zeichen). :describe true legt unter die
  Liste eine gedämpfte Zeile mit dem ersten Satz der :description des markierten Eintrags (gekürzt mit „…“, leer ohne
  Beschreibung); die Markierung folgt dann auch dem Zeiger. :selected (Nummer eines Eintrags)
  ist bei leerem Suchtext vorgewählt (sonst der erste). :fill-height true nimmt so viele
  Zeilen, wie neben dem Anker bis zum Rand passen (statt :max-rows), :scrollbar true zeigt rechts eine Bildlaufleiste
  (Ziehen, Klick in die Bahn)."
  (let [opts (or options {})
        prefix (.. "suche-" (tostring (next-counter)))
        area (or opts.area [1280 720])
        font (or opts.font 0)
        items (model.normalize (or opts.items []))
        width (panel-width items font area opts.min-width)
        movable (= opts.movable true)
        fixed (+ (* 2 (panel.padding)) (field-height) (sizes.get :gap)
                 (if movable (+ (header-height) (sizes.get :gap)) 0)
                 ;; Beschreibungszeile unter der Liste.
                 (if opts.describe (+ (model.row-height) (sizes.get :gap-small)) 0))
        rows (row-count items (if opts.fill-height {:max-rows (fill-rows opts fixed) :visible-rows opts.visible-rows}
                                  opts))
        scroll-height (* (model.row-height) rows)
        height (+ fixed scroll-height)
        content (content-description prefix items font opts)
        popup-options {:anchor opts.anchor :rect opts.rect :area area :size [width height]
                       :content content :name prefix :panel-style :menu :panel-layout :free
                       :panel-takes-arrows true :outside :any :escape false :watch :search-menu
                       ;; Schleier unter der Palette (nur mit :backdrop-dim).
                       :backdrop-dim opts.backdrop-dim
                       :place opts.place
                       ;; Bewegliche Befehlspalette: Kopfzeile als Griff, Ort aus den Einstellungen.
                       :movable movable
                       :drag-handle (and movable (panel.id prefix :header))
                       :position opts.position :on-move opts.on-move}
        _ (when (units-option) (tset popup-options :units (units-option)))
        entry (popups.open popup-options)
        plan {:prefix prefix :items items :width width :height height
              :offsets (model.row-offsets items)
              :content-height (model.content-height items) :model (model-of items)}
        record (prepare-custom (build-record plan entry {:area area :on-action opts.on-action :movable movable
                                                          :empty-text opts.empty-text :font font
                                                          :selected opts.selected})
                               opts)
        first (select-first record)]
    (tset (. (store) :entries) entry.root record)
    (engine.set-element-pointer entry.panel {:hit true :wheel true})
    ;; Nr. 66: Bildlaufleiste am Zeilenfenster (nur mit :scrollbar; sichtbar, wenn mehr Zeilen da sind als passen).
    ;; Das Rad nimmt weiter handle-wheel, Ziehen am Griff und Klick in die Bahn setzen den Versatz der Zeilen.
    (when record.list
      (set record.bar-width (sizes.get :scrollbar-width))
      (set record.laid-x nil)
      (set record.bar (scrollbar.attach {:target record.list :parent entry.panel :wheel false :always true
                                         :maximum (fn [_]
                                                    (let [(_ _ _ _ list-height) (metrics record)]
                                                      (math.max 0 (- (result-height record) list-height))))
                                         :offset (fn [_] record.offset)
                                         :set-offset (fn [_ value]
                                                       ;; Auf ganze Zeilen gerastet (layout zeigt nur ganze).
                                                       (let [(_ _ _ _ list-height) (metrics record)
                                                             row (model.row-height)]
                                                         (set record.offset
                                                              (model.clamp-offset (* row (math.floor (+ 0.5 (/ value row))))
                                                                                  (result-height record) list-height)))
                                                       (set record.laid-x nil)
                                                       (layout record)
                                                       ;; Der Fokus bleibt im Suchfeld (Tippen, Pfeile,
                                                       ;; Escape), auch nach Zug oder Klick an der Leiste.
                                                       (engine.focus-element record.field))})))
    (when (and opts.query (> (length opts.query) 0))
      (engine.set-element-text record.field opts.query))
    (engine.focus-element record.field)
    (layout record)
    (refresh-placeholder record)
    (when (> first 0) (reveal record first))
    record))

(fn watch-search-after [root-entry callbacks]
  "Der Platzhalter folgt dem Feldtext im selben Schritt. Der Wächter läuft vor dispatch, ui_text.step setzt
  Getipptes erst dort ein; deshalb dieser Nachläufer nach der Weiterleitung der Wurzel."
  (let [record (. (. (store) :entries) root-entry.root)]
    (when (and record (not record.closed))
      (refresh-placeholder record))))

(widgets.set-watch :search-menu watch-search)
(widgets.set-watch-after :search-menu watch-search-after)

{:open open :close close :store store :first-sentence first-sentence :fuzzy-score fuzzy-score}
