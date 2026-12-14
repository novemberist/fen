;; Kachelraster: ein Raster aus Kacheln mit Kleinbild und Namen, gruppiert nach Ordnern, mit Suche, Doppelklick und
;; Ziehen. Das Raster kennt seine Inhalte nicht: Eine **Art** liefert sie über sechs Funktionen (entries, key, title,
;; thumbnail, open, dragged). So kommt eine weitere Art (Netzvorlagen, Klänge) ohne Änderung am Raster dazu; es nimmt
;; etwa der Projektbrowser des Editors (editor_project_ui).
;;
;;   (local tiles (require :ui_widgets_data_tiles))
;;   (tiles.add-root :main root routes)              ; Wächter :basic und :scrollbar
;;   (local raster (tiles.create {:parent root :rect [20 20 600 400] :kind art
;;                                :on-select "gewaehlt" :on-open "geoeffnet"}))
;;   (tiles.refresh raster)                            ; Inhalt neu lesen (nur bei Änderung, nicht je Schritt)
;;   (tiles.set-rect raster [20 20 600 400])
;;   (tiles.dragged-payload)                           ; was kind.dragged beim Beginn eines Zugs lieferte, sonst nil
;;   (tiles.finished-drag)                             ; das zuletzt beendete Ziehen {:payload :cancelled :step :x :y}
;;
;; Die Art ist eine Tabelle:
;;   :entries   (fn [] liste)                    Einträge (Tabellen) in beliebiger Folge
;;   :key       (fn [eintrag] text)              Schlüssel für den Zwischenspeicher und die Auswahl
;;   :title     (fn [eintrag] text)              Name unter dem Kleinbild
;;   :thumbnail (fn [eintrag] pfad|nil)          Bilddatei des Kleinbilds (nil: leerer Platz)
;;   :selected? (fn [eintrag] wahr|falsch)          Auswahl der Art bei Mehrfachauswahl (freiwillig)
;;   :region    (fn [eintrag] [x y breite höhe]|nil)   Bildausschnitt in Texeln (freiwillig)
;;   :open      (fn [eintrag])                   Doppelklick
;;   :dragged   (fn [eintrag] beliebig)          Beginn eines Zugs; der Wert steht bis zum Loslassen bereit
;;   :group     (fn [eintrag] text)              Ordner als Gruppe (freiwillig; sonst eintrag.group)
;;   :hint      (fn [eintrag] text|nil)          Hinweis beim Überfahren (freiwillig; etwa der Titel eines
;;                                               Materials neben dem Dateinamen)
;;
;; Sichtbar sind nur die Kacheln im Bild (Zeilenpool wie in den Datenansichten): Ein Raster mit tausend Einträgen kostet
;; so viele Elemente wie sichtbar sind. Keine Tabelle und keine Closure je Schritt; der Inhalt wird nur bei refresh,
;; einer neuen Fläche oder einem Bildlauf neu verteilt.
;;
;; Kompakt: Mit :compact true zeigt eine Zelle statt Kleinbild und Namen darunter nur Symbol und Namen nebeneinander
;; (eine Zeile, Höhe :cell-height); :cell-width :auto rechnet die Spaltenbreite aus dem längsten Namen zwischen
;; :min-cell-width und :max-cell-width. :headers false lässt die Gruppenköpfe fort, :search false das eigene Suchfeld
;; (die Suche führt dann der Aufrufer). :symbol liefert das Symbol je Eintrag, :on-context meldet die rechte Taste. Ohne
;; diese Angaben ändert sich kein bestehendes Bild.
;;
;; Dichte und Liste: :row-gap (Vorgabe :gap) ist der senkrechte Abstand zwischen zwei Zeilen; 0 legt kompakte Zeilen
;; aneinander wie im Baum daneben (20 dp statt 24 dp Teilung). :cell-width :fill zeigt eine Spalte über die ganze Breite
;; (Listenansicht wie Godot „Als Liste“), `set-cell-width` schaltet zur Laufzeit zwischen :auto und :fill um.
;;
;; Liste mit Spalten: Mit :details [{:id :label :width :align}] zeigt die Liste (:compact und :cell-width :fill) rechts
;; neben dem Namen weitere Spalten (Art, Größe, Geändert wie der Explorer und die Detailansicht des Content Browsers von
;; Unreal); die Art liefert den Text mit :detail (fn [eintrag id] text). Darüber steht eine Kopfzeile (Rolle
;; :table-header); ein Klick auf einen Spaltenkopf sortiert nach ihr, ein zweiter kehrt die Folge um (Pfeil im Kopf).
;; :sort-value (fn [eintrag id] wert) liefert den Vergleichswert, :rank (fn [eintrag] zahl) hält eine Folge davor
;; (Ordner vor Dateien); :on-sort (id absteigend) meldet die Wahl. Passen nicht alle Spalten in die Breite, entfallen
;; sie nach :priority (kleiner ist wichtiger; Vorgabe die Folge in :details): Die wichtigsten bleiben in ihrer Folge
;; stehen, der Name behält mindestens acht Schriftgrößen.
;;
;; Große Symbole: Mit :symbol-tiles true zeigt der Modus mit Kleinbild bei Einträgen ohne Kleinbild das Symbol der Art
;; groß (:symbol-size, Vorgabe 32 dp) mittig im Bildplatz, wie die Kacheln im FileSystem von Godot. Ein Kleinbild steht
;; dann quadratisch und mittig im Bildplatz (ohne :symbol-tiles füllt es ihn).
;;
;; Kleinbild in der Liste: Mit :row-thumbnails true zeigt eine kompakte Zeile das Kleinbild eines Eintrags
;; (kind.thumbnail oder `set-thumbnail`) im Symbolplatz, verkleinert auf die Symbolgröße (dieselbe Datei, kein zweites
;; Bild), wie die kleine Vorschau in Godots Listenansicht; ohne Bild das Symbol. Ohne die Angabe bleibt jede Zeile beim
;; Symbol.
;;
;; Ziehbild: Mit :drag-image true steht während eines Zugs, dessen Nutzlast einen :path trägt, Symbol und Dateiname am
;; Zeiger: eigene Wurzel auf Ebene 7, ohne Treffer. Ohne die Angabe nichts.
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local scrollbar (require :ui_widgets_scrollbar))
(local metrics (require :ui_metrics))
(local pointer-units (require :ui_pointer_units))
(local {: t} (require :lang))
;; Weiter unten gesetzt (Leerzustand; apply-visible steht davor).
(var show-empty nil)
(var place-empty nil)

;; Maße: Kachel 76 breit, Kleinbild 64 hoch, Name darunter; Abstände aus dem Thema.
(local TILE-W 76)
(local TILE-H 92)
(local THUMB-H 64)
;; Ziehbild: größte Breite des Namens; ein längerer ist gekürzt.
(local DRAG-LABEL-W 240)

(fn symbol-pixels [size]
  "Rastergröße eines Symbols von size dp: mal Skalierung, wenn die Oberfläche in dp rechnet (Symbole zeichnet die Engine
  1:1 in ihrer Rastergröße, ohne Strecken)."
  (math.floor (+ 0.5 (* size (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)))))

(fn pad [] (metrics.get :padding))
(fn gap [] (metrics.get :gap))
(fn row-gap [view] (or view.row-gap (gap)))
(fn header-height [] (metrics.get :table-header-height))

(fn store []
  (when (not engine.state.ui-widgets-tiles)
    (set engine.state.ui-widgets-tiles {:views [] :step -1 :counter 0 :drag nil}))
  engine.state.ui-widgets-tiles)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "tiles-" state.counter)))

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn title-of [view entry]
  (let [title (and view.kind.title (view.kind.title entry))]
    (tostring (or title ""))))

(fn group-of [view entry]
  (let [group (if view.kind.group (view.kind.group entry) entry.group)]
    (tostring (or group ""))))

(fn key-of [view entry]
  (tostring (or (and view.kind.key (view.kind.key entry)) "")))

(fn thumbnail-of [view entry]
  "Das Kleinbild eines Eintrags: ein mit `set-thumbnail` gesetztes vor dem der Art (bis zum nächsten refresh)."
  (let [set-image (and view.thumbnails (next view.thumbnails) (. view.thumbnails (key-of view entry)))]
    (or set-image (and view.kind.thumbnail (view.kind.thumbnail entry)))))

;; --- Inhalt: filtern, ordnen, Bänder ---

(fn matches? [view entry]
  "Die Suche verlangt jeden Begriff in Name oder Gruppe (Groß- und Kleinschreibung gleich)."
  (if (= view.query "")
      true
      (let [text (string.lower (.. (title-of view entry) " " (group-of view entry)))]
        (accumulate [all true term (view.query:gmatch "%S+") &until (not all)]
          (not= nil (string.find text term 1 true))))))

(fn details? [view]
  "Ob die Liste ihre Spalten zeigt (nur kompakt, als eine Spalte über die ganze Breite und mit :details)."
  (and view.details view.compact (= view.cell-width :fill) true))

(fn sort-entries [view entries]
  "Ordner als Gruppen in Namensfolge, darin die Kacheln nach Name (byteweise, damit die Folge des Dateisystems
  nichts entscheidet); die Gruppe „“ steht zuletzt. In der Liste mit Spalten zählt danach :rank (Ordner vor Dateien)
  und die gewählte Spalte (:sort-key, :sort-descending); gleiche Werte folgen dem Namen."
  (let [rows (fcollect [index 1 (length entries)]
               (let [entry (. entries index)]
                 {:entry entry :group (group-of view entry) :title (title-of view entry)}))
        sorted? (and (details? view) true)
        ;; Die Folge davor (Ordner vor Dateien) gilt in jeder Ansicht, die sie nennt.
        rank view.kind.rank
        key (and sorted? view.sort-key)
        descending (and sorted? view.sort-descending)]
    (when (and sorted? view.kind.sort-value key (not= key :name))
      (each [_ row (ipairs rows)] (set row.value (view.kind.sort-value row.entry key))))
    (when rank (each [_ row (ipairs rows)] (set row.rank (or (rank row.entry) 0))))
    (table.sort rows (fn [left right]
                       (if (not= left.group right.group)
                           (if (= left.group "") false (if (= right.group "") true (< left.group right.group)))
                           (and rank (not= left.rank right.rank))
                           (< left.rank right.rank)
                           (and (not= left.value nil) (not= right.value nil) (not= left.value right.value))
                           (if descending (> left.value right.value) (< left.value right.value))
                           (not= left.title right.title)
                           (if (and descending (or (= key nil) (= key :name)))
                               (> left.title right.title)
                               (< left.title right.title))
                           false)))
    rows))

(fn plan-bands [view]
  "Zerlegt die sichtbaren Einträge in Bänder: je Gruppe eine Kopfzeile (nur mit :headers), darunter Zeilen mit bis
  zu `columns` Kacheln. Liefert die Bänder und die Gesamthöhe in Einheiten des Inhalts."
  (let [bands []
        rows (sort-entries view view.shown-entries)
        columns (math.max 1 view.columns)
        strip-height (+ view.tile-h (row-gap view))]
    (var current nil)
    (each [_ row (ipairs rows)]
      (when (and view.headers (or (not current) (not= row.group current.group)))
        (set current {:kind :header :group row.group :height (header-height) :entries []})
        (table.insert bands current))
      (let [last-band (. bands (length bands))]
        (if (and last-band (= last-band.kind :tiles) (< (length last-band.entries) columns))
            (table.insert last-band.entries row)
            (table.insert bands {:kind :tiles :group row.group :height strip-height :entries [row]}))))
    (var total 0)
    (each [_ strip (ipairs bands)] (set total (+ total strip.height)))
    (values bands total)))

;; --- Plätze: Kopf und Kacheln je Platz ---

(fn build-slot [view index]
  "Ein Platz kann eine Kopfzeile oder eine Kachelzeile zeigen; beide Fassungen entstehen einmal und werden nur ein-
  oder ausgeblendet. Kacheln: Kleinbild, Name, Auswahlfläche."
  (let [prefix (.. view.prefix ".p" index)
        ids view.ids
        slot {:index index :header nil :header-text nil :tiles []}]
    ;; Der Platz selbst nimmt keinen Treffer (er hat keine Trefferangabe); `:pointer {:ignore true}` darf hier nicht
    ;; stehen: „ignore“ macht den ganzen Teilbaum für den Zeiger unerreichbar (`ui_pointer.f90`), dann bekämen die
    ;; Kacheln kein HOVER.
    (ui.build-under [:free {:id (.. prefix ".platz") :hidden true}]
                     {:parent view.content :ids ids})
    (set slot.root (. ids (.. prefix ".platz")))
    (ui.build-under [:box {:id (.. prefix ".header") :style :table-header :hidden true :pointer {:ignore true}}]
                     {:parent slot.root :ids ids})
    (set slot.header (. ids (.. prefix ".header")))
    ;; Der Gruppenkopf (Ordner der Suchtreffer) steht in der Textschrift der
    ;; Kacheln und gedämpft (Rolle :dim), nicht in der eingebauten Pixelschrift der Rolle :table-header.
    (ui.build-under [:text {:id (.. prefix ".kopftitel") :text "" :style :dim :hidden true
                             :font view.font :size view.size :padding 0 :wrap false
                             :align-y :center :pointer {:ignore true}}]
                     {:parent slot.root :ids ids})
    (set slot.header-text (. ids (.. prefix ".kopftitel")))
    (table.insert view.slots slot)
    slot))

(fn add-tile [view slot]
  "Legt eine weitere Kachel im Platz an (breitere Fläche, mehr Spalten)."
  (let [prefix (.. view.prefix ".p" slot.index ".k" (+ 1 (length slot.tiles)))
        ids view.ids
        tile-prefix prefix
        tile {:root nil :image nil :image-shown nil :label nil :entry-index 0}]
    (if view.compact
        ;; Kompakt: eine Zeile aus Symbol und Namen, Zelle ohne Ruhefläche (Rolle `:grid-cell`, dieselben Zustände wie
        ;; die Listenzeile): Ein ruhender Eintrag liegt ohne eigenen Kasten auf der Fläche des Rasters, Überfahren und
        ;; Auswahl zeichnen wie im Baum und in den Listen.
        (do
          ;; Ohne eigenes Layout: Die Kinder sitzen auf ausdrücklichen Rechtecken (wie die Kachel mit Kleinbild);
          ;; eine Zeilenanordnung würde sie mit Breite 0 überstimmen.
          (ui.build-under [:box {:id (.. tile-prefix ".kachel") :style :grid-cell :hidden true
                                  :pointer {:hit true :drag true :cursor :pointer}}]
                           {:parent slot.root :ids ids})
          (set tile.root (. ids (.. tile-prefix ".kachel")))
          (ui.build-under [:box {:id (.. tile-prefix ".image") :style :symbol-on-fill
                                  :pointer {:ignore true}}]
                           {:parent tile.root :ids ids})
          (set tile.image (. ids (.. tile-prefix ".image")))
          ;; Wie in den Listenzeilen: der Kasten trägt kein eigenes Feld, nur das Symbol (das Tönen der Auswahl
          ;; hängt an der Reihenfolge der Zeichnung).
          (engine.set-element-style-property tile.image 0 0 0 0 0)
          (ui.build-under [:text {:id (.. tile-prefix ".name") :text "" :style :grid-cell :wrap false
                                   :font view.font :size view.size
                                   :align-x :start :align-y :center :padding 0 :pointer {:ignore true}}]
                           {:parent tile.root :ids ids})
          (set tile.label (. ids (.. tile-prefix ".name")))
          ;; Spalten der Liste: je Spalte ein Text in derselben Rolle wie der Name (Auswahl färbt mit).
          (set tile.details [])
          (each [index _ (ipairs (or view.details []))]
            (ui.build-under [:text {:id (.. tile-prefix ".column" index) :text "" :style :grid-cell :wrap false
                                     :font view.font :size view.size :hidden true
                                     :align-x :start :align-y :center :padding 0 :pointer {:ignore true}}]
                             {:parent tile.root :ids ids})
            (table.insert tile.details (. ids (.. tile-prefix ".column" index)))))
        (do
          ;; Die Kachel trägt die eigene Rolle `:tile`: normal wie `:panel`, überfahren,
          ;; gedrückt und gewählt aus dem Thema. Gewählt setzt sie `set-selected` (Zustand SELECTED); das Überfahren
          ;; kommt vom Zeiger.
          ;; Mit :symbol-tiles ohne Ruhefläche wie die Zellen der Liste (Rolle :grid-cell):
          ;; erst Überfahren und Auswahl zeichnen eine Fläche, wie die Kacheln im FileSystem von Godot.
          (ui.build-under [:box {:id (.. tile-prefix ".kachel") :style (if view.symbol-tiles :grid-cell :tile)
                                  :hidden true :padding 0 :pointer {:hit true :drag true :cursor :pointer}}]
                           {:parent slot.root :ids ids})
          (set tile.root (. ids (.. tile-prefix ".kachel")))
          (ui.build-under [:box {:id (.. tile-prefix ".image") :height THUMB-H :style :tile
                                  :pointer {:ignore true}}]
                           {:parent tile.root :ids ids})
          (set tile.image (. ids (.. tile-prefix ".image")))
          ;; Ein Kasten ohne Farbe ist durchsichtig; das Bild braucht Weiß als Tönung.
          (engine.set-element-style-property tile.image 0 1 1 1 1)
          ;; Die Beschriftung trägt dieselbe Rolle wie die Kachel (Schrift des Themas, Textfarbe der Auswahl).
          ;; Mit :symbol-tiles steht der Name in einer eigenen Zeile (freies Element in Zeilenhöhe), senkrecht mittig darin
          ;; (Typografie: einzeilige Beschriftungen mittig in ihrem Kasten).
          (when view.symbol-tiles
            (ui.build-under [:free {:id (.. tile-prefix ".namenzeile") :pointer {:ignore true}}]
                             {:parent tile.root :ids ids})
            (set tile.name-row (. ids (.. tile-prefix ".namenzeile"))))
          (ui.build-under [:text {:id (.. tile-prefix ".name") :text "" :style (if view.symbol-tiles :grid-cell :tile)
                                   :wrap false :align-x :center :align-y :center :pointer {:ignore true}
                                   ;; Die Zellrolle bringt keine Schrift mit (wie die kompakte Zeile: ausdrücklich).
                                   :font (when view.symbol-tiles view.font) :size (when view.symbol-tiles view.size)}]
                           {:parent (or tile.name-row tile.root) :ids ids})
          (set tile.label (. ids (.. tile-prefix ".name")))))
    (table.insert slot.tiles tile)
    tile))

(fn ensure-slots [view needed columns]
  (while (< (length view.slots) needed) (build-slot view (+ 1 (length view.slots))))
  (each [_ slot (ipairs view.slots)]
    (while (< (length slot.tiles) columns) (add-tile view slot))))

(fn tile-width [view]
  (let [available (math.max 1 (- view.content-w (* 2 (pad))))]
    (math.max 1 (math.min (or view.tile-w TILE-W) available))))

(fn columns-of [view]
  (let [available (math.max 1 (- view.content-w (* 2 (pad))))
        width (tile-width view)]
    (math.max 1 (math.floor (/ (+ available (gap)) (+ width (gap)))))))

(fn auto-cell-width [view]
  "Spaltenbreite kompakter Zellen aus dem längsten Namen (Textbreite der Themaschrift), begrenzt durch
  :min-cell-width und :max-cell-width. Läuft nur bei refresh und neuer Fläche, nicht je Schritt."
  (if (= view.cell-width :fill)
      (math.max 1 (- view.content-w (* 2 (pad))))
      (not= view.cell-width :auto)
      view.cell-width
      (do
        (var longest 0)
        (each [_ entry (ipairs view.shown-entries)]
          (set longest (math.max longest (engine.text-width (title-of view entry) view.size view.font))))
        (math.max view.min-cell-width
                  (math.min view.max-cell-width
                            (+ (pad) (metrics.get :icon-size) (gap) longest (pad)))))))

(fn elide-end [text width view]
  "Kürzt einen Namen am Ende mit „…“ auf width (Kacheln mit großem Symbol: lange Namen liefen sonst in die
  Nachbarkachel). Nur beim Verteilen, nicht je Schritt."
  (if (<= (engine.text-width text view.size view.font) width)
      text
      (do
        (var shown text)
        (while (and (> (length shown) 1) (> (engine.text-width (.. shown "…") view.size view.font) width))
          ;; Ein ganzes Zeichen: erst seine Folgebytes, dann sein erstes Byte.
          (while (and (> (length shown) 0) (let [byte (shown:byte -1)] (and (>= byte 128) (< byte 192))))
            (set shown (shown:sub 1 (- (length shown) 1))))
          (set shown (shown:sub 1 (- (length shown) 1))))
        (.. shown "…"))))

(fn selected? [view index]
  (if view.kind.selected? (not (not (view.kind.selected? (. view.shown-entries index)))) (= index view.selected)))

(fn apply-hint [view tile entry title shown]
  "Hinweis einer Kachel oder Zeile: der volle Name, wenn er gekürzt steht, dazu der Hinweis der
  Art (`kind.hint`). Gesetzt wird nur bei geändertem Text; ein leerer nimmt den Hinweis fort."
  (let [extra (and view.kind.hint (view.kind.hint entry))
        elided? (not= shown title)
        text (if (and extra elided?) (.. title " – " extra)
                 extra extra
                 elided? title
                 "")]
    (when (not= text (or tile.hint-text ""))
      (set tile.hint-text text)
      (basic.hint-element tile.root text))))

(fn set-row-visual [view tile entry icon]
  "Symbolplatz einer kompakten Zeile: mit :row-thumbnails das Kleinbild (verkleinert auf die Symbolgröße), sonst das
  Symbol der Art. Bild und Symbol nehmen einander fort wie in den Kacheln."
  (let [visual (engine.element-visual tile.image)
        image (and view.row-thumbnails (thumbnail-of view entry))]
    (when visual
      (if image
          (when (not= tile.image-shown image)
            (when (not tile.image-shown)
              (engine.set-element-style tile.image (or (engine.style-role :tile) 0))
              (engine.set-element-style-property tile.image 0 1 1 1 1)
              ;; Ohne Rand der Rolle (Eigenschaft 2): das Bild steht frei wie das Symbol.
              (engine.set-element-style-property tile.image 2 0 0 0 0)
              (engine.set-box-symbol visual nil))
            (set tile.image-shown image)
            (engine.set-box-image visual image))
          (do
            (when tile.image-shown
              (set tile.image-shown nil)
              (engine.set-element-style tile.image (or (engine.style-role :symbol-on-fill) 0))
              (engine.set-element-style-property tile.image 0 0 0 0 0)
              (engine.set-box-image visual nil))
            (when view.kind.symbol
              (engine.set-box-symbol visual (or (view.kind.symbol entry) "") (symbol-pixels icon))))))))

(fn set-tile [view tile x y entries column]
  (let [row (and entries column (. entries column))
        entry (and row row.entry)]
    (if (not entry)
        (do (engine.set-element-hidden tile.root true)
            (set tile.entry-index 0))
        (let [index (or (. view.index-of entry) 0)
              width (tile-width view)
              height (or view.tile-h TILE-H)]
          (set tile.entry-index index)
          (engine.set-element-hidden tile.root false)
          (engine.set-element-rect tile.root x y width height)
          (if view.compact
              (let [icon (metrics.get :icon-size)
                    inset (math.floor (/ (- height icon) 2))]
                (engine.set-element-rect tile.image (+ x (pad)) (+ y (math.max 0 inset)) icon icon)
                ;; Die Beschriftung sitzt auf der Zeilenbox der Schrift (Höhe = Schriftgröße), senkrecht mittig im
                ;; Platz; ein Kasten über die ganze Höhe ließe die Tinte am oberen Rand stehen (editor_typo).
                (let [line (math.max 1 view.size)
                      label-y (+ y (math.floor (/ (- height line) 2)))
                      shown (or view.shown-details [])
                      columns-w (accumulate [sum 0 _ column (ipairs shown)] (+ sum column.width))]
                  (set tile.label-width (math.max 1 (- width (* 2 (pad)) icon (gap) columns-w)))
                  (engine.set-element-rect tile.label (+ x (pad) icon (gap)) label-y tile.label-width line)
                  ;; Spalten rechts: feste Breiten aus :details, von rechts nach links gesetzt.
                  (var cx (- (+ x width) (pad) columns-w))
                  (each [col element (ipairs (or tile.details []))]
                    (let [column (. view.details col)
                          visible (and (details? view) column column.shown)]
                      (engine.set-element-hidden element (not visible))
                      (when visible
                        (let [text (tostring (or (and view.kind.detail (view.kind.detail entry column.id)) ""))
                              tw (engine.text-width text view.size view.font)
                              inner (- column.width (gap))
                              tx (if (= column.align :right) (+ cx (math.max 0 (- inner tw))) (+ cx (gap)))]
                          (engine.set-element-text element text)
                          (engine.set-element-rect element tx label-y (math.max 1 (math.min inner tw)) line)
                          (engine.set-element-selected element (selected? view index))
                          (set cx (+ cx column.width)))))))
                ;; Das Symbol (oder mit :row-thumbnails das Kleinbild) hängt an der Zeichnung des Kastens.
                (set-row-visual view tile entry icon))
              (do
                (engine.set-element-rect tile.label x (+ y (pad) THUMB-H) width
                                         (math.max 1 (- height (pad) THUMB-H (gap))))
                (let [image (thumbnail-of view entry)
                      region (and image view.kind.region (view.kind.region entry))
                      previous-region tile.image-region
                      symbol (and view.symbol-tiles (not image) view.kind.symbol (view.kind.symbol entry))
                      shown (or image (and symbol (.. "symbol:" symbol)))]
                  (if symbol
                      ;; Ohne Kleinbild das Symbol der Art groß und mittig im Bildplatz (wie Godot); der Kasten trägt
                      ;; dann keine eigene Fläche, das Symbol nimmt die Tinte seiner Rolle.
                      (let [size view.symbol-size]
                        (engine.set-element-rect tile.image (+ x (math.floor (/ (- width size) 2)))
                                                 (+ y (pad) (math.floor (/ (- THUMB-H size) 2))) size size))
                      region
                      (let [factor (math.min (/ (math.max 1 (- width (* 2 (pad)))) (. region 3)) (/ THUMB-H (. region 4)))
                            iw (math.max 1 (math.floor (* factor (. region 3))))
                            ih (math.max 1 (math.floor (* factor (. region 4))))]
                        (engine.set-element-rect tile.image (+ x (math.floor (/ (- width iw) 2)))
                                                 (+ y (pad) (math.floor (/ (- THUMB-H ih) 2))) iw ih))
                      view.symbol-tiles
                      ;; Quadratisch und mittig (die Kugel eines Materials), nicht in die Breite gezogen.
                      (let [side (math.max 1 (math.min (- width (* 2 (pad))) THUMB-H))]
                        (engine.set-element-rect tile.image (+ x (math.floor (/ (- width side) 2)))
                                                 (+ y (pad) (math.floor (/ (- THUMB-H side) 2))) side side))
                      (engine.set-element-rect tile.image x (+ y (pad)) (- width (* 2 (pad))) THUMB-H))
                  (when (or (not= shown tile.image-shown) (not= region tile.image-region))
                    (set tile.image-region region)
                    (set tile.image-shown shown)
                    ;; Das Bild hängt an der Zeichnung des Elements (ein eigener Kasten), nicht an der Kennung.
                    (let [visual (engine.element-visual tile.image)]
                      (when visual
                        ;; Ein Platz des Vorrats zeigt nacheinander verschiedene Einträge: Symbol und Bild nehmen
                        ;; jeweils das andere fort (sonst bliebe ein Ordnersymbol über dem Kleinbild eines Materials
                        ;; oder ein altes Bild unter einem Symbol stehen).
                        (if symbol
                            (do (engine.set-element-style tile.image (or (engine.style-role :symbol-on-fill) 0))
                                (engine.set-element-style-property tile.image 0 0 0 0 0)
                                (engine.set-box-image visual nil)
                                (engine.set-box-symbol visual symbol (symbol-pixels view.symbol-size)))
                            (do (engine.set-element-style tile.image (or (engine.style-role :tile) 0))
                                (engine.set-element-style-property tile.image 0 1 1 1 1)
                                ;; Mit :symbol-tiles steht das Kleinbild ohne Rand der Rolle (Eigenschaft
                                ;; 2) frei im Bildplatz wie das Symbol (Godot zeigt die Kugel ohne Rahmen).
                                (when view.symbol-tiles (engine.set-element-style-property tile.image 2 0 0 0 0))
                                (when tile.symbol-shown? (engine.set-box-symbol visual nil))
                                (engine.set-box-image visual image)))
                        (set tile.symbol-shown? (not= nil symbol))
                        (when (or region previous-region)
                          (if region (engine.set-box-region visual (table.unpack region))
                              (engine.set-box-region visual nil)))))))))
          (if (and (not view.compact) view.symbol-tiles)
              ;; Der Name steht mittig unter dem Symbol: Ein Text im freien Elternteil beginnt am linken Rand seines
              ;; Rechtecks, deshalb wird das Rechteck auf die Textbreite gesetzt.
              (let [text (elide-end (title-of view entry) (- width (* 2 (pad))) view)
                    tw (math.ceil (engine.text-width text view.size view.font))
                    ly (+ y (pad) THUMB-H)
                    lh (math.max 1 (- height (pad) THUMB-H (gap)))]
                (engine.set-element-text tile.label text)
                (apply-hint view tile entry (title-of view entry) text)
                (when tile.name-row (engine.set-element-rect tile.name-row x ly width lh))
                (let [line (math.max 1 view.size)]
                  (engine.set-element-rect tile.label (+ x (math.floor (/ (- width tw) 2)))
                                           (+ ly (math.floor (/ (- lh line) 2))) (math.max 1 tw) line)))
              (if view.compact
                  ;; Das Etikett schneidet nicht, ein langer Name liefe sonst über die Spalten „Größe“ und „Geändert“.
                  ;; Er endet mit „…“ an seiner Spalte, der volle Name steht im Hinweis der Zeile; ein ungekürzter Name
                  ;; nimmt den Hinweis wieder fort.
                  (let [title (title-of view entry)
                        text (elide-end title (or tile.label-width 1) view)]
                    (engine.set-element-text tile.label text)
                    (apply-hint view tile entry title text))
                  (engine.set-element-text tile.label (title-of view entry))))
          (engine.set-element-selected tile.root (selected? view index))
          (engine.set-element-selected tile.label (selected? view index))
          (when (> index 0) (tset view.by-element tile.root index))))))

(fn apply-band [view slot strip y]
  "Setzt einen Platz auf ein Band (Kopfzeile oder Kachelzeile) an der Höhe y im Inhalt."
  ;; Die Kinder eines freien Inhalts tragen ihre Lage in Fenstereinheiten **ohne** den Bildlauf (wie die Zeilen der
  ;; Datenansichten, data_view: content-x/content-y); den Bildlauf rechnet das Zeichnen dazu. Der Ursprung wird deshalb
  ;; aus der Fläche gemerkt und nicht aus `element-rect` des Inhalts gelesen: Der liefert die gerollte Lage, und mit
  ;; ihr stünde der Inhalt um den Rollweg zu hoch.
  (set slot.band strip)
  (set slot.band-y y)
  (let [x (or view.content-x 0)
        y (+ (or view.content-y 0) y)
        w (math.max 1 (or view.content-w 1))]
    (engine.set-element-hidden slot.root false)
    (engine.set-element-rect slot.root x y w (or (and strip strip.height) 1))
    (if (and strip (= strip.kind :header))
        (do
          (engine.set-element-hidden slot.header false)
          (engine.set-element-hidden slot.header-text false)
          (engine.set-element-rect slot.header x y w (math.max strip.height 1))
          ;; Wie die Beschriftung der Kacheln: auf der Zeilenbox der Schrift, senkrecht mittig im Kopf (ein
          ;; Kasten über die ganze Höhe ließe die Tinte an der Oberkante stehen).
          (let [line (math.max 1 (or view.size (metrics.get :font-body)))]
            (engine.set-element-rect slot.header-text (+ x (pad))
                                     (+ y (math.floor (/ (- (math.max strip.height 1) line) 2)))
                                     (math.max 1 (- w (* 2 (pad)))) line))
          (engine.set-element-text slot.header-text (if (= strip.group "") (or view.empty-label "") strip.group))
          (each [_ tile (ipairs slot.tiles)] (engine.set-element-hidden tile.root true)))
        (do
          (engine.set-element-hidden slot.header true)
          (engine.set-element-hidden slot.header-text true)
          (let [width (tile-width view)
                start (+ x (pad))]
            (for [column 1 view.max-columns]
              (let [tile (. slot.tiles column)]
                (set-tile view tile (+ start (* (- column 1) (+ width (gap)))) (+ y (/ (row-gap view) 2))
                          (or (and strip strip.entries) []) column))))))))

(fn visible-bands [view]
  "Bänder, die ganz oder teilweise im Bild stehen (mit einem Band Rand)."
  (let [top view.offset
        bottom (+ view.offset view.viewport-h)
        result []]
    (var y 0)
    (each [_ strip (ipairs view.bands)]
      (let [next-y (+ y strip.height)]
        (when (and (> next-y top) (< y bottom))
          (table.insert result {:band strip :y y}))
        (set y next-y)))
    result))

(fn max-visible-bands [view]
  "Größte Zahl von Bändern, die bei irgendeinem Bildlauf im Bild stehen. Das Fenster der Höhe des sichtbaren
  Bereichs liegt am ungünstigsten knapp vor dem Beginn eines Bands: Dann zählen die Bänder, die in seiner Höhe
  beginnen, und das Band davor. So viele Plätze muss der Vorrat haben, damit kein Bildlauf einen belegten Platz
  überschreibt."
  (let [bands view.bands
        count (length bands)
        window (math.max 1 view.viewport-h)
        starts []]
    (var y 0)
    (each [_ strip (ipairs bands)]
      (table.insert starts y)
      (set y (+ y strip.height)))
    (var best 0)
    (var last 0)
    (for [before 1 (math.max 0 (- count 1))]
      (let [limit (+ (. starts (+ before 1)) window)]
        (set last (math.max last before))
        (while (and (< last count) (< (. starts (+ last 1)) limit))
          (set last (+ last 1)))
        (set best (math.max best (+ 1 (- last before))))))
    (math.max best (if (> count 0) 1 0))))

(fn apply-visible [view]
  "Verteilt die sichtbaren Bänder auf die Plätze. Kostet einen Durchlauf über die Bänder, aber nur bei Bildlauf,
  neuer Fläche oder neuem Inhalt."
  (let [visible (visible-bands view)]
    ;; Der Vorrat aus `place` deckt jeden Bildlauf (größte Zahl sichtbarer Bänder, `max-visible-bands`). Wächst er
    ;; doch einmal nicht, legt der Durchgang fehlende Plätze an, statt einen belegten zu überschreiben: Sonst liefe
    ;; die Zuordnung im Kreis, und bei mehr sichtbaren Bändern als Plätzen bliebe der erste Gruppenkopf leer.
    (when (> (length visible) (length view.slots))
      (ensure-slots view (length visible) view.max-columns))
    (each [_ slot (ipairs view.slots)]
      (engine.set-element-hidden slot.root true)
      (set slot.band-key nil)
      (set slot.band nil)
      (each [_ tile (ipairs slot.tiles)]
        (engine.set-element-hidden tile.root true)
        ;; Eine verborgene Kachel zeigt keinen Eintrag mehr (sonst fände `element-of` nach einem Wechsel der
        ;; Spaltenzahl eine verborgene Kachel mit alter Stelle und altem Rechteck).
        (set tile.entry-index 0)
        (tset view.by-element tile.root nil)))
    (each [position item (ipairs visible)]
      (let [slot (. view.slots position)]
        (apply-band view slot item.band item.y)))
    (show-empty view (= (length view.bands) 0))
    (set view.shown-offset view.offset)
    ;; Zählt jedes neue Verteilen: Wer die sichtbaren Einträge braucht (`visible-keys`), fragt nur nach einer Änderung.
    (set view.layout-count (+ (or view.layout-count 0) 1))
    view))

;; --- Bau, Fläche, Inhalt ---

;; Leerzustand: mit `:empty-centered` steht der Text gedämpft in der Mitte des Inhalts, darunter auf Wunsch ein Knopf
;; mit dem Weg zurück (`set-empty`, etwa „Suche leeren“), wie die leeren Listen von Godot und VS Code. Ohne die Angabe
;; steht der Text oben links.
(set show-empty
     (fn [view on]
       (when view.empty-text (engine.set-element-hidden view.empty-text (not on)))
       (when view.empty-button
         (engine.set-element-hidden view.empty-button.root (not (and on view.empty-action-text true))))))

(set place-empty
     (fn [view x content-y w viewport-h]
       (when view.empty-text
         (let [row (metrics.get :row-height)
               top (+ content-y (if view.headers (header-height) 0))]
           (if view.empty-centered
               (let [text (or (engine.element-text view.empty-text) "")
                     inner (math.max 1 (- w (* 2 (pad))))
                     tw (math.min inner (+ 2 (engine.text-width text view.size view.font)))
                     button-h (metrics.get :button-height)
                     button? (and view.empty-button view.empty-action-text)
                     bw (if button? (math.min inner (+ (* 2 (metrics.get :padding)) 2
                                                        (engine.text-width view.empty-action-text view.size view.font)))
                            0)
                     block (+ row (if button? (+ (* 2 (gap)) button-h) 0))
                     y (+ content-y (math.max 0 (math.floor (* 0.42 (- viewport-h block)))))]
                 (engine.set-element-rect view.empty-text (+ x (math.floor (/ (- w tw) 2))) y tw row)
                 (when view.empty-button
                   (basic.set-rect view.empty-button (+ x (math.floor (/ (- w bw) 2))) (+ y row (* 2 (gap)))
                                   (math.max 1 bw) button-h)))
               (engine.set-element-rect view.empty-text (+ x (pad)) top (math.max 1 (- w (* 2 (pad)))) row))))))

(fn sort-arrow [view column]
  (if (not= view.sort-key column) ""
      view.sort-descending " ↓" " ↑")) ; lang-ok

(fn build-columns-header [view]
  "Kopfzeile der Liste mit Spalten: je Spalte ein Kasten der Rolle :table-header mit Text; nimmt Treffer (Sortieren)."
  (when (not view.columns-header)
    (let [ids view.ids
          prefix (.. view.prefix ".spaltenkopf")
          header {:cells []}]
      (ui.build-under [:free {:id prefix :hidden true}] {:parent view.root :ids ids})
      (set header.root (. ids prefix))
            (let [columns [{:id :name :label (or view.name-label (t :w.data_tiles.column_name)) :align :left}]]
        (each [_ column (ipairs view.details)] (table.insert columns column))
        (each [index column (ipairs columns)]
          (let [box-id (.. prefix "." index)
                text-id (.. prefix "." index ".text")]
            (ui.build-under [:box {:id box-id :style :table-header :pointer {:hit true :cursor :pointer}}]
                             {:parent header.root :ids ids})
            (ui.build-under [:text {:id text-id :text "" :style :table-header :wrap false :font view.font
                                     :size view.size :padding 0 :align-y :center :pointer {:ignore true}}]
                             {:parent header.root :ids ids})
            (table.insert header.cells {:id column.id :label column.label :align column.align
                                        :box (. ids box-id) :text (. ids text-id)}))))
      (set view.columns-header header)))
  view.columns-header)

(fn fit-details [view w]
  "Welche Spalten in die Breite w passen: der Name behält mindestens 8 Schriftgrößen; die Spalten kommen nach ihrem
  Vorrang (:priority, sonst die Folge) hinein, solange Platz ist, und stehen in ihrer Folge. Die Zeilen tragen ihre
  Spalten innerhalb des Innenabstands der Liste und der Zeile (je :padding links und rechts)."
  (let [room (- w (* 4 (pad)) (metrics.get :icon-size) (gap) (* 8 view.size))
        details (or view.details [])
        order (icollect [index column (ipairs details)] {: column : index})
        shown []]
    (table.sort order (fn [a b]
                        (let [pa (or a.column.priority a.index)
                              pb (or b.column.priority b.index)]
                          (if (= pa pb) (< a.index b.index) (< pa pb)))))
    (var used 0)
    (each [_ column (ipairs details)] (set column.shown false))
    (each [_ item (ipairs order)]
      (when (<= (+ used item.column.width) room)
        (set used (+ used item.column.width))
        (set item.column.shown true)))
    (each [_ column (ipairs details)]
      (when column.shown (table.insert shown column)))
    (set view.shown-details shown)
    shown))

(fn place-columns-header [view x y w h]
  (let [header (build-columns-header view)
        shown (fit-details view w)
        columns-w (accumulate [sum 0 _ column (ipairs shown)] (+ sum column.width))
        ;; Die Spalten enden wie in den Zeilen zwei Innenabstände vor dem rechten Rand (Liste und Zeile); sonst
        ;; stünden sie im Kopf um diese 12 dp neben ihren Werten.
        name-w (math.max 1 (- w columns-w (* 2 (pad))))]
    (engine.set-element-hidden header.root false)
    (engine.set-element-rect header.root x y w h)
    (var cx (+ x name-w))
    (each [index cell (ipairs header.cells)]
      (let [column (if (= index 1) nil (. view.details (- index 1)))
            visible (or (= index 1) (and column column.shown))
            cw (if (= index 1) name-w (if column column.width 0))
            cell-x (if (= index 1) x cx)
            text (.. cell.label (sort-arrow view cell.id))
            tw (engine.text-width text view.size view.font)
            line (math.max 1 view.size)
            ty (+ y (math.floor (/ (- h line) 2)))
            ;; Der Name beginnt über dem Namen der Zeilen (nach dem Symbol), Zahlen stehen rechtsbündig.
            tx (if (= index 1) (+ cell-x (pad) (metrics.get :icon-size) (gap))
                   (= cell.align :right) (+ cell-x (math.max 0 (- cw (gap) tw)))
                   (+ cell-x (gap)))]
        (engine.set-element-hidden cell.box (not visible))
        (engine.set-element-hidden cell.text (not visible))
        (when visible
          (engine.set-element-rect cell.box cell-x y cw h)
          (engine.set-element-text cell.text text)
          (engine.set-element-rect cell.text tx ty (math.max 1 (math.min tw (- (+ cell-x cw) tx))) line))
        (when (and (> index 1) visible) (set cx (+ cx cw)))))))

(fn place [view]
  "Setzt Suchfeld, Rollbereich, Inhalt und Leiste aus dem Rechteck der Wurzel."
  (let [(x y w h) (engine.element-rect view.root)
        columns-h (if (details? view) (header-height) 0)
        field-h (if view.search-h (metrics.get :field-height) 0)
        content-y (+ y field-h (if view.search-h (gap) 0) columns-h)
        viewport-h (math.max 1 (- h field-h (if view.search-h (gap) 0) columns-h))]
    (when view.search (form.set-rect view.search x y w field-h))
    (if (details? view)
        (place-columns-header view x (+ y field-h (if view.search-h (gap) 0)) w columns-h)
        (do (set view.shown-details [])
            (when view.columns-header (engine.set-element-hidden view.columns-header.root true))))
    (engine.set-element-rect view.viewport x content-y w viewport-h)
    ;; Der Ursprung des Inhalts ohne Bildlauf: Die Plätze der Bänder tragen ihre Lage in dieser Einheit (apply-band).
    (set view.content-x x)
    (set view.content-y content-y)
    (set view.content-w w)
    (set view.viewport-h viewport-h)
    (set view.tile-w (auto-cell-width view))
    (set view.columns (columns-of view))
    (set view.max-columns (math.max view.max-columns view.columns))
    (let [(bands total) (plan-bands view)]
      (set view.bands bands)
      (set view.total-height total))
    ;; So viele Plätze, wie bei irgendeinem Bildlauf höchstens Bänder sichtbar sind: Jedes sichtbare Band bekommt
    ;; seinen eigenen Platz, statt einen belegten zu überschreiben (sonst bliebe der erste Gruppenkopf leer).
    (ensure-slots view (max-visible-bands view) view.max-columns)
    (engine.set-element-size view.content w (math.max 1 view.total-height))
    (engine.set-element-scroll view.viewport 0 (engine.element-scroll-y view.viewport))
    (set view.offset (engine.element-scroll-y view.viewport))
    (apply-visible view)
    (place-empty view x content-y w viewport-h)
    (show-empty view (= (length view.bands) 0))
    view))

(fn set-rect [view rect]
  (let [(x y w h) (table.unpack rect)]
    (engine.set-element-rect view.root x y w h)
    (place view))
  view)

(fn refresh [view]
  "Liest die Einträge der Art neu, filtert nach der Suche und verteilt die sichtbaren Kacheln. Der Aufrufer ruft das
  nur, wenn sich der Inhalt geändert hat."
  (let [entries (or (and view.kind.entries (view.kind.entries)) [])
        shown []]
    ;; Gesetzte Kleinbilder gelten bis zum nächsten Lesen; danach liefert die Art sie selbst.
    (set view.thumbnails nil)
    (each [_ entry (ipairs entries)]
      (when (matches? view entry) (table.insert shown entry)))
    (set view.shown-entries shown)
    (set view.index-of {})
    (each [index entry (ipairs shown)] (tset view.index-of entry index))
    (set view.columns (columns-of view))
    (set view.max-columns (math.max view.max-columns view.columns))
    (when (and view.selected (> view.selected (length shown))) (set view.selected 0))
    (place view)
    view))

(fn set-query [view query]
  (set view.query (string.lower (or query "")))
  (engine.set-element-scroll view.viewport 0 0)
  (set view.offset 0)
  (set view.selected 0)
  (refresh view)
  (when view.on-filter (view.on-filter (length view.shown-entries))))

(fn set-selected [view index]
  (set view.selected (or index 0))
  (each [_ slot (ipairs view.slots)]
    (each [_ tile (ipairs slot.tiles)]
      (when (> tile.entry-index 0)
        (engine.set-element-selected tile.root (selected? view tile.entry-index))
        (engine.set-element-selected tile.label (selected? view tile.entry-index))
        (each [_ element (ipairs (or tile.details []))]
          (engine.set-element-selected element (selected? view tile.entry-index))))))
  view)

(fn scroll-to [view index]
  "Rollt den Inhalt so weit, dass der Eintrag index (Stelle in `shown-entries`) ganz im Bild steht; steht er schon
  dort, rührt sich nichts. Die Kacheln einer Zeile liegen auf einer Höhe, deshalb genügt das Band der Zeile (nach
  dem Anlegen einer Datei: sonst stünde die gewählte Datei unterhalb des Bildes)."
  (let [entry (and index (> index 0) (. view.shown-entries index))]
    (when entry
      (var y 0)
      (var strip nil)
      (each [_ step-band (ipairs view.bands) &until strip]
        (each [_ row (ipairs (or step-band.entries [])) &until strip]
          (when (= row.entry entry) (set strip step-band)))
        (when (not strip) (set y (+ y step-band.height))))
      (when strip
        (let [top y
              bottom (+ y (or strip.height 1))
              height (math.max 1 view.viewport-h)
              offset view.offset
              target (if (< top offset) top
                         (> bottom (+ offset height)) (- bottom height)
                         offset)
              room (math.max 0 (- (or view.total-height 0) height))
              wanted (math.max 0 (math.min target room))]
          (when (not= wanted offset)
            (engine.set-element-scroll view.viewport 0 wanted)
            (set view.offset wanted)
            (apply-visible view))))))
  view)

;; --- Ereignisse ---

(fn entry-of [view target]
  (let [index (. view.by-element target)]
    (and index (> index 0) (. view.shown-entries index))))

(fn set-sort [view column descending]
  "Sortiert die Liste nach der Spalte; ohne descending kehrt ein zweiter Klick auf dieselbe Spalte die Folge um."
  (let [down (if (not= descending nil) descending
                 (= view.sort-key column) (not view.sort-descending)
                 false)]
    (set view.sort-key column)
    (set view.sort-descending down)
    (place view)
    (when view.on-sort (view.on-sort column down)))
  view)

(fn place-drag-image [drag]
  "Stellt das Ziehbild an den Zeiger, zuoberst und ganz im Fenster."
  (let [image drag.image]
    (when (and image (engine.element? image.root))
      (let [(px py) (pointer-units.pointer-in-units)
            (pw ph) (pointer-units.window-pixels)
            scale (pointer-units.unit-scale)
            x (math.max 0 (math.min (+ px (* 2 (gap))) (- (/ pw scale) image.width)))
            y (math.max 0 (math.min (+ py (* 2 (gap))) (- (/ ph scale) image.height)))
            icon (metrics.get :icon-size)]
        (engine.set-element-rect image.root x y image.width image.height)
        (engine.set-element-rect image.symbol (+ x (pad)) (+ y (/ (- image.height icon) 2)) icon icon)
        (engine.set-element-rect image.label (+ x (pad) icon (gap)) (+ y (/ (- image.height image.line) 2))
                                 image.label-width image.line)
        (engine.raise-element image.root)))))

(fn show-drag-image [drag]
  "Legt das Ziehbild eines Datei-Zugs an (Symbol und Dateiname auf der deckenden Rolle :popup)."
  (let [view drag.view
        path drag.payload.path
        name (or (path:match "([^/]+)$") path)
        icon (metrics.get :icon-size)
        frame (+ (* 2 (pad)) icon (gap))
        window-width (/ (pick-values 1 (pointer-units.window-pixels)) (pointer-units.unit-scale))
        shown (elide-end name (math.max 1 (math.min DRAG-LABEL-W (- window-width frame 2))) view)
        label-width (+ 2 (math.ceil (engine.text-width shown view.size view.font)))
        prefix (.. view.prefix ".ziehbild")
        (root ids) (ui.build [:box {:id prefix :owner :window :layer 7 :style :popup :padding 0 :rect [0 0 1 1]
                                    :pointer {:ignore true}}
                              [:box {:id (.. prefix ".symbol") :style :symbol :rect [0 0 1 1] :pointer {:ignore true}}]
                              [:text {:id (.. prefix ".name") :style :popup :text shown :font view.font :size view.size
                                      :padding 0 :wrap false :align-x :start :align-y :center :rect [0 0 1 1]
                                      :pointer {:ignore true}}]])
        symbol (. ids (.. prefix ".symbol"))]
    (engine.set-element-style-property symbol 0 0 0 0 0)
    (engine.set-box-symbol (engine.element-visual symbol)
                           (or (and view.kind.symbol (view.kind.symbol drag.entry)) "file") (symbol-pixels icon))
    (set drag.image {: root : symbol :label (. ids (.. prefix ".name")) :line view.size
                     : label-width :width (+ frame label-width)
                     :height (math.max (metrics.get :row-height) (+ icon (gap)))})
    (place-drag-image drag)))

(fn drop-drag-image [drag]
  (let [image (and drag drag.image)]
    (when (and image (engine.element? image.root)) (engine.remove-element image.root))))

(fn finish-drag [cancelled]
  "Merkt das Ende des Zugs samt Zeigerort dieses Schritts (Einheiten der Oberfläche): Ein Abnehmer, der erst im
  nächsten Schritt davon erfährt, legt dort ab, wo losgelassen wurde."
  (let [state (store)
        (x y) (pointer-units.pointer-in-units)]
    (set state.finished {:payload (and state.drag state.drag.payload) :cancelled cancelled
                         :step (engine.raw.engine_step_number) : x : y})
    (drop-drag-image state.drag)
    (set state.drag nil)))

(fn abort [view]
  "Bricht den laufenden Zug ab, wenn er aus dieser Ansicht kommt (Escape, Abbau der Ansicht oder der Quellkachel)."
  (let [drag (. (store) :drag)]
    (when (and drag (= drag.view view))
      (finish-drag true))))

(fn own-drag? [view source button]
  "Ob der laufende Zug aus dieser Ansicht an diesem Element mit dieser Taste begann: Nur dann gilt ihm das Ereignis
  (zwei Tasten können zugleich ziehen)."
  (let [drag (. (store) :drag)]
    (and drag (= drag.view view) (= drag.source source) (= drag.button button))))

(fn handle-events [view escape]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button x y _dx _dy _wx _wy _key _mods) (engine.ui-event index)]
      (when (and target (inside? target view.root))
        (case kind
          :press (let [entry (entry-of view target)
                       column (and view.columns-header (= button 1)
                                   (accumulate [found nil _ cell (ipairs view.columns-header.cells) &until found]
                                     (when (= cell.box target) cell.id)))]
                   (when column (set-sort view column))
                   (if entry
                       (let [position (. view.index-of entry)]
                         (if (= button 1)
                             (do
                               (engine.focus-element view.viewport)
                               (set-selected view position)
                               (when view.on-select (view.on-select entry position)))
                             (= button 3)
                             (do
                               (engine.focus-element view.viewport)
                               (set-selected view position)
                               (when view.on-context (view.on-context entry position [x y])))))
                       (when (and (= button 3) view.on-background)
                         (engine.focus-element view.viewport)
                         (view.on-background [x y]))))
          ;; Der Doppelklick trägt keine brauchbare Tastennummer (anders als der Druck); wie in den Datenansichten
          ;; zählt allein das getroffene Element.
          :double-click (let [entry (entry-of view target)]
                          (when (and entry view.kind.open) (view.kind.open entry)))
          :drag-start (let [entry (entry-of view target)]
                        ;; Escape in diesem Schritt gilt auch einem Zug, der in ihm begänne.
                        (when (and entry (not escape))
                          (let [payload (and view.kind.dragged (view.kind.dragged entry))]
                            ;; Ein Zug mit einer zweiten Taste ersetzt den laufenden: dessen Bild darf nicht stehen bleiben.
                            (drop-drag-image (. (store) :drag))
                            (tset (store) :drag {: view : entry : payload : button :source target})
                            (when (and view.drag-image (= (type payload) :table) payload.path)
                              (show-drag-image (. (store) :drag))))))
          ;; Das Ende des Zugs bleibt gemerkt (Nutzlast, Schritt, Abbruch), damit ein Abnehmer, dessen
          ;; Wächter im selben Schritt vor oder nach diesem läuft, Ablegen und Abbruch unterscheiden kann.
          :drag-end (when (own-drag? view target button) (finish-drag false))
          :cancel (when (own-drag? view target button) (finish-drag true))
          _ nil)))))

(fn place-if-moved [view]
  (let [(x y w h) (engine.element-rect view.root)]
    (when (or (not= x view.laid-x) (not= y view.laid-y)
              (not= w view.laid-w) (not= h view.laid-h))
      (set view.laid-x x) (set view.laid-y y) (set view.laid-w w) (set view.laid-h h)
      (place view))))

(fn step-view [view escape]
  (place-if-moved view)
  (let [offset (engine.element-scroll-y view.viewport)]
    (when (not= offset view.offset)
      (set view.offset offset)
      (apply-visible view)))
  (handle-events view escape))

(fn step [_entry callbacks]
  (let [state (store)
        number (engine.raw.engine_step_number)
        escape (engine.key-pressed? :escape)]
    (when (not= state.step number)
      (set state.step number)
      ;; Escape bricht einen laufenden Zug ab (wie die Verweisliste); die Taste gilt in diesem Schritt als
      ;; verbraucht (`escape-taken?`), damit die Szene nicht zugleich die Auswahl aufhebt. Das spätere Loslassen
      ;; meldet die Ansicht nicht mehr (der Zug ist fort).
      (when (and state.drag escape)
        (set state.escape-step number)
        (abort state.drag.view))
      ;; Die Quellkachel kann im Zug verschwinden (Wechsel Liste und Kacheln): Ihr `cancel` geht an die alte Kennung,
      ;; die zu keiner Ansicht mehr gehört.
      (when (and state.drag state.drag.source (not (engine.element? state.drag.source)))
        (abort state.drag.view))
      (let [views state.views]
        (for [index (length views) 1 -1]
          (let [view (. views index)]
            (if (not (engine.element? view.root))
                (do
                  (table.remove views index)
                  (abort view))
                (do
                  (set view.callbacks callbacks)
                  (when callbacks (tset callbacks (.. view.prefix ".search") view.search-callback))
                  (step-view view escape)))))
        (when state.drag (place-drag-image state.drag))))))

;; --- Anlegen und Abräumen ---

(fn set-empty [view label action]
  "Text des Leerzustands und wahlweise ein Knopf darunter: action {:text :on-click} (Rückrufname) oder nil."
  (when (and view.empty-text (engine.element? view.empty-text))
    (engine.set-element-text view.empty-text (or label "")))
  (when (and action (not view.empty-button))
    (set view.empty-button (basic.button {:parent view.root :rect [0 0 1 1] :text (or action.text "")
                                          :font view.font :size view.size :on-click action.on-click}))
    (engine.set-element-hidden view.empty-button.root true))
  (set view.empty-action-text (and action action.text))
  (when (and view.empty-button action) (basic.set-text view.empty-button action.text))
  (let [(x _y w _h) (engine.element-rect view.root)]
    (place-empty view x view.content-y w view.viewport-h))
  (show-empty view (= (length view.bands) 0))
  view)

(fn create [options]
  "Baut ein Kachelraster. options: :parent :rect (Pflicht), :kind (die Art, siehe Kopf), :font :size,
  :on-select (Eintrag Nummer), :on-open (Eintrag), :on-context (Eintrag Nummer), :on-filter (Zahl der Treffer),
  :empty-label (Text der leeren Gruppe); die Optionen des kompakten Modus stehen im Kopf der Datei. Liefert den
  Eintrag; er liegt in engine.state und übersteht F5."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 300]))
        prefix (next-prefix)
        ids {}
        view {:prefix prefix :ids ids :kind opts.kind
              :root nil :search nil :viewport nil :content nil :empty-text nil
              :slots [] :bands [] :shown-entries [] :index-of {} :by-element {}
              :selected 0 :query "" :columns 1 :max-columns 1 :offset 0 :viewport-h 1
              :content-x x :content-y y :content-w (math.max 1 w) :total-height 0 :shown-offset nil
              :font (or opts.font 0) :size (or opts.size (metrics.get :font-body))
              :search-h (not= opts.search false) :headers (not= opts.headers false)
              :compact (= opts.compact true)
              :tile-w (or opts.tile-width TILE-W) :tile-h (or opts.cell-height (if opts.compact (metrics.get :row-height) TILE-H))
              :cell-width (or opts.cell-width (and opts.compact :auto))
              :min-cell-width (or opts.min-cell-width 96) :max-cell-width (or opts.max-cell-width 240)
              :row-gap opts.row-gap
              :details (when opts.details (icollect [_ c (ipairs opts.details)]
                                            {:id c.id :label c.label :width c.width :align c.align :priority c.priority :shown false}))
              :shown-details [] :columns-header nil :name-label opts.name-label
              :sort-key (or opts.sort-key :name) :sort-descending (= opts.sort-descending true) :on-sort opts.on-sort
              :symbol-tiles (= opts.symbol-tiles true) :symbol-size (or opts.symbol-size 32)
              :row-thumbnails (= opts.row-thumbnails true)
              :drag-image (= opts.drag-image true)
              :on-select opts.on-select :on-open opts.on-open :on-context opts.on-context
              :on-background opts.on-background
              :on-filter opts.on-filter
              :empty-label opts.empty-label :callbacks nil
              :empty-centered (= opts.empty-centered true) :empty-button nil :empty-action-text nil
              :config opts :laid-x nil :laid-y nil :laid-w nil :laid-h nil}]
    (set view.root (ui.build-under [:box {:id (.. prefix ".root") :rect [x y w h] :style :panel}]
                                    {:parent opts.parent :ids ids}))
    (set view.root (. ids (.. prefix ".root")))
    ;; Das Suchfeld nimmt ohne eigenes :font die Textschrift des Themas; `view.font` bleibt die ausdrückliche Angabe
    ;; des Aufrufers (0 hieße die eingebaute Schrift und wird nicht erzwungen).
    (when view.search-h
      (set view.search (form.text-field {:parent view.root :rect [x y w (metrics.get :field-height)]
                                         :text "" :placeholder (or opts.placeholder "")
                                         :font opts.font :size view.size
                                         :on-change (.. prefix ".search")})))
    ;; Fokussierbar wie der Rollbereich der Datenansichten, sonst bliebe der Fokus nach einem Klick auf eine Kachel,
    ;; wo er war (im Projektbrowser: im Ordnerbaum), und F2 träfe die falsche Seite.
    (ui.build-under [:box {:id (.. prefix ".scroll") :layout :scroll :style :panel :pointer {:hit true :wheel true}
                           :focusable true}]
                     {:parent view.root :ids ids})
    (set view.viewport (. ids (.. prefix ".scroll")))
    (ui.build-under [:free {:id (.. prefix ".content")}] {:parent view.viewport :ids ids})
    (set view.content (. ids (.. prefix ".content")))
    (ui.build-under [:text {:id (.. prefix ".leer") :text (or opts.empty-label "") :style :dim :hidden true
                             :wrap true :pointer {:ignore true}}]
                     {:parent view.root :ids ids})
    (set view.empty-text (. ids (.. prefix ".leer")))
    (set view.search-callback (fn [_widget text] (set-query view text)))
    (scrollbar.attach {:target view.viewport :parent view.root})
    (table.insert (. (store) :views) view)
    (refresh view)
    view))

(fn remove [view]
  (when (and view.root (engine.element? view.root)) (engine.remove-element view.root))
  (let [views (. (store) :views)]
    (for [index (length views) 1 -1]
      (when (= (. views index) view) (table.remove views index))))
  (abort view)
  view)

(fn element-of [view index]
  "Wurzelelement der sichtbaren Kachel des Eintrags index (für Zeigerprüfungen), sonst nil."
  (var found nil)
  (each [_ slot (ipairs view.slots) &until found]
    (each [_ tile (ipairs slot.tiles) &until found]
      (when (= tile.entry-index index) (set found tile.root))))
  found)

(fn label-rect [view index]
  "Rechteck der Beschriftung des sichtbaren Eintrags index (für das Umbenennen in der Zeile), sonst nil."
  (var found nil)
  (each [_ slot (ipairs view.slots) &until found]
    (each [_ tile (ipairs slot.tiles) &until found]
      (when (= tile.entry-index index)
        (let [(x y w h) (engine.element-rect tile.label)]
          (set found [x y w h])))))
  found)

(fn visible-keys [view]
  "Die Schlüssel der Einträge, die gerade eine Kachel oder Zeile im Bild belegen, in der Folge des Bildes (von oben,
  je Zeile von links). Wer Kleinbilder erzeugt, nimmt diese zuerst. Neu verteilt wird nur bei Bildlauf,
  neuer Fläche oder neuem Inhalt; `view.layout-count` zählt das."
  (let [keys []]
    (each [_ slot (ipairs view.slots)]
      (when slot.band
        (each [_ tile (ipairs slot.tiles)]
          (when (> tile.entry-index 0)
            (let [entry (. view.shown-entries tile.entry-index)]
              (when entry (table.insert keys (key-of view entry))))))))
    keys))

(fn update-key [view key]
  "Setzt nur die Zeile des Bildes neu, die den Eintrag key zeigt (Symbol, Kleinbild und Hinweis aus der Art); die
  übrigen Kacheln und die Verteilung bleiben. Für Angaben der Art, die sich ohne neuen Inhalt ändern (etwa das
  Warnsymbol eines Materials mit abgelehnter Kette)."
  (each [_ slot (ipairs view.slots)]
    (when (and slot.band (= slot.band.kind :tiles))
      (when (accumulate [hit false _ tile (ipairs slot.tiles) &until hit]
              (and (> tile.entry-index 0)
                   (let [entry (. view.shown-entries tile.entry-index)]
                     (and entry (= (key-of view entry) key)))))
        (apply-band view slot slot.band slot.band-y))))
  view)

(fn set-thumbnail [view key path]
  "Ein fertiges Kleinbild für den Eintrag key: Nur die Zeile des Bildes, die ihn zeigt, wird neu gesetzt (die übrigen
  Kacheln und die Verteilung bleiben, anders als bei `refresh`). Gilt bis zum nächsten refresh."
  (when (not view.thumbnails) (set view.thumbnails {}))
  (when (not= (. view.thumbnails key) path)
    (tset view.thumbnails key path)
    (update-key view key))
  view)

(fn dragged-payload []
  "Was kind.dragged beim Beginn des laufenden Zugs lieferte (nil, wenn keiner läuft)."
  (let [drag (store)]
    (and drag.drag drag.drag.payload)))

(fn escape-taken? []
  "Ob Escape in diesem Schritt einen Zug aus einer Kachelansicht abgebrochen hat."
  (= (. (store) :escape-step) (engine.raw.engine_step_number)))

(fn finished-drag []
  "Das zuletzt beendete Ziehen: {:payload :cancelled :step :x :y} (x y: Zeiger beim Ende in
  Einheiten der Oberfläche), sonst nil."
  (. (store) :finished))

(fn dragged-entry []
  (let [drag (store)]
    (and drag.drag drag.drag.entry)))

(fn dragging? []
  (not= nil (dragged-entry)))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit den Wächtern der Grundelemente und der Bildlaufleiste auf; die Leisten bringen ihren
  eigenen Wächter mit."
  (widgets.ensure-root name root routes {:watches [:basic :scrollbar :tiles]}))

(fn set-cell-width [view width]
  "Spaltenbreite zur Laufzeit: :auto (aus dem längsten Namen, Spalten) oder :fill (eine Spalte, Liste) oder eine Zahl;
  legt sofort neu um. Ohne Änderung tut es nichts."
  (when (not= view.cell-width width)
    (set view.cell-width width)
    (set view.max-columns 1)
    (place view))
  view)

(fn set-tile-mode [view mode]
  "Zur Laufzeit zwischen :compact (Zeilen aus Symbol und Namen) und :tiles (Kachel mit großem Bildplatz) wechseln
  (etwa im Projektbrowser). Die vorhandenen Plätze werden verworfen und neu angelegt; ohne Änderung nichts."
  (let [compact (= mode :compact)]
    (when (not= view.compact compact)
      (set view.compact compact)
      (set view.row-gap (if compact view.config.row-gap nil))
      (set view.tile-h (if compact (or view.config.cell-height (metrics.get :row-height)) (or view.config.tile-height TILE-H)))
      (each [_ slot (ipairs view.slots)]
        (when (engine.element? slot.root) (engine.remove-element slot.root)))
      ;; Die Kennungen der Plätze werden frei, sonst meldete der Neubau sie als doppelt.
      (let [stem (.. view.prefix ".p")]
        (each [_ key (ipairs (icollect [name _ (pairs view.ids)] (when (= (name:sub 1 (length stem)) stem) name)))]
          (tset view.ids key nil)))
      (set view.slots [])
      (set view.by-element {})
      (set view.max-columns 1)
      (place view)))
  view)

(widgets.set-watch :tiles step)

{: store : add-root : create : remove : refresh : set-rect : place : step : set-query : set-selected : scroll-to : set-empty
 : set-cell-width : set-sort : set-tile-mode : visible-keys : set-thumbnail : update-key
 : dragged-payload : finished-drag : escape-taken? : dragged-entry : dragging? : label-rect : element-of : TILE-W : TILE-H}
