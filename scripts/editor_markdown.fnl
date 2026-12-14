;; Markdown gerendert und nur lesbar im Editor, wie die eingebaute Dokumentation
;; in Godot. „Hilfe → Handbuch“ und jeder relative `.md`-Link einer Handbuchseite öffnen einen Nur-Lese-Reiter
;; (Überschriften, Absätze, fett, Code, Codeblöcke, Aufzählungen, Tabellen, Links; markdown_blocks.fnl zerlegt den
;; Text). Ein Link öffnet seine Seite im selben Reiter, „Zurück“ kehrt um. Eigene `.md` des Projekts öffnen weiter als
;; Text im Skripteditor (wie VS Code); dessen Leiste trägt dann „Vorschau“, die Vorschau „Als Text öffnen“.
;;
;;   (local md-ui (require :editor_markdown))
;;   (md-ui.install-callbacks callbacks frame-state)   ; beim Laden (F5)
;;   (md-ui.open-manual f path)                         ; Hilfe → Handbuch
;;   (md-ui.leave f) (md-ui.sync f) (md-ui.step f)      ; je Schritt; sync setzt bei neuer Fläche selbst neu
;;   (md-ui.preview-button f editor entry)              ; aus editor_code: „Vorschau“ in der Leiste eines `.md`
;;
;; Die Seite entsteht einmal (native Spalte im Rollbereich, Bildlauf als Uniform: Rollen setzt nichts neu); neu gesetzt
;; wird nur bei anderem Dokument, neuer Revision, anderer Breite oder anderem Thema.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local window-bar (require :ui_widgets_window_bar))
(local scrollbar (require :ui_widgets_scrollbar))
(local widgets-theme (require :ui_widgets_theme))
(local theme (require :ui_theme))
(local metrics (require :ui_metrics))
(local rect-source (require :ui_widgets_rect))
(local session-lib (require :editor_session))
(local code (require :ui_widgets_code))
(local md (require :markdown_blocks))
(local {: t} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))

;; Größte Lesebreite des Texts (dp): längere Zeilen lesen sich schlecht, die Fläche daneben bleibt frei.
(local READ-WIDTH 860)
;; Überschriften aus der Titelgröße des Themas (`:font-heading`), keine neuen Maße im Thema: 1 und 2 vergrößert, 3 in
;; Titelgröße; alle fett (Gewicht 700 der variablen Schrift).
(local HEADING-SCALE [1.6 1.3 1])
(local BOLD 700)
;; Rohtext in Stücken zu so vielen Zeilen (ein Textelement je Stück).
(local RAW-CHUNK 80)
;; Durchschuss des Fließtexts als Anteil der Schriftgröße.
(local LEADING 0.4)
;; Inhaltsverzeichnis links aus den Überschriften 1 und 2 (wie die Gliederung der
;; Dokumentation von Godot und die Seitenleiste von GitHub). Breite in Schriftgrößen; von selbst nur, wenn daneben noch
;; TOC-MIN-TEXT dp Text bleiben (sonst schaltet „Inhalt“ in der Leiste es zu).
(local TOC-CHARS 15)
(local TOC-MIN-TEXT 520)
;; Größe einer Seite. Die Seite entsteht einmal ganz (kein virtuelles Rendern); eine sehr große Datei (2,8 MB) sprengte
;; sonst den Elementspeicher („ui: Elementspeicher voll“). Eine Seite darf
;; höchstens PAGE-ELEMENTS Elemente belegen und nie so viele, dass dem Editor weniger als ELEMENT-RESERVE bleiben
;; (Vorrat ELEMENT-CAPACITY, `ELEMENT_CAPACITY` in src/scene/elements.f90); sonst steht statt der Seite ein Hinweis.
;; Über PAGE-BYTES wird gar nicht erst gesetzt (das Setzen misst jedes Wort). Gemessen (Debug): große Handbuchseiten
;; (171 und 195 KB) rund 20.000 Elemente, eine Seite zu 250 Zeilen bis 6.300; der Rest des Editors rund 300.
(local PAGE-ELEMENTS 32000)
(local ELEMENT-CAPACITY 65536)
(local ELEMENT-RESERVE 8192)
(local PAGE-BYTES 600000)
;; Rohtext zeigt höchstens so viele Zeilen und Bytes, darunter einen Hinweis. Jedes Zeichen ist ein Exemplar der
;; Zeichenliste: 4.000 Zeilen der früheren Referenz (600.000 Zeichen) hoben den Editor von 0,6 auf über 1 GB (gemessen).
(local RAW-LINES 4000)
(local RAW-BYTES 200000)

(var frame-fn nil)
(fn frame [] (frame-fn))

(fn state [f]
  (or f.markdown
      (let [fresh {:root nil :offsets {} :raw {} :build 0}]
        (set f.markdown fresh)
        fresh)))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

(fn markdown-path? [path]
  (and (= (type path) :string) (not= nil (string.match (string.lower path) "%.md$"))))

(fn oversize? [entry]
  "Ob ein Textdokument zu viele Zeilen für den Skripteditor hat (`ui_widgets_code.fits?`: höchstens 65.535 Zeilen).
  Dann zeigt diese Ansicht es als Rohtext, nur lesbar. Entschieden wird nur beim Öffnen, je Dokument einmal (sonst
  kippte ein Dokument beim Tippen über die Grenze in „nur lesbar“ und ließe sich nicht mehr speichern). Wächst ein
  offenes Dokument darüber, bleibt es im Skripteditor (das Gitter zeigt dann die ersten 65.535 Zeilen)."
  (if (not (and entry entry.doc (= entry.doc.format :text) (not entry.preview))) false
      (do
        (when (not= entry.fit-doc entry.doc)
          (set entry.fit-doc entry.doc)
          (let [(whole lines) (code.fits? (session-lib.text entry))
                was entry.oversize]
            (set entry.oversize (if whole nil {: lines}))
            (if entry.oversize
                (do (when (not entry.read-only) (set entry.oversize-lock true))
                    (set entry.read-only true)
                    (message (t :app.markdown.oversize {:lines (tostring lines)})))
                (and was entry.oversize-lock)
                (do (set entry.read-only nil) (set entry.oversize-lock nil)))))
        ;; Jedes Mal: Ein Link einer Vorschau (open-page) setzt read-only nach seiner Quelle und höbe den Schutz sonst
        ;; auf.
        (when entry.oversize (set entry.read-only true))
        (not= nil entry.oversize))))

(fn active-entry [f]
  "Das aktive Dokument, wenn es als gerenderte Seite erscheint (Handbuch, Vorschau oder zu groß für den Skripteditor),
  sonst nil."
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry entry.doc (= entry.doc.format :text) (or entry.preview (oversize? entry)) entry)))

(fn raw? [s entry]
  "Ob die Seite als Rohtext erscheint: auf Wunsch („Als Text öffnen“ im Handbuch) oder weil sie zu groß ist."
  (and entry (or (. s.raw entry.path) (oversize? entry)) true))

(fn resting? [f]
  (or (and f.dock f.dock.active true)
      (and f.settings f.settings.panes (= false (. f.settings.panes :view)))))

;;; Schriften und Maße (aus dem Thema)

(fn fonts [f]
  "Schriften der Seite: Text und Code aus dem Thema, fett und die Überschriften als Instanzen der variablen Schrift mit
  den Einstellungen des Themas (engine.state.ui-font-params; ohne sie die Textschrift)."
  (let [params engine.state.ui-font-params
        scale (engine.ui-scale)
        body (. f.fonts :body)
        load (fn [size weight]
               (or (and params
                        (engine.font-size params.sans (theme.pixel-size size scale)
                                          {:darken params.darken :linear params.linear :dose params.dose
                                           :weight weight}))
                   body))
        body-size (metrics.get :font-body)
        heading (metrics.get :font-heading)
        sizes (icollect [_ k (ipairs HEADING-SCALE)] (math.floor (+ 0.5 (* heading k))))]
    {:body body :body-size body-size :bold (load body-size BOLD)
     :mono (. f.fonts :mono) :mono-size (metrics.get :font-mono)
     :heading (icollect [_ size (ipairs sizes)] {:font (load size BOLD) :size size})}))

(fn luminance [r g b] (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b)))

(fn link-color []
  "Linkfarbe: die Markierungsfarbe des Akzents (wie Fokusring und Textmarke), voll deckend. Text braucht 4,5:1 zum
  Grund der Seite (Rolle :view); der Fokusring nur 3:1. Reicht die Markierung nicht (hell knapp darunter), rückt der Link schrittweise Richtung Schwarz (heller Grund) oder Weiß (dunkler Grund)."
  (let [[r g b] (widgets-theme.ring-color)
        ground (or (theme.value-of "view" 0 0) [1 1 1 1])
        lg (luminance (. ground 1) (. ground 2) (. ground 3))]
    (var color [r g b])
    (for [_ 1 60]
      (let [[cr cg cb] color
            lc (luminance cr cg cb)
            ratio (/ (+ (math.max lc lg) 0.05) (+ (math.min lc lg) 0.05))]
        (when (< ratio 4.6)
          (set color (if (< lc lg)
                         [(* cr 0.95) (* cg 0.95) (* cb 0.95)]
                         [(+ cr (* 0.05 (- 1 cr))) (+ cg (* 0.05 (- 1 cg))) (+ cb (* 0.05 (- 1 cb)))])))))
    [(. color 1) (. color 2) (. color 3) 1]))

(fn line-gap [font size]
  "Abstand zwischen zwei gesetzten Zeilen: der Zeilenabstand der Schrift (aus der Höhe eines gedrehten Blocks gemessen,
  Zeilenzahl mal Zeilenabstand) minus der Größe, mindestens LEADING der Größe. Der Umbruch des Layouts hat keinen
  einstellbaren Durchschuss; Fließtext liest sich mit etwas mehr Luft leichter (wie die Dokumentation in Godot)."
  (let [one (engine.text-width "Ag" size font :ccw)
        two (engine.text-width "Ag\nAg" size font :ccw)]
    (math.max (math.floor (+ 0.5 (* LEADING size))) (math.floor (+ 0.5 (- two one size))))))

;;; Rechtecke

(fn area-rect [f]
  "Die Fläche unter dem Reiterband."
  (let [(x y w h) (rect-source.rect (. f.pane-ids :view))
        head-band (or f.doc-band 0)]
    [x (+ y head-band) (math.max 40 w) (math.max 40 (- h head-band))]))

(fn bar-height [] (metrics.get :toolbar-height))

;;; Seite setzen

(fn style-of [run base]
  (if (= run.style :code) :code
      (= run.style :link) :link
      (= run.style :bold) :bold
      base))

(fn font-of [ctx style]
  (if (= style :code) (values ctx.fonts.mono ctx.fonts.mono-size)
      (= style :bold) (values ctx.fonts.bold ctx.fonts.body-size)
      (= style :heading) (values ctx.heading-font ctx.heading-size)
      (values ctx.fonts.body ctx.fonts.body-size)))

(fn next-id [ctx kind]
  (set ctx.counter (+ ctx.counter 1))
  (.. ctx.prefix "." kind ctx.counter))

(fn text-node [ctx text style extra]
  "Ein Textelement der Seite; Links bekommen Treffer, Zeiger und die Linkfarbe und werden gemerkt."
  (let [(font size) (font-of ctx style)
        id (next-id ctx (if (= style :link) "link" "t"))
        props {:id id :text text :font font :size size :style (if ctx.dim :dim :body)}]
    (each [k v (pairs (or extra {}))] (tset props k v))
    (when (= style :link)
      (set props.color ctx.link-color)
      (set props.pointer {:hit true :cursor :pointer}))
    (when (= style :code) (table.insert ctx.code-ids id))
    [:text props]))

(fn single-style [runs]
  "Der eine Stil aller Läufe (ohne Links) oder nil, wenn sie gemischt sind."
  (var style nil)
  (var mixed false)
  (each [_ run (ipairs runs) &until mixed]
    (if (= run.style :link) (set mixed true)
        (= style nil) (set style run.style)
        (not= style run.style) (set mixed true)))
  (if mixed nil (or style :normal)))

(fn pieces-of [runs base]
  "Wörter der Läufe mit Stil, Ziel und ob ein Leerzeichen folgt."
  (let [pieces []]
    (each [_ run (ipairs runs)]
      (let [style (style-of run base)
            text run.text]
        ;; Führendes Leerzeichen gehört als Abstand zum vorigen Wort.
        (when (and (string.match text "^%s") (> (length pieces) 0))
          (tset (. pieces (length pieces)) :space true))
        (each [word space (string.gmatch text "(%S+)(%s*)")]
          (table.insert pieces {:word word :space (> (length space) 0) :style style :href run.href}))))
    pieces))

(fn mixed-node [ctx runs width base]
  "Absatz mit gemischten Läufen (fett, Code, Links): Zeilen nach Breite der Wörter in ihrer Schrift, je Zeile eine
  native Reihe mit einem Textelement je Stück gleichen Stils. Das Layout setzt Reihen und Stücke; nur der Zeilenfall
  ist hier gerechnet, weil ein Textelement nur eine Schrift trägt."
  (let [pieces (pieces-of runs base)
        lines [[]]
        widths ctx.widths-cache]
    (var x 0)
    (fn measure [text style]
      ;; Wortbreiten je Schrift, Größe und Wort; der Speicher bleibt über Neusätze (Breite, Seite) erhalten. Ein
      ;; Leerzeichen der Mono-Schrift misst engine.text-width mit 0, solange das Zeichen nicht geladen ist (Zeichen auf
      ;; Abruf; sonst liefe umbrochener Code um ein Zeichen je Leerzeichen über die Zelle). In Code ist es so breit
      ;; wie jedes Zeichen der festen Schrift.
      (let [(font size) (font-of ctx style)
            key (.. font ":" size ":" text)]
        (or (. widths key)
            (let [w (if (and (= text " ") (= style :code))
                        (engine.text-width "n" size font)
                        (engine.text-width text size font))]
              (tset widths key w)
              w))))
    (each [_ piece (ipairs pieces)]
      (let [w (measure piece.word piece.style)
            line (. lines (length lines))]
        (when (and (> (length line) 0) (> (+ x w) width))
          (table.insert lines [])
          (set x 0))
        (table.insert (. lines (length lines)) piece)
        (set x (+ x w (if piece.space (measure " " piece.style) 0)))))
    (let [(font size) (font-of ctx base)
          column [:column {:id (next-id ctx "p") :gap (line-gap font size) :width width}]]
      (each [_ line (ipairs lines)]
        (let [row [:row {:id (next-id ctx "r") :gap 0}]]
          (var text nil)
          (var current nil)
          (fn flush []
            (when text
              (let [node (text-node ctx text current.style)]
                (table.insert row node)
                (when (= current.style :link)
                  (table.insert ctx.links {:id (. node 2 :id) :href current.href}))))
            (set text nil))
          (var carry "")
          (each [index piece (ipairs line)]
            (when (and text (or (not= piece.style current.style) (not= piece.href current.href)))
              ;; Das Leerzeichen hinter Code steht im nächsten Stück (Textschrift), nicht als breites Mono-Leerzeichen.
              (when (and (= current.style :code) (string.match text " $"))
                (set text (string.sub text 1 -2))
                (set carry " "))
              (flush))
            (set current piece)
            (set text (.. (or text carry) piece.word
                          (if (and piece.space (< index (length line))) " " "")))
            (set carry ""))
          (flush)
          (when (> (length row) 2) (table.insert column row))))
      column)))

(fn paragraph-node [ctx runs width base]
  "Ein Textblock in Zeilen mit Durchschuss (mixed-node), auch bei einem einzigen Stil: So stehen alle Absätze gleich."
  (mixed-node ctx runs width base))

(fn spacer [ctx height] [:spacer {:id (next-id ctx "s") :height height :width 1}])

(fn longest-word [ctx cell header?]
  "Breite des längsten unteilbaren Worts einer Zelle in seiner Schrift (Code-Namen und Pfade brechen nicht um)."
  (var widest 0)
  (each [_ run (ipairs cell)]
    (var word "")
    (each [token (string.gmatch (or run.text "") "%S+")]
      (when (> (length token) (length word)) (set word token)))
    (when (> (length word) 0)
      (let [(font size) (font-of ctx (if header? :bold (style-of run :normal)))]
        (set widest (math.max widest (engine.text-width word size font))))))
  widest)

(fn table-node [ctx block width]
  "Einfache Tabelle: Spaltenbreiten aus der natürlichen Breite der Zellen, bei Platzmangel verkleinert (soweit Platz
  ist, nie unter einer Mindestbreite und dem längsten Wort der Spalte; reicht er nicht, alle anteilig); Zellen
  umbrechen und schneiden ab, was trotzdem übersteht; Kopf fett auf der Fläche des Tabellenkopfs, Linien zwischen den Zeilen."
  (let [pad (metrics.get :padding)
        columns (length block.header)
        natural []
        least []
        all-rows [block.header (table.unpack block.rows)]]
    (for [c 1 columns] (tset natural c 0) (tset least c 0))
    (each [r row (ipairs all-rows)]
      (for [c 1 columns]
        (let [cell (or (. row c) [])
              style (if (= r 1) :bold (if (= (single-style cell) :code) :code :normal))
              (font size) (font-of ctx style)
              w (+ (engine.text-width (md.plain cell) size font) (* 2 pad))]
          (tset natural c (math.max (. natural c) w))
          (tset least c (math.max (. least c) (+ (longest-word ctx cell (= r 1)) (* 2 pad)))))))
    ;; Schmale Spalten behalten ihre natürliche Breite, solange sie unter dem gleichen Anteil des Rests bleiben; die
    ;; übrigen teilen den Rest nach ihrer natürlichen Breite.
    (let [widths []
          open {}]
      (for [c 1 columns] (tset open c true))
      (var remaining width)
      (var changed true)
      (while changed
        (set changed false)
        (var count 0)
        (each [_ _ (pairs open)] (set count (+ count 1)))
        (when (> count 0)
          (let [share (/ remaining count)]
            (for [c 1 columns]
              (when (and (. open c) (<= (. natural c) share))
                (tset widths c (. natural c))
                (set remaining (- remaining (. natural c)))
                (tset open c nil)
                (set changed true))))))
      (var rest 0)
      (each [c _ (pairs open)] (set rest (+ rest (. natural c))))
      (each [c _ (pairs open)]
        (tset widths c (math.max (* 4 (metrics.get :font-body)) (math.floor (* remaining (/ (. natural c) rest))))))
      ;; Eine Spalte schmaler als ihr längstes Wort (Namen in Code, Pfade) ließe den Text über die Nachbarspalte
      ;; laufen. Solche Spalten bekommen ihr Wort; das Fehlende geben die anderen nach ihrem Überschuss
      ;; über ihr eigenes längstes Wort ab, soweit sie haben.
      (var missing 0)
      (var spare 0)
      (for [c 1 columns]
        (let [need (math.min (. least c) (. natural c))]
          (if (< (. widths c) need)
              (set missing (+ missing (- need (. widths c))))
              (set spare (+ spare (- (. widths c) need))))))
      (when (and (> missing 0) (> spare 0))
        (let [share (math.min 1 (/ missing spare))]
          (for [c 1 columns]
            (let [need (math.min (. least c) (. natural c))]
              (tset widths c (if (< (. widths c) need) need
                                 (math.floor (- (. widths c) (* share (- (. widths c) need))))))))))
      ;; Reicht der Überschuss nicht, werden alle Spalten anteilig gekürzt: Die Tabelle bleibt in der
      ;; Seitenbreite, was dann nicht passt, schneidet die Zelle ab.
      (var sum 0)
      (for [c 1 columns] (set sum (+ sum (. widths c))))
      (when (> sum width)
        (set ctx.squeezed (+ (or ctx.squeezed 0) 1))
        (for [c 1 columns] (tset widths c (math.floor (* (. widths c) (/ width sum))))))
      (set ctx.widths widths))
    (let [widths ctx.widths
          node [:column {:id (next-id ctx "tab") :gap 0}]]
      (set ctx.tables (+ ctx.tables 1))
      (each [r row (ipairs all-rows) &until (and ctx.budget (> ctx.counter ctx.budget))]
        (let [line [:row {:id (next-id ctx "tr") :gap 0}]]
          (for [c 1 columns]
            (let [cell-w (math.max 8 (- (. widths c) (* 2 pad)))
                  cell (or (. row c) [])
                  inner (if (= r 1)
                            (text-node ctx (md.plain cell) :bold {:wrap true :width cell-w})
                            (paragraph-node ctx cell cell-w :normal))]
              (table.insert ctx.cells {:id (. inner 2 :id) :row r :column c})
              (table.insert line [:box {:id (next-id ctx "td") :layout :stack :width (. widths c)
                                        :style (if (= r 1) :table-header nil) :color (if (= r 1) nil [0 0 0 0])
                                        ;; Was trotz Wortbreite übersteht, endet an der Zelle (nicht über der nächsten).
                                        :clip true
                                        ;; Der Innenabstand der Rolle schmälerte die Kopfzellen; der Abstand steht am Text.
                                        :padding 0}
                                  (do (tset (. inner 2) :margin [pad (metrics.get :gap) pad (metrics.get :gap)])
                                      inner)])))
          (table.insert node line)
          (table.insert node [:box {:id (next-id ctx "tl") :style :separator :height 1}])))
      node)))

(fn list-node [ctx block width]
  (let [node [:column {:id (next-id ctx "ul") :gap (metrics.get :gap-small)}]
        body (metrics.get :font-body)
        marker-w (* 2 body)]
    (each [_ item (ipairs block.items) &until (and ctx.budget (> ctx.counter ctx.budget))]
      (let [indent (* item.level marker-w)
            content-w (math.max 40 (- width indent marker-w))
            marker (if (and (= item.level 1) (= item.marker "•")) "◦" item.marker)]
        (table.insert node [:row {:id (next-id ctx "li") :gap 0}
                            [:spacer {:id (next-id ctx "s") :width (math.max 1 indent) :height 1}]
                            (text-node ctx marker :normal {:width marker-w})
                            (paragraph-node ctx item.runs content-w :normal)])))
    node))

(fn code-node [ctx text width]
  (let [pad (metrics.get :padding)
        inner (text-node ctx text :code {:margin [pad pad pad pad]})]
    (set ctx.code-blocks (+ ctx.code-blocks 1))
    [:box {:id (next-id ctx "pre") :layout :stack :style :toolbar :width width :clip true} inner]))

(fn page-nodes [ctx blocks width]
  "Die Kinder der Spalte, Block für Block; Überschriften bekommen Abstand nach oben und werden als Anker gemerkt."
  (let [nodes []
        gap (metrics.get :padding)]
    ;; Mit ctx.budget bricht das Setzen ab, sobald es mehr Elemente bräuchte (die Seite wird dann nicht gebaut).
    (each [index block (ipairs blocks) &until (and ctx.budget (> ctx.counter ctx.budget))]
      (case block.kind
        :heading
        (let [h (. ctx.fonts.heading block.level)]
          (when (> index 1) (table.insert nodes (spacer ctx (* gap (if (< block.level 3) 2 1)))))
          (set ctx.heading-font h.font)
          (set ctx.heading-size h.size)
          (let [node (text-node ctx (md.plain block.runs) :heading {:wrap true :width width})]
            (table.insert ctx.headings {:id (. node 2 :id) :level block.level :slug block.slug :size h.size
                                        :text (md.plain block.runs)})
            (table.insert nodes node)))
        :paragraph
        (if block.quote
            (do (set ctx.dim true)
                (table.insert nodes [:row {:id (next-id ctx "q") :gap 0}
                                     [:spacer {:id (next-id ctx "s") :width (* 2 gap) :height 1}]
                                     (paragraph-node ctx block.runs (- width (* 2 gap)) :normal)])
                (set ctx.dim false))
            (table.insert nodes (paragraph-node ctx block.runs width :normal)))
        :code (table.insert nodes (code-node ctx block.text width))
        :list (table.insert nodes (list-node ctx block width))
        :table (table.insert nodes (table-node ctx block width))
        :rule (table.insert nodes [:box {:id (next-id ctx "hr") :style :separator :height 1 :width width}])))
    nodes))

(fn note-node [ctx text width]
  "Ein gedämpfter Hinweis in der Textschrift (zu groß, gekürzt)."
  (set ctx.dim true)
  (let [node (paragraph-node ctx [{:style :normal :text text}] width :normal)]
    (set ctx.dim false)
    node))

(fn raw-nodes [ctx text width notice]
  "Rohtext („Als Text“ im Handbuch, zu große Textdokumente): Stücke zu RAW-CHUNK Zeilen in der Code-Schrift, ohne
  Umbruch, nur lesbar; höchstens RAW-LINES Zeilen und RAW-BYTES Bytes, darunter ein Hinweis. notice steht als Hinweis
  davor."
  (let [nodes []
        lines []]
    (when notice (table.insert nodes (note-node ctx notice width)))
    (each [line (string.gmatch (.. text "\n") "(.-)\n")] (table.insert lines line))
    ;; Ein Zeilenende am Schluss beginnt keine weitere Zeile (wie die Statuszeile; sonst zählte „gekürzt“ eine zu viel).
    (when (and (> (length lines) 1) (= "\n" (string.sub text -1))) (table.remove lines))
    (var shown 0)
    (var bytes 0)
    (each [_ line (ipairs lines) &until (or (>= shown RAW-LINES) (> (+ bytes (length line)) RAW-BYTES))]
      (set shown (+ shown 1))
      (set bytes (+ bytes (length line) 1)))
    ;; Schon die erste Zeile über RAW-BYTES (eine Zeile ohne Umbruch): ihr Anfang, die Zeile zählt als gezeigt.
    (when (and (= shown 0) (> (length lines) 0))
      ;; Ohne das letzte Mehrbytezeichen: der Schnitt trifft sonst eine halbe UTF-8-Folge.
      (tset lines 1 (pick-values 1 (string.gsub (string.sub (. lines 1) 1 RAW-BYTES) "[\192-\255][\128-\191]*$" "")))
      (set shown 1))
    (do
      (var index 1)
      (while (<= index shown)
        (let [last (math.min shown (+ index RAW-CHUNK -1))]
          (table.insert nodes (text-node ctx (table.concat lines "\n" index last) :code {}))
          (set index (+ last 1))))
      (when (< shown (length lines))
        (set ctx.truncated (- (length lines) shown))
        (table.insert nodes (note-node ctx (t :app.markdown.truncated {:count (tostring (- (length lines) shown))
                                                                        :limit (tostring shown)})
                                       width))))
    nodes))

(fn too-large-nodes [ctx width reason]
  "Hinweis statt einer Seite, die zu groß zum Setzen ist (Überschrift und Absatz in der Gestalt der Seite)."
  (page-nodes ctx (md.parse (.. "# " (t :app.markdown.too_large_title) "\n\n" reason)) width))

(fn page-or-notice [ctx text width in-use]
  "Die gesetzte Seite oder, wenn sie die Grenzen sprengen würde, ein Hinweis darauf (dann mit ctx.too-large). in-use:
  belegte Elemente ohne die alte Seite, die gleich weicht."
  (let [budget (math.min PAGE-ELEMENTS (- ELEMENT-CAPACITY ELEMENT-RESERVE in-use))
        fresh (fn [] (set ctx.links []) (set ctx.headings []) (set ctx.code-ids []) (set ctx.cells [])
                (set ctx.toc []) (set ctx.tables 0) (set ctx.code-blocks 0) (set ctx.counter 0))]
    (if (> (length text) PAGE-BYTES)
        (do (set ctx.too-large {:bytes (length text)})
            (too-large-nodes ctx width (t :app.markdown.too_large_bytes
                                          {:size (tostring (math.ceil (/ (length text) 1000)))
                                           :limit (tostring (math.floor (/ PAGE-BYTES 1000)))})))
        (let [nodes (do (set ctx.budget budget)
                        (let [result (page-nodes ctx (md.parse text) width)] (set ctx.budget nil) result))
              ;; Das Inhaltsverzeichnis kostet je Überschrift 1 und 2 bis zu drei Elemente.
              count (+ ctx.counter (* 3 (length ctx.headings)))]
          (if (<= count budget)
              nodes
              (do (fresh)
                  ;; Abgebrochen: count ist nur die Zahl bis zum Abbruch (mehr als budget).
                  (set ctx.too-large {:elements count :budget budget})
                  (too-large-nodes ctx width (t :app.markdown.too_large_elements {:limit (tostring budget)}))))))))

;;; Oberfläche

(fn remove-page [s]
  (when (and s.viewport (engine.element? s.viewport)) (engine.remove-element s.viewport))
  (when (and s.toc (engine.element? s.toc)) (engine.remove-element s.toc))
  (when (and s.toc-line (engine.element? s.toc-line)) (engine.remove-element s.toc-line))
  (set s.toc nil)
  (set s.toc-line nil)
  (set s.toc-items nil)
  (set s.toc-of nil)
  (set s.viewport nil)
  (set s.column nil)
  (set s.bar-scroll nil))

(fn remove-ui [f]
  (let [s (state f)]
    (remove-page s)
    (when (and s.root (engine.element? s.root)) (engine.remove-element s.root))
    (set s.root nil)
    (set s.entry nil)
    (set s.doc nil)
    (set s.key nil)
    true))

(fn remember-offset [s]
  (when (and s.viewport (engine.element? s.viewport) s.path)
    (tset s.offsets s.path (or (engine.element-scroll-y s.viewport) 0))))

(fn scroll-to [s offset]
  (when (and s.viewport (engine.element? s.viewport))
    (engine.ui-layout)
    (let [(_ content-h) (engine.element-content s.viewport)
          (_ _ _ view-h) (engine.element-rect s.viewport)
          wanted (math.max 0 (math.min offset (math.max 0 (- (or content-h 0) view-h))))]
      (engine.set-element-scroll s.viewport 0 wanted)
      (when s.scroll (scrollbar.update s.scroll)))))

(fn scroll-to-anchor [s anchor]
  "Rollt die Überschrift mit dem Anker nach oben; liefert true, wenn es sie gibt."
  (var found nil)
  (each [_ h (ipairs (or s.headings [])) &until found]
    (when (= h.slug anchor) (set found h)))
  (when (and found s.viewport)
    (engine.ui-layout)
    (let [(_ vy) (engine.element-rect s.viewport)
          (_ hy) (engine.element-rect found.element)]
      (scroll-to s (+ (or (engine.element-scroll-y s.viewport) 0) (- hy vy (metrics.get :padding))))
      true)))

(fn toc-width [] (* TOC-CHARS (metrics.get :font-body)))

(fn toc-shown? [f w]
  "Ob das Inhaltsverzeichnis neben der Seite steht: nie im Rohtext, sonst nach der Wahl in der Leiste, ohne Wahl ab
  genug Breite."
  (let [s (state f)
        entry s.entry]
    (if (or (not entry) (raw? s entry)) false
        (not= s.toc-wanted nil) s.toc-wanted
        (>= (- w (metrics.get :scrollbar-width) (toc-width)) TOC-MIN-TEXT))))

(fn toc-nodes [ctx headings width]
  "Je Überschrift 1 und 2 eine Zeile (2 eingerückt), umbrochen, gedämpft; die aktuelle trägt die volle Textfarbe."
  (let [nodes []
        indent (metrics.get :padding)]
    (each [_ head (ipairs headings)]
      (when (<= head.level 2)
        (let [id (next-id ctx "toc")
              inner (- width (if (= head.level 2) indent 0))
              node [:text {:id id :text head.text :font ctx.fonts.body :size ctx.fonts.body-size :style :dim
                           :wrap true :width inner :pointer {:hit true :cursor :pointer}}]]
          (table.insert ctx.toc {:id id :slug head.slug})
          (table.insert nodes (if (= head.level 2)
                                  [:row {:id (next-id ctx "tr") :gap 0}
                                   [:spacer {:id (next-id ctx "s") :width indent :height 1}] node]
                                  node)))))
    nodes))

(fn mark-toc [s]
  "Hebt im Inhaltsverzeichnis die Überschrift hervor, unter der die Oberkante der Seite gerade steht (nur bei neuem
  Bildlauf, nicht je Schritt)."
  (when (and s.toc-items s.viewport (engine.element? s.viewport) (> (length s.toc-items) 0))
    (let [offset (or (engine.element-scroll-y s.viewport) 0)]
      (when (not= offset s.toc-offset)
        (set s.toc-offset offset)
        (let [(_ vy) (engine.element-rect s.viewport)
              limit (+ vy (* 2 (metrics.get :padding)) 1)]
          (var current nil)
          (each [_ item (ipairs s.toc-items)]
            (when (and item.heading (engine.element? item.heading))
              (let [(_ hy) (engine.element-rect item.heading)]
                (when (<= hy limit) (set current item)))))
          (when (not current) (set current (. s.toc-items 1)))
          (let [body (engine.style-role :body)
                dim (engine.style-role :dim)]
            (each [_ item (ipairs s.toc-items)]
              (when (engine.element? item.element)
                (engine.set-element-style item.element (if (= item current) body dim))))
            (set s.toc-current (and current current.slug))))))))

(fn build-page [f]
  "Setzt die Seite des aktiven Dokuments einmal: Spalte im Rollbereich, Leiste rechts. Merkt Anker, Links, Codeteile,
  Zellen und Überschriften für Klicks und Prüfungen."
  (let [s (state f)
        started (os.clock)
        ;; Belegt ohne die alte Seite (sie weicht gleich); ihre Zahl steht in s.elements.
        in-use (- (engine.element-count) (if (and s.viewport (engine.element? s.viewport)) (or s.elements 0) 0))
        entry s.entry
        (x y w h) (table.unpack (area-rect f))
        top (+ y (bar-height))
        pad (* 2 (metrics.get :padding))
        bar-w (metrics.get :scrollbar-width)
        toc-w (if (toc-shown? f w) (toc-width) 0)
        view-w (math.max 40 (- w bar-w toc-w))
        width (math.max 120 (math.min READ-WIDTH (- view-w (* 2 pad))))
        raw (raw? s entry)
        ctx {:prefix (.. "md" (+ s.build 1)) :counter 0 :fonts (fonts f) :link-color (link-color)
             :links [] :headings [] :code-ids [] :cells [] :tables 0 :code-blocks 0 :dim false :toc []
             :widths-cache (or s.widths-cache (do (set s.widths-cache {}) s.widths-cache))}
        text (session-lib.text entry)
        nodes (if raw
                  (raw-nodes ctx text width
                             (and entry.oversize (t :app.markdown.oversize {:lines (tostring entry.oversize.lines)})))
                  (page-or-notice ctx text width in-use))
        column [:column {:id (.. ctx.prefix ".column") :gap (+ (metrics.get :padding) (metrics.get :gap))
                         ;; Die Breite schließt den Innenrand ein; der Text bekommt genau `width`.
                         :width (+ width (* 2 pad))
                         :padding [pad pad pad (* 2 pad)]}]]
    (remove-page s)
    (set s.build (+ s.build 1))
    (local elements-before (engine.element-count))
    (each [_ node (ipairs nodes)] (table.insert column node))
    (let [ids {}]
      (set s.viewport (ui.build-under [:box {:id (.. ctx.prefix ".scroll") :layout :scroll :style :view
                                             :pointer {:hit true :wheel true}
                                             :rect [(+ x toc-w) top view-w (math.max 1 (- (+ y h) top))]}
                                       column]
                                      {:parent s.root :ids ids}))
      ;; Inhaltsverzeichnis: eigener Rollbereich links, rechts eine 1-dp-Linie zur Seite.
      (set s.toc-items [])
      (set s.toc-of {})
      (set s.toc-offset nil)
      (when (and (> toc-w 0) (not raw))
        (let [inner (- toc-w (* 2 (metrics.get :padding)))
              toc-column [:column {:id (.. ctx.prefix ".content") :gap (metrics.get :gap) :width toc-w
                                   :padding [(metrics.get :padding) pad (metrics.get :padding) pad]}]]
          (each [_ node (ipairs (toc-nodes ctx ctx.headings inner))] (table.insert toc-column node))
          (set s.toc (ui.build-under [:box {:id (.. ctx.prefix ".content-scroll") :layout :scroll :style :view
                                            :pointer {:hit true :wheel true}
                                            :rect [x top (- toc-w 1) (math.max 1 (- (+ y h) top))]}
                                      toc-column]
                                     {:parent s.root :ids ids}))
          (set s.toc-line (ui.build-under [:box {:style :separator
                                                 :rect [(+ x toc-w -1) top 1 (math.max 1 (- (+ y h) top))]}]
                                          {:parent s.root :ids {}}))
          (each [_ item (ipairs ctx.toc)]
            (let [element (. ids item.id)
                  heading (accumulate [found nil _ head (ipairs ctx.headings) &until found]
                            (when (= head.slug item.slug) (. ids head.id)))]
              (table.insert s.toc-items {:element element :slug item.slug :heading heading})
              (tset s.toc-of element item.slug)))
          (set s.toc-scroll (scrollbar.attach {:target s.toc :parent s.root}))))
      (set s.column (. ids (.. ctx.prefix ".column")))
      (set s.links (icollect [_ link (ipairs ctx.links)] {:element (. ids link.id) :href link.href}))
      (set s.link-of {})
      (each [_ link (ipairs s.links)] (tset s.link-of link.element link.href))
      (set s.headings (icollect [_ head (ipairs ctx.headings)]
                        {:element (. ids head.id) :level head.level :slug head.slug :size head.size}))
      (set s.code-elements (icollect [_ id (ipairs ctx.code-ids)] (. ids id)))
      (set s.cells (icollect [_ cell (ipairs ctx.cells)] {:element (. ids cell.id) :row cell.row :column cell.column}))
      (set s.tables ctx.tables)
      (set s.code-blocks ctx.code-blocks)
      ;; Was statt der Seite steht (für Prüfungen).
      (set s.too-large ctx.too-large)
      (set s.truncated ctx.truncated)
      ;; Zahl der Tabellen, deren Spalten anteilig gekürzt sind (dort darf Code abgeschnitten sein).
      (set s.squeezed ctx.squeezed)
      (set s.fonts ctx.fonts))
    (set s.scroll (scrollbar.attach {:target s.viewport :parent s.root}))
    (set s.width w)
    (set s.toc-w toc-w)
    (set s.path entry.path)
    (set s.doc entry.doc)
    (set s.revision entry.doc.revision)
    (set s.raw-shown raw)
    ;; Für Prüfungen: Zeit des Setzens (Prozessorzeit, ohne Layout) und Zahl der Elemente der Seite.
    (set s.build-ms (* 1000 (- (os.clock) started)))
    ;; Das Setzen einer großen Seite hinterlässt einige zehn MB Abfall (Knoten, Wortlisten); ohne Sammeln wuchs der
    ;; Lua-Heap über mehrere Seiten auf 400 MB, obwohl nur rund 16 MB lebten (gemessen).
    (when (or ctx.too-large ctx.truncated (> ctx.counter 2000)) (collectgarbage "collect"))
    (set s.elements (- (engine.element-count) elements-before))
    (if s.pending-anchor
        (do (when (not (scroll-to-anchor s s.pending-anchor)) (scroll-to s 0))
            (set s.pending-anchor nil))
        (scroll-to s (or (. s.offsets entry.path) 0)))
    s))

(fn place-bar [f]
  (let [s (state f)
        entry s.entry
        (x y w _) (table.unpack (area-rect f))
        bh (metrics.get :button-height)
        top (+ y (math.floor (/ (- (bar-height) bh) 2)))
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        size (metrics.get :font-body)
        bw (metrics.get :toolbar-button-width)
        ;; Symbolknöpfe der Leisten sind quadratisch und mittig (18 × 18, oben und unten 4 dp Luft).
        symbol-top (+ y (math.floor (/ (- (bar-height) bw) 2)))
        manual (and entry entry.manual)
        right-text (if (and manual (raw? s entry)) (t :app.markdown.rendered) (t :app.markdown.as_text))
        right-w (+ (engine.text-width right-text size (. f.fonts :body)) (* 2 pad))]
    (engine.set-element-rect s.root x y w (bar-height))
    (engine.set-element-rect s.bar x y w (bar-height))
    (engine.set-element-rect s.line x (+ y (bar-height) -1) w 1)
    (engine.set-element-rect (. s.buttons :back :root) (+ x pad) symbol-top bw bw)
    (basic.set-enabled (. s.buttons :back) (and entry entry.back (> (length entry.back) 0) true))
    (basic.set-text (. s.buttons :text) right-text)
    ;; Ein zu großes Textdokument hat keine andere Ansicht (weder gerendert noch Skripteditor).
    (engine.set-element-hidden (. s.buttons :text :root) (oversize? entry))
    (engine.set-element-rect (. s.buttons :text :root) (- (+ x w) pad right-w) top right-w bh)
    (let [toc-text (t :app.markdown.contents)
          toc-w (+ (engine.text-width toc-text size (. f.fonts :body)) (* 2 pad))
          raw (raw? s entry)]
      (engine.set-element-rect (. s.buttons :toc :root) (+ x pad bw gap) top toc-w bh)
      (engine.set-element-hidden (. s.buttons :toc :root) (= true raw))
      (basic.set-selected (. s.buttons :toc) (toc-shown? f w)))
    (let [title-x (+ x pad bw gap (if (raw? s entry) 0
                                      (+ (engine.text-width (t :app.markdown.contents) size (. f.fonts :body))
                                         (* 2 pad) gap)))]
      (basic.set-text s.title (.. (or (and entry entry.path) "")
                                  (if (and entry entry.read-only) (.. " · " (t :app.markdown.read_only)) "")))
      (basic.set-rect s.title title-x top (math.max 1 (- (+ x w) pad right-w gap title-x)) bh))))

(fn build-ui [f]
  (let [s (state f)
        (x y w _) (table.unpack (area-rect f))]
    (remove-ui f)
    (set s.code-version app-callbacks)
    (set s.root (ui.build-under [:free {:id "markdown.root" :rect [x y w (bar-height)]}]
                                {:parent (. f.pane-ids :view) :ids {}}))
    (set s.bar (ui.build-under [:box {:style :toolbar :rect [x y w (bar-height)]}] {:parent s.root :ids {}}))
    (set s.line (ui.build-under [:box {:style :separator :rect [x y w 1]}] {:parent s.root :ids {}}))
    (set s.buttons
         {:back (basic.button {:parent s.root :rect [0 0 24 24] :text "" :symbol "arrow-left"
                               :symbol-size (metrics.get :icon-size) :on-click "markdown-button"})
          :text (basic.button {:parent s.root :rect [0 0 40 24] :text (t :app.markdown.as_text)
                               :on-click "markdown-button"})
          ;; Inhaltsverzeichnis ein/aus (gewählt, solange es steht), auch bei schmaler Fläche.
          :toc (basic.toggle {:parent s.root :rect [0 0 40 24] :text (t :app.markdown.contents)
                              :on-change "markdown-button"})})
    (set (. s.buttons :toc :markdown-button) :toc)
    (window-bar.flat-style (. s.buttons :toc))
    (ui.note-name (. s.buttons :toc :root) "markdown.content")
    (set (. s.buttons :back :markdown-button) :back)
    (set (. s.buttons :text :markdown-button) :text)
    (window-bar.flat-style (. s.buttons :back))
    (window-bar.flat-style (. s.buttons :text))
    (set s.title (basic.label {:parent s.root :rect [0 0 40 20] :text "" :role :dim :elide true}))
    s))

(fn text-width-of [w toc-w]
  "Breite des Texts bei einer Fläche w und einem Inhaltsverzeichnis der Breite toc-w (dieselbe Rechnung wie build-page)."
  (let [pad (* 2 (metrics.get :padding))
        view-w (math.max 40 (- w (metrics.get :scrollbar-width) (or toc-w 0)))]
    (math.max 120 (math.min READ-WIDTH (- view-w (* 2 pad))))))

(fn page-key [f entry]
  "Was die Seite bestimmt: Dokument, Revision, Textbreite, Rohtext, Thema (Linkfarbe und Schrift wechseln mit ihm).
  Eine breitere Fläche über der Lesebreite ändert die Textbreite nicht und setzt nichts neu."
  (let [s (state f)
        (_ _ w _) (table.unpack (area-rect f))]
    [entry.doc entry.doc.revision (text-width-of w (if (toc-shown? f w) (toc-width) 0)) (raw? s entry)
     (widgets-theme.ring-color) (. f.fonts :body) (engine.ui-scale) (toc-shown? f w)]))

;; Ändert sich nur die Breite (Teiler ziehen, Fenster), wird erst neu gesetzt, wenn sie so viele Schritte ruht: Das
;; Setzen einer langen Seite kostet im Release rund 0,2 s, je Ziehschritt wäre das ein Ruckeln.
(local SETTLE-STEPS 8)

(fn only-width? [a b]
  (and a b (= (. a 1) (. b 1)) (= (. a 2) (. b 2)) (= (. a 4) (. b 4)) (= (. a 5) (. b 5)) (= (. a 6) (. b 6))
       (= (. a 7) (. b 7)) (= (. a 8) (. b 8))))

(fn same? [a b]
  (var same (and a b (= (length a) (length b))))
  (when same (for [i 1 (length a)] (when (not= (. a i) (. b i)) (set same false))))
  same)

;;; Lebenszyklus

(fn leave [f]
  (let [s (state f)]
    (when (and s.root (not (active-entry f)))
      (remember-offset s)
      (remove-ui f))))

(fn sync [f]
  "Je Schritt: Seite bauen, wenn das aktive Dokument eine Vorschau ist und sich etwas geändert hat; sonst nur die Lage
  bei neuer Fläche. Ein ruhender Bereich (Werkzeugreiter, Ansicht aus) versteckt die Seite."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (when (or (not s.root) (not (engine.element? s.root)) (not= s.code-version app-callbacks))
        (build-ui f))
      (set s.entry entry)
      (let [key (page-key f entry)
            area (area-rect f)]
        (if (same? key s.key)
            (set s.width-since nil)
            (and (only-width? key s.key) s.viewport (engine.element? s.viewport))
            ;; Nur die Breite: warten, bis sie ruht (die alte Seite bleibt so lange stehen, beschnitten).
            (let [now (engine.step-number)]
              (if (not (and s.width-since (= s.width-wanted (. key 3))))
                  (do (set s.width-since now) (set s.width-wanted (. key 3)))
                  (when (>= (- now s.width-since) SETTLE-STEPS)
                    (remember-offset s)
                    (set s.key key)
                    (set s.width-since nil)
                    (build-page f)
                    (set s.area nil))))
            (do
              (when (not= s.path entry.path) (remember-offset s))
              (set s.key key)
              (set s.width-since nil)
              (build-page f)
              (set s.area nil)))
        (when (not (same? area s.area))
          (set s.area area)
          (place-bar f)
          (let [(x y w h) (table.unpack area)
                top (+ y (bar-height))
                toc-w (or s.toc-w 0)
                view-w (math.max 40 (- w (metrics.get :scrollbar-width) toc-w))]
            (when s.viewport
              (engine.set-element-rect s.viewport (+ x toc-w) top view-w (math.max 1 (- (+ y h) top))))
            (when (and s.toc (engine.element? s.toc))
              (engine.set-element-rect s.toc x top (- toc-w 1) (math.max 1 (- (+ y h) top)))
              (engine.set-element-rect s.toc-line (+ x toc-w -1) top 1 (math.max 1 (- (+ y h) top)))))))
      (mark-toc s)
      (let [rest (resting? f)]
        (when (not= s.hidden rest)
          (set s.hidden rest)
          (engine.set-element-hidden s.root rest)))))
  true)

(fn open-page [f from path anchor back]
  "Öffnet eine Seite im Reiter von from: neuer Eintrag vor dem alten, der alte schließt (sauber). Handbuchseiten
  liest die Asset-Suche (Projekt → Anwendung → Engine), Seiten des Projekts das Projekt."
  (let [s (state f)
        resolver (if from.manual engine.asset-file nil)
        (entry cause) (session-lib.open f.session path nil resolver)]
    (if (not entry)
        (message (t :app.markdown.not_found {:path path :cause (tostring (or cause ""))}))
        (do
          (remember-offset s)
          (set entry.preview true)
          (set entry.manual from.manual)
          (set entry.read-only from.read-only)
          (when (not= entry from)
            (set entry.back back)
            (session-lib.move f.session entry from)
            (when (not (session-lib.dirty? from)) (session-lib.close f.session from)))
          (set s.pending-anchor anchor)
          (when (and anchor (= entry from)) (scroll-to-anchor s anchor))
          (set f.revision (+ f.revision 1))
          entry))))

(fn follow-link [f href]
  (let [s (state f)
        from s.entry]
    (when from
      (let [(path anchor external) (md.resolve from.path href)]
        (if external
            (message (t :app.markdown.external {:url external}))
            (and (not path) anchor)
            (scroll-to-anchor s anchor)
            (not (markdown-path? path))
            (message (t :app.markdown.not_markdown {:path (tostring path)}))
            (let [back (icollect [_ p (ipairs (or from.back []))] p)]
              (table.insert back from.path)
              (open-page f from path anchor back)))))))

(fn go-back [f]
  (let [s (state f)
        from s.entry
        back (and from from.back)]
    (when (and back (> (length back) 0))
      (let [rest (icollect [i p (ipairs back)] (when (< i (length back)) p))]
        (open-page f from (. back (length back)) nil rest)))))

(fn step [f]
  "Je Schritt nach ui.step: Klick auf einen Link (linke Taste) folgt ihm; die Lage des Bildlaufs wird je Pfad gemerkt."
  (let [s (state f)]
    (when (and s.root s.link-of (active-entry f))
      (var target nil)
      (for [index 1 (engine.ui-event-count) &until target]
        (let [(kind element _related button) (engine.ui-event index)]
          (when (and (= kind :click) (= button 1) element (. s.link-of element))
            (set target (. s.link-of element)))
          (when (and (= kind :click) (= button 1) element s.toc-of (. s.toc-of element))
            (set target (.. "#" (. s.toc-of element))))))
      (when target (follow-link f target))))
  true)

(fn press-button [f id]
  (let [s (state f)
        entry s.entry]
    (when entry
      (case id
        :toc (let [(_ _ w _) (table.unpack (area-rect f))]
               (set s.toc-wanted (not (toc-shown? f w)))
               (set s.area nil))
        :back (go-back f)
        :text (if (oversize? entry) nil
                  entry.manual
                  ;; Handbuch: Rohtext in derselben Ansicht, weiter nur lesbar.
                  (do (remember-offset s)
                      (tset s.raw entry.path (not (. s.raw entry.path)))
                      (set s.area nil))
                  ;; Eigene Datei des Projekts: zurück in den Skripteditor.
                  (do (remember-offset s) (set entry.preview nil))))
      (set f.revision (+ f.revision 1)))))

;;; Einstiege

(fn open-manual [f path]
  "Öffnet eine Handbuchseite als Nur-Lese-Reiter mit gerendertem Markdown. Liefert den Eintrag oder nil und die Ursache."
  (let [(entry cause) (and f.session (session-lib.open f.session path nil engine.asset-file))]
    (when entry
      (set entry.preview true)
      (set entry.manual true)
      (set entry.read-only true)
      (set f.revision (+ f.revision 1)))
    (values entry cause)))

(fn preview-button [f editor entry]
  "„Vorschau“ in der Leiste des Skripteditors einer `.md`-Datei, hinter dem Suchknopf; verborgen bei offener Suche."
  (when (and editor entry (markdown-path? entry.path) editor.buttons (. editor.buttons :search))
    (when (not (and editor.md-preview (engine.element? (. editor.md-preview :root))))
      (set editor.md-preview (basic.button {:parent editor.root :rect [0 0 40 24] :text (t :app.markdown.preview)
                                            :on-click "markdown-preview"}))
      (set editor.md-preview.markdown-path entry.path)
      (window-bar.flat-style editor.md-preview))
    (let [(sx sy sw sh) (engine.element-rect (. editor.buttons :search :root))
          text (t :app.markdown.preview)
          w (+ (engine.text-width text (metrics.get :font-body) (. f.fonts :body)) (* 2 (metrics.get :padding)))
          key [sx sy sw sh (= true editor.search-open)]
          old editor.md-preview-key]
      (when (not (same? key old))
        (set editor.md-preview-key key)
        (engine.set-element-rect editor.md-preview.root (+ sx sw (metrics.get :gap)) sy w sh)
        (engine.set-element-hidden editor.md-preview.root (= true editor.search-open))))))

(fn install [callbacks frame-state]
  (set frame-fn frame-state)
  (tset callbacks "markdown-button" (fn [widget _action] (press-button (frame) widget.markdown-button)))
  (tset callbacks "markdown-preview"
        (fn [widget _action]
          (let [f (frame)
                entry (and f.session (session-lib.find-entry f.session widget.markdown-path))]
            (when entry
              ((. (require :editor_code) :finish) f)
              (set entry.preview true)
              (set f.revision (+ f.revision 1))))))
  callbacks)

{: state : leave : sync : step : open-manual : preview-button : follow-link : go-back : press-button
 :install-callbacks install :remove remove-ui : active-entry : markdown-path? : oversize?}
