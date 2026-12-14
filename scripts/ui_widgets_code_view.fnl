;; Skripteditor, Ansicht: Zeilen und Teile des Lexers, Markierungen, Gitter anlegen und neu zeichnen, Bildlauf mit
;; Nachgleiten, Rollbalken, Rad, Treffer im Gitter, Blinken der Marke. Ausgelagert aus ui_widgets_code.fnl (Grenze der
;; lokalen Namen); bindet ui_widgets_code nicht ein. Alles arbeitet am Eintrag `editor`; Zustand des Moduls in engine.state (store).
;;
;;   (local view (require :ui_widgets_code_view))
;;   (view.reveal editor) (view.fit-bars editor) (view.glide-step editor) (view.store)
(local engine (require :engine))
(local cells-view (require :ui_widgets_code_cells))
(local model (require :ui_widgets_code_model))
(local fennel-lexer (require :fennel_lexer))
(local scrollbar (require :ui_widgets_scrollbar))
(local rect-source (require :ui_widgets_rect))
(local metrics (require :ui_metrics))

(local BLINK 30)
(local MAX-ROWS 65536)
(local MAX-COLUMNS 1024)
;; Zellgrenze eines Rasters (ui_cells.fnl): Zeilen mal Spalten. Ein langer Text mit breiten Zeilen (12.800 Zeilen,
;; 1 MB) überschritte sie beim Anlegen, und der Editor bräche mit „ui: höchstens 1.048.576 Zellen“ ab. Deshalb bekommt
;; das Gitter höchstens so viele Spalten, wie die Grenze bei dieser Zeilenzahl zulässt (`grid-shape`); `fits?` sagt beim Öffnen, ob die Zeilen ins Gitter passen (sonst zeigt der Editor den Text nur
;; lesbar, editor_markdown.fnl).
(local MAX-CELLS 1048576)
(local ROW-RESERVE 64)
;; Ab dieser Textgröße (Bytes oder Zeilen) sammelt der Editor nach dem Zeichnen den Lua-Abfall (settle-garbage).
(local LARGE-TEXT 262144)
(local LARGE-LINES 20000)

(fn store []
  (when (not engine.state.ui-widgets-code)
    (set engine.state.ui-widgets-code {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-code)

;; --- Text, Zeilen und Markierungen ---

(fn line-array [document]
  (let [lines []]
    (each [_ line (ipairs document.lines)] (table.insert lines line.value))
    lines))

(fn reindex [editor]
  "Zerlegt den Text neu (nur bei Änderung) und führt die Zeilen nach. Ohne Hervorhebung (Textdokumente, die kein Fennel
  sind) bekommt jede Zeile einen Teil :plain."
  (let [tokenize (case editor.lexer
                   :plain fennel-lexer.tokenize-plain
                   _ fennel-lexer.tokenize-fennel)]
    (when (tokenize editor.tokens editor.text)
      (set editor.starts (model.line-starts editor.text))
      (set editor.lines (line-array editor.tokens)))))

(fn marks [editor]
  "Menge der Zeilen mit Marke oder Auswahl (Zeile → wahr)."
  (let [result {}]
    (tset result (model.line-of editor.starts editor.caret) true)
    (let [(low high) (model.selection-bounds editor.anchor editor.caret)]
      (when (< low high)
        (for [line (model.line-of editor.starts low) (model.line-of editor.starts high)]
          (tset result line true))))
    result))

(fn match-lines [editor]
  "Menge der Zeilen mit Suchtreffern."
  (let [result {}]
    (each [_ entry (ipairs editor.matches)]
      (let [first (model.line-of editor.starts (. entry 1))
            last (model.line-of editor.starts (math.max (. entry 1) (- (. entry 2) 1)))]
        (for [line first last] (tset result line true))))
    result))

(fn longest-line [lines tab]
  (var longest 0)
  (each [_ line (ipairs lines)]
    (let [width (model.width line tab)]
      (when (> width longest) (set longest width))))
  longest)

;; --- Ansicht: Größe, Zeichnen, Rollen ---

;; Vorwärts: Rollbalken (unten); rebuild legt das Gitter neu an und hängt sie neu an.
(var attach-bars-fn nil)
(var fit-bars-fn nil)

(fn grid-shape [line-count longest]
  "Zeilen und Spalten des Gitters für line-count Zeilen und die längste Zeile (Anzeigespalten): Zeilen mit einem Vorrat
  von ROW-RESERVE (das Gitter wächst nicht mit jeder neuen Zeile), mindestens 64 × 64, höchstens MAX-ROWS × MAX-COLUMNS
  und zusammen höchstens MAX-CELLS: Die Spalten weichen (längere Zeilen werden am Rand abgeschnitten, bleiben aber
  bearbeitbar)."
  (let [rows (math.min MAX-ROWS (math.max 64 (+ line-count 1 ROW-RESERVE)))
        wanted (math.min MAX-COLUMNS (math.max 64 (+ longest 2)))]
    (values rows (math.min wanted (math.floor (/ MAX-CELLS rows))))))

(fn fits? [text]
  "Ob ein Text nach seiner Zeilenzahl ins Gitter passt (höchstens MAX-ROWS - 1 Zeilen); dazu die Zeilenzahl, gezählt
  wie die Statuszeile (ein Zeilenende am Schluss beginnt keine weitere; im Gitter steht dort die leere Zeile
  MAX-ROWS). Für die Entscheidung beim Öffnen (editor_markdown.fnl): Breite Zeilen zählen nicht (die Spalten weichen),
  und es wird je Text nur gezählt, nichts zerlegt."
  (let [text (or text "")
        ends (select 2 (string.gsub text "\n" ""))
        count (if (= "\n" (string.sub text -1)) ends (+ ends 1))]
    (values (< count MAX-ROWS) count)))

(fn settle-garbage [editor]
  "Sammelt nach dem Zeichnen eines großen Texts den Lua-Abfall (je Zeichen Tabellen aus model.walk). Ohne Sammeln
  stieg der Editor beim Öffnen und Tippen in Texten um 1 MB über 1 GB (gemessen); lebend bleiben
  einige zehn MB, ein Sammeln kostet einige zehn Millisekunden."
  (when (or (> (length (or editor.text "")) LARGE-TEXT) (> (length editor.lines) LARGE-LINES))
    (collectgarbage "collect")))

(fn rebuild [editor]
  "Legt die Gitter mit größeren Maßen neu an (mehr Zeilen oder Spalten) und zeichnet alles."
  (let [(rows columns) (grid-shape (length editor.lines) (longest-line editor.lines editor.tab))
        focused (= (engine.focused-element) editor.view.grid)]
    (cells-view.remove editor.view)
    (set editor.view (cells-view.create {:parent editor.root :rect editor.code-rect
                                         :font editor.font :size editor.size :rows rows
                                         :columns columns :advance editor.advance
                                         :row-height editor.row-height}))
    (set editor.view.editor editor)
    (set editor.longest (longest-line editor.lines editor.tab))
    (set editor.marked {})
    (set editor.match-lines {})
    (cells-view.render-range editor.view 1 rows)
    (when attach-bars-fn
      (set editor.grid-size nil)
      (fit-bars-fn editor)
      (attach-bars-fn editor))
    (when focused (engine.focus-element editor.view.grid))
    ;; Nach dem Neuzeichnen aller Zeilen, nicht je Tastendruck (sonst ein volles Sammeln je Taste).
    (settle-garbage editor)))

(fn ensure-capacity [editor]
  "Legt das Gitter neu an, wenn die Zeilenzahl die Zeilen des Gitters übersteigt (und das Gitter noch wachsen kann);
  liefert dann true (das Gitter ist schon ganz gezeichnet)."
  (when (and (> (+ (length editor.lines) 1) editor.view.rows) (< editor.view.rows MAX-ROWS))
    (rebuild editor)
    true))

(fn widen [editor]
  "Legt das Gitter neu an, wenn die längste Zeile breiter ist als das Gitter und es noch breiter werden darf."
  (let [(_ columns) (grid-shape (length editor.lines) editor.longest)]
    (when (> columns editor.view.code-columns) (rebuild editor))))

(fn render-change [editor old-lines old-marks old-matches]
  "Zeichnet nach einer Textänderung die geänderten und markierten Zeilen neu."
  (let [new-marks (marks editor)
        new-matches (match-lines editor)
        lines {}]
    (let [first (model.first-difference old-lines editor.lines)
          last (model.last-difference old-lines editor.lines)]
      (when (> first 0)
        (for [line first last] (tset lines line true))
        ;; War eine geänderte alte Zeile so breit wie die längste, wird die Breite neu gerechnet (sie kann schrumpfen;
        ;; sonst bliebe der waagrechte Balken nach dem Löschen der langen Zeile stehen). Nur dann über alle Zeilen;
        ;; sonst wächst sie mit den geänderten Zeilen.
        (var shrink false)
        (for [line first (math.min last (length old-lines)) &until shrink]
          (when (>= (+ 1 (model.width (. old-lines line) editor.tab)) editor.longest)
            (set shrink true)))
        (when shrink (set editor.longest (longest-line editor.lines editor.tab)))))
    (each [line _ (pairs old-marks)] (tset lines line true))
    (each [line _ (pairs new-marks)] (tset lines line true))
    (each [line _ (pairs old-matches)] (tset lines line true))
    (each [line _ (pairs new-matches)] (tset lines line true))
    (when (< (length editor.lines) (length old-lines))
      (cells-view.clear-range editor.view (+ (length editor.lines) 1) (length old-lines)))
    (cells-view.render-set editor.view lines)
    (let [widest (cells-view.widest editor.view lines)]
      (when (> widest editor.longest) (set editor.longest widest)))
    (set editor.marked new-marks)
    (set editor.match-lines new-matches)))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

;; --- Bildlauf in Pixeln mit kurzem Nachgleiten ---
;; Das Zellraster kennt einen Versatz in Einheiten. Das Rad sammelt feine Deltas (Touchpad) in einem Zielversatz, und
;; der Versatz gleitet in GLIDE-TICKS Schritten dorthin (6 × 1/60 s = 100 ms, wie smoothScrolling in VS Code). Am Halt
;; liegt er auf ganzen Bildpunkten, damit der Text scharf bleibt (keine halben Zeilen); die zeitliche Glättung
;; betrifft nur den Versatz, nicht das Bild. Solange geglitten wird, fordert der Editor ein Bild an (`request-redraw`
;; im on-demand-Betrieb); ohne Änderung bleibt es beim Zeichnen nur bei Änderung.
(local GLIDE-TICKS 6)

(fn snap-y [value]
  "Versatz auf ganze Bildpunkte abgerundet (in der Einheit der Oberfläche: dp geteilt durch die Skalierung)."
  (let [scale (math.max 1e-6 (unit-scale))]
    (/ (math.floor (* (math.max 0 value) scale)) scale)))

;; --- Rollbalken ---
;; Die gemeinsame Leiste der GUI (`ui_widgets_scrollbar`, wie Konsole, Inspektor, Fokusansicht) steht rechts neben dem
;; Quelltext und, wenn Zeilen breiter sind als das Feld, unter ihm (`:axis :x`). Der Inhalt ist der Text, nicht das
;; angelegte Gitter (mindestens 64 Zeilen): Eine kurze Datei zeigt keinen Balken und rollt nicht in leere Zeilen. Das
;; Gitter rückt um die Breite eines sichtbaren Balkens ein (der Text liegt nie darunter); `fit-bars` rechnet das nur
;; bei Änderung von Zeilen, längster Zeile oder Fläche, nicht je Schritt.

(fn bar-size [] (metrics.get :scrollbar-width))

(fn content-height [editor] (* (length editor.lines) editor.row-height))

(fn content-width [editor]
  "Breite der längsten Zeile samt Platz für die Marke dahinter (eine Spalte)."
  (* (+ (or editor.longest 0) 1) editor.advance))

(fn grid-size [editor]
  "Breite und Höhe des Quelltextgitters (ohne Zeilennummern und Balken), wie `fit-bars` sie zuletzt gesetzt hat."
  (if editor.grid-size
      (values (. editor.grid-size 1) (. editor.grid-size 2))
      (let [(_ _ w h) (engine.element-rect editor.view.grid)] (values w h))))

(fn max-scroll-y [editor]
  "Größter senkrechter Versatz: Textzeilen minus Fläche. Die Engine klemmt am angelegten Gitter (mindestens 64 Zeilen);
  sonst rollte das Rad eine kurze Datei in leere Zeilen."
  (let [(_ h) (grid-size editor)]
    (math.max 0 (- (content-height editor) h))))

(fn max-scroll-x [editor]
  (let [(w _) (grid-size editor)]
    (math.max 0 (- (content-width editor) w))))

(fn fit-bars [editor]
  "Setzt das Gitter in die Fläche des Codes und lässt Platz für die Balken, die der Text braucht: senkrecht, wenn die
  Zeilen höher sind als die Fläche, waagrecht, wenn die längste Zeile breiter ist; der eine kann den anderen nötig
  machen. Klemmt den Bildlauf auf den Text (nach dem Löschen von Zeilen). Setzt Rechtecke nur bei Änderung."
  (when (and editor.view editor.code-rect)
    (let [(x y w h) (table.unpack editor.code-rect)
          gutter (* editor.view.gutter-columns editor.view.advance)
          bw (bar-size)
          text-w (- w gutter)
          tall0 (> (content-height editor) h)
          wide (> (content-width editor) (- text-w (if tall0 bw 0)))
          tall (or tall0 (and wide (> (content-height editor) (- h bw))))
          wide (or wide (and tall (> (content-width editor) (- text-w bw))))
          view-w (math.max (+ gutter 1) (- w (if tall bw 0)))
          view-h (math.max 1 (- h (if wide bw 0)))
          rect [x y view-w view-h]
          old editor.view-rect]
      (when (or (not old) (not= (. old 1) x) (not= (. old 2) y) (not= (. old 3) view-w) (not= (. old 4) view-h)
                (not= editor.fitted-view editor.view))
        (set editor.view-rect rect)
        (set editor.fitted-view editor.view)
        (cells-view.set-rect editor.view rect)
        (rect-source.forget-element editor.view.grid)
        (rect-source.forget-element editor.view.gutter)
        (when (and editor.gutter-wheel (engine.element? editor.gutter-wheel))
          (engine.set-element-rect editor.gutter-wheel (+ x 4) y (math.max 1 (- gutter 4)) view-h))
        ;; Unter der Nummernspalte, neben dem waagrechten Balken: die Fläche der Nummern fortsetzen.
        (when (and editor.gutter-patch (engine.element? editor.gutter-patch))
          (engine.set-element-hidden editor.gutter-patch (not wide))
          (engine.set-element-rect editor.gutter-patch x (+ y view-h) gutter (math.max 1 (- h view-h)))))
      (set editor.grid-size [(math.max 1 (- view-w gutter)) view-h])
      (let [sx (cells-view.scroll-x editor.view)
            sy (cells-view.scroll-y editor.view)
            mx (max-scroll-x editor)
            my (max-scroll-y editor)]
        (when (or (> sx mx) (> sy my))
          (cells-view.scroll editor.view (math.min sx mx) (math.min sy my))))))
  editor)

(fn cancel-glide [editor]
  (set editor.glide nil)
  (set editor.scroll-target nil))

(fn scroll-by [editor delta]
  "Merkt ein Raddelta in Pixeln (fein, auch Bruchteile) als neuen Zielversatz und beginnt das Nachgleiten dort."
  (let [current (cells-view.scroll-y editor.view)
        target (math.max 0 (math.min (max-scroll-y editor)
                                     (+ (or editor.scroll-target current) delta)))]
    (if (= target current)
        ;; Am Rand oder ohne Wirkung: kein Nachgleiten, keine Bilder ohne Änderung; ein angebrochener Versatz
        ;; kommt auf einen ganzen Bildpunkt.
        (do
          (cancel-glide editor)
          (let [fixed (snap-y current)]
            (when (not= fixed current)
              (cells-view.scroll editor.view (cells-view.scroll-x editor.view) fixed)
              (engine.request-redraw))))
        (do
          (set editor.scroll-target target)
          (set editor.glide {:from current :to target :ticks 0})
          (engine.request-redraw)))
    target))

(fn glide-step [editor]
  "Rückt den Versatz einen Schritt zum Ziel (Ease-out); am Ende genau auf einem ganzen Bildpunkt."
  (let [glide editor.glide]
    (when glide
      (set glide.ticks (+ glide.ticks 1))
      (let [t (math.min 1 (/ glide.ticks GLIDE-TICKS))
            eased (+ glide.from (* (- glide.to glide.from) (- 1 (^ (- 1 t) 3))))]
        (cells-view.scroll editor.view (cells-view.scroll-x editor.view)
                           (if (>= t 1) (snap-y glide.to) eased))
        (when (>= t 1)
          (cancel-glide editor)
          ;; Die Engine klemmt am Inhalt; den erreichten Stand noch einmal auf ganze Bildpunkte setzen.
          (cells-view.scroll editor.view (cells-view.scroll-x editor.view)
                             (snap-y (cells-view.scroll-y editor.view))))
        (engine.request-redraw)))))

(fn attach-bars [editor]
  "Hängt die beiden Leisten an das Quelltextgitter (neu nach `rebuild`, das das Gitter neu anlegt). Der Griff steht
  stets im deutlichen Zustand (`:always`: in Ruhe wäre er im hellen Thema nicht zu sehen; der Platz ist ohnehin
  reserviert). Das Gitter nimmt das Rad selbst (Nachgleiten), die Leisten nur Ziehen und Klick in die Bahn. Die Anschlüsse lesen die Größe aus
  `fit-bars` (keine Rechteckabfrage je Schritt); Closures entstehen hier einmal, nicht je Schritt."
  (scrollbar.detach editor.vbar)
  (scrollbar.detach editor.hbar)
  (let [bw (bar-size)]
    (set editor.vbar
         (scrollbar.attach {:target editor.view.grid :parent editor.root :bar-width bw :wheel false
                            :always true
                            :maximum (fn [_] (max-scroll-y editor))
                            :offset (fn [_] (cells-view.scroll-y editor.view))
                            :set-offset (fn [_ value]
                                          ;; Ein Zug am Griff beendet das Nachgleiten des Rads; ganze Bildpunkte.
                                          (cancel-glide editor)
                                          (cells-view.scroll editor.view (cells-view.scroll-x editor.view)
                                                             (snap-y value))
                                          (engine.request-redraw))}))
    (set editor.hbar
         (scrollbar.attach {:target editor.view.grid :parent editor.root :bar-width bw :wheel false :axis :x
                            :always true
                            :maximum (fn [_] (max-scroll-x editor))
                            :offset (fn [_] (cells-view.scroll-x editor.view))
                            :set-offset (fn [_ value]
                                          (cells-view.scroll editor.view (snap-y value)
                                                             (cells-view.scroll-y editor.view))
                                          (engine.request-redraw))})))
  editor)

(set attach-bars-fn attach-bars)
(set fit-bars-fn fit-bars)

(fn reveal [editor]
  (let [line (model.line-of editor.starts editor.caret)]
    ;; Eine Marke, die sich bewegt, beendet das Nachgleiten: Der Versatz springt an die Marke (scharf).
    (cancel-glide editor)
    (cells-view.scroll-to editor.view line
                          (model.display-column (or (. editor.lines line) "")
                                                (- editor.caret (. editor.starts line)) editor.tab))))

(fn render-marks-change [editor old-marks]
  (let [new-marks (marks editor)
        lines {}]
    (each [line _ (pairs old-marks)] (tset lines line true))
    (each [line _ (pairs new-marks)] (tset lines line true))
    (cells-view.render-set editor.view lines)
    (set editor.marked new-marks)))

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn caret-from-point [editor x y]
  (let [(line offset) (cells-view.hit editor.view x y)]
    (when line (+ (. editor.starts line) offset))))

(fn wheel-target? [editor target]
  "Ob ein Radereignis den Text rollt: über dem Quelltext, der Nummernspalte oder einem der beiden Balken."
  (and target
       (or (inside? target editor.view.grid) (= target editor.gutter-wheel)
           (and editor.vbar (or (= target editor.vbar.track) (= target editor.vbar.thumb)))
           (and editor.hbar (or (= target editor.hbar.track) (= target editor.hbar.thumb))))))

(fn scroll-x-by [editor delta]
  "Rollt waagrecht um delta (sofort, auf ganze Bildpunkte, geklemmt an die längste Zeile)."
  (let [current (cells-view.scroll-x editor.view)
        wanted (snap-y (math.max 0 (math.min (max-scroll-x editor) (+ current delta))))]
    (when (not= wanted current)
      (cells-view.scroll editor.view wanted (cells-view.scroll-y editor.view))
      (when editor.hbar (scrollbar.touch editor.hbar))
      (engine.request-redraw))))

(fn wheel [editor wx wy]
  "Rad: senkrecht drei Zeilen je volle Raste mit Nachgleiten (feine Deltas des Touchpads zählen mit); das waagrechte
  Rad und Umschalt+Rad rollen waagrecht um dasselbe Maß (wie Godot und VS Code). Den Griff
  zeigt die Leiste beim Rollen selbst deutlich."
  (let [shift (or (engine.key-down? :lshift) (engine.key-down? :rshift))
        wx (or wx 0)
        wy (or wy 0)]
    (if (not= wx 0)
        (scroll-x-by editor (* 3 editor.row-height wx))
        (and shift (not= wy 0))
        (scroll-x-by editor (* -3 editor.row-height wy))
        (not= wy 0)
        (scroll-by editor (* -3 editor.row-height wy)))))

(fn blink [editor step-number]
  (let [visible (= 0 (% (math.floor (/ step-number BLINK)) 2))
        grid editor.view.grid]
    (when (and (= (engine.focused-element) grid) (not= visible editor.caret-visible))
      (set editor.caret-visible visible)
      (let [lines {}]
        (tset lines (model.line-of editor.starts editor.caret) true)
        (cells-view.render-set editor.view lines)))))


{:attach-bars attach-bars :blink blink :cancel-glide cancel-glide :caret-from-point caret-from-point
 :ensure-capacity ensure-capacity :fit-bars fit-bars :fits? fits? :grid-shape grid-shape :glide-step glide-step :inside? inside?
 :longest-line longest-line :marks marks :match-lines match-lines :rebuild rebuild :reindex reindex
 :render-change render-change :render-marks-change render-marks-change :reveal reveal :settle-garbage settle-garbage
 :snap-y snap-y :store store :unit-scale unit-scale :widen widen :wheel wheel :wheel-target? wheel-target?}
