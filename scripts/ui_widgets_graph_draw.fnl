;; Zeichnen der Knotenfläche (ui_widgets_graph.fnl). Sechs Zeichnungen übereinander im selben Rollbereich:
;; Rahmen der Gruppen, ruhende Kabel, bewegte Kabel, ruhende Knoten, bewegte Knoten, Überlagerung (Hervorheben, Gummikabel,
;; Auswahlrechteck). Aufgenommen wird nur nach einer Änderung: Verschieben ist Uniform, ein Zug nimmt nur die bewegten Teile
;; neu auf, ein Überfahren nur die Überlagerung. Die Lagen rechnet das Modell, hier steht nur, wie es aussieht.
(local engine (require :engine))
(local model (require :ui_graph_model))
(local metrics (require :ui_metrics))
(local widgets-theme (require :ui_widgets_theme))

(local DEFAULT-COLORS
  {:node [0.09 0.09 0.1 1] :title [0.05 0.05 0.06 1] :border [0.2 0.2 0.2 1] :text [0.9 0.9 0.9 1]
   :title-text [0.9 0.9 0.9 1] :dim [0.5 0.5 0.5 1] :wire [0.5 0.5 0.5 1] :accent [0.21 0.52 0.89 1]
   :error [0.75 0.01 0.02 1]})
(local PORT-RADIUS 4)
;; Abklingzeit des Aufleuchtens eines genommenen Übergangs: 30 Schritte zu 1/60 s, also 0,5 s.
(local FLASH-STEPS 30)
(local RADIUS 3)
;; Schrift auf dem roten Titel eines Knotens mit :fault: reines Weiß, der Ton der Titelschrift wäre dort zu blass
;; (unter 4,5 : 1). :fault geht :error vor; ein reiner Fehlerknoten behält die Titelschrift des Themas.
(local FAULT-TITLE [1 1 1 1])

;; Ein wiederverwendetes Feld für die Punkte einer Kante: keine Tabelle je Kante und Aufnahme.
(local path [])

(fn colors-of [record]
  "Farben ausdrücklich oder aus dem Thema. Nach F5 ist der Modulzustand des Themas leer, bis es neu geladen ist; solange
  gilt, was die Fläche zuletzt sah (sonst wechselten die Farben mit einem Neuladen)."
  (let [themed (widgets-theme.graph-colors)]
    (when themed (set record.seen-colors themed))
    (or record.colors record.seen-colors DEFAULT-COLORS)))

(fn kind-tone [record colors kind]
  "Ton einer Art: aus `:kinds` (Tabelle Art → Farbe) oder bei `:kinds :theme` aus der Palette des Themas; sonst nil."
  (when kind
    (if (= record.kinds :theme)
        (and colors.kinds (. colors.kinds kind))
        (and record.kinds (. record.kinds kind)))))

(fn pen [d color alpha]
  (engine.set-drawing-color d (. color 1) (. color 2) (. color 3) (or alpha (. color 4))))

(fn font-of [record]
  "Schrift der Zoomstufe, in der Pixelgröße der Stufe (je Pixelgröße einmal geladen; das stufenlose Einpassen landet
  zwischen den Stufen, dann lädt die Schrift in seiner genauen Größe). Liefert Nummer und Größe in Einheiten."
  (let [z (model.zoom-of record.model)
        size (* z (or record.font-size (metrics.get :font-body)))
        scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
        pixels (math.max 8 (math.floor (+ 0.5 (* size scale))))
        known (. record.fonts pixels)]
    (if known
        (values known size)
        (let [params engine.state.ui-font-params
              face (if params
                       (engine.font-size params.sans pixels params.darken params.linear params.dose)
                       (or record.font 0))]
          (tset record.fonts pixels face)
          (values face size)))))

(fn ui-font-of [record]
  "Schrift der Oberfläche: die der Stufe 100 % (home-zoom), gleich bei welcher Zoomstufe die Fläche steht."
  (let [m record.model
        saved m.zoom-index
        saved-zoom m.zoom]
    (set m.zoom-index (or m.home-zoom model.HOME-ZOOM))
    (set m.zoom nil)
    (let [(face size) (font-of record)]
      (set m.zoom-index saved)
      (set m.zoom saved-zoom)
      (values face size))))

(fn draw-text-mid [d record text x y row size]
  "Text senkrecht mittig in einer Zeile der Höhe row."
  (engine.drawing-text d x (+ y (* 0.5 (- row (* size 1.2)))) text))

(fn snapped [value] (math.floor (+ value 0.5)))

;; --- Knoten ---

(fn draw-preview [d preview x y size]
  (if preview.color
      (do
        (engine.set-drawing-color d (. preview.color 1) (. preview.color 2) (. preview.color 3) (or (. preview.color 4) 1))
        (engine.drawing-rect d x y size size))
      preview.texture
      (when (engine.set-drawing-texture d preview.texture)
        (engine.set-drawing-color d 1 1 1 1)
        (engine.drawing-rect d x y size size)
        (engine.set-drawing-image d ""))
      preview.image
      (do
        (engine.set-drawing-image d preview.image)
        (engine.set-drawing-color d 1 1 1 1)
        (engine.drawing-rect d x y size size)
        (engine.set-drawing-image d ""))))

(fn draw-value [record d node port x y z face size colors]
  "Der Wert in der Zeile eines freien Eingangs: Zahl als Balken mit der Zahl rechts, Farbe als Feld rechts."
  (let [value port.value
        (wx wy ww wh) (model.value-rect node port)
        rx (snapped (+ x (* z (- wx node.x))))
        ry (snapped (+ y (* z (- wy node.y))))
        rw (snapped (* z ww))
        rh (snapped (* z wh))]
    (engine.set-drawing-radius d (* 2 z))
    (if (= value.kind :word)
        ;; Ein Wort statt einer Zahl (gebundener Parameter), rechts in der Zeile wie die Zahl, ohne Balken.
        (let [text (tostring value.value)]
          (pen d colors.title)
          (engine.drawing-rect d rx ry rw rh)
          (engine.set-drawing-font d face size)
          (pen d (or (kind-tone record colors value.tone) colors.accent))
          (draw-text-mid d record text (- (+ rx rw) (* 4 z) (engine.text-width text size face)) ry rh size))
        (= value.kind :color)
        (let [side (snapped (* z 32))
              c value.value]
          (engine.set-drawing-color d (. c 1) (. c 2) (. c 3) 1)
          (engine.set-drawing-border d 1 (. colors.border 1) (. colors.border 2) (. colors.border 3) 1)
          (engine.drawing-rect d (- (+ rx rw) side) ry side rh)
          (engine.set-drawing-border d 0))
        (let [low (or value.min 0)
              high (or value.max 1)
              share (math.max 0 (math.min 1 (/ (- value.value low) (math.max 1e-9 (- high low)))))
              text (string.format (if (= value.step 1) "%.0f" "%.2f") value.value)
              accent colors.accent]
          (pen d colors.title)
          (engine.drawing-rect d rx ry rw rh)
          (when (> share 0)
            ;; Grauleiter-Themen füllen den Wert neutral (Stufe „an“), nicht in der Auswahlfarbe.
            (if colors.value-fill
                (pen d colors.value-fill)
                (engine.set-drawing-color d (. accent 1) (. accent 2) (. accent 3) 0.45))
            (engine.drawing-rect d rx ry (math.max 1 (* share rw)) rh))
          (engine.set-drawing-font d face size)
          (pen d (if (= port.state :inherited) colors.dim colors.text))
          (draw-text-mid d record text (- (+ rx rw) (* 4 z) (engine.text-width text size face)) ry rh size)))
    (engine.set-drawing-radius d 0)))

(fn draw-node [record d node face size colors]
  (let [m record.model
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        x (snapped (+ ox (* node.x z)))
        y (snapped (+ oy (* node.y z)))
        w (snapped (* node.w z))
        h (snapped (* node.h z))
        title (* model.TITLE z)
        row (* model.ROW z)
        inset (* model.LABEL-INSET z)
        chosen (. m.selected node.id)
        ;; :fault wie :error Rand und Titel in der Fehlerfarbe; gewählt trägt der Rand die Marke, der Titel
        ;; bleibt rot.
        ring (if (and node.error (not node.fault)) colors.error chosen colors.accent node.fault colors.error colors.border)]
    ;; Kasten mit Rand; Titelzeile darauf. Ein freies Fenster bleibt offen: Unter ihm liegt das Bild des Aufrufers, um
    ;; es steht nur der Rand.
    (pen d colors.node)
    (engine.set-drawing-radius d (* RADIUS z))
    (engine.set-drawing-border d (if chosen 2 1) (. ring 1) (. ring 2) (. ring 3) 1)
    (engine.drawing-rect d x y w (if node.window (snapped (* z node.window-top)) h))
    (engine.set-drawing-border d 0)
    (when node.window
      (let [top (snapped (+ y (* z node.window-top)))
            edge (math.max 1 (snapped (* z model.WINDOW-INSET)))
            rest (- (+ y h) top)
            grip (* z model.CORNER)]
        (engine.set-drawing-radius d 0)
        (pen d ring)
        (engine.drawing-rect d x top edge rest)
        (engine.drawing-rect d (- (+ x w) edge) top edge rest)
        (engine.drawing-rect d x (- (+ y h) edge) w edge)
        (when (not node.window.fixed)
          (pen d colors.text 0.7)
          (engine.drawing-triangle d (+ x w) (- (+ y h) grip) (+ x w) (+ y h) (- (+ x w) grip) (+ y h)))
        (engine.set-drawing-radius d (* RADIUS z))))
    (engine.set-drawing-radius d (* RADIUS z) (* RADIUS z) 0 0)
    ;; Gewählt: der Titel in der einen Auswahlfarbe des Themas (Fläche gewählter Zeilen, :selection), dazu der Rand in
    ;; der Marke.
    (if (or node.error node.fault) (pen d colors.error)
        chosen (pen d (or colors.selection colors.accent) (when (not colors.selection) 0.45))
        (pen d colors.title))
    (let [edge (if chosen 2 1)]
      (engine.drawing-rect d (+ x edge) (+ y edge) (- w (* 2 edge)) (- title edge)))
    (engine.set-drawing-radius d 0)
    (engine.set-drawing-font d face size)
    ;; :special (Eintritt, „Jeder Zustand“) setzt den Titel in der Akzentfarbe ab (Schrift, nicht Fläche: Eine
    ;; Fläche im Akzent läse sich wie gewählt).
    (pen d (if node.fault FAULT-TITLE
               (and node.special (not chosen)) colors.accent
               colors.title-text))
    (draw-text-mid d record node.title-shown (+ x inset) y title size)
    (when node.mark
      ;; Abzeichen links außen am Titel (Übergänge aus „Jeder Zustand“, :mark).
      (let [(mx my mw mh) (model.mark-rect node)
            px (snapped (+ ox (* z mx))) py (snapped (+ oy (* z my)))
            pw (snapped (* z mw)) ph (snapped (* z mh))]
        (engine.set-drawing-radius d (* 3 z))
        (pen d colors.title)
        (engine.set-drawing-border d 1 (. colors.wire 1) (. colors.wire 2) (. colors.wire 3) 1)
        (engine.drawing-rect d px py pw ph)
        (engine.set-drawing-border d 0)
        (engine.set-drawing-radius d 0)
        (pen d colors.title-text)
        (draw-text-mid d record node.mark (+ px (* z 4)) py ph size)))
    (when node.badge
      (if node.fault (pen d FAULT-TITLE) (pen d colors.title-text 0.55))
      (draw-text-mid d record node.badge (- (+ x w) inset (engine.text-width node.badge size face)) y title size))
    ;; 8d-5a: Symbol rechts im Titel vor dem Abzeichen (Knotengruppe öffnen); ohne :title-symbol bleibt jedes Bild gleich.
    (when node.title-symbol
      (let [(sx sy) (model.title-symbol-rect node)
            icon (* z (- model.ROW 2))
            scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
            pixels (math.max 8 (math.floor (+ 0.5 (* icon scale))))]
        (if node.fault (pen d FAULT-TITLE) (pen d colors.title-text 0.85))
        (engine.drawing-symbol d (snapped (+ ox (* z (+ sx 1)))) (snapped (+ oy (* z (+ sy 1)))) icon icon
                               node.title-symbol.symbol pixels)
        (engine.set-drawing-font d face size)))
    (var ty (+ y title))
    (when node.error-shown
      (pen d colors.error)
      (draw-text-mid d record node.error-shown (+ x inset) ty row size)
      (set ty (+ ty row)))
    ;; Fehlerzeile unter dem Titel, Symbol in der Fehlerfarbe, erste Zeile des Grunds in der
    ;; Textfarbe (Rot auf dem Knotengrund ist zu schwach lesbar); der volle Text ist
    ;; der Hinweis. Die Zeile belegt ihren Platz auch unter :detail-zoom, gezeichnet wird sie erst ab dort.
    (when node.fault-shown
      (when (>= z (or record.detail-zoom 0))
        (let [icon (* z (- model.ROW 4))
              scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
              pixels (math.max 8 (math.floor (+ 0.5 (* icon scale))))]
          (pen d colors.error)
          (engine.drawing-symbol d (snapped (+ x inset)) (snapped (+ ty (* 0.5 (- row icon)))) icon icon "warning" pixels)
          (engine.set-drawing-font d face size)
          (pen d colors.text)
          (draw-text-mid d record node.fault-shown (+ x inset (* z (+ model.ROW 2))) ty row size)))
      (set ty (+ ty row)))
    ;; :detail-zoom: darunter steht im Kasten nur der Titel (die Angabe wäre unlesbar klein).
    (when (and node.detail-shown (>= z (or record.detail-zoom 0)))
      (pen d colors.dim)
      (draw-text-mid d record node.detail-shown (+ x inset) ty row size)
      (set ty (+ ty row)))
    ;; :rows (Dialogreiter): je Zeile ein Symbol und ein Text, gedämpft wie die Angabe; unter :detail-zoom nur der Platz.
    (when (and node.rows (>= z (or record.detail-zoom 0)))
      (let [top (+ y (* z node.rows-top))
            icon (* z (- model.ROW 4))
            scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
            pixels (math.max 8 (math.floor (+ 0.5 (* icon scale))))]
        (each [index item (ipairs node.rows)]
          (let [ry (+ top (* z (- index 1) model.ROW))
                tx (if (or item.symbol item.image) (+ x inset (* z (+ model.ROW 2))) (+ x inset))]
            (pen d colors.dim)
            ;; :image: ein Kleinbild in Zeilenhöhe statt des Symbols.
            (if item.image
              (let [side (snapped (* z (- model.ROW 2)))]
                (engine.set-drawing-image d item.image)
                (engine.set-drawing-color d 1 1 1 1)
                (engine.drawing-rect d (snapped (+ x inset)) (snapped (+ ry (* 0.5 (- row side)))) side side)
                (engine.set-drawing-image d ""))
              item.symbol
              (do (engine.drawing-symbol d (snapped (+ x inset)) (snapped (+ ry (* 0.5 (- row icon)))) icon icon item.symbol
                                         pixels)
                  (engine.set-drawing-font d face size)))
            (pen d colors.text 0.85)
            (draw-text-mid d record item.shown tx ry row size)))))
    ;; Anschlüsse: links Eingänge, rechts Ausgänge, die Beschriftung innen daneben
    (each [_ port (ipairs node.inputs)]
      (when (model.value-shown? m node port)
        (draw-value record d node port x y z face size colors)))
    (each [_ port (ipairs node.inputs)]
      (let [top (+ y (* z (+ node.row-top (* (- port.index 1) model.ROW))))]
        ;; Erbe: überschrieben trägt eine Marke am linken Rand, geerbt einen gedämpften Namen.
        (when (= port.state :overridden)
          (pen d colors.accent)
          (engine.drawing-rect d (+ x (math.max 1 (snapped z))) (+ top (* 3 z)) (math.max 2 (snapped (* 2 z)))
                               (math.max 1 (- row (* 6 z)))))
        (when (> (length port.shown) 0)
          (if port.unused (pen d colors.dim 0.45) (pen d (if (= port.state :inherited) colors.dim colors.text)))
          (draw-text-mid d record port.shown (+ x inset) top row size))))
    (pen d colors.text)
    (each [_ port (ipairs node.outputs)]
      (when (> (length port.shown) 0)
        (draw-text-mid d record port.shown (- (+ x w) inset (* z port.shown-width))
                       (+ y (* z (+ node.row-top (* (- port.index 1) model.ROW)))) row size)))
    (let [r (* PORT-RADIUS z)
          dot (fn [port px py]
                (let [tone (or (and port.error colors.error)
                               (kind-tone record colors port.kind)
                               colors.dim)]
                  (pen d tone (when port.unused 0.35))
                  (engine.drawing-rect d (- px r) (- py r) (* 2 r) (* 2 r))))]
      (engine.set-drawing-radius d r)
      (each [_ port (ipairs node.inputs)]
        (when (not port.fixed)
          (dot port x (+ y (* z (+ node.row-top (* (- port.index 1) model.ROW) (/ model.ROW 2)))))))
      (each [_ port (ipairs node.outputs)]
        (dot port (+ x w) (+ y (* z (+ node.row-top (* (- port.index 1) model.ROW) (/ model.ROW 2))))))
      (when node.handle
        (dot node.handle-out (+ x w) (+ y (/ title 2))))
      (engine.set-drawing-radius d 0))
    (when node.strip-symbols
      ;; Symbolknöpfe. An trägt die Fläche der Schalter der Ansichtsleiste, aus ist flach; das Symbol in der
      ;; Textfarbe, aus etwas gedämpft (Ruhe-Tinte).
      (let [top (+ y (* z node.strip-top))
            step (* z node.strip-row)
            icon (* z model.STRIP-SYMBOL)
            scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
            pixels (math.max 8 (math.floor (+ 0.5 (* icon scale))))]
        (each [_ cell (ipairs node.strip)]
          (let [cx (+ x (* z cell.x)) cw (* z cell.w)
                cy (+ top (* step (- (or cell.row 1) 1)))]
            (when cell.on
              (engine.set-drawing-radius d (* z RADIUS))
              (if colors.choice-fill (pen d colors.choice-fill) (pen d colors.accent 0.45))
              (engine.drawing-rect d (+ cx 1) (+ cy 1) (- cw 2) (- step 2))
              (engine.set-drawing-radius d 0))
            (if cell.symbol
                (do (pen d colors.text (if cell.on 1 0.72))
                    (engine.drawing-symbol d (snapped (+ cx (* 0.5 (- cw icon)))) (snapped (+ cy (* 0.5 (- step icon))))
                                           icon icon cell.symbol pixels))
                (do (engine.set-drawing-font d face size)
                    (pen d colors.text)
                    (draw-text-mid d record cell.label (+ cx (* 0.5 (- cw (* z cell.width)))) cy step size)))))
        (engine.set-drawing-font d face size)))
    (when (and node.strip (not node.strip-symbols))
      (let [top (+ y (* z node.strip-top))]
        (engine.set-drawing-font d face size)
        (each [_ cell (ipairs node.strip)]
          (let [cx (+ x (* z cell.x)) cw (* z cell.w)
                cy (+ top (* z (* (- (or cell.row 1) 1) model.ROW)))]
            (when cell.on
              (if colors.choice-fill (pen d colors.choice-fill) (pen d colors.accent 0.45))
              (engine.drawing-rect d (+ cx 1) (+ cy 1) (- cw 2) (- row 2)))
            (pen d colors.text)
            (draw-text-mid d record cell.label (+ cx (* 0.5 (- cw (* z cell.width)))) cy row size)))))
    (when node.preview
      (let [top (+ y (* z (+ node.row-top (* node.port-rows model.ROW))))
            side (* z model.PREVIEW)]
        (draw-preview d node.preview (+ x (* 0.5 (- w side))) top side)))))

;; --- Kabel ---

(fn draw-path [d count ox oy z width]
  (for [i 1 (- count 1)]
    (let [slot (+ 1 (* 2 (- i 1)))]
      (engine.drawing-line d
                           (+ ox (* z (. path slot))) (+ oy (* z (. path (+ slot 1))))
                           (+ ox (* z (. path (+ slot 2)))) (+ oy (* z (. path (+ slot 3))))
                           width))))

(fn draw-head [d count ox oy z]
  "Pfeilspitze am Ende einer Kante."
  (let [last (+ 1 (* 2 (- count 1)))
        x1 (+ ox (* z (. path last)))
        y1 (+ oy (* z (. path (+ last 1))))
        x0 (+ ox (* z (. path (- last 2))))
        y0 (+ oy (* z (. path (- last 1))))
        dx (- x1 x0)
        dy (- y1 y0)
        len (math.max 0.001 (math.sqrt (+ (* dx dx) (* dy dy))))
        ux (/ dx len)
        uy (/ dy len)
        head (* 8 z)
        side (* 4 z)]
    (engine.drawing-triangle d x1 y1
                             (- x1 (* ux head) (* uy side)) (+ (- y1 (* uy head)) (* ux side))
                             (+ (- x1 (* ux head)) (* uy side)) (- y1 (* uy head) (* ux side)))))

(fn draw-edge-label [record d ox oy z face size colors edge]
  "Text und Lage kommen aus dem Modell (`edge-text`, `edge-label-center`), dieselbe Rechnung wie die Hülle des
  Einpassens."
  (let [text (model.edge-text edge)]
    (when (> (length text) 0)
      (let [(cx cy) (model.edge-label-center record.model edge path)]
        (when cx
          (let [cx (+ ox (* z cx))
                cy (+ oy (* z cy))
                width (engine.text-width text size face)]
            (pen d colors.node)
            (engine.drawing-rect d (- cx (* 0.5 width) 3) (- cy (* 0.6 size) 1) (+ width 6) (+ (* 1.2 size) 2))
            ;; Ein Hinweis (:note) steht gedämpft, ein Fehler und ein Pfeil im Textton.
            (pen d (if (and edge.note (not edge.error)) colors.dim colors.text))
            (engine.set-drawing-font d face size)
            (engine.drawing-text d (- cx (* 0.5 width)) (- cy (* 0.6 size)) text)))))))

(fn focus-of [record]
  "Die Knoten, auf die sich die Hervorhebung der Übergänge bezieht: der überfahrene, sonst die gewählten (Option
  :emphasis); nil, wenn keiner."
  (if record.hover-focus
      {record.hover-focus true}
      (let [chosen {}]
        (var any false)
        (each [id _ (pairs record.model.selected)] (tset chosen id true) (set any true))
        (and any chosen))))

(fn emphasis-tone [record edge colors chosen]
  "Ton und Deckkraft eines Übergangs nach `:emphasis`: grau; gewählt oder an einem überfahrenen oder gewählten Zustand in
  der Akzentfarbe; bei einem Zustand im Fokus die übrigen blasser; `:quiet` (aus „Jeder Zustand“) dauerhaft etwas blasser."
  (let [focus (focus-of record)
        touching (and focus (or (. focus edge.from) (. focus edge.to)))]
    (if chosen (values colors.accent 1)
        touching (values colors.accent 1)
        focus (values colors.wire 0.28)
        edge.source.quiet (values colors.wire 0.5)
        (values colors.wire 1))))

(fn draw-edge-now [record d edge face size colors]
  (let [m record.model
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        count (model.edge-path m edge path)
        chosen (. m.selected-edges edge.key)
        (emphasized alpha) (if (and record.emphasis (not edge.error))
                               (emphasis-tone record edge colors chosen)
                               (values nil nil))
        tone (or (and edge.error colors.error)
                 emphasized
                 (and chosen colors.accent)
                 (kind-tone record colors edge.pa.kind)
                 colors.wire)]
    (pen d tone alpha)
    (draw-path d count ox oy z (* (if (or chosen (and emphasized (= emphasized colors.accent))) 2 1.5) (math.max 0.75 z)))
    (when edge.arrow (draw-head d count ox oy z))
    (when (or edge.arrow edge.error edge.note)
      (draw-edge-label record d ox oy z face size colors edge))))

(fn edge-visible? [record edge]
  "Ob die Fläche die Kante jetzt zeichnet: ohne :latent immer, mit :latent nur, solange `record.edge-shown?` sie zeigt.
  Zeichnung und `label-boxes` fragen dieselbe Bedingung (sonst zählte `label-boxes` auch ausgeblendete Kanten)."
  (or (not edge.latent) (and record.edge-shown? (record.edge-shown? edge) true)))

(fn label-boxes [record]
  "Die Rechtecke der gezeichneten Kabelbeschriftungen in Bildschirmmaß relativ zur Ansicht (dieselbe Lage, Schrift und
  Textbreite wie beim Zeichnen). Für Prüfungen des Einpassens: das Orakel ist die wirkliche Zeichenlage, nicht die
  Hülle aus `bounds`."
  (let [m record.model
        (face size) (font-of record)
        z (model.zoom-of m)
        buffer []
        out []]
    (each [_ edge (ipairs m.edges)]
      (when (and (or edge.arrow edge.error edge.note) (edge-visible? record edge))
        (let [text (model.edge-text edge)]
          (when (> (length text) 0)
            (let [(cx cy) (model.edge-label-center m edge buffer)
                  width (engine.text-width text size face)
                  sx (+ (* z cx) m.pan-x)
                  sy (+ (* z cy) m.pan-y)]
              (table.insert out [(- sx (* 0.5 width) 3) (- sy (* 0.6 size) 1)
                                 (+ sx (* 0.5 width) 3) (+ sy (* 0.6 size) 1)]))))))
    out))

(fn draw-edge [record d edge face size colors]
  "Kanten mit :latent nur, solange die Fläche sie zeigt (Fokus an einem ihrer Knoten oder gewählt)."
  (when (edge-visible? record edge)
    (draw-edge-now record d edge face size colors)))

(fn live? [m edge]
  (let [moving m.live]
    (and moving (or (. moving edge.from) (. moving edge.to)))))

(fn draw-frames [record]
  "Rahmen der benannten Gruppen unter allem."
  (let [d (engine.element-visual record.frames)
        m record.model
        colors (colors-of record)
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        (face size) (font-of record)]
    (engine.begin-drawing d)
    (engine.set-drawing-radius d (* RADIUS z))
    (each [_ frame (ipairs (model.group-frames m))]
      (pen d colors.border 0.25)
      (engine.set-drawing-border d 1 (. colors.border 1) (. colors.border 2) (. colors.border 3) 1)
      (engine.drawing-rect d (snapped (+ ox (* z frame.x))) (snapped (+ oy (* z frame.y)))
                           (snapped (* z frame.w)) (snapped (* z frame.h)))
      (engine.set-drawing-border d 0)
      (engine.set-drawing-font d face size)
      (pen d colors.dim)
      (draw-text-mid d record frame.name (snapped (+ ox (* z (+ frame.x 6)))) (snapped (+ oy (* z frame.y)))
                     (* z model.GROUP-TITLE) size))
    (engine.end-drawing d)))

(fn grid-area [record]
  "Ausschnitt der Fläche (Weltmaß), den das Raster bedecken soll: die Ansicht und je eine Ansichtsgröße Luft ringsum,
  damit Verschieben erst nach einer Ansichtsbreite neu aufnehmen muss."
  (let [m record.model
        z (model.zoom-of m)
        (_ _ w h) (engine.element-rect record.view)
        (x0 y0) (model.to-world m 0 0)
        ww (/ w z) wh (/ h z)]
    (values (- x0 ww) (- y0 wh) (+ x0 (* 2 ww)) (+ y0 (* 2 wh)))))

(fn draw-grid [record]
  "Raster der Fläche (eingeschaltet): feine Linien je RASTER, jede MAJOR-te kräftiger; aus nimmt es eine leere Zeichnung
  auf. Nur nach Zoom, Einschalten oder wenn die Ansicht den aufgenommenen Ausschnitt verlässt."
  (let [d (engine.element-visual record.grid)
        m record.model
        colors (colors-of record)
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        step model.RASTER
        line (math.max 1 (snapped z))]
    (engine.begin-drawing d)
    (if record.raster-on
        (let [(x0 y0 x1 y1) (grid-area record)
              first-x (math.floor (/ x0 step))
              first-y (math.floor (/ y0 step))
              last-x (math.ceil (/ x1 step))
              last-y (math.ceil (/ y1 step))
              c colors.border]
          (set record.grid-rect [x0 y0 x1 y1])
          (for [i first-x last-x]
            (let [sx (snapped (+ ox (* z i step)))
                  major (= 0 (% i model.MAJOR))]
              ;; Bei 50 % stehen die feinen Linien 8 Bildpunkte auseinander; sie bleiben leise.
              (engine.set-drawing-color d (. c 1) (. c 2) (. c 3) (if major 0.9 0.4))
              (engine.drawing-rect d sx (+ oy (* z y0)) line (* z (- y1 y0)))))
          (for [i first-y last-y]
            (let [sy (snapped (+ oy (* z i step)))
                  major (= 0 (% i model.MAJOR))]
              (engine.set-drawing-color d (. c 1) (. c 2) (. c 3) (if major 0.9 0.4))
              (engine.drawing-rect d (+ ox (* z x0)) sy (* z (- x1 x0)) line))))
        (set record.grid-rect nil))
    (engine.end-drawing d)))

(fn grid-covers? [record]
  "Ob der aufgenommene Ausschnitt des Rasters die Ansicht noch ganz bedeckt."
  (let [area record.grid-rect]
    (if (not area) false
        (let [m record.model
              z (model.zoom-of m)
              (_ _ w h) (engine.element-rect record.view)
              (x0 y0) (model.to-world m 0 0)
              x1 (+ x0 (/ w z)) y1 (+ y0 (/ h z))]
          (and (>= x0 (. area 1)) (>= y0 (. area 2)) (<= x1 (. area 3)) (<= y1 (. area 4)))))))

(fn draw-rest [record]
  "Nimmt alles auf, was gerade nicht bewegt wird. Nur nach einer Änderung, nie je Bild."
  (let [m record.model
        colors (colors-of record)
        (face size) (font-of record)
        wires (engine.element-visual record.wires)
        nodes (engine.element-visual record.nodes)]
    (set record.stats.rest (+ record.stats.rest 1))
    (engine.begin-drawing wires)
    (each [_ edge (ipairs m.edges)]
      (when (and (not= edge m.hidden-edge) (not (live? m edge)))
        (draw-edge record wires edge face size colors)))
    (engine.end-drawing wires)
    (engine.begin-drawing nodes)
    (each [_ id (ipairs m.order)]
      (when (not (and m.live (. m.live id)))
        (draw-node record nodes (. m.by-id id) face size colors)))
    (engine.end-drawing nodes)
    (draw-frames record)))

(fn draw-live [record]
  "Nimmt die gezogenen Knoten und ihre Kabel auf: je Schritt eines Zugs, proportional zur Auswahl."
  (let [m record.model
        colors (colors-of record)
        (face size) (font-of record)
        wires (engine.element-visual record.wires-live)
        nodes (engine.element-visual record.nodes-live)]
    (set record.stats.live (+ record.stats.live 1))
    (engine.begin-drawing wires)
    (when m.live
      (each [_ edge (ipairs m.edges)]
        (when (and (not= edge m.hidden-edge) (live? m edge))
          (draw-edge record wires edge face size colors))))
    (engine.end-drawing wires)
    (engine.begin-drawing nodes)
    (when m.live
      (each [_ id (ipairs m.order)]
        (when (. m.live id)
          (draw-node record nodes (. m.by-id id) face size colors))))
    (engine.end-drawing nodes)
    (when (and m.live record.has-groups) (draw-frames record))))

;; --- Überlagerung ---

(fn outline [d record node color width]
  (let [m record.model
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y]
    (engine.set-drawing-color d 0 0 0 0)
    (engine.set-drawing-radius d (* RADIUS z))
    (engine.set-drawing-border d width (. color 1) (. color 2) (. color 3) (. color 4))
    (engine.drawing-rect d (snapped (+ ox (* z node.x))) (snapped (+ oy (* z node.y)))
                         (snapped (* z node.w)) (snapped (* z node.h)))
    (engine.set-drawing-border d 0)
    (engine.set-drawing-radius d 0)))

(fn port-ring [d record node port color]
  (let [m record.model
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        (wx wy) (model.port-position node port)
        r (* (+ PORT-RADIUS 2) z)]
    (engine.set-drawing-color d 0 0 0 0)
    (engine.set-drawing-radius d r)
    (engine.set-drawing-border d 2 (. color 1) (. color 2) (. color 3) 1)
    (engine.drawing-rect d (- (+ ox (* z wx)) r) (- (+ oy (* z wy)) r) (* 2 r) (* 2 r))
    (engine.set-drawing-border d 0)
    (engine.set-drawing-radius d 0)))

(fn draw-wire [record d colors]
  "Das Gummikabel eines Zugs: vom festen Ende zum Zeiger oder zum Ziel."
  (let [wire record.wire
        m record.model
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y
        target wire.target
        (ax ay) (model.port-position wire.node wire.port)
        (px py) (if target
                    (let [node (. m.by-id target.node)
                          port (model.port-of node target.side target.port)]
                      (model.port-position node port))
                    (values wire.x wire.y))
        tone (if (and target (not wire.ok)) colors.error
                 (and target wire.ok) colors.accent
                 colors.text)
        ;; Das Kabel läuft immer vom Ausgang zum Eingang, auch wenn es am Eingang begonnen wurde.
        count (if (= wire.port.side :out)
                  (model.wire-path path ax ay px py)
                  (model.wire-path path px py ax ay))]
    (pen d tone 1)
    (draw-path d count ox oy z (* 2 (math.max 0.75 z)))
    (when target
      (let [node (. m.by-id target.node)]
        (port-ring d record node (model.port-of node target.side target.port) tone)))))

;; Größte Breite eines Hinweises an Zeilen, Schaltern und Kanten, bevor er umbricht (Godot bricht Tooltips ähnlich um).
(local TIP-WIDTH 420)

(fn draw-over [record]
  "Überlagerung: laufende Knoten, Hervorheben, Gummikabel, Auswahlrechteck. Bleibt ohne Bewegung des Zeigers unberührt."
  (let [d (engine.element-visual record.over)
        m record.model
        colors (colors-of record)
        z (model.zoom-of m)
        ox m.base-x
        oy m.base-y]
    (set record.stats.over (+ record.stats.over 1))
    (engine.begin-drawing d)
    ;; Laufend (set-active): ein Abspielzeichen hinter dem Titel im Ton „läuft“, kein Rand: Der Rand in der Marke und
    ;; die Auswahlfarbe gehören der Wahl (Godot zeigt ▶ und Fortschritt, Unity einen Balken).
    (let [running (or colors.running colors.text)
          (face size) (font-of record)]
      (each [id _ (pairs record.active)]
        (let [node (. m.by-id id)]
          (when node
            ;; Rechts in der Zeile unter dem Titel (dort steht links die Angabe, rechts ist Platz); ohne sie im Titel
            ;; hinter dem Namen.
            (let [r (* 4 z)
                  below (or node.detail-shown node.error-shown)
                  tx (if below
                         (- (+ ox (* z (+ node.x node.w (- model.LABEL-INSET)))) (* 1.6 r))
                         (+ ox (* z (+ node.x model.LABEL-INSET)) (engine.text-width node.title-shown size face) (* 6 z)))
                  cy (+ oy (* z (+ node.y (if below (+ model.TITLE (/ model.ROW 2)) (/ model.TITLE 2)))))]
              (pen d running)
              (engine.drawing-triangle d tx (- cy r) tx (+ cy r) (+ tx (* 1.6 r)) cy))))))
    ;; :rows: die gewählte Zeile (set-row-mark) als leise Fläche über der Zeile und eine Marke in der Akzentfarbe am
    ;; linken Rand (wie :overridden), die Schrift bleibt lesbar.
    (let [mark record.row-mark
          node (and mark (. m.by-id mark.id))]
      (when (and node node.rows-top (<= mark.row (length (or node.rows []))) (>= z (or record.detail-zoom 0)))
        (let [x (snapped (+ ox (* z (+ node.x 2))))
              y (snapped (+ oy (* z (+ node.y node.rows-top (* (- mark.row 1) model.ROW)))))
              h (snapped (* z model.ROW))]
          (pen d colors.accent 0.18)
          (engine.drawing-rect d x y (snapped (* z (- node.w 4))) h)
          (pen d colors.accent)
          (engine.drawing-rect d x y (math.max 2 (snapped (* 2 z))) h))))
    ;; Der Eingang unter einem Zug aus dem Projekt-Dock (set-input-mark), wie die gewählte Zeile.
    (let [mark record.input-mark
          node (and mark (. m.by-id mark.id))
          port (and node (model.port-of node :in mark.port))]
      (when (and port port.index (>= z (or record.detail-zoom 0)))
        (let [x (snapped (+ ox (* z (+ node.x 2))))
              y (snapped (+ oy (* z (+ node.y node.row-top (* (- port.index 1) model.ROW)))))
              h (snapped (* z model.ROW))]
          (pen d colors.accent 0.18)
          (engine.drawing-rect d x y (snapped (* z (- node.w 4))) h)
          (pen d colors.accent)
          (engine.drawing-rect d x y (math.max 2 (snapped (* 2 z))) h))))
    ;; Anteile als Balken am unteren Rand des Titels (set-shares), im Ton „läuft“.
    (each [id share (pairs (or record.shares {}))]
      (let [node (. m.by-id id)]
        (when (and node (> share 0))
          (let [a (or colors.running colors.accent)
                x (snapped (+ ox (* z node.x)))
                w (snapped (* z node.w))
                h (math.max 2 (snapped (* 2 z)))
                y (- (snapped (+ oy (* z (+ node.y model.TITLE)))) h)]
            (engine.set-drawing-color d (. a 1) (. a 2) (. a 3) (if colors.running 1 0.55)) ; deckend im Ton „läuft“ (hell sonst kaum zu sehen)
            (engine.drawing-rect d (+ x 1) y (math.max 1 (* (math.min 1 share) (- w 2))) h)))))
    ;; Ein Übergang, den die Vorschau gerade genommen hat (`flash`): leuchtet in der Akzentfarbe und klingt ab.
    (each [_ shot (ipairs (or record.flashes []))]
      (let [edge shot.edge
            count (model.edge-path m edge path)]
        (pen d colors.accent (* 0.9 (/ shot.left FLASH-STEPS)))
        (draw-path d count ox oy z (* 3 (math.max 0.75 z)))
        (when edge.arrow (draw-head d count ox oy z))))
    (when (and record.hover-port (not record.wire))
      (port-ring d record record.hover-node record.hover-port colors.accent))
    ;; Hinweis einer überfahrenen Kante (:hint) rechts unter dem Zeiger, in der Schrift der Oberfläche (Stufe 100 %),
    ;; nicht der Zoomstufe: Bei 25 % wäre er sonst 4 px hoch.
    ;; Ein überfahrener Symbolknopf bekommt eine leise Fläche (wie ein Knopf der Leiste beim Überfahren).
    (let [tip record.hover-cell
          node (and tip tip.symbol tip.x record.hover-cell-node)]
      ;; Nur ein Schalter (mit Lage :x) bekommt die Fläche, keine Zeile aus :rows.
      (when node
        (let [step (* z node.strip-row)]
          (pen d colors.text 0.1)
          (engine.set-drawing-radius d (* z RADIUS))
          (engine.drawing-rect d (+ ox (* z (+ node.x tip.x)) 1)
                               (+ oy (* z node.y) (* z node.strip-top) (* step (- (or tip.row 1) 1)) 1)
                               (- (* z tip.w) 2) (- step 2))
          (engine.set-drawing-radius d 0))))
    ;; Der Hinweis einer Zeile oder eines Schalters erst nach der Verzögerung (hover-tip-shown).
    (set record.tip-box nil)
    (when (and (or record.hover-edge (and record.hover-tip record.hover-tip-shown)) (not record.wire)
               (not record.marquee))
      (let [(face size) (ui-font-of record)
            text (if record.hover-edge record.hover-edge.source.hint record.hover-tip.hint)
            (_ _ vw vh) (engine.element-rect record.view)
            ;; Breiter als die Ansicht (oder als TIP-WIDTH) bricht der Text an Leerzeichen um (sonst liefen die
            ;; Namen der ausgeblendeten Eingänge bei Skalierung 2 über den Rand).
            ;; Gründe (:lines) trennen an Zeilenenden und brechen lange Pfade; alle übrigen Hinweise an Leerzeichen.
            wrap (if (and (not record.hover-edge) record.hover-tip.lines) model.wrap-text model.wrap-words)
            lines (wrap text (math.max 80 (math.min TIP-WIDTH (- vw 20))) (fn [line] (engine.text-width line size face)))
            width (accumulate [widest 0 _ line (ipairs lines)] (math.max widest (engine.text-width line size face)))
            line-h (* 1.2 size)
            box-w (+ width 12)
            box-h (+ (* line-h (length lines)) 6)
            ;; In der Ansicht halten: rechts unter dem Zeiger, sonst links davon bzw. darüber, und
            ;; nie über den linken oder oberen Rand. Sichtbar ist von der Zeichnung ox - pan-x bis dazu die Ansicht.
            left (- ox m.pan-x)
            top (- oy m.pan-y)
            px (+ ox (* z record.hover-wx))
            py (+ oy (* z record.hover-wy))
            x (math.max (+ left 2) (if (<= (+ px 12 box-w) (+ left vw -2)) (+ px 12) (- px 12 box-w)))
            y (math.max (+ top 2) (if (<= (+ py 14 box-h) (+ top vh -2)) (+ py 14) (- py 6 box-h)))]
        ;; Lage in Einheiten der Ansicht (links oben 0, 0) für Prüfungen.
        (set record.tip-box [(- x left) (- y top) box-w box-h (length lines) line-h])
        (engine.set-drawing-radius d 3)
        (pen d colors.title)
        (engine.set-drawing-border d 1 (. colors.border 1) (. colors.border 2) (. colors.border 3) 1)
        (engine.drawing-rect d x y box-w box-h)
        (engine.set-drawing-border d 0)
        (engine.set-drawing-radius d 0)
        (pen d colors.title-text)
        (engine.set-drawing-font d face size)
        (each [index line (ipairs lines)]
          (engine.drawing-text d (+ x 6) (+ y 3 (* line-h (- index 1))) line))))
    (when record.wire (draw-wire record d colors))
    (when record.marquee
      (let [q record.marquee
            x0 (math.min q.x0 q.x1)
            y0 (math.min q.y0 q.y1)
            w (math.abs (- q.x1 q.x0))
            h (math.abs (- q.y1 q.y0))
            a colors.accent]
        (engine.set-drawing-color d (. a 1) (. a 2) (. a 3) 0.15)
        (engine.set-drawing-border d 1 (. a 1) (. a 2) (. a 3) 0.9)
        (engine.drawing-rect d (+ ox (* z x0)) (+ oy (* z y0)) (* z w) (* z h))
        (engine.set-drawing-border d 0)
        (each [_ node (ipairs (model.nodes-in-rect m q.x0 q.y0 q.x1 q.y1))]
          (outline d record node (. colors :accent) 1))))
    (engine.end-drawing d)))

{: draw-rest : draw-live : draw-over : draw-grid : grid-covers? : colors-of : font-of : ui-font-of : label-boxes
 : FLASH-STEPS}
