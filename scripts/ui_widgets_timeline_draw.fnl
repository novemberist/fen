;; Zeichnen der Zeitleiste (ui_widgets_timeline.fnl). Die Flächen (Lineal, Kopfspalte, Spurfläche) sind
;; Kästen mit Rollen des Themas; hier stehen nur die Zeichnungen darüber:
;;   Spurfläche (Rollbereich): Zeilen und Raster, ruhende Schlüssel, gezogene Schlüssel, Überlagerung (Marke, Rechteck,
;;                             überfahrener Schlüssel)
;;   Kopfspalte (Rollbereich): Namen der Spuren, beim Umordnen die Einfügemarke
;;   Lineal (fest):            Striche, Beschriftungen, Bereiche; darüber der Kopf der Abspielmarke
;;   Markenspur (fest):        Beschriftung der Spur, Marken mit Text und Farbe, die Linie der Abspielmarke (nur mit :markers)
;; Aufgenommen wird nur nach einer Änderung. Spurfläche und Kopfspalte nehmen ein Fenster um die Ansicht auf (eine halbe
;; Ansicht Rand je Seite, `window-of`); Verschieben und Bildlauf darin sind nur der Bildlauf des Rollbereichs (Uniform).
;; Gezeichnet werden nur sichtbare Spuren und Schlüssel in diesem Fenster, dicht gedrängte ausgedünnt (model.CULL).
(local engine (require :engine))
(local model (require :ui_timeline_model))
(local metrics (require :ui_metrics))
(local widgets-theme (require :ui_widgets_theme))
(local {: t} (require :lang))

(local BASE 20000)
(local DEFAULT-COLORS
  {:node [0.09 0.09 0.1 1] :title [0.05 0.05 0.06 1] :border [0.2 0.2 0.2 1] :text [0.9 0.9 0.9 1]
   :title-text [0.9 0.9 0.9 1] :dim [0.5 0.5 0.5 1] :accent [0.21 0.52 0.89 1] :error [0.75 0.01 0.02 1]
   ;; Palette der Marken, solange kein Thema geladen ist (dunkel; das Thema legt die eigene in :marker-tones ab).
   :marker-tones [[0.1 0.09 0.08 1] [0.19 0.06 0.05 1] [0.1 0.1 0.02 1] [0.03 0.12 0.06 1]
                  [0.0 0.12 0.13 1] [0.03 0.1 0.2 1] [0.11 0.07 0.2 1] [0.18 0.06 0.1 1]]})

;; Wiederverwendetes Feld für die Striche des Lineals: keine Tabelle je Strich und Aufnahme.
(local tick-buffer [])

(fn colors-of [record]
  "Farben aus dem Thema (dieselben wie die Knotenfläche: Fläche, Rand, Text, gedämpft, Akzent, ruhige Auswahl). Nach F5
  ist der Modulzustand des Themas leer, bis es neu geladen ist; solange gilt, was das Widget zuletzt sah."
  (let [themed (widgets-theme.graph-colors)]
    (when themed (set record.seen-colors themed))
    (or record.colors record.seen-colors DEFAULT-COLORS)))

(fn pen [d color alpha]
  (engine.set-drawing-color d (. color 1) (. color 2) (. color 3) (or alpha (. color 4))))

(fn mixed [a b amount]
  "Mischung zweier Farben (je vier Zahlen) um amount von a zu b."
  (let [out [0 0 0 1]]
    (for [i 1 3] (tset out i (+ (* (. a i) (- 1 amount)) (* (. b i) amount))))
    out))

(fn soft [colors]
  "Ruhige Auswahlfläche (Grauleiter: :accent-soft); ohne sie der Akzent mit wenig Deckkraft."
  (values (or colors.choice-fill colors.accent) (if colors.choice-fill 1 0.35)))

(fn font-of [record]
  "Schrift der Oberfläche in Textgröße (einmal geladen); Nummer und Größe."
  (let [size (or record.font-size (metrics.get :font-body))]
    (when (not record.face)
      (let [params engine.state.ui-font-params
            scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)
            pixels (math.max 8 (math.floor (+ 0.5 (* size scale))))]
        (set record.face (if params
                             (engine.font-size params.sans pixels params.darken params.linear params.dose)
                             (or record.font 0)))))
    (values record.face size)))

(fn text-mid [d x y row size text]
  (engine.drawing-text d x (+ y (* 0.5 (- row (* size 1.2)))) text))

(fn snapped [v] (math.floor (+ v 0.5)))

(fn group-tint [colors]
  "Deckkraft der Texttinte über einer Gruppenzeile: leicht abgesetzt, eine Stufe über der Spurfläche. Helles Thema
  (dunkle Tinte): etwas mehr, die Mischung hellt sonst kaum auf."
  (if (< (+ (. colors.text 1) (. colors.text 2) (. colors.text 3)) 1.5) 0.07 0.06))

(fn name-x [m entry inset]
  "Linker Rand des Namens einer Zeile in der Kopfspalte (relativ zur Spalte): Spuren ohne Gruppe stehen auf der obersten Ebene
  bündig links (am Anfang des Pfeils der Gruppen, ohne Pfeil und ohne Einzug; ohne Gruppen ist das der Einzug),
  der Name einer Gruppe steht neben ihrem Pfeil, Spuren in einer Gruppe um :tree-indent weiter rechts (wie der Baum der
  Oberfläche)."
  (if entry.group-row (+ inset (metrics.get :tree-twisty-width))
      entry.group (+ inset (metrics.get :tree-twisty-width) (metrics.get :tree-indent))
      inset))

(fn fit-text [text avail size face]
  "Text auf die Breite avail gekürzt, mit Auslassung am Ende („…“), wenn er zu lang ist; leer, wenn nichts passt."
  (if (<= (engine.text-width text size face) avail)
      text
      (do
        (var cut text)
        (while (and (> (length cut) 0) (> (engine.text-width (.. cut "…") size face) avail))
          (set cut (string.gsub cut "[^\128-\191][\128-\191]*$" "")))
        (if (> (length cut) 0) (.. cut "…") ""))))

;; --- Fenster der Aufnahme ---

(fn window-of [m]
  "Zeit- und Zeilenfenster für eine neue Aufnahme: die Ansicht und je Seite eine halbe Ansicht Rand."
  (let [(t0 t1) (model.visible-time m)
        span (- t1 t0)
        height (model.body-height m)]
    {:t0 (- t0 (* 0.5 span)) :t1 (+ t1 (* 0.5 span)) :zoom m.zoom
     :y0 (math.max 0 (- m.scroll (* 0.5 height))) :y1 (+ m.scroll height (* 0.5 height))}))

(fn covers? [rec m]
  "Ob die aufgenommene Zeichnung die jetzige Ansicht noch ganz enthält."
  (let [(t0 t1) (model.visible-time m)]
    (and rec (= rec.zoom m.zoom) (>= t0 rec.t0) (<= t1 rec.t1)
         (>= m.scroll rec.y0) (<= (+ m.scroll (model.body-height m)) rec.y1))))

(fn cx [rec t] (+ BASE (* (- t rec.t0) rec.zoom)))

(fn cy [rec y] (+ BASE (- y rec.y0)))

(fn rows-of [rec m]
  "Erste und letzte Spur im Fenster der Aufnahme."
  (let [n (length m.tracks)]
    (values (math.max 1 (+ 1 (math.floor (/ rec.y0 model.ROW))))
            (math.min n (+ 1 (math.floor (/ rec.y1 model.ROW)))))))

;; --- Spurfläche ---

(fn draw-rows [record]
  "Zeilen (Trennlinien, gewählte Spuren), Raster an den Beschriftungen des Lineals, Ränder der Bereiche."
  (let [m record.model
        rec record.rec
        d (engine.element-visual record.rows)
        colors (colors-of record)
        (r0 r1) (rows-of rec m)
        x0 (cx rec rec.t0)
        x1 (cx rec rec.t1)
        y-top (cy rec rec.y0)
        y-end (cy rec (math.min rec.y1 (model.content-height m)))
        (fill alpha) (soft colors)]
    (engine.begin-drawing d)
    (for [row r0 r1]
      (let [track (. m.tracks row)
            y (cy rec (* model.ROW (- row 1)))]
        (when track.group-row
          (pen d colors.text (group-tint colors))
          (engine.drawing-rect d x0 y (- x1 x0) model.ROW))
        (when (. m.selected-tracks track.sel-key)
          (pen d fill (* 0.5 alpha))
          (engine.drawing-rect d x0 y (- x1 x0) model.ROW))
        (pen d colors.border 0.6)
        (engine.drawing-rect d x0 (+ y model.ROW -1) (- x1 x0) 1)))
    ;; Raster: eine leise Linie je Beschriftung des Lineals.
    (let [frames (model.major-frames m)
          f0 (* frames (math.floor (/ (* rec.t0 m.fps) frames)))
          f1 (* frames (math.ceil (/ (* rec.t1 m.fps) frames)))]
      (pen d colors.border 0.45)
      (var f f0)
      (while (<= f f1)
        (engine.drawing-rect d (snapped (cx rec (/ f m.fps))) y-top 1 (- y-end y-top))
        (set f (+ f frames))))
    ;; Bereiche: Ränder als Linien, außerhalb eines :shade-Bereichs abgedunkelt (Wiedergabebereich wie Blender/Unreal).
    (each [_ range (ipairs m.ranges)]
      (let [(s e) (model.range-shown m range)
            xs (snapped (cx rec s))
            xe (snapped (cx rec e))]
        (when (and range.shade (not= range.kind :loop))
          (engine.set-drawing-color d 0 0 0 0.25)
          (when (> xs x0) (engine.drawing-rect d x0 y-top (- xs x0) (- y-end y-top)))
          (when (< xe x1) (engine.drawing-rect d xe y-top (- x1 xe) (- y-end y-top))))
        ;; Schleifenbereich: Ränder kräftig, solange die Schleife an ist, sonst gedämpft.
        (pen d colors.accent (if (= range.kind :loop) (if record.loop 0.5 0.2) 0.5))
        (engine.drawing-rect d xs y-top 1 (- y-end y-top))
        (engine.drawing-rect d xe y-top 1 (- y-end y-top))))
    (engine.end-drawing d)))

(fn diamond [d x y h]
  (engine.drawing-triangle d (- x h) y x (- y h) (+ x h) y)
  (engine.drawing-triangle d (- x h) y (+ x h) y x (+ y h)))

(fn hold-bar [d rec colors ta tb y inset lo hi]
  "Balken eines gehaltenen Abschnitts zwischen zwei Zeiten (auf die Zeiten lo bis hi beschnitten, Mitte der Zeile y):
  ein Drittel so hoch wie die Raute, gedämpfte Texttinte. inset nimmt an beiden Enden etwas weg (Überlagerung: dort
  liegen Rauten der Ruhelage darunter). Liefert, ob gezeichnet wurde (unter einer Einheit lang entfällt)."
  (let [a (+ (cx rec (math.max lo (math.min ta tb))) inset)
        b (- (cx rec (math.min hi (math.max ta tb))) inset)
        height (/ (* 2 model.KEY-HALF) 3)]
    (when (>= (- b a) 1)
      ;; Helles Thema (dunkle Tinte): die Mischung hellt kaum auf, deshalb mehr Deckkraft.
      (pen d colors.text (if (< (+ (. colors.text 1) (. colors.text 2) (. colors.text 3)) 1.5) 0.3 0.12))
      (engine.drawing-rect d a (- y (* 0.5 height)) (- b a) height)
      true)))

(fn draw-holds [record d colors rec row kind-wanted t0 t1 hits]
  "Abschnitte einer Spur im Zeitfenster t0 bis t1, soweit sie im Zug als kind-wanted liegen (:still, :moves). Gleiche
  Technik wie die Rauten: Binärsuche je Spur im Fenster, nur Sichtbares; Spuren ohne Angabe kosten nichts."
  (let [m record.model
        track (. m.tracks row)
        holds track.holds]
    (when holds
      (let [(i0 i1) (model.hold-range holds t0 t1)
            y (+ (cy rec (* model.ROW (- row 1))) (* 0.5 model.ROW))]
        (var count 0)
        (for [i i0 i1]
          (let [hold (. holds i)]
            (when (= (model.hold-kind m track.id hold) kind-wanted)
              (when (hold-bar d rec colors hold.t0 hold.t1 y 0 t0 t1) (set count (+ count 1))))))
        (+ hits count)))))

(fn draw-keys [record]
  "Ruhende Schlüssel im Fenster der Aufnahme: erst die nicht gewählten, dann die gewählten darüber (je eigene Ausdünnung,
  damit eine Wahl nie unter einem Nachbarn verschwindet). Während eines Zugs fehlen die gewählten (sie liegen im Zug)."
  (let [m record.model
        rec record.rec
        d (engine.element-visual record.keys)
        colors (colors-of record)
        (r0 r1) (rows-of rec m)
        h model.KEY-HALF
        cull model.CULL
        dragging m.drag]
    (set record.stats.keys (+ record.stats.keys 1))
    (var drawn 0)
    (var bars 0)
    (engine.begin-drawing d)
    (engine.set-drawing-snap d false)
    (for [row r0 r1]
      (let [track (. m.tracks row)
            keys track.keys
            chosen (model.chosen-of m track)
            y (+ (cy rec (* model.ROW (- row 1))) (* 0.5 model.ROW))
            (i0 i1) (model.key-range keys rec.t0 rec.t1)]
        (set bars (or (draw-holds record d colors rec row :still rec.t0 rec.t1 bars) bars))
        (when (<= i0 i1)
          ;; Ton der Spur (Palette der Marken, zur Schrift aufgehellt, damit die Raute auf der Fläche steht).
          (if track.tone
              (pen d (mixed (. (or colors.marker-tones DEFAULT-COLORS.marker-tones) track.tone) colors.text 0.35))
              (pen d colors.text 0.85))
          (var last -1e9)
          (for [i i0 i1]
            (let [t (. keys i)]
              (when (not (and chosen (. chosen (model.code t))))
                (let [x (cx rec t)]
                  (when (>= (- x last) cull)
                    (set last x)
                    (set drawn (+ drawn 1))
                    (diamond d x y h))))))
          ;; Im Zug liegen nur die gezogenen Spuren im Zug (Spuren nur zum Ansehen bleiben gewählt stehen).
          ;; Gruppenzeilen stehen nie in dragging.tracks; ihre gewählten Rauten wandern in der Überlagerung mit (sonst
          ;; ein Doppelbild an der alten Stelle).
          (when (and chosen (or (not dragging) (and (not track.group-row) (not (. dragging.tracks track.id)))))
            (var last2 -1e9)
            (for [i i0 i1]
              (let [t (. keys i)]
                (when (. chosen (model.code t))
                  (let [x (cx rec t)]
                    (when (>= (- x last2) cull)
                      (set last2 x)
                      (set drawn (+ drawn 1))
                      (pen d colors.node)
                      (diamond d x y (+ h 1.5))
                      (pen d colors.accent)
                      (diamond d x y h))))))))))
    (engine.end-drawing d)
    (set record.stats.drawn drawn)
    (set record.stats.bars bars)))

(fn live-diamond [d rec colors x row y0 y1]
  "Ein gezogener Schlüssel in der Zeile row (Raute im Akzent mit dunklem Rand); false, wenn die Zeile außerhalb des Fensters liegt."
  (let [h model.KEY-HALF
        y (+ (cy rec (* model.ROW (- row 1))) (* 0.5 model.ROW))]
    (when (and (>= y y0) (<= y y1))
      (pen d colors.node)
      (diamond d x y (+ h 1.5))
      (pen d colors.accent)
      (diamond d x y h)
      true)))

(fn draw-live [record]
  "Die gezogenen Schlüssel an ihrer Ausgangszeit (der Versatz des Zugs ist der Bildlauf ihres Rollbereichs). Nur zu Beginn
  und Ende eines Zugs und bei einem neuen Fenster der Aufnahme; nur die im Fenster, ausgedünnt wie die ruhenden. Damit
  ein Zug sie nicht aus dem Fenster schiebt, reicht das Fenster hier eine Ansicht weiter."
  (let [m record.model
        rec record.rec
        d (engine.element-visual record.live)
        colors (colors-of record)
        h model.KEY-HALF
        cull model.CULL
        drag m.drag
        span (- rec.t1 rec.t0)
        t0 (- rec.t0 span)
        t1 (+ rec.t1 span)
        y0 (cy rec rec.y0)
        y1 (cy rec rec.y1)]
    (set record.stats.live (+ record.stats.live 1))
    (engine.begin-drawing d)
    (engine.set-drawing-snap d false)
    (when drag
      (let [(r0 r1) (rows-of rec m)]
        (for [row r0 r1]
          (draw-holds record d colors rec row :moves t0 t1 0)))
      (var last-track nil)
      (var last -1e9)
      (each [_ entry (ipairs drag.entries)]
        (let [t entry.time]
          (when (and (>= t t0) (<= t t1))
            (when (not= entry.track last-track)
              (set last-track entry.track)
              (set last -1e9))
            (let [x (cx rec t)]
              (when (>= (- x last) cull)
                (let [track (. m.by-id entry.track)
                      group (and m.has-groups track.group (. m.group-by-id track.group))]
                  (when (live-diamond d rec colors x (model.row-of-track m track) y0 y1) (set last x))
                  ;; Offene Gruppe: ihre Zeile zeigt denselben Schlüssel (er wandert mit).
                  (when (and group group.open) (live-diamond d rec colors x group.index y0 y1)))))))))
    (engine.end-drawing d)))

(fn draw-under-head [record d colors]
  "Schlüssel genau unter der Abspielmarke (|Zeit − Marke| < ein halbes Bild, also dasselbe Bild): volle Texttinte, größer,
  mit dunklem Zwischenring (nicht der Akzent, der gehört der Auswahl). Ein gewählter Schlüssel behält seinen Akzent im
  Kern und bekommt den hellen Ring dazu. Nur die Spuren im Fenster, je Spur eine Binärsuche; gezeichnet wird in der
  Überlagerung, die sich mit der Marke ohnehin ändert (kein Neuzeichnen der ruhenden Schlüssel)."
  (let [m record.model
        rec record.rec
        (r0 r1) (rows-of rec m)
        eps (/ 0.5 m.fps)
        h model.KEY-HALF]
    (engine.set-drawing-snap d false)
    (for [row r0 r1]
      (let [track (. m.tracks row)
            keys track.keys
            i (model.lower-bound keys (- m.playhead eps))
            t (. keys i)]
        (when (and t (< (math.abs (- t m.playhead)) eps))
          (let [chosen (let [ch (model.chosen-of m track)] (and ch (. ch (model.code t))))
                x (cx rec t)
                y (+ (cy rec (* model.ROW (- row 1))) (* 0.5 model.ROW))]
            (when (not (and chosen m.drag))
              (pen d colors.text 1)
              (diamond d x y (+ h 3))
              (pen d colors.node)
              (diamond d x y (+ h 1.5))
              (if chosen (pen d colors.accent) (pen d colors.text 1))
              (diamond d x y h))))))
    (engine.set-drawing-snap d true)))

(fn draw-over [record]
  "Überlagerung der Spurfläche: Linie der Abspielmarke, Schlüssel unter der Marke, überfahrener Schlüssel,
  Auswahlrechteck."
  (let [m record.model
        rec record.rec
        d (engine.element-visual record.over)
        colors (colors-of record)
        ;; Die Linie der Marke reicht über das ganze Fenster der Aufnahme: Ein Bildlauf darin nimmt sie nicht neu auf.
        top (cy rec rec.y0)
        bottom (cy rec rec.y1)]
    (set record.stats.over (+ record.stats.over 1))
    (engine.begin-drawing d)
    ;; Abschnitte, von denen nur ein Ende gezogen wird, mit dem jetzigen Versatz (unter den Rauten der Ruhelage).
    (when (and m.drag m.drag.stretch)
      (let [(r0 r1) (rows-of rec m)
            reach (math.abs m.drag.delta)]
        (engine.set-drawing-snap d false)
        (for [row r0 r1]
          (let [track (. m.tracks row)]
            (when (and track.holds (. m.selected track.id))
              (let [(i0 i1) (model.hold-range track.holds (- rec.t0 reach) (+ rec.t1 reach))
                    y (+ (cy rec (* model.ROW (- row 1))) (* 0.5 model.ROW))]
                (for [i i0 i1]
                  (let [hold (. track.holds i)]
                    (when (= (model.hold-kind m track.id hold) :stretch)
                      (let [(ta tb) (model.hold-ends m track.id hold)]
                        (hold-bar d rec colors ta tb y 3 rec.t0 rec.t1))))))))))
      (engine.set-drawing-snap d true))
    (let [hover record.hover]
      (when (and hover (not m.drag))
        (let [track (. m.tracks hover.row)
              t (and track (. track.keys hover.index))]
          (when t
            (let [y (+ (cy rec (* model.ROW (- hover.row 1))) (* 0.5 model.ROW))]
              (engine.set-drawing-snap d false)
              (engine.set-drawing-color d 0 0 0 0)
              (engine.set-drawing-border d 1 (. colors.accent 1) (. colors.accent 2) (. colors.accent 3) 1)
              (engine.set-drawing-radius d 2)
              (engine.drawing-rect d (- (cx rec t) 6) (- y 6) 12 12)
              (engine.set-drawing-radius d 0)
              (engine.set-drawing-border d 0)
              (engine.set-drawing-snap d true))))))
    (draw-under-head record d colors)
    (let [x (snapped (cx rec m.playhead))]
      (pen d colors.accent)
      (engine.drawing-rect d x top 1 (- bottom top)))
    (let [q record.marquee]
      (when q
        (let [a colors.accent
              ;; Lagen des Rechtecks sind relativ zum Widget; in den Inhalt der Aufnahme umgerechnet.
              ta (model.time-at m (math.min q.x0 q.x1))
              tb (model.time-at m (math.max q.x0 q.x1))
              ya (+ (- (math.min q.y0 q.y1) (model.top m)) m.scroll)
              yb (+ (- (math.max q.y0 q.y1) (model.top m)) m.scroll)]
          (engine.set-drawing-color d (. a 1) (. a 2) (. a 3) 0.15)
          (engine.set-drawing-border d 1 (. a 1) (. a 2) (. a 3) 0.9)
          (engine.drawing-rect d (cx rec ta) (cy rec ya) (* rec.zoom (- tb ta)) (- yb ya))
          (engine.set-drawing-border d 0))))
    (engine.end-drawing d)))

;; --- Kopfspalte ---

(fn draw-names [record]
  "Namen der Spuren im Fenster der Aufnahme; gewählte Spuren tragen die ruhige Auswahlfläche."
  (let [m record.model
        rec record.rec
        d (engine.element-visual record.names)
        colors (colors-of record)
        (face size) (font-of record)
        (r0 r1) (rows-of rec m)
        width m.head
        (fill alpha) (soft colors)
        inset (metrics.get :padding)]
    (engine.begin-drawing d)
    (engine.set-drawing-font d face size)
    (engine.set-drawing-clip d BASE (cy rec rec.y0) (- width 1) (- rec.y1 rec.y0))
    (for [row r0 r1]
      (let [track (. m.tracks row)
            y (cy rec (* model.ROW (- row 1)))]
        (when track.group-row
          (pen d colors.text (group-tint colors))
          (engine.drawing-rect d BASE y width model.ROW))
        (when (. m.selected-tracks track.sel-key)
          (pen d fill alpha)
          (engine.drawing-rect d BASE y width model.ROW))
        (pen d colors.border 0.6)
        (engine.drawing-rect d BASE (+ y model.ROW -1) width 1)
        ;; Gruppenzeile: Pfeil (gedämpft) vor dem Namen, der Name in der Textfarbe.
        (when track.group-row
          (let [icon (metrics.get :icon-size-small)
                scale (if (= (engine.ui-units) :dp) (engine.ui-scale) 1)]
            (pen d colors.dim)
            (engine.drawing-symbol d (+ BASE inset (* 0.5 (- (metrics.get :tree-twisty-width) icon)))
                                   (+ y (* 0.5 (- model.ROW icon))) icon icon
                                   (if track.open "chevron-fine-down" "chevron-fine-right")
                                   (math.max 8 (math.floor (+ 0.5 (* icon scale)))))))
        (pen d colors.text)
        ;; Zu lange Namen enden mit „…“ statt hart am Rand der Spalte.
        (let [left (name-x m track inset)]
          (text-mid d (+ BASE left) y model.ROW size (fit-text track.name (- width left inset) size face)))))
    ;; Umordnen: Einfügemarke in der Fuge, nur wenn das Loslassen die Folge ändert.
    (let [r record.reorder]
      (when (and r (not= (model.reorder-target r.info r.gap) r.info.from))
        (pen d colors.accent)
        (engine.drawing-rect d BASE (- (cy rec (* model.ROW (- r.gap 1))) 1) width 2)))
    (engine.end-drawing d)))

;; --- Lineal ---

(fn draw-ruler [record]
  "Striche und Beschriftungen des sichtbaren Teils, darunter je Bereich ein Balken mit Griffen an Anfang und Ende. Lagen
  in Einheiten der Oberfläche (die Zeichnung liegt fest, nur ihr Behälter schneidet ab)."
  (let [m record.model
        d (engine.element-visual record.ruler)
        colors (colors-of record)
        (face size) (font-of record)
        (ox oy) (engine.element-rect record.hit)
        count (model.ticks m tick-buffer)
        bottom (+ oy model.RULER)
        (fill alpha) (soft colors)]
    (set record.stats.ruler (+ record.stats.ruler 1))
    (engine.begin-drawing d)
    (engine.set-drawing-font d face size)
    (for [i 1 count]
      (let [t (. tick-buffer (- (* 3 i) 2))
            labelled (. tick-buffer (* 3 i))
            x (snapped (+ ox (model.x-of m t)))]
        (if labelled
            (do
              (pen d colors.dim)
              (engine.drawing-rect d x (- bottom 8) 1 8)
              (pen d colors.text)
              (text-mid d (+ x 3) oy (- model.RULER 6) size (model.label m t)))
            (do
              (pen d colors.dim 0.7)
              (engine.drawing-rect d x (- bottom 4) 1 4)))))
    (pen d colors.border)
    (engine.drawing-rect d (+ ox m.head) (- bottom 1) (model.body-width m) 1)
    (each [index range (ipairs m.ranges)]
      (let [(s e) (model.range-shown m range)
            y (+ bottom (* model.ROW (- index 1)))
            xs (snapped (+ ox (model.x-of m s)))
            xe (snapped (+ ox (model.x-of m e)))
            hot (and record.range-hover (= record.range-hover.index index) record.range-hover.side)
            loop? (= range.kind :loop)
            quiet? (and loop? (not record.loop))]
        (pen d fill (if quiet? (* 0.4 alpha) alpha))
        (engine.drawing-rect d xs (+ y 2) (- xe xs) (- model.ROW 4))
        ;; Schleifenbereich: Streifen am unteren Rand des Balkens in der Akzentfarbe (gedämpft bei ausgeschalteter Schleife).
        (when loop?
          (pen d colors.accent (if quiet? 0.3 0.9))
          (engine.drawing-rect d xs (+ y model.ROW -4) (- xe xs) 2))
        ;; Beschriftung am sichtbaren Anfang des Balkens und auf ihn beschnitten (auch wenn er links hinausragt).
        (let [left (math.max xs (+ ox m.head))
              ;; Mit :label-outside muss der ganze Name in den Balken passen, sonst steht er davor.
              fits (if range.label-outside
                       (<= (+ (engine.text-width range.label size face) 12) (- xe left))
                       (> xe (+ left 8)))]
          (if fits
              (do
                (if quiet? (pen d colors.dim) (pen d colors.text))
                (engine.set-drawing-clip d left y (- xe left) model.ROW)
                (text-mid d (+ left 6) y model.ROW size range.label)
                (engine.set-drawing-clip d 0 0 0 0))
              ;; Mit :label-outside: Ein zu schmaler Bereich (etwa eine Naht der Länge 0) trägt seinen Namen gedämpft
              ;; links vor dem Anfang, damit die Zeile nicht namenlos bleibt.
              (and range.label-outside (> xs (+ ox m.head 8)))
              (let [width (engine.text-width range.label size face)
                    x0 (math.max (+ ox m.head) (- xs 4 width))]
                (pen d colors.dim)
                (engine.set-drawing-clip d (+ ox m.head) y (- xs (+ ox m.head)) model.ROW)
                (text-mid d x0 y model.ROW size range.label)
                (engine.set-drawing-clip d 0 0 0 0))))
        ;; Griffe nur an Rändern, die sich ziehen lassen (:handles); ein fester Rand ist eine feine gedämpfte Linie.
        (each [_ side (ipairs [:start :end])]
          (let [x (if (= side :start) xs xe)]
            (if (model.handle? range side)
                (do (pen d colors.accent (if quiet? 0.4 1))
                    (engine.drawing-rect d (- x (if (= hot side) 2 (if (= side :start) 1 2))) (+ y 1)
                                         (if (= hot side) 4 3) (- model.ROW 2)))
                (do (pen d colors.dim 0.8)
                    (engine.drawing-rect d (if (= side :start) x (- x 1)) (+ y 2) 1 (- model.ROW 4))))))))
    (when (> (length m.ranges) 0)
      (pen d colors.border)
      (engine.drawing-rect d (+ ox m.head) (+ bottom (model.band-height m) -1) (model.body-width m) 1))
    (engine.end-drawing d)))

;; --- Markenspur ---

(local MARK-GRIP 2)

(fn draw-marker [d record colors face size marker s e left right y shown selected hot]
  "Eine Marke. Abschnitt: Block von s bis e (Lagen in Einheiten der Oberfläche) mit abgeschnittenem Text; Punktmarke: Stiel
  an s und ein Schild rechts daneben mit der Breite des Texts (gemerkt für die Treffer). Auswahl: Rand im Akzent und
  Griffe; Hover: eine Spur heller; die Farbe kommt aus der Palette des Themas (nie der Akzent)."
  (let [tones (or colors.marker-tones DEFAULT-COLORS.marker-tones)
        tone (. tones (or marker.color 1))
        fill (if hot (mixed tone colors.text 0.14) tone)
        edge (mixed tone colors.text 0.3)
        block-y (+ y 4)
        block-h (- model.MARKER-ROW 8)
        section? (> marker.end marker.start)
        xs (snapped s)
        xe (snapped e)
        text (if marker.text marker.text "")
        width (if section?
                  (math.max 3 (- xe xs))
                  (+ 12 (math.min 160 (engine.text-width text size face))))
        x0 (if section? xs (+ xs 1))]
    (when (and shown (not section?)) (set marker.label-w (+ 1 width)))
    (when (and (< x0 right) (> (+ x0 width) left))
      (pen d fill)
      (if selected
          (engine.set-drawing-border d 2 (. colors.accent 1) (. colors.accent 2) (. colors.accent 3) 1)
          (engine.set-drawing-border d 1 (. edge 1) (. edge 2) (. edge 3) 1))
      (engine.set-drawing-radius d 3)
      (engine.drawing-rect d x0 block-y width block-h)
      (engine.set-drawing-radius d 0)
      (engine.set-drawing-border d 0)
      (when (not section?)
        ;; Stiel: die genaue Zeit der Punktmarke, in der Mischung zur Schrift.
        (let [stem (mixed tone colors.text 0.45)]
          (pen d stem)
          (engine.drawing-rect d (- xs 1) (+ y 2) 2 (- model.MARKER-ROW 4))))
      ;; Text im Block, auf ihn beschnitten (auch wenn er links hinausragt).
      (let [cl (math.max x0 left)
            cr (math.min (+ x0 width) right)
            pad (if section? 11 6)
            avail (- cr cl pad 6)]
        (when (> avail 8)
          (pen d colors.text)
          (engine.set-drawing-clip d cl block-y (- cr cl) block-h)
          (text-mid d (+ cl pad) block-y block-h size
                    (if section? (fit-text text avail size face) (fit-text text (- avail 0) size face)))
          (engine.set-drawing-clip d left y (- right left) model.MARKER-ROW)))
      ;; Griffe der gewählten Marke an Anfang und Ende des Abschnitts.
      (when (and selected section? (>= width 24))
        (let [grip (mixed tone colors.text 0.55)]
          (pen d grip)
          (engine.drawing-rect d (+ xs 4) (+ block-y 3) MARK-GRIP (- block-h 6))
          (engine.drawing-rect d (- xe 6) (+ block-y 3) MARK-GRIP (- block-h 6)))))))

(fn draw-marks [record]
  "Markenspur (feste Zeichnung wie das Lineal): Beschriftung links, Marken im Fenster der Spurfläche, die gewählte oben
  (zuletzt), dazu die im Zug gezogene Fassung und die Linie der Abspielmarke. Nur mit :markers in den Daten; sonst leer."
  (let [m record.model
        d (engine.element-visual record.marks)]
    (set record.stats.marks (+ record.stats.marks 1))
    (engine.begin-drawing d)
    (when m.markers
      (let [colors (colors-of record)
            (face size) (font-of record)
            (ox oy) (engine.element-rect record.hit)
            y (+ oy (model.marker-top m))
            left (+ ox m.head)
            right (+ ox m.width)
            drag m.marker-drag
            hover record.marker-hover]
        (engine.set-drawing-font d face size)
        (pen d colors.border)
        (engine.drawing-rect d ox y m.width 1)
        ;; Beschriftung der Spur in der Kopfspalte.
        (pen d colors.dim)
        (engine.set-drawing-clip d ox y (- m.head 1) model.MARKER-ROW)
        (text-mid d (+ ox (metrics.get :padding)) y model.MARKER-ROW size
                  (or record.marker-label (t :w.timeline.markers)))
        (engine.set-drawing-clip d left y (- right left) model.MARKER-ROW)
        ;; Die gewählte Marke zuletzt (oben); die im Zug gezogene mit der gezogenen Lage.
        (for [pass 1 2]
          (each [_ marker (ipairs m.markers)]
            (let [chosen (= marker.id m.marker-sel)]
              (when (= chosen (= pass 2))
                (let [(s e) (model.marker-shown m marker)]
                  (draw-marker d record colors face size marker (+ ox (model.x-of m s)) (+ ox (model.x-of m e))
                               left right y (not drag) chosen
                               (and hover (= hover.id marker.id) (not drag))))))))
        ;; Neue Marke im Aufziehen: Block in der Vorgabefarbe mit dem Akzentrand.
        (when (and drag (= drag.mode :new))
          (draw-marker d record colors face size
                       {:start drag.start :end drag.end :text (t :w.timeline.marker_default) :color 1 :label-w 0}
                       (+ ox (model.x-of m drag.start)) (+ ox (model.x-of m drag.end)) left right y false true false))
        ;; Linie der Abspielmarke über die Spur.
        (let [x (snapped (+ ox (model.x-of m m.playhead)))]
          (when (and (>= x left) (< x right))
            (pen d colors.accent)
            (engine.drawing-rect d x y 1 model.MARKER-ROW)))
        (engine.set-drawing-clip d 0 0 0 0)))
    (engine.end-drawing d)))

(fn draw-head [record]
  "Kopf der Abspielmarke im Lineal: Kasten in der Akzentfarbe mit Bild oder Sekunden:Bilder (wie Blender)."
  (let [m record.model
        d (engine.element-visual record.head-mark)
        colors (colors-of record)
        (face size) (font-of record)
        (ox oy) (engine.element-rect record.hit)
        text (model.label m m.playhead)
        width (+ 8 (engine.text-width text size face))
        x (snapped (+ ox (model.x-of m m.playhead)))]
    (set record.stats.head (+ record.stats.head 1))
    (engine.begin-drawing d)
    (pen d colors.accent)
    (engine.drawing-rect d x (+ oy 1) 1 (- (model.top m) 1))
    (engine.set-drawing-radius d 3)
    (engine.drawing-rect d (snapped (- x (* 0.5 width))) (+ oy 1) (snapped width) (- model.RULER 3))
    (engine.set-drawing-radius d 0)
    (engine.set-drawing-font d face size)
    (pen d colors.node)
    (text-mid d (+ (snapped (- x (* 0.5 width))) 4) (+ oy 1) (- model.RULER 3) size text)
    (engine.end-drawing d)))

{: name-x : BASE : window-of : covers? : cx : cy : draw-rows : draw-keys : draw-live : draw-over : draw-names : draw-ruler
 : draw-head : draw-marks : colors-of : font-of : fit-text}
