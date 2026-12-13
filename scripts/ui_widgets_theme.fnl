;; Themenerweiterung für die Widgets. Die Rollen stehen additiv am Ende der festen Folge von ui_theme:
;; Knopf und Wahl, Werte, Rollen und Listen, Menü und Fenster, Rahmen, Text. Dazu tragen :menu, :popup und :tooltip
;; den Schatten über die Stil-Eigenschaften 8 (Geometrie) und 9 (Farbe); die Rollen :caret und :selection sind die
;; Farben von Marke und Auswahl eines Textfelds.
;;
;; Diese Datei bindet nichts ein: ui_theme.use reicht die Umrechnung sRGB → linear, den Setzer und die Maße herein,
;; ui_text liest text-colors als Vorgabe. Ohne Thema (install nie gerufen) bleibt jedes Bild gleich.
;;
;; Innenabstände stehen in der Reihenfolge des nativen Layouts: links, oben, rechts, unten. pad-x ist waagerecht,
;; pad-y senkrecht. Die Maße kommen aus ui_metrics; das Thema reicht sie als skin herein.
(local metrics (require :ui_metrics))

(local NORMAL 0)
(local HOVER 1)
(local PRESSED 2)
(local FOCUSED 3)
(local DISABLED 4)
(local SELECTED 5)

(local STYLE-FILL 0)
(local STYLE-BORDER 1)
(local STYLE-BORDER-WIDTH 2)
(local STYLE-RADIUS 3)
(local STYLE-TEXT 4)
(local STYLE-PADDING 5)
(local STYLE-FONT 6)
(local STYLE-SIZE 7)
(local STYLE-SHADOW 8)
(local STYLE-SHADOW-COLOR 9)
(local STYLE-EDGE 10)
;; Breite der Linie, die ein Kasten in der Mitte seiner kurzen Seite zeichnet (Stileigenschaft 15).
(local STYLE-LINE 15)

;; Feste Folge der neuen Rollen; die Nummern der bisherigen Rollen bleiben, weil sie danach angelegt werden.
;; :code-gutter: leicht abgesetzter Rand der Zeilennummern im Skripteditor (die Codefläche
;; selbst ist die Rolle :view der Grundfolge; die Farben stehen in `ui_theme.fnl`).
(local roles [:button-flat :check :radio :switch :progress :slider-track :slider-fill :slider-thumb
              :scrollbar-track :scrollbar-thumb :table-header :table-row :splitter :disclosure
              :menu :menu-item :popup :tooltip :tab :tab-strip :statusbar :caret :selection
              ;; Fläche eines Inspektor-Abschnitts (je zweiter Abschnitt) und seine Kopfzeile; das Feld einer
              ;; Vektorkomponente (schmal, ohne Kante — die Kante erzeugte an den runden Ecken einen hellen Punkt);
              ;; die gedeckten Achsfarben der Kennbuchstaben X/Y/Z/W als Rollen (sie überstehen einen Skript-Reload,
              ;; weil sie im Stilvorrat der Engine liegen, nicht im Modulzustand).
              :section :section-header :vector-entry :axis-x :axis-y :axis-z :axis-w
              :code-gutter
              ;; Eigener Zustand der Bildlaufleiste beim Rollen oder Ziehen (breiter und deutlicher als der
              ;; ruhende, fast unsichtbare Griff). Die Rolle ersetzt den Wechsel der Füllung je Leiste.
              :scrollbar-thumb-active
              ;; Grauleiter: Reiter und Band für die Seiten eines Registers im Fenster (Fläche :panel).
              :tab-page :tab-strip-page
              ;; Band hinter den Treffern des Inspektorfilters: der Akzent mit wenig Deckkraft (ruhiger als :selection).
              :filter-hit
              ;; Zelle des kompakten Rasters (Projektbrowser) — wie die Listenzeile, aber ohne Ruhefläche,
              ;; damit ein ruhender Eintrag ohne eigenen Kasten auf der Fläche des Rasters liegt. Am Ende, damit die
              ;; Nummern aller bisherigen Rollen bleiben.
              :grid-cell
              ;; Tätige Linie eines Teilers beim Überfahren und Ziehen. Der Teiler zeichnet seine Linie in
              ;; einem eigenen Element und schaltet dessen Rolle um; die Ruherolle :splitter kann ihren HOVER-Zustand
              ;; nicht tragen, weil der Zeiger auf der Trefferzone über den Flächen liegt.
              :splitter-active])

;; Die Werte des zuletzt geladenen Themas überstehen F5 in engine.state: Sonst fiele nach dem Neuladen der
;; Fokusrahmen eines Felds auf das Blau ohne Thema zurück, weil das Thema beim Neuladen nicht neu angelegt wird.
(fn saved []
  (let [engine (. package.loaded :engine)]
    (and engine engine.state engine.state.ui-widgets-theme-saved)))

(fn save [key value]
  (let [engine (. package.loaded :engine)]
    (when (and engine engine.state)
      (when (not engine.state.ui-widgets-theme-saved) (set engine.state.ui-widgets-theme-saved {}))
      (tset engine.state.ui-widgets-theme-saved key value)))
  value)

;; Farben der Marke und der Markierung aus dem zuletzt geladenen Thema, linear; nil ohne Thema.
(var colors (let [s (saved)] (and s s.colors)))
;; Die Oberflächenschrift (Sans) des zuletzt geladenen Themas; 0 ohne Thema.
(var sans-id (let [s (saved)] (or (and s s.sans-id) 0)))
;; Standardthema geladen (Grauleiter ohne :skin einer Anwendung)? Widgets wählen danach erhabene Rollen
;; (Auswahlfeld `:button`, Schrittknöpfe `:segment`); Themen mit eigener :skin und die Adwaita-Themen behalten ihre
;; Rollen.
(var standard (let [s (saved)] (and s s.standard)))

(fn standard? [] (= standard true))

;; Farben des Bildlaufgriffs (ruhig und tätig), linear; nil ohne Thema.
(var scrollbar-tones (let [s (saved)] (and s s.scrollbar-tones)))

(fn text-colors []
  "Farben für Marke und Markierung eines Textfelds (vier lineare Zahlen) oder nil ohne geladenes Thema."
  colors)

;; Palette der Marken in der Zeitleiste: acht gedeckte Töne in fester Folge (Grau, Rot, Oliv, Grün, Türkis, Blau,
;; Violett, Rosa), OKLCH dunkel L 0,45 und hell L 0,82, Buntheit 0,075 und 0,06; Text darauf mindestens 5,6:1 (dunkel)
;; und 9,2:1 (hell). Kein Akzentton: Der Akzent gehört der Auswahl und dem Fokus.
(local MARKER-TONES
  {:dark [0x585551 0x7a4442 0x585923 0x2f6243 0x066166 0x33587d 0x5c4b79 0x74435b]
   :light [0xc7c3bf 0xe9b5b3 0xc6c89b 0xa6d0b3 0x96d0d3 0xa7c8ea 0xcabce6 0xe3b5ca]})

;; Farben der Kabel und Anschlüsse nach Art des Werts (Unreal, Blender): Pose kräftig, Zahl und Wahrheitswert
;; gedämpft in eigenen Tönen (Grün, Rose), dunkel und hell. Die Fläche nimmt sie mit der Option `:kinds :theme`; ohne die
;; Option bleibt jedes Bild gleich (Materialgraph). Der Materialgraph kann dieselbe Palette später übernehmen.
(local KIND-TONES
  {:dark {:pose 0x6f9fe0 :number 0x7e9c84 :bool 0xa8808a}
   :light {:pose 0x2a67b5 :number 0x4b7b55 :bool 0x9a5361}})

(fn graph-colors []
  "Farben der Knotenfläche (Tabelle mit vier linearen Zahlen je Name) oder nil ohne geladenes Thema."
  (and colors colors.graph))

(fn sans-font []
  "Kennung der Oberflächenschrift (Sans) des Themas; Eingabefelder nehmen sie statt der Monoschrift der Rolle :entry."
  sans-id)

(fn ring-color []
  "Farbe des Fokusrahmens eines Felds (vier lineare Zahlen); Blau ohne Grauleiter-Thema."
  (or (and colors colors.ring) [0.21 0.52 0.89 1]))

(fn ring-width []
  "Breite des Fokusrahmens eines Felds in dp: `:focus-width` der Grauleiter-Themen (1), sonst 2."
  (or (and colors colors.ring-width) 2))

(fn scrollbar-colors []
  "Füllfarben des Bildlaufgriffs für Ruhe und Tätigkeit (je vier lineare Zahlen) oder nil ohne Thema."
  scrollbar-tones)

(fn mix [a b t]
  (+ (* a (- 1 t)) (* b t)))

(fn install [palette helpers]
  "Legt die 33 Rollen der Widgets an und füllt sie aus dem Thema. helpers: :linear (Hexzahl → r g b a), :put
  (Rolle Zustand Eigenschaft a b c d), :skin (Radien und Abstände aus ui_theme). Liefert Tabelle Name → Rolle."
  (let [linear helpers.linear
        put helpers.put
        skin helpers.skin
        ;; Standardthema (Grauleiter ohne :skin einer Anwendung, `ui_theme.standard?`): der Editor.
        quiet-rows helpers.standard
        font helpers.font
        (wr wg wb) (linear (. palette :window))
        (vr vg vb) (linear (. palette :view))
        (iv ig ib) (linear (. palette :panel-view))
        ;; Feldfläche (Adwaita: 10 % Textfarbe über der Ansicht; hell Weiß). Kästchen und Optionsfeld tragen sie,
        ;; damit sie im dunklen Thema neben der Panel-Fläche sichtbar sind; hell bleibt der Wert der Ansicht.
        ;; Eingabefelder (:entry) bleiben in der dunklen Inhaltsfläche; Listen und Bäume in Seitenbereichen
        ;; tragen :panel-view (iv), keine eigene Listenfarbe.
        (er eg eb) (linear (. palette :entry))
        (hr hg hb) (linear (. palette :headerbar))
        (sbr sbg sbb) (linear (. palette :statusbar))
        (cr cg cb) (linear (. palette :card))
        (pr2 pg2 pb2) (linear (or (. palette :popover) (. palette :card)))
        (dr dg db) (linear (. palette :dim))
        (ar ag ab) (linear (. palette :accent))
        (atr atg atb) (linear (. palette :accent-text))
        ;; Grauleiter: gewählte Zeilen tragen die ruhige Fläche :accent-soft mit normalem Text; ohne sie der Akzent.
        (mkr mkg mkb) (linear (or (. palette :accent-mark) (. palette :accent)))
        (sfr sfg sfb) (linear (or (. palette :accent-soft) (. palette :accent)))
        (sfr2 sfg2 sfb2) (linear (or (. palette :accent-soft-text) (. palette :accent-text)))
        (br bg bb) (linear (. palette :border))
        (wr2 wg2 wb2) (linear (. palette :window-text))
        (vr2 vg2 vb2) (linear (. palette :view-text))
        (hr2 hg2 hb2) (linear (. palette :headerbar-text))
        (cr2 cg2 cb2) (linear (. palette :card-text))
        (nr ng nb) (linear (. palette :shade))
        (tr tg tb) (linear (. palette :tint))
        radius (. skin :button-radius)
        card-radius (. skin :card-radius)
        pad-y (. skin :button-padding 1)
        pad-x (. skin :button-padding 2)
        row-y (. skin :row-padding 1)
        font-size (metrics.get :font-body)
        toward (if (> wr 0.5) :shade :tint)
        ;; Zustandssprache: Fokusrand und Deckkraft „gesperrt“ aus der Palette; die Adwaita-Paletten nennen sie
        ;; nicht und behalten 2 dp und 50 %.
        ladder? (not= nil (. palette :ladder))
        ring-width (or (. palette :focus-width) 2)
        fade (or (. palette :disabled-alpha) 0.5)
        ;; Ebene „Popup“ (Menüs, Popups, Hinweise): eigener Flächenton mit Rand eine Stufe weiter und Schatten.
        overlay-hex (or (. palette :overlay) (. palette :popover) (. palette :card))
        (or2 og2 ob2) (linear overlay-hex)
        (obr obg obb) (linear (or (. palette :overlay-border) (. palette :border)))
        shadow-overlay (. palette :shadow-overlay)
        roles-table {}]
    ;; Grauleiter (Paletten mit :accent-soft): Auswahl im Feld in der ruhigen Fläche des Akzents, Fokusrahmen der Felder
    ;; im Fokusring des Akzents (:accent-mark, wie bei Auswahlfeld und Knöpfen); ohne :accent-soft bleibt es beim
    ;; Blau (:ring nil, siehe ring-color).
    (set sans-id (save :sans-id (or helpers.font 0)))
    (set standard (save :standard (= helpers.standard true)))
    (set colors {:caret [mkr mkg mkb 1]
                 :selection (if (. palette :accent-soft) [sfr sfg sfb 0.9] [ar ag ab 0.35])
                 :ring (if (. palette :accent-soft) [mkr mkg mkb 0.8] nil)
                 ;; Eine Fokusrahmenstärke: Felder zeichnen ihren Rahmen selbst, Reiter und Knöpfe tragen
                 ;; `:focus-width`; beide nehmen sie aus dem Thema.
                 :ring-width (if (. palette :accent-soft) ring-width 2)
                 ;; Text- und gedämpfte Farbe für Zeichnungen der Widgets (Drehregler).
                 :text [vr2 vg2 vb2 1] :dim [dr dg db 1]
                 ;; Farben der Knotenfläche; sie zeichnet in Zeichnungen und liest deshalb keine Rollen.
                 :graph (let [(xr xg xb) (linear (or (. palette :destructive) 0xe01b24))
                              ;; Knoten auf der Stufe „erhöht“, Kopf eine Stufe darüber, Wertbalken neutral statt in
                              ;; der Auswahlfarbe.
                              (gtr gtg gtb) (linear (or (. palette :graph-title) (. palette :headerbar)))
                              value-fill (if (. palette :toggle)
                                             (let [(r g b) (linear (. palette :toggle))] [r g b 1])
                                             nil)]
                          {:node [cr cg cb 1] :title [gtr gtg gtb 1] :border [br bg bb 1] :text [cr2 cg2 cb2 1]
                           :title-text [hr2 hg2 hb2 1] :dim [dr dg db 1] :wire [dr dg db 1]
                           :accent [mkr mkg mkb 1] :error [xr xg xb 1] :value-fill value-fill
                           ;; Titel gewählter Knoten: die eine Auswahlfarbe (gewählte Zeilen); ohne ruhige
                           ;; Auswahlfläche (Adwaita) zeichnet die Fläche den Akzent leise.
                           :selection (if (. palette :accent-soft) [sfr sfg sfb 1] nil)
                           ;; Laufender Zustand (Abspielzeichen, Anteilsbalken): der Ton „Erfolg“ der Signale, nicht
                           ;; der Akzent (der gehört der Wahl).
                           :running (when (. palette :success)
                                      (let [(r g b) (linear (. palette :success))] [r g b 1]))
                           :kinds (let [tones (. KIND-TONES (if (> wr 0.5) :light :dark))
                                        result {}]
                                    (each [name hex (pairs tones)]
                                      (let [(r g b) (linear hex)] (tset result name [r g b 1])))
                                    result)
                           :marker-tones (icollect [_ hex (ipairs (. MARKER-TONES (if (> wr 0.5) :light :dark)))]
                                           (let [(r g b) (linear hex)] [r g b 1]))
                           ;; Gewählte Zelle der Knotenleiste (Vorschauform, Licht): die ruhige Akzentfläche der Wahl.
                           ;; Im Standardthema „an“ wie die Wahl der Leisten (neutrale Stufe :toggle).
                           :choice-fill (if (and quiet-rows (. palette :toggle))
                                            (let [(r g b) (linear (. palette :toggle))] [r g b 1])
                                            (. palette :accent-soft) [sfr sfg sfb 1]
                                            nil)})})
    ;; Überlagerungsleiste wie bei GNOME — ein heller (bzw. im hellen Thema dunkler) Griff mit wenig Deckkraft,
    ;; beim Überfahren, Rollen oder Ziehen deutlicher. Keine sichtbare Bahn.
    (set scrollbar-tones {:normal [dr dg db 0.08] :active [dr dg db 0.30]})
    (save :colors colors)
    (save :scrollbar-tones scrollbar-tones)
    (fn role [name]
      (let [number (helpers.role name)]
        (tset roles-table name number)
        number))
    ;; Grauleiter: Liegt die Basis auf der Leiter der Palette, ist hover/pressed eine Nachbarstufe statt einer Mischung.
    (fn ladder-shift [base amount]
      (let [l (. palette :ladder)]
        (when l
          (var found nil)
          (each [i v (ipairs l) ] (when (= v base) (set found i)))
          (when found
            (let [n (if (< amount 0.02) 0 (<= amount 0.09) 1 (<= amount 0.16) 2 3)]
              (linear (. l (math.min (length l) (+ found n)))))))))
    (fn shade [base amount]
      (let [(lr lg lb) (ladder-shift base amount)]
        (if lr
            (values lr lg lb)
            (let [(r g b) (linear base)
                  (mr mg mb) (linear (. palette toward))]
              (values (mix r mr amount) (mix g mg amount) (mix b mb amount))))))
    ;; Wie shade, aber mit voller Deckkraft: als letztes Argument von put braucht die Füllung vier Werte.
    (fn shade4 [base amount]
      (let [(r g b) (shade base amount)]
        (values r g b 1)))
    ;; Eine Fläche mit Zuständen; hover und pressed mischen in linearem Raum wie die Basisrollen.
    (fn surface [number base base-text amount]
      (let [(r g b) (linear base) (sr sg sb) (linear base-text)]
        (put number NORMAL STYLE-FILL r g b 1)
        (put number NORMAL STYLE-TEXT sr sg sb 1)
        (put number NORMAL STYLE-RADIUS radius radius radius radius)
        (put number NORMAL STYLE-PADDING pad-x pad-y pad-x pad-y)
        (let [(x y z) (shade base amount)]
          (put number HOVER STYLE-FILL x y z 1))
        (let [(x y z) (shade base (* 2 amount))]
          (put number PRESSED STYLE-FILL x y z 1))))
    (fn focus-ring [number]
      (put number FOCUSED STYLE-BORDER mkr mkg mkb (if (. palette :accent-soft) 0.8 0.5))
      (put number FOCUSED STYLE-BORDER-WIDTH ring-width))
    ;; Gesperrt ohne Hover: Grauleiter-Themen nennen für „gesperrt“ die Ruhefläche ausdrücklich, sonst erbte der
    ;; Zustand die Füllung von hover oder gedrückt.
    (fn disabled-fill [number r g b a]
      (when ladder? (put number DISABLED STYLE-FILL r g b a)))
    ;; Kante (Tiefe): Anteil oben und unten, Breite aus dem Thema. Positiv hellt auf, negativ dunkelt ab.
    (fn edge [number state top bottom]
      (let [lift (. palette :edge-lift)
            scale (or (. palette :edge-scale) 1)
            top (* top scale)
            bottom (* bottom scale)]
        (put number state STYLE-EDGE
             (if (> top 0) (math.min 0.9 (* top lift)) top)
             (if (> bottom 0) (math.min 0.9 (* bottom lift)) bottom)
             (metrics.get :edge-width) 0)))

    ;; Knopf und Wahl
    (let [number (role :button-flat)]
      (surface number (. palette :card) (. palette :card-text) 0.06)
      (put number NORMAL STYLE-FILL cr cg cb 0)
      ;; Fiele im dunklen Thema „gedrückt“ (Kopfleiste S4 zwei Stufen weiter, S6) genau auf „an“ (`:toggle` S6),
      ;; liegt „gedrückt“ eine Stufe weiter (S7); „an“ bleibt.
      (when (. palette :toggle)
        (let [(pr pg pb) (shade (. palette :card) 0.12)
              (tr tg tb) (linear (. palette :toggle))]
          (when (and (< (math.abs (- pr tr)) 0.002) (< (math.abs (- pg tg)) 0.002) (< (math.abs (- pb tb)) 0.002))
            (put number PRESSED STYLE-FILL (shade4 (. palette :card) 0.2)))))
      ;; Gewählt (Umschalter der Werkzeugleiste): Akzentfläche mit heller Schrift; das Symbol darauf trägt die
      ;; Rolle :symbol-on-fill und wird dort weiß.
      (if (. palette :toggle)
          ;; Grauleiter: gewählt (eingeschaltet) ist eine hellere neutrale Fläche, kein Akzent; das Symbol bleibt normal.
          (let [(gr gg gb) (linear (. palette :toggle))]
            (put number SELECTED STYLE-FILL gr gg gb 1)
            (put number SELECTED STYLE-TEXT cr2 cg2 cb2 1))
          (do
            (put number SELECTED STYLE-FILL ar ag ab 1)
            (put number SELECTED STYLE-TEXT atr atg atb 1)))
      (focus-ring number)
      (put number DISABLED STYLE-TEXT cr2 cg2 cb2 fade)
      (disabled-fill number cr cg cb 0))
    (let [number (role :check)]
      (put number NORMAL STYLE-FILL er eg eb 1)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-BORDER br bg bb 1)
      (put number NORMAL STYLE-BORDER-WIDTH 1)
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number NORMAL STYLE-PADDING (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small))
      (edge number NORMAL -0.28 0)
      (put number HOVER STYLE-FILL (shade4 (. palette :entry) 0.06))
      (focus-ring number)
      (put number SELECTED STYLE-FILL ar ag ab 1)
      (put number SELECTED STYLE-TEXT atr atg atb 1)
      (edge number SELECTED 0.06 -0.18)
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade)
      (put number DISABLED STYLE-BORDER br bg bb fade)
      ;; Auch in den Adwaita-Themen trägt das gesperrte Kästchen die Ruhefläche, sonst bliebe die gewählte
      ;; Akzentfläche stehen und der gedämpfte Haken hätte unter 3:1.
      (put number DISABLED STYLE-FILL er eg eb 1)
      (edge number DISABLED -0.08 0))
    ;; Der Kreis kommt aus dem Rechteck: das Optionsfeld setzt seinen Radius selbst.
    (let [number (role :radio)]
      (put number NORMAL STYLE-FILL er eg eb 1)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-BORDER br bg bb 1)
      (put number NORMAL STYLE-BORDER-WIDTH 1)
      (put number NORMAL STYLE-PADDING (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small))
      (edge number NORMAL -0.28 0)
      (put number HOVER STYLE-BORDER (shade4 (. palette :entry) 0.2))
      (focus-ring number)
      (put number SELECTED STYLE-FILL ar ag ab 1)
      (put number SELECTED STYLE-TEXT atr atg atb 1)
      (edge number SELECTED 0.06 -0.18)
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade)
      (edge number DISABLED -0.08 0))
    (let [number (role :switch)]
      (put number NORMAL STYLE-FILL dr dg db 0.5)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-RADIUS (. skin :switch-radius) (. skin :switch-radius) (. skin :switch-radius) (. skin :switch-radius))
      (edge number NORMAL -0.25 0)
      (put number HOVER STYLE-FILL dr dg db 0.6)
      (focus-ring number)
      (put number SELECTED STYLE-FILL ar ag ab 1)
      (put number SELECTED STYLE-TEXT atr atg atb 1)
      (edge number SELECTED 0.06 -0.18)
      (put number DISABLED STYLE-FILL dr dg db 0.25)
      (edge number DISABLED 0 0))

    ;; Werte
    (let [number (role :progress)]
      (put number NORMAL STYLE-FILL ar ag ab 1)
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number DISABLED STYLE-FILL ar ag ab fade))
    (let [number (role :slider-track)]
      ;; Grauleiter: eine schmale Mulde in der Fläche der Eingabefelder; die Füllung (slider-fill) ist heller als sie.
      (if (and (. palette :toggle) (> vr2 0.5))
          (put number NORMAL STYLE-FILL er eg eb 1)
          (. palette :toggle)
          (put number NORMAL STYLE-FILL dr dg db 0.25)
          (put number NORMAL STYLE-FILL dr dg db 0.35))
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (edge number NORMAL -0.25 0)
      (put number DISABLED STYLE-FILL dr dg db 0.2)
      (edge number DISABLED 0 0))
    (let [number (role :slider-fill)]
      ;; Grauleiter: die Füllung ist die helle Stufe der Leiter (:toggle), kein Akzent; der Akzent bleibt dem Fokus und
      ;; dem Griff eines gerade gezogenen Reglers (slider-thumb PRESSED).
      (if (. palette :toggle)
          (let [(gr gg gb) (linear (. palette :toggle))] (put number NORMAL STYLE-FILL gr gg gb 1))
          (put number NORMAL STYLE-FILL ar ag ab 1))
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number DISABLED STYLE-FILL ar ag ab fade))
    (if (and quiet-rows helpers.raised-thumb)
      ;; Im Standardthema ist der Griff (Schalter, Regler) erhaben wie der Standardknopf (Tiefe aus
      ;; der Palette, `ui_theme.raised-surface`); gezogen trägt er weiter den Akzent.
      (helpers.raised-thumb (role :slider-thumb))
      (let [number (role :slider-thumb)]
        (put number NORMAL STYLE-FILL cr cg cb 1)
        (put number NORMAL STYLE-BORDER br bg bb 1)
        (put number NORMAL STYLE-BORDER-WIDTH 1)
        (put number NORMAL STYLE-RADIUS radius radius radius radius)
        (edge number NORMAL 0.08 -0.30)
        (put number HOVER STYLE-FILL (shade4 (. palette :card) 0.08))
        (if (. palette :toggle)
            (put number PRESSED STYLE-FILL mkr mkg mkb 1)
            (put number PRESSED STYLE-FILL (shade4 (. palette :card) 0.14)))
        (focus-ring number)
        (put number DISABLED STYLE-FILL cr cg cb fade)
        (edge number DISABLED 0.04 -0.10)))

    ;; Rollen und Listen
    (let [number (role :scrollbar-track)]
      (put number NORMAL STYLE-FILL vr vg vb 0)
      (put number NORMAL STYLE-RADIUS radius radius radius radius))
    ;; Kein sichtbares Grau; der Griff ist ein schmaler, halbtransparenter Streifen im Ton der Ansicht.
    ;; Die Leiste setzt Breite und Rundung je nach Ruhe und Tätigkeit (ui_widgets_scrollbar).
    (let [number (role :scrollbar-thumb)
          normal (. scrollbar-tones :normal)
          active (. scrollbar-tones :active)]
      (put number NORMAL STYLE-FILL (. normal 1) (. normal 2) (. normal 3) (. normal 4))
      (put number NORMAL STYLE-RADIUS (metrics.get :scroll-thumb-radius) (metrics.get :scroll-thumb-radius)
           (metrics.get :scroll-thumb-radius) (metrics.get :scroll-thumb-radius))
      (put number HOVER STYLE-FILL (. normal 1) (. normal 2) (. normal 3) (. active 4))
      (put number PRESSED STYLE-FILL (. normal 1) (. normal 2) (. normal 3) (. active 4)))
    (let [number (role :scrollbar-thumb-active)
          active (. scrollbar-tones :active)]
      (put number NORMAL STYLE-FILL (. active 1) (. active 2) (. active 3) (. active 4))
      (put number NORMAL STYLE-RADIUS (metrics.get :scroll-thumb-radius-active)
           (metrics.get :scroll-thumb-radius-active) (metrics.get :scroll-thumb-radius-active)
           (metrics.get :scroll-thumb-radius-active))
      (put number HOVER STYLE-FILL (. active 1) (. active 2) (. active 3) (. active 4))
      (put number PRESSED STYLE-FILL (. active 1) (. active 2) (. active 3) (. active 4)))
    (let [number (role :table-header)]
      (put number NORMAL STYLE-FILL hr hg hb 1)
      (put number NORMAL STYLE-TEXT hr2 hg2 hb2 1)
      (put number NORMAL STYLE-SIZE font-size)
      (put number NORMAL STYLE-PADDING pad-x row-y pad-x row-y)
      ;; Kopfzeile: Licht oben, dunkle Unterkante zum Trenner der Zeilen.
      (edge number NORMAL 0.04 -0.30)
      (put number DISABLED STYLE-TEXT hr2 hg2 hb2 fade))
    (let [number (role :table-row)]
      ;; Baum- und Listenzeilen in Seitenbereichen liegen nur eine kleine Tonstufe über der Seitenfläche
      ;; (:panel-view), nicht auf der vollen Inhaltsfläche; die Auswahl bleibt der Akzent.
      ;; Im Standardthema (Editor) liegen die Zeilen ohne eigene Fläche und ohne Trennkante auf dem Bereich; Überfahren
      ;; hebt die Zeile eine Stufe über den Bereich, gewählt bleibt die Auswahlfarbe (wie Godot, VS Code und Blenders
      ;; Outliner). Mit der Stufe `:panel-view` fiele Hover dort auf den Bereichston und wäre unsichtbar. Themen mit
      ;; eigener :skin und die Adwaita-Themen behalten Fläche und Kante.
      (put number NORMAL STYLE-FILL iv ig ib (if quiet-rows 0 1))
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      ;; `:corners :round`: gewählte und überfahrene Zeilen mit kleinem Radius (skin :row-radius); sonst eckig.
      (when (. skin :row-radius)
        (put number NORMAL STYLE-RADIUS (. skin :row-radius) (. skin :row-radius) (. skin :row-radius) (. skin :row-radius)))
      (put number NORMAL STYLE-SIZE font-size)
      (put number NORMAL STYLE-PADDING pad-x row-y pad-x row-y)
      ;; Feine Unterkante als Zeilentrenner (kein eigenes Exemplar, der Shader zeichnet das Band).
      (when (not quiet-rows) (edge number NORMAL 0 -0.10))
      (put number HOVER STYLE-FILL (shade4 (. palette (if quiet-rows :panel :panel-view)) 0.05))
      (put number SELECTED STYLE-FILL sfr sfg sfb 1)
      (put number SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1)
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade)
      (disabled-fill number iv ig ib (if quiet-rows 0 1)))
    (let [number (role :splitter)]
      ;; Eine 1-dp-Linie in der Mitte (Stileigenschaft 15). Das Maß des Teilers ist die Trefferzone; bei einem 1 dp
      ;; breiten Teiler füllt die Linie das Element, bei einer breiteren Zone steht sie in der Mitte. Die Trefferzone
      ;; selbst ist durchsichtig.
      (put number NORMAL STYLE-FILL br bg bb 1)
      (put number NORMAL STYLE-LINE 1)
      (put number HOVER STYLE-FILL ar ag ab 1)
      (put number PRESSED STYLE-FILL ar ag ab 1))
    (let [number (role :splitter-active)]
      (put number NORMAL STYLE-FILL ar ag ab 1)
      (put number NORMAL STYLE-LINE 1))
    (let [number (role :disclosure)]
      (put number NORMAL STYLE-FILL 0 0 0 0)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-SIZE font-size)
      ;; Zustandssprache: Hover ändert nur Flächen, nie die Textfarbe (Grauleiter); Adwaita behält den Akzent.
      (when (not ladder?) (put number HOVER STYLE-TEXT ar ag ab 1))
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade))

    ;; Menü und Fenster: der Schatten kommt aus dem Stil (Eigenschaften 8 und 9).
    (let [number (role :menu)]
      (put number NORMAL STYLE-FILL pr2 pg2 pb2 1)
      (put number NORMAL STYLE-TEXT cr2 cg2 cb2 1)
      (put number NORMAL STYLE-BORDER obr obg obb 1)
      (put number NORMAL STYLE-BORDER-WIDTH 1)
      ;; Rundere Ecken (`:corners :round`): das Menü trägt den Radius der Karten (skin :menu-radius), sonst den der Knöpfe.
      (let [menu-radius (or (. skin :menu-radius) radius)]
        (put number NORMAL STYLE-RADIUS menu-radius menu-radius menu-radius menu-radius))
      (put number NORMAL STYLE-PADDING (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small))
      (edge number NORMAL 0.04 -0.16)
      (let [shadow (or shadow-overlay [0 3 10 1 0.30])]
        (put number NORMAL STYLE-SHADOW (. shadow 1) (. shadow 2) (. shadow 3) (. shadow 4))
        (put number NORMAL STYLE-SHADOW-COLOR nr ng nb (. shadow 5))))
    (let [number (role :menu-item)]
      (put number NORMAL STYLE-FILL cr cg cb 0)
      (put number NORMAL STYLE-TEXT cr2 cg2 cb2 1)
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number NORMAL STYLE-PADDING pad-x row-y pad-x row-y)
      (put number NORMAL STYLE-SIZE font-size)
      ;; Hover eine Stufe über der Fläche, auf der die Zeile liegt: im Menü die Popup-Fläche (Grauleiter).
      (let [under (if ladder? overlay-hex (. palette :card))]
        (put number HOVER STYLE-FILL (shade4 under 0.08))
        (put number FOCUSED STYLE-FILL (shade4 under 0.08)))
      (put number SELECTED STYLE-FILL sfr sfg sfb 1)
      (put number SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1)
      (put number DISABLED STYLE-TEXT cr2 cg2 cb2 fade)
      (disabled-fill number cr cg cb 0))
    (let [number (role :popup)]
      (put number NORMAL STYLE-FILL pr2 pg2 pb2 1)
      (put number NORMAL STYLE-TEXT cr2 cg2 cb2 1)
      (put number NORMAL STYLE-BORDER obr obg obb 1)
      (put number NORMAL STYLE-BORDER-WIDTH 1)
      (put number NORMAL STYLE-RADIUS card-radius card-radius card-radius card-radius)
      (put number NORMAL STYLE-PADDING (metrics.get :padding) (metrics.get :padding) (metrics.get :padding) (metrics.get :padding))
      (edge number NORMAL 0.04 -0.16)
      (let [shadow (or shadow-overlay [0 4 14 1 0.30])]
        (put number NORMAL STYLE-SHADOW (. shadow 1) (. shadow 2) (. shadow 3) (. shadow 4))
        (put number NORMAL STYLE-SHADOW-COLOR nr ng nb (. shadow 5))))
    (let [number (role :tooltip)]
      ;; In den Grauleiter-Themen liegt der Hinweis auf der Fläche der Popups mit 1-dp-Rand (wie Godot, Unity und
      ;; Unreal), nicht als fast schwarzer Kasten außerhalb der Palette. Die Adwaita-Paletten behalten Schwarz mit
      ;; weißer Schrift.
      (if (. palette :ladder)
          (do
            (put number NORMAL STYLE-FILL pr2 pg2 pb2 1)
            (put number NORMAL STYLE-TEXT cr2 cg2 cb2 1)
            (put number NORMAL STYLE-BORDER obr obg obb 1)
            (put number NORMAL STYLE-BORDER-WIDTH 1))
          (do
            (put number NORMAL STYLE-FILL nr ng nb 0.85)
            (put number NORMAL STYLE-TEXT tr tg tb 1)))
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number NORMAL STYLE-PADDING (metrics.get :padding) (metrics.get :gap-small) (metrics.get :padding) (metrics.get :gap-small))
      (put number NORMAL STYLE-SIZE font-size)
      (edge number NORMAL 0.04 0)
      (let [shadow (or (. palette :shadow-hint) [0 2 6 0 0.28])]
        (put number NORMAL STYLE-SHADOW (. shadow 1) (. shadow 2) (. shadow 3) (. shadow 4))
        (put number NORMAL STYLE-SHADOW-COLOR nr ng nb (. shadow 5))))
    ;; Reiter. Grauleiter („erhaben“): Das Reiterband liegt eine Stufe dunkler als der Inhalt; ein nicht gewählter Reiter
    ;; liegt flach auf dem Band (gedimmter Text, Hover zur Hälfte zum Inhalt), der gewählte trägt dieselbe Fläche wie der
    ;; Inhalt darunter, ohne Kante am Fuß (das Band zeichnet keine Unterkante), oben mit der Lichtkante der Tiefe. Die
    ;; Palette nennt dafür :tab-band (Band; Inhalt ist die Kopfzeile :headerbar des Dokuments darunter) und :tab-page-band
    ;; für die Seiten eines Registers im Fenster (Einstellungen; Inhalt ist die Fläche :panel). Ohne :tab-band nimmt
    ;; der Reiter die Fläche :view und das Band :headerbar.
    (fn tab-pair [name strip-name content-hex band-hex]
      (let [number (role name)
            strip (role strip-name)
            (cr0 cg0 cb0) (linear (if (and band-hex content-hex) content-hex (. palette :view)))
            (bbr bbg bbb) (linear (or band-hex (. palette :headerbar)))]
        (put number NORMAL STYLE-FILL (if band-hex bbr cr0) (if band-hex bbg cg0) (if band-hex bbb cb0) 0)
        (put number NORMAL STYLE-TEXT dr dg db 1)
        (put number NORMAL STYLE-RADIUS radius radius 0 0)
        (put number NORMAL STYLE-PADDING pad-x (metrics.get :gap-small) pad-x (metrics.get :gap-small))
        (put number NORMAL STYLE-SIZE font-size)
        ;; Reiter tragen die Oberflächenschrift (sonst fiele der Titel auf die Pixelschrift zurück).
        (when font (put number NORMAL STYLE-FONT font))
        ;; Zustandssprache: Hover hellt nur die Fläche auf (Grauleiter); die Adwaita-Paletten hellen den Text auf.
        (when (not band-hex) (put number HOVER STYLE-TEXT vr2 vg2 vb2 1))
        (when band-hex
          (put number HOVER STYLE-FILL (mix bbr cr0 0.5) (mix bbg cg0 0.5) (mix bbb cb0 0.5) 1))
        (focus-ring number)
        (put number SELECTED STYLE-FILL cr0 cg0 cb0 1)
        (put number SELECTED STYLE-TEXT vr2 vg2 vb2 1)
        (edge number SELECTED 0.06 0)
        (put number DISABLED STYLE-TEXT dr dg db fade)
        (when band-hex (put number DISABLED STYLE-FILL bbr bbg bbb 0))
        (put strip NORMAL STYLE-FILL bbr bbg bbb 1)
        (put strip NORMAL STYLE-TEXT hr2 hg2 hb2 1)
        (put strip NORMAL STYLE-PADDING (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small) (metrics.get :padding-small))
        (if band-hex
            (edge strip NORMAL 0 0)
            (edge strip NORMAL 0.04 -0.30))))
    (tab-pair :tab :tab-strip (. palette :headerbar) (. palette :tab-band))
    (tab-pair :tab-page :tab-strip-page (. palette :panel) (. palette :tab-page-band))

    ;; Rahmen
    (let [number (role :statusbar)]
      (put number NORMAL STYLE-FILL sbr sbg sbb 1)
      (put number NORMAL STYLE-TEXT dr dg db 1)
      (put number NORMAL STYLE-PADDING (metrics.get :padding) (metrics.get :gap-small) (metrics.get :padding) (metrics.get :gap-small))
      (put number NORMAL STYLE-SIZE font-size)
      ;; Statuszeilen tragen die Oberflächenschrift.
      (when font (put number NORMAL STYLE-FONT font))
      (edge number NORMAL 0.04 -0.10))

    ;; Text: die Farben stehen als Rollen bereit; die Vorgabe der Marke liest ui_text über text-colors.
    (let [number (role :caret)]
      (put number NORMAL STYLE-TEXT mkr mkg mkb 1))
    (let [number (role :selection)]
      (put number NORMAL STYLE-FILL ar ag ab 0.35)
      (put number NORMAL STYLE-TEXT ar ag ab 1))
    ;; Fläche eines Inspektor-Abschnitts, eine Stufe von der Inhaltsfläche abgesetzt (hell dunkler, dunkel
    ;; heller), und seine Kopfzeile, eine Stufe von der Seitenfläche weg (hell dunkler, dunkel heller).
    (let [number (role :filter-hit)]
      (put number NORMAL STYLE-FILL ar ag ab 0.07))
    (let [number (role :section)]
      ;; Nur eine kleine Tonstufe neben der Panel-Fläche; Abschnitte werden durch Ton und Abstand getrennt,
      ;; nicht durch Linien.
      (put number NORMAL STYLE-FILL (shade4 (. palette :panel) (if (. palette :ladder) 0 0.012)))
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1))
    (let [number (role :section-header)]
      ;; Gruppenkopf wie in GNOME/Godot: eine Stufe über der Fläche, keine Kante und keine Trennlinie.
      (put number NORMAL STYLE-FILL (shade4 (. palette :panel) 0.035))
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-SIZE font-size)
      (put number NORMAL STYLE-PADDING pad-x row-y pad-x row-y)
      (put number HOVER STYLE-FILL (shade4 (. palette :panel) (if (. palette :ladder) 0.1 0.055))))
    ;; Ein Feld einer Vektorkomponente: dieselbe Feldfläche wie :entry, ohne Kante. Die Felder sind so breit wie
    ;; Zahlenfelder (drei lesbare Zahlen) und tragen deshalb denselben Eckenradius wie :entry und die Zahlenfelder
    ;; darunter. Rand und Innenabstand wie beim Feld.
    (let [number (role :vector-entry)
          field-radius (metrics.get :radius)]
      (put number NORMAL STYLE-FILL er eg eb 1)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-BORDER br bg bb 1)
      (put number NORMAL STYLE-BORDER-WIDTH 1)
      (put number NORMAL STYLE-RADIUS field-radius field-radius field-radius field-radius)
      (put number NORMAL STYLE-PADDING (metrics.get :vector-inset) 0 (metrics.get :vector-inset) 0)
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade))
    ;; Kennzeichnung der Vektorkomponenten: eine schmale, gedeckte Markierung am Feldrand statt farbiger
    ;; Buchstaben. Dieselbe Rolle trägt Füllung (Marke) und Textfarbe (etwa für Prüfungen und Aufrufer).
    ;; Im hellen Grauleiter-Thema läge die Marke mit 38 % auf dem weißen Feld fast unsichtbar; dort trägt sie 85 %, so
    ;; wirkt sie so gesättigt wie dunkel mit 38 %.
    (each [_ key (ipairs [:axis-x :axis-y :axis-z :axis-w])]
      (let [number (role key)
            (r g b) (linear (. palette key))
            mark-alpha (if (and (. palette :ladder) (= toward :shade)) 0.85 0.38)]
        (put number NORMAL STYLE-FILL r g b mark-alpha)
        (put number NORMAL STYLE-TEXT r g b 0.8)
        (put number DISABLED STYLE-FILL r g b 0.2)
        (put number DISABLED STYLE-TEXT r g b 0.4)))
    ;; Rand der Zeilennummern im Skripteditor. Die Quelltextfläche ist die Rolle :view der Grundfolge; der
    ;; Rand ist ein Ton daneben, ohne Rand und Rundung, weil das Zellraster die Zellen selbst zeichnet.
    (let [number (role :code-gutter)
          (r g b) (linear (. palette :code-gutter))
          (tr tg tb) (linear (. palette :view-text))]
      (put number NORMAL STYLE-FILL r g b 1)
      (put number NORMAL STYLE-TEXT tr tg tb 1))
    ;; Zelle des kompakten Rasters (Projektbrowser). Dieselben Zustände wie die Listenzeile, nur ohne
    ;; Ruhefläche: Ein ruhender Eintrag liegt ohne Kasten auf der Fläche des Rasters, Überfahren und Auswahl zeichnen
    ;; wie bei Baum- und Listenzeilen. Additiv — ohne Element mit dieser Rolle ändert sich kein Bild.
    (let [number (role :grid-cell)]
      (put number NORMAL STYLE-FILL 0 0 0 0)
      (put number NORMAL STYLE-TEXT vr2 vg2 vb2 1)
      (put number NORMAL STYLE-SIZE font-size)
      (put number NORMAL STYLE-PADDING pad-x row-y pad-x row-y)
      (when (. skin :row-radius)
        (put number NORMAL STYLE-RADIUS (. skin :row-radius) (. skin :row-radius) (. skin :row-radius)
             (. skin :row-radius)))
      ;; Das Raster liegt auf der Fläche `:panel` (S3); eine Stufe über `:panel-view` (S2) ist genau S3, das Überfahren
      ;; wäre unsichtbar. Auf der Grauleiter nimmt Hover deshalb die Stufe über `:panel`; die Adwaita-Paletten (ohne
      ;; Leiter) mischen von `:panel-view` aus.
      (put number HOVER STYLE-FILL (shade4 (if (. palette :ladder) (. palette :panel) (. palette :panel-view)) 0.05))
      (put number SELECTED STYLE-FILL sfr sfg sfb 1)
      (put number SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1)
      (put number DISABLED STYLE-TEXT vr2 vg2 vb2 fade))
    (each [_ name (ipairs roles)]
      (assert (. roles-table name) (.. "ui_widgets_theme: Rolle fehlt: " (tostring name))))
    roles-table))

;; Rollen der Zustandssprache, die `ui_theme.use` erst nach `:tile` anlegt, damit keine vorhandene Rollennummer sich
;; verschiebt.
;;   :choice    eine Wahl aus mehreren ohne eigene Ruhefläche (Werkzeug der Ansichtsleiste, Navigationsart, Filterchip,
;;              Segment): Hover eine Stufe heller, gewählt die ruhige Akzentfläche mit ihrem Text, gesperrt 40 %.
;;   :tab-mark  die 2-dp-Akzentlinie oben am gewählten Reiter (ein Kasten je Reiterleiste, `ui_tab_mark.fnl`).
;;   :menu-separator  Trenner im Popup (Menü, Kontextmenü): der Rand der Popup-Ebene (`:overlay-border`). `:separator`
;;              (Rand S5) läge im dunklen Thema auf dem Popup-Ton S5 und wäre unsichtbar. Ohne `:overlay-border`
;;              (Adwaita) gleich `:border`, also wie `:separator`.
(local state-roles [:choice :tab-mark :menu-separator])

(fn install-states [palette helpers]
  "Legt die Rollen der Zustandssprache an (nach :tile). helpers wie bei install. Liefert Tabelle Name → Rolle."
  (let [linear helpers.linear
        put helpers.put
        skin helpers.skin
        radius (. skin :button-radius)
        pad-y (. skin :button-padding 1)
        pad-x (. skin :button-padding 2)
        ladder? (not= nil (. palette :ladder))
        fade (or (. palette :disabled-alpha) 0.5)
        ring-width (or (. palette :focus-width) 2)
        (cr cg cb) (linear (. palette :card))
        (cr2 cg2 cb2) (linear (. palette :card-text))
        (mkr mkg mkb) (linear (or (. palette :accent-mark) (. palette :accent)))
        (sfr sfg sfb) (linear (or (. palette :accent-soft) (. palette :accent)))
        (sfr2 sfg2 sfb2) (linear (or (. palette :accent-soft-text) (. palette :accent-text)))
        toward (let [(r) (linear (. palette :window))] (if (> r 0.5) :shade :tint))
        step (fn [hex n amount]
               (let [l (. palette :ladder)]
                 (var found nil)
                 (when l (each [i v (ipairs l)] (when (= v hex) (set found i))))
                 (if found
                     (linear (. l (math.min (length l) (+ found n))))
                     (let [(r g b) (linear hex) (mr mg mb) (linear (. palette toward))]
                       (values (mix r mr amount) (mix g mg amount) (mix b mb amount))))))
        result {}]
    (let [number (helpers.role :choice)]
      (tset result :choice number)
      (put number NORMAL STYLE-FILL cr cg cb 0)
      (put number NORMAL STYLE-TEXT cr2 cg2 cb2 1)
      (put number NORMAL STYLE-RADIUS radius radius radius radius)
      (put number NORMAL STYLE-PADDING pad-x pad-y pad-x pad-y)
      (put number NORMAL STYLE-SIZE (metrics.get :font-body))
      (when helpers.font (put number NORMAL STYLE-FONT helpers.font))
      (let [(r g b) (step (. palette :card) 1 0.06)] (put number HOVER STYLE-FILL r g b 1))
      ;; Fiele „gedrückt“ auf die Stufe von „an“ (dunkel: Kopfleiste S4 zwei Stufen weiter = :toggle S6),
      ;; liegt es eine Stufe weiter.
      (let [(r g b) (step (. palette :card) 2 0.12)
            toggle (and helpers.standard (. palette :toggle))
            (tr tg tb) (if toggle (linear toggle) (values -1 -1 -1))]
        (if (and toggle (< (math.abs (- r tr)) 0.002) (< (math.abs (- g tg)) 0.002) (< (math.abs (- b tb)) 0.002))
            (let [(r3 g3 b3) (step (. palette :card) 3 0.2)] (put number PRESSED STYLE-FILL r3 g3 b3 1))
            (put number PRESSED STYLE-FILL r g b 1)))
      (put number FOCUSED STYLE-BORDER mkr mkg mkb (if (. palette :accent-soft) 0.8 0.5))
      (put number FOCUSED STYLE-BORDER-WIDTH ring-width)
      ;; Der Akzent gehört der Auswahl und dem Fokus. Im Standardthema
      ;; ist eine gewählte Wahl (Werkzeug, Navigationsart, Filterchip, Segment) deshalb „an“ wie ein Schalter: die
      ;; neutrale Stufe `:toggle` mit voller Schrift, ein Symbol darauf (`:symbol-on-toggle`) getönt im Akzent. So
      ;; zeigen es Godot und Blender (aktives Werkzeug hell hinterlegt, Symbol getönt).
      (if (and helpers.standard (. palette :toggle))
          (let [(gr gg gb) (linear (. palette :toggle))]
            (put number SELECTED STYLE-FILL gr gg gb 1)
            (put number SELECTED STYLE-TEXT cr2 cg2 cb2 1))
          (do
            (put number SELECTED STYLE-FILL sfr sfg sfb 1)
            (put number SELECTED STYLE-TEXT sfr2 sfg2 sfb2 1)))
      (put number DISABLED STYLE-FILL cr cg cb 0)
      (put number DISABLED STYLE-TEXT cr2 cg2 cb2 fade))
    (let [number (helpers.role :tab-mark)]
      (tset result :tab-mark number)
      (put number NORMAL STYLE-FILL mkr mkg mkb 1)
      (put number NORMAL STYLE-RADIUS 0 0 0 0))
    (let [number (helpers.role :menu-separator)
          (r g b) (linear (or (. palette :overlay-border) (. palette :border)))]
      (tset result :menu-separator number)
      (put number NORMAL STYLE-FILL r g b 1))
    result))

(fn install-vector-hover [palette helpers]
  "Rolle :vector-entry-hover, der Grund eines Vektorwerts unter
  dem Zeiger (Hinweis, dass man ziehen kann). Wie :vector-entry, die Fläche eine Stufe der Grauleiter weiter (dunkel
  heller; im hellen Thema liegt der Feldgrund auf der hellsten Stufe, dort die Nachbarstufe wie jedes Hover), ohne
  Leiter eine Mischung von 6 %. `ui_theme.use` legt sie als letzte Rolle an (keine vorhandene Nummer rückt)."
  (let [linear helpers.linear
        put helpers.put
        number (helpers.role :vector-entry-hover)
        entry (. palette :entry)
        l (. palette :ladder)
        toward (let [(r) (linear (. palette :window))] (if (> r 0.5) :shade :tint))
        (fr fg fb) (do
                     (var found nil)
                     (when l (each [i v (ipairs l)] (when (= v entry) (set found i))))
                     (if found
                         (linear (. l (math.min (length l) (+ found 1))))
                         (let [(r g b) (linear entry) (mr mg mb) (linear (. palette toward))]
                           (values (mix r mr 0.06) (mix g mg 0.06) (mix b mb 0.06)))))
        (tr tg tb) (linear (. palette :view-text))
        (br bg bb) (linear (. palette :border))
        fade (or (. palette :disabled-alpha) 0.5)
        field-radius (metrics.get :radius)]
    (put number NORMAL STYLE-FILL fr fg fb 1)
    (put number NORMAL STYLE-TEXT tr tg tb 1)
    (put number NORMAL STYLE-BORDER br bg bb 1)
    (put number NORMAL STYLE-BORDER-WIDTH 1)
    (put number NORMAL STYLE-RADIUS field-radius field-radius field-radius field-radius)
    (put number NORMAL STYLE-PADDING (metrics.get :vector-inset) 0 (metrics.get :vector-inset) 0)
    (put number DISABLED STYLE-TEXT tr tg tb fade)
    number))

(fn install-number-roles [palette helpers]
  "Zahlenfelder wie Godot: drei Rollen hinten an der Folge (keine vorhandene Nummer rückt). :number-step-hover ist die
  Tinte des Pfeils ▴ oder ▾ unter dem Zeiger: die Textfarbe wie das Hover der Rolle :symbol (dort fehlt der Zustand,
  weil die Pfeile zeigerdurchlässig sind; die Hälfte trägt den Treffer). :number-bar-track ist die Spur der Leiste am
  unteren Feldrand, eine Stufe der Grauleiter weiter als der Feldgrund (dunkel heller, hell dunkler; ohne Leiter 10 %
  zur Gegenseite). :number-bar-fill ist der Füllstand in der gedämpften Textfarbe :dim (neutral in jedem Akzent: der
  Akzent gehört Auswahl und Fokus); gesperrt beide mit der Deckkraft des Themas."
  (let [linear helpers.linear
        put helpers.put
        entry (. palette :entry)
        l (. palette :ladder)
        toward (let [(r) (linear (. palette :window))] (if (> r 0.5) :shade :tint))
        (kr kg kb) (do
                     (var found nil)
                     (when l (each [i v (ipairs l)] (when (= v entry) (set found i))))
                     (if found
                         (linear (. l (math.min (length l) (+ found 1))))
                         (let [(r g b) (linear entry) (mr mg mb) (linear (or (. palette toward) (. palette :border)))]
                           (values (mix r mr 0.1) (mix g mg 0.1) (mix b mb 0.1)))))
        (dr dg db) (linear (or (. palette :dim) (. palette :window-text)))
        (tr tg tb) (linear (. palette :window-text))
        fade (or (. palette :disabled-alpha) 0.5)
        hover (helpers.role :number-step-hover)
        track (helpers.role :number-bar-track)
        fill (helpers.role :number-bar-fill)]
    (put hover NORMAL STYLE-FILL 0 0 0 0)
    (put hover NORMAL STYLE-TEXT tr tg tb 1)
    (put hover DISABLED STYLE-TEXT tr tg tb fade)
    (put track NORMAL STYLE-FILL kr kg kb 1)
    (put track NORMAL STYLE-RADIUS 0 0 0 0)
    (put track DISABLED STYLE-FILL kr kg kb fade)
    (put fill NORMAL STYLE-FILL dr dg db 1)
    (put fill NORMAL STYLE-RADIUS 0 0 0 0)
    (put fill DISABLED STYLE-FILL dr dg db fade)
    {:number-step-hover hover :number-bar-track track :number-bar-fill fill}))

{: roles : install : standard? : text-colors : ring-color : ring-width : sans-font : graph-colors : state-roles : install-states
 : install-vector-hover : install-number-roles}
