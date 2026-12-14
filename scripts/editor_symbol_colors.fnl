;; Farben der Artsymbole, einstellbar. Vorgabe einfarbig: Ohne Eintrag in editor.settings entsteht keine Rolle und kein
;; Element wechselt seine Rolle, jedes Bild bleibt gleich.
;;
;; Die Farbe hängt am Artsymbol, nicht an der Stelle: Wo dasselbe Symbol steht (Szenenbaum, Kopf des Inspektors,
;; Komponentenköpfe, „+ Komponente“), steht es in derselben Farbe. Gefärbt wird je Art (KINDS); welches Symbol zu
;; welcher Art gehört, sagt SYMBOL-KIND, abgeleitet aus den Symbolen der Komponenten (components_schema). Symbole, die
;; keine Art tragen (Lage, Darstellung, Tags, Zusatzangaben, Editor, Nachladen, Animation, eigene Wahl wie der
;; Stern), bleiben einfarbig: Sie sagen nichts über die Art der Entity.
;;
;; Vergleich: Godot färbt nach Klasse in drei Gruppen (3D-Knoten rot, 2D blau, Control grün; Sättigung einstellbar,
;; Vorgabe 2,0) und rechnet die Farben fürs helle Thema um. Hier gibt es nur 3D-Entities mit Komponenten; die Gruppe
;; „3D“ trüge jedes Symbol und sagte nichts. Deshalb je Komponentenart eine Farbe, wie Godot innerhalb von 3D Licht,
;; Kamera und Klang ohnehin an ihrer Form unterscheidet.
;;
;; Kontrast: Wie Godot fürs helle Thema rechnet der Editor die gewählte Farbe je Thema um. Ein Symbol braucht
;; mindestens 3:1 (WCAG 1.4.11) gegen jeden Grund, auf dem es steht: Baum (Zeile, überfahren, gewählt), Abschnittskopf
;; (ruhend, überfahren), Menü (Popup, überfahrene Zeile, Auswahlband). Reicht die Farbe nicht, wird sie linear zum
;; Weiß (dunkles Thema) beziehungsweise Schwarz (helles Thema) gemischt, bis sie reicht; Farbton bleibt erkennbar. Der
;; Akzent bleibt der Auswahl vorbehalten: Gewählte Zeilen tragen die Auswahlfläche, das Symbol behält seine Farbe.
(local engine (require :engine))
(local theme (require :ui_theme))

(local KINDS [:model :light :camera :body :audio :environment :scene :marker :script])

;; Symbol → Art. Die Symbole stammen aus components_schema (Feld :icon) und node-symbol (Marke, Fahne, Vorlage).
(local SYMBOL-KIND
  {"cube" :model "draw" :model "decal" :model
   "light" :light "probes" :light
   "camera" :camera
   "gravity" :body "xy-point" :body "zone" :body "ladder" :body
   "speaker" :audio
   "environment" :environment "terrain" :environment "plant" :environment
   "scene" :scene "prefab" :scene
   "marker" :marker "flag" :marker
   "braces" :script})

;; Vorschlag (Knopf „Vorschlag“): kräftige, gut unterscheidbare Töne; der Kontrast wird je Thema nachgeführt.
;; Vorschlag (Knopf „Vorschlag“): neun gut unterscheidbare Farbtöne im Abstand von rund 40 Grad; die Marke (eine
;; Entity ohne Art) bleibt fast grau. Kein Ton liegt am Bernstein des Akzents (Farbton 78), der der Auswahl gehört.
;; Der Kontrast wird je Thema nachgeführt (adjusted).
(local SUGGESTION
  {:model 0xe0806a :light 0xe8d04a :body 0x8fd06a :environment 0x5fc4b8 :camera 0x6fb0f0 :script 0xa58ff0
   :audio 0xd08fe0 :scene 0xe88fb0 :marker 0xbcbcaa})

(local STYLE-FILL 0)
(local STYLE-TEXT 4)
(local STATES [0 1 2 3 5])
(local DISABLED 4)

;; Gründe, auf denen ein Artsymbol steht: Rolle, Zustand (0 ruhend, 1 überfahren, 5 gewählt).
(local BACKGROUNDS [["panel-view" 0] ["panel" 0] ["table-row" 1] ["selected-row" 5] ["section-header" 0]
                    ["section-header" 1] ["menu" 0] ["popup" 0] ["menu-item" 1] ["selected-row" 0]])

(fn role-name [kind] (.. "symbol-tint-" (tostring kind)))

(fn channel->linear [c]
  (if (<= c 0.04045) (/ c 12.92) (^ (/ (+ c 0.055) 1.055) 2.4)))

(fn linear->channel [c]
  (let [v (math.max 0 (math.min 1 c))]
    (if (<= v 0.0031308) (* v 12.92) (- (* 1.055 (^ v (/ 1 2.4))) 0.055))))

(fn hex->linear [hex]
  (values (channel->linear (/ (bit.band (bit.rshift hex 16) 255) 255))
          (channel->linear (/ (bit.band (bit.rshift hex 8) 255) 255))
          (channel->linear (/ (bit.band hex 255) 255))))

(fn linear->hex [r g b]
  (let [byte (fn [c] (math.floor (+ 0.5 (* 255 (linear->channel c)))))]
    (bit.bor (bit.lshift (byte r) 16) (bit.lshift (byte g) 8) (byte b))))

(fn luminance [r g b] (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b)))

(fn contrast [a b]
  (let [hi (math.max a b) lo (math.min a b)]
    (/ (+ hi 0.05) (+ lo 0.05))))

(fn parse-hex [text]
  "„#rrggbb“ (auch ohne #) als Zahl; sonst nil."
  (let [digits (and (= (type text) :string) (string.match text "^#?(%x%x%x%x%x%x)$"))]
    (and digits (tonumber digits 16))))

(fn hex-text [hex] (string.format "#%06x" hex))

(fn backgrounds []
  "Helligkeiten der Gründe des geladenen Themas (aus der Mitschrift der Stilwerte, ui_theme.value-of)."
  (let [out []]
    (each [_ [name state] (ipairs BACKGROUNDS)]
      (let [value (theme.value-of name state STYLE-FILL)]
        (when (and value (> (or (. value 4) 0) 0.5))
          (table.insert out (luminance (. value 1) (. value 2) (. value 3))))))
    out))

(fn worst [lum grounds]
  (var low math.huge)
  (each [_ ground (ipairs grounds)] (set low (math.min low (contrast lum ground))))
  low)

(fn adjusted [hex light? grounds]
  "Die Farbe für das Thema: unverändert, wenn sie gegen jeden Grund mindestens 3:1 hat, sonst so wenig wie nötig zum
  Weiß (dunkles Thema) oder Schwarz (helles Thema) gemischt. Liefert lineare r g b und den erreichten Kontrast."
  (let [(r g b) (hex->linear hex)
        target (if light? 0 1)
        mixed (fn [t] (values (+ (* r (- 1 t)) (* target t)) (+ (* g (- 1 t)) (* target t))
                              (+ (* b (- 1 t)) (* target t))))
        ok? (fn [t] (>= (worst (luminance (mixed t)) grounds) 3))]
    (if (or (= (length grounds) 0) (ok? 0))
        (values r g b (worst (luminance r g b) grounds))
        (do
          ;; Halbieren: 20 Schritte genügen weit unter einer Stufe von 8 Bit.
          (var low 0) (var high 1)
          (for [_ 1 20]
            (let [mid (/ (+ low high) 2)]
              (if (ok? mid) (set high mid) (set low mid))))
          (let [(ar ag ab) (mixed high)]
            (values ar ag ab (worst (luminance ar ag ab) grounds)))))))

(fn colors-of [f]
  (or (and f f.settings f.settings.symbol-colors) {}))

(fn colored-kinds [f]
  "Die Arten mit Farbe als Text in fester Folge (Vergleich: Wechselt diese Menge, wechseln Elemente ihre Rolle)."
  (table.concat (icollect [_ kind (ipairs KINDS)] (when (parse-hex (. (colors-of f) kind)) kind)) ","))

(fn install [f]
  "Legt für jede eingestellte Art die Rolle symbol-tint-<art> an (nach jedem Laden des Themas aufrufen). Ohne
  Eintrag entsteht keine Rolle. Liefert die Tabelle Art → erreichter Kontrast."
  (when (= f.symbol-kinds-shown nil) (set f.symbol-kinds-shown (colored-kinds f)))
  (let [colors (colors-of f)
        light? (= (theme.loaded-name) :light)
        grounds (backgrounds)
        report {}]
    (each [_ kind (ipairs KINDS)]
      (let [hex (parse-hex (. colors kind))]
        (when hex
          (let [role (theme.role-of (role-name kind))
                (r g b ratio) (adjusted hex light? grounds)]
            (theme.put role 0 STYLE-FILL 0 0 0 0)
            (each [_ state (ipairs STATES)] (theme.put role state STYLE-TEXT r g b 1))
            ;; Gesperrt wie jedes Symbol der Zustandssprache (Deckkraft „gesperrt“ des Themas).
            (theme.put role DISABLED STYLE-TEXT r g b (theme.disabled-alpha :symbol))
            (tset report kind ratio)))))
    report))

(fn kind-of [symbol game?]
  "Art eines Symbols oder nil (einfarbig). Regel nach Herkunft: Ein Symbol, das von einer Komponente des Projekts kommt
  (game?), gehört zur Art Skript, gleich welches Symbol es ist; jedes andere nach SYMBOL-KIND. So trägt dieselbe
  Projektkomponente im Baum, im Kopf des Inspektors, im Komponentenkopf und in „+ Komponente“ dieselbe Farbe."
  (if game? :script (. SYMBOL-KIND (tostring symbol))))

(fn role-for [f symbol game?]
  "Name der Rolle für ein Artsymbol, wenn seine Art eine Farbe hat; sonst nil (die Stelle behält ihre Rolle)."
  (let [kind (kind-of symbol game?)]
    (and kind (parse-hex (. (colors-of f) kind)) (role-name kind))))

(fn component-role [f symbol component game?]
  "Rolle für das Symbol einer Komponente (Kopf im Inspektor, „+ Komponente“) oder der Entity (game?: das Symbol kommt
  von einer Spielkomponente): Komponenten des Projekts gehören zur Art Skript, die der Engine nach ihrem Symbol."
  (let [cv (require :component_values)]
    (role-for f symbol (or game? (and component (not (cv.component (tostring component))) true)))))

(fn suggestion []
  "Die vorgeschlagenen Farben als Tabelle Art → „#rrggbb“."
  (collect [kind hex (pairs SUGGESTION)] (values kind (hex-text hex))))

(fn shown-color [f kind]
  "Farbe für den Farbwähler der Einstellungen (lineare r g b a): die gewählte, sonst die Ruhe-Tinte der Symbole."
  (let [hex (parse-hex (. (colors-of f) kind))]
    (if hex
        (let [(r g b) (hex->linear hex)] [r g b 1])
        (let [value (theme.value-of "symbol" 0 STYLE-TEXT)]
          (if value [(. value 1) (. value 2) (. value 3) 1] [0.5 0.5 0.5 1])))))

(fn linear->text [r g b]
  "Lineare Farbe des Wählers als „#rrggbb“ (sRGB) für editor.settings."
  (hex-text (linear->hex r g b)))

(fn refresh [f]
  "Nach einer Farbwahl: Rollen neu setzen; das färbt jedes Symbol, das seine Rolle schon trägt, ohne Neubau (auch je
  Ziehschritt im Farbwähler). Nur wenn eine Art Farbe bekommt oder verliert, wechseln Elemente ihre Rolle: Dann wird der
  Szenenbaum neu aufgestellt und der Inspektor nachgeführt. Ein offenes Menü „+ Komponente“ folgt beim nächsten Öffnen."
  (install f)
  (let [kinds (colored-kinds f)]
    (when (not= kinds f.symbol-kinds-shown)
      (set f.symbol-kinds-shown kinds)
      (let [s (and f f.scene)
            ui (and s s.ui)]
        (when (and ui ui.tree)
          ((. (require :ui_widgets_editor_tree) :rebuild) ui.tree))
        (when (and ui ui.inspector)
          ((. (require :ui_widgets_editor) :refresh-symbol-roles) ui.inspector))))))

{: KINDS : BACKGROUNDS : backgrounds : refresh : SYMBOL-KIND : install : kind-of : role-for : component-role : suggestion : shown-color : parse-hex
 : linear->text : adjusted : contrast : luminance : hex->linear : role-name}
