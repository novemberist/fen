;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): die Zeichenliste
;; der Oberfläche mit Kästen und Zeichnungen. Engine-Seite: src/engine/api_boxes.f90, Zeichenliste
;; src/render/ui_draw.f90. Kästen sind Rechtecke mit runden Ecken, Rand, Schatten,
;; Bild und 9-Slice, Strecken, Dreiecke und Text, je mit eigener Kennung; Zeichnungen füllt das Skript zwischen
;; begin-drawing und end-drawing mit denselben Formen, neu aufgenommen nur bei end-drawing.
(local c (require :engine_c))
(local {: code-of : whole?} (require :engine_base))

(local filters {:smooth 0 :sharp 1 :pixel 2})
;; Mischart eines Kastens mit dem Bild darunter.
(local blends {:normal 0 :add 1 :multiply 2})
(local owners {:world 0 :window 1})
(local owner-names {0 :world 1 :window})
(local units {:ui 0 :pixels 1 :canvas 2})
;; Drehung eines Texts um 90°: :none (Vorgabe), :ccw (Lesen von unten nach oben), :cw (im Uhrzeigersinn).
(local rotations {:none 0 :ccw 1 :cw 2})

(fn box [x y width height owner]
  "Legt einen Kasten an: ein weißes Rechteck (linke obere Ecke, Breite, Höhe in Einheiten der Zeichenfläche, die 720
  hoch ist) in Ebene 0. owner ist :world (Vorgabe) oder :window (bleibt beim Weltleeren).
  Liefert seine Kennung, oder nil ohne Platz."
  (let [owner-code (code-of owners (or owner :world) "Besitzer")
        id (c.engine_box_create (or x 0) (or y 0) (or width 0) (or height 0))]
    (when (>= id 0) (c.engine_box_set_owner id owner-code))
    id))

(fn text-box [x y size font owner]
  "Legt einen Kasten für Text an: linke obere Ecke (x, y) in Einheiten der Zeichenfläche, Zeilenhöhe size (Vorgabe 28)
  in der Schrift font (Vorgabe 0, die eingebaute). Den Text setzt (set-box-text kasten text), Farbe, Ebene und
  Drehung die übrigen set-box-Funktionen; owner wie bei box. Liefert die Kennung, oder nil ohne Platz. Dasselbe wie
  box mit Breite und Höhe 0 und set-box-font."
  (let [id (box x y 0 0 owner)]
    (when (>= id 0) (c.engine_box_set_font id (or font 0) (or size 28)))
    id))

(fn drawing [layer order owner]
  "Legt eine Zeichnung an (leer) in Ebene layer (Vorgabe 0) und Reihenfolge order (Vorgabe 0); liefert ihre Kennung.
  owner ist :world (Vorgabe) oder :window (bleibt beim Weltleeren). Gefüllt wird sie zwischen (begin-drawing d) und (end-drawing d) mit drawing-rect, drawing-line, drawing-triangle,
  drawing-text; Farbe, Rand, Bild und Ausschnitt der folgenden Formen setzen die set-drawing-Funktionen."
  (let [owner-code (code-of owners (or owner :world) "Besitzer")
        id (c.engine_drawing_create (or layer 0) (or order 0))]
    (when (>= id 0) (c.engine_drawing_set_owner id owner-code))
    id))

(local stats {:boxes 0 :drawings 1 :sections 2 :instances 3 :tail 4 :holes 5 :capacity 6 :compactions 7 :rebuilt 8
              :patched 9 :uploaded 10 :calls 11 :box-slots 13})

(fn box-stat [name]
  "Eine Zahl der Zeichenliste nach dem Nachführen alles Vorgemerkten: :boxes, :drawings, :sections, :instances
  (Exemplare), :tail und :holes (Belegung des Puffers), :capacity, :compactions, :rebuilt und :patched (zuletzt neu
  aufgenommene Abschnitte und einzeln geschriebene Kästen), :uploaded (zuletzt hochgeladene Exemplare), :calls
  (Zeichenaufrufe), :box-slots."
  (c.engine_box_stat (code-of stats name "Zahl der Zeichenliste")))

(fn units-of [name]
  (code-of units (or name :ui) "Einheit (:ui, :canvas oder :pixels)"))

{: box
 : text-box
 :set-box-owner (fn [id owner] (c.engine_box_set_owner id (code-of owners owner "Besitzer")))
 :box-owner (fn [id] (. owner-names (c.engine_box_owner id)))
 :set-drawing-owner (fn [id owner] (c.engine_drawing_set_owner id (code-of owners owner "Besitzer")))
 :drawing-owner (fn [id] (. owner-names (c.engine_drawing_owner id)))
 :remove-box c.engine_remove_box
 :box? c.engine_box_alive
 :set-box-rect c.engine_box_set_rect
 :set-box-line (fn [b x0 y0 x1 y1 width] (c.engine_box_set_line b x0 y0 x1 y1 (or width 1)))
 :set-box-triangle c.engine_box_set_triangle
 :set-box-text (fn [b x y text]
                 "Setzt den Text eines Kastens, mit x und y auch seine Lage. Mit (set-box-text b text) ändert sich nur
                 der Text; ein Rechteck aus (box x y) wird dann Text an seiner linken oberen Ecke."
                 (if (= y nil)
                     (c.engine_box_set_string b x)
                     (c.engine_box_set_text b x y text)))
 ;; Verschiebt den Kasten (linke obere Ecke; Strecke und Dreieck mit ihrem ersten Punkt), Form und Text bleiben.
 :set-box-position c.engine_box_set_position
 :set-box-font (fn [b font size] (c.engine_box_set_font b (or font 0) (or size 28)))
 ;; Gewicht des Texts in Geviert (positiv fetter), nur bei einer SDF-Schrift (font-sdf); nil heißt 0.
 :set-box-text-weight (fn [b weight] (c.engine_box_set_text_weight b (or weight 0)))
 ;; Text des Kastens um 90° drehen (:none, :ccw, :cw); (x, y) aus set-box-text bleibt die linke obere Ecke
 ;; des gedrehten Textblocks.
 :set-box-text-rotation (fn [b rotation]
                          (c.engine_box_set_text_rotation b (code-of rotations (or rotation :none) "Drehung eines Texts")))
 ;; Effekte des Texts, nur bei einer SDF-Schrift; Maße in Zeilenhöhen wie die Textgröße (nil nimmt sie weg).
 ;; Umriss (Breite, Farbe), Schatten (Versatz x, y, Weichheit, Farbe), Leuchten (Reichweite, Farbe).
 :set-box-text-outline (fn [b width r g bl a]
                         (c.engine_box_set_text_outline b (or width 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-box-text-shadow (fn [b x y blur r g bl a]
                        (if (= x nil)
                            (c.engine_box_set_text_shadow b 0 0 0 0 0 0 0)
                            (c.engine_box_set_text_shadow b x (or y 0) (or blur 0) (or r 0) (or g 0) (or bl 0)
                                                          (or a 0.5))))
 :set-box-text-glow (fn [b radius r g bl a]
                      (c.engine_box_set_text_glow b (or radius 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-box-color (fn [b r g bl a] (c.engine_box_set_color b r g bl (or a 1)))
 :set-box-border (fn [b width r g bl a] (c.engine_box_set_border b (or width 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-box-radius (fn [b top-left top-right bottom-right bottom-left]
                   (let [r (or top-left 0)]
                     (c.engine_box_set_radius b r (or top-right r) (or bottom-right r) (or bottom-left r))))
 ;; Ohne Farbe ein halbdurchsichtiges Schwarz; (set-box-shadow b nil) nimmt den Schatten weg.
 :set-box-shadow (fn [b x y blur spread r g bl a]
                   (if (= x nil)
                       (c.engine_box_set_shadow b 0 0 0 0 0 0 0 0)
                       (c.engine_box_set_shadow b x (or y 0) (or blur 0) (or spread 0) (or r 0) (or g 0) (or bl 0)
                                                (or a 0.5))))
 :set-box-image (fn [b path] (c.engine_box_set_image b (or path "")))
 ;; Symbol aus assets/icons/ (Name ohne Endung oder Pfad mit / oder .svg), gerastert in dieser Pixelgröße.
 ;; nil statt Name nimmt es wieder weg; die Farbe des Kastens tönt es.
 :set-box-symbol (fn [b name pixels] (c.engine_box_set_symbol b (or name "") (or pixels 24)))
 ;; Gestaltungssystem: Stufen der einfarbigen Symbole (Deckkraft der 70-%- und der 40-%-Stufe der Datei); das Thema
 ;; setzt sie. `symbol-stages` liefert beide.
 ;; Schattenton: fehlende Faktoren sind 0 (Schatten wie Nebenteil).
 :set-symbol-stages (fn [mid low shade-mid shade-low]
                      (c.engine_ui_set_symbol_stages mid low (or shade-mid 0) (or shade-low 0)))
 :symbol-stages (fn [] (values (c.engine_ui_symbol_stage 1) (c.engine_ui_symbol_stage 2)
                               (c.engine_ui_symbol_stage 3) (c.engine_ui_symbol_stage 4)))
 ;; Kleine Form pixelgenau im Rechteck: :triangle-left/-right/-down/-up (Spitze dorthin) oder :check.
 ;; opts: :outline (Umriss statt Fläche), :hard (jeder Bildpunkt ganz oder gar nicht), :inset (Einrückung der Spitze in dp),
 ;; :stroke (Strichstärke in dp). nil statt Name macht den Kasten wieder zum Rechteck. Docs: gui-zeichnen-formen.md.
 :set-box-form (fn [b name opts]
                 (let [o (or opts {})]
                   (c.engine_box_set_form b (if name (tostring name) "") (= o.outline true) (= o.hard true)
                                          (or o.inset 0) (or o.stroke 0))))
 :set-box-region (fn [b x y width height] (c.engine_box_set_region b (or x 0) (or y 0) (or width 0) (or height 0)))
 :set-box-slice (fn [b left top right bottom scale]
                  (let [l (or left 0)]
                    (c.engine_box_set_slice b l (or top l) (or right l) (or bottom l) (or scale 1))))
 :set-box-filter (fn [b filter] (c.engine_box_set_filter b (code-of filters (or filter :smooth) "Filterart eines Kastens")))
 ;; Wie der Kasten mit dem Bild darunter mischt: :normal (Vorgabe, auch nil), :add (Ziel plus Quelle mal
 ;; Deckkraft), :multiply (Ziel mal Quelle). Linear; gilt für alle Exemplare des Kastens, die Folge bleibt.
 :set-box-blend (fn [b blend]
                  (c.engine_box_set_blend b (code-of blends (or blend :normal) "Mischart eines Kastens")))
 :set-box-clip (fn [b x y width height] (c.engine_box_set_clip b (or x 0) (or y 0) (or width 0) (or height 0)))
 ;; :ui (Vorgabe, auch nil: die Einheit der Oberfläche aus set-ui-units), :pixels (Bildpunkte des Ziels) oder
 ;; :canvas (immer die 720 hohe Zeichenfläche, auch wenn die Oberfläche in dp rechnet).
 :set-box-units (fn [b name] (c.engine_box_set_units b (units-of name)))
 :set-box-snap (fn [b on] (c.engine_box_set_snap b (not= on false)))
 :set-box-visible c.engine_box_set_visible
 :set-box-layer c.engine_box_set_layer
 :set-box-order c.engine_box_set_order
 ;; An einem Weltpunkt (oder einer Entity mit Versatz); die eigene Lage aus set-box-rect bleibt die Vorlage.
 :set-box-world-position c.engine_box_set_world_position
 :set-box-world-entity c.engine_box_set_world_entity
 :set-box-world-anchor (fn [b x y] (c.engine_box_set_world_anchor b (or x 0.5) (or y 0.5)))
 :clear-box-world c.engine_box_clear_world
 : box-stat
 : drawing
 :remove-drawing c.engine_remove_drawing
 :drawing? c.engine_drawing_alive
 :set-drawing-layer c.engine_drawing_set_layer
 :set-drawing-order c.engine_drawing_set_order
 :set-drawing-visible c.engine_drawing_set_visible
 :begin-drawing c.engine_drawing_begin
 :end-drawing c.engine_drawing_end
 :set-drawing-color (fn [d r g bl a] (c.engine_drawing_set_color d r g bl (or a 1)))
 :set-drawing-border (fn [d width r g bl a]
                       (c.engine_drawing_set_border d (or width 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-drawing-radius (fn [d top-left top-right bottom-right bottom-left]
                       (let [r (or top-left 0)]
                         (c.engine_drawing_set_radius d r (or top-right r) (or bottom-right r) (or bottom-left r))))
 :set-drawing-shadow (fn [d x y blur spread r g bl a]
                       (if (= x nil)
                           (c.engine_drawing_set_shadow d 0 0 0 0 0 0 0 0)
                           (c.engine_drawing_set_shadow d x (or y 0) (or blur 0) (or spread 0) (or r 0) (or g 0)
                                                        (or bl 0) (or a 0.5))))
 :set-drawing-texture (fn [d image]
                        (and (whole? d 0 2147483647) (whole? image 1 2147483647) (c.engine_drawing_set_texture d image)))
 :remove-drawing-texture (fn [image]
                           (and (whole? image 1 2147483647) (c.engine_remove_drawing_texture image)))
 :set-drawing-image (fn [d path] (c.engine_drawing_set_image d (or path "")))
 :set-drawing-region (fn [d x y width height]
                       (c.engine_drawing_set_region d (or x 0) (or y 0) (or width 0) (or height 0)))
 :set-drawing-slice (fn [d left top right bottom scale]
                      (let [l (or left 0)]
                        (c.engine_drawing_set_slice d l (or top l) (or right l) (or bottom l) (or scale 1))))
 :set-drawing-filter (fn [d filter]
                       (c.engine_drawing_set_filter d (code-of filters (or filter :smooth) "Filterart einer Zeichnung")))
 ;; Mischart des Pinsels für die folgenden Formen (:normal, :add, :multiply, linear), wie set-box-blend.
 :set-drawing-blend (fn [d blend]
                      (c.engine_drawing_set_blend d (code-of blends (or blend :normal) "Mischart einer Zeichnung")))
 :set-drawing-clip (fn [d x y width height] (c.engine_drawing_set_clip d (or x 0) (or y 0) (or width 0) (or height 0)))
 :set-drawing-font (fn [d font size] (c.engine_drawing_set_font d (or font 0) (or size 28)))
 :set-drawing-text-weight (fn [d weight] (c.engine_drawing_set_text_weight d (or weight 0)))
 ;; Text der Zeichnung um 90° drehen (:none, :ccw, :cw); gilt für die folgenden drawing-text-Aufrufe.
 :set-drawing-text-rotation (fn [d rotation]
                              (c.engine_drawing_set_text_rotation d (code-of rotations (or rotation :none) "Drehung eines Texts")))
 ;; Effekte des Texts der Zeichnung, wie bei den Kästen (nur bei einer SDF-Schrift).
 :set-drawing-text-outline (fn [d width r g bl a]
                             (c.engine_drawing_set_text_outline d (or width 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-drawing-text-shadow (fn [d x y blur r g bl a]
                            (if (= x nil)
                                (c.engine_drawing_set_text_shadow d 0 0 0 0 0 0 0)
                                (c.engine_drawing_set_text_shadow d x (or y 0) (or blur 0) (or r 0) (or g 0) (or bl 0)
                                                                  (or a 0.5))))
 :set-drawing-text-glow (fn [d radius r g bl a]
                          (c.engine_drawing_set_text_glow d (or radius 0) (or r 0) (or g 0) (or bl 0) (or a 1)))
 :set-drawing-units (fn [d name] (c.engine_drawing_set_units d (units-of name)))
 :set-drawing-snap (fn [d on] (c.engine_drawing_set_snap d (not= on false)))
 :drawing-rect c.engine_drawing_rect
 :drawing-line (fn [d x0 y0 x1 y1 width] (c.engine_drawing_line d x0 y0 x1 y1 (or width 1)))
 :drawing-triangle c.engine_drawing_triangle
 :drawing-text c.engine_drawing_text
 ;; Symbol im Rechteck; Farbe aus dem Pinsel der Zeichnung.
 :drawing-form (fn [d x y width height name opts]
                 (let [o (or opts {})]
                   (c.engine_drawing_form d x y width height (tostring name) (= o.outline true) (= o.hard true)
                                          (or o.inset 0) (or o.stroke 0))))
 :drawing-symbol (fn [d x y width height name pixels]
                   (c.engine_drawing_symbol d x y width height (or name "") (or pixels 24)))}
