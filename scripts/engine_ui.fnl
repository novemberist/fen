;; Teil von engine: Elementspeicher und Layout, Engine-Seite src/engine/api_ui.f90. Nur Kennungen, keine Plätze.
(local c (require :engine_c))
(local {: code-of : made : text : focus-wishes} (require :engine_base))
(local fixed-result (require :engine_buffers))
(local read-root-surface (fixed-result :ui_root_surface "void (*)(int)" c.engine_ui_root_surface))
(local kinds {:free 0 :box 1 :text 2 :drawing 3 :viewport 4 :cells 5})
(local owners {:world 0 :window 1})
(local owner-names {0 :world 1 :window})
(local layouts {:free 0 :stack 1 :line 2 :grid 3 :anchor 4 :scroll 5})
(local aligns {:fill 0 :start 1 :center 2 :end 3 :between 4})
(local directions {:row 1 :column 2})
(local unit-codes {:canvas 0 :dp 1 :pixels 2})
;; Drehung eines Texts um 90°; :none (Vorgabe), :ccw gegen den Uhrzeigersinn (Lesen von unten nach oben), :cw im
;; Uhrzeigersinn.
(local rotations {:none 0 :ccw 1 :cw 2})

(fn property [id key a b c-value d]
  (c.engine_ui_set_layout_property id key (or a 0) (or b 0) (or c-value 0) (or d 0)))

(fn set-element-columns [id columns]
  "Gitterspalten als Zahl, :auto, :grow oder {:grow Anteil}; 1 bis 1024 Spalten."
  (assert (and (= (type columns) :table) (> (length columns) 0) (<= (length columns) 1024))
          "Gitter braucht 1 bis 1024 Spalten")
  ;; Vorprüfung, damit ein Fehler die bisherige Beschreibung unverändert lässt.
  (each [_ spec (ipairs columns)]
    (assert (or (and (= (type spec) :number) (>= spec 0) (<= spec 1e12))
                (= spec :auto) (= spec :grow)
                (and (= (type spec) :table) (= (type spec.grow) :number) (> spec.grow 0) (<= spec.grow 1e12)))
            "Ungültige Gitterspalte"))
  (c.engine_ui_set_column id 0 0 (length columns))
  (each [index spec (ipairs columns)]
    (if (= (type spec) :number) (c.engine_ui_set_column id index 0 spec)
        (= spec :auto) (c.engine_ui_set_column id index 1 0)
        (= spec :grow) (c.engine_ui_set_column id index 2 1)
        (c.engine_ui_set_column id index 2 spec.grow))))

(fn set-element-align [id x y]
  "Setzt die eigene Ausrichtung eines Elements je Achse: :fill, :start, :center oder :end. Mit nil gilt die geerbte
  Ausrichtung dieser Achse."
  (var ax -1)
  (var ay -1)
  (when x (set ax (code-of aligns x "Ausrichtung")))
  (when y (set ay (code-of aligns y "Ausrichtung")))
  (property id 10 ax ay))

(fn element [kind parent owner]
  "Legt ein Element (:free, :box, :text, :drawing, :viewport oder :cells) an. Ohne parent eine Wurzel; owner :world
  (Vorgabe) oder :window. Kinder erben den Besitzer des Eltern. Liefert die Kennung oder nil ohne Platz."
  (c.engine_ui_create (or parent -1) (code-of kinds (or kind :free) "Elementart")
                       (code-of owners (or owner :world) "Besitzer")))

(fn element-rect [id]
  "Das angeordnete Rechteck mit Bildlauf als x, y, Breite, Höhe; nil bei ungültiger Kennung."
  (when (c.engine_ui_alive id)
    (values (c.engine_ui_rect_value id 0) (c.engine_ui_rect_value id 1)
            (c.engine_ui_rect_value id 2) (c.engine_ui_rect_value id 3))))

(local pointer-flags {:hit 1 :ignore 2 :disabled 4 :drag 8 :drop 16 :modal 32 :wheel 64 :capture 128})
(local cursor-shapes {:default 0 :text 1 :pointer 2 :ew-resize 3 :ns-resize 4 :nwse-resize 5 :nesw-resize 6 :move 7})
(local event-names [:pointer-enter :pointer-leave :press :release :click :double-click
                    :drag-start :drag-move :drag-end :drop :wheel :hold :cancel :focus :blur :key :shortcut
                    :key-repeat :key-up])

(local focus-directions {:left 1 :right 2 :up 3 :down 4})
(fn set-element-focus [id options]
  "Ersetzt focusable, focus-scope, takes-arrows, key-events (das Ziel bekommt auch key-repeat und key-up) und
  function-keys (das Ziel bekommt auch F1 bis F11 als key) und takes-tab (Code-Hilfe: das Ziel bekommt Tab als key
  43, statt dass Tab den Fokus weitergibt). Nachbarn bleiben getrennte Kennungsverweise."
  (var flags 0)
  (each [key entry (pairs options)]
    (let [flag (. {:focusable 1 :focus-scope 2 :takes-arrows 4 :key-events 8 :function-keys 16 :takes-tab 32} key)]
      (assert flag "Unbekannte Fokuseigenschaft")
      (assert (= (type entry) :boolean) "Fokuseigenschaft braucht Wahrheitswert")
      (when entry (set flags (+ flags flag)))))
  (c.engine_ui_set_focus_options id flags))

(fn set-element-focus-neighbor [id direction neighbor]
  "Ausdrücklicher Nachbar im selben Fokusbereich, nil nimmt den Verweis zurück."
  (c.engine_ui_set_focus_neighbor id (code-of focus-directions direction "Fokusrichtung") (or neighbor -1)))

(fn set-element-pointer [id options]
  "Ersetzt die Zeigerangaben atomar: hit/ignore/disabled/drag/drop/modal/wheel/capture und cursor.
  Ohne hit bleibt das Element durchlässig; drag/drop/wheel/capture implizieren einen Treffer."
  (var flags 0)
  (each [key entry (pairs options)]
    (if (= key :cursor)
        (assert (. cursor-shapes entry) "Unbekannte Zeigerform")
        (do
          (assert (. pointer-flags key) "Unbekannte Zeigereigenschaft")
          (assert (= (type entry) :boolean) "Zeigereigenschaft braucht einen Wahrheitswert")
          (when entry (set flags (+ flags (. pointer-flags key)))))))
  (c.engine_ui_set_pointer id flags (code-of cursor-shapes (or options.cursor :default) "Zeigerform")))

(fn ui-event [index]
  "Ereignis ab 1 als Mehrfachwerte: Art, Ziel, Bezug, Taste, x/y, dx/dy in Pixeln, Rad x/y, key, mods.
  Bezug bei drop ist die Quelle, bei drag das Ablageziel; Kennungen können inzwischen entfernt sein."
  (let [i (- index 1)
        kind (c.engine_ui_event_int i 0)]
    (when (> kind 0)
      (values (. event-names kind) (made (c.engine_ui_event_int i 1))
              (made (c.engine_ui_event_int i 2)) (c.engine_ui_event_int i 3)
              (c.engine_ui_event_value i 0) (c.engine_ui_event_value i 1)
              (c.engine_ui_event_value i 2) (c.engine_ui_event_value i 3)
              (c.engine_ui_event_value i 4) (c.engine_ui_event_value i 5)
              (c.engine_ui_event_int i 4) (c.engine_ui_event_int i 5)))))

{: element
 : set-element-focus : set-element-focus-neighbor
 ;; Der Zähler sagt `ui_text`, dass ein Skript den Fokus ausdrücklich gesetzt hat: Das gewinnt gegen die vorgemerkte
 ;; Freigabe nach Eingabe oder Escape.
 :focus-element (fn [id]
                  (set focus-wishes.count (+ focus-wishes.count 1))
                  (c.engine_ui_focus (or id -1)))
 :release-focus c.engine_ui_focus_release
 :focused-element (fn [] (made (c.engine_ui_focused)))
 :ui-focus-scope (fn [id] (made (c.engine_ui_focus_scope (or id -1))))
 :push-ui-focus c.engine_ui_focus_push
 :pop-ui-focus c.engine_ui_focus_pop
 :set-ui-focus-repeat (fn [delay interval threshold]
                        (c.engine_ui_focus_repeat (or delay 24) (or interval 6) (or threshold 0.5)))
 :ui-shortcut c.engine_ui_shortcut
 : set-element-pointer
 :pointer-cursor c.engine_ui_pointer_cursor
 :element-state c.engine_ui_state
 :raise-element c.engine_ui_raise
 :ui-hit (fn [root x y] (made (c.engine_ui_hit (or root -1) x y)))
 :ui-event-count c.engine_ui_event_count
 : ui-event
 :ui-consumed c.engine_ui_consumed
 :mouse-wheel-x c.engine_ui_wheel_x
 :ui-layout c.engine_ui_layout
 :style-role (fn [name] (let [role (c.engine_ui_style_role (tostring name))] (when (> role 0) role)))
 :set-style-value c.engine_ui_set_style_value
 :set-element-style c.engine_ui_set_element_style
 :set-element-style-property c.engine_ui_set_element_style_property
 :set-element-selected c.engine_ui_set_element_selected
 :set-ui-units (fn [units] (c.engine_ui_set_units (code-of unit-codes units "Einheit")))
 :ui-units (fn [] (let [units (tonumber (c.engine_ui_units))] (if (= units 1) :dp (if (= units 2) :pixels :canvas))))
 ;; Maße der Oberfläche in ihrer Einheit (dp: Fensterfläche ohne Skalierung); canvas-width allein ist immer 720 hoch.
 :set-ui-in-scene (fn [last-layer]
                    (and (= (type last-layer) :number) (<= -1 last-layer 7) (= last-layer (math.floor last-layer))
                         (c.engine_set_ui_in_scene last-layer)))
 :ui-root-surface (fn [root]
                    (let [size (read-root-surface root)]
                      (when (> (. size 0) 0) (values (. size 0) (. size 1) (. size 2)))))
 :ui-width c.engine_ui_surface_width
 :ui-height c.engine_ui_surface_height
 :ui-scale c.engine_ui_scale
 :set-ui-scale c.engine_ui_set_scale
 :display-scale c.engine_ui_display_scale
 :ui-scale-changed? c.engine_ui_scale_changed
 ;; Faktor der Textgröße der Oberfläche (Barrierefreiheit), 0,5 bis 4; ungültig ist ein Fehler.
 :set-ui-text-scale (fn [scale]
                      (when (not (and (= (type scale) :number) (c.engine_ui_set_text_scale scale)))
                        (error (.. "set-ui-text-scale: ungültiger Faktor " (tostring scale) " (0,5 bis 4)") 2))
                      true)
 :ui-text-scale c.engine_ui_text_scale
 :set-element-layout (fn [id mode]
                       "Setzt, wie ein Element seine Kinder anordnet. Arten: :free, :stack, :line, :grid, :anchor
                       oder :scroll."
                       (property id 0 (code-of layouts mode "Layout")))
 :set-element-size (fn [id w h]
                     "Setzt feste Breite und Höhe eines Elements. Mit nil gilt ein passendes Maß."
                     (property id 1 (or w -1) (or h -1)))
 :set-element-min-size (fn [id w h]
                         "Setzt Mindestbreite und Mindesthöhe eines Elements."
                         (property id 2 w h))
 :set-element-max-size (fn [id w h]
                         "Setzt Höchstbreite und Höchsthöhe eines Elements. Mit nil gilt in dieser Achse keine Grenze."
                         (property id 3 (or w 1e12) (or h 1e12)))
 :set-element-grow (fn [id weight]
                     "Setzt den Anteil, mit dem ein Element freien Platz entlang seiner Reihe bekommt."
                     (property id 4 weight))
 :set-element-margin (fn [id l t r b]
                       "Setzt den Außenrand eines Elements links, oben, rechts und unten."
                       (property id 5 l t r b))
 :set-element-padding (fn [id l t r b]
                        "Setzt den Innenrand eines Elements links, oben, rechts und unten."
                        (property id 6 l t r b))
 :set-element-gap (fn [id x y]
                    "Setzt den Abstand zwischen den Kindern waagrecht und senkrecht. Ohne y gilt x für beide."
                    (property id 7 x (or y x)))
 :set-element-direction (fn [id dir]
                          "Setzt, ob eine Reihe ihre Kinder nebeneinander (:row) oder untereinander (:column) ordnet."
                          (property id 8 (code-of directions dir "Richtung")))
 :set-element-wrap (fn [id wrap]
                     "Schaltet den Umbruch eines Elements ein oder aus. Eine Reihe beginnt dann weitere Zeilen oder
                     Spalten, Text bricht an Wortgrenzen um."
                     (var bit-value 0) (when wrap (set bit-value 1)) (property id 9 bit-value))
 : set-element-align
 :set-element-cross-align (fn [id align]
                            "Setzt die Ausrichtung quer zur Reihe, die die Kinder eines Containers als Vorgabe haben.
                            Werte: :fill, :start, :center oder :end."
                            (property id 11 (code-of aligns align "Ausrichtung")))
 :set-element-justify (fn [id justify]
                        "Setzt, wie eine Reihe ihren Restplatz verteilt: :start, :center, :end oder :between."
                        (property id 12 (code-of aligns justify "Verteilung")))
 :set-element-anchor (fn [id x y]
                       "Setzt den Ankerpunkt eines Elements als zwei Anteile von 0 bis 1 (Layout :anchor)."
                       (property id 13 x y))
 :set-element-offset (fn [id x y]
                       "Setzt den Versatz eines Elements in x und y gegen seinen Ankerpunkt."
                       (property id 14 x y))
 :set-element-hidden (fn [id hidden]
                       "Blendet ein Element samt Kindern aus Layout und Bild aus, ohne es zu löschen. Mit false
                       erscheint es wieder."
                       (var bit-value 0) (when hidden (set bit-value 1)) (property id 15 bit-value))
 ;; Schrift und Größe getrennt: nil lässt die jeweilige Angabe stehen (Vorgaben der Stilrolle behalten).
 :set-element-font (fn [id font size]
                     "Setzt Schrift und Schriftgröße eines Elements. Mit nil bleibt die jeweilige Angabe, wie sie ist."
                     (property id 16 (if (= font nil) -1 font) (or size 0)))
 ;; Drehung eines Textelements: :none, :ccw (gegen den Uhrzeigersinn, Lesen von unten nach oben) oder :cw;
 ;; Maße des Elements und Treffer sind dann um 90° vertauscht.
 :set-element-rotation (fn [id rotation]
                         "Dreht den Text eines Elements um 90° (:none, :ccw gegen den Uhrzeigersinn von unten
                         nach oben, :cw im Uhrzeigersinn); Breite und Höhe des Elements sind danach vertauscht."
                         (property id 17 (code-of rotations (or rotation :none) "Drehung eines Texts")))
 :element-rotation (fn [id]
                     "Drehung eines Textelements als :none, :ccw oder :cw; nil bei ungültiger Kennung."
                     (let [rotation (c.engine_ui_element_rotation id)]
                       (when (>= rotation 0) (. [:none :ccw :cw] (+ rotation 1)))))
 : set-element-columns
 :set-element-scroll c.engine_ui_set_scroll
 :set-element-clip c.engine_ui_set_clip
 :element-content (fn [id]
                    "Liefert Breite und Höhe des Inhalts eines Scroll-Elements; nil bei ungültiger Kennung."
                    (when (c.engine_ui_alive id)
                            (values (c.engine_ui_content_value id 0) (c.engine_ui_content_value id 1))))
 :element-text (fn [id] (text (c.engine_ui_text id)))
 :set-text-edit (fn [id caret anchor]
                  "Schreibmarke und Anker der Markierung als Bytepositionen; ohne Anker ist die Auswahl leer."
                  (c.engine_ui_set_text_edit id (or caret 0) (or anchor (or caret 0))))
 :clear-text-edit c.engine_ui_clear_text_edit
 :text-edit? c.engine_ui_text_edit
 :text-caret c.engine_ui_text_caret
 :text-anchor c.engine_ui_text_anchor
 :set-text-composition (fn [id start selected]
                         "Spanne des IME-Vorschlags im Text (Bytes) für die Unterstreichung; Länge 0 löscht sie."
                         (c.engine_ui_set_text_composition id (or start 0) (or selected 0)))
 :set-text-colors c.engine_ui_set_text_colors
 :text-caret-x c.engine_ui_text_caret_x
 :text-index-at c.engine_ui_text_index_at
 :text-caret-value c.engine_ui_text_caret_value
 :element? c.engine_ui_alive
 :remove-element c.engine_ui_remove
 :set-element-parent (fn [id parent before] (c.engine_ui_reparent id (or parent -1) (or before -1)))
 :set-element-rect c.engine_ui_set_rect
 : element-rect
 :element-visual (fn [id] (made (c.engine_ui_visual id)))
 :element-parent (fn [id] (made (c.engine_ui_parent id)))
 :element-owner (fn [id] (. owner-names (c.engine_ui_owner id)))
 :element-count c.engine_ui_count
 :element-at (fn [index] (made (c.engine_ui_at (- index 1))))
 ;; Leser für das Typografie-Orakel: Art, Schrift und Schriftgröße eines Elements.
 :element-kind (fn [id] (let [kind (c.engine_ui_element_kind id)] (when (>= kind 0) kind)))
 :element-font (fn [id] (let [font (c.engine_ui_element_font id)] (when (>= font 0) font)))
 :element-font-size (fn [id] (let [size (c.engine_ui_element_font_size id)] (when (>= size 0) size)))
 :element-wrap? c.engine_ui_element_wrap
 :element-clip? c.engine_ui_element_clip
 :element-scroll? c.engine_ui_element_scroll
 :element-scroll-value c.engine_ui_element_scroll_value
 :element-scroll-x (fn [id] (c.engine_ui_element_scroll_value id 0))
 :element-scroll-y (fn [id] (c.engine_ui_element_scroll_value id 1))
 :element-hidden? c.engine_ui_element_hidden
 :element-visible-rect (fn [id] (values (c.engine_ui_visible_rect id 0) (c.engine_ui_visible_rect id 1)
                                        (c.engine_ui_visible_rect id 2) (c.engine_ui_visible_rect id 3)))
 :element-available? c.engine_ui_available
 :hovered-element (fn [] (made (c.engine_ui_hover)))
 :pointer-shape c.engine_ui_pointer_shape
 :element-role (fn [id] (let [name (text (c.engine_ui_element_role id))] (when (> (length name) 0) name)))
 :set-element-text c.engine_ui_set_text
 :set-element-layer c.engine_ui_set_layer
 ;; Zellraster. Die Zeiger gelten für die Lebensdauer des Elements; nach dem Entfernen nicht mehr benutzen.
 :configure-cells (fn [id columns rows font size]
                    (c.engine_ui_cells_configure id columns rows (or font 0) (or size 28)))
 :cells-columns c.engine_ui_cells_columns
 :cells-rows c.engine_ui_cells_rows
 :cells-codes c.engine_ui_cells_codes
 :cells-fore c.engine_ui_cells_fore
 :cells-back c.engine_ui_cells_back
 :cells-row-back c.engine_ui_cells_row_back
 :cells-hidden c.engine_ui_cells_hidden
 :cells-column-chars c.engine_ui_cells_column_chars
 :cells-column-gap c.engine_ui_cells_column_gap
 :cells-row-height c.engine_ui_cells_row_height
 :cells-changed c.engine_ui_cells_changed
 :cells-geometry-changed c.engine_ui_cells_geometry_changed
 :cells-set-scroll c.engine_ui_cells_set_scroll
 :cells-scroll (fn [id] (values (c.engine_ui_cells_scroll_value id 0) (c.engine_ui_cells_scroll_value id 1)))
 :cells-hit (fn [id x y]
              (let [row (c.engine_ui_cells_hit id x y 0)]
                (if (< row 0)
                    (values nil nil nil)
                    (values row (c.engine_ui_cells_hit id x y 1) (c.engine_ui_cells_hit id x y 2)))))
 :set-cell c.engine_ui_set_cell
 :set-cell-column c.engine_ui_set_cell_column
 :set-cell-row-height c.engine_ui_set_cell_row_height
 :set-cell-column-hidden c.engine_ui_set_cell_column_hidden
 :set-cells-background c.engine_ui_set_cells_background
 :set-cell-palette (fn [index r g b a]
                     (c.engine_ui_set_cell_palette (or index 0) (or r 0) (or g 0) (or b 0) (or a 1)))
 :cell-palette (fn [index component] (c.engine_ui_cell_palette_value index component))
 :ui-report (fn [] (text (c.engine_ui_report)))}
