;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Schriften, Maße
;; von Text, Videos, Video und Nebenansicht im Kasten, Maße von Zeichenfläche und Fenster. Engine-Seite:
;; src/engine/api_view.f90 (Schriften), api_videos.f90, api_views.f90 (Nebenansicht im Kasten); gezeichnet wird alles
;; als Kasten der Zeichenliste (engine_boxes.fnl).
(local c (require :engine_c))
(local {: code-of} (require :engine_base))
(local base (require :engine_base))

;; Drehung eines Texts um 90°: :none (Vorgabe), :ccw gegen den Uhrzeigersinn (Lesen von unten nach oben), :cw im
;; Uhrzeigersinn.
(local rotations {:none 0 :ccw 1 :cw 2})

(fn first-code [text]
  "Unicode-Nummer des ersten Zeichens eines UTF-8-Texts, oder nil für leeren Text."
  (let [lead (string.byte text 1)]
    (if (not lead) nil
        (< lead 128) lead
        (let [extra (if (>= lead 240) 3 (>= lead 224) 2 1)
              mask (if (= extra 3) 8 (= extra 2) 16 32)]
          (var code (% lead mask))
          (for [k 2 (+ 1 extra)]
            (set code (+ (* code 64) (% (or (string.byte text k) 128) 64))))
          code))))

(fn bitmap-font [path options]
  "Lädt eine Schrift aus einem fertigen Bild (Bitmapschrift) und liefert ihre Nummer wie font, oder nil, wenn es nicht
  geht. options:
    line-height   Höhe einer Zeile in Bildpunkten des Bilds
    colored       true: Die Zeichen behalten die Farben des Bilds (die Farbe der Beschriftung tönt sie; weiß lässt
                  sie, wie sie sind). Sonst zählt nur die Deckkraft, und die Beschriftung gibt die Farbe.
    clamp         true: Abtastung am Rand jedes Zeichens klemmen, ohne Mipmaps (Vorgabe false)
    spacing       Abstand zwischen zwei Zeichen (Vorgabe 0), für Zeichen ohne eigenen Vorschub
    space         Breite des Leerzeichens, wenn die Tabelle keins nennt (Vorgabe ein Drittel der Zeilenhöhe)
    glyphs        je Zeichen [nummer x y breite höhe versatz-x versatz-y vorschub]: Unicode-Nummer (oder das Zeichen
                  als Text), Ausschnitt im Bild, Versatz der linken oberen Ecke ab Schreibstelle und Oberkante der
                  Zeile (Vorgabe 0 0), Vorschub (Vorgabe Breite plus spacing); alles in Bildpunkten des Bilds.
    kerning       je Paar [links rechts versatz]: Unterschneidung zwischen zwei Zeichen (Nummern oder Zeichen als
                  Text) in Bildpunkten des Bilds, negativ rückt näher (Vorgabe keine)."
  (let [line (or options.line-height 32)
        spacing (or options.spacing 0)]
    (var spaced false)
    (c.engine_font_bitmap_begin path line (= options.colored true))
    (when (= options.clamp true) (c.engine_font_bitmap_set_clamp true))
    (each [_ [name x y width height offset-x offset-y advance] (ipairs (or options.glyphs []))]
      (let [code (if (= (type name) :string) (first-code name) name)]
        (when code
          (when (= code 32) (set spaced true))
          (c.engine_font_bitmap_glyph code x y width height (or offset-x 0) (or offset-y 0)
                                      (or advance (+ width spacing))))))
    (when (not spaced)
      (c.engine_font_bitmap_glyph 32 0 0 0 0 0 0 (or options.space (/ line 3))))
    (each [_ [left right shift] (ipairs (or options.kerning []))]
      (let [first (if (= (type left) :string) (first-code left) left)
            second (if (= (type right) :string) (first-code right) right)]
        (when (and first second)
          (c.engine_font_bitmap_kern first second (or shift 0)))))
    (let [id (c.engine_font_bitmap_finish)]
      (when (>= id 0) id))))

(fn axes-text [options]
  "Achsen einer variablen Schrift aus den Angaben :weight (wght) und :axes {:wght 700 :opsz 24} als Text
  \"opsz=24,wght=700\"; nil ohne Achsen, false und Ursache bei unlesbaren Angaben."
  (let [axes {}]
    (when (not= options.weight nil) (tset axes :wght options.weight))
    (each [tag value (pairs (or options.axes {}))]
      (tset axes tag value))
    (var problem nil)
    (local parts [])
    (each [tag value (pairs axes)]
      (if (or (not= (type tag) :string) (not= (length tag) 4))
          (set problem (.. "Achse mit vier Zeichen erwartet: " (tostring tag)))
          (not= (type value) :number)
          (set problem (.. "Wert der Achse " tag " ist keine Zahl: " (tostring value)))
          (table.insert parts (string.format "%s=%.17g" tag value))))
    (table.sort parts)
    (if problem (values false problem)
        (> (length parts) 0) (table.concat parts ",")
        nil)))

(fn font-size [path pixels darken linear dose]
  "Lädt eine TrueType-Schrift als Seite in dieser Pixelgröße (Vorgabe 13); ihre Zeichen entstehen erst beim ersten
  Gebrauch, statt vorab alle gerastert zu werden. Liefert ihre Nummer wie font, oder nil, wenn es nicht geht.
  Gleiche Datei und Größe ergeben dieselbe Nummer. Für scharfe kleine Schrift die Pixelgröße der Skalierung nehmen
  (engine.ui-scale). darken versetzt den Umriss kleiner Schrift nach außen (Stem-Darkening: bei 10 px
  0,25 px je Seite, ab 24 px null); die Stärke folgt der Helligkeit der Textfarbe (dunkel voll, hell ein Drittel).
  dose (0 bis 1, nur mit darken) dosiert die helle Tinte: 1 ist das volle Drittel, 0,25 ein Viertel davon, 0
  schaltet sie ab; dunkle Tinte bleibt voll. linear hebt angebrochene Bildpunkte auf das Gewicht des linearen
  Mischens an (Gamma 1,4). Jede Angabe ist eine eigene Schrift.
  Statt darken geht auch eine Tabelle {:darken :linear :dose :weight :axes}: :weight 700 wählt das
  Gewicht einer variablen Schrift (Adwaita Sans: 100 bis 900), :axes {:wght 650 :opsz 24} beliebige Achsen. Die
  Instanz wird aus den Tabellen der Datei gerechnet (kein künstliches Verdicken); außerhalb der Grenzen wird
  geklemmt, eine unbekannte Achse oder eine Schrift ohne Achsen liefert nil mit Meldung."
  (if (= (type darken) :table)
      (let [options darken
            (axes problem) (axes-text options)]
        (if (= axes false)
            (do (print (.. "font-size: " path ": " problem)) nil)
            axes
            (let [id (c.engine_font_size_varied path (or pixels 0) (= options.darken true) (= options.linear true)
                                                (or options.dose -1) axes)]
              (when (>= id 0) id))
            (font-size path pixels options.darken options.linear options.dose)))
  (let [id (if (and dose darken)
               (c.engine_font_size_dosed path (or pixels 0) true (= linear true) dose)
               (if (or darken linear)
                   (c.engine_font_size_stem path (or pixels 0) (= darken true) (= linear true))
                   (c.engine_font_size path (or pixels 0))))]
    (when (>= id 0) id))))

(fn font-sdf [path atlas range]
  "Lädt eine TrueType-Schrift als Abstandsfeld (SDF) und liefert ihre Nummer wie font-size, oder nil, wenn es nicht
  geht. Die Schrift bleibt in jeder Größe scharf: für stufenlos skalierten Text und große Überschriften (unter etwa
  24 Bildpunkten ist font-size die bessere Wahl). atlas: Atlas-Bildpunkte je Geviert (Vorgabe 64, 24 bis 128), range:
  Reichweite des Felds in Texeln (Vorgabe 6, 2 bis 16). Zeichen entstehen beim ersten Gebrauch (rund 0,2 ms je
  Zeichen); font-sdf-prepare rechnet sie vorab. Gleiche Datei und Angaben ergeben dieselbe Nummer."
  (let [id (c.engine_font_sdf path (or atlas 0) (or range 0))]
    (when (>= id 0) id)))

(fn font-sdf-prepare [font text]
  "Rechnet die Zeichen von text in der Schrift font schon jetzt (etwa beim Laden), statt beim ersten Setzen eines
  Texts. Mit nil als Schrift geschieht nichts."
  (when font (c.engine_font_sdf_prepare font text)))

(fn font [path pixels ranges]
  "Lädt eine TrueType-Schrift (.ttf) und liefert ihre Nummer, oder nil, wenn es nicht geht. pixels: so hoch in
  Bildpunkten wird eine Zeile gerechnet (Vorgabe 64); größer gezeigt wird die Schrift weich. Die Zeichen sind
  Latin-1, Latin Extended-A, allgemeine Satzzeichen und das Euro; ranges nennt weitere Bereiche von Unicode-Nummern
  als Paare, etwa [[0x400 0x4FF]] für Kyrillisch."
  (let [id (if ranges
               (c.engine_font_with_ranges path (or pixels 0)
                                          (table.concat (icollect [_ [first last] (ipairs ranges)]
                                                          (string.format "%d-%d" first (or last first)))
                                                        ","))
               (c.engine_font path (or pixels 0)))]
    (when (>= id 0) id)))

(fn text-width [text size font rotation]
  "Breite der längsten Zeile des Texts bei der Zeilenhöhe size; ohne font in der eingebauten Schrift. Mit rotation
  (:ccw oder :cw) ist das die waagerechte Ausdehnung des um 90° gedrehten Texts, also die Höhe des Blocks
  (Zeilenzahl mal Zeilenabstand); Breite und Höhe sind dann vertauscht."
  (if (or (= rotation nil) (= rotation :none))
      (c.engine_text_width (or font 0) text size)
      (c.engine_text_width_rotated (or font 0) text size
                                   (code-of rotations rotation "Drehung eines Texts"))))

(fn wrap-text [font text size width]
  "Die Zeilen des Texts bei :wrap true in dieser Breite, mit Zeilenwechseln verbunden (für ui.wrap, das sie zerlegt).
  Gleiche Regel und Maße wie das native Layout. Nicht endliche Angaben oder Größe 0 liefern einen leeren Text."
  (base.text (c.engine_wrap_text (or font 0) text size width)))

(fn video [path]
  "Öffnet ein Video (AVI mit Motion-JPEG und PCM-Ton) und liefert seine Nummer, oder nil, wenn es nicht geht.
  Zu sehen ist es in einem Kasten (set-box-video, ui :video); play-video lässt es laufen."
  (c.engine_video path))

(fn video-size [id]
  "Breite und Höhe des Videobilds in Bildpunkten."
  (values (c.engine_video_width id) (c.engine_video_height id)))

{:set-title c.engine_set_window_title
 :canvas-width c.engine_canvas_width
 :window-height c.engine_window_height
 : font
 : font-size
 : font-sdf
 : font-sdf-prepare
 : bitmap-font
 : text-width
 ;; Zeilen des nativen Umbruchs, mit Zeilenwechseln verbunden (ui.wrap zerlegt sie).
 : wrap-text
 ;; Ein Kasten zeigt ein Video oder die Nebenansicht (ui :video und :view); nil löst die Bindung.
 :set-box-video (fn [box video] (c.engine_box_set_video box (or video -1)))
 :set-box-view (fn [box view] (c.engine_box_set_view box (or view -1)))
 ;; Ein Kasten zeigt das Bild eines 3D-Rechtecks (Platz 1 bis 4); nil löst die Bindung. Der Renderer
 ;; kopiert das Bild dann nicht ins Hauptfenster, sondern der Kasten zeichnet es an seiner Stelle in der Oberfläche.
 :set-box-viewport (fn [box place] (c.engine_box_set_viewport box (or place -1)))
 : video
 :remove-video c.engine_remove_video
 :play-video (fn [id loop?] (c.engine_video_play id (= loop? true)))
 :pause-video c.engine_video_pause
 :set-video-time c.engine_video_set_time
 :set-video-volume c.engine_video_set_volume
 :video-time c.engine_video_time
 :video-duration c.engine_video_duration
 :video-playing? c.engine_video_playing
 : video-size}
