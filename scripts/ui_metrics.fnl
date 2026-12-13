;; Maße der Oberfläche als Daten. Die Vorgaben folgen einer kompakten Oberfläche (Zeilen 16 bis 20 px, Eckenradius
;; 3); Schrift und mit ihr Zeilen und Abstände sind etwas größer. Die Palette steht in ui_theme.fnl.
;;
;; Drei Schriftgrößen tragen die ganze Oberfläche: :font-body für fast alles (Menüs, Knöpfe, Felder, Listen, Bäume,
;; Reiter, Statuszeile, Inspektor, Beschriftungen), :font-heading nur für Bereichstitel und :font-mono für Code und
;; Konsole. Weitere Größen gehören nicht ins Thema. Die Zahlen sind **Bildpunkte (dp)**, nicht Punkt; GNOME meint mit
;; 11 pt rund 15 px bei 96 dpi.
;;
;; Die Mono-Schrift steht in der Größenstufe des Textes und ist Adwaita Mono, ungehintet mit dosiertem Stem-Darkening
;; wie der übrige Text.
;;
;; Das Thema füllt die Tabelle (ui_theme.use), Widgets und Katalog lesen sie beim Bauen, nie je Schritt. Damit sind
;; Höhen, Abstände und Rundungen an einer Stelle und ein Themenwechsel braucht keine zweite Fassung der Module.
;;
;;   (metrics.get :row-height)          → 20
;;   (metrics.resolve [:metric :gap])   → 5   (Katalogangaben in .ui-Schemata)
;;   (metrics.load {:gap 6})            → setzt einzelne Maße (Thema, Prüfungen)
;;
;; Ohne Thema gelten die Vorgaben; sie sind der kompakte Satz, den auch ui_theme.use lädt.
(local defaults
  {:font-body 13
   :font-heading 15
   :font-mono 13
   ;; Stufe „Abschnitt“ der Komponentenköpfe im Inspektor, Textgröße
   ;; halbfett (FONT-STAGES unten), Kopfzeile :section-header-height.
   :font-section 13
   ;; Dosis des Stem-Darkenings für helle Tinte: 1 wäre ein Drittel des Versatzes, 0,25 ein Viertel davon. Titel und
   ;; Code nehmen 0,8 davon. Dunkle Tinte behält immer den vollen Versatz.
   :darken-strength 0.25
   ;; Zeilen, kompakt (im Inspektor wenig Bildlauf): Listen- und Baumzeilen 18, Felder und Knöpfe 20, Inspektorzeile
   ;; 22 (Feld 20 und je 1 dp Luft). Eine Dichte, kein Schalter.
   :row-height 18
   :row-height-compact 17
   :menu-row-height 21
   :menu-row-compact 19
   :menu-separator-height 10
   :table-header-height 21
   ;; Höhen von Bedienelementen und Leisten
   :button-height 20
   :field-height 20
   :dialog-button-height 26
   :title-height 26
   :tab-height 26
   :toolbar-height 26
   ;; Abstand der Inspektorzeilen (Feld :field-height mittig, Rest Luft).
   :inspector-row-height 22
   :status-height 21
   :disclosure-height 24
   ;; Breiten und Abstände
   ;; Der Teiler nimmt im Layout nur die 1 dp der Linie ein; die Trefferzone ist :splitter-hit breit
   ;; und liegt mittig über der Linie, je 3 dp über den Nachbarflächen (Rolle :splitter, Stileigenschaft 15).
   :splitter-width 1
   :splitter-hit 7
   :scrollbar-width 10
   ;; 8-dp-Raster des Gestaltungssystems: Innenabstände 8, Teilschritte 4 und 2.
   :gap 4
   :gap-small 2
   :padding 8
   :padding-small 4
   :field-inset 8
   ;; Haken- und Symbolspalte der Menüs: 16-dp-Symbol mittig, 4 dp Luft zum Text (8-dp-Raster).
   :menu-check-width 24
   :search-button-width 28
   :number-button-width 16
   ;; Die Winkel der Schrittknöpfe sind kleiner und dünner als die übrigen Symbole (etwa Kleinbuchstabenhöhe); beide
   ;; stehen rechts hinter dem Wert.
   :number-step-symbol 10
   ;; Zahlenfelder wie Godot: Spalte von ▴▾ rechts im Feld (Dreiecke 7 dp, ungerade Breite: mittig ohne
   ;; halben Bildpunkt).
   :number-spin-width 13
   :fold-symbol 9
   :icon-size 16
   ;; Der Symbolsatz liegt auf einem Raster von 3 Einheiten (48er viewBox), scharf bei 16, 32 und 48 Bildpunkten; bei
   ;; 14 läge keine Kante auf einem Bildpunkt.
   :icon-size-small 16
   :checkbox-size 16
   :tree-indent 12
   :tree-twisty-width 18
   :radio-dot 8
   :slider-thumb 12
   ;; Vorgabehöhe des Reglers — etwa die halbe Höhe eines Felds (22), damit er als schmales Widget wirkt.
   :slider-height 12
   ;; Höhe der gezeichneten Bahn (und ihrer Füllung): die halbe Höhe des Reglers, mittig; der Griff behält :slider-thumb
   ;; und steht über die Bahn hinaus. Die Maße der Adwaita-Themen (legacy) setzen 12.
   :slider-track 6
   ;; Vorgabebreite eines Reglers ohne eigene Breite und größte Breite in einer Formularzeile (Inspektor, Parameter):
   ;; der Regler füllt den Platz, aber nie mehr als :slider-max-width.
   :slider-width 100
   :slider-max-width 160
   :scroll-thumb-height 32
   :scroll-thumb-min 16
   ;; Die Bildlaufleiste ist eine Überlagerungsleiste nach GNOME: ein schmaler, halbtransparenter Griff ohne
   ;; sichtbare Bahn, beim Überfahren oder Rollen breiter. Die Spur bleibt die Trefferbreite (:scrollbar-width).
   :scroll-thumb-width 4
   :scroll-thumb-active-width 8
   :scroll-thumb-radius 2
   :scroll-thumb-radius-active 4
   :color-swatch 20
   :color-field-inset 26
   :color-text-inset 34
   :curve-tool-width 56
   :curve-tool-step 60
   :window-button 20
   :overflow-width 28
   ;; Kantenlänge eines Symbolknopfs ohne Text (flach) in Leisten, Kopfzeilen und Zeilen: 18, damit in 26er-Leisten
   ;; oben und unten je 4 dp Luft bleiben; 16er-Symbol mittig.
   :toolbar-button-width 18
   :disclosure-indent 22
   ;; Suchleiste und Dialogzeilen (18er-Knöpfe mit 4 dp Luft).
   :field-row 26
   ;; Kopf eines Abschnitts im Inspektor (so hoch wie eine Inspektorzeile; 18er-Knöpfe mit 2 dp Luft, Winkel 10 und
   ;; Symbol 16 mittig).
   :section-header-height 22
   :focus-title 41
   :description-height 34
   :switch-width 40
   :switch-height 22
   :switch-thumb 18
   ;; Inspektorzeile: Beschriftung, Feld, Hinweis „überschrieben“ und Zurücksetzen. Die Mindestbreiten
   ;; ergeben zusammen 198 dp; die Seitenleiste stoppt bei 220 dp, also bleiben nach dem Innenabstand 208 dp je
   ;; Zeile. Unter der Mindestbreite kürzt die Beschriftung („…“), dann das Feld; überlappt wird nie.
   :inspector-label-width 108
   :inspector-label-min 48
   :inspector-indicator-width 76
   :inspector-indicator-min 44
   :inspector-reset-width 20
   :inspector-field-min 68
   ;; Einheit rechts vom Feld (gemessen, höchstens so breit).
   :inspector-unit-max 64
   ;; Vektorzeile: die Beschriftung bleibt kürzer, damit die drei Komponenten Platz haben.
   :inspector-vector-label-width 72
   ;; Vektorfeld: Trefferbreite links vom Zahlfeld, Abstand zum Zahlfeld, Einzug im Feld. Die Achse zeigt sich als
   ;; schmale Markierung am Feldrand statt als farbigen Buchstaben.
   :vector-letter-width 10
   :vector-letter-width-wide 14
   :vector-inset 8
   :axis-mark-width 3
   ;; Gestaltungssystem: Höhe der Akzentlinie am gewählten Reiter (0: keine Linie, so die Adwaita-Themen).
   :tab-mark-height 2
   ;; Gestaltungssystem: Deckkraft des Schleiers unter modalen Dialogen und der Befehlspalette (schwarz, linear
   ;; gemischt). 0,6 linear dunkelt die dunklen Flächen sichtbar um etwa 40 % ab; 0,35 (Adwaita-Themen)
   ;; lässt den Grund kaum dunkler werden.
   :scrim-alpha 0.6
   ;; Rundungen und Ränder
   :radius 3
   :radius-large 4
   :border-width 1
   ;; Kante der Flächen: Lichtkante oben, Schattenkante unten, ein logischer Bildpunkt.
   :edge-width 1
   ;; Fenster
   :window-min-width 160
   :window-min-height 100})


;; Maße der Adwaita-Themen (`:adwaita-dark`/`:adwaita-light`): Schrift 14/16, Zeilen und Abstände im Verhältnis
;; 14/12. Die Themen der Grauleiter (`:dark`, `:light`) haben Schrift 13/15 mit mitgewachsenen Maßen (`SKIN.metrics`).
(local legacy
{:font-body 14 :font-heading 16 :font-mono 14
            ;; Abschnittsköpfe der Adwaita-Themen: Titelgröße, Kopf so hoch wie :field-row.
            :font-section 16 :section-header-height 30
            :darken-strength 0.25
            :row-height 22 :row-height-compact 21 :menu-row-height 23 :menu-row-compact 21
            :menu-separator-height 11 :table-header-height 23
            :button-height 26 :field-height 26 :dialog-button-height 28 :title-height 28
            :tab-height 28 :toolbar-height 28 :status-height 23 :disclosure-height 26
            :inspector-row-height 31
            :splitter-width 7 :splitter-hit 7 :scrollbar-width 10 :gap 5 :gap-small 2 :padding 7 :padding-small 4
            :field-inset 11 :menu-check-width 18 :search-button-width 28 :number-button-width 16
            :number-step-symbol 10 :number-spin-width 13 :fold-symbol 9
            :icon-size 16 :icon-size-small 14 :checkbox-size 16 :radio-dot 8 :tree-indent 12
            :tree-twisty-width 18 :slider-thumb 12 :slider-height 12 :slider-track 12 :slider-width 200 :slider-max-width 1000 :scroll-thumb-height 32 :scroll-thumb-min 16
            :scroll-thumb-width 4 :scroll-thumb-active-width 8 :scroll-thumb-radius 2
            :scroll-thumb-radius-active 4
            :color-swatch 24 :color-field-inset 30 :color-text-inset 38 :curve-tool-width 56
            :curve-tool-step 60 :window-button 20 :overflow-width 28 :toolbar-button-width 24
            :disclosure-indent 22 :field-row 30 :description-height 37 :focus-title 44
            :switch-width 40 :switch-height 22 :switch-thumb 18
            :inspector-label-width 108 :inspector-label-min 48
            :inspector-indicator-width 76 :inspector-indicator-min 44
            :inspector-reset-width 26 :inspector-field-min 68
            :inspector-unit-max 64
            :inspector-vector-label-width 72
            :vector-letter-width 10 :vector-letter-width-wide 14 :vector-inset 4 :axis-mark-width 3
            :tab-mark-height 0 :scrim-alpha 0.35
            :radius 3 :radius-large 4 :border-width 1 :edge-width 1
            :window-min-width 160 :window-min-height 100})

(var current nil)

;; Die geladenen Maße liegen in `engine.state` und überstehen F5 (sonst setzte das Neuladen des Moduls sie auf die
;; Vorgaben zurück). Ohne Engine (Prüfungen ohne Laufzeit) bleibt es ein Wert des Moduls.
(local (engine-ok engine) (pcall require :engine))

(fn state-store []
  (and engine-ok (= (type engine) :table) (= (type engine.state) :table) engine.state))

(fn copy [table]
  (let [result {}]
    (each [key value (pairs (or table {}))] (tset result key value))
    result))

(fn reset []
  "Setzt alle Maße auf die kompakten Vorgaben zurück."
  (set current (copy defaults))
  (let [store (state-store)]
    (when store (tset store :ui-metrics current)))
  current)

(fn restore []
  "Nach dem Neuladen des Moduls: die Maße, die das Thema geladen hatte, sonst die Vorgaben."
  (let [store (state-store)
        saved (and store (. store :ui-metrics))]
    (if (and saved (= (type saved) :table) (not= nil (. saved :font-body)))
        (set current saved)
        (reset))))

(fn get [name]
  "Maß nach seinem Namen; ein unbekannter Name ist ein Fehler."
  (let [value (. current name)]
    (assert (not= value nil) (.. "ui_metrics: unbekanntes Maß " (tostring name)))
    value))

(fn set-value [name value]
  "Setzt ein einzelnes Maß (für Prüfungen und eigene Themen)."
  (assert (= (type value) :number) (.. "ui_metrics: " (tostring name) " braucht eine Zahl"))
  (tset current name value)
  value)

(fn table-of []
  "Kopie aller Maße (Name → Zahl)."
  (copy current))

(fn load [given]
  "Setzt mehrere Maße; unbekannte Namen sind ein Fehler, damit ein Tippfehler nicht still wirkungslos bleibt."
  (each [name value (pairs (or given {}))]
    (assert (not= (. current name) nil) (.. "ui_metrics: unbekanntes Maß " (tostring name)))
    (set-value name value))
  current)

(fn metric? [value]
  "Ob eine Katalogangabe ein Maßverweis ist: [:metric :name] oder [:metric :name Faktor]."
  (and (= (type value) :table) (= (. value 1) :metric) (= (type (. value 2)) :string)
       (<= (length value) 3)))

(fn resolve [value]
  "Eine Katalogangabe: Maßverweis wird zur Zahl (mit optionalem Faktor), ein Feld daraus tief aufgelöst.
  Alles andere bleibt."
  (if (metric? value)
      (* (or (. value 3) 1) (get (. value 2)))
      (if (= (type value) :table)
          (let [result {}]
            (each [key part (pairs value)] (tset result key (resolve part)))
            result)
          value)))

(restore)

;; Schriftstufen der Grauleiter-Themen: je Stufe das Maß der Größe und das Gewicht der variablen Adwaita Sans. Weitere
;; Größen und Gewichte gehören nicht ins Thema. Das Gewicht der Titel gilt, wenn der Aufrufer `:heading-weight` an
;; `ui_theme.use` gibt (der Editor); ohne die Angabe sind Titel normal. Stufe „Abschnitt“ für die Köpfe der Abschnitte
;; im Inspektor und in den Einstellungen: Textgröße im Gewicht der Titel (dieselbe Angabe `:heading-weight`), nur in
;; der Rolle :section-title (`:roles`); anderswo ist halbfette Beschriftung in Textgröße keine gültige Stufe.
(local FONT-STAGES
  [{:name :text :size :font-body :weight 400}
   {:name :title :size :font-heading :weight 600}
   {:name :code :size :font-mono :weight 400}
   {:name :section :size :font-section :weight 600 :roles [:section-title]}])

{:defaults defaults :FONT-STAGES FONT-STAGES :legacy legacy :reset reset :get get :set set-value :load load :table table-of
 :metric? metric? :resolve resolve}
