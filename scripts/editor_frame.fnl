;; Reine Rechnung des Editor-Rahmens. Die Aufteilung des Fensters (Menüleiste, Werkzeugleiste, vier Teiler,
;; Statuszeile), die Lagen schwebender Werkzeugfenster und die Einstellungsdatei editor.settings im
;; Speicherverzeichnis (engine.save-directory). Ohne Engine; die Anwendung setzt die Rechtecke aus diesen Zahlen.
;;
;;   (local frame (require :editor_frame))
;;   (local settings (frame.merge (frame.defaults) (frame.parse text)))
;;   (local area (frame.layout 1280 720 settings.splits))
;;   (frame.format settings)                       ; Text der Einstellungsdatei
;;
;; Teilerlagen sind Größen der ersten Fläche (links, oben), wie layout.splitter sie führt; die Anwendung liest sie
;; aus den Einträgen zurück, damit Ziehen und Einstellungsdatei dieselbe Zahl meinen.
;; Maße aus dem Thema (ui_metrics, kompakt): Kopfleiste 26 (Menüs, Spielgruppe und bei eigener
;; Fensterleiste die Fensterknöpfe in einer Zeile, ohne Titel; keine Werkzeugleiste darunter),
;; Statuszeile 21, Teiler 1. Beim Laden gelten die Vorgaben des Themas; ein Themenwechsel im Lauf setzt den
;; Rahmen nicht neu (offener Punkt).
(local metrics (require :ui_metrics))
(local MENU-HEIGHT (metrics.get :toolbar-height))
;; Rand, den ein schwebendes Fenster des Editors freilässt: oben unter der Leiste des
;; Hauptfensters (sonst läge seine Kopfleiste in den Trefferzonen der eigenen Fensterleiste, die das System beim Druck
;; nimmt), ringsum der Rand der Größenänderung (6 dp, wie editor_leiste). So bleibt seine Kopfleiste immer erreichbar,
;; wie in Godot und Unity.
(local FRAME-BORDER 6)
(local DOCK-MARGIN [(+ MENU-HEIGHT FRAME-BORDER) FRAME-BORDER FRAME-BORDER FRAME-BORDER])
(local STATUS-HEIGHT (metrics.get :status-height))
(local DIVIDER (metrics.get :splitter-width))
;; Der Teiler nimmt im Layout nur die 1 dp der Linie ein; die Trefferzone ist 7 dp breit und liegt
;; mittig über der Linie (je 3 dp über den Nachbarflächen).
(local HIT (or (metrics.get :splitter-hit) 7))
;; Kopf über den Bereichen: nur die Kopfleiste (keine Werkzeugleiste).
(local HEAD MENU-HEIGHT)
;; Kopfzeile eines Bereichs: Innenabstand oben, Titelhöhe, Abstand zum Inhalt (dieselbe Rechnung in allen
;; Editor-Modulen); der Einzug links ist Innenabstand plus kleiner Abstand.
(local PANE-PADDING (metrics.get :padding))
(local PANE-TITLE-HEIGHT (metrics.get :field-height))
(local PANE-INSET (+ (metrics.get :padding) (metrics.get :gap)))
(local PANE-HEAD (+ PANE-PADDING PANE-TITLE-HEIGHT (metrics.get :gap)))
;; Höhe des zugeklappten unteren Bereichs: genau seine Reiterleiste (Innenabstand oben und Reiterhöhe, 34 dp). Mit
;; PANE-HEAD (32) ragten die Reiter 2 dp über den Ausschnitt hinaus.
(local BOTTOM-COLLAPSED (+ PANE-PADDING (metrics.get :tab-height)))
;; Kleinstes Fenster (800 × 500) und die Mindestmaße der Teiler; die Wurzel selbst darf nie kleiner
;; als ihre Inhalte werden.

;; Mindestmaße der vier Teiler: {erste Fläche, zweite Fläche}.
(local minimums
  ;; Die zweite Fläche des Hauptteilers trägt den rechten Teiler (Mitte | Seitenleiste); sie muss dessen
  ;; Mindestbreite halten (Mitte 240 + Griff + Seitenleiste 220), sonst ragte der rechte Teiler über seine Fläche
  ;; hinaus.
  ;; 220 für die Seitenleiste: der Inspektor braucht je Zeile 198 dp (Beschriftung 48, Feld 68, Hinweis 44,
  ;; Zurücksetzen 26, drei Abstände 12) plus zweimal Innenabstand 6 = 208; 220 lässt 12 dp Luft.
  {:main [180 (+ 240 DIVIDER 220)]
   ;; Der untere Bereich (Projektbaum oder Konsole) braucht Reiterleiste, Filterzeile und eine Zeile; unter 120
   ;; bliebe kein Platz für Inhalt. Darüber bleiben mindestens 220 dp für die Ansicht (der untere Bereich liegt
   ;; der untere Bereich nur unter der Mitte).
   :bottom [220 120]
   :right [240 220]
   ;; Textvorschau unten in der Seitenleiste: Kopf 38 + Titel 28 + Feld 26 + eine Zeile 22 braucht 130.
   :side [120 130]})

;; Mindestmaß des Hauptfensters in dp. Darunter überlappten sich Leisten und Bereiche,
;; und die 3D-Ansicht zeigte Streifen. Breite 640, bei der der Rahmen noch sauber steht (die Ansicht gibt dann von
;; ihrem Mindestmaß ab). Höhe ebenso: Kopf, Statuszeile, Teiler, der untere Bereich mit 120 und die Ansicht mit
;; VIEW-HEIGHT-SMALLEST statt ihrer 220 (`bottom-height` lässt den unteren Bereich nie unter 120, die Ansicht gibt
;; nach). So ist das Mindestmaß 640 × 360 dp und passt bei Skalierung 2 in 1280 × 720 Bildpunkte; mit 388 dp wüchse
;; das Fenster dort über den Bildschirm, und der Fuß von Dialogen läge außerhalb.
(local VIEW-HEIGHT-SMALLEST 192)
(local WINDOW-MINIMUM [640 (+ HEAD STATUS-HEIGHT VIEW-HEIGHT-SMALLEST DIVIDER (. minimums :bottom 2))])

(local defaults
  ;; split.unten ist die Höhe des unteren Bereichs (zweite Fläche), nicht des oberen Teils: Ein höheres Fenster
  ;; soll dem Bild Platz geben und den Bereich lassen, wie er ist. Die übrigen Teiler führen die Größe ihrer ersten
  ;; Fläche (links beziehungsweise oben), wie layout.splitter sie führt.
  {:splits {:main 280 :bottom 200 :right 626 :side 205 :project 220}
   :windows {;; Befehlspalette (ziehbare Kopfzeile, Lage gemerkt). Die Größe folgt dem Inhalt.
             :palette [384 240 420 300]}
   ;; Sichtbarkeit der Bereiche (Menü „Ansicht“, je ein Kürzel). Ein ausgeblendeter Bereich nimmt keinen Platz
   ;; mehr ein, der Teiler verschwindet, die Nachbarn füllen die Fläche; die eingeblendete Größe steht weiter in den
   ;; Teilerlagen. `:bottom` ist der untere Bereich mit den Reitern Projekt und Konsole (zu: nur die Reiterleiste).
   ;; Kein eigener Fokusbereich mehr; der Inspektor füllt die rechte Spalte. Die zweite Fläche des
   ;; Seitenteilers zeigt nur auf Wunsch die Textvorschau.
   :panes {:sidebar true :view true :inspector true
           :bottom true :status-bar true}
   ;; Reiter, die als eigenes Fenster gelöst sind (Pfade in der Folge des Lösens).
   :detached []
   ;; Reiter des unteren Bereichs (:project oder :console); der Zustand (offen/zu) steht in :panes :bottom.
   :bottom-tab :project
   ;; Ansicht des Inhalts im Projektbrowser, :tiles oder :list. Die Liste ist
   ;; mit Spalten die Vorgabe: Der untere Bereich ist niedrig (wenige Kachelreihen), die Liste zeigt mehr und dazu Art,
   ;; Größe und Datum (wie die Detailansicht des Explorers).
   :project-view :list
   ;; Einstellungen des Editors (Reiter „Editor“). Sie wirken sofort; Schrift und Symbol bauen die
   ;; Oberfläche neu. :theme ist :dark oder :light, :darken 0 bis 1 (Dosis des Stem-Darkenings für helle Tinte,
   ;; dunkle bleibt voll), :camera die Empfindlichkeit des Umsehens/Kreisens (1 = Vorgabe). Schrift 13 und Dosis
   ;; 0,25 sind die Vorgaben des Themas.
   ;; Grauleiter: :tone ist :warm (Vorgabe) oder :neutral, :accent :standard (Vorgabe des Themas: dunkel Bernstein,
   ;; hell Bernstein), :amber, :slate, :petrol oder :graphite; beides färbt die Oberfläche sofort um.
   :editor {:theme :dark :tone :warm :accent :standard :corners :round :font-size 13 :symbol-size 16 :darken 0.25 :camera 1
            :show-shortcuts true :language "de"
            ;; Leiste der 3D-Ansicht: Schrittweiten des Einrastens (Verschieben in Metern, Drehen in Grad, Skalieren als Faktor).
            :snap-move 0.5 :snap-rotate 15 :snap-scale 0.1
            ;; Raster der Knotenflächen (Material, Animationsgraph): Schalter in deren Leiste, gemerkt.
            :node-grid false}})


;; Bereiche des ablenkungsfreien Modus (editor_distraction_free): Nur diese Namen nimmt `distraction-free.restore` an
;; (sonst führte der Modus jede Befehlskennung aus der Datei aus).
(local DISTRACTION-AREAS {"sidebar" true "inspector" true "bottom" true "outline" true "text-preview" true})

;; Arten der Konsole, die `console.hidden` ausblenden kann (Folge der Umschalter).
(local CONSOLE-KINDS [:error :warning :message])

(fn console-kinds [names]
  "Bekannte Arten aus einer Liste von Namen, in der Folge der Umschalter, ohne Doppelte."
  (let [wanted (collect [_ name (ipairs (or names []))] (tostring name) true)]
    (icollect [_ kind (ipairs CONSOLE-KINDS)] (when (. wanted kind) kind))))

;; Arten, deren Artsymbole eine eigene Farbe tragen können (editor_symbol_colors.KINDS; hier als
;; Menge, damit editor_frame ohne das Modul der Farben auskommt). Vorgabe: keine Farbe, alles einfarbig.
(local SYMBOL-KINDS {"model" true "light" true "camera" true "body" true "audio" true "environment" true "scene" true
                     "marker" true "script" true})

(fn color-text? [value]
  (and (= (type value) :string) (not= nil (string.match value "^#%x%x%x%x%x%x$"))))

(local ACCENT-CHOICES {"standard" :standard "amber" :amber "slate" :slate "petrol" :petrol
                       "graphite" :graphite :standard :standard :amber :amber :slate :slate
                       :petrol :petrol :graphite :graphite})

(fn clamp [value low high]
  (math.min (math.max value low) high))

(fn finite? [value]
  (and (= (type value) :number) (= value value) (< (math.abs value) math.huge)))

(fn copy-rect [rect]
  [(. rect 1) (. rect 2) (. rect 3) (. rect 4)])

(fn window-name? [name]
  "Ob ein Name zu einem Fenster in der Einstellungsdatei passt (auch losgelöste Reiter: tab-<pfad>)."
  (and (= (type name) :string) (not= nil (string.match name "^[%w%._%-]+$"))))

(fn copy [settings]
  "Tiefe Kopie der Einstellungen (die Vorgaben bleiben unverändert)."
  (let [copy {:splits {} :windows {} :panes {} :detached [] :editor {}
              :bottom-tab :project :project-view :list :symbol-colors {} :shortcuts {}}]
    (each [name value (pairs defaults.splits)] (tset copy.splits name value))
    (each [name rect (pairs defaults.windows)] (tset copy.windows name (copy-rect rect)))
    (each [name value (pairs defaults.panes)] (tset copy.panes name value))
    (each [name value (pairs defaults.editor)] (tset copy.editor name value))
    (when settings
      (each [name value (pairs (or settings.splits {}))]
        (when (and (finite? value) (. defaults.splits name)) (tset copy.splits name value)))
      (each [name rect (pairs (or settings.windows {}))]
        (when (and (window-name? name) (not= nil (. rect 1))
                   (finite? (. rect 1)) (finite? (. rect 2)) (finite? (. rect 3)) (finite? (. rect 4)))
          (tset copy.windows name (copy-rect rect))))
      (each [name value (pairs (or settings.panes {}))]
        (when (not= nil (. defaults.panes name)) (tset copy.panes name (= value true))))
      (each [_ path (ipairs (or settings.detached []))]
        (when (and (= (type path) :string) (> (length path) 0)) (table.insert copy.detached path)))
      (when (or (= settings.bottom-tab :project) (= settings.bottom-tab :console))
        (set copy.bottom-tab settings.bottom-tab))
      (when (= settings.project-view :tiles) (set copy.project-view :tiles))
      (when (= (type settings.console-hidden) :table)
        (set copy.console-hidden (console-kinds settings.console-hidden)))
      ;; Ablenkungsfreier Modus: an, solange die Liste der umgelegten Bereiche steht (auch leer).
      (when (= (type settings.distraction-free) :table)
        (set copy.distraction-free (icollect [_ name (ipairs settings.distraction-free)]
                                     (when (. DISTRACTION-AREAS name) name))))
      ;; Abweichende Kürzel je Befehl als Text der Datei (editor_settings_shortcuts liest ihn).
      (each [id text (pairs (or settings.shortcuts {}))]
        (when (and (= (type id) :string) (= (type text) :string) (string.match id "^[%w%._%-]+$")
                   (not (string.find text "[#\n]")))
          (tset copy.shortcuts id text)))
      (each [kind value (pairs (or settings.symbol-colors {}))]
        (when (and (. SYMBOL-KINDS (tostring kind)) (color-text? value))
          (tset copy.symbol-colors (tostring kind) (string.lower value))))
      (let [editor (or settings.editor {})]
        (when (or (= editor.theme :dark) (= editor.theme :light)) (set copy.editor.theme editor.theme))
        (when (or (= editor.tone :warm) (= editor.tone :neutral)) (set copy.editor.tone editor.tone))
        (when (or (= editor.corners :fine) (= editor.corners :round)) (set copy.editor.corners editor.corners))
        (when (. ACCENT-CHOICES editor.accent) (set copy.editor.accent editor.accent))
        (when (and (finite? editor.font-size) (>= editor.font-size 9) (<= editor.font-size 14))
          (set copy.editor.font-size (math.floor (+ 0.5 editor.font-size))))
        (when (and (finite? editor.symbol-size) (>= editor.symbol-size 12) (<= editor.symbol-size 20))
          (set copy.editor.symbol-size (math.floor (+ 0.5 editor.symbol-size))))
        (when (and (finite? editor.darken) (>= editor.darken 0) (<= editor.darken 1))
          (set copy.editor.darken editor.darken))
        (when (and (finite? editor.camera) (> editor.camera 0) (<= editor.camera 10))
          (set copy.editor.camera editor.camera))
        (when (= (type editor.show-shortcuts) :boolean) (set copy.editor.show-shortcuts editor.show-shortcuts))
        (when (= (type editor.node-grid) :boolean) (set copy.editor.node-grid editor.node-grid))
        (when (and (= (type editor.language) :string) (editor.language:match "^[%w_%-]+$"))
          (set copy.editor.language editor.language))
        (each [_ name (ipairs [:snap-move :snap-rotate :snap-scale])]
          (let [value (. editor name)]
            (when (and (finite? value) (> value 0) (<= value 1000)) (tset copy.editor name value))))))
    copy))

(fn defaults-copy []
  (copy nil))

(fn trim [text]
  "Leerraum am Anfang und Ende entfernen, ohne string.trim vorauszusetzen."
  (let [inner (string.match text "^%s*(.-)%s*$")]
    (or inner "")))

(fn number-text [value]
  "Zahl in kürzester fester Form (ganze Zahlen ohne Nachkommastellen)."
  (if (= value (math.floor value)) (string.format "%d" (math.floor value))
      (string.format "%.6g" value)))

(fn read-rect [text]
  "Vier Zahlen aus a,b,c,d; nil, wenn es keine vier endlichen Zahlen sind."
  (let [parts []]
    (each [part (string.gmatch text "[^,]+")]
      (table.insert parts (tonumber (trim part))))
    (if (and (= (length parts) 4) (finite? (. parts 1)) (finite? (. parts 2))
             (finite? (. parts 3)) (finite? (. parts 4)))
        parts
        nil)))

(fn read-editor [settings key value]
  "Eine Zeile editor.<name> in die Einstellungen übernehmen; verdorbene Werte bleiben weg (Vorgabe gilt)."
  (let [number (tonumber value)]
    (if (= key "theme") (when (or (= value "dark") (= value "light"))
                          (tset settings.editor :theme (if (= value "light") :light :dark)))
        (= key "tone") (when (or (= value "warm") (= value "neutral"))
                            (tset settings.editor :tone (if (= value "neutral") :neutral :warm)))
        (= key "corners") (when (or (= value "fine") (= value "round")) (tset settings.editor :corners (if (= value "round") :round :fine)))
        (= key "accent") (when (. ACCENT-CHOICES value) (tset settings.editor :accent (. ACCENT-CHOICES value)))
        (= key "font") (when (and (finite? number) (>= number 9) (<= number 14))
                            (tset settings.editor :font-size (math.floor (+ 0.5 number))))
        (= key "symbol") (when (and (finite? number) (>= number 12) (<= number 20))
                           (tset settings.editor :symbol-size (math.floor (+ 0.5 number))))
        (= key "darken") (when (and (finite? number) (>= number 0) (<= number 1))
                           (tset settings.editor :darken number))
        (= key "camera") (when (and (finite? number) (> number 0) (<= number 10))
                           (tset settings.editor :camera number))
        (or (= key "snap-move") (= key "snap-rotate") (= key "snap-scale"))
        (when (and (finite? number) (> number 0) (<= number 1000)) (tset settings.editor key number))
        (= key "language") (when (value:match "^[%w_%-]+$") (tset settings.editor :language value))
        (= key "show-shortcuts") (when (or (= value "0") (= value "1") (= value "true") (= value "false"))
                                 (tset settings.editor :show-shortcuts (or (= value "1") (= value "true"))))
        (= key "node-grid") (when (or (= value "0") (= value "1"))
                                  (tset settings.editor :node-grid (= value "1")))
        nil))
  settings)

(fn parse [text]
  "Liest split.<name> = Zahl, fenster.<name> = x,y,Breite,Höhe, bereich.<name> = 1|0,
  losgeloest.<n> = Pfad und editor.<name> = Wert. Unbekannte oder verdorbene Zeilen bleiben weg; die Vorgaben
  gelten dann. nil ergibt eine leere Tabelle."
  (let [settings {:splits {} :windows {} :panes {} :detached [] :editor {}
                  :symbol-colors {} :shortcuts {}}]
    (when text
      (each [line (string.gmatch text "[^\n]+")]
        (let [clean (trim (or (string.match line "^([^#]*)") ""))]
          (when (not= clean "")
            (let [(key value-text) (string.match clean "^([%w%._%-]+)%s*=%s*(.*)$")]
              (when key
                (when (= key "distraction-free.restore")
                  (set settings.distraction-free
                       (icollect [name (string.gmatch value-text "[^,%s]+")]
                         (when (. DISTRACTION-AREAS name) name))))
                ;; Symbol-color.<art> = rrggbb (sRGB, ohne „#“: das beginnt in dieser Datei einen
                ;; Kommentar); unbekannte Arten und verdorbene Farben bleiben weg.
                (let [kind (string.match key "^symbol%-color%.([%w_%-]+)$")
                      value (.. "#" (trim value-text))]
                  (when (and kind (. SYMBOL-KINDS kind) (color-text? value))
                    (tset settings.symbol-colors kind (string.lower value))))
                ;; Shortcut.<befehl> = Quellen (leer: kein Kürzel); geprüft beim Anwenden.
                (let [command (string.match key "^shortcut%.([%w%._%-]+)$")]
                  (when command (tset settings.shortcuts command (trim value-text))))
                (when (= key "console.hidden")
                  (set settings.console-hidden
                       (console-kinds (icollect [name (string.gmatch value-text "[^,%s]+")] name))))
                (when (= key "project.view")
                  (set settings.project-view (if (= (trim value-text) "tiles") :tiles :list)))
                (let [tab (and (= key "bottom.tab") (trim value-text))]
                  (when (or (= tab "project") (= tab "console"))
                    (set settings.bottom-tab (if (= tab "console") :console :project))))
                (let [name (string.match key "^split%.([%w%-_]+)$")]
                  (if name
                      (let [value (tonumber (trim value-text))]
                        (when (and (finite? value) (. defaults.splits name))
                          (tset settings.splits name value)))
                      (let [window (string.match key "^window%.([%w%._%-]+)$")]
                        (if window
                            ;; Nur bekannte Fenster (Vorgabe in defaults.windows) und gelöste Reiter (`tab-…`,
                            ;; editor_dock): Eine Zeile eines entfallenen Fensters (etwa `window.materials`)
                            ;; fällt so beim nächsten Schreiben fort, statt ewig mitgeschrieben zu werden.
                            (let [rect (and (or (. defaults.windows window) (= (window:sub 1 4) "tab-"))
                                            (read-rect value-text))]
                              (when rect (tset settings.windows window rect)))
                            (let [pane (string.match key "^area%.([%w%-_]+)$")]
                              (if pane
                                  (when (and (not= nil (. defaults.panes pane))
                                             (or (= (trim value-text) "0") (= (trim value-text) "1")))
                                    (tset settings.panes pane (= (trim value-text) "1")))
                                  (let [index (string.match key "^detached%.(%d+)$")]
                                    (if index
                                        (when (> (length (trim value-text)) 0)
                                          (table.insert settings.detached (trim value-text)))
                                        (let [editor (string.match key "^editor%.([%w%-_]+)$")]
                                          (when (and editor (. defaults.editor editor))
                                            (read-editor settings editor (trim value-text))))))))))))))))))
    settings))

(fn format [settings]
  "Text der Einstellungsdatei in fester Folge; dieselben Zahlen ergeben denselben Text."
  (let [lines ["# Editor: Aufteilung und Fensterlagen. Löschen setzt die Vorgaben."
               "# Teiler: Größe der ersten Fläche (links beziehungsweise oben)."]]
    (each [_ name (ipairs [:main :bottom :right :side :project])]
      (table.insert lines (.. "split." name " = " (number-text (. settings.splits name)))))
    (table.insert lines "# Bereiche: 1 sichtbar, 0 ausgeblendet (Menü Ansicht).")
    (each [_ name (ipairs [:sidebar :view :inspector :bottom :status-bar])]
      (table.insert lines (.. "area." name " = " (if (. settings.panes name) "1" "0"))))
    (table.insert lines "# Unterer Bereich: Reiter project oder console.")
    (table.insert lines (.. "bottom.tab = " (if (= settings.bottom-tab :console) "console" "project")))
    (table.insert lines "# Projektbrowser: Ansicht list (Spalten, Vorgabe) oder tiles.")
    (table.insert lines (.. "project.view = " (if (= settings.project-view :tiles) "tiles" "list")))
    ;; Nur mit ausgeblendeten Arten (sonst bleibt der Text wie zuvor).
    (when (> (length (or settings.console-hidden [])) 0)
      (table.insert lines "# Konsole: ausgeblendete Arten (error, warning, message).")
      (table.insert lines (.. "console.hidden = " (table.concat settings.console-hidden ","))))
    ;; Nur im ablenkungsfreien Modus (sonst bleibt der Text wie zuvor): die Bereiche, die ein zweiter Druck öffnet.
    (when settings.distraction-free
      (table.insert lines "# Ablenkungsfreier Modus an: Bereiche, die beim Verlassen wieder eingeblendet werden.")
      (table.insert lines (.. "distraction-free.restore = " (table.concat settings.distraction-free ","))))
    (table.insert lines "# Reiter, die als eigenes Fenster gelöst sind (Pfad in der Folge des Lösens).")
    (each [index path (ipairs (or settings.detached []))]
      (table.insert lines (.. "detached." (tostring index) " = " path)))
    (table.insert lines "# Fenster: x,y,Breite,Höhe in Einheiten der Zeichenfläche.")
    (let [names []]
      (each [_ name (ipairs [:palette])]
        (when (. settings.windows name) (table.insert names name)))
      (let [extra []]
        (each [name _ (pairs (or settings.windows {}))]
          (when (not= name :palette)
            (table.insert extra name)))
        (table.sort extra)
        (each [_ name (ipairs extra)] (table.insert names name)))
      (each [_ name (ipairs names)]
        (let [rect (. settings.windows name)]
          (table.insert lines (.. "window." name " = " (number-text (. rect 1)) ","
                                  (number-text (. rect 2)) "," (number-text (. rect 3)) ","
                                  (number-text (. rect 4)))))))
    (table.insert lines "# Editor-Einstellungen: Thema, Schrift, Symbol, Darkening, Kamera, Kürzel.")
    (let [editor (or settings.editor defaults.editor)]
      (table.insert lines (.. "editor.theme = " (if (= editor.theme :light) "light" "dark")))
      (table.insert lines (.. "editor.tone = " (if (= editor.tone :neutral) "neutral" "warm")))
      (table.insert lines (.. "editor.corners = " (if (= editor.corners :round) "round" "fine")))
      (table.insert lines (.. "editor.accent = " (tostring (or editor.accent :standard))))
      (table.insert lines (.. "editor.font = " (number-text editor.font-size)))
      (table.insert lines (.. "editor.symbol = " (number-text editor.symbol-size)))
      (table.insert lines (.. "editor.darken = " (number-text editor.darken)))
      (table.insert lines (.. "editor.camera = " (number-text editor.camera)))
      (table.insert lines (.. "editor.show-shortcuts = " (if editor.show-shortcuts "1" "0")))
      ;; Ohne Zeile gilt Deutsch; die Zeile steht nur bei einer anderen Wahl (Sprachtabellen: assets/lang/).
      (when (and editor.language (not= editor.language "de"))
        (table.insert lines (.. "editor.language = " editor.language)))
      (table.insert lines (.. "editor.snap-move = " (number-text editor.snap-move)))
      (table.insert lines (.. "editor.snap-rotate = " (number-text editor.snap-rotate)))
      (table.insert lines (.. "editor.snap-scale = " (number-text editor.snap-scale)))
      ;; Nur wenn eingeschaltet (wie die Sprache): Ohne Raster bleibt die Datei, wie sie war.
      (when editor.node-grid (table.insert lines "editor.node-grid = 1")))
    ;; Nur gewählte Farben (ohne Wahl bleibt die Datei, wie sie war), in fester Folge.
    (let [kinds (icollect [kind _ (pairs (or settings.symbol-colors {}))] kind)]
      (table.sort kinds)
      (when (> (length kinds) 0)
        (table.insert lines "# Farben der Artsymbole (Einstellungen → Editor → Symbolfarben); ohne Zeile einfarbig.")
        (each [_ kind (ipairs kinds)]
          (table.insert lines (.. "symbol-color." kind " = " (string.sub (. settings.symbol-colors kind) 2))))))
    ;; Nur abweichende Kürzel (ohne Belegung bleibt die Datei, wie sie war), nach Befehl geordnet.
    (let [ids (icollect [id _ (pairs (or settings.shortcuts {}))] id)]
      (table.sort ids)
      (when (> (length ids) 0)
        (table.insert lines "# Kürzel (Einstellungen → Kürzel): nur Abweichungen von der Vorgabe; leer heißt kein Kürzel.")
        (each [_ id (ipairs ids)]
          (let [text (. settings.shortcuts id)]
            (table.insert lines (.. "shortcut." id " =" (if (> (length text) 0) (.. " " text) "")))))))
    (.. (table.concat lines "\n") "\n")))

(fn split-position [name value extent]
  "Größe der ersten Fläche, geklemmt an die Mindestmaße und die Ausdehnung."
  (let [limits (. minimums name)
        low (. limits 1)
        high (math.max low (- extent DIVIDER (. limits 2)))]
    (clamp (or value low) low high)))

(fn head-height [_panes]
  "Höhe des Kopfs über den Bereichen: die Kopfleiste (Menüs, Spielgruppe, eigene Fensterleiste); keine
  Werkzeugleiste darunter."
  MENU-HEIGHT)

(fn status-height [panes]
  "Höhe der Statuszeile, 0 wenn sie ausgeblendet ist."
  (if (not= false (and panes panes.status-bar)) STATUS-HEIGHT 0))

(fn bottom-height [splits content-h panes]
  "Höhe des unteren Bereichs: die gespeicherte Höhe, geklemmt zwischen seinem Mindestmaß und dem, was dem oberen
  Teil sein Mindestmaß lässt. Ist der Bereich zu, bleibt nur seine Reiterleiste stehen."
  (let [open (not= false (and panes panes.bottom))
        limits (. minimums :bottom)
        low (if open (. limits 2) BOTTOM-COLLAPSED)
        high (math.max low (- content-h DIVIDER (. limits 1)))]
    (if open (clamp (or (and splits splits.bottom) (. defaults.splits :bottom)) low high)
        (math.min high BOTTOM-COLLAPSED))))

(fn layout [width height splits panes]
  "Rechtecke des Rahmens und der Bereiche aus der Oberfläche (Einheit dp) und den Teilerlagen. width und height
  sind die Maße der Oberfläche. panes (freiwillig) blendet die
  Statuszeile aus und schließt den unteren Bereich; alle übrigen Bereiche behalten ihren Platz (ihre Sichtbarkeit
  setzt das Skript über hidden, die Nachbarn füllen dann).

  Aufteilung wie Godot: Szenenbaum links und Inspektor rechts reichen über
  die volle Höhe unter den Leisten; der untere Bereich (Reiter Projekt und Konsole) steht nur unter der Mitte.
  Haupt (x): Szenenbaum | Rest; rechts (x): Mitte | Seitenleiste; unten (y): Ansicht über dem unteren Bereich (in
  der Mitte); Seite (y): Inspektor über der Textvorschau (in der Seitenleiste).
  Liefert :menu :status :content, je Teiler :rect und :position sowie :panes mit :scene-tree :view
  :inspector :preview :console (der untere Bereich trägt Projektbaum und Konsole)."
  (let [w (math.max 1 width)
        h (math.max 1 height)
        head (head-height panes)
        status (status-height panes)
        content-h (math.max 0 (- h head status))
        main-position (split-position :main (and splits splits.main) w)
        left [0 head main-position content-h]
        right [(+ main-position DIVIDER) head (math.max 0 (- w main-position DIVIDER)) content-h]
        right-x (. right 1)
        right-w (. right 3)
        right-position (split-position :right (and splits splits.right) right-w)
        sidebar-x (+ right-x right-position DIVIDER)
        sidebar-w (math.max 0 (- right-w right-position DIVIDER))
        bottom (bottom-height splits content-h panes)
        bottom-position (math.max 0 (- content-h DIVIDER bottom))
        side-position (split-position :side (and splits splits.side) content-h)]
    {:width w :height h
     :menu [0 0 w MENU-HEIGHT]
     :status [0 (- h status) w status]
     :content [0 head w content-h]
     :main {:rect [0 head w content-h] :position main-position}
     :right {:rect right :position right-position}
     :bottom {:rect [right-x head right-position content-h] :position bottom-position}
     :side {:rect [sidebar-x head sidebar-w content-h] :position side-position}
     :panes {:scene-tree left
             :console [right-x (+ head bottom-position DIVIDER) right-position bottom]
             :view [right-x head right-position bottom-position]
             :inspector [sidebar-x head sidebar-w side-position]
             :preview [sidebar-x (+ head side-position DIVIDER) sidebar-w (math.max 0 (- content-h side-position DIVIDER))]}}))

(fn read-history [path]
  "Zeilen einer Verlaufsdatei; fehlt sie, eine leere Liste."
  (let [handle (and path (io.open path "rb"))
        lines []]
    (when handle
      (let [text (handle:read "*a")]
        (handle:close)
        (each [line (string.gmatch (if (or (= text "") (= (string.sub text -1) "\n")) text (.. text "\n"))
                                   "([^\n]*)\n")]
          (table.insert lines line))))
    lines))

(fn write-history [path history]
  "Schreibt den Verlauf als Zeilen, über eine Nebendatei: Bei voller Platte bleibt der alte Verlauf stehen
  (sonst ginge er halb verloren). true oder nil und der Grund."
  (if (not path) true
      (let [text (if (> (length history) 0) (.. (table.concat history "\n") "\n") "")
            (ok reason) ((. (require :atomic_write) :write-file) path text)]
        (if ok true (values nil reason)))))

(fn window-rect [name settings width height]
  "Lage eines schwebenden Fensters, an die Fläche geklemmt. Mindestens 160 × 100, höchstens die Fläche."
  (let [given (. (or (and settings settings.windows) {}) name)
        fallback (. defaults.windows name)
        rect (or given fallback [40 100 320 200])
        w (clamp (. rect 3) 160 (math.max 160 width))
        h (clamp (. rect 4) 100 (math.max 100 height))
        x (clamp (. rect 1) 0 (math.max 0 (- width w)))
        y (clamp (. rect 2) 0 (math.max 0 (- height h)))]
    [x y w h]))

{:MENU-HEIGHT MENU-HEIGHT :STATUS-HEIGHT STATUS-HEIGHT :HEAD HEAD :DIVIDER DIVIDER
 :HIT HIT
 :FRAME-BORDER FRAME-BORDER :DOCK-MARGIN DOCK-MARGIN
 :PANE-PADDING PANE-PADDING :PANE-TITLE-HEIGHT PANE-TITLE-HEIGHT :PANE-INSET PANE-INSET :PANE-HEAD PANE-HEAD :BOTTOM-COLLAPSED BOTTOM-COLLAPSED
 :defaults defaults :defaults-copy defaults-copy :copy copy :parse parse :format format :layout layout
 :head-height head-height :status-height status-height :pane-names [:sidebar :view :inspector :bottom]
 :WINDOW-MINIMUM WINDOW-MINIMUM :window-rect window-rect :split-position split-position :number-text number-text :minimums minimums
 :bottom-height bottom-height :DISTRACTION-AREAS DISTRACTION-AREAS
 :read-history read-history :write-history write-history}
