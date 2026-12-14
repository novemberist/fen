;; Teil von editor.fnl: Zustand des Rahmens (engine.state), Thema und Maße aus den Editor-Einstellungen,
;; Konsole und Meldungen der Statuszeile, Kürzeltext und kleine Helfer (Fläche, Zeilenhöhe); dazu die
;; Rückruftabelle und die Namen der Einstellungsdatei. Geteilt wegen der Grenze von 200 lokalen Namen.

(local engine (require :engine))
(local t (. (require :lang) :t))   ; ein lokaler Name (Grenze von 200)
(local theme (require :ui_theme))
(local metrics (require :ui_metrics))
(local barlib (require :ui_widgets_window_bar))
(local console-log (require :ui_widgets_editor_console))
(local console-marks (require :editor_console_marks))
(local frame (require :editor_frame))
(local keys (require :editor_keys))
(local scene-ui (require :editor_scene))
(local play (require :editor_play))
(local project (require :editor_project))
(local settings (require :editor_settings))
(local state engine.state)
;; Name der Einstellungen unter build/saves/<Anwendung>/.
(local settings-name "editor")
;; Rückrufe als Namen (F5): der Schritt holt die Funktionen aus dieser Tabelle des aktuellen Skripts.
(local callbacks {})

;; Verlauf der Fennel-Eingabe. Er liegt neben editor.settings unter build/saves/<Anwendung>/<Name>/ und wird je
;; Sitzung fortgeschrieben (Lesen und Schreiben in editor_frame); die Einstellungsdatei selbst führt editor_settings.
(fn save-repl-history [f history]
  (set f.repl-history history)
  (let [directory (engine.save-directory settings-name true)]
    (when directory
      (let [(ok reason) (frame.write-history (.. directory "repl.history") history)]
        (when (not ok) (settings.report f (t :app.settings.history_not_saved {:reason (tostring reason)})))))))

(fn read-project-settings []
  "Die Angaben der Projektdatei des Arbeitsbereichs (die Engine liest beim Start nur die Datei der Anwendung)."
  (let [path (engine.workspace-file (project.project-file-name))
        text (and path (settings.read-file path))]
    (project.settings-of text)))

(fn ui-size []
  "Schriftgröße der Oberfläche aus dem Thema (ui_metrics), nie eine feste Zahl."
  (metrics.get :font-body))

;; Schrift- und Symbolgröße aus den Editor-Einstellungen. Die Maße gehen von den Vorgaben des Themas
;; (Schrift 13, Symbol 16) aus und verschieben die von der Schrift abhängigen um dieselbe Zahl; bei den Vorgaben
;; sind sie mit dem Thema gleich. Eine feste Formel träfe die
;; Themenmaße nicht, und nach einem Neubau (F5) bauten Teile mit Themen-, andere mit Editor-Maßen — die
;; Inspektoren scrollten dann um ein bis zwei Bildpunkte anders.
(fn editor-metrics [f]
  (let [editor (or (and f.settings f.settings.editor) frame.defaults.editor)
        base (. metrics.defaults :font-body)
        size (or editor.font-size base)
        symbol (or editor.symbol-size 16)
        delta (- size base)
        sized (fn [name] (math.max 8 (+ (. metrics.defaults name) delta)))]
    {:font-body size :font-heading (+ size 2) :font-mono size :font-section size
     :icon-size symbol :icon-size-small symbol
     :row-height (sized :row-height) :row-height-compact (sized :row-height-compact)
     :menu-row-height (sized :menu-row-height) :menu-row-compact (sized :menu-row-compact)
     :menu-separator-height (sized :menu-separator-height)
     :table-header-height (sized :table-header-height)
     :button-height (sized :button-height)
     :field-height (sized :field-height)
     :dialog-button-height (sized :dialog-button-height)
     :title-height (sized :title-height)
     :tab-height (sized :tab-height)
     :toolbar-height (sized :toolbar-height)
     :status-height (sized :status-height)
     :disclosure-height (sized :disclosure-height)
     :field-row (sized :field-row)
     :section-header-height (sized :section-header-height)
     :inspector-row-height (sized :inspector-row-height)
     :description-height (sized :description-height)
     :focus-title (sized :focus-title)}))

(fn theme-name [f]
  (if (= (and f.settings f.settings.editor f.settings.editor.theme) :light) :light :dark))

(fn theme-options [f]
  (let [editor (or (and f.settings f.settings.editor) frame.defaults.editor)]
    ;; Grauleiter: Grauton und Akzent kommen aus den Einstellungen; „standard“ nimmt die Vorgabe des Themas.
    ;; Die Schriften laden in der Pixelgröße der jetzigen Skalierung (engine.ui-scale); bei
    ;; Skalierung 2 wären sie sonst halb so groß wie die Zeilen in dp.
    ;; Schriftstufe „Titel“ halbfett (Bereichs-, Komponenten- und Dialogtitel heben sich vom Inhalt ab
    ;; wie in Godot und Blender; Werte, Beschriftungen und Hilfstexte bleiben normal, `ui_metrics.FONT-STAGES`).
    {:scale (engine.ui-scale) :darken-strength (or editor.darken 0.25) :metrics (editor-metrics f)
     :heading-weight (. metrics.FONT-STAGES 2 :weight)
     :corners (if (= editor.corners :round) :round :small) :tone (or editor.tone :warm) :accent (if (= editor.accent :standard) nil editor.accent)}))

(fn apply-theme [f]
  "Lädt Thema, Maße und Schriften aus den Editor-Einstellungen; die Farben gelten sofort."
  (set f.fonts (theme.use (theme-name f) (theme-options f)))
  ;; Farben der Artsymbole je Thema (ohne Wahl entsteht nichts).
  ((. (require :editor_symbol_colors) :install) f)
  f.fonts)

(fn display-shortcut [id]
  "Anzeigetext eines Befehls: das Kürzel des Registers, sonst die Einzeltaste der Leiste der 3D-Ansicht."
  (or ((. (require :editor_scene_keys) :shortcut-label) id) (keys.display-text id)))

(fn shortcut-text [f]
  "Anzeigefunktion für Kürzel in Menüs und Palette; nil, wenn die Einstellung „Kürzel anzeigen“ aus ist."
  (when (not= false (and f.settings f.settings.editor f.settings.editor.show-shortcuts))
    display-shortcut))

(fn surface-size []
  "Maße der Oberfläche in ihrer Einheit (dp). engine.canvas-width ist immer 720 hoch und taugt für dp nicht; die
  Engine rechnet die Fensterfläche über ui-surface-width/-height um."
  (values (engine.ui-width) (engine.ui-height)))

(fn line-height []
  "Höhe einer Zeile aus dem Thema (kompakte Zeile)."
  (metrics.get :row-height))

(fn frame-state []
  "Zustand des Rahmens in engine.state (F5). Die Einträge der Teiler und Fenster liegen in den Modulen. Ein Stand aus
  einer früheren Fassung bekommt den Spielzustand nachgetragen (F5 über eine Versionsgrenze)."
  (let [existing (. state :editor)]
    (if existing
        (do (when (not existing.play) (set existing.play (play.create)))
            existing)
        (let [fresh {:width 1280 :height 720 :scale 1 :area nil
                   :root nil :ids {} :routes nil :document nil
                   :fonts nil :project nil :start-scene nil
                   :settings (frame.defaults-copy) :settings-path nil :written nil
                   :splitters {} :pane-ids {} :placeholders {}
                   :bar nil :toolbar nil :status nil :console nil :console-rect nil
                   :console-open false
                   :palette nil
                   :session nil :docs nil :doc-band 0 :doc-state nil :code nil
                   :pane nil :pane-open false :play (play.create)
                   :project-settings {} :tree nil :start nil :recent []
                   :side-buttons nil :side-view nil :side-scene-root nil :side-empty nil :side-title nil
                   :messages [] :message (t :app.frame.ready) :repl-history []
                   :dock nil :revision 0 :menu-revision -1 :tool-buttons {}}]
        (set (. state :editor) fresh)
        fresh))))

;;; Konsole und Meldungen
(fn message-text [entry]
  "Text einer Zeile der Konsole: fertiger Text, oder {:key :args} in der jetzigen Sprache, oder {:text
  :fore} für eine farbige Zeile; der zweite Wert ist dann die Darstellung für console-log.append."
  (if (and (= (type entry) :table) entry.text)
      ;; Ausgabe des Spiels bringt Art, Verweis (Datei und Zeile) und Fortsetzung mit.
      (values entry.text {:fore entry.fore :kind entry.kind :link entry.link :continued entry.continued})
      (= (type entry) :table)
      (t entry.key entry.args)
      ;; Warnzeilen (auch die eines Spiels, „Spiel: Warnung …“) in der Bedeutungsfarbe Warnung; Fehler
      ;; kommen schon als {:text :fore} in Rot. Gemessen auf der Konsolenfläche: dunkel 11,5:1, hell 5,2:1.
      (and (= (type entry) :string)
           (let [plain (or (entry:match "^Spiel[^:]*: (.*)$") entry)]
             (or (plain:find "^[Ww]arnung") (plain:find "^WARNUNG") (plain:find "^[Ww]arning"))))
      (values entry {:fore (theme.cell-index :warning)})
      entry))

(fn log [f text]
  "Hängt eine Zeile an die Konsole (und an die Sammlung, aus der ein Neubau sie nachspielt). Die
  Art der Zeile (console-log.kind-of, aus der Farbe) zählt bei verdeckter Konsole für den Punkt am Reiter."
  (table.insert f.messages text)
  (when (> (length f.messages) 4096) (table.remove f.messages 1))
  (let [(line style) (message-text text)]
    (console-marks.note f (console-log.kind-of style))
    (when f.console (console-log.append f.console line style))))

(fn log-key [f key args]
  "Wie log, aber mit dem Schlüssel der Texttabelle: Ein Neubau nach einem Sprachwechsel schreibt die Zeile in der neuen Sprache."
  (log f {:key key :args args}))

;; Eine Meldung der Statuszeile blendet aus; sie wirkte sonst wie ein Zustand („Vorschau geschlossen“). Die
;; Konsole behält jede Meldung. Nach fünf Sekunden (300 Schritte), und jede neue
;; oder verfallene Meldung legt die Zellen neu (`f.message-dirty`, ausgewertet im `update` der Anwendung): Sonst
;; setzte die Meldung nur ihren Text in die Zelle der alten Breite, und eine Meldung nach einer leeren Zelle (Breite 0)
;; erschiene erst beim nächsten Neusatz der Statuszeile.
(local MESSAGE-STEPS 300)

(fn set-message [f text]
  (set f.message text)
  (set f.message-step (engine.raw.engine_step_number))
  (set f.message-dirty true)
  (when f.status (barlib.set-text f.status 5 text)))

(fn fade-message [f]
  "Nimmt eine abgelaufene Meldung zurück. Liefert true, wenn die Statuszeile neu gesetzt werden muss (neue oder
  verfallene Meldung)."
  (when (and f.status (not= f.message nil) (not= f.message "") f.message-step
             (> (- (engine.raw.engine_step_number) f.message-step) MESSAGE-STEPS))
    (set f.message "")
    (set f.message-dirty true)
    (barlib.set-text f.status 5 ""))
  ;; Der Abschnitt Spiel folgt dem Zustand des Spiels (der Start schickt keine Meldung, die
  ;; den Neusatz anstieß). Verglichen werden nur die Felder, kein Text je Schritt.
  (let [play f.play]
    (when (and play (or (not= play.phase f.play-phase-shown) (not= play.paused f.play-paused-shown)))
      (set f.play-phase-shown play.phase)
      ;; „angehalten“ folgt der Pause.
      (set f.play-paused-shown play.paused)
      (set f.message-dirty true)))
  (let [dirty (and f.status f.message-dirty)]
    (when dirty (set f.message-dirty nil))
    dirty))

;; Tabelle dieses Teils; editor.fnl holt die Namen am Kopf.
{:apply-theme apply-theme :callbacks callbacks :display-shortcut display-shortcut :editor-metrics editor-metrics :fade-message fade-message :frame-state frame-state :line-height line-height :log log :log-key log-key :message-text message-text :read-project-settings read-project-settings :save-repl-history save-repl-history :set-message set-message :settings-name settings-name :shortcut-text shortcut-text :surface-size surface-size :theme-name theme-name :theme-options theme-options :ui-size ui-size}
