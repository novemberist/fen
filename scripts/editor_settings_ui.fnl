;; Einstellungsfenster des Editors (Menü Bearbeiten → Einstellungen …). Zwei Reiter:
;;   Projekt: die Angaben der project.game als Formular. Text bleibt die Quelle — jede Änderung ist ein Befehl des
;;            Dokumentmodells (Rückgängig, unveränderte Zeilen Byte für Byte, Konflikt beim Speichern wie sonst).
;;   Editor:  Thema, Schriftgröße, Symbolgröße, Darkening-Stärke, Kamera-Empfindlichkeit und Kürzelanzeige aus
;;            editor.settings; sie wirken sofort (Schrift und Symbol bauen die Oberfläche neu).
;; Das Fenster ist eine eigene Wurzel mit Registern; die Rückrufe sind Namen (F5). Der Zustand (offen,
;; Reiter) liegt in engine.state.
;;
;; Wie Godots Project Settings wechselt das Fenster den Reiter nicht. Die Projektdatei wird in der Sitzung
;; geöffnet, aber nicht aktiviert und nicht in der Reiterleiste gezeigt (session.open :activate false :hidden true);
;; Mitte und Reiter bleiben, wie sie waren. Der Knopf „Quelltext“ öffnet sie bewusst als Reiter. Leere Felder
;; zeigen die wirksame Vorgabe der Engine gedämpft (engine.project-default), nicht das Minimum des Feldes.
(local engine (require :engine))
(local lang (require :lang))
(local ui (require :ui))
(local metrics (require :ui_metrics))
(local frame (require :editor_frame))
(local form (require :ui_widgets_form))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local layout (require :ui_widgets_window_layout))
(local scroll (require :ui_widgets_window_scroll))
(local ps (require :editor_project_settings))
(local project (require :editor_project))
(local session-lib (require :editor_session))
(local documents (require :documents))

(local WINDOW-WIDTH 560)
;; Platz für die Fußzeile mit dem Knopf „Quelltext“ unter den Reitern: Mit
;; 502 würde „Startszene“ knapp über der Fußzeile abgeschnitten; 16 dp mehr geben dem Inhalt Luft.
;; Suchfeld und Abschnittsköpfe brauchen mehr Höhe; das Fenster ist höchstens 600 hoch und hält zur Fläche Abstand.
(local WINDOW-HEIGHT 600)
(local FIELD-WIDTH 240)
;; Spalte der Taste auf der Seite „Kürzel“ (Strg+Umschalt+Alt+S passt hinein).
(local KEY-WIDTH 160)
(local shortcuts (require :editor_settings_shortcuts))

(fn store []
  (when (not engine.state.editor-settings-ui)
    (set engine.state.editor-settings-ui {:open false :window nil :tabs nil :tab 1
                                          :project nil :rows [] :seen -1}))
  engine.state.editor-settings-ui)

(fn message [state text]
  (when (and state.frame state.frame.message-name)
    (let [callback (. state.frame.callbacks state.frame.message-name)]
      (when callback (callback text)))))

;; --- Werte an die Widgets (still) ---

(fn show-symbol-color [row f keep-value]
  "Farbe einer Symbolart still in den Wähler (nicht mit keep-value: der Nutzer wählt gerade); die
  Spalte der Einheit nennt „einfarbig“ ohne Wahl."
  (let [colors (require :editor_symbol_colors)
        kind row.field.symbol-kind
        chosen (. (or f.settings.symbol-colors {}) (tostring kind))]
    (when (not keep-value) (form.set-color row.widget (colors.shown-color f kind) nil false))
    (when row.unit
      (basic.set-text row.unit (if chosen "" (lang.t :app.settings_ui.symbol_colors.mono))))))

(fn show-row [row text]
  (let [field row.field]
    (if (or (= field.kind :color) (= field.kind :actions) (= field.kind :shortcut))
        nil
        (= field.kind :switch)
        (let [(value _) (ps.show-value field text)] (basic.set-selected row.widget value))
        (= field.kind :number)
        ;; Ohne Zeile bleibt das Feld leer und zeigt den Platzhalter mit der Vorgabe der Engine.
        (form.set-number row.widget (tonumber (or text "")) {})
        (= field.kind :choice)
        (do (set row.widget.state.value (or text "")) (form.draw-choice row.widget))
        ;; Auch ein fokussiertes Feld folgt einem gewachsenen Dokumentstand (Rückgängig, fremde Änderung);
        ;; Getipptes ändert den Stand erst beim Übernehmen, deshalb geht dabei nichts verloren. Über form.set-text,
        ;; damit der Platzhalter bei einem leeren Wert zurückkommt.
        (when row.focus (form.set-text row.widget (or text "") {})))))

(fn sync-project [state text]
  (let [readings (ps.values-of (or text ""))]
    (each [_ row (ipairs state.rows)]
      (when (= row.group :project)
        (show-row row (. readings row.field.key))))))

;; --- Zeilen ---

(fn label-width [fields]
  (let [size (metrics.get :font-body)
        widths (icollect [_ field (ipairs fields)] (engine.text-width field.label size 0))]
    (+ (math.max 60 (math.max (table.unpack widths))) (metrics.get :gap))))

(fn unit-width [fields]
  (let [size (metrics.get :font-body)
        widths (icollect [_ field (ipairs fields)]
                 (engine.text-width (or field.unit "") size 0))
        widest (math.max (table.unpack widths))]
    (if (> widest 0) (+ widest (metrics.get :gap)) 0)))

(fn choice-items [field]
  ;; Die Kennung bleibt das gespeicherte Wort; nur die Anzeige wird übersetzt (Schlüssel nur für Editorfelder).
  ;; Die Sprachen kommen aus den Tabellen (assets/lang/*.lang); jede mit ihrem eigenen Namen.
  (if (= field.key "language")
      (icollect [_ entry (ipairs (lang.available))] {:id entry.code :label entry.name})
      (icollect [_ word (ipairs (or field.choices []))]
    (let [key (.. "app.settings_ui.choice." (string.gsub field.key "%-" "_") "." (string.lower word))]
      {:id word :label (if (lang.has? key) (lang.t key) word)}))))

(fn choice-label [field word]
  "Anzeigename eines Worts der Auswahl, sonst das Wort."
  (accumulate [found (tostring word) _ item (ipairs (choice-items field))]
    (if (= (tostring item.id) (tostring word)) item.label found)))

(fn default-text [field]
  "Der gedämpfte Platzhalter eines leeren Felds mit der wirksamen Vorgabe der Engine (engine.project-default);
  ohne Vorgabe nur „Vorgabe“. Ein Feld, dessen Vorgabe „aus“ bedeutet (0 bei Höchstens Bilder und Bilder im
  Hintergrund), nennt das ausdrücklich. Ein Auswahlfeld nennt die Vorgabe mit ihrem Anzeigenamen („Vorgabe
  Burley“ statt „Vorgabe burley“)."
  (let [value (engine.project-default field.key)]
    (if (and field.off-zero (= (tostring value) "0"))
        (lang.t :app.settings_ui.default_off)
        (if value
            (lang.t :app.settings_ui.default_with {:value (if (= field.kind :choice) (choice-label field value) value)})
            (lang.t :app.settings_ui.default)))))

(fn choice-hint [field]
  "Der Hinweis eines Auswahlfelds mit Anzeigenamen nennt die Wörter der Datei („Burley (burley), …“)."
  (let [named (icollect [_ item (ipairs (choice-items field))]
                (when (not= (tostring item.label) (tostring item.id))
                  (lang.t :w.editor_model.choice_pair {:label item.label :word item.id})))]
    ;; Nur Felder der Projektdatei (mit :label-key): Die Editorseite schreibt eigene Wörter (editor-text).
    (when (and (= field.kind :choice) (rawget field :label-key) (> (length named) 0))
      (lang.t :w.editor_model.choice_words {:list (table.concat named ", ")}))))

(fn make-row [state page group x y w h label-w unit-w field name callbacks]
  (let [gap (metrics.get :gap)
        widget-x (+ x label-w gap)
        ;; Die Feldbreite wechselte zwischen den Reitern (240 gegen 333), die Einheiten rutschten mit. Jetzt
        ;; eine feste Spalte von 240 dp auf beiden Seiten.
        widget-w (math.max 60 (math.min FIELD-WIDTH (- w label-w unit-w (* 2 gap))))
        ;; Alle Widgets tragen die Textschrift des Editors (die Textfelder standen in der Monoschrift).
        font state.font
        size (metrics.get :font-body)
        label (basic.label {:parent page :rect [x y label-w h] :text field.label :role :body :elide true
                            :font 0 :size (metrics.get :font-body)})
        widget (if (= field.kind :shortcut)
                   ;; Warnzeichen bei Konflikt, Knopf mit dem Kürzel (Klick nimmt eine Taste
                   ;; auf), Zurücksetzen und Entfernen als Symbolknöpfe wie im Inspektor.
                   (let [key-x (+ widget-x h gap)
                         warn (basic.icon {:parent page :symbol "warning" :rect [widget-x y h h]})
                         key (basic.button {:parent page :rect [key-x y KEY-WIDTH h] :text "–"
                                            :size (metrics.get :font-body) :on-click "settings-shortcut-record"})
                         reset (basic.button {:parent page :rect [(+ key-x KEY-WIDTH gap) y h h] :symbol "reset"
                                              :on-click "settings-shortcut-reset"})
                         remove (basic.button {:parent page :rect [(+ key-x KEY-WIDTH h (* 2 gap)) y h h] :symbol "delete"
                                               :on-click "settings-shortcut-remove"})]
                     (set key.shortcut-id field.key)
                     (set reset.shortcut-id field.key)
                     (set remove.shortcut-id field.key)
                     (basic.hint reset (lang.t :app.settings_ui.shortcuts.reset_hint))
                     (basic.hint remove (lang.t :app.settings_ui.shortcuts.remove_hint))
                     {:kind :shortcut : warn : key : reset : remove})
                   (= field.kind :color)
                   ;; Farbe einer Symbolart mit dem vorhandenen Farbwähler.
                   (form.color {:parent page :rect [widget-x y widget-w h] :value [0.5 0.5 0.5 1]
                                :on-change name :area [(engine.ui-width) (engine.ui-height)] :number-arrows :spin
                                :track-gradients true})
                   (= field.kind :actions)
                   ;; „Vorschlag“ setzt eine Farbe je Art, „Zurücksetzen“ stellt einfarbig her.
                   (let [half (math.floor (/ (- widget-w gap) 2))]
                     {:kind :actions
                      :suggest (basic.button {:parent page :rect [widget-x y half h]
                                              :text (lang.t :app.settings_ui.symbol_colors.suggest)
                                              :size (metrics.get :font-body) :on-click (.. name ".suggestion")})
                      :reset (basic.button {:parent page :rect [(+ widget-x half gap) y (- widget-w half gap) h]
                                            :text (lang.t :app.settings_ui.symbol_colors.reset)
                                            :size (metrics.get :font-body) :on-click (.. name ".reset")})})
                   (= field.kind :switch)
                   (basic.check {:parent page :rect [widget-x (+ y (/ (- h (metrics.get :checkbox-size)) 2))
                                                     (metrics.get :checkbox-size) (metrics.get :checkbox-size)]
                                 :text "" :size (metrics.get :font-body) :on-change name})
                   (= field.kind :choice)
                   (form.choice {:parent page :rect [widget-x y widget-w h] :items (choice-items field)
                                 :on-change name :area [(engine.ui-width) (engine.ui-height)]
                                 :font font :size size
                                 ;; Ohne Eintrag steht die Vorgabe gedämpft da statt eines leeren Felds.
                                 :placeholder (default-text field)})
                   (= field.kind :number)
                   ;; Keine Zeile ⇒ kein Wert ⇒ Platzhalter mit der Vorgabe; ein geleertes Feld nimmt die
                   ;; Zeile heraus (statt auf das Minimum des Feldes zu springen).
                   (form.number {:parent page :rect [widget-x y widget-w h] :value nil :allow-empty true
                                 :placeholder (default-text field)
                                 :min field.min :max field.max :step (or field.step 1)
                                 ;; Zahlenfelder wie Godot: Leiste bei vollem Bereich.
                                 :arrows (if (and field.min field.max (> field.max field.min)) :bar :spin)
                                 :on-change name :font font :size size})
                   (form.text-field {:parent page :rect [widget-x y widget-w h] :text "" :max-length 256
                                     :placeholder (default-text field)
                                     :on-submit name :font font :size size}))
        unit (when (> unit-w 0)
               (basic.label {:parent page :rect [(+ widget-x widget-w gap) y (- unit-w gap) h]
                             :text (or field.unit "") :role :dim :elide true
                             :font 0 :size (metrics.get :font-body)}))]
    (when (and field.description (> (length field.description) 0) (not= field.kind :shortcut))
      (let [words (choice-hint field)]
        (basic.hint label (if words (.. field.description "\n" words) field.description) {:header field.label})))
    (let [record {:field field :group group :label label :widget widget :unit unit
                  ;; Lage für das Neusetzen beim Filtern (place-row); nur x, Breiten und Höhe, y setzt der Filter.
                  :x x :label-w label-w :widget-x widget-x :widget-w widget-w :unit-w unit-w :h h
                  :focus (if (= field.kind :switch) widget.focus
                             (= field.kind :shortcut) widget.key.root
                             (= field.kind :color) widget.field
                             (= field.kind :actions) widget.suggest.root
                             (= field.kind :text) (. widget :field)
                             (= field.kind :choice) widget.root
                             (= field.kind :number) (. widget :field)
                             nil)}]
      (table.insert state.rows record)
      record)))

;; --- Editorseite ---

(local editor-fields
  [{:key "language" :kind :choice :choices []}
   {:key "theme" :kind :choice :choices ["dark" "light"]}
   {:key "tone" :kind :choice :choices ["warm" "neutral"]}
   {:key "corners" :kind :choice :choices ["fine" "round"]}
   {:key "accent" :kind :choice :choices ["default" "amber" "slate" "petrol" "graphite"]}
   {:key "font-size" :kind :number :min 9 :max 14 :step 1 :unit "dp"}
   {:key "symbol-size" :kind :number :min 12 :max 20 :step 1 :unit "dp"}
   {:key "darken" :kind :number :min 0 :max 1 :step 0.05 :unit-key "app.settings_ui.unit.dose"}
   {:key "camera" :kind :number :min 0.1 :max 5 :step 0.1 :unit-key "app.settings_ui.unit.factor"}
   ;; Steht auf der Seite „Kürzel“ (oben), nicht mehr unter „Allgemein“; Rückruf wie die
   ;; übrigen Editorfelder.
   {:key "show-shortcuts" :kind :switch :callback-name "settings-editor-show-shortcuts"}
   ;; Farbe je Symbolart (editor_symbol_colors.KINDS); ohne Wahl einfarbig.
   {:key "symbol-color-model" :kind :color :symbol-kind :model}
   {:key "symbol-color-light" :kind :color :symbol-kind :light}
   {:key "symbol-color-camera" :kind :color :symbol-kind :camera}
   {:key "symbol-color-body" :kind :color :symbol-kind :body}
   {:key "symbol-color-audio" :kind :color :symbol-kind :audio}
   {:key "symbol-color-environment" :kind :color :symbol-kind :environment}
   {:key "symbol-color-scene" :kind :color :symbol-kind :scene}
   {:key "symbol-color-marker" :kind :color :symbol-kind :marker}
   {:key "symbol-color-script" :kind :color :symbol-kind :script}
   {:key "symbol-colors" :kind :actions}])

;; Beschriftung, Beschreibung und Einheit werden beim Zugriff übersetzt (die Sprache kann wechseln).
(each [_ field (ipairs editor-fields)]
  (setmetatable field
                {:__index (fn [self name]
                            (let [id (string.gsub (rawget self :key) "%-" "_")
                                  symbol-kind (rawget self :symbol-kind)]
                              (if (and symbol-kind (= name :label))
                                  (lang.t (.. "app.settings_ui.symbol_kind." (tostring symbol-kind)))
                                  (and symbol-kind (= name :description))
                                  (lang.t (.. "app.settings_ui.symbol_kind." (tostring symbol-kind) "_description"))
                                  ;; Die Spalte der Einheit nennt „einfarbig“, solange keine Farbe gewählt ist.
                                  (and symbol-kind (= name :unit)) (lang.t :app.settings_ui.symbol_colors.mono)
                                  (= name :label) (lang.t (.. "app.settings_ui." id ".label"))
                                  (= name :description) (lang.t (.. "app.settings_ui." id ".description"))
                                  (= name :unit) (let [unit-key (rawget self :unit-key)]
                                                   (if unit-key (lang.t unit-key) "")))))}))

(fn editor-text [editor field]
  (let [value (. editor field.key)]
    (if (= field.key "language") (or value "de")
        (= field.key "theme") (if (= value :light) "light" "dark")
        (= field.key "tone") (if (= value :neutral) "neutral" "warm")
        (= field.key "corners") (if (= value :round) "round" "fine")
        (= field.key "accent") (. {:standard "default" :amber "amber" :slate "slate" :petrol "petrol"
                                   :graphite "graphite"} (or value :standard))
        (= field.kind :number) (ps.number-text (or value 0))
        (= field.kind :switch) (if value "true" "false")
        (tostring (or value "")))))


;; --- Abschnitte, Seiten und Filter ---
;; Wie die Editoreinstellungen von Godot und die Einstellungen von VS Code: Abschnitte mit Köpfen statt einer flachen
;; Liste und ein Suchfeld über beiden Reitern. Die Zeilen werden einmal gebaut; der Filter blendet aus und setzt die
;; sichtbaren Zeilen neu (place-page), ohne etwas neu zu bauen.

(local project-sections
  [{:key "application" :fields ["title" "script" "start-scene" "scenes" "convert"]}
   {:key "window" :fields ["width" "height" "high-density" "window-decoration"]}
   {:key "frame_rate" :fields ["max-fps" "background-fps"]}
   {:key "image" :fields ["diffuse" "edge_filter" "multisampling" "sharpening"]}])

(local editor-sections
  [{:key "general" :fields ["language"]}
   {:key "appearance" :fields ["theme" "tone" "accent" "corners" "font-size" "symbol-size" "darken"]}
   {:key "view3d" :fields ["camera"]}
   {:key "symbol_colors" :fields ["symbol-color-model" "symbol-color-light" "symbol-color-camera" "symbol-color-body"
                                  "symbol-color-audio" "symbol-color-environment" "symbol-color-scene"
                                  "symbol-color-marker" "symbol-color-script" "symbol-colors"]}])

(fn section-title [section]
  ;; Die Seite „Kürzel“ nimmt die Gruppen der Befehlspalette (schon übersetzt).
  (or section.title (lang.t (.. "app.settings_ui.section." section.key))))

(fn field-by-key [fields key]
  (var found nil)
  (each [_ field (ipairs fields) &until found]
    (when (= field.key key) (set found field)))
  found)

(fn header-height [] (+ (metrics.get :field-height) (metrics.get :gap)))

(fn build-page [state page rect fields sections group prefix]
  "Seite eines Reiters: Rollbereich, je Abschnitt ein Kopf (Rolle :section-title) und seine Zeilen. Liefert die Seite mit
  der Folge ihrer Einträge; gesetzt wird sie mit place-page."
  (let [(px py pw ph) (table.unpack rect)
        pad (metrics.get :padding)
        h (metrics.get :field-height)
        shortcut-page (= group :shortcuts)
        ;; Auf der Seite „Kürzel“ nimmt der Name des Befehls, was neben Warnzeichen, Taste und den zwei
        ;; Knöpfen bleibt (über hundert Beschriftungen bestimmen die Spalte nicht).
        label-w (if shortcut-page
                    (math.max 80 (- pw (* 2 pad) (metrics.get :scrollbar-width) KEY-WIDTH (* 3 h) (* 4 (metrics.get :gap))))
                    (label-width fields))
        unit-w (if shortcut-page 0 (unit-width fields))
        view (scroll.create {:parent page :rect [px py pw ph] :bar-width (metrics.get :scrollbar-width)})
        body (ui.build-under [:free {:id (.. "settings.content-" (tostring group))
                                     :rect [px py (math.max 1 pw) (math.max 1 ph)]}]
                             {:parent view.content})
        items []]
    (each [_ section (ipairs sections)]
      (let [title (section-title section)
            ;; Abschnittskopf in der Stufe „Abschnitt“ wie die Komponentenköpfe des Inspektors
            ;; (in Godot sind die Einstellungen ein Inspektor mit denselben Köpfen).
            header (basic.label {:parent body :rect [(+ px pad) py (math.max 1 (- pw (* 2 pad))) h]
                                 :text title :role :section-title :elide true})]
        (table.insert items {:kind :header :label header :section section :title title})
        (each [_ key (ipairs section.fields)]
          (let [field (field-by-key fields key)]
            (when field
              (let [row (make-row state body group (+ px pad) py (math.max 1 (- pw (* 2 pad))) h label-w unit-w field
                                  (or (rawget field :callback-name) (.. prefix field.key)) state.callbacks)]
                (set row.section-title title)
                (table.insert items {:kind :row :row row :section section})))))))
    {:view view :body body :rect rect :items items :group group}))

(fn row-matches? [row query]
  "Ob eine Zeile zum Suchtext passt: Beschriftung, Beschreibung, Schlüssel der Datei oder Abschnitt (Teiltext,
  Groß- und Kleinschreibung gleich)."
  (or (= query "")
      (let [find (fn [text] (and text (not= nil (string.find (string.lower text) query 1 true))))]
        (or (find row.field.label) (find row.field.description) (find row.field.key) (find row.section-title)))))

(fn place-row-plain [row y shown]
  (let [parts (if (= row.field.kind :actions)
                  [row.label row.widget.suggest row.widget.reset row.unit]
                  [row.label row.widget row.unit])]
    (each [_ part (ipairs parts)]
      (when (and part part.root (engine.element? part.root))
        (engine.set-element-hidden part.root (not shown)))))
  (when shown
    (let [h row.h gap (metrics.get :gap)]
      (basic.set-rect row.label row.x y row.label-w h)
      (if (= row.field.kind :switch)
          (let [size (metrics.get :checkbox-size)]
            (basic.set-rect row.widget row.widget-x (+ y (/ (- h size) 2)) size size))
          (= row.field.kind :actions)
          (let [half (math.floor (/ (- row.widget-w gap) 2))]
            (basic.set-rect row.widget.suggest row.widget-x y half h)
            (basic.set-rect row.widget.reset (+ row.widget-x half gap) y (- row.widget-w half gap) h))
          (form.set-rect row.widget row.widget-x y row.widget-w h))
      (when row.unit
        (basic.set-rect row.unit (+ row.widget-x row.widget-w gap) y (- row.unit-w gap) h)))))

(fn place-shortcut-row [row y shown]
  "Zeile der Seite „Kürzel“ setzen; das Warnzeichen nur bei Konflikt."
  (let [w row.widget
        h row.h
        gap (metrics.get :gap)
        key-x (+ row.widget-x h gap)]
    (each [_ part (ipairs [row.label w.key w.reset w.remove])]
      (engine.set-element-hidden part.root (not shown)))
    (set row.shown shown)
    (engine.set-element-hidden w.warn.root (not (and shown row.conflict)))
    (engine.set-element-hidden w.reset.root (not (and shown row.custom)))
    (when shown
      (basic.set-rect row.label row.x y row.label-w h)
      (basic.set-rect w.warn row.widget-x y h h)
      (basic.set-rect w.key key-x y KEY-WIDTH h)
      (basic.set-rect w.reset (+ key-x KEY-WIDTH gap) y h h)
      (basic.set-rect w.remove (+ key-x KEY-WIDTH h (* 2 gap)) y h h))))

(fn place-row [row y shown]
  (if (= row.field.kind :shortcut) (place-shortcut-row row y shown) (place-row-plain row y shown)))

(fn place-page [page query]
  "Setzt die sichtbaren Köpfe und Zeilen der Seite untereinander; ein Kopf erscheint nur mit wenigstens einer
  passenden Zeile. Liefert die Zahl der passenden Zeilen."
  (let [(px py pw _) (table.unpack page.rect)
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        h (metrics.get :field-height)
        line (+ h gap)
        wanted {}]
    (var count 0)
    (each [_ item (ipairs page.items)]
      (when (and (= item.kind :row) (row-matches? item.row query))
        (tset wanted item.section true)
        (set count (+ count 1))))
    (var y (+ py pad))
    (var first true)
    (each [_ item (ipairs page.items)]
      (if (= item.kind :header)
          (let [shown (= (. wanted item.section) true)]
            (engine.set-element-hidden item.label.root (not shown))
            (when shown
              ;; Abstand vor jedem weiteren Abschnitt: eine halbe Zeile, damit die Gruppen sichtbar getrennt sind.
              (when (not first) (set y (+ y (* 2 gap))))
              (set first false)
              (basic.set-rect item.label (+ px pad) y (math.max 1 (- pw (* 2 pad))) h)
              (set y (+ y (header-height)))))
          (let [shown (row-matches? item.row query)]
            (place-row item.row y shown)
            (when shown (set y (+ y line))))))
    (let [content-h (math.max 1 (+ (- y py) pad))]
      (engine.set-element-rect page.body px py (math.max 1 pw) content-h)
      (engine.set-element-min-size page.body (math.max 1 pw) content-h)
      (scroll.set-offset page.view 0 nil)
      (scroll.place page.view))
    (when page.empty
      (engine.set-element-hidden page.empty (> count 0))
      (when (= count 0)
        (engine.set-element-text page.empty (lang.t :app.settings_ui.no_match {:query (or page.query-text "")}))))
    count))

(fn place-footer [state]
  "Die Fußzeile gehört zum Reiter Projekt (Knopf „Quelltext“ und Zustand der project.game); im Reiter Editor
  steht dort nur, dass Änderungen sofort wirken."
  (let [project? (= (or state.tab 1) 1)
        has-project (and state.project state.project.doc true)]
    (when (not= state.footer-tab state.tab)
      (set state.footer-tab state.tab)
      (when (and state.source state.source.root (engine.element? state.source.root))
        (engine.set-element-hidden state.source.root (not (and project? has-project))))
      (when (and state.status state.status.root (engine.element? state.status.root))
        (engine.set-element-hidden state.status.root (not (and project? has-project))))
      (when (and state.editor-note state.editor-note.root (engine.element? state.editor-note.root))
        (engine.set-element-hidden state.editor-note.root (not= state.tab 2)))
      ;; Auf der Seite „Kürzel“ stehen „Alle zurücksetzen“ und der Stand (Aufnahme, Konflikte).
      (each [_ part (ipairs [state.shortcut-reset-all state.shortcut-status])]
        (when (and part part.root (engine.element? part.root))
          (engine.set-element-hidden part.root (not= state.tab 3)))))))

(fn apply-filter [state text]
  "Filtert alle Reiter; die Reiter nennen die Zahl der Treffer. Hat der gewählte Reiter keinen, ein anderer aber
  welche, wechselt die Wahl dorthin (wie die Suche der Einstellungen in VS Code, die nur Treffer zeigt)."
  (let [query (string.lower (or text ""))
        counts []]
    (set state.query query)
    (each [index page (ipairs (or state.pages []))]
      (when page
        (set page.query-text text)
        (tset counts index (place-page page query))))
    (when state.tabs
      (each [index key (ipairs [:app.settings_ui.tab_project :app.settings_ui.tab_editor :app.settings_ui.tab_shortcuts])]
        (let [label (. state.tabs.labels index)
              count (. counts index)]
          (when (and label (engine.element? label))
            (engine.set-element-text label (if (and (not= query "") count)
                                               (lang.t :app.settings_ui.tab_count {:name (lang.t key) :count count})
                                               (lang.t key))))))
      ;; Drei Reiter; der erste andere mit Treffern wird gewählt.
      (let [current (or state.tab 1)]
        (when (and (not= query "") (= (or (. counts current) 0) 0))
          (var other nil)
          (for [index 1 3 &until other]
            (when (and (not= index current) (> (or (. counts index) 0) 0)) (set other index)))
          (when other
            (layout.tab-select state.tabs other nil)
            (set state.tab other)
            (place-footer state)))))
    counts))

;; --- Seite „Kürzel“ ---
;; Liste aus dem Register in der Folge der Befehlspalette; Belegen per Tastendruck (Klick auf die Taste, dann die neue
;; Kombination), Zurücksetzen, Entfernen, Konflikte mit Warnzeichen. Was gilt, steht in actions.fnl (editor_keys);
;; gespeichert wird nur die Abweichung (editor_settings_shortcuts).

(fn save-shortcut-text []
  "Kürzel von „Speichern“ für die Fußzeile des Projekts (folgt einer neuen Belegung)."
  (or ((. (require :editor_keys) :display-text) "file.save") (lang.t :app.settings_ui.shortcuts.none)))

(fn shortcut-rows [state]
  (icollect [_ row (ipairs state.rows)] (when (= row.field.kind :shortcut) row)))

(fn show-shortcut-row [row]
  "Taste, Zustände der Knöpfe, Warnzeichen und Hinweise einer Zeile nach dem Stand der Belegung."
  (let [id row.field.key
        w row.widget
        fixed (shortcuts.fixed? id)
        active (shortcuts.recording)
        recording (and active (= active.id id))
        text (shortcuts.shown-text id)
        list (shortcuts.conflicts id)
        conflict-text (if (> (length list) 0)
                          (lang.t :app.settings_ui.shortcuts.conflict {:list (shortcuts.conflict-text list)})
                          nil)]
    ;; Die Suche findet eine Zeile auch über ihre Taste („Strg+S“).
    (set row.field.description (or text ""))
    (set row.conflict (not= conflict-text nil))
    (basic.set-text w.key (if recording (lang.t :app.settings_ui.shortcuts.press)
                              (or text (lang.t :app.settings_ui.shortcuts.none))))
    (basic.set-selected w.key recording)
    (basic.set-enabled w.key (not fixed))
    ;; ↻ nur an Zeilen, die von der Vorgabe abweichen (wie ↺ je Feld im Inspektor und Godots
    ;; Kürzelliste); sonst verborgen statt gesperrt.
    (set row.custom (shortcuts.custom? id))
    (engine.set-element-hidden w.reset.root (not (and row.shown row.custom)))
    (basic.set-enabled w.remove (and (not fixed) (not= text nil)))
    (let [base (lang.t (if fixed :app.settings_ui.shortcuts.fixed_hint :app.settings_ui.shortcuts.key_hint))]
      (basic.hint w.key (if conflict-text (.. base "\n" conflict-text) base) {:header row.field.label}))
    (when conflict-text (basic.hint w.warn conflict-text {:header row.field.label}))
    (engine.set-element-hidden w.warn.root (not (and row.shown row.conflict)))
    row))

(fn shortcut-status [state]
  "Fußzeile der Seite: während der Aufnahme, wofür (und ein Hinweis zu einer nicht belegbaren Taste), sonst die
  Zahl der Befehle mit Konflikt."
  (when (and state.shortcut-status (engine.element? state.shortcut-status.root))
    (let [active (shortcuts.recording)
          count (accumulate [n 0 _ row (ipairs (shortcut-rows state))] (if row.conflict (+ n 1) n))]
      (basic.set-text state.shortcut-status
                      (if (and active state.shortcut-note) state.shortcut-note
                          active (lang.t :app.settings_ui.shortcuts.recording {:label (shortcuts.label-of active.id)})
                          (> count 0) (lang.t :app.settings_ui.shortcuts.conflicts {:count count})
                          (lang.t :app.settings_ui.shortcuts.no_conflicts))))))

(fn show-shortcuts [state]
  (each [_ row (ipairs (shortcut-rows state))] (show-shortcut-row row))
  (shortcut-status state))

(fn shortcuts-changed [state f text]
  "Nach jeder Änderung: Abweichungen in die Einstellungsdatei, Tasten, Menüs und Hinweise des Editors nachführen
  (Rückruf „settings-apply“ mit :shortcuts), Liste und Fußzeile neu beschriften, Meldung."
  (shortcuts.capture f)
  (when state.frame.settings-name
    ((. (require :editor_settings) :save) f state.frame.settings-name))
  (let [callback (and state.frame.apply-name (. state.frame.callbacks state.frame.apply-name))]
    (when callback (callback :shortcuts f.settings.shortcuts)))
  ;; Die Fußzeile des Projekts nennt das Kürzel von „Speichern“: beim nächsten Schritt neu schreiben.
  (set state.shown-dirty nil)
  (show-shortcuts state)
  (when text (message state text)))

(fn finish-recording [state f form]
  "Beendet die Aufnahme; mit form wird belegt. Kürzel und Fokus des Fensters kommen zurück."
  (let [active (shortcuts.recording)
        id (and active active.id)]
    (shortcuts.stop-recording)
    (set state.shortcut-note nil)
    (when (and state.window state.window.routes state.window.root)
      (let [keys (require :editor_keys)
            action (keys.action-of "file.save")]
        (tset state.window.routes.shortcuts state.window.root [[action (.. "shortcut-" (tostring action))]])))
    (let [row (accumulate [found nil _ row (ipairs (shortcut-rows state)) &until found]
                (when (= row.field.key id) row))]
      ;; Nur, wenn der Fokus noch frei ist (ein Klick woanders hin behält sein Ziel).
      (when (and row (engine.element? row.widget.key.root) (not (engine.focused-element)))
        (engine.focus-element row.widget.key.root)))
    (if (and id form)
        (let [list (shortcuts.assign id form)
              shown (or (shortcuts.shown-text id) "")]
          (shortcuts-changed state f
                             (if (> (length list) 0)
                                 (lang.t :app.settings_ui.shortcuts.assigned_conflict
                                         {:label (shortcuts.label-of id) :key shown :list (shortcuts.conflict-text list)})
                                 (lang.t :app.settings_ui.shortcuts.assigned {:label (shortcuts.label-of id) :key shown}))))
        (show-shortcuts state))))

(fn over-key? [state id]
  "Ob der Zeiger über der Taste der Zeile id steht (das überfahrene Element oder einer seiner Vorfahren)."
  (let [row (accumulate [found nil _ row (ipairs (shortcut-rows state)) &until found]
              (when (= row.field.key id) row))
        target (and row row.widget.key.root)]
    (var element (engine.hovered-element))
    (var found false)
    (for [_ 1 16 &until (or found (not element))]
      (if (= element target) (set found true) (set element (engine.element-parent element))))
    found))

(fn step-recording [state f]
  "Je Schritt: Läuft eine Aufnahme, gehört die Tastatur ihr (auch Escape). true, solange sie lief."
  (when (shortcuts.recording)
    (let [active (shortcuts.recording)
          step (engine.raw.engine_step_number)
          ;; Ein Mausdruck woanders hin bricht ab, wie ein Klick neben einen Dialog; ein Klick auf die Taste selbst
          ;; bricht über ihren Rückruf ab (beim Loslassen).
          result (if (and (not= active.step step)
                          (or (engine.mouse-pressed? :left) (engine.mouse-pressed? :right)
                              (engine.mouse-pressed? :middle))
                          (not (over-key? state active.id)))
                     :cancel
                     (shortcuts.take-key))]
      (if (= result :cancel) (finish-recording state f nil)
          (= result :reserved) (do (set state.shortcut-note (lang.t :app.settings_ui.shortcuts.reserved))
                                   (shortcut-status state))
          (= (type result) :table) (finish-recording state f result))
      true)))

(fn build-shortcut-page [state page rect]
  "Seite „Kürzel“: oben der Haken „Kürzel in Menüs zeigen“ (ein Ort je Thema), dann je Gruppe der
  Befehlspalette ein Abschnitt, je Befehl eine Zeile."
  (let [fields [(field-by-key editor-fields "show-shortcuts")]
        sections [{:key "shortcut_display" :fields ["show-shortcuts"]}]]
    (each [index section (ipairs (shortcuts.sections))]
      (table.insert sections {:key (.. "shortcuts-" index) :title section.title :fields section.ids})
      (each [_ id (ipairs section.ids)]
        (table.insert fields {:key id :kind :shortcut :label (shortcuts.label-of id) :description ""})))
    (let [built (build-page state page rect fields sections :shortcuts "settings-shortcut-")]
      built)))

;; --- Aufbau ---

(fn release-project [state]
  "Ein von diesem Fenster versteckt geöffnetes, sauberes Dokument wieder schließen, damit kein Reiter bleibt. Mit
  ungespeicherten Änderungen bleibt es versteckt offen (der Knopf „Quelltext“ zeigt es); nichts geht verloren.
  Ebenso bleibt es offen, wenn eine Aktion der Sitzung es noch nennt (Rückgängig und Wiederholen wirken nach dem
  Schließen weiter; ein abgehängtes Dokument nähme die wiederholte Änderung ohne Rückfrage mit) und wenn der Nutzer
  es inzwischen als Reiter geöffnet hat (dann arbeitet er daran, nicht das Fenster)."
  (let [entry state.project
        doc (and entry entry.doc)
        f (and state.frame ((. state.frame :frame)))]
    (when (and doc f f.session entry.hidden (not (documents.dirty? doc))
               (not (session-lib.has-actions? f.session doc)))
      (session-lib.close f.session entry :discard)
      (set state.project nil))))

(fn close [state]
  ;; Eine laufende Aufnahme endet mit dem Fenster (ohne Belegung).
  (when (shortcuts.recording) (shortcuts.stop-recording))
  ;; Ein beim Schließen noch offener Zug schließt seine Gruppe und speichert (wie beim Loslassen).
  (let [f (and state.frame state.frame.frame (state.frame.frame))]
    (when (and f state.held-group)
      (session-lib.end-group f.session state.held-group.entry))
    (when (and f state.held-save state.frame.settings-name)
      ((. (require :editor_settings) :save) f state.frame.settings-name))
    (set state.held-group nil)
    (set state.held-save nil))
  (when (and state.window state.window.root (engine.element? state.window.root))
    ;; Stand der Fokus im Fenster, kehrt er dorthin zurück, wo er vor dem Öffnen war (wie bei Dialogen in Godot
    ;; und VS Code). Sonst bliebe das verborgene Fenster der aktive Fokusbereich, und nach Escape wirkte kein Kürzel
    ;; der Hauptwurzel mehr (Strg+, Strg+O …), bis ein Klick den Fokus woanders hin setzte.
    (let [scope (engine.ui-focus-scope)
          inside (or (= scope state.window.root)
                     (= 16 (bit.band (engine.element-state state.window.root) 16)))]
      (when inside
        (if (and state.return-focus (engine.element? state.return-focus))
            (engine.focus-element state.return-focus)
            (engine.focus-element nil))))
    (window.close state.window state.callbacks)
    ;; Das Fenster wird nur verborgen; ein wartender oder offener Hinweis eines Knopfs darin (Zeiger blieb über
    ;; der Taste, Schließen mit Escape) ginge sonst danach über dem Editor auf.
    (each [_ row (ipairs (or state.rows []))]
      (basic.hide-hint row.label)
      (when (= row.field.kind :shortcut)
        (each [_ part (ipairs [row.widget.key row.widget.reset row.widget.remove row.widget.warn])]
          (basic.hide-hint part)))))
  (set state.window nil)
  (set state.open false)
  state)

(fn dismiss [state]
  (release-project state)
  (close state))

(fn held? [widget]
  "Ob ein Zahlenfeld gerade gezogen oder ein Pfeil gehalten wird (Zahlenfelder wie Godot)."
  (and widget (or (= widget.value-drag true) (not= widget.hold-target nil)) true))

(fn finish-held [state f]
  "Nach dem Loslassen schließt die Gruppe des Projekts (ein Rückgängig) bzw. speichert die
  Editoreinstellungen einmal."
  (let [group state.held-group]
    (when (and group (not (held? group.widget)))
      (set state.held-group nil)
      (session-lib.end-group f.session group.entry)))
  (let [pending state.held-save]
    (when (and pending (not (held? pending.widget)))
      (set state.held-save nil)
      (when (and state.frame state.frame.settings-name)
        ((. (require :editor_settings) :save) f state.frame.settings-name)))))

(fn install-callbacks [callbacks frame settings-name apply-name message-name]
  (let [state (store)]
    (set state.frame {:callbacks callbacks :settings-name settings-name
                      :apply-name apply-name :message-name message-name :frame frame})
    ;; Zug und Halten an einem Zahlenfeld (value-drag, hold-target) sind im Projekt eine
    ;; Gruppe (ein Rückgängig), im Editor eine Speicherung beim Loslassen (step, finish-held).
    (fn project-change [key value widget]
      (let [f (frame) entry state.project]
        (when (and entry widget (held? widget) (not state.held-group))
          (set state.held-group {: widget : entry})
          (session-lib.begin-group f.session entry (lang.t :w.editor.drag_value)))
        (when entry
          (let [text (session-lib.text entry)
                command (ps.replacement text key value)]
            (when command
              (let [(units reason) (session-lib.run f.session entry command)]
                (if units
                    (let [readings (ps.values-of (session-lib.text entry))]
                      (set f.project-settings readings)
                      (when (. readings "start-scene") (set f.start-scene (. readings "start-scene")))
                      (message state (lang.t :app.settings_ui.project_changed {:key key :shortcut (save-shortcut-text)})))
                    (message state (lang.t :app.settings_ui.project_reason {:reason (tostring reason)})))))))))
    (fn editor-change [key value widget]
      (let [f (frame) editor f.settings.editor]
        (tset editor key value)
        (if (and widget (held? widget))
            (set state.held-save {: widget})
            (when state.frame.settings-name
              (let [settings (require :editor_settings)]
                (settings.save f state.frame.settings-name))))
        (let [callback (and state.frame.apply-name (. callbacks state.frame.apply-name))]
          (when callback (callback key value)))
        ;; Farbmuster ohne Wahl zeigen die Ruhe-Tinte des Themas; nach Thema, Grauton, Akzent nachziehen.
        (each [_ row (ipairs state.rows)]
          (when (= row.field.kind :color) (show-symbol-color row f false)))
        (message state (lang.t :app.settings_ui.editor_changed {:key key}))))
    (each [_ field (ipairs ps.fields)]
      (tset callbacks (.. "settings-project-" field.key)
            (fn [widget value]
              (project-change field.key
                              (if (= field.kind :switch)
                                  (ps.write-value field (= (and widget.state widget.state.selected) true))
                                  (ps.write-value field value))
                              widget))))
    ;; Farben der Artsymbole liegen in settings.symbol-colors (symbol-color.<art> = #rrggbb).
    (fn symbol-colors-change [colors-table message-key live]
      ;; Im Farbwähler kommt jeder Ziehschritt hierher. Dann nur umfärben (Rollen, ohne Neubau);
      ;; Datei, Meldung und Rückruf erst, wenn die Maus losgelassen ist (step, finish-symbol-colors).
      (let [f (frame)
            colors (require :editor_symbol_colors)]
        (set f.settings.symbol-colors colors-table)
        (each [_ row (ipairs state.rows)]
          (when (= row.field.kind :color) (show-symbol-color row f live)))
        (if live
            (do (colors.refresh f)
                (set state.symbol-save-pending message-key))
            (do (set state.symbol-save-pending message-key)
                (state.finish-symbol-colors)))
        colors))
    (set state.finish-symbol-colors
         (fn []
           (let [f (frame)
                 message-key state.symbol-save-pending]
             (set state.symbol-save-pending nil)
             (when state.frame.settings-name
               ((. (require :editor_settings) :save) f state.frame.settings-name))
             (let [callback (and state.frame.apply-name (. callbacks state.frame.apply-name))]
               (when callback (callback :symbol-colors f.settings.symbol-colors)))
             (when message-key (message state (lang.t message-key))))))
    (tset callbacks "settings-editor-symbol-colors.suggestion"
          (fn [_button _action]
            (symbol-colors-change ((. (require :editor_symbol_colors) :suggestion)) :app.settings_ui.symbol_colors.suggested)))
    (tset callbacks "settings-editor-symbol-colors.reset"
          (fn [_button _action] (symbol-colors-change {} :app.settings_ui.symbol_colors.cleared)))
    (each [_ field (ipairs editor-fields)]
      (when (= field.kind :color)
        (tset callbacks (.. "settings-editor-" field.key)
              (fn [widget value]
                (let [f (frame)
                      colors (require :editor_symbol_colors)
                      current (or f.settings.symbol-colors {})
                      copy (collect [k v (pairs current)] (values k v))]
                  ;; Stand vor dem Öffnen des Wählers merken. Abbrechen, Escape und Klick daneben
                  ;; melden die Farbe vom Öffnen zurück (`drag-cancelled`): Dann gilt wieder genau dieser Stand (auch
                  ;; „einfarbig“), nichts wird als Wahl gespeichert.
                  (when (and (not state.colors-before-picker) widget.popup widget.popup.open)
                    (set state.colors-before-picker (collect [k v (pairs current)] (values k v))))
                  (if widget.drag-cancelled
                      (do (set widget.drag-cancelled nil)
                          (let [before (or state.colors-before-picker current)]
                            (set state.colors-before-picker nil)
                            (set f.settings.symbol-colors before)
                            (colors.refresh f)
                            (each [_ row (ipairs state.rows)]
                              (when (= row.field.kind :color) (show-symbol-color row f false)))
                            (set state.symbol-save-pending :app.settings_ui.symbol_colors.cancelled)))
                      (do
                        (tset copy (tostring field.symbol-kind)
                              (colors.linear->text (. value 1) (. value 2) (. value 3)))
                        (symbol-colors-change copy :app.settings_ui.symbol_colors.changed true))))))))
    (each [_ field (ipairs (icollect [_ field (ipairs editor-fields)]
                             (when (and (not= field.kind :color) (not= field.kind :actions)) field)))]
      (tset callbacks (.. "settings-editor-" field.key)
            (fn [widget value]
              (if (= field.key "language")
                  (editor-change :language (tostring value))
                  (= field.key "theme")
                  (editor-change :theme (if (= (tostring value) "light") :light :dark))
                  (= field.key "tone")
                  (editor-change :tone (if (= (tostring value) "neutral") :neutral :warm))
                  (= field.key "corners")
                  (editor-change :corners (if (= (tostring value) "round") :round :fine))
                  (= field.key "accent")
                  (editor-change :accent (. {"default" :standard "amber" :amber "slate" :slate
                                             "petrol" :petrol "graphite" :graphite} (tostring value)))
                  (= field.key "show-shortcuts")
                  (editor-change :show-shortcuts (= (and widget.state widget.state.selected) true))
                  (editor-change field.key (or value 0) widget)))))
    ;; Seite „Kürzel“. Der Knopf trägt die Kennung seines Befehls (:shortcut-id).
    (tset callbacks "settings-shortcut-record"
          (fn [button _action]
            (let [id button.shortcut-id
                  active (shortcuts.recording)]
              (when (and id (not (shortcuts.fixed? id)))
                (if (and active (= active.id id))
                    (finish-recording state (frame) nil)
                    (do
                      (when active (shortcuts.stop-recording))
                      (shortcuts.start-recording id)
                      (set state.shortcut-note nil)
                      ;; Während der Aufnahme wirkt kein Kürzel: Das Fenster verliert sein Strg+S, der Fokus verlässt
                      ;; den Knopf (sonst löste Eingabe oder Leertaste ihn erneut aus), Einzeltasten der 3D-Ansicht
                      ;; ruhen (editor_scene_keys.plain-keys).
                      (when (and state.window state.window.routes)
                        (tset state.window.routes.shortcuts state.window.root []))
                      (engine.focus-element nil)
                      (show-shortcuts state)))))))
    (tset callbacks "settings-shortcut-remove"
          (fn [button _action]
            (let [id button.shortcut-id]
              (when id
                (shortcuts.remove id)
                (shortcuts-changed state (frame) (lang.t :app.settings_ui.shortcuts.removed
                                                         {:label (shortcuts.label-of id)}))))))
    (tset callbacks "settings-shortcut-reset"
          (fn [button _action]
            (let [id button.shortcut-id]
              (when id
                (shortcuts.reset id)
                (shortcuts-changed state (frame) (lang.t :app.settings_ui.shortcuts.reset_one
                                                         {:label (shortcuts.label-of id)
                                                          :key (or (shortcuts.shown-text id)
                                                                   (lang.t :app.settings_ui.shortcuts.none))}))))))
    (tset callbacks "settings-shortcut-reset-all"
          (fn [_button _action]
            (when (shortcuts.recording) (finish-recording state (frame) nil))
            (shortcuts.reset-all)
            (shortcuts-changed state (frame) (lang.t :app.settings_ui.shortcuts.reset_all_done))))
    (tset callbacks "settings-tab"
          (fn [_tabs index]
            ;; Ein Reiterwechsel beendet eine Aufnahme (sie wäre auf den anderen Seiten unsichtbar).
            (when (shortcuts.recording) (finish-recording state (frame) nil))
            (set state.tab (or index 1)) (place-footer state)))
    ;; Tippen im Suchfeld filtert alle Reiter.
    (tset callbacks "settings-search"
          (fn [_record value] (apply-filter state (tostring (or value "")))))
    (tset callbacks "settings-close"
          (fn [_entry _action] (dismiss state)))
    (tset callbacks "settings-source"
          (fn [_entry _action]
            ;; Bewusst als Reiter öffnen; das Fenster weicht, die Datei steht dann vorn.
            (let [f (and state.frame ((. state.frame :frame)))]
              (when (and f f.session state.project)
                (session-lib.activate f.session state.project)
                (close state)))))
    callbacks))

(fn project-entry [f]
  "Die Projektdatei versteckt in der Sitzung öffnen (kein Reiterwechsel). Ein schon offenes Dokument bleibt, wie
  es ist; war es als Reiter offen, bleibt es sichtbar."
  (when (and f.session (engine.workspace-file (project.project-file-name)))
    (let [path (project.project-file-name)
          (entry _cause) (session-lib.open f.session path nil nil {:activate false :hidden true})]
      (when (and entry entry.doc) entry))))

(fn project-to-save [f]
  "Das Projekt-Dokument, das Strg+S im Fenster speichert: solange das Fenster auf dem Projekt-Reiter steht (sonst:
  der Reiter ist versteckt, der aktive Reiter ist ein anderer, und die Eingaben landeten nie in der Datei)."
  (let [state (store)]
    (when (and state.open state.project state.project.doc (= state.tab 1) f.session)
      state.project)))

(fn attach-shortcuts [f entry]
  "Das Fenster ist eine eigene Wurzel; Strg+S der Hauptwurzel erreicht sie nicht. Es bekommt das Kürzel
  „Speichern“ selbst, damit die Eingaben im Formular geschrieben werden (der Rückruf ist beim Start angemeldet)."
  (when (and f.routes f.root)
    (let [keys (require :editor_keys)
          action (keys.action-of "file.save")
          name (.. "shortcut-" (tostring action))]
      (tset entry.routes.shortcuts entry.root [[action name]])))
  entry)

(fn build [f callbacks]
  (let [state (store)
        focus-before (engine.focused-element)
        ;; Das Fenster stand links oben über dem Szenenbaum; jetzt mittig. Escape schließt es wie das × (step).
        ;; Höchstens WINDOW-HEIGHT hoch, in einer niedrigen Fläche entsprechend kleiner (die Seiten rollen).
        height (math.max 360 (math.min WINDOW-HEIGHT (- f.height 48)))
        entry (window.open {:area [f.width f.height]
                            :rect [(math.max 0 (math.floor (/ (- f.width WINDOW-WIDTH) 2)))
                                   (math.max 0 (math.floor (/ (- f.height height) 2)))
                                   WINDOW-WIDTH height]
                            :margin frame.DOCK-MARGIN
                            :title (lang.t :app.settings_ui.title) :resizable false
                            :on-close "settings-close"})
        (cx cy cw ch) (engine.element-rect entry.content)
        pad (metrics.get :padding)
        gap (metrics.get :gap)
        field-h (metrics.get :field-height)
        footer-h field-h
        ;; Die Fußzeile hielt nur den Innenabstand 6 zur Unterkante; 8 dp wie im Raster.
        foot-pad 8
        ;; Suchfeld über beiden Reitern, wie Godot (Filter über der Liste) und VS Code (Suche oben).
        search (form.text-field {:parent entry.content :rect [(+ cx pad) (+ cy pad) (math.max 80 (- cw (* 2 pad))) field-h]
                                 :text "" :max-length 80 :placeholder (lang.t :app.settings_ui.search_placeholder)
                                 :placeholder-focused true :keep-focus true
                                 :on-change "settings-search" :font (and f.fonts f.fonts.body)
                                 :size (metrics.get :font-body)})
        tabs-y (+ cy pad field-h gap)
        ;; Die Fußzeile trägt den Knopf „Quelltext“; darunter behält der Reiterbereich seinen Platz.
        ;; Der Registerstreifen hält denselben Rand wie der Inhalt.
        tabs (layout.tabs {:parent entry.content
                           :rect [(+ cx pad) tabs-y (math.max 80 (- cw (* 2 pad)))
                                  (math.max 80 (- (+ cy ch) tabs-y footer-h (* 2 foot-pad)))]
                           :items [{:text (lang.t :app.settings_ui.tab_project)} {:text (lang.t :app.settings_ui.tab_editor)}
                                   {:text (lang.t :app.settings_ui.tab_shortcuts)}]
                           :selected (or state.tab 1)
                           :on-change "settings-tab"})
        _ (layout.tabs-place tabs)
        pages tabs.pages
        (prx pry prw prh) (engine.element-rect (. pages 1))
        (erx ery erw erh) (engine.element-rect (. pages 2))
        (srx sry srw srh) (engine.element-rect (. pages 3))
        shortcut-rect [srx sry srw srh]
        project-rect [prx pry prw prh]
        editor-rect [erx ery erw erh]]
    (set state.window entry)
    (set state.return-focus focus-before)
    (set state.search search)
    (set state.query "")
    (set state.footer-tab nil)
    (set state.shown-dirty nil)
    (set state.focus-inside false)
    (attach-shortcuts f entry)
    (set state.font (and f.fonts f.fonts.body))
    (set state.tabs tabs)
    (set state.tab (or state.tab 1))
    (set state.open true)
    (set state.rows [])
    (set state.project (project-entry f))
    (set state.pages [false false false])
    (if (and state.project state.project.doc)
        (let [page (build-page state (. pages 1) project-rect ps.fields project-sections :project
                               "settings-project-")]
          (set state.project-view page.view)
          (tset state.pages 1 page)
          (sync-project state (session-lib.text state.project)))
        ;; Raster (Gestaltungssystem): Der Hinweis hält den Innenabstand der Felder zum Rand der Seite.
        ;; Das Rechteck wird eingerückt; ein `:padding` am Textelement wirkte hier nicht.
        (ui.build-under [:text {:id "settings.no-project" :text (lang.t :app.settings_ui.no_project)
                                 :rect [(+ prx pad) (+ pry pad) (math.max 1 (- prw (* 2 pad))) (math.max 1 (- prh pad))]
                                 :style :dim :wrap true :pointer {:ignore true}}]
                         {:parent (. pages 1)}))
    (let [page (build-page state (. pages 2) editor-rect editor-fields editor-sections :editor "settings-editor-")]
      (tset state.pages 2 page)
      (each [_ item (ipairs page.items)]
        (when (= item.kind :row)
          (if (= item.row.field.kind :color)
              (show-symbol-color item.row f)
              (show-row item.row (editor-text f.settings.editor item.row.field))))))
    ;; Seite „Kürzel“.
    (tset state.pages 3 (build-shortcut-page state (. pages 3) shortcut-rect))
    (each [_ item (ipairs (. state.pages 3 :items))]
      (when (and (= item.kind :row) (= item.row.field.kind :switch))
        (show-row item.row (editor-text f.settings.editor item.row.field))))
    ;; Leerzustand des Filters je Seite (gedämpft, wie die Suche ohne Treffer im Projektbrowser).
    (each [index page (ipairs state.pages)]
      (when page
        (let [(px py pw ph) (table.unpack page.rect)
              ids {}]
          (ui.build-under [:text {:id (.. "settings.empty-" (tostring index)) :text "" :style :dim :wrap true
                                  :rect [(+ px pad) (+ py pad) (math.max 1 (- pw (* 2 pad))) (math.max 1 (* 2 field-h))]
                                  :hidden true :pointer {:ignore true}}]
                          {:parent (. pages index) :ids ids})
          (set page.empty (. ids (.. "settings.empty-" (tostring index)))))))
    (apply-filter state "")
    (show-shortcuts state)
    (let [foot-y (- (+ cy ch) footer-h foot-pad)
          button-w (math.max 90 (+ (engine.text-width (lang.t :app.settings_ui.source) (metrics.get :font-body) 0)
                                   (* 3 pad)))]
      (set state.source
           (basic.button {:parent entry.content
                          :rect [(+ cx pad) foot-y button-w footer-h]
                          :text (lang.t :app.settings_ui.source) :size (metrics.get :font-body)
                          :on-click "settings-source"}))
      ;; Der Reiter der Projektdatei ist versteckt; hier steht, ob das Formular ungespeicherte Änderungen hat
      ;; und dass Strg+S sie schreibt.
      (set state.status
           (basic.label {:parent entry.content
                         :rect [(+ cx pad button-w gap) foot-y
                                (math.max 40 (- cw button-w (* 3 pad) gap)) footer-h]
                         :text "" :role :dim :elide true
                         :font state.font :size (metrics.get :font-body)}))
      ;; Fußzeile der Seite „Kürzel“: „Alle zurücksetzen“ und der Stand.
      (let [reset-w (math.max 90 (+ (engine.text-width (lang.t :app.settings_ui.shortcuts.reset_all) (metrics.get :font-body) 0)
                                    (* 3 pad)))]
        (set state.shortcut-reset-all
             (basic.button {:parent entry.content :rect [(+ cx pad) foot-y reset-w footer-h]
                            :text (lang.t :app.settings_ui.shortcuts.reset_all) :size (metrics.get :font-body)
                            :on-click "settings-shortcut-reset-all"}))
        (set state.shortcut-status
             (basic.label {:parent entry.content
                           :rect [(+ cx pad reset-w gap) foot-y (math.max 40 (- cw reset-w (* 3 pad) gap)) footer-h]
                           :text "" :role :dim :elide true :font state.font :size (metrics.get :font-body)})))
      (set state.editor-note
           (basic.label {:parent entry.content
                         :rect [(+ cx pad) foot-y (math.max 40 (- cw (* 2 pad))) footer-h]
                         :text (lang.t :app.settings_ui.editor_note) :role :dim :elide true
                         :font state.font :size (metrics.get :font-body)})))
    (layout.tab-select tabs (or state.tab 1) callbacks)
    (place-footer state)
    (shortcut-status state)
    ;; Der Fokus steht im Suchfeld wie in Godot und VS Code; Tippen filtert sofort, Escape schließt.
    (engine.focus-element search.field)
    entry))

(fn open [f callbacks]
  (let [state (store)]
    (if (and state.window state.window.root (engine.element? state.window.root) (not state.window.closed))
        (do (engine.raise-element state.window.root) state.window)
        (do (set state.callbacks callbacks) (build f callbacks)))))

(fn toggle [f callbacks]
  (let [state (store)]
    (if (and state.window state.window.root (engine.element? state.window.root) (not state.window.closed))
        (do (dismiss state) nil)
        (open f callbacks))))

(fn is-open [_f]
  (let [state (store)]
    (and state.window state.window.root (engine.element? state.window.root) (not state.window.closed))))

(local KEY-ESCAPE 41)

(fn editing-field? [state element]
  "Ob element ein Text- oder Zahlenfeld einer Zeile ist: Dort nimmt Escape zuerst die Eingabe zurück (ui_text), das
  Fenster bleibt. Das Suchfeld behält den Fokus (:keep-focus) und wird in escape-closes? eigens behandelt."
  (var found false)
  (each [_ row (ipairs state.rows) &until found]
    (when (and (= element row.focus) (or (= row.field.kind :text) (= row.field.kind :number)))
      (set found true)))
  found)

(fn escape-closes? [state]
  "Escape schließt das Fenster wie in Godot (Editor- und Projekteinstellungen) und wie ein Dialog. Bedingung:
  Der Fokus steht im Fenster (oder stand dort zuletzt und ein Feld hat ihn nach seinem eigenen Escape abgegeben).
  Im Suchfeld leert Escape zuerst einen Suchtext (wie VS Code); in einem bearbeiteten Feld nimmt es zuerst die
  Eingabe zurück. Ein offenes Auswahlfeld ist eine eigene Wurzel: Escape schließt dort nur sein Popup."
  (let [root state.window.root
        focused (engine.focused-element)
        inside (and focused (= 16 (bit.band (engine.element-state root) 16)))]
    (var closes false)
    (for [index 1 (engine.ui-event-count) &until closes]
      (let [(kind target _related _button _x _y _dx _dy _wx _wy key _mods) (engine.ui-event index)]
        (when (and (= kind :key) (= key KEY-ESCAPE) target inside)
          ;; Maßgeblich ist der Suchtext vor diesem Schritt: Das Feld kann sein Escape schon ausgewertet haben.
          (if (and state.search (= target state.search.field) (not= (or state.query-before "") ""))
              ;; Ein Feld, das beim Annehmen des Fokus schon Text hatte (Suche, Klick in die Liste, zurück
              ;; ins Suchfeld), stellt auf Escape selbst diesen Text wieder her, nach dem Leeren hier. Darum leert
              ;; erst der nächste Schritt (`clear-search` in step), nach dem Feld.
              (set state.clear-search (engine.raw.engine_step_number))
              (when (not (editing-field? state target))
                (set closes true))))))
    ;; Ein Feld hat den Fokus nach seinem Escape abgegeben: Das nächste Escape schließt, solange der Fokus
    ;; zuletzt im Fenster stand.
    (when (and (not closes) (not focused) state.focus-inside (engine.key-pressed? :escape))
      (set closes true))
    (set state.focus-inside (if focused inside (and state.focus-inside true)))
    (set state.query-before state.query)
    closes))

(fn step [f]
  "Je Schritt: bei gewachsenem Dokumentstand die Projektwerte nachführen (Rückgängig, fremde Änderung); dazu nennt
  die Fußzeile, ob das Projekt ungespeicherte Änderungen hat und dass Strg+S sie schreibt. Escape schließt."
  (let [state (store)]
    (when (and state.open state.window (engine.element? state.window.root) (not state.window.closed))
      ;; Während einer Aufnahme gehört jede Taste ihr, auch Escape (bricht ab, schließt nicht).
      (if (step-recording state f)
          nil
          (escape-closes? state)
          (dismiss state)
          (do
            (when (and state.clear-search (not= state.clear-search (engine.raw.engine_step_number)))
              (set state.clear-search nil)
              (form.set-text state.search "" nil)
              (apply-filter state "")
              ;; Der Fokus bleibt im Suchfeld (sonst gäbe ui_text ihn im nächsten Schritt ab).
              (engine.focus-element state.search.field))
            (place-footer state)
            (finish-held state f)
            ;; Gespeichert wird erst, wenn die Maus los ist und kein Farbwähler mehr offen ist.
            (let [picker-open (accumulate [open false _ row (ipairs state.rows) &until open]
                                (and (= row.field.kind :color) row.widget.popup row.widget.popup.open true))]
              (when (not picker-open) (set state.colors-before-picker nil))
              (when (and state.symbol-save-pending state.finish-symbol-colors (not picker-open)
                         (not (engine.mouse-down? :left)))
                (state.finish-symbol-colors)))
            (when state.project
              (when (not= (documents.revision state.project.doc) state.seen)
                (set state.seen (documents.revision state.project.doc))
                (sync-project state (session-lib.text state.project)))
              (let [dirty (documents.dirty? state.project.doc)]
                (when (and state.status (not= dirty state.shown-dirty))
                  (set state.shown-dirty dirty)
                  (basic.set-text state.status (lang.t (if dirty :app.settings_ui.project_dirty
                                                               :app.settings_ui.project_saved)
                                                       {:shortcut (save-shortcut-text)}))))))))))

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (let [keys []]
    (each [_ sections (ipairs [project-sections editor-sections])]
      (each [_ section (ipairs sections)]
        (table.insert keys (.. "app.settings_ui.section." section.key))))
    (each [_ field (ipairs editor-fields)]
      (let [id (string.gsub (rawget field :key) "%-" "_")
            symbol-kind (rawget field :symbol-kind)]
        (if symbol-kind
            (do (table.insert keys (.. "app.settings_ui.symbol_kind." (tostring symbol-kind)))
                (table.insert keys (.. "app.settings_ui.symbol_kind." (tostring symbol-kind) "_description")))
            (do (table.insert keys (.. "app.settings_ui." id ".label"))
                (table.insert keys (.. "app.settings_ui." id ".description"))))))
    keys))

{: install-callbacks : open : close : toggle : is-open : step : store : build : sync-project : project-to-save
 : label-keys}
