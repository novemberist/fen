;; Fokusansicht einer Komponente. Zeigt zu einer Spielkomponente die Teile ihres Quelltextes — die
;; `component`-Erklärung, die Methoden auf ihren Typ (auch aus anderen Dateien, je mit Dateiname) und Hilfsfunktionen,
;; die nur sie benutzt (andere als Verweis mit Datei und Zeile). Ein Klick auf eine Zeile öffnet genau diesen Bereich
;; im Skripteditor (ui_widgets_code), gespeichert wird dort über das Dokumentmodell mit Schutz vor fremden
;; Änderungen. Eine neue Methode kommt in die Datei der Erklärung hinter die letzte Methode auf diesen Typ. Die Ansicht
;; ist eine Zusammensetzung aus Beschriftungen und einem Dialog; keine neue Elementart, kein Fortran-Rückruf.
;;
;;   (local focus (require :ui_widgets_code_focus))
;;   (focus.add-root :main root routes)              ; Wächter :code-focus (neben :code der Wurzel)
;;   (local f (focus.create {:parent root :rect [860 60 400 500] :editor editor
;;                           :font fonts.body :size (metrics.get :font-body) :area [1280 720]}))
;;   (focus.show-unit f doc "kiste")                 ; Komponenten der Einheit als Zeilen
;;   (focus.show-component f "Player" true)          ; Teile holen und die Erklärung öffnen
;;   ;; je Schritt einmal am Ende: (ui.step callbacks)
;;
;; Der Zustand der Ansicht liegt in engine.state.ui-widgets-code-focus (F5). Die Quellen liest component_source
;; einmal je Öffnen; je Schritt entstehen keine Tabellen und keine Closures.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local window (require :ui_widgets_window))
(local editor-model (require :ui_widgets_editor_model))
(local code (require :ui_widgets_code))
(local source (require :component_source))
(local forms (require :fennel_forms))
(local focus-model (require :component_focus_model))
(local scrollbar (require :ui_widgets_scrollbar))

(local metrics (require :ui_metrics))

(fn row-height-of [] (metrics.get :row-height))
(fn title-height [] (metrics.get :focus-title))
;; Die Ansicht rollt; die Grenze bleibt als Schutz gegen riesige Quellen, nicht als sichtbare Zeilenzahl.
(local MAX-ROWS 512)

(fn store []
  (when (not engine.state.ui-widgets-code-focus)
    (set engine.state.ui-widgets-code-focus {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-code-focus)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "fokus-" state.counter)))

(fn inside? [element root]
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn base-name [path]
  (or (and path (path:match "([^/]+)$")) (or path "")))

;; --- Zeilen der Ansicht ---

(fn clear-rows [record]
  (each [_ row (ipairs record.rows)]
    (when (and row.label row.label.root (engine.element? row.label.root))
      (engine.remove-element row.label.root)))
  (set record.rows [])
  record)

(fn place-row [record text role indent extra]
  ;; Die Zeilen sitzen im Inhaltsbereich eines Rollbereichs; ihre Koordinaten beginnen dort bei 0, der
  ;; Bildlauf verschiebt sie als Uniform. Erst der Inhalt entscheidet, ob die Leiste erscheint.
  (let [index (length record.rows)
        row-height (row-height-of)
        padding (metrics.get :padding)
        indent-width (* indent (metrics.get :tree-indent))
        (vx vy vw _) (engine.element-rect record.viewport)
        width (math.max 40 (- vw (* 2 padding) indent-width))]
    (when (< index (or record.max-rows MAX-ROWS))
      (let [label (basic.label {:parent record.body
                                :rect [(+ vx padding indent-width) (+ vy (* row-height index)) width row-height]
                                :text text :role role :elide true
                                :font record.font :size record.size})
            entry {:kind extra.kind :part extra.part :name extra.name :indent indent :width width
                   :element (. label :root) :label label}]
        (engine.set-element-pointer (. label :root) {:hit true :cursor :pointer})
        (table.insert record.rows entry)
        entry))))

(fn note-row [record text]
  (place-row record text :dim 0 {:kind :note}))

(fn refresh-analysis [record]
  "Zeichnet Titel, Untertitel und die Zeilen nach dem gespeicherten Stand der Quellen."
  (clear-rows record)
  (let [analysis record.source
        outline record.outline]
    (if analysis
        (do
          (basic.set-text record.title (if outline analysis.name
                                             (t :w.code_focus.focus {:name (tostring analysis.name)})))
          (basic.set-text record.subtitle
                          (t :w.code_focus.subtitle {:where (.. (base-name analysis.file) ":" (tostring (. analysis.declaration :line)))
                                      :methods (tostring (length analysis.methods))
                                      :helpers (tostring (length analysis.helpers))}))
          (place-row record (if outline analysis.name
                                (.. "component " analysis.name " — " (base-name analysis.file) ":"
                                    (tostring (. analysis.declaration :line))))
                     :body 0 {:kind :part :part analysis.declaration})
          (each [_ part (ipairs analysis.methods)]
            (place-row record (if outline (t :w.code_focus.method {:name (or part.name "?")})
                                  (.. "method " (or part.name "?") " — " (base-name part.file) ":"
                                      (tostring part.line)))
                       :body 1 {:kind :part :part part}))
          (each [_ part (ipairs analysis.helpers)]
            (place-row record (if outline (.. "fn " part.name)
                                  (t :w.code_focus.helper_here {:name part.name :where (.. (base-name part.file) ":" (tostring part.line))}))
                       :dim 1 {:kind :part :part part}))
          (each [_ entry (ipairs analysis.references)]
            (note-row record (t :w.code_focus.reference {:name entry.name
                                                         :where (.. (base-name entry.file) ":" (tostring entry.line))})))
          (when (and (= (length analysis.methods) 0) (= (length analysis.helpers) 0))
            (note-row record (t :w.code_focus.no_methods))))
        (if record.unit
            (do
              (basic.set-text record.title (if outline (tostring record.unit)
                                                 (t :w.code_focus.components {:unit (tostring record.unit)})))
              (basic.set-text record.subtitle (t :w.code_focus.hint_source))
              (each [_ name (ipairs record.components)]
                (place-row record name :body 0 {:kind :component :name name}))
              (when (= (length record.components) 0)
                (note-row record (t :w.code_focus.no_components))))
            (do
              (basic.set-text record.title (if outline (t :w.code_focus.outline) (t :w.code_focus.title)))
              (basic.set-text record.subtitle (t :w.code_focus.hint_pick))
              (note-row record (t :w.code_focus.none_chosen)))))
    (basic.set-text record.status (or record.message ""))
    (when (and record.body (engine.element? record.body))
      (let [(_ _ vw _) (engine.element-rect record.viewport)]
        (engine.set-element-min-size record.body vw
                                     (math.max 1 (* (row-height-of) (math.max 1 (length record.rows)))))))
    record))

;; --- Gliederung der aktiven Datei ---
;; Mit :file-outline zeigt die Ansicht immer den Aufbau der aktiven Datei (Komponenten, Methoden, Funktionen, Definitionen)
;; und die Stelle der Marke; eine gewählte Komponente (show-component) wird nur hervorgehoben. Der Aufrufer reicht Pfad
;; und Text (`set-file`) und die Zeile der Marke (`set-cursor-line`) nach; die Zeilen entstehen nur bei geändertem Aufbau.

(local OUTLINE-KINDS {:component true :generic true :method true :fn true :local true :var true :macro true
                      :struct true :mutable-struct true :abstract true})

(fn file-entries [text]
  "Die Zeilen der Gliederung: je benannter Form der obersten Ebene {:text :role :level :start :stop :line :kind :name
  :types}; `(local x (require …))` fehlt (nur Einbindungen)."
  (let [document (forms.read text)
        entries []]
    ;; Zweiter Wert, ob jede Form der obersten Ebene geschlossen ist. Eine offene Klammer
    ;; mitten im Text verschluckt alle folgenden Formen (fennel_forms liest sie bis zum Ende); set-file lässt dann die
    ;; letzte vollständige Gliederung stehen.
    (var complete true)
    (each [_ form (ipairs document.forms)]
      (when (not form.closed) (set complete false)))
    ;; Ein offenes Anführungszeichen macht den Rest des Texts zur Zeichenkette (auch die Klammern dahinter): Endet der
    ;; Text in einer Zeichenkette ohne schließendes ", gilt er ebenfalls als unvollständig.
    (var last nil)
    (each [_ token (ipairs document.tokens)]
      (when (token.value:find "%S") (set last token)))
    ;; Der Lexer markiert den Rest einer offenen Zeichenkette am Textende als :error (fennel_lexer).
    (when (and last (or (= last.role :error)
                        (and (= last.role :string)
                             (or (= last.value "\"") (not (last.value:find "[^\\]\"%s*$"))))))
      (set complete false))
    (each [_ form (ipairs document.forms)]
      (let [kind form.kind
            name form.name]
        (when (and kind name (. OUTLINE-KINDS kind))
          (let [body (text:sub (+ form.start 1) (math.min form.stop (+ form.start 160)))]
            (when (not (and (or (= kind :local) (= kind :var)) (body:find "(require " 1 true)))
              (let [entry {:kind kind :name name :start form.start :stop form.stop :line form.line :types form.types}]
                (if (= kind :component) (do (set entry.text name) (set entry.role :body) (set entry.level 0))
                    (= kind :method) (do (set entry.text (if (and form.types (> (length form.types) 0))
                                                                (t :w.code_focus.method_types {:name name :types (table.concat form.types ", ")})
                                                                (t :w.code_focus.method {:name name})))
                                         (set entry.role :body) (set entry.level 1))
                    (= kind :generic) (do (set entry.text (.. "generic " name)) (set entry.role :body) (set entry.level 0))
                    (do (set entry.text (.. kind " " name)) (set entry.role :dim) (set entry.level 0)))
                (table.insert entries entry)))))))
    (values entries complete)))

(fn entries-signature [entries]
  (let [parts []]
    (each [_ entry (ipairs entries)]
      (table.insert parts (.. entry.text "\1" entry.role "\1" entry.level "\1" entry.start)))
    (table.concat parts "\2")))

(fn highlight-range [record]
  "Zeile (ab 1) der gewählten Komponente in der Gliederung, sonst nil."
  (var found nil)
  (let [name record.component]
    (when name
      (each [index entry (ipairs (or record.file-entries []))]
        (when (and (not found) (= entry.kind :component) (= entry.name name)) (set found index)))))
  (values found found))

(fn place-marks [record]
  "Setzt Band der gewählten Komponente und Marke der Cursorzeile auf ihre Zeilen."
  (when (and record.band (engine.element? record.band))
    (let [row-height (row-height-of)
          (vx vy vw _) (table.unpack (or record.viewport-rect
                                           (let [(a b c d) (engine.element-rect record.viewport)] [a b c d])))
          (first last) (highlight-range record)]
      (if (and first last (<= last (length record.rows)))
          (do (engine.set-element-rect record.band vx (+ vy (* row-height (- first 1))) vw (* row-height (+ 1 (- last first))))
              (engine.set-element-hidden record.band false))
          (engine.set-element-hidden record.band true))
      (let [index record.cursor-index]
        (if (and index (<= index (length record.rows)))
            (do (engine.set-element-rect record.mark vx (+ vy (* row-height (- index 1))) 3 row-height)
                (engine.set-element-hidden record.mark false))
            (engine.set-element-hidden record.mark true)))))
  record)

(fn refresh-file [record]
  (clear-rows record)
  (let [entries (or record.file-entries [])]
    ;; Der Titel nennt die Zahl der Definitionen (ein fetter Dateiname wiederholte nur den Reiter), der Hinweis
    ;; darunter den Dateinamen (falls eine Datei gewählt ist).
    (basic.set-text record.title
                    (if record.file-path
                        (t (if (= (length entries) 1) :w.code_focus.definitions_one :w.code_focus.definitions)
                           {:n (tostring (length entries))})
                        (t :w.code_focus.outline)))
    (basic.set-text record.subtitle (if (and record.file-path record.file-stale)
                                        (t :w.code_focus.stale {:file (base-name record.file-path)})
                                        record.file-path
                                        (base-name record.file-path)
                                        (t :w.code_focus.no_file)))
    (each [_ entry (ipairs entries)]
      ;; Die stehen gelassene Gliederung eines unvollständigen Texts ist ganz gedämpft.
      (place-row record entry.text (if record.file-stale :dim entry.role) entry.level
                 {:kind :part :name entry.name
                  :part {:kind entry.kind :file record.file-path :start entry.start :stop entry.stop :line entry.line
                         :name entry.name}}))
    (when (= (length entries) 0)
      (note-row record (if record.file-path (t :w.code_focus.no_definitions) (t :w.code_focus.no_file))))
    (basic.set-text record.status (or record.message ""))
    (when (and record.body (engine.element? record.body))
      (let [(_ _ vw _) (engine.element-rect record.viewport)]
        (engine.set-element-min-size record.body vw
                                     (math.max 1 (* (row-height-of) (math.max 1 (length record.rows)))))))
    (place-marks record)
    record))

(fn refresh [record]
  (if record.file-mode (refresh-file record) (refresh-analysis record)))

(fn set-file [record path text]
  "Gliederung der Datei `path` mit ihrem Text; baut die Zeilen nur, wenn sich ihr Aufbau geändert hat (true dann).
  Ist eine Form der obersten Ebene offen (beim Tippen einer Klammer), bleibt die letzte
  vollständige Gliederung derselben Datei gedämpft stehen, bis der Text wieder vollständig ist (wie Godots Methodenliste
  und die Gliederung in VS Code); ohne eine solche (Datei unvollständig geöffnet) gilt, was sich lesen lässt. Die
  Stellen der stehen gelassenen Zeilen sind die des letzten lesbaren Stands."
  (let [(fresh complete) (file-entries (or text ""))
        stale (and (not complete) (= record.file-path path) (not= nil record.file-good))
        entries (if stale record.file-good fresh)
        signature (.. (entries-signature entries) (if stale "\3" ""))
        changed (or (not= record.file-path path) (not= record.file-signature signature))]
    (if stale nil
        complete (set record.file-good fresh)
        (set record.file-good nil))
    (set record.file-stale (and stale true))
    (set record.file-path path)
    (set record.file-entries entries)
    (when changed
      (set record.file-signature signature)
      (set record.cursor-line nil)
      (set record.cursor-index nil)
      (refresh record))
    changed))

(fn set-cursor-line [record line]
  "Merkt die Zeile der Marke und rückt die Markierung auf die Definition, in der oder hinter der sie steht."
  (when (not= record.cursor-line line)
    (set record.cursor-line line)
    (var index nil)
    (each [position entry (ipairs (or record.file-entries []))]
      (when (<= entry.line line) (set index position)))
    (set record.cursor-index index)
    (place-marks record))
  record)

(fn set-component [record name]
  "Hebt die Zeile der Komponente `name` hervor; nil nimmt die Hervorhebung weg."
  (when (not= record.component name)
    (set record.component name)
    (place-marks record))
  record)

;; --- Öffnen im Skripteditor ---

(fn editor-of [record]
  "Der verbundene Skripteditor; mit :editor-name fragt die Ansicht den Aufrufer (etwa der Editor des aktiven
  Dokuments), sonst gilt der beim Bau genannte :editor."
  (let [name record.editor-name
        handler (and name record.callbacks (. record.callbacks name))]
    (if handler (handler) record.editor)))

(fn open-part [record part]
  "Öffnet die Datei des Teils im Editor und wählt genau seinen Bereich. Mit :open übernimmt das der Aufrufer (etwa die
  Sitzung des Editors); sonst öffnet die Ansicht die Datei selbst im verbundenen Editor."
  (let [name record.open
        handler (and name record.callbacks (. record.callbacks name))]
    (if handler
        (let [ok (handler record part)]
          (set record.message (if ok
                                  (t :w.code_focus.opened {:where (.. (base-name part.file) ":" (tostring part.line))})
                                  (t :w.code_focus.not_opened {:path (tostring part.file)})))
          (refresh record)
          (and ok true))
        (let [editor (editor-of record)]
          (if (not editor)
              (do (set record.message (t :w.code_focus.no_editor)) (refresh record) false)
              (let [doc (code.open editor part.file nil)]
                (if (not doc)
                    (do (set record.message (t :w.code_focus.unreadable {:path part.file})) (refresh record) false)
                    (do
                      (code.select editor part.start part.stop)
                      (engine.focus-element (. (code.view-of editor) :grid))
                      (set record.message (t :w.code_focus.opened {:where (.. (base-name part.file) ":" (tostring part.line))}))
                      (refresh record)
                      true))))))))

(fn show-component [record name open?]
  "Holt die Quellen der Komponente, zeigt ihre Teile und öffnet auf Wunsch die Erklärung."
  (let [(analysis reason) (source.of name record.source-file)]
    (set record.component name)
    (set record.source analysis)
    (if analysis
        (do
          (set record.components [])
          (set record.message (t :w.code_focus.methods_count {:name (tostring analysis.name) :n (tostring (length analysis.methods))}))
          (refresh record)
          (when open? (open-part record analysis.declaration))
          analysis)
        (do
          (set record.message (or reason (t :w.code_focus.no_sources)))
          (refresh record)
          nil))))

(fn open-component [record name]
  (show-component record name true))

(fn show-unit [record doc unit explicit]
  "Zeigt die Komponenten einer Einheit (etwa nach der Auswahl im Szenenbaum)."
  (set record.unit unit)
  (set record.source nil)
  (set record.component nil)
  (set record.components (if doc (editor-model.component-names doc.data unit explicit) []))
  (set record.message "")
  (refresh record)
  record)

;; --- Neue Methode hinter die letzte Methode ---

(fn add-method [record generic body]
  "Hängt eine Methode in der Datei der Erklärung hinter die letzte Methode auf diesen Typ (ein Schritt der
  Geschichte); der Rest der Datei bleibt Byte für Byte stehen."
  (let [analysis record.source
        editor (editor-of record)]
    (if (or (not analysis) (not editor))
        (do (set record.message (t :w.code_focus.no_component_or_editor)) (refresh record) false)
        (not (and (= (type generic) :string) (not= nil (generic:find "^[a-z][a-z0-9%-]*$"))))
        false
        (let [doc (code.open editor analysis.file nil)]
          (if (not doc)
              (do (set record.message (t :w.code_focus.unreadable {:path analysis.file})) (refresh record) false)
              (let [text (code.text editor)
                    document (forms.read text)
                    offset (focus-model.insertion-offset document analysis.name)]
                (if (not offset)
                    (do (set record.message (t :w.code_focus.no_place)) (refresh record) false)
                    (let [inserted (.. "\n\n" (focus-model.method-text generic analysis.name body))]
                      (if (code.replace-range editor offset offset inserted record.callbacks)
                          (do
                            (show-component record analysis.name false)
                            (set record.message (t :w.code_focus.created {:name generic}))
                            (refresh record)
                            (code.set-caret editor (+ offset (length inserted)) false)
                            true)
                          (do (set record.message (t :w.code_focus.not_created)) (refresh record) false))))))))))

(fn method-dialog [record]
  "Dialog für eine neue Methode: Name der generischen Funktion, Rumpf bleibt der Platzhalter."
  (if (and record.method-dialog (engine.element? record.method-dialog.root)
           (not record.method-dialog.closed))
      record.method-dialog
      (let [area record.area
            width 420
            height 220
            x (math.floor (/ (- (. area 1) width) 2))
            y (math.floor (/ (- (. area 2) height) 2))
            prefix record.prefix
            dialog (window.dialog-open {:area area :rect [x y width height]
                                        :title (t :w.code_focus.new_method)
                                        :accept (t :w.code_focus.create) :cancel (t :w.code_focus.cancel)
                                        :on-accept (.. prefix ".method-create")
                                        :on-cancel (.. prefix ".method-abort")})
            (bx by bw _bh) (engine.element-rect dialog.body)
            field (form.text-field {:parent dialog.body :rect [bx by bw (metrics.get :field-height)]
                                    :text "" :placeholder (t :w.code_focus.generic_name)
                                    :font record.font :size record.size})
            body (form.text-area {:parent dialog.body :rect [bx (+ by (metrics.get :field-row)) bw 60]
                                  :text "(error \"noch nicht geschrieben\")"
                                  :font record.font :size record.size})]
        (basic.label {:parent dialog.body :rect [bx (+ by 106) bw 40]
                      :text (t :w.code_focus.method_note)
                      :role :dim :wrap true :font record.font :size (metrics.get :font-body)})
        (set record.method-dialog dialog)
        (set record.method-field field)
        (set record.method-body body)
        dialog)))

(fn confirm-method [record dialog _result]
  (let [generic (form.value-of record.method-field)
        body (form.value-of record.method-body)
        result (add-method record (or generic "") (or body ""))]
    (when (and dialog (engine.element? dialog.root))
      (when (not dialog.closed) (window.dialog-close dialog nil))
      (window.dialog-remove dialog))
    (set record.method-dialog nil)
    result))

;; --- Rückrufe und Wächter ---

(fn install-callbacks [record callbacks]
  (when (not= record.callbacks callbacks)
    (set record.callbacks callbacks)
    (let [prefix record.prefix]
      (tset callbacks (.. prefix ".method") (fn [_button _action] (method-dialog record)))
      (tset callbacks (.. prefix ".method-create")
            (fn [dialog result] (confirm-method record dialog result)))
      (tset callbacks (.. prefix ".method-abort")
            (fn [dialog _result]
              (when (and dialog (engine.element? dialog.root))
                (when (not dialog.closed) (window.dialog-close dialog nil))
                (window.dialog-remove dialog))
              (set record.method-dialog nil)
              (set record.message (t :w.code_focus.none_created))
              (refresh record))))))

(fn row-at [record target]
  (var found nil)
  (each [_ row (ipairs record.rows) &until found]
    (when (and row.element (inside? target row.element)) (set found row)))
  found)

(fn handle-events [record]
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button) (engine.ui-event index)]
      (when (and (= kind :click) (= button 1) target)
        (let [row (row-at record target)]
          (when row
            (if (= row.kind :component)
                (do
                  (show-component record row.name true)
                  (when (and record.on-component record.callbacks)
                    (let [callback (. record.callbacks record.on-component)]
                      (when callback (callback record row.name)))))
                (and (= row.kind :part) row.part)
                (open-part record row.part)
                nil)))))))

(fn step [entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (table.remove records index)
                (do
                  (install-callbacks record callbacks)
                  (handle-events record)))))))))

(widgets.set-watch :code-focus step)

;; --- Bau ---

(fn create [options]
  "Baut die Fokusansicht. options: :parent :rect :font :size :editor (Eintrag von ui_widgets_code) :area
  :source-file (Datei der Erklärung statt der aus der Laufzeit) :on-component; dazu :open (Rückrufname, der
  die Datei eines Teils öffnet und seinen Bereich wählt) und :editor-name (Rückrufname, der den verbundenen Editor
  liefert). :outline baut die schmale Gliederung am Rand des Skripteditors: kürzere Zeilen und ein
  Symbolknopf statt des breiten „+ Methoden“-Knopfs; die Funktionen bleiben dieselben."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 400 500]))
        prefix (next-prefix)
        bar-width (if (= opts.scrollbar false) 0 (metrics.get :scrollbar-width))
        root (ui.build-under [:box {:id (.. prefix ".root") :style :panel-view :rect [x y w h]}]
                              {:parent opts.parent})
        top (+ (title-height) (metrics.get :gap-small) (metrics.get :field-height) (metrics.get :gap))
        bottom (+ (metrics.get :font-body) (metrics.get :padding))
        outline (= opts.outline true)
        padding (metrics.get :padding)
        gap-small (metrics.get :gap-small)
        plus-width (if outline (+ (metrics.get :icon-size-small) gap-small) 68)
        text-width (math.max 24 (- w (* 2 padding) plus-width gap-small))
        plus-x (if outline (- (+ x w) padding plus-width) (+ x (- w 76)))
        plus-y (if outline (+ y gap-small) (+ y (metrics.get :border-width)))
        record {:prefix prefix :root root :rect [x y w h] :area (or opts.area [1280 720])
                :font (or opts.font 0) :size (or opts.size (metrics.get :font-body)) :editor opts.editor
                :open opts.open :editor-name opts.editor-name :bar-width bar-width :outline outline
                :body-width (math.max 1 (- w bar-width))
                :source-file opts.source-file :on-component opts.on-component :callbacks nil :rows [] :components []
                :max-rows MAX-ROWS :viewport nil :body nil :scroll nil
                :unit nil :component nil :source nil :message "" :method-dialog nil
                :method-field nil :method-body nil
                :file-mode (and outline (= opts.file-outline true))}]
    (set record.title (basic.label {:parent root :rect [(+ x padding) (+ y gap-small) text-width (metrics.get :title-height)]
                                   :text (t :w.code_focus.title) :role :heading :elide true
                                   :font record.font :size (metrics.get :font-heading)}))
    (set record.subtitle (basic.label {:parent root :rect [(+ x padding) (+ y (+ (metrics.get :title-height) gap-small)) text-width (metrics.get :field-height)]
                                      :text "" :role :dim :elide true
                                      :font record.font :size (metrics.get :font-body)}))
    (set record.plus (basic.button {:parent root :rect [plus-x plus-y plus-width (metrics.get :title-height)]
                                    :text "" :symbol "plus" :symbol-size (metrics.get :icon-size-small)
                                    :on-click (.. prefix ".method")}))
    (set record.status (basic.label {:parent root :rect [(+ x (metrics.get :padding)) (+ y h (- (+ (metrics.get :font-body) (metrics.get :padding)))) (- w (* 2 (metrics.get :padding))) (+ (metrics.get :font-body) (metrics.get :padding))]
                                     :text "" :role :dim :elide true
                                     :font record.font :size (metrics.get :font-body)}))
    ;; Zeilen in einem Rollbereich zwischen Kopf und Status, schmale Leiste rechts daneben. Sie erscheint
    ;; nur, wenn die Teile höher sind als der Bereich; das Rad nimmt dieses Modul (Ziel ohne eigenes Rad).
    (set record.viewport
         (ui.build-under [:box {:id (.. prefix ".scroll") :layout :scroll :color [0 0 0 0]
                                 :pointer {:hit true :wheel true}}]
                          {:parent root}))
    (set record.body (ui.build-under [:free {:id (.. prefix ".content")}]
                                      {:parent record.viewport}))
    (set record.viewport-rect [x (+ y top) (math.max 1 (- w bar-width))
                               (math.max 1 (- h top bottom))])
    (engine.set-element-rect record.viewport (table.unpack record.viewport-rect))
    (when record.file-mode
      ;; Band der gewählten Komponente und Marke der Cursorzeile: unter den Zeilen (vorher gebaut), ohne Treffer.
      (set record.band (ui.build-under [:box {:style :toolbar :rect [0 0 1 1] :pointer {:ignore true}}]
                                        {:parent record.body}))
      (set record.mark (ui.build-under [:box {:style :button-primary :rect [0 0 1 1] :pointer {:ignore true}}]
                                        {:parent record.body}))
      (engine.set-element-hidden record.band true)
      (engine.set-element-hidden record.mark true))
    (table.insert (. (store) :records) record)
    (refresh record)
    (when (> bar-width 0)
      (set record.scroll (scrollbar.attach {:target record.viewport :parent root
                                            :bar-width bar-width})))
    record))

(fn set-rect [record rect]
  "Legt die Ansicht auf eine neue Fläche um, ohne die Zeilen neu zu bauen: Titel, Untertitel, Knopf, Rollbereich, Status und jede Zeile folgen der neuen Breite; Inhalt,
  Marke und Auswahl bleiben."
  (let [(x y w h) (table.unpack rect)
        bar-width record.bar-width
        padding (metrics.get :padding)
        gap-small (metrics.get :gap-small)
        plus-width (if record.outline (+ (metrics.get :icon-size-small) gap-small) 68)
        text-width (math.max 24 (- w (* 2 padding) plus-width gap-small))
        plus-x (if record.outline (- (+ x w) padding plus-width) (+ x (- w 76)))
        plus-y (if record.outline (+ y gap-small) (+ y (metrics.get :border-width)))
        top (+ (title-height) gap-small (metrics.get :field-height) (metrics.get :gap))
        bottom (+ (metrics.get :font-body) padding)
        row-height (row-height-of)]
    (set record.rect rect)
    (set record.body-width (math.max 1 (- w bar-width)))
    (engine.set-element-rect record.root x y w h)
    (basic.set-rect record.title (+ x padding) (+ y gap-small) text-width (metrics.get :title-height))
    (basic.set-rect record.subtitle (+ x padding) (+ y (+ (metrics.get :title-height) gap-small))
                    text-width (metrics.get :field-height))
    (when record.plus (basic.set-rect record.plus plus-x plus-y plus-width (metrics.get :title-height)))
    (basic.set-rect record.status (+ x padding) (+ y h (- (+ (metrics.get :font-body) padding)))
                    (- w (* 2 padding)) (+ (metrics.get :font-body) padding))
    (set record.viewport-rect [x (+ y top) (math.max 1 (- w bar-width))
                               (math.max 1 (- h top bottom))])
    (engine.set-element-rect record.viewport (table.unpack record.viewport-rect))
    (let [(vx vy vw _vh) (table.unpack record.viewport-rect)]
      (each [index entry (ipairs record.rows)]
        (let [indent-width (* (or entry.indent 0) (metrics.get :tree-indent))
              width (math.max 40 (- vw (* 2 padding) indent-width))
              x (+ vx padding indent-width)
              y (+ vy (* row-height (- index 1)))]
          ;; Die Breite der Gliederung steht fest (Thema): Bei einem Ziehschritt ändern sich nur Lage und Höhe.
          ;; Nur bei anderer Breite wird der Text neu gekürzt (`basic.set-rect` misst dafür jede Zeile).
          (if (= width entry.width)
              (engine.set-element-rect (. entry.label :root) x y width row-height)
              (do
                (basic.set-rect entry.label x y width row-height)
                (set entry.width width)))))
      (when (and record.body (engine.element? record.body))
        (engine.set-element-min-size record.body vw
                                     (math.max 1 (* row-height (math.max 1 (length record.rows)))))))
    (place-marks record)
    (when record.scroll (scrollbar.update record.scroll))
    record))

(fn add-root [name root routes]
  "Nimmt die Wurzel mit dem Wächter :code-focus auf (neben :code des Editors)."
  (widgets.ensure-root name root routes {:watches [:code-focus]})
  root)

{:add-root add-root :create create :step step :store store
 :set-rect set-rect :show-unit show-unit :show-component show-component :open-component open-component
 :open-part open-part :add-method add-method :refresh refresh :set-file set-file :set-cursor-line set-cursor-line :set-component set-component
 :set-source-file (fn [record file] (set record.source-file file) record)
 :rows (fn [record] record.rows) :source-of (fn [record] record.source)
 :components (fn [record] record.components) :message (fn [record] record.message)
 :outline? (fn [record] (= record.outline true))}
