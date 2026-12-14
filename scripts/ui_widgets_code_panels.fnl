;; Skripteditor, Leisten und Kasten „Meldungen“: Maße der Werkzeug- und Suchleiste, Suchzeile auf Abruf, Kasten
;; „Meldungen“, Setzen aller Teile aus dem Rechteck (place-parts). Ausgelagert aus ui_widgets_code.fnl (Grenze der
;; lokalen Namen); bindet ui_widgets_code nicht ein, nur ui_widgets_code_view.
;;
;;   (local panels (require :ui_widgets_code_panels))
;;   (panels.place-parts editor) (panels.open-search editor false) (panels.messages-changed editor text error?)
(local {: t} (require :lang))
(local engine (require :engine))
(local basic (require :ui_widgets_basic))
(local console-log (require :ui_widgets_editor_console))
(local layout (require :ui_widgets_window_layout))
(local rect-source (require :ui_widgets_rect))
(local metrics (require :ui_metrics))
(local view (require :ui_widgets_code_view))

;; Werkzeugleiste: Höhe der Leisten über den Reitern (`:toolbar-height`, 26), mit :search-on-demand (Editor) flache
;; Knöpfe. Alle Leisten über einem Dokument tragen dieselbe Höhe.
(fn toolbar-height [demand] (metrics.get :toolbar-height))
(fn searchbar-height [] (metrics.get :field-row))
;; Kasten „Meldungen“: ein ausklappbarer Abschnitt unter dem Text. Eingeklappt bleibt die Kopfzeile in der Höhe der
;; Statuszeile (mit Zahl und letzter Meldung), aufgeklappt wächst er mit den Meldungen von drei Zeilen bis rund einem
;; Viertel der Editorhöhe.
(fn messages-head [] (metrics.get :status-height))
(local MESSAGES-MIN-ROWS 3)
(local MESSAGES-INSET 4)
(fn editor-button-top [demand]
  "Oberkante der Knöpfe in der Leiste; im Editor (demand) quadratische Symbolknöpfe in `:toolbar-button-width`, sonst
  `:button-height`."
  (math.floor (/ (- (toolbar-height demand) (if demand (metrics.get :toolbar-button-width) (metrics.get :button-height)))
                 2)))
;; Suchzeile auf Abruf. Im Editor stehen Werkzeugleiste und Suche in **einer** Zeile: In Ruhe zeigt sie die
;; Werkzeugknöpfe, mit Strg+F (oder dem Suchknopf) die Suchwerkzeuge; Escape schließt und gibt den Fokus ans Gitter
;; zurück. Ohne :search-on-demand bleibt die feste Suchzeile.
(local SEARCH-WIDGETS [:query :replace :back :forward :replace-button :all :case :word :search-status :close-search])

(fn search-open? [editor]
  (or (not editor.search-on-demand) editor.search-open))

(fn search-widget [editor key]
  (if (= key :query) editor.query
      (= key :replace) editor.replace
      (= key :replace-button) (. editor.buttons :replace)
      (= key :all) (. editor.buttons :all)
      (= key :case) editor.case-toggle
      (= key :word) editor.word-toggle
      (= key :search-status) editor.search-status
      (= key :close-search) editor.close-search
      (. editor.buttons key)))

(fn set-search-visible [editor on]
  (each [_ key (ipairs SEARCH-WIDGETS)]
    (let [record (search-widget editor key)]
      (when (and record record.root (engine.element? record.root))
        (engine.set-element-hidden record.root (not on))))))

(fn toolbar-visible [editor on]
  (each [_ key (ipairs [:save :undo :redo :reload :search])]
    (let [record (. editor.buttons key)]
      (when (and record record.root (engine.element? record.root))
        (engine.set-element-hidden record.root (not on))))))

(fn place-search-row [editor]
  "Setzt die Suchzeile in die Werkzeugleiste (nur :search-on-demand): Knöpfe oder Suche, nie beides."
  (let [(x y w h) (table.unpack editor.rect)
        field-h (metrics.get :field-height)
        gap (metrics.get :gap)
        pad (metrics.get :padding)
        close-w field-h
        nav-w 26
        row-y (+ y (math.floor (/ (- (toolbar-height editor.search-on-demand) field-h) 2)))
        open (and editor.search-on-demand editor.search-open)
        wide (>= w 620)
        right (- (+ x w) gap close-w)]
    (when editor.search-on-demand
      (engine.set-element-hidden editor.search-band true)
      (toolbar-visible editor (not open))
      (engine.set-element-hidden (. editor.status :root) (and open (not wide))))
    (if (not open)
        (do
          (set-search-visible editor (not editor.search-on-demand))
          (when editor.search-on-demand
            (engine.set-element-hidden (. editor.status :root) (< w 560))))
        (do
          (set-search-visible editor true)
          (engine.set-element-hidden (. editor.status :root) true)
          (let [query-w (if wide 170 (math.max 60 (- right (+ x pad (* 2 (+ nav-w gap))) gap)))
                query-x (+ x pad)
                replace-x (+ query-x query-w gap)
                back-x (if wide (+ replace-x 150 gap) (+ query-x query-w gap))
                forward-x (+ back-x nav-w gap)]
            (engine.set-element-rect (. editor.query :root) query-x row-y query-w field-h)
            (when wide
              (engine.set-element-rect (. editor.replace :root) replace-x row-y 150 field-h))
            (engine.set-element-rect (. editor.buttons :back :root) back-x row-y nav-w field-h)
            (engine.set-element-rect (. editor.buttons :forward :root) forward-x row-y nav-w field-h)
            (when wide
              (let [replace-button-x (+ forward-x nav-w gap)
                    all-x (+ replace-button-x 64 gap)
                    case-x (+ all-x 38 gap)
                    word-x (+ case-x 30 gap)
                    status-x (+ word-x 30 gap)]
                (engine.set-element-rect (. editor.buttons :replace :root) replace-button-x row-y 64 field-h)
                (engine.set-element-rect (. editor.buttons :all :root) all-x row-y 38 field-h)
                (engine.set-element-rect editor.case-toggle.root case-x row-y 30 field-h)
                (engine.set-element-rect editor.word-toggle.root word-x row-y 30 field-h)
                (engine.set-element-rect (. editor.search-status :root) status-x row-y
                                         (math.max 1 (- right status-x gap)) (metrics.get :status-height))))
            (engine.set-element-rect (. editor.close-search :root) right row-y close-w field-h)
            ;; Schmale Werkzeugleisten zeigen nur Anfrage, Zurück/Weiter und Schließen.
            (each [_ key (ipairs [:replace :replace-button :all :case :word :search-status])]
              (when (not wide)
                (let [record (search-widget editor key)]
                  (when (and record record.root) (engine.set-element-hidden record.root true))))))))))

(fn open-search [editor replace?]
  (when editor.search-on-demand
    (set editor.search-open true)
    (place-search-row editor))
  ;; Im schmalen Layout ist das Ersatzfeld verborgen; dann bleibt der Fokus im Suchfeld.
  (let [wide (>= (. editor.rect 3) 620)]
    (engine.focus-element (. (if (and replace? wide) editor.replace editor.query) :field))))

(fn close-search [editor]
  (when (and editor.search-on-demand editor.search-open)
    (set editor.search-open false)
    (place-search-row editor)
    (when (and editor.view (engine.element? editor.view.grid))
      (engine.focus-element editor.view.grid))))

;; --- Kasten „Meldungen“ ---

(fn messages-open? []
  "Ob der Kasten „Meldungen“ aufgeklappt ist: ein Zustand der Sitzung für alle Editoren (eingeklappt zu Beginn)."
  (= (. (view.store) :messages-open) true))

(fn messages-space [editor h]
  "Höhe unter der Leiste (Code und Meldungen zusammen)."
  (- h (toolbar-height editor.search-on-demand) (if editor.search-on-demand 0 (searchbar-height))))

(fn messages-inset [editor h]
  "Innenabstand der aufgeklappten Ausgabe oben und unten: 4 dp, in kleinen Flächen 2 dp, damit eine Zeile
  samt Kopf in ein Drittel passt."
  (let [row (math.max 1 (console-log.row-height editor.console))]
    (if (< (/ (messages-space editor h) 3) (+ (messages-head) 1 (* 2 MESSAGES-INSET) row))
        (/ MESSAGES-INSET 2)
        MESSAGES-INSET)))

(fn messages-rows [editor h]
  "Sichtbare Zeilen der aufgeklappten Meldungen: so viele wie geschrieben, mindestens drei, höchstens so viele, dass
  der Kasten rund ein Viertel der Editorhöhe nimmt. In kleinen Flächen weicht die Untergrenze
  bis auf eine Zeile, damit dem Code mindestens zwei Drittel unter der Leiste bleiben."
  (let [row (math.max 1 (console-log.row-height editor.console))
        chrome (+ (messages-head) 1 (* 2 (messages-inset editor h)))
        space (messages-space editor h)
        least (math.min MESSAGES-MIN-ROWS (math.max 1 (math.floor (/ (- (/ space 3) chrome) row))))
        most (math.max least (math.floor (/ (- (/ h 4) chrome) row)))
        used (or (and editor.console editor.console.cells editor.console.cells.count) 0)]
    (math.max least (math.min most used))))

(fn messages-height [editor h]
  "Höhe des Kastens samt Trennlinie: eingeklappt die Kopfzeile, aufgeklappt dazu die Zeilen."
  (if (not (messages-open?)) (+ 1 (messages-head))
      (+ 1 (messages-head) (* 2 (messages-inset editor h))
         (* (messages-rows editor h) (console-log.row-height editor.console)))))

(fn messages-title [editor]
  "Kopf: „Meldungen“ und, sobald es welche gibt, ihre Zahl."
  (let [count (length (or (and editor.console editor.console.lines) []))]
    (if (> count 0) (t :w.code.messages_count {:count (tostring count)}) (t :w.code.messages))))

(fn show-messages-head [editor]
  "Zahl im Kopf und, eingeklappt, die letzte Meldung gedämpft daneben (nur bei Änderung gesetzt)."
  (when (and editor.messages (engine.element? editor.messages.label))
    (let [title (messages-title editor)]
      (when (not= title editor.messages-title)
        (set editor.messages-title title)
        (engine.set-element-text editor.messages.label title))))
  (when editor.messages-preview
    (let [lines (or (and editor.console editor.console.lines) [])
          last (. lines (length lines))
          text (if (and last (not (messages-open?))) last.text "")]
      (when (not= text editor.messages-preview-text)
        (set editor.messages-preview-text text)
        (basic.set-text editor.messages-preview text)))))

(fn place-messages [editor x y w h]
  "Setzt Grund, Trennlinie, Kopf, Vorschau und Ausgabe des Kastens „Meldungen“ (h aus messages-height)."
  (let [hidden (<= h 0)
        open (messages-open?)
        was-open (= editor.messages-shown true)
        old-rows editor.messages-rows
        head (messages-head)]
    (set editor.messages-shown open)
    (set editor.messages-rect [x y w h])
    (each [_ element (ipairs [editor.messages-back editor.messages-line
                              (and editor.messages editor.messages.root)
                              (and editor.messages-preview editor.messages-preview.root)])]
      (when (and element (engine.element? element)) (engine.set-element-hidden element hidden)))
    (if hidden
        (when editor.console (engine.set-element-hidden editor.console.root true))
        (let [entry editor.messages
              title-w (+ (metrics.get :field-inset) (metrics.get :icon-size-small) (metrics.get :gap)
                         (engine.text-width (messages-title editor) (metrics.get :font-body)
                                            (or (engine.element-font entry.label) 0))
                         (metrics.get :padding))
              body-h (math.max 1 (- h 1 head))]
          (engine.set-element-hidden editor.console.root (not open))
          (engine.set-element-rect editor.messages-back x y w h)
          (engine.set-element-rect editor.messages-line x y w 1)
          (when (not= entry.expanded open)
            (layout.disclosure-toggle entry nil open))
          (engine.set-element-rect entry.root x (+ y 1) w (- h 1))
          (rect-source.forget-element entry.root)
          (layout.disclosure-place entry)
          ;; Über basic.set-rect: Die Kürzung am Ende rechnet mit der Breite des Eintrags.
          (basic.set-rect editor.messages-preview (+ x title-w) (+ y 1)
                          (math.max 1 (- w title-w (metrics.get :padding))) head)
          (when open
            (set editor.messages-rows (messages-rows editor (. editor.rect 4)))
            ;; Die Konsole setzt ihr Gitter selbst 4 dp unter die Oberkante (MESSAGES-INSET) und rundet auf ganze Zeilen.
            ;; Bei engem Platz (2 dp Abstand) ebenso: oben 4, unten 0.
            (console-log.set-rect editor.console [x (+ y 1 head) w
                                                  (math.max 1 (- body-h (messages-inset editor (. editor.rect 4))))])
            ;; Zur neuesten Meldung nur beim Aufklappen und wenn der Kasten wächst; ein Teilerzug behält die Stelle,
            ;; an die gerollt wurde.
            (when (or (not was-open) (not= old-rows editor.messages-rows))
              (console-log.scroll-to-end editor.console)))
          (show-messages-head editor)))))

(var place-parts-fn nil)
;; Vorwärts im Kern: nach einer neuen Meldung (log im Kern ruft panels.messages-changed).
(var messages-changed nil)

(fn set-messages-open [editor open]
  "Klappt den Kasten „Meldungen“ auf oder zu (für alle Editoren der Sitzung) und setzt diesen neu; die übrigen folgen
  in ihrem nächsten Schritt (`step` vergleicht)."
  (tset (view.store) :messages-open (= open true))
  (when place-parts-fn (place-parts-fn editor))
  editor)

(set messages-changed
     (fn [editor _text error?]
       "Nach einer neuen Meldung: ein Fehler klappt auf; aufgeklappt wächst der Kasten mit den Zeilen; der Kopf zählt."
       (if (and error? (not (messages-open?)))
           (set-messages-open editor true)
           (and (messages-open?) editor.rect
                (not= editor.messages-rows (messages-rows editor (. editor.rect 4))))
           (when place-parts-fn (place-parts-fn editor))
           (show-messages-head editor))))

(fn place-parts [editor]
  "Setzt Leiste, Suchleiste, Gitter und Konsole aus dem Rechteck. Schmal (unter 560) bleiben nur Sichern,
  Rückgängig, Wiederholen, Neuladen, Suchen und das Suchfeld sichtbar; die übrigen Suchwerkzeuge und der Status
  werden versteckt, statt über den Bereich hinauszulaufen."
  (let [(x y w h) (table.unpack editor.rect)
        compact (< w 560)
        demand editor.search-on-demand
        button-h (if demand (metrics.get :toolbar-button-width) (metrics.get :button-height))
        field-h (metrics.get :field-height)
        gap (metrics.get :gap)
        search-y (+ y (toolbar-height demand))
        console-h (messages-height editor h)
        ;; Bei :search-on-demand gibt es keine zweite Zeile; Suche und Werkzeugknöpfe teilen sich die Leiste. Unter
        ;; den Meldungen kein Streifen (die Statuszeile steht in der Werkzeugleiste).
        code-y (+ y (toolbar-height demand) (if demand 0 (searchbar-height)))
        code-h (math.max 20 (- h (toolbar-height demand) (if demand 0 (searchbar-height)) console-h))
        bw (if demand (metrics.get :toolbar-button-width) 30)
        ;; Im Editor fünf gleiche Symbolknöpfe ab `:padding` im Abstand `:gap` (eine Leistenrolle).
        save-x (+ x (if demand (metrics.get :padding) 6))
        save-w (if demand bw compact 76 100)
        undo-x (if demand (+ save-x bw gap) (+ x (if compact 88 114)))
        pitch (if demand (+ bw gap) 34)]
    (set editor.code-rect [x code-y w code-h])
    (engine.set-element-rect editor.root x y w h)
    (engine.set-element-rect editor.background x y w h)
    (engine.set-element-rect editor.toolbar-band x y w (toolbar-height demand))
    (when editor.line-top
      (engine.set-element-rect editor.line-top x y w 1)
      (engine.set-element-rect editor.line-bottom x (+ y (- (toolbar-height demand) 1)) w 1))
    (engine.set-element-rect editor.search-band x search-y w (searchbar-height))
    (engine.set-element-rect editor.source-band x code-y w code-h)
    (engine.set-element-rect (. editor.buttons :save :root) save-x (+ y (editor-button-top demand)) save-w button-h)
    (engine.set-element-rect (. editor.buttons :undo :root) undo-x (+ y (editor-button-top demand)) bw button-h)
    (engine.set-element-rect (. editor.buttons :redo :root) (+ undo-x pitch) (+ y (editor-button-top demand)) bw button-h)
    (engine.set-element-rect (. editor.buttons :reload :root) (+ undo-x (* 2 pitch)) (+ y (editor-button-top demand)) bw button-h)
    (engine.set-element-rect (. editor.buttons :search :root) (+ undo-x (* 3 pitch)) (+ y (editor-button-top demand)) bw button-h)
    (if demand
        (place-search-row editor)
        (do
          (engine.set-element-rect (. editor.query :root) (+ x 6) (+ search-y gap)
                                   (if compact (math.max 40 (- w 50)) 250) field-h)
          (engine.set-element-hidden (. editor.replace :root) compact)
          (engine.set-element-hidden (. editor.buttons :back :root) compact)
          (engine.set-element-hidden (. editor.buttons :forward :root) compact)
          (engine.set-element-hidden (. editor.buttons :replace :root) compact)
          (engine.set-element-hidden (. editor.buttons :all :root) compact)
          (engine.set-element-hidden (. editor.case-toggle :root) compact)
          (engine.set-element-hidden (. editor.word-toggle :root) compact)
          (engine.set-element-hidden (. editor.search-status :root) compact)
          (engine.set-element-hidden (. editor.close-search :root) true)
          (engine.set-element-hidden (. editor.status :root) compact)
          (when (not compact)
            (engine.set-element-rect (. editor.replace :root) (+ x 264) (+ search-y gap) 250 field-h)
            (engine.set-element-rect (. editor.buttons :back :root) (+ x 522) (+ search-y gap) 30 field-h)
            (engine.set-element-rect (. editor.buttons :forward :root) (+ x 554) (+ search-y gap) 30 field-h)
            (engine.set-element-rect (. editor.buttons :replace :root) (+ x 590) (+ search-y gap) 84 field-h)
            (engine.set-element-rect (. editor.buttons :all :root) (+ x 678) (+ search-y gap) 56 field-h)
            (engine.set-element-rect (. editor.case-toggle :root) (+ x 742) (+ search-y gap) 40 field-h)
            (engine.set-element-rect (. editor.word-toggle :root) (+ x 786) (+ search-y gap) 40 field-h)
            (engine.set-element-rect (. editor.search-status :root) (+ x 832) (+ search-y gap)
                                     (math.max 1 (- w 838)) (metrics.get :status-height))
            (engine.set-element-rect (. editor.status :root) (+ x 540) (+ y 8) (math.max 1 (- w 548)) 20))))
    (when editor.view (view.fit-bars editor))
    (place-messages editor x (+ code-y code-h) w console-h)
    editor))

(set place-parts-fn place-parts)

{:close-search close-search :editor-button-top editor-button-top :messages-changed messages-changed
 :messages-head messages-head :messages-open? messages-open? :open-search open-search :place-parts place-parts
 :search-open? search-open? :searchbar-height searchbar-height :set-messages-open set-messages-open
 :toolbar-height toolbar-height}
