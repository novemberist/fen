;; Code-Hilfe im Skripteditor: Vorschlagsliste beim Tippen. Hat der Name links der Marke zwei
;; Zeichen (hinter einem Punkt sofort), erscheint nach kurzer Ruhe (QUIET, 0,3 s) unter der Marke eine Liste passender
;; Namen: eigene der Datei, Namen der Standardschichten, Felder nach modul. und self., Sonderformen und Makros. Pfeile
;; wählen, Tab und Enter übernehmen (bis zur Marke, ein eigener Schritt der Geschichte), Escape schließt;
;; Strg+Leertaste öffnet sie jederzeit. Die Liste nimmt nie den Fokus: Getipptes geht weiter in das Gitter und filtert.
;; Wie Godots Vervollständigung: von selbst, Tab übernimmt.
;;
;;   (local complete (require :ui_widgets_code_complete))
;;   (complete.set-hooks {:accept (fn [editor from text] …)})  ; ui_widgets_code: Ersetzen als Befehl
;;   (complete.typed editor piece)        ; nach Tippen (piece) oder Rücktaste (nil)
;;   (complete.open editor true)          ; Strg+Leertaste (ohne Mindestlänge)
;;   (complete.key editor key)            ; true, wenn die offene Liste die Taste nimmt (Pfeile, Tab, Escape)
;;   (complete.enter editor)              ; true, wenn Enter übernommen hat
;;   (complete.step editor step-number)   ; je Schritt: Ruhe abwarten, Klick auf eine Zeile
;;   (complete.close editor)
;;
;; Die Kandidaten rechnet ui_widgets_code_symbols ohne Übersetzung; die Liste ist eine eigene Wurzel wie ein Hinweis
;; mit Treffern nur auf ihren Zeilen.
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local model (require :ui_widgets_code_model))
(local cells-view (require :ui_widgets_code_cells))
(local symbols (require :ui_widgets_code_symbols))
(local origin (require :ui_widgets_code_origin))
(local hover (require :ui_widgets_code_hover))
(local theme (require :ui_theme))
(local metrics (require :ui_metrics))
(local fennel-lexer (require :fennel_lexer))

;; Ruhe nach dem letzten Tastendruck (Schritte; 0,3 s wie Godots Vorgabe; 0,1 s läge unter einem gewöhnlichen
;; Tastenabstand), Mindestlänge in Zeichen, sichtbare Zeilen, größte Breite.
(local QUIET 18)
(local MIN-PREFIX 2)
(local ROWS 8)
(local MAX-WIDTH 480)
(local MIN-WIDTH 160)
(local SKIP {:comment true :string true :keyword true :error true :number true})
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-PAGE-UP 75)
(local KEY-PAGE-DOWN 78)
(local KEY-TAB 43)
(local KEY-ESCAPE 41)

;; Rückwege in ui_widgets_code (dort angelegt; F5 setzt sie beim Laden neu).
(local hooks {:accept nil})
(fn set-hooks [table-of] (each [key value (pairs table-of)] (tset hooks key value)))

(fn state-of [editor]
  (when (and editor.assist (= editor.lexer :fennel))
    (when (not editor.assist-state) (set editor.assist-state {}))
    editor.assist-state))

(fn functions-of [editor]
  (let [path (and (= (type editor.assist) :table) editor.assist.functions)]
    (when path (symbols.read-table path engine.asset-file))))

(var cached-sources nil)
(fn fixed-sources []
  "Feste Quellen: Schichtnamen, Modultabellen, Sonderformen und Makros (einmal je Laden des Moduls)."
  (when (not cached-sources)
    (let [specials {}
          (ok auto) (pcall require :auto_import)]
      (each [word _ (pairs (or fennel-lexer.specials {}))] (tset specials word (t :w.code.kind_special)))
      (each [word _ (pairs (or fennel-lexer.macro-forms {}))] (tset specials word (t :w.code.kind_macro)))
      (when (and ok (= (type auto) :table))
        (each [name _ (pairs auto.MACROS)] (tset specials name (t :w.code.kind_macro))))
      (set cached-sources {:specials specials :modules (or (and ok (= (type auto) :table) auto.MODULES) {})})))
  cached-sources)

(fn role-before [editor]
  "Rolle des Lexers am Zeichen vor der Marke."
  (let [offset (math.max 0 (- editor.caret 1))
        line (model.line-of editor.starts offset)
        column (- offset (. editor.starts line))
        entry (. editor.tokens.lines line)]
    (var at 0)
    (var role nil)
    (each [_ token (ipairs (or (and entry entry.tokens) [])) &until role]
      (let [stop (+ at (length token.value))]
        (when (< column stop) (set role token.role))
        (set at stop)))
    role))

(fn eligible-prefix [editor any]
  "Der Name links der Marke, wenn er eine Liste bekommt: nicht in Kommentar, Text, Schlüsselwort, Zahl; zwei Zeichen
  oder hinter einem Punkt (any: Strg+Leertaste, auch leer). Zweiter Wert: erstes Byte."
  (when (= editor.anchor editor.caret)
    (let [(prefix from) (symbols.prefix-at editor.text editor.caret)
          ;; Rolle vor der Marke, auch ohne Präfix (Strg+Leertaste in einem Kommentar öffnet nichts)
          role (and (> editor.caret 0) (role-before editor))
          ;; Zeichen, nicht Bytes (ein „ä“ ist eines)
          characters (length (prefix:gsub "[\128-\191]" ""))]
      (when (and (not (. SKIP (or role :none))) (not (prefix:match "^[%d:#]")))
        (when (or any (>= characters MIN-PREFIX) (prefix:match "%.$"))
          (values prefix from))))))

;; --- Liste ---

(fn remove-list [state]
  (when (and state.list (engine.element? state.list.root))
    (engine.remove-element state.list.root))
  (set state.list nil))

(fn set-takes-tab [editor on]
  "Tab übernimmt nur, solange die Liste offen ist; sonst wechselt Tab den Fokus."
  (when (engine.element? editor.view.grid)
    (engine.set-element-focus editor.view.grid {:focusable true :takes-arrows true :takes-tab on})))

(fn close [editor]
  (let [state editor.assist-state]
    (when state
      (set state.due nil)
      (set state.list-index nil)
      (when state.list
        (remove-list state)
        (set-takes-tab editor false))
      (set state.open nil))))

(fn description [editor item]
  "Unterzeile: Aufruf und erster Satz der Beschreibung des markierten Eintrags."
  (let [entry (or item.entry (and item.layer (symbols.table-entry (functions-of editor) item.layer item.insert)))
        definition item.definition
        name item.insert
        call (if entry (hover.signature name entry.args)
                 (and definition definition.args) (hover.signature name definition.args)
                 nil)
        sentence (origin.first-sentence (or (and entry entry.description) (and definition definition.doc) ""))]
    (if (and call sentence) (.. call " – " sentence) (or call sentence ""))))

(fn fitted [text width size font]
  "Text auf die Breite gekürzt (mit …, an Zeichengrenzen)."
  (if (<= (engine.text-width text size font) width)
      text
      (do
        (var low 0)
        (var high (length text))
        (while (< low high)
          (let [middle (math.ceil (/ (+ low high) 2))
                cut (.. (text:sub 1 (model.snap text middle)) "…")]
            (if (<= (engine.text-width cut size font) width) (set low middle) (set high (- middle 1)))))
        (.. (text:sub 1 (model.snap text low)) "…"))))

(fn caret-rect [editor from]
  "Rechteck vom Namensanfang bis zur Marke im Zellraster (wie die Darstellung)."
  (let [(gx gy) (engine.element-rect editor.view.grid)
        line (model.line-of editor.starts from)
        line-text (or (. editor.lines line) "")
        column (model.display-column line-text (- from (. editor.starts line)) editor.tab)]
    [(+ gx (- (* column editor.advance) (cells-view.scroll-x editor.view)))
     (+ gy (- (* (- line 1) editor.row-height) (cells-view.scroll-y editor.view)))
     editor.row-height]))

(fn kind-label [item]
  "Gedämpfter Zusatz rechts: Art einer eigenen Definition, Schicht oder Modul, Feld mit Typ."
  (if (= item.kind :definition)
      (case item.detail
        :function (t :w.code.kind_function) :macro (t :w.code.kind_macro) :local "local" :var "var"
        :global "global" :component (t :w.code.kind_component) :struct "struct" :type (t :w.code.kind_type)
        :generic (t :w.code.kind_generic) :method (t :w.code.kind_method) _ "")
      (= item.kind :field)
      (.. (t :w.code.kind_field) " · " (tostring item.detail))
      (or item.detail "")))

(fn build-list [editor state]
  "Baut die Wurzel der Liste für state.items (höchstens ROWS Zeilen ab state.first) unter oder über der Marke."
  (remove-list state)
  (let [items state.items
        area (or editor.area [1280 720])
        pad (metrics.get :padding-small)
        gap (metrics.get :padding)
        body (metrics.get :font-body)
        row-h editor.row-height
        shown (math.min ROWS (length items))
        labels (icollect [_ item (ipairs items)] (engine.text-width item.label editor.size editor.font))
        details (icollect [_ item (ipairs items)] (engine.text-width (kind-label item) body editor.font))
        widest (accumulate [m 0 index w (ipairs labels)] (math.max m (+ w gap (. details index))))
        text (description editor (. items state.selected))
        ;; Breite aus Zeilen und Beschreibung (die Unterzeile kürzt erst an der größten Breite).
        wanted (math.max widest (engine.text-width text body editor.font))
        width (math.max MIN-WIDTH (math.min MAX-WIDTH (+ wanted (* 2 gap)) (- (. area 1) (* 2 pad))))
        desc-h (if (= text "") 0 (+ row-h 1))
        height (+ (* shown row-h) (* 2 pad) desc-h)
        [cx cy ch] (caret-rect editor state.from)
        below (+ cy ch)
        y (if (> (+ below height) (. area 2)) (math.max 0 (- cy height)) below)
        x (math.max 0 (math.min (- cx gap) (- (. area 1) width)))
        standard (theme.standard?)
        panel-id (.. editor.prefix ".assist-list")
        tree [:free {:id (.. editor.prefix ".assist") :owner :window :layer 7 :rect [0 0 (. area 1) (. area 2)]}
              [:box {:id panel-id :style :menu :rect [x y width height] :pointer {:hit true}}]]
        panel (. tree 3)]
    (table.insert panel [:box {:id (.. editor.prefix ".assist-band") :style (if standard :selected-row :selection) :selected standard
                               :rect [x (+ y pad (* (- state.selected state.first) row-h)) width row-h]
                               :pointer {:ignore true}}])
    (for [row 1 shown]
      (let [index (+ state.first row -1)
            item (. items index)
            top (+ y pad (* (- row 1) row-h))]
        (when item
          ;; Trefferfläche der Zeile ohne eigenes Aussehen (ein Kasten deckte das Auswahlband zu).
          (table.insert panel [:free {:id (.. editor.prefix ".assist-r" row) :rect [x top width row-h] :pointer {:hit true}}])
          (table.insert panel [:text {:id (.. editor.prefix ".assist-l" row) :text item.label :style :menu-item :padding 0
                                      :font editor.font :size editor.size :align-y :center :pointer {:ignore true}
                                      :rect [(+ x gap) top (. labels index) row-h]}])
          (table.insert panel [:text {:id (.. editor.prefix ".assist-d" row) :text (kind-label item) :style :dim :padding 0
                                      :font editor.font :size body :align-y :center :pointer {:ignore true}
                                      :rect [(- (+ x width) gap (. details index)) top (. details index) row-h]}]))))
    (when (> desc-h 0)
      (let [top (+ y pad (* shown row-h))]
        (table.insert panel [:box {:id (.. editor.prefix ".assist-rule") :style (if standard :menu-separator :separator)
                                   :rect [x top width 1] :pointer {:ignore true}}])
        (table.insert panel [:text {:id (.. editor.prefix ".assist-desc") :style :dim :padding 0 :font editor.font :size body
                                    :text (fitted text (- width (* 2 gap)) body editor.font) :align-y :center
                                    :rect [(+ x gap) (+ top 1) (- width (* 2 gap)) row-h] :pointer {:ignore true}}])))
    (let [(root ids) (ui.build tree)]
      (set state.list {:root root :panel (. ids panel-id)
                       :rows (fcollect [row 1 shown] (. ids (.. editor.prefix ".assist-r" row)))
                       :rect [x y width height] :description text}))))

(fn refresh [editor state any]
  "Rechnet die Kandidaten zum Präfix neu und zeigt die Liste; schließt sie, wenn nichts passt oder der beste Vorschlag
  schon ganz dasteht (Enter macht dann die neue Zeile)."
  (let [(prefix from) (eligible-prefix editor (or any state.any))]
    (if (not prefix)
        (close editor)
        (let [sources (fixed-sources)
              ;; Index beim Öffnen; solange die Liste offen ist, filtert jede Taste nur (sonst ein ganzer
              ;; Neuaufbau je Taste; Wörter, die man währenddessen tippt, fehlen bis zum nächsten Öffnen).
              index (if (and state.open state.list-index) state.list-index
                        (symbols.index-for state editor.text editor.tokens.lines))
              items (symbols.candidates index prefix {:layers (origin.names) :modules sources.modules
                                                      :specials sources.specials :functions (functions-of editor)})
              best (. items 1)]
          (if (or (= best nil) (and (= best.insert prefix) (not any)))
              (close editor)
              (do
                (set state.list-index index)
                (set state.items items)
                (set state.prefix prefix)
                (set state.from from)
                (set state.selected 1)
                (set state.first 1)
                (set state.open true)
                (set state.any (or any state.any))
                (hover.close editor)
                (build-list editor state)
                (set-takes-tab editor true)))))))

(fn open [editor any]
  "Öffnet die Liste sofort (Strg+Leertaste: any, auch ohne Mindestlänge)."
  (let [state (state-of editor)]
    (when state
      (set state.due nil)
      (set state.any (= any true))
      (refresh editor state any))))

(fn typed [editor piece]
  "Nach dem Tippen eines Zeichens (piece) oder der Rücktaste (nil): offene Liste filtert sofort, sonst beginnt die Ruhe.
  Ein Zeichen, das keinen Namen fortsetzt (Leerzeichen, Klammer), schließt."
  (let [state (state-of editor)]
    (when state
      (if (and piece (not (piece:match (.. "^" symbols.NAME-BYTE "+$"))))
          (close editor)
          state.open
          (refresh editor state false)
          piece
          (set state.due (+ (engine.raw.engine_step_number) (if (= piece ".") 0 QUIET)))))))

(fn move [editor state delta]
  (let [count (length state.items)
        selected (+ (% (+ (- state.selected 1) delta) count) 1)]
    (set state.selected selected)
    (when (< selected state.first) (set state.first selected))
    (when (>= selected (+ state.first ROWS)) (set state.first (+ (- selected ROWS) 1)))
    (build-list editor state)))

(fn accept [editor index]
  "Übernimmt den Eintrag: ersetzt den Namen vom Anfang bis zur Marke (der Rest rechts bleibt) als eigenen Schritt.
  Hat sich der Text unter der Liste geändert (Präfix nicht mehr dasselbe), schließt sie nur; ebenso, wenn der Eintrag
  schon dasteht (kein leerer Schritt in der Geschichte)."
  (let [state editor.assist-state
        item (and state state.items (. state.items (or index state.selected)))
        from (and state state.from)
        (prefix now) (symbols.prefix-at editor.text editor.caret)]
    (close editor)
    (when (and item hooks.accept (= now from) (not= prefix item.insert))
      (hooks.accept editor from item.insert))
    (and item true)))

(fn key [editor code]
  "Tasten bei offener Liste: Pfeile und Bild wählen (Umlauf), Tab übernimmt, Escape schließt. true: genommen."
  (let [state editor.assist-state]
    (when (and state state.open)
      (if (= code KEY-UP) (do (move editor state -1) true)
          (= code KEY-DOWN) (do (move editor state 1) true)
          (= code KEY-PAGE-UP) (do (move editor state (- (math.min ROWS (- state.selected 1)))) true)
          (= code KEY-PAGE-DOWN) (do (move editor state (math.min ROWS (- (length state.items) state.selected))) true)
          (= code KEY-TAB) (accept editor)
          (= code KEY-ESCAPE) (do (close editor) true)
          nil))))

(fn enter [editor]
  "Enter bei offener Liste übernimmt (true); sonst nil und Enter macht die neue Zeile."
  (let [state editor.assist-state]
    (when (and state state.open) (accept editor))))

(fn step [editor step-number]
  "Je Schritt: fällige Liste öffnen (nur mit Fokus im Gitter), Klick auf eine Zeile übernimmt."
  (let [state editor.assist-state]
    (when state
      (when (and state.due (>= step-number state.due))
        (set state.due nil)
        (when (= (engine.focused-element) editor.view.grid)
          (set state.any false)
          (refresh editor state false)))
      (when state.list
        (if (not= (engine.focused-element) editor.view.grid)
            (close editor)
            (for [index 1 (engine.ui-event-count)]
              (let [(kind target _related button) (engine.ui-event index)]
                (when (and (= kind :press) (= button 1) state.list)
                  (each [row id (ipairs state.list.rows)]
                    (when (= id target) (accept editor (+ state.first row -1))))))))))))

{: set-hooks : typed : open : key : enter : step : close : accept
 :open? (fn [editor] (and editor.assist-state editor.assist-state.open true))
 :items (fn [editor] (and editor.assist-state editor.assist-state.open editor.assist-state.items))
 :selected (fn [editor] (and editor.assist-state editor.assist-state.selected))
 :list-rect (fn [editor] (and editor.assist-state editor.assist-state.list editor.assist-state.list.rect))
 :description (fn [editor] (and editor.assist-state editor.assist-state.list
                                 editor.assist-state.list.description))}
