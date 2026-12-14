;; Code-Hilfe im Skripteditor: Hinweisfenster zu einem Namen und Gehe zur Definition. Ruht der Zeiger rund 0,5 s auf
;; einem Namen (DELAY, wie jeder Hinweis), erscheint dicht am Namen ein Kasten mit Aufruf (Mono), Herkunft (gedämpft)
;; und Beschreibung; Strg+K zeigt ihn sofort für den Namen an der Marke, F12 und Strg+Klick springen zur Definition.
;;
;;   (local hover (require :ui_widgets_code_hover))
;;   (hover.step editor step-number)   ; je Schritt (Zeiger, Verzögerung, Stellen)
;;   (hover.show-at-caret editor)      ; Strg+K
;;   (hover.close editor)              ; Taste, Druck, Rad, Textänderung, Fokusverlust
;;   (hover.info editor offset true)   ; {:header :origin :text :name :start :stop …} oder nil
;;   (hover.definition editor offset)  ; {:offset :line} in dieser Datei, {:path :line} in einer Schicht, nil
;;
;; Woher: eigene Definitionen der obersten Ebene aus dem Lexer (ui_widgets_code_symbols), Schichtnamen aus der Liste
;; der automatischen Importe, Aufruf und Beschreibung aus der Datentabelle der Skript-Funktionen (:assist {:functions}).
;; Ob ein freier Name der Schicht gehört, sagt im Entwicklungsmodus bis 60 KB Fennel (ui_widgets_code_origin.lookup,
;; eine Übersetzung je Textstand, erst wenn der Hinweis fällig ist); sonst die vorsichtige Regel des Lexers: nur, wenn
;; die Datei den Namen nirgends bindet (im Paket und über 60 KB).
(local {: t} (require :lang))
(local engine (require :engine))
(local hint (require :ui_widgets_hint))
(local model (require :ui_widgets_code_model))
(local cells-view (require :ui_widgets_code_cells))
(local origin (require :ui_widgets_code_origin))
(local symbols (require :ui_widgets_code_symbols))
(local metrics (require :ui_metrics))

;; Ruhe des Zeigers in Schritten (wie DEFAULT-HINT-DELAY der Grundelemente), größte Breite, größte Länge des Texts.
(local DELAY 30)
(local MAX-WIDTH 480)
(local MAX-TEXT 700)
;; Rollen des Lexers, an denen kein Hinweis erscheint: Kommentar, Text, Schlüsselwort, Zahl, Sonderformen, Klammern.
(local SKIP {:comment true :string true :keyword true :error true :number true :special true :macro true
             :bracket true :plain true})
(local VALUES {"nil" true "true" true "false" true "..." true})

(fn assist-of [editor]
  "Zustand der Code-Hilfe am Editor (Index, Hinweis, Liste); nil ohne :assist oder ohne Fennel-Lexer."
  (when (and editor.assist (= editor.lexer :fennel))
    (when (not editor.assist-state) (set editor.assist-state {}))
    editor.assist-state))

(fn functions-of [editor]
  (let [path (and (= (type editor.assist) :table) editor.assist.functions)]
    (when path (symbols.read-table path engine.asset-file))))

(fn modules []
  "Modultabellen der automatischen Importe (Name -> Modul), leer ohne auto_import."
  (let [(ok module) (pcall require :auto_import)]
    (or (and ok (= (type module) :table) module.MODULES) {})))

(fn index-of [editor]
  (symbols.index-for (assist-of editor) editor.text editor.tokens.lines))

(fn role-at [editor offset]
  "Rolle des Lexers am Zeichen ab offset (Byte ab 0)."
  (let [line (model.line-of editor.starts offset)
        column (- offset (. editor.starts line))
        entry (. editor.tokens.lines line)]
    (var at 0)
    (var role nil)
    (each [_ token (ipairs (or (and entry entry.tokens) [])) &until role]
      (let [stop (+ at (length token.value))]
        (when (< column stop) (set role token.role))
        (set at stop)))
    role))

(fn signature [name args]
  "Aufruf, wie man ihn tippt: (spawn model-path); ohne Argumentvektor nur der Name."
  (if args
      (let [inner (or (args:match "^%[%s*(.-)%s*%]$") args)]
        (if (= inner "") (.. "(" name ")") (.. "(" name " " inner ")")))
      name))

(fn clipped [text]
  (when (and text (not= text ""))
    (if (> (length text) MAX-TEXT)
        (.. (text:sub 1 (model.snap text MAX-TEXT)) "…")
        text)))

(fn origin-line [name export layer source]
  "Herkunft: „things · scripts/engine_entities.fnl:129“, umbenannt „make = spawn · things · …“; ohne Quelle nur die
  Schicht."
  (let [layer-part (if (and source (not= source "")) (t :w.code.hint_layer {:layer layer :source source}) layer)]
    (if (and export (not= export name)) (.. name " = " export " · " layer-part) layer-part)))

(fn table-info [entry name layer export]
  "Angaben aus der Datentabelle; layer und export für einen umbenannten Kopf ({:spawn make})."
  {:header (signature name entry.args)
   :origin (origin-line name export (or layer entry.module) entry.source)
   :text (clipped entry.description) :source entry.source})

(fn own-info [index name]
  (let [definition (. index.definitions name)]
    (when definition
      {:header (signature name definition.args)
       :origin (t :w.code.hint_here {:line (tostring definition.line)})
       :text (clipped definition.doc) :line definition.line :offset definition.start})))

(fn member-info [editor index name]
  "engine.spawn, things.x, ui-game.x, ein Alias aus (local m (require :modul)): Eintrag modul.feld der Tabelle."
  (let [(module field) (name:match "^(.+)%.([^%.]+)$")
        owner (and module (or (. index.aliases module) (. (modules) module)))
        entry (and owner (symbols.table-entry (functions-of editor) owner field))]
    (when entry (table-info entry name owner nil))))

(fn layer-module? [module]
  (let [(ok auto) (pcall require :auto_import)]
    (or (= module "engine")
        (and ok (= (type auto) :table)
             (accumulate [found false _ layer (ipairs auto.LAYERS)] (or found (= layer module)))))))

(fn cautious-owner [index name]
  "Vorsichtige Regel des Lexers (Paket ohne Fennel, über 60 KB, eigene Makros, Text, den Fennel nicht bis zur Stelle
  übersetzt): ein Kopf der Datei, sonst die Schicht nur, wenn die Datei den Namen nirgends bindet."
  (let [header (. index.headers name)
        layer (. (origin.names) name)]
    ;; Nur Köpfe aus Standardschichten und engine (wie die exakte Analyse); (local {: t} (require :lang)) zeigt nichts.
    (if (and header (layer-module? header.layer)) (values header.layer header.export)
        (and layer (not (. index.bound name)) (not (. index.definitions name))) (values layer name))))

(fn layer-owner [editor index name offset exact]
  "Schicht und Exportname, wenn der freie Name an dieser Stelle einer Standardschicht gehört. exact: Fennel darf
  übersetzen (sonst nur, wenn dieser Textstand schon übersetzt ist)."
  (let [text editor.text
        state (assist-of editor)
        holder (or state.origin (do (set state.origin {}) state.origin))]
    (if (and (origin.exact? text) (or exact (origin.analysed? text holder)))
        (let [(found problem) (origin.lookup text offset holder)]
          (when (and (= problem :limit) (not (rawequal holder.limit-told text)))
            (set holder.limit-told text)
            (set state.limit true))
          (if found (values found.layer found.export)
              (= problem :unknown) (cautious-owner index name)))
        (origin.exact? text)
        nil
        (cautious-owner index name))))

(fn layer-info [editor index name offset exact]
  (let [(layer export) (layer-owner editor index name offset exact)
        entry (and layer (symbols.table-entry (functions-of editor) layer export))]
    (if entry (table-info entry name layer export)
        layer {:header name :origin (origin-line name export layer nil)})))

(fn info [editor offset exact]
  "Angaben zum Namen am Zeichen ab offset: {:header :origin :text :name :start :stop :line :offset :source} oder nil.
  Nichts in Kommentar, Text, Schlüsselwort, über Sonderformen und Werten; Parameter und lokale Namen zeigen nichts."
  (let [text editor.text
        char (text:sub (+ offset 1) (+ offset 1))]
    (when (and (assist-of editor) (char:match symbols.NAME-BYTE) (not (. SKIP (or (role-at editor offset) :plain))))
      (let [(name start) (origin.name-at text offset)]
        (when (and name (not (. VALUES name)))
          (let [index (index-of editor)
                found (or (own-info index name)
                          (and (name:find "." 2 true) (member-info editor index name))
                          (and (not (name:find "." 2 true)) (layer-info editor index name offset exact)))]
            (when found
              (set found.name name)
              (set found.start (- start 1))
              (set found.stop (+ start -1 (length name))))
            found))))))

;; --- Kasten ---

(fn close [editor]
  "Schließt den Hinweis des Editors (falls offen)."
  (let [state editor.assist-state]
    (when (and state state.hint)
      (hint.close state.hint)
      (set state.hint nil)
      (set state.shown nil))))

(fn forget [editor]
  "Text oder Bildlauf haben sich geändert: Hinweis zu, und die Ruhe des Zeigers beginnt erst mit der nächsten Bewegung
  (sonst zeigte er nach 30 Schritten, was jetzt am alten Byte steht)."
  (close editor)
  (let [state editor.assist-state]
    (when state (set state.target nil))))

(fn name-rect [editor start stop]
  "Rechteck des Namens [start, stop) im Zellraster (Einheit der Oberfläche), aus Vorschub, Zeilenhöhe und Bildlauf wie
  die Darstellung."
  (let [grid editor.view.grid
        (gx gy) (engine.element-rect grid)
        line (model.line-of editor.starts start)
        line-text (or (. editor.lines line) "")
        first (model.display-column line-text (- start (. editor.starts line)) editor.tab)
        last (model.display-column line-text (- stop (. editor.starts line)) editor.tab)]
    [(+ gx (- (* first editor.advance) (cells-view.scroll-x editor.view)))
     (+ gy (- (* (- line 1) editor.row-height) (cells-view.scroll-y editor.view)))
     (math.max 1 (* (- last first) editor.advance)) editor.row-height]))

(fn open-for [editor found how]
  "Zeigt den Kasten für found (aus info); how :pointer oder :key."
  (close editor)
  (let [state (assist-of editor)
        area (or editor.area [1280 720])
        rows [[{:text found.header :font editor.font :size editor.size}]
              ;; Die Herkunft in der Farbe des Hinweises: :dim war auf dem dunklen Kasten kaum lesbar (Foto).
              [{:text found.origin}]]
        entry (hint.open {:anchor editor.view.grid :rect (name-rect editor found.start found.stop)
                          :headers rows :text (or found.text "")
                          :max-width (math.min MAX-WIDTH (math.max 200 (- (. area 1) (* 2 (metrics.get :padding)))))})]
    (hint.place entry)
    (set state.hint entry)
    (set state.shown {:name found.name :start found.start :how how :header found.header :origin found.origin
                      :text found.text :rect entry.rect})
    entry))

(fn caret-offset [editor]
  "Zeichen des Namens an der Marke: das Zeichen hinter ihr, sonst das davor (Marke am Wortende nach Doppelklick oder
  Tippen)."
  (let [caret editor.caret]
    (if (: (editor.text:sub (+ caret 1) (+ caret 1)) :match symbols.NAME-BYTE) caret (math.max 0 (- caret 1)))))

(fn show-at-caret [editor]
  "Strg+K: der Kasten sofort für den Namen an der Marke (oder direkt davor), unter der Zeile der Marke."
  (when (assist-of editor)
    (let [found (info editor (caret-offset editor) true)]
      (if found (open-for editor found :key) (close editor))
      found)))

(fn pointer-point []
  "Ort des Zeigers in Einheiten der Oberfläche."
  (let [(x y) (engine.mouse-position)
        scale (if (= (engine.ui-units) :dp) (math.max 1e-6 (engine.ui-scale)) 1)]
    (values (/ x scale) (/ y scale))))

(fn offset-under [editor x y]
  (let [(line offset) (cells-view.hit editor.view x y)]
    (when (and line (<= line (length editor.lines)) (< offset (length (or (. editor.lines line) ""))))
      (+ (. editor.starts line) offset))))

(fn step [editor step-number]
  "Je Schritt: Zeiger über dem Gitter verfolgen; ruht er DELAY Schritte auf einem Namen, erscheint der Kasten. Ein
  Zeiger, der seit dem Start steht, löst nichts aus (erst eine Bewegung beginnt die Ruhe). Verlässt er den Namen,
  schließt der Kasten des Zeigers."
  (let [state (assist-of editor)]
    (when state
      ;; Ein Hinweis von Strg+K geht mit dem Fokus (Suchfeld, anderer Reiter), sonst stünde er am alten Ort.
      (when (and state.shown (= state.shown.how :key) (not= (engine.focused-element) editor.view.grid))
        (close editor))
      (let [over (= (engine.hovered-element) editor.view.grid)
            (x y) (pointer-point)
            ;; Bewegt: anderer Ort als im vorigen Schritt über dem Gitter, oder neu über dem Gitter nach einem Schritt
            ;; außerhalb. Der allererste Blick (Zeiger steht seit dem Start) ist keine Bewegung.
            moved (if state.last (or (not= x (. state.last 1)) (not= y (. state.last 2))) state.outside)]
        (if (not over)
            (do (set state.last nil) (set state.outside true) (set state.target nil)
                (when (and state.shown (= state.shown.how :pointer)) (close editor)))
            (do
              (when moved
                (let [offset (offset-under editor x y)
                      (name start) (when offset (origin.name-at editor.text offset))
                      same (and state.target name (= state.target.start start))]
                  (when (not same)
                    (when (and state.shown (= state.shown.how :pointer)) (close editor))
                    (set state.target (when (and moved name) {:offset offset :start start :since step-number})))))
              (set state.last [x y])
              (let [target state.target]
                ;; Nicht bei offener Vorschlagsliste und nicht beim Ziehen einer Auswahl.
                (when (and target (not target.done) (>= (- step-number target.since) DELAY)
                           (not state.open) (not editor.drag))
                  (set target.done true)
                  (let [found (info editor target.offset true)]
                    (when found (open-for editor found :pointer)))))))
        (when state.hint (hint.place state.hint))))))

(fn definition [editor offset]
  "Ziel von F12 und Strg+Klick für den Namen ab offset: eigene Definition {:offset :line}, Name einer Schicht
  {:path :line} aus der Quelle der Datentabelle; nil ohne Ziel."
  (let [found (info editor offset true)]
    (when found
      (if found.offset {:offset found.offset :line found.line :name found.name}
          found.source (let [(path line) (found.source:match "^(.-):(%d+)$")]
                         (when path {:path path :line (tonumber line) :name found.name}))))))

{: step : close : forget : caret-offset : show-at-caret : info : definition : signature :shown (fn [editor] (and editor.assist-state editor.assist-state.shown))}
