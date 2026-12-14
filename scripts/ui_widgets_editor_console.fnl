;; Konsole/Log — ein Zellraster mit Filterfeld, Folgen und Pause. Zeilen sammelt das Skript;
;; der Filter wählt Begriff für Begriff (Groß-/Kleinschreibung gleich), Pause hält neue Zeilen aus dem Bild, bis das
;; Skript fortsetzt. Das Gitter hält höchstens `rows` Zeilen, die Sammlung ist auf 4.096 Zeilen begrenzt.
;;
;;   (local console (require :ui_widgets_editor_console))
;;   (console.add-root :main root routes)
;;   (local log (console.create {:parent root :rect [20 420 560 200] :font fonts.mono :on-hit "cell"}))
;;   (console.append log "Befehl angenommen" {:fore 0})   ; 0 = Name, Fehler nimmt den Platz :error des Themas
;;   (console.set-filter log "error")  (console.pause log)  (console.resume log)
;;
;; Das Zellraster folgt der zuletzt geschriebenen Zeile; ein Rad nach oben schaltet das Folgen ab, `scroll-to-end`
;; wieder an. Keine Tabelle je Schritt: neu gezeichnet wird nur beim Anhängen, Filtern oder Fortsetzen.
;;
;; Jede Zeile hat eine Art (:error, :warning, :message; `kind-of` liest sie aus `:kind`
;; oder der Farbe der Zeile, sonst Meldung). Mit `:kinds true` trägt die Kopfzeile drei Umschalter mit Zähler
;; (Fehler, Warnungen, Meldungen) zwischen Filter und Pause; ein ausgeschalteter blendet seine Zeilen aus (die
;; Sammlung bleibt). `:hidden` (Menge der Arten) ist der Anfangszustand, `:on-kinds` (Funktion, Menge) meldet jeden
;; Wechsel, `:on-clear` (Funktion) das Leeren.
;;
;; Mit `:kinds true` beginnt jede Zeile mit dem Zeichen ihrer Art (✕ Fehler, ⚠ Warnung,
;; Meldung zwei Leerzeichen, damit die Texte untereinander stehen); umbrochene Stücke rücken um dieselbe Breite ein. Das
;; Zeichen steht nur im Gitter, nicht im Text der Zeile (Filter, Sammlung und Zähler sehen es nicht). Eine Zeile mit
;; `:continued true` (Rückverfolgung unter einem Fehler) zählt nicht mit und trägt kein Zeichen. Eine Zeile mit `:link`
;; (Tabelle, etwa {:path :line}) ist ein Verweis: Ein Klick auf eine ihrer Gitterzeilen ruft `:on-link` (Funktion, link).
(local {: t} (require :lang))
(local engine (require :engine))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local cells-view (require :ui_widgets_data_cells))
(local data-model (require :ui_widgets_data_model))
(local model (require :ui_widgets_editor_model))
(local scrollbar (require :ui_widgets_scrollbar))
(local repl (require :ui_repl_model))
(local bit (require :bit))
(local theme (require :ui_theme))

(local metrics (require :ui_metrics))

;; Palettenplätze der Konsole aus den Codefarben des Themas.
(local FOR-NORMAL (theme.cell-index :name))
(local FOR-ERROR (theme.cell-index :error))
(local FOR-WARNING (theme.cell-index :warning))

;; Arten in der Folge der Umschalter (wie Unity: Fehler, Warnungen, Meldungen von links; Godot
;; ordnet Meldungen zuerst) mit Symbol aus dem vorhandenen Satz und Symbolrolle in der Bedeutungsfarbe.
(local KINDS [:error :warning :message])
(local KIND-SYMBOL {:error "window-close" :warning "warning" :message "text"})
(local KIND-ROLE {:error :symbol-kind-error :warning :symbol-kind-warning :message :symbol-kind-message})
;; Zeichen der Art am Zeilenanfang (Adwaita Mono und die Bitmap-Schrift haben beide); wie
;; Unity (Symbol je Zeile), auch ohne Farbsehen lesbar. Meldungen ohne Zeichen, aber gleich eingerückt.
(local KIND-MARK {:error "✕ " :warning "⚠ " :message "  "})
(local MARK-INDENT "  ")

(fn kind-of [style]
  "Art einer Zeile: ausdrücklich `:kind`, sonst aus der Farbe (Fehlerfarbe → :error, Warnfarbe → :warning), sonst
  :message. Zeilen ohne Art zählen als Meldung."
  (let [kind (and style style.kind)
        fore (and style style.fore)]
    (if (or (= kind :error) (= kind :warning) (= kind :message)) kind
        (= fore FOR-ERROR) :error
        (= fore FOR-WARNING) :warning
        :message)))

(fn bar-height [] (metrics.get :toolbar-height))
(fn status-height [] (metrics.get :status-height))
(local LINE-LIMIT 4096)

(fn store []
  (when (not engine.state.ui-widgets-editor-console)
    (set engine.state.ui-widgets-editor-console {:records [] :step -1 :counter 0}))
  engine.state.ui-widgets-editor-console)

(fn next-prefix []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    (.. "console-" state.counter)))

(fn place-empty [record]
  "Legt den Leerzustand mittig in die Ausgabe (Rechteck aus set-rect, keine Abfrage je Schritt)."
  (when (and record.empty-label record.empty-rect)
    (let [(x y w h) (table.unpack record.empty-rect)
          size (metrics.get :font-body)
          font (or record.label-font 0)
          row (metrics.get :row-height)
          button-h (metrics.get :button-height)
          gap (metrics.get :gap)
          text (or record.empty-text "")
          tw (math.min w (+ 2 (engine.text-width text size font)))
          button? (not= record.filter "")
          bw (math.min w (+ (* 2 (metrics.get :padding)) 2
                            (engine.text-width (t :w.editor_console.filter_clear) size font)))
          block (+ row (if button? (+ (* 2 gap) button-h) 0))
          top (+ y (math.max 0 (math.floor (* 0.42 (- h block)))))]
      (basic.set-rect record.empty-label (+ x (math.floor (/ (- w tw) 2))) top tw row)
      (basic.set-rect record.empty-button (+ x (math.floor (/ (- w bw) 2))) (+ top row (* 2 gap)) bw button-h))))

(fn show-empty [record]
  "Eine leere Ausgabe sagt es mittig und gedämpft („Keine Meldungen“); filtert
  der Filter alles weg, nennt sie den Suchtext und bietet „Filter leeren“ (wie die leeren Listen von VS Code)."
  (when record.empty-label
    (if (= record.matched 0)
        ;; Den Text nur rechnen, solange der Leerzustand zu sehen ist (nicht je angehängter Zeile).
        ;; „n Zeilen ausgeblendet“ nur, wenn ein Umschalter wirklich eine Art ausblendet; sonst (etwa nach Leeren und
        ;; Pause) „Keine Meldungen“.
        (let [text (if (not= record.filter "") (t :w.editor_console.empty_filter {:filter record.filter})
                       (and (> (length record.lines) 0) (next record.hidden))
                       (t :w.editor_console.empty_hidden {:lines (tostring (length record.lines))})
                       (t :w.editor_console.empty))]
          (when (or (not record.empty-on) (not= text record.empty-text))
            (set record.empty-on true)
            (set record.empty-text text)
            (basic.set-text record.empty-label text)
            (engine.set-element-hidden record.empty-label.root false)
            (engine.set-element-hidden record.empty-button.root (= record.filter ""))
            (place-empty record)))
        (when (not= record.empty-on false)
          (set record.empty-on false)
          (set record.empty-text nil)
          (engine.set-element-hidden record.empty-label.root true)
          (engine.set-element-hidden record.empty-button.root true)))))

(fn count-text [n]
  (if (> n 999) "999+" (tostring n)))

(fn show-counts [record]
  "Setzt die Zahlen der Umschalter (nur bei geänderter Zahl)."
  (when record.kind-buttons
    (each [_ kind (ipairs KINDS)]
      (let [button (. record.kind-buttons kind)
            text (count-text (. record.counts kind))]
        (when (not= text button.count-text)
          (set button.count-text text)
          (basic.set-text button text))))))

(fn status [record]
  (set record.status-dirty false)
  (show-counts record)
  (show-empty record)
  (basic.set-text record.status
                  (t (if record.paused :w.editor_console.status_paused :w.editor_console.status)
                     {:lines (tostring (length record.lines)) :hits (tostring record.matched)}))
  record)

(fn matches [record line]
  "Ob eine Zeile zu sehen ist: Art eingeschaltet, Filter getroffen und (in der Pause) schon vor der Pause gesammelt."
  (and (not (. record.hidden line.kind))
       (or (not record.paused) (<= line.seq (or record.paused-seq 0)))
       (model.log-match? line.text record.filter)))

(fn fit-columns [font size width]
  "Spalten, die in die Breite passen. Jede Spalte hält drei Zeichen; der Vorschub kommt aus der Schrift (Bitmap-
  Monoschrift 6 px bei 13 dp), nicht aus einer festen Zahl. Mindestens eine Spalte."
  (let [cell (engine.text-width "000" size font)]
    (math.max 1 (math.floor (/ (math.max 1 width) (math.max 1 cell))))))

(fn space-before-limit [text bounds at limit count]
  "Zeichennummer des letzten Leerzeichens im Stück ab at (höchstens limit Zeichen), nach dem umbrochen werden kann;
  nil ohne Leerzeichen (Umbruch an Wortgrenzen, sonst an der Zeichengrenze)."
  (var found nil)
  (var index (math.min count (+ at limit -1)))
  (while (and (not found) (> index at))
    (when (= (string.byte text (. bounds index)) 32) (set found index))
    (set index (- index 1)))
  found)

(fn each-piece [text columns emit]
  "Teilt text in Stücke von höchstens 3 × columns Zeichen und ruft emit je Stück. Umbrochen wird bevorzugt nach einem
  Leerzeichen, erst ohne Leerzeichen an der Zeichengrenze (`char-boundaries`). Ein Ausschnitt (Kürzen)
  verlöre Pfade und Fehlertexte; der Umbruch hält sie lesbar."
  (let [limit (* 3 columns)
        bounds (data-model.char-boundaries text)
        count (- (length bounds) 1)]
    (if (<= count limit)
        (emit text)
        (do
          (var at 1)
          (while (<= at count)
            (let [hard (math.min count (+ at limit -1))
                  soft (and (< hard count) (space-before-limit text bounds at limit count))
                  last (or soft hard)]
              (emit (string.sub text (. bounds at) (- (. bounds (+ last 1)) 1)))
              (set at (+ last 1))))))))

(fn pieces [text columns]
  "Die Stücke einer Zeile für eine Konsole mit so vielen Spalten (für Prüfungen und Anzeigen)."
  (let [list []]
    (each-piece (or text "") columns (fn [piece] (table.insert list piece)))
    list))

(fn note-row [record row line]
  "Merkt, welche Zeile der Sammlung in der Gitterzeile row steht (für Klicks auf Verweise). Hat das Gitter bei vollem
  Puffer Zeilen nach oben geschoben (cells-view.shifted), rückt die Liste um ebenso viele nach."
  (let [shifted (cells-view.shifted record.cells)
        moved (- shifted (or record.row-shift 0))]
    (when (> moved 0)
      (set record.row-shift shifted)
      (let [rows record.row-lines
            kept []]
        (for [i (+ moved 1) (length rows)] (table.insert kept (. rows i)))
        (set record.row-lines kept)))
    (tset record.row-lines row line)))

(fn write-line [record text style line]
  "Schreibt eine Zeile in das Zellraster; was nicht in die Spalten passt, bricht in weitere Gitterzeilen um. Mit
  Umschaltern der Arten (5b) steht vorn das Zeichen der Art, umbrochene Stücke rücken ein."
  (if record.kind-buttons
      (let [mark (if (and style style.continued) MARK-INDENT (. KIND-MARK (kind-of style)))]
        (var first true)
        (each-piece text (math.max 1 (- record.columns 1))
                    (fn [piece]
                      (note-row record (cells-view.append record.cells (.. (if first mark MARK-INDENT) piece) style)
                                line)
                      (set first false))))
      (each-piece text record.columns (fn [piece]
                                        (note-row record (cells-view.append record.cells piece style) line)))))

(fn render [record]
  "Zeichnet die Sammlung nach Filter und Umschaltern neu (nur bei deren Wechsel oder beim Fortsetzen). Passen mehr
  Treffer als Gitterzeilen, stehen die neuesten im Gitter wie beim Anhängen."
  (cells-view.clear record.cells)
  (set record.row-lines [])
  (set record.row-shift (cells-view.shifted record.cells))
  (var matched 0)
  (each [_ line (ipairs record.lines)]
    (when (matches record line) (set matched (+ matched 1))))
  (let [first (- matched record.max-lines)]
    (var index 0)
    (each [_ line (ipairs record.lines)]
      (when (matches record line)
        (set index (+ index 1))
        (when (> index first)
          (write-line record line.text line.style line)))))
  (set record.matched matched)
  (status record))

(fn append [record text style]
  "Hängt eine Zeile an; bei Pause wird sie gesammelt, aber nicht gezeichnet."
  (let [text (or text "")
        kind (kind-of style)
        counted (not (and style style.continued))
        line {:text text :style style :kind kind :seq (+ record.total 1) :counted counted}]
    (set record.total (+ record.total 1))
    (table.insert record.lines line)
    (when counted (tset record.counts kind (+ (. record.counts kind) 1)))
    (when (> (length record.lines) LINE-LIMIT)
      (let [gone (table.remove record.lines 1)]
        (when gone.counted (tset record.counts gone.kind (- (. record.counts gone.kind) 1)))))
    (when (not record.paused)
      (when (matches record line)
        (set record.matched (+ record.matched 1))
        (write-line record text style line))))
  ;; Zähler, Leerzustand und Statuszeile setzt der Schritt einmal (status-dirty), nicht jede Zeile: Bei vielen
  ;; Zeilen in einem Schritt (Ausgabe des Spiels) kostete das Setzen der Texte je Zeile über 1 ms.
  (set record.status-dirty true)
  record)

(fn append-lines [record text style]
  (let [text (or text "")
        full (if (or (= text "") (= (string.sub text -1) "\n")) text (.. text "\n"))]
    (each [line (string.gmatch full "([^\n]*)\n")]
      (append record line style)))
  record)

(fn clear [record]
  (set record.lines [])
  (set record.row-lines [])
  (set record.row-shift (cells-view.shifted record.cells))
  (set record.total 0)
  (set record.matched 0)
  (set record.counts {:error 0 :warning 0 :message 0})
  (cells-view.clear record.cells)
  (status record)
  record)

(fn draw-kind-button [button on]
  "Ausgeschaltet: flacher Knopf, Zahl gedämpft (Rolle :dim), Symbol blass; eingeschaltet: Fläche „an“ der flachen
  Umschalter (wie in der Ansichtsleiste), Zahl in Textfarbe."
  (let [role (theme.role-of (if on :button :dim))]
    (when (not= button.label-role role)
      (set button.label-role role)
      (engine.set-element-style button.label role))))

(fn kind-shown? [record kind]
  (not (. record.hidden kind)))

(fn hidden-kinds [record]
  "Ausgeblendete Arten in der Folge der Umschalter (Liste)."
  (icollect [_ kind (ipairs KINDS)] (when (. record.hidden kind) kind)))

(fn set-kind-shown [record kind on]
  "Blendet die Zeilen einer Art ein oder aus (Sammlung und Zähler bleiben) und meldet den Wechsel an :on-kinds."
  (when (and (. KIND-SYMBOL kind) (not= (kind-shown? record kind) (= on true)))
    (tset record.hidden kind (if on nil true))
    (let [button (and record.kind-buttons (. record.kind-buttons kind))]
      (when (and button (not= (basic.selected? button) (= on true)))
        (basic.set-selected button (= on true)))
      (when button (draw-kind-button button (= on true))))
    (render record)
    (when record.on-kinds (record.on-kinds (hidden-kinds record))))
  record)

(fn set-filter [record text]
  (set record.filter (or text ""))
  (when record.field (form.set-text record.field record.filter {}))
  (render record)
  record)

(fn pause [record]
  ;; Filter und Umschalter wirken in der Pause weiter, aber nur auf die Zeilen bis zur Pause: Die Pause
  ;; bleibt eine Pause, und beide verhalten sich gleich.
  (set record.paused-seq record.total)
  (set record.paused true)
  (status record)
  record)

(fn resume [record]
  (set record.paused false)
  (render record)
  record)

(fn paused? [record] (= record.paused true))

(fn scroll-to-end [record]
  "Folgt der zuletzt geschriebenen Zeile. Nicht bis zum Boden des angelegten Gitters (512 Zeilen): dort stünden
  leere Zellen, sobald der Bereich höher ist als die Sammlung (im hohen Konsolenbild gesehen)."
  (set record.follow true)
  (set (. record.cells :follow) true)
  (cells-view.scroll-to-line record.cells (math.max 1 (. record.cells :count)))
  record)

;; --- Fennel-Eingabezeile (REPL) ---
;;
;; Unter der Ausgabe steht eine dreizeilige Eingabe (Fortsetzungszeilen bleiben sichtbar), darüber der Prompt „>>“.
;; Eingabe wertet aus, wenn alle Klammern geschlossen sind; sonst gilt die Zeile als Fortsetzung. Umschalt+Eingabe
;; fügt immer eine Zeile ein. ↑/↓ blättert im Verlauf. Die Auswertung kommt als Funktion (:eval), Vorgabe ist
;; engine.eval (scripts/dev_bootstrap.lua; nur im Entwicklungsmodus vorhanden). Ergebnisse gehen in die Konsole,
;; Fehler rot (Palettennummer 3) und ohne Abbruch. Liefert :eval den Wert :pending, kommt die Antwort später über
;; append (Ziel „Spiel“ des Editors).

(fn repl-line [size]
  "Höhe einer Textzeile der Eingabe (wie die Zeilen des Gitters: 1,25 × Größe)."
  (math.ceil (* 1.25 size)))

(fn repl-height [lines size]
  "Höhe der Eingabe für eine bis drei Zeilen (eine Zeile in Ruhe, sie wächst mit dem Text) samt Innenabstand
  oben und unten."
  (if (<= (or lines 1) 1)
      (metrics.get :field-height)
      (+ (* (math.min 3 lines) (repl-line size)) (* 2 (metrics.get :gap-small) 2))))

(var set-rect-fn nil)

(fn cells-inset [compact]
  "Linker Einzug der Ausgabe: Feld-Einzug, im kompakten Meldungsbereich 8 dp."
  (if compact 8 (metrics.get :field-inset)))

(local PAUSE-WIDTH 44)
(local CLEAR-WIDTH 24)

(fn kinds-width [record]
  "Breite der drei Umschalter samt Abständen (0 ohne Umschalter)."
  (if record.kind-buttons
      (+ (* 3 record.kind-width) (* 2 (metrics.get :gap-small)) (metrics.get :gap))
      0))

(fn bar-columns [x w kinds-w]
  "Breite des Filterfelds und linke Kanten von Pause und Leeren; die Zeile endet bündig an x + w. Die
  Umschalter der Arten (kinds-w breit) stehen zwischen Filterfeld und Pause."
  (let [gap (metrics.get :gap)
        clear-x (- (+ x w) CLEAR-WIDTH)
        pause-x (- clear-x gap PAUSE-WIDTH)]
    (values (math.max 1 (- pause-x gap (or kinds-w 0) x)) pause-x clear-x)))

(fn place-kinds [record x y field-w]
  "Legt die Umschalter rechts neben das Filterfeld."
  (when record.kind-buttons
    (var bx (+ x field-w (metrics.get :gap)))
    (each [_ kind (ipairs KINDS)]
      (engine.set-element-rect (. record.kind-buttons kind :root) bx y record.kind-width (metrics.get :field-height))
      (set bx (+ bx record.kind-width (metrics.get :gap-small))))))

(fn snap-rows [record height]
  "Höhe des Ausgabegitters auf ganze Zeilen abgerundet, damit oben keine halbe Zeile angeschnitten steht."
  (let [row (math.max 1 (cells-view.row-height record.cells))]
    (math.max row (* row (math.floor (/ (math.max 1 height) row))))))

(fn inside? [element root]
  "Ob element in der Kette unter root liegt."
  (var current element)
  (var found false)
  (for [_ 1 (engine.element-count) &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn history-move [record direction]
  (let [state record.repl]
    (when (and state state.field (engine.element? (. state.field :field)))
      (when (= state.index (+ (length state.history) 1))
        (set state.draft (or (engine.element-text (. state.field :field)) "")))
      (let [next (repl.history-step state direction)]
        (set state.index next.index)
        (let [text (repl.history-text {:history state.history :index state.index :draft state.draft})]
          (when (not= text (engine.element-text (. state.field :field)))
            (form.set-text state.field text {})
            (engine.set-text-edit (. state.field :field) (length text) (length text))
            (set state.last-text text)))))))

(fn repl-evaluate [record text]
  "Schreibt Prompt und Ergebnis in die Konsole und leert die Eingabe."
  (let [state record.repl
        source (repl.trim text)]
    (when (> (length source) 0)
      (var first true)
      (each [_ line (ipairs (repl.lines-of source))]
        (append record (.. (if first ">> " ".. ") line) {:fore FOR-NORMAL})
        (set first false))
      ;; Eine Auswertung, die woanders läuft (Ziel „Spiel“ des Editors), liefert :pending; ihre Antwort schreibt
      ;; der Aufrufer später selbst in die Konsole.
      (let [(ok output) (state.eval source)]
        (if (= ok :pending)
            nil
            ok
            (each [_ line (ipairs (repl.lines-of (or output "")))]
              (append record line {:fore FOR-NORMAL}))
            (append record (t :w.editor_console.error {:text (tostring output)}) {:fore FOR-ERROR})))
      (let [history (repl.add-history state.history source)]
        (set state.history history)
        (set state.index (+ (length history) 1))
        (set state.draft "")
        (when state.on-history (state.on-history history)))
      (form.set-text state.field "" {})
      (engine.set-text-edit (. state.field :field) 0 0)
      (set state.last-text "")
      (scroll-to-end record)))
  record)

(fn repl-key [record kind target key mods]
  (let [state record.repl
        field-id (and state.eval state.field (. state.field :field))]
    (when (and field-id (engine.element? field-id)
               (or (= target field-id) (inside? target field-id)))
      (when (= kind :key)
        (case key
          82 (history-move record -1)
          81 (history-move record 1)
          40 (set state.pending {:shift (and mods (not= 0 (bit.band mods 2)))
                                 :step (engine.raw.engine_step_number)})
          _ nil)))))

(fn repl-step [record]
  "Führt eine Eingabetaste aus, nachdem dispatch das Getippte (auch den Zeilenumbruch) ins Feld gesetzt hat. Der
  Tastendruck merkt nur die Umschalttaste; eine angehängte neue Zeile erkennt auch vorgetäuschtes Tippen."
  (let [state record.repl
        field (and state.field (. state.field :field))]
    (when (and field (engine.element? field) state.eval)
      (let [text (or (engine.element-text field) "")
            previous (or state.last-text "")
            ;; Die Eingabe wächst mit den Zeilen ihres Texts (eine bis drei); gemessen nur bei geändertem Text.
            _ (when (not= text state.measured)
                (set state.measured text)
                (when (and state.placeholder (engine.element? state.placeholder.root))
                  (engine.set-element-hidden state.placeholder.root (> (length text) 0)))
                (let [lines (math.min 3 (+ 1 (select 2 (string.gsub text "\n" "\n"))))]
                  (when (not= lines state.lines)
                    (set state.lines lines)
                    (set record.repl-height (repl-height lines state.size))
                    (when set-rect-fn (set-rect-fn record record.rect)))))
            newline (and (> (length text) 0) (= (string.sub text -1) "\n"))
            appended (and newline (not= text previous))]
        (if (and state.pending state.pending.shift)
            (do (set state.pending nil) (set state.last-text text))
            (if (or state.pending appended)
                (do
                  (set state.pending nil)
                  (let [source (string.gsub text "\n$" "")]
                    (if (repl.balanced? source)
                        (repl-evaluate record source)
                        (set state.last-text text))))
                (set state.last-text text))))))
  record)

(fn copy-list [list]
  (let [copy []]
    (each [_ value (ipairs (or list []))] (table.insert copy value))
    copy))

(fn focus-repl [record]
  "Setzt den Fokus in die Eingabezeile; false ohne REPL."
  (let [state (and record record.repl)
        field (and state state.field)]
    (if (and field (engine.element? (. field :field)))
        (do (engine.focus-element (. field :field)) true)
        false)))

;; --- Bau ---

(fn create [options]
  "Baut eine Konsole. options: :parent :rect :columns (aus der Breite) :rows (512) :font :size :row-height :color
  :fore :back :filter (Anfangstext) :on-hit :scrollbar (Vorgabe an; false blendet die Leiste aus). Liefert den
  Eintrag mit :cells :field :lines."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 560 200]))
        prefix (next-prefix)
        size (or opts.size (metrics.get :font-mono))
        bar-width (if (= opts.scrollbar false) 0 (metrics.get :scrollbar-width))
        ;; Die Ausgabe rückt um den Feld-Einzug ein, damit ihr Text mit dem Text des Filterfelds beginnt (der
        ;; kompakte Meldungsbereich um 8 dp).
        inset (cells-inset (= opts.compact true))
        content-w (math.max 1 (- w bar-width inset))
        repl-opts (and opts.repl (if (= (type opts.repl) :table) opts.repl {}))
        ;; Die Zeile steht auch ohne Entwicklungsmodus, dann schreibgeschützt. So bleibt die Aufteilung
        ;; dieselbe und Debug- und Release-Bilder der Editorgruppen sind bytegleich; Eingabe gibt es nur mit
        ;; ausdrücklicher Auswertung oder der Brücke aus scripts/dev_bootstrap.lua.
        eval (and repl-opts (or (. repl-opts :eval)
                                (and (engine.eval-available?) engine.eval)))
        repl-on (and repl-opts true)
        read-only (not eval)
        input-h (if repl-on (repl-height 1 size) 0)
        gap (metrics.get :gap)
        compact (= opts.compact true)
        ;; Code-Editor: `:title false` lässt im kompakten Bereich die Kopfzeile weg; der Aufrufer trägt
        ;; einen eigenen Kopf (ausklappbarer Abschnitt „Meldungen“), das Gitter beginnt oben.
        no-title (and compact (= opts.title false))
        bar-h (if no-title 0 compact (metrics.get :row-height) (bar-height))
        status-h (if compact 0 (status-height))
        body-bottom (- h status-h (if repl-on (+ input-h gap) 0))
        ;; Ohne ausdrückliche Spaltenzahl passen sie in die Breite (ohne die Leiste); sonst liefe der Text über den
        ;; Bereich hinaus.
        columns (or opts.columns (fit-columns opts.font size content-w))
        ;; Code-Editor: `:rewrap true` bricht an der sichtbaren Breite um und rechnet die
        ;; Spalten bei jedem Größenwechsel neu; das Gitter hält dafür Platz für mindestens 128 Spalten.
        rewrap (= opts.rewrap true)
        grid-columns (if rewrap (math.max columns 128) columns)
        root (ui.build-under [:free {:id (.. prefix ".root") :rect [x y w h]}]
                              {:parent opts.parent})
        record {:prefix prefix :root root :rect [x y w h] :lines [] :total 0 :matched 0
                :filter (or opts.filter "") :paused false :follow true :max-lines (or opts.rows 512)
                :columns columns :bar-width bar-width :repl-height input-h :repl nil :compact compact :no-title no-title
                :rewrap rewrap :grid-columns grid-columns :font-id opts.font :size size
                :cells-height 0 :callbacks nil :on-hit opts.on-hit
                :counts {:error 0 :warning 0 :message 0} :hidden {} :on-kinds opts.on-kinds
                :on-clear opts.on-clear :row-lines [] :on-link opts.on-link}]
    (each [_ kind (ipairs (or opts.hidden []))]
      (when (. KIND-SYMBOL kind) (tset record.hidden kind true)))
    (set record.field (form.text-field {:parent root :rect [(+ x 4) y (- w 84) (metrics.get :field-height)]
                                        :text record.filter :placeholder (t :w.editor_console.filter)
                                        :on-change (.. prefix ".filter")
                                        :font opts.font :size opts.size}))
    (ui.note-name record.field.root "console.filter")
    (set record.pause-button (basic.toggle {:parent root :rect [(+ x w (- 76)) y 44 (metrics.get :field-height)]
                                            :text (t :w.editor_console.pause) :symbol-size (metrics.get :icon-size)
                                            :on-change (.. prefix ".pause")}))
    (set record.clear-button (basic.button {:parent root :rect [(+ x w (- 28)) y 24 (metrics.get :field-height)]
                                            :text "" :symbol "delete" :symbol-size (metrics.get :icon-size-small)
                                            :on-click (.. prefix ".clear")}))
    ;; Umschalter je Art mit Zähler (Symbol, Zahl). Feste Breite für drei Ziffern, damit die
    ;; Kopfzeile beim Zählen nicht springt; mehr als 999 zeigt „999+“ (der Zähler läuft weiter).
    (when (and opts.kinds (not compact))
      (let [size (metrics.get :font-body)
            font (or opts.label-font opts.font 0)
            icon (metrics.get :icon-size-small)]
        (set record.kind-width (math.ceil (+ (* 2 (metrics.get :padding-small)) icon (metrics.get :gap)
                                             (engine.text-width "999+" size font))))
        (set record.kind-buttons {})
        (each [_ kind (ipairs KINDS)]
          (let [button (basic.toggle {:parent root :rect [x y record.kind-width (metrics.get :field-height)]
                                      :text "0" :symbol (. KIND-SYMBOL kind) :symbol-size icon
                                      :selected (not (. record.hidden kind))
                                      :on-change (.. prefix ".kind-" kind)})]
            (set button.count-text "0")
            ;; Flacher Umschalter wie in der Ansichtsleiste (aus: ohne Fläche; an: Fläche :toggle), damit
            ;; der Zustand an der Fläche zu sehen ist und nicht nur am blassen Symbol.
            (engine.set-element-style button.root (theme.role-of :button-flat))
            (draw-kind-button button (not (. record.hidden kind)))
            (engine.set-element-padding button.root (metrics.get :padding-small) 0 (metrics.get :padding-small) 0)
            (let [role (theme.role-of (. KIND-ROLE kind))]
              (when role (engine.set-element-style button.icon role)))
            (basic.hint button (t (.. "w.editor_console.kind_" kind)))
            (ui.note-name button.root (.. "console.kind." kind))
            (tset record.kind-buttons kind button)))))
    (set record.status (basic.label {:parent root :rect [(+ x 4) (+ y h (- status-h)) (- w 8) (math.max 1 status-h)]
                                     :text "" :role :dim :elide true
                                     :font opts.font :size (metrics.get :font-body)}))
    (set record.cells (cells-view.create {:parent root
                                          ;; Im kompakten Meldungsbereich halten Text und „Meldungen“ beide 8 dp
                                          ;; Innenabstand.
                                          :rect [(+ x inset) (+ y bar-h 4) content-w
                                                 (math.max 1 (- body-bottom bar-h 4))]
                                          :columns grid-columns :rows opts.rows
                                          :font opts.font :size opts.size
                                          ;; Zeilenhöhe ausdrücklich: Das Gitter hielte ohne sie die Höhe der Schrift
                                          ;; (15), die Rechnung des Bildlaufs aber 1,25 × Größe (17,5); die erste
                                          ;; Zeile stünde sonst halb abgeschnitten.
                                          :row-height (or opts.row-height (math.ceil (* 1.25 size)))
                                          :color opts.color :fore opts.fore :back opts.back
                                          :follow true :on-hit (or opts.on-hit (.. prefix ".line"))
                                          ;; Nur der eigene Rückruf der Zeilen (Verweise) nimmt auch den zweiten
                                          ;; Druck eines Doppelklicks; ein Rückruf des Aufrufers nicht.
                                          :double-hit (= opts.on-hit nil)}))
    (set record.cells-height (math.max 1 (- body-bottom bar-h 4)))
    (when (not compact)
      (set record.label-font opts.font)
      (set record.empty-label (basic.label {:parent root :rect [x y 1 1] :text "" :role :dim
                                            :font opts.font :size (metrics.get :font-body)}))
      (set record.empty-button (basic.button {:parent root :rect [x y 1 1]
                                              :text (t :w.editor_console.filter_clear)
                                              :font opts.font :size (metrics.get :font-body)
                                              :on-click (.. prefix ".filter-clear")}))
      (engine.set-element-hidden record.empty-label.root true)
      (engine.set-element-hidden record.empty-button.root true))
    ;; Schmale Leiste rechts neben dem Gitter; sie erscheint nur, wenn die Sammlung höher ist als der Bereich.
    ;; Das Gitter nimmt das Rad selbst, deshalb liest die Leiste es nicht (kein doppeltes Rollen).
    (when (> bar-width 0)
      (set record.scroll
           (scrollbar.attach {:target record.cells.id :parent root :bar-width bar-width :wheel? false
                              ;; Nur die geschriebenen Zeilen zählen, nicht die angelegten 512: Sonst zeigte die
                              ;; Leiste Überlauf, obwohl die Sammlung in den Bereich passt.
                              ;; Die Höhe merkt set-rect (keine Rechteckabfrage je Schritt).
                              :maximum (fn [_]
                                         (math.max 0 (- (* (cells-view.used-rows record.cells)
                                                           (cells-view.row-height record.cells))
                                                        (or record.cells-height 0))))
                              :offset (fn [_] record.cells.offset)
                              :set-offset (fn [_ value] (cells-view.set-scroll record.cells value))})))
    ;; Eingabezeile unter der Ausgabe (nur wenn eine Auswertung verfügbar ist, also im Entwicklungsmodus).
    (when repl-on
      (let [input-y (+ y h (- (status-height)) (- input-h))
            history (copy-list (or (. repl-opts :history) []))
            prompt-w (+ (engine.text-width "›" (or opts.size size) (or opts.font 0)) (metrics.get :gap))]
        (set record.repl
             {:field nil :prompt nil :placeholder nil :history history :index (+ (length history) 1) :draft ""
              :pending nil :last-text "" :measured "" :lines 1 :eval eval :available (not read-only)
              :on-history (. repl-opts :on-history) :prompt-w prompt-w
              :font (or opts.font 0) :size (or opts.size size)})
        ;; Das Feld nutzt die ganze Breite, ein gedämpftes „›“ steht im
        ;; Innenabstand links (nicht Teil des Texts), und ein gedämpfter Hinweis, solange das Feld leer ist.
        (set record.repl.field
             (form.text-area {:parent root :rect [x input-y w input-h]
                              :text "" :rows 3 :read-only read-only :role :panel-entry
                              ;; Oben und unten :gap-small; in der 20er-Feldhöhe passte die Zeile
                              ;; (1,25 × Schrift) sonst nicht.
                              :inset [(+ (metrics.get :gap-small) prompt-w (metrics.get :gap-small))
                                      (metrics.get :gap-small) (metrics.get :gap)
                                      (metrics.get :gap-small)]
                              :font opts.font :size (or opts.size size)}))
        (set record.repl.prompt
             (basic.label {:parent root :rect [x input-y prompt-w (repl-line (or opts.size size))]
                           :text "›" :role :dim :font opts.font :size (or opts.size size)}))
        (set record.repl.placeholder
             (basic.label {:parent root :rect [x input-y w (repl-line (or opts.size size))]
                           :text (t :w.editor_console.expression) :role :dim :elide true
                           :font opts.font :size (or opts.size size)}))))
    ;; Ein kompakter Meldungsbereich (etwa unter dem Code-Editor) trägt statt Filter, Pause und Leeren nur die
    ;; Kopfzeile „Meldungen“ und sieht so nicht wie die Hauptkonsole aus.
    (when compact
      (when (not no-title)
       (set record.title (basic.label {:parent root :rect [(+ x 8) y (math.max 1 (- w 16)) bar-h]
                                      :text (or opts.title (t :w.editor_console.messages)) :role :dim :valign :center
                                      :font opts.font :size (metrics.get :font-body)})))
      (each [_ part (ipairs [(. record.field :root) record.pause-button.root record.clear-button.root
                             (. record.status :root)])]
        (engine.set-element-hidden part true)))
    (set record.filter-callback (fn [_field text] (set-filter record text)))
    (set record.pause-callback (fn [button _action]
                                 (if button.state.selected
                                     (pause record)
                                     (resume record))))
    (set record.clear-callback (fn [_button _action]
                                 (clear record)
                                 (when record.on-clear (record.on-clear))))
    (set record.kind-callbacks
         (collect [_ kind (ipairs KINDS)]
           kind (fn [button _action] (set-kind-shown record kind (basic.selected? button)))))
    (set record.filter-clear-callback (fn [_button _action] (set-filter record "")))
    ;; Klick auf eine Gitterzeile: Steht dort ein Verweis (Datei und Zeile eines Fehlers), meldet ihn :on-link.
    (set record.row-callback (fn [_cells row _column _code]
                               (let [line (. record.row-lines row)
                                     link (and line line.style line.style.link)]
                                 (when (and link record.on-link) (record.on-link link line)))))
    (set record.paused false)
    (status record)
    (table.insert (. (store) :records) record)
    ;; Ausgabe auf ganze Zeilen; das Gitter und die Eingabe stehen so wie nach jedem Größenwechsel.
    (set-rect-fn record [x y w h])
    record))

(fn set-rect [record rect]
  "Setzt die Rechtecke der Konsolenteile neu (Fenstergröße und Teilerzug), ohne die Sammlung oder den Bildlauf zu
  verlieren. Die Spalten des Gitters bleiben, wie sie beim Anlegen aus der Breite entstanden sind."
  (let [(x y w h) (table.unpack rect)
        bh (if record.no-title 0 record.compact (metrics.get :row-height) (bar-height))
        sh (if record.compact 0 (status-height))]
    (set record.rect [x y w h])
    (when record.title
      (engine.set-element-rect (. record.title :root) (+ x 4) y (math.max 1 (- w 8)) bh))
    (engine.set-element-rect record.root x y w h)
    ;; Die Wurzeln der Widgets bewegen, nicht ihre Innenteile: Ein Feld, eine Beschriftung und der Knopf ordnen ihren
    ;; Text selbst (Stapel); ein Rechteck am Text würde beim nächsten Layout überschrieben.
    ;; Über form.set-rect: Der Rahmen des Felds kennt damit seine Fläche und liest sie nicht je Schritt.
    ;; Filterfeld, Knöpfe, Ausgabe und Fennel-Feld teilen eine linke und eine rechte Kante (x und x + w).
    (let [(field-w pause-x clear-x) (bar-columns x w (kinds-width record))]
      (form.set-rect record.field x y field-w (metrics.get :field-height))
      (place-kinds record x y field-w)
      (engine.set-element-rect record.pause-button.root pause-x y PAUSE-WIDTH (metrics.get :field-height))
      (engine.set-element-rect record.clear-button.root clear-x y CLEAR-WIDTH (metrics.get :field-height)))
    (engine.set-element-rect (. record.status :root) (+ x 4) (+ y h (- sh)) (math.max 1 (- w 8)) sh)
    (let [input-h (or record.repl-height 0)
          gap (if record.repl (metrics.get :gap) 0)
          bottom (- h sh gap input-h)]
      (let [cells-h (snap-rows record (- bottom bh 4))]
        (let [inset (cells-inset record.compact)]
          (engine.set-element-rect record.cells.id (+ x inset) (+ y bh 4) (math.max 1 (- w record.bar-width inset))
                                   cells-h)
          (set record.empty-rect [(+ x inset) (+ y bh 4) (math.max 1 (- w record.bar-width inset)) cells-h])
          (place-empty record))
        (set record.cells-height cells-h)
        ;; :rewrap: Spalten aus der neuen Breite; bei Änderung neu umbrechen (nur dann, nicht je Schritt).
        (when record.rewrap
          (let [inset (cells-inset record.compact)
                wanted (math.min record.grid-columns
                                 (fit-columns record.font-id record.size (math.max 1 (- w record.bar-width inset))))]
            (when (not= wanted record.columns)
              (set record.columns wanted)
              (render record)))))
      (when (and record.repl record.repl.field (engine.element? (. record.repl.field :root)))
        (let [state record.repl
              input-y (+ y h (- sh) (- input-h))
              bar (metrics.get :scrollbar-width)
              field (. state.field :field)
              small (metrics.get :gap-small)
              line (repl-line state.size)
              text-x (+ x small state.prompt-w small)]
          ;; Feld in voller Breite; „›“ und Hinweis liegen im Innenabstand über seinem ersten Zeilenanfang.
          (engine.set-element-rect (. state.field :root) x input-y w input-h)
          (engine.set-element-rect (. state.field :viewport) x input-y (math.max 1 (- w bar)) input-h)
          (engine.set-element-rect (. state.field :track) (+ x w (- bar)) input-y bar input-h)
          (engine.set-element-rect (. state.field :frame) x input-y w input-h)
          (engine.set-element-rect (. state.prompt :root) (+ x small) (+ input-y small) state.prompt-w line)
          (engine.set-element-rect (. state.placeholder :root) text-x (+ input-y small)
                                   (math.max 1 (- w (- text-x x) bar)) line)
          (when (engine.element? field)
            (engine.set-element-size field (math.max 1 (- w bar (. state.field :text-margin))) -1))))))
  record)

(set set-rect-fn set-rect)

(fn install-callbacks [record callbacks]
  (when (not= record.callbacks callbacks)
    (set record.callbacks callbacks)
    (tset callbacks record.field.on-change record.filter-callback)
    (tset callbacks (.. record.prefix ".filter-clear") record.filter-clear-callback)
    (tset callbacks record.pause-button.on record.pause-callback)
    (tset callbacks (.. record.prefix ".clear") record.clear-callback)
    (tset callbacks (.. record.prefix ".line") record.row-callback)
    (when record.kind-buttons
      (each [kind callback (pairs record.kind-callbacks)]
        (tset callbacks (.. record.prefix ".kind-" kind) callback)))))

(fn step [entry callbacks]
  (let [state (store)
        step-number (engine.raw.engine_step_number)]
    (when (not= state.step step-number)
      (set state.step step-number)
      (let [records state.records]
        (for [index (length records) 1 -1]
          (let [record (. records index)]
            (if (not (engine.element? record.root))
                (do
                  ;; Die Rückrufe der abgeräumten Konsole aus der Tabelle des Skripts nehmen (ein Neubau legt neue an).
                  (when record.callbacks
                    (tset record.callbacks record.field.on-change nil)
                    (tset record.callbacks record.pause-button.on nil)
                    (tset record.callbacks (.. record.prefix ".clear") nil)
                    (tset record.callbacks (.. record.prefix ".filter-clear") nil)
                    (tset record.callbacks (.. record.prefix ".line") nil)
                    (each [_ kind (ipairs KINDS)]
                      (tset record.callbacks (.. record.prefix ".kind-" kind) nil)))
                  (table.remove records index))
                (do
                  (install-callbacks record callbacks)
                  (when record.repl
                    (repl-step record)
                    (for [index 1 (engine.ui-event-count)]
                      (let [(kind target _related _button _x _y _dx _dy _wx _wy key mods)
                            (engine.ui-event index)]
                        (repl-key record kind target key mods))))
                  (when record.status-dirty
                    (set record.status-dirty false)
                    (status record))
                  (set record.follow (cells-view.follow? record.cells))))))))))

(fn add-root [name root routes]
  (widgets.ensure-root name root routes {:watches [:basic :form :data :data-cells :editor-console]})
  root)

(widgets.set-watch :editor-console step)

{:add-root add-root :create create :set-rect set-rect :pieces pieces :row-height (fn [record] (cells-view.row-height record.cells)) :append append :append-lines append-lines :clear clear
 :set-filter set-filter :pause pause :resume resume :paused? paused? :scroll-to-end scroll-to-end
 :focus-repl focus-repl :repl-state (fn [record] (and record record.repl))
 :status status :store store :kind-of kind-of :set-kind-shown set-kind-shown :kind-shown? kind-shown?
 :hidden-kinds hidden-kinds :counts (fn [record] record.counts) :KINDS KINDS :KIND-MARK KIND-MARK
 :row-line (fn [record row] (. record.row-lines row)) :set-on-link (fn [record on-link] (set record.on-link on-link))}
