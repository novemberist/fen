;; Bearbeitbarer Text in ui-Elementen. Die Engine zeichnet Marke, Markierung und den unterstrichenen Vorschlag des IME;
;; dieses Modul führt den Text, die Auswahl (text_selection) und den Rückgängig-Stapel je Feld.
;;
;;   [:text {:id :name :text "" :text-edit {:multiline true :max-length 200 :on-change :changed
;;                                          :on-submit :submitted}
;;           :caret-color [1 1 1 1] :selection-color [0.3 0.5 0.9 0.5]}]
;;
;; Getippt wird, solange das Element den Fokus hat. Marke und Anker sind Bytepositionen im UTF-8-Text (0 bis Länge), wie
;; text_selection.fnl sie führt. Ein Feld schaltet den ausführlichen Textbetrieb der Engine ein (Auswahl- und
;; Bearbeitungstasten als Steuerzeichen, Vorschlag des IME) und beim Verlassen wieder aus. Ohne text-edit-Element ändert
;; sich nichts. Grenzen: kein Rollen zur Marke (macht die Formularschicht), kein Wiederherstellen; der Rückgängig-Stapel
;; gilt je Feld und Fokusaufenthalt. Ist er leer (own-history?), darf eine Anwendung Strg+Z/Strg+Y an ihre eigene
;; Geschichte geben (Editor: editor_app_documents.text-field-owns-undo?).
;;
;; Ziehen wählt Text. Ein linker Druck setzt Marke und Anker; die folgenden hold- oder drag-move-Ereignisse desselben
;; Elements ziehen die Marke nach, der Anker bleibt stehen. `:text-edit {:drag-select false}` schaltet das ab
;; (Zahlenfeld: Ziehen ändert dort den Wert).
;;
;; Eingabe und Escape geben ein einzeiliges Feld im nächsten Schritt frei (der Rückruf läuft vorher wie gewohnt), damit
;; Einzeltasten wieder wirken. Nicht in einer Modalregion und nicht mit `:keep-focus true` (Felder, in denen Eingabe
;; weiterführt: Suche). Mehrzeilige Felder (Eingabezeile der Konsole) bleiben ohnehin.
(local engine (require :engine))
(local {: focus-wishes} (require :engine_base))
(local selection (require :text_selection))
;; Farben der Marke und Markierung aus dem Thema (:caret/:selection); ohne Thema nil, dann gelten die eingebauten
;; Vorgaben.
(local widgets-theme (require :ui_widgets_theme))

(local known {:text-edit true :caret-color true :selection-color true})
(local options-known {:multiline true :max-length true :on-change true :on-submit true :drag-select true
                      :keep-focus true})
(local DEFAULT_MAX_LENGTH 65536)
(local UNDO_LIMIT 100)

(fn finite? [value]
  (and (= (type value) :number) (= value value) (<= (math.abs value) 1e12)))

(fn color? [value]
  (var fine (and (= (type value) :table) (= (length value) 4)))
  (when fine
    (each [_ part (ipairs value)]
      (when (or (not (finite? part)) (< part 0) (> part 1)) (set fine false))))
  fine)

(fn validate-options [value]
  (assert (or (= value true) (= (type value) :table)) "ui: text-edit ist true oder eine Tabelle")
  (when (= (type value) :table)
    (each [key entry (pairs value)]
      (assert (. options-known key) (.. "ui: unbekannte Textangabe " (tostring key)))
      (if (or (= key :multiline) (= key :drag-select) (= key :keep-focus))
          (assert (= (type entry) :boolean) (.. "ui: " (tostring key) " braucht einen Wahrheitswert"))
          (= key :max-length)
          (assert (and (finite? entry) (> entry 0) (= entry (math.floor entry)))
                  "ui: max-length muss eine ganze positive Zahl sein")
          (assert (= (type entry) :string) "ui: on-change und on-submit brauchen Rückrufnamen")))))

(fn validate [props]
  (when (not= props.text-edit nil) (validate-options props.text-edit))
  (when (not= props.caret-color nil) (assert (color? props.caret-color) "ui: caret-color braucht vier Zahlen von 0 bis 1"))
  (when (not= props.selection-color nil)
    (assert (color? props.selection-color) "ui: selection-color braucht vier Zahlen von 0 bis 1")))

;; Der lebende Bestand des Moduls; er gehört in engine.state, damit F5 ihn nicht verliert.
(fn shared []
  (when (not engine.state.ui-text)
    (set engine.state.ui-text {:active nil :root nil :anchor 0 :head 0 :histories {}
                                :composing false :compose-base "" :compose-at 0 :compose-length 0
                                :last-proposal nil :input false :last-step -1 :drag nil}))
  engine.state.ui-text)

(fn take-typed []
  "Getipptes dieses Schritts für genau einen Leser. Bestätigt Eingabe ein Feld in einem Dialog oder der Palette, kehrt
  der Fokus im selben Schritt zum Element darunter zurück (Skripteditor); ohne die Marke läse es dasselbe Getippte noch
  einmal und fügte das Steuerzeichen der Eingabe als Zeilenumbruch ein. Wie in Godot und Unity erreicht eine Taste, die
  ein modaler Dialog verbraucht, nichts darunter. Leser: Felder dieses Moduls und das Zellraster des Skripteditors
  (`ui_widgets_code`); beide holen Getipptes nur hierüber."
  (let [state (shared)
        step-number (engine.raw.engine_step_number)]
    (if (= state.typed-step step-number)
        ""
        (let [typed (or (engine.typed-text) "")]
          (when (> (length typed) 0) (set state.typed-step step-number))
          typed))))

(fn consume-typed []
  "Ein modaler Bereich (Dialog, Popup, Fenster) schließt in diesem Schritt: Was in diesem Schritt getippt wurde, gehört
  ihm, auch wenn sein Feld es nicht mehr gelesen hat. Im Fenster kommen Tastenflanke und Steuerzeichen der Eingabe im
  selben Schritt an (`platform.f90` legt für Return `\\n` ins Getippte); schließt der Dialog über das Tastenereignis,
  bevor sein Feld liest, kehrt der Fokus zum Skripteditor zurück und dessen Raster läse die Eingabe als Zeilenumbruch.
  Danach liefert `take-typed` in diesem Schritt nichts mehr."
  (let [state (shared)]
    (set state.typed-step (engine.raw.engine_step_number))))

(fn apply [id props routes]
  (when props.text-edit
    (set routes.edit-count (+ (or routes.edit-count 0) 1))
    (let [given (if (= props.text-edit true) {} props.text-edit)
          options {}]
      (each [key entry (pairs given)] (tset options key entry))
      (tset routes.edits id options))
    (let [given (widgets-theme.text-colors)
          caret (or props.caret-color (and given given.caret) [1 1 1 1])
          mark (or props.selection-color (and given given.selection) [0.25 0.45 0.85 0.45])]
      (engine.set-text-colors id (. caret 1) (. caret 2) (. caret 3) (. caret 4)
                              (. mark 1) (. mark 2) (. mark 3) (. mark 4)))))

;; --- Text und Marke ---

(fn text-of [id]
  (or (engine.element-text id) ""))

(fn notify [routes id callbacks which content]
  (let [options (. routes.edits id)
        name (and options (. options which))
        callback (and name (. callbacks name))]
    (when callback (callback id content))))

(fn put-caret [id head anchor]
  (engine.set-text-edit id head anchor))

(fn remember [state id content head anchor]
  "Drückt den bisherigen Stand in den Rückgängig-Stapel, bevor etwas geändert wird."
  (let [history (or (. state.histories id) [])]
    (table.insert history {:text content :caret head :anchor anchor})
    (when (> (length history) UNDO_LIMIT) (table.remove history 1))
    (tset state.histories id history)))

(fn set-text [state routes id callbacks content head anchor]
  "Setzt Text und Marke, merkt den vorigen Stand und meldet die Änderung."
  (remember state id (text-of id) state.head state.anchor)
  (engine.set-element-text id content)
  (set state.head head)
  (set state.anchor anchor)
  (put-caret id head anchor)
  (notify routes id callbacks :on-change content)
  content)

(fn replace-part [state text head anchor replacement maximum]
  "(values neuer-text neuer-kopf geändert?) – ersetzt die Auswahl oder die Stelle durch replacement."
  (let [sel (selection.text-selection head)]
    (selection.select-text sel anchor head (length text))
    (selection.replace-text-selection sel text head replacement maximum)))

;; --- Fokus und Textbetrieb ---

(fn leave [state]
  (when state.active
    (engine.clear-text-edit state.active)
    (when state.input
      (engine.set-text-input-mode 0)
      (engine.set-text-input false)
      (set state.input false))
    (set state.active nil)
    (set state.root nil)
    (set state.composing false)
    (set state.compose-length 0)
    (set state.last-proposal nil)
    (engine.clear-proposal)))

(fn begin [state id]
  "Nimmt das Feld an: Textbetrieb ein, Marke ans Ende, Rückgängig leer."
  (when (and state.active (not= state.active id)) (leave state))
  (set state.active id)
  (let [content (text-of id)
        head (length content)]
    (set state.head head)
    (set state.anchor head)
    (tset state.histories id [])
    (set state.last-proposal nil)
    (set state.composing false)
    (set state.compose-length 0)
    (set state.input true)
    ;; Eine vorgemerkte Auswahl (select-range vor dem Annehmen, etwa „ganzen Namen markieren“) gilt jetzt.
    (when (and state.pending (= (. state.pending 1) id))
      (set state.head (math.min head (. state.pending 2)))
      (set state.anchor (math.min head (. state.pending 3)))
      (set state.pending nil))
    (engine.set-text-input true)
    (engine.set-text-input-mode 1)
    (put-caret id state.head state.anchor)))

;; --- Vorschlag des IME (Vorschau im Text, unterstrichen) ---

(fn composition-start [state routes id callbacks proposal]
  "Ersten Vorschlag einsetzen; der bisherige Text bleibt als Grundlage gemerkt."
  (let [content (text-of id)
        low (math.min state.head state.anchor)
        high (math.max state.head state.anchor)
        shown (.. (content:sub 1 low) proposal (content:sub (+ high 1)))]
    (remember state id content state.head state.anchor)
    (set state.composing true)
    (set state.compose-base content)
    (set state.compose-at low)
    (set state.compose-length (length proposal))
    (engine.set-element-text id shown)
    (set state.head (+ low (length proposal)))
    (set state.anchor state.head)
    (put-caret id state.head state.head)
    (engine.set-text-composition id low (length proposal))))

(fn composition-update [state id proposal]
  "Neuer Stand des Vorschlags: die Grundlage wieder einsetzen und den neuen Vorschlag daranhängen."
  (let [base state.compose-base
        at state.compose-at
        shown (.. (base:sub 1 at) proposal (base:sub (+ at 1)))]
    (set state.compose-length (length proposal))
    (engine.set-element-text id shown)
    (set state.head (+ at (length proposal)))
    (set state.anchor state.head)
    (put-caret id state.head state.head)
    (engine.set-text-composition id at (length proposal))))

(fn composition-end [state id]
  "Nimmt den Vorschlag aus dem Text; der Stand vor ihm bleibt."
  (when state.composing
    (engine.set-element-text id state.compose-base)
    (set state.head state.compose-at)
    (set state.anchor state.compose-at)
    (put-caret id state.compose-at state.compose-at)
    (set state.composing false)
    (set state.compose-length 0)
    (engine.set-text-composition id 0 0)
    (engine.clear-proposal)
    (set state.last-proposal nil)))

;; --- Tasten ---

(fn delete-back [state routes id callbacks]
  (let [content (text-of id)]
    (if (not= state.head state.anchor)
        (let [(text head changed) (replace-part state content state.head state.anchor "" DEFAULT_MAX_LENGTH)]
          (when changed (set-text state routes id callbacks text head head)))
        (when (> state.head 0)
          (let [at (selection.char-before content state.head)
                (text head changed) (replace-part state content at state.head "" DEFAULT_MAX_LENGTH)]
            (when changed (set-text state routes id callbacks text head head)))))))

(fn delete-forward [state routes id callbacks]
  (let [content (text-of id)]
    (if (not= state.head state.anchor)
        (let [(text head changed) (replace-part state content state.head state.anchor "" DEFAULT_MAX_LENGTH)]
          (when changed (set-text state routes id callbacks text head head)))
        (when (< state.head (length content))
          (let [at (selection.char-after content state.head)
                (text head changed) (replace-part state content state.head at "" DEFAULT_MAX_LENGTH)]
            (when changed (set-text state routes id callbacks text head head)))))))

(fn move-to [state id head extend]
  (set state.head (math.max 0 (math.min head (length (text-of id)))))
  (when (not extend) (set state.anchor state.head))
  (put-caret id state.head state.anchor))

(fn insert-piece [state routes id callbacks content head anchor piece]
  (let [options (. routes.edits id)
        maximum (or (and options options.max-length) DEFAULT_MAX_LENGTH)
        (text new-head changed) (replace-part state content head anchor piece maximum)
        low (math.min head anchor)
        high (math.max head anchor)]
    (if changed (set-text state routes id callbacks text new-head new-head)
        ;; Getipptes gleich der Auswahl (vorbelegte „1“, getippt „12“): Der Text bleibt, die Auswahl aber nicht, sonst
        ;; ersetzte das nächste Zeichen sie („Gehe zu Zeile“ ergäbe 2 statt 12).
        (when (and (< low high) (= (content:sub (+ low 1) high) piece))
          (set state.head high)
          (set state.anchor high)
          (put-caret id high high)))))

(fn undo [state routes id callbacks]
  (let [history (. state.histories id)]
    (when (and history (> (length history) 0))
      (let [entry (table.remove history)]
        ;; Die Taste gehört in diesem Schritt dem Feld, auch wenn sein Stapel jetzt leer ist.
        (set state.undo-step (engine.raw.engine_step_number))
        (engine.set-element-text id entry.text)
        (set state.head entry.caret)
        (set state.anchor entry.anchor)
        (put-caret id entry.caret entry.anchor)
        (notify routes id callbacks :on-change entry.text)))))

(fn copy [state routes id callbacks cut]
  (when (not= state.head state.anchor)
    (let [content (text-of id)
          low (math.min state.head state.anchor)
          high (math.max state.head state.anchor)]
      (engine.set-clipboard-text (content:sub (+ low 1) high))
      (when cut
        (let [(text head changed) (replace-part state content high low "" DEFAULT_MAX_LENGTH)]
          (when changed
            (remember state id content high low)
            (engine.set-element-text id text)
            (set state.head head)
            (set state.anchor head)
            (put-caret id head head)
            (notify routes id callbacks :on-change text)))))))

(fn paste [state routes id callbacks multiline]
  (let [content (text-of id)
        raw (or (engine.clipboard-text) "")]
    (when (> (length raw) 0)
      (let [piece (if multiline raw (pick-values 1 (string.gsub raw "[\r\n]" " ")))]
        (insert-piece state routes id callbacks content state.head state.anchor piece)))))

(fn apply-keys [state routes id callbacks typed]
  (let [options (. routes.edits id)
        multiline (= (and options options.multiline) true)]
    ;; Ein Vorschlag, der ohne leeren Vorschlag endet, wird vor dem Getippten aus dem Text genommen.
    (when state.composing (composition-end state id))
    (var i 1)
    (while (<= i (length typed))
      (let [byte (string.byte typed i)]
        (if (>= byte 192)
            ;; UTF-8-Zeichen: Anfangsbyte und Folgebytes zusammen einsetzen.
            (let [start i]
              (set i (+ i 1))
              (while (and (<= i (length typed)) (>= (string.byte typed i) 128) (< (string.byte typed i) 192))
                (set i (+ i 1)))
              (insert-piece state routes id callbacks (text-of id) state.head state.anchor (typed:sub start (- i 1))))
            (or (< byte 32) (= byte 127))
            (do
              (if
                (= byte 8) (delete-back state routes id callbacks)
                (= byte 127) (delete-forward state routes id callbacks)
                (= byte 3) (move-to state id (selection.char-before (text-of id) state.head) false)
                (= byte 4) (move-to state id (selection.char-after (text-of id) state.head) false)
                (= byte 5) (move-to state id 0 false)
                (= byte 6) (move-to state id (length (text-of id)) false)
                (= byte 10) (if multiline
                                (insert-piece state routes id callbacks (text-of id) state.head state.anchor "\n")
                                (do (notify routes id callbacks :on-submit (text-of id))
                                    ;; Bestätigt ist bestätigt. Die Tippgeschichte endet mit der Eingabe; ein Feld, das
                                    ;; den Fokus behält, ist danach unverändert (Strg+Z geht an die Anwendung, Verlassen
                                    ;; schreibt keinen Teilstand).
                                    (when (= state.active id) (tset state.histories id []))))
                (= byte 16) (do (set state.anchor 0) (move-to state id (length (text-of id)) true))
                (= byte 17) (move-to state id (selection.char-before (text-of id) state.head) true)
                (= byte 19) (move-to state id (selection.char-after (text-of id) state.head) true)
                (= byte 20) (move-to state id (selection.word-before (text-of id) state.head) false)
                (= byte 21) (do (set state.anchor state.head) (move-to state id 0 true))
                (= byte 23) (do (set state.anchor state.head) (move-to state id (length (text-of id)) true))
                (= byte 25) (move-to state id (selection.word-after (text-of id) state.head) false)
                (= byte 27) (move-to state id (selection.word-before (text-of id) state.head) true)
                (= byte 28) (move-to state id (selection.word-after (text-of id) state.head) true)
                (= byte 18) (copy state routes id callbacks false)
                (= byte 24) (copy state routes id callbacks true)
                (= byte 22) (paste state routes id callbacks multiline)
                (= byte 26) (undo state routes id callbacks))
              (set i (+ i 1)))
            (do
              (insert-piece state routes id callbacks (text-of id) state.head state.anchor (string.char byte))
              (set i (+ i 1))))))))

;; --- Schritt und Druck ---

(fn step [root routes callbacks]
  ;; Das Feld hat den Fokus verloren und seine Wurzel läuft nicht mehr (Befehlspalette zu, Dialog entfernt): Ohne das
  ;; bliebe der Textbetrieb an, und die Maske „Text“ ließe alle Einzeltasten ruhen. Darum vor der Abfrage der Felder
  ;; dieser Wurzel und an jeder Wurzel; Fokus auf dem Feld selbst lässt es stehen.
  (let [state (shared)]
    (when (and state.release-id (not= state.release-step (engine.raw.engine_step_number)))
      (let [id state.release-id]
        (set state.release-id nil)
        ;; Hat ein Skript den Fokus seitdem ausdrücklich gesetzt (Rückruf von on-submit, Drehbuch), gilt sein Wunsch.
        (when (and (= state.release-wishes focus-wishes.count) (= id (engine.focused-element)))
          (engine.release-focus))))
    (when (and state.active (not= state.active (engine.focused-element))) (leave state)))
  (when (> (or routes.edit-count 0) 0)
    (let [state (shared)
          step-number (engine.raw.engine_step_number)]
      (when (not= routes.text-step step-number)
        (set routes.text-step step-number)
        (let [focused (engine.focused-element)]
          (if (and focused (. routes.edits focused))
              (when (not= state.active focused)
                (when state.active (leave state))
                (begin state focused)
                (set state.begin-step step-number)
                (set state.root root))
              ;; Auch ein entferntes Feld (etwa mit dem Weltleeren) gibt Textbetrieb und Vorschlag frei. Eine andere
              ;; Wurzel lässt ein Feld dieser Wurzel stehen (etwa Textfelder im Einstellungsfenster); nur die Wurzel,
              ;; die das Feld annahm, gibt es wieder frei.
              (when (and state.active (= state.root root)) (leave state)))
          ;; Nur die Wurzel, die das Feld annahm, liest Getipptes und Vorschlag; andere Wurzeln lassen es stehen.
          (when (and state.active (= state.root root) (= state.active (engine.focused-element)))
            (when (and (or (engine.key-pressed? :return) (engine.key-pressed? :kp-enter) (engine.key-pressed? :escape))
                       ;; Die Taste, mit der die Eingabe erst begann (Zahlenfeld mit :edit :double-click), beendet sie nicht.
                       (not= state.begin-step step-number)
                       (not state.composing) (not (engine.key-down? :lctrl)) (not (engine.key-down? :rctrl))
                       (not= (engine.ui-consumed) 15))
              (let [options (. routes.edits state.active)]
                (when (and options (not options.multiline) (not options.keep-focus))
                  (set state.release-id state.active)
                  (set state.release-step step-number)
                  (set state.release-wishes focus-wishes.count))))
            (let [(proposal start selected) (engine.proposed-text)]
              (when (not= proposal state.last-proposal)
                (set state.last-proposal proposal)
                (if (and proposal (> (length proposal) 0))
                    (if state.composing
                        (composition-update state state.active proposal)
                        (composition-start state routes state.active callbacks proposal))
                    (composition-end state state.active))))
            (let [typed (take-typed)]
              (when (and typed (> (length typed) 0))
                (apply-keys state routes state.active callbacks typed)))))))))

(fn press [id x y routes]
  "Setzt die Marke an den Punkt; das Feld wird dabei angenommen, wenn es noch nicht das aktive ist. Ein folgendes Ziehen
  erweitert die Auswahl, sofern das Feld drag-select nicht abgeschaltet hat."
  (let [state (shared)
        index (engine.text-index-at id x y)]
    (when (not= state.active id) (begin state id))
    (set state.head index)
    (set state.anchor index)
    (put-caret id index index)
    (let [options (. routes.edits id)]
      (if (and options (= options.drag-select false))
          (set state.drag nil)
          (do (set state.drag id)
              ;; Punkt des Drucks; die Ziehschritte liefern Pixel-Deltas (auch bei vorgetäuschter Maus).
              (set state.drag-x x)
              (set state.drag-y y))))))

(fn drag-to [id dx dy routes]
  "Zieht die Marke um das Pixel-Delta weiter und lässt den Anker stehen (Auswahl per Ziehen). Nur für das Feld, an
  dem der Druck begann, und nur solange das Feld Text annimmt."
  (let [state (shared)
        options (. routes.edits id)]
    (when (and (= state.drag id) state.active (= state.active id)
               (not (and options (= options.drag-select false))))
      (let [(_ _ scale) (engine.ui-root-surface id)
            x (+ state.drag-x (/ (or dx 0) scale))
            y (+ state.drag-y (/ (or dy 0) scale))
            index (engine.text-index-at id x y)]
        (set state.drag-x x)
        (set state.drag-y y)
        (set state.head index)
        (put-caret id state.head state.anchor)))))

(fn end-drag []
  "Beendet ein Ziehen zum Auswählen; ohne Ziehen ohne Wirkung."
  (let [state (shared)]
    (set state.drag nil)))

(fn drag-id []
  "Feld, an dem gerade gezogen wird, oder nil."
  (. (shared) :drag))

(fn select-range [id head anchor]
  "Setzt Marke und Anker eines Feldes (Bytepositionen); ist es noch nicht angenommen, gilt die Auswahl beim Annehmen
  (begin setzt sonst die Marke ans Ende). Ohne Aufruf bleibt jedes Feld, wie es war."
  (let [state (shared)]
    (if (= state.active id)
        (do (set state.head head) (set state.anchor anchor) (put-caret id head anchor))
        (set state.pending [id head anchor]))))

(fn own-history? [id]
  "Ob das Feld seit dem Annehmen etwas Eigenes zurückzunehmen hat (oder eben zurückgenommen hat). Ohne das gibt eine
  Anwendung mit eigener Geschichte Strg+Z und Strg+Y an sie weiter (Feld unverändert seit dem Fokus; Godots LineEdit
  nimmt die Taste dagegen immer selbst). Eingabe (on-submit) leert die Geschichte eines einzeiligen Felds."
  (let [state (shared)
        history (. state.histories id)]
    (or (and history (> (length history) 0))
        ;; Die Taste kann als Zeichen und als Kürzel in benachbarten Schritten ankommen: ein Schritt Spielraum.
        (and state.undo-step (>= state.undo-step (- (engine.raw.engine_step_number) 1))))))

(fn selection-of [id]
  "(values Marke Anker) in Bytepositionen, wenn das Feld gerade Text annimmt, sonst nil."
  (let [state (shared)]
    (when (and state.active (= state.active id))
      (values state.head state.anchor))))

{: known : validate : apply : step : take-typed : consume-typed : press : drag-to : end-drag : drag-id : select-range : selection-of : own-history?}
