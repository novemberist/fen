;; Verweise im Inspektor: Felder, die eine andere Entity oder Marke der Szene meinen.
;; Eine Angabe am Feld entscheidet: Art entity (ein Ziel, etwa parent, navigation.keep, Npc.goal) oder list mit items
;; entity (mehrere in Folge, etwa Npc.waypoints). Die Datei behält ihr Format (Kennungen, Listen mit Komma).
;;
;; Ein Feld der Art entity zeigt den Namen des Ziels mit Kennung („Ziel (target)“), ein verschwundenes Ziel als
;; „⚠ p9 (fehlt)“ an der Zeile; rechts im Feld stehen ▾ (Auswahl der Entities und Marken der Szene, durchsuchbar, wie
;; im Szenenbaum) und die Pipette (Klick in die Szenenansicht). Tippen bleibt: eine Kennung, der Name einer Entity
;; (eindeutig) oder das Gezeigte; leer nimmt das Feld heraus. Eine Liste zeigt jeden Eintrag als eigene Zeile mit
;; ↑ ↓ ✕ und darunter ein Feld mit ▾ und Pipette zum Hinzufügen. Jede Änderung ist ein Befehl (die ganze Liste),
;; also ein Schritt der Geschichte. Gebaut und gelegt aus ui_widgets_editor (make-row, place-row, show-value);
;; Wähler und Pipette öffnet die Anwendung über den Rückruf :on-reference des Inspektors (Inspektor Zeile Weg),
;; Weg :menu oder :pipette.
;;
;;   (refs.display row value)          ; Text des Felds und ob das Ziel fehlt
;;   (refs.resolve row text)           ; :same, :clear oder :key mit der Kennung (sonst der Text, das Dokument prüft)
;;   (refs.items-of row value)         ; Einträge einer Liste, wie sie in der Datei stehen (auch fehlende)
;;   (refs.choose row key)             ; die Wahl aus Menü, Pipette oder Ziehen: setzt das Ziel oder hängt an
(local {: t} (require :lang))
(local engine (require :engine))
(local basic (require :ui_widgets_basic))
(local form (require :ui_widgets_form))
(local metrics (require :ui_metrics))
(local model (require :ui_widgets_editor_model))

;; Ein Zug, den Escape beendet, gehört Escape allein. Der Schritt des Inspektors läuft vor
;; dem der Szene (ui.step vor editor_scene.step); die Szene sähe Escape sonst im selben Schritt noch gedrückt und höbe die
;; Auswahl auf oder ginge im Isoliermodus eine Ebene hinaus. Die Sperre gilt nur für denselben Schritt.
(var escape-step nil)

;; Mitrollen beim Ziehen am Rand des Inspektors (wie Godot und Unity): Steht der Zeiger im
;; Randstreifen über oder unter dem Rollbereich, rollt der Inspektor in diesem Schritt. Die Engine begrenzt den Versatz
;; auf den Inhalt; die Bildlaufleiste folgt in ihrem Schritt.
(local SCROLL-EDGE 22)
(local SCROLL-STEP 8)

(fn kind-of [row] (and row row.kind))
(fn list? [row] (= (kind-of row) :entities))
(fn single? [row] (= (kind-of row) :entity))
(fn reference-row? [row] (or (list? row) (single? row)))

(fn data-of [row] (and row row.doc row.doc.data))

(fn component-of [row]
  "Die gelesene Komponente der Zeile (Vorkommen beachtet); nil am Kind einer Vorlage (dort steht die Zeile override)."
  (let [data (data-of row)
        (block inner) (if (and data row.unit) (model.block-of data row.unit) nil)]
    (when (and block (not inner))
      (var seen 0)
      (var found nil)
      (each [_ component (ipairs (or block.components [])) &until found]
        (when (= (tostring component.name) (tostring row.component))
          (set seen (+ seen 1))
          (when (= seen (or row.occurrence 1)) (set found component))))
      found)))

(fn raw-text [row]
  "Der Text des Felds, wie er in der Datei steht (auch ein Verweis, den der Leser abgelehnt hat), oder nil."
  (model.field-text (component-of row) row.name))

(fn split [text]
  (let [items []]
    (each [part (string.gmatch (or text "") "[^,]+")]
      (let [trimmed (part:match "^%s*(.-)%s*$")]
        (when (not= trimmed "") (table.insert items trimmed))))
    items))

(fn unique-named [data name]
  "Die Kennung der einen Entity der Datei mit diesem Namen; dazu die Zahl der Entities mit dem Namen."
  (var found nil)
  (var count 0)
  (each [_ block (ipairs (or (and data data.entities) []))]
    (when (and block.id (= block.name name))
      (set count (+ count 1))
      (set found block.key)))
  (values (when (= count 1) found) count))

(fn target [data key known?]
  "(values Name bekannt?) zu einer Kennung: ein Block der Datei, ein Knoten einer glb (@Name) oder ein Kind einer
  Vorlage (Pfad mit /), die known? des Aufrufers prüft (der Szenenbaum kennt sie; ohne known? gelten sie), oder ein
  eindeutiger Name (eine Liste von Verweisen darf Namen nennen)."
  (if (or (not= (type key) :string) (= key "")) (values nil false)
      (or (= (key:sub 1 1) "@") (key:find "/" 1 true))
      (values (if (= (key:sub 1 1) "@") (key:sub 2) (or (key:match "([^/]+)$") key))
              (if known? (= true (known? key)) true))
      (let [block (and data data.by-key (. data.by-key key))]
        (if block (values (if (and block.name (not= block.name "")) block.name key) true)
            (unique-named data key) (values key true)
            (values key false)))))

(fn key-text [data key known?]
  "Was eine Zeile für eine Kennung zeigt: „Name (kennung)“, die Kennung allein, wenn sie der Name ist, oder
  „⚠ kennung (fehlt)“. Dazu, ob das Ziel fehlt."
  (let [(label known) (target data key known?)]
    (if (not label) (values "" false)
        (not known) (values (t :w.editor.entity_missing {:id key}) true)
        (= label key) (values key false)
        (values (t :w.editor.entity_named {:name label :id key}) false))))

(fn known-of [row] (and row row.record row.record.reference-known?))

(fn items-of [row value]
  "Die Einträge einer Liste, wie sie in der Datei stehen (der Leser nimmt unbekannte aus den Werten, die Zeile zeigt
  sie trotzdem, damit man sie sieht und entfernen kann); sonst die Werte."
  (let [raw (raw-text row)]
    (if raw (split raw)
        (= (type value) :table) (icollect [_ item (ipairs value)] item)
        (= (type value) :string) (split value)
        [])))

(fn shown [row value]
  "Was eine Verweiszeile zeigt und vergleicht: bei einer Liste die Einträge der Datei (der Wert eines Ziels, das der
  Leser abgelehnt hat, ist schon der Text: documents.value-at fällt auf ihn zurück)."
  (if (list? row) (items-of row value) value))

(fn display [row value]
  "(values Text fehlt?) eines Felds der Art entity."
  (key-text (data-of row) value (known-of row)))

(fn resolve-one [row text]
  "Deutet einen getippten Verweis: :same (unverändert gezeigt), :clear (leer), :self, :ambiguous (mit Grund) oder :key
  und die Kennung. Erkannt werden die Kennung, der eindeutige Name einer Entity der Datei (vor der Klammer: „Tor (p2)“
  ist zuerst ein Name), das Gezeigte „Name (kennung)“, @Knoten und Pfade; alles andere geht als Text an das Dokument
  (es nennt den Grund)."
  (let [text (-> (tostring (or text "")) (: :match "^%s*(.-)%s*$"))
        data (data-of row)
        by-key (or (and data data.by-key) {})
        (named count) (unique-named data text)
        inner (text:match "%(([^()]+)%)$")
        key (if (. by-key text) text
                named named
                (> count 1) nil
                (and inner (. by-key inner)) inner
                text)]
    (if (= text "") :clear
        (and row.shown-text (= text row.shown-text)) :same
        (and (not key) (> count 1)) (values :ambiguous nil (t :w.editor.entity_ambiguous {:name text :n count}))
        (= key row.unit) (values :self nil (t :w.editor.entity_self))
        (values :key key))))

(fn resolve [row text] (resolve-one row text))

;;; Liste: Einträge ändern (je ein Befehl über die ganze Liste)

(fn write-list [row items]
  "Schreibt die Liste als einen Befehl; eine leere nimmt das Feld heraus (Zurücksetzen)."
  (if (= (length items) 0) (row.resetter) (row.writer items)))

(fn current-items [row]
  (items-of row (and row.bind ((. (require :ui_bind) :value-of) row.bind))))

(fn list-add [row key]
  (let [items (current-items row)]
    (table.insert items key)
    (write-list row items)))

(fn list-remove [row index]
  (let [items (current-items row)]
    (when (. items index)
      (table.remove items index)
      (write-list row items))))

(fn list-move [row index delta]
  (let [items (current-items row)
        other (+ index delta)]
    (when (and (. items index) (. items other))
      (let [a (. items index)]
        (tset items index (. items other))
        (tset items other a))
      (write-list row items))))

(fn report [row reason]
  "Zeigt einen Grund im Status des Inspektors (wie ein abgelehnter Verweis)."
  (set row.error reason)
  (let [record row.record]
    (when (and record record.status (engine.element? record.status.root))
      (basic.set-text record.status (or reason "")))))

(fn choose [row key]
  "Die Wahl aus Menü, Pipette oder Ziehen: ein Ziel setzt das Feld, eine Liste hängt den Eintrag an. Liefert das
  Ergebnis des Schreibens."
  (if (list? row) (list-add row key)
      (single? row) (row.writer key)
      nil))

(fn submit [row text]
  "Getipptes in einem Feld der Art entity (Eingabe) oder im Feld unter einer Liste; dort auch mehrere mit Komma (alle
  in einem Befehl, oder keiner, wenn einer abgelehnt wird)."
  (if (single? row)
      (let [(how key reason) (resolve-one row text)]
        (if (= how :same) (do (form.set-text row.widget row.shown-text {}) nil)
            (or (= how :ambiguous) (= how :self)) (report row reason)
            (= how :clear) (row.resetter)
            (row.writer key)))
      (list? row)
      (let [keys []]
        (var problem nil)
        (each [part (string.gmatch (tostring (or text "")) "[^,]+") &until problem]
          (let [(how key reason) (resolve-one row part)]
            (if (or (= how :ambiguous) (= how :self)) (set problem reason)
                (= how :key) (table.insert keys key))))
        (if problem (report row problem)
            (= (length keys) 0) nil
            (let [items (current-items row)]
              (each [_ key (ipairs keys)] (table.insert items key))
              (let [(units why) (write-list row items)]
                (when units (form.set-text row.widget "" {}))
                (values units why)))))
      nil))

;;; Elemente

(fn button-size [] (metrics.get :field-height))

(fn flat-button [record parent symbol name hint]
  (let [button (basic.button {:parent parent :rect [0 0 (button-size) (button-size)] :text "" :symbol symbol
                              :symbol-size (metrics.get :icon-size-small) :on-click name})
        flat (engine.style-role :button-flat)]
    (when flat (engine.set-element-style button.root flat))
    (basic.hint button hint)
    button))

(fn open-callback [row how]
  (fn [_button _action]
    (let [record row.record
          callback (and record record.on-reference record.callbacks (. record.callbacks record.on-reference))]
      (when callback (callback record row how)))))

(fn add-tools [row record parent]
  "▾ (Auswahl) und Pipette rechts im Feld; Rückrufe in row.ref-callbacks."
  (let [menu-name (.. row.change-name ".ref-menu")
        pipette-name (.. row.change-name ".ref-pipette")]
    (set row.ref-menu (flat-button record parent "chevron-down" menu-name (t :w.editor.entity_choose)))
    (set row.ref-pipette (flat-button record parent "pipette" pipette-name (t :w.editor.entity_pipette)))
    (tset row.ref-callbacks menu-name (open-callback row :menu))
    (tset row.ref-callbacks pipette-name (open-callback row :pipette))))

(fn item-line [row record parent index]
  (let [base (.. row.change-name ".ref" index)
        label (basic.label {:parent parent :rect [0 0 1 1] :text "" :role :body :elide true
                            :font record.font :size record.size})
        line {:label label
              :up (flat-button record parent "arrow-up" (.. base ".up") (t :w.editor.entity_up))
              :down (flat-button record parent "arrow-down" (.. base ".down") (t :w.editor.entity_down))
              :remove (flat-button record parent "window-close" (.. base ".remove") (t :w.editor.entity_remove))}]
    ;; Umordnen durch Ziehen (editor-small-17): die Beschriftung nimmt den Zug an (handle-drag).
    (engine.set-element-pointer label.root {:hit true :drag true :cursor :move})
    (tset row.ref-callbacks (.. base ".up") (fn [_button _action] (list-move row index -1)))
    (tset row.ref-callbacks (.. base ".down") (fn [_button _action] (list-move row index 1)))
    (tset row.ref-callbacks (.. base ".remove") (fn [_button _action] (list-remove row index)))
    line))

(fn build [row record]
  "Legt die Werkzeuge einer Verweiszeile an (nach dem Feld, vor dem Anzeigen): bei einer Liste je Eintrag eine Zeile."
  (let [parent (or record.body record.root)]
    (set row.ref-callbacks {})
    (set row.ref-lines [])
    (add-tools row record parent)
    (when (list? row)
      (let [items (current-items row)]
        (each [index _ (ipairs items)]
          (table.insert row.ref-lines (item-line row record parent index)))))
    row))

(fn remove [row]
  (each [_ line (ipairs (or row.ref-lines []))]
    (each [_ part (ipairs [line.label line.up line.down line.remove])]
      (when (and part part.root (engine.element? part.root)) (engine.remove-element part.root))))
  (each [_ part (ipairs [row.ref-menu row.ref-pipette])]
    (when (and part part.root (engine.element? part.root)) (engine.remove-element part.root)))
  (set row.ref-lines [])
  (set row.ref-menu nil)
  (set row.ref-pipette nil))

(fn line-gap [] (metrics.get :gap-small))

(fn list-height [count]
  "Höhe einer Liste von Verweisen: eine Zeile je Eintrag und das Feld zum Hinzufügen darunter."
  (+ (* (+ count 1) (metrics.get :field-height)) (* count (line-gap))))

(fn place [row x y w h]
  "Legt Feld, Knöpfe und Einträge in das Rechteck des Felds (x y w h); bei einer Liste stehen die Einträge oben, das
  Feld unten."
  (let [size (button-size)
        gap (line-gap)
        field-y (if (list? row) (- (+ y h) size) y)
        field-w (math.max 1 (- w size size))]
    (form.set-rect row.widget x field-y field-w size)
    (when row.ref-menu (basic.set-rect row.ref-menu (+ x field-w) field-y size size))
    (when row.ref-pipette (basic.set-rect row.ref-pipette (+ x field-w size) field-y size size))
    (each [index line (ipairs (or row.ref-lines []))]
      (let [ly (+ y (* (- index 1) (+ size gap)))
            label-w (math.max 1 (- w (* 3 size)))]
        (basic.set-rect line.label x ly label-w size)
        (basic.set-rect line.up (+ x label-w) ly size size)
        (basic.set-rect line.down (+ x label-w size) ly size size)
        (basic.set-rect line.remove (+ x label-w size size) ly size size)))))

(fn show [row value]
  "Zeigt den Wert: ein Ziel als Text im Feld, eine Liste als Einträge (Name, fehlende mit ⚠). Hat die Liste eine andere
  Länge als die gebauten Zeilen, baut der Inspektor im nächsten Schritt neu (layout-stale wie bei Tags)."
  (if (list? row)
      (let [items (items-of row value)
            data (data-of row)]
        (var missing nil)
        (each [index line (ipairs (or row.ref-lines []))]
          (let [key (. items index)
                (text gone) (key-text data key (known-of row))]
            (when (and gone (not missing)) (set missing key))
            (basic.set-text line.label (or text ""))
            (basic.hint line.label (or key ""))
            (engine.set-element-hidden line.up.root (= index 1))
            (engine.set-element-hidden line.down.root (= index (length items)))))
        (set row.ref-missing missing)
        (when (and row.record (not= (length items) (length (or row.ref-lines []))))
          (set row.record.layout-stale true)))
      (let [(text gone) (display row value)]
        (set row.shown-text text)
        (set row.ref-missing (and gone value))
        (form.set-text row.widget text {})
        text)))

;;; Umordnen durch Ziehen (editor-small-17; wie die Listen im Inspektor von Godot, Unity und Unreal)

(fn list-place [row from to]
  "Setzt den Eintrag from an die Lücke to (1 vor dem ersten, Zahl der Einträge + 1 hinter dem letzten); ein Befehl.
  Liefert nil, wenn sich die Folge nicht ändert."
  (let [items (current-items row)]
    (when (and (. items from) (not= to from) (not= to (+ from 1)) (>= to 1) (<= to (+ (length items) 1)))
      (let [item (table.remove items from)]
        (table.insert items (if (> to from) (- to 1) to) item)
        (write-list row items)))))

(fn within? [element root]
  (var current element)
  (var found false)
  (for [_ 1 64 &until (or found (not current))]
    (if (= current root) (set found true) (set current (engine.element-parent current))))
  found)

(fn line-of [record target]
  "Liste und Nummer des Eintrags, dessen Beschriftung den Treffer enthält."
  (var found nil)
  (each [_ row (ipairs (or record.rows [])) &until found]
    (when (list? row)
      (each [index line (ipairs (or row.ref-lines [])) &until found]
        (when (and line.label (engine.element? line.label.root) (within? target line.label.root))
          (set found [row index])))))
  (when found (values (. found 1) (. found 2))))

(fn gap-at [record row py]
  "Die Lücke unter dem Zeiger (1 bis Zahl der Einträge + 1) oder nil, wenn er neben der Liste steht. Nur im sichtbaren
  Rollbereich des Inspektors: Nach dem Mitrollen liegen Einträge oberhalb oder unterhalb abgeschnitten, und ein Zeiger
  über dem Kopf des Inspektors träfe sonst ihre Lücken."
  (let [lines (or row.ref-lines [])
        first (. lines 1)
        viewport record.viewport
        visible? (if (and viewport (engine.element? viewport))
                     (let [(_ vy _ vh) (engine.element-rect viewport)] (and (>= py vy) (<= py (+ vy vh))))
                     true)]
    (when (and visible? first (engine.element? first.label.root))
      (let [(x top) (engine.element-rect first.label.root)
            (fx fy fw fh) (engine.element-rect row.widget.root)
            (px) ((. (require :ui_pointer_units) :pointer-in-units))
            size (button-size)]
        (when (and (>= px x) (< px (+ fx fw (* 2 size))) (>= py (- top size)) (< py (+ fy fh)))
          (+ 1 (accumulate [count 0 _ line (ipairs lines)]
                 (let [(_ ly _ lh) (engine.element-rect line.label.root)]
                   (if (< (+ ly (* 0.5 lh)) py) (+ count 1) count)))))))))

(fn drop-elements [drag]
  (each [_ element (ipairs [drag.ghost-box drag.mark])]
    (when (and element (engine.element? element)) (engine.remove-element element)))
  (when (and drag.ghost drag.ghost.root (engine.element? drag.ghost.root)) (engine.remove-element drag.ghost.root)))

(fn start-drag [record row index]
  "Beginnt den Zug eines Eintrags: Ziehbild (der Name des Eintrags auf einer Fläche der Rolle :selection am Zeiger)
  und Linie der Lücke (Rolle :tab-mark wie beim Umordnen im Szenenbaum); beide durchlässig."
  (let [ui (require :ui)
        line (. row.ref-lines index)
        (_ _ w h) (engine.element-rect line.label.root)
        text (. (current-items row) index)
        under (fn [id style]
                (ui.build-under [:box {:id (.. row.change-name id) :style style :hidden true :pointer {:ignore true}}]
                                {:parent record.root}))
        ghost-box (under ".drag-ghost" :selection)
        mark (under ".drag-mark" :tab-mark)
        ghost (basic.label {:parent record.root :rect [0 0 w h] :text (key-text (data-of row) text (known-of row))
                            :role :body :elide true :font record.font :size record.size})]
    (engine.set-element-hidden ghost.root true)
    (set record.ref-drag {: row :from index :item text : ghost : ghost-box : mark :gap nil})))

(fn auto-scroll [record px py]
  "Rollt den Inspektor, solange der Zeiger im Randstreifen seines Rollbereichs steht (oben hinauf, unten hinab); sonst
  nichts. Ohne Rollbereich oder außerhalb seiner Breite nichts."
  (let [viewport record.viewport]
    (when (and viewport (engine.element? viewport))
      (let [(vx vy vw vh) (engine.element-rect viewport)]
        (when (and (>= px vx) (<= px (+ vx vw)) (>= py vy) (<= py (+ vy vh)))
          (let [now (engine.element-scroll-y viewport)
                top (- py vy)
                bottom (- (+ vy vh) py)]
            (if (and (>= top 0) (< top SCROLL-EDGE))
                (engine.set-element-scroll viewport 0 (math.max 0 (- now SCROLL-STEP)))
                (and (>= bottom 0) (< bottom SCROLL-EDGE))
                (engine.set-element-scroll viewport 0 (+ now SCROLL-STEP)))))))))

(fn follow-drag [record]
  "Führt Ziehbild und Linie mit dem Zeiger; merkt die Lücke und rollt am Rand des Inspektors mit."
  (let [drag record.ref-drag
        row drag.row
        (px py) ((. (require :ui_pointer_units) :pointer-in-units))
        _ (auto-scroll record px py)
        gap (gap-at record row py)
        lines row.ref-lines
        (lx ly lw lh) (engine.element-rect (. lines 1 :label :root))
        line (metrics.get :tab-mark-height)
        pad (metrics.get :gap-small)
        gx (+ px (* 2 pad))
        gy (+ py pad)]
    (set drag.gap gap)
    (engine.set-element-rect drag.ghost-box gx gy (+ lw (* 2 pad)) lh)
    (basic.set-rect drag.ghost (+ gx pad) gy lw lh)
    (engine.set-element-hidden drag.ghost-box false)
    (engine.set-element-hidden drag.ghost.root false)
    (engine.raise-element drag.ghost-box)
    (engine.raise-element drag.ghost.root)
    (if (and gap (not= gap drag.from) (not= gap (+ drag.from 1)))
        (let [(_ gy2 _ gh) (engine.element-rect (. lines (math.min gap (length lines)) :label :root))
              y (if (> gap (length lines)) (+ gy2 gh (* 0.5 (line-gap))) (- gy2 (* 0.5 (line-gap))))]
          (engine.set-element-rect drag.mark lx (- y (* 0.5 line)) (+ lw (* 3 (button-size))) line)
          (engine.set-element-hidden drag.mark false)
          (engine.raise-element drag.mark))
        (engine.set-element-hidden drag.mark true))))

(fn drag-alive? [record]
  "Ob die Zeilen des Zugs noch leben und zu sehen sind (Neubau des Inspektors, anderer Reiter)."
  (let [lines record.ref-drag.row.ref-lines
        first (and lines (. lines 1))]
    (and first (engine.element? first.label.root) (not (engine.element-hidden? record.root)))))

(fn end-drag [record apply?]
  (let [drag record.ref-drag]
    ;; Die Lücke gilt am Ort des Loslassens, nicht im letzten Schritt davor.
    (when (and apply? (drag-alive? record))
      (let [(_ py) ((. (require :ui_pointer_units) :pointer-in-units))]
        (set drag.gap (gap-at record drag.row py))))
    (set record.ref-drag nil)
    (drop-elements drag)
    ;; Nur, wenn die Liste noch dieselbe ist: Ein Strg+Z im Zug kann sie bei gleicher Länge ändern.
    (when (and apply? drag.gap (= (. (current-items drag.row) drag.from) drag.item))
      (list-place drag.row drag.from drag.gap))))

(fn handle-drag [record]
  "Je Schritt aus dem Inspektor: Ein Zug an der Beschriftung eines Eintrags ordnet die Liste um (Loslassen über einer
  Lücke der Liste; daneben oder mit Escape nichts). Liefert, ob ein Zug läuft."
  (when (and record.ref-drag (not (drag-alive? record))) (end-drag record false))
  ;; Escape vor den Abschlussereignissen: Treffen Loslassen und Escape im selben Schritt ein,
  ;; bricht Escape ab; sonst schriebe das Loslassen die Lücke, und die Szene läse Escape noch einmal (Auswahl,
  ;; Isoliermodus).
  (when (and record.ref-drag (engine.key-pressed? :escape))
    (set escape-step (engine.raw.engine_step_number))
    (end-drag record false))
  (for [index 1 (engine.ui-event-count)]
    (let [(kind target _related button) (engine.ui-event index)]
      (case kind
        :drag-start (when (and target (not record.ref-drag) (or (= button 1) (= button 0)))
                      (let [(row line) (line-of record target)]
                        (when row (start-drag record row line))))
        :release (when (and record.ref-drag (= button 1)) (end-drag record true))
        :drag-end (when record.ref-drag (end-drag record true))
        :cancel (when record.ref-drag (end-drag record false))
        _ nil)))
  (when record.ref-drag
    (let [alive? (drag-alive? record)]
      (if (not alive?)
          (end-drag record false)
          (follow-drag record))))
  (not= nil record.ref-drag))

(fn escape-taken? []
  "Ob ein Zug einer Verweisliste in diesem Schritt Escape verbraucht hat: dann bricht Escape nur den Zug ab
  (editor_scene.step hebt weder die Auswahl auf noch geht es im Isoliermodus eine Ebene hinaus)."
  (= escape-step (engine.raw.engine_step_number)))

(fn install [row callbacks]
  (each [name callback (pairs (or row.ref-callbacks {}))] (tset callbacks name callback)))

(fn uninstall [row callbacks]
  (each [name _ (pairs (or row.ref-callbacks {}))] (tset callbacks name nil)))

(fn row-under [record px py]
  "Die Verweiszeile des Inspektors unter dem Zeiger (Ablegen aus dem Szenenbaum), sonst nil."
  (accumulate [found nil _ row (ipairs (or (and record record.rows) [])) &until found]
    (when (and (reference-row? row) row.widget row.widget.root (engine.element? row.widget.root))
      (let [(x y w h) (engine.element-rect row.widget.root)
            (lx ly) (engine.element-rect (. row.label :root))
            top (math.min y ly)]
        (when (and (>= px lx) (< px (+ x w (* 2 (button-size)))) (>= py top) (< py (+ y h))) row)))))

{: reference-row? : list? : single? : display : resolve : items-of : shown : choose : submit : build : remove : place
 : show : install : uninstall : list-height : list-add : list-remove : list-move : list-place : handle-drag : row-under
 : raw-text : key-text : escape-taken?}
