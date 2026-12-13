;; Formulare auf der Werkzeugschicht, den Grundelementen und dem Popup- und Menügerüst. Dieses Modul baut die Felder,
;; den Regler und das Suchfeld und führt den gemeinsamen Wächter; ui_widgets_form_value.fnl baut Farbeingabe, XY-Fläche
;; und Kurveneditor und meldet seine Händler hier an.
;;
;;   (form.add-root :haupt root routes)                  ; Wächter :form (und :basic für Popup-Knöpfe)
;;   (local feld (form.text-field {:parent root :rect [20 20 240 32] :text "" :placeholder "Name"
;;                                 :on-change "feld-geaendert" :on-submit "fertig"}))
;;   (local zahl (form.number {:parent root :rect [20 60 160 32] :value 1 :min 0 :max 10 :step 0.5}))
;;   (local regler (form.slider {:parent root :rect [20 100 220 24] :value 0.4 :on-change "wert"}))
;;   ;; je Schritt einmal am Ende: (ui.step callbacks)
;;
;; Rückrufe sind Namen: (callback eintrag wert) aus der Tabelle, die ui.step bekommt (F5). Der Wert ist Text,
;; Zahl, Kennung der Auswahl oder (bei der XY-Fläche) x und y; bei der Kurve das Modell. Escape stellt ein Feld auf
;; den Stand beim Fokussieren zurück, Eingabe übernimmt (Zahlenfeld, Textfeld mit :on-submit).
;;
;; Schrift: Ein Feld ohne eigenes :font nimmt die Schrift seiner Textrolle, also die Textschrift des Themas (die
;; eingebaute Schrift 0 kennt keine „…“). Code-Felder (Konsole, Skripteditor, Zellraster) geben `fonts.mono` ausdrücklich an und bleiben mono.
(local {: t} (require :lang))
(local engine (require :engine))
(local widgets-theme (require :ui_widgets_theme))
(local text-edit (require :ui_text))
(local ui (require :ui))
(local widgets (require :ui_widgets))
(local menus (require :ui_widgets_menus))
(local model (require :ui_widgets_form_model))
(local number-codec (require :number_codec))
(local text-search (require :text_search))
(local bit (require :bit))
(local actions (require :actions))

(local KEY-ESCAPE 41)
(local KEY-RETURN 40)
(local KEY-SPACE 44)
(local KEY-LEFT 80)
(local KEY-RIGHT 79)
(local KEY-UP 82)
(local KEY-DOWN 81)
(local KEY-HOME 74)
(local KEY-END 77)
(local KEY-DELETE 76)
(local KEY-BACKSPACE 42)
(local DEFAULT-AREA [1280 720])
;; Die Schrittknöpfe des Zahlenfelds ändern beim Klick genau einen Schritt. Erst nach dieser Verzögerung
;; wiederholen sie, danach in gleichmäßigem Takt (Zahlen in Schritten der Spiellogik, 1/60 s).
(local HOLD-DELAY 21)
(local HOLD-INTERVAL 4)
;; Ziehen über dem Wert: ein Schritt je acht Bildpunkte (gedämpft); Umschalt fein, Strg grob.
(local DRAG-PIXELS 8)
;; Breite der Pfeilzone links im Zahlenfeld (22 Bildpunkte, links − und rechts +).
(local ARROW-ZONE 22)
;; Zahlenfelder wie Godot: :arrows :spin zeigt ▴▾ übereinander in einer Spalte von :number-spin-width
;; am rechten Feldrand, nur unter dem Zeiger oder mit Fokus; :arrows :bar (voller Bereich) statt Pfeilen eine Leiste mit
;; Füllstand am unteren Rand. SPIN-REACH: so weit reicht der Treffer der Pfeile links über ihre Spalte in den Wert
;; (das Bild bleibt gleich); BAR-HEIGHT und BAR-INSET: Höhe der Leiste und ihr Abstand zu Rand und Unterkante, dp.
(local SPIN-REACH 3)
(local BAR-HEIGHT 2)
(local BAR-INSET 3)
;; Ein Zahlenfeld ohne eigene Grenzen nimmt höchstens diesen Betrag an. Das Schema des Felds geht vor; ohne Angabe
;; ist 1e9 die Obergrenze (bei Lagen in Metern und Größen weit über allem, was die Engine braucht). Sonst schriebe
;; „1e40“ einen Wert, den die Szene als float32 nicht trägt, und „1e39“ machte den Kamera-Fokus unendlich.
(local NUMBER-LIMIT 1e9)

(fn number-limits [low high]
  "(values low high) eines Zahlenfelds: die Grenzen des Schemas, sonst die Vorgabe-Obergrenze."
  (values (or low (- NUMBER-LIMIT)) (or high NUMBER-LIMIT)))

(fn shift? []
  (let [mods (or (actions.modifiers) 0)]
    (= 2 (bit.band mods 2))))

(fn ctrl? []
  (let [mods (or (actions.modifiers) 0)]
    (= 1 (bit.band mods 1))))

;; Fennel kennt kein cond; dieses Makro schreibt eine Bedingungsfolge als verschachteltes if (nur Übersetzung).
(macro cond [...]
  ;; Ohne table.unpack: Der Übersetzer läuft je nach Umgebung unter Lua 5.1 oder 5.4; table.unpack fehlt dort, wo
  ;; nur unpack vorhanden ist (im headless-Lauf gefunden).
  (let [forms [...]]
    (fn build [index]
      (if (> index (length forms))
          nil
          (if (= (- (length forms) index) 0)
              (. forms index)
              `(if ,(. forms index) ,(. forms (+ index 1)) ,(build (+ index 2))))))
    (build 1)))


(local metrics (require :ui_metrics))

(fn scroll-bar-width [] (metrics.get :scrollbar-width))

;; Händler je Art, die ui_widgets_form_value anmeldet (:color :xy :curve); je Schritt einmal aufgerufen.
(local handlers {})
(local submits {})
(local advances [])

(fn store []
  "Zustand der Formulare in engine.state (F5): Einträge, Zuordnung Element → Eintrag, Schrittnummer."
  (when (not engine.state.ui-widgets-form)
    (set engine.state.ui-widgets-form {:records [] :by-element {} :step -1 :counter 0}))
  engine.state.ui-widgets-form)

(fn add-handler [kind handle]
  "Meldet den Ereignisweg einer Widgetart an (Farbeingabe, XY-Fläche, Kurveneditor)."
  (tset handlers kind handle))

(fn add-submit [kind handle]
  "Meldet die Übernahme einer Eingabetaste für eine Widgetart an (Farbeingabe deutet Hex)."
  (tset submits kind handle))

(fn add-advance [handle]
  "Meldet eine Arbeit je Schritt an (etwa das Rollen der Marke ins Bild)."
  (table.insert advances handle))

(fn routes-under [parent]
  "Die Routen der Wurzel über parent: Textfelder melden sich dort an, wo ui.step sie liest."
  (var current parent)
  (var top parent)
  (for [_ 1 (engine.element-count) &until (not current)]
    (set top current)
    (set current (engine.element-parent current)))
  (let [entry (and top (widgets.entry-of-root top))]
    (or (and entry entry.routes) {:shortcuts {} :edits {}})))

(fn next-counter []
  (let [state (store)]
    (set state.counter (+ state.counter 1))
    state.counter))

(fn next-prefix [kind]
  "Fortlaufendes Präfix einer Widgetart (wiederholbar, ohne Zufall oder Uhr)."
  (.. (tostring (or kind :widget)) "-" (tostring (next-counter))))

(fn unit-scale []
  (if (= (engine.ui-units) :dp) (engine.ui-scale) 1))

(fn rounded [value]
  (math.floor (+ 0.5 value)))

(fn rect-of [id]
  (engine.element-rect id))

(fn set-place [id x y w h]
  (engine.set-element-rect id x y w h))

(fn inside? [element root]
  (var current element)
  (var belongs false)
  (for [_ 1 (engine.element-count) &until (or belongs (not current))]
    (if (= current root) (set belongs true) (set current (engine.element-parent current))))
  belongs)

(fn remember [kind prefix instance]
  "Trägt einen Eintrag ein und ordnet seine Elemente zu."
  (let [state (store)
        record {:kind kind :prefix prefix :enabled true}]
    (each [key value (pairs instance)] (tset record key value))
    (table.insert state.records record)
    (each [id _ (pairs (or record.elements {}))]
      (when (engine.element? id) (tset state.by-element id record)))
    record))

(fn focus-takes-delete? []
  "Ob das Fokusziel ein Widget ist, das Entf und Rücktaste selbst nimmt (Eintrag mit :takes-delete, etwa die
  Zeitleiste). Dann ruht ein Kürzel der Anwendung auf derselben Taste (Godot, Unity: die Taste gehört dem Bereich mit
  dem Fokus); Entf an einer Marke löste sonst zusätzlich „Löschen“ der Szene aus."
  (let [focused (engine.focused-element)
        record (and focused (. (store) :by-element focused))]
    (and record (engine.element? record.root) (= record.takes-delete true))))

(fn store-record [kind prefix instance]
  "Trägt einen Eintrag aus einem anderen Modul ein (Wert-Widgets)."
  (remember kind prefix instance))

(fn drop-callbacks [record]
  "Nimmt die Brücken eines toten Eintrags aus der Rückruftabelle (sonst wüchse sie mit jedem Neubau). Abgemeldet
  werden nur die eigenen Namen: record.bridges nennt weitere, die ein Widget selbst eingetragen hat (etwa die Knöpfe
  der Knotenfläche); fremde Einträge bleiben stehen."
  (let [callbacks record.callbacks]
    (when callbacks
      (each [_ suffix (ipairs [".change" ".submit" ".waehlen"])]
        (tset callbacks (.. record.prefix suffix) nil))
      (each [_ name (ipairs (or record.bridges []))]
        (tset callbacks name nil)))))

(fn forget [record]
  "Nimmt einen Eintrag aus dem Bestand (nach dem Entfernen seiner Elemente)."
  (let [state (store)]
    (for [index (length state.records) 1 -1]
      (when (= (. state.records index) record) (table.remove state.records index)))
    (each [id _ (pairs (or record.elements {}))]
      (tset state.by-element id nil))
    (drop-callbacks record)))

(fn sweep [state step]
  "Räumt tote Einträge ab: zusammenschieben an Ort und Stelle, Zuordnungen und Brücken austragen. Alle 120 Schritte
  zusätzlich die Zuordnung Element → Eintrag nach toten Elementen durchsehen (Popups der Farbeingabe melden ihre
  Elemente dort an und entfernen sie nicht). Keine Tabelle je Schritt."
  (let [records state.records
        count (length records)]
    (var kept 0)
    (for [index 1 count]
      (let [record (. records index)]
        (if (engine.element? record.root)
            (do (set kept (+ kept 1)) (tset records kept record))
            (do
              (each [id _ (pairs (or record.elements {}))]
                (when (= (. state.by-element id) record) (tset state.by-element id nil)))
              (drop-callbacks record)))))
    (for [index count (+ kept 1) -1] (tset records index nil))
    (when (= 0 (% step 120))
      (each [id _ (pairs state.by-element)]
        (when (not (engine.element? id)) (tset state.by-element id nil))))))

(fn find-record [target]
  (let [state (store)]
    (var current target)
    (var found nil)
    (for [_ 1 (engine.element-count) &until (or found (not current))]
      (if (. state.by-element current)
          (set found (. state.by-element current))
          (set current (engine.element-parent current))))
    found))

(fn call [record value callbacks]
  (let [name record.on-change
        callback (and name callbacks (. callbacks name))]
    (when callback (callback record value))))

(fn call-submit [record value callbacks]
  (let [name record.on-submit
        callback (and name callbacks (. callbacks name))]
    (when callback (callback record value))))

(fn ensure-bridge [record callbacks]
  "Legt die Textrückrufe des Feldes in die Tabelle des aktuellen Skripts: ui_text meldet (Kennung, Text), der
  Formularweg gibt dem Skript (Eintrag, Text). Einmal je Tabelle (F5), nicht je Schritt."
  (when (and callbacks (not= record.callbacks callbacks))
    (set record.callbacks callbacks)
    (when record.on-change
      (tset callbacks (.. record.prefix ".change")
            (fn [_id text]
              ;; Ein Platzhalter, der mit Fokus stehen bleibt, folgt dem Getippten sofort.
              (when (and record.placeholder-focused record.placeholder)
                (engine.set-element-hidden record.placeholder (> (length (or text "")) 0)))
              (let [callback (. callbacks record.on-change)]
                (when callback (callback record text))))))
    (let [submit (. submits record.kind)]
      (when (or submit record.on-submit)
        (tset callbacks (.. record.prefix ".submit")
              (fn [_id text]
                (if submit
                    (submit record callbacks)
                    (let [callback (. callbacks record.on-submit)]
                      (when callback (callback record text))
                      ;; Übernommen: Der Fokusverlust danach (Eingabe gibt ihn ab) übernimmt nicht noch einmal.
                      (when (= record.kind :entry)
                        (set record.saved (or (engine.element-text record.field) ""))))))))))
  record)

(fn utf8-starts [text]
  "Bytepositionen der Zeichenanfänge (1, …, Länge+1); Bauarbeit beim Kürzen, nicht je Schritt."
  (let [result []]
    (var i 1)
    (while (<= i (length text))
      (table.insert result i)
      (let [byte (string.byte text i)]
        (set i (+ i (if (>= byte 240) 4 (>= byte 224) 3 (>= byte 192) 2 1)))))
    (table.insert result (+ (length text) 1))
    result))

(fn refresh-display [record]
  "Ein Feld ohne Fokus, dessen Text breiter ist als die Fläche, zeigt ihn mit „…“ gekürzt (Anzeigetext über dem
  Feld); der Feldtext selbst bleibt der ganze Wert und rückt solange aus dem Ausschnitt. Mit Fokus steht wieder der
  Feldtext da. Gemessen wird mit dem Textmaß in Schrift und Größe des Felds, nicht mit einem Layoutlauf."
  (when (and record.display (engine.element? record.display))
    (let [text (or (engine.element-text record.field) "")
          inset (metrics.get :field-inset)
          ;; Die Breite steht schon am Rahmen (update-entry-frame bzw. set-rect), sonst einmal lesen.
          w (or record.frame-w (let [(_ _ w0 _) (rect-of record.root)] w0))
          room (math.max 1 (- w (* 2 inset)))
          font (or (engine.element-font record.field) 0)
          scale (engine.ui-text-scale)
          size (* (or (engine.element-font-size record.field) 0) scale)
          wide (and (not record.focused) (> (length text) 0) (> (engine.text-width text size font) room))]
      (set record.display-scale scale)
      (if wide
          (let [starts (utf8-starts text)
                ;; Mit :elide :path bleibt der Dateiname sichtbar („assets/…/uv_cube.obj“): Gekürzt wird in der Mitte
                ;; des Pfads; passt auch der Dateiname allein nicht, steht sein Ende mit „…“ davor.
                tail-at (and record.elide-path (string.find text "/[^/]*$"))
                tail (if tail-at (string.sub text tail-at) "")]
            (if (and tail-at (> tail-at 1) (<= (engine.text-width (.. "…" tail) size font) room))
                (let [head-starts (utf8-starts (string.sub text 1 (- tail-at 1)))]
                  (var low 1)
                  (var high (length head-starts))
                  (while (< low high)
                    (let [middle (math.floor (/ (+ low high 1) 2))
                          candidate (.. (string.sub text 1 (- (. head-starts middle) 1)) "…" tail)]
                      (if (<= (engine.text-width candidate size font) room) (set low middle) (set high (- middle 1)))))
                  (engine.set-element-text record.display
                                           (.. (string.sub text 1 (- (. head-starts low) 1)) "…" tail)))
                (and record.elide-path tail-at)
                (let [start (string.sub text (+ tail-at 1))
                      tail-starts (utf8-starts start)]
                  (var low 1)
                  (var high (length tail-starts))
                  ;; kleinster Anfang, dessen Rest mit „…“ davor noch passt
                  (while (< low high)
                    (let [middle (math.floor (/ (+ low high) 2))
                          candidate (.. "…" (string.sub start (. tail-starts middle)))]
                      (if (<= (engine.text-width candidate size font) room) (set high middle) (set low (+ middle 1)))))
                  (engine.set-element-text record.display (.. "…" (string.sub start (. tail-starts low)))))
                (do
                  (var low 1)
                  (var high (length starts))
                  (while (< low high)
                    (let [middle (math.floor (/ (+ low high 1) 2))
                          candidate (.. (string.sub text 1 (- (. starts middle) 1)) "…")]
                      (if (<= (engine.text-width candidate size font) room) (set low middle) (set high (- middle 1)))))
                  (engine.set-element-text record.display (.. (string.sub text 1 (- (. starts low) 1)) "…"))))
            (when (not record.display-on)
              (set record.display-on true)
              (engine.set-element-hidden record.display false)
              ;; Der Feldtext bleibt fokussierbar (Tab, Klick auf den Hintergrund), steht aber außerhalb des
              ;; Ausschnitts der Wurzel.
              (engine.set-element-margin record.field 100000 0 inset 0)))
          (when record.display-on
            (set record.display-on false)
            (engine.set-element-hidden record.display true)
            (engine.set-element-margin record.field inset 0 inset 0))))))

(fn focus-ring-visible [record on]
  "Blendet den Fokusrahmen ein oder aus und setzt Randbreite und Akzentfarbe nur beim Wechsel."
  (when (engine.element? record.frame)
    (engine.set-element-hidden record.frame (not on))
    (when (not= record.frame-on on)
      (set record.frame-on on)
      (when on
        (engine.set-element-style-property record.frame 2 (widgets-theme.ring-width) 0 0 0)
        (engine.set-element-style-property record.frame 1 (table.unpack (widgets-theme.ring-color)))))))

(fn update-entry-frame [record focused scale]
  "Rahmen um das Feld (Rolle :entry, durchsichtige Füllung), sichtbar beim Fokus. Textrollen malen keine Fläche. focused
  kommt einmal je Schritt aus dem Wächter; ein vom Aufrufer ausdrücklich gesetztes Feld (set-rect, Inspector und
  Parameterzeile) liest sein Rechteck nicht je Schritt. Ein neuer Faktor der Textgröße (scale) kürzt den Anzeigetext neu
  wie beim Anlegen."
  (when (and record.display (not= scale record.display-scale))
    (refresh-display record))
  (when (and record.frame record.background
             (engine.element? record.frame) (engine.element? record.background))
    (when (not record.frame-explicit)
      (let [(x y w h) (rect-of record.background)]
        ;; Vier Zahlen statt einer Tabelle: Der Vergleich mit einer frischen Tabelle war immer wahr und legte je Bild
        ;; und Feld zwei Tabellen an.
        (when (not (and (= record.frame-x x) (= record.frame-y y) (= record.frame-w w) (= record.frame-h h)))
          (set record.frame-x x)
          (set record.frame-y y)
          (set record.frame-w w)
          (set record.frame-h h)
          (set-place record.frame x y w h)
          (refresh-display record))))
    (focus-ring-visible record (= focused record.field))))

(fn update-bar [record]
  "Füllstand der Leiste am unteren Feldrand (:arrows :bar): Anteil des Werts zwischen :min und :max; der rechte Rand der
  Füllung rückt in ganzen dp, nur bei Änderung. Bei 0 ist die Füllung verborgen."
  (when (and record.bar record.bar-fill record.min record.max (> record.max record.min)
             (engine.element? record.bar-fill))
    (let [inner (math.max 0 (- (or record.bar-width 0) (* 2 BAR-INSET)))
          share (math.max 0 (math.min 1 (/ (- (or record.state.value record.min) record.min)
                                           (- record.max record.min))))
          filled (math.floor (+ (* share inner) 0.5))]
      (when (not= record.bar-filled filled)
        (set record.bar-filled filled)
        (engine.set-element-hidden record.bar-fill (= filled 0))
        (engine.set-element-margin record.bar-fill BAR-INSET 0 (+ BAR-INSET (- inner filled)) BAR-INSET)))))

(fn spin-visible [record on]
  "Zeigt oder verbirgt die Spalte ▴▾ (nur beim Wechsel). Sichtbar rückt der rechte Textrand vor die Spalte; in Ruhe hat
  der Wert die ganze Breite (linksbündig: nichts springt)."
  (when (not= record.spin-shown on)
    (set record.spin-shown on)
    (when (and record.steps (engine.element? record.steps))
      (engine.set-element-hidden record.steps (not on)))
    (when (and record.field (engine.element? record.field))
      (let [inset (metrics.get :field-inset)]
        (engine.set-element-margin record.field inset 0 (if on (+ (metrics.get :number-spin-width) 2) inset) 0)))))

(fn spin-ink [record hovered]
  "Tinte der Pfeile: der überfahrene trägt :number-step-hover (Textfarbe), der andere :symbol (gedämpft). Keine
  Hover-Fläche. Gesetzt nur beim Wechsel."
  (let [lit (if (not record.enabled) nil
                (= hovered record.plus) :plus
                (= hovered record.minus) :minus
                nil)]
    (when (not= record.spin-lit lit)
      (set record.spin-lit lit)
      (let [normal (engine.style-role :symbol)
            bright (engine.style-role :number-step-hover)]
        (when (engine.element? record.plus-symbol)
          (engine.set-element-style record.plus-symbol (if (= lit :plus) bright normal)))
        (when (engine.element? record.minus-symbol)
          (engine.set-element-style record.minus-symbol (if (= lit :minus) bright normal)))))))

(fn field-wheel [record on]
  "Das Rad ändert den Wert nur mit Fokus (wie Godot); sonst rollt es den Inspektor. Der Wert nimmt das Rad deshalb nur
  dann an (Zeigerangabe :wheel), gesetzt beim Wechsel."
  (when (not= record.wheel-on on)
    (set record.wheel-on on)
    (when (engine.element? record.field)
      (engine.set-element-pointer record.field {:hit true :drag true :capture true :cursor :ew-resize :wheel on
                                                :disabled (not record.enabled)}))))

(fn set-rect [record x y w h]
  "Setzt ein Formularfeld auf ein neues Rechteck, ohne es neu zu bauen (sonst baute der Inspektor beim Ziehen jeder
  Flächenänderung alle Felder neu). Wurzel, Stapel und Zeile ordnen ihre Teile
  selbst; beim Zahlenfeld folgen die Schrittknöpfe und der Textrand ihrer Schwelle, beim schmalen Feld entfallen sie."
  (when (and record record.root (engine.element? record.root))
    (engine.set-element-rect record.root x y w h)
    ;; Das Feld ist damit ausdrücklich gesetzt: Der Rahmen folgt dieser Fläche, ohne sie je Schritt zu lesen. Der
    ;; Anzeigetext hängt nur an der Breite; ohne Änderung wird auch sein Rechteck nicht gelesen.
    (set record.root-rect [x y w h])
    (when (and record.frame (engine.element? record.frame))
      (set record.frame-explicit true)
      (set record.frame-x x) (set record.frame-y y) (set record.frame-w w) (set record.frame-h h)
      (set-place record.frame x y w h)
      (when (not= record.placed-w w)
        (set record.placed-w w)
        (refresh-display record)))
    (when (and (= record.kind :number) record.spin (not= record.spin-height h))
      ;; Die Spalte ▴▾ folgt der neuen Höhe (der Inspektor baut eine Zeile in einer Höhe und legt sie danach um;
      ;; bei Skalierung 2 stand die Spalte sonst über die Unterkante hinaus).
      (set record.spin-height h)
      (let [reach (+ (metrics.get :number-spin-width) SPIN-REACH)
            inner (math.max 2 (- h 2))
            half (math.floor (/ inner 2))]
        (when (engine.element? record.steps) (engine.set-element-size record.steps reach inner))
        (when (engine.element? record.plus) (engine.set-element-size record.plus reach half))
        (when (engine.element? record.minus) (engine.set-element-size record.minus reach (- inner half)))))
    (when (and (= record.kind :number) record.bar)
      ;; Die Leiste folgt der neuen Breite.
      (set record.bar-width w)
      (set record.bar-filled nil)
      (update-bar record))
    (when (and (= record.kind :number) (not record.spin) (not record.bar))
      (let [left? record.arrows-left
            bw (metrics.get :number-button-width)
            inset (metrics.get :field-inset)
            body (metrics.get :font-body)
            zone (or record.arrow-zone ARROW-ZONE)
            steps? (if left?
                       (>= w (+ zone (* 2 body)))
                       (>= w (+ (* 2 bw) (* 2 inset) (* 2 body))))]
        (when (and record.steps (engine.element? record.steps))
          (engine.set-element-hidden record.steps (not steps?)))
        (when (and record.field (engine.element? record.field))
          (engine.set-element-margin record.field
                                     (if left? (if steps? (+ zone (or record.text-left 0)) inset) inset)
                                     0
                                     (if left? inset (if steps? (+ (* 2 bw) inset) inset))
                                     0))))
    record))

(fn set-enabled [record on]
  "Schaltet einen Eintrag scharf oder gesperrt: Zeigerangaben (disabled färbt den Stil) und Feld. Die übrigen
  Angaben des Elements (drag, capture, wheel) bleiben erhalten: Ein Ersetzen durch {:hit true} nähme dem Zahlenfeld
  das Ziehen und dem Regler Fang und Ziehen."
  (set record.enabled (= on true))
  (let [off (not record.enabled)
        bases (or record.pointer-base {})]
    (each [id _ (pairs (or record.pointers {}))]
      (when (engine.element? id)
        (let [base (or (. bases id) {:hit true :wheel (= id record.viewport)})
              options {:hit (not= base.hit false) :drag (or base.drag false)
                       :drop (or base.drop false) :wheel (or base.wheel false)
                       :capture (or base.capture false) :disabled off}]
          ;; Zahlenfelder wie Godot: Der Zeiger ↔ über dem Wert bleibt auch beim Sperren angegeben.
          (when base.cursor (set options.cursor base.cursor))
          (engine.set-element-pointer id options))))
    ;; Zahlenfelder wie Godot: Das Rad nimmt der Wert nur mit Fokus an (field-wheel); nach dem Sperren neu setzen.
    (when (and (= record.kind :number) record.wheel-on)
      (set record.wheel-on nil))
    ;; Beschriftung und Pfeil eines Auswahlfelds sind eigene Kinder und erben die Sperre des Felds nicht (die
    ;; Beschriftung bliebe gesperrt voll deckend). Wie bei Knopf und Kästchen bekommen sie den Zustand DISABLED; :ignore
    ;; erhält dem Pfeil „nimmt keinen Treffer“.
    (when (= record.kind :choice)
      (when (and record.label (engine.element? record.label))
        (engine.set-element-pointer record.label {:disabled off}))
      (when (and record.arrow (engine.element? record.arrow) (not record.arrow-box))
        (engine.set-element-pointer record.arrow {:ignore true :disabled off})))))

;; --- Textfeld und mehrzeiliges Feld ---

(fn clear-placeholder [record]
  (when record.placeholder
    (let [text (or (engine.element-text record.field) "")]
      (engine.set-element-hidden record.placeholder (or (and record.focused (not record.placeholder-focused))
                                                       (> (length text) 0)))))
  (refresh-display record))

(fn begin-edit [record]
  "Merkt den Stand beim Fokussieren (Escape stellt ihn zurück) und blendet den Platzhalter aus."
  (set record.saved (or (engine.element-text record.field) ""))
  (set record.focused true)
  (clear-placeholder record))

(fn end-edit [record callbacks]
  "Fokus verlassen. Mit :submit-on-blur übernimmt das Feld einen geänderten Text wie mit Eingabe (Unitys
  DelayedTextField); Escape hat ihn vorher auf den Stand beim Fokussieren zurückgestellt, dann geschieht nichts."
  (set record.focused false)
  (when (and record.submit-on-blur record.on-submit)
    (let [text (or (engine.element-text record.field) "")]
      (when (not= text (or record.saved ""))
        (set record.saved text)
        (call-submit record text callbacks))))
  (clear-placeholder record))

(fn restore-field [record callbacks]
  "Escape: Text und Marke auf den Stand beim Fokussieren."
  (let [content (or record.saved "")]
    (engine.set-element-text record.field content)
    (engine.set-text-edit record.field (length content) (length content))
    (set record.value content)
    (call record content callbacks)))

(fn italic-font []
  "Die kursive Schnittvariante der Oberflächenschrift in der Größe und mit den Einstellungen des Textes (nachgeladen
  beim ersten Gebrauch; nil ohne geladenes Thema)."
  (let [params engine.state.ui-font-params]
    (when params
      (engine.font-size params.italic params.size params.darken params.linear params.dose))))

(fn update-selection-text [record]
  ":selection-text-color: Ein zweiter Text in der Textfarbe der Markierung liegt über dem Feldtext und ist auf die
  Markierung zugeschnitten; ohne Markierung ist er verborgen. Der Feldtext bleibt unverändert."
  (when (and record.selection-clip (engine.element? record.selection-clip))
    (let [(head anchor) (text-edit.selection-of record.field)
          text (or (engine.element-text record.field) "")
          low (and head (math.min head anchor))
          high (and head (math.max head anchor))
          shown (and head (> high low) (not record.display-on))]
      (if shown
          (let [(fx fy fw fh) (rect-of record.field)
                scale (engine.ui-text-scale)]
            ;; Der Faktor gehört dazu: In einem flachen Feld ändert ein neuer weder Lage noch Maß des Rechtecks.
            ;; Felder einzeln vergleichen: je Bild ohne Änderung weder Teiltexte noch Breitenabfragen.
            (when (not (and (= record.selection-low low) (= record.selection-high high) (= record.selection-shown text)
                            (= record.selection-x fx) (= record.selection-y fy) (= record.selection-w fw)
                            (= record.selection-scale scale)))
              (let [size (* (or (engine.element-font-size record.field) 0) scale)
                    font (or (engine.element-font record.field) 0)
                    x0 (engine.text-width (string.sub text 1 low) size font)
                    x1 (engine.text-width (string.sub text 1 high) size font)]
                (set record.selection-low low)
                (set record.selection-high high)
                (set record.selection-shown text)
                (set record.selection-x fx)
                (set record.selection-y fy)
                (set record.selection-w fw)
                (set record.selection-scale scale)
                (engine.set-element-text record.selection-text text)
                ;; zwei Bildpunkte über und unter der Zeile, damit Oberlängen des Feldtextes nicht aus dem Band ragen
                (set-place record.selection-clip (+ fx x0) (- fy 2) (math.max 1 (- x1 x0)) (+ fh 4))
                (set-place record.selection-band (+ fx x0) (- fy 2) (math.max 1 (- x1 x0)) (+ fh 4))
                (set-place record.selection-text fx fy fw fh)))
            (engine.set-element-hidden record.selection-outer false))
          (do (set record.selection-low nil)
              ;; Der gemerkte Text ginge sonst nach dem Löschen nicht frei.
              (set record.selection-shown nil)
              (engine.set-element-hidden record.selection-outer true))))))

(fn text-field [options]
  "Einzeiliges Textfeld. options: :parent :rect :text :placeholder :max-length :on-change :on-submit :enabled :font
  :size; :placeholder-focused true lässt den Platzhalter auch mit Fokus stehen; :submit-on-blur true übernimmt einen
  geänderten Text auch beim Verlassen des Felds (wie Unitys DelayedTextField; Escape stellt zurück); :elide :path kürzt
  einen zu langen Pfad in der Mitte und lässt den Dateinamen stehen. Für Anwendungsstile: :placeholder-italic (kursiver
  Platzhalter), :selection-text-color (vier lineare Zahlen: Textfarbe innerhalb der Markierung; das Feld zeichnet dann
  Band und Text der Markierung selbst) und :selection-color (Farbe des Bands, Vorgabe die Markierungsfarbe des Themas)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 220 (metrics.get :field-height)]))
        prefix (.. "feld-" (tostring (next-counter)))
        ids {}
        field-id (.. prefix ".text")
        placeholder-id (.. prefix ".platzhalter")
        background-id (.. prefix ".hintergrund")
        frame-id (.. prefix ".rahmen")
        props {:id field-id :text (or opts.text "") :style :body :focusable true :takes-arrows true
               :margin [(metrics.get :field-inset) 0 (metrics.get :field-inset) 0] :size (or opts.size (metrics.get :font-body)) :font opts.font
               :align-y :center :pointer {:hit true}
               ;; Mit :selection-text-color zeichnet das Feld Band und Text der Markierung selbst (zugeschnittener
               ;; Zweittext); die Markierung der Engine ist dann durchsichtig, denn sie läge über dem Text.
               :selection-color (when opts.selection-text-color [0 0 0 0])
               :text-edit {:max-length (or opts.max-length 4096)
                           :on-change (when opts.on-change (.. prefix ".change"))
                           :on-submit (when opts.on-submit (.. prefix ".submit"))
                           :keep-focus opts.keep-focus
                           :drag-select true}}
        placeholder [:text {:id placeholder-id :text (or opts.placeholder "") :style :dim
                            :margin [(metrics.get :field-inset) 0 (metrics.get :field-inset) 0] :align-y :center
                            :pointer {:ignore true}}]
        display-id (.. prefix ".anzeige")
        display [:text {:id display-id :text "" :style :body :hidden true
                        :size (or opts.size (metrics.get :font-body)) :font opts.font
                        :margin [(metrics.get :field-inset) 0 (metrics.get :field-inset) 0] :align-y :center
                        :pointer {:ignore true}}]
        ;; Die Wurzel ordnet ihre Kinder im Stapel an: Hintergrund und Rahmen füllen, Feldtext und Platzhalter stehen
        ;; senkrecht mittig. Ein festes Rechteck über die ganze Höhe ließe den Text oben stehen, weil align-y nur die
        ;; Lage im Elternteil bestimmt, nicht die Zeile im eigenen Rechteck.
        tree [:free {:id (.. prefix ".root") :rect [x y w h] :layout :stack}
              [:box {:id background-id :style (or opts.role :entry) :pointer {:hit true}}]
              [:text props]
              placeholder
              display]
        _ (when opts.selection-text-color
            ;; Der Text in der Markierung liegt als zweiter, zugeschnittener Text über dem Feldtext.
            ;; Die äußere Fläche füllt das Feld (Stapel); die innere trägt das Rechteck der Markierung ausdrücklich.
            (table.insert tree [:free {:id (.. prefix ".markierung") :hidden true :pointer {:ignore true}}
                                [:free {:id (.. prefix ".klammer") :pointer {:ignore true}}
                                 [:box {:id (.. prefix ".band") :color [0 0 0 0] :pointer {:ignore true}}]
                                 [:text {:id (.. prefix ".markierungstext") :style :body :text ""
                                         :size (or opts.size (metrics.get :font-body)) :font opts.font
                                         :pointer {:ignore true}}]]]))
        _ (table.insert tree [:box {:id frame-id :style (or opts.role :entry) :hidden true :pointer {:ignore true}}])
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
        _ (engine.set-element-clip root true)
        record (remember :entry prefix {:root root :field (. ids field-id) :placeholder (. ids placeholder-id)
                                        :display (. ids display-id) :display-on false
                                        :background (. ids background-id) :frame (. ids frame-id)
                                        :elements {(. ids field-id) true (. ids placeholder-id) true
                                                   (. ids display-id) true
                                                   (. ids background-id) true (. ids frame-id) true}
                                        :pointers {(. ids field-id) true (. ids background-id) true}
                                        :focus (. ids field-id) :value (or opts.text "")
                                        :on-change opts.on-change :on-submit opts.on-submit
                                        :submit-on-blur (= opts.submit-on-blur true)
                                        :elide-path (= opts.elide :path)
                                        ;; Ein bei der Anlage ausdrücklich gesetztes Rechteck ist damit bekannt:
                                        ;; Rahmen und Anzeigetext lesen es nicht je Schritt.
                                        :root-rect (and opts.rect [(. opts.rect 1) (. opts.rect 2)
                                                                   (. opts.rect 3) (. opts.rect 4)])
                                        :frame-explicit (not= nil opts.rect)
                                        :frame-x (and opts.rect (. opts.rect 1))
                                        :frame-y (and opts.rect (. opts.rect 2))
                                        :frame-w (and opts.rect (. opts.rect 3))
                                        :frame-h (and opts.rect (. opts.rect 4))
                                        :saved (or opts.text "") :focused false
                                        ;; Der Platzhalter bleibt im leeren Feld auch mit Fokus stehen (Suchfelder
                                        ;; wie in VS Code und Godot); ohne die Angabe weicht er dem Fokus.
                                        :placeholder-focused (= opts.placeholder-focused true)})]
    (engine.set-element-style-property (. ids frame-id) 0 0 0 0 0)
    (engine.set-element-text (. ids field-id) (or opts.text ""))
    (set record.enabled (not= opts.enabled false))
    (set-enabled record record.enabled)
    (when opts.placeholder-italic
      ;; Kursiver Platzhalter (AdwaitaSans-Italic.ttf in Größe und Einstellung des Textes)
      (let [font (italic-font)]
        (when font (engine.set-element-font record.placeholder font (or opts.size (metrics.get :font-body))))))
    (when opts.selection-text-color
      (set record.selection-outer (. ids (.. prefix ".markierung")))
      (set record.selection-clip (. ids (.. prefix ".klammer")))
      (set record.selection-text (. ids (.. prefix ".markierungstext")))
      (tset record.elements record.selection-clip true)
      (tset record.elements record.selection-outer true)
      (tset record.elements record.selection-text true)
      (engine.set-element-clip record.selection-clip true)
      (set record.selection-band (. ids (.. prefix ".band")))
      (let [given (or opts.selection-color (. (or (widgets-theme.text-colors) {}) :selection) [0.25 0.45 0.85 0.45])]
        (engine.set-element-style-property record.selection-band 0 (. given 1) (. given 2) (. given 3) (. given 4)))
      (let [color opts.selection-text-color]
        (engine.set-element-style-property record.selection-text 4 (. color 1) (. color 2) (. color 3) (or (. color 4) 1))))
    (clear-placeholder record)
    record))

(fn text-area [options]
  "Mehrzeiliges Textfeld mit eigenem Zeilenfenster: :wrap, :rows, Marke rollt ins Bild, Ziehen wählt. options:
  :parent :rect :text :on-change :on-submit :enabled :read-only :max-length :font :size; :inset [links oben rechts
  unten] setzt den Innenabstand (Vorgabe: :field-inset ringsum)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 260 120]))
        inset (or opts.inset [(metrics.get :field-inset) (metrics.get :field-inset) (metrics.get :field-inset)
                              (metrics.get :field-inset)])
        text-margin (if opts.inset (+ (. inset 1) (. inset 3)) 16)
        prefix (.. "bereich-" (tostring (next-counter)))
        ids {}
        root-id (.. prefix ".root")
        view-id (.. prefix ".sicht")
        text-id (.. prefix ".text")
        frame-id (.. prefix ".rahmen")
        track-id (.. prefix ".leiste")
        thumb-id (.. prefix ".griff")
        read-only (= opts.read-only true)
        text-props {:id text-id :text (or opts.text "") :style :body :wrap true :focusable (not read-only)
                    :takes-arrows (not read-only) :size (or opts.size (metrics.get :font-body)) :font opts.font
                    :pointer {:hit true}
                    :text-edit (if read-only nil
                                   {:multiline true :max-length (or opts.max-length 65536)
                                    :on-change (when opts.on-change (.. prefix ".change"))
                                    :on-submit (when opts.on-submit (.. prefix ".submit"))
                                    :drag-select true})}
        tree [:free {:id root-id :rect [x y w h]}
              [:box {:id view-id :layout :scroll :rect [x y (- w (scroll-bar-width)) h]
                     :style (or opts.role :entry) :padding inset :pointer {:hit true :wheel true}}
               [:text text-props]]
              [:box {:id track-id :style :scrollbar-track :pointer {:ignore true}}]
              [:box {:id thumb-id :style :scrollbar-thumb :pointer {:hit true :drag true}}]
              [:box {:id frame-id :style (or opts.role :entry) :pointer {:ignore true} :hidden true}]]
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
        record (remember :area prefix {:root root :viewport (. ids view-id) :field (. ids text-id)
                                       :track (. ids track-id) :thumb (. ids thumb-id)
                                       :frame (. ids frame-id)
                                       :elements {(. ids view-id) true (. ids text-id) true
                                                  (. ids track-id) true (. ids thumb-id) true
                                                  (. ids frame-id) true}
                                       :pointers {(. ids view-id) true}
                                       :focus (. ids text-id) :offset 0 :dragging false
                                       :press-y 0 :press-offset 0 :saved (or opts.text "")
                                       :on-change opts.on-change :on-submit opts.on-submit
                                       :focused false :value (or opts.text "") :read-only read-only
                                       :text-margin text-margin
                                       :root-rect (and opts.rect [x y w h])})]
    (set record.enabled (not= opts.enabled false))
    ;; Der Fokusrahmen zeichnet nur den Rand der Rolle :entry (Füllung durchsichtig).
    (engine.set-element-style-property record.frame 0 0 0 0 0)
    (set record.text-width (- w (scroll-bar-width) text-margin))
    (engine.set-element-size record.field record.text-width -1)
    (engine.set-element-text record.field (or opts.text ""))
    (set-enabled record record.enabled)
    (set record.focused false)
    record))

;; --- Feldhilfen für das Rollen der Marke ins Bild ---

(fn scroll-maximum [record height]
  (let [view-height (or height (let [(_ _ _ h) (rect-of record.viewport)] h))
        (_ content-height) (engine.element-content record.viewport)]
    (math.max 0 (- (or content-height 0) view-height))))

(fn thumb-height [record height]
  (let [view-height (or height (let [(_ _ _ h) (rect-of record.viewport)] h))
        (_ content-height) (engine.element-content record.viewport)
        track (math.max 1 view-height)]
    (if (<= (or content-height 0) view-height)
        track
        (math.max 20 (* track (/ view-height (or content-height 1)))))))

(fn update-area [record focused]
  "Führt Bildlauf, Leiste und Griff nach; die Marke wird danach ins Bild gerollt. focused kommt einmal je Schritt
  aus dem Wächter, sonst wird er hier einmal gelesen."
  (engine.ui-layout)
  (let [focus (or focused (engine.focused-element))
        (x y w h) (rect-of record.root)
        view-w (math.max 1 (- w (scroll-bar-width)))
        view-h h
        max-offset (scroll-maximum record view-h)
        thumb (thumb-height record view-h)
        free (math.max 0 (- view-h thumb))]
    (when (not= record.text-width (- view-w (or record.text-margin 16)))
      (set record.text-width (- view-w (or record.text-margin 16)))
      (engine.set-element-size record.field record.text-width -1))
    (set-place record.viewport x y view-w h)
    (set record.offset (math.min record.offset max-offset))
    (engine.set-element-scroll record.viewport 0 record.offset)
    (set-place record.track (+ x view-w) y (scroll-bar-width) h)
    (let [where (if (> max-offset 0) (* free (/ record.offset max-offset)) 0)]
      (set-place record.thumb (+ x view-w) (+ y (rounded where)) (scroll-bar-width) thumb)
      (engine.set-element-hidden record.track (not (> max-offset 0)))
      (engine.set-element-hidden record.thumb (not (> max-offset 0))))
    (engine.set-element-rect record.frame x y view-w h)
    (focus-ring-visible record (and (= focus record.field) (not record.read-only)))
    (when (and (not record.read-only) (engine.element? record.field)
               (= focus record.field))
      (let [caret (engine.text-caret-value record.field 1)
            caret-height (engine.text-caret-value record.field 3)
            wanted (model.reveal-offset record.offset caret caret-height y h 10 max-offset)]
        (when (not= wanted record.offset)
          (set record.offset wanted)
          (engine.set-element-scroll record.viewport 0 wanted)))))
  record)

(fn reveal-caret [record]
  (when (and (= record.kind :area) (not record.read-only)
             (= (engine.focused-element) record.field))
    (update-area record)))

;; --- Zahlenfeld ---

(fn number-text [record]
  "Text des Werts; ein leeres Feld (:allow-empty, keine Zeile in der Datei) bleibt leer und zeigt den
  Platzhalter."
  (if record.empty
      ""
      (if record.codec
          (number-codec.print-number record.codec record.state.value)
          (tostring record.state.value))))

(fn edit-live? [record]
  "Ob das Feld Text annimmt: fokussiert, und bei :edit :double-click nur während der Eingabe."
  (and (= (engine.focused-element) record.field) (or (not record.gated) record.editing)))

(fn set-number [record value callbacks]
  "Setzt den Wert, klemmt und rastet ihn und schreibt den Text des Feldes. nil leert ein Feld mit :allow-empty
  (keine Zeile in der Datei); der Rückruf bekommt dann nil."
  (if (= value nil)
      (if record.allow-empty
          (do
            (set record.empty true)
            (engine.set-element-text record.field "")
            (engine.clear-text-edit record.field)
            (clear-placeholder record)
            (call record nil callbacks)
            nil)
          record.state.value)
      (let [low (or record.min (- math.huge))
            high (or record.max math.huge)
            stepped (model.quantize value (or record.step 0) low high)]
        (set record.empty false)
        (set record.state.value stepped)
        (engine.set-element-text record.field (number-text record))
        (let [content (engine.element-text record.field)]
          (if (edit-live? record)
              (engine.set-text-edit record.field (length content) (length content))
              (engine.clear-text-edit record.field)))
        ;; Ein still gesetzter Wert (Rückgängig, fremde Änderung) nimmt den Platzhalter mit weg.
        (clear-placeholder record)
        (update-bar record)
        (call record stepped callbacks)
        stepped)))

(fn commit-number [record callbacks]
  "Eingabe: Text deuten; ungültig oder außerhalb der Grenzen bleibt der bisherige Wert stehen. Ein geleertes Feld
  mit :allow-empty nimmt den Wert heraus (Rückruf nil). Ohne eigene Grenzen gilt die Vorgabe-Obergrenze
  (1e9; „1e40“ und „1e39“ bleiben draußen, „0x10“ ist keine Zahl, „-0“ wird 0)."
  (let [text (or (engine.element-text record.field) "")
        parsed (if record.codec (number-codec.parse-number record.codec text)
                   (number-codec.parse-text text))
        (low high) (number-limits record.min record.max)]
    (if (and (= text "") record.allow-empty)
        (do
          (set-number record nil callbacks)
          (set record.saved nil)
          nil)
        (if (and parsed (>= parsed low) (<= parsed high))
            (do (set-number record parsed callbacks)
                (set record.saved record.state.value))
            (do (engine.set-element-text record.field (number-text record))
                (let [content (engine.element-text record.field)]
                  (if (edit-live? record)
                      (engine.set-text-edit record.field (length content) (length content))
                      (engine.clear-text-edit record.field)))
                record.state.value)))))

(fn number-tree [prefix opts x y w h ids]
  "Baum des Zahlenfelds. Vorgabe: Pfeile rechts hinter dem Wert. Mit :arrows :left beide Pfeile
  als kleine Dreiecke in einer Zone links (linke Hälfte −, rechte +)."
  (let [field-id (.. prefix ".text")
        minus-id (.. prefix ".minus")
        plus-id (.. prefix ".plus")
        step-group-id (.. prefix ".schritte")
        left? (= opts.arrows :left)
        zone (or opts.arrow-zone ARROW-ZONE)
        bw (metrics.get :number-button-width)
        step (metrics.get :number-step-symbol)
        inset (metrics.get :field-inset)
        ;; Im Standardthema sind die Schrittknöpfe ein erhabenes Segment am rechten Feldende
        ;; (`:segment`, wie ein Drehfeld in GTK); sonst flache Knöpfe ohne Ruhefläche.
        step-role (if (widgets-theme.standard?) :segment :button-flat)
        ;; In einem schmalen Feld (etwa im engen Inspektor) bliebe neben den Knöpfen kein Platz für den Wert; dann
        ;; entfallen die Knöpfe (Pfeiltasten, Rad und Ziehen bleiben), und der Wert bekommt die ganze Breite.
        steps? (if left?
                   (>= w (+ zone (* 2 (metrics.get :font-body))))
                   (>= w (+ (* 2 bw) (* 2 inset) (* 2 (metrics.get :font-body)))))
        margin (if (or (= opts.arrows :spin) (= opts.arrows :bar))
                   [inset 0 inset 0]
                   left?
                   [(if steps? (+ zone (or opts.text-left 0)) inset) 0 inset 0]
                   [inset 0 (if steps? (+ (* 2 bw) inset) inset) 0])
        text [:text {:id field-id :text "" :style :body :focusable true :takes-arrows true
                     :margin margin :size (or opts.size (metrics.get :font-body))
                     :font opts.font :align-y :center
                     :align-x opts.align
                     :pointer {:hit true :drag true :capture true}
                     :text-edit {:max-length 64 :drag-select false
                                 :on-submit (.. prefix ".submit")}}]
        frame [:box {:id (.. prefix ".rahmen") :style :entry :hidden true :pointer {:ignore true}}]
        background [:box {:id (.. prefix ".hintergrund") :style :entry :pointer {:hit true}}]
        ;; Ein leeres Feld zeigt die wirksame Vorgabe gedämpft (wie Textfeld und Auswahlfeld), etwa „Vorgabe 1280“.
        placeholder (when opts.placeholder
                      [:text {:id (.. prefix ".platzhalter") :text opts.placeholder :style :dim
                              :margin margin :size (or opts.size (metrics.get :font-body)) :font opts.font
                              :align-y :center :align-x opts.align :pointer {:ignore true}}])]
    (if (= opts.arrows :bar)
        ;; Zahlenfelder wie Godot: voller Bereich (:min und :max). Keine Pfeile; unten im Feld Spur und Füllstand
        ;; (BAR-HEIGHT), immer sichtbar. Ziehen im Wert stellt den Wert über den Bereich (update-bar, number-handle).
        (let [tree [:free {:id (.. prefix ".root") :rect [x y w h] :layout :stack}
                    background text]]
          (when placeholder (table.insert tree placeholder))
          (table.insert tree [:box {:id (.. prefix ".spur") :style :number-bar-track :align-y :end :height BAR-HEIGHT
                                    :margin [BAR-INSET 0 BAR-INSET BAR-INSET] :pointer {:ignore true}}])
          (table.insert tree [:box {:id (.. prefix ".fuellung") :style :number-bar-fill :align-y :end
                                    :height BAR-HEIGHT :margin [BAR-INSET 0 BAR-INSET BAR-INSET]
                                    :pointer {:ignore true}}])
          (table.insert tree frame)
          tree)
        (= opts.arrows :spin)
        ;; Zahlenfelder wie Godot: ▴▾ übereinander in einer Spalte von :number-spin-width am rechten Feldrand, 1 dp
        ;; innerhalb der Kante, in Ruhe verborgen (der Wert hat die ganze Breite). Jede Hälfte ist eine durchsichtige
        ;; Trefferfläche (oben +, unten −), die SPIN-REACH dp nach links in den Wert reicht; die Dreiecke sind
        ;; Pixelgrafik 7 × 4, stehen mittig in der Spalte und rücken zur Mitte (2 dp Luft), damit sie als ein Zeichen
        ;; lesen. Unter dem Zeiger wird der Pfeil heller (spin-ink), eine Fläche gibt es nicht.
        (let [spin (metrics.get :number-spin-width)
              reach (+ spin SPIN-REACH)
              side (math.floor (/ (- spin 7) 2))
              inner (math.max 2 (- h 2))
              half (math.floor (/ inner 2))
              tree [:free {:id (.. prefix ".root") :rect [x y w h] :layout :stack}
                    background text]]
          (when placeholder (table.insert tree placeholder))
          (table.insert tree frame)
          (table.insert tree [:box {:id step-group-id :layout :line :dir :column :align-x :end :align-y :start
                :width reach :height inner :margin [0 1 1 1] :color [0 0 0 0] :hidden true}
           [:box {:id plus-id :color [0 0 0 0] :width reach :height half :layout :stack
                  :padding [0 0 0 0] :pointer {:hit true}}
            [:box {:id (.. plus-id ".symbol") :style :symbol :form :triangle-up :form-hard true
                   :width 7 :height 4 :align-x :end :align-y :end :margin [0 0 side 1] :pointer {:ignore true}}]]
           [:box {:id minus-id :color [0 0 0 0] :width reach :height (- inner half) :layout :stack
                  :padding [0 0 0 0] :pointer {:hit true}}
            [:box {:id (.. minus-id ".symbol") :style :symbol :form :triangle-down :form-hard true
                   :width 7 :height 4 :align-x :end :align-y :start :margin [0 1 side 0] :pointer {:ignore true}}]]])
          tree)
        left?
        ;; 4 × 7 Dreiecke (Pixelgrafik), je Hälfte der Zone ein Treffer; die Form zeigt den Zustand nicht.
        (let [tree [:free {:id (.. prefix ".root") :rect [x y w h] :layout :stack}
                    background text]]
          (when placeholder (table.insert tree placeholder))
          (table.insert tree frame)
          (table.insert tree [:box {:id step-group-id :layout :line :dir :row :align-x :start :align-y :center
                :width zone :height h :color [0 0 0 0] :hidden (not steps?)}
           [:box {:id minus-id :color [0 0 0 0] :width (math.floor (/ zone 2)) :height h :align-y :center
                  :layout :stack :pointer {:hit true}}
            [:box {:id (.. minus-id ".symbol") :style :symbol :form :triangle-left :form-hard true
                   :width 4 :height 7 :align-x :center :align-y :center :pointer {:ignore true}}]]
           [:box {:id plus-id :color [0 0 0 0] :width (- zone (math.floor (/ zone 2))) :height h :align-y :center
                  :layout :stack :pointer {:hit true}}
            [:box {:id (.. plus-id ".symbol") :style :symbol :form :triangle-right :form-hard true
                   :width 4 :height 7 :align-x :center :align-y :center :pointer {:ignore true}}]]])
          tree)
        ;; Beide Schrittknöpfe stehen **rechts hinter dem Wert** (`[ Wert ] < >`), klein und dünn aus dem
        ;; Symbolset. Der Text behält links den Feld-Einzug und rechts den Platz der Knöpfe.
        (let [tree [:free {:id (.. prefix ".root") :rect [x y w h] :layout :stack}
                    background
                    ;; Der Wert selbst lässt sich ziehen (capture hält die Bewegung; ohne Ziehen ändert ein Klick
                    ;; nichts). Die Marke bleibt beim Ziehen stehen (:drag-select false), der Text wird nicht
                    ;; mitgezogen.
                    text]]
          (when placeholder (table.insert tree placeholder))
          (table.insert tree frame)
          ;; Der Knopf ist die Trefferfläche (bw × h); das Symbol steht als eigenes, kleines Kind mittig darin. Am
          ;; Knopf selbst würde das Symbol auf die ganze Knopffläche gestreckt; ohne eigenen
          ;; Innenabstand, sonst drückte der der Knopfrolle das Symbol auf zwei Bildpunkte zusammen.
          (table.insert tree [:box {:id step-group-id :layout :line :dir :row :align-x :end :align-y :center
                :width (* 2 bw) :height h :color [0 0 0 0] :hidden (not steps?)}
           [:box {:id minus-id :style step-role :width bw :height h :align-y :center :layout :stack
                  :padding [0 0 0 0] :pointer {:hit true}}
            [:box {:id (.. minus-id ".symbol") :style :symbol :width step :height step
                   :align-x :center :align-y :center :pointer {:ignore true}
                   :symbol "chevron-left" :symbol-size step}]]
           [:box {:id plus-id :style step-role :width bw :height h :align-y :center :layout :stack
                  :padding [0 0 0 0] :pointer {:hit true}}
            [:box {:id (.. plus-id ".symbol") :style :symbol :width step :height step
                   :align-x :center :align-y :center :pointer {:ignore true}
                   :symbol "chevron-right" :symbol-size step}]]])
          tree))))

(fn number [options]
  "Zahlenfeld mit Codec, Grenzen, Schritt, zwei Pfeilen und Ziehen. options: :parent :rect :value :min :max
  :step :codec :on-change :enabled :font :size. Für Anwendungsstile, alles Optionen: :arrows :left (beide Pfeile als
  Dreiecke in einer Zone links), :arrow-zone, :drag-pixels (senkrechtes Ziehen, fest so viele Bildpunkte je Schritt,
  vom Druckpunkt aus), :edit :double-click (Eingabe erst auf Doppelklick, Enter oder Leertaste), :coarse (Vielfaches
  bei rechter Taste, Klick und Zug), :repeat false (kein Wiederholen beim Halten), :align (:start :center :end),
  :placeholder (gedämpfter Text im leeren Feld) und :allow-empty (ein leeres Feld ist ein Wert nil, nicht der alte)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 160 (metrics.get :field-height)]))
        prefix (.. "zahl-" (tostring (next-counter)))
        ids {}
        field-id (.. prefix ".text")
        minus-id (.. prefix ".minus")
        plus-id (.. prefix ".plus")
        tree (number-tree prefix opts x y w h ids)
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
        godot? (or (= opts.arrows :spin) (= opts.arrows :bar))
        ;; Zahlenfelder wie Godot: Der Wert zeigt den Zeiger ↔ (ziehbar) wie die Vektorfelder.
        field-pointer (if godot? {:hit true :drag true :capture true :cursor :ew-resize}
                          {:hit true :drag true :capture true})
        found (fn [id] (. ids id))
        ;; Tabellen ohne Schlüssel nil: Ein Feld mit Leiste hat keine Schrittknöpfe.
        listed (fn [names value]
                 (let [out {}]
                   (each [_ name (ipairs names)]
                     (let [id (found name)] (when id (tset out id value))))
                   out))
        bases (let [out {}]
                (tset out (found field-id) field-pointer)
                (each [_ name (ipairs [(.. minus-id ".symbol") (.. plus-id ".symbol") (.. prefix ".spur")
                                       (.. prefix ".fuellung")])]
                  (let [id (found name)] (when id (tset out id {:hit false}))))
                out)
        record (remember :number prefix {:root root :field (. ids field-id)
                                         :background (. ids (.. prefix ".hintergrund"))
                                         :frame (. ids (.. prefix ".rahmen"))
                                         :minus (. ids minus-id) :plus (. ids plus-id)
                                         :minus-symbol (. ids (.. minus-id ".symbol"))
                                         :plus-symbol (. ids (.. plus-id ".symbol"))
                                         :elements (listed [field-id minus-id plus-id (.. prefix ".hintergrund")
                                                            (.. prefix ".rahmen")] true)
                                         ;; Die Symbole der Schrittknöpfe und die Leiste färben sich mit (gesperrt),
                                         ;; ohne Treffer.
                                         :pointers (listed [field-id minus-id plus-id (.. minus-id ".symbol")
                                                            (.. plus-id ".symbol") (.. prefix ".hintergrund")
                                                            (.. prefix ".spur") (.. prefix ".fuellung")] true)
                                         :pointer-base bases
                                         :focus (. ids field-id) :value 0 :saved 0 :on-change opts.on-change
                                         :min opts.min :max opts.max :step opts.step
                                         :hold-target nil :hold-age 0 :value-drag false
                                         :drag-pixels opts.drag-pixels :coarse (or opts.coarse 1)
                                         :repeat (not= opts.repeat false)
                                         :gated (= opts.edit :double-click) :editing false
                                         :placeholder (and opts.placeholder (. ids (.. prefix ".platzhalter")))
                                         :allow-empty (= opts.allow-empty true) :empty false
                                         :codec opts.codec :state {:value 0}})]
    (set record.enabled (not= opts.enabled false))
    ;; Für das spätere Umlegen (Inspektor beim Ziehen): Schwelle und Rand der Schrittknöpfe.
    (set record.steps (. ids (.. prefix ".schritte")))
    (set record.arrows-left (= opts.arrows :left))
    (set record.arrow-zone (or opts.arrow-zone ARROW-ZONE))
    (set record.text-left (or opts.text-left 0))
    ;; Zahlenfelder wie Godot: Art, Spur und Füllung, Breite des Felds für den Füllstand.
    (set record.spin (= opts.arrows :spin))
    (set record.bar (= opts.arrows :bar))
    (set record.bar-track (. ids (.. prefix ".spur")))
    (set record.bar-fill (. ids (.. prefix ".fuellung")))
    (set record.bar-width w)
    (set record.spin-shown false)
    (set record.spin-height h)
    (set record.focus-fallback opts.focus-fallback)
    (engine.set-element-style-property record.frame 0 0 0 0 0)
    ;; Das erhabene Segment schließt bündig an das Feld an; nur die äußeren Ecken rechts sind rund
    ;; (Ecken oben links, oben rechts, unten rechts, unten links).
    (when (and (widgets-theme.standard?) (not record.arrows-left) (not record.spin) (not record.bar))
      (let [r (metrics.get :radius)]
        (engine.set-element-style-property record.minus 3 0 0 0 0)
        (engine.set-element-style-property record.plus 3 0 r r 0)))
    (if (and (= opts.value nil) record.allow-empty)
        (do
          (set record.empty true)
          (set record.state.value (or opts.min 0))
          (engine.set-element-text record.field ""))
        (set-number record (or opts.value 0) {}))
    ;; Ein anfangs leeres Feld merkt sich nil (nicht false), damit Escape den Leerzustand zurückbringt
    ;; (saved == nil heißt: der Platzhalter gilt).
    (set record.saved (if record.empty nil record.state.value))
    (clear-placeholder record)
    (set-enabled record record.enabled)
    (when record.gated
      ;; Eingabe erst auf Anforderung: Das Feld steht nicht in der Tabelle der Textfelder, solange es nicht bearbeitet
      ;; wird.
      (let [routes (routes-under opts.parent)]
        (set record.routes routes)
        (set record.edit-options (. routes.edits record.field))
        (tset routes.edits record.field nil)))
    record))

;; --- Auswahlfeld ---

(fn normalized-items [items]
  "Einträge {id label}: Texte werden zu Einträgen mit dem Text als Kennung."
  (let [result []]
    (each [index item (ipairs (or items []))]
      (if (= (type item) :string)
          (table.insert result {:id item :label item})
          (table.insert result {:id (or item.id item.label (tostring index)) :label (or item.label item.id "")
                                :enabled item.enabled})))
    result))

(fn choice-label [record]
  (var found nil)
  (each [_ item (ipairs record.items) &until found]
    (when (= item.id record.state.value) (set found item.label)))
  (or found ""))

(fn draw-choice [record]
  ;; Ohne gewählten Eintrag zeigt ein Auswahlfeld mit :placeholder diesen Text gedämpft (etwa „Vorgabe“), statt
  ;; leer zu stehen; mit Eintrag wieder in der Textfarbe.
  (let [label (choice-label record)
        empty (and (= label "") record.placeholder-text (not= record.placeholder-text ""))]
    (engine.set-element-text record.label (if empty record.placeholder-text label))
    (when (not= record.placeholder-on (and empty true))
      (set record.placeholder-on (and empty true))
      ;; Die Beschriftung des erhabenen Auswahlfelds (Standardthema) trägt die Knopfrolle: Gesperrt nimmt sie deren
      ;; Deckkraft (`:disabled-alpha-raised`); `:body` kennt keinen gesperrten Zustand.
      (let [role (engine.style-role (if empty :dim (if (and (not record.arrow-box) (not record.stepper)
                                                             (widgets-theme.standard?))
                                                        :button :body)))]
        (when role (engine.set-element-style record.label role)))))
  (engine.set-element-pointer record.root {:hit true :disabled (not record.enabled)})
  ;; Pfeilfeld und Pfeilpaar nehmen den Treffer selbst (Hover der Rolle); der Pfeil allein bleibt ohne.
  (engine.set-element-pointer record.arrow {:hit (or record.arrow-box record.stepper) :disabled (not record.enabled)})
  (when record.arrow-box
    (engine.set-element-pointer record.arrow-symbol {:disabled (not record.enabled)}))
  (when record.stepper
    (each [_ id (ipairs [record.step-minus record.step-plus])]
      (engine.set-element-pointer id {:hit true :disabled (not record.enabled)}))
    (each [_ id (ipairs [record.step-minus-symbol record.step-plus-symbol])]
      (engine.set-element-pointer id {:disabled (not record.enabled)}))))

(fn choose [record id callbacks]
  (set record.state.value id)
  (draw-choice record)
  (call record id callbacks))

(fn install-bridge [record callbacks]
  "Legt den Rückruf des Menüs in die Tabelle des aktuellen Skripts (einmal je Öffnen)."
  (let [name (.. record.prefix ".waehlen")]
    (tset callbacks name (fn [id _item] (choose record id callbacks)))
    name))

(fn choice-index [record]
  (var index 0)
  (each [i item (ipairs record.items) &until (> index 0)]
    (when (= item.id record.state.value) (set index i)))
  index)

(fn open-choice [record callbacks]
  (when (and record.enabled record.root (engine.element? record.root))
    (let [name (install-bridge record callbacks)
          field? (= record.popup :field)
          items (let [result []]
                  (each [_ item (ipairs record.items)]
                    (table.insert result {:id item.id :label item.label :enabled (not= item.enabled false)
                                          :checked (and (not field?) (= item.id record.state.value))}))
                  result)
          (ax ay aw ah) (engine.element-rect record.root)
          ;; :popup :field: in Feldbreite, ohne Hakenspalte, unten öffnend, in der unteren Bildhälfte nach oben,
          ;; die gewählte Zeile beim Öffnen hervorgehoben.
          place (if field?
                    {:gap (if (> (+ ay (/ ah 2)) (/ (. record.area 2) 2)) 2 0)
                     :side (if (> (+ ay (/ ah 2)) (/ (. record.area 2) 2)) :above :below) :align :left}
                    {:gap (metrics.get :gap-small) :side :auto :align :left})
          index (choice-index record)]
      (set record.open (menus.open-popup {:anchor record.root :area record.area
                                          :items items :on-action name
                                          :font record.font :size record.size
                                          :width (and field? aw) :check (if field? false nil)
                                          :active (and field? (> index 0) index)
                                          :place place})))))

(fn choice-tree [prefix opts x y w h ids]
  (let [root-id (.. prefix ".root")
        label-id (.. prefix ".text")
        arrow-id (.. prefix ".pfeil")
        symbol (metrics.get :number-step-symbol)
        gap (metrics.get :gap)
        inset (metrics.get :field-inset)
        arrow-box? (or opts.arrow-box opts.stepper)
        label [:text {:id label-id :text "" :style (if (and (not arrow-box?) (widgets-theme.standard?)) :button :body)
                      :padding 0 :size (or opts.size (metrics.get :font-body))
                      :font opts.font :margin (if arrow-box? [4 0 0 0] nil)}]
        zone (or opts.arrow-zone 25)
        stepper [:box {:id (.. prefix ".schritte") :layout :line :dir :row :align :center :width zone :height h
                       :color [0 0 0 0]}
                 [:box {:id (.. prefix ".minus") :color [0 0 0 0] :width (math.floor (/ zone 2)) :height h
                        :layout :stack :pointer {:hit true}}
                  [:box {:id (.. prefix ".minus.symbol") :style :symbol :form :triangle-left :form-hard true
                         :width 4 :height 7 :align-x :center :align-y :center :pointer {:ignore true}}]]
                 [:box {:id (.. prefix ".plus") :color [0 0 0 0] :width (- zone (math.floor (/ zone 2))) :height h
                        :layout :stack :pointer {:hit true}}
                  [:box {:id (.. prefix ".plus.symbol") :style :symbol :form :triangle-right :form-hard true
                         :width 4 :height 7 :align-x :center :align-y :center :pointer {:ignore true}}]]]
        ;; Pfeilfeld rechts: Kasten der Rolle (Hover), gefülltes Dreieck nach unten (7 × 4, Pixelgrafik).
        arrow-box [:box {:id arrow-id :style (or opts.arrow-role :button) :width 14 :height (math.max 1 (- h 2))
                         :margin [0 0 1 0] :layout :stack :padding [0 0 0 0] :pointer {:hit true}}
                   [:box {:id (.. arrow-id ".symbol") :style :symbol :form :triangle-down :form-hard true
                          :width 7 :height 4 :align-x :center :align-y :center :pointer {:ignore true}}]]
        legacy-arrow [:box {:id arrow-id :style :symbol :width symbol :height symbol :symbol "chevron-down"
                            :symbol-size symbol :align-y :center :pointer {:ignore true}}]
        ;; Im Standardthema ist das Auswahlfeld erhaben wie ein Knopf (`:button`); Felder mit eigenem Pfeilfeld und die
        ;; Adwaita-Themen behalten das eingelassene Feld.
        tree [:box {:id root-id :rect [x y w h] :style (if (and (not arrow-box?) (widgets-theme.standard?)) :button :entry)
                    :layout :line :dir :row
                    :align :center :gap (if arrow-box? 0 gap)
                    :padding [(if arrow-box? 0 inset) 0 (if arrow-box? 0 inset) 0]
                    :pointer {:hit true} :focusable true :takes-arrows true}]]
    (when opts.stepper (table.insert tree stepper))
    (table.insert tree label)
    (table.insert tree [:spacer {:grow 1}])
    ;; Der Pfeil gehört zur Winkelfamilie des Symbolsets (wie die Schrittknöpfe der Zahlenfelder).
    (table.insert tree (if opts.arrow-box arrow-box legacy-arrow))
    tree))

(fn choice [options]
  "Auswahlfeld: eine Zeile aus einer Liste, Popup unten/oben, Tastatur. options: :parent :rect :items :value
  :on-change :enabled :area :font :size :placeholder (Text ohne Eintrag). Für Anwendungsstile, alles Optionen:
  :arrow-box (eigenes Pfeilfeld rechts, Rolle :arrow-role Vorgabe :button, gefülltes Dreieck), :stepper (Pfeilpaar
  links schaltet um ±1, rechte Taste ±10), :popup :field (Popup in Feldbreite ohne Hakenspalte, unten, in der unteren
  Bildhälfte oben)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 220 (metrics.get :field-height)]))
        prefix (.. "wahl-" (tostring (next-counter)))
        ids {}
        root-id (.. prefix ".root")
        label-id (.. prefix ".text")
        arrow-id (.. prefix ".pfeil")
        tree (choice-tree prefix opts x y w h ids)
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
        elements {(. ids root-id) true (. ids label-id) true (. ids arrow-id) true}
        record (remember :choice prefix {:root root :label (. ids label-id) :arrow (. ids arrow-id)
                                         :arrow-box opts.arrow-box :stepper opts.stepper
                                         :arrow-symbol (. ids (.. arrow-id ".symbol"))
                                         :step-minus (. ids (.. prefix ".minus")) :step-plus (. ids (.. prefix ".plus"))
                                         :step-minus-symbol (. ids (.. prefix ".minus.symbol"))
                                         :step-plus-symbol (. ids (.. prefix ".plus.symbol"))
                                         :popup opts.popup
                                         :elements elements
                                         :pointers {(. ids root-id) true}
                                         :focus (. ids root-id) :on-change opts.on-change
                                         :items (normalized-items opts.items) :state {:value opts.value}
                                         :placeholder-text opts.placeholder :placeholder-on false
                                         :area (or opts.area DEFAULT-AREA) :font opts.font :size opts.size})]
    (when opts.stepper
      (each [_ key (ipairs [:step-minus :step-plus])]
        (when (. record key) (tset elements (. record key) true))))
    (set record.enabled (not= opts.enabled false))
    (if (not record.state.value)
        (when (> (length record.items) 0) (set record.state.value (. record.items 1 :id))))
    (draw-choice record)
    (set record.open nil)
    record))

;; --- Regler ---

(fn bed-geometry [record x y w h]
  "Maße von Bett, Mulde, Füllung und Griff des Reglers. Liefert Tabelle mit den
  Rechtecken. Der Griff ist :thumb-width lang (Vorgabe 8) und quer :thumb-height hoch (Vorgabe: Querachse minus 2),
  die Mulde sitzt quer :well-inset (Vorgabe 3) innen und längs 2; die Füllung läuft von :origin (Wert) oder vom
  Anfang bis zur Griffmitte, zweiseitig, wenn der Ursprung gesetzt ist."
  (let [vertical (= record.axis :y)
        extent (if vertical h w)
        cross (if vertical w h)
        size (or record.thumb-width 8)
        travel (math.max 1 (- extent size))
        t (model.slider-fraction record.state.value record.min record.max)
        ;; unten ist der Anfang: senkrecht wächst der Wert nach oben
        offset (math.floor (+ 0.5 (* t travel)))
        cross-inset (or record.well-inset 3)
        thickness (or record.thumb-height (- cross 2))
        thumb-cross (math.floor (/ (- cross thickness) 2))
        start-along (if vertical (+ y (- extent size offset)) (+ x offset))
        center (+ start-along (/ size 2))
        anchor (when record.origin
                 (let [f (model.slider-fraction record.origin record.min record.max)
                       o (math.floor (+ 0.5 (* f travel)))]
                   (+ (if vertical (+ y (- extent size o)) (+ x o)) (/ size 2))))
        low-edge (if vertical y x)
        high-edge (+ low-edge extent)
        from (if anchor (math.min anchor center)
                 vertical center
                 (+ low-edge 2))
        to (if anchor (math.max anchor center)
               vertical (- high-edge 2)
               center)]
    {:vertical vertical
     :bed [x y w h]
     :well (if vertical
               [(+ x cross-inset) (+ y 2) (- w (* 2 cross-inset)) (- h 4)]
               [(+ x 2) (+ y cross-inset) (- w 4) (- h (* 2 cross-inset))])
     :fill (if vertical
               [(+ x cross-inset) from (- w (* 2 cross-inset)) (math.max 0 (- to from))]
               [from (+ y cross-inset) (math.max 0 (- to from)) (- h (* 2 cross-inset))])
     :thumb (if vertical
                [(+ x thumb-cross) start-along thickness size]
                [start-along (+ y thumb-cross) size thickness])}))

(fn draw-bed-slider [record]
  (let [(x y w h) (rect-of record.root)
        g (bed-geometry record x y w h)]
    (set-place record.bed (table.unpack g.bed))
    (set-place record.track (table.unpack g.well))
    (set-place record.fill (table.unpack g.fill))
    (engine.set-element-hidden record.fill (<= (. g.fill (if g.vertical 4 3)) 0))
    (set-place record.thumb (table.unpack g.thumb))
    (when record.label
      (engine.set-element-text record.label (if record.text-record
                                                (record.text-record record.state.value)
                                                (tostring record.state.value))))
    record))

(fn draw-slider [record]
  (if record.bed
      (draw-bed-slider record)
      (let [(x y w h) (rect-of record.root)
            vertical (= record.axis :y)
            t (model.slider-fraction record.state.value record.min record.max)
            size (math.min 14 (if vertical w h))
            ;; Die Bahn ist schmaler als der Regler (:slider-track, mittig); der Griff behält seine Größe und steht über
            ;; sie hinaus. Mit den Maßen der Adwaita-Themen (12) ist sie so hoch wie der Regler.
            thin (math.min (metrics.get :slider-track) (if vertical w h))
            along (/ (- (if vertical w h) thin) 2)]
        (if vertical
            (let [travel (math.max 0 (- h size))
                  top (+ y (* travel (- 1 t)))]
              (set-place record.track (+ x along) y thin h)
              (set-place record.fill (+ x along) (+ top (/ size 2)) thin (math.max 1 (- (+ y h) (+ top (/ size 2)))))
              (set-place record.thumb x top w size))
            (let [travel (math.max 0 (- w size))
                  left (+ x (* travel t))]
              (set-place record.track x (+ y along) w thin)
              ;; Die Füllung reicht von x bis zur Griffmitte. Stünde hier die Griffmitte als *Breite*, ragte der
              ;; Balken um x über den Regler (und beim Farbwähler über das Panel) hinaus.
              (set-place record.fill x (+ y along) (math.max 1 (- (+ left (/ size 2)) x)) thin)
              (set-place record.thumb left y size h)))
        (when record.label
          (engine.set-element-text record.label (if record.text-record
                                                    (record.text-record record.state.value)
                                                    (tostring record.state.value))))
        record)))

(fn set-slider [record value callbacks]
  (let [stepped (model.quantize value (or record.step 0) record.min record.max)]
    (when (not= stepped record.state.value)
      (set record.state.value stepped)
      (draw-slider record)
      (call record stepped callbacks))
    stepped))

(fn slider [options]
  "Regler: stufenloser Wert, Klick, Ziehen und Tasten, waagerecht oder senkrecht, optional Zahl. options:
  :parent :rect :value :min :max :step :axis :text :format :on-change :enabled :font :size. Für Anwendungsstile, alles
  Optionen: :bed (Bett mit eingerückter Mulde; Rolle :bed-role), :thumb-width (Vorgabe 8), :thumb-height (quer, Vorgabe
  Querachse minus 2), :well-inset (quer, Vorgabe 3), :origin (Wert, ab dem die Füllung zweiseitig läuft, etwa 0 beim Pan),
  :fill-role, :track-role, :thumb-role (Rollennamen je Exemplar), :default (Doppelklick setzt diesen Wert),
  :absolute (Druck setzt den Griff mit der Mitte unter den Zeiger, Ziehen bleibt absolut)."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 (metrics.get :slider-width) (metrics.get :slider-height)]))
        prefix (.. "regler-" (tostring (next-counter)))
        ids {}
        root-id (.. prefix ".root")
        bed-id (.. prefix ".bett")
        track-id (.. prefix ".spur")
        fill-id (.. prefix ".fuellung")
        thumb-id (.. prefix ".griff")
        label-id (.. prefix ".text")
        label-box-id (.. prefix ".textfeld")
        tree [:free {:id root-id :rect [x y w h]}]]
    (when opts.bed
      (table.insert tree [:box {:id bed-id :style (or opts.bed-role :slider-track) :pointer {:ignore true}}]))
    ;; drag und capture: Ohne drag meldet der Zeiger kein drag-move, und der Regler ließe sich nicht ziehen.
    (table.insert tree [:box {:id track-id :style (or opts.track-role :slider-track)
                              :pointer {:hit true :capture true :drag true}}])
    (table.insert tree [:box {:id fill-id :style (or opts.fill-role :slider-fill) :pointer {:ignore true}}])
    (table.insert tree [:box {:id thumb-id :style (or opts.thumb-role :slider-thumb)
                              :pointer {:hit true :capture true :drag true}
                              :focusable true :takes-arrows true}])
    ;; Zahl rechts neben dem Regler, im Stapel senkrecht mittig.
    (table.insert tree [:free {:id label-box-id :layout :stack}
                        [:text {:id label-id :style :body :size (metrics.get :font-body) :align-y :center
                                :pointer {:ignore true}}]])
    (let [root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
          record (remember :slider prefix {:root root :track (. ids track-id) :fill (. ids fill-id)
                                            :thumb (. ids thumb-id) :label (when opts.text (. ids label-id))
                                            :label-box (. ids label-box-id)
                                            :bed (when opts.bed (. ids bed-id))
                                            :elements {(. ids root-id) true (. ids track-id) true
                                                       (. ids fill-id) true (. ids thumb-id) true
                                                       (. ids label-id) true}
                                            :pointers {(. ids root-id) true (. ids track-id) true
                                                       (. ids thumb-id) true}
                                            ;; Diese Angaben bleiben beim Sperren/Scharfschalten erhalten.
                                            :pointer-base {(. ids track-id) {:hit true :capture true :drag true}
                                                           (. ids thumb-id) {:hit true :capture true :drag true}}
                                            :focus (. ids thumb-id) :on-change opts.on-change
                                            :min (or opts.min 0) :max (or opts.max 1) :step opts.step
                                            :axis (or opts.axis :x) :text-record opts.format
                                            :thumb-width opts.thumb-width :thumb-height opts.thumb-height
                                            :well-inset opts.well-inset :origin opts.origin
                                            :default opts.default :absolute opts.absolute
                                            :state {:value 0} :dragging false :drag-value 0})]
      (set record.enabled (not= opts.enabled false))
      (set record.state.value (model.quantize (or opts.value record.min) (or opts.step 0) record.min record.max))
      (set-place record.label-box (+ x w 8) y 120 h)
      (draw-slider record)
      (engine.set-element-hidden record.label (not opts.text))
      (set-enabled record record.enabled)
      (when record.bed (tset record.elements record.bed true))
      record)))

;; --- Suchfeld ---

(fn search-text-of [record]
  (or (engine.element-text record.query) ""))

(fn search-match [record backwards]
  "Sucht den nächsten Treffer im Ziel und wählt ihn dort aus. Liefert Trefferzahl oder 0."
  (let [target record.target
        query (search-text-of record)]
    (if (or (not target) (not (engine.element? target)) (= (length query) 0))
        (do (set record.matches 0) 0)
        (let [content (or (engine.element-text target) "")
              cursor (or (engine.text-caret target) 0)
              (first last _wrapped) (if backwards
                                        (text-search.find-text-before content query cursor
                                                                      record.case-sensitive record.whole-word)
                                        (text-search.find-text-wrapping content query cursor
                                                                       record.case-sensitive record.whole-word))]
          (if first
              (do (engine.set-text-edit target first last)
                  (set record.match-first first)
                  (set record.match-last last)
                  (set record.matches (text-search.count-text content query record.case-sensitive record.whole-word))
                  record.matches)
              (do (set record.match-first nil)
                  (set record.match-last nil)
                  (set record.matches 0)
                  0))))))

(fn search-status [record]
  (when record.status
    (engine.set-element-text record.status
                             (if (not record.target) (t :w.form.search_no_target)
                                 (= record.matches 0) (t :w.form.search_no_match)
                                 (t :w.form.search_matches {:n record.matches})))))

(fn replace-search [record callbacks]
  (let [target record.target
        replacement (or (and record.replacement (engine.element-text record.replacement)) "")
        content (and target (engine.element-text target))
        (first last) (values record.match-first record.match-last)]
    (when (and target content first last)
      (let [(text _end) (text-search.replace-match-text content first last replacement)]
        (engine.set-element-text target text)
        (engine.set-text-edit target (+ first (length replacement)) (+ first (length replacement)))
        (call record text callbacks)
        (search-match record false)
        (search-status record)))))

(fn search [options]
  "Suchfeld mit Löschen, Weiter/Zurück, Groß/klein, ganzem Wort und optional Ersetzen. options: :parent :rect
  :target (Textelement, dessen Text durchsucht wird) :replace :on-change :on-submit :enabled :font :size."
  (let [opts (or options {})
        (x y w h) (table.unpack (or opts.rect [0 0 320 (metrics.get :field-height)]))
        prefix (.. "suche-" (tostring (next-counter)))
        ids {}
        root-id (.. prefix ".root")
        query-id (.. prefix ".text")
        clear-id (.. prefix ".leeren")
        prev-id (.. prefix ".zurueck")
        next-id (.. prefix ".weiter")
        case-id (.. prefix ".gross")
        word-id (.. prefix ".wort")
        status-id (.. prefix ".stand")
        replace-id (.. prefix ".ersetzen")
        replacement-id (.. prefix ".ersatz")
        button 30
        replace? (= opts.replace true)
        query-w (- w (* 4 button))
        query-h (if replace? (- (/ h 2) 2) h)
        ;; Text-Umschalter als Kasten mit Textkind: Ein Textelement mit Rollenfläche beginnt seine Zeile am
        ;; Rechteck statt in dessen Mitte. Der Stapel zentriert den Text; die Auswahlfarbe
        ;; der Rolle wird im Ereignisweg auf das Textkind durchgereicht.
        toggle (fn [id text tx]
                 [:box {:id id :style :check :layout :stack
                        :rect [tx (+ y (/ h 2) 2) 30 (- (/ h 2) 2)]
                        :pointer {:hit true}}
                  [:text {:id (.. id ".label") :text text :style :check :size (metrics.get :font-body) :padding 0
                          :align-x :center :align-y :center
                          :pointer {:ignore true}}]])
        tree [:free {:id root-id :rect [x y w h]}
              [:box {:id (.. prefix ".hintergrund") :style :entry :rect [x y query-w query-h]
                     :pointer {:hit true}}]
              ;; Das Suchfeld ordnet seinen Text im Stapel an: links mit Innenabstand, senkrecht mittig.
              [:free {:id (.. prefix ".feld") :rect [x y query-w query-h] :layout :stack}
               [:text {:id query-id :text "" :style :body :focusable true :takes-arrows true
                       :margin [(metrics.get :field-inset) 0 (metrics.get :field-inset) 0] :size (metrics.get :font-body) :align-y :center
                       :pointer {:hit true}
                       :text-edit {:max-length 512 :drag-select true :keep-focus true
                                   :on-change (when opts.on-change (.. prefix ".change"))}}]]
              [:box {:id clear-id :style :button :symbol "window-close" :symbol-size (metrics.get :icon-size-small)
                     :rect [(+ x query-w) y button query-h]
                     :pointer {:hit true}}]
              [:box {:id prev-id :style :button :symbol "arrow-left" :symbol-size (metrics.get :icon-size-small)
                     :rect [(+ x query-w button) y button query-h]
                     :pointer {:hit true}}]
              [:box {:id next-id :style :button :symbol "arrow-right" :symbol-size (metrics.get :icon-size-small)
                     :rect [(+ x query-w (* 2 button)) y button query-h]
                     :pointer {:hit true}}]
              [:box {:id replace-id :style :button :symbol "swap" :symbol-size (metrics.get :icon-size-small)
                     :rect [(+ x query-w (* 3 button)) y button query-h]
                     :pointer {:hit true}}]
              (toggle case-id "Aa" x)
              (toggle word-id "W" (+ x 34))
              [:text {:id status-id :text "" :style :dim :size (metrics.get :font-body) :align-y :center
                      :rect [(+ x 70) (+ y (/ h 2) 2) (- w 74) (- (/ h 2) 2)]
                      :pointer {:ignore true}}]
              [:box {:id (.. prefix ".rahmen") :style :entry :rect [x y query-w query-h] :hidden true
                     :pointer {:ignore true}}]]
        tree (if replace?
                 (do (table.insert tree 9
                                   [:text {:id replacement-id :text "" :style :entry :focusable true :takes-arrows true
                                           :rect [x (+ y (/ h 2) 2) (- w (* 4 button)) (- (/ h 2) 2)]
                                           :text-edit {:max-length 512 :drag-select true}}])
                     tree)
                 tree)
        root (ui.build-under tree {:parent opts.parent :ids ids :routes (routes-under opts.parent)})
        record (remember :search prefix {:root root :query (. ids query-id)
                                          :background (. ids (.. prefix ".hintergrund"))
                                          :frame (. ids (.. prefix ".rahmen"))
                                          :clear (. ids clear-id) :previous (. ids prev-id) :next (. ids next-id)
                                          :case-toggle (. ids case-id) :case-label (. ids (.. case-id ".label"))
                                          :word-toggle (. ids word-id) :word-label (. ids (.. word-id ".label"))
                                          :status (. ids status-id) :replace-button (. ids replace-id)
                                          :replacement (when replace? (. ids replacement-id))
                                          :elements {(. ids root-id) true (. ids query-id) true (. ids clear-id) true
                                                     (. ids prev-id) true (. ids next-id) true (. ids case-id) true
                                                     (. ids word-id) true (. ids status-id) true
                                                     (. ids replace-id) true (. ids replacement-id) true
                                                     (. ids (.. prefix ".hintergrund")) true
                                                     (. ids (.. prefix ".rahmen")) true}
                                          :pointers {(. ids query-id) true
                                                     (. ids (.. prefix ".hintergrund")) true
                                                     (. ids clear-id) true (. ids prev-id) true
                                                     (. ids next-id) true (. ids case-id) true
                                                     (. ids word-id) true (. ids replace-id) true
                                                     (. ids replacement-id) true}
                                          :focus (. ids query-id) :target opts.target :matches 0 :on-change opts.on-change
                                          :case-sensitive false :whole-word false})]
    (set record.enabled (not= opts.enabled false))
    (when record.frame (engine.set-element-style-property record.frame 0 0 0 0 0))
    (engine.set-element-selected record.case-toggle false)
    (engine.set-element-selected record.case-label false)
    (engine.set-element-selected record.word-toggle false)
    (engine.set-element-selected record.word-label false)
    (when (not replace?) (engine.set-element-hidden record.replace-button true))
    (set-enabled record record.enabled)
    (search-status record)
    record))

;; --- Ereignisweg ---

(fn entry-handle [record kind target button key dx dy callbacks]
  (cond
    (= kind :press)
    (do (when (and (= button 1) (not record.focused)) (set record.saved (or (engine.element-text record.field) "")))
        (engine.focus-element record.field))
    (= kind :key)
    (when (= key KEY-ESCAPE) (restore-field record callbacks))
    nil)
  record)

(fn area-handle [record kind target button key dx dy callbacks]
  (cond
    (= kind :press)
    (do (when (= button 1)
          (if (= target record.thumb)
              (do (set record.dragging true)
                  (set record.press-y (engine.text-index-at record.field 0 0))
                  (set record.press-offset record.offset))
              (when (and target (inside? target record.viewport))
                (engine.focus-element record.field))))
        (when (and (= button 1) (= target record.field)) (engine.focus-element record.field)))
    (= kind :wheel)
    (when (and (not= dy 0) (inside? target record.root))
      (let [maximum (scroll-maximum record)]
        (set record.offset (model.clamp (+ record.offset (* -40 (or dy 0))) 0 maximum))
        (engine.set-element-scroll record.viewport 0 record.offset)))
    (= kind :drag-move)
    (when (and record.dragging (= button 1))
      (let [(_ _ _ view-height) (rect-of record.viewport)
            thumb (thumb-height record)
            free (math.max 0 (- view-height thumb))
            maximum (scroll-maximum record)
            ratio (if (> free 0) (/ maximum free) 0)]
        (set record.offset (model.clamp (+ record.offset (* (/ dy (unit-scale)) ratio)) 0 maximum))
        (engine.set-element-scroll record.viewport 0 record.offset)))
    (= kind :release)
    (set record.dragging false)
    (= kind :drag-end)
    (set record.dragging false)
    (= kind :key)
    (when (and record.focused (= (engine.focused-element) record.field)
               (or (= key KEY-UP) (= key KEY-DOWN) (= key 77) (= key 75)))
      (let [(_ _ _ view-height) (rect-of record.viewport)
            maximum (scroll-maximum record)
            delta (if (or (= key KEY-UP) (= key 75)) (+ view-height) (- view-height))]
        (set record.offset (model.clamp (+ record.offset delta) 0 maximum))
        (engine.set-element-scroll record.viewport 0 record.offset)))
    nil)
  record)

(fn select-all-number [record]
  "Wählt den ganzen Wert des Zahlfelds im nächsten Schritt: Tippen ersetzt ihn (wie in Blender und Godot). Gleich
  gesetzt würde die Auswahl überschrieben, weil die Engine Marke und Wortauswahl nach dem Ereignis setzt."
  (set record.select-at (+ (engine.raw.engine_step_number) 1)))

(fn start-edit [record]
  ":edit :double-click: beginnt die Eingabe. Das Feld kommt in die Tabelle der Textfelder; ui_text nimmt es im
  selben Schritt an, der ganze Wert wird im nächsten gewählt."
  (when (and record.gated record.routes (not record.editing) record.enabled)
    (set record.editing true)
    (set record.saved (if record.empty nil record.state.value))
    (set record.edit-step (engine.raw.engine_step_number))
    (tset record.routes.edits record.field record.edit-options)
    (engine.focus-element record.field)
    (select-all-number record)))

(fn stop-edit [record]
  "Beendet die Eingabe: das Feld verlässt die Tabelle, ui_text gibt es frei; der Text zeigt den Wert."
  (when (and record.gated record.editing)
    (set record.editing false)
    (set record.select-at nil)
    (when record.routes (tset record.routes.edits record.field nil))
    (engine.set-element-text record.field (number-text record))
    (engine.clear-text-edit record.field)))

(fn step-number-by [record sign multiplier callbacks]
  (set-number record (+ record.state.value (* sign multiplier (or record.step 1))) callbacks))

(fn godot-number? [record] (or record.spin record.bar))

(fn drag-scale [record]
  "Wert je dp beim Ziehen im Wert: mit Leiste der Bereich über die Breite der Leiste (ein Zug über die ganze Leiste
  läuft den Bereich ab, wie Godot), sonst :step/8 (gedämpft)."
  (if (and record.bar record.min record.max (> record.max record.min))
      (/ (- record.max record.min) (math.max 1 (- (or record.bar-width 1) (* 2 BAR-INSET))))
      (/ (or record.step 1) DRAG-PIXELS)))

(fn usable-focus? [id]
  (and id (engine.element? id) (not (engine.element-hidden? id)) true))

(fn text-like? [id]
  "Ob das Fokusziel ein Textfeld ist: mit Bearbeitungsstand oder ein Textelement (Art 2). Zahlen- und Vektorfelder
  löschen ihren Bearbeitungsstand ohne Fokus, und beim Eintritt (Tab) steht er erst im nächsten Schritt; die Art fängt
  diesen Schritt ab (sonst merkte sich der Zug ein anderes Zahlfeld als Ziel)."
  (or (engine.text-edit? id) (= (engine.element-kind id) 2)))

(fn note-focus-before [record focus]
  "Merkt je Schritt (außer im Zug) das Fokusziel; beim Druck steht hier also das Ziel unmittelbar davor, kein
  beliebig altes."
  (set record.focus-before focus))

(fn area-fallback [get-area]
  "`:focus-fallback` für eine Fläche (Rollbereich, Bereich der Parameter): eine Funktion, die die Fläche liefert und
  sie beim ersten Bedarf fokussierbar macht. Ein nicht fokussierbarer Kasten gäbe den Fokus an sein erstes Feld weiter,
  ein Textfeld; von Anfang an fokussierbar änderte er die Tab-Folge. Die Fläche hat keine Fokusrolle, also keinen
  Fokusrahmen."
  (var marked nil)
  (fn []
    (let [area (get-area)]
      (when (and area (engine.element? area) (not= marked area))
        (set marked area)
        (engine.set-element-focus area {:focusable true}))
      area)))

(fn try-focus [id]
  "Setzt den Fokus und liefert, ob er dort steht: `focus_set` lehnt verborgene oder gesperrte Vorfahren und Ziele
  außerhalb eines geschobenen Fokusbereichs still ab, und ein nicht fokussierbarer Kasten gäbe ihn weiter."
  (and (usable-focus? id)
       (do (engine.focus-element id) (= (engine.focused-element) id))))

(fn drag-focus-target [record own?]
  "Fokus nach einem Zug im Wert (Zahlen- und Vektorfeld): War unmittelbar vor dem Druck ein Nicht-Textelement außerhalb
  des Widgets fokussiert (`own?` erkennt die eigenen Felder), geht er dorthin zurück; sonst an `:focus-fallback` des
  Aufrufers (Kennung oder Funktion ohne Argument; der Inspektor nennt seinen Rollbereich); gelingt beides nicht, ist
  nichts fokussiert. Ohne Fokus wirken die Kürzel des Editors nicht; das bleibt so. Liefert das neue Ziel oder nil."
  (let [before record.focus-before
        given record.focus-fallback
        fallback (if (= (type given) :function) (given) given)]
    (if (and before (not (own? before)) (not (text-like? before)) (try-focus before)) before
        (try-focus fallback) fallback
        (do (engine.focus-element nil) nil))))

(fn leave-for-drag [record callbacks]
  "Zahlenfelder wie Godot, wie die Vektorfelder: Ein Zug ist keine Eingabe. Getippter, nicht übernommener Text gilt
  zuerst als eigener Befehl: übernommen, solange das Feld noch nicht als ziehend gilt (sonst fiele er in die Gruppe des
  Zugs); dann setzt `drag-focus-target` den Fokus, damit Strg+Z den Zug im Verlauf trifft und nicht
  den Text des Felds."
  (when (= (engine.focused-element) record.field)
    (var committed false)
    (when (not= (or (engine.element-text record.field) "") (number-text record))
      (set record.value-drag false)
      (commit-number record callbacks)
      (set record.saved record.state.value)
      (set record.value-drag true)
      (set record.drag-value record.state.value)
      (set committed true))
    (set record.focused false)
    (set record.pointer-focus false)
    (drag-focus-target record (fn [id] (= id record.field)))
    committed))

(fn number-handle [record kind target button key dx dy callbacks x y wheel-y]
  (cond
    ;; Zahlenfelder wie Godot: gesperrt kein Druck, kein Zug, kein Rad.
    (and (godot-number? record) (not record.enabled)
         (or (= kind :press) (= kind :drag-move) (= kind :wheel) (= kind :double-click)))
    nil
    ;; Zahlenfelder wie Godot: Das Rad ändert den Wert um :step, nur mit Fokus (field-wheel); aufwärts mehr.
    (= kind :wheel)
    (let [amount (if (and wheel-y (not= wheel-y 0)) wheel-y (or dy 0))]
      (when (and record.wheel-on (not= amount 0))
        (step-number-by record (if (> amount 0) 1 -1) 1 callbacks)))
    ;; Ein Doppelklick wählte nur ein „Wort“ (etwa „1“ von „1.5 s“); Tippen hängte an, der Wert war ungültig.
    (= kind :double-click)
    (when (and (= button 1) (= target record.field))
      (if record.gated (start-edit record) (select-all-number record)))
    (= kind :press)
    (when (or (= button 1) (and (= button 3) (> record.coarse 1)))
      (let [multiplier (if (= button 3) record.coarse 1)]
        (cond
          (= target record.minus)
          (do (set record.hold-target (if (= button 1) :minus nil))
              (set record.hold-age 0)
              (step-number-by record -1 multiplier callbacks))
          (= target record.plus)
          (do (set record.hold-target (if (= button 1) :plus nil))
              (set record.hold-age 0)
              (step-number-by record 1 multiplier callbacks))
          :else
          (do (set record.pointer-focus true)
              (when (not (and record.gated record.editing)) (engine.focus-element record.field))
              ;; Ziehen über dem Wert beginnt hier; der erste Schritt kommt nach der Ziehschwelle (4 Bildpunkte).
              (set record.value-drag (not (and record.gated record.editing)))
              (set record.drag-button button)
              (set record.drag-y y)
              (set record.drag-from record.state.value)
              ;; Der ungerundete Stand des Zugs; gerastet wird erst die Ausgabe.
              (set record.drag-value record.state.value)
              (set record.drag-moved false)
              (set record.drag-skip false)))))
    ;; Gehalten: erst nach HOLD-DELAY wiederholen, dann gleichmäßig. Das Ereignis kommt in jedem gehaltenen Schritt;
    ;; ohne die Verzögerung änderte der Knopf 60-mal je Sekunde.
    (= kind :hold)
    (when (and (= button 1) record.repeat record.hold-target (not record.value-drag))
      (set record.hold-age (+ record.hold-age 1))
      (when (and (>= record.hold-age HOLD-DELAY)
                 (= 0 (% (- record.hold-age HOLD-DELAY) HOLD-INTERVAL)))
        (step-number-by record (if (= record.hold-target :minus) -1 1) 1 callbacks)))
    (= kind :drag-move)
    (when (and record.value-drag (= button record.drag-button))
      (if record.drag-pixels
          ;; Fest so viele Bildpunkte je Schritt, gerechnet vom Druckpunkt aus (nach oben mehr); rechte Taste mal
          ;; :coarse.
          (when (and y record.drag-y)
            (let [delta (math.floor (/ (- record.drag-y y) record.drag-pixels))
                  multiplier (if (= button 3) record.coarse 1)]
              (set-number record (+ record.drag-from (* delta (or record.step 1) multiplier)) callbacks)))
          (when (not= (or dx 0) 0)
            ;; Wurde getippter Text übernommen, zählt die Bewegung dieses Ereignisses nicht: Die Sitzung legt je
            ;; Schritt eine Aktion an, und der Text bliebe sonst mit dem ersten Zugschritt eine Aktion.
            (when (and (godot-number? record) (not record.drag-moved))
              (set record.drag-moved true)
              (when (leave-for-drag record callbacks) (set record.drag-skip true)))
            ;; Gedämpft: ein Schritt je DRAG-PIXELS Bildpunkte; Umschalt fein (Zehntel), Strg grob (zehnfach).
            ;; Fortgeschrieben wird der ungerundete Stand (drag-value): Jedes Ereignis zählt nur mit seinem eigenen dx
            ;; und dem jetzt gehaltenen Umschalter, gerastet wird erst die Ausgabe (set-number). Sonst wirkte der
            ;; Umschalter auf die ganze Strecke seit dem Druck, und ein Schritt unter der halben Rasterweite verfiele.
            (if record.drag-skip
              (set record.drag-skip false)
              (let [scale (drag-scale record)]
              (set record.drag-value
                   (model.number-drag (or record.drag-value record.state.value)
                                      (/ (or dx 0) (unit-scale))
                                      {:scale scale :min record.min :max record.max}
                                      {:shift (shift?) :ctrl (ctrl?)}))
              (set-number record record.drag-value callbacks))))))
    (or (= kind :release) (= kind :cancel))
    (do (when (and (= kind :cancel) record.value-drag) (set record.drag-cancelled true))
        (set record.hold-target nil) (set record.hold-age 0) (set record.value-drag false))
    (= kind :drag-end)
    (set record.value-drag false)
    (= kind :key)
    (cond
      (= key KEY-ESCAPE)
      (do (set record.empty (= record.saved nil))
          (set record.state.value (or record.saved record.state.value))
          (engine.set-element-text record.field (number-text record))
          (let [content (engine.element-text record.field)]
            (if (edit-live? record)
                (engine.set-text-edit record.field (length content) (length content))
                (engine.clear-text-edit record.field)))
          (stop-edit record))
      (or (= key KEY-RETURN) (= key KEY-SPACE))
      (if (and record.gated (not record.editing))
          (when (= (engine.focused-element) record.field) (start-edit record))
          (do (commit-number record callbacks)
              (set record.saved (if record.empty nil record.state.value))
              (if record.gated
                  (stop-edit record)
                  ;; Enter: der nächste Text ersetzt den Wert (nur mit Fokus; sonst entstünde eine Auswahl ohne Feld).
                  (when (= (engine.focused-element) record.field) (select-all-number record)))))
      (= key KEY-UP) (step-number-by record 1 1 callbacks)
      (= key KEY-DOWN) (step-number-by record -1 1 callbacks)
      (and record.gated (not record.editing) (= key KEY-RIGHT)) (step-number-by record 1 1 callbacks)
      (and record.gated (not record.editing) (= key KEY-LEFT)) (step-number-by record -1 1 callbacks)
      nil)
    nil)
  record)

(fn choice-step [record amount callbacks]
  "Pfeilpaar links: amount Einträge weiter (negativ zurück), an den Enden geklemmt."
  (let [count (length record.items)]
    (when (> count 0)
      (let [index (math.max 1 (math.min count (+ (math.max 1 (choice-index record)) amount)))]
        (choose record (. record.items index :id) callbacks)))))

(fn choice-handle [record kind target button key _dx _dy callbacks]
  (cond
    (= kind :press)
    (when record.enabled
      (cond
        (and record.stepper (or (= target record.step-minus) (= target record.step-plus)))
        (when (or (= button 1) (= button 3))
          (engine.focus-element record.root)
          (choice-step record (* (if (= target record.step-minus) -1 1) (if (= button 3) 10 1)) callbacks))
        (= button 1)
        (do (engine.focus-element record.root)
            (open-choice record callbacks))))
    (= kind :key)
    (when (and record.enabled (= (engine.focused-element) record.root))
      (cond
        (or (= key KEY-RETURN) (= key KEY-SPACE) (= key KEY-DOWN))
        (do (set record.open-pending true) (set record.open-step (engine.raw.engine_step_number)))
        (or (= key KEY-UP) (= key KEY-LEFT) (= key KEY-RIGHT))
        (let [count (length record.items)]
          (when (> count 1)
            (var index (choice-index record))
            (set index (if (= index 0) 1
                           (if (= key KEY-UP) index
                               (+ (% (+ index (if (= key KEY-LEFT) -2 0)) count) 1))))
            (choose record (. record.items index :id) callbacks)))
        nil))
    nil)
  record)

(fn absolute-fraction [record point]
  "Anteil, wenn die Griffmitte unter dem Zeiger steht: (Zeiger − Anfang − Griff/2) / (Länge − Griff)."
  (let [(rx ry rw rh) (rect-of record.root)
        vertical (= record.axis :y)
        extent (if vertical rh rw)
        size (or record.thumb-width 8)
        travel (math.max 1 (- extent size))
        pos (if vertical (- (+ ry rh) point (/ size 2)) (- point rx (/ size 2)))]
    (model.clamp-unit (/ pos travel))))

(fn slider-handle [record kind target button key dx dy callbacks x y]
  (cond
    (= kind :press)
    (when (= button 1)
      (engine.focus-element record.thumb)
      (set record.dragging true)
      ;; Klick setzt den Wert an die Stelle; Ziehen rechnet danach mit den Pixel-Deltas (:absolute: mit der Stelle).
      (let [(rx ry rw rh) (rect-of record.root)
            point (if (= record.axis :y) y x)
            fraction (if record.absolute
                         (absolute-fraction record point)
                         (model.fraction [rx ry rw rh] point record.axis))]
        (set-slider record (model.slider-value fraction record.min record.max record.step) callbacks))
      nil)
    (= kind :double-click)
    (when (and (= button 1) record.default)
      (set-slider record record.default callbacks))
    (= kind :drag-move)
    (when (and record.dragging (= button 1))
      (if record.absolute
          (let [point (if (= record.axis :y) y x)]
            (when point
              (set-slider record (model.slider-value (absolute-fraction record point) record.min record.max record.step)
                          callbacks)))
          ;; Der senkrechte Regler nimmt dy; ohne Bewegung auf seiner Achse ändert sich nichts.
          (when (not= (if (= record.axis :y) (or dy 0) (or dx 0)) 0)
            (let [(_ _ w h) (rect-of record.root)
                  extent (if (= record.axis :y) h w)
                  direction (if (= record.axis :y) (- (or dy 0)) (or dx 0))
                  fraction (model.clamp (+ (model.slider-fraction record.state.value record.min record.max)
                                           (if (> extent 0) (/ (/ direction (unit-scale)) extent) 0))
                                        0 1)]
              (set-slider record (model.slider-value fraction record.min record.max record.step) callbacks)))))
    (= kind :release)
    (set record.dragging false)
    (= kind :drag-end)
    (set record.dragging false)
    (= kind :key)
    (when (= (engine.focused-element) record.thumb)
      (let [step (or record.step (if (> (- record.max record.min) 0)
                                      (/ (- record.max record.min) 20) 0.05))]
        (cond
          (or (= key KEY-LEFT) (= key KEY-DOWN)) (set-slider record (- record.state.value step) callbacks)
          (or (= key KEY-RIGHT) (= key KEY-UP)) (set-slider record (+ record.state.value step) callbacks)
          (= key KEY-HOME) (set-slider record record.min callbacks)
          (= key KEY-END) (set-slider record record.max callbacks)
          nil)))
    nil)
  record)

(fn search-handle [record kind target button key _dx _dy callbacks]
  (cond
    (= kind :press)
    (do
      (cond
        (= target record.clear)
        (do (engine.set-element-text record.query "")
            (set record.matches 0)
            (search-status record)
            (when (and record.target (engine.element? record.target))
              (engine.set-text-edit record.target 0 0))
            (call record "" callbacks))
        (= target record.next) (search-match record false)
        (= target record.previous) (search-match record true)
        (= target record.replace-button) (replace-search record callbacks)
        (= target record.case-toggle)
        (do (set record.case-sensitive (not record.case-sensitive))
            (engine.set-element-selected record.case-toggle record.case-sensitive)
            (engine.set-element-selected record.case-label record.case-sensitive))
        (= target record.word-toggle)
        (do (set record.whole-word (not record.whole-word))
            (engine.set-element-selected record.word-toggle record.whole-word)
            (engine.set-element-selected record.word-label record.whole-word))
        (and (= button 1) (not= target record.status)) (engine.focus-element record.query)
        nil)
      (search-status record))
    (= kind :key)
    (when (or (= (engine.focused-element) record.query)
              (= (engine.focused-element) record.replacement))
      (cond
        (= key KEY-RETURN)
        (if (and record.replacement (= (engine.focused-element) record.replacement))
            (replace-search record callbacks)
            (search-match record false))
        (= key KEY-DOWN) (search-match record false)
        (= key KEY-UP) (search-match record true)
        (= key KEY-ESCAPE)
        (when (and record.target (engine.element? record.target))
          (engine.set-text-edit record.target 0 0))
        nil)
      (search-status record))
    nil)
  record)

;; --- Schritt und Wächter ---

(fn watch-record [record kind target button key dx dy callbacks step x y wheel-y under]
  (let [handle (. handlers record.kind)]
    (if handle
        (handle record kind target button key dx dy callbacks step x y wheel-y under)
        (case record.kind
          :entry (entry-handle record kind target button key dx dy callbacks)
          :area (area-handle record kind target button key dx dy callbacks)
          :number (number-handle record kind target button key dx dy callbacks x y wheel-y)
          :choice (choice-handle record kind target button key dx dy callbacks)
          :slider (slider-handle record kind target button key dx dy callbacks x y)
          :search (search-handle record kind target button key dx dy callbacks)
          _ nil))))

(fn watch [root-entry callbacks]
  "Wächter der Wurzel :form: Ereignisse einmal je Schritt über alle Einträge, danach die Arbeit je Schritt (Marke
  ins Bild, offene Popups, Zeichenflächen nur bei Änderung)."
  (let [state (store)
        step (engine.raw.engine_step_number)]
    (when (not= state.step step)
      (set state.step step)
      (sweep state step)
      (let [records state.records
            count (engine.ui-event-count)]
        (for [index 1 count]
          (let [(kind target related button x y dx dy _wx wy key _mods) (engine.ui-event index)]
            (when target
              (let [record (find-record target)]
                (when record
                  (watch-record record kind target button key dx dy callbacks step x y wy related))))))
        ;; Der Fokus wird einmal je Schritt gelesen, nicht je Feld (sonst gäbe es im Ruhezustand eine Abfrage von
        ;; focused-element je Feld).
        ;; Zahlenfelder wie Godot: auch das Element unter dem Zeiger nur einmal je Schritt.
        (let [focus (engine.focused-element)
              hovered (engine.hovered-element)
              scale (engine.ui-text-scale)]
          (for [index 1 (length records)]
          (let [record (. records index)]
            (when (engine.element? record.root)
              (ensure-bridge record callbacks)
              (when (not= record.kind :area) (update-entry-frame record focus scale))
              (case record.kind
                :area (update-area record focus)
                :entry (do
                         (let [focused (= focus record.field)]
                           (if (and focused (not record.focused)) (begin-edit record)
                               (and (not focused) record.focused) (end-edit record callbacks)))
                         (when record.selection-clip (update-selection-text record)))
                :number (let [focused (= focus record.field)
                              was-focused record.focused]
                          (when (and record.select-at (>= step record.select-at))
                            (set record.select-at nil)
                            (when focused
                              (text-edit.select-range record.field (length (or (engine.element-text record.field) "")) 0)))
                          ;; Eintritt ohne Zeiger (Tab, Fokus aus dem Skript) wählt den ganzen Wert; ein Klick setzt
                          ;; die Marke.
                          (if (and focused (not record.focused))
                              (do (set record.focused true)
                                  ;; Stand beim Fokus für Escape (sonst gälte der Wert beim Bau).
                                  (when (not record.gated) (set record.saved (if record.empty nil record.state.value)))
                                  (if record.pointer-focus
                                      (set record.pointer-focus false)
                                      (when (not record.gated) (select-all-number record))))
                              (and (not focused) record.focused)
                              (do (set record.focused false) (set record.pointer-focus false)
                                  (when record.editing
                                    (commit-number record callbacks)
                                    (stop-edit record))))
                          ;; Zahlenfelder wie Godot: ▴▾ nur unter dem Zeiger (Wert, Grund, Pfeile) oder mit Fokus, nie
                          ;; gesperrt; der überfahrene Pfeil heller. Das Rad wirkt nur mit Fokus. Der Fokus außerhalb
                          ;; des Werts wird gemerkt (ein Zug gibt ihn dorthin zurück, wie bei den Vektorfeldern).
                          (when (or record.spin record.bar)
                            (field-wheel record (and record.enabled focused true))
                            (when (not record.value-drag)
                              (note-focus-before record focus)))
                          (when record.spin
                            (spin-visible record
                                          (if (and record.enabled
                                                   (or focused record.value-drag
                                                       (and hovered (or (= hovered record.field)
                                                                        (= hovered record.background)
                                                                        (= hovered record.plus) (= hovered record.minus)
                                                                        (= hovered record.steps)))))
                                              true false))
                            (spin-ink record hovered))
                          ;; Der Platzhalter weicht dem Fokus und kommt beim Verlassen eines leeren Felds zurück.
                          (when (and record.placeholder (not= focused was-focused))
                            (clear-placeholder record)))
                :choice (do
                          (when (and record.open (not record.open.entry.open))
                            (set record.open nil))
                          (when (and record.open-pending (< record.open-step step))
                            (set record.open-pending nil)
                            (open-choice record callbacks)))
                _ nil)))))
        (each [_ advance (ipairs advances)]
          (advance records callbacks step))))
    root-entry))

(fn add-root [name root routes]
  "Nimmt eine Wurzel mit dem Wächter der Formulare auf (und :basic für Knöpfe in Popups)."
  (widgets.ensure-root name root routes {:watches [:basic :form]})
  (widgets.set-watch :form watch)
  root)

(fn remove [record]
  "Entfernt ein Widget samt Elementen und Eintrag."
  (when (and record.root (engine.element? record.root)) (engine.remove-element record.root))
  (forget record))

(widgets.set-watch :form watch)
(add-submit :number (fn [record callbacks]
                      (when (not (and record.gated (= record.edit-step (engine.raw.engine_step_number))))
                        (commit-number record callbacks)
                        (if record.gated
                            (stop-edit record)
                            ;; Enter: der nächste Text ersetzt den Wert.
                            (when (= (engine.focused-element) record.field) (select-all-number record))))))

{:add-root add-root :add-handler add-handler :add-submit add-submit :add-advance add-advance :store store :watch watch :remove remove
 :routes-under routes-under :focus-ring-visible focus-ring-visible :next-prefix next-prefix :store-record store-record
 :focus-takes-delete? focus-takes-delete? :remember remember :forget forget
 :text-field text-field :text-area text-area :number number :choice choice :slider slider :search search
 :number-limits number-limits :note-focus-before note-focus-before :drag-focus-target drag-focus-target :area-fallback area-fallback
 :set-enabled set-enabled :set-rect set-rect :set-number set-number :commit-number commit-number :set-slider set-slider
 :open-choice open-choice :choose choose :draw-choice draw-choice
 :normalized-items normalized-items :update-area update-area :reveal-caret reveal-caret
 :search-match search-match :search-status search-status :replace-search replace-search
 :find-record find-record :call call :unit-scale unit-scale :rounded rounded
 :finish-entry (fn [record callbacks] (restore-field record callbacks))
 ;; Vor dem Entfernen eines Felds mit :submit-on-blur: Getipptes gilt wie beim Verlassen.
 :leave-entry (fn [record]
                (when (and record.focused record.submit-on-blur (engine.element? record.field))
                  (end-edit record record.callbacks)))
 :set-text (fn [record text callbacks]
              (engine.set-element-text record.field text)
              (set record.value text)
              (clear-placeholder record)
              (call record text callbacks))
 :value-of (fn [record] (if (or (= record.kind :slider) (= record.kind :number))
                            record.state.value
                            (or (and record.field (engine.element-text record.field)) record.value)))
 :set-items (fn [record items]
               (set record.items (normalized-items items))
               (draw-choice record) record)
 :focus-field (fn [record] (and record.focus (engine.focus-element record.focus)))}
