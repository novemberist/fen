;; Benannte Aktionen statt Tasten: Das Spiel fragt "springen?" und "wie weit nach rechts?", und an einer Stelle
;; steht, welche Tasten, Maustasten, Gamepad-Tasten und Sticks das auslösen.
;;
;;   (local {: respect-ui : bind : bind-axis : down? : pressed? : value} (require :actions))
;;   (bind :jump [:key :space] [:pad :south])
;;   (bind :fire [:mouse :left] [:pad-axis :right-trigger])        ; ein Abzug zählt ab der Hälfte als gedrückt
;;   (bind-axis :move-x [:keys :left :right] [:pad-axis :left-x])  ; Tastenpaar: erst die negative Richtung
;;   (bind-axis :look-x [:mouse-x 0.01] [:pad-axis :right-x 2])    ; Zahl dahinter: Faktor
;;
;;   (when (pressed? :jump) ...)        ; in diesem Schritt neu ausgelöst
;;   (when (down? :fire) ...)           ; gerade gehalten
;;   (value :move-x)                    ; -1 bis 1; bei Mausachsen die Bewegung mal Faktor, ohne Grenze
;;
;; bind und bind-axis ersetzen eine frühere Belegung desselben Namens; sie stehen am Anfang des Skripts und
;; laufen bei F5 erneut. Die Abfragen dürfen jeden Schritt laufen und erzeugen keinen Müll.
;; Ein unbekannter Name, ob Aktion oder Taste, ist ein Fehler mit Zeilennummer.
;; Statt eines Namens geht überall eine Nummer (bei Tasten der SDL-Scancode): [:key 135], [:keys 135 136].
;; Dazu für bind: [:pad-axis :left-y -1] (Achse mit Richtung 1 oder -1; so zählt sie auch bei pressed?) und
;; [:wheel :up], [:wheel :down] (Mausrad als Taste: gedrückt in dem Schritt, in dem es sich dreht). In bind-axis darf
;; eine Hälfte eines Paars fehlen: [:keys false :d], [:mouse-buttons false :right], [:wheel-buttons :down false].
;;
;; Umbelegen (für ein Menü „Steuerung“). Was bind und bind-axis setzen, ist die Vorgabe des Spiels; die Funktionen
;; hier ändern die Belegung, ohne die Vorgabe zu vergessen. Ist eine Aktion umbelegt, setzt ein späteres bind (F5)
;; nur noch ihre Vorgabe: Die Wahl des Spielers bleibt, bis reset-binding sie zurücknimmt.
;;
;;   (binding :jump)                     ; die Quellen in der Form von bind: [[:key :space] [:pad :south]]
;;   (binding-text :jump)                ; "space, pad-south", zum Anzeigen; (source-text [:key 135]) ist "key-135"
;;   (rebind :jump [:key :j] [:pad :north])      ; ersetzen, wie bind, aber die Vorgabe bleibt
;;   (add-binding :jump [:mouse :middle])        ; eine Quelle dazu
;;   (remove-binding :jump [:key :j])            ; eine Quelle weg (oder ihre Nummer in der Liste)
;;   (reset-binding :jump)   (reset-bindings)    ; zurück auf die Vorgabe: eine Aktion, alle
;;   (custom? :jump)                     ; ob die Belegung von der Vorgabe abweicht
;;   (conflicts [:key :j] :jump)         ; Namen der anderen Aktionen, die diese Eingabe schon haben, in fester Folge
;;
;; Speichern: (capture-bindings) liefert eine schlichte Tabelle {:version 1 :actions {name [quelle ...]}} mit allen
;; Belegungen in der Form von bind, (capture-bindings true) nur die umbelegten (dann folgt alles Übrige später
;; geänderten Vorgaben des Spiels). (restore-bindings tabelle) setzt alle Aktionen auf die Vorgabe und legt den Abzug
;; darüber; es liefert die Zahl der eingesetzten Aktionen und die Liste der Namen, die es nicht gibt oder deren
;; Eintrag nicht passt (die bleiben bei der Vorgabe), bei einer fremden Tabelle nil und die Ursache. Mit saves.fnl:
;;   (saves.save "steuerung.sav" (capture-bindings true) 1)
;;   (let [stored (saves.restore "steuerung.sav")] (when stored (restore-bindings stored)))
;;
;; Auf die nächste Eingabe warten:
;;   (await-binding :jump {:cancel [:key :escape]})   ; ab dem nächsten Schritt zählt, was neu gedrückt wird
;;   (let [(status source others) (step-binding)] ...) ; je Schritt: nil (wartet noch oder es wartet nichts),
;;                                                     ; :cancelled, oder :bound mit der Quelle und den Namen der
;;                                                     ; anderen Aktionen, die dieselbe Eingabe haben
;;   (awaiting)   (cancel-binding)                     ; der Name der Aktion, auf die gewartet wird; abbrechen
;; Ohne weitere Angabe ersetzt die Eingabe die ganze Belegung; {:index 2} ersetzt nur die zweite Quelle (eine mehr
;; als vorhanden: hängt an), {:add true} hängt an. Eine Achse (bind-axis) braucht {:part :negative} oder :positive:
;; Eine Taste ersetzt diese Hälfte im ersten Tastenpaar, eine Taste des Gamepads im ersten Paar aus Gamepad-Tasten,
;; eine Maustaste im ersten Mausknopfpaar, das Rad im ersten Radpaar und eine Achse des Gamepads die erste
;; Gamepad-Achse (mit dem Vorzeichen, das zur Hälfte passt). Was gewinnt, wenn mehreres im selben Schritt kommt,
;; und welche Tasten nie kommen: last-pressed in engine_input.fnl.
(local engine (require :engine))
(local c engine.raw)
(local mouse (c.engine_mouse_state))
(local {: sorted-keys} (require :keys))

;; Sticks liefern in Ruhe selten genau null; unter dieser Auslenkung gilt eine Achse als unbewegt, darüber wird
;; der Rest wieder auf 0 bis 1 gestreckt.
(local dead-zone 0.15)
;; Ab dieser Auslenkung zählt eine Achse als gedrückte Taste.
(local press-point 0.5)

;; Überlebt F5, damit eine Belegung auch gilt, wenn nur ein anderes Modul neu geladen wird. Je Aktion: axis?, sources
;; (die geltenden Quellen), default (die Vorgabe aus bind oder bind-axis), custom (ob sources davon abweicht). Eine
;; Liste von Quellen wird nie verändert, nur ersetzt: sources und default sind dieselbe Liste, solange nichts
;; umbelegt ist.
(local actions (or (rawget _G :__engine-actions)
                   (let [fresh {}]
                     (rawset _G :__engine-actions fresh)
                     fresh)))
;; Das Warten auf die nächste Eingabe (await-binding): name ist die Aktion oder nil.
(local waiting (or (rawget _G :__engine-actions-wait)
                   (let [fresh {}]
                     (rawset _G :__engine-actions-wait fresh)
                     fresh)))

;; --- Quellen lesen ---
;; Eine Quelle ist intern eine Tabelle mit kind und Nummern, dazu form: dieselbe Quelle, wie bind sie nimmt, mit
;; Namen statt Nummern, wo es Namen gibt. An form hängen Anzeige, Vergleich und Abzug. Die Leser brechen mit einer
;; Meldung ohne Ort ab; die öffentlichen Funktionen setzen ihren Namen davor und melden die Zeile des Aufrufers.

(fn fail [message]
  (error message 0))

(fn code [kind id]
  (let [number (engine.input-code kind id)]
    (when (= number nil)
      (fail (.. "unbekannter Name in einer Belegung: " (tostring kind) " " (tostring id))))
    number))

;; Ohne Umschalterangabe ist eine Taste unabhängig vom Umschalterzustand.
;; Mit Angabe gilt die genaue Kombination; links/rechts werden zusammengefasst.
(local modifier-names [:ctrl :shift :alt :gui])
(local modifier-bits {:ctrl 1 :shift 2 :alt 4 :gui 8})
(fn modifiers []
  (var mask 0)
  (for [i 0 3]
    (when (or (c.engine_key_down (+ 224 i)) (c.engine_key_down (+ 228 i)))
      (set mask (+ mask (^ 2 i)))))
  mask)

(fn modifiers-of [form]
  "Umschalter einer Tasten- oder Zeichenquelle ab dem dritten Wert: genaue Kombination als Maske und in der
  kanonischen Folge ctrl/shift/alt/gui. Ohne Angabe nil (die Taste gilt unabhängig von Umschaltern)."
  (var mask nil)
  (let [names []]
    (when (> (length form) 2)
      (set mask 0)
      (let [seen {}]
        (for [i 3 (length form)]
          (let [name (. form i)]
            (when (not (. modifier-bits name)) (fail "unbekannter Umschalter einer Taste"))
            (when (. seen name) (fail "doppelter Umschalter einer Taste"))
            (tset seen name true)
            (set mask (+ mask (. modifier-bits name)))))
        (each [_ name (ipairs modifier-names)]
          (when (. seen name) (table.insert names name)))))
    (values mask names)))

(fn key-source [form number]
  (let [(mask names) (modifiers-of form)
        canonical [:key (engine.input-id :key number)]]
    (each [_ name (ipairs names)] (table.insert canonical name))
    {:kind :key :code number :mods mask :form canonical}))

(fn letter-place [character]
  "Platz der US-Belegung eines lateinischen Buchstabens a–z, sonst nil. Eine Belegung ohne lateinische Buchstaben
  (etwa kyrillisch) kennt „z“ nicht; Kürzel wie Strg+Z bleiben dort an der Taste, an der die US-Belegung sie hat."
  (when (and (= (type character) :string) (= (length character) 1))
    (let [byte (string.byte character)]
      (when (and byte (>= byte 97) (<= byte 122))
        (engine.input-code :key character)))))

(fn char-source [form]
  "[:char \"z\" :ctrl …]: das Zeichen nach der aktuellen Tastaturbelegung (SDL-Keycode zu Scancode), nicht der Platz
  der US-Belegung. Die Form bleibt [:char \"z\" …]; daraus entstehen Anzeige, Vergleich und Abzug. Auf einer deutschen
  Tastatur ergibt [:char \"z\"] den Platz der Taste Z, [:key :z] dagegen den Platz der Taste Y. Ein Zeichen, das die
  Belegung nur mit Umschalter erzeugt („!“ als Umschalt+1), ist keine Quelle ohne Umschalter und ein Fehler; kennt
  die Belegung einen lateinischen Buchstaben gar nicht (kyrillisch), gilt sein Platz in der US-Belegung."
  (let [character (. form 2)]
    (when (not (and (= (type character) :string) (= (length character) 1)))
      (fail "eine Zeichenquelle ist eine Liste wie [:char \"z\"]"))
    (let [number (or (engine.char-scancode character) (letter-place character))]
      (when (= number nil)
        (fail (.. "die Tastaturbelegung kennt das Zeichen nicht ohne Umschalter: " (tostring character))))
      (let [(mask names) (modifiers-of form)
            canonical [:char character]]
        (each [_ name (ipairs names)] (table.insert canonical name))
        {:kind :key :code number :mods mask :form canonical}))))

(fn mods-match? [source]
  (or (= source.mods nil) (= source.mods (modifiers))))

(fn parse-button [form]
  "Quelle einer Aktion: [:key id], [:mouse id], [:pad id], [:pad-axis id richtung?], [:wheel :up oder :down]."
  (when (not= (type form) :table)
    (fail "eine Quelle ist eine Liste wie [:key :space]"))
  (let [kind (. form 1)]
    (if (= kind :key) (key-source form (code kind (. form 2)))
        (= kind :char) (char-source form)
        (or (= kind :mouse) (= kind :pad))
        (let [number (code kind (. form 2))]
          {: kind :code number :form [kind (engine.input-id kind number)]})
        (= kind :pad-axis)
        (let [number (code kind (. form 2))
              direction (. form 3)]
          (when (not (or (= direction nil) (= direction 1) (= direction -1)))
            (fail "die Richtung einer Achse ist 1 oder -1"))
          {: kind :code number : direction :form [kind (engine.input-id kind number) direction]})
        (= kind :wheel)
        (let [number (code kind (. form 2))]
          {: kind :code number :sign (if (= number 1) 1 -1) :form [kind (engine.input-id kind number)]})
        (fail (.. "unbekannte Art von Quelle " (tostring kind))))))

(fn half [kind id]
  "Eine Hälfte eines Paars: die Nummer, oder false, wo sie fehlt."
  (if (or (= id nil) (= id false)) false (code kind id)))

(fn half-id [kind number]
  (if number (engine.input-id kind number) false))

(fn factor-of [given]
  (if (= given nil) 1
      (= (type given) :number) given
      (fail "der Faktor einer Achse ist eine Zahl")))

(fn pair-unit [kind]
  (if (= kind :keys) :key (= kind :pad-buttons) :pad
      (= kind :mouse-buttons) :mouse (= kind :wheel-buttons) :wheel nil))

(fn parse-axis [form]
  "Quelle einer Achse: [:keys negativ positiv], [:mouse-buttons negativ positiv], [:wheel-buttons negativ positiv],
  [:pad-buttons negativ positiv], [:pad-axis id faktor?],
  [:mouse-x faktor?], [:mouse-y faktor?], [:wheel faktor?]."
  (when (not= (type form) :table)
    (fail "eine Quelle ist eine Liste wie [:keys :left :right]"))
  (let [kind (. form 1)]
    (if (pair-unit kind)
        (let [unit (pair-unit kind)
              negative (half unit (. form 2))
              positive (half unit (. form 3))]
          {: kind : negative : positive :form [kind (half-id unit negative) (half-id unit positive)]})
        (= kind :pad-axis)
        (let [number (code :pad-axis (. form 2))
              factor (factor-of (. form 3))]
          {: kind :code number : factor :form [kind (engine.input-id :pad-axis number) factor]})
        (or (= kind :mouse-x) (= kind :mouse-y) (= kind :wheel))
        (let [factor (factor-of (. form 2))]
          {: kind : factor :form [kind factor]})
        (fail (.. "unbekannte Art von Quelle " (tostring kind))))))

(fn parse-all [axis? forms]
  (let [sources []]
    (each [_ form (ipairs forms)]
      (table.insert sources (if axis? (parse-axis form) (parse-button form))))
    sources))

(fn checked [who name axis? forms]
  "Die Quellen zu forms, oder nil und die Meldung mit dem Namen der rufenden Funktion davor."
  (let [(ok result) (pcall parse-all axis? forms)]
    (if ok
        result
        (values nil (.. who " " (tostring name) ": " (tostring result))))))

(fn same-form? [a b]
  (var same (= (length a) (length b)))
  (for [i 1 (math.max (length a) (length b))]
    (when (not= (. a i) (. b i)) (set same false)))
  same)

(fn same-sources? [a b]
  (var same (= (length a) (length b)))
  (when same
    (for [i 1 (length a)]
      (when (not (same-form? (. (. a i) :form) (. (. b i) :form)))
        (set same false))))
  same)

(fn install [action sources]
  "Setzt die geltenden Quellen einer Aktion; die Vorgabe bleibt."
  (set action.sources sources)
  (set action.custom (not (same-sources? sources action.default))))

(fn define [name axis? sources]
  "Die Vorgabe des Spiels: gilt sofort, außer die Aktion ist umbelegt; dann ändert sich nur die Vorgabe."
  (let [old (. actions name)]
    (if (and old old.custom (= old.axis? axis?))
        (do
          (set old.default sources)
          (set old.custom (not (same-sources? old.sources sources))))
        (tset actions name {: axis? : sources :default sources :custom false}))))

(fn stick [axis]
  "Achse mit toter Zone."
  (let [raw (c.engine_gamepad_axis axis)
        size (math.abs raw)]
    (if (< size dead-zone)
        0
        (* (if (< raw 0) -1 1) (/ (- size dead-zone) (- 1 dead-zone))))))

(fn bind [name ...]
  "Belegt die Aktion name mit Quellen: [:key name], [:mouse name], [:pad name], [:pad-axis name], mit Richtung
  [:pad-axis name -1], [:wheel :up]. Statt eines Namens geht eine Nummer."
  (let [(sources problem) (checked :bind name false [...])]
    (when (not sources)
      (error problem 2))
    (define name false sources)))

(fn bind-axis [name ...]
  "Belegt die Achse name: [:keys negativ positiv], [:mouse-buttons negativ positiv], [:wheel-buttons negativ positiv],
  [:pad-axis name faktor?], [:pad-buttons negativ positiv],
  [:mouse-x faktor?], [:mouse-y faktor?], [:wheel faktor?]."
  (let [(sources problem) (checked :bind-axis name true [...])]
    (when (not sources)
      (error problem 2))
    (define name true sources)))

(fn lookup [name]
  (let [action (. actions name)]
    (when (= action nil)
      (error (.. "unbekannte Aktion: " (tostring name)) 3))
    action))

;; Nur ausdrückliche Einwilligung filtert Quellen. Umbelegen und Rohabfragen lesen weiter alles.
(local bitops (require :bit))
(local ui-preferences (or (rawget _G :__engine-actions-ui)
                         (let [fresh {:enabled false :actions {}}]
                           (rawset _G :__engine-actions-ui fresh)
                           fresh)))
(local ui-source-masks {:mouse 1 :mouse-buttons 1 :mouse-x 1 :mouse-y 1 :wheel 8 :wheel-buttons 8
                       :key 2 :keys 2 :pad 2 :pad-buttons 2 :pad-axis 2})
(fn respect-ui [enabled name]
  "Verbrauch beachten: (respect-ui true) global, (respect-ui false :pause) als Ausnahme je Aktion.
  nil mit Name entfernt die Ausnahme. :ui-* und Entwicklertasten bleiben roh. Überlebt F5."
  (assert (or (= enabled nil) (= (type enabled) :boolean)) "respect-ui braucht einen Wahrheitswert")
  (if name (tset ui-preferences.actions name enabled) (set ui-preferences.enabled (= enabled true))))
;; Maske „Text“ (4): Ein Textfeld nimmt die Taste als Zeichen an. Quellen ohne Umschalter oder nur mit Umschalt ruhen
;; dann; eine Kombination wie Strg+S gilt auch beim Tippen.
(local ui-text-mask 4)
;; raw: nil beachtet Tastatur- und Textmaske, true keine (Rohabfrage), :text nur die Textmaske (Bereichskürzel der
;; Oberfläche: Ihr eigener Tastaturverbrauch darf sie nicht schlucken, ein getipptes Zeichen aber schon).
(fn ui-allows? [name source raw]
  (var enabled (. ui-preferences.actions name))
  (when (= enabled nil) (set enabled ui-preferences.enabled))
  (if (or (not enabled) (and (= (type name) :string) (= (name:sub 1 3) "ui-")))
      true
      (and (= source.kind :key) (>= source.code 58) (<= source.code 68)) true
      (let [consumed (c.engine_ui_consumed)
            owned (or (. ui-source-masks source.kind) 0)
            ;; Umschalt allein schreibt ebenfalls ein Zeichen (Umschalt+D ist „D“): 13 = Strg, Alt, GUI.
            plain (and (or (= source.kind :key) (= source.kind :keys))
                       (= (bitops.band (or source.mods 0) 13) 0))
            text-taken (and plain (not= 0 (bitops.band consumed ui-text-mask)))
            key-taken (not= 0 (bitops.band consumed owned))]
        (if (= raw true)
            true
            (= raw :text)
            (not text-taken)
            (and (not key-taken) (not text-taken))))))

(fn down? [name]
  "Ob eine der Quellen der Aktion gerade gedrückt ist."
  (let [sources (. (lookup name) :sources)]
    (var result false)
    (for [i 1 (length sources)]
      (let [source (. sources i)
            kind source.kind]
        (when (and (ui-allows? name source) (or (and (= kind :key) (mods-match? source) (c.engine_key_down source.code))
                  (and (= kind :mouse) (c.engine_mouse_down source.code))
                  (and (= kind :pad) (c.engine_gamepad_down source.code))
                  (and (= kind :pad-axis)
                       (> (* (or source.direction 1) (c.engine_gamepad_axis source.code)) press-point))
                  (and (= kind :wheel) (> (* source.sign (. mouse 4)) 0))))
          (set result true))))
    result))

(fn pressed? [name raw-ui]
  "Ob die Aktion in diesem Schritt neu ausgelöst wurde. Eine Achse als Taste zählt hier nur, wenn sie mit Richtung
  belegt ist ([:pad-axis name 1]); ohne Richtung nie. raw-ui=true umgeht den UI-Verbrauch für Bereichskürzel;
  raw-ui=:text umgeht nur die Tastaturmaske, nicht die Textmaske (getippte Zeichen in einem Feld)."
  (let [sources (. (lookup name) :sources)]
    (var result false)
    (for [i 1 (length sources)]
      (let [source (. sources i)
            kind source.kind]
        (when (and (ui-allows? name source raw-ui)
                  (or (and (= kind :key) (mods-match? source) (c.engine_key_pressed source.code))
                  (and (= kind :mouse) (c.engine_mouse_pressed source.code))
                  (and (= kind :pad) (c.engine_gamepad_pressed source.code))
                  (and (= kind :pad-axis) (not= source.direction nil)
                       (c.engine_gamepad_axis_pressed source.code source.direction))
                  (and (= kind :wheel) (> (* source.sign (. mouse 4)) 0))))
          (set result true))))
    result))

(fn value [name]
  "Stellung der Achse: Summe ihrer Quellen. Tasten, Mausknöpfe, Radpaare und Sticks zusammen bleiben zwischen -1 und 1; Mausbewegung und
  Rad kommen mit ihrem Faktor obendrauf."
  (let [sources (. (lookup name) :sources)]
    (var bounded 0)
    (var free 0)
    (for [i 1 (length sources)]
      (let [source (. sources i)
            kind source.kind]
        (when (ui-allows? name source)
          (if (= kind :keys)
            (do
              (when (and source.negative (c.engine_key_down source.negative)) (set bounded (- bounded 1)))
              (when (and source.positive (c.engine_key_down source.positive)) (set bounded (+ bounded 1))))
            (= kind :mouse-buttons)
            (do
              (when (and source.negative (c.engine_mouse_down source.negative)) (set bounded (- bounded 1)))
              (when (and source.positive (c.engine_mouse_down source.positive)) (set bounded (+ bounded 1))))
            (= kind :wheel-buttons)
            (do
              (when (and source.negative (> (* (if (= source.negative 1) 1 -1) (. mouse 4)) 0))
                (set bounded (- bounded 1)))
              (when (and source.positive (> (* (if (= source.positive 1) 1 -1) (. mouse 4)) 0))
                (set bounded (+ bounded 1))))
            (= kind :pad-buttons)
            (do
              (when (and source.negative (c.engine_gamepad_down source.negative)) (set bounded (- bounded 1)))
              (when (and source.positive (c.engine_gamepad_down source.positive)) (set bounded (+ bounded 1))))
            (= kind :pad-axis)
            (set bounded (+ bounded (* source.factor (stick source.code))))
            (= kind :mouse-x)
            (set free (+ free (* source.factor (. mouse 0))))
            (= kind :mouse-y)
            (set free (+ free (* source.factor (. mouse 1))))
            (= kind :wheel)
            (set free (+ free (* source.factor (. mouse 4))))))))
    (+ (math.max -1 (math.min 1 bounded)) free)))

(fn mouse-gain [name]
  "Die Empfindlichkeit, mit der die Achse name die Mausbewegung dieses Schritts wirklich verbraucht: die Summe der
  Faktoren ihrer freigegebenen Mausquellen, zwei Werte (waagerecht, senkrecht; rechts und runter positiv, Vorzeichen
  wie die Quelle). Gesperrte Quellen (respect-ui, Verbrauch der Oberfläche) zählen nicht, 0 heißt: Die Maus bewegt
  diese Achse nicht. Für den Blick je Bild nennt die Steuerung damit genau das, was ihr Schritt anwendet."
  (let [sources (. (lookup name) :sources)]
    (var gain-x 0)
    (var gain-y 0)
    (for [i 1 (length sources)]
      (let [source (. sources i)]
        (when (ui-allows? name source)
          (if (= source.kind :mouse-x)
              (set gain-x (+ gain-x source.factor))
              (= source.kind :mouse-y)
              (set gain-y (+ gain-y source.factor))))))
    (values gain-x gain-y)))

;; --- Umbelegen: lesen, ersetzen, zurücksetzen. Nichts hiervon ist für jeden Schritt gedacht (es legt Listen an). ---

(fn forms-of [sources]
  "Die Quellen als neue Listen in der Form von bind."
  (icollect [_ source (ipairs sources)]
    (icollect [_ entry (ipairs source.form)] entry)))

(fn binding [name]
  "Die geltende Belegung der Aktion als Liste von Quellen in der Form von bind oder bind-axis (neue Tabellen).
  Zweiter Wert: je Quelle der beim Binden aufgelöste Platz (bei Zeichenquellen für die Anzeige nach einem
  Belegungswechsel; sonst nil)."
  (let [sources (. (lookup name) :sources)]
    (values (forms-of sources) (icollect [_ source (ipairs sources)] source.code))))

(fn default-binding [name]
  "Die Vorgabe der Aktion: was das Spiel mit bind oder bind-axis gesetzt hat."
  (forms-of (. (lookup name) :default)))

(fn custom? [name]
  "Ob die Belegung der Aktion von der Vorgabe abweicht."
  (. (lookup name) :custom))

(fn axis-action? [name]
  "Ob die Aktion eine Achse ist (bind-axis)."
  (. (lookup name) :axis?))

(fn half-text [unit id layout]
  (if id (engine.input-name unit id nil layout) "-"))

(fn char-text [character code]
  "Anzeige einer Zeichenquelle: der Name des gebundenen Platzes nach der aktuellen Belegung. code ist der beim
  Binden aufgelöste Platz; ohne ihn (etwa für eine frisch gelesene Form) gilt der Platz, den die Belegung jetzt für
  das Zeichen hat. Nach einem Belegungswechsel nennt die Anzeige so den neuen Namen des alten Platzes."
  (or (and code (engine.input-name :key code nil true))
      (let [current (engine.char-scancode character)]
        (or (and current (engine.input-name :key current nil true))
            (tostring character)))))

(fn source-text [form as-axis layout code]
  "Mit layout=true Tastennamen nach der aktuellen Belegung, sonst nach der US-Belegung. Text für die Anzeige einer Quelle, in der Sprache der Tastennamen: \"space\", \"key-135\", \"mouse-left\",
  \"pad-south\", \"pad-left-y-\", \"wheel-up\"; mit as-axis die Quelle einer Achse: \"a / d\", \"pad-left-x\",
  \"mouse-x\", \"wheel\". code ist der aufgelöste Platz einer Zeichenquelle (aus binding), damit die Anzeige den
  gebundenen Platz nennt statt das Zeichen neu aufzulösen."
  (let [kind (. form 1)]
    (if (and (or (= kind :key) (= kind :char)) (> (length form) 2))
        (let [parts []]
          (for [i 3 (length form)] (table.insert parts (. form i)))
          (table.insert parts (if (= kind :char)
                                   ;; Das Zeichen nach der aktuellen Belegung, nicht der Name des US-Platzes.
                                   (char-text (. form 2) code)
                                   (engine.input-name :key (. form 2) nil layout)))
          (table.concat parts "+"))
        (= kind :char)
        (char-text (. form 2) code)
        (pair-unit kind)
        (let [unit (pair-unit kind)]
          (.. (half-text unit (. form 2) layout) " / " (half-text unit (. form 3) layout)))
        (or (= kind :mouse-x) (= kind :mouse-y))
        kind
        (and as-axis (= kind :wheel))
        "wheel"
        (and as-axis (= kind :pad-axis))
        (.. (engine.input-name :pad-axis (. form 2)) (if (< (or (. form 3) 1) 0) " inverted" ""))
        (engine.input-name kind (. form 2) (. form 3) layout))))

(fn binding-text [name separator layout]
  "Die Belegung als Text, mit separator getrennt (ohne: Komma und Leerzeichen). Mit layout=true heißen Tasten
  nach der aktuellen Tastaturbelegung; ohne nach der US-Belegung."
  (let [action (lookup name)]
    (table.concat (icollect [_ source (ipairs action.sources)]
                    (source-text source.form action.axis? layout source.code))
                  (or separator ", "))))

(fn rebind [name ...]
  "Ersetzt die Belegung der Aktion durch die Quellen (wie bind oder bind-axis, je nach Aktion); die Vorgabe bleibt."
  (let [action (lookup name)
        (sources problem) (checked :rebind name action.axis? [...])]
    (when (not sources)
      (error problem 2))
    (install action sources)))

(fn position-of [sources form]
  (var found nil)
  (for [i (length sources) 1 -1]
    (when (same-form? (. (. sources i) :form) form)
      (set found i)))
  found)

(fn add-binding [name form]
  "Hängt eine Quelle an die Belegung der Aktion; liefert false, wenn sie schon dabei ist."
  (let [action (lookup name)
        (added problem) (checked :add-binding name action.axis? [form])]
    (when (not added)
      (error problem 2))
    (let [source (. added 1)]
      (if (position-of action.sources source.form)
          false
          (let [sources (icollect [_ old (ipairs action.sources)] old)]
            (table.insert sources source)
            (install action sources)
            true)))))

(fn remove-binding [name what]
  "Entfernt eine Quelle aus der Belegung der Aktion: what ist die Quelle in der Form von bind oder ihre Nummer in
  der Liste. Liefert, ob es sie gab."
  (let [action (lookup name)
        index (if (= (type what) :number)
                  what
                  (let [(parsed problem) (checked :remove-binding name action.axis? [what])]
                    (when (not parsed)
                      (error problem 2))
                    (position-of action.sources (. (. parsed 1) :form))))]
    (if (and index (. action.sources index))
        (do
          (install action (icollect [i old (ipairs action.sources)] (when (not= i index) old)))
          true)
        false)))

(fn reset-binding [name]
  "Setzt die Aktion zurück auf die Vorgabe des Spiels."
  (let [action (lookup name)]
    (set action.sources action.default)
    (set action.custom false)))

(fn reset-bindings []
  "Setzt alle Aktionen zurück auf die Vorgabe."
  (each [_ action (pairs actions)]
    (set action.sources action.default)
    (set action.custom false)))

;; --- Konflikte ---
;; Verglichen werden einzelne Eingaben als Zahl, gepackt wie in der Engine (api_input.f90): Art mal 4096 plus Nummer,
;; bei Achsen 2048 dazu für die negative Richtung.
(local kind-numbers {:key 1 :mouse 2 :pad 3 :pad-axis 4 :wheel 5})

(fn pack [kind number back?]
  (+ (* (. kind-numbers kind) 4096) number (if back? 2048 0)))

(fn inputs-of [source of-axis]
  "Die einzelnen Eingaben einer Quelle: ein Tastenpaar hat zwei, eine Achse des Gamepads als Achse beide Richtungen,
  die Bewegung der Maus keine."
  (let [kind source.kind
        found []]
    (if of-axis
        (if (pair-unit kind)
            (let [unit (pair-unit kind)]
              (when source.negative (table.insert found (pack unit source.negative)))
              (when source.positive (table.insert found (pack unit source.positive))))
            (= kind :pad-axis)
            (do
              (table.insert found (pack :pad-axis source.code))
              (table.insert found (pack :pad-axis source.code true)))
            (= kind :wheel)
            (do
              (table.insert found (pack :wheel 1))
              (table.insert found (pack :wheel 0))))
        (table.insert found (pack kind source.code (= source.direction -1))))
    found))

(fn member? [list wanted]
  (var found false)
  (for [i 1 (length list)]
    (when (= (. list i) wanted)
      (set found true)))
  found)

(fn conflicts [form except code]
  "Welche Aktionen die Eingabe form (eine Quelle wie bei bind: Taste, Maustaste, Gamepad-Taste, Achse mit Richtung,
  Rad) schon belegen: die Namen als Liste in fester Folge, ohne die Aktion except. code ist der aufgelöste Platz
  einer Zeichenquelle (aus binding), damit die Frage nach einem Belegungswechsel den gebundenen Platz trifft."
  (let [(parsed problem) (checked :conflicts "" false [form])]
    (when (not parsed)
      (error problem 2))
    (let [wanted-source (. parsed 1)]
      (when (and code (= (. form 1) :char)) (set wanted-source.code code))
      (let [wanted (. (inputs-of wanted-source false) 1)
            found []]
      (each [_ name (ipairs (sorted-keys actions))]
        (when (not= name except)
          (let [action (. actions name)]
            (var taken false)
            (each [_ source (ipairs action.sources)]
              (when (and (member? (inputs-of source action.axis?) wanted)
                         (or (not= source.kind :key) (= source.mods nil) (= wanted-source.mods nil)
                             (= source.mods wanted-source.mods)))
                (set taken true)))
            (when taken
              (table.insert found name)))))
      found))))

;; --- Abzug zum Speichern ---

(fn capture-bindings [only-custom]
  "Alle Belegungen als schlichte Tabelle {:version 1 :actions {name [quelle ...]}}, die Quellen in der Form von
  bind; mit only-custom nur die umbelegten Aktionen. Gleiche Belegung ergibt mit saves.fnl Byte für Byte denselben
  Text (die Folge von pairs geht nicht ein: saves ordnet die Schlüssel, die Listen stehen in der Folge der Quellen)."
  (let [entries {}]
    (each [name action (pairs actions)]
      (when (or (not only-custom) action.custom)
        (tset entries name (forms-of action.sources))))
    {:version 1 :actions entries}))

(fn restore-bindings [stored]
  "Setzt alle Aktionen auf die Vorgabe und legt den Abzug aus capture-bindings darüber. Liefert die Zahl der
  eingesetzten Aktionen und die Liste der Namen, die es nicht gibt oder deren Eintrag nicht passt (sie bleiben bei
  der Vorgabe); bei einer Tabelle, die kein solcher Abzug ist, nil und die Ursache, und nichts ändert sich."
  (if (or (not= (type stored) :table) (not= stored.version 1) (not= (type stored.actions) :table))
      (values nil "kein Abzug von Belegungen (capture-bindings) oder eine unbekannte Fassung")
      (let [(ordered names) (pcall sorted-keys stored.actions)
            skipped []]
        (if (not ordered)
            (values nil "kein Abzug von Belegungen: Namen von Aktionen sind Texte oder Zahlen")
            (do
              (var applied 0)
              (reset-bindings)
              (each [_ name (ipairs names)]
                (let [action (. actions name)
                      forms (. stored.actions name)
                      (ok sources) (if (and action (= (type forms) :table))
                                       (pcall parse-all action.axis? forms)
                                       false)]
                  (if ok
                      (do
                        (install action sources)
                        (set applied (+ applied 1)))
                      (table.insert skipped name))))
              (values applied skipped))))))

;; --- Auf die nächste Eingabe warten ---

(fn replaced [sources index source]
  "Neue Liste: source an der Stelle index (eine mehr als vorhanden: angehängt), dieselbe Quelle woanders entfällt."
  (let [place (math.max 1 (math.min index (+ (length sources) 1)))
        result []]
    (each [i old (ipairs sources)]
      (if (= i place) (table.insert result source)
          (not (same-form? old.form source.form)) (table.insert result old)))
    (when (> place (length sources))
      (table.insert result source))
    result))

(fn first-of-kind [sources kind]
  (var found nil)
  (for [i (length sources) 1 -1]
    (when (= (. (. sources i) :kind) kind)
      (set found i)))
  found)

(fn part-source [action form part]
  "Die Quelle einer Achse, in der die Eingabe form die Hälfte part übernimmt, und ihre Stelle in der Liste; nil,
  wenn die Eingabe für eine Achse nicht taugt."
  (let [kind (. form 1)
        pair (if (= kind :key) :keys (= kind :pad) :pad-buttons
                 (= kind :mouse) :mouse-buttons (= kind :wheel) :wheel-buttons nil)]
    (if pair
        (let [index (first-of-kind action.sources pair)
              old (and index (. (. action.sources index) :form))
              negative (if (= part :negative) (. form 2) (and old (. old 2)))
              positive (if (= part :positive) (. form 2) (and old (. old 3)))]
          (values (parse-axis [pair negative positive]) index))
        (= kind :pad-axis)
        (let [index (first-of-kind action.sources :pad-axis)
              size (if index (math.abs (. (. action.sources index) :factor)) 1)
              sign (* (or (. form 3) 1) (if (= part :negative) -1 1))]
          (values (parse-axis [:pad-axis (. form 2) (* sign (if (= size 0) 1 size))]) index)))))

(fn assign [action form options]
  "Belegt die Aktion mit der Eingabe form nach den Angaben von await-binding; liefert, ob die Eingabe taugte."
  (if action.axis?
      (let [(source index) (part-source action form options.part)]
        (if source
            (do
              (install action (replaced action.sources (or index (+ (length action.sources) 1)) source))
              true)
            false))
      (let [source (parse-button form)]
        (install action (if options.index (replaced action.sources options.index source)
                            options.add (replaced action.sources (+ (length action.sources) 1) source)
                            [source]))
        true)))

(fn await-binding [name options]
  "Wartet auf die nächste Eingabe und belegt die Aktion damit; step-binding je Schritt meldet, wie es steht.
  modifiers=true übernimmt bei Tasten auch Strg/Umschalt/Alt/GUI; ohne diese Angabe bleibt die Quelle unverändert.
  options: :cancel eine Quelle oder Liste von Quellen, die abbrechen; :index n ersetzt nur die Quelle n, :add true
  hängt an (sonst ersetzt die Eingabe die ganze Belegung); für Achsen :part :negative oder :positive. Was in dem
  Schritt gedrückt wurde, in dem das Warten beginnt (die Taste, die das Menü dafür nahm), zählt nicht."
  (let [action (lookup name)
        given (or options {})
        stops (if (= given.cancel nil) []
                  (= (type (. given.cancel 1)) :table) given.cancel
                  [given.cancel])
        (parsed problem) (checked :await-binding name false stops)]
    (when (not parsed)
      (error problem 2))
    (when (and action.axis? (not= given.part :negative) (not= given.part :positive))
      (error (.. "await-binding " (tostring name) ": eine Achse braucht :part :negative oder :positive") 2))
    (when (not= given.modifiers nil)
      (assert (= (type given.modifiers) :boolean) "await-binding: modifiers braucht Wahrheitswert"))
    (each [_ source (ipairs parsed)] (set source.packed (. (inputs-of source false) 1)))
    (set waiting.name name)
    (set waiting.step (c.engine_step_number))
    (set waiting.cancel parsed)
    (set waiting.modifiers (= given.modifiers true))
    (set waiting.index given.index)
    (set waiting.add given.add)
    (set waiting.part given.part)))

(fn awaiting []
  "Der Name der Aktion, auf deren Eingabe gewartet wird, oder nil."
  waiting.name)

(fn cancel-binding []
  "Bricht das Warten ab; die Belegung bleibt."
  (set waiting.name nil))

(fn cancel-pressed? []
  (var found false)
  (var index 1)
  (var more true)
  (while more
    (let [(kind id direction) (engine.last-pressed index)]
      (if (= kind nil)
          (set more false)
          (do
            (each [_ source (ipairs waiting.cancel)]
              (when (and (= source.packed (pack kind (engine.input-code kind id) (= direction -1)))
                         (mods-match? source))
                (set found true)))
            (set index (+ index 1))))))
  found)

(fn take-pressed []
  "Belegt mit der ersten neu gedrückten Eingabe, die taugt; liefert sie oder nil."
  (let [action (. actions waiting.name)]
    (var taken nil)
    (var index 1)
    (var more true)
    (while more
      (let [(kind id direction) (engine.last-pressed index)]
        (if (= kind nil)
            (set more false)
            (let [form [kind id direction]]
              (when (and waiting.modifiers (= kind :key) (not action.axis?))
                (let [mask (modifiers)]
                  (each [i name (ipairs modifier-names)]
                    (when (> (% (math.floor (/ mask (^ 2 (- i 1)))) 2) 0)
                      (table.insert form name)))))
              (if (assign action form waiting)
                  (do
                    (set taken form)
                    (set more false))
                  (set index (+ index 1)))))))
    taken))

(fn step-binding []
  "Je Schritt, solange ein Menü auf eine Eingabe wartet: nil, solange nichts kam (oder nichts wartet); :cancelled,
  wenn eine der Abbruch-Eingaben kam (sie gewinnt gegen alles andere im selben Schritt); sonst :bound, die Eingabe
  als Quelle in der Form von bind und die Liste der anderen Aktionen, die sie schon haben (conflicts): Was damit
  geschieht, entscheidet das Spiel, etwa (remove-binding andere quelle). Legt nichts an, solange nichts gedrückt wird."
  (when (and waiting.name (not= (c.engine_step_number) waiting.step))
    (if (= (. actions waiting.name) nil)
        (do
          (set waiting.name nil)
          :cancelled)
        (cancel-pressed?)
        (do
          (set waiting.name nil)
          :cancelled)
        (let [taken (take-pressed)]
          (when taken
            (let [name waiting.name]
              (set waiting.name nil)
              (values :bound taken (conflicts taken name))))))))

{: respect-ui : bind : bind-axis : down? : pressed? : value : mouse-gain : modifiers
 : binding : default-binding : binding-text : source-text : custom? :axis? axis-action?
 : rebind : add-binding : remove-binding : reset-binding : reset-bindings : conflicts
 : capture-bindings : restore-bindings
 : await-binding : step-binding : awaiting : cancel-binding}
