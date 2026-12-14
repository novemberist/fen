;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Tasten, Maus,
;; Gamepad, Getipptes, Mauszeiger. Engine-Seite: src/engine/api_input.f90, api_cursor.f90; Schicht darüber:
;; scripts/actions.fnl.
(local c (require :engine_c))
(local ffi (require :ffi))
(local {: code-of : text} (require :engine_base))

;; Namen der Tasten und ihre SDL-Scancodes. Ein Scancode meint den Platz auf der Tastatur, nicht das Zeichen darauf:
;; Buchstaben, Ziffern und Satzzeichen heißen nach der amerikanischen Belegung (:z liegt auf einer deutschen
;; Tastatur unter Y, :minus unter ß, :non-us-backslash ist die Taste < neben der linken Umschalttaste).
;; F1 behält die Engine im Entwicklungsmodus für die Konsole; F3 bis F6 sieht das Spiel dort zusätzlich zur
;; Wirkung der Engine.
(local keys {:left 80 :right 79 :up 82 :down 81
             :a 4 :b 5 :c 6 :d 7 :e 8 :f 9 :g 10 :h 11 :i 12 :j 13 :k 14 :l 15 :m 16
             :n 17 :o 18 :p 19 :q 20 :r 21 :s 22 :t 23 :u 24 :v 25 :w 26 :x 27 :y 28 :z 29
             "1" 30 "2" 31 "3" 32 "4" 33 "5" 34 "6" 35 "7" 36 "8" 37 "9" 38 "0" 39
             :space 44 :return 40 :escape 41 :tab 43 :backspace 42 :caps-lock 57
             :lshift 225 :rshift 229 :lctrl 224 :rctrl 228 :lalt 226 :ralt 230 :lgui 227 :rgui 231 :menu 101
             :insert 73 :delete 76 :home 74 :end 77 :page-up 75 :page-down 78
             :print 70 :scroll-lock 71 :pause 72
             :f1 58 :f2 59 :f3 60 :f4 61 :f5 62 :f6 63 :f7 64 :f8 65 :f9 66 :f10 67 :f11 68 :f12 69
             :minus 45 :equals 46 :left-bracket 47 :right-bracket 48 :backslash 49 :semicolon 51 :apostrophe 52
             :grave 53 :comma 54 :period 55 :slash 56 :non-us-backslash 100
             :num-lock 83 :kp-divide 84 :kp-multiply 85 :kp-minus 86 :kp-plus 87 :kp-enter 88 :kp-period 99
             :kp-1 89 :kp-2 90 :kp-3 91 :kp-4 92 :kp-5 93 :kp-6 94 :kp-7 95 :kp-8 96 :kp-9 97 :kp-0 98})

(fn scancode [name]
  (let [code (. keys name)]
    (when (= code nil)
      (error (.. "unbekannte Taste: " (tostring name))))
    code))

(fn key-down? [name]
  "Ob die Taste gerade gedrückt ist, z. B. (key-down? :left)."
  (c.engine_key_down (scancode name)))

(fn key-pressed? [name]
  "Ob die Taste in diesem Frame neu gedrückt wurde; gut für Umschalter."
  (c.engine_key_pressed (scancode name)))

;; Maus und Gamepad. Namen statt Nummern; ein unbekannter Name ist ein Fehler mit Zeilennummer.
(local mouse-buttons {:left 1 :middle 2 :right 3 :back 4 :forward 5})
(local pad-buttons {:south 0 :east 1 :west 2 :north 3 :back 4 :guide 5 :start 6 :left-stick 7 :right-stick 8
                    :left-shoulder 9 :right-shoulder 10 :dpad-up 11 :dpad-down 12 :dpad-left 13 :dpad-right 14})
(local pad-axes {:left-x 0 :left-y 1 :right-x 2 :right-y 3 :left-trigger 4 :right-trigger 5})
(local mouse (c.engine_mouse_state))

(fn mouse-down? [button]
  "Ob die Maustaste gedrückt ist: :left, :middle, :right."
  (c.engine_mouse_down (code-of mouse-buttons button "Maustaste")))

(fn mouse-pressed? [button]
  (c.engine_mouse_pressed (code-of mouse-buttons button "Maustaste")))

(fn mouse-motion []
  "Bewegung der Maus seit dem vorigen Schritt in Bildpunkten: nach rechts, nach unten."
  (values (. mouse 0) (. mouse 1)))

(fn mouse-position []
  "Ort des Mauszeigers im Fenster, Ursprung links oben."
  (values (. mouse 2) (. mouse 3)))

(fn mouse-canvas []
  "Ort des Mauszeigers in Einheiten der Zeichenfläche (720 hoch), auf der Text und Flächen liegen."
  (values (. mouse 5) (. mouse 6)))

(fn typed-text []
  "Was seit dem letzten Schritt getippt wurde, als Text; dazwischen stehen Steuerzeichen für die Tasten zum
  Bearbeiten (siehe engine.typed-keys). Nur während (set-text-input true)."
  (ffi.string (c.engine_typed_text)))

;; Die Steuerzeichen in typed-text. Ab :select-all gilt der ausführliche Textbetrieb (engine.set-text-input-mode 1);
;; ohne ihn kommen diese Zeichen nicht vor.
(local typed-keys {:back "\8" :delete "\127" :left "\3" :right "\4" :home "\5" :end "\6" :enter "\n"
                   :select-all "\16" :select-left "\17" :copy "\18" :select-right "\19" :word-left "\20"
                   :select-home "\21" :paste "\22" :select-end "\23" :cut "\24" :word-right "\25" :undo "\26"
                   :select-word-left "\27" :select-word-right "\28"})

(fn mouse-wheel []
  "Liefert die Drehung des senkrechten Mausrads in diesem Schritt. Positiv heißt vom Nutzer weg."
  (. mouse 4))

(fn pad-down? [button]
  "Ob die Taste des Gamepads gedrückt ist: :south, :east, :west, :north, :start, :left-shoulder, :dpad-up ..."
  (c.engine_gamepad_down (code-of pad-buttons button "Gamepad-Taste")))

(fn pad-pressed? [button]
  (c.engine_gamepad_pressed (code-of pad-buttons button "Gamepad-Taste")))

;; Rumpeln wie Godots start_joy_vibration (dort zuerst der schwache Motor, hier zuerst der tiefe): Stärken 0 bis 1,
;; Dauer in Sekunden (ohne oder 0: rund 65 s, die Grenze von SDL).
(fn rumble [low high seconds]
  "Lässt das Gamepad rumpeln: tiefer und hoher Motor je 0 bis 1, Dauer in Sekunden (ohne: rund 65 s). Falsch ohne Gamepad."
  (c.engine_gamepad_rumble (or low 0) (or high 0) (or seconds 0)))

(fn rumble-triggers [left right seconds]
  "Dasselbe für die Motoren in den Abzügen, die nur manche Gamepads haben."
  (c.engine_gamepad_rumble_triggers (or left 0) (or right 0) (or seconds 0)))

(fn pad-axis [axis]
  "Stellung einer Achse: :left-x, :left-y, :right-x, :right-y von -1 bis 1 (y nach unten positiv), :left-trigger
  und :right-trigger von 0 bis 1."
  (c.engine_gamepad_axis (code-of pad-axes axis "Gamepad-Achse")))

;; --- Was wurde neu gedrückt, Namen für die Anzeige, Vortäuschen (für das Umbelegen in actions.fnl) ---
;; Eine Eingabe ist hier Art, Kennung und bei Achsen die Richtung: :key, :mouse, :pad mit Name oder Nummer, :pad-axis
;; mit Name oder Nummer und 1 oder -1, :wheel mit :up (vom Nutzer weg) oder :down. Genau so nimmt bind sie:
;; [:key :space], [:key 135], [:mouse :left], [:pad :south], [:pad-axis :left-x -1], [:wheel :up].
(local wheel-turns {:down 0 :up 1})
(local codes {:key keys :mouse mouse-buttons :pad pad-buttons :pad-axis pad-axes :wheel wheel-turns})

(fn reversed [names]
  (let [result {}]
    (each [name code (pairs names)]
      (tset result code name))
    result))

;; Je Art der Name zur Nummer.
(local names {:key (reversed keys) :mouse (reversed mouse-buttons) :pad (reversed pad-buttons)
              :pad-axis (reversed pad-axes) :wheel (reversed wheel-turns)})
;; Die Arten in der Zählung der Engine (INPUT_* in api_input.f90).
(local input-kinds [:key :mouse :pad :pad-axis :wheel])
(local kind-numbers {:key 1 :mouse 2 :pad 3 :pad-axis 4 :wheel 5})
;; Nummern ohne Namen gelten in diesen Grenzen (Tabellen der Engine).
(local code-limits {:key [0 511] :mouse [1 5] :pad [0 25] :pad-axis [0 5] :wheel [0 1]})

(fn last-pressed [index]
  "Was in diesem Schritt neu gedrückt wurde: Art, Kennung und bei Achsen die Richtung, oder nil. Die Kennung ist der
  Name der Engine, wo es einen gibt, sonst die Nummer (bei Tasten der SDL-Scancode). Kommt mehreres im selben
  Schritt, gewinnt das Erste der festen Folge: Tasten nach Scancode (Buchstaben vor Funktionstasten, Umschalter
  zuletzt), dann Maustasten, Tasten des Gamepads, Achsen (zählen, wenn sie neu über die halbe Auslenkung gehen),
  Mausrad; (last-pressed 2) und weiter nennen die übrigen. Legt nichts an. Solange die Konsole offen ist oder die
  freie Kamera fliegt, kommt nichts; im Entwicklungsmodus fehlen F1 bis F11, die dort die Engine nimmt."
  (let [packed (c.engine_pressed_input (- (or index 1) 1))]
    (when (>= packed 0)
      (let [kind (. input-kinds (math.floor (/ packed 4096)))
            rest (% packed 4096)
            code (% rest 2048)
            id (or (. names kind code) code)
            direction (if (>= rest 2048) -1 1)]
        ;; Die Richtung steht vorab in einem Namen: Als Ausdruck im Aufruf würde Fennel daraus eine Funktion je
        ;; Durchlauf machen.
        (if (= kind :pad-axis)
            (values kind id direction)
            (values kind id))))))

(fn input-code [kind id]
  "Die Nummer zu einer Kennung: ein Name der Engine oder schon eine Nummer (in den Grenzen der Art). nil, wenn es
  die Art, den Namen oder die Nummer nicht gibt."
  (let [limits (. code-limits kind)]
    (when limits
      (if (= (type id) :number)
          (when (and (= id (math.floor id)) (>= id (. limits 1)) (<= id (. limits 2))) id)
          (. codes kind id)))))

(fn input-id [kind id]
  "Die Kennung in ihrer festen Form: der Name der Engine, wo es einen gibt, sonst die Nummer; nil bei Unbekanntem."
  (let [code (input-code kind id)]
    (when code (or (. names kind code) code))))

(fn control-dev-key [key shift]
  "Befehlskanal: ein Druck der Entwicklertaste key (:f1 bis :f11 oder Scancode 58 bis 68) wie aus dem Fenster,
  shift mit Umschalt; ohne Spielfokus wirkt sie hier, mit Fokus im eingebetteten Spiel dort."
  (c.engine_control_dev_key (or (. keys key) key) (if shift true false)))

(fn key-name [id]
  "Anzeigename des Tastaturplatzes nach der aktuellen Belegung, ohne Umschalter; nil, wenn SDL keinen kennt.
  id ist ein Name aus keys oder eine Scancode-Nummer. Belegungen und last-pressed behalten ihre festen Kennungen."
  (let [code (input-code :key id)]
    (when code
      (let [name (ffi.string (c.engine_key_name code))]
        (when (not= name "") name)))))

(fn char-scancode [character]
  "SDL-Scancode des Tastaturplatzes, auf dem die aktuelle Belegung dieses Zeichen ohne Umschalter hat (etwa \"z\");
  nil, wenn die Belegung keinen Platz dafür kennt oder das Zeichen nur mit Umschalt/AltGr erzeugt (\"!\" ist
  Umschalt+1). Grundlage der Quellenform [:char \"z\"] in actions.fnl: Sie bindet das Zeichen, nicht den US-Platz;
  fehlt ein lateinischer Buchstabe ganz, bindet actions.fnl seinen Platz der US-Belegung. Liest die Belegung bei
  jedem Aufruf neu (nur beim Binden, nicht je Schritt)."
  (when (and (= (type character) :string) (= (length character) 1))
    (let [byte (string.byte character)]
      (when (and byte (>= byte 32) (<= byte 126))
        (let [code (c.engine_key_scancode byte)]
          (when (>= code 0) code))))))

(fn input-name [kind id direction layout]
  "Mit layout=true Tastennamen nach der aktuellen Belegung (Ersatz: fester Name), ohne die festen Namen. Text für die Anzeige einer Eingabe, in der Sprache der Tastennamen: \"space\", \"mouse-left\", \"pad-south\",
  \"pad-left-x-\", \"wheel-up\"; für Nummern ohne Namen \"key-135\", \"mouse-7\", \"pad-21\"."
  (let [display (and layout (= kind :key) (key-name id))
        known (or display (input-id kind id) id)
        base (if (= kind :key)
                 (if (= (type known) :number) (.. "key-" known) known)
                 (= kind :pad-axis)
                 (.. "pad-" (if (= (type known) :number) (.. "axis-" known) known))
                 (.. (tostring kind) "-" (tostring known)))]
    (if (= direction nil) base
        (< direction 0) (.. base "-")
        (.. base "+"))))

(fn press-input [kind id value]
  "Tut so, als würde die Eingabe im nächsten Schritt gedrückt, einen Schritt lang (für Drehbücher):
  (press-input :key :space), (press-input :key 135), (press-input :mouse :left), (press-input :pad :south),
  (press-input :pad-axis :left-x -1) mit der Stellung der Achse (ohne: 1), (press-input :wheel :up)."
  (let [code (input-code kind id)]
    (when (= code nil)
      (error (.. "unbekannte Eingabe: " (tostring kind) " " (tostring id)) 2))
    (c.engine_press_input (. kind-numbers kind) code
                          (if (= kind :wheel) (if (= code 1) 1 -1) (or value 1)))))

(fn set-cursor [path options]
  "Eigener Mauszeiger aus einer Bilddatei: (set-cursor \"zeiger.png\" {:x 0 :y 0 :width 32 :height 32 :hot-x 0
  :hot-y 0 :size 29}). Ausschnitt in Bildpunkten des Bilds (ohne: das ganze), Spitze ab der Ecke des Ausschnitts,
  :size die Höhe auf der Zeichenfläche (720 hoch) oder :pixels die Höhe in Bildpunkten des Fensters; ohne beides so
  groß wie der Ausschnitt. Liefert, ob es gelang. nil als Pfad stellt den Zeiger des Systems wieder her."
  (if (= path nil)
      (do (c.engine_reset_cursor) true)
      (let [o (or options {})]
        (c.engine_set_cursor path (or o.x 0) (or o.y 0) (or o.width 0) (or o.height 0) (or o.hot-x 0)
                             (or o.hot-y 0) (or o.pixels o.size 0) (not= o.pixels nil)))))

(fn show-cursor [on]
  "Zeiger ein- oder ausblenden, ohne die Maus zu fangen: (show-cursor) zeigt, (show-cursor false) und (hide-cursor)
  blenden aus."
  (c.engine_set_cursor_visible (not= on false)))

(fn hide-cursor []
  (c.engine_set_cursor_visible false))

{: keys
 : key-down?
 : key-pressed?
 : mouse-down? : mouse-pressed? : mouse-motion : mouse-position : mouse-canvas : mouse-wheel
 :set-text-input (fn [on] (c.engine_set_text_input (not= on false)))
 :set-text-input-mode (fn [mode]
                        (assert (or (= mode 0) (= mode 1)) "Textbetrieb ist 0 oder 1 (ausführlich)")
                        (c.engine_set_text_input_mode mode))
 :text-input-mode (fn [] (c.engine_text_input_mode))
 :proposed-text (fn []
                  "Vorschlag des IME als Text, Anfang und Länge der Auswahl; nil, wenn keiner gilt."
                  (when (c.engine_proposal_active)
                    (values (text (c.engine_proposed_text)) (c.engine_proposed_start)
                            (c.engine_proposed_length))))
 :type-proposal (fn [proposal start selected]
                  (c.engine_type_proposal proposal (or start -1) (or selected -1)))
 :clear-proposal c.engine_clear_proposal
 :clipboard-text (fn []
                   "Text der Zwischenablage; ohne Fenstersystem der zuletzt von einem Skript gesetzte."
                   (let [content (text (c.engine_clipboard_text))]
                     (when (> (length content) 0) content)))
 :set-clipboard-text c.engine_set_clipboard_text
 :primary-selection-text (fn []
                           (let [content (text (c.engine_primary_selection_text))]
                             (when (> (length content) 0) content)))
 :set-primary-selection-text c.engine_set_primary_selection_text
 : typed-text : typed-keys
 :type-text c.engine_type_text
 :capture-mouse c.engine_set_mouse_captured
 :mouse-captured? c.engine_mouse_captured
 : set-cursor
 :reset-cursor c.engine_reset_cursor
 : show-cursor
 : hide-cursor
 :cursor-visible? c.engine_cursor_visible
 :cursor-custom? c.engine_cursor_custom
 :cursor-height c.engine_cursor_height
 :pad-connected? c.engine_gamepad_connected
 : pad-down? : pad-pressed? : pad-axis
 : rumble : rumble-triggers
 :stop-rumble c.engine_gamepad_stop_rumble
 : key-name : char-scancode : last-pressed : input-name : input-code : input-id : press-input
 ;; Befehlskanal (nur Entwicklungsmodus): Eingaben, die bleiben, bis sie gelöst werden.
 :control-pointer c.engine_control_pointer
 :control-release c.engine_control_release
 :control-button c.engine_control_button
 :control-key c.engine_control_key
 :control-repeat c.engine_control_repeat
 :control-wheel c.engine_control_wheel
 :control-motion c.engine_control_motion
 : control-dev-key
 ;; Die Nummern hinter den Namen, für actions.fnl.
 : codes}
