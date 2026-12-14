;; Kürzel belegen. Seite „Kürzel“ der Editoreinstellungen wie Godot (Editor
;; Settings → Shortcuts), Unity (Shortcuts Manager) und Unreal (Keyboard Shortcuts): Liste aller Befehle des Registers
;; mit ihrem Kürzel, Belegen per Tastendruck, Entfernen, Zurücksetzen (je Befehl und alle), Konflikte.
;;
;; Eine Quelle: Die Vorgaben stehen weiter nur in den Anmeldungen (editor_keys.bind-as in editor_app_commands und
;; editor_scene); eine Belegung ist das Umbelegen der Aktion in actions.fnl (Vorgabe bleibt, custom? sagt, ob sie
;; abweicht). In editor.settings steht nur, was abweicht: `shortcut.<command> = <quellen>` (leer: kein Kürzel). Ohne
;; Änderung bleibt die Datei, wie sie war.
;;
;; Schreibweise der Quellen: durch Komma getrennt, je Quelle die Umschalter (ctrl, shift, alt, gui) und die Taste mit
;; „+“; ein einzelner Kleinbuchstabe ist ein Zeichen der Belegung ([:char "s"]), alles andere ein Name der Engine
;; ([:key :return]); etwa `ctrl+shift+s, ctrl+kp-divide`.
;;
;; Nicht belegbar, was der Engine gehört: F3 bis F6 mit jedem Umschalter (Zeiten,
;; Ansichten, Neuladen), F1, F2 und F7 bis F11 mit Strg+Umschalt (`dev-keys = ctrl+shift` des Editors; ohne Umschalter
;; sind sie frei, F2 benennt um). Mit Fokus im eingebetteten Spiel gehen F1 bis F11 ans Kind. Escape bricht die
;; Aufnahme ab, die Umschalter allein sind keine Taste. Die Einzeltasten der 3D-Ansicht (Q W E R …, Ziffernblock) stehen fest in der
;; Liste; sie gelten nur dort und nur ohne Umschalter (editor_scene, PLAIN-KEYS).
(local engine (require :engine))
(local lang (require :lang))
(local actions (require :actions))
(local commands (require :editor_commands))
(local keys (require :editor_keys))

(local MODIFIERS [:ctrl :shift :alt :gui])
(local MODIFIER-SET {:ctrl true :shift true :alt true :gui true})
;; Scancodes: F1 bis F11 (Engine), Escape (Abbruch), Umschalter links und rechts.
(local F1 58)
(local F11 68)
(local F3 60)
(local F6 63)
(local CTRL-SHIFT 3)
(local ESCAPE 41)
(local FIRST-MODIFIER 224)
(local LAST-MODIFIER 231)
(local F-KEYS [:f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11])

;;; Schreibweise in editor.settings

(fn form-text [form]
  "Eine Quelle in der Form von bind als Text der Einstellungsdatei: ctrl+shift+s, ctrl+return."
  (let [parts []]
    (for [i 3 (length form)] (table.insert parts (tostring (. form i))))
    ;; Ein Platz ohne Namen der Engine (F13, Medientasten) steht als key-<scancode>, wie input-name ihn nennt.
    (let [key (. form 2)]
      (table.insert parts (if (= (type key) :number) (.. "key-" key) (tostring key))))
    (table.concat parts "+")))

(fn forms-text [forms]
  (table.concat (icollect [_ form (ipairs forms)] (form-text form)) ", "))

(fn trim [text] (or (string.match text "^%s*(.-)%s*$") ""))

(fn mask-of [form]
  "Umschaltermaske einer Quelle; nil ohne Angabe (die Taste gilt mit jedem Umschalter)."
  (if (<= (length form) 2) nil
      (do (var mask 0)
          (each [i name (ipairs MODIFIERS)]
            (var has false)
            (for [k 3 (length form)] (when (= (. form k) name) (set has true)))
            (when has (set mask (+ mask (^ 2 (- i 1))))))
          mask)))

(fn engine-key? [form]
  "Ob eine Quelle einer Taste der Engine gehört (F3 bis F6 immer, F1, F2, F7 bis F11 mit genau Strg+Umschalt)."
  (let [code (and (= (. form 1) :key) (engine.input-code :key (. form 2)))]
    (and code (>= code F1) (<= code F11)
         (or (and (>= code F3) (<= code F6)) (= (mask-of form) CTRL-SHIFT)))))

(fn parse-form [text]
  "Text einer Quelle → Form von bind oder nil (unbekannter Umschalter, leere Taste, Taste der Engine)."
  (let [parts (icollect [part (string.gmatch text "[^+]+")] (trim part))
        key (. parts (length parts))
        number (and key (tonumber (string.match key "^key%-(%d+)$")))]
    (when (and key (> (length key) 0))
      (let [form (if (string.match key "^%l$") [:char key] [:key (or number key)])]
        (var ok true)
        (for [i 1 (- (length parts) 1)]
          (let [name (. parts i)]
            (if (. MODIFIER-SET name) (table.insert form name) (set ok false))))
        (when (and ok (or (= (. form 1) :char) (engine.input-code :key (. form 2))) (not (engine-key? form)))
          form)))))

(fn parse-forms [text]
  "Text einer Zeile → Liste von Quellen; leer ist eine leere Liste (kein Kürzel). nil, wenn eine Quelle verdorben ist."
  (let [forms []]
    (var ok true)
    (each [part (string.gmatch (or text "") "[^,]+")]
      (let [clean (trim part)]
        (when (> (length clean) 0)
          (let [form (parse-form clean)]
            (if form (table.insert forms form) (set ok false))))))
    (and ok forms)))

;;; Feste Einzeltasten der 3D-Ansicht

(fn plain-keys []
  "Die Einzeltasten der 3D-Ansicht als Liste {:action :command :mods} (aus editor_scene_keys, eine Stelle)."
  ((. (require :editor_scene_keys) :plain-key-list)))

(fn fixed-entry [id]
  (var found nil)
  (each [_ entry (ipairs (plain-keys)) &until found]
    (when (= entry.command id) (set found entry)))
  found)

(fn fixed? [id]
  "Ob der Befehl eine feste Einzeltaste der 3D-Ansicht trägt (dann ist er hier nicht belegbar)."
  (and (not (keys.bound? id)) (not= nil (fixed-entry id))))

;;; Anzeige und Konflikte

(fn label-of [id]
  (let [record (commands.find id)] (if record record.label id)))

(fn shown-text [id]
  "Kürzeltext eines Befehls für die Liste: Register, sonst feste Einzeltaste; nil ohne."
  (if (keys.bound? id)
      (let [text (keys.display-text id)] (if (and text (> (length text) 0)) text nil))
      (let [entry (fixed-entry id)]
        (and entry (keys.action-text entry.action (if (= entry.mods 1) [:ctrl] []))))))

(fn sources-of [action]
  "Liste {:code :mask} der Tastenquellen einer Aktion."
  (let [(ok forms codes) (pcall actions.binding action)
        result []]
    (when ok
      (each [index form (ipairs forms)]
        (when (or (= (. form 1) :key) (= (. form 1) :char))
          (let [code (or (. codes index) (engine.input-code :key (. form 2)))]
            (when code (table.insert result {: code :mask (mask-of form)}))))))
    result))

(fn plain-clash? [a fixed-mods]
  "Ob eine Quelle eine Einzeltaste der 3D-Ansicht trifft (die gilt nur mit genau ihren Umschaltern: keine oder Strg)."
  (or (= a.mask nil) (= a.mask fixed-mods)))

(fn conflicts [id]
  "Die anderen Befehle mit derselben Taste im selben Geltungsbereich als Liste {:id :label :scope}: Register (überall
  im Editor) über editor_keys.conflicts-of, dazu die Einzeltasten der 3D-Ansicht (dort gelten beide)."
  (let [result []
        seen {}]
    (when (keys.bound? id)
      (each [_ entry (ipairs (keys.conflicts-of id))]
        (when (not (. seen entry.command))
          (tset seen entry.command true)
          (table.insert result {:id entry.command :label (label-of entry.command) :scope :editor}))))
    (let [own (if (keys.bound? id) (sources-of (keys.action-of id))
                  (let [entry (fixed-entry id)
                        first (and entry (. (sources-of entry.action) 1))]
                    (if first [{:code first.code :mask entry.mods}] [])))
          own-fixed (fixed-entry id)]
      (if (and own-fixed (not (keys.bound? id)))
          ;; Feste Einzeltaste: welche Befehle des Registers treffen sie?
          (each [_ other (ipairs (keys.bound-commands))]
            (each [_ source (ipairs (sources-of (keys.action-of other)))]
              (let [mine (. own 1)]
                (when (and mine (= source.code mine.code) (plain-clash? source own-fixed.mods) (not (. seen other)))
                  (tset seen other true)
                  (table.insert result {:id other :label (label-of other) :scope :view3d})))))
          (each [_ entry (ipairs (plain-keys))]
            (when (and (not= entry.command id) (not (keys.bound? entry.command)) (not (. seen entry.command)))
              (let [fixed (. (sources-of entry.action) 1)]
                (each [_ source (ipairs own)]
                  (when (and fixed (= source.code fixed.code) (plain-clash? source entry.mods)
                             (not (. seen entry.command)))
                    (tset seen entry.command true)
                    (table.insert result {:id entry.command :label (label-of entry.command) :scope :view3d}))))))))
    result))

(fn conflict-text [list]
  (table.concat (icollect [_ entry (ipairs list)]
                  (if (= entry.scope :view3d)
                      (lang.t :app.settings_ui.shortcuts.conflict_view {:label entry.label})
                      entry.label))
                ", "))

;;; Liste der Befehle

(fn sections []
  "Die Befehle in der Folge der Befehlspalette (Menüs der Leiste, dann nur in der Palette), ohne „Zuletzt
  benutzt“ und ohne Einträge, die nicht in die Palette gehören (Zuletzt geöffnet ▸): Liste {:title :ids}."
  (let [menu-layout (require :editor_menus)
        flat (commands.palette-items {:context {}})
        items (menu-layout.palette flat [])
        result []]
    (var current nil)
    (each [_ item (ipairs items)]
      (if item.header
          (do (set current {:title item.label :ids []})
              (table.insert result current))
          (when (and current item.id)
            (table.insert current.ids item.id))))
    (icollect [_ section (ipairs result)] (when (> (length section.ids) 0) section))))

;;; Ändern

(fn capture [f]
  "Überträgt die abweichenden Belegungen in f.settings.shortcuts (Befehl → Text); nur umbelegte Befehle."
  (let [result {}]
    ;; Zeilen für Befehle, die in diesem Lauf nicht angemeldet sind (etwa nur im Entwicklungsmodus), bleiben stehen.
    (each [id text (pairs (or (and f.settings f.settings.shortcuts) {}))]
      (when (not (commands.find id)) (tset result id text)))
    (each [_ id (ipairs (keys.bound-commands))]
      (when (keys.custom? id)
        (let [(forms) (actions.binding (keys.action-of id))]
          (tset result id (forms-text forms)))))
    (set f.settings.shortcuts result)
    result))

(fn ensure-bound [id]
  "Ein Befehl ohne Vorgabe bekommt eine leere Aktion (Vorgabe: kein Kürzel), damit Umbelegen und Zurücksetzen
  denselben Weg gehen wie bei Befehlen mit Vorgabe."
  (when (not (keys.bound? id)) (keys.bind id))
  id)

(fn assign [id form]
  "Belegt den Befehl mit genau dieser Quelle (ersetzt alle bisherigen, wie Godot und Unity). Liefert die Konflikte."
  (ensure-bound id)
  (keys.rebind id form)
  (conflicts id))

(fn remove [id]
  "Nimmt das Kürzel des Befehls (die Vorgabe bleibt für Zurücksetzen)."
  (when (keys.bound? id) (keys.rebind id))
  id)

(fn reset [id]
  (when (keys.bound? id) (keys.reset id))
  id)

(fn reset-all []
  (each [_ id (ipairs (keys.bound-commands))] (keys.reset id))
  true)

(fn custom? [id] (and (keys.bound? id) (keys.custom? id) true))

(fn apply-settings [f]
  "Beim Start (nach bind-keys): Belegungen aus editor.settings über die Vorgaben legen. Unbekannte Befehle, feste
  Einzeltasten und verdorbene Zeilen werden übergangen (wie jede verdorbene Zeile der Einstellungsdatei)."
  (each [id text (pairs (or (and f.settings f.settings.shortcuts) {}))]
    (when (and (commands.find id) (not (fixed? id)))
      (let [forms (parse-forms text)]
        (when forms
          (ensure-bound id)
          (pcall keys.rebind id (table.unpack forms))))))
  f)

;;; Aufnahme (ein Tastendruck)

(fn recording []
  "Die laufende Aufnahme {:id :step} oder nil."
  (let [state engine.state.editor-shortcut-recording] (and state state.id state)))

(fn resting? []
  "Ob Kürzel und Einzeltasten des Editors ruhen: während einer Aufnahme und im Schritt, in dem sie endet (die Taste,
  die sie beendete, lesen Szene und Pinsel später im selben Schritt noch einmal)."
  (let [state engine.state.editor-shortcut-recording]
    (and state (or (not= state.id nil) (= state.ended (engine.raw.engine_step_number))) true)))

(fn start-recording [id]
  "Wartet ab dem nächsten Schritt auf eine Taste für den Befehl id. Andere Kürzel und Einzeltasten ruhen so lange."
  (set engine.state.editor-shortcut-recording {: id :step (engine.raw.engine_step_number)})
  id)

(fn stop-recording []
  (set engine.state.editor-shortcut-recording {:ended (engine.raw.engine_step_number)}))

(fn modifier-names []
  (let [mask (actions.modifiers)
        names []]
    (each [i name (ipairs MODIFIERS)]
      (when (> (% (math.floor (/ mask (^ 2 (- i 1)))) 2) 0) (table.insert names name)))
    names))

(fn key-form [code]
  "Form einer gedrückten Taste mit den gehaltenen Umschaltern: Buchstaben als Zeichen der Belegung (wie die
  Vorgaben), alles andere als Name der Engine."
  (let [id (engine.input-id :key code)
        shown (engine.key-name code)
        letter (and shown (string.match (string.lower shown) "^(%l)$"))
        form (if (and letter (= (engine.char-scancode letter) code)) [:char letter] [:key id])]
    (each [_ name (ipairs (modifier-names))] (table.insert form name))
    form))

(fn f-key-result [code]
  "F-Taste mit den gehaltenen Umschaltern: :reserved, wenn sie der Engine gehört (F3 bis F6 immer, F1, F2 und F7 bis F11
  mit Strg+Umschalt, `dev-keys = ctrl+shift` beim Start mit --editor), sonst ihre Form."
  (let [mask (actions.modifiers)]
    (if (or (and (>= code F3) (<= code F6)) (= mask CTRL-SHIFT)) :reserved (key-form code))))

(fn take-key []
  "Je Schritt während der Aufnahme: :cancel (Escape), :reserved (Taste der Engine), eine Form (die Taste) oder nil.
  F1 bis F11 meldet last-pressed im Entwicklungsmodus nicht; sie kommen über key-pressed?."
  (let [state (recording)]
    (when (and state (not= state.step (engine.raw.engine_step_number)))
      (var result nil)
      (when (engine.key-pressed? :escape) (set result :cancel))
      (each [index name (ipairs F-KEYS) &until result]
        (when (engine.key-pressed? name) (set result (f-key-result (+ F1 index -1)))))
      (var index 1)
      (while (not result)
        (let [(kind id) (engine.last-pressed index)]
          (if (= kind nil)
              (set result :none)
              (do
                (when (= kind :key)
                  (let [code (engine.input-code :key id)]
                    (if (= code ESCAPE) (set result :cancel)
                        (and (>= code F1) (<= code F11)) (set result (f-key-result code))
                        (and (>= code FIRST-MODIFIER) (<= code LAST-MODIFIER)) nil
                        (set result (key-form code)))))
                (set index (+ index 1))))))
      (if (= result :none) nil result))))

{: form-text : forms-text : parse-form : parse-forms : sections : shown-text : conflicts : conflict-text
 : fixed? : custom? : capture : assign : remove : reset : reset-all : apply-settings
 : recording : resting? : start-recording : stop-recording : take-key : label-of}
