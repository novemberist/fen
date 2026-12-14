;; Kürzel des Editors. Bindet Befehle aus editor_commands.fnl an benannte Aktionen aus actions.fnl (Umschalter,
;; Umbelegen, Abzug und Konflikte kommen von dort) und liefert die Anzeigetexte für Menüs und Befehlspalette.
;;
;;   (local keys (require :editor_keys))
;;   (keys.bind "file.save" [:key :s :ctrl])          ; Aktion "editor-file.save"
;;   (keys.bind-as "scene.play" :play [:key :return :ctrl])
;;   (keys.binding-text "file.save")                   ; "ctrl+S" (deutsche Tastatur, Layout true)
;;   (keys.display-text "file.save")                   ; "Strg+S" für die Oberfläche
;;   (keys.conflicts)                                        ; Paare von Befehlen mit derselben Eingabe
;;   (keys.rebind "file.save" [:key :w :ctrl])         ; Umbelegen (Vorgabe bleibt)
;;   (keys.reset "file.save")                          ; zurück auf die Vorgabe
;;
;; Eine Aktion gehört zu genau einem Befehl; zwei Befehle mit derselben Aktion sind ein Fehler, weil beide auf dieselbe
;; Eingabe hörten. Zwei Befehle mit verschiedenen Aktionen auf derselben Eingabe sind ein Konflikt: bind liefert ihn
;; zurück und conflicts nennt ihn; was damit geschieht, entscheidet der Editor (etwa den späteren Befehl sperren).
;; Der Bestand liegt in _G und übersteht F5; bind ist mit derselben Kennung wiederholbar. binding-text und
;; display-text legen Tabellen an (Bauarbeit); action-of, bound?, conflicts-of und conflicts befragen nur den Bestand.
(local actions (require :actions))
(local commands (require :editor_commands))
(local lang (require :lang))
(local t lang.t)

(fn modifier-label [name]
  "Anzeigename eines Umschalters in der gewählten Sprache; ein unbekannter Name bleibt, wie er ist."
  (if (= name :ctrl) (t :ed.keys.ctrl)
      (= name :shift) (t :ed.keys.shift)
      (= name :alt) (t :ed.keys.alt)
      (= name :gui) (t :ed.keys.meta)
      name))

(fn key-label [name]
  "Anzeigename einer Taste in der Sprache der Oberfläche: SDL nennt Tasten englisch
  („Return“, „Delete“, „Keypad 1“); die Tabelle ed.keys.name.* übersetzt sie (Eingabe, Entf, Num 1). Buchstaben,
  Ziffern und Satzzeichen bleiben, wie die Belegung sie nennt. Nur für die Anzeige des Editors: Spiele und
  actions.source-text behalten die Namen der Engine."
  (if (not= (type name) :string)
      name
      (let [keypad (name:match "^Keypad (.+)$")
            norm (string.lower (name:gsub " " ""))]
        (if keypad
            (t :ed.keys.keypad {:key (key-label keypad)})
            (lang.has? (.. "ed.keys.name." norm))
            (t (.. "ed.keys.name." norm))
            name))))

(fn store []
  (or (rawget _G :__engine-editor-keys)
      (let [fresh {:ids [] :by-id {} :by-action {}}]
        (rawset _G :__engine-editor-keys fresh)
        fresh)))

(fn remove-value [list value]
  (var position nil)
  (for [i 1 (length list) &until position]
    (when (= (. list i) value) (set position i)))
  (when position (table.remove list position))
  position)

(fn need-command [id]
  (let [command (commands.find id)]
    (when (= command nil)
      (error (.. "unbekannter Befehl: " (tostring id)) 3))
    command))

(fn source-display [form axis? code]
  "Eine Quelle in der Form von bind als deutscher Text; Tastenbezeichnungen nach der aktuellen Belegung, Umschalter
  als Strg/Umschalt/Alt/Meta. code ist der beim Binden aufgelöste Platz einer Zeichenquelle."
  (let [kind (. form 1)]
    (if (and (or (= kind :key) (= kind :char)) (> (length form) 2))
        (let [parts []]
          (for [i 3 (length form)]
            (table.insert parts (modifier-label (. form i))))
          ;; [:char "z" …] zeigt den Namen des gebundenen Platzes, [:key …] den Namen seines Platzes; die Umschalter
          ;; setzt dieser Weg selbst, deshalb hier nur die eine Taste ohne ihre Angaben.
          (table.insert parts (key-label (if (= kind :char)
                                              (actions.source-text [:char (. form 2)] false true code)
                                              (actions.source-text [:key (. form 2)] false true))))
          (table.concat parts "+"))
        (or (= kind :key) (= kind :char))
        (key-label (actions.source-text form axis? true code))
        (actions.source-text form axis? true code))))

(fn form-text [form]
  "Anzeigetext einer Quelle in der Form von bind ([:key :kp-1 :ctrl], [:char \"q\"]), wie Menüs sie zeigen. Für
  Tasten, die nicht im Register stehen (Einzeltasten der Leiste der 3D-Ansicht): dieselbe eine Stelle wie display-text."
  (source-display form false nil))

(fn action-text [action extra]
  "Anzeigetext der ersten Quelle einer Aktion aus actions.fnl; extra ist eine Liste von Umschaltern, die der Aufrufer
  selbst verlangt (etwa [:ctrl] für Strg+Num 1 an einer Aktion, die nur Num 1 bindet). nil ohne Quelle."
  (let [(forms codes) (actions.binding action)
        form (. forms 1)]
    (when form
      (let [full [(. form 1) (. form 2)]]
        (each [_ name (ipairs (or extra []))] (table.insert full name))
        (for [i 3 (length form)] (table.insert full (. form i)))
        (source-display full false (. codes 1))))))

(fn documents-of [id]
  "Die Dokumentarten, in denen der Befehl gilt, oder nil (überall)."
  (let [command (commands.find id)]
    (and command command.context command.context.documents)))

(fn lists? [list word]
  (accumulate [hit false _ item (ipairs (or list [])) &until hit] (= item word)))

(fn disjoint? [a b]
  "Ob zwei Befehle nie zugleich gelten: Beide nennen Dokumentarten, und keine gemeinsame."
  (let [left (documents-of a)
        right (documents-of b)]
    (and left right (not (accumulate [hit false _ item (ipairs left) &until hit] (lists? right item))))))

(fn conflicts-of [id]
  "Die anderen Befehle, die eine Eingabe dieses Befehls schon belegen, als Liste
  {:command :action :source :text} (leer, wenn keine). Befehle getrennter Dokumentarten teilen sich eine Eingabe ohne
  Konflikt (etwa Strg+G in zwei Dokumentarten); welcher gilt, sagt for-document."
  (let [s (store)
        record (. s.by-id id)
        result []]
    (when record
      (let [axis? (actions.axis? record.action)
            (forms codes) (actions.binding record.action)]
        (each [index form (ipairs forms)]
          (each [_ other (ipairs (actions.conflicts form record.action (. codes index)))]
            (let [other-command (. s.by-action other)]
              (when (and other-command (not (disjoint? id other-command.id)))
                (let [text (source-display form axis? (. codes index))]
                  (var seen false)
                  (each [_ entry (ipairs result) &until seen]
                    (when (and (= entry.command other-command.id) (= entry.text text))
                      (set seen true)))
                  (when (not seen)
                    (table.insert result {:command other-command.id :action other
                                          :source form :text text})))))))))
    result))

(fn bind-as [id action ...]
  "Bindet den Befehl id an die Aktion action mit Quellen wie actions.bind. Liefert die Konflikte dieses Befehls.
  Die Aktion darf zu keinem anderen Befehl gehören; ein erneutes bind ersetzt die Quellen."
  (need-command id)
  (let [s (store)
        old (. s.by-id id)
        other (. s.by-action action)]
    (when (and other (not= other.id id))
      (error (.. "Aktion " (tostring action) " gehört schon zu Befehl " (tostring other.id)) 2))
    (let [record {:id id :action action :index (or (and old old.index) (+ (length s.ids) 1))}]
      ;; Erst die Aktion belegen: Scheitert sie an einer unbekannten Quelle, bleibt der Bestand unverändert.
      (actions.bind action ...)
      (when old (tset s.by-action old.action nil))
      (when (not old) (table.insert s.ids id))
      (tset s.by-id id record)
      (tset s.by-action action record)
      (conflicts-of id))))

(fn bind [id ...]
  "Bindet den Befehl an die abgeleitete Aktion editor-<id>. Quellen wie actions.bind; liefert die Konflikte."
  (bind-as id (.. "editor-" (tostring id)) ...))

(fn unbind [id]
  "Nimmt das Kürzel des Befehls aus dem Bestand (die Aktion selbst bleibt in actions.fnl bestehen); liefert, ob es
  eines gab. Der Aufrufer nimmt den Rückruf aus seinen Kürzeltabellen."
  (let [s (store)
        old (. s.by-id id)]
    (if old
        (do
          (tset s.by-id id nil)
          (tset s.by-action old.action nil)
          (remove-value s.ids id)
          true)
        false)))

(fn clear []
  "Leert den Bestand (für Prüfungen)."
  (let [s (store)]
    (set s.ids [])
    (set s.by-id {})
    (set s.by-action {})
    nil))

(fn action-of [id]
  "Die Aktion des Befehls oder nil."
  (let [record (. (. (store) :by-id) id)]
    (and record record.action)))

(fn bound? [id]
  "Ob der Befehl ein Kürzel hat."
  (not= nil (. (. (store) :by-id) id)))

(fn bound-commands []
  "Die gebundenen Befehle in der Folge der Anmeldung (neue Liste)."
  (let [result []]
    (each [_ id (ipairs (. (store) :ids))] (table.insert result id))
    result))

(fn binding-text [id separator layout]
  "Die Belegung als Text aus actions.binding-text; ohne layout-Angabe mit den Tastennamen der aktuellen Belegung
  (layout true), wie die Oberfläche sie zeigt. nil, wenn der Befehl kein Kürzel hat."
  (let [record (. (. (store) :by-id) id)]
    (when record
      (let [show-layout (if (= layout nil) true layout)]
        (actions.binding-text record.action separator show-layout)))))

(fn display-text [id separator]
  "Die Belegung als deutscher Text für Menüs (Umschalter als Strg/Umschalt/Alt/Meta); nil ohne Kürzel (auch bei einer
  Aktion ohne Quellen, etwa nach dem Entfernen in den Einstellungen)."
  (let [record (. (. (store) :by-id) id)]
    (when record
      (let [axis? (actions.axis? record.action)
            (forms codes) (actions.binding record.action)
            parts []]
        (each [index form (ipairs forms)]
          (table.insert parts (source-display form axis? (. codes index))))
        ;; Ein Befehl, dessen Kürzel entfernt wurde, hat eine Aktion ohne Quellen: kein Text.
        (when (> (length parts) 0)
          (table.concat parts (or separator ", ")))))))

(fn conflicts []
  "Alle Konflikte zwischen zwei Befehlen, jede Überschneidung einmal, in der Folge der Anmeldung:
  Liste {:a :b :source :text}."
  (let [s (store)
        position {}
        result []]
    (each [index id (ipairs s.ids)] (tset position id index))
    (each [_ id (ipairs s.ids)]
      (each [_ entry (ipairs (conflicts-of id))]
        (let [left (. position id)
              right (. position entry.command)]
          (when (and left right (< left right))
            (table.insert result {:a id :b entry.command :source entry.source :text entry.text})))))
    result))

(fn for-document [id document]
  "Der Befehl, der zur gedrückten Eingabe des Befehls id in dieser Dokumentart gehört: id selbst, wenn er dort gilt oder
  keine Dokumentart nennt, sonst ein anderer mit derselben Eingabe, der sie nennt; ohne einen solchen id."
  (let [s (store)
        record (. s.by-id id)
        own (documents-of id)]
    (if (or (not record) (not own) (lists? own document)) id
        (let [(forms codes) (actions.binding record.action)]
          (accumulate [found id index form (ipairs forms) &until (not= found id)]
            (accumulate [hit id _ other (ipairs (actions.conflicts form record.action (. codes index))) &until (not= hit id)]
              (let [command (. s.by-action other)]
                (if (and command (lists? (documents-of command.id) document)) command.id hit))))))))

(fn conflict? [id]
  "Ob der Befehl eine Eingabe mit einem anderen Befehl teilt."
  (> (length (conflicts-of id)) 0))

(fn rebind [id ...]
  "Ersetzt die Quellen des Befehls (wie actions.rebind); die Vorgabe bleibt. Liefert die Konflikte."
  (let [record (. (. (store) :by-id) id)]
    (when (= record nil)
      (error (.. "Befehl ohne Kürzel: " (tostring id)) 2))
    (actions.rebind record.action ...)
    (conflicts-of id)))

(fn reset [id]
  "Setzt das Kürzel des Befehls auf die Vorgabe zurück; liefert die Konflikte."
  (let [record (. (. (store) :by-id) id)]
    (when record (actions.reset-binding record.action))
    (conflicts-of id)))

(fn custom? [id]
  "Ob die Belegung des Befehls von der Vorgabe abweicht; nil ohne Kürzel."
  (let [record (. (. (store) :by-id) id)]
    (and record (actions.custom? record.action))))

{: bind : bind-as : unbind : clear : action-of : bound? : bound-commands
 : binding-text : display-text : form-text : action-text : key-label : conflicts : conflicts-of : for-document : conflict? : rebind : reset : custom?}
