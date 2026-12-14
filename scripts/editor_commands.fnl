;; Befehlsregister des Editors. Ein Befehl hat eine Kennung, eine deutsche Beschriftung, eine Gruppe (Titel der
;; Menüleiste), einen Rückrufnamen, einen Kontext und zwei Zustände (gesperrt, angehakt). Menüleiste, Werkzeugleiste,
;; Kontextmenüs und Befehlspalette bauen ihre Einträge hieraus; es gibt keinen zweiten Ort für Namen, Gruppen oder
;; Zustände. Kürzel stehen nicht hier, sondern in editor_keys.fnl (Aktionen aus actions.fnl).
;;
;;   (local commands (require :editor_commands))
;;   (commands.register {:id "file.save" :label "Speichern" :group "Datei"
;;                       :callback "befehl" :context {:documents ["scene"]}})
;;   (commands.find "file.save")            ; der Eintrag oder nil
;;   (commands.enabled? "file.save" ctx)    ; Kontext und Rückruf befragt, ohne Tabelle je Aufruf
;;   (commands.checked? "view.raster" ctx)
;;   (commands.run "file.save" ctx callbacks) ; Rückruf (fn [id befehl ctx] …)
;;   (commands.items {:context ctx :shortcut keys.display-text})          ; Menüfolge (Gruppen mit Einträgen)
;;   (commands.items {:context ctx :shortcut f :palette true})            ; Palettenfolge (flach, ohne Trenner)
;;
;; Kein Modul der Engine: Das Register läuft unter LuaJIT allein. Der Bestand
;; liegt in _G und übersteht F5; register mit derselben Kennung ersetzt den Eintrag an seiner Stelle, sodass ein
;; erneut geladenes Skript keine Doppelten anlegt. items baut Listen und ist Bauarbeit, nicht je Schritt; find,
;; enabled?, checked? und run legen keine Tabelle an und dürfen je Schritt laufen.
;;
;; Reihenfolge: Gruppen nach ihrem ersten Auftreten, Befehle je Gruppe nach :order (Vorgabe die Anmeldefolge),
;; bei Gleichstand nach der Anmeldefolge. So sind Menü und Palette in jedem Lauf gleich.
(local {: t} (require :lang))
;; Leerer Kontext für Zustandsfunktionen, wenn der Aufrufer keinen übergibt: Die Funktionen bekommen immer eine
;; Tabelle, und die Abfrage legt trotzdem keine an.
(local EMPTY-CONTEXT {})

(fn fail [message]
  (error message 0))

(fn store []
  "Bestand des Registers; _G hält ihn über F5."
  (or (rawget _G :__engine-editor-commands)
      (let [fresh {:ids [] :by-id {} :groups [] :group-ids {} :next-index 0}]
        (rawset _G :__engine-editor-commands fresh)
        fresh)))

(fn check-flag [value field id]
  "Zustand: fehlt, ein Wahrheitswert oder eine Funktion (context) → Wahrheitswert."
  (when (not (or (= value nil) (= (type value) :boolean) (= (type value) :function)))
    (fail (.. "Befehl " (tostring id) ": " field " ist ein Wahrheitswert oder eine Funktion"))))

(fn validate-context [context id]
  (when (not= context nil)
    (when (not= (type context) :table)
      (fail (.. "Befehl " (tostring id) ": context ist eine Tabelle")))
    (when (not= context.documents nil)
      (when (not= (type context.documents) :table)
        (fail (.. "Befehl " (tostring id) ": context.documents ist eine Liste")))
      (each [_ name (ipairs context.documents)]
        (when (not= (type name) :string)
          (fail (.. "Befehl " (tostring id) ": eine Dokumentart ist ein Text")))))
    (each [_ field (ipairs [:selection :project])]
      (when (not (or (= (. context field) nil) (= (type (. context field)) :boolean)))
        (fail (.. "Befehl " (tostring id) ": context." (tostring field) " ist ein Wahrheitswert"))))))

(fn remove-id [list id]
  "Entfernt id aus list; liefert die Stelle oder nil."
  (var position nil)
  (for [i 1 (length list) &until position]
    (when (= (. list i) id) (set position i)))
  (when position (table.remove list position))
  position)

(fn before? [a b]
  "Reihenfolge zweier Befehle: :order (Vorgabe die Anmeldefolge), bei Gleichstand die Anmeldefolge."
  (let [first-order (or a.order a.index)
        second-order (or b.order b.index)]
    (or (< first-order second-order)
        (and (= first-order second-order) (< a.index b.index)))))

(fn insert-ordered [s group record]
  "Fügt record.id an seiner Stelle in die Befehlsliste der Gruppe ein."
  (let [list (. s.group-ids group)]
    (var position nil)
    (for [i 1 (length list) &until position]
      (when (before? record (. s.by-id (. list i))) (set position i)))
    (table.insert list (or position (+ (length list) 1)) record.id)))

(fn register [definition]
  "Meldet einen Befehl an oder ersetzt einen mit derselben Kennung an seiner Stelle. Liefert den Eintrag.
  Felder: :id (Pflicht), :label, :group, :callback (Name in der Rückruftabelle), :enabled, :checked (Wahrheitswert
  oder Funktion von context), :context ({:documents […] :selection true :project true}), :order (Zahl),
  :separator (Trenner vor dem Eintrag in der Menüfolge), :palette (false: nur im Menü, nicht in der Befehlspalette;
  etwa die Einträge von „Zuletzt geöffnet ▸“)."
  (when (not= (type definition) :table)
    (fail "ein Befehl ist eine Tabelle"))
  (let [id definition.id]
    (when (or (= id nil) (= id ""))
      (fail "ein Befehl braucht eine id"))
    (let [group (or definition.group (t :ed.commands.default_group))
          label (or definition.label (tostring id))
          callback definition.callback]
      (when (not= (type group) :string)
        (fail (.. "Befehl " (tostring id) ": group ist ein Text")))
      (when (not= (type label) :string)
        (fail (.. "Befehl " (tostring id) ": label ist ein Text")))
      (when (not (or (= callback nil) (= (type callback) :string)))
        (fail (.. "Befehl " (tostring id) ": callback ist ein Name")))
      (when (and (not= definition.order nil) (not= (type definition.order) :number))
        (fail (.. "Befehl " (tostring id) ": order ist eine Zahl")))
      (check-flag definition.enabled :enabled id)
      (check-flag definition.checked :checked id)
      (validate-context definition.context id)
      (let [s (store)
            old (. s.by-id id)
            index (if old old.index (+ s.next-index 1))
            record {:id id :label label :group group :callback callback
                    :enabled definition.enabled :checked definition.checked
                    :context definition.context :order definition.order
                    :separator (= definition.separator true) :index index
                    :palette (not= definition.palette false)}]
        (when (not old) (set s.next-index index))
        (when (not (. s.group-ids group))
          (table.insert s.groups group)
          (tset s.group-ids group []))
        (when old (remove-id (. s.group-ids old.group) id))
        (tset s.by-id id record)
        (insert-ordered s group record)
        (when (not old) (table.insert s.ids id))
        record))))

(fn unregister [id]
  "Nimmt einen Befehl aus dem Register; liefert, ob es ihn gab."
  (let [s (store)
        old (. s.by-id id)]
    (if old
        (do
          (tset s.by-id id nil)
          (remove-id (. s.group-ids old.group) id)
          (remove-id s.ids id)
          true)
        false)))

(fn clear []
  "Leert das Register (für Prüfungen und einen neuen Bestand)."
  (let [s (store)]
    (set s.ids [])
    (set s.by-id {})
    (set s.groups [])
    (set s.group-ids {})
    (set s.next-index 0)
    nil))

(fn find [id]
  "Der Eintrag zu id oder nil."
  (. (. (store) :by-id) id))

(fn present? [value]
  (and (not= value nil) (not= value false)))

(fn document-allowed? [documents context]
  (if (= context nil)
      false
      (let [document (. context :document)]
        (var found false)
        (each [_ name (ipairs documents) &until found]
          (when (= name document) (set found true)))
        found)))

(fn context-allows? [record context]
  "Ob der erklärte Kontext des Befehls zu context passt. Fragt keine Funktionen."
  (let [wanted record.context]
    (if (= wanted nil)
        true
        (and (or (= wanted.documents nil) (document-allowed? wanted.documents context))
             (or (not wanted.selection) (and (not= context nil) (present? (. context :selection))))
             (or (not wanted.project) (and (not= context nil) (present? (. context :project))))))))

(fn evaluate [given context default]
  "Wert eines Zustands: fehlt → default, Wahrheitswert → er selbst, Funktion → ihr Ergebnis als Wahrheitswert.
  Die Funktion bekommt immer eine Tabelle (leer, wenn der Aufrufer keinen Kontext hat)."
  (if (= given nil) default
      (= (type given) :boolean) given
      (if (given (or context EMPTY-CONTEXT)) true false)))

(fn enabled? [id context]
  "Ob der Befehl im Kontext läuft: unbekannt oder Kontext passt nicht → false, sonst der Zustand."
  (let [record (. (. (store) :by-id) id)]
    (if (and record (context-allows? record context))
        (evaluate record.enabled context true)
        false)))

(fn checked? [id context]
  "Ob der Befehl angehakt erscheint; unbekannt → false. Unabhängig davon, ob er gesperrt ist."
  (let [record (. (. (store) :by-id) id)]
    (if record (evaluate record.checked context false) false)))

(fn run [id context callbacks]
  "Führt den Befehl aus: prüft Bekanntheit und Zustand, ruft (callback id befehl context) aus callbacks und liefert
  true und dessen Ergebnis. Sonst false und den Grund (gesperrt, kein Rückruf, Rückruf fehlt)."
  (let [record (. (. (store) :by-id) id)]
    (if (= record nil)
        (values false (t :ed.commands.unknown {:id (tostring id)}))
        (not (enabled? id context))
        (values false (t :ed.commands.disabled {:label record.label}))
        (= record.callback nil)
        (values false (t :ed.commands.no_callback {:label record.label}))
        (let [callback (and callbacks (. callbacks record.callback))]
          (if (= callback nil)
              (values false (t :ed.commands.callback_missing {:name record.callback}))
              (values true (callback record.id record context)))))))

;; --- Menü- und Palettenfolge (Bauarbeit, nicht je Schritt) ---

(fn shortcut-text [options id]
  (let [source options.shortcut]
    (if (= source nil) nil
        (= (type source) :function) (source id)
        (= (type source) :table) (. source id)
        (fail "shortcut ist eine Funktion (id) → Text oder eine Tabelle id → Text"))))

(fn entry-of [options record]
  (let [context options.context
        text (shortcut-text options record.id)]
    {:id record.id :label record.label :group record.group
     :enabled (enabled? record.id context)
     :checked (checked? record.id context)
     :shortcut (if (and (= (type text) :string) (> (length text) 0)) text nil)}))

(fn group-entries [s group options palette]
  "Einträge einer Gruppe in ihrer Folge; ein Befehl mit :separator erscheint in der Menüfolge als Trenner (nicht als
  erster der Gruppe) und in der Palette gar nicht."
  (let [result []]
    (each [_ id (ipairs (. s.group-ids group))]
      (let [record (. s.by-id id)]
        (when record
          (if record.separator
              (when (and (not palette) (> (length result) 0))
                (table.insert result {:separator true}))
              (when (or (not palette) record.palette)
                (table.insert result (entry-of options record)))))))
    result))

(fn layout-entries [s layout options]
  "Einträge einer Menübeschreibung: Kennungen werden Befehle (unbekannte fallen weg, etwa ein Befehl nur im
  Entwicklungsmodus), :separator Trenner, {:label :items} Untermenüs (leere fallen weg). Trenner stehen nie am Anfang,
  am Ende oder doppelt; so darf eine Beschreibung Befehle nennen, die nicht immer angemeldet sind."
  (let [result []]
    (each [_ item (ipairs layout)]
      (if (= item :separator)
          (when (and (> (length result) 0) (not (. result (length result) :separator)))
            (table.insert result {:separator true}))
          (= (type item) :table)
          (let [children (layout-entries s (or item.items []) options)]
            (when (> (length children) 0)
              (table.insert result {:id item.id :label item.label :items children})))
          (let [record (. s.by-id item)]
            (when (and record (not record.separator))
              (table.insert result (entry-of options record))))))
    (when (and (> (length result) 0) (. result (length result) :separator))
      (table.remove result))
    result))

(fn items [options]
  "Folge der Befehle für Menüs und Palette. Ohne :palette eine Liste von Gruppen {:id :label :items}; mit
  :palette true eine flache Liste aller Einträge (ohne Trenner). :context wird geprüft, :shortcut liefert den
  Anzeigetext (Funktion id → Text oder Tabelle). Gesperrte Befehle erscheinen mit :enabled false.
  :layout (nur Menüfolge) ist eine Menübeschreibung [{:label \"Datei\" :items [\"file.open\" :separator
  {:label \"Untermenü\" :items […]}]} …]: Sie bestimmt Titel, Folge, Trenner und Untermenüs; ohne sie gelten die
  Gruppen der Anmeldung. Ein Menü ohne Einträge erscheint nicht."
  (let [opts (or options {})
        s (store)]
    (if (and (not= opts.palette true) opts.layout)
        (let [result []]
          (each [index menu (ipairs opts.layout)]
            (let [entries (layout-entries s (or menu.items []) opts)]
              (when (> (length entries) 0)
                (table.insert result {:id (or menu.id (.. "group-" (tostring index)))
                                      :label menu.label :items entries}))))
          result)
        (= opts.palette true)
        (let [result []]
          (each [_ group (ipairs s.groups)]
            (each [_ entry (ipairs (group-entries s group opts true))]
              (table.insert result entry)))
          result)
        (let [result []]
          (each [index group (ipairs s.groups)]
            (let [entries (group-entries s group opts false)]
              (when (> (length entries) 0)
                (table.insert result {:id (.. "group-" (tostring index))
                                      :label group :items entries}))))
          result))))

(fn copy-options [options palette]
  (let [result {}]
    (each [key value (pairs (or options {}))] (tset result key value))
    (tset result :palette palette)
    result))

(fn menu-items [options]
  "Menüfolge (Gruppen mit Einträgen); dasselbe wie items ohne :palette."
  (items (copy-options options false)))

(fn palette-items [options]
  "Palettenfolge (flach, ohne Trenner); dasselbe wie items mit :palette true."
  (items (copy-options options true)))

(fn collect-ids [layout result]
  (each [_ item (ipairs layout)]
    (if (= (type item) :table) (collect-ids (or item.items []) result)
        (not= item :separator) (tset result item true)))
  result)

(fn unplaced [layout]
  "Angemeldete Befehle (ohne Trenner), die eine Menübeschreibung nicht nennt, in der Anmeldefolge: Sie stehen nur in
  der Palette (und wo der Aufrufer sie sonst zeigt, etwa in einer Leiste)."
  (let [s (store)
        placed {}
        result []]
    (each [_ menu (ipairs layout)] (collect-ids (or menu.items []) placed))
    (each [_ id (ipairs s.ids)]
      (let [record (. s.by-id id)]
        (when (and record (not record.separator) (not (. placed id)))
          (table.insert result id))))
    result))

(fn set-host [host]
  "Die Anwendung meldet, wie der Befehlskanal (Kurzformen commands, run) ihre Befehle befragt und ausführt:
  {:context (fn [] kontext) :invoke (fn [id] ok) :shortcut (fn [id] text)}. Nur ein Eintrag im Bestand von _G (übersteht
  F5); die Anwendung ruft dasselbe wie ihre Menüleiste, der Kanal erfindet keinen zweiten Weg."
  (rawset _G :__engine-commands-host host)
  host)

(fn host []
  "Was set-host gemeldet hat, oder nil."
  (rawget _G :__engine-commands-host))

{: register : unregister : clear : find : enabled? : checked? : run
 : items : menu-items : palette-items : unplaced : set-host : host}
