;; Nachbesserungen an Abläufen als Dokumente: das Format :clips für documents.fnl. Eine Einheit ist der Name eines
;; Ablaufs. Ohne Engine lauffähig.
;;
;;   (require :clip_document)
;;   (local doc (documents.open :clips "clips 1\n" "assets/models/walker.clips"))
;;   (documents.run doc {:do :set-field :clip "Gehen" :item "trim" :field "start" :value 0.1})
;;   (documents.run doc {:do :settle :clip "Gehen" :item "speed" :field "factor" :original 1})
;;
;; Ein Stand ohne Zeile und Kommentar ist leer
;; (:empty?): Speichern entfernt dann die Datei, statt eine leere zu schreiben (wie .model).
(local ct (require :clip_text))
(local documents (require :documents))

(fn describe [command]
  (.. (tostring command.do) " " (tostring (or command.clip command.name))
      (if command.item (.. " " command.item) "")
      (if (= (type command.node) :string) (.. " " command.node) "")
      (if (= (type command.curve) :string) (.. " curve " command.curve) "")
      (if command.event (.. " " command.event (if command.ordinal (.. "#" command.ordinal) "")) "")
      (if (not= command.to nil) (.. " → " (tostring command.to)) "")
      (if (and command.name command.clip) (.. " → " command.name) "")
      (if command.field (.. "." command.field) "")
      (if (not= command.value nil) (.. "=" (tostring command.value)) "")
      (if (not= command.at nil) (.. " at=" (tostring command.at)) "")
      (if command.tangent (.. " tangent=" (tostring command.tangent)) "")
      (if (not= command.old nil) (.. " (vorher " (tostring command.old) ")") "")))

(fn slot [command]
  (if (= command.do :set-field) (.. (tostring command.clip) " " (tostring command.item) " " (tostring command.field))
      (= command.do :set-event) (.. (tostring command.clip) " event " (tostring command.event) "#"
                                    (tostring command.ordinal))))

;; Derive-mirrored (ein abgeleiteter Ablauf mit mirror axis=x), set-mirror-names und reset-mirror-names
;; (Zeile mirror-names der Datei, Einheit „\tmirror-names“).
;; Der Inspektor mit Schema nennt die Komponente zugleich als Einheit (ui_widgets_editor). Seine Komponenten heißen
;; deshalb „<Ablauf>\t<Zeile>“ (part-unit): trim, loop, speed, „event Name#n“ (Ereignis der glb), „event Name@Zeit“ (neues
;; Ereignis). Jeder Befehl meldet diese Einheit neben dem Namen des Ablaufs, damit die Zeile nach Rückgängig neu liest.
(fn part-unit [clip item] (.. (tostring clip) "\t" (tostring item)))

(fn split-unit [unit]
  "Ablauf und Zeile aus einer Einheit „<Ablauf>\t<Zeile>“, sonst nil."
  (when (= (type unit) :string)
    (let [(clip item) (unit:match "^(.-)\t(.*)$")]
      (values clip item))))

(fn event-key [name ordinal] (.. "event " (tostring name) "#" (tostring ordinal)))
;; Einheiten der Versätze: „offset Knoten“ und „key Knoten@Zeit“.
(fn offset-key [node] (.. "offset " (tostring node)))
(fn key-key [node at] (.. "key " (tostring node) "@" (ct.format-number at)))
(fn curve-key [name] (.. "curve " (tostring name)))
(fn curve-key-key [name at] (.. "curve " (tostring name) "@" (ct.format-number at)))
(fn new-event-key [name at] (.. "event " (tostring name) "@" (ct.format-number at)))

(fn event-value [document clip item field]
  "Wert eines Felds einer Ereigniszeile (at, on) aus „event Name#n“ oder „event Name@Zeit“, sonst nil."
  (let [(name ordinal) (item:match "^event (.-)#(%d+)$")
        (new-name at) (when (not name) (item:match "^event (.-)@([^@]*)$"))
        wanted-at (tonumber at)]
    (var found nil)
    (each [_ op (ipairs (ct.event-ops-of document clip)) &until found]
      (when (if name (and (= op.event name) (= op.ordinal (tonumber ordinal)))
                (and new-name wanted-at (= op.event new-name) (= op.ordinal 0) op.at
                     (< (math.abs (- op.at wanted-at)) 1e-4)))
        (set found op)))
    (when found
      (case field
        "at" found.at
        "on" (if found.off false nil)
        "name" (when (= found.ordinal 0) found.event)
        _ nil))))

(fn value [document unit component field]
  ;; Der Inspektor nennt die Zeile (trim, loop, speed) als Komponente; die Einheit ist der Ablauf. Komponenten
  ;; „<Ablauf>\t<Zeile>“ tragen den Ablauf selbst.
  (let [(clip item) (split-unit component)]
    (if (not clip) (ct.value-at document unit component field)
        (= (item:sub 1 6) "event ") (event-value document clip item field)
        ;; Die Drehung der Wurzel ist im Inspektor ein Schalter (turn=y an, sonst aus).
        (and (= item "root") (= field "turn")) (let [v (ct.value-at document clip item field)] (when v (= v "y")))
        ;; Spiegeln ist ein Schalter (axis=x an); die Namensregeln stehen auf Dateiebene („\tmirror-names“).
        (and (= item "mirror") (= field "axis")) (let [v (ct.value-at document clip item field)] (when v (= v "x")))
        (= item "mirror-names") (ct.mirror-names-text document)
        ;; Versatz (drei Zahlen) und Schlüssel (at, drei Zahlen).
        (= (item:sub 1 7) "offset ") (ct.offset-value document clip (item:sub 8) field)
        (= (item:sub 1 4) "key ")
        (let [(node at) (item:match "^key (.-)@([^@]*)$")
              line (and node (tonumber at) (ct.key-line document clip node (tonumber at)))]
          (when (and line (not line.bad))
            (let [k (accumulate [found nil _ entry (ipairs (ct.keys-of document clip)) &until found]
                      (when (and (= entry.node node) (< (math.abs (- entry.at (tonumber at))) 1e-4)) entry))]
              (when k (case field "at" k.at "rotation" (or k.rotation [0 0 0]) "position" (or k.position [0 0 0]) _ nil)))))
        ;; Kurve (Name) und Schlüssel einer Kurve (at, value).
        (= (item:sub 1 6) "curve ")
        (let [(curve at) (item:match "^curve (.-)@([^@]*)$")]
          (if (not curve)
              (let [name (item:sub 7)]
                (when (and (= field "name")
                           (accumulate [found false _ k (ipairs (ct.curve-keys-of document clip)) &until found]
                             (= k.name name)))
                  name))
              (let [k (and (tonumber at)
                           (accumulate [found nil _ entry (ipairs (ct.curve-keys-of document clip)) &until found]
                             (when (and (= entry.name curve) (< (math.abs (- entry.at (tonumber at))) 1e-4)) entry)))]
                ;; Art und Steigungen des Schlüssels (nil: linear).
                (when k (case field "at" k.at "value" k.value "tangent" k.tangent "slope" k.slope "in" k.in
                             "out" k.out _ nil)))))
        (ct.value-at document clip item field))))

(fn unit-of-command [command]
  "Die Einheit der Zeile, die ein Befehl ändert (nil für Befehle an ganzen Abläufen)."
  (case command.do
    (where (or :set-field :reset-field :settle))
    (if (= command.item "offset") (part-unit command.clip (offset-key command.node)) (part-unit command.clip command.item))
    (where (or :set-key :remove-key :move-key :set-tangent) (not= command.curve nil))
    (part-unit command.clip (curve-key-key command.curve command.at))
    (where (or :set-key :remove-key)) (part-unit command.clip (key-key command.node command.at))
    :move-key (part-unit command.clip (key-key command.node command.at))
    :rename-curve (part-unit command.clip (curve-key command.curve))
    (where (or :set-event :reset-event)) (part-unit command.clip (event-key command.event command.ordinal))
    (where (or :add-event :remove-event)) (part-unit command.clip (new-event-key command.event command.at))
    :move-event (part-unit command.clip (new-event-key command.event command.at))
    :rename-event (part-unit command.clip (new-event-key command.event command.at))
    ;; Namensregeln auf Dateiebene, abgeleiteter gespiegelter Ablauf.
    (where (or :set-mirror-names :reset-mirror-names)) (part-unit "" "mirror-names")
    :derive-mirrored (part-unit command.name "mirror")
    _ nil))

(local commands {})
(each [name run (pairs ct.commands)]
  (tset commands name
        (fn [document command]
          (let [(units reason) (run document command)
                extra (and units (unit-of-command command))]
            (when extra (table.insert units extra))
            (values units reason)))))

(fn affected-fields [_document command]
  (case command.do
    (where (or :set-field :reset-field :settle) (= command.item "offset"))
    [{:unit (part-unit command.clip (offset-key command.node)) :component (part-unit command.clip (offset-key command.node))
      :field command.field}]
    (where (or :set-field :reset-field :settle))
    [{:unit command.clip :component command.item :field command.field}
     {:unit (part-unit command.clip command.item) :component (part-unit command.clip command.item)
      :field command.field}]
    (where (or :set-event :reset-event))
    [{:unit command.clip :component "event" :field (.. (tostring command.event) "#" (tostring command.ordinal))}
     {:unit (part-unit command.clip (event-key command.event command.ordinal))
      :component (part-unit command.clip (event-key command.event command.ordinal)) :field "at"}
     {:unit (part-unit command.clip (event-key command.event command.ordinal))
      :component (part-unit command.clip (event-key command.event command.ordinal)) :field "on"}]
    (where (or :set-mirror-names :reset-mirror-names))
    [{:unit (part-unit "" "mirror-names") :component (part-unit "" "mirror-names") :field "names"}]
    :set-tangent (icollect [_ field (ipairs ["tangent" "slope" "in" "out"])]
                   {:unit (part-unit command.clip (curve-key-key command.curve command.at))
                    :component (part-unit command.clip (curve-key-key command.curve command.at)) : field})
    _ []))

(documents.register-format :clips
  {:read (fn [text name] (ct.read-text text name))
   :write ct.write-text
   :commands commands
   :empty? ct.empty?
   : describe : slot : value :affected-fields affected-fields})

(fn format-of [path]
  (when (and (= (type path) :string) (path:find "%.clips$")) :clips))

{: format-of : part-unit : split-unit : event-key : new-event-key : offset-key : key-key : curve-key : curve-key-key}
