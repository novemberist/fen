;; Auswahl „+ Komponente“ im Inspektor — die Komponenten der Engine (api/components.json über
;; component_values) und die mit dem Makro `component` erklärten Komponenten eines Projekts (aus dem Quelltext seiner
;; Skripte gelesen, nicht ausgeführt: Der Editor lädt die Skripte des Spiels nicht), dazu die Vorlage einer neuen
;; Komponentenart. Rein, ohne Engine.
;;
;;   (local choices (require :component_choices))
;;   (choices.engine-entries)                         ; [{:name :label :enabled :fields}]
;;   (choices.shipped-entries read)                   ; mitgelieferte Spielkomponenten (Mover, Item, PlayerFigure, Npc), read: Pfad -> Text
;;   (choices.project-entries [{:path "scripts/a.fnl" :text "…"}])
;;   (choices.name-problem "Gate" ["Player"])          ; nil oder Grund
;;   (choices.addition text "Gate")                    ; Text, der am Ende des Skripts eingefügt wird
(local cv (require :component_values))
(local ct (require :component_types))
(local forms (require :fennel_forms))

(fn required-without-default [name]
  "Pflichtfelder einer Komponente der Engine ohne Vorgabe (die der Editor nicht raten kann, etwa ein Pfad)."
  (let [component (cv.component name)
        result []]
    (each [_ field (ipairs (or (and component component.fields) []))]
      (when (and field.required (= field.default nil)) (table.insert result field.name)))
    result))

(fn required-asset [name]
  "Das einzelne, vor dem Anlegen zu wählende Asset-Feld der Komponente."
  (let [missing (required-without-default name)
        field (and (= (length missing) 1) (cv.field-of name (. missing 1)))]
    (when (and field (= field.type :asset)) field)))

(fn read-string [text at]
  "Der Text einer Zeichenkette ab der Stelle at (dort steht das öffnende Anführungszeichen) und die Stelle dahinter."
  (let [parts []]
    (var index (+ at 1))
    (var done false)
    (while (and (not done) (<= index (length text)))
      (let [character (text:sub index index)]
        (if (= character "\\")
            (let [next (text:sub (+ index 1) (+ index 1))]
              (table.insert parts (if (= next "n") "\n" next))
              (set index (+ index 2)))
            (= character "\"")
            (do (set done true) (set index (+ index 1)))
            (do (table.insert parts character) (set index (+ index 1))))))
    (values (table.concat parts) index)))

(fn header-of [text]
  "Die Angaben vor den Feldern einer Form (component Name [Obertyp] [\"Beschreibung\"] [:icon \"symbol\"] [:label
  \"Name\"] …): {:description :icon :label}. Liest nur den Kopf, nie die Felder."
  (let [result {}
        after (text:match "^%(component%s+[%w_%-]+()")]
    (when after
      (var at after)
      (fn skip-space [] (let [(_ stop) (text:find "^%s*" at)] (set at (+ stop 1))))
      (skip-space)
      ;; Obertyp: ein Name ohne Anführungszeichen, Doppelpunkt und Klammer.
      (let [(_ stop) (text:find "^[%a_][%w_%-%.]*" at)]
        (when stop (set at (+ stop 1)) (skip-space)))
      (when (= (text:sub at at) "\"")
        (let [(value next) (read-string text at)]
          (set result.description value)
          (set at next)
          (skip-space)))
      (var more true)
      (while more
        (let [key (text:match "^:(%a+)" at)]
          (if (and (or (= key "icon") (= key "label")) (= (text:sub (+ at 1 (length key)) (+ at 1 (length key))) " "))
              (do
                (set at (+ at 1 (length key)))
                (skip-space)
                (if (= (text:sub at at) "\"")
                    (let [(value next) (read-string text at)]
                      (tset result key value)
                      (set at next)
                      (skip-space))
                    (set more false)))
              (set more false)))))
    result))

(fn engine-entries [translate]
  "Komponenten der Engine in Schemafolge. Ohne Pflichtfeld frei; body bekommt kind=static; model fragt die Datei
  (:pick :model); eine Komponente, deren Pflichtfeld einen Wert braucht, den nur der Nutzer kennt (Kennung, Abstand),
  erscheint gesperrt mit dem Feld. Nur für den Editor (hidden) und Pflichtkomponenten (transform) fehlen. Der Name im
  Menü ist der Anzeigename; der Name der Datei steht gedämpft rechts daneben (`:detail`, Spalte der Kürzel), die
  Suche findet beides. translate
  (freiwillig, Schlüssel und Vorgabe → Text) nennt Stichwörter für die Suche aus schema.<name>.keywords (etwa „navmesh“
  findet das Wegnetz) und übersetzt den Anzeigenamen über schema.<name>.label wie der Inspektor (vorher stand im
  englischen Menü der deutsche Name des Schemas). Eine gesperrte Komponente nennt ihre Pflichtfelder in :needs; den
  Text „(braucht …)“ setzt component_pick in der Sprache der Oberfläche."
  (let [result []
        say (or translate (fn [_ fallback] fallback))]
    (each [_ name (ipairs (cv.component-names))]
      (when (not (or (cv.hidden? name) (cv.required? name)))
        (let [missing (required-without-default name)
              label (say (.. "schema." name ".label") (cv.label name))
              detail (if (= label name) nil (tostring name))
              words (say (.. "schema." name ".keywords") nil)
              keywords (if words (.. (or detail name) " " words) detail)
              entry (fn [fields] (doto fields (tset :detail detail) (tset :keywords keywords)))]
          (table.insert result
            (if (= (length missing) 0)
                (entry {:name name :label label :enabled true :fields {} :icon (cv.icon name)})
                (and (= name :body) (= (length missing) 1) (= (. missing 1) :kind))
                (entry {:name name :label label :enabled true :fields {:kind :static} :icon (cv.icon name)})
                (required-asset name)
                (entry {:name name :label label :enabled true :fields {} :pick (. (cv.field-of name (. missing 1)) :asset)
                        :icon (cv.icon name)})
                (entry {:name name :label label :needs missing :enabled false :fields {} :icon (cv.icon name)}))))))
    result))

;;; Anzeige der Quellen

(fn stem-of [name]
  "PlayerMovement → player_movement (Umkehrung von component-name-of)."
  (let [snake (name:gsub "%u" (fn [letter] (.. "_" (letter:lower))))]
    (if (= (snake:sub 1 1) "_") (snake:sub 2) snake)))

(local OPENING {"(" true "[" true "{" true})
(local CLOSING {")" true "]" true "}" true})

(fn hook-key [token]
  "Der Name, den ein Teil als Schlüssel einer Tabelle nennt, oder nil: :name als Stichwort und \"name\" als Text
  (in Lua dieselbe Stelle). Andere Teile sind keine Schlüssel."
  (if (= token.role :keyword) (token.value:match "^:(%a+)$")
      (= token.role :string) (token.value:match "^\"([%a_][%w_]*)\"$")
      nil))

(fn behavior-source? [text]
  "Ob der Quelltext eine Tabelle von Haken zurückgibt (ct.hooks: ready, update, touch, enter, leave, moved, …) — dann ist die
  Art ein Verhalten und darf mehrfach stehen. Dieselbe Regel wie die Laufzeit (`entity_scripts.read-file` prüft die
  zurückgegebene Tabelle), hier am Quelltext ohne Ausführen: Die letzte Form der Datei ist die Rückgabe; es zählen
  nur die Schlüssel ihrer obersten Ebene (ein :update als Wert, etwa {:mode :update}, oder in einer verschachtelten
  Tabelle ist keiner). Kommentare und Texte zählen nicht. Grenze: Eine
  Rückgabe über eine Variable oder Haken, die erst per set entstehen, erkennt der Quelltext nicht."
  (let [document (forms.read (or text ""))
        last-form (. document.forms (length document.forms))]
    (when (and last-form (= last-form.character "{") last-form.closed)
      (var depth 0)
      (var elements 0)
      (var found false)
      (each [_ token (ipairs document.tokens) &until found]
        (when (and (>= token.start last-form.start) (< token.start last-form.stop))
          (let [value token.value]
            (if (. OPENING value)
                (do (when (= depth 1) (set elements (+ elements 1)))
                    (set depth (+ depth 1)))
                (. CLOSING value) (set depth (- depth 1))
                (and (= depth 1) (not= token.role :comment) (not= token.role :plain))
                (do (set elements (+ elements 1))
                    (when (= 1 (% elements 2))
                      (let [name (hook-key token)]
                        (when (and name (= true (. ct.hooks name))) (set found true)))))))))
      found)))

(fn several-components? [text]
  "Ob eine Datei mehr als eine Art erklärt. Dann gehört ihre Hakentabelle der Art, deren Dateiname zu ihr passt; die
  übrigen Arten hätte die Laufzeit nicht aus dieser Datei geladen."
  (> (length (forms.find-all (forms.read (or text "")) :component nil)) 1))

(fn behavior-file? [sources name path]
  "Ob die Datei der Art name ein Verhalten ist: die Quelle, die die Laufzeit lädt (Datei nach dem Typnamen), sonst
  die Quelle, in der die Form steht (ein eingebundenes Modul darf die Art erklären) — letztere nur, wenn sie
  nicht mehrere Arten erklärt (deren Hakentabelle gilt der Art mit passendem Dateinamen)."
  (let [stem (stem-of name)]
    (or (accumulate [found false _ source (ipairs (or sources [])) &until found]
          (when (or (= (and source.path (source.path:match "([^/]+)%.fnl$")) stem)
                    (and (= source.path path) (not (several-components? source.text))))
            (behavior-source? source.text)))
        false)))

(fn project-entries [sources]
  "Komponenten des Projekts: jede oberste Form (component Name …) der Quellen {:path :text}, in Dateifolge; ein
  Name gilt einmal. repeatable: die Art ist ein Verhalten (die Datei gibt Haken zurück) und darf je Entity mehrfach
  stehen; eine Datenart bleibt einmalig."
  (let [result []
        seen {}]
    (each [_ source (ipairs (or sources []))]
      (let [document (forms.read (or source.text ""))]
        (each [_ form (ipairs (forms.find-all document :component nil))]
          (when (and form.name (not (. seen form.name)))
            (tset seen form.name true)
            (let [head (header-of (forms.form-text (or source.text "") form))]
              (table.insert result {:name form.name :label (or head.label form.name) :detail source.path
                                    :keywords (.. form.name " " source.path)
                                    :enabled true :fields {} :path source.path :line form.line
                                    :display (or head.label form.name) :icon head.icon
                                    :repeatable (behavior-file? sources form.name source.path)
                                    :description head.description}))))))
    result))

(fn info-of [sources name]
  "Anzeigename, Symbol und Beschreibung der Spielkomponente name aus den Quellen ({:path :text}) oder nil: gesucht wird
  nur der Kopf (component Name …) als Text, ohne den Quelltext zu zerlegen."
  (var found nil)
  (let [needle (.. "(component " name)]
    (each [_ source (ipairs (or sources [])) &until found]
      (let [text (or source.text "")]
        (var from 1)
        (while (and (not found) from)
          (let [at (text:find needle from true)
                after (and at (text:sub (+ at (length needle)) (+ at (length needle))))]
            (if (not at) (set from nil)
                (do
                  ;; Der Name muss hier enden („Player“ nicht in „PlayerTwo“).
                  (if (or (= after "") (after:match "[%s%)]"))
                      (let [head (header-of (text:sub at (+ at 3000)))]
                        (set found {:label (or head.label name) :icon head.icon :description head.description
                                    :path source.path}))
                      (set from (+ at 1))))))))))
  found)

;;; Mitgelieferte Spielkomponenten

;; Spielkomponenten, die die Engine selbst mitbringt (großgeschrieben, mit Schema aus dem Makro component), und die
;; Quelle ihrer Form: Der Editor zeigt sie in „+ Komponente“ bei den Komponenten der Engine. Eine Szene findet sie
;; über die dünne Datei nach dem Typnamen (scripts/mover.fnl lädt movers.fnl); der Inspektor liest das Schema
;; aus der Quelle (editor_scene_script.declare-unit folgt dem require der dünnen Datei).
(local SHIPPED [{:name "Mover" :source "scripts/movers.fnl"} {:name "Item" :source "scripts/items.fnl"}
                {:name "PlayerFigure" :source "scripts/player_figure.fnl"} {:name "Npc" :source "scripts/npcs.fnl"}
                {:name "Boat" :source "scripts/boats.fnl"}])

(fn shipped? [name]
  "Ob name eine mitgelieferte Spielkomponente ist (ihre Quelle gehört der Engine: kein „Quelltext öffnen“ im Projekt)."
  (accumulate [found false _ item (ipairs SHIPPED) &until found] (= item.name (tostring name))))

(fn shipped-entries [read translate]
  "Einträge der mitgelieferten Spielkomponenten in der Folge von SHIPPED, wie engine-entries ({:name :label :enabled
  :fields :icon :description :keywords}); read liefert den Quelltext zu einem Pfad oder nil (dann fehlt der Eintrag).
  translate (freiwillig, Schlüssel und Vorgabe → Text) übersetzt Name und Beschreibung über schema.<Art>.label und
  .description und nennt Stichwörter für die Suche (schema.<Art>.keywords: „Tür“ findet Mover)."
  (let [result []
        say (or translate (fn [_ fallback] fallback))]
    (each [_ item (ipairs SHIPPED)]
      (let [text (read item.source)
            info (and text (info-of [{:path item.source : text}] item.name))]
        (when info
          (let [label (say (.. "schema." item.name ".label") info.label)]
            (table.insert result {:name item.name :label label :enabled true :fields {} :icon info.icon
                                  :description (say (.. "schema." item.name ".description") info.description)
                                  :detail (when (not= label item.name) item.name)
                                  :keywords (.. item.name " " item.source " "
                                                (or (say (.. "schema." item.name ".keywords") "") ""))})))))
    result))

;;; Die Form component aus dem Quelltext (für den Inspektor: Felder wie @export bei Godot, ohne das Skript auszuführen)

(local NIL {})

(fn skip-blank [text at]
  (var index at)
  (var going true)
  (while going
    (let [(_ stop) (text:find "^[%s,]+" index)]
      (when stop (set index (+ stop 1))))
    (if (= (text:sub index index) ";")
        (let [line-end (text:find "\n" index true)]
          (set index (if line-end (+ line-end 1) (+ (length text) 1))))
        (set going false)))
  index)

(var read-datum nil)

(fn read-sequence [text at closing]
  "Eine Folge von Werten bis zum schließenden Zeichen; die Stelle dahinter."
  (let [items []]
    (var index (skip-blank text at))
    (var count 0)
    (while (and (<= index (length text)) (not= (text:sub index index) closing))
      (let [(value next) (read-datum text index)]
        (set count (+ count 1))
        (tset items count value)
        (set index (skip-blank text next))))
    (set items.n count)
    (values items (+ index 1))))

(set read-datum
     (fn [text at]
       "Ein Wert: Zahl, Text, :word als Text, Wahrheitswert, nil (NIL), [ ] als Liste, { } als Tabelle, ( ) als Liste mit
       :form, sonst ein Name als Tabelle {:symbol name}. Schlechter Text endet im Nichts, nie im Fehler."
       (let [lead (text:sub at at)]
         (if (= lead "\"") (read-string text at)
             (= lead "[") (read-sequence text (+ at 1) "]")
             (= lead "(") (let [(items next) (read-sequence text (+ at 1) ")")]
                            (set items.form true)
                            (values items next))
             (= lead "{") (let [(items next) (read-sequence text (+ at 1) "}")
                                result {}]
                            (for [index 1 items.n 2]
                              (tset result (. items index) (. items (+ index 1))))
                            (values result next))
             (let [(_ stop) (text:find "^[^%s,%[%]%(%){}\";]+" at)
                   stop (or stop at)
                   word (text:sub at stop)
                   next (+ stop 1)]
               (if (= word "true") (values true next)
                   (= word "false") (values false next)
                   (= word "nil") (values NIL next)
                   (tonumber word) (values (tonumber word) next)
                   (= (word:sub 1 1) ":") (values (word:sub 2) next)
                   (values {:symbol word} next)))))))

(fn plain [value]
  "Der Wert ohne Marken: NIL wird nil, Listen ohne n."
  (if (= value NIL) nil
      (= (type value) :table)
      (let [result {}]
        (each [key item (pairs value)]
          (when (not= key :n) (tset result key (plain item))))
        result)
      value))

(var field-spec nil)

(set field-spec
     (fn [form]
       "Die Angabe eines Felds wie vom Makro component: [name :art vorgabe \"Beschreibung\" {optionen}], sonst nil
       und der Grund. Fehlerhafter Quelltext endet nie in einem Fehler: Der Editor meldet ihn."
       (let [name (and (= (type form) :table) (. form 1) (. form 1 :symbol))
             kind (and name (. form 2))]
         ;; Obertyp und Beschreibung im Kopf sind keine Feldangaben: Sie werden still übergangen.
         (if (not name) nil
             (not= (type kind) :string)
             (values nil (.. "Feld " name ": die zweite Angabe ist die Art, etwa :number"))
             (= kind :runtime) {: name :type kind :runtime true :description (plain (. form 3))
                                :save (let [options (plain (. form 4))] (when (= (type options) :table) options.save))}
             (let [spec (or (plain (. form 5)) {})]
               (if (not= (type spec) :table)
                   (values nil (.. "Feld " name ": die Angaben dahinter gehören in eine Tabelle, etwa {:min 0}"))
                   (let [options (. spec :fields)
                         problem (when (not= options nil)
                                   (if (not= (type options) :table)
                                       (.. "Feld " name ": fields ist eine Liste von Feldangaben")
                                       (let [inner []]
                                         (var why nil)
                                         (each [_ item (ipairs options) &until why]
                                           (let [(sub reason) (field-spec item)]
                                             (if reason (set why reason)
                                                 (when sub (table.insert inner sub)))))
                                         (when (not why) (tset spec :fields inner))
                                         why)))]
                     (if problem
                         (values nil problem)
                         (do
                           (set spec.name name)
                           (set spec.type kind)
                           (set spec.default (plain (. form 3)))
                           (set spec.description (plain (. form 4)))
                           spec)))))))))

(fn declared-components [text]
  "Die Formen component eines Skripts als [{:name :parent :description :options :specs}] in Dateifolge; specs wie sie das
  Makro an component_types gibt. Liest, führt nichts aus; die erste Form der Datei ist die ihres Skripts. Liefert dazu
  den ersten Grund, warum eine Feldangabe nicht lesbar ist, oder nil; eine solche Form fehlt dann (der Editor meldet
  den Grund statt eines Fehlers)."
  (let [document (forms.read (or text ""))
        result []]
    (var problem nil)
    (each [_ form (ipairs (forms.find-all document :component nil))]
      (when form.name
        (let [source (forms.form-text text form)
              (items _) (read-sequence source 2 ")")
              head (header-of source)
              specs []]
          (var why nil)
          (var shapes nil)
          (var groups nil)
          (for [index 3 items.n &until why]
            (let [item (. items index)
                  after (. items (+ index 1))]
              ;; :preview [formen] im Kopf (component_preview.fnl): eine Liste ohne Namen vorn, keine Feldangabe.
              (when (and (= item "preview") (= (type after) :table) (not (and (= (type (. after 1)) :table)
                                                                               (. after 1 :symbol))))
                (set shapes (plain after)))
              ;; :groups [[name "Überschrift" feld …] …] im Kopf: Namen als Texte wie im Makro; geprüft beim Anlegen.
              (when (and (= item "groups") (= (type after) :table))
                (set groups (icollect [_ group (ipairs after)]
                              (when (and (= (type group) :table) (= (type (. group 1)) :table) (. group 1 :symbol))
                                (let [label (when (= (type (. group 2)) :string) (. group 2))]
                                  {:name (. group 1 :symbol) : label
                                   :fields (fcollect [at (if label 3 2) (or group.n (length group))]
                                             (let [field (. group at)]
                                               (if (= (type field) :table) field.symbol (tostring field))))})))))
              (let [(spec reason) (field-spec item)]
                (if reason (set why (.. form.name ": " reason))
                    (when spec (table.insert specs spec))))))
          (if why
              (when (not problem) (set problem why))
              (table.insert result {:name form.name :description head.description :specs specs
                                    :options {:icon head.icon :label head.label :preview shapes : groups}})))))
    (values result problem)))

;;; Neue Skriptdatei

(fn component-name-of [name]
  "tor_zone wird TorZone: der Name der Komponente einer neuen Skriptdatei."
  (pick-values 1 (string.gsub (.. "_" name) "_(%w)" string.upper)))

(fn script-name-problem [name module-problem]
  "Warum name kein Verhaltensname ist, sonst nil: großer Anfangsbuchstabe, dann Buchstaben und Ziffern, ein eindeutiger
  Dateiname (Rundreise), keine Engine-Komponente und kein verdecktes Modul (module-problem prüft Lua- und
  Engine-Module)."
  (let [name (or name "")]
    (if (not (name:match "^[A-Z][A-Za-z0-9]*$"))
        "Name: ein großer Buchstabe, dann Buchstaben und Ziffern (etwa PlayerMovement)"
        (let [stem (stem-of name)]
          (if (not= (component-name-of stem) name)
              (.. "Name: " stem ".fnl führt nicht eindeutig zu " name " (etwa light → Light, aber nicht a_1)")
              (cv.component stem) (.. "„" stem "“ heißt wie eine Komponente der Engine")
              (and module-problem (module-problem stem)))))))

(fn script-template [name]
  "Der Text einer neuen Skriptdatei: Komponente mit Beispielfeld und die Funktionen, die die Engine ruft."
  (let [component name]
    (.. ";; Verhalten einer Entity. Die Felder von " component " zeigt der Inspektor;\n"
        ";; sie stehen in der Szene. Jede Entity mit dieser Datei hat ihr eigenes self. component, Thing und die\n"
        ";; Funktionen der Engine brauchen keinen Kopf.\n\n"
        "(component " component " Thing \"Kurze Beschreibung.\"\n"
        "  [tempo :number 1 \"Ein Feld, das der Inspektor zeigt und die Szene speichert.\"]\n"
        "  [zeit :runtime \"Zustand der Laufzeit, steht in keiner Datei.\"])\n\n"
        "{:ready (fn [self scene] (set self.zeit 0))\n"
        " :update (fn [self dt] (set self.zeit (+ self.zeit (* self.tempo dt))))\n"
        " ;; :enter (fn [self who] …)    betreten: Zone an dieser Entity\n"
        " ;; :leave (fn [self who] …)    verlassen\n"
        " ;; :touch (fn [self other] …)  berührt: je Schritt\n"
        " }\n")))

{: required-asset : declared-components : script-name-problem : component-name-of : script-template
 : engine-entries : shipped-entries : shipped? : project-entries : header-of : info-of}
