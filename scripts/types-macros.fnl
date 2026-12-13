;; Makros zu types.fnl: die Schreibweise für abstrakte Typen, Structs und generische Funktionen.
;; Einbinden mit
;;   (import-macros {: abstract : struct : mutable-struct : component : generic : method} :types-macros)

(fn runtime [name]
  "Ausdruck, der eine Funktion oder einen Typ aus dem Laufzeitmodul holt."
  `(. (require :types) ,name))

(fn abstract [name parent]
  "(abstract Name) oder (abstract Name Obertyp): ein Typ nur zum Einordnen, ohne Felder und Instanzen."
  (assert-compile (sym? name) "abstract erwartet den Namen des Typs" name)
  (assert-compile (or (= parent nil) (sym? parent)) "abstract erwartet als Obertyp den Namen eines Typs" parent)
  `(local ,name (,(runtime :abstract) ,(tostring name) ,parent)))

(fn struct-form [form mutable? name ...]
  (let [arguments [...]
        parent (if (sequence? (. arguments 1)) nil (. arguments 1))
        fields (if (sequence? (. arguments 1)) (. arguments 1) (. arguments 2))
        ;; Nach den Feldern höchstens ein Text: die Beschreibung (für Werkzeuge, die den Quelltext lesen; der
        ;; Code braucht sie nicht).
        rest (if (sequence? (. arguments 1)) 2 3)]
    (assert-compile (sym? name) (.. form " erwartet den Namen des Typs") name)
    (assert-compile (or (= parent nil) (sym? parent)) (.. form " erwartet als Obertyp den Namen eines Typs") name)
    (assert-compile (sequence? fields) (.. form " erwartet die Felder in eckigen Klammern") name)
    (assert-compile (and (<= (select :# ...) rest) (or (= (. arguments rest) nil) (= (type (. arguments rest)) :string)))
                    (.. form " erwartet nach den Feldern höchstens einen Text (die Beschreibung)") name)
    (each [_ field (ipairs fields)]
      (assert-compile (sym? field) (.. form ": Feldnamen sind einfache Namen") field))
    `(local ,name (,(runtime :struct) ,(tostring name) ,parent
                   ,(icollect [_ field (ipairs fields)] (tostring field)) ,mutable?))))

(fn struct [name ...]
  "(struct Name [feld ...]) oder (struct Name Obertyp [feld ...]), dahinter freiwillig ein Text als Beschreibung
  (Docstring des Konstruktors): Felder sind nach dem Anlegen fest."
  (struct-form :struct false name ...))

(fn mutable-struct [name ...]
  "Wie struct, aber die Felder lassen sich später setzen."
  (struct-form :mutable-struct true name ...))

;; Komponenten der Spiele (component_types.fnl): Feldarten wie im Schema der Engine (api/components.json), dazu
;; :runtime für Laufzeitstand ohne Schema. Optionen eines Felds, die das Makro durchreicht.
(local component-kinds {:number true :integer true :angle true :boolean true :enum true :text true :vector3 true
                        :color true :asset true :entity true :list true :runtime true})
(local component-options {:unit true :min true :max true :choices true :aliases true :numbers true :required true
                          :uniform true :asset true :node true :fields true :max-items true :label true
                          :save true :only true :items true})

(fn literal? [form]
  "Ob form ein fester Wert ist (Zahl, Text, Wahrheitswert, nil, Liste oder Tabelle solcher Werte): Das Schema ist
  Daten, ein Werkzeug kann es aus dem Quelltext lesen."
  (if (or (= (type form) :number) (= (type form) :string) (= (type form) :boolean)) true
      (sym? form) (= (tostring form) "nil")
      (or (list? form) (multi-sym? form)) false
      (= (type form) :table)
      (accumulate [ok true key value (pairs form)] (and ok (literal? key) (literal? value)))
      false))

(var component-field nil)

(fn field-options [spec form]
  (let [result {}]
    (each [key value (pairs form)]
      (assert-compile (. component-options key) (.. "component: unbekannte Option " (tostring key)) spec)
      (if (= key :fields)
          (do
            (assert-compile (sequence? value) "component: fields erwartet Felder in eckigen Klammern" spec)
            (tset result :fields (icollect [_ inner (ipairs value)] (component-field inner))))
          (do
            (assert-compile (literal? value) (.. "component: Option " key " ist kein fester Wert") spec)
            (tset result key value))))
    result))

(set component-field
     (fn [spec]
       "[name :art vorgabe \"Beschreibung\" {optionen}] oder [name :runtime [\"Beschreibung\"] [{:save false}]] als Tabelle für
       component_types.component."
       (assert-compile (and (sequence? spec) (sym? (. spec 1)) (= (type (. spec 2)) :string))
                       "component: Felder haben die Form [name :art vorgabe \"Beschreibung\" {optionen}]" spec)
       (let [name (tostring (. spec 1))
             kind (. spec 2)]
         (assert-compile (. component-kinds kind) (.. "component: unbekannte Feldart " kind " bei " name) spec)
         (if (= kind :runtime)
             (do
               (assert-compile (and (<= (length spec) 4) (or (= (. spec 3) nil) (= (type (. spec 3)) :string))
                                    (or (= (. spec 4) nil)
                                        (and (= (type (. spec 4)) :table) (not (sequence? (. spec 4)))
                                             (not (list? (. spec 4))) (not (sym? (. spec 4))))))
                               (.. "component: " name ": Laufzeitfelder haben die Form [name :runtime \"Beschreibung\""
                                   " {:save false}]")
                               spec)
               (let [options (or (. spec 4) {})]
                 (each [key value (pairs options)]
                   (assert-compile (and (= key :save) (= value false))
                                   (.. "component: " name ": ein Laufzeitfeld kennt nur {:save false}") spec))
                 {: name :runtime true :description (. spec 3) :save (. options :save)}))
             (let [default (. spec 3)
                   description (. spec 4)
                   options (. spec 5)]
               (assert-compile (and (>= (length spec) 4) (<= (length spec) 5))
                               (.. "component: " name ": erwartet [name :art vorgabe \"Beschreibung\" {optionen}]") spec)
               (assert-compile (literal? default) (.. "component: " name ": die Vorgabe ist kein fester Wert") spec)
               (assert-compile (= (type description) :string) (.. "component: " name ": Beschreibung fehlt") spec)
               (assert-compile (or (= options nil) (and (= (type options) :table) (not (sequence? options))
                                                        (not (list? options)) (not (sym? options))))
                               (.. "component: " name ": Optionen stehen in geschweiften Klammern") spec)
               (let [result (if options (field-options spec options) {})]
                 (set result.name name)
                 (set result.type kind)
                 (when (not (and (sym? default) (= (tostring default) "nil"))) (set result.default default))
                 (set result.description description)
                 result))))))

(fn component-groups [form name]
  "Die Angabe :groups [[name \"Überschrift\" feld …] …] als Daten für component_types: [{:name :label :fields}], Namen
  als Texte. Die Überschrift ist freiwillig; ob die Felder stimmen, prüft component_types (wie bei :only)."
  (let [message "component: :groups erwartet [[name \"Überschrift\" feld …] …] (Überschrift freiwillig)"]
    (assert-compile (sequence? form) message name)
    (icollect [_ group (ipairs form)]
      (do
        (assert-compile (and (sequence? group) (sym? (. group 1))) message name)
        (let [label (when (= (type (. group 2)) :string) (. group 2))
              first (if label 3 2)]
          {:name (tostring (. group 1)) : label
           :fields (fcollect [at first (length group)]
                     (do (assert-compile (sym? (. group at)) message name)
                         (tostring (. group at))))})))))

(fn component [name ...]
  "(component Name [Obertyp] [\"Beschreibung\"] [:icon \"symbol\"] [:label \"Anzeigename\"] [:preview [formen]]
  [:groups [[gruppe \"Überschrift\" feld …] …]] [feld :art vorgabe \"Beschreibung\" {optionen}] …): ein veränderliches
  Struct mit dem Feld entity vorn, den Feldern in ihrer Folge und einem Schema der Felder, das Szenendateien prüft und
  Vorgaben gibt (component_types.fnl). :icon nennt das Symbol, das Entities mit dieser Komponente im Szenenbaum des
  Editors tragen, :label den Anzeigenamen im Inspektor, :preview die Formen, die die Szenenansicht des Editors für
  die gewählte Entity aus den Feldern zeichnet (component_preview.fnl; feste Werte), :groups die einklappbaren Gruppen
  des Inspektors in der Folge der Anzeige (Felder darin in ihrer Folge; ungenannte stehen oben ohne Überschrift)."
  (assert-compile (sym? name) "component erwartet den Namen des Typs" name)
  (let [arguments [...]
        parent (when (sym? (. arguments 1)) (. arguments 1))
        rest (if parent 2 1)
        word? (fn [value] (or (= value :icon) (= value :label) (= value :preview) (= value :groups)))
        description (when (and (= (type (. arguments rest)) :string) (not (word? (. arguments rest))))
                      (. arguments rest))
        first (if description (+ rest 1) rest)
        options {}
        specs []]
    (var index first)
    (while (and (word? (. arguments index)) (not= (. arguments index) nil))
      (case (. arguments index)
        :preview (assert-compile (and (sequence? (. arguments (+ index 1))) (literal? (. arguments (+ index 1))))
                                 "component: :preview erwartet eine Liste fester Formen in eckigen Klammern" name)
        :groups nil
        _ (assert-compile (= (type (. arguments (+ index 1))) :string)
                          (.. "component: " (. arguments index) " erwartet einen Text") name))
      (assert-compile (= nil (. options (. arguments index)))
                      (.. "component: " (. arguments index) " steht doppelt im Kopf") name)
      (tset options (. arguments index) (if (= (. arguments index) :groups)
                                            (component-groups (. arguments (+ index 1)) name)
                                            (. arguments (+ index 1))))
      (set index (+ index 2)))
    (for [at index (length arguments)]
      ;; Wer Godot kennt, schreibt eine Gruppe als Zeile zwischen die Felder (@export_group): hier steht sie im Kopf.
      (assert-compile (not= (type (. arguments at)) :string)
                      (.. "component: unbekanntes Kopfwort oder Text zwischen den Feldern (" (tostring (. arguments at))
                          "); Kopfwörter stehen vor den Feldern, Gruppen des Inspektors im Kopf: "
                          ":groups [[name \"Überschrift\" feld …]]") name)
      (table.insert specs (component-field (. arguments at))))
    `(local ,name ((. (require :component_types) :component) ,(tostring name) ,parent ,specs ,description ,options))))

(fn generic [name parameters]
  "(generic name [a b]): eine Funktion, deren Methoden nach den Typen ihrer Argumente gewählt werden.
  (generic name [a & rest]) wählt nur nach den Argumenten vor dem &, die übrigen werden durchgereicht."
  (assert-compile (sym? name) "generic erwartet den Namen der Funktion" name)
  (assert-compile (sequence? parameters) "generic erwartet die Argumente in eckigen Klammern" name)
  (var chosen (length parameters))
  (var tail? false)
  (each [index parameter (ipairs parameters)]
    (when (= (tostring parameter) "&")
      (set chosen (- index 1))
      (set tail? true)))
  `(local ,name (,(runtime :generic) ,(tostring name) ,chosen ,tail?)))

(fn method [name parameters ...]
  "(method name [(a Typ) b] ...): eine Methode; Argumente ohne Typ passen auf alles."
  (assert-compile (sym? name) "method erwartet den Namen der generischen Funktion" name)
  (assert-compile (sequence? parameters) "method erwartet die Argumente in eckigen Klammern" name)
  (let [names []
        types []]
    (each [_ parameter (ipairs parameters)]
      (if (list? parameter)
          (do
            (assert-compile (and (= (length parameter) 2) (sym? (. parameter 1)) (sym? (. parameter 2)))
                            "method: typisierte Argumente haben die Form (name Typ)" parameter)
            (table.insert names (. parameter 1))
            (table.insert types (. parameter 2)))
          (do
            (assert-compile (sym? parameter) "method: Argumente sind Namen oder (name Typ)" parameter)
            (table.insert names parameter)
            (table.insert types (runtime :Any)))))
    `(,(runtime :method) ,name ,types (fn ,names ,...))))

{: abstract : struct : mutable-struct : component : generic : method}
