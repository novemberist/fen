;; Schlanke Typen für Spiellogik nach dem Vorbild von Julia: abstrakte Typen zum Einordnen, Structs mit festen
;; Feldern und generische Funktionen, die ihre Methode nach den Typen aller Argumente wählen.
;;
;; Benutzt wird das Modul über die Makros aus types-macros.fnl:
;;
;;   (import-macros {: abstract : struct : mutable-struct : generic : method} :types-macros)
;;   (abstract Body)
;;   (struct Coin Body [entity value])            ; Felder nach dem Anlegen fest
;;   (mutable-struct Player Body [entity lives])  ; Felder änderbar
;;   (generic touches [a b])
;;   (method touches [(p Player) (c Coin)] ...)
;;   (method touches [(a Body) b] ...)            ; ohne Typ gilt Any
;;
;; Regeln:
;; - Structs haben genau ihre Felder; Lesen oder Schreiben eines anderen Namens ist ein Fehler.
;; - Abstrakte Typen haben keine Felder und keine Instanzen. Structs können nicht beerbt werden.
;; - Unter mehreren passenden Methoden gewinnt die speziellste; gibt es keine eindeutige, ist das ein Fehler.
;; - Typen und generische Funktionen sind über ihren Namen bekannt und überleben das Neuladen mit F5:
;;   Objekte von vorher behalten ihren Typ, Methoden werden beim Neuladen ersetzt. Namen müssen deshalb über
;;   alle Skripte hinweg eindeutig sein.
;; - Ein Aufruf erzeugt keinen Müll und darf jeden Frame laufen. Dispatch gibt es über bis zu vier Argumente.
;; - (generic name [a & rest]) wählt nur nach den Argumenten vor dem &; alle weiteren werden unbesehen an die
;;   Methode durchgereicht, so viele, wie der Aufruf nennt. Das gibt es für ein oder zwei gewählte Argumente.
;;   Methoden nennen die weiteren Argumente ohne Typ: (method name [(a Typ) x y] ...).

;; Überlebt das Neuladen der Skripte.
(local registry (or (rawget _G :__engine-types)
                    (let [fresh {:types {} :generics {} :by-dispatcher {}}]
                      (rawset _G :__engine-types fresh)
                      fresh)))

(local max-arity 4)

(fn subtype? [child ancestor]
  "Ob child derselbe Typ wie ancestor ist oder darunter eingeordnet."
  (var current child)
  (var found false)
  (while (and current (not found))
    (if (= current ancestor)
        (set found true)
        (set current current.parent)))
  found)

(fn final-message [name parent]
  "Die Meldung, wenn name unter einen konkreten Typ soll, mit dem Rat zur Zusammensetzung: Konkrete Typen sind
  endgültig. Hat der konkrete einen abstrakten Obertyp außer Any (Mover unter Movable), nennt der Rat ihn."
  (let [above (and parent.parent (not= parent.parent.name :Any) parent.parent.abstract? parent.parent.name)]
    (.. name ": " parent.name " ist kein abstrakter Typ und kann nicht beerbt werden; konkrete Typen sind endgültig:"
        " ein Verhalten daneben an dieselbe Entity hängen (component-of " parent.name ")"
        (if above (.. " oder einen eigenen Typ unter " above " anlegen") " oder einen abstrakten Obertyp anlegen"))))

(fn define-type [name parent]
  "Legt den Typ an oder holt ihn, falls es ihn seit einem früheren Laden schon gibt."
  (let [existing (. registry.types name)
        the-type (or existing {: name})]
    (when (and parent (not parent.abstract?))
      (error (final-message name parent) 3))
    (set the-type.parent parent)
    (tset registry.types name the-type)
    ;; Eine geänderte Einordnung kann die Wahl der Methoden ändern.
    (each [_ generic (pairs registry.generics)]
      (set generic.cache {}))
    the-type))

(local Any (let [root (define-type :Any nil)]
             (set root.abstract? true)
             root))

;; Typen für Werte, die keine Structs sind; Schlüssel ist das Ergebnis von (type x).
(local builtin {})
(each [lua-name type-name (pairs {:number :Number :string :String :boolean :Boolean :nil :Nil
                                  :table :Table :function :Function :cdata :Cdata
                                  :userdata :Userdata :thread :Thread})]
  (let [the-type (define-type type-name Any)]
    (set the-type.abstract? false)
    (set the-type.builtin? true)
    (tset builtin lua-name the-type)))

(fn type-of [value]
  "Der Typ eines Werts: bei Structs ihr Typ, sonst Number, String, Table und so weiter."
  (let [meta (getmetatable value)]
    ;; Zeichenketten und FFI-Werte haben Metatabellen, die keine Tabelle mit Typangabe sind.
    (or (and (= (type meta) :table) (rawget meta :struct-type))
        (. builtin (type value)))))

(fn find-type [name]
  "Der Typ mit diesem Namen oder nil; so findet eine Szenendatei die Structs eines Skripts."
  (. registry.types name))

(fn isa? [value the-type]
  "Ob der Wert zu diesem Typ oder einem darunter eingeordneten gehört."
  (subtype? (type-of value) the-type))

(fn abstract [name parent]
  (let [the-type (define-type name (or parent Any))]
    (set the-type.abstract? true)
    (when (not the-type.callable?)
      (set the-type.callable? true)
      (setmetatable the-type
                    {:__call (fn [self] (error (.. self.name " ist abstrakt und hat keine Instanzen") 2))
                     :__tostring (fn [self] self.name)}))
    the-type))

(fn struct [name parent fields mutable? on-unset]
  (let [the-type (define-type name (or parent Any))
        ;; Dieselben Tabellen wie vor einem Neuladen weiterverwenden: Die Metatabelle der schon bestehenden
        ;; Objekte verweist darauf.
        slots (or the-type.slots {})
        instance-meta (or the-type.instance-meta {})
        field-count (length fields)]
    (each [key (pairs slots)] (tset slots key nil))
    (each [index field (ipairs fields)]
      (when (. slots field)
        (error (.. name ": Feld " field " kommt doppelt vor") 3))
      (tset slots field index))
    (set the-type.abstract? false)
    (set the-type.fields fields)
    (set the-type.slots slots)
    (set the-type.mutable? mutable?)
    (set the-type.instance-meta instance-meta)
    ;; Das Schema einer Spielkomponente setzt component_types.component danach wieder; ein Struct ohne das Makro hat
    ;; keins (auch wenn derselbe Name vor F5 eins hatte).
    (set the-type.schema nil)

    ;; Die Werte liegen unter den Nummern 1..n im Objekt. Zugriffe über den Feldnamen laufen deshalb immer über
    ;; diese beiden Funktionen, die unbekannte Namen und Schreiben in unveränderliche Structs abfangen.
    ;;
    ;; Das ... in beiden Argumentlisten ist Absicht und darf nicht weg, obwohl nie etwas darin ankommt. LuaJIT
    ;; beginnt eine Spur am Kopf jeder oft gerufenen Funktion mit fester Argumentliste. Bei einer Metamethode
    ;; scheitert die Spur immer an der Rückkehr („NYI: return to lower frame“); nach elf Versuchen (rund 100.000
    ;; Aufrufen aus dem Interpreter) sperrt LuaJIT die Funktion, und von da an bricht jede Spur ab, die ein
    ;; Struct-Feld beim Namen liest oder setzt: Alles um Structs läuft dann im Interpreter. Am Kopf einer Funktion
    ;; mit variabler Argumentliste beginnt LuaJIT keine Spur (sie wird nie gesperrt), übersetzt sie aber weiter als
    ;; Teil der Spuren ihrer Aufrufer.
    (set instance-meta.struct-type the-type)
    (set instance-meta.__index
         (fn [self key ...]
           (let [slot (. slots key)]
             (when (= slot nil)
               (error (.. name " hat kein Feld " (tostring key)) 2))
             (rawget self slot))))
    (set instance-meta.__newindex
         (fn [self key value ...]
           (let [slot (. slots key)]
             (when (= slot nil)
               (error (.. name " hat kein Feld " (tostring key)) 2))
             (when (not the-type.mutable?)
               (error (.. name " ist unveränderlich; Feld " (tostring key) " lässt sich nicht setzen (mutable-struct?)") 2))
             (when (and on-unset (= value nil) (not= (rawget self slot) nil))
               (on-unset self key))
             (rawset self slot value))))
    (set instance-meta.__tostring
         (fn [self]
           (let [parts []]
             (each [index field (ipairs the-type.fields)]
               (table.insert parts (.. field "=" (tostring (rawget self index)))))
             (.. name "{" (table.concat parts ", ") "}"))))

    (when (not the-type.callable?)
      (set the-type.callable? true)
      (setmetatable the-type
                    {:__call (fn [self ...]
                               (when (not= (select :# ...) (length self.fields))
                                 (error (.. self.name " erwartet " (length self.fields) " Werte ("
                                            (table.concat self.fields ", ") "), bekommen: " (select :# ...)) 2))
                               (setmetatable [...] self.instance-meta))
                     :__tostring (fn [self] self.name)}))
    (set the-type.field-count field-count)
    the-type))

(fn signature-text [name types]
  (let [names []]
    (each [_ the-type (ipairs types)] (table.insert names the-type.name))
    (.. name "(" (table.concat names ", ") ")")))

(fn more-specific? [a b]
  "Ob Signatur a an jeder Stelle mindestens so speziell ist wie b und an einer Stelle spezieller."
  (var all true)
  (var strictly false)
  (each [index type-a (ipairs a)]
    (let [type-b (. b index)]
      (if (not (subtype? type-a type-b)) (set all false)
          (not= type-a type-b) (set strictly true))))
  (and all strictly))

(fn resolve [generic argument-types]
  "Sucht die speziellste passende Methode; Fehler, wenn es keine oder keine eindeutige gibt."
  (let [applicable []]
    (each [_ candidate (ipairs generic.methods)]
      (var fits true)
      (each [index parameter-type (ipairs candidate.signature)]
        (when (not (subtype? (. argument-types index) parameter-type))
          (set fits false)))
      (when fits (table.insert applicable candidate)))
    (when (= (length applicable) 0)
      (error (.. "keine Methode für " (signature-text generic.name argument-types)) 3))
    (var best nil)
    (each [_ candidate (ipairs applicable)]
      (var beaten false)
      (each [_ other (ipairs applicable)]
        (when (more-specific? other.signature candidate.signature)
          (set beaten true)))
      (when (not beaten)
        (when best
          (error (.. "mehrdeutig: " (signature-text generic.name argument-types) " passt gleich gut auf "
                     (signature-text generic.name best.signature) " und "
                     (signature-text generic.name candidate.signature)) 3))
        (set best candidate)))
    best.implementation))

;; Pro Zahl der Argumente eine eigene Aufruf-Funktion: ohne variable Argumentlisten, damit kein Müll entsteht.
;; Der Cache führt vom Typ des ersten Arguments über den des zweiten und so weiter zur Methode.
(local make-dispatcher
       {1 (fn [generic]
            (fn [a]
              (let [ta (type-of a)
                    found (. generic.cache ta)]
                (if found
                    (found a)
                    (let [implementation (resolve generic [ta])]
                      (tset generic.cache ta implementation)
                      (implementation a))))))
        2 (fn [generic]
            (fn [a b]
              (let [ta (type-of a)
                    tb (type-of b)
                    level (. generic.cache ta)
                    found (and level (. level tb))]
                (if found
                    (found a b)
                    (let [implementation (resolve generic [ta tb])]
                      (when (not level) (tset generic.cache ta {}))
                      (tset (. generic.cache ta) tb implementation)
                      (implementation a b))))))
        3 (fn [generic]
            (fn [a b c]
              (let [ta (type-of a)
                    tb (type-of b)
                    tc (type-of c)
                    level-a (. generic.cache ta)
                    level-b (and level-a (. level-a tb))
                    found (and level-b (. level-b tc))]
                (if found
                    (found a b c)
                    (let [implementation (resolve generic [ta tb tc])]
                      (when (not level-a) (tset generic.cache ta {}))
                      (when (not (. generic.cache ta tb)) (tset (. generic.cache ta) tb {}))
                      (tset (. generic.cache ta tb) tc implementation)
                      (implementation a b c))))))
        4 (fn [generic]
            (fn [a b c d]
              (let [ta (type-of a)
                    tb (type-of b)
                    tc (type-of c)
                    td (type-of d)
                    level-a (. generic.cache ta)
                    level-b (and level-a (. level-a tb))
                    level-c (and level-b (. level-b tc))
                    found (and level-c (. level-c td))]
                (if found
                    (found a b c d)
                    (let [implementation (resolve generic [ta tb tc td])]
                      (when (not level-a) (tset generic.cache ta {}))
                      (when (not (. generic.cache ta tb)) (tset (. generic.cache ta) tb {}))
                      (when (not (. generic.cache ta tb tc)) (tset (. generic.cache ta tb) tc {}))
                      (tset (. generic.cache ta tb tc) td implementation)
                      (implementation a b c d))))))})


;; Dasselbe mit durchgereichten Argumenten hinter den gewählten. Fünf feste Plätze statt einer variablen Liste;
;; nicht übergebene sind nil.
(local make-tail-dispatcher
       {1 (fn [generic]
            (fn [a ...]
              (let [ta (type-of a)
                    found (. generic.cache ta)]
                (if found
                    (found a ...)
                    (let [implementation (resolve generic [ta])]
                      (tset generic.cache ta implementation)
                      (implementation a ...))))))
        2 (fn [generic]
            (fn [a b ...]
              (let [ta (type-of a)
                    tb (type-of b)
                    level (. generic.cache ta)
                    found (and level (. level tb))]
                (if found
                    (found a b ...)
                    (let [implementation (resolve generic [ta tb])]
                      (when (not level) (tset generic.cache ta {}))
                      (tset (. generic.cache ta) tb implementation)
                      (implementation a b ...))))))})

(fn generic [name arity tail?]
  "Legt die generische Funktion an oder leert sie, falls es sie seit einem früheren Laden schon gibt."
  (when (or (< arity 1) (> arity max-arity))
    (error (.. name ": generische Funktionen haben 1 bis " max-arity " Argumente") 3))
  (when (and tail? (> arity 2))
    (error (.. name ": durchgereichte Argumente (&) gibt es nur hinter ein oder zwei gewählten") 3))
  (let [existing (. registry.generics name)
        record (or existing {: name})
        tail? (= tail? true)
        ;; Die Datei, die hier anlegt: zwei Ebenen über dieser Funktion (das Makro generic ruft sie direkt).
        source (. (debug.getinfo 2 :S) :source)]
    ;; Eine generische Funktion gehört einem Modul. Legt ein zweites sie an, leert es die Methoden des ersten, und
    ;; dessen Aufrufe schlagen später fehl, weit weg von der Ursache (so vertrug sich follow für die Kamera nicht
    ;; mit follow für NPCs). Beim Neuladen kommt dieselbe Datei wieder; das ist in Ordnung.
    (when (and existing existing.source (not= existing.source source))
      (error (.. "generic " name ": schon angelegt in " existing.source "; in " source
                 " nur Methoden ergänzen (method) oder einen anderen Namen wählen") 2))
    (set record.source source)
    (when (and existing (or (not= existing.arity arity) (not= existing.tail? tail?)))
      ;; Andere Zahl von Argumenten: Die alte Aufruf-Funktion passt nicht mehr.
      (tset registry.by-dispatcher existing.dispatcher nil)
      (set record.dispatcher nil))
    (set record.arity arity)
    (set record.tail? tail?)
    ;; Die Methoden kommen beim (Neu-)Laden über die method-Formen wieder herein.
    (set record.methods [])
    (set record.cache {})
    (when (not record.dispatcher)
      (set record.dispatcher ((. (if tail? make-tail-dispatcher make-dispatcher) arity) record))
      (tset registry.by-dispatcher record.dispatcher record))
    (tset registry.generics name record)
    record.dispatcher))

(fn method-place [implementation]
  "Datei und Zeile einer Methoden-Implementation (im Entwicklungsmodus die Zeile der Fennel-Quelle)."
  (let [info (debug.getinfo implementation "S")]
    (values (and info info.source) (and info info.linedefined))))

(fn method [dispatcher signature implementation]
  "Fügt der generischen Funktion eine Methode für diese Typen hinzu oder ersetzt die mit gleichen Typen."
  (let [record (. registry.by-dispatcher dispatcher)]
    (when (not record)
      (error "method: das erste Argument ist keine generische Funktion (mit generic angelegt?)" 3))
    (when record.tail?
      ;; Nur die gewählten Argumente zählen; die durchgereichten dürfen keinen Typ nennen.
      (when (< (length signature) record.arity)
        (error (.. record.name " wählt nach " record.arity " Argumenten, die Methode nennt " (length signature)) 3))
      (when (> (length signature) (+ record.arity 5))
        (error (.. record.name ": höchstens fünf durchgereichte Argumente") 3))
      (for [index (+ record.arity 1) (length signature)]
        (when (not= (. signature index) Any)
          (error (.. record.name ": Argument " index " wird durchgereicht und kann keinen Typ haben") 3)))
      (while (> (length signature) record.arity)
        (table.remove signature)))
    (when (not= (length signature) record.arity)
      (error (.. record.name " hat " record.arity " Argumente, die Methode nennt " (length signature)) 3))
    (each [index parameter-type (ipairs signature)]
      (when (or (not= (type parameter-type) :table) (not parameter-type.name))
        (error (.. record.name ": Argument " index " der Methode hat keinen gültigen Typ") 3)))
    (var replaced false)
    (let [(source line) (method-place implementation)]
      (each [_ existing (ipairs record.methods)]
        (var same true)
        (each [index parameter-type (ipairs signature)]
          (when (not= (. existing.signature index) parameter-type)
            (set same false)))
        (when same
          (set existing.implementation implementation)
          (set existing.source source)
          (set existing.line line)
          (set replaced true)))
      (when (not replaced)
        (table.insert record.methods {: signature : implementation : source : line})))
    (set record.cache {})
    dispatcher))

(fn signature-names [signature]
  (let [names []]
    (each [_ parameter-type (ipairs signature)]
      (table.insert names (and parameter-type parameter-type.name)))
    names))

(fn method-before? [a b]
  (if (not= a.generic b.generic) (< a.generic b.generic)
      (not= a.source b.source) (< (or a.source "") (or b.source ""))
      (< (or a.line 0) (or b.line 0))))

(fn methods []
  "Alle Methoden aller generischen Funktionen in fester Folge: {:generic :types (Namen) :source :line}. Gedacht für
  Werkzeuge beim Laden (Fokusansicht einer Komponente), nicht für den Schritt."
  (let [result []]
    (each [name record (pairs registry.generics)]
      (each [_ entry (ipairs record.methods)]
        (table.insert result {:generic name :types (signature-names entry.signature)
                              :source entry.source :line entry.line})))
    (table.sort result method-before?)
    result))

{: Any
 :Number builtin.number
 :String builtin.string
 :Boolean builtin.boolean
 :Nil builtin.nil
 :Table builtin.table
 :Function builtin.function
 :Cdata builtin.cdata
 : abstract
 : struct
 : generic
 : method
 : methods
 : final-message
 : type-of
 : isa?
 : find-type
 : subtype?}
