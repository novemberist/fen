;; Werte der Engine-Komponenten nach ihrem Schema: prüfen, aus Text lesen, um Vorgaben ergänzen.
;;
;;   (local {: component : check-component : complete : field-of : from-text : property-fields}
;;          (require :component_values))
;;   (component :body)                                   ; das Schema der Komponente (Felder in fester Folge)
;;   (check-component :body {:kind "dynamic" :mass -2})  ; -> {:kind "dynamic"} und ["body.mass: -2 liegt unter 0"]
;;   (complete :body {:kind "dynamic"})                  ; -> alle Felder, fehlende mit ihrer Vorgabe
;;   (from-text (field-of :body :mass) "12")             ; -> 12
;;   (property-fields "mass")                            ; -> [{:component "body" :field "mass"}]
;;
;; Das Schema steht in components_schema.fnl. Diese Schicht liest es nur: Sie stellt nichts auf und ändert keine
;; bestehende Schicht (scenes.fnl liest Eigenschaften selbst). Szenendateien als Text und das Aufstellen daraus bauen
;; darauf auf. Setzt nichts voraus und läuft unter LuaJIT allein.
(local schema (require :components_schema))
(local {: sorted-keys} (require :keys))

;; Felder je Komponente nach Namen und Eigenschaften der Knoten zu Komponente und Feld; einmal beim Laden.
(local by-field {})
(local by-property {})

(fn note-property [property entry]
  (when (not (. by-property property)) (tset by-property property []))
  (table.insert (. by-property property) entry))

(each [_ name (ipairs schema.order)]
  (let [component (. schema.components name)
        fields {}]
    (tset by-field name fields)
    (each [_ field (ipairs component.fields)]
      (tset fields field.name field)
      (let [source (or field.from {})]
        (when source.property (note-property source.property {:component name :field field.name}))
        (each [_ property (ipairs (or source.properties []))]
          (note-property property {:component name :field field.name}))))
    (when (and component.marker (not (. by-property component.marker)))
      (note-property component.marker {:component name :marker true}))))

(local reserved {})
(each [_ property (ipairs schema.reserved)]
  (tset reserved property true))

(fn component [name]
  "Das Schema der Komponente name (name, marker, fields in fester Folge) oder nil."
  (. schema.components name))

(fn component-names []
  "Die Namen aller Engine-Komponenten in der Folge des Schemas (dieselbe Liste bei jedem Aufruf; nicht ändern)."
  schema.order)

(fn field-of [component-name field-name]
  "Das Schema eines Felds (name, type, unit, default, min, max, choices, …) oder nil."
  (let [fields (. by-field component-name)]
    (when fields (. fields field-name))))

(fn property-fields [property]
  "Wohin eine Eigenschaft eines glb-Knotens heute gehört: Liste von {:component :field} (oder {:component :marker
  true} für ein Kennzeichen ohne eigenes Feld); nil, wenn das Schema sie nicht kennt. Eine Eigenschaft kann zu
  mehreren Komponenten gehören (far: scatter und scatter-kind)."
  (. by-property property))

(fn free? [name]
  "Ob die Komponente freie Felder hat (beliebige Namen, Werte als Text: extras)."
  (let [the-component (. schema.components name)] (= (and the-component the-component.free) true)))

(fn reserved? [property]
  "Ob die Eigenschaft keiner Engine-Komponente gehört, sondern der Bindung an die Spielkomponente (type)."
  (= (. reserved property) true))

(fn copy [value]
  (if (= (type value) :table)
      (let [result {}]
        (each [key item (pairs value)]
          (tset result key (copy item)))
        result)
      value))

(fn finite? [x]
  (and (= (type x) :number) (= x x) (not= x math.huge) (not= x (- math.huge))))

(fn outside [field x]
  "Warum x außerhalb der Grenzen des Felds liegt, oder nil."
  (if (and field.min (< x field.min)) (.. (tostring x) " liegt unter " (tostring field.min))
      (and field.max (> x field.max)) (.. (tostring x) " liegt über " (tostring field.max))
      nil))

(fn shown [value]
  (if (= (type value) :string) (.. "'" value "'") (tostring value)))

(fn tag-problem [text]
  "Warum text kein Tag ist (a-z, 0-9, - und _, höchstens 48 Zeichen), oder nil."
  (if (not= (type text) :string) (.. (shown text) " ist kein Text")
      (= text "") "ein leerer Text ist kein Tag"
      (not (and (<= (length text) 48) (not= nil (text:find "^[a-z0-9_-]+$"))))
      (.. (shown text) " ist kein Tag (a-z, 0-9, - und _, höchstens 48 Zeichen)")
      nil))

(fn layer-problem [text]
  "Warum text keine Lichtebene ist (1 bis 8), oder nil."
  (if (not (and (= (type text) :string) (not= nil (text:find "^[1-8]$"))))
      (.. (shown text) " ist keine Lichtebene (1 bis 8)")
      nil))

(fn triple-problem [field value]
  "Warum value keine drei passenden Zahlen für das Feld sind, oder nil."
  (if (not (and (= (type value) :table) (= (length value) 3) (finite? (. value 1)) (finite? (. value 2))
                (finite? (. value 3))))
      "erwartet drei Zahlen"
      (and (= field.type :color) (or (< (. value 1) 0) (< (. value 2) 0) (< (. value 3) 0)))
      "Farbanteile sind mindestens 0"
      (or (outside field (. value 1)) (outside field (. value 2)) (outside field (. value 3)))))

(fn check-triple [field value]
  (if (and field.uniform (finite? value)) (check-triple field [value value value])
      (let [problem (triple-problem field value)]
        (if problem (values nil problem) [(. value 1) (. value 2) (. value 3)]))))

(fn fresh-triple [field value]
  "Wie check-triple für eine Liste, die eben erst entstand: Sie selbst ist das Ergebnis (keine zweite Kopie)."
  (let [problem (triple-problem field value)]
    (if problem (values nil problem) value)))

(fn check-asset [field value]
  (let [hash (and (= (type value) :string) (value:find "#" 1 true))]
    (if (not= (type value) :string) (values nil (.. (shown value) " ist kein Pfad"))
        (and field.required (= value "")) (values nil "leerer Pfad")
        (and hash (not field.node)) (values nil (.. (shown value) " nennt einen Knoten, das Feld erlaubt keinen"))
        (and hash (or (= hash 1) (= hash (length value))))
        (values nil (.. (shown value) ": Pfad und Knoten dürfen nicht leer sein"))
        value)))

(var check-records nil)

(fn check-value [field value]
  "Prüft value gegen das Feld: liefert den Wert (Wörter einer älteren Schreibweise als ihr Wort aus choices,
  Vektoren als neue Liste) oder nil und den Grund."
  (let [kind field.type]
    (if (= value nil) (values nil "fehlt")
        (or (= kind :number) (= kind :angle))
        (if (not (finite? value)) (values nil (.. (shown value) " ist keine Zahl"))
            (let [problem (outside field value)] (if problem (values nil problem) value)))
        (= kind :integer)
        (if (not (and (finite? value) (= value (math.floor value)))) (values nil (.. (shown value) " ist keine ganze Zahl"))
            (let [problem (outside field value)] (if problem (values nil problem) value)))
        (= kind :boolean)
        ;; aliases: ältere Schreibweisen eines Felds, etwa 1 und 0 aus Blender (Mover: locked = 1).
        (let [alias (and field.aliases (. field.aliases (tostring value)))]
          (if (= (type value) :boolean) value
              (= (type alias) :boolean) alias
              (values nil (.. (shown value) " ist kein Wahrheitswert"))))
        (= kind :enum)
        (let [word (or (and field.aliases (. field.aliases value)) value)]
          (var found false)
          (each [_ choice (ipairs field.choices)]
            (when (= choice word) (set found true)))
          (if found word
              (and field.numbers (finite? value)) (let [problem (outside field value)]
                                                     (if problem (values nil problem) value))
              (values nil (.. (shown value) " ist keins von " (table.concat field.choices ", ")))))
        (or (= kind :text) (= kind :entity))
        (if (= (type value) :string) value (values nil (.. (shown value) " ist kein Text")))
        (= kind :asset) (check-asset field value)
        (or (= kind :vector3) (= kind :color)) (check-triple field value)
        (= kind :list) (check-records field value)
        (values nil (.. "unbekannte Feldart " (tostring kind))))))

(fn reference-field? [field]
  "Ob ein Feld auf Entities der Szene verweist: Art entity oder eine Liste mit items entity (Werte Kennungen wie bei
  entity, mehrere in Folge, etwa waypoints des Npc)."
  (and field (or (= field.type :entity) (and (= field.type :list) (= field.items :entity))) true))

(fn asset-parts [value]
  "Zerlegt einen Asset-Verweis in Pfad und Knoten der glb (nil ohne Knoten): \"a.glb#Tor\" -> \"a.glb\" \"Tor\"."
  (let [(path node) (value:match "^([^#]*)#(.*)$")]
    (if path (values path node) (values value nil))))

(fn triple-text [text]
  "Drei Zahlen aus \"1,0,-2\" (genau zwei Kommas, keins der drei Stücke leer), sonst nil. Mit Suchen ohne Muster:
  string.match übersetzt LuaJIT nicht, und Szenendateien tragen zehntausende Vektoren."
  (let [first (string.find text "," 1 true)
        second (and first (string.find text "," (+ first 1) true))]
    (when (and second (> first 1) (> second (+ first 1)) (< second (length text))
               (= nil (string.find text "," (+ second 1) true)))
      (let [x (tonumber (string.sub text 1 (- first 1)))
            y (tonumber (string.sub text (+ first 1) (- second 1)))
            z (tonumber (string.sub text (+ second 1)))]
        (when (and x y z) (values x y z))))))

(fn text-items [text]
  "Die Stücke eines Textes mit Komma (list=gegner,wache); leer für einen leeren Text, sonst nil und der Grund."
  (if (= text "") []
      (let [items []]
        (var pos 1)
        (var problem nil)
        (while (and (not problem) (<= pos (+ (length text) 1)))
          (let [comma (string.find text "," pos true)]
            (if comma
                (let [part (string.sub text pos (- comma 1))]
                  (if (= part "") (set problem "leerer Eintrag")
                      (table.insert items part))
                  (set pos (+ comma 1)))
                (let [part (string.sub text pos)]
                  (if (= part "") (set problem "leerer Eintrag")
                      (table.insert items part))
                  (set pos (+ (length text) 2))))))
        (if problem (values nil problem) items))))

(fn from-text [field text]
  "Liest einen Wert aus Text, wie Eigenschaften und Szenendateien ihn tragen (Zahlen, true/false, Wörter, Pfade,
  Vektoren als 1,0,-2, Listen von Texten mit Komma), und prüft ihn: der Wert oder nil und der Grund. Listen von
  Datensätzen gibt es nicht als einzelnen Text."
  (let [kind field.type]
    (if (not= (type text) :string) (values nil (.. (shown text) " ist kein Text"))
        (or (= kind :number) (= kind :angle) (= kind :integer))
        (let [x (tonumber text)]
          (if x (check-value field x) (values nil (.. (shown text) " ist keine Zahl"))))
        (= kind :boolean)
        (if (= text "true") true (= text "false") false
            (and field.aliases (= (type (. field.aliases text)) :boolean)) (. field.aliases text)
            (values nil (.. (shown text) " ist weder true noch false")))
        (= kind :enum)
        (let [x (and field.numbers (tonumber text))]
          (check-value field (or x text)))
        (or (= kind :vector3) (= kind :color))
        (let [(x y z) (triple-text text)]
          (if x (fresh-triple field [x y z])
              (and field.uniform (tonumber text)) (check-value field (tonumber text))
              (values nil (.. (shown text) (if field.uniform " ist weder eine Zahl noch" " sind nicht")
                              " drei Zahlen mit Komma"))))
        (and (= kind :list) (= field.items :entity))
        ;; Verweise (items entity): Leerraum um die Kommas und leere Einträge zählen nicht (p1,,p2 und p1, p2 nennen
        ;; zwei Orte).
        (check-value field (icollect [part (string.gmatch text "[^,]+")]
                             (let [trimmed (part:match "^%s*(.-)%s*$")] (when (not= trimmed "") trimmed))))
        (= kind :list)
        (if (not field.items) (values nil "eine Liste von Datensätzen steht nicht in einem einzelnen Text")
            (let [(items reason) (text-items text)]
              (if items (check-value field items) (values nil reason))))
        (check-value field text))))

(fn check-fields [fields entries prefix problems]
  "Prüft eine Tabelle entries gegen fields; liefert die gültigen Felder (ohne Vorgaben) und hängt je Abweichung eine
  Zeile an problems an: Pflichtfelder, die fehlen, ungültige Werte, unbekannte Felder (diese nach Namen geordnet)."
  (let [clean {}
        known {}]
    (each [_ field (ipairs fields)]
      (tset known field.name true)
      (let [value (. entries field.name)]
        (if (= value nil)
            (when field.required (table.insert problems (.. prefix "." field.name " fehlt (Pflicht)")))
            (let [(ok reason) (check-value field value)]
              (if (not= ok nil) (tset clean field.name ok)
                  (table.insert problems (.. prefix "." field.name ": " reason)))))))
    (each [_ key (ipairs (sorted-keys entries))]
      (when (not (. known key))
        (table.insert problems (.. prefix ": Feld " (tostring key) " gibt es nicht"))))
    clean))

(fn check-items [field value]
  "Prüft eine Liste von Texten (field.items): die Texte in Folge oder nil und die Gründe. Tags dürfen sich nicht
  wiederholen; ein Tag, der zweimal dasteht, wäre im Verzeichnis derselbe."
  (let [problems []
        result []
        seen {}]
    (each [index item (ipairs value)]
      (let [problem (if (not= (type item) :string) (.. (shown item) " ist kein Text")
                        (= field.items :tag) (tag-problem item)
                        (= field.items :layer) (layer-problem item)
                        nil)]
        (if problem (table.insert problems (.. field.name "[" index "]: " problem))
            (and (= field.items :tag) (. seen item))
            (table.insert problems (.. "Tag " item " steht doppelt"))
            (and (= field.items :layer) (. seen item))
            (table.insert problems (.. "Lichtebene " item " steht doppelt"))
            (do
              (when (or (= field.items :tag) (= field.items :layer)) (tset seen item true))
              (table.insert result item)))))
    (if (> (length problems) 0)
        (values nil (table.concat problems "; "))
        result)))

(set check-records
     (fn [field value]
       (if (not= (type value) :table) (values nil (.. (shown value) " ist keine Liste"))
           (and field.max_items (> (length value) field.max_items))
           (values nil (.. (tostring (length value)) " Einträge, höchstens " (tostring field.max_items)))
           field.items (check-items field value)
           (let [problems []
                 result []]
             (each [index record (ipairs value)]
               (if (= (type record) :table)
                   (tset result index (check-fields field.fields record (.. field.name "[" index "]") problems))
                   (table.insert problems (.. field.name "[" index "] ist kein Datensatz"))))
             (if (> (length problems) 0)
                 (values nil (table.concat problems "; "))
                 result)))))

;; Freie Komponenten mit eigenem Namensraum: Die Felder von param sind Namen der Parameter eines Materials, keine
;; Eigenschaften des Knotens; sie stoßen sich nicht mit denen der Komponenten.
(local OWN-NAMES {"param" true})

(fn free-key-problem [key component]
  "Warum key kein Name eines freien Felds (extras) ist, oder nil. Der Name gilt wie in einer glb mit Bindestrich statt
  Unterstrich; eine Eigenschaft, die eine Komponente der Engine liest, und type gehören nicht hierher (außer in einer
  Komponente mit eigenem Namensraum, param)."
  (if (not (and (= (type key) :string) (key:find "^[%a_][%w_-]*$"))) (.. (tostring key) " ist kein Name eines Felds")
      (. OWN-NAMES component) nil
      (let [property (key:gsub "_" "-")
            owners (. by-property property)]
        (if (. reserved property) (.. property " bindet die Spielkomponente (dort als Komponente angeben)")
            owners (.. property " liest die Komponente " (. owners 1 :component) " (dort angeben)")
            nil))))

(fn check-free [name entries problems]
  "Wie check-fields für eine Komponente mit freien Feldern (extras): jedes Feld mit Text als Wert, nach Namen geprüft."
  (let [clean {}]
    (each [_ key (ipairs (sorted-keys entries))]
      (let [value (. entries key)
            problem (free-key-problem key name)]
        (if problem (table.insert problems (.. name ": " problem))
            (not= (type value) :string) (table.insert problems (.. name "." key ": " (shown value) " ist kein Text"))
            (tset clean key value))))
    clean))

(fn check-component [name entries]
  "Prüft die Felder einer Komponente: liefert die gültigen Felder (ohne Vorgaben, Wörter wie in choices) und eine
  Liste der Abweichungen in fester Folge (leer, wenn alles stimmt). Ungültiges wird nicht übernommen. Für eine
  unbekannte Komponente nil und eine Liste mit dem Grund."
  (let [problems []
        the-component (component name)]
    (if (and the-component the-component.free) (values (check-free name (or entries {}) problems) problems)
        the-component
        (values (check-fields the-component.fields (or entries {}) name problems) problems)
        (do
          (table.insert problems (.. "Komponente " (tostring name) " gibt es nicht"))
          (values nil problems)))))

(fn complete-fields [fields entries]
  "Wie complete für einen Datensatz einer Liste (fields aus dem Feld der Art list)."
  (let [result {}]
    (each [_ field (ipairs fields)]
      (let [value (. entries field.name)]
        (if (and (not= value nil) (= field.type :list) (not field.items))
            (tset result field.name (icollect [_ record (ipairs value)] (complete-fields field.fields record)))
            (not= value nil) (tset result field.name (copy value))
            (tset result field.name (copy field.default)))))
    result))

(fn complete [name entries]
  "Eine neue Tabelle mit allen Feldern der Komponente: den gegebenen (kopiert) und für fehlende ihre Vorgabe;
  Felder ohne Vorgabe bleiben nil, unbekannte fallen weg. Prüft nicht (dafür check-component); nil für eine
  unbekannte Komponente."
  (let [the-component (component name)]
    (if (and the-component the-component.free) (copy (or entries {}))
        the-component (complete-fields the-component.fields (or entries {})))))

(fn from-texts [name texts]
  "Liest die Felder einer Komponente aus Texten (Feld -> Text, wie in einer Szenendatei) und prüft sie: die
  gültigen Werte und die Liste der Abweichungen wie check-component (erst die aus dem Lesen, dann die übrigen). Freie
  Felder (extras) bleiben Text."
  (if (not (and (component name) (not (. (component name) :free)))) (check-component name texts)
      (let [read {}
            failed {}
            problems []]
        (each [_ key (ipairs (sorted-keys texts))]
          (let [field (field-of name key)
                text (. texts key)]
            (if (not field) (tset read key text)
                (let [(value reason) (from-text field text)]
                  (if (not= value nil) (tset read key value)
                      (do
                        (tset failed key true)
                        (table.insert problems (.. name "." key ": " reason))))))))
        (let [(clean more) (check-component name read)]
          ;; Ein Pflichtfeld, das schon beim Lesen scheiterte, fehlt in read; es nicht zweimal melden.
          (each [_ line (ipairs more)]
            (let [missing (line:match "^[^.]+%.(%S+) fehlt %(Pflicht%)$")]
              (when (not (and missing (. failed missing))) (table.insert problems line))))
          (values clean problems)))))

;; Angaben für den Editor (Anzeigename, Symbol, Rang im Szenenbaum, Pflicht, Abhängigkeiten, verborgen).
(fn label [name]
  "Der Anzeigename einer Komponente der Engine („Modell“ für model); sonst der Name selbst (Spielkomponenten)."
  (let [entry (component name)]
    (or (and entry entry.label) (tostring name))))

(fn icon [name]
  "Der Symbolname einer Komponente der Engine oder nil."
  (let [entry (component name)]
    (and entry entry.icon)))

(fn rank [name]
  "Der Rang einer Komponente für das Symbol im Szenenbaum (kleiner gewinnt) oder nil: Sie bestimmt es nicht."
  (let [entry (component name)]
    (and entry entry.rank)))

(fn required? [name]
  "Ob eine Komponente Pflicht ist: Jede Entity hat sie, der Editor bietet kein Entfernen, nur Zurücksetzen."
  (let [entry (component name)]
    (= (and entry entry.required) true)))

(fn requires [name]
  "Die Komponenten, die eine Komponente voraussetzt (Liste, leer ohne Abhängigkeit)."
  (let [entry (component name)]
    (or (and entry entry.requires) [])))

(fn hidden? [name]
  "Ob eine Komponente nur dem Editor gehört: kein Abschnitt im Inspektor, nicht in „+ Komponente“."
  (let [entry (component name)]
    (= (and entry entry.hidden) true)))

{: label : icon : rank : required? : requires : hidden? : component : component-names : field-of : property-fields : reserved? : free? : free-key-problem : check-value
 : from-text : asset-parts : check-component : complete : from-texts :complete-record complete-fields :tag-problem tag-problem
 : reference-field?
 :schema-version schema.version}
