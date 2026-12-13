;; Komponenten der Spiele (Skriptkomponenten): ein Struct mit Schema seiner Felder, mehrere je Entity, eine dichte
;; Liste je Art. Ohne Engine lauffähig (setzt types, component_values und keys voraus).
;;
;;   (import-macros {: component : method} :types-macros)
;;   (local {: Thing : arrive} ...)
;;   (component Gate Thing "Ein Tor, das verschlossen sein kann."
;;     [locked :boolean false "Ob das Tor verschlossen ist"]
;;     [key    :text    ""    "Name des Schlüssels, der es öffnet"]
;;     [swing  :angle   95    "Öffnungswinkel" {:min 0 :max 180}]
;;     [opened :runtime "Seit wann es offen steht (Laufzeit, nicht in Dateien)"])
;;
;; Das Makro component (types-macros.fnl) legt ein veränderliches Struct Gate [entity locked key swing opened] an
;; und meldet das Schema hier an. Danach:
;;   - Szenendateien prüfen die Zeile `Gate locked=ja` nach dem Schema (scene_text.fnl: Meldung mit Datei und Zeile,
;;     mit {:strict true} ein Fehler), fehlende Felder bekommen ihre Vorgabe, Werte ihre Art (Zahl, Liste aus drei
;;     Zahlen, Wahrheitswert). Feldnamen wie in glb: my_field und my-field meinen dasselbe Feld my-field.
;;   - Eine Entity kann mehrere Komponenten haben (je Art eine); thing-of liefert die erste, component-of jede.
;;   - (members :Gate) ist die dichte Liste aller Gates in Anlegefolge (Feld count), dieselbe Tabelle über F5 hinweg;
;;     each-member und each-with laufen darüber, ohne Tabellen anzulegen.
;; Winkel stehen im Struct in Grad wie in der Datei (Einstellungen der Skript-API sind in Grad); Vektoren und Farben
;; als Liste aus drei Zahlen; Verweise auf Entities (Feldart entity) als Kennung der Szenendatei, die by-id auflöst.
;; Struct ohne Makro: unverändert (kein Schema, Felder bleiben Text).
(local types (require :types))
(local cv (require :component_values))
(local {: sorted-keys} (require :keys))

;; Die Haken, die die Engine an einem Verhalten ruft (`entity_scripts`, Feld :hooks der Datei). Eine Art mit Haken
;; darf je Entity mehrfach stehen (Verhalten); eine Form `(component …)` ohne sie ist eine Datenart und bleibt einmalig.
;; Der Editor erkennt sie am Quelltext ohne Ausführen (`component_choices`), die Laufzeit beim Laden.
;; Dazu die Haken, die mitgelieferte Schichten an die Verhalten derselben Entity liefern (`entity_scripts.deliver`):
;; moved (movers), arrived (npcs), timeline-marker (timelines). Sie stehen hier fest, weil der Editor
;; die Schichten nicht lädt; Haken eigener Schichten eines Spiels meldet `entity_scripts.add-hook` an. Die Tabelle
;; überlebt F5, damit angemeldete Haken bleiben.
(local hooks (or (rawget _G :__engine-component-hooks)
                 (let [fresh {}]
                   (rawset _G :__engine-component-hooks fresh)
                   fresh)))
(each [_ name (ipairs [:ready :update :touch :enter :leave :moved :arrived :timeline-marker])]
  (tset hooks name true))

;; Überlebt F5 und Weltleeren: Listen je Art (nach Typname), Komponenten je Entity in Anlegefolge, Namen in der
;; Folge des Anlegens. Die Schemata hängen an den Typen selbst (the-type.schema), die F5 ebenfalls überleben.
(local registry (or (rawget _G :__engine-components)
                    (let [fresh {:lists {} :by-entity {} :order [] :declared {} :owners {} :list-order []}]
                      (rawset _G :__engine-components fresh)
                      fresh)))

;; Nur Exemplare mit gelöschtem Laufzeitfeld brauchen einen Eintrag. Überlebt F5, hält kein Exemplar am Leben.
(local runtime-unsets
  (or registry.runtime-unsets
      (let [fresh (setmetatable {} {:__mode "k"})]
        (set registry.runtime-unsets fresh)
        fresh)))

;; Geerbte Besitzer (inherit): schwache Werte, eine freigegebene Szene bleibt ihretwegen nicht im Speicher.
(local heirs
  (or registry.heirs
      (let [fresh (setmetatable {} {:__mode "v"})]
        (set registry.heirs fresh)
        fresh)))

(fn remember-runtime-unset [thing name]
  (let [fields (or (. runtime-unsets thing) {})]
    (tset fields name true)
    (tset runtime-unsets thing fields)))

;; Ob eine Entity noch lebt; things.fnl setzt engine.alive? ein (ohne Engine gilt jede als lebendig).
(var alive? (fn [_] true))

(fn set-alive-check [check]
  "Setzt die Prüfung, ob eine Entity noch lebt (things.fnl: engine.alive?)."
  (set alive? check))

(local reserved-fields {:entity "trägt die Entity" :name "ist der Name der Entity (find, id-of)"
                        :type "bindet in glb die Spielkomponente"})

(fn normal-key [key]
  "Feldname wie in einer glb: Unterstrich wird Bindestrich."
  (if (= (type key) :string) (pick-values 1 (key:gsub "_" "-")) key))

(fn copy [value]
  (if (= (type value) :table)
      (let [result {}]
        (each [key item (pairs value)] (tset result key (copy item)))
        result)
      value))

;;; Schema

(var schema-field nil)

;; Arten der Einträge einer Liste von Texten (Option :items): text beliebig, tag nach der Tag-Regel, entity Verweise
;; auf Entities oder Marken der Szene (wie ein Feld der Art entity, nur mehrere in Folge: waypoints des Npc).
(local LIST-ITEMS {:text true :tag true :entity true :layer true})
(local reference-field? cv.reference-field?)

(fn field-problem [field]
  "Warum ein Feld des Schemas falsch angelegt ist, oder nil."
  (let [kind field.type]
    (if (not (and (= (type field.name) :string) (field.name:find "^[a-z][a-z0-9-]*$")))
        (.. (tostring field.name) ": Feldnamen klein mit Bindestrich, vorn ein Buchstabe (wie in Szenendateien)")
        (. reserved-fields field.name)
        (.. field.name ": vergibt die Engine (" (. reserved-fields field.name) ")")
        (not (and (= (type field.description) :string) (not= field.description "")))
        (.. field.name ": Beschreibung fehlt")
        (and (= kind :enum) (not (and (= (type field.choices) :table) (> (length field.choices) 0))))
        (.. field.name ": enum braucht choices")
        (and field.min field.max (> field.min field.max)) (.. field.name ": min liegt über max")
        (and field.required (not= field.default nil)) (.. field.name ": ein Pflichtfeld hat keine Vorgabe")
        (and field.uniform (not= kind :vector3)) (.. field.name ": uniform gibt es nur für vector3")
        (and (= kind :asset) (not= (type field.asset) :string))
        (.. field.name ": asset nennt die Art (model, scene, image, heightmap)")
        (and (= kind :list) (not= field.items nil) (not (. LIST-ITEMS field.items)))
        (.. field.name ": items ist text, tag oder entity")
        (and (= kind :list) (= field.items nil) (not (and (= (type field.fields) :table) (> (length field.fields) 0))))
        (.. field.name ": list braucht fields (Datensätze) oder items (Texte)")
        (and (not= field.items nil) (not= kind :list)) (.. field.name ": items gibt es nur für list")
        (and field.label (not (and (= (type field.label) :string) (not= field.label ""))))
        (.. field.name ": label ist kein Text")
        (and (not= field.save nil) (not= field.save false))
        (.. field.name ": save kennt nur false (Feld nicht im Spielstand)")
        (not= field.default nil)
        (let [(ok reason) (cv.check-value field field.default)]
          (when (= ok nil) (.. field.name ": Vorgabe " (tostring field.default) " passt nicht (" reason ")")))
        nil)))

(set schema-field
     (fn [spec]
       "Ein Feld des Schemas aus der Angabe des Makros; nil und der Grund, wenn es falsch angelegt ist."
       (let [field {:name spec.name :type spec.type :unit (or spec.unit "") :description spec.description}]
         (var problem nil)
         (each [_ key (ipairs [:default :min :max :choices :aliases :numbers :required :uniform :asset :node :label :save
                                 :only :items])]
           (when (not= (. spec key) nil) (tset field key (copy (. spec key)))))
         (when spec.max-items (set field.max_items spec.max-items))
         (when spec.fields
           (set field.fields [])
           (each [_ inner (ipairs spec.fields) &until problem]
             (let [(made reason) (schema-field inner)]
               (if made (table.insert field.fields made) (set problem (.. field.name "[]." reason))))))
         (when (not problem) (set problem (field-problem field)))
         (if problem (values nil problem) field))))

(fn source-gone? [source]
  "Ob die Quelle eines schon angelegten Typs fehlt (verschobene Datei nach F5)."
  (let [path (source:gsub "^@" "")]
    (if (= path "") false
        (let [handle (io.open path "rb")]
          (if handle (do (handle:close) false) true)))))

(fn checked-groups [groups fields runtime]
  "Die Gruppen des Inspektors aus dem Kopf (:groups, Makro component) geprüft und als frische Liste
  [{:name :label :fields}]; nil ohne Angabe, nil und der Grund bei einem Fehler: Name klein mit Bindestrich und
  eindeutig, Überschrift ein Text, jedes Feld ein Feld des Schemas (kein Laufzeitfeld) in höchstens einer Gruppe."
  (when (not= groups nil)
    (let [known {}
          moving {}
          names {}
          placed {}
          result []]
      (each [_ field (ipairs fields)] (tset known field.name true))
      (each [_ name (ipairs runtime)] (tset moving name true))
      (var problem (when (not (and (= (type groups) :table) (> (length groups) 0))) "groups ist keine Liste von Gruppen"))
      (each [_ group (ipairs (if problem [] groups)) &until problem]
        (let [name (and (= (type group) :table) group.name)]
          (set problem
               (if (not (and (= (type name) :string) (name:match "^[a-z][a-z0-9-]*$")))
                   (.. "groups: Name " (tostring name) " (klein, Buchstaben, Ziffern, Bindestrich)")
                   (. names name) (.. "groups: Gruppe " name " doppelt")
                   (not (or (= group.label nil) (and (= (type group.label) :string) (not= group.label ""))))
                   (.. "groups: " name ": die Überschrift ist kein Text")
                   (not (and (= (type group.fields) :table) (> (length group.fields) 0)))
                   (.. "groups: " name ": nennt kein Feld")
                   (accumulate [why nil _ field (ipairs group.fields) &until why]
                     (if (. moving field) (.. "groups: " name ": " field " ist ein Laufzeitfeld (nicht im Inspektor)")
                         (not (. known field)) (.. "groups: " name ": kein Feld " (tostring field))
                         (. placed field) (.. "groups: " name ": " field " steht schon in " (. placed field))
                         (do (tset placed field name) nil)))))
          (when (not problem)
            (tset names name true)
            (table.insert result {: name :label group.label :fields (icollect [_ field (ipairs group.fields)] field)}))))
      (if problem (values nil problem) result))))

(fn component [name parent specs description options]
  "Legt die Spielkomponente an (über das Makro component): ein veränderliches Struct [entity felder…] unter parent
  und ihr Schema. Beim Neuladen (F5) bleibt der Typ, das Schema kommt neu."
  (let [source (. (debug.getinfo 2 :S) :source)
        existing (types.find-type name)
        before (and existing existing.schema)]
    ;; Typnamen gelten über alle Skripte: Eine zweite Datei, die denselben Namen anlegt, wäre still die andere Art.
    ;; Ausnahme: Die alte Quelldatei gibt es nicht mehr (F5 nach dem Verschieben); dann darf die neue Fassung den
    ;; Typ übernehmen, statt zu scheitern.
    (when (and before before.source (not= before.source source) (not (source-gone? before.source)))
      (error (.. "component " name ": schon angelegt in " before.source "; in " source " einen anderen Namen wählen") 2))
    (let [fields []
          runtime []
          saved-runtime {}
          unsaved {}
          names [:entity]
          seen {:entity true}]
      (each [_ spec (ipairs specs)]
        (when (= spec.save false) (tset unsaved spec.name true))
        (when (. seen spec.name)
          (error (.. name ": Feld " spec.name (if (. reserved-fields spec.name)
                                                  (.. " vergibt die Engine (" (. reserved-fields spec.name) ")")
                                                  " kommt doppelt vor")) 2))
        (tset seen spec.name true)
        (table.insert names spec.name)
        (if spec.runtime
            (do
              (table.insert runtime spec.name)
              (when (not (. unsaved spec.name)) (tset saved-runtime spec.name true)))
            (let [(field problem) (schema-field spec)]
              (when (not field) (error (.. name "." problem) 2))
              (table.insert fields field))))
      ;; Feldoption only: nennt ein anderes enum-Feld derselben Komponente und Werte aus dessen choices; statt
      ;; values auch except (gilt bei allen anderen Werten). Auch ein Zahlenfeld als Bezug
      ;; (number, integer, angle; Mover.hinge-x nur bei swing ungleich 0: {:field "swing" :except [0]}).
      (each [_ field (ipairs fields)]
        (when field.only
          (let [only field.only
                target (accumulate [found nil _ other (ipairs fields) &until found]
                         (when (and (= (type only) :table) (= other.name only.field)) other))
                listed (and (= (type only) :table) (if (= only.except nil) only.values only.except))
                choices {}]
            (each [_ word (ipairs (or (and target target.choices) []))] (tset choices word true))
            ;; Auch ein boolean-Feld als Bezug, dann genau ein Wahrheitswert.
            (when (not (and target (not= target field)
                            (or (= target.type :enum) (= target.type :boolean) (= target.type :number)
                                (= target.type :integer) (= target.type :angle))))
              (error (.. name "." field.name ": only.field muss ein anderes enum-, boolean- oder Zahlenfeld dieser Komponente nennen") 2))
            (when (or (and (= only.values nil) (= only.except nil)) (and (not= only.values nil) (not= only.except nil)))
              (error (.. name "." field.name ": only nennt entweder values oder except") 2))
            (if (= target.type :boolean)
                (when (not (and (= (type listed) :table) (= (length listed) 1)
                                (= (type (. listed 1)) :boolean)))
                  (error (.. name "." field.name ": only.values/except muss bei boolean genau einen Wahrheitswert nennen") 2))
                (= target.type :enum)
                (when (not (and (= (type listed) :table) (> (length listed) 0)
                                (accumulate [ok true _ word (ipairs listed)] (and ok (. choices word)))))
                  (error (.. name "." field.name ": only.values/except muss Werte aus den choices von " target.name " nennen")
                         2))
                (when (not (and (= (type listed) :table) (> (length listed) 0)
                                (accumulate [ok true _ word (ipairs listed)] (and ok (= (type word) :number)))))
                  (error (.. name "." field.name ": only.values/except muss bei einem Zahlenfeld Zahlen nennen") 2))))))
      (local (groups group-problem) (checked-groups (and options options.groups) fields runtime))
      (when group-problem (error (.. name "." group-problem) 2))
      ;; Konkrete Komponenten sind endgültig: die Meldung mit Rat an der Zeile des Aufrufers, nicht hier.
      (when (and parent (not parent.abstract?))
        (error (types.final-message name parent) 2))
      (let [on-unset (when (next saved-runtime)
                       (fn [thing field]
                         (when (. saved-runtime field) (remember-runtime-unset thing field))))
            the-type (types.struct name parent names true on-unset)
            by-name {}
            entity-fields []]
        (each [_ field (ipairs fields)]
          (tset by-name field.name field)
          (when (reference-field? field) (table.insert entity-fields field.name)))
        (set the-type.schema {: name :description (or description "") : fields : runtime : by-name : entity-fields
                              : unsaved : source :parent (if parent (tostring parent) "")
                              :icon (and options options.icon) :label (and options options.label)
                              ;; Vorschau im Editor (:preview): ungeprüft abgelegt; nur der Editor prüft und zeichnet
                              ;; (component_preview.fnl), eine falsche Angabe stört das Spiel nie.
                              :preview (and options options.preview)
                              ;; Gruppen des Inspektors (:groups): nur Anzeige im Editor, Struct und Datei bleiben.
                              : groups})
        (var listed false)
        (each [_ known (ipairs registry.order)] (when (= known name) (set listed true)))
        (when (not listed) (table.insert registry.order name))
        the-type))))

(fn declare [name specs description options source]
  "Legt nur das Schema einer Komponente an, ohne Typ (der Editor führt die Skripte eines Spiels nicht aus und liest
  ihre Form component aus dem Quelltext: component_choices.declared-components). Geprüft wie im Makro. Liefert das Schema
  oder nil und den Grund; ein Name, den ein Skript wirklich anlegt, gilt vor dieser Angabe."
  (let [fields []
        runtime []
        unsaved {}
        by-name {}
        entity-fields []]
    (var problem nil)
    (each [_ spec (ipairs specs) &until problem]
      (when (= spec.save false) (tset unsaved spec.name true))
      (if spec.runtime (table.insert runtime spec.name)
          (let [(field reason) (schema-field spec)]
            (if field
                (do
                  (table.insert fields field)
                  (tset by-name field.name field)
                  (when (reference-field? field) (table.insert entity-fields field.name)))
                (set problem (.. name "." reason))))))
    (var groups nil)
    (when (not problem)
      (let [(checked why) (checked-groups (and options options.groups) fields runtime)]
        (set groups checked)
        (when why (set problem (.. name "." why)))))
    (if problem (values nil problem)
        (let [schema {: name :description (or description "") : fields : runtime : by-name : entity-fields : unsaved
                      : source
                      :parent "" :icon (and options options.icon) :label (and options options.label)
                      :preview (and options options.preview) : groups}]
          (when (not registry.declared) (set registry.declared {}))
          (tset registry.declared name schema)
          schema))))

(fn type-named [what]
  (if (= (type what) :string) (types.find-type what) what))

(fn schema-of [what]
  "Das Schema der Spielkomponente (Name oder Typ): name, description, fields (in Folge, wie im Schema der Engine),
  runtime (Namen der Laufzeitfelder), by-name, entity-fields; nil für Structs ohne Makro und Unbekanntes."
  (let [the-type (type-named what)]
    (or (when (= (type the-type) :table) the-type.schema)
        (and registry.declared (= (type what) :string) (. registry.declared what)))))

(fn component-names []
  "Die Namen der angelegten Spielkomponenten in der Folge des ersten Anlegens (dieselbe Liste; nicht ändern)."
  registry.order)

(fn field-of [what key]
  "Das Schema eines Felds (Name auch mit Unterstrich) oder nil."
  (let [schema (schema-of what)]
    (when schema (. schema.by-name (normal-key key)))))

(fn entity-fields [what]
  "Namen der Felder, die auf Entities verweisen: Art entity und Listen mit items entity (Wert dann eine Liste von
  Kennungen); dieselbe Liste, nicht ändern; leer ohne Schema."
  (let [schema (schema-of what)] (if schema schema.entity-fields [])))

;;; Werte

(fn from-texts [what texts]
  "Liest die Felder einer Zeile (Feld -> Text) nach dem Schema: die gültigen Werte (Namen mit Bindestrich, ohne
  Vorgaben) und die Abweichungen in fester Folge wie component_values.from-texts: je Feld nach Namen unbekannte,
  ungültige und doppelt genannte (home_y neben home-y), dann fehlende Pflichtfelder."
  (let [schema (schema-of what)
        name schema.name
        clean {}
        problems []
        failed {}]
    (each [_ key (ipairs (sorted-keys texts))]
      (let [canonical (normal-key key)
            field (. schema.by-name canonical)]
        (if (not field) (table.insert problems (.. name ": Feld " key " gibt es nicht"))
            (or (not= (. clean canonical) nil) (. failed canonical))
            (table.insert problems (.. name ": Feld " canonical " steht zweimal (" key ")"))
            (let [(value reason) (cv.from-text field (. texts key))]
              (if (not= value nil) (tset clean canonical value)
                  (do
                    (tset failed canonical true)
                    (table.insert problems (.. name "." canonical ": " reason))))))))
    (each [_ field (ipairs schema.fields)]
      (when (and field.required (= (. clean field.name) nil) (not (. failed field.name)))
        (table.insert problems (.. name "." field.name " fehlt (Pflicht)"))))
    (values clean problems)))

(fn read-value [field value]
  "Ein Wert aus einer Eigenschaft oder einem Text (Text wie in Dateien, sonst ein Wert aus einer Knotentabelle) nach
  dem Feld: der Wert oder nil und der Grund."
  (if (= (type value) :string) (cv.from-text field value) (cv.check-value field value)))

(fn read-values [what texts]
  "Die Werte der Felder des Schemas aus einer Tabelle von Eigenschaften (Feld -> Text, auch andere Schlüssel, die
  übergangen werden: Eigenschaften einer glb tragen auch die der Engine) und die Abweichungen der Werte."
  (let [schema (schema-of what)
        result {}
        problems []]
    (each [_ field (ipairs schema.fields)]
      (let [text (. texts field.name)]
        (when (not= text nil)
          (let [(value reason) (read-value field text)]
            (if (not= value nil) (tset result field.name value)
                (table.insert problems (.. schema.name "." field.name ": " reason)))))))
    (values result problems)))

(fn complete [what given]
  "Eine neue Tabelle mit allen Feldern des Schemas: die gegebenen (kopiert), sonst eine Kopie der Vorgabe."
  (let [schema (schema-of what)
        result {}]
    (each [_ field (ipairs schema.fields)]
      (let [value (. given field.name)]
        (tset result field.name (copy (if (not= value nil) value field.default)))))
    result))

(fn check [what given]
  "Prüft Werte aus einem Skript (Feld -> Wert): die gültigen und die Abweichungen (unbekannte und ungültige Felder,
  fehlende Pflichtfelder)."
  (let [schema (schema-of what)
        clean {}
        problems []]
    (each [_ key (ipairs (sorted-keys given))]
      (let [field (. schema.by-name key)]
        (if (not field)
            (table.insert problems (if (. reserved-fields key) (.. schema.name ": Feld " key " vergibt die Engine")
                                       (.. schema.name ": Feld " (tostring key) " gibt es nicht")))
            (let [(value reason) (cv.check-value field (. given key))]
              (if (not= value nil) (tset clean key value)
                  (table.insert problems (.. schema.name "." key ": " reason)))))))
    (each [_ field (ipairs schema.fields)]
      (when (and field.required (= (. clean field.name) nil) (= (. given field.name) nil))
        (table.insert problems (.. schema.name "." field.name " fehlt (Pflicht)"))))
    (values clean problems)))

(fn make [the-type entity given]
  "Ein Exemplar der Spielkomponente: entity, die Felder aus given (fehlende mit Vorgabe), Laufzeitfelder nil."
  (let [full (complete the-type given)
        arguments []
        count (length the-type.fields)]
    (each [index field (ipairs the-type.fields)]
      (tset arguments index (if (= index 1) entity (. full field))))
    (the-type (unpack arguments 1 count))))

;;; Listen je Art und Komponenten je Entity

(fn list-of [name]
  (or (. registry.lists name)
      (let [fresh {:count 0 : name :index {} :positions {} :walking 0 :holes 0}]
        (tset registry.lists name fresh)
        fresh)))

(fn name-of [what]
  (if (= (type what) :string) what what.name))

(fn compact [list]
  "Schließt die Lücken einer Liste, Folge bleibt; legt nichts an."
  (var kept 0)
  (each [entity (pairs list.index)] (tset list.index entity nil))
  (for [index 1 list.count]
    (let [item (. list index)]
      (when item
        (set kept (+ kept 1))
        (tset list kept item)
        (tset list.positions item kept)
        (when (and item.entity (not (. list.index item.entity))) (tset list.index item.entity kept)))))
  (for [index (+ kept 1) list.count] (tset list index nil))
  (set list.count kept)
  (set list.holes 0))

(fn set-owner [entity owner]
  "Ordnet eine Entity ihrer Szene zu, auch bevor sie ihre erste Komponente bekommt."
  (when entity
    (tset registry.owners entity owner)
    (when (= owner nil) (tset heirs entity nil))))

(fn raw-owner [entity]
  "Der Besitzer einer Entity ohne Lebensprüfung (Aufräumen: auch Tote haben noch einen Besitzer), ohne eigenen der
  geerbte, solange sie lebt."
  (when entity
    (or (. registry.owners entity)
        (and (. heirs entity)
             (if (alive? entity) (. heirs entity) (tset heirs entity nil))))))

(fn holder-of [entity parent-of placeholders]
  "Besitzer (oder Welt aus placeholders) der Entity, sonst ihrer nächsten Eltern; erst ohne solchen das Erbe, ebenso."
  (fn climb [at owner seen]
    (when (and at (not (. seen at)))
      (tset seen at true)
      (or (owner at) (climb (parent-of at) owner seen))))
  (or (climb entity (fn [at] (or (?. placeholders at) (. registry.owners at))) {})
      (climb entity raw-owner {})))

(fn inherit [entity from parent-of]
  "Eine Entity, die eine Schicht zu from anlegt (Modell einer Figur, Rad), gehört zu dessen Szene, auch gelöst: Das
  fragt nur raw-owner. Besitzer (owner-of, each-of) wird die Szene nicht, Spielstände und Haken bleiben dieselben.
  Mit parent-of zählt, woran from jetzt hängt (vor dem Lösen: entity selbst)."
  (when (and entity (or parent-of (not= entity from)))
    (tset heirs entity (if parent-of (holder-of from parent-of) (raw-owner from)))))

(fn owner-of [entity]
  "Die Szene der lebenden Entity oder nil."
  (when (and entity (alive? entity)) (. registry.owners entity)))

;; by-entity hält eine einzelne Komponente direkt (Heap: eine Komponente je Entity ist der Normalfall), erst ab der
;; zweiten eine Liste. Eine Liste ist eine schlichte Tabelle; ein Struct trägt eine Metatabelle (auch wenn sein Feld
;; entity inzwischen nil ist). Über das Feld zu unterscheiden hänge sonst an einem Zustand, den ein Skript ändern kann.
(fn single? [own]
  (and own (not= nil (getmetatable own))))

(fn struct-name [thing]
  "Der Name der Art eines Werts; nil für alles, was kein Struct ist (etwa eine schlichte Tabelle)."
  (let [the-type (types.type-of thing)]
    (when (and the-type (not the-type.builtin?)) the-type.name)))

(fn join [thing owner multiple]
  "Nimmt eine Komponente in die Liste ihrer Art und die ihrer Entity auf (Szenen und add tun das selbst); nil und
  der Grund, wenn die Entity schon eine dieser Art hat oder der Wert kein Struct ist. owner setzt ihre Szene; ohne
  owner bleibt der Besitzer."
  (let [name (struct-name thing)]
    (if (not name) (values nil "join: nur ein Struct lässt sich anmelden (keine schlichte Tabelle)")
        (let [list (list-of name)
              entity thing.entity
              known (and entity (. list.index entity))]
          (when (not entity) (error "join: eine Komponente braucht eine Entity" 2))
          (if (and known (. list known) (alive? entity) (not (or multiple list.multiple))) (values nil (.. "die Entity hat schon eine Komponente " name))
              (do
                (when owner (set-owner entity owner))
                (when (not list.joined)
                  (set list.joined true)
                  (table.insert registry.list-order name))
                (when (and known (not (or multiple list.multiple))) (tset list known false) (set list.holes (+ list.holes 1)))
                (set list.count (+ list.count 1))
                (tset list list.count thing)
                (tset list.positions thing list.count)
                (when (not known) (tset list.index entity list.count))
                (let [own (. registry.by-entity entity)]
                  (if (not own) (tset registry.by-entity entity thing)
                      (single? own) (tset registry.by-entity entity [own thing])
                      (table.insert own thing)))
                (when (and (= list.walking 0) (> list.holes 0)) (compact list))
                thing))))))

(fn replace [old new]
  "Ersetzt eine Komponente an derselben Stelle ihrer Artliste und ihrer Entity (F6: ein neu gebautes Thing behält
  seinen Rang und die Anlegefolge der Art). nil und der Grund, wenn old nicht (mehr) angemeldet ist oder new eine
  andere Art oder Entity hat."
  (let [old-name (struct-name old)
        new-name (struct-name new)
        list (and old-name (. registry.lists old-name))
        entity (and old old.entity)
        at (and list (. list.positions old))]
    (if (not (and list at (= (. list at) old)))
        (values nil "replace: die alte Komponente ist nicht angemeldet")
        (not= old-name new-name)
        (values nil (.. "replace: " (tostring new-name) " ist nicht " (tostring old-name)))
        (not= entity new.entity)
        (values nil "replace: die neue Komponente gehört zu einer anderen Entity")
        (let [own (. registry.by-entity entity)
              one (single? own)]
          (var found nil)
          (if one (when (= own old) (set found 1))
              (each [index item (ipairs (or own []))]
                (when (= item old) (set found index))))
          (if (not found) (values nil "replace: die alte Komponente fehlt an ihrer Entity")
              (do
                (tset list at new)
                (tset list.positions old nil)
                (tset list.positions new at)
                (if one (tset registry.by-entity entity new) (tset own found new))
                new))))))

(fn leave [thing entity]
  "Nimmt eine Komponente aus ihrer Liste und der ihrer Entity; die Entity bleibt. Die Stelle bleibt als Lücke
  (false); der nächste Durchlauf oder das nächste Lesen (members) schließt sie. So kostet Entfernen nicht die Länge
  der Liste (vorher rückten alle übrigen nach). entity: die Stelle in der Liste, wenn thing.entity sie nicht mehr
  nennt (forget nach einem Skript, das das Feld auf nil gesetzt hat)."
  (let [name (struct-name thing)
        list (and name (. registry.lists name))
        entity (or entity thing.entity)
        at (and list (. list.positions thing))]
    (when (and at (= (. list at) thing))
      (when (= (. list.index entity) at) (tset list.index entity nil))
      (tset list.positions thing nil)
      (tset list at false)
      (set list.holes (+ list.holes 1)))
    (when entity
      (let [own (. registry.by-entity entity)]
        (when own
          (if (single? own) (when (= own thing) (tset registry.by-entity entity nil))
              (do
                (for [index (length own) 1 -1]
                  (when (= (. own index) thing) (table.remove own index)))
                (when (= (length own) 0) (tset registry.by-entity entity nil)))))))
    (when (and list entity (not (. list.index entity)))
      (let [own (. registry.by-entity entity)]
        (if (single? own)
            (when (= (struct-name own) name) (tset list.index entity (. list.positions own)))
            (each [_ other (ipairs (or own [])) &until (. list.index entity)]
              (when (= (struct-name other) name) (tset list.index entity (. list.positions other)))))))))

(fn forget [entity]
  "Vergisst alle Komponenten einer Entity (beim Entfernen der Entity). Zählschleife statt while: Ein Struct, dessen
  Feld entity ein Skript auf nil gesetzt hat, bliebe sonst in der Schleife stehen."
  (let [own (. registry.by-entity entity)]
    (when own
      (if (single? own) (leave own entity)
          (for [index (length own) 1 -1]
            (leave (. own index) entity))))
    (tset registry.by-entity entity nil))
  (when entity (tset heirs entity nil))
  (tset registry.owners entity nil))

(fn first-of [entity]
  "Die erste Komponente der lebenden Entity, nil ohne; räumt eine tote Entity dabei aus (wie components-of).
  Der heiße Weg von thing-of: ohne Tabelle je Aufruf."
  (when entity
    (if (alive? entity)
        (let [own (. registry.by-entity entity)]
          (if (single? own) own (and own (. own 1))))
        (do (forget entity) nil))))

(fn members [what]
  "Liste einer Art in Anlegefolge (count); dieselbe Tabelle über F5 und Weltleeren. Tote fallen beim Lesen heraus.
  Beim Entfernen während eines Durchlaufs each-member verwenden (Lücken bleiben bis zum Ende)."
  (let [list (list-of (name-of what))]
    (set list.walking (+ list.walking 1))
    (for [index 1 list.count]
      (let [item (. list index)]
        (when (and item (not (alive? item.entity))) (forget item.entity))))
    (set list.walking (- list.walking 1))
    (when (and (= list.walking 0) (> list.holes 0)) (compact list))
    list))

(local none [])

(fn components-of [entity]
  "Die Komponenten einer Entity in Anlegefolge (dieselbe Liste; nicht ändern), leer ohne. Bei einer einzigen
  Komponente eine neue Ein-Element-Liste: Wer je Schritt liest, nimmt first-of."
  (when (and entity (not (alive? entity))) (forget entity))
  (let [own (. registry.by-entity entity)]
    (if (not own) none
        (single? own) [own]
        own)))

(fn component-of [entity what]
  "Die Komponente dieser Art (Name oder Typ, auch ein abstrakter darüber) an der Entity, oder nil."
  (let [the-type (type-named what)
        own (. registry.by-entity entity)]
    (var found nil)
    (when (and own the-type (alive? entity))
      (if (single? own)
          (when (types.isa? own the-type) (set found own))
          (each [_ thing (ipairs own) &until found]
            (when (types.isa? thing the-type) (set found thing)))))
    found))

(fn add [entity what given]
  "Legt an einer Entity eine Komponente an: given nennt Felder nach Namen (mit Schema geprüft, fehlende mit
  Vorgabe; ohne Schema Felder des Structs, fehlende nil). Fehler bei unbekannten oder ungültigen Feldern."
  (when (not (alive? entity))
    (error "add-component: die Entity gibt es nicht mehr" 3))
  (let [the-type (type-named what)]
    (when (not (and (= (type the-type) :table) the-type.fields (. the-type.slots :entity)))
      (error (.. "add-component: " (tostring what) " ist kein Struct mit Feld entity") 3))
    (let [chosen (if the-type.schema
                     (let [(clean problems) (check the-type (or given {}))]
                       (when (> (length problems) 0)
                         (error (.. "add-component: " (table.concat problems "; ")) 3))
                       clean)
                     (do
                       (each [key (pairs (or given {}))]
                         (when (or (= key :entity) (not (. the-type.slots key)))
                           (error (.. "add-component: " the-type.name " hat kein Feld " (tostring key)) 3)))
                       (or given {})))
          thing (if the-type.schema (make the-type entity chosen)
                    (let [arguments []]
                      (each [index field (ipairs the-type.fields)]
                        (tset arguments index (if (= index 1) entity (. chosen field))))
                      (the-type (unpack arguments 1 (length the-type.fields)))))
          (ok reason) (join thing)]
      (when (not ok) (error (.. "add-component: " reason) 3))
      thing)))

;;; Durchlaufen ohne Tabellen

(fn walk-one [list callback count accepts context]
  (for [index 1 count]
    (let [item (. list index)]
      (when item
        ;; owner roh: (alive? item.entity) ist eben schon geprüft, owner-of fragte sonst ein zweites Mal.
        (if (alive? item.entity)
            (when (or (not accepts) (accepts context (. registry.owners item.entity))) (callback item))
            (forget item.entity))))))

(fn finish-walk [list]
  ;; Weltleeren mitten im Durchlauf hat den Zähler schon auf 0 gesetzt.
  (when (> list.walking 0) (set list.walking (- list.walking 1)))
  (when (and (= list.walking 0) (> list.holes 0)) (compact list)))

(fn each-member [what callback accepts context]
  "Ruft callback mit jeder Komponente der Art in Anlegefolge auf. Was dabei entfernt wird, kommt nicht mehr dran,
  was dazukommt, erst beim nächsten Mal; Komponenten entfernter Entities fallen heraus. callback vorab anlegen: Ein
  Durchlauf legt dann nichts an."
  (let [list (list-of (name-of what))]
    (set list.walking (+ list.walking 1))
    (let [(ok problem) (pcall walk-one list callback list.count accepts context)]
      (finish-walk list)
      (when (not ok) (error problem 0)))))

(fn each-of [what callback accepts context]
  "Durchläuft alle Arten unter dem Typ: Arten in Folge ihres ersten Exemplars, darin Anlegefolge.
  Optional filtert accepts(context, Besitzer). Keine Tabellen je Durchlauf."
  (let [wanted (type-named what)]
    (when wanted
      (for [index 1 (length registry.list-order)]
        (let [name (. registry.list-order index)
              candidate (types.find-type name)]
          (when (and candidate (types.subtype? candidate wanted))
            (each-member name callback accepts context)))))))

(fn walk-two [small large callback count small-first?]
  (for [index 1 count]
    (let [item (. small index)]
      (when item
        (if (not (alive? item.entity)) (leave item)
            (let [at (. large.index item.entity)
                  other (and at (. large at))]
              (when other
                (if small-first? (callback item other) (callback other item)))))))))

(fn each-with [first-kind second-kind callback]
  "Ruft (callback a b) für jede Entity auf, die beide Arten hat (a der ersten, b der zweiten), in der Anlegefolge
  der kleineren Liste; die andere wird über ihre Entity gefunden. Wie each-member ohne Tabellen."
  (let [a (list-of (name-of first-kind))
        b (list-of (name-of second-kind))
        a-small? (<= a.count b.count)
        small (if a-small? a b)
        large (if a-small? b a)]
    (set a.walking (+ a.walking 1))
    (set b.walking (+ b.walking 1))
    (let [(ok problem) (pcall walk-two small large callback small.count a-small?)]
      (finish-walk a)
      (finish-walk b)
      (when (not ok) (error problem 0)))))

;;; Spielstand: Felder einer Komponente im Abzug einer Szene (snapshots.fnl)

(fn plain? [value depth]
  "Ob sich ein Laufzeitwert speichern lässt: Zahl, Text, Wahrheitswert oder eine Tabelle daraus ohne Metatabelle, bis
  acht Ebenen tief (tiefer oder im Kreis: nein, wie die Zeitgeber)."
  (let [kind (type value)
        depth (or depth 0)]
    (if (or (= kind :number) (= kind :string) (= kind :boolean)) true
        (and (= kind :table) (= (getmetatable value) nil) (< depth 8))
        (accumulate [sound true key inner (pairs value) &until (not sound)]
          (let [key-kind (type key)]
            (and (or (= key-kind :number) (= key-kind :string) (= key-kind :boolean)) (plain? inner (+ depth 1)))))
        false)))

(fn same-value? [a b]
  "Ob zwei Werte gleich sind; Tabellen (Vektoren, Listen) Element für Element."
  (if (and (= (type a) :table) (= (type b) :table))
      (and (accumulate [same true key item (pairs a) &until (not same)] (same-value? item (. b key)))
           (accumulate [same true key _ (pairs b) &until (not same)] (not= (. a key) nil)))
      (= a b)))

(fn thing? [value]
  "Ob ein Wert eine Komponente mit lebender Entity sein kann (Struct mit Feld entity, das eine Kennung trägt)."
  (let [the-type (types.type-of value)]
    (and the-type (not the-type.builtin?) the-type.slots (. the-type.slots :entity) (= (type value.entity) :number))))

(fn file-values [what texts]
  "Die Werte, die eine Komponente beim Aufstellen aus den Texten ihrer Zeile bekäme (fehlende und ungültige mit
  Vorgabe), wie build-thing in scenes.fnl sie baut."
  (complete what (pick-values 1 (read-values what (or texts {})))))

(fn runtime-field? [schema name]
  (accumulate [found false _ known (ipairs schema.runtime) &until found] (= known name)))

(fn add-unset [found name]
  (when (not found._unset) (set found._unset []))
  (table.insert found._unset name))

(fn capture-fields [thing file reference-of context]
  "Die Felder einer Spielkomponente für den Abzug: Schemafelder, die von file abweichen (Werte der Datei, Feld -> Wert;
  ohne file alle), und schlichte Laufzeitfelder (plain?); Felder mit {:save false} nie. Ein Laufzeitfeld mit einer
  Komponente steht als Verweis (reference-of context komponente: der Verweis, nil ohne Kennung, false für ein Struct,
  das keine angemeldete Komponente ist) unter _refs; ein Schemafeld, das nil ist, wo die Datei einen Wert hat, unter
  _unset. Unter _unset stehen auch gelöschte Laufzeitfelder. Unbelegte Laufzeitfelder, Funktionen, FFI-Werte und Structs,
  die keine Komponente sind, fehlen still (ready baut sie neu). Liefert die Felder (nil, wenn nichts zu sichern ist
  oder die Art kein Schema hat) und die Gründe für
  alles andere, das nicht mitgeht (Art.feld: Grund)."
  (let [schema (schema-of (types.type-of thing))
        problems []]
    (var result nil)
    (when schema
      (let [found {}
            cleared (. runtime-unsets thing)
            unsaved (or schema.unsaved {})]
        (var any false)
        (each [_ field (ipairs schema.fields)]
          (when (not (. unsaved field.name))
            (let [value (. thing field.name)
                  given (and file (. file field.name))]
              (when (or (not file) (not (same-value? value given)))
                (if (= value nil)
                    (do
                      (add-unset found field.name)
                      (set any true))
                    (plain? value)
                    (do (tset found field.name (copy value)) (set any true))
                    (table.insert problems (.. schema.name "." field.name ": kein schlichter Wert (nicht gespeichert)")))))))
        (each [_ name (ipairs schema.runtime)]
          (let [value (. thing name)
                kind (type value)]
            (if (. unsaved name) nil
                (= value nil) (when (and cleared (. cleared name))
                                (add-unset found name)
                                (set any true))
                (plain? value) (do (tset found name (copy value)) (set any true))
                (not= kind :table) nil
                (thing? value)
                (let [reference (and reference-of (reference-of context value))]
                  (if reference
                      (do
                        (when (not found._refs) (set found._refs {}))
                        (tset found._refs name reference)
                        (set any true))
                      (not= reference false)
                      (table.insert problems
                                    (.. schema.name "." name ": Verweis auf eine Komponente ohne Kennung in dieser Szene"
                                        " (nicht gespeichert)"))))
                (let [the-type (types.type-of value)]
                  ;; Ein Struct (Figur, Szene) baut ready neu; eine schlichte Tabelle, die nicht mitgeht, wird genannt.
                  (when (and the-type the-type.builtin?)
                    (table.insert problems
                                  (.. schema.name "." name ": Tabelle mit Funktion, Struct, Metatabelle, Kreis oder mehr"
                                      " als acht Ebenen (nicht gespeichert)")))))))
        (when any (set result found))))
    (values result problems)))

(fn clamped [field value]
  "Eine endliche Zahl außerhalb von min/max auf den Bereich gezogen, sonst nil."
  (when (and (= (type value) :number) (= value value) (< (math.abs value) math.huge)
             (or (= field.type :number) (= field.type :angle) (= field.type :integer)))
    (math.max (or field.min (- math.huge)) (math.min (or field.max math.huge) value))))

(fn restore-fields [thing data]
  "Legt Felder aus capture-fields über eine Spielkomponente: Schemafelder nach cv.check-value; eine endliche Zahl
  außerhalb von min/max wird auf den Bereich gezogen, ein anderer ungültiger Wert bleibt aus (das Feld behält seinen
  Wert); Laufzeitfelder schlicht; Felder mit {:save false} nie. Verweise setzt es nicht: Sie kommen als Liste
  [feld verweis] zurück. Liefert problems (Art.feld: Grund) und die Verweise."
  (let [schema (schema-of (types.type-of thing))
        problems []
        references []]
    (when (and schema (= (type data) :table))
      (let [unsaved (or schema.unsaved {})]
        (each [_ key (ipairs (sorted-keys data))]
          (let [value (. data key)
                field (. schema.by-name key)]
            (if (. unsaved key) nil
                (= key :_unset)
                (each [_ name (ipairs (if (= (type value) :table) value []))]
                  (when (not (. unsaved name))
                    (if (. schema.by-name name) (tset thing name nil)
                        (runtime-field? schema name)
                        (do
                          (tset thing name nil)
                          (remember-runtime-unset thing name)))))
                (= key :_refs)
                (when (= (type value) :table)
                  (each [_ name (ipairs (sorted-keys value))]
                    (when (and (not (. unsaved name)) (runtime-field? schema name))
                      (table.insert references [name (. value name)]))))
                field
                (let [(checked reason) (cv.check-value field value)
                      near (when (= checked nil) (clamped field value))
                      fitted (when (not= near nil) (cv.check-value field near))]
                  (if (not= checked nil) (tset thing key (copy checked))
                      (not= fitted nil)
                      (do
                        (tset thing key fitted)
                        (table.insert problems (.. schema.name "." key ": " (tostring value) " auf "
                                                   (tostring fitted) " gezogen (" (tostring reason) ")")))
                      (table.insert problems (.. schema.name "." key ": " (tostring reason)
                                                 " (nicht übernommen, das Feld behält seinen Wert)"))))
                (runtime-field? schema key)
                (if (plain? value) (tset thing key (copy value))
                    (table.insert problems (.. schema.name "." key ": kein schlichter Wert (nicht übernommen)")))
                (table.insert problems (.. schema.name ": Feld " (tostring key) " gibt es nicht mehr (nicht übernommen)")))))))
    (values problems references)))

(fn clear []
  "Leert alle Listen und Komponenten je Entity (Weltleeren); die Listen bleiben dieselben Tabellen. Auch der Rang
  der Arten (list-order) fällt: Ein danach aufgestelltes Level läuft in derselben Folge wie eines in frischem
  Prozess (F5 behält ihn)."
  (each [_ name (ipairs (sorted-keys registry.lists))]
    (let [list (. registry.lists name)]
      (for [index 1 list.count] (tset list index nil))
      (each [entity (pairs list.index)] (tset list.index entity nil))
      (each [thing (pairs list.positions)] (tset list.positions thing nil))
      (set list.count 0)
      (set list.holes 0)
      (set list.walking 0)
      (set list.joined nil)))
  (for [index (length registry.list-order) 1 -1] (tset registry.list-order index nil))
  (each [entity (pairs registry.by-entity)] (tset registry.by-entity entity nil))
  (each [entity (pairs registry.owners)] (tset registry.owners entity nil))
  (each [entity (pairs heirs)] (tset heirs entity nil)))

{: component : declare : hooks : schema-of : component-names : field-of : entity-fields : normal-key : from-texts : read-value
 : read-values : complete : check : make : members : join : replace : leave : forget : components-of : component-of
 : first-of : add : each-member : each-of : owner-of : raw-owner : set-owner : inherit : holder-of : each-with : clear : set-alive-check
 : struct-name : plain? : same-value? : file-values : capture-fields : restore-fields}
