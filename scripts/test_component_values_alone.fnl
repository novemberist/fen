;; Prüfskript für component_values.fnl und das erzeugte Schema der Engine-Komponenten (components_schema.fnl).
;; Läuft ohne Engine: (cd build/scripts && luajit test_component_values_alone.lua). Geprüft wird, dass jede Vorgabe
;; des Schemas gültig ist und unverändert durch die Prüfung kommt, das Ergänzen um Vorgaben, das Lesen aus Text je
;; Feldart, Meldungen in fester Folge und Listen von Datensätzen. Am Ende steht eine Zeile mit dem Ergebnis.
(local schema (require :components_schema))
(local cv (require :component_values))

(var failures 0)
(var checks 0)

(fn check [label condition]
  (set checks (+ checks 1))
  (when (not condition)
    (set failures (+ failures 1))
    (print (.. "FEHLER: " label))))

(fn same? [a b]
  "Gleicher Inhalt, auch verschachtelt."
  (if (and (= (type a) :table) (= (type b) :table))
      (do
        (var equal true)
        (each [key value (pairs a)]
          (when (not (same? value (. b key))) (set equal false)))
        (each [key _ (pairs b)]
          (when (= (. a key) nil) (set equal false)))
        equal)
      (= a b)))

(fn result [f ...]
  "Ruft f auf und liefert Wert und Grund als Liste (der Grund ist nil bei Erfolg)."
  (let [(value reason) (f ...)] [value reason]))

(fn fails? [part f ...]
  "Ob f nil liefert und der Grund part enthält."
  (let [(value reason) (f ...)]
    (and (= value nil) (= (type reason) :string) (not= nil (reason:find part 1 true)))))

;; Das erzeugte Schema: jede Komponente in der Folge, jede Vorgabe gültig und unverändert.
(check "Schemafassung" (and (= schema.version 1) (= cv.schema-version 1)))
(var components 0)
(each [_ name (ipairs (cv.component-names))]
  (set components (+ components 1))
  (let [component (cv.component name)]
    (check (.. name ": Schema vorhanden") (and component (= component.name name)
                                                (if component.free (= (length component.fields) 0)
                                                    (> (length component.fields) 0))))
    (each [_ field (ipairs component.fields)]
      (check (.. name "." field.name ": über field-of erreichbar") (= (cv.field-of name field.name) field))
      (when (not= field.default nil)
        (let [[value reason] (result cv.check-value field field.default)]
          (check (.. name "." field.name ": Vorgabe gültig (" (tostring reason) ")") (same? value field.default)))))))
(var listed 0)
(each [_ _ (pairs schema.components)] (set listed (+ listed 1)))
(check "order nennt jede Komponente genau einmal" (and (> components 10) (= components listed)))
(check "unbekannte Komponente und unbekanntes Feld" (and (= (cv.component :hull) nil) (= (cv.field-of :body :volume) nil)
                                                         (= (cv.field-of :hull :mass) nil)))

;; Ergänzen um Vorgaben: Pflichtfelder bleiben offen, alles andere hat danach seine Vorgabe, als Kopie.
(each [_ name (ipairs (cv.component-names))]
  (let [full (cv.complete name {})
        (_ problems) (cv.check-component name full)
        required []]
    (each [_ field (ipairs (. (cv.component name) :fields))]
      (when field.required (table.insert required (.. name "." field.name " fehlt (Pflicht)")))
      (check (.. name "." field.name ": ergänzt mit der Vorgabe") (same? (. full field.name) field.default)))
    (check (.. name ": ergänzt ist gültig bis auf die Pflichtfelder") (same? problems required))))
(let [moved (cv.complete :transform {:position [1 2 3]})]
  (tset moved.scale 1 5)
  (check "Vorgaben sind Kopien" (= (. (cv.field-of :transform :scale) :default 1) 1))
  (check "gegebene Werte bleiben" (same? moved.position [1 2 3]))
  (check "rotation ergänzt" (same? moved.rotation [0 0 0])))
(let [given [4 5 6]
      full (cv.complete :transform {:position given :unknown 1})]
  (check "gegebene Tabellen werden kopiert" (and (same? full.position given) (not= full.position given)))
  (check "unbekannte Felder fallen beim Ergänzen weg" (= full.unknown nil)))
(check "complete für eine unbekannte Komponente" (= (cv.complete :hull {}) nil))

;; Prüfen einer Komponente: gültige Felder, Meldungen in fester Folge, Ungültiges nicht übernommen.
(let [(clean problems) (cv.check-component :body {:kind "dynamic" :mass -2 :volume 3 :tint 1 :bounce 0.2})]
  (check "gültige Felder übernommen" (same? clean {:kind "dynamic" :bounce 0.2}))
  (check "Meldungen: Felder in Schemafolge, Unbekanntes nach Namen"
         (same? problems ["body.mass: -2 liegt unter 0" "body: Feld tint gibt es nicht" "body: Feld volume gibt es nicht"])))
(let [(_ problems) (cv.check-component :body {})]
  (check "Pflichtfeld fehlt" (same? problems ["body.kind fehlt (Pflicht)"])))
(let [(clean problems) (cv.check-component :hull {:a 1})]
  (check "unbekannte Komponente" (and (= clean nil) (same? problems ["Komponente hull gibt es nicht"]))))
;; Dieselbe Tabelle, in anderer Folge gefüllt, ergibt dieselben Meldungen.
(let [a {}
      b {}]
  (each [_ key (ipairs [:zz :aa :mm :kind])] (tset a key "x"))
  (each [_ key (ipairs [:kind :mm :aa :zz])] (tset b key "x"))
  (let [(_ pa) (cv.check-component :body a)
        (_ pb) (cv.check-component :body b)]
    (check "Meldungen unabhängig von der Folge des Füllens" (and (same? pa pb) (= (length pa) 4)))))

;; Feldarten einzeln.
(let [mass (cv.field-of :body :mass)
      seed (cv.field-of :scatter :seed)
      visible (cv.field-of :look :visible)
      billboard (cv.field-of :look :billboard)
      lod (cv.field-of :model :lod)
      fov (cv.field-of :camera :fov)
      position (cv.field-of :transform :position)
      color (cv.field-of :light :color)
      model (cv.field-of :model :path)
      texture (cv.field-of :terrain :texture)
      scene (cv.field-of :scene :path)
      ground (cv.field-of :scatter :ground)
      surface (cv.field-of :body :surface)]
  (check "Zahl" (and (= (cv.check-value mass 12) 12) (fails? "keine Zahl" cv.check-value mass "12")
                     (fails? "keine Zahl" cv.check-value mass (/ 0 0)) (fails? "keine Zahl" cv.check-value mass math.huge)))
  (check "Ganzzahl" (and (= (cv.check-value seed -3) -3) (fails? "keine ganze Zahl" cv.check-value seed 2.5)))
  (check "Wahrheitswert" (and (= (cv.check-value visible false) false) (fails? "kein Wahrheitswert" cv.check-value visible "false")))
  (check "Wort, ältere Schreibweise" (and (= (cv.check-value billboard "full") "full")
                                          (= (cv.check-value billboard "true") "upright")
                                          (fails? "keins von none, upright, full" cv.check-value billboard "flat")))
  (check "Wort oder Zahl" (and (= (cv.check-value lod "false") "none") (= (cv.check-value lod 2) 2)
                               (fails? "liegt unter 0" cv.check-value lod -1) (fails? "keins von" cv.check-value lod "fast")))
  (check "Winkel mit Grenzen" (and (= (cv.check-value fov 60) 60) (fails? "liegt über 179" cv.check-value fov 200)))
  (check "Vektor" (and (same? (cv.check-value position [1 0 -2]) [1 0 -2])
                       (fails? "drei Zahlen" cv.check-value position [1 2])
                       (fails? "drei Zahlen" cv.check-value position [1 2 "3"])))
  (let [given [0.5 0.5 0.5]]
    (check "Vektor als neue Liste" (not= (cv.check-value color given) given)))
  (check "Farbe" (and (same? (cv.check-value color [1 0.8 0.6]) [1 0.8 0.6])
                      (fails? "mindestens 0" cv.check-value color [-0.1 0 0])))
  (check "Asset mit Knoten" (and (= (cv.check-value model "a.glb#Gate") "a.glb#Gate")
                                 (fails? "nicht leer" cv.check-value model "a.glb#")
                                 (fails? "nicht leer" cv.check-value model "#Gate")
                                 (fails? "leerer Pfad" cv.check-value model "")))
  (check "Asset ohne Knoten" (and (= (cv.check-value texture "") "")
                                  (fails? "erlaubt keinen" cv.check-value texture "b.glb#x")
                                  (fails? "leerer Pfad" cv.check-value scene "")))
  (let [(path node) (cv.asset-parts "levels/yard.glb#Gate_North")
        (plain none) (cv.asset-parts "levels/yard.glb")]
    (check "Asset zerlegen" (and (= path "levels/yard.glb") (= node "Gate_North") (= plain "levels/yard.glb") (= none nil))))
  (check "Verweis auf Entity" (and (= (cv.check-value ground "7c2e91a04b3f") "7c2e91a04b3f")
                                   (= (cv.check-value ground "@Boden") "@Boden")
                                   (fails? "kein Text" cv.check-value ground 7)))
  (check "Text" (and (= (cv.check-value surface "Holz") "Holz") (fails? "kein Text" cv.check-value surface 3)))
  (check "fehlender Wert" (fails? "fehlt" cv.check-value mass nil))
  ;; Aus Text, wie Eigenschaften und Szenendateien Werte tragen.
  (check "Zahl aus Text" (and (= (cv.from-text mass "12") 12) (= (cv.from-text mass "0.5000000") 0.5)
                              (fails? "keine Zahl" cv.from-text mass "zwölf") (fails? "kein Text" cv.from-text mass 12)))
  (check "Ganzzahl aus Text" (and (= (cv.from-text seed "7") 7) (fails? "keine ganze Zahl" cv.from-text seed "7.5")))
  (check "Wahrheitswert aus Text" (and (= (cv.from-text visible "true") true) (= (cv.from-text visible "false") false)
                                       (fails? "weder true noch false" cv.from-text visible "ja")))
  (check "Wort aus Text" (and (= (cv.from-text billboard "true") "upright") (= (cv.from-text lod "1.5") 1.5)
                              (= (cv.from-text lod "auto") "auto")))
  (check "Vektor aus Text" (and (same? (cv.from-text position "1,0,-2") [1 0 -2])
                                (fails? "drei Zahlen mit Komma" cv.from-text position "1,0")
                                (fails? "drei Zahlen mit Komma" cv.from-text position "1,0,2,3")
                                (fails? "drei Zahlen mit Komma" cv.from-text position "a,b,c")
                                (fails? "mindestens 0" cv.from-text color "-1,0,0")))
  (check "Pfad aus Text" (= (cv.from-text model "models/crate.glb") "models/crate.glb")))

;; Geordnete Listen von Datensätzen (wie die Formen eines SDF-Levels), an einem erfundenen Feld.
(let [forms {:name "forms" :type :list :max_items 3
             :fields [{:name "kind" :type :enum :choices [:box :sphere] :default :box}
                      {:name "size" :type :vector3 :min 0 :default [1 1 1]}
                      {:name "material" :type :text :required true}]}
      good [{:material "Stein"} {:kind "sphere" :size [2 2 2] :material "Holz"}]]
  (check "Liste gültig, Datensätze in Folge" (same? (cv.check-value forms good) good))
  (check "Liste zu lang" (fails? "höchstens 3" cv.check-value forms [{:material "a"} {:material "b"} {:material "c"}
                                                                     {:material "d"}]))
  (check "Datensatz mit falschem Feld" (fails? "forms[2].kind: 'cone' ist keins von box, sphere" cv.check-value forms
                                               [{:material "a"} {:kind "cone" :material "b"}]))
  (check "Datensatz ohne Pflichtfeld" (fails? "forms[1].material fehlt (Pflicht)" cv.check-value forms [{}]))
  (check "Datensatz mit unbekanntem Feld" (fails? "forms[1]: Feld radius gibt es nicht" cv.check-value forms
                                                  [{:material "a" :radius 1}]))
  (check "kein Datensatz" (fails? "forms[1] ist kein Datensatz" cv.check-value forms ["box"]))
  (check "keine Liste" (fails? "keine Liste" cv.check-value forms "box"))
  (check "leere Liste" (same? (cv.check-value forms []) []))
  (check "Liste nicht als Text" (fails? "einzelnen Text" cv.from-text forms "box"))
  (let [full (cv.complete-record forms.fields {:material "Stein"})]
    (check "Datensatz ergänzt" (same? full {:kind "box" :size [1 1 1] :material "Stein"}))))

;; Lichtebenen (items layer) an den echten Feldern light.layers und model.light-layers.
(let [layers (cv.field-of "light" "layers")
      own (cv.field-of "model" "light-layers")]
  (check "Lichtebenen aus Text" (and (same? (cv.from-text layers "2,3") ["2" "3"]) (same? (cv.from-text own "8") ["8"])))
  (check "Lichtebene außerhalb 1 bis 8" (and (fails? "keine Lichtebene" cv.from-text layers "9")
                                            (fails? "keine Lichtebene" cv.from-text own "0")
                                            (fails? "kein Text" cv.check-value layers [2])))
  (check "Lichtebene doppelt" (fails? "Lichtebene 2 steht doppelt" cv.from-text layers "2,2")))

;; Eigenschaften der glb-Knoten: wohin sie gehören.
(check "Eigenschaft zu Feld" (same? (cv.property-fields "mass") [{:component "body" :field "mass"}]))
(check "Kennzeichen mit Feld" (same? (cv.property-fields "body") [{:component "body" :field "kind"}]))
(check "Kennzeichen ohne Feld" (same? (cv.property-fields "reflection-probe") [{:component "reflection-probe" :marker true}]))
(check "eine Eigenschaft, mehrere Komponenten"
       (same? (cv.property-fields "far") [{:component "decal" :field "far"} {:component "scatter" :field "far"}
                                          {:component "scatter-kind" :field "far"}]))
(check "reserviert und unbekannt" (and (cv.reserved? "type") (not (cv.reserved? "mass")) (= (cv.property-fields "type") nil)
                                       (= (cv.property-fields "colour") nil)))

;; Ganze Komponenten aus Text.
(let [(clean problems) (cv.from-texts :body {:kind "dynamic" :mass "zwölf" :shape "box" :volume "1"})]
  (check "aus Text: gültige Felder" (same? clean {:kind "dynamic" :shape "box"}))
  (check "aus Text: Meldungen" (same? problems ["body.mass: 'zwölf' ist keine Zahl" "body: Feld volume gibt es nicht"])))
(let [(_ problems) (cv.from-texts :body {:kind "rocket"})]
  (check "aus Text: ungültiges Pflichtfeld einmal gemeldet"
         (and (= (length problems) 1) (not= nil (: (. problems 1) :find "body.kind: 'rocket' ist keins von" 1 true)))))
(let [(clean problems) (cv.from-texts :transform {:position "1,2,3" :rotation "0,90,0"})]
  (check "aus Text: Lage" (and (same? clean {:position [1 2 3] :rotation [0 90 0]}) (= (length problems) 0))))
(let [(clean problems) (cv.from-texts :hull {})]
  (check "aus Text: unbekannte Komponente" (and (= clean nil) (= (length problems) 1))))

;; Gleichmäßige Größe als eine Zahl (nur bei Feldern mit uniform), freie Felder (extras).
(let [scale (cv.field-of :transform :scale)
      position (cv.field-of :transform :position)]
  (check "uniform: eine Zahl gilt für alle drei" (and (same? (cv.check-value scale 0.6) [0.6 0.6 0.6])
                                                    (same? (cv.from-text scale "0.6") [0.6 0.6 0.6])
                                                    (same? (cv.from-text scale "1,2,3") [1 2 3])))
  (check "ohne uniform keine einzelne Zahl" (and (fails? "drei Zahlen" cv.check-value position 0.6)
                                                 (fails? "sind nicht drei Zahlen mit Komma" cv.from-text position "0.6")))
  (check "uniform: Fehler nennt beide Formen" (fails? "ist weder eine Zahl noch drei Zahlen mit Komma" cv.from-text scale "x")))
(let [(clean problems) (cv.check-component :extras {:target "Kurs 1" :body "dynamic" :type "Crate" :width 3 "1a" "x"})]
  (check "extras: freie Felder als Text" (and (cv.free? :extras) (not (cv.free? :body)) (same? clean {:target "Kurs 1"})))
  (check "extras: Meldungen nach Namen" (same? problems ["extras: 1a ist kein Name eines Felds"
                                                         "extras: body liest die Komponente body (dort angeben)"
                                                         "extras: type bindet die Spielkomponente (dort als Komponente angeben)"
                                                         "extras.width: 3 ist kein Text"])))
(let [(clean problems) (cv.from-texts :extras {:goal "Tor" :cast_shadow "false"})]
  (check "extras aus Text: Unterstrich gilt wie Bindestrich" (and (same? clean {:goal "Tor"})
                                                                 (same? problems ["extras: cast-shadow liest die Komponente look (dort angeben)"]))))
(check "extras ergänzt nichts, kopiert" (let [given {:a "1"} full (cv.complete :extras given)] (and (same? full given) (not= full given))))

;; Angaben für den Editor.
(check "Anzeigename: model heißt Modell, eine Spielkomponente behält ihren Namen"
       (and (= (cv.label :model) "Modell") (= (cv.label "Player") "Player")))
(check "Symbol und Rang: camera vor light vor model, look ohne Rang"
       (and (= (cv.icon :camera) "camera") (< (cv.rank :camera) (cv.rank :light)) (< (cv.rank :light) (cv.rank :model))
            (= (cv.rank :look) nil) (= (cv.icon "Player") nil)))
(check "Pflicht: nur transform" (and (cv.required? :transform) (not (cv.required? :model)) (not (cv.required? "Player"))))
(check "Abhängigkeiten: body braucht model, touch braucht transform, parent nichts"
       (and (same? (cv.requires :body) ["transform" "model"]) (same? (cv.requires :touch) ["transform"])
            (same? (cv.requires :parent) []) (same? (cv.requires "Player") [])))
(check "verborgen: nur editor" (and (cv.hidden? :editor) (not (cv.hidden? :model))))
(each [_ name (ipairs (cv.component-names))]
  (let [entry (cv.component name)]
    (check (.. name ": Anzeigename und Symbol gesetzt") (and (> (length (cv.label name)) 0) (cv.icon name)))
    (each [_ other (ipairs (cv.requires name))]
      (check (.. name ": Abhängigkeit " other " ist eine Komponente") (cv.component other)))))
(let [(clean problems) (cv.check-component :editor {:icon "figure"})]
  (check "editor: icon ist Text" (and (same? clean {:icon "figure"}) (same? problems []))))

(if (= failures 0)
    (print (.. "component_values_check: alle " checks " Prüfungen bestanden"))
    (do
      (print (.. "component_values_check: " failures " von " checks " Prüfungen gescheitert"))
      (os.exit 1)))
