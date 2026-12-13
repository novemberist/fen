;; Benannte Materialparameter: gebaute Lage, eigene Werte je Entity und Umzug bei reapply.
;; materials gibt beim Laden den aktuellen Modellzustand und die Leser für die Materialteile herein.
(local mt (require :material_text))
(local graph-compiler (require :material_graph))
(var deps nil)

(var layouts nil)

(fn link [given]
  (set deps given)
  ;; Die Lage gilt für die Lebenszeit der ladenden Materialschicht, auch bei erneutem require nach F5.
  (set layouts {}))

(fn forget-layouts [model]
  (if model (tset layouts model nil)
      (each [key (pairs layouts)] (tset layouts key nil))))

(fn built-compiled [model name]
  "Die am Modell gebaute Übersetzung bestimmt Namen und Lage der Vierer."
  (or (?. deps.state.programs (deps.model-key model) name :compiled) false))

(fn matching-program? [program compiled]
  (and program compiled (or (= program.compiled compiled) (= program.signature (deps.program-signature compiled)))))

(fn program-defaults [program compiled]
  (if (matching-program? program compiled) compiled (or (?. program :compiled) false)))

(fn params-of [model]
  "Die Parameter der Materialien eines geladenen Modells: je Teil, dessen gebautes Programm Parameter liest,
  {:part :material :params [{:name :kind :index :default :value}]} (material_graph param-list). Die Lage der Vierer
  ist die des Programms, das am Modell gebaut ist (built-compiled), nicht die der neuesten Datei: Sonst setzte die
  Komponente param nach einem gescheiterten Neuaufbau, im Paket oder an einem nicht neu gebauten Modell die Vierer
  nach der neuen Lage, das alte Programm läse sie an der alten."
  (let [result []
        place (deps.place-of model)]
    (each [_ entry (ipairs (if place (deps.part-entries-of place) []))]
      (let [built (built-compiled place.name entry.material)]
        (when (and built built.program built.param-list)
          (table.insert result {:part entry.part :material entry.material :params built.param-list}))))
    result))

;; Schalter: Ihre Stellung gilt je Material und Programm; eine Entity kann sie nicht umlegen (eine Stellung ist
;; ein anderes Programm, wie StaticSwitchParameter in Unreal nur in der Material Instance).
(local SWITCH-NOTE "Schalter gilt je Material; eine Instanz legt ihn um")

(fn unread-name [model name]
  "Ob ein Material eines Teils des Modells den Namen kennt, ohne dass ein Parameter ihn liest: :switch (ein Schalter,
  Meldung statt „unbekannt“), :dead (nur Knoten eines toten Zweigs: schweigen wie die Zeile param der Datei; Unreal
  behält Werte ausgeblendeter Parameter einer Instanz) oder nil."
  (let [place (deps.place-of model)
        found {}]
    ;; Alle Teile: Ein Schalter in einem späteren Teil geht einem toten Namen in einem früheren vor.
    (each [_ entry (ipairs (if place (deps.part-entries-of place) []))]
      (let [document entry.document
            compiled (and document (not (mt.output-off? document)) (graph-compiler.has-graph? document)
                          (deps.compiled-of document entry.link))
            built (built-compiled place.name entry.material)
            from (if (and built built.switches) built compiled)
            has (fn [list] (accumulate [hit false _ known (ipairs (or list [])) &until hit] (= known name)))]
        ;; Nur wirksame Teile: Material mit Graph und angeschlossener Oberfläche.
        (when (and compiled from)
          (when (accumulate [hit false _ param (ipairs (or (and built built.program built.param-list) []))
                             &until hit] (= param.name name))
            (set found.read true))
          (when (has from.switches) (set found.switch true))
          (when (has from.quiet) (set found.dead true)))))
    ;; Rangfolge: ein Teil, dessen Parameter den Namen liest, vor :switch, :switch vor :dead, sonst nil.
    (if found.read nil found.switch :switch found.dead :dead nil)))

;; Umziehen eigener Werte nach Namen

(fn layout-map [model]
  "Die gebaute Lage eines Modells je Teil: {:names {Name param} :quads {Vierer param}} (params-of)."
  (collect [_ part (ipairs (params-of model))]
    part.part {:names (collect [_ param (ipairs part.params)] param.name param)
               :quads (collect [_ param (ipairs part.params)] param.index param)}))

(fn layout-text [map]
  "Die Lage als Text in fester Folge (Teil, Name@Vierer:Art), zum Vergleich vor und nach reapply."
  (let [parts (icollect [part (pairs map)] part)]
    (table.sort parts)
    (table.concat
     (icollect [_ part (ipairs parts)]
       (let [names (icollect [name param (pairs (. map part :names))] (.. name "@" param.index ":" param.kind))]
         (table.sort names)
         (.. part " " (table.concat names ","))))
     "|")))

(fn move-own-params [entity old new]
  "Zieht die eigenen Vierer einer Entity von der alten Lage old in die neue new um, nach Namen: Ein Vierer, den
  die alte Lage einem Namen gibt, geht an den Vierer dieses Namens in der neuen (gleiche Art), sonst fällt er fort
  (Name entfernt oder Art geändert). Vierer ohne Namen in der alten Lage (handgeschriebene Programme, Teile ohne
  Graph) bleiben, wo sie sind, außer ein umgezogener Name belegt ihren Platz."
  (let [engine deps.state.engine
        own (engine.entity-material-params entity)
        result []
        taken {}]
    (each [_ [part index x y z w] (ipairs own)]
      (let [named (?. old part :quads index)
            target (and named (?. new part :names named.name))]
        (when (and target (= target.kind named.kind))
          (tset taken (.. part ":" target.index) true)
          (table.insert result [part target.index x y z w]))))
    (each [_ [part index x y z w] (ipairs own)]
      (when (and (not (?. old part :quads index)) (not (. taken (.. part ":" index))))
        (table.insert result [part index x y z w])))
    (engine.clear-entity-material-params entity)
    (each [_ [part index x y z w] (ipairs result)]
      (engine.set-entity-material-params entity part index x y z w))))

(fn move-all-own-params [moved]
  "Nach reapply: jede lebende Entity mit eigenen Parametern, deren Modell (Schlüssel model-key) in moved steht
  ([alte neue] Lage), zieht ihre Werte nach Namen um. Ohne das blieben Werte aus set-param oder der Komponente param
  auf dem alten Vierer, und ein neuer Name davor bekäme sie (etwa ein eingefügtes alpha die Werte von hell)."
  (let [engine deps.state.engine
        handles (engine.raw.engine_entity_handles)
        keys {}]
    (for [place 0 (- (engine.entity-capacity) 1)]
      (let [entity (. handles place)]
        (when (>= entity 0)
          (let [model (engine.entity-model entity)]
            (when model
              (when (= nil (. keys model)) (tset keys model (deps.model-key model)))
              (let [pair (. moved (. keys model))]
                (when (and pair (> (length (engine.entity-material-params entity)) 0))
                  (move-own-params entity (. pair 1) (. pair 2)))))))))))

;;; Parameter je Entity

(fn param-quad [kind text]
  "Der Vierer eines Werts der Komponente param (Text oder Zahl); nil, wenn er nicht passt (material_graph.param-quad)."
  (graph-compiler.param-quad kind (if (= (type text) :string) (mt.typed text) text)))

(fn set-entity-params [entity model given origin skip]
  "Setzt die Werte der Komponente param (Name → Text) an den Teilen der Entity, deren Material den Parameter kennt
  (set-entity-material-params, je Teil und Vierer). Ein Name, den kein Material des Modells kennt, und ein Wert, der
  nicht passt, sind je eine Meldung (origin nennt die Stelle). skip (optional): Menge Teil:Name, die nicht gesetzt
  werden (settle-params nach verschobener Lage: Dort stehen die umgezogenen Werte schon). Liefert die Zahl der
  gesetzten Vierer."
  (let [engine deps.state.engine
        known {}]
    (var count 0)
    (each [_ part (ipairs (params-of model))]
      (each [_ param (ipairs part.params)]
        (let [text (. given param.name)]
          (when (not= text nil) (tset known param.name true))
          (when (and (not= text nil) (not (and skip (. skip (.. part.part ":" param.name)))))
            (let [quad (param-quad param.kind text)]
              (if quad
                  (when (engine.set-entity-material-params entity part.part param.index
                                                           (. quad 1) (. quad 2) (. quad 3) (. quad 4))
                    (set count (+ count 1)))
                  (deps.tell (.. (or origin model) ": param." param.name "=" (tostring text) ": erwartet "
                            (if (= param.kind :color) "eine Zahl oder drei Zahlen" "eine Zahl")))))))))
    (each [_ name (ipairs (let [names (icollect [key (pairs given)] key)] (table.sort names) names))]
      (when (not (. known name))
        (case (unread-name model name)
          :dead nil
          :switch (deps.tell (.. (or origin model) ": param." name ": " SWITCH-NOTE))
          _ (deps.tell (.. (or origin model) ": param." name ": kein Material von " model " kennt diesen Parameter")))))
    count))

;;; Parameter nach Namen

;; Größter endlicher Float32-Wert: Darüber weist die Engine ab, hier vorher und für alle Teile zugleich.
(local FLOAT32_MOST 3.4028234663852886e38)

(fn layout-of [model]
  "Die Lage der Parameter eines geladenen Modells für die Namens-API: {:parts (params-of) :names {Name
  [{:part :material :param}]}}. Zwischengespeichert je Modellname, solange das Modell geladen ist; apply-rules,
  renew-programs, reapply und F6 verwerfen den betroffenen Stand. So darf set-param jedes Bild laufen
  (wie set_shader_parameter in Godot oder SetFloat in Unity)."
  (or (. layouts model)
      (let [parts (params-of model)
            names {}]
        (each [_ part (ipairs parts)]
          (each [_ param (ipairs part.params)]
            (when (not (. names param.name)) (tset names param.name []))
            (table.insert (. names param.name) {:part part.part :material part.material : param})))
        (let [layout {: parts : names}]
          (when (deps.state.engine.model-valid? model) (tset layouts model layout))
          layout))))

(fn param-places [model name]
  "Alle Stellen eines geladenen Modells, deren gebautes Programm den Parameter name liest:
  [{:part :material :param}] (layout-of); die Lage (index, Art, Vorgabe) ist die des gebauten Programms."
  (or (. (layout-of model) :names name) []))

(fn finite-value? [value]
  "Zahl oder Folge von Zahlen ohne NaN, Unendlich und Werte jenseits von Float32; anderes prüft param-quad."
  (let [finite (fn [v] (or (not= (type v) :number) (and (= v v) (<= (math.abs v) FLOAT32_MOST))))]
    (if (= (type value) :table)
        (accumulate [all true _ v (ipairs value) &until (not all)] (finite v))
        (finite value))))

(fn no-such-name [model name]
  (case (unread-name model name)
    :dead nil
    :switch (deps.tell (.. model ": param." name ": " SWITCH-NOTE))
    _ (deps.tell (.. model ": param." name ": kein Material des Modells kennt diesen Parameter"))))

(fn scene-params [entity]
  "Die Werte der Komponente param des Szenenknotens dieser Entity (Name → Text) oder nil."
  (let [scenes (. package.loaded :scenes)]
    (and scenes scenes.entity-params (scenes.entity-params entity))))

(fn set-param [entity name value]
  "Setzt den Parameter name (wie in der .material, über die gebaute Lage der Vierer) an jedem Teil dieser Entity, dessen
  Material ihn kennt, auf value: eine Zahl (bei einem Farbparameter als Grau) oder drei Zahlen für eine Farbe. Andere
  Entities und nicht gesetzte Parameter behalten ihre Werte. Liefert true, wenn mindestens ein Teil gesetzt wurde; eine
  unbekannte Entity, ein unbekannter Name und ein unpassender oder nicht endlicher Wert ändern nichts (false, eine
  Meldung je Text). Die Lage ist je Modell zwischengespeichert: Ein Aufruf je Bild ist gedacht."
  (if (not= (type entity) :number)
      (do (deps.tell "set-param: Entity als Kennung erwartet; nichts gesetzt") false)
      (let [model (deps.state.engine.entity-model entity)]
        (if (not model)
            (do (deps.tell "set-param: unbekannte Entity; nichts gesetzt") false)
            (not= (type name) :string)
            (do (deps.tell "set-param: Name als Text erwartet; nichts gesetzt") false)
            (not (finite-value? value))
            (do (deps.tell (.. model ": param." name ": nur endliche Zahlen im Bereich von Float32; nichts gesetzt")) false)
            (let [places (param-places model name)]
              (if (= 0 (length places))
                  (do (no-such-name model name) false)
                  (let [quads []
                        kinds {}]
                    ;; Erst alle Werte prüfen: Ein unpassender Wert ändert nichts (atomar).
                    (each [_ place (ipairs places)]
                      (let [quad (param-quad place.param.kind value)]
                        (when (not quad) (tset kinds place.param.kind true))
                        (table.insert quads quad)))
                    (if (next kinds)
                        (do (deps.tell (.. model ": param." name ": erwartet "
                                      (if (. kinds :color) "eine Zahl oder drei Zahlen" "eine Zahl"))) false)
                        (let [engine deps.state.engine]
                          (var count 0)
                          (each [index (ipairs places)]
                            (let [place (. places index)
                                  quad (. quads index)]
                              (when (engine.set-entity-material-params entity place.part place.param.index
                                                                       (. quad 1) (. quad 2) (. quad 3) (. quad 4))
                                (set count (+ count 1)))))
                          (> count 0))))))))))

(fn drop-own-quad [entity part index]
  "Nimmt den eigenen Vierer index des Teils zurück; die übrigen eigenen Vierer des Teils bleiben. Die Engine nimmt nur je
  Teil zurück: Die übrigen werden gelesen, der Teil geleert und sie neu gesetzt (dieselben Float32-Werte)."
  (let [engine deps.state.engine
        keep (icollect [_ entry (ipairs (engine.entity-material-params entity))]
               (when (and (= (. entry 1) part) (not= (. entry 2) index)) entry))]
    (engine.clear-entity-material-params entity part)
    (each [_ [_part quad x y z w] (ipairs keep)]
      (engine.set-entity-material-params entity part quad x y z w))))

(fn clear-param [entity name]
  "Nimmt eigene Parameter zurück: ohne name alle dieser Entity, mit name diesen Parameter an jedem Teil, der ihn kennt.
  Danach gilt wieder, was darunter steht: der Wert der Komponente param der Szene, falls ihr Knoten ihn nennt, sonst
  die Materialregel (set-model-param eingeschlossen). Liefert true, wenn der Name in der gebauten Lage vorkommt (auch
  ohne gesetzten Wert), false für eine unbekannte Entity oder einen unbekannten Namen."
  (if (not= (type entity) :number)
      (do (deps.tell "clear-param: Entity als Kennung erwartet; nichts zurückgenommen") false)
      (let [engine deps.state.engine
            model (engine.entity-model entity)]
        (if (not model)
            (do (deps.tell "clear-param: unbekannte Entity; nichts zurückgenommen") false)
            (= name nil)
            (let [ok (engine.clear-entity-material-params entity)
                  given (scene-params entity)]
              (when given (set-entity-params entity model given (.. "Szene, Entity " entity)))
              ok)
            (not= (type name) :string)
            (do (deps.tell "clear-param: Name als Text erwartet; nichts zurückgenommen") false)
            (let [places (param-places model name)]
              (if (= 0 (length places))
                  (do (no-such-name model name) false)
                  (let [given (scene-params entity)
                        value (and given (. given name))]
                    (each [_ place (ipairs places)]
                      (when (engine.entity-material-param entity place.part place.param.index)
                        (drop-own-quad entity place.part place.param.index)))
                    (when (not= value nil)
                      (set-entity-params entity model {name value} (.. "Szene, Entity " entity)))
                    true)))))))

(fn set-model-param [path material name value]
  "Setzt den Parameter name der Materialregel (path, material) auf value (Zahl, bei einer Farbe drei Zahlen), für alle
  Entities ohne eigene Angabe und später geladene (set-model-material-params). Die Lage des Parameters kommt vom
  gebauten Programm des geladenen Modells (layout-of, built-compiled), die Namen aus der .material. Liefert true oder
  false (Modell nicht geladen, Material oder Name unbekannt, Wert unpassend oder nicht endlich; dann ändert sich nichts)."
  (if (or (not= (type path) :string) (not= (type material) :string) (not= (type name) :string))
      (do (deps.tell "set-model-param: Pfad, Material und Name als Text erwartet; nichts gesetzt") false)
      (not (finite-value? value))
      (do (deps.tell (.. path ": param." name ": nur endliche Zahlen im Bereich von Float32; nichts gesetzt")) false)
      (let [place (accumulate [found nil _ at (ipairs (param-places path name)) &until found]
                    (when (= at.material material) at.param))]
        (if (not place)
            (do (deps.tell (.. path ": param." name ": kein geladenes Material " material
                          " mit diesem Parameter (Modell geladen und Programm gebaut?)")) false)
            (let [quad (param-quad place.kind value)]
              (if (not quad)
                  (do (deps.tell (.. path ": param." name ": erwartet "
                                (if (= place.kind :color) "eine Zahl oder drei Zahlen" "eine Zahl"))) false)
                  (deps.state.engine.set-model-material-params path material place.index
                                                          (. quad 1) (. quad 2) (. quad 3) (. quad 4))))))))

{: link : forget-layouts : matching-program? : program-defaults : params-of : layout-map : layout-text : move-all-own-params
 : param-quad : set-entity-params : set-param : clear-param : set-model-param}
