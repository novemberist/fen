;; Szenen: eine Datei beschreibt, was wo steht; instantiate macht daraus Entities und Things.
;;
;;   (local {: instantiate : release : find : each-of : arrive} (require :scenes))
;;   (struct Crystal Thing [entity value])
;;   (method arrive [(c Crystal) node instance] (set-radius c 0.6))    ; läuft, wenn ein Crystal entsteht
;;   (local level (instantiate "assets/scenes/level.glb"))   ; eine Scene
;;   (each-of level Crystal (fn [crystal] ...))
;;   (find level "Start")                                    ; find, each-of, release und look-through sind generische
;;   (release level)                                         ; Funktionen; für Welten gelten dieselben Namen
;;
;; Eine Szene ist reine Beschreibung: eine glTF-Datei aus Blender, deren Objekte über benutzerdefinierte
;; Eigenschaften sagen, was sie im Spiel sind. Einen Baum gibt es zur Laufzeit nicht; alle Knoten werden zu
;; flachen Entities an ihrem Ort in der Welt.
;;
;; Eigenschaften, die instantiate versteht (alle freiwillig):
;;   type     Name eines Structs unter Thing. Daraus entsteht ein Exemplar: Das Feld entity bekommt die Entity, das
;;            Feld name den Namen des Knotens, jedes andere Feld die gleichnamige Eigenschaft. Danach wird die
;;            generische Funktion arrive nach dem Typ gewählt.
;;   scene    Pfad einer weiteren Szenendatei, die an dieser Stelle steht (beliebig tief geschachtelt).
;;   model    Pfad einer Modelldatei statt des Mesh am Knoten, etwa für Modelle mit Bewegungsabläufen.
;;   body     "static" oder "dynamic": fester Körper in der Größe des Modells. shape "box" (Vorgabe), "sphere" oder
;;            "capsule"; dazu mass, bounce, friction, rolling, turning (dreht frei), wind (wie stark der Wind ihn mitnimmt). "mesh": unbeweglich, kollidiert als sein eigenes
;;            Netz (Gelände, Treppen, Gebäude). "guided-mesh": sein eigenes Netz, beweglich ohne Masse wie ein
;;            geführter Quader (Türblätter mit Aussparungen, type = Mover; engine.body-guided-mesh). solid true bei
;;            "mesh": geschlossenes Netz als Festkörper für Platzprüfungen (engine.set-body-solid).
;;   draw-distance  Entfernung von der Kamera, bis zu der das Objekt erscheint (für Größe 1). Gilt für alle Objekte
;;            mit demselben Mesh; gedacht für Kleinteile.
;;   surface  Untergrund des Körpers als Name (Holz, Stein): Die Nummer dazu steht in surfaces (das Spiel kann sie
;;            vorab festlegen, (tset scenes.surfaces "Holz" 1)); ein neuer Name bekommt die nächste freie, eine Zahl
;;            gilt selbst.
;;   walkable-slope  Neigung in Grad, bis zu der Figuren auf dem Körper stehen (steile Treppe), auch wenn ihre eigene
;;            Grenze flacher ist; die Wegfindung führt dann darüber (engine.set-body-walkable-slope).
;;   zone     macht aus dem Objekt eine Zone in seinem Rahmen (zones.fnl): box oder sphere. Mit type ein eigenes
;;            Struct unter Zone; die übrigen Eigenschaften stehen in dessen properties.
;;   radius   Kugelradius für die Berührungsprüfung.
;;   terrain  Pfad einer Höhenkarte: Im Rahmen des Objekts entsteht ein Gelände (terrains.fnl). Dazu texture, tiles,
;;            detail.
;;   Wahrheitswerte (visible, cast_shadow, receives_shadow, attach, occluder, rolling, turning, always) gelten als
;;            Wahrheitswert, als Text "true"/"false" oder als 1/0 (Zahl oder Text); siehe property-flag.
;;   visible  false blendet aus (unsichtbare Wände).
;;   cast_shadow, receives_shadow   false: Das Objekt wirft keinen Schatten oder bekommt keinen (Wasserflächen,
;;              Lichtscheine, Flächen mit eigenem Licht).
;;   sky_model  true: Himmelsmodell (engine.set-sky-model): vor der Szene, als stünde die Kamera in seinem Ursprung.
;;   billboard  "upright" (oder true) dreht das Objekt im Bild immer um die Hochachse der Kamera zu (flache Bäume und
;;            Büsche), "full" ganz zum Auge (Lichtschein), "view" parallel zur Bildebene (Sprite). Seine Vorderseite
;;            ist +z der Engine.
;;   attach   true hängt die Entity an die ihres Elternknotens.
;; Für Szenen ohne Eigenschaften (aus anderen Werkzeugen): (instantiate pfad {:body "mesh"}) gibt jedem Objekt ohne
;; eigene Angabe diesen Körper.
;; Detailstufen: Heißt ein Mesh wie ein anderes mit der Endung _lod1 (oder _lod2, _lod3), ist es dessen vereinfachte
;; Fassung für die Ferne. Das Objekt, das es trägt, wird nicht aufgestellt; es muss nur in der Datei sein, irgendwo.
;; Gewechselt wird beim 15-Fachen der halben Raumdiagonale des feinen Mesh, je Stufe dreimal weiter; die Eigenschaft
;; distance am tragenden Objekt setzt die Entfernung selbst.
;; Automatische Detailstufen: Ohne Zutun in Blender rechnet die Engine beim Laden bis zu drei vereinfachte Fassungen
;; eines Netzes und wechselt mit der Entfernung auf sie. Vorgabe ist aus. Die Eigenschaft lod am Objekt schaltet
;; sie für sein Mesh ein ("auto"), aus ("none") oder ein mit eigener Schwelle in Bildpunkten (eine Zahl; die
;; allgemeine ist 1); (instantiate pfad {:lod "auto"}) gilt für alle Objekte ohne eigene Angabe. Ein Mesh mit
;; Stufen von Hand (_lod1) behält diese.
;; Indirektes Licht: Liegt neben der Szenendatei eine gleichnamige .probes-Datei, wird sie mitgeladen. Das Objekt
;; mit der Eigenschaft probes, das in Blender das Gitter der Messpunkte begrenzt, wird nicht aufgestellt; ohne Datei
;; entsteht aus ihm ein leeres Gitter für Licht, das zur Laufzeit gerechnet wird (engine.set-dynamic-light). Alles
;; Sichtbare, das stillsteht, trägt sich dafür als feste Geometrie ein.
;; Lichter der Datei werden zu Sonne und Punktlichtern, ihre Kamera zur Kamera (abschaltbar über options).
;;
;; Neuladen im laufenden Spiel: Ändert sich die Datei einer aufgestellten Szene (F6, oder von selbst mit
;; --watch-assets), wird die Szene abgeräumt und neu aufgestellt. Das Exemplar bleibt dieselbe Tabelle; was das
;; Spiel seit dem Aufstellen verändert hat, ist danach wieder auf dem Stand der Datei. Wer sich Things aus der
;; Szene gemerkt hat, holt sie in on-reload neu:
;;   (instantiate "level.glb" {:on-reload (fn [level models] (set state.cart (find level "Karren")))})
;;
;; Die Knoten kommen aus engine.scene-nodes als schlichte Tabellen. Eine andere Quelle, die solche Tabellen
;; liefert (ein eigenes Format, ein Editor), kann instantiate-nodes genauso benutzen.
;;
;; Szenendateien als Text (Endung .scene; Format: scene_text.fnl): instantiate,
;; preload-scene und worlds.world nehmen sie wie eine glb. Ihre Entitäten mit Komponenten und die Knoten der glb unter
;; import (ergänzt mit entity @Knoten, herausgenommen mit remove @Knoten) werden zu denselben Knotentabellen
;; (scene_nodes.fnl). by-id des Exemplars führt von der Kennung der Datei (zwölf Hexziffern oder ein lesbares Wort wie
;; spieler, oder @Knoten) zu demselben wie find: Thing, sonst Entity, sonst der Knoten. Die Komponente environment
;; einer Entity setzt Einstellungen der ganzen Szene (Hintergrund, Umgebungslicht, Himmel, Dunst, Belichtung), extras
;; freie Eigenschaften in node.properties. F6 liest auch geänderte Szenendateien neu.
;;
;; Kennungen über Läufe: Die Kennung einer Szenendatei bleibt, wenn sich der Name ändert oder die Datei umsortiert
;; wird. F6, Spielstände (snapshots.fnl) und das Gedächtnis der Welten erkennen Objekte einer Szenendatei deshalb an
;; ihr (stable-key), Knoten ohne Kennung (glb allein) am Namen.
;;   (id-of level thing)                 ; Kennung eines Objekts (Thing oder Entity) oder nil
;;   (name-entity level entity "kugel-1") ; eine Entity des Skripts bekommt eine Kennung in dieser Szene: by-id findet
;;                                        ; sie, der Spielstand der Szene nimmt sie mit
;;
;; Vorlagen: Ein Block mit prefab prefabs/lampe.scene stellt die Vorlage an seiner Lage auf; seine Zeilen
;; und override überschreiben Felder, remove nimmt Teile heraus (scene_nodes.fnl). Danach gibt es nur Entitäten mit
;; Kennungen wie lampe-1 und lampe-1/licht; F6 an der Vorlage führt alle Exemplare nach, überschriebene Felder bleiben.
;;   (instances-of level "prefabs/lampe.scene")  ; die Exemplare dieser Vorlage, wie by-id sie liefert
;;
;; Dokumente (documents.fnl): Eine Szenendatei als Dokument ändert man nur über Befehle, mit Rückgängig und
;; Wiederholen; follow-documents bringt die aufgestellte Szene auf den Stand ihrer Dokumente, nur die geänderten Entitäten.
;;   (local doc (open-document "scenes/yard.scene"))
;;   (documents.run doc {:do :set-field :entity "kiste" :component :transform :field :position :value [1 0 2]})
;;   (follow-documents level)                     ; die Kiste steht an der neuen Lage, sonst bleibt alles
(import-macros {: generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local model-rules (require :model_rules))
(local model-files (require :model_files))
(local things (require :things))
(local tags (require :tags))
(local types (require :types))
(local {: sorted-keys} (require :keys))
(local animation-graphs (require :animation_graphs))
(local {: clear-areas : terrain-nodes : decal-nodes : zone-nodes : scatter-nodes : ladder-nodes}
       (require :areas))
(local scene-text (require :scene_text))
(local ct (require :component_types))
(local scripted (require :entity_scripts))
(local audio (require :entity_audio))
(local entity-effects (require :entity_effects))
(local scene-navigation (require :scene_navigation))
(local {: stable-key : node-label} (require :scene_nodes))
(local bindings (require :scene_bindings))
(local model-bounds (require :model_bounds))
;; Szenendateien als Text, Meldungen des Lesers und das Folgen der Dokumente (scene_sources.fnl).
(local sources (require :scene_sources))
;; Dokumentmodell: Szenendateien als Dokument mit Befehlen; das Modul meldet das Format :scene an.
(local documents (require :documents))
(require :scene_document)

;; Umrechnung der Lichtstärken aus Blender (als Rohwerte exportiert) in die Einheiten der Engine.
(local sun-factor (/ 1 math.pi))
(local point-factor (/ 1 (* 4 math.pi math.pi)))

;; Die aufgestellten Szenen (nur die obersten, nicht die geschachtelten); überlebt F5.
(local live (or (rawget _G :__engine-live-scenes)
                (let [fresh []]
                  (rawset _G :__engine-live-scenes fresh)
                  fresh)))

;; Die öffentliche Liste instance.lights behält ihre Plätze. Die dazugehörigen Identitäten überleben F5.
(local light-identities
  (or (rawget _G :__engine-scene-light-identities)
      (let [fresh (setmetatable {} {:__mode "k"})]
        (rawset _G :__engine-scene-light-identities fresh)
        fresh)))

(fn own-light? [instance id expected]
  (let [known (. light-identities instance.lights)
        identity (or expected (and known (. known id)))]
    (or (not identity) (= identity (engine.light-identity id)))))

(fn remove-scene-light [instance id expected]
  (let [known (. light-identities instance.lights)]
    (when (or (not expected) (and known (= expected (. known id))))
      (when (own-light? instance id expected) (engine.remove-light id))
      (when known (tset known id nil))
      true)))

(engine.on-clear :scenes (fn [] (engine.empty-table live)))

(generic arrive [thing node instance])

;; Eine aufgestellte Szene: was sie angelegt hat (entities, lights, geschachtelte Szenen in children),
;; ihre Knoten, ihre Kamera, das Verzeichnis nach Namen und woher sie kam.
(mutable-struct Scene [nodes entities lights children by-name camera path options sources probes reflection-probes greenery
                       decals terrains ladders zones by-id environment ids named]
  "Legt eine aufgestellte Szene mit ihren Entities, Lichtern, Knoten und Verzeichnissen an. Gewöhnlich stellt
  instantiate sie auf.")

(fn empty-scene []
  (Scene nil [] [] [] {} nil nil nil nil false false [] [] [] [] [] {} nil {} {}))

;; Was Szenen und andere Schichten gemeinsam anbieten (worlds.fnl ergänzt Methoden für Welten): unter einem Namen
;; finden und abräumen.
(generic find [where & rest])
(generic release [what])
(generic each-of [where & rest])
(generic look-through [scene])
(method arrive [thing node instance]
  "Wird für jedes Thing einer Szene gerufen, sobald die ganze Szene steht. Methoden je Typ richten es ein; node
  ist sein Knoten, instance die Szene. Die Vorgabe tut nichts."
  nil)

;; Meldungen, die sich je Knoten und Neuladen wiederholen würden, einmal je Anlass (Ausgabe eines Laufs: unter
;; 40 Zeilen).
(local reported {})
(fn report-once [key text]
  (when (not (. reported key))
    (tset reported key true)
    (print text)))

(fn property-flag [value]
  "Wahrheitswert einer Eigenschaft: true, false oder nil (fehlt oder ist kein Wahrheitswert). Aus glTF kommen
  Eigenschaften als Text (Wahrheitswerte als \"true\" und \"false\", Zahlen ausgeschrieben), aus anderen Quellen
  (instantiate-nodes) auch als Wahrheitswert oder Zahl; 1 und 0 gelten in jeder Form wie true und false."
  (if (or (= value true) (= value "true")) true
      (or (= value false) (= value "false")) false
      (let [number (tonumber value)]
        (if (= number 1) true
            (= number 0) false
            nil))))

(fn typed-value [text]
  "Eigenschaften kommen als Text: Zahlen und Wahrheitswerte werden wieder zu solchen."
  (if (= text "true") true
      (= text "false") false
      (or (tonumber text) text)))

(fn tag-list [value]
  "Die Tags einer Eigenschaft: eine Szenendatei liefert die Liste, eine glb den Text mit Komma. Unbekanntes ergibt
  keine Tags."
  (if (= (type value) :table) value
      (= (type value) :string)
      (let [result []]
        (each [tag (value:gmatch "[^,%s]+")] (table.insert result tag))
        result)
      []))

(fn layer-numbers [value]
  "Lichtebenen einer Angabe als Folge von Zahlen (Szenendatei: Liste von Texten, glb: Text mit Komma); nil ohne
  Angabe. Steht etwas darin, das keine Ebene 1 bis 8 ist (eine glb prüft niemand vorher), gilt die ganze Angabe nicht
  (nil, die Vorgabe) statt still zu „keiner Ebene“ zu werden; gemeldet einmal je Lauf."
  (when (not= value nil)
    (let [items (tag-list (if (= (type value) :number) (tostring value) value))
          layers (icollect [_ item (ipairs items)]
                   (let [layer (tonumber item)]
                     (when (and layer (= layer (math.floor layer)) (>= layer 1) (<= layer 8)) layer)))]
      (if (= (length layers) (length items))
          (do (table.sort layers) layers)
          (do
            (report-once :light-layers
                         (.. "Szene: Lichtebenen " (table.concat (icollect [_ item (ipairs items)] (tostring item)) ",")
                             " gelten nicht (Ebenen 1 bis 8; weitere meldet die Engine nicht)"))
            nil)))))

(fn same-layers? [a b]
  "Ob zwei Angaben von Lichtebenen dieselben sind (nil gleich nil)."
  (if (and (= a nil) (= b nil)) true
      (or (= a nil) (= b nil)) false
      (= (table.concat a ",") (table.concat b ","))))

(fn same-tag-lists? [a b]
  (and (= (length a) (length b))
       (accumulate [same true index tag (ipairs a) &until (not same)] (= tag (. b index)))))

;; Typnamen aus Szenen, zu denen es kein Struct gibt und die schon gemeldet sind: Eine Welt mit hundert solchen
;; Knoten meldet den Typ einmal, nicht hundertmal.
(local unknown-types {})

(fn known-type? [name]
  "Ob es zum Namen einer Spielkomponente ein Struct gibt (für Meldungen mit Zeile beim Lesen einer Szenendatei).
  :declared, wenn es nur ein aus dem Quelltext gelesenes Schema gibt (component_types.declare: der Editor führt die
  Skripte nicht aus); der Leser lässt die Komponente dann still aus."
  (let [the-type (types.find-type name)]
    (if (and the-type the-type.fields) true
        (ct.schema-of name) :declared
        false)))

;; Felder von Spielkomponenten mit Schema, deren Wert eine glb falsch angibt: je Typ und Feld die ersten fünf Knoten
;; mit Namen, danach eine Zeile für alle weiteren (jeder betroffene Knoten soll zu finden sein, die Ausgabe kurz).
(local told-values {})

(fn report-values [node problems]
  (each [_ problem (ipairs problems)]
    (let [key (or (problem:match "^([^:]+):") problem)
          count (+ 1 (or (. told-values key) 0))]
      (tset told-values key count)
      (if (<= count 5)
          (print (.. "Szene: Knoten '" node.name "': " problem " (Vorgabe statt dessen)"))
          (= count 6)
          (print (.. "Szene: " key ": weitere Knoten mit ungültigem Wert nennt die Engine nicht mehr einzeln"
                     " (Vorgabe statt dessen)"))))))

(fn build-thing [the-type node entity texts quiet]
  "Ein Exemplar zum Typ. Mit Schema (Makro component) nach dem Schema aus texts, fehlende und ungültige Felder mit
  ihrer Vorgabe (quiet: ohne Meldung, weil der Leser der Szenendatei schon gemeldet hat); sonst: Das Feld
  entity bekommt die Entity, name den Namen des Knotens, jedes andere den gleichnamigen Text."
  (if the-type.schema
      (let [(given problems) (ct.read-values the-type texts)]
        (when (not quiet) (report-values node problems))
        (ct.make the-type entity given))
      (let [arguments []
            count (length the-type.fields)]
        (each [index field (ipairs the-type.fields)]
          (tset arguments index (if (= field :entity) entity
                                 (= field :name) node.name
                                 (let [text (. texts field)]
                                   (when (not= text nil) (typed-value text))))))
        (the-type (unpack arguments 1 count)))))

(fn make-thing [node entity]
  "Legt zum Typnamen des Knotens ein Struct an; nil, wenn er keinen nennt oder es den Typ nicht gibt."
  (let [name node.properties.type
        the-type (and name (types.find-type name))]
    (if (and name (or (not the-type) (not the-type.fields)))
        (do
          (when (not (. unknown-types name))
            (tset unknown-types name true)
            (print (.. "Szene: Knoten '" node.name "' nennt den Typ " name ", den kein Skript als Struct angelegt hat"
                       " (weitere Knoten mit diesem Typ nennt die Engine nicht mehr einzeln)")))
          nil)
        the-type
        (build-thing the-type node entity node.properties (and node.games (. node.games 1 :line))))))

(fn place [entity node]
  (engine.set-position entity (. node.position 1) (. node.position 2) (. node.position 3))
  (engine.set-rotation entity (. node.rotation 1) (. node.rotation 2) (. node.rotation 3))
  (engine.set-scale entity 1)
  (engine.set-stretch entity (. node.scale 1) (. node.scale 2) (. node.scale 3)))

;; Untergründe nach Namen (Eigenschaft surface); was hier fehlt, bekommt beim ersten Vorkommen die nächste Nummer.
(local surfaces (or (rawget _G :__engine-surfaces)
                    (let [fresh {}]
                      (rawset _G :__engine-surfaces fresh)
                      fresh)))

(fn surface-number [name]
  "Die Nummer des Untergrunds mit diesem Namen (oder diese Zahl)."
  (or (. surfaces name) (tonumber name)
      (do
        (var highest 0)
        (each [_ number (pairs surfaces)]
          (set highest (math.max highest number)))
        (tset surfaces name (+ highest 1))
        (+ highest 1))))

(fn add-body [entity node]
  (let [properties node.properties
        dynamic? (= properties.body "dynamic")
        half (or node.bounds-half [0.5 0.5 0.5])
        ;; Die Entity selbst hat die Skalierung 1; die Größe des Knotens steckt in der Streckung und muss hier hinein.
        x (* (. half 1) (math.abs (. node.scale 1)))
        y (* (. half 2) (math.abs (. node.scale 2)))
        z (* (. half 3) (math.abs (. node.scale 3)))]
    (if (= properties.body "mesh")
        ;; Das Netz selbst: für Gelände und Gebäude, an denen eine einfache Form zu grob wäre.
        (engine.body-mesh entity)
        (= properties.body "guided-mesh")
        (engine.body-guided-mesh entity)
        (= properties.shape "sphere")
        (engine.body-sphere entity (math.max x y z) dynamic?)
        (= properties.shape "capsule")
        (engine.body-capsule entity (math.max x z) (* 2 y) dynamic?)
        (engine.body-box entity x y z dynamic?))
    ;; Formversatz: Die Form liegt um die Mitte des Modells, nicht um seinen Ursprung (Netze haben ihren eigenen
    ;; Rahmen). Gestreckt wie die Größe, denn die Entity hat die Skalierung 1.
    (when (and (not= properties.body "mesh") (not= properties.body "guided-mesh"))
      (engine.set-body-offset entity (model-bounds.body-offset node (property-flag properties.turning))))
    (when properties.mass (engine.set-mass entity (tonumber properties.mass)))
    (when (or properties.bounce properties.friction)
      (engine.set-body-material entity (or (tonumber properties.bounce) 0) (or (tonumber properties.friction) 0.5)))
    (when (property-flag properties.rolling) (engine.set-rolling entity true))
    (when (property-flag properties.turning) (engine.set-turning entity true))
    (when properties.wind (engine.set-body-wind entity (tonumber properties.wind)))
    (when properties.surface (engine.set-body-surface entity (surface-number properties.surface)))
    (when properties.walkable-slope
      (engine.set-body-walkable-slope entity (or (tonumber properties.walkable-slope) 0)))
    ;; Geschlossenes Netz als Festkörper für Platzprüfungen (engine.set-body-solid meldet offene Netze).
    (when (and (= properties.body "mesh") (property-flag properties.solid))
      (engine.set-body-solid entity true))))

(fn stage-name [value]
  "Der Name einer Bühne aus der Datei (look stage=, light stage=); nil für leer und world (die Welt)."
  (when (and value (not= (tostring value) "") (not= (tostring value) "world"))
    (tostring value)))

(fn stage-spec [value]
  "Die eigene Angabe look stage= einer Entity: nil ohne Angabe (leer), false für die Welt (world), sonst der Name."
  (when (and value (not= (tostring value) ""))
    (if (= (tostring value) "world") false (tostring value))))

(fn file-stage [node properties attached-parent everything]
  "Die Bühne, die die Datei der Entity gibt : die eigene Angabe (auch world), sonst die des
  Elternteils, an dem sie hängt (attach), sonst die Welt. false heißt die Welt."
  (let [own (stage-spec properties.stage)]
    (if (not= own nil) own
        attached-parent (let [parent (. everything node.parent)]
                          (or (and parent parent.file-stage) false))
        false)))

(fn put-on-stage [what name apply]
  "Ruft apply (engine.set-entity-stage oder engine.set-light-stage) mit dem Namen; scheitert es (16. Name, Entity nicht
  mehr da, Bühne voll, POV-Modell), steht eine Zeile da statt eines Fehlers. what nennt das Ding in der Zeile."
  (let [(ok why) (apply name)]
    (when (not ok)
      (print (.. "Szene: " what ": Bühne '" (tostring name) "' nicht gesetzt" (if why (.. " (" (tostring why) ")") ""))))))

(fn add-light [instance node existing old]
  "Sonne oder Punktlicht (Strahler) des Knotens; die Nummer eines Punktlichts merkt sich der Knoten (light-id).
  existing: ein Licht, das schon steht und diese Werte bekommt, statt ein neues anzulegen (so bleibt die Folge
  der Lichter dieselbe wie beim frischen Aufstellen); old: der vorige Knoten dazu (für die Bühne)."
  (let [light node.light
        color light.color]
    (if (= light.kind :sun)
        (let [strength (* light.intensity sun-factor)]
          ;; Die Engine erwartet die Richtung zum Licht.
          (engine.set-environment-value :sun :direction (- (. node.forward 1)) (- (. node.forward 2)) (- (. node.forward 3)) :color (* strength (. color 1)) (* strength (. color 2)) (* strength (. color 3))))
        (let [strength (* light.intensity point-factor)
              reach (if (> light.range 0) light.range (+ 4 (* 4 (math.sqrt strength))))
              id (if existing
                     (do
                       (engine.set-light-position existing (. node.position 1) (. node.position 2) (. node.position 3))
                       (engine.set-light-range existing reach)
                       existing)
                     (engine.light (. node.position 1) (. node.position 2) (. node.position 3) reach))]
          (when id
            (set node.light-id id)
            (when engine.light-identity
              (let [identity (engine.light-identity id)
                    known (or (. light-identities instance.lights) {})]
                (when (and (not existing) (. known id))
                  (for [index (length instance.lights) 1 -1]
                    (when (= (. instance.lights index) id) (table.remove instance.lights index))))
                (tset light-identities instance.lights known)
                (tset known id identity)
                (set node.light-identity identity)))
            ;; Das Skript erreicht das Licht der Szene über seine Entity (engine.light-of).
            (engine.set-entity-light node.entity id)
            (engine.set-light-color id (* strength (. color 1)) (* strength (. color 2)) (* strength (. color 3)))
            ;; Ein Strahler leuchtet in die Blickrichtung seines Objekts, eine Röhre läuft entlang dieser Achse
            ;; (kind=tube und length); alles andere strahlt rundum.
            (if (= light.kind :spot)
                (engine.set-light-cone id (. node.forward 1) (. node.forward 2) (. node.forward 3)
                                       (math.deg light.inner) (math.deg light.outer))
                (if (= light.kind :tube)
                    (let [half (* 0.5 (or (. light :length) 0))
                          (fx fy fz) (values (. node.forward 1) (. node.forward 2) (. node.forward 3))
                          (px py pz) (values (. node.position 1) (. node.position 2) (. node.position 3))]
                      (engine.set-light-tube id (- px (* fx half)) (- py (* fy half)) (- pz (* fz half))
                                            (+ px (* fx half)) (+ py (* fy half)) (+ pz (* fz half))))
                    (do
                      ;; Ein Licht, das schon stand (existing), war vielleicht eine Röhre: set-light-cone mit Winkel 0
                      ;; lässt sie stehen.
                      (engine.set-light-tube-off id)
                      (engine.set-light-cone id 0 -1 0 0 0))))
            ;; Einfallswinkel und Abfallkurve: Die Komponente light nennt beide, eine glb nicht; was fehlt, bleibt die
            ;; Vorgabe (Einfallswinkel zählt, Abfallkurve :default).
            (engine.set-light-incidence id (not= false (. light :incidence)))
            (engine.set-light-falloff id (if (= "smooth" (. light :falloff)) :smooth :default))
            ;; Schatten: nur wenn die Komponente ihn nennt; sonst bleibt, was das Skript gesetzt hat.
            (when (not= nil (. light :shadow)) (engine.set-light-shadow id (= true (. light :shadow))))
            ;; Gebacken: nur wenn die Komponente es nennt; sonst bleibt, was das Skript gesetzt hat.
            (when (not= nil (. light :baked)) (engine.set-light-baked id (= true (. light :baked))))
            ;; Lichtebenen (light layers=): nur wenn die Komponente sie nennt oder die Datei sie eben fallen ließ
            ;; (dann wieder alle); sonst bleibt, was das Skript gesetzt hat.
            (let [layers (layer-numbers (. light :layers))
                  before (and old old.light (layer-numbers (. old.light :layers)))]
              (when (if (and existing old) (not (same-layers? before layers)) layers)
                (engine.set-light-layers id layers)))
            ;; Lichtwelle: nur wenn die Komponente Tiefen nennt; sonst bleibt der Zweig im Shader aus.
            (if (not (or (. light :distance-depth) (. light :angle-depth)))
              (engine.set-light-wave id nil)
              (engine.set-light-wave id {:distance-frequency (or (. light :distance-frequency) 0)
                                         :distance-speed (or (. light :distance-speed) 0)
                                         :distance-depth (or (. light :distance-depth) 0)
                                         :angle-count (or (. light :angle-count) 0)
                                         :angle-speed (or (. light :angle-speed) 0)
                                         :angle-depth (or (. light :angle-depth) 0)}))
            ;; Bühne des Lichts (light stage=): neu nur mit Namen; ein Licht, das bleibt, wechselt nur, wenn sich die
            ;; Angabe der Datei geändert hat, sonst bleibt, was das Skript gesetzt hat.
            (let [stage (stage-name (. light :stage))
                  before (and old old.light-stage)]
              (set node.light-stage stage)
              (when (or stage (and existing (not= stage before)))
                (put-on-stage (.. "Licht '" (tostring node.name) "'") stage
                              (fn [name] (engine.set-light-stage id name)))))
            (when (not existing) (table.insert instance.lights id)))))))

;; Die Umgebung der Szene (Komponente environment einer Szenendatei: Feld path, eine Datei .environment).
(fn apply-environment [settings]
  "Stellt die Umgebungsdatei der Komponente ein (engine.set-environment); eine fehlerhafte meldet sich mit einer Zeile
  und ändert nichts."
  (when settings.path
    (let [(ok why) (engine.set-environment settings.path)]
      (when (not ok) (print (.. "Szene: " (tostring why)))))))

(fn same-environment? [a b]
  (and a b (= a.path b.path)))

(fn choose-environment [instance everything options previous previous-environment]
  "Die Einstellungen der Szene: von der ersten Entity mit environment, nur zuoberst (nicht geschachtelt, nicht in
  einer Kachel, nicht mit der Option environment false). Beim Neuladen nur, wenn die Datei sie geändert hat; sonst
  bleibt, was das Spiel seither eingestellt hat."
  (when (and (not options.nested) (not= options.environment false))
    (var found nil)
    (each [_ node (ipairs everything) &until found]
      ;; environment an einer Zone ist ein Bereich (area-nodes), nicht die Umgebung der Szene.
      (when (and node.environment (not node.properties.zone)) (set found node.environment)))
    (set instance.environment found)
    (when (and found (or (not previous) (not (same-environment? found previous-environment))))
      (apply-environment found))))

(fn area-nodes [nodes]
  "environment an einer Zone macht sie zum Bereich mit eigener Umgebung (engine.set-zone-environment). Die
  Zonen entstehen bei jedem Aufstellen neu (zone-nodes), ihre Bereiche mit ihnen."
  (each [_ node (ipairs nodes)]
    (when (and node.environment node.environment.path node.zone-id)
      (let [(ok why) (engine.set-zone-environment node.zone-id node.environment.path node.environment.blend)]
        (when (not ok) (print (.. "Szene: Zone '" (tostring node.name) "': " (tostring why))))))))

(method look-through [(instance Scene)]
  "Stellt die Kamera der Engine auf die Kamera der Szene; ohne Kamera in der Szene geschieht nichts."
  (let [node instance.camera]
    (when node
      (engine.set-camera (. node.position 1) (. node.position 2) (. node.position 3)
                         (+ (. node.position 1) (. node.forward 1)) (+ (. node.position 2) (. node.forward 2))
                         (+ (. node.position 3) (. node.forward 3)))
      (engine.set-camera-ortho node.camera.ortho-height)
      (engine.set-camera-lens (math.deg node.camera.fov) node.camera.near node.camera.far))))

(fn link-details [nodes]
  "Verbindet Meshes mit ihren Fassungen für die Ferne (siehe oben); einmal je Knotenliste."
  (when (not nodes.details-linked)
    (set nodes.details-linked true)
    (let [far {}]
      (each [_ node (ipairs nodes)]
        (when node.mesh-name
          (let [(base level) (node.mesh-name:match "^(.-)_lod(%d)$")]
            (when base
              (set node.detail-of base)
              (when (not (. far base)) (tset far base {}))
              (tset (. far base) (tonumber level) node)))))
      (each [_ node (ipairs nodes)]
        (let [stages (and node.mesh-name (not node.detail-of) (. far node.mesh-name))]
          (when (and stages (not stages.linked))
            (set stages.linked true)
            (let [half (or node.bounds-half [0.5 0.5 0.5])
                  size (math.sqrt (+ (* (. half 1) (. half 1)) (* (. half 2) (. half 2)) (* (. half 3) (. half 3))))]
              (var near node.model)
              (var away (* 15 size))
              (for [level 1 3]
                (let [stage (. stages level)]
                  (when stage
                    (engine.set-model-detail near stage.model (or (tonumber stage.properties.distance) away))
                    (set near stage.model)))
                (set away (* 3 away))))))))))

(fn choose-details [nodes mode]
  "Meldet der Engine, welche Modelle dieser Knoten automatische Detailstufen bekommen: nach der Eigenschaft lod
  des Knotens, sonst nach mode (\"auto\", \"none\", eine Zahl als Schwelle in Bildpunkten, nil: nichts sagen).
  Muss vor dem Laden und vor dem Anfordern der Modelle laufen; einmal je Knotenliste und Vorgabe."
  (let [mode (or mode false)]
    (when (not= nodes.details-chosen mode)
      (set nodes.details-chosen mode)
      (each [_ node (ipairs nodes)]
        ;; Rangfolge: lod am Knoten vor der Datei <Modell>.model vor der Option lod. Die Datei
        ;; gilt deshalb zuerst (before-load, danach ein zweites Mal nicht), die Option nur ohne Wunsch der Datei.
        (let [model (or node.properties.model node.model)
              _ (when model (model-files.before-load model))
              wish (or node.properties.lod (when (and model (= nil (model-files.detail-wish model))) mode))]
          (when (and model wish)
            (if (or (= wish "none") (= wish "false")) (model-rules.auto-detail model false)
                (tonumber wish) (model-rules.auto-detail model true (tonumber wish))
                (model-rules.auto-detail model true))))))))

(local scene-probes (require :scene_probes))
(fn prepare-light [path nodes fallback owner options]
  "Richtet die Messpunkte der Hauptszene ein. Liefert wahr, wenn ein Gitter eingerichtet ist."
  (let [result (scene-probes.prepare path nodes fallback owner options)]
    (and result result.enabled)))
(local probe-spacing scene-probes.spacing-of)

(var instantiate nil)
;; Weiter unten angelegt, hier schon gebraucht.
(var renew nil)
(var clear nil)

(fn same? [a b]
  "Ob zwei Listen aus drei Zahlen dasselbe meinen."
  (and a b (< (math.abs (- (. a 1) (. b 1))) 1e-5) (< (math.abs (- (. a 2) (. b 2))) 1e-5)
       (< (math.abs (- (. a 3) (. b 3))) 1e-5)))

;; Komponenten, deren Entity F6 bei geänderter Zeile ganz neu aufstellt statt nachzuführen: Figuren bauen in arrive
;; und ready Kapsel, Modell an der Kapsel, Weg und Aufgabe aus Lage und Feldern; ein Nachführen der Felder erreicht
;; das Gebaute nicht.
(local RENEW-WHOLE {:PlayerFigure true :Npc true})

(fn renewed-whole? [node]
  "Ob der Knoten eine Komponente aus RENEW-WHOLE trägt (erste Spielkomponente oder eine weitere Zeile)."
  (or (. RENEW-WHOLE (tostring node.properties.type))
      (accumulate [found false _ game (ipairs (or node.games [])) &until found] (. RENEW-WHOLE game.name))))

(fn same-property? [a b]
  (if (and (= (type a) :table) (= (type b) :table))
      (and (= (length a) (length b))
           (accumulate [all true i x (ipairs a) &until (not all)] (= x (. b i))))
      (= a b)))

(fn node-changed? [old node]
  "Ob die Datei an der Entity etwas geändert hat: Lage, Drehung, Größe, eine Eigenschaft (Felder aller Komponenten, auch
  der Spielkomponenten) oder die Texte weiterer Spielkomponenten."
  (or (not (and (same? old.position node.position) (same? old.rotation node.rotation) (same? old.scale node.scale)))
      ;; Modell (model path=… steht in node.model, nicht in den Eigenschaften) und Knoten einer glb.
      (not= old.model node.model) (not= old.mesh-name node.mesh-name)
      (accumulate [differs false key value (pairs node.properties) &until differs]
        (not (same-property? value (. old.properties key))))
      (accumulate [differs false key value (pairs old.properties) &until differs]
        (= nil (. node.properties key)))
      (let [before (or old.games []) after (or node.games [])]
        (or (not= (length before) (length after))
            (accumulate [differs false i game (ipairs after) &until differs]
              (let [other (. before i)]
                (or (not= game.name other.name)
                    (accumulate [inner false key value (pairs (or game.texts {})) &until inner]
                      (not= value (. (or other.texts {}) key)))
                    (accumulate [inner false key _ (pairs (or other.texts {})) &until inner]
                      (= nil (. (or game.texts {}) key))))))))))

(var renew-also nil)

(fn renew-closure [nodes previous]
  "Knoten aus RENEW-WHOLE, die F6 neu aufstellt, weil sie eine neu aufgestellte Figur nennen (Npc goal=player hält
  deren Entity, die danach fort ist): Menge Knoten → true, oder nil. Eine Stufe tief."
  (let [keys {}
        out {}]
    (each [_ node (ipairs nodes)]
      (let [old (and previous (. previous (node-label node)))]
        (when (and old (renewed-whole? node) (node-changed? old node))
          (when node.key (tset keys node.key true))
          (when node.name (tset keys node.name true)))))
    (when (next keys)
      (each [_ node (ipairs nodes)]
        (when (renewed-whole? node)
          (let [texts [node.properties]]
            (each [_ game (ipairs (or node.games []))] (table.insert texts (or game.texts {})))
            (each [_ record (ipairs texts)]
              (each [_ value (pairs record)]
                (when (= (type value) :string)
                  (each [word (string.gmatch value "[^,%s]+")]
                    (when (. keys word) (tset out node true))))))))))
    (when (next out) out)))

(fn body-changed? [old node]
  "Ob der Körper neu angelegt werden muss: andere Angaben, andere Größe, oder ein Netz (dessen Dreiecke können
  sich geändert haben)."
  (let [a old.properties
        b node.properties]
    (or (not= a.body b.body) (= b.body "mesh") (= b.body "guided-mesh") (not= a.shape b.shape) (not= a.mass b.mass) (not= a.bounce b.bounce)
        (not= a.friction b.friction) (not= a.rolling b.rolling) (not= a.turning b.turning) (not= a.wind b.wind)
        (not= a.surface b.surface) (not= a.walkable-slope b.walkable-slope)
        (not (same? old.scale node.scale))
        (not (same? (or old.bounds-half [0 0 0]) (or node.bounds-half [0 0 0])))
        (not (same? (or old.bounds-center [0 0 0]) (or node.bounds-center [0 0 0]))))))

(fn renew-schema-fields [thing the-type before after]
  "Überträgt geänderte Felder einer Spielkomponente mit Schema (Texte vorher und nachher); ein fehlendes oder
  ungültiges Feld bekommt seine Vorgabe. Laufzeitfelder bleiben, wie das Spiel sie hat."
  (each [_ field (ipairs the-type.schema.fields)]
    (when (not= (. before field.name) (. after field.name))
      (let [text (. after field.name)
            given {}]
        (when (not= text nil) (tset given field.name (ct.read-value field text)))
        (tset thing field.name (. (ct.complete the-type given) field.name)))))
  thing)

(fn renew-plain-fields [thing the-type before after]
  "Wie renew-schema-fields für ein Struct ohne Schema: Felder aus gleichnamigen Texten. nil, wenn es neu angelegt
  werden muss (unveränderlich und ein Feld geändert)."
  (var kept thing)
  (each [_ field (ipairs the-type.fields)]
    (when (and kept (not= field :entity) (not= field :name) (not= (. before field) (. after field)))
      (if the-type.mutable?
          (tset kept field (let [text (. after field)] (when (not= text nil) (typed-value text))))
          (set kept nil))))
  kept)

(fn renew-thing [thing old node]
  "Überträgt geänderte Eigenschaften der Datei in ein bestehendes Thing. Liefert es zurück oder nil, wenn es neu
  angelegt werden muss (sein Typ ist unveränderlich und eine seiner Eigenschaften hat sich geändert)."
  (let [the-type (types.find-type node.properties.type)
        kept (if the-type.schema (renew-schema-fields thing the-type old.properties node.properties)
                 (renew-plain-fields thing the-type old.properties node.properties))]
    ;; Erkannt an der Kennung, kann sich der Name geändert haben; ein veränderliches Thing bekommt den neuen.
    (when (and kept the-type.mutable? (not= old.name node.name)
               (accumulate [has false _ field (ipairs the-type.fields)] (or has (= field :name))))
      (set kept.name node.name))
    kept))

(fn renew-entity [entity old node model]
  "Bringt eine bestehende Entity auf den Stand der Datei, aber nur in dem, was sich in der Datei geändert hat: Was
  das Spiel seither bewegt hat, bleibt, wo es ist."
  (let [properties node.properties
        moved (not (and (same? old.position node.position) (same? old.rotation node.rotation)
                        (same? old.scale node.scale)))]
    ;; Nur ein Modell setzen: Ohne Modell steht hier false (Fläche) oder nil (Marke); der Unterschied ist keiner, und
    ;; ein Träger, der eben erst entstand (etwa beim Rückgängigmachen des Entfernens von reflection-probe), bekäme sonst
    ;; set-model false.
    (when (and model (not= old.used-model model)) (engine.set-model entity model))
    (when moved
      (place entity node)
      (engine.set-velocity entity 0 0 0))
    (if (and properties.body (or moved (body-changed? old node))) (add-body entity node)
        (and old.properties.body (not properties.body)) (engine.remove-body entity))))

(fn forget-dead [entity]
  "Räumt Komponenten, Tags und Besitzer einer Entity aus der Registratur. Für Entities, die das Spiel oder ein
  entferntes Elternteil schon mitgenommen hat; things.despawn macht dasselbe für Lebende."
  (ct.forget entity)
  (tags.forget entity))

(fn discard-unused [previous]
  "Entfernt aus einem vorigen Stand (Knoten nach node-label), was beim Neuaufstellen niemand übernommen hat."
  ;; In fester Folge (nach Kennung oder Namen): Die frei werdenden Plätze der Entities vergibt die Engine in dieser
  ;; Folge neu.
  (each [_ name (ipairs (sorted-keys previous))]
    (let [old (. previous name)]
      (when (and old (not old.used))
        (when old.child (clear old.child))
        (entity-effects.detach old.effect)
        ;; Auch Tote vergessen: Sonst blieben ihr Besitzer und ihre Einträge für immer (Kacheln einer Welt).
        (when old.entity
          (if (engine.alive? old.entity) (things.despawn old.entity) (forget-dead old.entity)))))))

(fn remember [instance previous]
  "Trägt die Knoten eines aufgestellten Exemplars nach node-label (Kennung, sonst Name) in previous ein, damit ein
  Neuaufstellen sie wiedererkennt (auch über mehrere Exemplare hinweg, wie bei den Kacheln einer Welt). Lichter und
  Bewuchs haben keinen Zustand im Spiel und entstehen neu. Kommt ein Name doppelt vor, gilt er für keinen; beide
  entstehen neu."
  (each [_ node (ipairs (or instance.nodes []))]
    (set node.used nil)
    (let [label (node-label node)
          known (. previous label)]
      (if (= known nil)
          (tset previous label node)
          (do
            (each [_ twin (ipairs [known node])]
              (when twin
                (when twin.child (clear twin.child))
                (entity-effects.detach twin.effect)
                (when twin.entity
                  (if (engine.alive? twin.entity) (things.despawn twin.entity) (forget-dead twin.entity)))))
            (tset previous label false)))))
  (each [_ id (ipairs instance.lights)]
    (remove-scene-light instance id))
  (set instance.lights [])
  (clear-areas instance))

(fn params-text [params]
  "Die Werte der Komponente param als ein Text in fester Folge (zum Vergleich beim Neuaufstellen)."
  (if (not params) ""
      (table.concat (icollect [_ key (ipairs (sorted-keys params))] (.. key "=" (tostring (. params key)))) " ")))

(fn settle-params [entity model node old]
  "Die Komponente param setzt die Werte der Parameter der Materialien an dieser Entity (materials.set-entity-params,
  je Teil set-entity-material-params). Beim Neuaufstellen nur, wenn sich Angabe, Modell oder die Lage der Parameter
  in den Materialien (Vierer je Name) geändert hat; eine geänderte oder entfernte Angabe nimmt alle Werte der Entity
  zurück, auch die eines Skripts (materials.set-param), und setzt die Angabe neu. Hat sich nur die Lage verschoben,
  hat materials.reapply die eigenen Werte schon nach Namen umgezogen: Dann kommen nur Namen dazu, die ein Teil vorher nicht kannte, und Werte eines Skripts bleiben."
  (let [materials (require :materials)
        parts (if (and entity model node.params) (materials.params-of model) [])
        layout (table.concat (icollect [_ part (ipairs parts)]
                               (.. part.part ":" (table.concat (icollect [_ p (ipairs part.params)]
                                                                 (.. p.name "@" p.index)) ",")))
                             " ")
        head (if node.params (.. (tostring model) "|" (params-text node.params)) "")
        key (if node.params (.. head "|" layout) "")
        known (let [all {}]
                (each [_ part (ipairs parts)]
                  (each [_ p (ipairs part.params)] (tset all (.. part.part ":" p.name) true)))
                all)
        before (or (and old old.params-key) "")
        prior-known (and old old.params-known)
        layout-only (and old node.params (= old.entity entity) (= old.params-head head) old.params-known
                         (not= key before))]
    (set node.params-key key)
    (set node.params-head head)
    (set node.params-known known)
    (when (and entity model (not= key before))
      (if layout-only
          (materials.set-entity-params entity model node.params (.. "Szene " (tostring node.name)) prior-known)
          (do
            (when old (engine.clear-entity-material-params entity))
            (when node.params
              (materials.set-entity-params entity model node.params (.. "Szene " (tostring node.name)))))))))

(fn entity-params [entity]
  "Die Werte der Komponente param (Name → Text) des Szenenknotens dieser Entity in einer aufgestellten Szene, oder nil
  (materials.clear-param fällt darauf zurück)."
  (let [search (fn search [instance]
                 (or (accumulate [found nil _ node (ipairs (or instance.nodes [])) &until found]
                       (when (and (= node.entity entity) node.params) node.params))
                     (accumulate [found nil _ child (ipairs (or instance.children [])) &until found]
                       (search child))))]
    (accumulate [found nil _ instance (ipairs live) &until found]
      (search instance))))

(fn settle-instance-params [instance models]
  (each [_ node (ipairs (or instance.nodes []))]
    (when (and node.params node.entity node.used-model (. models node.used-model) (engine.alive? node.entity))
      ;; Der Knoten ist sein eigener Vorgänger: settle-params vergleicht mit dem gemerkten Schlüssel.
      (settle-params node.entity node.used-model node node)))
  (each [_ child (ipairs (or instance.children []))]
    (settle-instance-params child models)))

(fn settle-all-params [models]
  "Nach materials.reapply: Die Komponente param der Knoten aller aufgestellten Szenen (auch geschachtelter), deren
  Modell in models steht (Modellname → true, wie materials ihn kennt), folgt einer verschobenen Lage der Vierer in
  den neu gelesenen Materialien, wie beim Neuaufstellen. Knoten, deren Schlüssel (Angabe, Modell, Lage) gleich bleibt,
  behalten ihre Werte unberührt; Knoten anderer Modelle bleiben ganz unberührt."
  (each [_ instance (ipairs live)]
    (settle-instance-params instance models)))

(fn settle-extras [instance node entity old arrivals]
  "Die weiteren Spielkomponenten einer Entity (node.games ab der zweiten): was es schon gab (gleiche Art an
  derselben Entity), bleibt und bekommt geänderte Felder, Neues entsteht und kommt an, Fortgefallenes verlässt die
  Entity. node.extras merkt sie sich mit ihren Texten für das nächste Neuaufstellen."
  (let [games (or node.games [])
        before (or (and old (= old.entity entity) old.extras) [])
        used {}]
    (set node.extras nil)
    (for [index 2 (length games)]
      (let [entry (. games index)
            the-type (types.find-type entry.name)]
        (when (and entity the-type the-type.fields)
          (var prior nil)
          (each [_ known (ipairs before) &until prior]
            (when (and (= known.name entry.name) (not (. used known))) (set prior known)))
          (when prior (tset used prior true))
          (let [kept (when prior
                       (if the-type.schema (renew-schema-fields prior.thing the-type prior.texts entry.texts)
                           (renew-plain-fields prior.thing the-type prior.texts entry.texts)))
                thing (or kept (build-thing the-type node entity entry.texts true))]
            (when (and prior (not kept)) (ct.leave prior.thing))
            (when (not kept)
              (let [(ok problem) (ct.join thing instance (scripted.behavior? entry.name))]
                (when (not ok)
                  (report-once :extras-join
                               (.. "Szene: Komponente " (tostring entry.name) " an '" (tostring node.name)
                                   "' nicht angemeldet: " problem
                                   " (weitere meldet die Engine nicht)"))))
              (table.insert arrivals [thing node]))
            (when (not node.extras) (set node.extras []))
            (table.insert node.extras {: thing :name entry.name :texts entry.texts})))))
    (each [_ known (ipairs before)]
      (when (not (. used known)) (ct.leave known.thing)))))

(fn undo-flags [old node]
  "Nimmt zurück, was set-up-node nur einschaltet: Fällt in der Datei look visible=false, cast-shadow=false,
  receive-shadow=false, billboard oder sky-model=true weg, gilt an derselben Entity wieder die Vorgabe. Für F6
  und follow-documents, damit das Bild dem einer frisch aufgestellten Datei gleicht."
  (let [entity node.entity
        before old.properties
        after node.properties]
    (when (and entity (= entity old.entity) (engine.alive? entity))
      (when (and (= (property-flag before.visible) false) (not= (property-flag after.visible) false))
        (engine.set-visible entity true))
      (when (and (= (property-flag before.cast-shadow) false) (not= (property-flag after.cast-shadow) false))
        (engine.set-shadow-cast entity true))
      (when (and (= (property-flag before.receives-shadow) false) (not= (property-flag after.receives-shadow) false))
        (engine.set-shadow-receive entity true))
      (when (and before.billboard (not= (property-flag before.billboard) false)
                 (or (not after.billboard) (= (property-flag after.billboard) false)))
        (engine.set-billboard entity false))
      (when (and (= (property-flag before.sky-model) true) (not= (property-flag after.sky-model) true))
        (engine.set-sky-model entity false)))))

(fn surface-properties? [properties]
  "Ob der Knoten eine Fläche ist (Zone, Gelände, Decal, Bewuchs, Leiter, Messpunkte, Reflexionsprobe): Solche
  Knoten stehen nie selbst in der Welt; `find` liefert sie als Knoten mit position."
  (or properties.probes properties.scatter properties.decal
      properties.terrain properties.ladder properties.zone properties.reflection-probe))

(fn holder-needed? [properties node options]
  "Ob eine modellose Entity eine Kennung braucht: Spielkomponente, Klang, Zeitleiste oder Effekt, und das jeweilige Gebiet läuft
  (im Editor nicht). Die Spielkomponente zählt nur an einer Marke, nicht an einer Fläche; an einer Fläche
  gilt: Skript, Klang oder Effekt tragen eine Entity, eine bloße Spielkomponente nicht. Die Option
  :preview-timeline <Pfad> (Vorschau des Editors) gibt einer modellosen Entity mit genau dieser Zeitleiste
  ihren Träger, auch wenn im Editor keine Zeitleiste läuft."
  (or (and (not (surface-properties? properties))
           (let [kind (and properties.type (types.find-type properties.type))]
             (and kind kind.slots (. kind.slots :entity) (scripted.running?))))
      (and (scripted.running?)
           (or (and properties.type (scripted.behavior? properties.type))
               (accumulate [found false _ game (ipairs (or (and node node.games) []))]
                 (or found (scripted.behavior? game.name)))))
      (and properties.audio (audio.running?))
      ;; Eine Zeitleiste hängt an einer Entity; im Editor läuft sie nicht, außer die Vorschau verlangt ihren Träger.
      (and properties.timeline
           (or (scripted.running?)
               (and options (= options.preview-timeline (tostring properties.timeline)))))
      ;; Ein Effekt folgt seiner Entity (entity_effects.fnl); im Editor steht er am Knoten.
      (and properties.effect (scripted.running?))))

(fn script-holder [properties node options wanted]
  "Eine Entity ohne Modell mit Spielkomponente oder Klang braucht eine Kennung: ein unsichtbarer Träger; sonst nil.
  Im Editor laufen Skripte und Komponentenklänge nicht, da bleibt sie, wie sie ohne sie wäre (außer die Vorschau
  verlangt den Träger). wanted (freiwillig) verlangt einen Träger auch ohne Spielkomponente: der Editor gibt einer
  Reflexionsprobe einen, damit der Skaliergriff sie fasst. Scheitert engine.spawn (Vorrat voll), gibt es keine
  Entity; die Meldung sagt, dass die Komponente nicht angemeldet wird."
  (when (or wanted (holder-needed? properties node options))
    (let [entity (engine.spawn "assets/models/script_holder.obj")]
      (if entity
          (do
            (engine.set-visible entity false)
            (engine.set-shadow-cast entity false)
            entity)
          (do
            (report-once :holder-full
                         (.. "Szene: kein Träger (Entities voll); die Spielkomponente von '"
                             (tostring (and node node.name)) "' fehlt in den Listen (weitere nennt die Engine nicht)"))
            nil)))))

(fn settle-script [instance node entity old arrivals]
  "Verhalten in Zeilenfolge; F6 ordnet gleiche Arten nach ihrem Vorkommen zu."
  (let [before (or (and old (= old.entity entity) old.behaviors) [])
        used {}]
    (set node.behaviors [])
    (each [index game (ipairs (or node.games []))]
      (when (and entity (scripted.behavior? game.name))
        (let [own (if (= index 1) node.thing (. node.extras (- index 1) :thing))]
          (var prior nil)
          (each [_ known (ipairs before) &until prior]
            (when (and (= known.file.component game.name) (not (. used known))) (set prior known)))
          (when prior (tset used prior true))
          (table.insert node.behaviors
                        (if prior (scripted.keep prior entity node instance own)
                            (scripted.attach entity game.name node instance arrivals own))))))
    (each [_ known (ipairs before)] (when (not (. used known)) (scripted.detach known)))
    (when entity (scripted.order-entity entity node.behaviors))))

(fn opening-stand-of [options node part]
  (let [stand options.opening-stand
        saved-part (and (= (type stand) :table) (. stand part))]
    (when (= (type saved-part) :table)
      (. saved-part (if (and (= (type stand.ids) :number) (>= stand.ids 1)) (node-label node) node.name)))))

(fn settle-audio [instance node entity old saved]
  "Der Klang der Entity (Komponente audio, entity_audio.fnl): eine bestehende Komponente bleibt mit ihrem Exemplar und
  führt geänderte Felder nach (auch ein neuer Pfad, ohne die Stimme zu verlieren); keine mehr nimmt sie ab; neu
  angehängt startet sie, wenn autoplay es sagt (im Editor nie)."
  (let [path node.properties.audio
        before (and old (= old.entity entity) old.audio)]
    (set node.audio nil)
    (if (and before path)
        (set node.audio (audio.keep before entity node instance))
        (do
          (when before (audio.detach before))
          (when (and entity path)
            (set node.audio (audio.attach entity node instance (not= saved nil)))
            (when (not= saved nil) (audio.restore-audio entity saved)))))))

(fn settle-timeline [instance node entity old]
  "Die Zeitleiste der Entity (Komponente timeline, timelines.fnl): Eine bestehende bleibt mit ihrem Stand, wenn
  Datei und Entity gleich sind (Schleife und Tempo folgen der Datei); sonst endet sie, und eine neue beginnt. Die
  Schicht lädt erst, wenn eine Szene die Komponente nennt."
  (let [path node.properties.timeline
        before (and old old.timeline)
        ;; Im Editor läuft keine Zeitleiste (wie Klang und Verhalten): Sie entsteht nicht, die Schicht lädt nicht.
        timelines (when (and (or path before) (scripted.running?)) (require :timelines))]
    (set node.timeline nil)
    (when timelines
      (let [loop? (= (property-flag node.properties.timeline-loop) true)
            speed (or (tonumber node.properties.timeline-speed) 1)]
        (if (and before path entity (= old.entity entity) (= before.path (tostring path))
                 (= before (timelines.timeline-of entity)))
            (do (set node.timeline before)
                (set before.scene instance)
                (timelines.set-timeline-loop entity loop?)
                (timelines.set-timeline-speed entity speed))
            (do
              (when (and before old.entity (= before (timelines.timeline-of old.entity)))
                (timelines.remove-timeline old.entity))
              (when (and entity path (not= (tostring path) ""))
                (let [(made why) (timelines.timeline entity (tostring path)
                                                     {:scene instance :loop loop? :speed speed
                                                      :start (or node.properties.timeline-start "auto")})]
                  (if made (set node.timeline made)
                      (report-once (.. "timeline\0" (tostring path))
                                   (.. "Szene: Zeitleiste '" (tostring node.name) "': " (tostring why))))))))))))

;; Die Mischart der Eigenschaft blend als Art von set-entity-blend; nil ohne Angabe, false bei unbekanntem Wert.
;; translucent und additive (die Namen der Materialdatei) gelten wie alpha und add.
(fn entity-blend-mode [value]
  (let [text (and value (tostring value))]
    (if (or (= text nil) (= text "")) nil
        (= text "translucent") :alpha
        (= text "additive") :add
        (. {:opaque true :alpha true :add true :multiply true :multiply2 true :multiply-add true :screen true} text) text
        false)))

(fn set-up-node [instance node options everything previous arrivals]
  "Eine Entity mit allem, was zu ihr gehört (Körper, Thing, Eigenschaften), aus einem Knoten: neu, oder aus dem
  vorigen Stand previous (nach node-label) wiedererkannt und nur in dem nachgeführt, was sich geändert hat. Neue
  Things kommen in arrivals. Ohne Lichter und Kamera (die stellt der Aufrufer danach)."
  (let [properties node.properties]
    ;; Was nur Fläche oder Auslöser ist (Zone, Gelände, …), steht nie selbst in der Welt; mit Skript trägt es
    ;; einen unsichtbaren Träger. Ein Modell daran wird nicht erzeugt (ohne Skript geschähe das ebenso wenig).
    (let [area (or node.detail-of (surface-properties? properties))
          model (and (not area) (or properties.model node.model))
          old (and previous (. previous (node-label node)))
          ;; Ein Objekt gilt als dasselbe, wenn Kennung (sonst Name), Art und Typ gleich geblieben sind.
          old (when (and old (not old.used) (= old.kind node.kind) (= old.properties.type properties.type)
                         (not old.properties.scene) (= (not old.used-model) (not model))
                         ;; Figuren (PlayerFigure, Npc) mit geänderter Zeile stellt F6 neu auf wie Godot beim Neuladen
                         ;; der Szene: die alte Entity geht (discard-unused), die neue beginnt mit arrive und ready.
                         (not (and (renewed-whole? node)
                                   (or (node-changed? old node) (and renew-also (. renew-also node)))))
                         ;; Ein unsichtbarer Träger (Entity ohne Modell) bleibt nur, solange er noch gebraucht wird
                         ;; (Spielkomponente, Klang, im Editor eine Reflexionsprobe); sonst geht er über discard-unused
                         ;; (sonst bliebe er nach dem Entfernen der Komponente reflection-probe stehen).
                         (or model (not old.entity) (not (engine.alive? old.entity))
                             (holder-needed? properties node options)
                             (and options options.probe-holders properties.reflection-probe)))
                old)
          ;; Was das Spiel entfernt hat (etwa eingesammelt), bleibt fort. Nach dem ersten Neuladen hat der alte
          ;; Knoten keine Entity mehr, nur noch die Marke gone; ohne sie käme das Objekt beim zweiten Neuladen zurück.
          gone (and old (or (and old.entity (not (engine.alive? old.entity))) old.gone))
          entity (if gone nil
                     old old.entity
                     (or (when model (engine.spawn model))
                         (script-holder properties node options
                                        (and options options.probe-holders properties.reflection-probe))))
          ;; Bekommt eine Entity ohne Modell (Zone, Marke) erst jetzt ein Skript, braucht sie erst jetzt ihren Träger.
          entity (or entity (when (and old (not gone))
                              (script-holder properties node options
                                             (and options options.probe-holders properties.reflection-probe))))]
      (when old (set old.used true))
      (when entity (ct.set-owner entity instance))
      (set node.entity entity)
      (set node.used-model model)
      (set node.probe-holder (and entity (not model) options.probe-holders properties.reflection-probe true))
      (set node.gone gone)
      (set node.occluder-disabled (= options.occluders false))
      ;; Szenen aus fremden Werkzeugen tragen keine Eigenschaften: Die Option body gilt dann für alles.
      (when (and options.body model (not properties.body)) (set properties.body options.body))
      (when (and entity old)
        (renew-entity entity old node model)
        ;; Ein Träger, der eben erst entstand (eine modellose Marke bekam ein Skript), steht sonst im Ursprung:
        ;; renew-entity platziert nur bei geänderter Lage.
        (when (not= entity old.entity) (place entity node))
        (undo-flags old node)
        ;; Gezieltes Herstellen (scenes.reapply-ids): Die Datei hat sich nicht geändert, aber die Vorschau hat
        ;; die Entity bewegt. renew-entity vergleicht mit dem Knoten der Datei und ließe sie stehen; hier gilt der
        ;; Stand der Datei.
        (when (and options.reapply-ids node.key (. options.reapply-ids node.key))
          (place entity node)
          (engine.set-velocity entity 0 0 0)
          (engine.set-visible entity (and (not node.probe-holder) (not= (property-flag properties.visible) false))))
        (table.insert instance.entities entity))
      (when (and entity (not old))
        (place entity node)
        (table.insert instance.entities entity)
        (when properties.body (add-body entity node)))
      (when entity
        ;; Was sichtbar ist und stillsteht, wirft indirektes Licht zurück und Schatten darauf. Nicht, was die Datei auf
        ;; eine Bühne stellt (look stage=; angehängte Kinder kommen ohnehin nicht hinein): Die Welt sieht es nicht.
        ;; Fällt die Angabe bei F6 weg, kommt die Entity hier hinein.
        (when (and model (not= (property-flag properties.visible) false) (not= properties.body "dynamic")
                   (not (property-flag properties.attach)) (not (stage-name properties.stage))
                   (not (property-flag properties.view-model)))
          (set node.probe-geometry entity)
          (engine.light-add entity))
        (when properties.radius (engine.set-radius entity (tonumber properties.radius)))
        (when properties.draw-distance
          (model-rules.draw-distance model (tonumber properties.draw-distance)))
        (settle-params entity model node (and (not gone) old))
        ;; sway aus einer glb wirkt nicht; einmal je Lauf eine Meldung mit dem Weg.
        (when (not= nil (. properties "sway"))
          (report-once :sway-gone
                       "Szene: Eigenschaft sway gibt es nicht mehr; der Wind steht im Material (Knoten wind am Eingang offset)"))
        (when (or node.probe-holder (= (property-flag properties.visible) false)) (engine.set-visible entity false))
        ;; Explizite Quader im Blickdichten; ohne die Eigenschaft entstehen keine Markierungen.
        ;; Beim Neuladen nur geänderte Angaben übernehmen, damit Skriptänderungen stehen bleiben.
        (when (or (and (not old) properties.occluder)
                  (and old (not= old.properties.occluder properties.occluder))
                  (and old properties.occluder (not= old.properties.visible properties.visible))
                  (and old old.occluder-disabled (not node.occluder-disabled))
                  (= options.occluders false))
          (var kind false)
          (when (and (not= options.occluders false)
                     (property-flag properties.occluder))
            (set kind :self)
            (when (= (property-flag properties.visible) false) (set kind :proxy)))
          (engine.set-occluder entity kind))
        ;; Mischart dieser Entity (model blend=, Eigenschaft blend) für alle Teile. Beim Wiedererkennen nur, wenn die
        ;; Datei sie oder das Modell geändert hat; eine Wahl des Spiels (set-entity-blend) bleibt sonst stehen.
        (when (and model (or (and (not old) properties.blend)
                             (and old (or (not= old.properties.blend properties.blend) (not= old.used-model model)))))
          (let [mode (entity-blend-mode properties.blend)]
            (if (= mode false)
                (print (.. "Szene: Knoten '" (tostring node.name) "': unbekannte Mischart " (tostring properties.blend)
                           " (opaque, alpha, add, multiply, multiply2, multiply-add, screen)"))
                (engine.set-entity-blend entity 0 mode))))
        ;; Schatten je Objekt: cast_shadow = false wirft keinen, receives_shadow = false bekommt keinen. Aus
        ;; glTF kommt false als Text; property-flag versteht beides.
        (when (= (property-flag properties.cast-shadow) false) (engine.set-shadow-cast entity false))
        (when (= (property-flag properties.receives-shadow) false) (engine.set-shadow-receive entity false))
        (when (and properties.billboard (not= (property-flag properties.billboard) false))
          (engine.set-billboard entity (if (= properties.billboard "full") :full (= properties.billboard "view") :view
                                          :upright)))
        ;; Himmelsmodell (look sky-model=true).
        (when (= (property-flag properties.sky-model) true) (engine.set-sky-model entity true))
        ;; Bewegungsablauf aus der Komponente animation (Eigenschaften animation, animation-speed,
        ;; animation-loop): beim Aufstellen starten. Beim Wiedererkennen nur, wenn die Datei Ablauf, Schleife,
        ;; Tempo oder Modell geändert hat; eine Wahl des Spiels bleibt sonst stehen. Ohne animation-speed gilt 1,
        ;; auch wenn die Angabe aus der Datei fällt.
        (let [clip properties.animation
              speed (or (tonumber properties.animation-speed) 1)
              old-speed (or (tonumber (and old old.properties old.properties.animation-speed)) 1)
              loop? (not= (property-flag properties.animation-loop) false)
              changed (or (not old) (not= old.properties.animation clip)
                          (not= (not= (property-flag old.properties.animation-loop) false) loop?)
                          (not= old.used-model model))]
          ;; animation.graph (Eigenschaft animation-graph) gibt der Entity einen Animationsgraphen statt eines
          ;; Ablaufs; beim Wiedererkennen nur neu, wenn sich Datei oder Modell geändert haben.
          (let [graph properties.animation-graph]
            (when (and graph (not= (tostring graph) "")
                       (or (not old) (not= old.properties.animation-graph graph) (not= old.used-model model)))
              ;; :scene: rückt ohne Aufruf im Spielskript von selbst vor (Selbstlauf in animation_graphs.fnl).
              (animation-graphs.set-animation-graph entity (tostring graph) {:scene true})))
          (when (and clip (not= (tostring clip) "") (not properties.animation-graph))
            ;; Ohne Überblendung: animation_blend täte bei gleichem Ablauf nichts, dann wirkte weder eine geänderte
            ;; Schleife noch ein beendeter Einmalablauf.
            (when changed (engine.play entity (tostring clip) loop?))
            (when (or changed (not= old-speed speed))
              (engine.set-animation-speed entity speed))))
        ;; Anhängen (auch an einen Knoten des Gerüsts, parent node=) und Ego-Modell an der Kamera (model view=true):
        ;; neu binden; beim Wiedererkennen nur, wenn die Datei die Bindung geändert hat, damit eine im Spiel gelöste
        ;; bleibt (follow-documents, F6). scene_bindings.fnl.
        (bindings.settle node entity old everything options)
        ;; Bühne (look stage=): nach dem Anhängen, damit die eigene Angabe vor der folgenden des Elternteils gilt.
        ;; Die Datei gibt jeder Entity eine Bühne (`file-stage`): die eigene Angabe, auch world (ein angehängtes Kind
        ;; mit stage=world bleibt in der Welt, statt dem Elternteil zu folgen), sonst die des Elternteils, an dem sie
        ;; hängt, sonst die Welt. Beim Wiedererkennen (F6, follow-documents) nur, wenn sich diese Bühne geändert hat (eine Wahl
        ;; des Spiels bleibt sonst stehen): Fällt das Anhängen weg oder wechselt der Elternteil, geht ein Kind ohne
        ;; eigene Angabe mit. Hat die Datei den Elternteil auf eine andere Bühne gestellt, zieht die Engine dessen
        ;; Kinder mit; ein Kind mit eigener Angabe kehrt danach auf seine zurück.
        (let [after (file-stage node properties node.attached-parent everything)
              same (and old (= old.entity entity))
              ;; Ein Knoten aus einer älteren Fassung dieser Schicht (vor F5) kennt file-stage nicht: seine eigene Angabe.
              before (if same
                         (if (not= old.file-stage nil) old.file-stage (or (stage-spec old.properties.stage) false))
                         false)
              own (stage-spec properties.stage)
              parent (and node.attached-parent (. everything node.parent))
              parent-moved (and same parent parent.file-stage-moved)]
          (set node.file-stage after)
          (set node.file-stage-moved (and same (not= after before)))
          (when (or (and (not same) (not= own nil))
                    (and same (not= after before))
                    (and parent-moved (not= own nil)))
            (put-on-stage (.. "Knoten '" (tostring node.name) "'") (or after nil)
                          (fn [name] (engine.set-entity-stage entity name))))))
      ;; Lichtebenen der Entity (model light-layers=): neu setzen; beim Wiedererkennen nur, wenn die Datei sie
      ;; geändert hat (dann auch zurück auf die Vorgabe), damit Ebenen des Skripts bleiben.
      (when entity
        (let [after (layer-numbers properties.light-layers)
              before (and old (layer-numbers old.properties.light-layers))]
          (when (if (and old (= old.entity entity)) (not (same-layers? before after)) after)
            (engine.set-entity-light-layers entity after))))
      ;; Tags aus der Datei (Komponente tags): neu setzen; beim Wiedererkennen nur, wenn die Datei sie geändert hat,
      ;; damit zur Laufzeit gegebene Tags bleiben (follow-documents gleicht ab, F6). Ohne Tags auf beiden Seiten geschieht nichts.
      (when entity
        (let [after (tag-list properties.tags)
              before (tag-list (and old old.properties.tags))]
          (when (and (or (> (length after) 0) (> (length before) 0))
                     (or (not old) (not (same-tag-lists? before after))))
            (tags.set entity after))))
      (let [kept (and old old.thing (not gone) (renew-thing old.thing old node))
            thing (if gone nil
                      kept kept
                      (make-thing node entity))]
        (set node.thing thing)
        (when thing
          (when (and entity (not kept))
            ;; Ein neu gebautes Thing tritt an die Stelle des alten (gleiche Artliste, gleiche Entity): Rang und
            ;; Anlegefolge bleiben über F6; sonst wird es angemeldet.
            (var joined false)
            (when (and old old.thing (not gone) (= old.entity entity))
              (let [replaced (ct.replace old.thing thing)]
                (set joined (not= replaced nil))))
            (when (not joined)
              (let [(ok problem) (ct.join thing instance)]
                (when (not ok)
                  (report-once :thing-join
                               (.. "Szene: Komponente '" (tostring node.name) "' nicht angemeldet: " problem
                                   " (weitere meldet die Engine nicht)"))))))
          ;; Nur wer neu ist, kommt an; was bleibt, weiß schon, wo es ist.
          (when (not kept) (table.insert arrivals [thing node])))
        (settle-extras instance node entity (and (not gone) old) arrivals)
        (settle-script instance node entity (and (not gone) old) arrivals)
        (settle-audio instance node entity (and (not gone) old) (opening-stand-of options node :audios))
        (settle-timeline instance node entity (and (not gone) old))
        ;; Komponente effect (entity_effects.fnl): ein unveränderter Effekt bleibt, sonst endet er und ein neuer
        ;; entsteht; an einer vom Spiel entfernten Entity endet er.
        (set node.effect (if gone (entity-effects.detach (and old old.effect))
                             (entity-effects.settle (and old old.effect) node entity)))
        (when (not gone) (tset instance.by-name node.name (or thing entity node)))
        ;; Kennung der Szenendatei (oder @Knoten) zu demselben wie find: Thing, sonst Entity, sonst der Knoten
        ;; (eine Marke). Knoten aus einer glb allein haben keine.
        (when (and node.key (not gone)) (tset instance.by-id node.key (or thing entity node)))
        (when (and node.key entity (not gone)) (tset instance.ids entity node.key))))))

(fn file-components [node]
  "Die Spielkomponenten eines Knotens aus der Datei in Zeilenfolge, je {:thing :texts} mit den Texten ihrer Zeile:
  die erste aus den Eigenschaften (wie make-thing sie baut), weitere aus node.extras. Für den Spielstand (snapshots:
  nur Felder, die von der Datei abweichen); leer an einer Entity des Skripts (name-entity)."
  (let [result []]
    (when (and node.thing node.properties) (table.insert result {:thing node.thing :texts node.properties}))
    (each [_ extra (ipairs (or node.extras []))]
      (table.insert result {:thing extra.thing :texts extra.texts}))
    result))

(fn keep-named [instance]
  "Kennungen, die das Skript vergeben hat (name-entity), gelten weiter, solange die Datei sie nicht selbst nennt."
  (each [_ key (ipairs (sorted-keys instance.named))]
    (let [entity (. instance.named key)]
      (if (or (not (engine.alive? entity)) (not= (. instance.by-id key) nil))
          (do
            ;; Ein Toter verliert hier seine Einträge samt Besitzer; sie blieben sonst für immer.
            (when (not (engine.alive? entity)) (forget-dead entity))
            (tset instance.named key nil))
          (do (ct.set-owner entity instance)
              (tset instance.by-id key (or (things.thing-of entity) entity))
              (tset instance.ids entity key))))))

(fn live-document [path]
  "Das offene Dokument zu path, dem die Szene folgen darf, sonst nil. Ein geschlossenes Dokument, das nur für das
  Rückgängig im Bestand bleibt (editor_session.detach, doc.detached), gilt nicht: Die Szene folgt dann der Datei."
  (let [doc (and (= (type path) :string) (documents.document-at path))]
    (and doc (not doc.detached) doc)))

(fn instantiate-nodes [nodes options target previous]
  "Macht aus einer Liste von Knoten (wie engine.scene-nodes sie liefert) Entities und Things. target: eine schon
  bestehende Tabelle, die zum Exemplar wird (so bleibt ein Exemplar beim Neuladen dasselbe). previous: die Knoten
  des vorigen Stands nach node-label (Kennung, sonst Name); was es darin schon gibt, bleibt bestehen und wird nur
  angepasst."
  (let [options (or options {})
        instance (or target (empty-scene))
        ;; Eine Welt stellt nur einen Teil der Knoten auf; Eltern stehen dann in der ganzen Liste (all-nodes).
        everything (or options.all-nodes nodes)
        previous-camera instance.camera
        previous-environment instance.environment
        arrivals []
        ;; Die Lichtkartenliste der Szene (Komponente lightmaps) gilt, solange ihre Modelle geladen werden.
        lightmaps (and (not options.baking) (bindings.begin-lightmaps everything))]
    (link-details everything)
    (choose-details everything options.lod)
    (set instance.nodes nodes)
    (set instance.entities [])
    (set instance.lights [])
    (set instance.children [])
    (set instance.by-name {})
    (set instance.by-id {})
    (set instance.ids {})
    (when (not instance.named) (set instance.named {}))
    (set instance.camera nil)
    ;; F6: Figuren, die eine neu aufgestellte Figur nennen, kommen mit (renew-closure); geschachtelte Szenen stellen
    ;; ihre eigene Menge auf, danach gilt wieder diese.
    (local outer-renew renew-also)
    (set renew-also (when previous (renew-closure nodes previous)))
    (each [index node (ipairs nodes)]
      (let [properties node.properties]
        (if (and (or node.detail-of (surface-properties? properties))
                 ;; Eine Fläche oder Zone mit Skript oder Klang bekommt eine unsichtbare Entity, die es trägt; im
                 ;; Editor (Option probe-holders) auch eine Reflexionsprobe, damit der Skaliergriff sie fasst.
                 (or node.detail-of
                     (not (or (holder-needed? properties node options)
                              (and options options.probe-holders properties.reflection-probe)))))
            ;; Trägt nur die Fernfassung eines Mesh, begrenzt das Gitter der Messpunkte für vorberechnetes
            ;; Licht, gibt eine Fläche für Bewuchs vor oder ist ein Decal; nichts davon steht
            ;; selbst in der Welt.
            nil
            properties.scene
            ;; Eine weitere Szene an dieser Stelle; ihre Lichter zählen, ihre Kamera nicht.
            (let [old (and previous (. previous (node-label node)))
                  ;; Dieselbe Szene an derselben Stelle bleibt und bringt sich selbst auf den Stand ihrer Datei.
                  kept (and old old.child (= old.properties.scene properties.scene) (same? old.position node.position)
                            (same? old.rotation node.rotation) (same? old.scale node.scale))
                  child (if kept
                            (do (set old.used true) (renew old.child) old.child)
                            (instantiate properties.scene {:position node.position :rotation node.rotation
                                                           :scale node.scale :camera false :lights options.lights
                                                           :body options.body :lod options.lod :occluders options.occluders :nested true
                                                           :defer-ready options.defer-ready
                                                           :opening-stand (opening-stand-of options node :children)
                                                           :preview-timeline options.preview-timeline
                                                           :view-models options.view-models :baking options.baking}))]
              (set node.child child)
              ;; defer-ready gilt nur für dieses Aufstellen, nicht für ein späteres renew am Kind.
              (when (and child child.options)
                (set child.options.defer-ready nil)
                (set child.options.opening-stand nil))
              (when child
                (table.insert instance.children child)
                (tset instance.by-name node.name child)
                (when node.key (tset instance.by-id node.key child))))
            (do
              (set-up-node instance node options everything previous arrivals)
              (when (and (= node.kind :light) (not= options.lights false))
                (add-light instance node))
              (when (and (= node.kind :camera) (not instance.camera))
                (set instance.camera node))))))
    (set renew-also outer-renew)
    (bindings.end-lightmaps lightmaps)
    ;; Was es in der Datei nicht mehr gibt, verschwindet. Eine Welt stellt mehrere Exemplare aus demselben
    ;; vorigen Stand auf und räumt erst am Ende ab (discard-unused).
    (when (and previous (not options.keep-unused))
      (discard-unused previous))
    (keep-named instance)
    (terrain-nodes instance nodes)
    (scatter-nodes instance nodes)
    (decal-nodes instance nodes)
    (ladder-nodes instance nodes)
    (zone-nodes instance nodes)
    (area-nodes nodes)
    (scripted.bind-zones nodes)
    (choose-environment instance everything options previous previous-environment)
    ;; Erst wenn alles steht, erfahren die Things davon; so finden sie einander schon über den Namen.
    (each [_ arrival (ipairs arrivals)]
      (arrive (. arrival 1) (. arrival 2) instance))
    ;; Das Wegnetz aus der Zeile navigation (entsteht danach in Portionen je Schritt), nach arrive.
    (scene-navigation.settle instance nodes options)
    ;; defer-ready: Ein Spielstand (instantiate mit saved, Kachel mit Gedächtnis) legt erst die Felder der
    ;; Spielkomponenten zurück; ready ruft dann der Aufrufer.
    (when (not options.defer-ready) (scripted.run-ready))
    ;; Beim Neuladen bleibt die Kamera, wo das Spiel sie hat, außer die der Datei wurde verändert.
    (when (and (not= options.camera false)
               (or (not previous) (not instance.camera) (not previous-camera)
                   (not= previous-camera.camera.ortho-height instance.camera.camera.ortho-height)
                   (not (same? previous-camera.position instance.camera.position))
                   (not (same? previous-camera.rotation instance.camera.rotation))))
      (look-through instance))
    instance))

(fn fill [instance path options previous]
  "Liest die Datei und stellt sie in die Welt, in die Tabelle instance hinein; falsch, wenn sie nicht ladbar ist.
  previous: siehe instantiate-nodes."
  (let [position (or options.position [0 0 0])
        rotation (or options.rotation [0 0 0])
        scale (if (= (type options.scale) :number) [options.scale options.scale options.scale]
                  (or options.scale [1 1 1]))
        (nodes document templates) (if options.preview-document
                             (let [data options.preview-document.data
                                   (built dependencies) (sources.nodes-of-document {: path : options} data)]
                               (values built data dependencies))
                             (sources.text-scene? path)
                             (sources.text-nodes path position rotation scale)
                             (engine.scene-nodes path (. position 1) (. position 2) (. position 3)
                                                 (. rotation 1) (. rotation 2) (. rotation 3)
                                                 (. scale 1) (. scale 2) (. scale 3)))]
    (when nodes
      (when (not (or options.preview-document (sources.text-scene? path))) (sources.check-properties path nodes))
      ;; Erst das Gitter der Messpunkte, dann die Objekte: Feste Geometrie trägt sich beim Aufstellen dort ein.
      ;; Reflexionsproben (Komponente reflection-probe) über alle Knoten der Datei; geschachtelte Szenen nennen sie nur.
      (if options.nested
          (bindings.note-nested-probes path nodes)
          (set instance.reflection-probes (bindings.bind-reflection-probes instance path nodes)))
      (when (not options.nested)
        (set instance.probes (prepare-light path nodes (and document (. document.imports 1)
                                                            (. document.imports 1 :path)) instance options)))
      ;; Der Pfad schon beim Aufstellen (Meldungen aus arrive nennen Datei und Zeile).
      (set instance.path path)
      (instantiate-nodes nodes options instance previous)
      (set instance.options options)
      ;; Welche Dateien in diesem Exemplar stecken und in welcher Fassung, samt der geschachtelten und, bei einer
      ;; Szenendatei, der eingebundenen glb.
      (set instance.sources (if options.preview-document {} {path (sources.source-version path)}))
      (when document
        (each [_ entry (ipairs document.imports)]
          (tset instance.sources entry.path (engine.scene-version entry.path))))
      ;; Vorlagen: Ändert sich eine, gilt die Szene als geändert, und F6 führt alle Exemplare nach.
      (each [_ template (ipairs (or templates []))]
        (tset instance.sources template (sources.text-version template)))
      (each [_ child (ipairs instance.children)]
        (each [source version (pairs child.sources)]
          (tset instance.sources source version)))
      (when (not options.nested) (sources.flush-properties))
      true)))

;; Laden im Hintergrund: preload-scene fordert alles an, was eine Szene an Modellen braucht, und kehrt sofort zurück; das
;; Spiel läuft weiter (etwa mit einer Ladeanzeige), bis (loading) 0 meldet. instantiate danach muss nichts mehr lesen.
;; Wer nicht wartet, bekommt trotzdem alles: Was noch fehlt, lädt instantiate selbst.
(var preload-scene nil)

(fn preload-nodes [nodes lod]
  "Fordert die Modelle dieser Knoten an, samt denen eingebetteter Szenen. lod wie die Option von instantiate; wer
  beim Aufstellen automatische Detailstufen verlangt, nennt sie auch hier, damit der Hintergrund sie rechnet."
  (when (not nodes.details-chosen) (choose-details nodes lod))
  (each [_ node (ipairs nodes)]
    (let [model (or node.properties.model node.model)]
      (when node.properties.scene (preload-scene node.properties.scene lod))
      (when model (engine.preload model)))))

(set preload-scene
     (fn [path lod]
       "Fordert alle Modelle der Szenendatei path für das Laden im Hintergrund an; liefert, wie viele jetzt ausstehen.
       lod: wie die Option lod von instantiate."
       (let [nodes (if (sources.text-scene? path) (sources.text-nodes path nil nil nil true)
                         (engine.scene-nodes path 0 0 0 0 0 0 1 1 1))]
         (when nodes (preload-nodes nodes lod))
         (engine.preload-pending))))

(fn loading []
  "Wie viele angeforderte Modelle noch nicht fertig geladen sind."
  (engine.preload-pending))

(set instantiate
     (fn [path options]
       "Liest die Szenendatei path und stellt sie in die Welt; nil, wenn sie nicht ladbar ist. options (freiwillig):
       position, rotation (je drei Zahlen), scale (eine Zahl oder drei), lights false (Lichter der Datei auslassen),
       camera false (ihre Kamera nicht übernehmen), environment false (Einstellungen der Szene aus einer
       Szenendatei nicht übernehmen), lod (automatische Detailstufen: auto, none oder eine
       Schwelle in Bildpunkten), on-reload (Funktion, die das Exemplar bekommt, nachdem es wegen
       einer geänderten Datei neu aufgestellt wurde, oder das Exemplar und die Menge der Modelle, wenn sich
       Materialwerte gezeigter Modelle änderten), saved (ein Abzug aus snapshots.capture: Spielstand laden; die
       Felder der Spielkomponenten liegen schon, wenn ready läuft, danach kommt der ganze Abzug darüber),
       preview-timeline (Pfad einer Zeitleiste: Eine modellose Entity, deren Komponente timeline diesen Pfad nennt,
       bekommt ihren unsichtbaren Träger auch im Editor, wo keine Zeitleiste läuft. Im Spiel ändert die
       Angabe nichts, sie wird dort nicht gesetzt)."
       (let [given (or options {})
             saved given.saved
             options (if (= saved nil) given
                         (collect [key value (pairs given)] (when (not= key :saved) (values key value))))
             instance (empty-scene)]
         (when saved
           (set options.defer-ready true)
           (set options.opening-stand saved))
         (when (fill instance path options)
           (when (not options.nested) (table.insert live instance))
           (when saved
             ;; Erst die Felder (ready sieht die geladenen Werte), dann ready, dann der ganze Abzug: Lage, Körper,
             ;; Mover, Köpfe und noch einmal die Felder, falls ready sie überschrieben hat. Ein Fehler im Abzug lässt
             ;; die Szene stehen und gibt sie zurück, mit Meldung.
             (set options.defer-ready nil)
             (set options.opening-stand nil)
             (let [snapshots (require :snapshots)
                   (fields-ok fields-problem) (pcall snapshots.restore-fields-of instance saved)
                   _ (scripted.run-ready)
                   (ok problem) (if fields-ok (pcall snapshots.restore instance saved) (values false fields-problem))]
               (when (not ok)
                 (print (.. "Spielstand: " path " nicht vollständig geladen (" (tostring problem)
                            "); die Szene steht, wie die Datei sie aufstellt")))))
           instance))))

(fn instances-of [instance path]
  "Die Exemplare der Vorlage path in der Szene, in der Folge der Datei: je Exemplar dasselbe wie by-id für
  seine Kennung (Thing der Wurzel, sonst Entity, sonst Knoten), auch geschachtelte. Nach dem Aufstellen gibt es keine
  Vorlage mehr, nur Entitäten; die Szene weiß, welche Wurzel woher kam. Läuft nicht je Schritt (legt eine Liste an)."
  (icollect [_ node (ipairs (or instance.nodes []))]
    (when (and (= node.prefab path) node.key) (. instance.by-id node.key))))

(method find [(instance Scene) name]
  "Was unter diesem Namen in der Szene steht: das Thing, sonst die Entity, bei einer geschachtelten Szene deren
  Exemplar, bei einem leeren Knoten (etwa einer Marke für einen Startpunkt) der Knoten selbst mit position."
  (. instance.by-name name))

(fn collect-scenes [instance owners]
  "Trägt diese Szene samt Kindern in die Menge ein: Der Besitzerfilter ist dann ein Nachschlagen je Eintrag, kein
  Durchlauf über den Kinderbaum."
  (tset owners instance true)
  (each [_ child (ipairs instance.children)] (collect-scenes child owners))
  owners)

(fn in-scenes? [owners owner]
  (= true (. owners owner)))

(method each-of [(instance Scene) the-type callback]
  "Alle Komponenten unter dem Typ aus dieser Szene samt Kindern: nach Arten, darin in Anlegefolge."
  (ct.each-of the-type callback in-scenes? (collect-scenes instance {})))

(set clear
     (fn [instance]
    (each [_ child (ipairs instance.children)]
      (clear child))
    ;; Galt ihr Wegnetz, übernimmt die nächste Szene mit einer Zeile navigation.
    (scene-navigation.forget instance)
    (each [_ node (ipairs (or instance.nodes []))]
      (entity-effects.detach node.effect))
    (each [_ entity (ipairs instance.entities)]
      ;; Was das Spiel schon entfernt hat, kennt die Engine an der veralteten Kennung; seine Einträge samt Besitzer
      ;; räumt forget trotzdem (sonst blieben sie für immer, etwa das Kind, das mit seinem Elternteil starb).
      (if (engine.alive? entity) (things.despawn entity) (forget-dead entity)))
    (each [_ id (ipairs instance.lights)]
      (remove-scene-light instance id))
    (clear-areas instance)
    (set instance.entities [])
    (set instance.children [])
    (set instance.lights [])
    (set instance.by-name {})
    (set instance.by-id {})
    (set instance.ids {})
    ;; Roh vergleichen: owner-of liefert für Tote nil, ihr Besitzer bliebe sonst stehen.
    (each [_ entity (pairs instance.named)]
      (when (= (ct.raw-owner entity) instance) (ct.set-owner entity nil)))
    (set instance.named {})))

(method release [(instance Scene)]
  "Entfernt alles, was instantiate angelegt hat, samt geschachtelter Szenen; Lichter werden ausgeschaltet."
  (clear instance)
  (scene-probes.release instance)
  (bindings.release-reflection-probes instance)
  (each [index candidate (ipairs live)]
    (when (= candidate instance) (table.remove live index))))

(set renew
     (fn [instance]
       "Bringt ein aufgestelltes Exemplar auf den Stand seiner Datei und behält dabei alles, was es schon gibt:
       Entities und Things bleiben dieselben, mit allem, was das Spiel an ihnen verändert hat. Aus der Datei kommt
       nur, was sich dort geändert hat (Ort, Modell, Körper, Eigenschaften), was neu ist, und es verschwindet, was
       dort fehlt. Falsch, wenn die Datei nicht ladbar ist; dann bleibt alles, wie es war."
       (let [previous {}]
         ;; Wiedererkannt wird an der Kennung der Szenendatei, sonst am Namen; kommt einer doppelt vor, gilt er für
         ;; keinen.
         (each [_ node (ipairs (or instance.nodes []))]
           (set node.used nil)
           (let [label (node-label node)]
             (tset previous label (if (= (. previous label) nil) node false))))
         ;; Lichter haben keinen Zustand im Spiel: Sie entstehen neu.
         (each [_ id (ipairs instance.lights)]
           (remove-scene-light instance id))
         (fill instance instance.path instance.options previous))))

(fn refresh-one [instance renewed]
  (var stale false)
  (each [source version (pairs instance.sources)]
    (when (not= (sources.source-version source) version) (set stale true)))
  (when stale
    (let [updated (renew instance)]
      (when updated
        (print (.. "Szene auf den Stand der Datei gebracht: " instance.path))
        (if (= (type renewed) :function) (renewed instance)
            instance.options.on-reload (instance.options.on-reload instance)))))
  (when (and (= engine.state.probe-owner instance) (. engine.state.probe-bindings instance))
    (let [record (. engine.state.probe-bindings instance)]
      (prepare-light instance.path (or instance.nodes []) record.fallback instance
                     {:placed true :light-window instance.options.light-window}))))

(fn refresh [renewed]
  "Stellt jede Szene neu auf, deren Datei (oder eine darin geschachtelte) seit dem Aufstellen neu gelesen wurde.
  materials.reload-end ruft das nach dem Neuladen der Assets auf (F6), auch wenn sich nur Szenendateien als Text geändert
  haben. renewed: Funktion, die jedes neu aufgestellte Exemplar bekommt statt seines on-reload (F6: material_users ruft
  danach); ohne sie, auch mit anderem als einer Funktion, ruft refresh selbst. Gegangen wird über eine Kopie: Ein Haken darf Szenen freigeben."
  (sources.refresh-texts)
  (each [_ instance (ipairs (icollect [_ standing (ipairs live)] standing))]
    (when (accumulate [there false _ other (ipairs live) &until there] (= other instance))
      (refresh-one instance renewed))))

(fn entity-in [what]
  (if (= (type what) :number) what (= (type what) :table) what.entity nil))

(fn id-of [instance what]
  "Die Kennung, unter der ein Objekt (Thing oder Entity) in der Szene steht: aus der Szenendatei (Kennung oder
  @Knoten) oder von name-entity; nil ohne Kennung (Knoten einer glb allein, Entities des Skripts)."
  (let [entity (entity-in what)]
    (when (and entity (engine.alive? entity)) (. instance.ids entity))))

(fn name-entity [instance what key]
  "Gibt einer Entity, die das Skript angelegt hat, eine Kennung in der Szene: by-id und id-of finden sie, und der
  Spielstand der Szene (snapshots.capture) nimmt sie unter dieser Kennung mit. Nach dem Laden legt das Skript sie neu
  an und benennt sie wieder, bevor der Abzug darüberkommt. Liefert wahr, sonst nil und den Grund (keine Kennung,
  vergeben, Entity fort)."
  (let [entity (entity-in what)]
    (if (scene-text.id-problem key) (values nil (.. "name-entity: " (scene-text.id-problem key)))
        (not (and entity (engine.alive? entity))) (values nil (.. "name-entity: die Entity für " key " gibt es nicht"))
        (and (not= (. instance.by-id key) nil) (not= (. instance.named key) entity))
        (values nil (.. "name-entity: " key " ist in der Szene schon vergeben"))
        (let [known (. instance.ids entity)] (and known (not= (. instance.named known) entity)))
        (values nil (.. "name-entity: die Entity hat aus der Datei schon die Kennung " (. instance.ids entity)))
        (do
          (let [before (. instance.ids entity)]
            (when (and before (= (. instance.named before) entity))
              (tset instance.named before nil)
              (tset instance.by-id before nil)))
          (when (not instance.named) (set instance.named {}))
          (ct.set-owner entity instance)
          (tset instance.named key entity)
          (tset instance.by-id key (or (things.thing-of entity) what))
          (tset instance.ids entity key)
          true))))


;; Helfer für scene_sources (Folgen der Dokumente); F5 lädt beide Module neu und ruft link wieder.
(sources.link {: known-type? : add-light : own-light? : remove-scene-light : renewed-whole? : node-changed?
               : discard-unused : set-up-node : keep-named
               : live-document : instantiate-nodes : arrive})

(fn start-scene [options]
  "Stellt die Szene auf, die project.game als start-scene nennt, und liefert das Exemplar; nil ohne diese
  Angabe oder wenn sich die Datei nicht aufstellen lässt. options wie bei instantiate. Trägt eine Entity der Datei
  die Komponente streaming, öffnet es sie als Welt (worlds.world, worlds.follow-figure), die selbst der Spielfigur
  folgt, und liefert die World (find, release und by-id wie bei einer Szene); position, rotation und scale wirken
  bei einer Welt nicht."
  (let [path (engine.project-setting "start-scene")]
    (when path
      (if (and (sources.text-scene? path) (sources.streaming-document? path))
          (let [worlds (require :worlds)
                opened (worlds.world path options)]
            (sources.drop-held)
            (when opened (worlds.follow-figure opened)))
          (let [instance (instantiate path options)]
            (sources.drop-held)
            instance)))))

{: Scene : entity-blend-mode : instantiate : start-scene : instantiate-nodes : prepare-light : release : find : each-of : arrive : look-through : refresh : renew
 : preload-scene : preload-nodes : choose-details : loading : remember : discard-unused : surfaces : property-flag
 :text-scene? sources.text-scene? :text-nodes sources.text-nodes :text-version sources.text-version
 : stable-key : node-label : id-of : name-entity : instances-of
 :open-document sources.open-document :follow-documents sources.follow-documents :reapply-ids sources.reapply-ids
 : settle-all-params : entity-params
 :document-reader sources.document-reader : probe-spacing : file-components}
