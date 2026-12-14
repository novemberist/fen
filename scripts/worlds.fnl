;; Große Welten: eine Szenendatei, von der immer nur steht, was um einen Punkt herum liegt. Die Welt ist in
;; quadratische Kacheln geteilt; stream stellt die Kacheln um den Punkt auf und räumt entfernte ab.
;;
;;   (local {: world : stream : settle} (require :worlds))
;;   (local {: find : release} (require :scenes))          ; dieselben Namen wie für Szenen
;;   (set state.world (world "assets/scenes/city.glb" {:cell 60 :radius 3}))   ; in init; liefert eine World
;;   (stream state.world x z)               ; in update, etwa am Ort der Figur
;;   (settle state.world x z)               ; nach einem Sprung an einen anderen Ort: alles dort sofort aufstellen
;;   (find state.world "Figur")             ; wie bei einer Szene, für alles, was gerade steht
;;   (release state.world)
;;
;; Ohne Code: Eine Szenendatei mit der Komponente streaming (cell, radius, active) an einer Entity öffnet
;; scenes.start-scene als Welt, die selbst der Spielfigur folgt (follow-figure, unten); das Skript ruft dann weder world
;; noch stream noch settle. Öffnet ein Skript eine solche Datei mit world, gelten die Felder der Komponente, soweit
;; die Optionen sie nicht nennen; nachgeladen wird dann mit stream.
;;
;; In Blender bleibt die Welt eine Datei; geteilt wird beim Aufstellen nach dem Ort der Objekte: Ein Objekt gehört
;; zu der Kachel, in der die Mitte seines Modells liegt, und was an ihm hängt (attach), kommt mit. Immer stehen:
;; Lichter, Kameras, leere Objekte (Marken) und alles mit der Eigenschaft always = true (etwa die Spielfigur). Alles
;; Übrige gilt wie bei scenes.instantiate: Typen, Körper, Detailstufen, geschachtelte Szenen.
;;
;; Einstellungen (alle freiwillig):
;;   cell       Kantenlänge einer Kachel (Vorgabe 64)
;;   radius     so viele Kacheln weit um den Punkt steht die Welt (Vorgabe 3); abgeräumt wird eine Kachel weiter
;;              draußen, damit an einer Grenze nichts hin- und herspringt
;;   per-step   so viele Portionen stellt ein Aufruf von stream höchstens auf (Vorgabe 2): Das Aufstellen verteilt
;;              sich über mehrere Schritte, statt in einem zu rucken
;;   portion    so viel Arbeit steckt höchstens in einer Portion (Vorgabe 24): Ein Objekt zählt 1, eines mit einem
;;              Netz als Körper 4. Eine Kachel mit mehr wird in mehreren Schritten aufgestellt; was aneinander hängt
;;              (attach), bleibt zusammen. Gezählt wird Arbeit, nicht Zeit: So steht in jedem Lauf dasselbe.
;;   wait       so viele Schritte wartet eine Kachel höchstens darauf, dass das Laden im Hintergrund ihre Modelle
;;              gelesen hat, bevor sie aufgestellt wird. Ohne Angabe wartet sie, solange der Hintergrund noch liest:
;;              Das Spiel liest dann nie selbst und hält nie dafür an, eine Kachel kann bei hohem Tempo aber später
;;              erscheinen. Mit einer Zahl liest das Spiel nach so vielen Schritten selbst. In festen Zeitschritten
;;              gilt 0, damit Prüfläufe nicht vom Tempo des Ladens abhängen.
;;   lod        automatische Detailstufen für die Modelle der Welt: "auto", "none" oder eine Schwelle in
;;              Bildpunkten (wie die Option lod von scenes.instantiate; Vorgabe: nichts, also aus)
;;   far        wahr: Anstelle jeder Kachel, die nicht steht, zeigt die Welt einen Platzhalter: je Objekt einen
;;              Quader in seinen Maßen und seiner Farbe, alle Quader einer Kachel als ein Modell. So endet die Welt
;;              in der Ferne nicht am Rand des Aufgestellten. Die Farben stehen in einer Datei neben der Szene
;;              (city.far zu city.glb); ohne sie sind die Quader grau.
;;   far-min    Objekte, deren größte halbe Kante kleiner ist, bekommen keinen Quader (Vorgabe 1.5)
;;   active     so viele Kacheln weit um den Punkt bewegt sich etwas (Ring A); weiter draußen steht, was beweglich
;;              ist, fest (engine.set-active-area): Kisten, Fahrzeuge und NPCs ruhen, kollidieren aber. NPCs aus
;;              npcs.fnl halten dort an, auch fern jeder Kachel. Höchstens radius - 2, damit alles,
;;              worauf etwas Bewegliches steht, selbst steht; ein größerer Wert wird mit einer Meldung darauf
;;              gesenkt. Ohne Angabe bewegt sich alles. Die Welt hat dabei einen Bereich für alle: Wer
;;              zwei Welten mit active öffnet, bekommt den der zuletzt gestreamten.
;;   light-window   das indirekte Licht als Fenster um die Kamera statt als ein Gitter über die ganze Welt, für
;;              Welten, die dafür zu groß sind: {:half 48 :low -2 :high 30 :spacing 4} (halbe Breite waagerecht,
;;              Höhe von bis, Abstand der Messpunkte; siehe engine.light-window). Ohne die Angabe gilt die
;;              .probes-Datei neben der Szene oder das Objekt mit der Eigenschaft probes.
;;   on-reload  Funktion, die die Welt bekommt, nachdem sie wegen einer geänderten Datei neu aufgestellt wurde (F6);
;;              mit der Menge der Modelle dahinter, wenn sich Materialwerte gezeigter Modelle änderten
;;   dazu die Einstellungen von scenes.instantiate (lights, camera, body)
;;
;; Die Welt merkt sich, was das Spiel in einer Kachel verändert hat, wenn sie abgeräumt wird, und stellt es beim
;; nächsten Aufstellen wieder her: Eingesammeltes bleibt fort, verschobene Kisten liegen, wo sie lagen (ab einem
;; Zentimeter Abweichung von der Datei), Ausgeblendetes bleibt ausgeblendet, ein Bewegungsablauf läuft an seiner
;; Stelle weiter; Türen, Aufzüge und Plattformen aus der Datei (type = Mover, movers.fnl) behalten Ziel, Fortschritt,
;; Haltezeit und Schloss, und ihre Tür in der Wegfindung bleibt dieselbe.
;; Eigene Felder eines Things übersteht das Abräumen, wenn sein Typ es festlegt:
;;   (method keep [(c Crystal)] {:value c.value})          ; was sich die Welt merken soll (schlichte Daten)
;;   (method recall [(c Crystal) data] (set c.value data.value))
;; Ein Objekt gehört dabei zu der Kachel, in der es in der Datei liegt: Eine Kiste, die weit in eine andere Kachel
;; geschoben wurde, verschwindet mit ihrer eigenen und steht wieder da, wenn diese zurückkommt.
;; Das Gedächtnis ist schlichte Daten: (capture world) liefert es samt allem, was gerade steht, für einen
;; Spielstand (saves.fnl), (restore world abzug) legt es über eine frisch geöffnete Welt.
;; Wird die Datei im laufenden Spiel neu gelesen (F6), bleibt dagegen erhalten, was gerade steht: Entities und
;; Things sind danach dieselben, mit allem, was das Spiel an ihnen verändert hat; aus der Datei kommt nur, was sich
;; dort geändert hat (wie bei Szenen). Ein Objekt, das dabei in eine andere Kachel wandert, bleibt dasselbe.
;; stream erzeugt nichts, solange der Punkt in seiner Kachel bleibt und nichts mehr aufzustellen ist.
(import-macros {: generic : method : mutable-struct} :types-macros)
(local engine (require :engine))
(local scenes (require :scenes))
(local c engine.raw)
(local {: find : release} scenes)
(local bindings (require :scene_bindings))
(local snapshots (require :snapshots))
(local areas (require :areas))
;; Überall, wo die Folge der Kacheln Entities anlegt oder entfernt, geht es über sorted-keys statt über pairs: Deren
;; Folge über Textschlüssel („x:z“) würfelt LuaJIT in jedem Lauf neu, und frei gewordene Plätze vergibt die Engine in
;; der Folge neu, in der sie frei wurden.
(local {: sorted-keys} (require :keys))
;; Die Farben der Platzhalter in der Ferne (.far) liest ein eigenes Modul ohne Engine; den Pfad löst diese Datei auf.
(local far-colors (require :far_colors))
;; Welt als Datei (Komponente streaming): Quelle des Nachladens und Schritt ohne Spielskript.
(local entity-scripts (require :entity_scripts))
(local scene-navigation (require :scene_navigation))

;; Eine geöffnete Welt: ihre Datei und Einstellungen, alle Knoten, die Kacheln (cells) und was davon steht (loaded,
;; base für den Teil, der immer steht), die Warteschlange und die Kachel, um die zuletzt geplant wurde.
(mutable-struct World [path options cell radius per-step scene nodes version loaded loaded-count queue at-x at-z
                       cells cell-options base probes reflection-probes wait waited base-nodes memory far area active-warned greenery
                       imports active follow follow-x follow-z by-id from-file]
  "Legt eine geöffnete Welt mit Datei, Einstellungen und Kacheln an. Gewöhnlich öffnet world sie.")

;; Geöffnete Welten in Anlegefolge; unabhängig davon, wo das Spiel sie hält, über F5 hinweg.
(local live (or (rawget _G :__engine-worlds)
                (let [fresh []]
                  (rawset _G :__engine-worlds fresh)
                  fresh)))
(fn clear-worlds []
  (for [index (length live) 1 -1] (table.remove live index)))
(engine.on-clear :worlds clear-worlds)

(generic stream [world & rest])
(generic settle [world & rest])
;; Was sich die Welt von einem Thing merkt, wenn seine Kachel abgeräumt wird (schlichte Daten oder nil für nichts),
;; und wie es das Gemerkte nach dem Aufstellen zurückbekommt.
(generic keep [thing])
(generic recall [thing & rest])
(method keep [thing]
  "Liefert, was die Welt sich von einem Thing merkt (abgeräumte Kachel, Spielstand). Schlichte Daten oder nil;
  Methoden je Typ legen es fest, die Vorgabe merkt nichts."
  nil)
(method recall [thing data]
  "Gibt einem Thing nach dem Aufstellen zurück, was keep sich gemerkt hat. Methoden je Typ legen es fest; die
  Vorgabe tut nichts."
  nil)

(fn key-of [x z]
  (.. x ":" z))

(fn sort-into-cells [world nodes]
  "Verteilt die Knoten auf Kacheln und auf den Teil, der immer steht."
  (let [size world.cell
        roots []
        always []
        base []
        cells {}]
    ;; Was an seinem Elternobjekt hängt (attach), gehört in dessen Kachel und erbt dessen Wurzel; Eltern stehen vor
    ;; ihren Kindern. Alles andere wird für sich einsortiert, auch wenn es in der Datei unter einem Objekt steht.
    (each [index node (ipairs nodes)]
      (let [root (if (and node.parent (scenes.property-flag node.properties.attach)) (. roots node.parent) index)]
        (tset roots index root)
        (when (or (not= node.kind :mesh) (scenes.property-flag node.properties.always))
          (tset always root true))))
    (let [limit (or world.options.portion 24)
          mesh-bodies (= world.options.body "mesh")
          ;; Je Wurzelindex die Portion, in der das Elternobjekt steht: Angehängtes kommt dorthin, auch wenn
          ;; inzwischen eine Fortsetzung begonnen hat.
          home {}]
      (set world.greenery {:plans [] :groups {} :filled {} :count 0})
      (each [index node (ipairs nodes)]
        (let [root (. roots index)
              plan (areas.scatter-plan node index)]
          (if plan
              ;; Eine Fläche mit Bewuchs gehört keiner Kachel: Jede Kachel bekommt beim Aufstellen ihr Stück davon.
              (table.insert world.greenery.plans plan)
              (. always root)
              (table.insert base node)
              ;; Sortiert wird nach der Mitte des Modells, nicht nach dem Ursprung des Objekts: Szenen aus anderen
              ;; Werkzeugen legen oft alle Objekte mit demselben Ursprung ab.
              (let [origin (or (. nodes root :center) (. nodes root :position))
                    x (math.floor (/ (. origin 1) size))
                    z (math.floor (/ (. origin 3) size))
                    key (key-of x z)
                    cost (if (or (= node.properties.body "mesh") (and mesh-bodies (= node.kind :mesh) (not node.properties.body))) 4 1)]
                (when (not (. cells key)) (tset cells key {: x : z :nodes [] :units 0 :last key}))
                (let [first (. cells key)]
                  (var cell (if (= root index) (. cells first.last) (or (. home root) (. cells first.last))))
                  ;; Eine volle Portion bekommt eine Fortsetzung mit eigenem Schlüssel; nur vor einem Objekt, das für
                  ;; sich steht, damit Angehängtes bei seinem Elternobjekt bleibt.
                  (when (and (>= cell.units limit) (= root index))
                    (when (not first.more) (set first.more []))
                    (let [next-key (.. key "/" (+ 2 (length first.more)))]
                      (table.insert first.more next-key)
                      (set first.last next-key)
                      (set cell {: x : z :nodes [] :units 0})
                      (tset cells next-key cell)))
                  (when (= root index) (tset home index cell))
                  (table.insert cell.nodes node)
                  (set cell.units (+ cell.units cost))))))))
    (set world.cells cells)
    base))

;; Bis hierher (in jeder Richtung vom Ursprung) rechnet die Engine mit 32 Bit genau genug: Bei 4 km liegen
;; benachbarte Zahlen 0,24 mm auseinander, bei 8 km schon 0,49 mm, und langsames Kriechen fester Körper geht verloren.
(local world-limit 4096)

(fn warn-far [world nodes]
  "Nennt einmal, wie viele Objekte der Welt jenseits der Grenze liegen."
  (var count 0)
  (each [_ node (ipairs nodes)]
    (let [origin (or node.center node.position)]
      (when (and origin (or (> (math.abs (. origin 1)) world-limit) (> (math.abs (. origin 3)) world-limit)))
        (set count (+ count 1)))))
  (when (> count 0)
    (print (string.format "worlds: %d Objekte in %s liegen weiter als %d vom Ursprung; dort rechnet die Physik ungenau"
                          count world.path world-limit))))

(fn hold-nodes [nodes]
  "Hält die Modelle dieser Knoten fest: Sie bleiben geladen, bis drop-nodes sie loslässt."
  (each [_ node (ipairs nodes)]
    (let [model (or node.properties.model node.model)]
      (when model (engine.hold-model model)))))

(fn drop-nodes [nodes]
  (each [_ node (ipairs nodes)]
    (let [model (or node.properties.model node.model)]
      (when model (engine.drop-model model)))))

;; --- Platzhalter für die Ferne ---

;; Zählt mit, damit jeder Platzhalter einen eigenen Namen bekommt, auch nach einem Neuladen der Datei.
(local far-serial (or (rawget _G :__engine-far-serial)
                      (let [fresh {:next 0}]
                        (rawset _G :__engine-far-serial fresh)
                        fresh)))

(fn prepare-light [world nodes]
  "Die Messpunkte der Welt: mit der Einstellung light-window ein Fenster um die Kamera, sonst wie bei einer Szene.
  Die Reflexionsproben (Komponente reflection-probe) aller Knoten der Welt gelten in beiden Fällen auf einmal; die
  Kacheln binden keine."
  (set world.reflection-probes (bindings.bind-reflection-probes world world.path nodes))
  (scenes.prepare-light world.path nodes (. (or world.imports []) 1) world world.options))

(fn first-key [key]
  "Der Schlüssel der Kachel, zu der eine Portion gehört."
  (or (key:match "^([^/]+)/") key))

(fn show-far [world key]
  "Zeigt den Platzhalter der Kachel, solange nicht alle ihre Portionen stehen."
  (when world.far
    (let [first (first-key key)
          placeholder (. world.far first)
          cell (. world.cells first)]
      (when (and placeholder cell)
        (var standing (not= (. world.loaded first) nil))
        (each [_ more-key (ipairs (or cell.more []))]
          (when (not (. world.loaded more-key)) (set standing false)))
        (engine.set-visible placeholder.entity (not standing))))))

(fn drop-far [world]
  (when world.far
    ;; In fester Folge (sorted-keys): Die Plätze der Entities werden in dieser Folge frei.
    (each [_ key (ipairs (sorted-keys world.far))]
      (let [placeholder (. world.far key)]
        (engine.despawn placeholder.entity)
        (engine.drop-model placeholder.model)))
    (set world.far nil)))

(fn build-far [world]
  "Baut je Kachel einen Platzhalter aus den Maßen ihrer Objekte, ohne ein Modell zu laden."
  (drop-far world)
  (when world.options.far
    (let [colors (far-colors.read (engine.asset-file (far-colors.file-of world.path)))
          least (or world.options.far-min 1.5)
          size world.cell]
      (set world.far {})
      ;; In fester Folge (sorted-keys): Jeder Platzhalter ist eine Entity und ein Modell mit laufender Nummer.
      (each [_ key (ipairs (sorted-keys world.cells))]
        (when (= (first-key key) key)
          (let [cell (. world.cells key)
                centre-x (* (+ cell.x 0.5) size)
                centre-z (* (+ cell.z 0.5) size)]
            (var boxes 0)
            (engine.far-begin)
            (each [_ part-key (ipairs [key (unpack (or cell.more []))])]
              (each [_ node (ipairs (. world.cells part-key :nodes))]
                ;; Fassungen für die Ferne (_lod) stehen selbst nicht in der Welt, und was ausgeblendet ist
                ;; (unsichtbare Wände, Verdecker), zeigt auch die Ferne nicht.
                (when (and (= node.kind :mesh) node.bounds-half node.center (not node.detail-of)
                           (not= (scenes.property-flag node.properties.visible) false))
                  (let [half-x (* (. node.bounds-half 1) (math.abs (. node.scale 1)))
                        half-y (* (. node.bounds-half 2) (math.abs (. node.scale 2)))
                        half-z (* (. node.bounds-half 3) (math.abs (. node.scale 3)))
                        color (or (. colors node.name) [0.5 0.5 0.5])]
                    (when (>= (math.max half-x half-y half-z) least)
                      (engine.far-box (- (. node.center 1) centre-x) (. node.center 2) (- (. node.center 3) centre-z)
                                      half-x half-y half-z (. node.rotation 2)
                                      (. color 1) (. color 2) (. color 3))
                      (set boxes (+ boxes 1)))))))
            (when (> boxes 0)
              (set far-serial.next (+ far-serial.next 1))
              (let [model (.. "far:" far-serial.next ":" key)]
                (when (engine.far-finish model)
                  ;; Festgehalten, damit das Modell mit der Welt wieder frei werden kann.
                  (engine.hold-model model)
                  (let [entity (engine.spawn model)]
                    (engine.set-position entity centre-x 0 centre-z)
                    (tset world.far key {: entity : model})))))))))
    (each [key _ (pairs world.loaded)] (show-far world key))))

(fn tile-standing? [world first]
  "Ob alle Portionen der Kachel stehen."
  (let [cell (. world.cells first)]
    (var standing (and cell (not= (. world.loaded first) nil)))
    (when cell
      (each [_ more-key (ipairs (or cell.more []))]
        (when (not (. world.loaded more-key)) (set standing false))))
    standing))

(fn prepare-greenery [world]
  "Legt die Schichten für die Flächen mit Bewuchs an, noch ohne Exemplare (die kommen je Kachel)."
  (each [_ plan (ipairs world.greenery.plans)]
    (set plan.layers (areas.scatter-layers plan.path plan.settings plan.amount plan.seed))))

(fn grow-tile [world first]
  "Verteilt in jeder Fläche mit Bewuchs das Stück, das in der Kachel liegt, sobald alle ihre Portionen stehen (die
  Höhe kommt von ihrer Kollision). Jede Zelle wird dieselbe wie beim Verteilen über die ganze Fläche."
  (let [g world.greenery
        cell (. world.cells first)]
    (when (and g cell (not (. g.filled first)) (tile-standing? world first))
      (when (not (. g.groups first))
        (set g.count (+ g.count 1))
        (tset g.groups first g.count))
      (let [group (. g.groups first)
            size world.cell
            x0 (* cell.x size)
            z0 (* cell.z size)
            x1 (+ x0 size)
            z1 (+ z0 size)]
        (each [_ plan (ipairs g.plans)]
          (let [[a0 b0 a1 b1] plan.area]
            (when (and (< x0 a1) (> x1 a0) (< z0 b1) (> z1 b0))
              (let [ground (and plan.ground
                                (or (find world.base plan.ground)
                                    ;; Das ground-Objekt kann in einer späteren Portion derselben Kachel stehen.
                                    (accumulate [hit nil _ key (ipairs [first (unpack (or cell.more []))]) &until hit]
                                      (when (. world.loaded key) (find (. world.loaded key) plan.ground)))))
                    ground-entity (if (= (type ground) :number) ground ground ground.entity -1)]
                (each [_ entry (ipairs (or plan.layers []))]
                  (engine.set-scatter-part entry.layer group x0 z0 x1 z1))
                (areas.fill-layers plan.layers plan.area plan.top ground-entity)
                (each [_ entry (ipairs (or plan.layers []))]
                  (engine.set-scatter-part entry.layer 0 0 0 0 0)))))))
      (tset g.filled first true))))

(fn wither-tile [world first]
  "Nimmt den Bewuchs der Kachel wieder heraus."
  (let [g world.greenery]
    (when (and g (. g.filled first))
      (let [group (. g.groups first)]
        (each [_ plan (ipairs g.plans)]
          (each [_ entry (ipairs (or plan.layers []))]
            (engine.remove-scatter-part entry.layer group))))
      (tset g.filled first nil))))

(fn drop-greenery [world]
  "Räumt alle Schichten des Bewuchses ab."
  (when world.greenery
    (each [_ plan (ipairs world.greenery.plans)]
      (each [_ entry (ipairs (or plan.layers []))]
        (engine.remove-scatter entry.layer))
      (set plan.layers nil))
    (set world.greenery.filled {})))

(fn source-nodes [world]
  (if (scenes.text-scene? world.path)
      ;; Eine Szenendatei als Text: ihre Knoten wie die einer glb; die glb unter import und die Vorlagen
      ;; (in imports.templates) zählen zur Fassung.
      (let [(nodes document templates) (scenes.text-nodes world.path)]
        (when nodes
          (set world.imports (icollect [_ entry (ipairs document.imports)] entry.path))
          (set world.imports.templates templates))
        nodes)
      (engine.scene-nodes world.path 0 0 0 0 0 0 1 1 1)))

(local no-templates [])

(fn world-version [world]
  "Fassung der Datei der Welt: wie oft sie neu gelesen wurde; bei einer Szenendatei als Text samt ihrer glb (die
  Fassungen zählen nur aufwärts, die Summe ändert sich also mit jeder). Läuft je Schritt und legt nichts an."
  (if world.imports
      (do
        (var sum (scenes.text-version world.path))
        (each [_ path (ipairs world.imports)] (set sum (+ sum (engine.scene-version path))))
        (each [_ path (ipairs (or world.imports.templates no-templates))] (set sum (+ sum (scenes.text-version path))))
        sum)
      (c.engine_scene_version world.scene)))

;; Welt als Datei: die Komponente streaming einer Szenendatei (node.streaming, Felder cell, radius, active). Was das
;; Skript an world selbst nennt, gilt vor ihr; ohne Komponente bleibt alles wie die Optionen es sagen.
(fn file-settings [nodes]
  "Die Felder der ersten Entity mit streaming, oder nil."
  (var found nil)
  (each [_ node (ipairs nodes) &until found]
    (when node.streaming (set found node.streaming)))
  found)

(fn apply-file-settings [world nodes opening]
  "Übernimmt radius und active aus der Komponente streaming (beim Öffnen auch cell). Eine geänderte Kachelgröße
  gilt nach dem Neuladen (F6) nicht: Die Kacheln und ihr Gedächtnis hängen an ihr; das meldet eine Zeile. Eine Welt,
  deren Datei die Komponente nie trug, bleibt unberührt (auch ein vom Skript gesetztes world.radius)."
  (let [settings (file-settings nodes)
        options world.options
        given (or settings {})]
    (when settings
      (set world.from-file true)
      (let [cell (or options.cell given.cell 64)]
        (if opening (set world.cell cell)
            (not= cell world.cell)
            (print (.. "worlds: streaming cell=" cell " gilt erst nach einem Neustart des Spiels (es bleibt "
                       world.cell ")")))))
    (when world.from-file
      (set world.radius (or options.radius given.radius 3))
      (let [active (or options.active given.active)]
        (when (not= active world.active)
          (set world.active active)
          (set world.active-warned false)
          ;; Ohne active bewegt sich wieder alles: den Bereich der Physik freigeben wie release.
          (when (and (not active) world.area)
            (set world.area false)
            (engine.set-active-area 1 1 0 0)))))))

(fn by-id-of [world]
  "by-id einer Welt wie einer Szene: Kennung -> was dort steht, erst im Teil, der immer steht, dann in den Kacheln
  (steht sie in mehreren, die mit dem kleinsten Schlüssel, wie find). Ein Verweis ohne eigene Tabelle je Abfrage."
  (setmetatable {}
                {:__newindex (fn [_ key]
                               (error (.. "by-id einer Welt ist nur zum Lesen (" (tostring key) ")") 2))
                 :__index (fn [_ key]
                            (let [base (and world.base world.base.by-id (. world.base.by-id key))]
                              (if (not= base nil) base
                                  (do
                                    (var found nil)
                                    (var found-key nil)
                                    (each [cell instance (pairs (or world.loaded {}))]
                                      (when (or (= found-key nil) (< cell found-key))
                                        (let [hit (and instance.by-id (. instance.by-id key))]
                                          (when (not= hit nil)
                                            (set found hit)
                                            (set found-key cell)))))
                                    found))))}))

(fn fill [world]
  (let [nodes (source-nodes world)]
    (when nodes
      (apply-file-settings world nodes true)
      (set world.nodes nodes)
      (set world.version (world-version world))
      (set world.loaded {})
      (set world.loaded-count 0)
      (set world.queue [])
      (set world.at-x nil)
      (set world.at-z nil)
      (warn-far world nodes)
      ;; Automatische Detailstufen stehen fest, bevor das erste Modell angefordert wird.
      (scenes.choose-details nodes world.options.lod)
      ;; Erst das Gitter der Messpunkte, dann die Objekte (wie bei scenes.instantiate).
      (set world.probes (prepare-light world nodes))
      (let [options {}]
        (each [name value (pairs world.options)] (tset options name value))
        (set options.all-nodes nodes)
        (set world.cell-options {:all-nodes nodes :camera false :environment false :lights world.options.lights :occluders world.options.occluders :body world.options.body
                                 :lod world.options.lod})
        (let [sorted (sort-into-cells world nodes)
            base sorted]
          ;; Angefordert wird nur, was immer steht; die Modelle der Kacheln erst, wenn der Punkt in ihre Nähe kommt
          ;; (plan). So hängt der Speicher an der besuchten Fläche, nicht an der ganzen Welt.
          (hold-nodes base)
          (set world.base-nodes base)
          (scenes.preload-nodes base)
          (set world.base (scenes.instantiate-nodes base options))))
      (prepare-greenery world)
      (build-far world)
      true)))

(fn renew [world]
  "Bringt die Welt auf den Stand ihrer neu gelesenen Datei und behält dabei, was steht. Falsch, wenn die Datei
  nicht ladbar ist; dann bleibt alles, wie es war."
  (let [nodes (source-nodes world)]
    (when nodes
      (apply-file-settings world nodes false)
      (let [previous {}
            standing world.loaded
            options {}]
        ;; Der bisherige Stand aller Exemplare zusammen: So findet sich ein Objekt wieder, das die Kachel wechselt.
        (scenes.remember world.base previous)
        ;; In fester Folge (sorted-keys): remember gibt die Lichter und Flächen der Kachel zurück und entfernt
        ;; doppelt Benanntes.
        (each [_ key (ipairs (sorted-keys standing))] (scenes.remember (. standing key) previous))
        ;; Was an Modellen festgehalten war, gehörte zu den alten Kacheln; der nächste Plan hält neu fest.
        (each [_ cell (pairs world.cells)]
          (when cell.requested
            (set cell.requested false)
            (drop-nodes cell.nodes)))
        (when world.base-nodes (drop-nodes world.base-nodes))
        ;; Der Bewuchs wird für die neue Datei neu verteilt (sort-into-cells legt seine Pläne neu an).
        (drop-greenery world)
        (set world.nodes nodes)
        (set world.version (world-version world))
        (scenes.choose-details nodes world.options.lod)
        (set world.probes (prepare-light world nodes))
        (each [name value (pairs world.options)] (tset options name value))
        (set options.all-nodes nodes)
        (set options.keep-unused true)
        (set world.cell-options {:all-nodes nodes :camera false :environment false :lights world.options.lights :occluders world.options.occluders :body world.options.body
                                 :lod world.options.lod})
        (let [base (sort-into-cells world nodes)]
          (hold-nodes base)
          (set world.base-nodes base)
          (scenes.instantiate-nodes base options world.base previous))
        (set world.loaded {})
        (set world.loaded-count 0)
        ;; Aufstellen in fester Folge (sorted-keys), hier und in den beiden Schleifen danach.
        (each [_ key (ipairs (sorted-keys standing))]
          (local instance (. standing key))
          ;; Eine Kachel, die es noch gibt, bleibt stehen; was sie enthielt und jetzt woanders liegt, hat dort
          ;; schon jemand übernommen oder verschwindet am Ende.
          (when (. world.cells key)
            (scenes.instantiate-nodes (. world.cells key :nodes)
                                      {:all-nodes nodes :camera false :environment false :lights world.options.lights
                                       :occluders world.options.occluders :body world.options.body :lod world.options.lod :keep-unused true}
                                      instance previous)
            (tset world.loaded key instance)
            (set world.loaded-count (+ world.loaded-count 1))))
        ;; Was stand und jetzt in einer Kachel liegt, die bisher nicht stand: Die Kachel kommt dazu, damit es
        ;; bleibt (liegt sie zu weit draußen, räumt der nächste Plan sie ab).
        (each [_ key (ipairs (sorted-keys world.cells))]
          (local cell (. world.cells key))
          (when (not (. world.loaded key))
            (var wanted false)
            (each [_ node (ipairs cell.nodes)]
              (let [old (. previous (scenes.node-label node))]
                (when (and old (not old.used)) (set wanted true))))
            (when wanted
              (tset world.loaded key
                    (scenes.instantiate-nodes cell.nodes
                                              {:all-nodes nodes :camera false :environment false :lights world.options.lights
                                               :occluders world.options.occluders :body world.options.body :lod world.options.lod :keep-unused true}
                                              nil previous))
              (set world.loaded-count (+ world.loaded-count 1)))))
        (scenes.discard-unused previous)
        (prepare-greenery world)
        (each [_ key (ipairs (sorted-keys world.loaded))]
          (grow-tile world (first-key key)))
        (build-far world)
        ;; Was um den Punkt herum jetzt fehlt oder zu viel ist, regelt der nächste Plan.
        (set world.queue [])
        (set world.at-x nil)
        (set world.at-z nil)
        true))))

(fn world [path options]
  "Öffnet die Szenendatei als Welt und stellt auf, was immer steht; die Kacheln kommen mit stream oder settle.
  nil, wenn die Datei nicht ladbar ist."
  (let [options (or options {})
        opened (World path options (or options.cell 64) (or options.radius 3) (or options.per-step 2)
                      (if (scenes.text-scene? path) -1 (c.engine_scene_load path)) nil nil {} 0 [] nil nil nil nil nil false false
                      (or options.wait (if (engine.fixed-steps?) 0 math.huge)) 0 nil {} nil false false nil nil
                      options.active false nil nil nil false)]
    (set opened.by-id (by-id-of opened))
    (when (fill opened)
      (table.insert live opened)
      opened)))

(fn by-name [node] node.name)

(fn remember-instance [instance strict]
  "Was sich von einem aufgestellten Teil der Welt zu merken lohnt: der Abzug dessen, was sich verändert hat, und
  die eigenen Felder der Things, die keep nennt; nil, wenn alles ist wie in der Datei. strict: für einen Spielstand
  zählt jeder bewegliche Körper, auch einer mit kleiner Geschwindigkeit; ohne strict (Abräumen ferner Kacheln)
  bleibt der tolerante Filter."
  (let [scene (snapshots.capture-scene instance (not strict))
        ;; Wie der Abzug: in einer Szene mit Kennungen nach Kennung, sonst nach Namen.
        label (if scene.ids scenes.node-label by-name)
        things {}]
    (var any (or (not= (next scene.nodes) nil) (not= (next scene.gone) nil) (not= (next scene.children) nil)
                 ;; Mover, die nicht mehr dastehen wie aus der Datei (movers.fnl).
                 (not= scene.movers nil)
                 ;; Zeitleisten mit eigenem Laufstand.
                 (not= scene.timelines nil) (not= scene.audios nil)
                 (not= scene.attachments nil)))
    (each [_ node (ipairs (or instance.nodes []))]
      (let [thing (if scene.ids node.thing (. instance.by-name node.name))]
        (when (and node.entity (= (type thing) :table) (engine.alive? node.entity))
          (let [data (keep thing)]
            (when (not= data nil)
              (tset things (label node) data)
              (set any true))))))
    (when any {: scene : things})))

(fn recall-instance [instance memory quiet]
  "Legt das Gemerkte über einen frisch aufgestellten Teil der Welt; quiet: ohne Meldungen zu Feldern (Wiederaufstellen
  einer Kachel; beim Laden eines Spielstands sammelt snapshots sie über alle Kacheln)."
  (when memory
    (snapshots.restore-scene instance memory.scene quiet)
    ;; In fester Folge (nach Namen): recall gehört dem Spiel und darf etwas anlegen.
    (when memory.things
      ;; Mit Kennungen (ids im Abzug) über die Knoten, sonst über die Namen.
      (let [labelled (when (and memory.scene memory.scene.ids)
                       (let [found {}]
                         (each [_ node (ipairs (or instance.nodes []))]
                           (when node.thing (tset found (scenes.node-label node) node.thing)))
                         found))]
        (each [_ name (ipairs (sorted-keys memory.things))]
          (let [thing (if labelled (. labelled name) (. instance.by-name name))]
            (when (and (= (type thing) :table) thing.entity (engine.alive? thing.entity))
              (recall thing (. memory.things name)))))))))

(fn remember-cell [world key strict]
  (remember-instance (. world.loaded key) strict))
(fn drop-cell [world key]
  (let [instance (. world.loaded key)]
    (tset world.memory key (remember-cell world key))
    (release instance)
    (tset world.loaded key nil)
    (set world.loaded-count (- world.loaded-count 1))
    (wither-tile world (first-key key))
    (show-far world key)))

(fn raise-cell [world key]
  (let [cell (. world.cells key)]
    (when (and cell (not (. world.loaded key)))
      (let [memory (. world.memory key)
            remembered (and memory memory.scene)
            ;; Mit Gedächtnis: erst die Felder der Spielkomponenten, dann ready (sieht die gemerkten Werte), dann
            ;; das ganze Gedächtnis, still.
            _ (when remembered
                (set world.cell-options.defer-ready true)
                (set world.cell-options.opening-state remembered))
            (ok instance) (pcall scenes.instantiate-nodes cell.nodes world.cell-options)]
        ;; Auch nach einem Fehler nicht stehen lassen: Sonst wartete ready der nächsten Kacheln.
        (set world.cell-options.defer-ready nil)
        (set world.cell-options.opening-state nil)
        (when (not ok) (error instance 0))
        (when remembered
          (snapshots.restore-fields-of instance remembered)
          ((. (require :entity_scripts) :run-ready)))
        (recall-instance instance memory true)
        (tset world.loaded key instance)
        (set world.loaded-count (+ world.loaded-count 1))
        (grow-tile world (first-key key))
        (show-far world key)))))

(fn memory-of [world key keyed]
  "Das Gedächtnis dieser Portion, angelegt, falls es noch keines gibt (ids, wenn der Abzug nach Kennungen geht)."
  (or (. world.memory key)
      (let [fresh {:scene {:nodes {} :gone {} :children {}}}]
        (when keyed (set fresh.scene.ids 1))
        (tset world.memory key fresh)
        fresh)))

(fn copy-level [copies level]
  "Flache Kopie einer Stufe, einmal je Tabelle (nil bleibt nil). So verändert route-memory nur die berührten Stufen
  und lässt den übergebenen Spielstand unverändert; eine frische Welt kann ihn danach noch einmal laden."
  (when (= (type level) :table)
    (or (. copies level)
        (let [copy {}]
          (each [key value (pairs level)] (tset copy key value))
          (tset copies level copy)
          (tset copies copy copy)
          copy))))

(fn route-memory [world]
  "Spielstände von vor der neuen Portionierung: Damals stand der Abzug eines angehängten Kindes
  unter dem Schlüssel seiner Portion (etwa 0:0/2), jetzt gehört es zur Portion seines Elternobjekts (0:0). Beim
  Laden jeden Eintrag dorthin bringen, wo sein Objekt in der jetzigen Einteilung steht; was zu keinem Objekt einer
  Portion dieser Kachel gehört, bleibt an seinem Schlüssel. So behalten alte Spielstände Löschungen, Änderungen und
  keep-Daten, und ein erneutes Speichern wirft sie nicht weg. Ein Eintrag bleibt stehen, solange seine eigene
  Portion ein Objekt dieses Namens hat (schon in noch nicht geladenen Portionen): Nur was dort keines hat, hat die
  alte Portionierung wirklich woanders einsortiert. Umgehängt wird in Kopien der berührten Stufen, nie im
  übergebenen Spielstand selbst."
  (let [parts {}   ; Grundschlüssel -> Portionsschlüssel in fester Folge
        labels {}  ; Portionsschlüssel -> Menge der Kennungen (sonst Namen) ihrer Knoten
        copies {}] ; Tabelle des Spielstands -> ihre schon angelegte Kopie
    (each [_ key (ipairs (sorted-keys world.cells))]
      (when (= (first-key key) key)
        (let [keys [key (unpack (or (. world.cells key :more) []))]]
          (tset parts key keys)
          (each [_ part (ipairs keys)]
            (let [known {}]
              (each [_ node (ipairs (or (. world.cells part :nodes) []))]
                (tset known (scenes.node-label node) true))
              (tset labels part known))))))
    (each [_ key (ipairs (sorted-keys world.memory))]
      (let [stored (. world.memory key)]
        (when (and (= (type stored) :table) (= (type stored.scene) :table))
          (let [keyed (and (= (type stored.scene.ids) :number) (>= stored.scene.ids 1))
                others (or (. parts (first-key key)) [key])
                own (. labels key)
                target-of (fn [name]
                            (when (not (and own (. own name)))
                              (accumulate [hit nil _ other (ipairs others) &until hit]
                                (when (and (not= other key) (. labels other) (. (. labels other) name))
                                  other))))
                ;; Das Gedächtnis selbst ist eine Stufe des Spielstands: Erst kopieren und in world.memory
                ;; eintragen, dann ändern. So bleibt `stored` (die Eingabe) unberührt.
                own-copy (fn []
                           (let [memory (copy-level copies stored)]
                             (tset world.memory key memory)
                             memory))
                dest-of (fn [target]
                          (let [dest (copy-level copies (memory-of world target keyed))]
                            (tset world.memory target dest)
                            dest))
                move (fn [target part name]
                       "Einen Eintrag der Stufe part in die Portion target, in Kopien der berührten Stufen."
                       (let [memory (own-copy)
                             dest (dest-of target)
                             scene (copy-level copies memory.scene)
                             sources (copy-level copies (or (. scene part) {}))
                             dest-scene (or (copy-level copies dest.scene) {:nodes {} :gone {} :children {}})
                             targets (copy-level copies (or (. dest-scene part) {}))]
                         (set memory.scene scene)
                         (tset scene part sources)
                         (set dest.scene dest-scene)
                         (tset dest-scene part targets)
                         (tset targets name (. sources name))
                         (tset sources name nil)))]
            ;; Die Einträge erst sammeln: Während des Durchlaufens darf die Tabelle nicht schrumpfen.
            ;; Dieselben Teile wie restore-scene (snapshots.fnl).
            (each [_ part (ipairs [:nodes :gone :children :movers :npcs :vehicles :timelines :audios :attachments])]
              (let [entries []]
                (each [name _ (pairs (or (. stored.scene part) {}))] (table.insert entries name))
                (each [_ name (ipairs entries)]
                  (let [target (target-of name)]
                    (when target (move target part name))))))
            (when (= (type stored.things) :table)
              (let [entries []]
                (each [name _ (pairs stored.things)] (table.insert entries name))
                (each [_ name (ipairs entries)]
                  (let [target (target-of name)]
                    (when target
                      (let [memory (own-copy)
                            dest (dest-of target)
                            sources (copy-level copies memory.things)
                            targets (copy-level copies (or dest.things {}))]
                        (set memory.things sources)
                        (set dest.things targets)
                        (tset targets name (. sources name))
                        (tset sources name nil)))))))))))))

(fn capture [world]
  "Das Gedächtnis der Welt samt allem, was gerade steht, als schlichte Daten für einen Spielstand: cells (je
  Kachel, was dort verändert ist) und base (der Teil, der immer steht)."
  (let [cells {}]
    (each [key memory (pairs world.memory)] (tset cells key memory))
    ;; Beim Speichern streng: Auch eine kaum bewegte Kiste gehört in den Abzug.
    (each [key instance (pairs world.loaded)] (tset cells key (remember-cell world key true)))
    {: cells :base (remember-instance world.base true)}))

(fn validate-restore [world data]
  "Prüft die Zellenliste eines Abzugs. Wirft bei Abweichung, ohne den Weltstand oder Zeitgeber zu ändern."
  (when (= (type data) :table)
    (when (and (not= data.cells nil) (not= (type data.cells) :table))
      (error "Welt: Spielstand enthält keine gültige Zellentabelle"))))

(fn restore [world data]
  "Legt einen Abzug aus capture über eine frisch geöffnete Welt: Was schon steht, wird zurückgesetzt, alles andere
  gilt, sobald seine Kachel aufgestellt wird."
  (when (= (type data) :table)
    (validate-restore world data)
    (set world.memory {})
    (each [key memory (pairs (or data.cells {}))] (tset world.memory key memory))
    ;; Alte Spielstände führen den Abzug eines Objekts unter der Portion von damals (route-memory).
    (route-memory world)
    (recall-instance world.base data.base)
    ;; In fester Folge (sorted-keys): Der Abzug kann Entities entfernen (was fort ist) und Dinge des Spiels wecken.
    (each [_ key (ipairs (sorted-keys world.loaded))]
      (recall-instance (. world.loaded key) (. world.memory key)))))

(fn request-cell [cell]
  (when (not cell.requested)
    (set cell.requested true)
    (hold-nodes cell.nodes)
    (scenes.preload-nodes cell.nodes)))

(fn request-cells [world x z reach]
  "Fordert die Modelle der Kacheln im Umkreis reach an, die nächsten zuerst, damit der Hintergrund sie gelesen
  hat, bevor sie aufgestellt werden."
  (for [ring 0 reach]
    (for [dx (- ring) ring]
      (for [dz (- ring) ring]
        (when (= (math.max (math.abs dx) (math.abs dz)) ring)
          (let [first (. world.cells (key-of (+ x dx) (+ z dz)))]
            (when first
              (request-cell first)
              (each [_ key (ipairs (or first.more []))]
                (request-cell (. world.cells key))))))))))

(fn unrequest-cells [world x z reach]
  "Lässt die Modelle der Kacheln los, die weiter als reach vom Punkt liegen, und gibt frei, was damit niemand mehr
  braucht. Erst so weit draußen, damit an einer Grenze nichts hin- und hergeladen wird."
  (var dropped false)
  (each [_ cell (pairs world.cells)]
    (when (and cell.requested (or (> (math.abs (- cell.x x)) reach) (> (math.abs (- cell.z z)) reach)))
      (set cell.requested false)
      (drop-nodes cell.nodes)
      (set dropped true)))
  (when dropped (engine.release-unused-models)))

(fn cell-ready? [cell]
  "Ob alle Modelle der Kachel ohne Lesen aufgestellt werden können."
  (var ready true)
  (each [_ node (ipairs cell.nodes) &until (not ready)]
    (let [model (or node.properties.model node.model)]
      (when (and model (not (engine.model-ready? model)))
        (set ready false))))
  ready)

(fn active-reach [world]
  "Der Ring A aus der Einstellung active, höchstens radius - 2 (nil ohne Einstellung)."
  (let [wanted world.active]
    (when wanted
      (let [allowed (math.max 0 (- world.radius 2))]
        (when (and (> wanted allowed) (not world.active-warned))
          (set world.active-warned true)
          (print (.. "worlds: active " wanted " ist größer als radius - 2; es gilt " allowed
                     " (sonst stünde Bewegliches am Rand auf Kacheln, die gehen)")))
        (math.min wanted allowed)))))

(fn set-area [world x z]
  "Setzt den aktiven Bereich der Physik auf die Kacheln bis Ring A um die Kachel (x, z)."
  (let [reach (active-reach world)]
    (when reach
      (let [size world.cell]
        (engine.set-active-area (* (- x reach) size) (* (- z reach) size)
                                (* (+ x reach 1) size) (* (+ z reach 1) size))
        (set world.area true)))))

(fn plan [world x z]
  "Der Punkt liegt in einer neuen Kachel: Entferntes abräumen und vormerken, was fehlt, das Nächste zuerst."
  (set-area world x z)
  (let [reach world.radius
        keep (+ reach 1)
        queue []]
    ;; In fester Folge abräumen (sorted-keys): Die frei werdenden Plätze der Entities vergibt die Engine danach neu.
    (each [_ key (ipairs (sorted-keys world.loaded))]
      (let [cell (. world.cells key)]
        (when (or (> (math.abs (- cell.x x)) keep) (> (math.abs (- cell.z z)) keep))
          (drop-cell world key))))
    ;; Zwei Kacheln weiter als aufgestellt wird schon gelesen; frei wird erst, was drei weiter liegt.
    (request-cells world x z (+ reach 2))
    (unrequest-cells world x z (+ reach 3))
    (for [dx (- reach) reach]
      (for [dz (- reach) reach]
        (let [key (key-of (+ x dx) (+ z dz))
              first (. world.cells key)
              away (+ (* dx dx) (* dz dz))]
          (when first
            (when (not (. world.loaded key)) (table.insert queue {: key : away :part 1}))
            ;; Die Fortsetzungen einer Kachel, die in mehreren Portionen aufgestellt wird.
            (each [index more-key (ipairs (or first.more []))]
              (when (not (. world.loaded more-key))
                (table.insert queue {:key more-key : away :part (+ index 1)})))))))
    ;; Das Nächste zuletzt (von hinten wird abgearbeitet), bei gleicher Entfernung in fester Folge: nach Schlüssel und
    ;; die Portionen einer Kachel der Reihe nach.
    (table.sort queue (fn [a b]
                        (if (not= a.away b.away) (> a.away b.away)
                            (not= a.part b.part) (> a.part b.part)
                            (> a.key b.key))))
    (set world.queue queue)
    (set world.waited 0)
    (set world.at-x x)
    (set world.at-z z)))

(method stream [(world World) x z]
  "Hält die Welt um den Punkt (x, z) aufgestellt; je Aufruf kommen höchstens per-step Kacheln dazu."
  (when (not= (world-version world) world.version)
    ;; Die Datei wurde im laufenden Spiel neu gelesen: auf ihren Stand bringen und behalten, was steht.
    (renew world)
    (when world.options.on-reload (world.options.on-reload world)))
    (let [size world.cell
        cell-x (math.floor (/ x size))
        cell-z (math.floor (/ z size))]
    (when (or (not= cell-x world.at-x) (not= cell-z world.at-z))
      (plan world cell-x cell-z))
    (var budget world.per-step)
    (while (and (> budget 0) (> (length world.queue) 0))
      ;; Die Liste ist absteigend nach Entfernung geordnet; das Nächste steht hinten.
      (let [next-key (. world.queue (length world.queue) :key)]
        ;; Hat der Hintergrund die Kachel noch nicht gelesen, wartet sie einige Schritte, statt das Spiel für das
        ;; Lesen anzuhalten; danach liest das Spiel selbst.
        ;; Gewartet wird nur, solange der Hintergrund noch etwas vor sich hat: Liegt nichts mehr an und die Kachel
        ;; ist trotzdem nicht bereit (der Thread ließ sich nicht starten), liest das Spiel selbst.
        (if (or (>= world.waited world.wait) (cell-ready? (. world.cells next-key)) (= (engine.preload-pending) 0))
            (do
              (table.remove world.queue)
              (set world.waited 0)
              (raise-cell world next-key)
              (set budget (- budget 1)))
            (do
              (set world.waited (+ world.waited 1))
              (set budget 0)))))))

(method settle [(world World) x z]
  "Wie stream, stellt aber sofort alles auf, was um den Punkt stehen soll: zu Beginn und nach Sprüngen."
  (let [per-step world.per-step
        wait world.wait]
    (set world.per-step math.huge)
    (set world.wait 0)
    (stream world x z)
    (set world.per-step per-step)
    (set world.wait wait)))

;; Welt als Datei: Öffnet start-scene eine Szene mit der Komponente streaming, folgt die Welt selbst der Spielfigur
;; (erstes PlayerFigure, sonst der Kamera), im Schritt nach dem Spielskript und den Verhalten an Entities; das Skript
;; ruft weder stream noch settle. Ein Sprung über mehr als eine Kachel stellt im selben Schritt alles auf (settle).
(fn source-place []
  "Der Ort, dem eine folgende Welt folgt, als x z: die Spielfigur, sonst die Kamera."
  (let [(x z) (scene-navigation.figure-place)]
    (if x (values x z)
        (let [(cx _ cz) (engine.camera-position)]
          (values cx cz)))))

(fn follow-world [world]
  (let [(x z) (source-place)
        cell-x (math.floor (/ x world.cell))
        cell-z (math.floor (/ z world.cell))]
    (if (or (= world.follow-x nil) (> (math.abs (- cell-x world.follow-x)) 1)
            (> (math.abs (- cell-z world.follow-z)) 1))
        (settle world x z)
        (stream world x z))
    (set world.follow-x cell-x)
    (set world.follow-z cell-z)))

(fn follow-step [_dt]
  (when (entity-scripts.running?)
    ;; Rückwärts: Gibt ein Rückruf aus stream (on-reload) eine Welt frei, rückt keine andere über ihren Platz.
    (for [index (length live) 1 -1]
      (let [world (. live index)]
        (when (and world world.follow) (follow-world world))))))

;; Nach F5 läuft der Läufer mit dem neuen Code weiter, wenn eine Welt folgt (die Anmeldung überlebt F5).
(each [_ world (ipairs live)]
  (when world.follow (entity-scripts.step-always :world-streaming follow-step)))

(fn follow-figure [world]
  "Die Welt folgt von nun an selbst der Spielfigur, sonst der Kamera, und stellt sofort auf, was um sie stehen soll.
  So öffnet scenes.start-scene eine Szene mit der Komponente streaming; release beendet es. Liefert die Welt."
  (set world.follow true)
  (entity-scripts.step-always :world-streaming follow-step)
  (follow-world world)
  world)

(method find [(world World) name]
  "Was unter diesem Namen gerade steht (wie bei einer Szene): erst im Teil, der immer steht, dann in den Kacheln."
  (or (find world.base name)
      (do
        ;; Steht der Name in mehreren Kacheln, gilt die mit dem kleinsten Schlüssel: in jedem Lauf dieselbe, ohne
        ;; dass hier (Spiele rufen find auch je Schritt) eine Liste entsteht.
        (var found nil)
        (var found-key nil)
        (each [key instance (pairs world.loaded)]
          (when (or (= found-key nil) (< key found-key))
            (let [hit (find instance name)]
              (when hit
                (set found hit)
                (set found-key key)))))
        found)))

(method release [(world World)]
  "Räumt alles ab, was die Welt aufgestellt hat."
  (for [index (length live) 1 -1]
    (when (= (. live index) world) (table.remove live index)))
  (set world.follow false)
  (each [_ key (ipairs (sorted-keys world.loaded))] (drop-cell world key))
  (set world.queue [])
  (drop-greenery world)
  (drop-far world)
  ;; Was die Welt an Modellen festgehalten hat, lässt sie los.
  (each [_ cell (pairs world.cells)]
    (when cell.requested
      (set cell.requested false)
      (drop-nodes cell.nodes)))
  (when world.base-nodes
    (drop-nodes world.base-nodes)
    (set world.base-nodes nil))
  ((. (require :scene_probes) :release) world)
  (bindings.release-reflection-probes world)
  (when world.area
    (set world.area false)
    (engine.set-active-area 1 1 0 0))
  (release world.base)
  (engine.release-unused-models))

{: World : world : world-version : stream : settle : follow-figure : find : release : keep : recall : capture : restore : validate-restore}
