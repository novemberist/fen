;; Bindungen beim Aufstellen einer Szene, die scenes.fnl (set-up-node, instantiate-nodes) hierher abgibt:
;;   - parent node=<knoten> (Eigenschaft attach-node): das Kind hängt am Knoten des Gerüsts der Eltern-Entity wie
;;     attach-node; Versatz ist seine Lage relativ zur Eltern-Entity der Datei (in einer .scene genau sein transform).
;;   - model view=true (Eigenschaft view-model): Ego-Modell, set-view-model und attach-camera; Versatz ist die Lage
;;     relativ zur ersten Kamera der Szene (scene_nodes stellt es dort auf; der Editor lässt die Bindung mit der
;;     Option view-models false aus und zeigt es an dieser Kamera).
;;   - lightmaps path=… (node.lightmaps): die Liste gilt, solange die Modelle der Szene geladen werden.
;;   - reflection-probe: die Tabelle der Reflexionsproben aus allen Knoten der Datei; scenes.fill und
;;     worlds.prepare-light rufen bind-reflection-probes, release-reflection-probes nimmt sie zurück.
;; Beim Wiedererkennen (F6, follow-documents) wird nur neu gebunden, was die Datei geändert hat; eine Bindung, die das
;; Spiel seither gelöst hat, bleibt sonst gelöst (wie bei attach).
(local engine (require :engine))
(local sn (require :scene_nodes))
(local cv (require :component_values))
(local model-bounds (require :model_bounds))

(fn flag [value]
  (if (or (= value true) (= value "true") (= value 1) (= value "1")) true
      (or (= value false) (= value "false") (= value 0) (= value "0")) false
      nil))

(fn node-world [node]
  (sn.matrix-of (or node.position [0 0 0]) (or node.rotation [0 0 0]) (or node.scale [1 1 1])))

(fn relative-offset [node reference]
  "Lage von node relativ zu reference (Knoten; nil: die Welt) als [x y z dx dy dz] (Winkel im Bogenmaß) und die Größe
  je Achse."
  (let [m (if reference (sn.multiply (sn.inverse (node-world reference)) (node-world node)) (node-world node))
        (position rotation scale) (sn.decompose m)]
    (values [(. position 1) (. position 2) (. position 3) (. rotation 1) (. rotation 2) (. rotation 3)] scale)))

(fn file-offset [node reference]
  "Versatz und Größe eines Ego-Modells: in einer .scene genau aus transform (node.view-offset-file), sonst relativ."
  (let [given node.view-offset-file]
    (if given
        (let [[p r s] given]
          (values [(. p 1) (. p 2) (. p 3) (. r 1) (. r 2) (. r 3)] s))
        (relative-offset node reference))))

(fn same-offset? [a b]
  (and a b (do (var same true)
               (for [i 1 6] (when (not= (. a i) (. b i)) (set same false)))
               same)))

(local told {})
(fn tell-once [key text]
  (when (not (. told key))
    (tset told key true)
    (print text)))

(fn own-size [entity scale]
  "Die Größe, die die Bindung als Größe des Kinds nimmt (attach-node, attach-camera: die jetzige Weltgröße): seine
  eigene, nicht Eltern mal eigene, wie place sie gesetzt hat."
  (engine.set-scale entity 1)
  (engine.set-stretch entity (. scale 1) (. scale 2) (. scale 3)))

(fn place-at-bone [entity parent bone o scale]
  "Stellt das Kind gleich an den Knoten (die Engine führt es sonst erst am Ende des Schritts nach; bis dahin stünde es
  dort, wo place es hingestellt hat, und ein Griff im Editor griffe den alten Ort)."
  (when (engine.node-position parent bone)
    (let [v engine.node-values
          bone-world [(. v 0) (. v 1) (. v 2) (. v 4) (. v 5) (. v 6) (. v 8) (. v 9) (. v 10) (. v 12) (. v 13) (. v 14)]
          (position rotation) (sn.decompose (sn.multiply bone-world (sn.matrix-of [(. o 1) (. o 2) (. o 3)]
                                                                                   [(. o 4) (. o 5) (. o 6)] scale)))]
      (engine.set-position entity (. position 1) (. position 2) (. position 3))
      (engine.set-rotation entity (. rotation 1) (. rotation 2) (. rotation 3)))))

(fn settle [node entity old everything options]
  "Bindet die Entity eines Knotens nach der Datei: Ego-Modell an die Kamera, Kind an die Eltern-Entity oder an einen
  Knoten ihres Gerüsts. old ist der Knoten des bisherigen Stands (nil beim ersten Aufstellen)."
  (let [properties node.properties
        same (or (and old (= old.entity entity)) false)
        ;; Ego-Modell. Ohne Bindung (Editor) steht es, wo scene_nodes es hingestellt hat: an der Kamera der Szene.
        view (and (= (flag properties.view-model) true) (not= options.view-models false))
        (view-offset view-scale) (when view
                                   (file-offset node (and node.view-camera (. everything node.view-camera))))
        was-view (and same old.view-bound)]
    (if view
        (when (or (not was-view) (not (same-offset? old.view-offset view-offset)))
          (engine.set-view-model entity true)
          (own-size entity view-scale)
          (let [o view-offset]
            (engine.attach-camera entity (. o 1) (. o 2) (. o 3) (. o 4) (. o 5) (. o 6))))
        was-view
        (do (engine.set-view-model entity false)
            (engine.detach entity)))
    (set node.view-bound view)
    (set node.view-offset view-offset)
    ;; Anhängen an die Eltern-Entity oder an einen Knoten ihres Gerüsts; neu nur, wenn die Datei Elternteil,
    ;; Knoten oder Versatz geändert hat.
    (let [parent-node (and (= (flag properties.attach) true) node.parent (. everything node.parent))
          attached-parent (or (and parent-node parent-node.entity) nil)
          bone (let [text properties.attach-node]
                 (when (and attached-parent (= (type text) :string) (not= text "")) text))
          (offset scale) (when bone (relative-offset node parent-node))
          before (or (and same old.attached-parent) nil)
          changed (or (not= attached-parent before) (not= bone (and same old.attached-bone))
                      (and bone (not (same-offset? offset (and same old.attached-offset)))))]
      (var bound bone)
      (when changed
        (if (and attached-parent bone)
            (let [o offset]
              (own-size entity scale)
              (when (not (engine.try-attach-node entity attached-parent bone (. o 1) (. o 2) (. o 3) (. o 4) (. o 5)
                                                 (. o 6)))
                (set bound nil)
                (tell-once (.. (tostring node.attach-where) bone)
                           (.. "Szenendatei: " (or node.attach-where (tostring node.name)) ": parent.node: kann nicht an „"
                               bone "“ von " (tostring parent-node.name) " hängen (kein solcher Knoten, kein Gerüst"
                               " oder kein Platz); hängt an der Entity selbst"))
                (engine.attach entity attached-parent)))
            attached-parent (engine.attach entity attached-parent)
            (and before (not view)) (engine.detach entity))
        (when (and attached-parent engine.raw.engine_attachment_mark_authored)
          (engine.raw.engine_attachment_mark_authored entity attached-parent)))
      ;; Am Knoten auch ohne Neubindung sofort an seinen Ort (renew-entity kann es eben verschoben haben).
      (when (and bound attached-parent (or changed (and same old.attached-bone)))
        (place-at-bone entity attached-parent bone offset scale))
      (set node.attached-parent attached-parent)
      (set node.attached-bone (if changed bound (and same old.attached-bone)))
      (set node.attached-offset offset))))

(fn lightmaps-of [nodes]
  "Der Pfad der Komponente lightmaps der ersten Entity damit, oder nil."
  (var found nil)
  (each [_ node (ipairs nodes) &until found]
    (when (and node.lightmaps node.lightmaps.path) (set found node.lightmaps.path)))
  found)

(fn begin-lightmaps [nodes]
  "Lädt die Liste der Szene vor ihren Modellen. Liefert den vorigen Stand für end-lightmaps, nil ohne Liste."
  (let [path (lightmaps-of nodes)]
    (when path
      (let [before (engine.baked-lightmaps)]
        (when (not= before path)
          (when (< (engine.use-baked-lightmaps path) 0)
            (tell-once (.. "lightmaps:" path) (.. "Szene: Lichtkarten " path " nicht lesbar (es gilt die bisherige Liste)"))))
        {: before : path}))))

(fn end-lightmaps [state]
  "Nimmt die Liste der Szene zurück: Es gilt wieder, was vorher galt (meist keine)."
  (when (and state (not= (engine.baked-lightmaps) state.before))
    (engine.use-baked-lightmaps state.before)))

;; --- Reflexionsproben: Komponente reflection-probe ---

;; Gründe der Engine (REFUSED_* in reflection_probes.f90) in Worten, wie die Komponente sie meint.
(local PROBE-REASONS {3 "keine endliche Zahl" 4 "Rahmen ohne Ausdehnung (scale 0)"
                      5 "Aufnahmepunkt (offset) außerhalb des Rahmens" 6 "resolution: 32 bis 256 und eine Zweierpotenz"
                      7 "blend: 0 bis 1" 8 "weight: über 0 bis 1000" 9 "Pfad des Würfels zu lang"
                      10 "mehr als 32 Proben"})
(local PROBE-FIELDS [:offset :blend :weight :resolution])
;; Wem die Tabelle der Engine gehört: dem Exemplar, das zuletzt gebunden hat (nil: niemandem oder unbekannt). Überlebt
;; F5 wie die Liste der Szenen (_G.__engine-live-scenes), sonst räumte nach F5 jedes Exemplar mit Merker fremde Proben ab.
(local probe-table (or (rawget _G :__engine-reflection-probe-table)
                       (let [fresh {:owner nil :count 0 :folder nil}]
                         (rawset _G :__engine-reflection-probe-table fresh)
                         fresh)))

(fn probe-cube-name [key]
  "Name des Würfels aus der Kennung: ohne führendes @, alles außer Buchstaben, Ziffern, _ und - als _ (@Wand/links ->
  Wand_links)."
  (let [(plain) (key:gsub "^@" "")
        (name) (plain:gsub "[^%w_%-]" "_")]
    name))

(fn probe-folder [path]
  "Der Ordner der Würfel neben der aufgelösten Szene: scenes/hof.scene -> scenes/hof.reflections/ (auch für eine glb)."
  (let [resolved (engine.asset-file path)
        base (if (and (= (type resolved) :string) (not= resolved "")) resolved path)
        (stem) (base:gsub "%.[^./]*$" "")]
    (.. stem ".reflections/")))

(fn probe-where [node path]
  "Ort einer Probe für Meldungen: datei:zeile der Zeile reflection-probe (scene_nodes), aus einer glb der Knoten."
  (or node.probe-where (.. path ": Knoten " (tostring node.name))))

(fn probe-given [properties]
  "Die Eigenschaften der Felder (aus einer .scene Lua-Werte, aus einer glb Text oder Zahl)."
  {:offset properties.reflection-probe-offset :blend properties.reflection-probe-blend
   :weight properties.reflection-probe-weight :resolution properties.reflection-probe-resolution})

(fn probe-fields [node]
  "Die Felder der Probe mit Vorgaben, oder nil und der Grund. Eine Zeile der Szenendatei, die der Leser abgelehnt hat
  (er nennt sie selbst), gibt nil ohne Grund: Die Probe fehlt dann, statt mit der Vorgabe zu backen."
  (let [given (probe-given node.properties)
        found (cv.complete "reflection-probe" {})]
    (var problem (if node.probe-rejected false nil))
    (each [_ name (ipairs PROBE-FIELDS) &until (not= problem nil)]
      (let [raw (. given name)
            field (cv.field-of "reflection-probe" name)]
        (when (not= raw nil)
          (let [raw (if (and (= field.type :enum) (= (type raw) :number)) (tostring raw) raw)
                (value reason) (if (= (type raw) :string) (cv.from-text field raw) (cv.check-value field raw))]
            (if (= value nil) (set problem (.. name ": " (tostring reason))) (tset found name value))))))
    (if (= problem nil) found (values nil (or problem nil)))))

(fn probe-node? [node]
  (let [properties node.properties
        marker (and properties properties.reflection-probe)]
    (and (not= marker nil) (not= (flag marker) false) (not node.removed))))

(fn probe-records [path nodes]
  "Die Proben der Knoten in Dateifolge als {:name :key :where :center :low :high :blend :weight :edge :cube} und die
  Meldungen dazu (je Probe eine Zeile mit Ort). Die Hülle ist der Rahmen des Knotens (Mitte des Modells, sonst die Lage,
  plus und minus halbe Größe mal |scale|, achsenparallel); der Aufnahmepunkt ist die Lage plus offset."
  (let [folder (probe-folder path)
        records []
        notes []
        names {}
        turned []]
    (each [_ node (ipairs nodes)]
      (when (probe-node? node)
        (let [where (probe-where node path)
              key (tostring (sn.node-label node))
              name (probe-cube-name key)
              (fields reason) (probe-fields node)]
          (if (not fields)
              (when reason (table.insert notes (.. where ": reflection-probe." reason "; die Probe fehlt")))
              (. names name)
              (table.insert notes (.. where ": reflection-probe: " key " ergibt denselben Würfel " name ".fmip wie "
                                      (. names name) "; die Probe fehlt"))
              (let [p (or node.position [0 0 0])
                    s (or node.scale [1 1 1])
                    half (or node.bounds-half [0.5 0.5 0.5])
                    (cx cy cz) (model-bounds.model-center node)
                    hx (* (. half 1) (math.abs (. s 1)))
                    hy (* (. half 2) (math.abs (. s 2)))
                    hz (* (. half 3) (math.abs (. s 3)))
                    o fields.offset
                    r (or node.rotation [0 0 0])]
                (tset names name key)
                (when (> (math.max (math.abs (. r 1)) (math.abs (. r 2)) (math.abs (. r 3))) 1e-6)
                  (table.insert turned {: where : name}))
                (table.insert records {: name : key : where :edge (tonumber fields.resolution)
                                       :center [(+ (. p 1) (. o 1)) (+ (. p 2) (. o 2)) (+ (. p 3) (. o 3))]
                                       :low [(- cx hx) (- cy hy) (- cz hz)] :high [(+ cx hx) (+ cy hy) (+ cz hz)]
                                       :blend fields.blend :weight fields.weight
                                       :cube (.. folder name ".fmip")}))))))
    ;; Gedreht (auch durch die Lage der ganzen Szene): eine Zeile für alle, am Ort der ersten.
    (when (> (length turned) 0)
      (let [first (. turned 1)]
        (table.insert notes (.. first.where ": reflection-probe: die Drehung zählt für den Rahmen nicht (die Hülle bleibt"
                                " achsenparallel)"
                                (if (> (length turned) 1)
                                    (.. "; ebenso " (- (length turned) 1) " weitere: "
                                        (table.concat (fcollect [k 2 (math.min (length turned) 9)] (. turned k :name)) ", "))
                                    "")))))
    (values records notes folder)))

(fn cube-info [path]
  "Ob es die Würfeldatei gibt, so wie die Engine sie öffnet (relativ zum Arbeitsverzeichnis, ohne neue Auflösung), mit
  Größe und, wenn file-info sie findet, Zeit; nil ohne Datei."
  (let [file (io.open path "rb")]
    (when file
      (let [size (file:seek "end")]
        (file:close)
        (let [info (if (= (path:sub 1 1) "/") (engine.file-info-absolute path) (engine.file-info path))]
          {:size size :modified (if (and info (= info.size size)) info.modified "?")})))))

(fn probe-signature [records]
  "Alles, was die Tabelle und das Bild bestimmt: Werte, Pfade und Fassung (Größe, Zeit) der Würfel."
  (table.concat (icollect [_ r (ipairs records)]
                  (let [info (cube-info r.cube)]
                    (table.concat [r.name (. r.center 1) (. r.center 2) (. r.center 3) (. r.low 1) (. r.low 2) (. r.low 3)
                                   (. r.high 1) (. r.high 2) (. r.high 3) r.blend r.weight r.edge r.cube
                                   (if info (.. info.size ":" info.modified) "-")] " ")))
                "\n"))

(fn read-baked [folder]
  "Die Backangaben aus <folder>baked.txt: Name -> {Feld -> Zahlen}; leer ohne Datei."
  (let [found {}
        file (io.open (.. folder "baked.txt") "rb")]
    (when file
      (each [line (file:lines)]
        (let [name (line:match "^(%S+)")]
          (when (and name (not= name "reflection-probes"))
            (let [entry {}]
              (each [field text (line:gmatch "([%w-]+)=(%S+)")]
                (tset entry field (icollect [part (text:gmatch "[^,]+")] (tonumber part))))
              (tset found name entry)))))
      (file:close))
    found))

(fn same-numbers? [given wanted]
  "Ob die Zahlen aus baked.txt (einfache Genauigkeit, sechs Nachkommastellen) die der Probe sind."
  (and given (= (length given) (length wanted))
       (do (var same true)
           (each [k value (ipairs wanted)]
             (let [other (. given k)]
               (when (or (not other) (> (math.abs (- other value)) (+ 2e-5 (* 2e-6 (math.abs value)))))
                 (set same false))))
           same)))

(fn baked-current? [record entry]
  (and entry (same-numbers? entry.center record.center) (same-numbers? entry.low record.low)
       (same-numbers? entry.high record.high) (same-numbers? entry.blend [record.blend])
       (same-numbers? entry.weight [record.weight]) (same-numbers? entry.resolution [record.edge])))

(fn names-line [names]
  "Bis zu acht Namen mit Komma, dann „…“."
  (let [shown (icollect [k name (ipairs names)] (when (<= k 8) name))]
    (.. (table.concat shown ", ") (if (> (length names) 8) ", …" ""))))

(fn tell-status [path records folder]
  "Je Szene höchstens eine Zeile für noch nicht gebackene und eine für veraltete Würfel (baked.txt fehlt oder nennt
  andere Angaben)."
  (let [baked (read-baked folder)
        missing []
        stale []]
    (each [_ r (ipairs records)]
      (if (not (cube-info r.cube)) (table.insert missing r.name)
          (not (baked-current? r (. baked r.name))) (table.insert stale r.name)))
    (when (> (length missing) 0)
      (print (.. "Reflexionsproben: " path ": " (length missing) " nicht gebacken (--bake-scene " path " --bake-reflections): "
                 (names-line missing))))
    (when (> (length stale) 0)
      (print (.. "Reflexionsproben: " path ": " (length stale) " veraltet, neu backen (--bake-scene " path
                 " --bake-reflections): " (names-line stale))))))

(fn probe-bake-status [path nodes key]
  "Stand des Würfels einer Probe für den Editor: :current (gebacken, baked.txt stimmt), :stale (Würfel da,
  baked.txt fehlt oder nennt andere Angaben), :missing (kein Würfel) oder nil ohne solche Probe. Ohne Ausgabe."
  (let [(records _ folder) (probe-records path nodes)
        baked (read-baked folder)]
    (var found nil)
    (each [_ r (ipairs records) &until found]
      (when (= r.key (tostring key))
        (set found (if (not (cube-info r.cube)) :missing
                       (baked-current? r (. baked r.name)) :current
                       :stale))))
    found))

(fn commit-probes [records]
  "Setzt die Tabelle in einem Zug; abgewiesene Proben (Grund der Engine) nennt eine Zeile je Probe, mehr als 32 eine
  Zeile zusammen. Liefert die angenommenen."
  (engine.reflection-probes-begin)
  (var full 0)
  (local taken [])
  (each [k r (ipairs records)]
    (let [[x y z] r.center
          [x0 y0 z0] r.low
          [x1 y1 z1] r.high
          reason (engine.reflection-probe-add k x y z x0 y0 z0 x1 y1 z1 r.edge r.cube r.blend r.weight)]
      (if (= reason 0) (table.insert taken r)
          (= reason 10) (set full (+ full 1))
          :else
          (print (.. "Reflexionsproben: " r.where ": reflection-probe: " (or (. PROBE-REASONS reason) (tostring reason))
                     (if (= reason 9) (.. " (" r.cube ")") "") "; die Probe fehlt")))))
  (when (> full 0)
    (print (.. "Reflexionsproben: mehr als 32 Proben; " full " weitere fehlen")))
  (engine.reflection-probes-commit)
  taken)

(fn release-reflection-probes [instance]
  "Nimmt die Tabelle zurück, wenn dieses Exemplar sie gebunden hat (Merker instance.reflection-probes) und sie seither
  niemand anders gebunden hat. Ein Exemplar ohne Proben lässt sie stehen."
  (when instance.reflection-probes
    (set instance.reflection-probes false)
    (when (or (= probe-table.owner instance) (= probe-table.owner nil))
      (set probe-table.owner nil)
      (engine.reflection-probes-clear))))

(fn bind-probes [instance path nodes force]
  "Der Bind selbst (bind-reflection-probes): liefert die Signatur oder false; force liest auch bei gleicher Signatur."
  (var any false)
  (each [_ node (ipairs nodes) &until any]
    (when (probe-node? node) (set any true)))
  (if (not any)
      (do (release-reflection-probes instance) false)
      (let [quiet (= (engine.reflection-probes-info 5) 1)
            (records notes folder) (probe-records path nodes)
            signature (probe-signature records)]
        (set probe-table.folder folder)
        (if (and (not force) (= instance.reflection-probes signature) (= probe-table.owner instance)
                 (= (engine.reflection-probes-info 1) probe-table.count))
            signature
            (do
              ;; Auch im Backlauf: Wer backt, soll erfahren, welche Probe fehlt (höchstens acht Zeilen, dann eine Zahl).
              (each [k note (ipairs notes)]
                (when (<= k 8) (print (.. "Reflexionsproben: " note))))
              (when (> (length notes) 8)
                (print (.. "Reflexionsproben: " path ": " (- (length notes) 8) " weitere Meldungen zu Proben")))
              (when (and probe-table.owner (not= probe-table.owner instance) probe-table.owner.path
                         (> (engine.reflection-probes-info 1) 0) (not quiet))
                (print (.. "Reflexionsproben: " path " ersetzt die Proben von " probe-table.owner.path
                           " (eine Tabelle zur Zeit)")))
              (if (= (length records) 0)
                  (do (release-reflection-probes instance) false)
                  (let [taken (commit-probes records)]
                    (when (not quiet) (tell-status path taken folder))
                    (set probe-table.owner instance)
                    ;; Was die Engine angenommen hat: Weicht die Tabelle später davon ab (Weltleeren, ein Skript),
                    ;; bindet das nächste Aufstellen neu.
                    (set probe-table.count (engine.reflection-probes-info 1))
                    signature)))))))

(fn bind-reflection-probes [instance path nodes options]
  "Setzt die Tabelle der Reflexionsproben aus allen Knoten mit reflection-probe (scenes.fill, worlds.prepare-light) und
  liefert den Merker für instance.reflection-probes: die Signatur der Liste, oder false ohne Proben. Den Merker setzt
  es auch selbst am Exemplar (verwürfe ein Aufrufer im Editor ihn, hielte Rückgängig die alte Signatur für gültig,
  und eine im Editor angelegte Probe bliebe beim Löschen in der Tabelle). Ohne die Komponente
  geschieht nichts (kein Zug, keine Meldung); hatte dieses Exemplar vorher gebunden, nimmt es seine Tabelle zurück.
  Unverändert (gleiche Signatur, Tabelle noch die eigene) liest es keinen Würfel neu; options.force liest trotzdem
  (nach dem Backen: neue Würfel können Größe und Sekunde der alten tragen)."
  (let [signature (bind-probes instance path nodes (and options options.force))]
    (set instance.reflection-probes signature)
    signature))

(fn note-nested-probes [path nodes]
  "Eine geschachtelte Szene bringt ihre Proben nicht mit (es gilt die Tabelle der obersten Szene oder Welt): einmal je
  Datei eine Zeile statt Schweigen."
  (var any false)
  (each [_ node (ipairs nodes) &until any]
    (when (probe-node? node) (set any true)))
  (when any
    (tell-once (.. "reflection-probe-nested:" path)
               (.. "Reflexionsproben: " path ": Proben einer geschachtelten Szene wirken nicht (nur die der obersten"
                   " Szene oder Welt)"))))

(fn reflection-folders []
  "Der Ordner der Würfel der zuletzt gebundenen Szene als Liste (leer ohne): Der Backlauf legt ihn an,
  bevor die Engine am Laufende hineinschreibt."
  (if probe-table.folder [probe-table.folder] []))

{: settle : lightmaps-of : begin-lightmaps : end-lightmaps : relative-offset : bind-reflection-probes : release-reflection-probes
 : note-nested-probes : reflection-folders : probe-cube-name : probe-bake-status}
