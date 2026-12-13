;; Aus einer gelesenen Szenendatei (.scene, scene_text.fnl) die Knotentabellen, die scenes.instantiate-nodes nimmt:
;; dieselbe Form wie engine.scene-nodes sie für eine glb liefert. Ohne Engine lauffähig; die Knoten der glb liest
;; der Aufrufer (reader), so lässt sich alles mit erfundenen glb-Knoten prüfen.
;;
;;   (local {: document-nodes} (require :scene_nodes))
;;   (let [(nodes problems) (document-nodes document reader {:position [0 0 0]})] ...)
;;
;; reader ist eine Tabelle mit Funktionen:
;;   (reader.glb-nodes pfad position rotation scale)  Knoten einer glb, als stünde sie an dieser Lage (wie
;;                                                     engine.scene-nodes; frische Tabellen), oder nil
;;   (reader.model-node pfad knotenname)               der Knoten einer glb an ihrem Ursprung (für model
;;                                                     path=datei.glb#Knoten), oder nil
;;   (reader.model-bounds pfad)                        Rahmen der ganzen Datei im Raum der Datei: center und half
;;                                                     (je drei Zahlen) oder nil (für model path=datei.glb); freiwillig,
;;                                                     model_bounds.reader-functions liefert beide aus einem Lesen
;;   (reader.scene-document pfad)                      eine Vorlage, gelesen wie scene_text.read-scene, oder nil und
;;                                                     die Ursache (nur nötig, wenn die Datei prefab nennt)
;;
;; Was daraus wird:
;;   - Die Knoten stehen in Dateifolge: an der Stelle einer Zeile import alle Knoten dieser glb in ihrer Folge, an
;;     der Stelle eines Blocks mit Kennung dessen Entity. Wer seinen Eltern nach sich nennt, rückt dahinter (stabil).
;;   - entity @Knoten ergänzt oder überschreibt Komponenten des Knotens: Eigenschaften aus der glb gelten als
;;     Vorgabe darunter. remove @Knoten nimmt ihn heraus, remove @Knoten komponente nur diese Komponente.
;;   - Komponenten der Engine werden zu den Eigenschaften, Lagen, Lichtern und Kameras, die scenes.fnl und areas.fnl
;;     lesen (Feld from im Schema der Komponenten); eine Spielkomponente (groß) wird zu type und ihren Feldern als
;;     Text (Namen mit Bindestrich statt Unterstrich), jede weitere der Entity steht in node.games.
;;   - transform gilt relativ zur Eltern-Entity (parent; an @Knoten auch der Elternknoten mit attach), sonst zur
;;     Lage der Szene. Ohne Eltern und ohne verschobene Szene werden die Zahlen unverändert übernommen.
;;   - prefab <pfad> macht einen Block zum Exemplar einer Vorlage (unten bei „Vorlagen“): ihre Entitäten
;;     mit Kennungen Block/Kind, je Feld überschrieben von den Zeilen des Blocks und seinen override; remove nimmt
;;     eine Entity oder Komponente heraus. reader.scene-document liest die Vorlagen.
;; Was nicht passt (Knoten, den keine glb kennt; Komponenten, die beim Aufstellen noch nichts bewirken), meldet
;; problems mit Datei und Zeile; es wird ausgelassen. Nichts bricht ab. Mit der Option keep behalten die Knoten, was
;; nur der Rechnung diente (entity-block, import, glb-parent, parent-node, moved; für den Export nach glTF).
(local cv (require :component_values))
(local ct (require :component_types))
(local {: sorted-keys} (require :keys))

;; Winkel stehen in Dateien in Grad, in Knoten im Bogenmaß.
(fn rad [x] (* x (/ math.pi 180)))

;; Zahlen der Lage, der Lichter und Kameras hält die Engine in einfacher Genauigkeit, und so liefert sie auch die
;; glb. Werden sie im Skript weiterverrechnet (Stärke mal Farbe des Lichts), muss die Szenendatei dieselben Zahlen
;; liefern, sonst weicht das Ergebnis um eine letzte Stelle ab: Sie werden deshalb hier schon gerundet (ohne FFI
;; bleiben sie, wie sie sind).
(local (has-ffi ffi) (pcall require :ffi))
(local float-box (when has-ffi (ffi.new "float[1]")))

(fn single [x]
  (if (and float-box (= (type x) :number))
      (do (tset float-box 0 x) (. float-box 0))
      (= (type x) :table) [(single (. x 1)) (single (. x 2)) (single (. x 3))]
      x))

;;; Lagen als affine Matrizen: Spalten c1 c2 c3 (Drehung mal Größe), dazu der Ort t. Drehung wie die Entity:
;;; R = Ry Rx Rz (entities.f90, matrices_kernel); Zerlegen wie math3d.f90, decompose.

(fn matrix-of [position rotation scale]
  (let [cx (math.cos (. rotation 1)) sx (math.sin (. rotation 1))
        cy (math.cos (. rotation 2)) sy (math.sin (. rotation 2))
        cz (math.cos (. rotation 3)) sz (math.sin (. rotation 3))
        a (. scale 1) b (. scale 2) c (. scale 3)]
    [(* a (+ (* cy cz) (* sy sx sz))) (* a cx sz) (* a (+ (- (* sy cz)) (* cy sx sz)))
     (* b (+ (- (* cy sz)) (* sy sx cz))) (* b cx cz) (* b (+ (* sy sz) (* cy sx cz)))
     (* c sy cx) (* c (- sx)) (* c cy cx)
     (. position 1) (. position 2) (. position 3)]))

(fn multiply [m n]
  "m mal n (erst n, dann m)."
  (let [result []]
    (for [column 0 2]
      (for [row 1 3]
        (tset result (+ (* 3 column) row)
              (+ (* (. m row) (. n (+ (* 3 column) 1))) (* (. m (+ 3 row)) (. n (+ (* 3 column) 2)))
                 (* (. m (+ 6 row)) (. n (+ (* 3 column) 3)))))))
    (for [row 1 3]
      (tset result (+ 9 row) (+ (* (. m row) (. n 10)) (* (. m (+ 3 row)) (. n 11)) (* (. m (+ 6 row)) (. n 12))
                                (. m (+ 9 row)))))
    result))

(fn cross [ax ay az bx by bz]
  (values (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))))

(fn inverse [m]
  "Kehrwert einer affinen Matrix (wie inverse_affine in math3d.f90); die Nullmatrix, wenn sie keinen hat."
  (let [(r1x r1y r1z) (cross (. m 4) (. m 5) (. m 6) (. m 7) (. m 8) (. m 9))
        (r2x r2y r2z) (cross (. m 7) (. m 8) (. m 9) (. m 1) (. m 2) (. m 3))
        (r3x r3y r3z) (cross (. m 1) (. m 2) (. m 3) (. m 4) (. m 5) (. m 6))
        determinant (+ (* (. m 1) r1x) (* (. m 2) r1y) (* (. m 3) r1z))]
    (if (< (math.abs determinant) 1e-30)
        [0 0 0 0 0 0 0 0 0 0 0 0]
        (let [d determinant
              ;; Zeilen des Kehrwerts: r1, r2, r3 geteilt durch d; als Spalten abgelegt.
              result [(/ r1x d) (/ r2x d) (/ r3x d) (/ r1y d) (/ r2y d) (/ r3y d) (/ r1z d) (/ r2z d) (/ r3z d) 0 0 0]]
          (for [row 1 3]
            (tset result (+ 9 row) (- (+ (* (. result row) (. m 10)) (* (. result (+ 3 row)) (. m 11))
                                         (* (. result (+ 6 row)) (. m 12))))))
          result))))

(fn decompose [m]
  "Ort, Drehwinkel (Bogenmaß) und Größe je Achse einer Matrix, wie decompose in math3d.f90."
  (let [scale [0 0 0]
        r []]
    (for [axis 1 3]
      (let [x (. m (- (* 3 axis) 2)) y (. m (- (* 3 axis) 1)) z (. m (* 3 axis))
            size (math.sqrt (+ (* x x) (* y y) (* z z)))
            safe (math.max size 1e-38)]
        (tset scale axis size)
        (tset r (- (* 3 axis) 2) (/ x safe))
        (tset r (- (* 3 axis) 1) (/ y safe))
        (tset r (* 3 axis) (/ z safe))))
    (let [(cx cy cz) (cross (. r 1) (. r 2) (. r 3) (. r 4) (. r 5) (. r 6))]
      (when (< (+ (* cx (. r 7)) (* cy (. r 8)) (* cz (. r 9))) 0)
        (tset scale 1 (- (. scale 1)))
        (for [index 1 3] (tset r index (- (. r index))))))
    ;; r(zeile, spalte) = r[3 (spalte - 1) + zeile]
    (let [r23 (. r 8)
          rotation [(math.asin (math.min (math.max (- r23) -1) 1)) 0 0]]
      (if (< (math.abs r23) 0.9999)
          (do
            (tset rotation 2 (math.atan2 (. r 7) (. r 9)))
            (tset rotation 3 (math.atan2 (. r 2) (. r 5))))
          (tset rotation 2 (math.atan2 (- (. r 3)) (. r 1))))
      (values [(. m 10) (. m 11) (. m 12)] rotation scale))))

(fn forward-of [m]
  "Blickrichtung (Achse -z) einer Matrix, Länge 1."
  (let [x (. m 7) y (. m 8) z (. m 9)
        size (math.max (math.sqrt (+ (* x x) (* y y) (* z z))) 1e-38)]
    [(/ (- x) size) (/ (- y) size) (/ (- z) size)]))

(fn node-matrix [node]
  (matrix-of node.position node.rotation node.scale))

(fn identity? [position rotation scale]
  (and (= (. position 1) 0) (= (. position 2) 0) (= (. position 3) 0)
       (= (. rotation 1) 0) (= (. rotation 2) 0) (= (. rotation 3) 0)
       (= (. scale 1) 1) (= (. scale 2) 1) (= (. scale 3) 1)))

(fn set-world [node m]
  "Setzt Lage, Blickrichtung und Mitte des Modells eines Knotens aus seiner Matrix in der Welt."
  (let [(position rotation scale) (decompose m)]
    (set node.position position)
    (set node.rotation rotation)
    (set node.scale scale)
    (set node.forward (forward-of m))
    (when node.bounds-center
      (let [b node.bounds-center]
        (set node.center [(+ (* (. m 1) (. b 1)) (* (. m 4) (. b 2)) (* (. m 7) (. b 3)) (. m 10))
                          (+ (* (. m 2) (. b 1)) (* (. m 5) (. b 2)) (* (. m 8) (. b 3)) (. m 11))
                          (+ (* (. m 3) (. b 1)) (* (. m 6) (. b 2)) (* (. m 9) (. b 3)) (. m 12))])))))

;;; Meldungen

(fn note [state line reason]
  "Eine Meldung zu einer Zeile der Datei, oder der Vorlage state.file, deren Zeilen gerade gelten."
  (let [file state.file]
    ;; Eine Zeile, die ein Befehl des Dokuments gerade erst angelegt hat, trägt noch keine Nummer (neue
    ;; Komponente im Editor); die Meldung nennt sie dann ohne Zahl statt den Weg abzubrechen.
    (table.insert state.problems {:line (or line math.huge) : file
                                  :text (.. (or file state.name) ":" (or line "neu") ": " reason)})))

(fn sorted-problems [state]
  "Die Meldungen als Texte: die der Datei nach Zeile (bei gleicher Zeile in der Folge des Meldens), dahinter die aus
  Vorlagen nach Datei und Zeile, jede nur einmal (drei Exemplare melden dieselbe Zeile ihrer Vorlage einmal)."
  (each [index entry (ipairs state.problems)] (set entry.index index))
  (table.sort state.problems
              (fn [a b]
                (if (not= a.file b.file) (if (not a.file) true (not b.file) false (< a.file b.file))
                    (= a.line b.line) (< a.index b.index)
                    (< a.line b.line))))
  (let [seen {}
        result []]
    (each [_ entry (ipairs state.problems)]
      (when (or (not entry.file) (not (. seen entry.text)))
        (tset seen entry.text true)
        (table.insert result entry.text)))
    result))

(fn note-once [state key line reason]
  "Meldet einmal je Schlüssel (Art der Meldung), nicht je Zeile."
  (when (not (. state.noted key))
    (tset state.noted key true)
    (note state line reason)))

;;; Komponenten zu Eigenschaften

(fn property-value [field value]
  "Ein Wert des Schemas so, wie scenes.fnl ihn als Eigenschaft liest."
  (if (and (= field.type :enum) (= field.name "billboard") (= value "none")) false
      value))

(fn ensure-light [node]
  (when (not node.light)
    (let [defaults (cv.complete :light {})]
      (set node.light {:kind (. defaults :kind) :color (. defaults :color) :intensity (. defaults :power)
                       :range (. defaults :range) :inner (single (rad (. defaults :inner)))
                       :outer (single (rad (. defaults :outer)))})))
  node.light)

(fn ensure-camera [node]
  (when (not node.camera)
    (let [defaults (cv.complete :camera {})]
      (set node.camera {:fov (single (rad (. defaults :fov))) :near (single (. defaults :near))
                        :far (. defaults :far)})))
  node.camera)

(fn ensure-setting [state node name line]
  "Eine Einstellung der ganzen Szene am Knoten (node.environment, node.lightmaps: Feld -> Wert); je Komponente gilt die
  erste Entity, eine weitere wird gemeldet."
  (when (not (. node name))
    (tset node name {})
    ;; environment an einer Zone ist ein Bereich, keine Einstellung der Szene; davon gibt es viele.
    (let [key (if (and (= name "environment") state.zone-entity) "area-line" (.. name "-line"))]
      (if (. state key)
          (when (not= key "area-line")
            (note state line (.. "zweite Entity mit " name " (es gilt die in Zeile " (. state key) ")")))
          (tset state key line))))
  (. node name))

(fn set-kind [state node kind line]
  (if (or (= node.kind :empty) (= node.kind :mesh) (= node.kind kind)) (set node.kind kind)
      (note state line (.. "Knoten " node.name ": " (tostring kind) " neben " (tostring node.kind)
                           " an einer Entity; es bleibt " (tostring node.kind)))))

(var resolve-model nil)

(fn apply-engine [state node component]
  "Überträgt die gelesenen Felder einer Komponente der Engine in den Knoten. transform und parent setzt die
  Lagerechnung später (sie braucht die Eltern)."
  (let [schema (cv.component component.name)
        given component.values
        line component.line.number]
    (when (and schema.marker (= nil (. node.properties schema.marker)))
      ;; Ein Kennzeichen ohne eigenes Feld (water): schaltet die Komponente ein. Hat ein Feld die Eigenschaft des
      ;; Kennzeichens (zone shape, ladder exit), gilt dessen Vorgabe, wenn es fehlt; ohne Vorgabe (body kind,
      ;; Pflichtfeld) bleibt es aus. Steht das Feld da, setzt die Schleife unten es.
      (var named nil)
      (each [_ field (ipairs schema.fields)]
        (when (and field.from (= field.from.property schema.marker)) (set named field)))
      (if (not named) (tset node.properties schema.marker true)
          (and (= nil (. given named.name)) (not= nil named.default))
          (tset node.properties schema.marker (property-value named named.default))))
    ;; Ort der Zeile reflection-probe für Meldungen und ob der Leser dort ein Feld abgelehnt hat (er nennt es
    ;; selbst; die Probe fehlt dann, statt mit der Vorgabe zu backen: scene_bindings.fnl).
    (when (= component.name "reflection-probe")
      (set node.probe-where (.. (or component.file state.file state.name) ":" (tostring line)))
      (let [(_ problems) (cv.from-texts component.name component.texts)]
        (set node.probe-rejected (> (length problems) 0))))
    (each [_ field (ipairs schema.fields)]
      (let [value (. given field.name)
            from (or field.from {})]
        (when (not= value nil)
          (if (= component.name "model")
              (if (= field.name "path") (resolve-model state node value line)
                  (tset node.properties from.property value))
              (= component.name "transform") nil
              ;; parent.entity setzt effective-parents (Eltern und Lage); parent.node geht unten als Eigenschaft
              ;; attach-node in den Knoten, scenes.fnl hängt damit an den Knoten.
              (and (= component.name "parent") (= field.name "entity")) nil
              (= field.type :entity)
              (do
                (when (not state.references) (set state.references []))
                (table.insert state.references {: node :property from.property :target value : line
                                                 :file state.file}))
              from.property (tset node.properties from.property (property-value field value))
              from.properties (each [index property (ipairs from.properties)]
                                (tset node.properties property (. value index)))
              from.light (let [light (ensure-light node)]
                           (set-kind state node :light line)
                           ;; Listen (light.layers) gehen unverändert hinein; single nimmt Tabellen als Vektor.
                           (tset light from.light (if (= field.type :list) value
                                                      (single (if (= field.type :angle) (rad value) value)))))
              from.camera (let [camera (ensure-camera node)]
                            (set-kind state node :camera line)
                            (tset camera from.camera (single (if (= field.type :angle) (rad value) value))))
              ;; Einstellungen der ganzen Szene: scenes.fnl setzt sie beim Aufstellen (environment, lightmaps).
              from.scene (tset (ensure-setting state node component.name line) field.name value)
              (note-once state (.. component.name "." field.name) line
                         (.. component.name "." field.name " wirkt beim Aufstellen noch nicht (nicht übernommen)"))))))
    ;; Auch ohne Feld (streaming allein: alle Vorgaben) steht die Einstellung am Knoten.
    (when (or (= component.name "environment") (= component.name "lightmaps") (= component.name "streaming"))
      (ensure-setting state node component.name line))
    (when (= component.name "light") (set-kind state node :light line) (ensure-light node))
    (when (= component.name "camera") (set-kind state node :camera line) (ensure-camera node))))

(fn reference-list? [component key]
  "Ob ein Feld einer Komponente eine Liste von Verweisen ist (list mit items entity, etwa Npc.waypoints)."
  (let [field (if component.game (ct.field-of component.name key) (cv.field-of component.name key))]
    (and field (= field.type :list) (= field.items :entity))))

(fn list-text [component key]
  "Der Text einer Liste von Verweisen aus den gelesenen Werten: Der Leser hat unbekannte Einträge herausgenommen
  (Meldung mit Datei und Zeile), die übrigen gelten; nil, wenn keiner blieb."
  (let [value (or (. component.values key) (. component.values (pick-values 1 (key:gsub "_" "-"))))]
    (when (and (= (type value) :table) (> (length value) 0)) (table.concat value ","))))

(fn game-texts [component]
  "Die Felder einer Spielkomponente als Text, Namen wie in einer glb mit Bindestrich statt Unterstrich. Eine Liste
  von Verweisen kommt aus den bereinigten Werten (Leser und Spiel einig)."
  (let [texts {}]
    (each [_ field (ipairs component.fields)]
      (tset texts (pick-values 1 (field.key:gsub "_" "-"))
            ;; Ohne gelesene Werte (Schema beim Lesen unbekannt, etwa im Editor) bleibt der Text.
            (if (and (reference-list? component field.key) (next (or component.values {})))
                (list-text component field.key)
                field.text)))
    texts))

(fn apply-game [state node component]
  "Eine Spielkomponente des Blocks. Die erste einer Entity (auch die über type einer glb unter @Knoten) wird type und
  ihre Felder Eigenschaften, wie bei einer glb; node.games nennt alle in Folge ({:name :line}, jede weitere mit ihren
  Feldern als Text in texts; mehrere je Entity, je Art eine). Ist der Typ keinem Skript bekannt
  (options.known-type?), wird das mit Zeile gemeldet und die Komponente ausgelassen. Liefert known-type? :declared
  (nur ein Schema aus dem Quelltext, im Editor), wird sie ohne Meldung ausgelassen (der Inspektor zeigt sie)."
  (let [name component.name
        line component.line.number
        texts (game-texts component)
        known (or (not state.known-type?) (state.known-type? name))]
    (if (= known :declared)
        nil
        (not known)
        (note state line (.. "Spielkomponente " name ": kein Skript hat diesen Typ als Struct angelegt (ausgelassen)"))
        (let [games (or node.games (let [fresh []] (set node.games fresh) fresh))
              first node.properties.type]
          ;; Der Typ der glb kommt zuerst, die Komponenten des Blocks ergänzen oder überschreiben ihn.
          (when (and first (= (length games) 0)) (table.insert games {:name first}))
          (if (or (not first) (and (= first name) (not node.game-line)))
              (do
                (if first (tset (. games 1) :line line) (table.insert games {: name : line}))
                (set node.game-line line)
                (set node.game-texts texts)
                (tset node.properties :type name)
                (each [key text (pairs texts)]
                  (tset node.properties key text)))
              (table.insert games {: name : texts : line}))))))

(fn apply-extras [state node component]
  "Freie Eigenschaften (extras) als Text in node.properties, die Namen wie in einer glb mit Bindestrich statt
  Unterstrich. Was die Spielkomponente desselben Blocks schon nennt, behält deren Wert (Meldung)."
  (let [given component.values
        game (or node.game-texts {})]
    (each [_ field (ipairs component.fields)]
      (let [text (. given field.key)
            property (pick-values 1 (field.key:gsub "_" "-"))]
        (when (not= text nil)
          (if (or (not= (. game field.key) nil) (not= (. game property) nil))
              (note state component.line.number
                    (.. "extras." field.key ": nennt auch die Spielkomponente " node.properties.type
                        "; es gilt deren Wert"))
              (tset node.properties property text)))))))

(fn apply-params [node component]
  "Werte der Parameter (Komponente param) als Text in node.params, je Name eines Parameters; scenes.fnl setzt sie
  an der Entity (eigener Namensraum, nicht in node.properties)."
  (each [_ field (ipairs component.fields)]
    (let [text (. component.values field.key)]
      (when (not= text nil)
        (when (not node.params) (set node.params {}))
        (tset node.params field.key text)))))

(fn apply-components [state node entity]
  ;; Freie Eigenschaften zuletzt: Sie weichen der Spielkomponente. Eine Komponente aus einer Vorlage meldet
  ;; mit der Datei, in der ihre Zeile steht (component.file).
  ;; Eine Zone ist die Komponente zone, die freie Eigenschaft zone einer glb (@Knoten) oder eine Zeile extras zone=…
  ;; (diese setzt apply-extras erst nach environment): Dann ist environment ein Bereich, keine „zweite Entity“.
  (set state.zone-entity (not= nil node.properties.zone))
  (each [_ component (ipairs entity.components)]
    (when (or (= component.name "zone")
              (and (cv.free? component.name) (not= nil (. component.values "zone"))))
      (set state.zone-entity true)))
  (each [_ component (ipairs entity.components)]
    (set state.file component.file)
    (if component.game (apply-game state node component)
        (cv.free? component.name) nil
        (cv.component component.name) (apply-engine state node component)
        ;; Unbekannte Komponenten hat der Leser schon gemeldet.
        nil))
  (each [_ component (ipairs entity.components)]
    (set state.file component.file)
    (when (and (not component.game) (cv.free? component.name))
      (if (= component.name "param") (apply-params node component) (apply-extras state node component))))
  (set state.file nil))

(fn strip-component [state node name line]
  "Nimmt eine Komponente aus einem Knoten der glb (remove @Knoten komponente)."
  (let [schema (cv.component name)]
    (if (not schema)
        (if (= node.properties.type name) (tset node.properties :type nil)
            (string.find name "^%u")
            (note state line (.. "Knoten " node.name " hat die Spielkomponente " name " nicht (type = "
                                 (tostring node.properties.type) ")"))
            nil)
        (= name "transform")
        (note state line "transform lässt sich nicht herausnehmen (jede Entity hat eine Lage)")
        (= name "param") (set node.params nil)
        schema.free
        ;; Freie Eigenschaften der glb: alle, die keine Komponente der Engine liest und die nicht type sind.
        (each [_ key (ipairs (sorted-keys node.properties))]
          (when (= nil (cv.free-key-problem key)) (tset node.properties key nil)))
        (do
          (when schema.marker (tset node.properties schema.marker nil))
          (each [_ field (ipairs schema.fields)]
            (let [from (or field.from {})]
              (when from.property (tset node.properties from.property nil))
              (each [_ property (ipairs (or from.properties []))] (tset node.properties property nil))))
          (when (and (= name "light") (= node.kind :light)) (set node.kind :empty) (set node.light nil))
          (when (and (= name "camera") (= node.kind :camera)) (set node.kind :empty) (set node.camera nil))
          (when (= name "model")
            (set node.model nil)
            (set node.mesh-name nil)
            (when (= node.kind :mesh) (set node.kind :empty)))))))

(set resolve-model
     (fn [state node value line]
       "model path=…: eine ganze Datei (wie die Eigenschaft model einer glb; Rahmen um alle ihre Netze, wenn der Leser
       model-bounds kennt) oder ein Knoten einer glb (datei.glb#Knoten: dessen Netz und Rahmen, wie ein Knoten der glb
       selbst)."
       (let [(path name) (cv.asset-parts value)]
         (if (not name)
             (do
               (set node.model path)
               (tset node.properties :model nil)
               (when (= node.kind :empty) (set node.kind :mesh))
               ;; Körpergröße aus dem Modell: Rahmen der ganzen Datei statt eines Würfels mit Kante 1.
               ;; Ohne Netz in der Datei (oder eine Datei, die scene-nodes nicht liest, etwa .obj) bleibt der Würfel.
               (when state.reader.model-bounds
                 (let [(center half) (state.reader.model-bounds path)]
                   (when (and center half)
                     (set node.bounds-center center)
                     (set node.bounds-half half)))))
             (let [source (state.reader.model-node path name)]
               (if (and source source.model)
                   (do
                     (set node.model source.model)
                     (set node.mesh-name source.mesh-name)
                     (set node.bounds-center source.bounds-center)
                     (set node.bounds-half source.bounds-half)
                     (tset node.properties :model nil)
                     (when (= node.kind :empty) (set node.kind :mesh)))
                   (note state line (.. "model.path: " value " nennt keinen Knoten mit Netz (nicht übernommen)"))))))))

;;; Knoten der Datei

(fn own-node [entity]
  "Ein neuer Knoten für eine Entity mit Kennung, noch ohne Komponenten."
  {:name (or entity.name entity.id) :id entity.id :key entity.id :kind :empty :position [0 0 0] :rotation [0 0 0]
   :scale [1 1 1] :forward [0 0 -1] :properties {} :bounds-center [0 0 0] :bounds-half [0.5 0.5 0.5]
   :entity-block entity})

(fn copy-properties [node]
  (let [fresh {}]
    (each [key value (pairs node.properties)] (tset fresh key value))
    (set node.properties fresh)))

(fn read-imports [state document]
  "Liest die Knoten jeder eingebundenen glb; Knotenname -> Knoten (der erste bei Doppelten). nil und Ursache, wenn
  eine glb nicht ladbar ist."
  (var failed nil)
  (each [_ entry (ipairs document.imports) &until failed]
    (let [nodes (state.reader.glb-nodes entry.path state.position state.rotation state.scale)]
      (if (not nodes) (set failed (.. state.name ":" entry.line.number ": import " entry.path " lässt sich nicht laden"))
          (do
            (set entry.nodes nodes)
            (each [index node (ipairs nodes)]
              (set node.import entry)
              (set node.glb-parent (when node.parent (. nodes node.parent)))
              (let [known (. state.by-node node.name)]
                (if (not known) (do (tset state.by-node node.name node) (set node.key (.. "@" node.name)))
                    (when (not (. state.twins node.name))
                      (tset state.twins node.name true)
                      (note state entry.line.number
                            (.. "Knoten " node.name " steht mehrfach (" known.import.path ", " entry.path
                                "); @" node.name " meint den ersten"))))))))))
  failed)

(fn glb-node [state name line what]
  (let [node (. state.by-node name)]
    (when (not node)
      (note state line (.. what " @" name ": keinen solchen Knoten in den Dateien unter import (ausgelassen)")))
    node))

(fn reference-node [state text]
  "Der Knoten, auf den ein Wert der Feldart entity zeigt (Kennung oder @Knoten), oder nil."
  (if (= (text:sub 1 1) "@") (. state.by-node (text:sub 2))
      (. state.by-id text)))

;;; Folge und Eltern

(fn place-node [state node order]
  "Stellt node in die Folge und danach, wer auf ihn als Eltern gewartet hat (außer er steht schon: ein Kreis)."
  (when (not (. state.done node))
    (table.insert order node)
    (tset state.done node true)
    (let [waiting (. state.waiting node)]
      (when waiting
        (tset state.waiting node nil)
        (each [_ child (ipairs waiting)] (place-node state child order))))))

(fn arrange [state]
  "Die Folge der Knoten: Dateifolge, nur wer seine Eltern erst nach sich hat, rückt direkt hinter sie (stabil; die
  glb behält ihre Folge). Was im Kreis aufeinander wartet, kommt am Ende ohne Eltern dazu, mit Meldung."
  (let [order []]
    (each [_ node (ipairs state.all)]
      (let [parent (or node.parent-node node.view-anchor)]
        (if (or (not parent) (. state.done parent)) (place-node state node order)
            (do
              (when (not (. state.waiting parent)) (tset state.waiting parent []))
              (table.insert (. state.waiting parent) node)))))
    (each [_ node (ipairs state.all)]
      (when (not (. state.done node))
        (set state.file node.parent-file)
        (note state (or node.parent-line 0) (.. "Kreis über die Eltern bei " node.name "; ohne Eltern aufgestellt"))
        (set state.file nil)
        (set node.parent-node nil)
        (set node.view-anchor nil)
        (place-node state node order)))
    order))

(fn transform-values [node block]
  "Die Felder von transform aus dem Block (nil, wo nichts steht); Winkel im Bogenmaß."
  (let [component (and block (. block.by-component :transform))
        given (and component component.values)]
    (when given
      (values (single given.position)
              (when given.rotation (single [(rad (. given.rotation 1)) (rad (. given.rotation 2)) (rad (. given.rotation 3))]))
              (single given.scale) true))))

(fn flag? [value]
  (or (= value true) (= value "true") (= value 1) (= value "1")))

(fn effective-parents [state]
  "Eltern je Knoten: parent aus der Datei, sonst an Knoten der glb der Elternknoten mit attach. Ein Ego-Modell
  (model view=true, Eigenschaft view-model) steht statt dessen relativ zur ersten Kamera der Szene (view-anchor): So
  stellt es der Editor auf; im Spiel folgt es der laufenden Kamera."
  (var camera nil)
  (each [_ node (ipairs state.all) &until camera]
    (when (and (= node.kind :camera) (not node.removed)) (set camera node)))
  (each [_ node (ipairs state.all)]
    (let [block node.entity-block
          parent (and block (. block.by-component :parent))
          text (and parent (. parent.values :entity))
          view (flag? node.properties.view-model)]
      (when (and parent (not view) (. node.properties :attach-node))
        ;; Ort der Zeile für die Meldung, wenn der Knoten beim Aufstellen fehlt.
        (set node.attach-where (.. (or parent.file state.name) ":" (or parent.line.number "neu"))))
      (if view
          ;; Hängt das Ego-Modell an einer Entity mit camera (wie in Godot und Unity ein Kind der Kamera, auch in einer
          ;; Vorlage), ist sie der Anker; sonst die erste Kamera der Szene, und ein anderer Elternteil wird gemeldet.
          (let [target (and text (reference-node state text))
                anchor (if (and target (not target.removed) (= target.kind :camera)) target camera)]
            (when (and text (not= anchor target))
              (set state.file parent.file)
              (note state parent.line.number "parent: an einem Ego-Modell (model view=true) nur eine Entity mit camera")
              (set state.file nil))
            (tset node.properties :attach nil)
            (tset node.properties :attach-node nil)
            ;; Versatz in einer .scene genau aus transform (ohne Umweg über die Weltlage); aus einer glb rechnet
            ;; scene_bindings ihn aus der Lage zur Kamera.
            (when block
              (let [(position rotation scale) (transform-values node block)]
                (set node.view-offset-file [(or position [0 0 0]) (or rotation [0 0 0]) (or scale [1 1 1])])))
            (when (and anchor (not= anchor node)) (set node.view-anchor anchor)))
          text
          (let [target (reference-node state text)]
            (set node.parent-line parent.line.number)
            (set node.parent-file parent.file)
            (if (and target (not target.removed))
                (do (set node.parent-node target) (set node.parent-explicit true))
                (do
                  ;; Auch nicht an den Elternknoten der glb: Die Datei sagt, woran es hängt.
                  (tset node.properties :attach nil)
                  (set state.file parent.file)
                  (note state parent.line.number (.. "parent.entity: " text " steht nicht in der Szene (ohne Eltern)"))
                  (set state.file nil))))
          (and node.glb-parent (not node.glb-parent.removed) (flag? node.properties.attach))
          (set node.parent-node node.glb-parent)))))

(fn place-all [state order]
  "Rechnet die Lage jedes Knotens in der Welt aus, Eltern vor Kindern."
  (let [instance (matrix-of state.position state.rotation state.scale)
        plain (identity? state.position state.rotation state.scale)]
    (each [_ node (ipairs order)]
      (let [(position rotation scale given) (transform-values node node.entity-block)
            ;; Ein Ego-Modell steht relativ zur Kamera der Szene wie ein Kind zu seinen Eltern.
            parent (or node.parent-node node.view-anchor)
            imported (not= node.import nil)]
        (if (and (not imported) (not parent) plain)
            ;; Eine eigene Entity ohne Eltern in einer Szene am Ursprung: die Zahlen der Datei unverändert.
            (let [m (matrix-of (or position [0 0 0]) (or rotation [0 0 0]) (or scale [1 1 1]))]
              (set node.position (or position [0 0 0]))
              (set node.rotation (or rotation [0 0 0]))
              (set node.scale (or scale [1 1 1]))
              (set node.forward (forward-of m))
              (let [b node.bounds-center]
                (set node.center [(+ (* (. m 1) (. b 1)) (* (. m 4) (. b 2)) (* (. m 7) (. b 3)) (. m 10))
                                  (+ (* (. m 2) (. b 1)) (* (. m 5) (. b 2)) (* (. m 8) (. b 3)) (. m 11))
                                  (+ (* (. m 3) (. b 1)) (* (. m 6) (. b 2)) (* (. m 9) (. b 3)) (. m 12))]))
              (set node.moved true))
            (not imported)
            (let [base (if parent (node-matrix parent) instance)]
              (set-world node (multiply base (matrix-of (or position [0 0 0]) (or rotation [0 0 0]) (or scale [1 1 1]))))
              (set node.moved true))
            given
            ;; Ein Knoten der glb mit transform im Block: relativ zu seinen Eltern, sonst zur Lage der Szene; was
            ;; der Block nicht nennt, bleibt, wie es in der glb relativ dazu steht.
            (let [base (if parent (or parent.old-matrix (node-matrix parent)) instance)
                  (p r s) (decompose (multiply (inverse base) (node-matrix node)))
                  target (if parent (node-matrix parent) instance)]
              (set node.old-matrix (node-matrix node))
              (set-world node (multiply target (matrix-of (or position p) (or rotation r) (or scale s))))
              (set node.moved true))
            (and parent parent.moved (not node.parent-explicit) (not node.view-anchor))
            ;; Angehängt an einen Elternknoten, der sich bewegt hat: zieht mit, wie es in der glb an ihm hing.
            (let [old (or parent.old-matrix (node-matrix parent))]
              (set node.old-matrix (node-matrix node))
              (set-world node (multiply (node-matrix parent) (multiply (inverse old) node.old-matrix)))
              (set node.moved true))
            nil)))))

;;; Vorlagen
;;;
;;; Ein Block mit prefab <pfad> ist ein Exemplar einer Vorlage, einer gewöhnlichen Szenendatei mit genau einer Entity
;;; ohne parent (der Wurzel) und ohne import. Beim Aufstellen gibt es danach keine Vorlage mehr, nur Entitäten: Die
;;; Wurzel bekommt die Kennung des Blocks, jedes Kind Block/Kind, ein Kind eines geschachtelten Exemplars
;;; Block/Exemplar/Kind. Jede Entity der Vorlage wird ein Block wie aus der Datei, aus Schichten je Feld: die Zeilen
;;; der Vorlage, darüber die der Exemplare, die sie enthalten, von innen nach außen (wer weiter außen steht, gewinnt;
;;; die Zeilen eines Blocks vor seinen override, remove zuletzt). Ändert sich die Vorlage, kommt beim Neuladen in jedem
;;; Exemplar an, was keine Schicht darüber nennt.

(fn normal-key [key] (pick-values 1 (key:gsub "_" "-")))

(fn accepted? [component field]
  "Ob der Leser den Wert eines Felds angenommen hat; abgelehnte stehen nur als Text da und kommen nicht mit (ohne
  Schema bleibt eine Spielkomponente Text: dann alle)."
  (or (and component.game (not (ct.schema-of component.name)))
      (not= (. component.values field.key) nil)
      (not= (. component.values (normal-key field.key)) nil)))

(fn reference-names [component]
  "Die Felder der Art entity einer Komponente als Menge (Namen mit Bindestrich)."
  (let [names {}]
    (if component.game
        (each [_ name (ipairs (ct.entity-fields component.name))] (tset names name true))
        (let [schema (cv.component component.name)]
          (when schema
            (each [_ field (ipairs schema.fields)]
              (when (cv.reference-field? field) (tset names field.name true))))))
    names))

(fn merge-component [merged component file map-reference]
  "Legt die Felder einer Zeile über eine Komponente (Überschreibung je Feld; my_field und my-field sind dasselbe).
  Verweise der Art entity übersetzt map-reference in Kennungen der Szene. Die Zeile, in der zuletzt etwas stand,
  gilt für Meldungen."
  (let [references (reference-names component)]
    (each [_ field (ipairs component.fields)]
      (when (accepted? component field)
        (let [key field.key
              normal (normal-key key)
              slot (. merged.slots normal)
              given-key (if (not= (. component.values key) nil) key normal)
              given (. component.values given-key)
              reference? (and (. references normal) (= (type given) :string))
              ;; Liste von Verweisen (items entity): jeder Eintrag wie ein Verweis übersetzt (Vorlagen);
              ;; ein Name (keine Kennung) bleibt, wie er ist.
              mapped (when (and (. references normal) (= (type given) :table))
                       (icollect [_ item (ipairs given)]
                         (if (item:find "^[%l][%l%d_-]*$") (map-reference item) item)))
              ;; Ein einzelner Verweis, der keine Kennung ist (ein eindeutiger Name), bleibt wie in Listen.
              text (if reference? (if (or (given:find "^[%l][%l%d_/-]*$") (= (given:sub 1 1) "@"))
                                      (map-reference given) given)
                       mapped (table.concat mapped ",")
                       field.text)]
          (when slot
            (let [old (. merged.fields slot)]
              (tset merged.texts old.key nil)
              (tset merged.values old.key nil)
              (tset merged.values (normal-key old.key) nil)))
          (if slot (tset merged.fields slot {: key : text})
              (do
                (table.insert merged.fields {: key : text})
                (tset merged.slots normal (length merged.fields))))
          (tset merged.texts key text)
          (when (not= given nil) (tset merged.values given-key (if reference? text mapped mapped given))))))
    (set merged.line component.line)
    (set merged.file file)))

(fn layer [block components file map-reference]
  "Legt gleiche Arten nach ihrem Vorkommen übereinander; zusätzliche Zeilen bleiben getrennt."
  (let [counts {}]
    (each [_ component (ipairs components)]
      (let [rank (+ (or (. counts component.name) 0) 1)]
        (tset counts component.name rank)
        (var seen 0)
        (var merged nil)
        (each [_ other (ipairs block.components) &until merged]
          (when (= other.name component.name)
            (set seen (+ seen 1))
            (when (= seen rank) (set merged other))))
        (when (not merged)
          (set merged {:name component.name :game component.game :fields [] :texts {} :values {} :slots {}})
          (table.insert block.components merged)
          (when (= rank 1) (tset block.by-component component.name merged)))
        (merge-component merged component file map-reference)))))

(fn strip [block name]
  "Nimmt eine Komponente aus einem Block (remove <pfad> <komponente>)."
  (tset block.by-component name nil)
  (for [index (length block.components) 1 -1]
    (when (= (. block.components index :name) name) (table.remove block.components index))))

(fn template-root [document]
  "Die Wurzel einer Vorlage, oder nil und der Grund: genau eine Entity ohne parent, selbst kein Exemplar."
  (let [roots (icollect [_ entity (ipairs document.entities)]
                (let [parent (. entity.by-component :parent)]
                  (when (not (and parent (. parent.values :entity))) entity)))
        root (. roots 1)]
    (if (not= (length roots) 1)
        (values nil (.. (length roots) " Entitäten ohne parent ("
                        (table.concat (icollect [index entity (ipairs roots)] (when (<= index 4) entity.key)) ", ")
                        (if (> (length roots) 4) ", …" "") "); die Wurzel einer Vorlage ist genau eine"))
        root.prefab
        (values nil (.. "die Wurzel " root.key " ist selbst ein Exemplar (prefab); geschachtelt wird über ein Kind"))
        root)))

(fn template-of [state path]
  "Das gelesene Dokument einer Vorlage und ihre Wurzel (einmal je Pfad und Aufstellen, über reader.scene-document),
  oder nil, nil und die Ursache. Meldungen ihres Lesens kommen einmal zu denen der Szene."
  (var known (. state.templates path))
  (when (not known)
    (let [(document cause) (if state.reader.scene-document (state.reader.scene-document path)
                               (values nil (.. path ": Vorlagen lassen sich hier nicht lesen")))]
      (set known (if (not document) {: cause}
                     (> (length document.imports) 0)
                     {:cause (.. path ": eine Vorlage bindet keine glb ein (import); einen Knoten nennt model "
                                 "path=datei.glb#Knoten")}
                     (let [(root reason) (template-root document)]
                       (if root {: document : root} {:cause (.. path ": " reason)}))))
      (tset state.templates path known)
      (table.insert state.template-paths path)
      (when document
        (each [_ text (ipairs document.problems)]
          (table.insert state.problems {:file path :line (or (tonumber (: (text:sub (+ (length path) 2)) :match "^(%d+):"))
                                                             0)
                                        : text})))))
  (values known.document known.root known.cause))

(fn split-path [text]
  (icollect [part (string.gmatch (.. text "/") "([^/]*)/")] part))

(fn resolve-path [state key document root parts first]
  "Die Kennung in der Szene zum Kennungspfad parts (ab dem Glied first) in einer Vorlage, deren Exemplar key heißt:
  die Wurzel ist key selbst, ein Kind key/kind, ein Kind eines geschachtelten Exemplars key/exemplar/kind (dessen
  Wurzel key/exemplar); nil, wenn die Vorlage keine solche Entity hat."
  (let [entity (. document.by-key (. parts first))
        last? (= first (length parts))]
    (if (not entity) nil
        (= entity root) (when last? key)
        last? (.. key "/" entity.id)
        entity.prefab
        (let [(inner inner-root) (template-of state entity.prefab.path)]
          (when inner (resolve-path state (.. key "/" entity.id) inner inner-root parts (+ first 1))))
        nil)))

(fn resolver [state key document root]
  "Übersetzt Verweise der Art entity aus einer Vorlage in Kennungen der Szene; was die Vorlage nicht hat, zeigt ins
  Leere (gemeldet beim Aufstellen)."
  (fn [text]
    (if (= (text:sub 1 1) "@") text
        (or (resolve-path state key document root (split-path text) 1) (.. key "/" text)))))

(fn same [text] text)

(fn fail [state text]
  (when (not state.failed) (set state.failed text)))

(fn apply-edits [state key entity document root file]
  "override und remove eines Exemplars (Block entity mit der Kennung key in der Szene) auf die Blöcke seiner Vorlage;
  Pfade und Verweise gelten in der Vorlage. file: wo der Block steht (nil: in der Szene selbst)."
  (let [map (resolver state key document root)
        where (fn [path] (let [block (. state.blocks (or (resolve-path state key document root (split-path path) 1) ""))]
                           block))]
    (set state.file file)
    (each [_ override (ipairs entity.overrides)]
      (let [block (where override.target)]
        (when (not override.component.line) (set override.component.line override.line))
        (if block (layer block [override.component] file map)
            (note state override.line.number (.. "override " override.target ": keine solche Entity in der Vorlage "
                                                 entity.prefab.path " (ausgelassen)")))))
    (each [_ remove (ipairs entity.removes)]
      (let [block (where remove.target)
            line remove.line.number]
        (if (not block)
            (note state line (.. "remove " remove.target ": keine solche Entity in der Vorlage " entity.prefab.path
                                 " (ausgelassen)"))
            remove.component
            (if (. block.by-component remove.component) (strip block remove.component)
                (note state line (.. "remove " remove.target " " remove.component ": die Entity hat diese Komponente "
                                     "nicht")))
            (= block.key key)
            (note state line (.. "remove " remove.target ": das ist die Wurzel des Exemplars (ausgelassen; den Block "
                                 "aus der Datei nehmen)"))
            (tset state.removed block.key true))))
    (set state.file nil)))

(fn on-chain? [chain path]
  (accumulate [found false _ known (ipairs chain)] (or found (= known path))))

(fn expand-into [state out path key depth chain where]
  "Stellt die Blöcke der Vorlage path als Exemplar key in out (Folge der Vorlage, geschachtelte Exemplare an ihrer
  Stelle). depth: wie tief geschachtelt (das Exemplar in der Szene 1), chain: die Dateien bis hierher, where: Datei und
  Zeile der Zeile prefab. Kreis, zu tiefe Schachtelung und eine Vorlage, die sich nicht lesen lässt oder keine ist,
  lassen das Aufstellen scheitern (state.failed)."
  (if state.failed nil
      (> depth state.depth-limit)
      (fail state (.. where ": prefab " path ": Vorlagen tiefer als " state.depth-limit " geschachtelt ("
                      (table.concat chain " -> ") " -> " path ")"))
      (on-chain? chain path)
      (fail state (.. where ": Kreis über Vorlagen: " (table.concat chain " -> ") " -> " path))
      (let [(document root cause) (template-of state path)]
        (if (not document) (fail state (.. where ": prefab " path ": " cause))
            (let [inner-chain (icollect [_ known (ipairs chain)] known)
                  map (resolver state key document root)]
              (table.insert inner-chain path)
              (each [_ entity (ipairs document.entities) &until state.failed]
                (let [own (if (= entity root) key (.. key "/" entity.id))]
                  (if entity.prefab
                      (do
                        (expand-into state out entity.prefab.path own (+ depth 1) inner-chain
                                     (.. path ":" (or entity.prefab.line.number 0)))
                        (let [block (. state.blocks own)
                              (inner inner-root) (template-of state entity.prefab.path)]
                          (when (and block (not state.failed))
                            (when entity.name (set block.name entity.name))
                            (layer block entity.components path map)
                            (apply-edits state own entity inner inner-root path))))
                      (let [block {:id own :key own :name entity.name :components [] :by-component {}
                                   :prefab (when (= entity root) path)}]
                        (tset state.blocks own block)
                        (table.insert out block)
                        (layer block entity.components path map))))))))))

(fn drop-removed [state out]
  "Die Blöcke eines Exemplars ohne die herausgenommenen und alles, was an ihnen hängt."
  (var changed true)
  (while changed
    (set changed false)
    (each [_ block (ipairs out)]
      (let [parent (. block.by-component :parent)
            target (and parent (. parent.values :entity))]
        (when (and target (. state.removed target) (not (. state.removed block.key)))
          (tset state.removed block.key true)
          (set changed true)))))
  (icollect [_ block (ipairs out)] (when (not (. state.removed block.key)) block)))

(fn instance-blocks [state entity]
  "Die Blöcke des Exemplars, das der Block entity der Szene ist: die Vorlage, darüber die Zeilen des Blocks (Verweise
  darin gelten in der Szene) und seine override und remove (Verweise darin gelten in der Vorlage)."
  (let [out []
        path entity.prefab.path]
    (expand-into state out path entity.id 1 [state.name] (.. state.name ":" (or entity.prefab.line.number 0)))
    (when (not state.failed)
      (let [(document root) (template-of state path)
            block (. state.blocks entity.id)]
        (when entity.name (set block.name entity.name))
        (layer block entity.components nil same)
        (apply-edits state entity.id entity document root nil)))
    (drop-removed state out)))

;;; Ganze Datei

(fn nodes-of [document reader options]
  (let [options (or options {})
        state {:name (or options.name document.name "scene") : reader :problems [] :noted {} :by-node {} :twins {}
               :known-type? options.known-type?
               :by-id {} :done {} :waiting {} :all []
               ;; Vorlagen: gelesene Vorlagen nach Pfad, ihre Pfade in Folge, Blöcke der Exemplare nach
               ;; Kennung, herausgenommene Kennungen, Knoten je Exemplar, Grenze der Tiefe.
               :templates {} :template-paths [] :blocks {} :removed {} :expanded {}
               :depth-limit (or (and document.limits document.limits.depth) 8)
               :position (or options.position [0 0 0]) :rotation (or options.rotation [0 0 0])
               :scale (or options.scale [1 1 1])}
        failed (read-imports state document)]
    (if failed (values nil failed)
        (do
          ;; Herausnehmen (oben in der Datei): ganz oder eine Komponente.
          (each [_ remove (ipairs document.removes)]
            (let [node (glb-node state remove.node remove.line.number "remove")]
              (when node
                (if remove.component
                    (do
                      (when (not node.copied) (copy-properties node) (set node.copied true))
                      (strip-component state node remove.component remove.line.number))
                    (set node.removed true)))))
          ;; Blöcke in Dateifolge: @Knoten ergänzen die glb, Kennungen werden neue Knoten.
          (each [_ entity (ipairs document.entities)]
            (if entity.node
                (let [node (glb-node state entity.node entity.line.number "entity")]
                  (when node
                    (when (not node.copied) (copy-properties node) (set node.copied true))
                    (set node.entity-block entity)))
                entity.prefab
                ;; Ein Exemplar einer Vorlage: ihre Entitäten an der Stelle des Blocks.
                (let [nodes (icollect [_ block (ipairs (instance-blocks state entity))]
                              (let [node (own-node block)]
                                (set node.prefab block.prefab)
                                (tset state.by-id block.key node)
                                node))]
                  (tset state.expanded entity nodes))
                (tset state.by-id entity.id (own-node entity))))
          (if state.failed (values nil state.failed state.template-paths)
              (do
          ;; Alle Knoten in Dateifolge, noch ohne Eltern.
          (each [_ line (ipairs document.lines)]
            (if (= line.kind :import)
                (each [_ entry (ipairs document.imports)]
                  (when (= entry.line line)
                    (each [_ node (ipairs entry.nodes)]
                      (when (not node.removed) (table.insert state.all node)))))
                (and (= line.kind :entity) (. state.expanded line.entity))
                (each [_ node (ipairs (. state.expanded line.entity))] (table.insert state.all node))
                (and (= line.kind :entity) line.entity.id)
                (table.insert state.all (. state.by-id line.entity.id))))
          ;; Komponenten erst jetzt, in Dateifolge der Knoten (Modellknoten liest der reader).
          (each [_ node (ipairs state.all)]
            (when node.entity-block (apply-components state node node.entity-block)))
          (effective-parents state)
          (let [order (arrange state)]
            (place-all state order)
            ;; Stellen der Eltern in der neuen Folge; angehängt wird über attach wie bei glb.
            (let [index-of {}]
              (each [index node (ipairs order)] (tset index-of node index))
              (each [_ node (ipairs order)]
                (if node.parent-node
                    (do
                      (set node.parent (. index-of node.parent-node))
                      (when node.entity-block
                        (when (. node.entity-block.by-component :parent)
                          (tset node.properties :attach true))))
                    (set node.parent (when (and node.glb-parent (. index-of node.glb-parent))
                                       (. index-of node.glb-parent))))
                ;; Die Kamera, an der ein Ego-Modell im Editor steht (Griffe rechnen relativ zu ihr).
                (set node.view-camera (and node.view-anchor (. index-of node.view-anchor)))))
            ;; Verweise der Feldart entity (scatter.ground) nennen in Eigenschaften den Namen des Knotens.
            (each [_ reference (ipairs (or state.references []))]
              (let [target (reference-node state reference.target)]
                (if (and target (not target.removed))
                    (tset reference.node.properties reference.property target.name)
                    (do
                      (set state.file reference.file)
                      (note state reference.line (.. reference.target " steht nicht in der Szene (nicht übernommen)"))
                      (set state.file nil)))))
            ;; Was nur der Rechnung diente, kommt nicht mit; außer mit der Option keep (Export nach glTF: Block,
            ;; Quelle der glb, ob verschoben).
            (each [_ node (ipairs (if options.keep [] order))]
              (set node.import nil)
              (set node.glb-parent nil)
              (set node.parent-node nil)
              (set node.entity-block nil)
              (set node.old-matrix nil)
              (set node.moved nil)
              (set node.copied nil)
              (set node.game-line nil)
              (set node.parent-line nil)
              (set node.parent-file nil)
              (set node.game-texts nil)
              (set node.parent-explicit nil)
              (set node.view-anchor nil))
            (values order (sorted-problems state) state.template-paths))))))))

(fn document-nodes [document reader options]
  "Die Knotentabellen einer gelesenen Szenendatei (siehe oben), die Liste der Meldungen und die Pfade der Vorlagen,
  die darin stecken (in der Folge des ersten Lesens; für die Fassung beim Neuladen); nil und die Ursache, wenn eine
  eingebundene glb oder eine Vorlage nicht ladbar ist, Vorlagen im Kreis oder zu tief geschachtelt sind. Vorlagen
  liest reader.scene-document (pfad -> Dokument wie scene_text.read-scene, oder nil und Ursache). options: position,
  rotation (Bogenmaß), scale (je drei Zahlen) der ganzen Szene, name für Meldungen (sonst document.name),
  known-type? (Funktion: ob es zu einem Namen einer Spielkomponente ein Struct gibt; ohne sie wird nichts geprüft). Wie beim Lesen (scene_text.read-scene) ruht die
  Speicherbereinigung, bis die Knoten stehen: Sie ginge sonst immer wieder über das ganze Dokument, das gleich danach
  nicht mehr gebraucht wird (gemessen: 0,4 s weniger bei 81.000 Entitäten)."
  (let [running (collectgarbage :isrunning)
        _ (collectgarbage :stop)
        (ok nodes problems templates) (pcall nodes-of document reader options)]
    (when running (collectgarbage :restart))
    (if ok (values nodes problems templates) (error nodes 0))))

;;; Kennungen über Läufe

(fn stable-key [node]
  "Die Kennung eines Knotens aus einer Szenendatei, die über Läufe gilt (eigene Kennung oder @Knoten der glb unter
  import); nil für Knoten, die nur aus einer glb oder einer anderen Quelle kommen (dort gilt der Name). Nicht key
  allein: Andere Quellen dürfen ein Feld key tragen."
  (let [key node.key]
    (when (and (= (type key) :string) (or node.id (= (key:sub 1 1) "@")))
      key)))

(fn node-label [node]
  "Woran ein Neuaufstellen, ein Spielstand und das Gedächtnis einer Welt einen Knoten wiedererkennen: die Kennung,
  sonst der Name."
  (or (stable-key node) node.name))

;;; Vorlagen für den Rückweg aus glTF

(fn prefab-blocks [reader path key limits]
  "Die Blöcke eines frischen Exemplars key der Vorlage path, wie das Aufstellen sie baut (Wurzel key, Kinder key/kind;
  je Block :components mit :fields aus {:key :text}, :texts und :values); nil und die Ursache, wenn die Vorlage sich
  nicht lesen lässt, im Kreis steht oder zu tief ist. Dazu die Meldungen. Für den Vergleich mit einem aus glTF
  zurückgelesenen Exemplar: Was davon abweicht, wird override und remove."
  (let [state {:name path : reader :problems [] :noted {} :templates {} :template-paths [] :blocks {} :removed {}
               :depth-limit (or (and limits limits.depth) 8)}
        out []]
    (expand-into state out path key 1 ["(Rückweg)"] path)
    (if state.failed (values nil state.failed)
        (values (drop-removed state out) (sorted-problems state)))))

{: document-nodes : decompose : matrix-of : multiply : inverse : stable-key : node-label : prefab-blocks}
