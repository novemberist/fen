;; Zeitleisten der Szene zur Laufzeit. Eine Datei `.timeline` (timeline_text, timeline_check) bewegt Dinge der Szene
;; über die Zeit: Türen, Plattformen, Lichter, Kamerafahrten, Felder von Spielkomponenten, Abläufe von Figuren
;; (Streifen, auch durch einen Knoten Einmal des Graphen) und meldet Marken. Sie rückt in festen Schritten vor
;; (Spielzustand); das Bild mischt Entities und Kamera wie immer.
;;
;;   (local timelines (require :timelines))
;;   (local tl (timelines.timeline entity "scenes/hof.timeline" {:scene level :start :script}))
;;   (timelines.play-timeline entity)
;;   (timelines.each-timeline-marker (fn [entity name] (print name)))
;;
;; Die Komponente timeline einer Szene (Felder path, start, loop, speed) legt sie beim Aufstellen an (scenes.fnl); ohne
;; Aufruf im Spielskript schreitet die Engine sie selbst (entity_scripts.self-step), ein Spiel, das step-timelines
;; selbst ruft, behält den Takt. Der Stand liegt in _G (überlebt F5); clear-world räumt ab.
(local engine (require :engine))
(local tt (require :timeline_text))
(local check (require :timeline_check))
(local keyframes (require :keyframes))
(local entity-scripts (require :entity_scripts))

(local shared (or (rawget _G :__engine-timelines)
                  (let [fresh {:files {} :list [] :by-entity {} :markers [] :told {}}]
                    (rawset _G :__engine-timelines fresh)
                    fresh)))

(engine.on-clear :timelines (fn []
                              (set shared.list [])
                              (set shared.by-entity {})
                              (set shared.markers [])))

(local marker-hook "timeline-marker") ; ein mitgelieferter Haken (component_types.hooks)
;; Lichtstärke einer Szene wie scenes.fnl (point-factor): Watt eines Punktlichts in die Farbe der Engine.
(local point-factor (/ 1 (* 4 math.pi math.pi)))

(fn tell-once [inst key text]
  "Meldet text einmal je Schlüssel key. In der Vorschau (inst.preview) steht er gesammelt in inst.messages statt im
  Terminal (timeline-messages); je neu angelegter Vorschau-Zeitleiste beginnt das Gedächtnis von vorn."
  (let [told (if (and inst inst.preview)
                 (or inst.told (let [fresh {}] (set inst.told fresh) fresh))
                 shared.told)]
    (when (not (. told key))
      (tset told key true)
      (if (and inst inst.preview)
          (table.insert inst.messages text)
          (do (print text)
              (io.flush))))))

;;; Dateien

(fn read-all [path]
  (let [file (io.open path "rb")]
    (when file
      (let [content (file:read "*a")]
        (file:close)
        content))))

(fn model-of [path content quiet]
  "Liest den Text content zur Zeitleiste path. Mit quiet gibt es keine Ausgabe; die Meldungen stehen dann als Zeilen
  in :issues des Ergebnisses (stiller Weg für die Vorschau des Editors)."
  (let [(document reason) (if content (tt.read-text content path) (values nil (.. path ": Datei fehlt")))
        (model issues) (if document (check.run document) nil)]
    (when (not quiet)
      ;; Höchstens fünf Meldungen je Datei, dann die Zahl (Ausgabe eines Laufs unter 40 Zeilen).
      (each [index item (ipairs (or issues [])) &until (> index 5)]
        (print (.. "Zeitleiste " item.text)))
      (when (> (length (or issues [])) 5)
        (print (.. "Zeitleiste " path ": " (- (length issues) 5) " weitere Meldungen (im Editor alle)")))
      (when (> (length (or issues [])) 0) (io.flush)))
    {: model :reason (when (not model) reason) :issues (or issues []) :silent quiet}))

(fn load-timeline [path]
  "Das Modell der Datei path (Projektpfad) oder nil und Grund; einmal je Pfad gelesen, Meldungen einmal im Terminal."
  (let [known (. shared.files path)]
    (if known (values known.model known.reason)
        (let [real (engine.asset-file path)
              entry (model-of path (and real (read-all real)))]
          (tset shared.files path entry)
          (values entry.model entry.reason)))))

(fn define-timeline [path content quiet]
  "Legt die Zeitleiste path aus dem Text content an, statt sie zu lesen (Drehbücher). Liefert Modell oder nil und Grund;
  mit quiet (Vorschau) drittens die Meldungen als Zeilen, ohne sie zu drucken."
  (let [entry (model-of path content quiet)]
    (tset shared.files path entry)
    (values entry.model entry.reason (and quiet entry.issues))))

(fn define-model [path model issues]
  "Legt die Zeitleiste path aus einem schon geprüften Modell an (timeline_check.attach, etwa dem des offenen Dokuments):
  Der Editor prüft je Dokumentschritt ohnehin; so wird der Text nicht ein zweites Mal gelesen und geprüft (die
  doppelte Prüfung wäre die Hälfte des Neuaufbaus je Schritt). Meldungen wie beim stillen Weg
  (define-timeline quiet): in :issues, die Vorschau zeigt sie gesammelt. Liefert das Modell."
  (tset shared.files path (when model {: model :issues (or issues []) :silent true}))
  model)

(fn forget-timeline-files []
  "Vergisst die gelesenen Dateien; laufende Zeitleisten behalten ihr Modell."
  (each [k (pairs shared.files)] (tset shared.files k nil)))

;;; Ziele

(fn entity-of [found]
  (if (= (type found) :number) found
      (= (type found) :table) found.entity
      nil))

(fn scene-node [scene id]
  "Der Knoten der Szene mit der Kennung id (für die Werte der Datei, etwa die Lichtstärke) oder nil."
  (when (and scene scene.nodes)
    (accumulate [found nil _ node (ipairs scene.nodes) &until found]
      (when (= node.key id) node))))

(fn resolve [inst id]
  "Wer die Kennung id trägt: die Entity und der Knoten der Szene (by-id: Thing, Entity oder Knoten; ein Licht oder eine
  Kamera ohne Modell hat nur den Knoten). `self` ist die Entity der Zeitleiste; ohne Szene fragt options.resolve des
  Aufrufers. Liefert entity (oder nil) und node (oder nil); beides nil, wenn es nichts gibt."
  (if (= id "self") (values inst.entity nil)
      (let [found (if inst.resolve (inst.resolve id)
                      (and inst.scene inst.scene.by-id (. inst.scene.by-id id)))
            entity (entity-of found)
            node (or (scene-node inst.scene id) (and (= (type found) :table) (not found.entity) found))]
        (values (when (and entity (engine.alive? entity)) entity) node))))

(fn position-of [entity]
  (let [place (engine.slot entity)]
    (if place (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place))
        (values 0 0 0))))

(fn has-body? [entity]
  (let [(hx hy hz) (engine.body-half entity)]
    (or (> hx 0) (> hy 0) (> hz 0))))

(fn guided? [entity node body]
  "Ob die Spur den Ort über die Geschwindigkeit führt: mit body=guided bei jedem Körper, mit body=set nie, sonst bei
  einem beweglichen Körper ohne Masse (Szenendatei: body kind=dynamic mass=0, wie ein Mover). Ein statischer oder ein
  Körper mit Masse wird versetzt (die Schwerkraft arbeitete sonst gegen die Spur)."
  (if (= body "set") false
      (not (has-body? entity)) false
      (= body "guided") true
      (and node node.properties)
      (let [p node.properties]
        (and (not= (tostring (or p.body "")) "static") (not= (tostring (or p.body "")) "mesh") (= (tonumber p.mass) 0)))
      true))

(fn game-field [entity component field]
  "Komponente und Schemafeld einer Spielkomponente an der Entity, oder nil und Grund."
  (let [things (require :things)
        ct (require :component_types)
        it (things.component-of entity component)
        schema (ct.schema-of component)
        entry (and schema schema.by-name (. schema.by-name field))]
    (if (not it) (values nil (.. "die Entity hat keine Komponente " component))
        (not entry) (values nil (.. component " hat kein Feld " field))
        (not (. {:number true :integer true :angle true :boolean true :enum true :vector3 true :color true :text true}
                entry.type))
        (values nil (.. "Feld " field " der Art " (tostring entry.type) " ist nicht animierbar"))
        (values it entry))))

(fn current-light [state]
  ;; Eine Entity kann ein anderes Licht erhalten. Bei einem Knoten ohne Entity bleibt nur die Identität seines Lichts.
  (if state.entity (engine.light-of state.entity)
      (and state.light state.identity engine.light-identity (= state.identity (engine.light-identity state.light)))
      state.light))

(fn bind-track [inst track]
  "Bindet eine Spur an ihr Ziel (einmal, beim ersten Schritt): je Art die Werte, die sie zum Setzen braucht. Lichter und
  Kameras gehen auch an einem Knoten ohne Entity; alles andere braucht eine Entity."
  (let [(entity node) (resolve inst track.id)
        holder (or entity node)
        where (.. "Zeitleiste " inst.path ":" track.line)
        entry track.entry
        loose (or entry.camera (= (track.target:sub 1 6) "light."))]
    (if (not (if loose holder entity))
        (do (tell-once inst (.. where "\0" (tostring inst.scene)) (.. where ": keine Entity mit der Kennung " track.id))
            nil)
        (let [binding {: track : entity : node : holder :out [] :kind track.kind}]
          (case track.target
            "transform.position" (set binding.guided (guided? entity node track.body))
            (where (or "light.color" "light.power" "light.range"))
            (let [light (and node node.light)]
              ;; Was eine Spur nicht führt, bleibt beim Wert der Datei: Farbe und Stärke gehören zusammen.
              (let [state (or (. inst.lights holder)
                              {: entity :light (and node node.light-id) :identity (and node node.light-identity)
                               :color (if (and light light.color) [(. light.color 1) (. light.color 2) (. light.color 3)]
                                          [1 1 1])
                               :power (or (and light light.intensity) 100)})]
                (tset inst.lights holder state)
                (when (not (current-light state))
                  (tell-once inst (.. where "\0light") (.. where ": " track.id " hat kein Punktlicht")))
                (set binding.state state)))
            _ nil)
          (when (= track.kind :game)
            (let [(it field) (game-field entity entry.component entry.field)]
              (if (not it) (tell-once inst (.. where "\0game") (.. where ": " field))
                  ;; Die Werte der Schlüssel müssen zur Art des Felds passen (Zahl, drei Zahlen, Wahrheitswert, Wort).
                  (let [wanted (case field.type
                                 (where (or :number :integer :angle)) :number :boolean :boolean
                                 (where (or :vector3 :color)) :vector _ :word)
                        fits (accumulate [good true _ key (ipairs track.keys) &until (not good)]
                               (let [v key.value]
                                 (case wanted
                                   :number (= (type v) :number)
                                   :boolean (= (type v) :boolean)
                                   :vector (and (= (type v) :table) (= (length v) 3))
                                   _ (or (= (type v) :string) (= (type v) :number)))))]
                    (if fits (do (set binding.component it) (set binding.field field))
                        (tell-once inst (.. where "\0game")
                                   (.. where ": die Werte passen nicht zum Feld " entry.field " (" field.type ")")))))))
          (when entry.camera
            (when entity (tset inst.scene-ids entity track.id))
            (let [record (or (. inst.cameras holder) {: entity : node})]
              (tset inst.cameras holder record)
              (when (not inst.first-camera) (set inst.first-camera holder))
              (set binding.camera record)))
          (when (and (= track.kind :game) (not binding.component)) (set binding.kind :none))
          ;; Streifen: Dauer der Abläufe einmal nachsehen; ein fehlender Ablauf meldet hier (sonst bliebe er still).
          (when (= track.kind :strips)
            (set binding.durations
                 (icollect [_ strip (ipairs track.strips)]
                   (let [id (engine.find-animation entity strip.clip)]
                     (if (and id (> id 0)) (engine.animation-duration entity id)
                         (do (tell-once inst (.. inst.path "\0" strip.line "\0clip")
                                        (.. "Zeitleiste " inst.path ":" strip.line ": " track.id " hat keinen Ablauf "
                                            strip.clip))
                             0))))))
          (when (and (= track.kind :number) entry.morph (not (engine.find-morph entity entry.morph)))
            (tell-once inst (.. where "\0morph") (.. where ": " track.id " hat keine Verformung " entry.morph))
            (set binding.kind :none))
          binding))))

(fn bind [inst]
  (set inst.bindings [])
  (set inst.lights {})
  (set inst.cameras {})
  (set inst.scene-ids {})
  (set inst.first-camera nil)
  (each [_ track (ipairs inst.model.tracks)]
    (let [binding (bind-track inst track)]
      (when binding (table.insert inst.bindings binding))))
  (set inst.cut-entities
       (icollect [_ cut (ipairs inst.model.cuts)]
         (or (let [(entity node) (resolve inst cut.camera)]
               (when entity (tset inst.scene-ids entity cut.camera))
               (or entity node))
             (do (tell-once inst (.. inst.path "\0" cut.line)
                            (.. "Zeitleiste " inst.path ":" cut.line ": keine Kamera mit der Kennung " cut.camera))
                 false))))
  (set inst.bound true))

;;; Werte setzen

(fn game-value [field value]
  (case field.type
    :angle (if (= (type value) :number) (math.rad value) value)
    :integer (if (= (type value) :number) (math.floor (+ value 0.5)) value)
    _ value))

(fn apply-binding [inst binding t dt jump]
  "Setzt den Wert der Spur zur Zeit t. dt: Länge des Schritts für geführte Körper (Geschwindigkeit zum Ziel);
  jump: versetzen statt führen (Sprung der Zeitleiste)."
  (let [track binding.track
        entity binding.entity
        value (keyframes.sample track.curve t binding.out)]
    (when (and (not= value nil) (or (not entity) (engine.alive? entity)))
      (case track.target
        "transform.position"
        (if (and binding.guided (not jump) dt (> dt 0) (not inst.preview))
            (let [(x y z) (position-of entity)]
              (engine.set-velocity entity (/ (- (. value 1) x) dt) (/ (- (. value 2) y) dt) (/ (- (. value 3) z) dt)))
            ;; In der Vorschau setzt die Spur geführte Körper direkt (im Editor läuft keine Physik, ein Mover soll
            ;; nicht wandern); ohne Vorschau bleibt es bei der Geschwindigkeit.
            (do (engine.set-position entity (. value 1) (. value 2) (. value 3))
                (when binding.guided (engine.set-velocity entity 0 0 0))))
        "transform.rotation" (engine.set-rotation entity (math.rad (. value 1)) (math.rad (. value 2))
                                                  (math.rad (. value 3)))
        "transform.scale" (engine.set-stretch entity (. value 1) (. value 2) (. value 3))
        "look.visible" (engine.set-visible entity (= value true))
        "light.color" (let [s binding.state]
                        (for [c 1 3] (tset s.color c (. value c)))
                        (set s.dirty true))
        "light.power" (do (set binding.state.power value) (set binding.state.dirty true))
        "light.range" (let [id (current-light binding.state)] (when id (engine.set-light-range id value)))
        "camera.eye" (let [eye (or binding.camera.eye [])]
                       (for [c 1 3] (tset eye c (. value c)))
                       (set binding.camera.eye eye))
        "camera.target" (let [target (or binding.camera.target [])]
                          (for [c 1 3] (tset target c (. value c)))
                          (set binding.camera.target target))
        "camera.fov" (set binding.camera.fov value)
        _ (if track.entry.morph (when (not= binding.kind :none) (engine.set-morph entity track.entry.morph value))
              (and (= track.kind :game) binding.component)
              (if (= (type value) :table)
                  ;; Vektor: in die Liste des Felds schreiben (eine eigene, nicht die der Spur).
                  (let [own (. binding.component binding.field.name)
                        list (if (and (= (type own) :table) (not= own value)) own [])]
                    (for [c 1 3] (tset list c (. value c)))
                    (tset binding.component binding.field.name list))
                  (tset binding.component binding.field.name (game-value binding.field value))))))))

(fn flush-lights [inst]
  (each [_ state (pairs inst.lights)]
    (when state.dirty
      (set state.dirty false)
      (let [id (current-light state)
            strength (* state.power point-factor)]
        (when id
          (engine.set-light-color id (* strength (. state.color 1)) (* strength (. state.color 2))
                                  (* strength (. state.color 3))))))))

(fn forward-of [entity]
  "Blickrichtung einer Entity aus ihrer Drehung (Folge z, x, y; Blick entlang -z)."
  (let [place (engine.slot entity)]
    (if (not place) (values 0 0 -1)
        (let [rx (. engine.rotation-x place)
              ry (. engine.rotation-y place)]
          (values (- (* (math.cos rx) (math.sin ry))) (math.sin rx) (- (* (math.cos rx) (math.cos ry))))))))

(fn camera-at [inst t]
  "Wer die Kamera zur Zeit t trägt (Entity oder Knoten): der letzte Schnitt bis t, sonst die erste Kameraspur."
  (let [cuts inst.model.cuts
        index (keyframes.find cuts (length cuts) t)
        cut-holder (and (> index 0) (. inst.cut-entities index))]
    (or cut-holder inst.first-camera)))

(fn place-of [holder]
  "Ort und Blickrichtung einer Entity (aus ihrer Drehung) oder eines Knotens der Szene (position, forward)."
  (if (= (type holder) :number)
      (let [(x y z) (position-of holder)
            (fx fy fz) (forward-of holder)]
        (values x y z fx fy fz))
      (let [p (or holder.position [0 0 0])
            f (or holder.forward [0 0 -1])]
        (values (. p 1) (. p 2) (. p 3) (. f 1) (. f 2) (. f 3)))))

(fn apply-camera [inst t]
  "Setzt die Kamera zur Zeit t. In der Vorschau (inst.preview) wird sie nicht gesetzt: Der Leseweg legt dieselben
  Werte in inst.camera-read ab (timeline-camera), und die Hauptkamera, Linse und Hörer des Editors bleiben, wie sie
  waren."
  (when inst.model.camera
    (let [holder (camera-at inst t)]
      (when (and holder (or (not= (type holder) :number) (engine.alive? holder)))
        (let [record (. inst.cameras holder)
              (px py pz fx fy fz) (place-of holder)
              eye (and record record.eye)
              target (and record record.target)
              (ex ey ez) (if eye (values (. eye 1) (. eye 2) (. eye 3)) (values px py pz))
              (tx ty tz) (if target (values (. target 1) (. target 2) (. target 3))
                             (values (+ ex fx) (+ ey fy) (+ ez fz)))
              ;; Öffnungswinkel: die Spur camera.fov, sonst die Komponente camera der Kamera (Knoten der Szene).
              node (if (= (type holder) :table) holder (scene-node inst.scene (. inst.scene-ids holder)))
              lens (and node node.camera)
              fov (or (and record record.fov) (and lens lens.fov (math.deg lens.fov)))]
          (set inst.camera-entity (if (= (type holder) :number) holder (and node node.entity)))
          (if inst.preview
              (set inst.camera-read {:eye [ex ey ez] :target [tx ty tz] :fov fov :holder holder
                                     :entity inst.camera-entity})
              (do
                (engine.set-camera ex ey ez tx ty tz)
                (when fov
                  (let [(_ near far) (engine.camera-lens)]
                    (engine.set-camera-lens fov (or (and lens lens.near) near) (or (and lens lens.far) far)))))))))))

;;; Streifen (Abläufe einer Figur)

(fn strip-end [inst binding index]
  "Ende des Streifens index einer Spur: at + length; ohne length bei Schleife der nächste Streifen oder das Ende der
  Zeitleiste, sonst die Dauer des Ablaufs durch das Tempo."
  (let [strips binding.track.strips
        strip (. strips index)
        after (. strips (+ index 1))]
    (if strip.length (+ strip.at strip.length)
        (and strip.loop (not strip.slot)) (if after after.at math.huge)
        (+ strip.at (/ (or (. binding.durations index) 0) strip.speed)))))

(fn release-strip [inst binding fade]
  "Der Streifen einer Figur endet: Ein ruhender Graph übernimmt wieder oder die Vorschau gibt den Grundablauf zurück."
  (when binding.holds
    (set binding.holds false)
    (let [graphs (. package.loaded :animation_graphs)]
      (when graphs (graphs.resume-animation-graph binding.entity (or fade 0)))))
  (when binding.preview-clip
    (let [state binding.preview-clip
          entity binding.entity]
      (set binding.preview-clip nil)
      (when (engine.alive? entity)
        (let [clip (and state.name (engine.find-animation entity state.name))]
          (if (and clip (> clip 0))
              (do (engine.play-animation entity clip state.loop)
                  (engine.set-animation-time entity state.time))
              (engine.stop-animation entity))
          (engine.set-animation-speed entity state.speed))))))

(fn start-strip [inst binding strip offset]
  (let [entity binding.entity
        graphs (. package.loaded :animation_graphs)]
    (if strip.slot
        (when (not (and graphs (graphs.play-animation-slot entity strip.slot strip.clip
                                                            {:fade (when (> strip.fade 0) strip.fade)
                                                             :time offset})))
          (tell-once inst (.. inst.path "\0" strip.line "\0slot")
                     (.. "Zeitleiste " inst.path ":" strip.line ": " binding.track.id " hat keinen Knoten Einmal "
                         strip.slot " in einem laufenden Animationsgraphen")))
        (do
          (when (and graphs (graphs.has-animation-graph? entity) (not (graphs.animation-graph-suspended? entity)))
            (graphs.suspend-animation-graph entity)
            (set binding.holds true))
          (let [before (when (and inst.preview (not binding.preview-clip)
                                  (not (and graphs (graphs.has-animation-graph? entity))))
                         ((. (require :snapshots) :capture-clip-state) entity))
                id (engine.play entity strip.clip strip.loop (when (and (> strip.fade 0) (<= offset 0)) strip.fade))]
            (if (= id 0)
                (tell-once inst (.. inst.path "\0" strip.line "\0clip")
                           (.. "Zeitleiste " inst.path ":" strip.line ": " binding.track.id " hat keinen Ablauf "
                               strip.clip))
                (do (when before (set binding.preview-clip before))
                    (engine.set-animation-speed entity strip.speed)
                    (when (> offset 0) (engine.set-animation-time entity (* offset strip.speed))))))))))

(fn step-strips [inst binding t jump]
  "Wählt den Streifen zur Zeit t; ein neuer beginnt (nach einem Sprung mitten darin), ein beendeter gibt die Figur frei."
  (let [strips binding.track.strips
        index (keyframes.find strips (length strips) t)
        active (and (> index 0) (< t (strip-end inst binding index)) index)]
    (when (or jump (not= active binding.strip))
      (let [previous (and binding.strip (. strips binding.strip))]
        (if active
            (let [strip (. strips active)]
              ;; Ein Streifen ohne slot übernimmt die Figur; folgt einer mit slot, gibt er sie vorher frei.
              (when (and strip.slot binding.holds) (release-strip inst binding strip.fade))
              (start-strip inst binding strip (if jump (- t strip.at) 0)))
            (release-strip inst binding (and previous previous.fade))))
      (set binding.strip active))))

;;; Schritt

(fn markers-between [inst from to inclusive]
  (let [markers inst.model.markers
        (first last) (keyframes.crossed markers from to inclusive)]
    (for [i first last]
      (let [name (. markers i :name)]
        (table.insert shared.markers [inst.entity name])
        (entity-scripts.deliver inst.entity marker-hook name (. markers i :at))))))

(fn apply-all [inst t dt jump]
  (each [_ binding (ipairs inst.bindings)]
    (if (= binding.kind :strips) (step-strips inst binding t jump)
        (not= binding.kind :none) (apply-binding inst binding t dt jump)))
  (flush-lights inst)
  (apply-camera inst t))

(fn finite? [number]
  (and (= (type number) :number) (< (math.abs number) math.huge)))

(fn speed-or [speed fallback]
  (let [n (tonumber speed)]
    (if (and (finite? n) (>= n 0)) n fallback)))

(fn loop-time [from advance span raw]
  ;; Der gewöhnliche Umbruch behält seine Rundung. Bei extremen, endlichen Werten kann der Quotient
  ;; zu groß werden, die Differenz ungenau werden oder die Summe überlaufen.
  (let [wrapped (- raw (* span (math.floor (/ raw span))))]
    (if (and (>= wrapped 0) (< wrapped span)) wrapped
        (finite? raw) (math.fmod raw span)
        (let [rest (math.fmod from span)
              jump (math.fmod advance span)
              left (- span rest)]
          (if (>= jump left) (- jump left) (+ rest jump))))))

(fn halt-bodies [inst]
  (each [_ binding (ipairs inst.bindings)]
    (when (and binding.guided (engine.alive? binding.entity)) (engine.set-velocity binding.entity 0 0 0))))

(fn release-all [inst]
  (each [_ binding (ipairs inst.bindings)]
    (when (= binding.kind :strips)
      (release-strip inst binding (let [s (and binding.strip (. binding.track.strips binding.strip))] (and s s.fade)))
      (set binding.strip nil))))

(fn hold-strips [inst]
  "Hält die Streifen der Vorschau an der Marke: Der Ablauf steht bei seiner Zeit (Tempo 0), die Figur bleibt in der
  Pose, und der Graph ruht weiter, bis die Vorschau endet (end-preview). Ein Streifen durch einen Knoten
  Einmal (slot) hat kein eigenes Tempo; er wird beim Sprung auf seine Zeit gesetzt."
  (each [_ binding (ipairs inst.bindings)]
    (when (and (= binding.kind :strips) binding.strip binding.entity
               (not (. binding.track.strips binding.strip :slot)) (engine.alive? binding.entity))
      (engine.set-animation-speed binding.entity 0))))

(fn play-strips [inst]
  "Gibt den Streifen der Vorschau beim Abspielen ihr Tempo zurück (hold-strips hatte es auf 0 gesetzt)."
  (each [_ binding (ipairs inst.bindings)]
    (let [strip (and binding.strip (. binding.track.strips binding.strip))]
      (when (and strip binding.entity (not strip.slot) (engine.alive? binding.entity))
        (engine.set-animation-speed binding.entity strip.speed)))))

(fn advance [inst dt]
  "Ein Schritt einer Zeitleiste: Zeit vorrücken (Schleife, Ende), Marken melden, Werte setzen."
  (when (not inst.bound) (bind inst))
  (if inst.halting
      (do (set inst.halting false) (halt-bodies inst))
      inst.playing
      (let [span inst.model.length
            from inst.time
            delta (* dt inst.speed)
            raw (+ from delta)
            first (not inst.started)]
        (set inst.started true)
        (if (and (>= raw span) (> span 0) inst.loop)
            (let [wrapped (loop-time from delta span raw)]
              (markers-between inst from span first)
              (markers-between inst 0 wrapped true)
              (set inst.time wrapped)
              (when (not inst.removed)
              ;; Über den Anfang wie ein Sprung: Körper werden versetzt (sonst führe ein Aufzug in einem Schritt mit
              ;; hoher Geschwindigkeit zurück), Streifen beginnen neu.
              (apply-all inst wrapped dt true)))
            (>= raw span)
            (do
              (markers-between inst from span first)
              (set inst.time span)
              (when (not inst.removed) (apply-all inst span dt false))
              (set inst.playing false)
              (set inst.finished true)
              (set inst.halting true)
              ;; In der Vorschau bleibt die Pose der letzten Marke stehen, bis end-preview sie freigibt.
              (if inst.preview (hold-strips inst) (release-all inst)))
            (do
              (markers-between inst from raw first)
              (set inst.time raw)
              ;; Ein Haken der Marken kann die Zeitleiste entfernt oder angehalten haben.
              (when (and inst.playing (not inst.removed)) (apply-all inst raw dt false)))))))

(fn forget-dead []
  "Räumt entfernte Zeitleisten und die toter Entities ab; eine, deren Entity starb, gibt vorher Figuren und Körper frei."
  (for [i (length shared.list) 1 -1]
    (let [inst (. shared.list i)]
      (when (or inst.removed (not (engine.alive? inst.entity)))
        (when (and inst.bound (not inst.removed))
          (release-all inst)
          (halt-bodies inst))
        (when (= (. shared.by-entity inst.entity) inst) (tset shared.by-entity inst.entity nil))
        (table.remove shared.list i)))))

(fn step-all [dt]
  (for [i (length shared.markers) 1 -1] (tset shared.markers i nil))
  (forget-dead)
  ;; Zählschleife über die Länge beim Eintritt; ein Haken, der eine Zeitleiste entfernt, markiert sie nur (removed).
  (set shared.stepping true)
  (for [i 1 (length shared.list)]
    (let [inst (. shared.list i)]
      (when (and inst (not inst.removed)) (advance inst dt))))
  (set shared.stepping false))

(fn step-timelines [dt]
  "Ein Schritt aller Zeitleisten (dt: TICK). Ein Spiel, das dies selbst ruft, behält den Takt: Die Engine schreitet
  sie dann nicht von selbst (bis zum nächsten Weltleeren)."
  (entity-scripts.claim :timelines)
  (step-all dt))

;; Selbstlauf: ohne Aufruf im Spielskript schreiten Zeitleisten aus Szenen von selbst, nach den Verhalten des Schritts
;; (eine Kamera der Zeitleiste gilt vor der der Spielfigur); im Editor nicht.
(entity-scripts.self-step :timelines (fn [dt]
                                      (if (> (length shared.list) 0) (step-all dt)
                                          (for [i (length shared.markers) 1 -1] (tset shared.markers i nil)))))

;;; Öffentlich

(fn timeline-of [entity] (. shared.by-entity entity))

(fn remove-timeline [entity]
  "Nimmt die Zeitleiste der Entity ab; ein Graph, den ein Streifen ruhen ließ, übernimmt wieder."
  (let [inst (timeline-of entity)]
    (when inst
      (when inst.bound (release-all inst) (halt-bodies inst))
      (set inst.removed true)
      (tset shared.by-entity entity nil)
      (when (not shared.stepping) (forget-dead)))))

(fn timeline [entity path options]
  "Gibt der Entity die Zeitleiste der Datei path. options: :scene (das Exemplar der Szene, in der die Kennungen der
  Spuren gelten; sonst :resolve, eine Funktion Kennung → Entity), :start (:auto Vorgabe, :script wartet auf
  play-timeline), :loop, :speed (Vorgabe 1), :preview (Vorschau des Editors: keine Kamera setzen, geführte
  Körper setzen, Streifen an der Marke halten, Meldungen sammeln statt drucken; wartet ohne :start :auto auf
  play-timeline). Ersetzt eine frühere der Entity. Liefert den Stand oder nil und Grund."
  (let [(model reason) (load-timeline path)]
    (if (not model) (values nil reason)
        (let [o (or options {})
              preview (= o.preview true)
              start (tostring (or o.start (if preview :script :auto)))
              inst {: entity : path : model :scene o.scene :resolve o.resolve :time 0
                    :preview preview :told (when preview {})
                    :messages (when preview [])
                    :playing (not= start "script") :loop (= o.loop true)
                    :speed (speed-or (math.max 0 (or (tonumber o.speed) 1)) 1)
                    :bound false :started false :finished false}]
          ;; Der stille Weg (define-timeline mit quiet) merkt sich die Meldungen; die Vorschau zeigt sie gesammelt.
          (when preview
            (let [entry (. shared.files path)]
              (when (and entry entry.silent)
                (each [_ item (ipairs (or entry.issues []))]
                  (table.insert inst.messages (.. "Zeitleiste " item.text))))))
          (remove-timeline entity)
          (tset shared.by-entity entity inst)
          (table.insert shared.list inst)
          inst))))

(fn play-timeline [entity]
  "Spielt ab der jetzigen Zeit; am Ende angekommen von vorn. In der Vorschau bekommen die Streifen ihr Tempo wieder."
  (let [inst (timeline-of entity)]
    (when inst
      (when inst.finished
        (set inst.finished false)
        (set inst.time 0)
        (set inst.started false))
      (set inst.halting false)
      (set inst.playing true)
      (when (and inst.preview inst.bound) (play-strips inst))
      true)))

(fn stop-timeline [entity]
  "Hält an der jetzigen Zeit an (Werte bleiben, geführte Körper stehen, Figuren übernehmen ihren Graphen wieder).
  In der Vorschau bleiben die Streifen in ihrer Pose stehen (hold-strips), bis end-preview sie freigibt."
  (let [inst (timeline-of entity)]
    (when inst
      (let [was inst.playing]
        (set inst.playing false)
        ;; Auch im Halt: Ein Sprung kann Streifen begonnen haben, die Figuren gehen an ihren Graphen zurück.
        (when inst.bound
          (if inst.preview (hold-strips inst) (release-all inst))
          (halt-bodies inst))
        was))))

(fn seek-timeline [entity seconds]
  "Springt auf die Zeit seconds (begrenzt auf 0 bis Länge) und setzt die Werte sofort: versetzt statt führt, Streifen
  beginnen mitten darin, Marken melden nichts. In der Vorschau halten die Streifen ihre Pose an der Marke, bis
  end-preview sie freigibt."
  (let [inst (timeline-of entity)]
    (when inst
      (when (not inst.bound) (bind inst))
      (set inst.time (math.max 0 (math.min inst.model.length (or (tonumber seconds) 0))))
      (set inst.started true)
      (set inst.finished false)
      (apply-all inst inst.time nil true)
      ;; Angehalten übernehmen Streifen die Figur nicht (sonst gäbe sie nichts frei bis zum nächsten Abspielen).
      ;; In der Vorschau steht die Pose der Marke still, statt die Figur an ihren Graphen zu geben.
      (if inst.preview
          (when (not inst.playing) (hold-strips inst))
          (when (not inst.playing) (release-all inst)))
      true)))

(fn end-preview [entity]
  "Beendet die Vorschau der Zeitleiste: Streifen geben ihre Figuren wieder frei, geführte Körper stehen, und
  eine Spur model.morph gibt die Verformung zurück (der Ablauf oder die Ruhewerte der Datei gelten wieder). Danach
  verhält sich die Zeitleiste wie jede andere."
  (let [inst (timeline-of entity)]
    (when (and inst inst.preview)
      (when inst.bound
        ;; Erst das Tempo zurück (die Pose war gehalten), dann die Figur freigeben.
        (play-strips inst)
        (release-all inst)
        (halt-bodies inst)
        (each [_ binding (ipairs inst.bindings)]
          (when (and binding.track.entry.morph binding.entity (engine.alive? binding.entity))
            (engine.set-morph binding.entity binding.track.entry.morph nil))))
      (set inst.preview false)
      (set inst.camera-read nil)
      true)))

(fn timeline-camera [entity]
  "Der Leseweg der Kamera zur jetzigen Zeit einer Vorschau-Zeitleiste: {:eye [x y z] :target [x y z] :fov n
  :holder o :entity e}, dieselben Werte, die sonst an set-camera gehen; nil ohne Vorschau oder Kameraspur."
  (let [inst (timeline-of entity)]
    (when (and inst inst.preview) inst.camera-read)))

(fn timeline-messages [entity]
  "Die stillen Meldungen der Vorschau (fehlende Kennungen, Spuren ohne Ablauf …) als Zeilen; sie werden dabei geleert.
  In der Vorschau druckt die Zeitleiste nichts ins Terminal."
  (let [inst (timeline-of entity)]
    (when (and inst inst.preview)
      (let [lines inst.messages]
        (set inst.messages [])
        lines))))

(fn set-timeline-speed [entity speed]
  (let [inst (timeline-of entity)]
    (when (and inst (finite? speed) (>= speed 0)) (set inst.speed speed))))

(fn set-timeline-loop [entity loop]
  (let [inst (timeline-of entity)]
    (when inst (set inst.loop (= loop true)))))

(fn timeline-time [entity] (let [inst (timeline-of entity)] (when inst inst.time)))
(fn timeline-length [entity] (let [inst (timeline-of entity)] (when inst inst.model.length)))
(fn timeline-playing? [entity] (let [inst (timeline-of entity)] (= true (and inst inst.playing))))

(fn holds-camera? []
  "Ob eine laufende Zeitleiste die Kamera führt (Kameraspur oder Schnitt); eine Steuerung mit eigener Kamera lässt sie
  dann ruhen. Zweiter Wert: die Entity der Kamera. Eine Vorschau-Zeitleiste führt sie nie (sie setzt die Kamera nicht)."
  (var found nil)
  (each [_ inst (ipairs shared.list) &until found]
    (when (and inst.playing inst.model.camera (not inst.removed) (not inst.preview)) (set found inst)))
  (if found (values true found.camera-entity) false))

(fn each-timeline-marker [callback]
  "Ruft callback mit der Entity der Zeitleiste und dem Namen jeder Marke, die der letzte Schritt überschritten hat (in
  Zeitfolge). Dieselben Marken bekommen Verhalten an der Entity der Zeitleiste über den Haken timeline-marker."
  (each [_ [entity name] (ipairs shared.markers)]
    (callback entity name)))

;;; Spielstand

(fn capture-timeline [entity]
  "Der Stand der Zeitleiste als schlichte Tabelle (Zeit, Lauf, Tempo, Schleife, geltende Streifen) oder nil."
  (let [inst (timeline-of entity)]
    (when inst
      {:path inst.path :time inst.time :playing inst.playing :finished inst.finished :started inst.started
       :halting inst.halting :speed inst.speed :loop inst.loop
       :strips (when inst.bound
                 (collect [index binding (ipairs inst.bindings)]
                   (when (and (= binding.kind :strips) binding.strip)
                     (values (tostring index) {:strip binding.strip :holds binding.holds}))))})))

(fn restore-timeline [entity saved]
  "Legt einen Stand aus capture-timeline über die Zeitleiste der Entity (nach dem Abzug der Entities: Orte, Abläufe
  und Graphen stehen schon). Wahr, wenn es sie gibt."
  (let [inst (timeline-of entity)]
    (when (and inst (= (type saved) :table))
      (when (not inst.bound) (bind inst))
      (let [time (tonumber saved.time)]
        (set inst.time (if (finite? time) (math.max 0 (math.min inst.model.length time)) 0)))
      (set inst.playing (= saved.playing true))
      (set inst.finished (= saved.finished true))
      (set inst.started (= saved.started true))
      (set inst.halting (= saved.halting true))
      (set inst.speed (speed-or saved.speed (speed-or inst.speed 1)))
      (set inst.loop (= saved.loop true))
      (each [index binding (ipairs inst.bindings)]
        (when (= binding.kind :strips)
          (let [s (and saved.strips (. saved.strips (tostring index)))]
            (set binding.strip (and s (tonumber s.strip)))
            (set binding.holds (and s (= s.holds true))))))
      ;; Kamera und Lichter des Stands gleich setzen (Werte ohne Spielstand der Engine).
      (each [_ binding (ipairs inst.bindings)]
        (when (or binding.camera binding.state)
          (apply-binding inst binding inst.time nil true)))
      (flush-lights inst)
      (when inst.playing (apply-camera inst inst.time))
      true)))

{: timeline : remove-timeline : timeline-of : play-timeline : stop-timeline : seek-timeline : set-timeline-speed
 : set-timeline-loop : timeline-time : timeline-length : timeline-playing? : holds-camera? : step-timelines
 : each-timeline-marker : capture-timeline : restore-timeline : load-timeline : define-timeline : define-model
 : forget-timeline-files : end-preview : timeline-camera : timeline-messages}
