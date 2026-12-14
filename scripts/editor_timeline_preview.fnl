;; Die Vorschau des Zeitleistenreiters (editor_timeline_view.fnl) in der Szene. Die Laufzeit ist die echte
;; (scripts/timelines.fnl): Der Reiter gibt ihr die Zeitleiste aus dem **offenen Dokument** — das geprüfte Modell
;; des Dokuments (timelines.define-model; sonst still der Text, `timelines.define-timeline … true`) —, legt sie je
;; Dokumentschritt neu an, bindet sie an das Exemplar der Szene und setzt die Marke (`seek-timeline`). Während ein Zug
;; läuft (Inspektorfeld, Griff, Widget), wartet der Neuaufbau bis zum Loslassen (dragging?, p.deferred): Ein Ziehen
;; schreibt je Bild einen Dokumentschritt, und der Neuaufbau ist bei 500 Spuren teuer.
;; Damit gibt es genau eine Uhr: Beim Abspielen ruft der Reiter je Bild
;; `step-timelines dt` mit der Zeit des Bildes und setzt die Marke des Widgets aus `timeline-time`; die Transportleiste
;; des Widgets meldet nur ihre Befehle (`:clock :caller`, ui_widgets_timeline_transport.fnl).
;;
;; Eine Regel: Vorschau an ⇒ die Szene zeigt immer den Stand der Marke; Stopp ist nur „Marke auf
;; Anfang“. Hergestellt wird beim Ausschalten, Schließen, Szenenwechsel, Spielen, Export und Backen: gezielt über die
;; gebundenen Kennungen (`scenes.reapply-ids`), ganzer Neuaufbau nur als Rückfall (`:whole`), die Kamera vorher
;; gesichert (`scene_edit.save-state`). Der Zustand liegt im Bestand des Reiters (engine.state, F5-fest); nach F5 hält
;; die Wiedergabe an (after-reload).
;;
;; Träger: Die Laufzeit braucht eine Entity. Gibt es eine Entity der Szene, deren Komponente timeline diese Datei nennt,
;; hängt die Vorschau an ihr; ist sie modellos und im Editor ohne Träger, entsteht ein unsichtbarer Träger (wie
;; scenes.script-holder, aber nur für die Vorschau und beim Ausschalten abgeräumt). Nennt keine Entity die Datei, sagt
;; die Leiste es und es gibt keine Vorschau (wie Godot ohne AnimationPlayer und Unity ohne Playable Director).

(local engine (require :engine))
(local t (. (require :lang) :t))
(local timelines (require :timelines))
(local scenes (require :scenes))
(local scene-edit (require :scene_edit))
(local gizmo (require :gizmo))
(local session-lib (require :editor_session))
(local documents (require :documents))
(local check (require :timeline_check))
(local widget (require :ui_widgets_timeline))
(local {:callbacks callbacks} (require :editor_app_state))

;; Die Uhr der Vorschau ist die der Spiellogik: feste Schritte von 1/60 s (CLAUDE.md). Ein Bild ohne dt (erster
;; Schritt) rechnet damit weiter.
(local TICK (/ 1 60))
;; Höchstens so viele gesammelte Meldungen nennt die Leiste (eine Zeile).
(local NOTICE-LIMIT 3)

(fn store []
  "Zustand der Vorschau im Bestand des Reiters (engine.state, F5-fest); Aufrufer lesen und setzen darin."
  (or (. engine.state :editor-timeline-preview)
      (let [fresh {:on false :playing false :follow false :saved-camera nil
                   :scene-path nil :instance nil :holder nil :spawned false :self-key nil
                   :key nil :ids [] :notices [] :status nil :path nil :loop nil :shown-time nil
                   :builds 0 :deferred false}]
        (tset engine.state :editor-timeline-preview fresh)
        fresh)))

(fn message [f key args]
  "Meldung über den Weg der Anwendung (Konsole und Statuszeile)."
  (let [callback (. callbacks "document-message")]
    (when callback (callback (t key args)))))

(fn alive? [entity]
  (and (= (type entity) :number) (engine.alive? entity)))

(fn list-contains? [list text]
  (accumulate [found false _ item (ipairs list) &until found]
    (= (tostring item) (tostring text))))

;;; Meldungen der Leiste

(fn notice-text [p]
  "Die gesammelten Meldungen als eine Zeile (höchstens NOTICE-LIMIT, dann die Zahl der übrigen)."
  (let [list p.notices
        n (length list)]
    (if (= n 0) nil
        (let [parts []]
          (for [i 1 (math.min n NOTICE-LIMIT)] (table.insert parts (. list i)))
          (.. (table.concat parts " · ")
              (if (> n NOTICE-LIMIT) (.. " (+" (- n NOTICE-LIMIT) ")") ""))))))

(fn add-notice [p text]
  "Eine Meldung der Leiste, jede nur einmal (der Neuaufbau je Schritt wiederholt sie sonst)."
  (when (and (= (type text) :string) (not= text "") (not (list-contains? p.notices text)))
    (table.insert p.notices text)))

(fn collect-messages [p]
  "Die stillen Meldungen der Laufzeit (fehlende Kennungen, Spuren ohne Ablauf …) in die Leiste."
  (when (and p.holder (alive? p.holder))
    (each [_ line (ipairs (or (timelines.timeline-messages p.holder) []))]
      (add-notice p line))))

;;; Träger

(fn holder-nodes [instance path]
  "Die Knoten der Szene, deren Komponente timeline diese Datei nennt, in Dateifolge."
  (if (not (and instance instance.nodes))
      []
      (icollect [_ node (ipairs instance.nodes)]
        (when (and node.properties node.key
                   (= (tostring (or node.properties.timeline "")) (tostring path)))
          node))))

(fn holder-key [instance path]
  (let [node (. (holder-nodes instance path) 1)]
    (and node node.key)))

(fn entity-of-node [node]
  (let [entity (and node node.entity)]
    (when (alive? entity) entity)))

(fn spawn-holder []
  "Unsichtbarer Träger für eine modellose Entity der Szene (wie scenes.script-holder), nur für die Vorschau."
  (let [entity (engine.spawn "assets/models/script_holder.obj")]
    (when entity
      (engine.set-visible entity false)
      (engine.set-shadow-cast entity false))
    entity))

(fn drop-holder [p]
  "Räumt die Vorschau-Zeitleiste und einen selbst angelegten Träger ab (Figuren gibt end-preview frei)."
  (when (alive? p.holder)
    (timelines.end-preview p.holder)
    (timelines.remove-timeline p.holder)
    (when p.spawned (engine.despawn p.holder)))
  (set p.holder nil)
  (set p.spawned false)
  (set p.instance nil)
  (set p.self-key nil)
  (set p.bound-model nil)
  (set p.bound-doc nil)
  (set p.key nil)
  (set p.playing false))

(fn binding-ids [model record self-key]
  "Die Kennungen, deren Stand das Herstellen aus dem Dokument braucht: die Spuren der Datei, soweit die Szene sie
  kennt, und die Entity hinter `self` (die Komponente timeline). Eine Kamera ohne Transform-Spur bleibt draußen: Die
  Vorschau ändert sie nicht, und `reapply-ids` übertrüge sie nur mit der ganzen Szene (`:whole`)."
  (let [nodes {}
        _ (each [_ node (ipairs (or record.instance.nodes []))] (when node.key (tset nodes node.key node)))
        ids []
        seen {}]
    (each [_ track (ipairs (or (and model model.tracks) []))]
      (let [id (tostring track.id)
            node (. nodes id)
            light? (and node node.light-id (= (track.target:sub 1 6) "light."))
            transform? (not= nil (string.find (tostring track.target) "^transform%."))]
        (when (and node (not= id "self") (not (. seen id))
                   (or (entity-of-node node) light?) (or (not= node.kind :camera) transform?))
          (tset seen id true)
          (table.insert ids id))))
    (let [node (and self-key (. nodes self-key))]
      (when (and node (entity-of-node node) (not= node.kind :camera)
                 (not (. seen self-key)))
        (table.insert ids self-key)))
    ids))

(fn missing-ids [model record]
  "Spuren, deren Kennung die Szene nicht kennt (die Laufzeit meldet sie; die Leiste nennt sie einmal)."
  (let [names []]
    (each [_ track (ipairs (or (and model model.tracks) []))]
      (let [id (tostring track.id)]
        (when (and (not= id "self") (not (. record.instance.by-id id)) (not (list-contains? names id)))
          (table.insert names id))))
    names))

(fn game-tracks? [model]
  "Ob die Datei Spuren auf Feldern von Spielkomponenten führt: sichtbar und bearbeitbar, in der Vorschau ohne Wirkung."
  (var found false)
  (each [_ track (ipairs (or (and model model.tracks) [])) &until found]
    (let [target (check.target-of (tostring track.target))]
      (when (and target (= target.kind :game)) (set found true))))
  found)

;;; Kamera

(fn camera-copy [camera]
  {:eye [(. camera.eye 1) (. camera.eye 2) (. camera.eye 3)]
   :target [(. camera.target 1) (. camera.target 2) (. camera.target 3)]
   :fov (or camera.fov 55) :near (or camera.near 0.1) :far (or camera.far 1000)})

(fn apply-camera [p]
  "Kamera folgen (Umschalter, aus in der Vorgabe): Auge, Ziel und Öffnung der Zeitleiste an den Perspektiv-Platz. Im
  Isoliermodus gesperrt (die Kamera steht dort im Raum der Wurzel)."
  (when (and p.follow p.holder p.on (alive? p.holder))
    (let [record (scene-edit.current)
          camera (timelines.timeline-camera p.holder)]
      (when (and camera record (= record.path p.scene-path) (not (scene-edit.isolated? record)))
        (scene-edit.set-view-camera record camera)))))

(fn follow-off [p record]
  "Kamera folgen aus: zurück an den gemerkten Stand (nicht an den zuletzt gesicherten)."
  (when (and p.saved-camera record (= record.path p.scene-path))
    (scene-edit.set-view-camera record p.saved-camera))
  (set p.saved-camera nil)
  (set p.follow false))

(fn set-follow [f on]
  (let [p (store)
        record (scene-edit.current)]
    (if (not on)
        (do (follow-off p record)
            (message f :app.timeline.follow_off))
        (if (not (and p.on p.holder))
            (message f :app.timeline.follow_needs_preview)
            (if (not (and record (= record.path p.scene-path)))
                (message f :app.timeline.follow_no_scene)
                (if (scene-edit.isolated? record)
                    (message f :app.timeline.follow_isolated)
                    (do (set p.follow true)
                        (set p.saved-camera (camera-copy (scene-edit.camera record)))
                        (apply-camera p)
                        (message f :app.timeline.follow_on))))))
    p.follow))

;;; Neu anlegen und Herstellen

(fn seek [f s time]
  "Die Marke der Vorschau: `seek-timeline` setzt die Werte sofort (im Halt hält die Laufzeit Streifenposen). Liefert die
  **wirksame** Zeit: Die Laufzeit begrenzt auf 0 bis Länge, und die Marke beider Ansichten soll zeigen, was die Szene
  zeigt."
  (let [p (store)]
    (set s.time (or time 0))
    (when (and p.on p.holder (alive? p.holder))
      (timelines.seek-timeline p.holder s.time)
      (let [effective (timelines.timeline-time p.holder)]
        (when (= (type effective) :number) (set s.time effective)))
      (collect-messages p)
      (apply-camera p))
    s.time))

(fn attempt-key [entry record]
  "Woran ein Neuaufbau hängt: Dokumentschritt, Exemplar und Nachführen. Dieselbe Lage versucht er nicht erneut
  (fehlende Kennung, kein Träger), sonst liefe das Lesen der Datei jeden Schritt."
  (table.concat [(tostring entry.path) (tostring entry.doc) (tostring entry.doc.revision)
                 (tostring record.instance) (tostring (scene-edit.structure-version record))
                 (tostring record.doc.revision) (tostring (or record.follow-total 0))] "\0"))

(fn bind-new [f s entry record p]
  "Zeitleiste aus dem Dokument neu anlegen (stiller Weg), an die Szene binden und auf die Marke setzen."
  (set p.key (attempt-key entry record))
  (let [path s.path
        data entry.doc.data
        ;; Der Reiter prüft das Dokument je Schritt ohnehin (timeline_check); dasselbe Modell gilt auch der Vorschau,
        ;; statt den Text ein zweites Mal zu lesen und zu prüfen. Nur ein Modell zu einer
        ;; anderen Revision fällt auf den stillen Textweg zurück.
        (model why) (if (and data data.model (= data.model-revision entry.doc.revision))
                        (values (timelines.define-model path data.model (or data.issues [])) nil)
                        (timelines.define-timeline path (or (documents.text entry.doc) "") true))]
    (if (not model)
        (do (set p.status (t :app.timeline.preview_unreadable {:reason (tostring (or why "unbekannt"))}))
            (set p.notices [])
            nil)
        (let [nodes (holder-nodes record.instance path)
              node (. nodes 1)]
          (if (not node)
              (do (set p.status (t :app.timeline.preview_no_entity))
                  (set p.notices [])
                  nil)
              (let [entity (or (entity-of-node node)
                               (let [spawned (spawn-holder)]
                                 (when spawned (set p.spawned true))
                                 spawned))]
                (if (not entity)
                    (do (set p.status (t :app.timeline.preview_no_holder))
                        (set p.notices [])
                        nil)
                    (let [speed (or (tonumber node.properties.timeline-speed) 1)
                          loop? (if (not= nil p.loop-override) p.loop-override
                                    (let [value node.properties.timeline-loop]
                                      (or (= value true) (= value "true") (= (tonumber value) 1))))
                          (inst cause) (timelines.timeline entity path
                                                           {:scene record.instance :preview true
                                                            :start :script
                                                            :speed speed
                                                            :loop loop?})]
                      (if (not inst)
                          (do (when (and p.spawned (alive? entity)) (engine.despawn entity))
                              (set p.spawned false)
                              (set p.status (t :app.timeline.preview_unreadable {:reason (tostring cause)}))
                              (set p.notices [])
                              nil)
                          (do
                            (set p.holder entity)
                            (set p.instance record.instance)
                            (set p.self-key node.key)
                            (set p.bound-model model)
                            (set p.bound-path path)
                            (set p.bound-doc record.doc)
                            (set p.bound-revision record.doc.revision)
                            (set p.bound-structure (scene-edit.structure-version record))
                            (set p.bound-follow record.follow-total)
                            (set p.ids (binding-ids model record node.key))
                            (set p.key (attempt-key entry record))
                            (set p.status nil)
                            (set p.notices [])
                            (each [_ id (ipairs (missing-ids model record))]
                              (add-notice p (t :app.timeline.preview_missing {:id id})))
                            (when (game-tracks? model)
                              (add-notice p (t :app.timeline.preview_game_tracks)))
                            (set p.loop loop?)
                            (when p.spawned
                              (add-notice p (t :app.timeline.preview_self_holder)))
                            (when (> (length nodes) 1)
                              (add-notice p (t :app.timeline.preview_many {:id (tostring node.key)})))
                            (when (not= (type s.time) :number) (set s.time 0))
                            (timelines.seek-timeline entity s.time)
                            (collect-messages p)
                            (apply-camera p)
                            inst))))))))))

(fn rebuilder [f p record]
  "Der ganze Neuaufbau als Rückfall (Kamera und Auswahl vorher gesichert)."
  (scene-edit.save-state record)
  (let [(ok cause) (scene-edit.activate p.scene-path record.doc)]
    (when (not ok) (message f :app.timeline.preview_rebuild_failed {:reason (tostring cause)}))
    ok))

(fn restore-targets [f p record announce]
  (let [(count kind missing) (scenes.reapply-ids record.instance p.ids)]
    (each [_ id (ipairs (or missing []))]
      (message f :app.timeline.preview_missing {:id id}))
    (if (or (not count) (= kind :whole))
        (when (rebuilder f p record)
          (when announce (message f :app.timeline.preview_restored_whole))
          (scene-edit.current))
        (do (when announce (message f :app.timeline.preview_restored))
            record))))

(fn overwrites-transforms? [p s entry record]
  "Nur in derselben Szene ersetzen gleich gebundene Transformspuren mit Schlüsseln sämtliche Vorschauwerte.
  Bei anderen Spuren, einem entfallenen Schlüsselbestand oder nach Szenenänderungen muss zuerst hergestellt werden."
  (let [data entry.doc.data
        old (and p.bound-model p.bound-model.tracks)
        new (and data data.model (= data.model-revision entry.doc.revision) data.model.tracks)]
    (and (alive? p.holder) (= p.bound-path s.path) (= p.bound-doc record.doc)
         (= p.bound-revision record.doc.revision) (= p.bound-follow record.follow-total)
         (= p.bound-structure (scene-edit.structure-version record))
         old new (= (length old) (length new))
         (accumulate [same true index track (ipairs new) &until (not same)]
           (let [previous (. old index)
                 target track.target]
             (and (= track.id previous.id) (= target previous.target)
                  (or (= target "transform.position") (= target "transform.rotation") (= target "transform.scale"))
                  (> track.curve.count 0)))))))

(fn build [f s entry record p]
  (let [previous p.instance
        same-scene (= previous record.instance)
        overwrite (and same-scene (overwrites-transforms? p s entry record))]
    (set p.builds (+ (or p.builds 0) 1))
    (set p.deferred false)
    (drop-holder p)
    (if overwrite
        (let [bound (bind-new f s entry record p)]
          (when (and (not bound) (not (restore-targets f p record false)))
            (set p.instance previous))
          bound)
        (let [ready (if same-scene (restore-targets f p record false) record)]
          (if ready
              (bind-new f s entry ready p)
              (do (set p.instance previous)
                  (set p.key (attempt-key entry record))
                  nil))))))

(fn restore [f s]
  "Vorschau aus: Zeitleiste abräumen und die Szene herstellen (gezielt über die gebundenen Kennungen, ganzer
  Neuaufbau nur als Rückfall). Liefert true bei Erfolg oder wenn keine Vorschau läuft."
  (let [p (store)
        record (scene-edit.current)
        same (and record p.instance (= record.path p.scene-path) (= record.instance p.instance))]
    (if (not p.on) true
        (do
          (when (and p.follow record) (follow-off p record))
          (drop-holder p)
          (when same
            (set p.instance record.instance)
            (scene-edit.save-state record))
          (if (and same (not (restore-targets f p record true))) false
              (do (set p.instance nil)
                  (set p.on false)
                  (set p.status nil)
                  (set p.notices [])
                  (when (and s s.view) (widget.set-clock s.view :widget))
                  (timelines.forget-timeline-files)
                  true))))))

(fn restore-now [f]
  "Für Spielen, Export und Backen: eine laufende Vorschau vorher herstellen (Aufruf aus anderen Teilen)."
  (let [p (store)
        s (. engine.state :editor-timeline)]
    (if (not (and p.on s s.path)) true
        (let [(ok result) (pcall (fn []
                                  ((. (require :editor_timeline_record) :stop) f)
                                  (restore f s)))]
          (when (not ok) (message f :app.timeline.preview_restore_failed {:reason (tostring result)}))
          (and ok (= result true))))))

(fn before-scene-change [f]
  (let [p (store)
        record (scene-edit.current)]
    (when (and p.on record (= record.path p.scene-path))
      ((. (require :editor_timeline_record) :stop) f)
      (when p.follow (follow-off p record)))))

;;; Ein- und Ausschalten

(fn set-on [f on]
  (let [p (store)
        s (. engine.state :editor-timeline)]
    (if (not s)
        p.on
        (do
          (if (= on true)
              (do (set p.on true)
                  (message f :app.timeline.preview_on))
              (when (restore f s)
                  (message f :app.timeline.preview_off)))
          (when s.view (widget.set-clock s.view (if p.on :caller :widget)))
          p.on))))

(fn after-reload [f]
  "F5: Der Bestand bleibt, die Laufzeit auch; die Wiedergabe hält an, die Streifen bleiben in ihrer Pose. Der nächste
  Schritt legt die Vorschau bei Bedarf neu an."
  (let [p (store)]
    (set p.playing false)
    (when (and p.on p.holder (alive? p.holder))
      (timelines.stop-timeline p.holder))
    (let [s (. engine.state :editor-timeline)]
      (when (and s s.view) (widget.set-playing s.view false)))))

;;; Schritt

(fn raw-dragging? [f s]
  "Ob im Editor gerade ein Zug läuft, gleich ob aufgenommen wird: ein Feld des Inspektors (Zahlenfeld, Zahlenfeld des
  Farbwählers, Vektorkennbuchstabe), ein Griff der Szene oder das Widget der Zeitleiste (Marke, Bereich, Schlüssel)."
  (let [inspector (and f.scene f.scene.ui f.scene.ui.inspector)]
    (or (and s.view (widget.dragging? s.view))
        (gizmo.dragging?)
        (and inspector (not= nil inspector.drag-row) true))))

(fn dragging? [f s]
  "Ob die Vorschau den Neuaufbau bis zum Loslassen aufschiebt: Während eines Zugs legt der Reiter die Vorschau **nicht**
  je Schritt neu an (bei 500 Spuren rund 27 ms vor der Übergabe des Modells). Ausnahme: Bei **Aufnahme** schiebt sie
  nicht auf — der neue Schlüssel soll im Bild mitlaufen, und der Zug schreibt ihn ohnehin an der Marke (ein Neuaufbau
  kostet dann je Schritt unter 1 ms)."
  (let [recording (. engine.state :editor-timeline-record)]
    (and (not (and recording recording.on)) (raw-dragging? f s))))

(fn scene-record [f p]
  "Der Datensatz der Vorschau, solange die Szene der Zeitleiste vorn ist; sonst nil."
  (let [record (scene-edit.current)
        active (and f.session (session-lib.path (session-lib.active f.session)))]
    (when (and record (= record.path p.scene-path) (= active p.scene-path)) record)))

(fn step [f s entry dt]
  (let [p (store)]
    (if (not (and p.on s.path))
        (set p.status nil)
        (let [record (scene-record f p)]
          (if (not record)
              (do
                ;; Szene nicht vorn: Laufzeit abräumen (die Entities gehören einem Exemplar, das der Editor schon
                ;; abgeräumt haben kann); beim Zurückkommen wird neu angelegt.
                (when p.holder (drop-holder p))
                (set p.status (t :app.timeline.preview_scene_inactive)))
              (let [stale (or p.deferred (not= p.key (attempt-key entry record))
                              (and p.holder (not (alive? p.holder))))]
                (when stale
                  ;; Aufschub bis zum Loslassen: Ein laufender Zug schreibt je Bild einen Dokumentschritt; erst
                  ;; nach dem Loslassen wird einmal neu aufgebaut.
                  (if (dragging? f s)
                      (set p.deferred true)
                      (build f s entry record p)))
                (when (and p.holder (alive? p.holder))
                  (if p.playing
                      (do (timelines.step-timelines (if (and (= (type dt) :number) (> dt 0)) dt TICK))
                          (set s.time (or (timelines.timeline-time p.holder) s.time))
                          (collect-messages p)
                          (apply-camera p)
                          (when (not (timelines.timeline-playing? p.holder))
                            (set p.playing false)))
                      ;; Nach einem Nachführen zeigt die Szene wieder den Stand der Marke. Während eines Zugs
                      ;; nicht: Der Zug gilt, bis er loslässt.
                      (when (and stale (not p.deferred)) (timelines.seek-timeline p.holder s.time)))
                  (when s.view
                    ;; Die Schleife der Leiste folgt der Vorgabe der Komponente, sobald sie bekannt ist.
                    (when (not= nil p.loop) (widget.set-loop s.view p.loop {}))
                    (when (and (= (type s.time) :number) (not= p.shown-time s.time))
                      (set p.shown-time s.time)
                      (widget.set-playhead s.view s.time))
                    (widget.set-playing s.view p.playing)
                    (widget.set-clock s.view :caller)))))))
    (notice-text p)))

;;; Befehle der Transportleiste

(fn play [f]
  (let [p (store)]
    (if (and p.on p.holder (alive? p.holder))
        (do (timelines.play-timeline p.holder)
            (set p.playing true)
            (apply-camera p)
            true)
        (do (message f :app.timeline.preview_needs_scene) false))))

(fn pause [f]
  (let [p (store)]
    (when (and p.holder (alive? p.holder)) (timelines.stop-timeline p.holder))
    (set p.playing false)
    p.on))

(fn stop [f]
  (let [p (store)
        s (. engine.state :editor-timeline)]
    (pause f)
    (when (and p.on p.holder (alive? p.holder))
      (timelines.seek-timeline p.holder 0)
      (when s (set s.time 0)))))

(fn set-loop [on]
  (let [p (store)]
    (when p.on
      (set p.loop (= on true))
      (set p.loop-override p.loop)
      (when (and p.holder (alive? p.holder)) (timelines.set-timeline-loop p.holder on)))
    on))

;; F5: Das Skript wird neu geladen, ohne init des Editors (run_init false): Der Bestand und die Laufzeit bleiben, die
;; Wiedergabe hält an. Der nächste Schritt legt die Vorschau bei Bedarf neu an.
(when (. engine.state :editor-timeline-preview)
  (after-reload nil))

{:store store :step step :seek seek :play play :pause pause :stop stop :set-loop set-loop
 :set-on set-on :set-follow set-follow :restore restore :restore-now restore-now :build build
 :after-reload after-reload :notice-text notice-text :apply-camera apply-camera :dragging? dragging?
 :raw-dragging? raw-dragging? :holder-key holder-key :before-scene-change before-scene-change}

