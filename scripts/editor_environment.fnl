;; Die Umgebung (`.environment`) als eigenes Dokument im Editor, wie die
;; Environment-Ressource in Godot, das Volume Profile in Unity und Sky Atmosphere/Post Process in Unreal. Die Mitte zeigt
;; eine Vorschau (eigene Bühne: Boden, Kugel, Würfel unter dem Himmel der Umgebung, wahlweise die zuletzt offene Szene)
;; mit einem Griff für die Sonnenrichtung; rechts steht der Inspektor mit allen Feldern des Schemas, nach den Gruppen
;; des Schemas geordnet und gefiltert; „Quelltext“ zeigt die Datei darunter im Skripteditor, beide synchron.
;;
;;   (local env-ui (require :editor_environment))
;;   (env-ui.install-callbacks callbacks frame-state)   ; beim Laden (F5), meldet auch die Dokumentart .environment an
;;   (env-ui.leave f) (env-ui.sync f) (env-ui.step f) (env-ui.place f)
;;
;; Text bleibt die Quelle: Jede Änderung ist ein Befehl auf der Zeile ihres Eintrags (environment_document.fnl);
;; Vorschau und Szene folgen der Revision.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local window-bar (require :ui_widgets_window_bar))
(local window (require :ui_widgets_window))
(local editor-widgets (require :ui_widgets_editor))
(local code (require :ui_widgets_code))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local model (require :ui_widgets_editor_model))
(local env-text (require :environment_text))
(local env-doc (require :environment_document))
(local commands (require :editor_commands))
(local scene-edit (require :scene_edit))
(local scenes (require :scenes))
(local environments (require :environments))
(local frame-lib (require :editor_frame))
(local scene-ui (require :editor_scene))
(local {: t :has? lang-has?} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))

;; F5: Die Oberfläche hält Rückrufe des alten Skripts; eine neue Fassung dieses Moduls baut sie einmal neu.
(local code-version {})

;; Die Bühne liegt in der Welt abseits der Szene, nicht weit vom Ursprung (Float32): Die Seite zeigt
;; Atmosphäre, Wolken, Nebel und Nacht, also die Welt selbst, anders als Material- und Modellreiter, die
;; auf eigenen Bühnen der Engine zeigen.
(local STAGE-X -512.0)
(local STAGE-Z -512.0)
(local TARGET-Y 0.5)
;; Boden: der neutrale graue Würfel der Atmosphärenabnahme (Grundfarbe 0,18, ohne UV-Raster), 80 m groß, Oberkante
;; bei y = 0; darauf Kugel und Würfel der Materialvorschau.
(local STAGE-MODELS [{:path "assets/editor/models/atmosphere_ground.obj" :x 0 :y -40 :z 0 :scale 80}
                     {:path "assets/editor/models/preview_sphere.glb" :x -0.8 :y 0.5 :z 0.2 :scale 1}
                     {:path "assets/editor/models/preview_cube.glb" :x 0.8 :y 0.5 :z -0.3 :scale 1}])
(local START-YAW 0.35)
(local START-PITCH 0.28)
(local START-DISTANCE 5)
(local FOV 50)
;; Der Griff der Sonne: Abstand vom Blickziel als Anteil des Kameraabstands, Trefferwinkel in Bogenmaß.
(local HANDLE-SHARE 0.35)
(local HANDLE-ANGLE 0.05)
(local ALL "all")

(var frame-fn nil)
(fn frame [] (frame-fn))

(fn state [f]
  (or f.environment
      (let [fresh {:path nil :doc nil :root nil :view nil :inspector nil :code nil :source false :mode :stage
                   :group ALL :collapsed {} :entities [] :yaw START-YAW :pitch START-PITCH :distance START-DISTANCE :target nil
                   :drag nil :at nil :revision -1 :applied nil :world nil :last-scene nil :scene-instance nil
                   :scene-applied nil :buttons {} :groups {} :message nil :area-in nil :areas-applied {}}]
        (set f.environment fresh)
        fresh)))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

(fn active-entry [f]
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (= entry.doc.format :environment) entry)))

;;; Bereich: Nennt eine offene Szene diese Datei an einer Zone, ist sie dort ein
;;; Bereich, und nur ein Teil der Einträge wirkt darin (environments.area-entry-reach). Der Inspektor kennzeichnet die
;;; übrigen mit „nur Szene“, wie Unity in einem lokalen Volume nicht unterstützte Overrides kennzeichnet.

(fn zone-entity? [entity]
  (accumulate [found false _ component (ipairs entity.components) &until found]
    (or (= component.name "zone")
        (and (= component.name "extras") (not= nil (?. component.values "zone"))))))

(fn area-scene [f path]
  "Der Pfad der ersten offenen Szene, die diese Umgebung an einer Zone nennt (dort ist sie ein Bereich), sonst nil."
  (var found nil)
  (each [_ entry (ipairs (or (and f.session f.session.entries) [])) &until found]
    (let [data (and (= entry.doc.format :scene) entry.doc.data)]
      (each [_ entity (ipairs (or (and data data.entities) [])) &until found]
        (each [_ component (ipairs entity.components) &until found]
          (when (and (= component.name "environment") (= (?. component.values "path") path)
                     (zone-entity? entity))
            (set found entry.path))))))
  found)

(fn entry-reaches? [name]
  "Ob irgendein Feld des Eintrags in einem Bereich wirkt."
  (let [entry (. env-text.by-name name)]
    (accumulate [any false _ field (ipairs entry.fields) &until any]
      (not= nil (environments.area-entry-reach name field.name)))))

(fn scene-only [label] (.. label " · " (t :app.environment.scene_only)))

;;; Namen aus den Sprachdateien (env.<eintrag>, env.<eintrag>.<feld>, env.group.<gruppe>)

(fn entry-label [name] (t (.. "env." name)))
(fn field-label [entry field] (t (.. "env." entry "." field)))
(fn choice-labels [entry field]
  "Wörter einer Auswahl in der Sprache der Oberfläche (`env.<entry>.<feld>.choice.<word>`, wie bei Komponenten),
  oder nil, wenn es keine gibt (dann zeigt die Auswahl die Wörter); die Datei behält die Wörter."
  (let [labels {}]
    (var any false)
    (each [_ word (ipairs field.choices)]
      (let [key (.. "env." entry "." field.name ".choice." word)]
        (when (lang-has? key) (set any true) (tset labels word (t key)))))
    (when any labels)))
(fn group-label [name] (if (= name ALL) (t :app.environment.all) (t (.. "env.group." name))))

;;; Inspektor: Plan aus dem Schema

(fn number-step [field]
  (let [low (or field.min field.above 0)
        span (- (or field.max (+ low 100)) low)]
    (if (<= span 2) 0.01 (<= span 100) 0.1 1)))

(fn plan-fields [entry area]
  "Die Zeilen eines Eintrags; ein Paar (Wind, Drift) steht als zwei Zahlen `feld:1`, `feld:2` (das Dokument liest sie
  als Anteile), weil das Vektorfeld des Inspektors drei Zahlen führt. area: Die Datei ist ein Bereich; in einem
  Eintrag, von dem nur ein Teil darin wirkt (sun), tragen die übrigen Felder „nur Szene“."
  (let [rows []
        partly (and area (entry-reaches? entry.name))]
    (each [_ field (ipairs entry.fields)]
      (let [plain (field-label entry.name field.name)
            label (if (and partly (= nil (environments.area-entry-reach entry.name field.name))) (scene-only plain) plain)
            base {:name field.name :label label :unit (model.unit-text field.unit) :description field.description :default field.default}]
        (case field.kind
          :number (do (set base.type :number) (set base.min (or field.min field.above)) (set base.max field.max)
                      (set base.step (number-step field))
                      (table.insert rows base))
          :color (do (set base.type :color) (table.insert rows base))
          :vector (do (set base.type :vector3) (table.insert rows base))
          :boolean (do (set base.type :boolean) (table.insert rows base))
          :enum (do (set base.type :enum) (set base.choices field.choices)
                    (set base.labels (choice-labels entry.name field)) (table.insert rows base))
          :path (do (set base.type :asset) (set base.default "") (table.insert rows base))
          :pair (each [index axis (ipairs ["X" "Z"])]
                  (table.insert rows {:name (.. field.name ":" index) :label (.. label " " axis) :type :number
                                      :unit (model.unit-text field.unit) :description field.description
                                      :default (. field.default index) :step 0.1})))))
    rows))

(fn plan-of [s]
  "Abschnitte in der Folge der Gruppen des Schemas; die gewählte Gruppe filtert."
  (let [plan []]
    (each [_ group (ipairs env-text.groups)]
      (when (or (= s.group ALL) (= s.group group.name))
        (each [_ name (ipairs group.entries)]
          (table.insert plan {:component name :fields (plan-fields (. env-text.by-name name) s.area-in)}))))
    plan))

(fn numbers-of [value]
  "Drei Zahlen aus dem Wert des Vektorfelds (Liste oder Text „x, y, z“)."
  (if (= (type value) :table) value
      (let [list []]
        (each [piece (string.gmatch (tostring value) "[^,%s]+")] (table.insert list (tonumber piece)))
        list)))

(fn command-of [kind component field value]
  "Der Befehl einer Inspektorzeile. Ein Anteil eines Paars schreibt das ganze Paar; Zurücksetzen eines Anteils setzt
  ihn auf die Vorgabe."
  (let [entry (active-entry (frame))
        (name index) (string.match field "^(.-):(%d)$")]
    (if name
        (let [schema (env-text.field-of component name)
              current (or (and entry (. entry.doc.data.values component name)) schema.default)
              pair [(. current 1) (. current 2)]
              i (tonumber index)]
          (tset pair i (if (= kind :reset-field) (. schema.default i) value))
          {:do :set-field :entry component :field name :value pair})
        (= kind :reset-field) {:do :reset-field :entry component :field field}
        (let [schema (env-text.field-of component field)]
          {:do :set-field :entry component :field field
           :value (if (and schema (= schema.kind :vector)) (numbers-of value) value)}))))

(local inspector-scheme
  {:plan (fn [_data _unit] (plan-of (state (frame))))
   :label (fn [_data _unit] (t :app.environment.title))
   :info (fn [component]
           (let [name (tostring component)
                 entry (. env-text.by-name name)
                 description (or (and entry entry.description) "")]
             ;; Im Bereich wirkt der Eintrag nicht: Kopf mit „nur Szene“, der Hinweis sagt warum.
             (if (and entry (. (state (frame)) :area-in) (not (entry-reaches? name)))
                 {:label (scene-only (entry-label name))
                  :description (.. (t :app.environment.scene_only_hint) " " description)}
                 {:label (entry-label name) : description})))
   :command command-of
   :on-reject (fn [reason] (message (t :app.environment.rejected {:cause (tostring reason)})))})

;;; Rechtecke

(fn area-rect [f]
  "Die Fläche unter dem Reiterband."
  (let [(x y w h) (engine.element-rect (. f.pane-ids :view))
        head-band (or f.doc-band 0)]
    [x (+ y head-band) (math.max 1 w) (math.max 1 (- h head-band))]))

(fn bar-height []
  ;; Gestaltungssystem: wie die Leisten über den anderen Dokumenten `:toolbar-height`; die Knöpfe stehen
  ;; mittig mit `:padding` links.
  (metrics.get :toolbar-height))

(fn image-rect [f]
  "Das 3D-Bild: unter der Leiste, mit Quelltext die obere Hälfte."
  (let [s (state f)
        (x y w h) (table.unpack (area-rect f))
        top (+ y (bar-height))
        rest (math.max 1 (- h (bar-height)))]
    [x top w (if s.source (math.max 1 (math.floor (* rest 0.5))) rest)]))

(fn code-rect [f]
  (let [(x y w h) (table.unpack (image-rect f))
        (_ ay _ ah) (table.unpack (area-rect f))]
    [x (+ y h) w (math.max 40 (- (+ ay ah) (+ y h)))]))

(fn canvas-rect [f rect]
  (let [scale (/ 720.0 (math.max 1 f.height))
        (x y w h) (table.unpack rect)]
    [(* x scale) (* y scale) (* w scale) (* h scale)]))

(fn inspector-rect [f]
  "Unter den Gruppenknöpfen (place-groups merkt, wie viele Zeilen sie brauchen)."
  (let [(x y w h) (engine.element-rect (. f.pane-ids :inspector))
        pad (metrics.get :padding)
        rows (or (. (state f) :group-rows) 1)
        head (+ frame-lib.PANE-HEAD (* rows (+ (metrics.get :button-height) (metrics.get :gap-small)))
                (metrics.get :gap))]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

;;; Kamera und Bühne

(fn target [s]
  (or s.target [STAGE-X TARGET-Y STAGE-Z]))

(fn eye [s]
  (let [[tx ty tz] (target s)
        cp (math.cos s.pitch)]
    [(+ tx (* s.distance cp (math.sin s.yaw))) (+ ty (* s.distance (math.sin s.pitch)))
     (+ tz (* s.distance cp (math.cos s.yaw)))]))

(fn apply-camera [f]
  (let [s (state f)
        [ex ey ez] (eye s)
        [tx ty tz] (target s)]
    (engine.set-viewport-camera ex ey ez tx ty tz 1)
    (engine.set-viewport-lens FOV 0.05 4000 1)))

(fn remove-stage [s]
  (each [_ id (ipairs s.entities)] (when (engine.alive? id) (engine.despawn id)))
  (set s.entities [])
  (when s.scene-instance
    (scenes.release s.scene-instance)
    (set s.scene-instance nil)))

(fn scene-camera [path]
  "Die Kamera des Szenenreiters für diesen Pfad (Blick und Ziel), sonst nil."
  (let [camera (. (scene-edit.store) :cameras path)]
    (when (and camera camera.eye camera.target) camera)))

(var apply-values nil)

(fn build-stage [f]
  "Bühne oder Szene in die Welt; die Kamera blickt auf ihre Mitte. Danach gilt wieder der Stand des Dokuments: Eine
  glb-Sonne der Szene setzt beim Aufstellen Sonnenrichtung und -farbe der Umgebung (`:environment false` hält das
  nicht ab), die Vorschau zeigt aber die Sonne der Datei."
  (let [s (state f)]
    (remove-stage s)
    (if (and (= s.mode :scene) s.last-scene)
        (let [instance (scenes.instantiate s.last-scene {:environment false :camera false})]
          (if (not instance)
              (do (message (t :app.environment.scene_failed {:path s.last-scene}))
                  (set s.mode :stage)
                  (build-stage f))
              (let [camera (scene-camera s.last-scene)]
                (set s.scene-instance instance)
                (if camera
                    (let [[ex ey ez] camera.eye [tx ty tz] camera.target
                          dx (- ex tx) dy (- ey ty) dz (- ez tz)
                          d (math.max 0.5 (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz))))]
                      (set s.target [tx ty tz])
                      (set s.distance d)
                      (set s.pitch (math.asin (math.max -1 (math.min 1 (/ dy d)))))
                      (set s.yaw (math.atan2 dx dz)))
                    (let [camera (scene-edit.default-camera instance)
                          [tx ty tz] camera.target]
                      (set s.target [tx ty tz])
                      (set s.distance 12))))))
        (do
          (when s.target (set s.distance START-DISTANCE))
          (set s.mode :stage)
          (set s.target nil)
          (each [_ model (ipairs STAGE-MODELS)]
            (let [id (engine.spawn model.path)]
              (when (>= id 0)
                (engine.set-position id (+ STAGE-X model.x) model.y (+ STAGE-Z model.z))
                (when (not= model.scale 1) (engine.set-scale id model.scale))
                (table.insert s.entities id))))))
    (let [entry (active-entry f)]
      (when entry (apply-values entry)))
    (apply-camera f)))

;;; Umgebung an die Engine

(fn triples-of [all]
  (let [items []]
    (each [_ entry (ipairs env-text.entries)]
      (let [record (. all entry.name)]
        (each [_ field (ipairs entry.fields)]
          (table.insert items [entry.name field.name (. record field.name)]))))
    items))

(set apply-values (fn [entry]
  "Stellt die Werte des Dokuments als ganze Umgebung ein (Schnitt, ohne Übergang); false, wenn die Engine sie ablehnt
  (etwa ein Look, der sich nicht laden lässt)."
  (engine.environment-restore {:version 1 :path (session-lib.path entry) :values (triples-of entry.doc.data.values)})))

(fn follow-document [f]
  "Nach jeder neuen Fassung: Vorschau und Meldezeile."
  (let [s (state f) entry (active-entry f)]
    (when entry
      (set s.revision entry.doc.revision)
      (let [problem entry.doc.data.problem]
        (when s.status
          ;; Die Leiste trägt nur ein Problem; die Bedienhilfe der Bühne steht im Hinweis des Knopfs „Bühne“.
          (basic.set-text s.status (if problem (t :app.environment.problem {:cause problem}) "")))
        (when (not= problem s.problem)
          (set s.problem problem)
          (when problem (message (t :app.environment.problem {:cause problem})))))
      (when (and (not (apply-values entry)) (not= s.failed entry.doc.revision))
        (set s.failed entry.doc.revision)
        (message (t :app.environment.not_applied))))))

;;; Oberfläche

(fn resting? [f]
  (or (and f.dock f.dock.active true)
      (and f.settings f.settings.panes (= false (. f.settings.panes :view)))))

(fn placeholder [f text]
  (let [id (. f.ids "inspector.text")]
    (when id
      (if text
          (scene-ui.show-placeholder f :inspector text)
          (engine.set-element-hidden id true)))))

(fn remove-inspector [s]
  (when s.inspector
    (editor-widgets.inspector-remove s.inspector)
    (set s.inspector nil)))

(fn build-inspector [f]
  (let [s (state f) entry (active-entry f)]
    (remove-inspector s)
    (when entry
      (placeholder f nil)
      (set s.inspector (editor-widgets.inspector {:parent (. f.pane-ids :inspector) :rect (inspector-rect f)
                                                  :doc entry.doc :unit "environment" :scheme inspector-scheme
                                                ;; Echte Vorgaben im Schema.
                                                :reset-to-default true
                                                  :font (. f.fonts :body) :size (metrics.get :font-body)
                                                  :collapsed s.collapsed :area [f.width f.height]})))))

(fn place-groups [f]
  "Die Gruppenknöpfe über dem Inspektor, in einer Zeile oder umgebrochen; der Inspektor beginnt darunter."
  (let [s (state f)
        (x y w _) (engine.element-rect (. f.pane-ids :inspector))
        pad (metrics.get :padding)
        gap (metrics.get :gap-small)
        h (metrics.get :button-height)
        size (metrics.get :font-body)]
    (var cx (+ x pad))
    (var cy (+ y frame-lib.PANE-HEAD))
    (set s.group-rows 1)
    (each [_ name (ipairs (. s :group-order))]
      (let [button (. s.groups name)
            bw (+ (engine.text-width (group-label name) size (. f.fonts :body)) (* 2 (metrics.get :padding)))]
        (when (> (+ cx bw) (- (+ x w) pad))
          (set cx (+ x pad))
          (set cy (+ cy h gap))
          (set s.group-rows (+ s.group-rows 1)))
        (engine.set-element-rect button.root cx cy bw h)
        (set cx (+ cx bw gap))))))

(fn build-groups [f]
  (let [s (state f)
        order [ALL]]
    (each [_ group (ipairs env-text.groups)] (table.insert order group.name))
    (set s.group-order order)
    (set s.groups {})
    (set s.group-root (ui.build-under [:free {:id "environment.groups" :rect [0 0 1 1]}]
                                      {:parent (. f.pane-ids :inspector) :ids {}}))
    (each [_ name (ipairs order)]
      (let [button (basic.toggle {:parent s.group-root :rect [0 0 40 20] :text (group-label name)
                                  :selected (= name s.group) :group "environment-group" :exclusive true
                                  :on-click "environment-group"})
            ;; Die Rolle `:choice` der Zustandssprache ist flach und trägt gewählt die ruhige Akzentfläche, damit der
            ;; gewählte Chip („Alle“) zu erkennen ist.
            chip-role (engine.style-role :choice)]
        (when chip-role
          (engine.set-element-style button.root chip-role)
          (when (and button.label (engine.element? button.label))
            (engine.set-element-style button.label chip-role)))
        (set button.environment-group name)
        (tset s.groups name button)))
    (place-groups f)))

(fn set-group [f name]
  (let [s (state f)]
    (set s.group name)
    (each [other button (pairs s.groups)] (basic.set-selected button (= other name)))
    (build-inspector f)))

(fn place-code [f]
  (let [s (state f) entry (active-entry f)]
    (if (and s.source entry (not (resting? f)))
        (let [rect (code-rect f)]
          (if (and s.code (engine.element? s.code.root))
              (do (code.set-rect s.code rect) (engine.set-element-hidden s.code.root false))
              (set s.code (code.create {:parent (. f.pane-ids :view) :rect rect :text "" :name entry.path
                                        :session f.session :entry entry :highlight false
                                        :font (. f.fonts :mono) :size (metrics.get :font-mono)
                                        :area [f.width f.height] :search-on-demand true}))))
        (when (and s.code (engine.element? s.code.root))
          (code.end-run s.code)
          (engine.set-element-hidden s.code.root true)))))

(fn place-bar [f]
  (let [s (state f)
        (x y w _) (table.unpack (area-rect f))
        h (metrics.get :button-height)
        top (+ y (math.floor (/ (- (bar-height) h) 2)))
        gap (metrics.get :gap)
        size (metrics.get :font-body)]
    (engine.set-element-rect s.bar x y w (bar-height))
    (var cx (+ x (metrics.get :padding)))
    (each [_ id (ipairs [:stage :scene :source :camera])]
      (let [button (. s.buttons id)
            ;; Kamera zurück ist ein Symbolknopf wie in den übrigen Leisten; die Wahl Bühne/Szene und der Schalter
            ;; Quelltext bleiben Text (ein Segment wie in Godots Leiste über der 3D-Ansicht).
            bw (if (= id :camera)
                   (metrics.get :toolbar-button-width)
                   (+ (engine.text-width (. button :text) size (. f.fonts :body)) (* 2 (metrics.get :padding))))]
        ;; Kamera zurück quadratisch in `:toolbar-button-width`, mittig (4 dp Luft).
        (if (= id :camera)
            (engine.set-element-rect button.root cx (+ y (math.floor (/ (- (bar-height) bw) 2))) bw bw)
            (engine.set-element-rect button.root cx top bw h))
        ;; Bühne und Szene bilden ein Segment: zwischen ihnen nur die Fuge von 1 dp.
        (set cx (+ cx bw (if (= id :stage) 1 gap)))))
    (basic.set-enabled (. s.buttons :scene) (not= s.last-scene nil))
    (engine.set-element-rect s.status.root (+ cx gap) top (math.max 1 (- (+ x w) cx gap (metrics.get :padding))) h)))

(fn place-image [f]
  (let [s (state f)
        rect (image-rect f)
        rest (resting? f)]
    (engine.set-element-rect s.view (table.unpack rect))
    (engine.set-element-hidden s.root rest)
    (scene-ui.set-background f (not rest))
    (if rest
        (engine.set-viewport 0 0 0 0)
        (let [view (canvas-rect f rect)]
          (engine.set-viewport (. view 1) (. view 2) (. view 3) (. view 4))))
    (apply-camera f)))

(fn place [f]
  "Neue Fläche (Teiler, Fenster, Reiterband): alles folgt ohne Neubau."
  (let [s (state f)]
    (when (and s.root (engine.element? s.root))
      (let [(x y w h) (table.unpack (area-rect f))]
        (engine.set-element-rect s.root x y w h))
      (place-bar f)
      (place-image f)
      (place-code f)
      (place-groups f)
      (when s.inspector
        (when (= false (editor-widgets.set-rect s.inspector (inspector-rect f)))
          (build-inspector f)))))
  true)

(fn remove-ui [f]
  (let [s (state f)]
    (when (and s.drag (= s.drag.kind :sun)) (session-lib.cancel-group f.session s.drag.entry))
    (set s.drag nil)
    (remove-stage s)
    (when s.world
      (engine.environment-restore s.world)
      (set s.world nil))
    (remove-inspector s)
    (when s.code
      (code.end-run s.code)
      (code.remove s.code)
      (set s.code nil))
    (when (and s.group-root (engine.element? s.group-root)) (engine.remove-element s.group-root))
    (set s.group-root nil)
    (when (and s.root (engine.element? s.root)) (engine.remove-element s.root))
    (set s.root nil)
    (set s.view nil)
    (set s.doc nil)
    (scene-ui.set-background f false)
    (engine.set-viewport 0 0 0 0)
    (placeholder f (t :app.scene.no_selection))
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id false)))
    true))

(fn initial-collapsed [s entry]
  "Frisch geöffnet sind die Abschnitte offen, die die Datei nennt; die übrigen zeigen nur ihren Kopf (wie Godot)."
  (let [named (env-doc.named entry.doc.data)]
    (set s.collapsed {})
    (each [_ e (ipairs env-text.entries)]
      (tset s.collapsed e.name (not (. named e.name))))))

(fn build-ui [f]
  (let [s (state f)
        entry (active-entry f)]
    (when s.root (remove-ui f))
    (when (not= s.path (session-lib.path entry)) (initial-collapsed s entry))
    (set s.path (session-lib.path entry))
    (set s.area-in (area-scene f s.path))
    (set s.doc entry.doc)
    (set s.code-version code-version)
    (set s.at entry.doc.at)
    (set s.world (engine.environment-capture))
    (scene-ui.set-background f true)
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id true)))
    (let [area (area-rect f)
          parent (. f.pane-ids :view)]
      (set s.root (ui.build-under [:free {:id "environment.root" :rect area}] {:parent parent :ids {}}))
      (set s.bar (ui.build-under [:box {:style :toolbar :rect area}] {:parent s.root :ids {}}))
      (set s.view (ui.build-under [:viewport {:id "environment.image" :rect (image-rect f)}] {:parent s.root :ids {}}))
      ;; Treffer und Zug gehören dem Bild (wie die Szenenansicht), sonst ginge der Zeiger an die Fläche darunter.
      (engine.set-element-pointer s.view {:hit true :capture true})
      (set s.buttons {})
      (each [_ spec (ipairs [[:stage :app.environment.stage] [:scene :app.environment.scene]
                             [:source :app.environment.source] [:camera :app.environment.camera]])]
        (let [id (. spec 1)
              text (t (. spec 2))
              button (if (= id :camera)
                         (basic.button {:parent s.root :rect [0 0 40 20] :text "" :symbol "reset"
                                        :symbol-size (metrics.get :icon-size) :on-click "environment-button"})
                         (basic.toggle {:parent s.root :rect [0 0 40 20] :text text :on-click "environment-button"
                                        :selected (or (= id s.mode) (and (= id :source) s.source))}))]
          ;; Eine Leistenrolle: flache Werkzeugknöpfe wie über Szene, Skript und Material; Quelltext ein Schalter
          ;; (`:button-flat`, „an“ die neutrale Stufe), Kamera zurück ein Symbolknopf. Bühne und Szene sind ein Segment (eins aus zwei; erhaben, `:segment`, gewählt „an“ in
          ;; der neutralen Stufe), nur die äußeren Ecken rund, 1 dp Fuge (`place-bar`).
          (window-bar.flat-style button)
          (when (or (= id :stage) (= id :scene))
            (let [r (metrics.get :radius) first? (= id :stage)]
              (engine.set-element-style button.root (window.role-of :segment))
              (engine.set-element-style-property button.root 3 (if first? r 0) (if first? 0 r) (if first? 0 r)
                                                 (if first? r 0)))
            (when (and button.label (engine.element? button.label))
              (engine.set-element-style button.label (window.role-of :segment))))
          (set button.environment-button id)
          (set button.text text)
          (case id
            :camera (basic.hint button text)
            :stage (basic.hint button (t :app.environment.hint) {:header text}))
          (tset s.buttons id button)))
      (set s.status (basic.label {:parent s.root :rect [0 0 40 20] :text "" :role :dim :elide true}))
      (build-groups f)
      (build-inspector f)
      (build-stage f)
      (place f)
      (set s.problem nil)
      (follow-document f))
    true))

;;; Sonnengriff und Kamera

(fn normalize [x y z]
  (let [l (math.sqrt (+ (* x x) (* y y) (* z z)))]
    (if (> l 1e-9) (values (/ x l) (/ y l) (/ z l)) (values 0 1 0))))

(fn sun-direction [entry]
  (let [d (. entry.doc.data.values :sun :direction)]
    (normalize (. d 1) (. d 2) (. d 3))))

(fn handle-point [s entry]
  (let [[tx ty tz] (target s)
        r (* s.distance HANDLE-SHARE)
        (dx dy dz) (sun-direction entry)]
    (values (+ tx (* dx r)) (+ ty (* dy r)) (+ tz (* dz r)) r)))

(fn over-view [f]
  "Ob der Zeiger über dem 3D-Bild steht; dann der Ort in Einheiten der Zeichenfläche."
  (let [s (state f)]
    (when (and s.view (engine.element? s.view))
      (let [scale (math.max (engine.ui-scale) 1e-6)
            (px py) (engine.mouse-position)
            (mx my) (engine.mouse-canvas)]
        (when (= (engine.ui-hit nil (/ px scale) (/ py scale)) s.view)
          (values true mx my))))))

(fn on-handle? [s entry mx my]
  (let [(ox oy oz dx dy dz) (engine.view-ray mx my :viewport)
        (hx hy hz) (handle-point s entry)]
    (when ox
      (let [(vx vy vz) (normalize (- hx ox) (- hy oy) (- hz oz))
            dot (+ (* vx dx) (* vy dy) (* vz dz))]
        (> dot (math.cos HANDLE-ANGLE))))))

(fn round3 [x] (/ (math.floor (+ (* x 1000) 0.5)) 1000))

(fn sphere-roots [s ox oy oz dx dy dz]
  "Schnitt des Strahls mit der Kugel des Griffs: b, Diskriminante und Abstand des Blickziels (für drag-direction)."
  (let [[cx cy cz] (target s)
        r (* s.distance HANDLE-SHARE)
        lx (- ox cx) ly (- oy cy) lz (- oz cz)
        b (+ (* lx dx) (* ly dy) (* lz dz))
        c (- (+ (* lx lx) (* ly ly) (* lz lz)) (* r r))]
    (values b (- (* b b) c))))

(fn far-side? [s entry mx my]
  "Ob der Griff auf der hinteren Hälfte seiner Kugel liegt (vom Auge aus): Dann folgt der Zug dem hinteren Schnitt,
  sonst spränge schon das Drücken nach vorn."
  (let [(ox oy oz dx dy dz) (engine.view-ray mx my :viewport)]
    (when ox
      (let [(hx hy hz) (handle-point s entry)
            along (+ (* (- hx ox) dx) (* (- hy oy) dy) (* (- hz oz) dz))
            (b disc) (sphere-roots s ox oy oz dx dy dz)]
        (and (>= disc 0) (> along (- b)))))))

(fn drag-direction [s mx my far]
  "Richtung zur Sonne unter dem Zeiger: Schnitt des Strahls mit der Kugel des Griffs um das Blickziel; verfehlt er sie,
  der nächste Punkt des Strahls, auf die Kugel gebracht. Gerundet auf drei Stellen (so bleibt die Zeile lesbar)."
  (let [(ox oy oz dx dy dz) (engine.view-ray mx my :viewport)
        [cx cy cz] (target s)]
    (when ox
      (let [lx (- ox cx) ly (- oy cy) lz (- oz cz)
            (b disc) (sphere-roots s ox oy oz dx dy dz)
            k (if (< disc 0) (- b)
                  far (+ (- b) (math.sqrt disc))
                  (- (- b) (math.sqrt disc)))
            (nx ny nz) (normalize (+ lx (* k dx)) (+ ly (* k dy)) (+ lz (* k dz)))]
        [(round3 nx) (round3 ny) (round3 nz)]))))

(fn draw-handle [f entry]
  (let [s (state f)
        [tx ty tz] (target s)
        (hx hy hz r) (handle-point s entry)
        hot (or s.drag s.hover)
        (red green blue) (if hot (values 1 0.85 0.2) (values 0.95 0.7 0.1))]
    (engine.draw-line tx ty tz hx hy hz red green blue 0)
    (engine.draw-sphere hx hy hz (* r 0.08) red green blue 0)))

(fn pointer-input [f entry]
  (let [s (state f)
        (over mx my) (over-view f)]
    (set s.hover (and over (not s.drag) (on-handle? s entry mx my)))
    (when (and over (not s.drag) (engine.mouse-pressed? :left)
               (or s.hover (engine.key-down? :lctrl) (engine.key-down? :rctrl)))
      (session-lib.begin-group f.session entry (t :app.environment.drag_sun))
      (set s.drag {:kind :sun : entry :far (far-side? s entry mx my)}))
    (when (and over (not s.drag)
               (or (engine.mouse-pressed? :left) (engine.mouse-pressed? :middle) (engine.mouse-pressed? :right)))
      (set s.drag {:kind :camera : entry}))
    (when s.drag
      (if (= s.drag.kind :sun)
          (if (engine.key-pressed? :escape)
              (do (session-lib.cancel-group f.session entry) (set s.drag nil) (set s.at entry.doc.at))
              (not (engine.mouse-down? :left))
              (do (session-lib.end-group f.session entry) (set s.drag nil) (set s.at entry.doc.at))
              (let [(px py) (engine.mouse-canvas)
                    direction (drag-direction s px py s.drag.far)]
                (when direction
                  (let [(units reason) (session-lib.replace f.session entry {:do :set-field :entry "sun"
                                                                             :field "direction" :value direction})]
                    (when (not units) (message (t :app.environment.rejected {:cause (tostring reason)})))))))
          (if (not (or (engine.mouse-down? :left) (engine.mouse-down? :middle) (engine.mouse-down? :right)))
              (set s.drag nil)
              (let [(dx dy) (engine.mouse-motion)]
                (set s.yaw (- s.yaw (* dx 0.008)))
                (set s.pitch (math.max -1.45 (math.min 1.45 (+ s.pitch (* dy 0.008)))))
                (apply-camera f)))))
    (when over
      (let [wheel (engine.mouse-wheel)]
        (when (not= wheel 0)
          (set s.distance (math.max 0.8 (math.min 2000 (* s.distance (math.pow 0.88 wheel)))))
          (apply-camera f))))))

;;; Szene: zeigt eine offene Umgebung live

(fn named-table [doc]
  "Die genannten Felder des Dokuments als Tabelle im Format der Umgebung (für engine.set-zone-environment), oder nil,
  solange der Text nicht gilt."
  (let [(loaded named) (env-text.read-environment (env-doc.write doc.data))]
    (when loaded
      (collect [entry-name fields (pairs named)]
        (values entry-name (collect [field-name _ (pairs fields)]
                             (values field-name (. loaded entry-name field-name))))))))

(fn follow-areas [f instance]
  "Bereiche der vorderen Szene (Zone mit environment), deren Umgebung offen ist, zeigen deren Stand sofort (auch
  ungespeichert), wie die Umgebung der Szene; wird das Dokument geschlossen oder die Szene gewechselt, gilt wieder die
  Datei. Ohne Bereiche in der Szene geschieht nichts."
  (let [s (state f)
        ;; Ein Zustand aus einer Fassung vor diesem Merkzettel (F5 über die Landung hinweg) bekommt ihn hier.
        applied (or s.areas-applied (let [fresh {}] (set s.areas-applied fresh) fresh))]
    (each [_ node (ipairs (or (and instance instance.nodes) []))]
      (let [path (and node.environment node.environment.path)
            zone node.zone-id
            entry (and path zone f.session (session-lib.find-entry f.session path))
            live (and entry (= entry.doc.format :environment) entry)
            old (and zone (. applied zone))]
        (if live
            ;; Neu aufgestellt (F6, Änderung der Szene) heißt neue Knoten und neue Zonen: dann neu schicken.
            ;; Ein ungültiger Zwischenstand wird nicht geschickt; es bleibt der letzte gültige.
            (when (and (not live.doc.data.problem)
                       (not (and old (= old.node node) (= old.doc live.doc) (= old.revision live.doc.revision))))
              (let [source (named-table live.doc)
                    (ok why) (if source (engine.set-zone-environment zone source node.environment.blend) (values nil nil))]
                (when (and source (not ok)) (message (t :app.environment.rejected {:cause (tostring why)})))
                (tset applied zone {: instance : node :doc live.doc :revision live.doc.revision : path
                                    :blend node.environment.blend})))
            (when (and old (= old.node node))
              ;; Das Dokument ist zu: wieder die Datei.
              (engine.set-zone-environment zone old.path old.blend)
              (tset applied zone nil)))))
    ;; Eine andere Szene vorn (oder keine): Merkzettel der alten fallen, ihr Exemplar räumt die Zonen selbst ab.
    (each [zone old (pairs applied)]
      (when (not= old.instance instance) (tset applied zone nil)))))

(fn follow-scene [f]
  "Ist eine Szene vorn, deren Komponente environment eine offene Umgebung nennt, gilt deren Stand (auch ungespeichert)
  sofort; wird das Dokument geschlossen, gilt wieder die Datei."
  (let [s (state f)
        record (scene-edit.current)
        instance (and record record.instance)
        path (and instance instance.environment instance.environment.path)
        entry (and path f.session (session-lib.find-entry f.session path))
        live (and entry (= entry.doc.format :environment) entry)]
    (if live
        (let [key [instance live.doc live.doc.revision]
              old s.scene-applied]
          (when (not (and old (= (. old 1) instance) (= (. old 2) live.doc) (= (. old 3) live.doc.revision)))
            (set s.scene-applied key)
            (apply-values live)))
        (let [old s.scene-applied]
          (when (and old (= (. old 1) instance) path)
            (set s.scene-applied nil)
            (engine.set-environment path))
          (when (and old (not= (. old 1) instance)) (set s.scene-applied nil))))
    (follow-areas f instance)))

;;; Lebenszyklus

(fn leave [f]
  "Vor dem Nachziehen der Szene: Ist keine Umgebung mehr vorne, wird abgebaut und der Weltstand zurückgestellt."
  (let [s (state f)]
    (when (and s.root (not (active-entry f)))
      (remove-ui f))))

(fn sync [f]
  (let [s (state f) entry (active-entry f)]
    (when entry
      (if (or (not s.root) (not (engine.element? s.root)) (not= s.doc entry.doc) (not= s.code-version code-version))
          (build-ui f)
          (when (not= s.revision entry.doc.revision)
            (follow-document f)))
      (let [rest (resting? f)]
        (when (not= s.shown rest)
          (set s.shown rest)
          (place f)))))
  true)

(fn booked? [f entry]
  "Ob die letzte Aktion der Sitzung schon bis zum jetzigen Stand reicht (Wiederholen, Tippen im Quelltext, Griff)."
  (let [s f.session
        action (. s.actions s.position)]
    (and action (= action.doc entry.doc) (= action.after entry.doc.at))))

(fn step [f]
  "Je Schritt: Änderungen des Inspektors in die Aktionsliste, Griff und Kamera, Szene live."
  (let [s (state f) entry (active-entry f)]
    (when (and f.session)
      (let [active (session-lib.active f.session)]
        (when (and active (= active.doc.format :scene)) (set s.last-scene (session-lib.path active)))))
    (when entry
      ;; Tippen im Quelltext endet, sobald das Raster den Fokus verliert (sonst schriebe der Inspektor in die Gruppe).
      (when (and s.code s.code.run (not= (engine.focused-element) (. s.code.view :grid)))
        (code.end-run s.code))
      ;; Der Quelltext folgt Inspektor, Griff und Rückgängig (ein Zahlenvergleich je Schritt).
      (when (and s.code (engine.element? s.code.root)) (code.sync s.code))
      (when (and s.at (< s.at entry.doc.at) (not entry.doc.group) (not (booked? f entry)))
        (session-lib.note-change f.session entry s.at))
      (when (not entry.doc.group) (set s.at entry.doc.at))
      (when (not= s.revision entry.doc.revision) (follow-document f))
      (when (and s.root (engine.element? s.root) (not (resting? f)))
        (pointer-input f entry)
        (draw-handle f entry)))
    (when (not entry) (follow-scene f))
    true))

(fn finish [f]
  "Vor Speichern, Schließen und Rückgängig: eine offene Tippfolge im Quelltext schließen."
  (let [s (state f)]
    (when s.code (code.end-run s.code)))
  f)

;;; Befehle

(fn environment-of-scene []
  "Pfad der Umgebung der vorderen Szene (erste Entity mit environment), sonst nil."
  (let [record (scene-edit.current)
        instance (and record record.instance)]
    (and instance instance.environment instance.environment.path)))

(fn open-environment [f unit]
  "Öffnet die Umgebung der Szene (oder der Entity unit) als Reiter."
  (let [record (scene-edit.current)
        from-unit (and unit record (scene-edit.field-value record unit :environment :path))
        path (or from-unit (environment-of-scene))]
    (if (and path (not= path ""))
        (let [(opened cause) (session-lib.open f.session path)]
          (if opened
              (message (t :app.environment.opened {:path path}))
              (message (t :app.environment.not_opened {:cause (tostring (or cause path))}))))
        (message (t :app.environment.no_environment)))))

(fn register-commands []
  (commands.register {:id "scene.open-environment" :label (t :app.environment.cmd_open) :group (t :app.scene.group_scene)
                      :callback "environment-command" :order 3.88
                      :enabled (fn [ctx] (and ctx.scene (environment-of-scene) true))}))

(fn press-button [f id]
  (let [s (state f)]
    (case id
      :stage (do (set s.mode :stage) (build-stage f))
      :scene (do (set s.mode :scene) (build-stage f))
      :source (do (set s.source (not s.source)) (place f))
      :camera (do (set s.yaw START-YAW) (set s.pitch START-PITCH)
                  (if (= s.mode :scene) (build-stage f) (do (set s.distance START-DISTANCE) (apply-camera f)))))
    (basic.set-selected (. s.buttons :stage) (= s.mode :stage))
    (basic.set-selected (. s.buttons :scene) (= s.mode :scene))
    (basic.set-selected (. s.buttons :source) s.source)
    (set f.revision (+ f.revision 1))))

(fn install [callbacks frame-state]
  (set frame-fn frame-state)
  ;; Dokumentart nach Endung: hier statt in der Liste der Sitzung, damit das Format mit seinem Modul geladen ist.
  (let [f (frame-state)]
    (when f.session (tset f.session.formats ".environment" :environment)))
  (tset callbacks "environment-button" (fn [widget _action] (press-button (frame) widget.environment-button)))
  (tset callbacks "environment-group" (fn [widget _action] (set-group (frame) widget.environment-group)))
  (tset callbacks "environment-command" (fn [_id _command _ctx] (open-environment (frame) nil)))
  (tset callbacks "open-environment" (fn [unit] (open-environment (frame) unit)))
  callbacks)

{: state : leave : sync : step : place : finish :build build-ui :remove remove-ui
 :install-callbacks install : register-commands : open-environment : follow-scene
 : drag-direction : handle-point : set-group : press-button}
