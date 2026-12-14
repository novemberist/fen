;; Einstellungen je Modell im Editor: Ist ein `.model`-Dokument vorne, zeigt
;; die Mitte das Modell auf einer neutralen Bühne und der Inspektor seine Einstellungen (Detailstufen, Wind, Rundung,
;; abgeleitete Karten, Vergrößern, Import) mit der Erbe-Anzeige gegen die Vorgaben der Engine: geerbt gedämpft,
;; überschrieben normal, Zurücksetzen je Feld. Jede Änderung ist eine Zeile
;; der Datei; Rundung, Karten, Vergrößern, Wind und Sichtweite gelten sofort am Modell (model_files.apply-live),
;; Import und automatische Detailstufen beim nächsten Laden. Die Datei entsteht erst beim Speichern, eine leere
;; entfernt das Speichern (wie beim glb-Material).
;;
;;   (local model-ui (require :editor_model))
;;   (model-ui.open f "assets/models/kiste.glb")   ; Einstellungen des Modells öffnen (legt das Dokument an)
;;   (model-ui.leave f)  (model-ui.sync f)  (model-ui.step f)  (model-ui.place f)

(local engine (require :engine))
(local ui (require :ui))
(local editor-widgets (require :ui_widgets_editor))
(local metrics (require :ui_metrics))
(local session-lib (require :editor_session))
(local mt (require :model_text))
(local model-files (require :model_files))
(local frame-lib (require :editor_frame))
(local scene-ui (require :editor_scene))
(local nav-ui (require :editor_scene_navigation))
(local search-menu (require :ui_widgets_search_menu))
(local pick (require :component_pick))
(local iso-ui (require :editor_isolation))
(local {: t} (require :lang))
(local {:callbacks app-callbacks} (require :editor_app_state))
(local basic (require :ui_widgets_basic))
(local window (require :ui_widgets_window))
(local window-bar (require :ui_widgets_window_bar))
(local clips-ui (require :editor_model_clips))
(local preview-stage (require :editor_preview_stage))
(local cam (require :editor_scene_camera))
(local axes-ui (require :editor_view_axes))
(local grid (require :editor_preview_grid))
(local model-bounds (require :editor_model_bounds))

(local code-version {})
;; Das Modell steht am Ursprung einer eigenen Bühne der Engine (editor_preview_stage.fnl), mit eigener Ansicht im
;; Bereich der Mitte und dem Licht „Studio“; die Welt bleibt unberührt.
(local STAGE :editor-model)
(local ORIGIN [0 0 0])
(local MODEL-EXTENSIONS [".glb" ".gltf" ".obj"])
;; Kamera: dieselbe Bedienung wie die
;; Szenenansicht (editor_scene.camera-input, editor_scene_camera, Achsenkreuz). Beim Rahmen
;; nimmt die Hüllkugel FRAME-FILL der kürzeren Bildseite ein oder der Hüllquader FRAME-FILL je Bildseite (frame-target).
(local FOV 50)
(local FRAME-FILL 0.75)

(var frame-fn nil)
(fn frame [] (frame-fn))

(fn state [f]
  (or f.model-settings
      (let [fresh {:doc nil :revision -1 :inspector nil :entity nil :model nil
                   ;; Bühne der Vorschau, Kasten des Bilds, Zeichnung der Knochen darüber, Kamera.
                   :preview nil :image nil :overlay nil :camera nil
                   ;; :return-path ist die Datei, aus der die Einstellungen geöffnet wurden (der Zurück-Pfeil holt sie
                   ;; wieder nach vorn), :return-name der Name für die Pfadleiste; :path-bar ist ihre Leiste.
                   :return-path nil :return-name nil :path-bar nil
                   :collapsed {} :at nil :yaw 0.7 :pitch 0.45 :source-menu nil
                   ;; Kamera je Reiter (Pfad der .model; nicht in der Datei), Zustand der Bedienung wie in der Szene
                   ;; (camera-drag, nav, speed) und der Halter der Kamera für editor_scene_camera (:view-record).
                   :cameras {} :view-record nil :nav :orbit :nav-restore nil :speed 4 :camera-drag nil
                   ;; Bereich des Reiters (:settings Einstellungen, :clips Animationen), Leiste mit der Wahl,
                   ;; Knochen im Bild, zuletzt gewählte Animation (übersteht den Neubau).
                   :area :settings :toolbar nil :bones true :clip-wish nil :clips nil}]
        (set f.model-settings fresh)
        fresh)))

(fn return-path? [f]
  "Ob es einen Reiter gibt, zu dem der Zurück-Pfeil führt (und damit auch die Pfadleiste ohne Ausstieg)."
  (let [s (state f)]
    (and (= (type s.return-path) :string) (> (length s.return-path) 0) true)))

(fn message [text]
  (let [callback (. app-callbacks "document-message")]
    (when callback (callback text))))

(fn active-entry [f]
  (let [entry (and f.session (session-lib.active f.session))]
    (and entry (= entry.doc.format :model) entry)))

(fn exists? [path]
  (let [file (io.open (engine.workspace-file path) "rb")]
    (when file (file:close) true)))

(fn model-of [settings]
  "Das Modell zu einer Datei der Einstellungen: kiste.model → kiste.glb (oder .gltf, .obj; Groß und klein der Endung
  gleich, Kiste.GLB): die erste, die es im Ordner gibt."
  (let [stem (settings:match "^(.*)%.model$")
        folder (and stem (or (stem:match "^(.*)/[^/]*$") "."))
        base (and stem (or (stem:match "/([^/]*)$") stem))
        rows (and folder (engine.list-directory folder))]
    (var found nil)
    (each [_ extension (ipairs MODEL-EXTENSIONS) &until found]
      (each [_ row (ipairs (or rows [])) &until found]
        (when (and (= row.kind :file) (= (string.lower row.name) (string.lower (.. base extension)))
                   (= (row.name:sub 1 (length base)) base))
          (set found (if (= folder ".") row.name (.. folder "/" row.name))))))
    (or found
        (accumulate [hit nil _ extension (ipairs MODEL-EXTENSIONS) &until hit]
          (when (and stem (exists? (.. stem extension))) (.. stem extension))))))

;;; Inspektor: Abschnitte je Zeile, Felder mit der Vorgabe der Engine als geerbtem Wert

(fn label-of [line field]
  (t (.. "app.model." line (if field (.. "." field) ""))))

(fn plan-field [spec field]
  (let [base {:name field.name :default field.default :label (label-of spec.name field.name) :unit (or field.unit "")}]
    (case field.type
      :boolean (doto base (tset :type :boolean))
      :enum (doto base (tset :type :enum) (tset :choices field.choices))
      :integer (doto base (tset :type :integer) (tset :min field.min) (tset :max field.max) (tset :step 1))
      _ (doto base (tset :type :number) (tset :min field.min) (tset :max field.max) (tset :step field.step)))))

(fn clips-head? [component] (= (tostring component) "clips"))

(fn source-of [component]
  "Der Pfad einer Ablaufquelle aus dem Namen ihrer Einheit clips <Pfad>, sonst nil."
  (let [text (tostring (or component ""))]
    (when (= (text:sub 1 6) "clips ") (text:sub 7))))

(fn source-fields []
  [{:name "on" :type :boolean :default true :label (t :app.model.on) :unit ""}
   {:name "positions" :type :enum :default "root" :choices ["root" "all"]
    :label (t :app.model.clips.positions) :unit ""}])

(local inspector-scheme
  {:plan (fn [data _unit]
           (let [groups []]
             ;; Die Liste der Ablaufquellen, darüber der Knopf „+ Quelle …“ im Kopf (header-tools). Jede Quelle
             ;; ist eine eigene Einheit, weil clips mehrfach in der Datei steht.
             (table.insert groups {:component "clips" :fields []})
             (each [_ source (ipairs (mt.clip-sources data))]
               (table.insert groups {:component (mt.clips-unit source.from) :fields (source-fields)}))
             (each [_ spec (ipairs mt.lines)]
               (when (not spec.repeat)
                 (table.insert groups
                               {:component spec.name
                                :fields (let [fields (icollect [_ field (ipairs spec.fields)] (plan-field spec field))]
                                          ;; Eine Regelzeile hat vorn „an“: Die Zeile selbst (an, solange sie steht).
                                          (when spec.rule
                                            (table.insert fields 1 {:name "on" :type :boolean :default false
                                                                    :label (t :app.model.on) :unit ""}))
                                          fields)})))
             groups))
   :label (fn [_data _unit]
            (let [entry (active-entry (frame))]
              (t :app.model.title {:name (or (and entry (model-of (session-lib.path entry))) "?")})))
   :info (fn [component]
           (if (clips-head? component)
               {:label (t :app.model.clips) :description (t :app.model.clips_hint)}
               (source-of component)
               {:label (source-of component) :description (t :app.model.clips_source_hint)}
               {:label (label-of component nil) :description (t (.. "app.model." component "_hint"))}))
   :command (fn [kind component field value]
              (if (source-of component)
                  (if (= kind :reset-field)
                      {:do :reset-clips-field :from (source-of component) :field field}
                      {:do :set-clips-field :from (source-of component) :field field :value value})
                  {:do kind :line component :field field :value value}))
   ;; Erbe: überschrieben, was die Datei nennt (bei „an“ die Zeile selbst), sonst geerbt von der Engine.
   :field-state (fn [data _unit component field]
                  (if (source-of component)
                      (if (= field "on") :overridden
                          (if (not= nil (mt.clips-value-at data (source-of component) field)) :overridden :inherited))
                      (if (= field "on")
                          (if (mt.line-of data component) :overridden :inherited)
                          (if (not= nil (mt.value-at data component field)) :overridden :inherited))))
   :reset-hint (fn [component]
                 (if (source-of component) (t :app.model.clips.remove) (t :app.model.reset_engine)))
   ;; Gleich der Vorgabe ist keine Abweichung (außer in einer Regelzeile, deren Felder ein Satz sind: dort bleibt sie).
   :settle-field (fn [data _unit component field]
                   (if (source-of component)
                       (when (= field "positions")
                         (when (= (mt.clips-value-at data (source-of component) field) "root")
                           {:do :reset-clips-field :from (source-of component) :field "positions"}))
                       (let [spec (. mt.by-name component)
                             value (mt.value-at data component field)
                             known (mt.field-spec component field)]
                         (when (and spec (not spec.rule) known (not= value nil) (= value known.default))
                           {:do :reset-field :line component :field field}))))
   ;; Auch nach einer Eingabe, nicht nur am Ende eines Zugs (ui_widgets_editor, row-write-now).
   :settle-writes true
   :on-reject (fn [reason] (message (t :app.model.rejected {:cause (tostring reason)})))})

;;; Weg zurück zur Szene

(fn back [f]
  "Holt den Reiter nach vorn, aus dem die Einstellungen geöffnet wurden — derselbe Weg wie ein Klick auf den Reiter
  im Band (die Sitzung führt das Dokument, die Meldung baut Reiter und Ansichten neu)."
  (let [s (state f)
        path s.return-path]
    (if (and path f.session (session-lib.find-entry f.session path))
        (do (session-lib.open f.session path)
            (message (t :app.frame.opened {:path path}))
            true)
        false)))

(fn path-rect [f]
  "Band der Pfadleiste über dem 3D-Bild (dieselbe Stelle und Höhe wie beim Isoliermodus von Hand)."
  (let [(x y w h) (engine.element-rect (. f.pane-ids :view))]
    [x (+ y (or f.doc-band 0)) (math.max 1 w) (metrics.get :toolbar-height)]))

(fn inspector-rect [f]
  (let [(x y w h) (engine.element-rect (. f.pane-ids :inspector))
        pad (metrics.get :padding)
        head frame-lib.PANE-HEAD]
    [(+ x pad) (+ y head) (math.max 1 (- w (* 2 pad))) (math.max 1 (- h head pad))]))

(fn placeholder [f text]
  (let [id (. f.ids "inspector.text")]
    (when id
      (if text
          (scene-ui.show-placeholder f :inspector text)
          (engine.set-element-hidden id true)))))

;;; Bühne

(fn timeline-height [h]
  "Höhe der Zeitleiste unter der Bühne (Bereich Animationen): ein gutes Drittel, 150 bis 300 dp."
  (math.max 150 (math.min 300 (math.floor (* 0.38 h)))))

(fn view-rects [f]
  "Rechtecke im Bereich der Ansicht von oben: Pfadleiste (nur mit Weg zurück), Leiste des Reiters, 3D-Bild und im Bereich
  Animationen die Zeitleiste darunter."
  (let [s (state f)
        (x y w h) (engine.element-rect (. f.pane-ids :view))
        head-band (or f.doc-band 0)
        strip (if (return-path? f) (metrics.get :toolbar-height) 0)
        bar (metrics.get :toolbar-height)
        top (+ y head-band strip)
        rest (math.max 1 (- h head-band strip bar))
        lower (if (= s.area :clips) (math.min (timeline-height rest) (math.max 0 (- rest 40))) 0)]
    {:toolbar [x top (math.max 1 w) bar]
     :view [x (+ top bar) (math.max 1 w) (math.max 1 (- rest lower))]
     :timeline [x (+ top bar (- rest lower)) (math.max 1 w) (math.max 1 lower)]}))

(fn area-rect [f]
  "Fläche des 3D-Bilds; darüber liegen die Pfadleiste ohne Ausstieg und die Leiste des Reiters."
  (. (view-rects f) :view))

(fn resting? [f]
  (or (and f.dock f.dock.active true)
      (and f.settings f.settings.panes (= false (. f.settings.panes :view)))))

(fn extent [s]
  "Mitte und Halbmesser der Hüllkugel des Gezeigten (Raum des Modells, es steht ungedreht am Ursprung der Bühne): bei
  einer Szene in der glb die Kugel um die aufgestellten Knoten (s.bounds), sonst die des Modells. Die Klemme hält nur
  0 fern; ein Modell von 0,1 mm wird gerahmt wie eines von 1 m."
  (if s.bounds
      (values (. s.bounds 1) (. s.bounds 2) (. s.bounds 3) (. s.bounds 4))
      (let [(cx cy cz radius) (if s.model (engine.model-extent s.model))]
        (values (or cx 0) (or cy 0) (or cz 0) (math.max 1e-6 (or radius 1))))))

(fn apply-view [record]
  "Gibt die Kamera des Reiters an die Bühne (editor_scene_camera ruft das nach jeder Bewegung). Nah- und Fernebene
  folgen der Größe des Modells und dem Abstand: ein Ball von 10 cm wie eine Stadt von 200 m."
  (let [s record.owner
        camera record.camera
        e camera.eye g camera.target
        distance (math.sqrt (+ (^ (- (. e 1) (. g 1)) 2) (^ (- (. e 2) (. g 2)) 2) (^ (- (. e 3) (. g 3)) 2)))
        (cx cy cz r) (extent s)
        ;; Fernebene aus dem Abstand des Auges zur Mitte des Modells (aus dem Abstand zum Ziel verschwände
        ;; das Modell beim Wegfliegen und Verschieben, weil das Ziel mit dem Auge wandert) und dem Halbmesser.
        away (math.sqrt (+ (^ (- (. e 1) cx) 2) (^ (- (. e 2) cy) 2) (^ (- (. e 3) cz) 2)))
        near (math.max 1e-7 (* 0.0005 r))
        ;; Das Gitter reicht s.grid-reach um seine Mitte (abgeblendet bis dorthin).
        grid-away (if s.grid-at
                      (+ (math.sqrt (+ (^ (- (. e 1) (. s.grid-at 1)) 2) (^ (- (. e 2) (. s.grid-at 2)) 2)
                                       (^ (- (. e 3) (. s.grid-at 3)) 2)))
                         s.grid-reach)
                      0)
        far (math.max (+ away (* 3.5 r)) grid-away (* 2 near))
        [_ _ _ h] (area-rect (frame))]
    (set record.near near)
    (set record.far far)
    ;; Für editor_scene_camera: Verschieben folgt dem Zeiger in der Ebene des Ziels (Meter je Bildpunkt des Fensters),
    ;; Zoomen endet vor dem Modell statt bei festen 0,2 m.
    (set record.pan-scale (/ (* 2 distance (math.tan (math.rad (* 0.5 camera.fov))))
                             (math.max 1 (* h (engine.ui-scale)))))
    (set record.min-distance (* 0.02 r))
    (preview-stage.set-camera s.preview e g camera.fov near far)
    ;; Knochen und Weg der Wurzel sind eine Zeichnung über dem Bild: nach der Kamera neu (editor_model_clips).
    (when s.clips (set s.clips.bones-time nil))
    true))

(fn axis-distance [record]
  "Kreiszentrum nach dem Fliegen (editor_scene.recenter-orbit): der Abstand der Modellmitte entlang der Blickachse;
  liegt sie hinter der Kamera, ein halber Halbmesser vor ihr. Der Strahl der Szene trifft die Bühne nicht."
  (let [s record.owner
        (cx cy cz r) (extent s)
        (fx fy fz) (cam.forward-of record)
        e record.camera.eye
        along (+ (* fx (- cx (. e 1))) (* fy (- cy (. e 2))) (* fz (- cz (. e 3))))]
    (math.max along (* 0.5 r))))

(fn frame-halves [f]
  "Tangens des halben waagrechten und senkrechten Öffnungswinkels der Fläche des Bilds."
  (let [[_ _ w h] (area-rect f)
        vertical (math.tan (math.rad (* 0.5 FOV)))]
    (values (* vertical (/ w (math.max 1 h))) vertical)))

(fn frame-distance [f r]
  "Abstand, in dem die Hüllkugel FRAME-FILL der kürzeren Bildseite einnimmt."
  (let [(tan-x tan-y) (frame-halves f)
        angle (math.atan (* FRAME-FILL (math.min tan-x tan-y)))]
    (/ r (math.sin angle))))

(fn frame-target [f s fx fy fz]
  "Ziel und Abstand des Rahmens. Ein Modell mit Abläufen rahmt der Hüllquader seiner Pose (FRAME-FILL je Bildseite; die
  Kugel der Engine umfasst alle Teile über alle Posen und stand die Figur klein ins Bild). Sonst gilt der nähere aus
  Hüllkugel (FRAME-FILL der kürzeren Bildseite) und Hüllquader der Datei: Beide umfassen alles Gezeigte; der Quader
  rahmt flache und lange Modelle enger, die Kugel runde. Ohne Knoten mit Netz (OBJ) bleibt die Kugel."
  (let [(cx cy cz r) (extent s)
        distance (frame-distance f r)
        posed (and s.nodes s.entity (model-bounds.posed-box s.entity s.nodes))
        box (or posed s.box)
        (tan-x tan-y) (frame-halves f)
        ;; Ohne Pose (ein Knoten fehlt im Gerüst) nicht die Ruhelage einer Figur: dann die Kugel. Ein Quader ohne
        ;; Ausdehnung hielte das Auge im Ziel: höchstens bis zum kleinsten Abstand des Zooms heran.
        boxed (and box (or posed (not s.nodes))
                   (math.max (* 0.02 r) (model-bounds.box-distance box fx fy fz (* FRAME-FILL tan-x) (* FRAME-FILL tan-y))))]
    (if (and boxed (or posed (< boxed distance)))
        (let [[bx by bz] (model-bounds.sphere-of box)] (values bx by bz boxed))
        (values cx cy cz distance))))

(fn frame-model [f]
  "Rahmt das Modell (beim Öffnen, Taste F und Pos1 wie „Auswahl rahmen“ und „Alles einpassen“): Ziel in die Mitte der
  Hüllkugel oder des Hüllquaders, Abstand aus ihrer Größe (frame-target); die Blickrichtung bleibt (beim ersten Öffnen
  eine Dreiviertelansicht)."
  (let [s (state f)
        record s.view-record]
    (when (and record record.camera)
      (let [(fx fy fz) (if record.camera.framed (cam.forward-of record)
                           (let [cp (math.cos s.pitch)]
                             (values (- (* cp (math.sin s.yaw))) (- (math.sin s.pitch)) (- (* cp (math.cos s.yaw))))))
            (cx cy cz distance) (frame-target f s fx fy fz)]
        (set record.camera.framed true)
        ;; Beide Punkte zuerst, dann einmal an die Bühne: einzeln (Ziel, dann Auge) stünden sie beim ersten Rahmen
        ;; kurz aufeinander, und die Engine wiese die Kamera ab („ungültige Kamera“).
        (let [e record.camera.eye g record.camera.target]
          (set (. g 1) cx) (set (. g 2) cy) (set (. g 3) cz)
          (set (. e 1) (- cx (* fx distance))) (set (. e 2) (- cy (* fy distance))) (set (. e 3) (- cz (* fz distance))))
        (apply-view record)
        true))))

(fn apply-camera [f]
  (let [s (state f)
        record s.view-record]
    (when (and record record.camera)
      (if record.camera.framed (apply-view record) (frame-model f)))))

(fn place-view [f]
  "Kasten des Bühnenbilds und die Zeichnung der Knochen über der Fläche des 3D-Bilds; ruht die Mitte, ist die Ansicht
  aus (kostet nichts)."
  (let [s (state f)
        (x y w h) (table.unpack (area-rect f))
        rest (resting? f)]
    (each [_ id (ipairs [s.image s.overlay])]
      (when (and id (engine.element? id))
        (engine.set-element-rect id x y w h)
        (engine.set-element-hidden id rest)))
    ;; Für das Achsenkreuz: eine neue Tabelle nur bei neuer Lage (es rechnet seine Ecke dann neu).
    (set s.axes-ui {:viewport s.image :viewport-rect [x y w h]})
    (preview-stage.set-visible s.preview (not rest))
    (apply-camera f)))

(fn project [f]
  "Ort der Bühne → Punkt der Oberfläche im Bild (für die Knochen)."
  (fn [x y z]
    (let [s (state f)
          camera s.camera]
      (when camera
        (preview-stage.project s.preview (area-rect f) camera.eye camera.target camera.fov x y z)))))

;;; Leiste des Reiters: Wahl des Bereichs wie die Register Model/Animation der Import-Einstellungen in Unity,
;;; dazu im Bereich Animationen der Schalter „Knochen“ (Unreal: Show › Bones, Blender: Überlagerung Knochen).

(local BAR-ITEMS [[:settings :app.model.area.settings :app.model.area.settings_hint]
                  [:clips :app.model.area.clips :app.model.area.clips_hint]
                  [:bones :app.model.bones :app.model.bones_hint]
                  ;; Die Animation ohne Nachbesserung („Original“), nur im Bereich Animationen.
                  [:original :app.model.original :app.model.original_hint]
                  ;; Wertkurven im Kurvenfenster statt der Zeitleiste (Unity: Dopesheet/Curves).
                  [:curves :app.model.curves_window :app.model.curves_window_hint]])

(fn remove-toolbar [s]
  (when (and s.toolbar (engine.element? s.toolbar.root))
    (engine.remove-element s.toolbar.root))
  (set s.toolbar nil))

(fn place-toolbar [f]
  (let [s (state f)
        bar s.toolbar]
    (when bar
      (let [(x y w h) (table.unpack (. (view-rects f) :toolbar))
            size (metrics.get :font-body)
            bh (metrics.get :button-height)
            top (+ y (math.floor (/ (- h bh) 2)))
            gap (metrics.get :gap)]
        (engine.set-element-rect bar.root x y w h)
        (var cx (+ x (metrics.get :padding)))
        (each [_ [id] (ipairs BAR-ITEMS)]
          (let [button (. bar.buttons id)
                bw (+ (engine.text-width button.text size (. f.fonts :body)) (* 2 (metrics.get :padding)))]
            ;; Der Schalter steht abgesetzt hinter der Wahl (Werkzeuge und Schalter getrennt wie in der Zeitleiste).
            (when (= id :bones) (set cx (+ cx gap)))
            (engine.set-element-rect button.root cx top bw bh)
            (engine.set-element-hidden button.root (and (or (= id :bones) (= id :original) (= id :curves)) (not= s.area :clips)))
            (set cx (+ cx bw gap))))))))

(fn build-toolbar [f]
  (let [s (state f)
        root (ui.build-under [:box {:style :toolbar :rect (. (view-rects f) :toolbar)}]
                             {:parent (. f.pane-ids :view) :ids {}})
        bar {:root root :buttons {}}]
    (ui.note-name root "model.bar")
    (each [_ [id label hint] (ipairs BAR-ITEMS)]
      (let [text (t label)
            button (basic.toggle {:parent root :rect [0 0 40 20] :text text :on-click "model-bar"
                                  :selected (if (= id :bones) s.bones (= id :original) (= s.clips-original true) (= id :curves) (= s.curves-window true)
                                                (= id s.area))})]
        ;; Eine Leistenrolle: flache Knöpfe; die Wahl Einstellungen/Animationen trägt :choice, Knochen ist ein Schalter.
        (window-bar.flat-style button)
        (when (and (not= id :bones) (not= id :original) (not= id :curves))
          (engine.set-element-style button.root (window.role-of :choice))
          (when (and button.label (engine.element? button.label))
            (engine.set-element-style button.label (window.role-of :choice))))
        (set button.model-bar id)
        (set button.text text)
        (basic.hint button (t hint) {:header text})
        (ui.note-name button.root (.. "model.bar." (tostring id)))
        (tset bar.buttons id button)))
    (set s.toolbar bar)
    (place-toolbar f)
    bar))

(fn clips-rects [f]
  (let [(lx ly lw lh) (engine.element-rect (. f.pane-ids :scene-tree))
        pad (metrics.get :padding)
        head frame-lib.PANE-HEAD]
    {:list [(+ lx pad) (+ ly head) (math.max 1 (- lw (* 2 pad))) (math.max 1 (- lh head pad))]
     :panel (inspector-rect f)
     :timeline (. (view-rects f) :timeline)}))

;;; Aufbau, Abbau, Nachziehen

(fn remove-inspector [s]
  (when s.inspector
    (editor-widgets.inspector-remove s.inspector)
    (set s.inspector nil)))

(fn remove-ui [f]
  (let [s (state f)]
    (when s.path-bar
      (iso-ui.remove s.path-bar)
      (set s.path-bar nil))
    ;; „Original“ endet mit dem Reiter (die Nachbesserungen gelten wieder), auch beim Wechsel zu einem anderen
    ;; Modellreiter: Der Zustand gilt für alle Modellreiter gemeinsam. leave baut die alte Bühne neu, solange s.model
    ;; sie nennt.
    ((. (require :editor_model_clip_edit) :leave) s)
    (clips-ui.remove s)
    (remove-toolbar s)
    (when (and s.entity (>= s.entity 0)) (engine.despawn s.entity))
    (set s.entity nil)
    (when (and s.grid (>= s.grid 0)) (engine.despawn s.grid))
    (set s.grid nil)
    (each [_ entity (ipairs (or s.parts []))] (engine.despawn entity))
    (set s.parts nil)
    (set s.bounds nil)
    (set s.box nil)
    (set s.nodes nil)
    (set s.reframe nil)
    (set s.grid-at nil)
    (set s.grid-reach nil)
    (set s.hidden-nodes nil)
    (each [_ id (ipairs [s.image s.overlay])]
      (when (and id (engine.element? id)) (engine.remove-element id)))
    (set s.image nil)
    (set s.overlay nil)
    (set s.preview (preview-stage.close s.preview))
    (set s.camera nil)
    ;; Ein Zug der Kamera endet mit dem Reiter (die Kamera selbst bleibt unter dem Pfad gemerkt).
    (set s.camera-drag nil)
    (when s.nav-restore (set s.nav s.nav-restore) (set s.nav-restore nil))
    (remove-inspector s)
    (set s.doc nil)
    (set s.model nil)
    (placeholder f (t :app.scene.no_selection))
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id false)))
    true))

(fn apply-document [f entry]
  "Den Stand des Dokuments am Modell; meldet, wenn etwas erst beim nächsten Laden gilt."
  (let [s (state f)]
    (when s.model
      ;; Die Meldung einmal, wenn der Stand vor dem Laden abzuweichen beginnt, nicht bei jeder Änderung.
      (let [pending (model-files.apply-live s.model entry.doc.data)]
        (when (and pending (not s.pending)) (message (t :app.model.on_next_load)))
        (set s.pending pending)))
    (set s.revision entry.doc.revision)))

(var build-settings-inspector nil)

;;; Was die Szene zeigt: Knoten, die der Szenenlader nie aufstellt (editor_model_bounds.read-nodes), fallen
;;; weg. Ohne Abläufe stehen die übrigen Knoten einzeln auf der Bühne wie in der Szene; mit Abläufen bleibt es beim einen
;;; Modell (Animationen und Knochen brauchen die eine Entity mit Gerüst), und die weggelassenen Knoten sind dort
;;; ausgeblendet (set-node-visible).

(fn bones-of [entity]
  "Kugel um die Knoten in der Ruhelage (Mitte x y z, halbe Diagonale) für ein Modell ohne Dreiecke, etwa eine
  Animationsbibliothek: Die Bühne rahmt dann ihre Knochen statt eines Punkts. nil ohne Knoten oder ohne Ausdehnung."
  (let [lo [math.huge math.huge math.huge]
        hi [(- math.huge) (- math.huge) (- math.huge)]]
    (each [_ node (ipairs (engine.model-nodes entity))]
      (let [p [(engine.node-position entity node.name)]]
        (when (. p 1)
          (for [i 1 3]
            (tset lo i (math.min (. lo i) (. p i)))
            (tset hi i (math.max (. hi i) (. p i)))))))
    (let [dx (- (. hi 1) (. lo 1)) dy (- (. hi 2) (. lo 2)) dz (- (. hi 3) (. lo 3))
          radius (if (<= (. lo 1) (. hi 1)) (* 0.5 (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))) 0)]
      (when (> radius 0)
        [(* 0.5 (+ (. lo 1) (. hi 1))) (* 0.5 (+ (. lo 2) (. hi 2))) (* 0.5 (+ (. lo 3) (. hi 3))) radius]))))

(fn spawn-parts [s shown]
  "Stellt die Knoten wie scenes.place auf die Bühne (Lage, Drehung, Streckung); das ganze Modell bleibt unsichtbar
  stehen (Bereich Animationen, Werte)."
  (set s.parts [])
  (each [_ node (ipairs shown)]
    (let [entity (and node.model (engine.spawn node.model))]
      (when (and entity (>= entity 0))
        (engine.set-position entity (. node.position 1) (. node.position 2) (. node.position 3))
        (engine.set-rotation entity (. node.rotation 1) (. node.rotation 2) (. node.rotation 3))
        (engine.set-scale entity 1)
        (engine.set-stretch entity (. node.scale 1) (. node.scale 2) (. node.scale 3))
        (preview-stage.add s.preview entity)
        (table.insert s.parts entity)))))

(fn place-ground [s box]
  "Gitter am Boden (y = 0 des Modells oder die Unterkante des Quaders box), Schritt nach der Größe; Tempo des Fliegens
  ebenso (in der Szene 4 m/s zwischen 0,5 und 40, das Rad ändert es mit gehaltener rechter Taste). Ersetzt ein
  vorhandenes Gitter."
  (when (and s.grid (>= s.grid 0)) (engine.despawn s.grid))
  (let [(cx cy cz r) (extent s)
        floor (grid.floor-height box [cx cy cz r])
        (entity reach) (grid.spawn cx floor cz r)]
    (set s.speed (* 1.5 r))
    (set s.speed-min (* 0.05 r))
    (set s.speed-max (* 20 r))
    (set s.grid entity)
    (set s.grid-reach reach)
    (set s.grid-at nil)
    (when s.grid
      (let [place (engine.slot s.grid)]
        (set s.grid-at [(. engine.position-x place) (. engine.position-y place) (. engine.position-z place)]))
      (preview-stage.add s.preview s.grid))))

(fn build-ui [f]
  (let [s (state f)
        entry (active-entry f)]
    (when s.doc (remove-ui f))
    (set s.doc entry.doc)
    (set s.code code-version)
    (set s.at entry.doc.at)
    (set s.model (model-of (session-lib.path entry)))
    ;; Kamera je Reiter: gemerkt unter dem Pfad der .model (Reiterwechsel, Bereichswechsel, F5), nie im Dokument.
    (let [path (session-lib.path entry)]
      (when (not (. s.cameras path))
        (tset s.cameras path {:eye [0 0 0] :target [0 0 -1] :fov FOV :framed false}))
      ;; Neu je Bau (nicht je Schritt): Nach F5 tragen die Felder die Funktionen des neuen Moduls.
      (set s.view-record {:standalone true :owner s :apply-camera apply-view :axis-distance axis-distance
                          :camera (. s.cameras path)})
      (set s.camera s.view-record.camera))
    (set s.preview (preview-stage.open STAGE))
    ;; Das Schlüssellicht ist die Sonne der Bühne; sie folgt der Gierung der Ansicht und reicht für jede Modellgröße.
    (preview-stage.set-environment s.preview :studio)
    (let [id (. f.ids "view.text")]
      (when id (engine.set-element-hidden id true)))
    (let [(x y w h) (table.unpack (area-rect f))
          parent (. f.pane-ids :view)]
      (set s.image (ui.build-under [:box {:rect [x y w h] :pointer {:ignore true} :view (and s.preview s.preview.view)}]
                                   {:parent parent :ids {}}))
      ;; Die Zeichnung über dem Bild (Knochen) nimmt den Zeiger wie das 3D-Element der Szene: Über ihr wirken Kreisen,
      ;; Verschieben, Rad und Fliegen. Eine Zeichnung, kein Kasten: Sie malt keine Fläche (ui_lint, „Fläche“).
      (set s.overlay (ui.build-under [:drawing {:rect [x y w h] :pointer {:hit true}}] {:parent parent :ids {}})))
    (when s.model
      (set s.entity (engine.spawn s.model))
      (when (and s.entity (>= s.entity 0))
        (preview-stage.add s.preview s.entity)
        (engine.set-position s.entity 0 0 0)
        ;; Nur für ein geladenes Netz (eine reine Ablaufquelle ohne Dreiecke steht als Ersatzwürfel da und hat keine
        ;; Knoten mit Netz). Die Knoten liest scene-nodes ohne Zeile „Szene geladen“.
        (let [animated (> (or (engine.animation-count s.entity) 0) 0)
              (all hidden) (when (engine.model-valid? s.model) (model-bounds.read-nodes s.model))
              ;; Mit Abläufen blendet set-node-visible den ganzen Unterbaum aus; der zählt dann auch nicht.
              shown (if (and animated hidden) (model-bounds.without-below all hidden) all)]
          (set s.hidden-nodes (and hidden (model-bounds.hidden-text hidden)))
          ;; Hüllquader der gezeigten Knoten in der Lage der Datei; bei Modellen mit Abläufen rechnet der Rahmen ihn je
          ;; Pose neu (s.nodes, drive-camera rahmt nach dem ersten Schritt noch einmal, mit Boden und Gitter).
          (set s.box (model-bounds.rest-box shown))
          (set s.nodes (and animated s.box shown))
          (set s.reframe (and s.nodes (not (and s.view-record s.view-record.camera.framed)) true))
          (when hidden
            (if animated
                ;; F: Flächenknoten und Fernfassungen einer glb mit Abläufen ausblenden, nur an dieser Entity (starre
                ;; Teile; Teile mit Haut über Knochen blendet die Engine so nicht aus, Themendatei, Grenzen).
                (each [_ name (ipairs hidden.nodes)] (engine.set-node-visible s.entity name false))
                (do (engine.set-visible s.entity false)
                    (spawn-parts s shown)))
            ;; Mit Abläufen umfasst die Hüllkugel der Engine alle Teile über alle Posen, auch die ausgeblendeten.
            (set s.bounds (and s.box (model-bounds.sphere-of s.box)))
            (message s.hidden-nodes)))
        ;; Eine Ablaufquelle ohne Dreiecke ist ein Modell ohne Teile und zeigt nur ihre Knochen, gerahmt um die Knoten
        ;; der Ruhelage (bones-of).
        (when (and (not s.bounds) (not (engine.model-extent s.model)))
          (set s.bounds (bones-of s.entity)))
        (place-ground s s.box)))
    (when (not s.model) (message (t :app.model.no_model {:path (session-lib.path entry)})))
    (place-view f)
    (placeholder f nil)
    ;; Der Modellreiter ist ein Isoliermodus ohne Ausstieg: dieselbe Pfadleiste wie beim Isolieren von Hand, aber
    ;; ohne „Fertig“/Kontextschalter; hinaus führt allein der Zurück-Pfeil im Kopf des Inspektors.
    (when (return-path? f)
      (set s.path-bar (iso-ui.place-display s.path-bar (. f.pane-ids :view) (path-rect f)
                                            [(t :app.scene.iso_scene) (or s.return-name (session-lib.path entry))]
                                            (. f.fonts :body))))
    (build-toolbar f)
    (if (= s.area :clips)
        (clips-ui.build f s (clips-rects f) {:stage ORIGIN :doc entry.doc :overlay s.overlay :project (project f)
                                              :on-back (when (return-path? f) "model-back")})
        (build-settings-inspector f entry))
    (apply-document f entry)
    true))

(set build-settings-inspector (fn [f entry]
  (let [s (state f)]
    (set s.inspector (editor-widgets.inspector {:parent (. f.pane-ids :inspector) :rect (inspector-rect f)
                                                :doc entry.doc :unit "model" :scheme inspector-scheme
                                                ;; Echte Vorgaben im Schema.
                                                :reset-to-default true
                                                :font (. f.fonts :body) :size (metrics.get :font-body)
                                                :collapsed s.collapsed :area [f.width f.height]
                                                :on-tool "model-tool"
                                                :header-tools
                                                (fn [component _unit]
                                                  (if (clips-head? component)
                                                      [{:id :source :symbol "plus" :place :header :hint (t :app.model.clips.add)}]
                                                      (source-of component)
                                                      [{:id :source-remove :symbol "delete" :place :header
                                                        :hint (t :app.model.clips.remove)}]
                                                      []))
                                                :on-back (when (return-path? f) "model-back")})))))

(fn place [f]
  (let [s (state f)]
    (when s.doc
      (place-view f)
      (when (return-path? f)
        (set s.path-bar (iso-ui.place-display s.path-bar (. f.pane-ids :view) (path-rect f)
                                              [(t :app.scene.iso_scene) (or s.return-name (session-lib.path (active-entry f)))]
                                              (. f.fonts :body))))
      (place-toolbar f)
      (clips-ui.place f s (clips-rects f))
      (when (and s.inspector (= false (editor-widgets.set-rect s.inspector (inspector-rect f))))
        (remove-inspector s)
        (build-ui f))))
  true)

(fn set-area [f area]
  "Wechselt den Bereich des Reiters (:settings, :clips) und baut Bühne, Inspektor und Zeitleiste neu."
  (let [s (state f)]
    (when (not= s.area area)
      (when (= s.area :clips) ((. (require :editor_model_clip_edit) :leave) s))
      (set s.area area)
      ;; Neu gebaut wird im nächsten sync (nicht hier im Rückruf): Ein Wechsel des Dokuments räumt dort zuerst die
      ;; Szene ab, deren Abbau sonst den Platzhalter über die schon gebaute Bühne legte.
      (set s.code nil))
    true))

(fn leave [f]
  (let [s (state f)]
    (when (and s.doc (not (active-entry f)))
      (remove-ui f))))

(fn sync [f]
  (let [s (state f) entry (active-entry f)]
    (when entry
      (if (or (not= s.doc entry.doc) (not= s.code code-version))
          (build-ui f)
          (when (not= s.revision entry.doc.revision)
            (apply-document f entry)))))
  true)

(var saved nil)

;;; Kamera: dieselbe Bedienung wie die 3D-Ansicht der Szene (editor_scene.camera-input, Achsenkreuz, Einzeltasten)

(fn over-image [f s]
  "Ob der Zeiger über dem Bild der Bühne steht; dann sein Ort in Einheiten der Zeichenfläche (wie over-viewport der
  Szene: Treffer mit dem Zeiger in dp auf der Zeichnung über dem Bild; das Achsenkreuz darunter ist durchlässig)."
  (when (and s.overlay (engine.element? s.overlay) (not (engine.element-hidden? s.overlay)))
    (let [scale (math.max (engine.ui-scale) 1e-6)
          (px py) (engine.mouse-position)]
      (when (= (engine.ui-hit nil (/ px scale) (/ py scale)) s.overlay)
        (let [(mx my) (engine.mouse-canvas)]
          (values true mx my))))))

(fn view-command [f id]
  "Befehle der Szenenansicht, die für ein einzelnes Modell Sinn haben: F (Auswahl rahmen) und Pos1 (Alles einpassen)
  rahmen das Modell, Ziffernblock und die Köpfe des Achsenkreuzes stellen die Ansichten Vorne bis Unten."
  (let [s (state f)
        view (scene-ui.view-spec id)]
    (if (or (= id "scene.focus") (= id "view.fit-all")) (frame-model f)
        view (scene-ui.set-view f (. view 3) (. view 4) s.view-record)
        nil)))

(fn drive-camera [f s]
  "Je Schritt bei gezeigter Bühne: Achsenkreuz, Kamerabedienung, Einzeltasten; derselbe Ablauf wie editor_scene.step."
  (let [record s.view-record]
    (when (and record record.camera s.preview (not (resting? f)))
      ;; Ein Modell mit Abläufen steht erst nach dem ersten Schritt in seiner Pose: Beim ersten Öffnen rahmt der Reiter
      ;; dann noch einmal mit dem Quader dieser Pose (vorher die Lage der Datei, bei walker.glb liegend).
      (when s.reframe
        (set s.reframe nil)
        ;; Boden, Gitter und (ohne die ausgeblendeten Knoten) die Hüllkugel ebenfalls aus der Pose (sonst
        ;; stünde der Boden unter der liegenden Ruhelage).
        (let [posed (model-bounds.posed-box s.entity s.nodes)]
          (when posed
            (when s.hidden-nodes (set s.bounds (model-bounds.sphere-of posed)))
            (place-ground s posed)))
        (frame-model f))
      (let [(over mx my) (over-image f s)
            free (and (not s.camera-drag) (not (engine.mouse-down? :right)) (not (engine.mouse-down? :middle)))
            pressed (or (engine.mouse-pressed? :left) (engine.mouse-pressed? :middle) (engine.mouse-pressed? :right))]
        ;; Ein Druck ins Bild beendet die Eingabe in einem Feld (wie editor_scene.step); sonst blieben F,
        ;; Pos1 und Ziffernblock wirkungslos, und WASD beim Fliegen landete im Suchfeld. Die Zeichnung über dem Bild ist
        ;; kein Fokusziel und nimmt ihn selbst nicht.
        (when (and over pressed (engine.focused-element)) (engine.release-focus))
        (let [command (axes-ui.scene-step s record s.axes-ui (. f.fonts :heading) (if over true false) free
                                          (nav-ui.sensitivity f))]
          (when command (view-command f command)))
        (scene-ui.camera-input f record s over mx my nav-ui.recenter-orbit (nav-ui.sensitivity f))
        (let [id ((. (require :editor_scene_keys) :plain-key) s)]
          (when id (view-command f id)))
        (axes-ui.finish s record)))))

(fn step [f]
  "Änderungen des Inspektors in die Aktionsliste (wie im Materialeditor)."
  (let [s (state f) entry (active-entry f)]
    (when (and entry s.doc)
      ;; Der Abbau einer Szene zeigt den Platzhalter der Ansicht („Keine Szene geöffnet“), auch nach dem Bau der
      ;; Bühne (Doppelklick im Projektbrowser wechselt das Dokument mitten im Schritt); über der Bühne bleibt er aus.
      (let [id (. f.ids "view.text")]
        (when (and id (not (engine.element-hidden? id))) (engine.set-element-hidden id true)))
      (drive-camera f s)
      (clips-ui.step f s))
    ;; Nachbesserungen gelten auch, wenn der Bereich Animationen nicht vorn ist (Rückgängig aus einem
    ;; anderen Reiter); mit gebautem Bereich tut es clips-ui.step.
    (when (not (and entry s.doc s.clips)) ((. (require :editor_model_clip_edit) :step) f s))
    (when entry
      (when (and s.at (< s.at entry.doc.at) (not entry.doc.group))
        (session-lib.note-change f.session entry s.at))
      (when (not entry.doc.group) (set s.at entry.doc.at))
      ;; Nach dem Speichern liest das nächste Laden des Modells die Datei neu.
      (when (not= s.saved entry.doc.saved-revision)
        (set s.saved entry.doc.saved-revision)
        (saved (session-lib.path entry)))))
  true)

(fn open [f model unit area]
  "Öffnet die Einstellungen eines Modells (assets/models/kiste.glb#Deckel → assets/models/kiste.model): die Datei, wenn
  es sie gibt, sonst ein neues Dokument, das erst beim Speichern zur Datei wird. Der Reiter kommt jedes Mal nach vorn
  (auch wenn er schon offen oder geschlossen war). Der Zurück-Pfeil im Inspektor führt zu dem Reiter, aus dem die
  Einstellungen geöffnet wurden; unit ist der Name für die Pfadleiste (die Entity, sonst das Modell)."
  (let [file (or (model:match "^(.-)#") model)
        path (mt.settings-path file)
        current (and f.session (session-lib.active f.session))
        from (and current (not= current.doc.format :model) (session-lib.path current))]
    (if (not f.session) (values nil (t :app.frame.no_session))
        (let [(entry cause) (session-lib.open-new f.session path "model 1\n" :model)]
          (if entry
              (do (when from
                    (tset (state f) :return-path from)
                    (tset (state f) :return-name (or unit file)))
                  ;; Der Doppelklick auf eine glb öffnet den Bereich Animationen, die Einstellungen am Kopf der
                  ;; Komponente den Bereich Einstellungen; ein offener Reiter wechselt dorthin.
                  (set-area f (or area :settings))
                  (message (t :app.model.opened {:path path}))
                  entry)
              (values nil cause))))))

(set saved (fn [path]
  "Nach dem Speichern einer Modelldatei: Das nächste Laden des Modells liest sie neu."
  (let [stem (path:match "^(.*)%.model$")]
    (when stem
      (each [_ extension (ipairs MODEL-EXTENSIONS)]
        (model-files.forget (.. stem extension)))))))

;;; Ablaufquellen: „+ Quelle …“ öffnet die Dateiwahl der Modelle; die Wahl schreibt eine Zeile clips.

(fn clip-file? [path]
  (let [lower (string.lower (tostring (or path "")))]
    (or (= (lower:sub -4) ".glb") (= (lower:sub -5) ".gltf"))))

(fn open-source-pick [f]
  (let [s (state f)
        items (icollect [_ item (ipairs (pick.asset-items :model))]
                (when (clip-file? item.id) item))]
    (if (= (length items) 0)
        (message (t :app.model.clips.no_files))
        (let [(mx my) (engine.mouse-canvas)]
          (set s.source-menu
               (search-menu.open {:rect [mx my 0 0] :area [f.width f.height] :items items :symbols true :band-under true
                                  :font (. f.fonts :body) :size (metrics.get :font-body)
                                  :placeholder (t :app.model.clips.chooser)
                                  :on-action "model-source-chosen"}))))))

(fn add-source [f path]
  "Eine Ablaufquelle als Zeile clips; ein Schritt der Geschichte, danach wird die Bühne neu gebaut."
  (let [entry (active-entry f)]
    (when (and entry path)
      (let [(units reason) (session-lib.run f.session entry {:do :add-clips :from path})]
        (if units
            (do (build-ui f) (message (t :app.model.clips.added {:path path})))
            (message (t :app.model.rejected {:cause (tostring reason)})))))))

(fn remove-source [f component]
  "Nimmt die Zeile einer Ablaufquelle heraus (Zurücksetzen am Kopf der Quelle), ein Schritt der Geschichte."
  (let [entry (active-entry f) from (source-of component)]
    (when (and entry from)
      (let [(units reason) (session-lib.run f.session entry {:do :reset-clips-field :from from :field "on"})]
        (if units
            (do (build-ui f) (message (t :app.model.clips.removed {:path from})))
            (message (t :app.model.rejected {:cause (tostring reason)})))))))

(fn install-callbacks [callbacks frame-state]
  (set frame-fn frame-state)
  ;; Der Szeneneditor (Kopf der Komponente model, Doppelklick auf eine Zeile import) öffnet über diesen Namen.
  (tset callbacks "model-settings" (fn [model unit] (open (frame) model unit)))
  (tset callbacks "model-back" (fn [_record _action] (back (frame))))
  ;; „+ Quelle …“ und Quelle entfernen im Kopf des Inspektors, Dateiwahl der Modelle.
  (tset callbacks "model-tool"
        (fn [_record id component _unit]
          (if (= id :source)
              (open-source-pick (frame))
              (= id :source-remove)
              (remove-source (frame) component))))
  (tset callbacks "model-source-chosen" (fn [id _entry] (add-source (frame) id)))
  ;; Doppelklick auf eine glb im Projektbrowser, Leiste des Reiters, Liste, Zeitleiste.
  (tset callbacks "project-model" (fn [path] (open (frame) path nil :clips)))
  (tset callbacks "model-bar"
        (fn [button _action]
          (let [f (frame) s (state f) id (and button button.model-bar)]
            (if (= id :bones)
                (clips-ui.set-bones s (basic.selected? button))
                (= id :original)
                (clips-ui.set-original f s (basic.selected? button))
                (= id :curves)
                (clips-ui.set-curves f s (basic.selected? button))
                id
                (do
                  ;; Eine Wahl bleibt gewählt (ein zweiter Klick nimmt sie nicht zurück).
                  (basic.set-selected button true)
                  (set-area f id))))))
  (tset callbacks "model-animation-choice"
        (fn [_tree _index node _mods] (let [f (frame)] (clips-ui.pick-clip f (state f) node (clips-rects f)))))
  ;; Kurvenfenster der Wertkurven.
  (tset callbacks "model-curves-drag" (fn [_record data] (clips-ui.on-curve-move (state (frame)) data)))
  (tset callbacks "model-curves-delete" (fn [_record data] (clips-ui.on-curve-delete (state (frame)) data)))
  (tset callbacks "model-curves-new" (fn [_record data] (clips-ui.on-curve-add (state (frame)) data)))
  ;; Leiste und Griffe im Kurvenfenster.
  (tset callbacks "model-curves-tangent" (fn [_record data] (clips-ui.on-curve-tangent (state (frame)) data)))
  (tset callbacks "model-curves-ease" (fn [_record data] (clips-ui.on-curve-ease (state (frame)) data)))
  (tset callbacks "model-animation-time" (fn [_record data] (clips-ui.on-scrub (state (frame)) data)))
  (tset callbacks "model-animation-track" (fn [_record data] (clips-ui.on-track (state (frame)) data)))
  ;; Griffe der Zeitleiste, Ereignisse als Marken, Werkzeuge im Inspektor des Ablaufs.
  (tset callbacks "model-animation-range" (fn [_record data] (clips-ui.on-range (state (frame)) data)))
  (tset callbacks "model-animation-event" (fn [_record data] (clips-ui.on-marker (state (frame)) data)))
  ;; Rauten des Versatzes gezogen oder gelöscht.
  (tset callbacks "model-animation-key" (fn [_record data] (clips-ui.on-key-move (state (frame)) data)))
  (tset callbacks "model-animation-key-delete" (fn [_record data] (clips-ui.on-key-delete (state (frame)) data)))
  ;; Auswahl einer Raute (Kurve oder Versatz): Marke und Inspektor folgen.
  (tset callbacks "model-animation-selection" (fn [_record data] (clips-ui.on-select (state (frame)) data)))
  (tset callbacks "model-animation-tool"
        (fn [_record id component _unit] (clips-ui.on-tool (state (frame)) id component)))
  ;; Rechtsklick in der Liste der Animationen („Gespiegelt ableiten“) und die Wahl im Menü.
  (tset callbacks "model-animation-context"
        (fn [_tree _index node point] (let [f (frame)] (clips-ui.open-context f (state f) node point))))
  (tset callbacks "model-animation-menu"
        (fn [id _entry] (let [f (frame)] (clips-ui.on-menu f (state f) id))))
  callbacks)

(fn save-companions [f entry save-entry]
  "Strg+S im Reiter des Modells speichert die geänderten .clips der Animationen mit (sie haben keinen Reiter)."
  (if (and entry (= entry.doc.format :model))
      ((. (require :editor_model_clip_edit) :save-companions) f (state f) save-entry)
      true))

(fn label-keys []
  "Die Sprachschlüssel, die dieses Modul zusammensetzt (für die Prüfung auf fehlende Schlüssel)."
  (let [keys []]
    (each [_ spec (ipairs mt.lines)]
      (when (not spec.repeat)
        (table.insert keys (.. "app.model." spec.name))
        (table.insert keys (.. "app.model." spec.name "_hint"))
        (each [_ field (ipairs spec.fields)] (table.insert keys (.. "app.model." spec.name "." field.name)))))
    keys))

{: save-companions : install-callbacks : leave : sync : step : place : open : back : saved : model-of : state
 : open-source-pick : add-source : remove-source : set-area : view-rects : frame-model : label-keys}
