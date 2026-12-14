;; Bereich „Animationen“ im Reiter des Modells (Ansehen; Nachbessern in editor_model_clip_edit). Links die Liste der
;; Animationen nach Quellen (eigene der glb, dann je Zeile clips der .model), in der Mitte die Bühne des Reiters mit der
;; Figur, darunter die Zeitleiste (ui_widgets_timeline, nur ansehen) mit Transport und Bild für Bild, je bewegtem Knoten
;; eine Spur mit seinen Schlüsseln; rechts Angaben zur Animation und die Werte des gewählten Knotens (Lage, Drehung,
;; Größe zur Zeit der Marke). Die Wiedergabe gehört der Zeitleiste: Sie meldet jede Marke über :on-scrub, die Figur auf
;; der Bühne folgt mit Tempo 0 und set-animation-time (Ziehen, Sprung, Abspielen gleich). Knochen im Bild sind Strecken
;; zwischen den Knoten (node-position, über die Kamera der Bühne auf eine Zeichnung über dem Bild gebracht: Linien der
;; Welt treffen eine Bühne nicht), ein- und ausblendbar.
;;
;; Vergleich: Blender (Action Editor: Kanäle je Knochen mit Schlüsseln, Abspielen unten), Unity (Animation-Fenster:
;; Eigenschaften je Knochen mit Schlüsseln, Bild für Bild neben Abspielen), Unreal (Animation Sequence Editor: Bühne mit
;; Knochen, Zeitleiste darunter, Details rechts), Godot (Erweiterte Import-Einstellungen: Animationen im Baum links).
;;
;;   (local clips (require :editor_model_clips))
;;   (clips.build f s rects)  (clips.place f s rects)  (clips.remove s)  (clips.step f s)
;;
;; Nachbessern (Griffe, Ereignisse, Inspektor mit Erbe, Neubau nach jedem Befehl, „Original“):
;; editor_model_clip_edit.fnl.
(local engine (require :engine))
(local ui (require :ui))
(local basic (require :ui_widgets_basic))
(local metrics (require :ui_metrics))
(local data-tree (require :ui_widgets_data_tree))
(local timeline (require :ui_widgets_timeline))
(local curves-w (require :ui_widgets_curves))
(local mt (require :model_text))
(local ct (require :clip_text))
(local edit (require :editor_model_clip_edit))
(local menus (require :ui_widgets_menus))
(local {:callbacks app-callbacks} (require :editor_app_state))
(local {: t} (require :lang))

;; Bildraten, die eine glb aus Blender, Maya oder 3ds Max üblicherweise trägt; die erste, auf deren Bilder alle Schlüssel
;; fallen, gilt für die Zeitleiste (Bild für Bild trifft dann die Schlüssel), sonst 30.
(local FPS-CHOICES [24 25 30 48 50 60 120])
(local FPS-DEFAULT 30)
;; Knochen im Bild (linear): bernsteinfarben wie der Akzent, der gewählte Knoten hell.
(local BONE-COLOR [1.0 0.55 0.12])
(local PICKED-COLOR [0.9 0.95 1.0])
(local JOINT-SIZE 5)
;; Weg der Wurzel am Boden (Blau der Palette, damit er sich von den Knochen abhebt), Stützstellen und Länge des
;; Richtungsstrichs bei turn=y (Meter).
(local PATH-COLOR [0.21 0.52 0.89])
(local PATH-STEPS 48)
(local PATH-TICK 0.15)
(local BONE-WIDTH 2)

;;; Daten aus der Engine

(fn clip-list [entity]
  "Die Animationen der Entity in der Reihenfolge der Engine (eigene zuerst, dann je Quelle): Nummer, Name, Quelle."
  (let [out []]
    (for [index 1 (or (and entity (engine.animation-count entity)) 0)]
      (table.insert out {: index :name (or (engine.animation-name entity index) (tostring index))
                         :source (engine.animation-source entity index)
                         :duration (engine.animation-duration entity index)}))
    out))

(fn file-name [path] (or (and path (path:match "([^/]+)$")) path))

(fn stem-of [path]
  (let [name (file-name path)]
    (or (and name (name:match "^(.*)%.[^.]*$")) name)))

(fn source-paths [doc]
  "Quellenname (Dateiname ohne Endung, wie animation-source) → Pfad aus den Zeilen clips der .model."
  (let [out {}]
    (each [_ source (ipairs (or (and doc doc.data (mt.clip-sources doc.data)) []))]
      (tset out (stem-of source.from) source.from))
    out))

(fn derived-bases [file s]
  "Abgeleitete Abläufe der <file>.clips (Name → Ablauf der glb, aus dem er entsteht); leer ohne Datei. Ist
  das Dokument der .clips im Editor offen, gilt sein Stand (ein ungespeicherter „Gespiegelt ableiten“ steht sofort
  eingerückt)."
  (let [out {}
        path (ct.clips-path file)
        open (and s (edit.open-data s (and file (or (file:match "^(.-)#") file))))
        found (and (not open) path (engine.asset-file path))
        handle (and found (io.open found "rb"))
        text (when handle (let [content (handle:read "*a")] (handle:close) content))
        document (or open (and text (ct.read-text text path)))]
    (when document
      (each [_ edit (ipairs (ct.edits document))]
        (when edit.derived (tset out edit.name edit.base))))
    out))

(fn tree-nodes [clips model doc s]
  "Knoten der Liste: je Quelle eine Zeile (eigene unter dem Namen der glb), darunter ihre Animationen; abgeleitete
  Animationen (source= in der .clips der Quelle) eingerückt unter der, aus der sie entstehen."
  (let [nodes []
        paths (source-paths doc)
        bases {}]
    (fn short [clip] (if clip.source (or (clip.name:match "^[^/]*/(.*)$") clip.name) clip.name))
    (fn bases-of [key]
      (when (= (. bases key) nil)
        (tset bases key (derived-bases (if (= key "") model (. paths key)) s)))
      (. bases key))
    (fn entry [clip depth]
      {:id (.. "clip:" clip.index) :depth depth :symbol "play" :clip clip.index :label (short clip)})
    (var group false)
    (each [_ clip (ipairs clips)]
      (let [key (or clip.source "")
            derived (bases-of key)]
        (when (not= key group)
          (set group key)
          (table.insert nodes {:id (.. "source:" key) :depth 0 :expanded true :symbol "file"
                               :label (if (= key "") (or (file-name model) "?")
                                          (or (file-name (. paths key)) key))}))
        (when (not (. derived (short clip)))
          (let [children (icollect [_ other (ipairs clips)]
                           (when (and (= (or other.source "") key) (= (. derived (short other)) (short clip))) other))
                node (entry clip 1)]
            (when (> (length children) 0) (set node.expanded true))
            (table.insert nodes node)
            (each [_ child (ipairs children)] (table.insert nodes (entry child 2)))))))
    nodes))

(fn fits-rate? [keys rate]
  (accumulate [ok true _ list (ipairs keys) &until (not ok)]
    (accumulate [inner true _ time (ipairs list) &until (not inner)]
      (< (math.abs (- (* time rate) (math.floor (+ (* time rate) 0.5)))) 0.01))))

(fn rate-of [keys]
  (or (accumulate [found nil _ rate (ipairs FPS-CHOICES) &until found]
        (when (fits-rate? keys rate) rate))
      FPS-DEFAULT))

(fn clip-tracks [entity clip nodes]
  "Je Knoten mit Schlüsseln in der Animation eine Spur (Kennung und Name: der Knotenname, Reihenfolge des Gerüsts)."
  (let [tracks []
        lists []]
    (each [index node (ipairs nodes)]
      (let [keys (engine.animation-node-keys entity clip (- index 1))]
        (when (> (length keys) 0)
          (table.insert lists keys)
          (table.insert tracks {:id (.. "node:" index) :name node.name :keys keys :node index}))))
    (values tracks (rate-of lists))))

;;; Werte eines Knotens: lokale Lage gegen den Elternknoten (Wurzel: gegen die Entity), wie Blender, Unity und Unreal

(fn matrix-of [entity name]
  "Die Matrix des Knotens in der Welt als Liste von 16 Zahlen (spaltenweise), nil ohne Knoten."
  (when (engine.node-position entity name)
    (let [matrix engine.node-values]
      (fcollect [i 0 15] (. matrix i)))))

(fn inverse-affine [m]
  "Umkehrung einer affinen 4×4-Matrix (spaltenweise, ab 1)."
  (let [a (. m 1) b (. m 5) c (. m 9)
        d (. m 2) e (. m 6) f (. m 10)
        g (. m 3) h (. m 7) i (. m 11)
        co1 (- (* e i) (* f h)) co2 (- (* f g) (* d i)) co3 (- (* d h) (* e g))
        det (+ (* a co1) (* b co2) (* c co3))
        s (if (> (math.abs det) 1e-12) (/ 1 det) 0)
        r11 (* s co1) r12 (* s (- (* c h) (* b i))) r13 (* s (- (* b f) (* c e)))
        r21 (* s co2) r22 (* s (- (* a i) (* c g))) r23 (* s (- (* c d) (* a f)))
        r31 (* s co3) r32 (* s (- (* b g) (* a h))) r33 (* s (- (* a e) (* b d)))
        tx (. m 13) ty (. m 14) tz (. m 15)]
    [r11 r21 r31 0 r12 r22 r32 0 r13 r23 r33 0
     (- (+ (* r11 tx) (* r12 ty) (* r13 tz))) (- (+ (* r21 tx) (* r22 ty) (* r23 tz)))
     (- (+ (* r31 tx) (* r32 ty) (* r33 tz))) 1]))

(fn multiply [p q]
  (fcollect [k 0 15]
    (let [col (math.floor (/ k 4)) row (% k 4)]
      (var sum 0)
      (for [n 0 3]
        (set sum (+ sum (* (. p (+ (* n 4) row 1)) (. q (+ (* col 4) n 1))))))
      sum)))

(fn decompose [m]
  "Lage, Drehung (Grad, Euler XYZ wie Blender) und Größe einer affinen Matrix."
  (let [sx (math.sqrt (+ (^ (. m 1) 2) (^ (. m 2) 2) (^ (. m 3) 2)))
        sy (math.sqrt (+ (^ (. m 5) 2) (^ (. m 6) 2) (^ (. m 7) 2)))
        sz (math.sqrt (+ (^ (. m 9) 2) (^ (. m 10) 2) (^ (. m 11) 2)))
        r00 (/ (. m 1) (math.max sx 1e-12)) r10 (/ (. m 2) (math.max sx 1e-12)) r20 (/ (. m 3) (math.max sx 1e-12))
        r21 (/ (. m 7) (math.max sy 1e-12)) r22 (/ (. m 11) (math.max sz 1e-12))
        r01 (/ (. m 5) (math.max sy 1e-12)) r11 (/ (. m 6) (math.max sy 1e-12))
        ry (math.asin (math.max -1 (math.min 1 (- r20))))
        (rx rz) (if (< (math.abs r20) 0.99999)
                    (values (math.atan2 r21 r22) (math.atan2 r10 r00))
                    (values (math.atan2 (- r01) r11) 0))]
    {:position [(. m 13) (. m 14) (. m 15)]
     :rotation [(math.deg rx) (math.deg ry) (math.deg rz)]
     :scale [sx sy sz]}))

(fn node-values [s index]
  "Lokale Werte des Knotens (Nummer in der Liste der Knoten ab 1) zur jetzigen Pose, nil ohne."
  (let [node (. s.nodes index)
        own (and node (matrix-of s.entity node.name))]
    (when own
      (let [parent (and node.parent (. s.nodes node.parent))
            base (if parent (matrix-of s.entity parent.name)
                     [1 0 0 0 0 1 0 0 0 0 1 0 (. s.stage 1) (. s.stage 2) (. s.stage 3) 1])]
        (decompose (multiply (inverse-affine (or base own)) own))))))

;;; Oberfläche

(fn number-text [value digits]
  (let [text (string.format (.. "%." (or digits 3) "f") value)]
    ;; „-0.000“ ist dasselbe wie 0.
    (if (= (pick-values 1 (text:gsub "[-0.]" "")) "") (pick-values 1 (text:gsub "^-" "")) text)))

(fn remove-element [id]
  (when (and id (engine.element? id)) (engine.remove-element id)))

(fn panel-rows [c]
  "Zeilen des rechten Bereichs: Angaben zur Animation, dann die Werte des gewählten Knotens oder ein Hinweis."
  (do
    [[:source (t :app.model.clip.source)] [:duration (t :app.model.clip.duration)]
     [:tracks (t :app.model.clip.tracks)] [:time (t :app.model.clip.time)]
     [:node nil] [:position (t :app.model.node.position)] [:rotation (t :app.model.node.rotation)]
     [:scale (t :app.model.node.scale)] [:hint nil]]))

(fn build-panel [f c rect on-back]
  "Rechter Bereich: Kopf mit Zurück-Pfeil (wie der Inspektor des Reiters) und Titel, darunter Zeilen Name/Wert."
  (let [parent (. f.pane-ids :inspector)
        root (ui.build-under [:free {:id "model.animation" :rect rect}] {:parent parent :ids {}})
        font (. f.fonts :body)
        panel {:root root :rows {} :texts {}}]
    (when on-back
      (set panel.back (basic.button {:parent root :rect [0 0 1 1] :text "" :symbol "arrow-left"
                                     :symbol-size (metrics.get :icon-size-small) :on-click on-back}))
      (ui.note-name panel.back.root "model.back")
      (basic.hint panel.back (t :w.editor.back) {:header (t :w.editor.back)}))
    (set panel.title (basic.label {:parent root :rect [0 0 1 1] :text "" :role :heading :elide true :font font
                                   :size (metrics.get :font-heading)}))
    (each [_ [key label] (ipairs (panel-rows c))]
      (let [row {}]
        (when label
          (set row.label (basic.label {:parent root :rect [0 0 1 1] :text label :role :dim :elide true :font font
                                       :size (metrics.get :font-body)})))
        (set row.values
             (if (or (= key :position) (= key :rotation) (= key :scale))
                 (fcollect [_ 1 3]
                   (basic.label {:parent root :rect [0 0 1 1] :text "" :align :right :font font
                                 :size (metrics.get :font-body)}))
                 [(basic.label {:parent root :rect [0 0 1 1] :text "" :elide (not= key :hint) :wrap (= key :hint)
                                :role (if (= key :node) :heading (= key :hint) :dim nil) :font font
                                :size (metrics.get :font-body)})]))
        (tset panel.rows key row)))
    panel))

(fn place-panel [panel rect]
  (let [(x y w h) (table.unpack rect)
        title-h (metrics.get :title-height)
        row-h (metrics.get :row-height)
        button (metrics.get :inspector-reset-width)
        gap (metrics.get :gap)
        label-w (math.min 96 (math.floor (* 0.34 w)))
        back-w (if panel.back (+ button (metrics.get :gap-small)) 0)]
    (engine.set-element-rect panel.root x y w h)
    (when panel.back
      (basic.set-rect panel.back x (+ y (math.floor (/ (- title-h (metrics.get :button-height)) 2))) button
                      (metrics.get :button-height)))
    (basic.set-rect panel.title (+ x back-w) y (math.max 1 (- w back-w)) title-h)
    (var top (+ y title-h gap))
    (var used top)
    (each [_ key (ipairs [:source :duration :tracks :time :node :position :rotation :scale :hint])]
      (let [row (. panel.rows key)
            rest (math.max 1 (- w label-w gap))]
        (when (= key :node) (set top (+ top gap)))
        (when row.label (basic.set-rect row.label x top label-w row-h))
        (if (= (length row.values) 3)
            (let [cell (math.floor (/ (- rest (* 2 gap)) 3))]
              (each [i value (ipairs row.values)]
                (basic.set-rect value (+ x label-w gap (* (- i 1) (+ cell gap))) top cell row-h)))
            ;; Der Hinweis steht an der Stelle der Werte, die er vertritt (sie sind dann verborgen).
            (= key :hint)
            (basic.set-rect (. row.values 1) x (- top (* 3 row-h)) w (* 3 row-h))
            (= key :node)
            (basic.set-rect (. row.values 1) x top w row-h)
            (basic.set-rect (. row.values 1) (+ x label-w gap) top rest row-h))
        (set top (+ top row-h))
        ;; Was darunter frei bleibt, nimmt der Inspektor des Ablaufs (ohne gewählten Knoten unter der Zeit).
        (when (or (= key :time) (and panel.node-shown (= key :scale))) (set used top))))
    (- used y)))

(fn set-text [panel key index text]
  "Setzt einen Text nur bei Änderung (je Schritt beim Abspielen)."
  (let [row (. panel.rows key)
        label (and row (. row.values index))
        slot (.. (tostring key) index)]
    (when (and label (not= (. panel.texts slot) text))
      (tset panel.texts slot text)
      (basic.set-text label text))))

(fn show-row [panel key shown]
  (let [row (. panel.rows key)]
    (when row
      (when row.label (engine.set-element-hidden row.label.root (not shown)))
      (each [_ value (ipairs row.values)] (engine.set-element-hidden value.root (not shown))))))

(fn frame-of [c time] (math.floor (+ (* time c.fps) 0.5)))

(fn update-panel [c]
  (let [panel c.panel
        clip (. c.clips (or c.clip 0))]
    (when panel
      (basic.set-text panel.title (if clip clip.name (t :app.model.clip.none)))
      (set-text panel :source 1 (if (not clip) ""
                                    clip.source (or (file-name (. c.paths clip.source)) clip.source)
                                    (or (file-name c.model) "")))
      (set-text panel :duration 1 (if clip (t :app.model.clip.duration_value
                                              {:seconds (number-text clip.duration 2)
                                               :frames (frame-of c clip.duration) :fps c.fps})
                                      ""))
      (set-text panel :tracks 1 (if clip (t :app.model.clip.tracks_value {:count (length c.tracks)}) ""))
      (set-text panel :time 1 (if clip (t :app.model.clip.time_value {:seconds (number-text c.time 2)
                                                                      :frame (frame-of c c.time)})
                                  ""))
      (let [node (and c.node (. c.nodes c.node))
            shown (and node c.values)]
        (set-text panel :node 1 (if node (t :app.model.node.heading {:name node.name}) ""))
        (each [_ key (ipairs [:position :rotation :scale])]
          (show-row panel key (not= nil shown))
          (for [i 1 3]
            (set-text panel key i (if shown (number-text (. shown key i) (if (= key :rotation) 1 3)) ""))))
        (set panel.node-shown (not= nil shown))
        ;; Der Hinweis „Spur wählen“ weicht dem Inspektor des Ablaufs; ohne Animation sagt er, dass es keine gibt.
        (show-row panel :hint (and (not shown) (not c.edit)))
        (set-text panel :hint 1 (if (not clip) (if (= 0 (length c.clips)) (t :app.model.no_clips) "")
                                    (not node) (t :app.model.node.none)
                                    ""))))))

;;; Animation wählen, Zeit, Knochen

(fn refresh-values [c]
  (set c.values (and c.node (node-values c c.node)))
  (set c.bones-time nil))

(fn engine-time [c]
  "Zeit der Animation in der Engine zur Marke (die Zeitleiste zeigt beim Nachbessern die Zeit des Originals)."
  (if c.edit (edit.engine-of-axis c.edit c.time) c.time))

(fn set-time [c time]
  (set c.time (math.max 0 (or time 0)))
  (when (and c.entity (> (or c.clip 0) 0))
    (engine.set-animation-time c.entity (engine-time c)))
  (refresh-values c)
  (update-panel c))

(fn timeline-rect [rects] rects.timeline)

(var build-timeline-new nil)

(fn timeline-mode [c]
  (if (not c.edit) :view c.edit.original :original :edit))

(fn curves-mode? [c]
  "Schalter „Kurven“ an und die Animation lässt sich nachbessern (nicht im Original)."
  (and c.curves-on c.edit (not c.edit.original)))

(fn remove-curves [c]
  (when c.curves
    (remove-element c.curves.root)
    (set c.curves nil)))

(fn build-curves [f c rects keep]
  "Das Kurvenfenster der Wertkurven im Rechteck der Zeitleiste. keep (nach einem Befehl an derselben Animation): nur
  neue Daten (Ansicht und Auswahl bleiben); sonst neu gebaut (andere Animation: eingepasst, ohne alte Auswahl, ihr Raster).
  Die Kurven rechnen linear wie der Kern, deshalb ohne Tangenten."
  (when c.timeline
    (remove-element c.timeline.root)
    (set c.timeline nil))
  (set c.timeline-kind nil)
  (when (not keep) (remove-curves c))
  (if c.curves
      (curves-w.set-data c.curves (edit.curve-data c.edit))
      (do
        (curves-w.add-root :frame f.root f.routes)
        (set c.curves (curves-w.create {:parent (. f.pane-ids :view) :rect (timeline-rect rects) :fps c.fps
                                        :data (edit.curve-data c.edit) :font (. f.fonts :body)
                                        :font-size (metrics.get :font-body)
                                        :on-move "model-curves-drag" :on-delete "model-curves-delete"
                                        :on-add "model-curves-new" :on-scrub "model-animation-time"
                                        ;; Leiste und Griffe (Auto, Flach, Frei, Gebrochen).
                                        :on-tangent "model-curves-tangent" :on-ease "model-curves-ease"}))
        (ui.note-name c.curves.hit "model.curves")))
  (curves-w.set-playhead c.curves c.time))

(fn build-timeline [f c rects keep]
  "Baut die Zeitleiste der gewählten Animation. keep (nach einem Befehl an derselben Animation): nur neue Daten und
  Tempo hineinreichen; Ansicht, Auswahl, Marke und Fokus bleiben. Mit dem Schalter „Kurven“ statt ihrer das
  Kurvenfenster."
  (if (curves-mode? c) (build-curves f c rects keep)
      (do
        (remove-curves c)
        (if (and keep c.timeline (= c.timeline-kind (timeline-mode c)) c.edit)
            (do (timeline.set-data c.timeline (edit.timeline-data c.edit c.tracks))
                (timeline.set-rate c.timeline (. (edit.timeline-options c.edit) :rate)))
            (build-timeline-new f c rects)))))

(set build-timeline-new (fn [f c rects]
  (when c.timeline
    (remove-element c.timeline.root)
    (set c.timeline nil))
  (set c.timeline-kind (timeline-mode c))
  (let [clip (. c.clips (or c.clip 0))]
    (when clip
      (timeline.add-root :frame f.root f.routes)
      (let [options {:parent (. f.pane-ids :view) :rect (timeline-rect rects) :fps c.fps :editable false
                     :frame-buttons true :font (. f.fonts :body) :font-size (metrics.get :font-body)
                     :data (if c.edit (edit.timeline-data c.edit c.tracks)
                               {:tracks c.tracks
                                :ranges [{:id :clip :label clip.name :start 0 :end clip.duration :shade true}]})
                     :on-scrub "model-animation-time" :on-track "model-animation-track"}]
        (when c.edit
          (each [k v (pairs (edit.timeline-options c.edit))] (tset options k v)))
        (set c.timeline (timeline.create options)))
      (ui.note-name c.timeline.hit "model.timeline")
      (each [name button (pairs (or c.timeline.transport-buttons {}))]
        (ui.note-name button.root (.. "model.timeline." (tostring name))))))))

(fn place-right [f c rects]
  "Rechter Bereich: oben Angaben und Werte des Knotens, darunter der Inspektor des Ablaufs."
  (when c.panel
    (update-panel c)
    (let [used (place-panel c.panel rects.panel)
          [x y w h] rects.panel
          gap (metrics.get :gap)
          top (+ y used gap)]
      ;; Der Inspektor zeigt den Versatz des gewählten Knochens und den Schlüssel unter der Marke.
      (when c.edit
        (set c.edit.node (let [node (and c.node (. c.nodes c.node))] (and node node.name)))
        ;; Die gewählte Wertkurve (Klick auf ihre Spur); eine, die es nicht mehr gibt, fällt weg.
        (let [names (edit.curve-names c.edit)
              has? (fn [wanted] (accumulate [found false _ name (ipairs names)] (or found (= name wanted))))
              renamed (and c.edit.holder c.edit.holder.renamed)]
          ;; Gleich nach dem Umbenennen gilt der neue Name, auch wenn der alte geerbt bleibt.
          (when (and renamed renamed.fresh (= c.curve renamed.from) (has? renamed.to))
            (set c.curve renamed.to))
          (when renamed (set renamed.fresh nil))
          (when (and c.curve (not (has? c.curve)))
            ;; Nach Umbenennen (und Rückgängig davon) bleibt die Kurve gewählt.
            (set c.curve (if (and renamed (= c.curve renamed.from) (has? renamed.to)) renamed.to
                             (and renamed (= c.curve renamed.to) (has? renamed.from)) renamed.from
                             nil))))
        (set c.edit.curve c.curve)
        (set c.edit.here c.time)
        (set c.edit.fps c.fps)
        (set c.key-here (let [k (edit.key-here c.edit)] (and k k.at)))
        (set c.curve-here (let [k (edit.curve-key-here c.edit)] (and k k.at))))
      (edit.inspector-build f c c.edit [x top w (math.max 1 (- h used gap))]))))

(fn follow-key-here [c]
  "Kommt die Marke auf einen Schlüssel des Versatzes oder verlässt sie ihn, zeigt der Inspektor ihn."
  (when (and c.edit (or c.edit.node c.edit.curve))
    (set c.edit.here c.time)
    (when (or (not= (let [k (edit.key-here c.edit)] (and k k.at)) c.key-here)
              (not= (let [k (edit.curve-key-here c.edit)] (and k k.at)) c.curve-here))
      (place-right c.f c c.rects))))

(fn select-clip [f c index rects keep]
  "Wählt die Animation (Nummer der Engine): Die Figur spielt sie mit Tempo 0 an der Marke; Spuren und Zeitleiste neu."
  (let [clip (. c.clips index)]
    (when clip
      (set c.clip index)
      (when c.entity
        (engine.play-animation c.entity index false)
        (engine.set-animation-speed c.entity 0))
      (let [(tracks fps) (clip-tracks c.entity index c.nodes)]
        (set c.tracks tracks)
        (set c.fps fps))
      ;; Nachbessern, wenn die Animation aus einer glb kommt (Datei der Nachbesserung neben ihr).
      (set c.clip-name clip.name)
      (set c.edit (edit.refresh-context c.edit (and c.f (edit.context c.f c.s c clip))))
      ;; Der gewählte Knoten bleibt, wenn die neue Animation ihn bewegt (wie die gewählte Eigenschaft in Unity).
      (when (and c.node (not (accumulate [found false _ track (ipairs c.tracks) &until found] (= track.node c.node))))
        (set c.node nil))
      (build-timeline f c rects keep)
      (set-time c (if c.edit c.edit.start 0))
      (when c.timeline (timeline.set-playhead c.timeline c.time))
      (when c.curves (curves-w.set-playhead c.curves c.time))
      (place-right f c rects)
      (when (and c.tree (not= (data-tree.selected c.tree)
                              (accumulate [found 0 i node (ipairs c.tree-nodes) &until (> found 0)]
                                (if (= node.clip index) i 0))))
        (data-tree.select-node c.tree (accumulate [found 0 i node (ipairs c.tree-nodes) &until (> found 0)]
                                        (if (= node.clip index) i 0))))
      true)))

(fn root-path [c]
  "Der Weg der Wurzel der gewählten Animation am Boden der Figur (Raum des Modells, gedreht wie die Entity), als
  Punkte der Oberfläche; dazu der Punkt an der Marke und bei turn=y je sechs Stützstellen ein Richtungsstrich. Nur mit
  Zeile root und nicht im Original; nil sonst."
  (let [e c.edit
        place (and e e.root-node (not e.original) c.project c.clip (engine.slot c.entity))]
    (when place
      (let [ox (. engine.position-x place) oy (. engine.position-y place) oz (. engine.position-z place)
            turn (. engine.rotation-y place)
            cs (math.cos turn) sn (math.sin turn)
            duration (or (engine.animation-duration c.entity c.clip) 0)
            world (fn [x y z] (c.project (+ ox (* x cs) (* z sn)) (+ oy y) (+ oz (- (* z cs) (* x sn)))))
            points []
            ticks []]
        (for [k 0 PATH-STEPS]
          (let [(x y z yaw) (engine.animation-root-at c.entity c.clip (* duration (/ k PATH-STEPS)) false)]
            (when x
              (let [(sx sy) (world x y z)]
                (when sx (table.insert points [sx sy])))
              (when (and (not= yaw 0) (= (% k 6) 0))
                (let [(ax ay) (world x y z)
                      (bx by) (world (+ x (* PATH-TICK (math.sin yaw))) y (+ z (* PATH-TICK (math.cos yaw))))]
                  (when (and ax bx) (table.insert ticks [ax ay bx by])))))))
        (let [(x y z) (engine.animation-root-at c.entity c.clip (engine-time c) false)
              (hx hy) (when x (world x y z))]
          (when (> (length points) 1)
            {: points : ticks :here (when hx [hx hy])}))))))

(fn draw-bones [c]
  "Strecken vom Elternknoten zu jedem Knoten und ein Punkt je Gelenk auf der Zeichnung über dem Bild (options.overlay,
  options.project bildet einen Ort der Bühne in die Oberfläche ab). Neu gerechnet nur bei geänderter Zeit, Wahl oder
  Lage (c.bones-time nil); die Zeichnung bleibt bis dahin stehen."
  (when (and c.overlay (engine.element? c.overlay) (not= c.bones-time c.time))
    (set c.bones-time c.time)
    (let [d (engine.element-visual c.overlay)
          points []
          gone []]
      (when (and c.bones c.entity c.project)
        (each [index node (ipairs c.nodes)]
          ;; Ausgeblendete Knoten (Flächen und Fernfassungen, editor_model) und alles darunter zeigen auch keinen
          ;; Knochen (die Eltern stehen vor den Kindern).
          (tset gone index (or (= false (engine.node-visible? c.entity node.name))
                               (and node.parent (. gone node.parent)) false))
          (let [(x y z) (when (not (. gone index)) (engine.node-position c.entity node.name))
                (sx sy) (when x (c.project x y z))]
            (tset points index (when sx [sx sy])))))
      (set c.segments
           (icollect [index node (ipairs c.nodes)]
             (let [here (. points index)
                   parent (and node.parent (. points node.parent))]
               (when here {: here : parent :picked (= index c.node)}))))
      (set c.path (root-path c))
      (engine.begin-drawing d)
      (when c.path
        (let [[r g b] PATH-COLOR]
          (engine.set-drawing-color d r g b 1)
          (for [k 2 (length c.path.points)]
            (let [[ax ay] (. c.path.points (- k 1))
                  [bx by] (. c.path.points k)]
              (engine.drawing-line d ax ay bx by BONE-WIDTH)))
          (each [_ [ax ay bx by] (ipairs c.path.ticks)]
            (engine.drawing-line d ax ay bx by BONE-WIDTH))
          (when c.path.here
            (let [[x y] c.path.here
                  size (* 2 JOINT-SIZE)]
              (engine.drawing-rect d (- x (* 0.5 size)) (- y (* 0.5 size)) size size)))))
      (each [_ segment (ipairs c.segments)]
        (let [[r g b] (if segment.picked PICKED-COLOR BONE-COLOR)
              [x y] segment.here
              half (* 0.5 JOINT-SIZE)]
          (engine.set-drawing-color d r g b 1)
          (when segment.parent
            (let [[px py] segment.parent]
              (engine.drawing-line d px py x y BONE-WIDTH)))
          (engine.drawing-rect d (- x half) (- y half) JOINT-SIZE JOINT-SIZE)))
      (engine.end-drawing d))))

;;; Aufbau

(fn build [f s rects options]
  "Baut den Bereich: Liste links, Zeitleiste unter der Bühne, Angaben rechts; wählt die erste Animation."
  (let [c {:entity s.entity :model s.model :stage options.stage :bones (not= s.bones false) :curves-on (= s.curves-window true) :time 0 :clip nil
           :overlay options.overlay :project options.project
           :node nil :tracks [] :fps FPS-DEFAULT :values nil :segments [] : f : s :collapsed (or s.clips-collapsed {})}]
    (set s.clips-collapsed c.collapsed)
    (set c.nodes (if (and c.entity (>= c.entity 0)) (engine.model-nodes c.entity) []))
    (set c.clips (clip-list c.entity))
    (set c.paths (source-paths options.doc))
    (set c.doc options.doc)
    (set c.rects rects)
    (set c.tree-nodes (tree-nodes c.clips c.model options.doc s))
    (data-tree.add-root :frame f.root f.routes)
    (set c.tree (data-tree.create {:parent (. f.pane-ids :scene-tree) :rect rects.list :nodes c.tree-nodes
                                   :font (. f.fonts :body) :size (metrics.get :font-body) :area [f.width f.height]
                                   :mark false :drag false :on-select "model-animation-choice"
                                   ;; Rechtsklick „Gespiegelt ableiten“.
                                   :on-context "model-animation-context"}))
    (set c.panel (build-panel f c rects.panel options.on-back))
    (place-panel c.panel rects.panel)
    (set s.clips c)
    (let [first (or (and s.clip-wish (accumulate [found nil _ clip (ipairs c.clips) &until found]
                                       (when (= clip.index s.clip-wish) clip.index)))
                    (and (. c.clips 1) 1))]
      (if first
          (select-clip f c first rects)
          (update-panel c)))
    c))

(fn close-menu [c]
  (when (and c c.menu)
    (menus.close-all c.menu app-callbacks true)
    (set c.menu nil)))

(fn remove [s]
  (let [c s.clips]
    (when c
      (close-menu c)
      (when c.tree (data-tree.remove c.tree))
      (when c.timeline (remove-element c.timeline.root))
      (remove-curves c)
      (when c.panel (remove-element c.panel.root))
      (edit.inspector-remove c)
      (set s.clip-wish c.clip)
      (set s.clips nil))))

(fn place [f s rects]
  (let [c s.clips]
    (when c
      ;; Neue Lage des Bilds: die Knochen neu abbilden.
      (set c.bones-time nil)
      (set c.rects rects)
      (when c.tree ((. (require :ui_widgets_data_view) :set-rect) c.tree.view rects.list))
      (when c.timeline (timeline.set-rect c.timeline (table.unpack rects.timeline)))
      (when c.curves (curves-w.set-rect c.curves (table.unpack rects.timeline)))
      (place-right f s.clips rects))))

(fn find-clip [c name]
  (accumulate [found nil _ clip (ipairs c.clips) &until found] (when (= clip.name name) clip.index)))

(fn refresh [f s]
  "Nach dem Neubau des Modells (Befehl, Rückgängig, Wiederholen, Original): Liste, Animation, Zeitleiste und
  Inspektor folgen; Ansicht und Marke der Zeitleiste bleiben. Eine abgeleitete Animation, die es im Original nicht gibt,
  vertritt die, aus der sie entsteht."
  (let [c s.clips
        rects c.rects
        names (table.concat (icollect [_ clip (ipairs c.clips)] clip.name) "\n")
        (zoom start scroll) (when c.timeline (timeline.view c.timeline))
        time c.time
        wanted (or c.wanted-name c.clip-name)]
    (set c.clips (clip-list c.entity))
    (when (not= names (table.concat (icollect [_ clip (ipairs c.clips)] clip.name) "\n"))
      (set c.tree-nodes (tree-nodes c.clips c.model c.doc s))
      (data-tree.set-nodes c.tree c.tree-nodes))
    (let [prefix (or (and wanted (wanted:match "^([^/]*/)")) "")
          index (or (and wanted (find-clip c wanted))
                    (and c.edit (find-clip c (.. prefix c.edit.base)))
                    (and (. c.clips 1) 1))]
      ;; Die gewünschte Animation bleibt gemerkt, auch wenn sie im Original fehlt (sie kommt mit „aus“ zurück).
      (set c.wanted-name wanted)
      (when index
        (let [same (= (. c.clips index :name) c.clip-name)]
          (set c.clip nil)
          (select-clip f c index rects same))
        (when (and zoom c.timeline) (timeline.set-view c.timeline zoom start scroll))
        (set-time c time)
        (follow-key-here c)
        ;; Neu gebaut: Knochen und Weg der Wurzel neu zeichnen, auch bei gleicher Zeit.
        (set c.bones-time nil)
        (when c.timeline (timeline.set-playhead c.timeline time))
        (when c.curves (curves-w.set-playhead c.curves time))
        (when (= (. c.clips index :name) wanted) (set c.wanted-name nil))))))

(fn step [f s]
  (let [c s.clips]
    (when c
      (if (edit.step f s)
          (refresh f s)
          ;; Gespeichert oder neu geändert: der Kopf des Inspektors zeigt es (•).
          (when (and c.edit (not= c.edit-dirty (edit.dirty? c.edit)))
            (set c.edit-dirty (edit.dirty? c.edit))
            (place-right f c c.rects)))
      (draw-bones c))))

(fn on-range [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-range c.f c.edit data))))

(fn on-marker [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-marker c.f c.edit data))))

(fn on-tool [s id component]
  (let [c s.clips]
    (when (and c c.edit)
      (let [made (edit.on-tool c.f c.edit id component (if c.timeline c.timeline.model.playhead c.time))]
        ;; Eine neue Kurve ist danach gewählt (ihr Abschnitt zeigt Name und Schlüssel).
        (when (and (or (= id :curve-add) (= id :curve-select)) made)
          (set c.curve made)
          (set c.node nil)
          ;; Wählen ändert kein Dokument: der Inspektor baut hier neu.
          (when (= id :curve-select) (place-right c.f c c.rects)))))))

(fn on-select [s data]
  "Eine angeklickte Raute einer Wertkurve oder eines Versatzes wählt ihre Kurve oder ihren Knochen und
  setzt die Marke auf sie; so zeigt der Inspektor genau diesen Schlüssel (wie Unity, Unreal, Godot)."
  (let [c s.clips
        key (and c c.edit data (= data.count 1) (. data.keys 1))
        curve (and key (edit.curve-of-track key.track))
        node (and key (edit.node-of-track key.track))
        track (and node (accumulate [found nil _ tr (ipairs c.tracks) &until found] (when (= tr.name node) tr)))]
    (when (and key (or curve track))
      (set c.curve curve)
      (set c.node (and track track.node))
      (set-time c key.time)
      (when c.timeline (timeline.set-playhead c.timeline c.time))
      (place-right c.f c c.rects))))

(fn on-key-move [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-key-move c.f c.edit data))))

(fn on-key-delete [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-key-delete c.f c.edit data))))

(fn set-curves [f s on]
  "Schalter „Kurven“: das Kurvenfenster statt der Zeitleiste (wie Dopesheet/Curves in Unity); gilt für alle
  Modellreiter wie „Original“."
  (set s.curves-window on)
  (let [c s.clips]
    (when c
      (set c.curves-on on)
      (build-timeline f c c.rects false)
      (when c.timeline (timeline.set-playhead c.timeline c.time)))))

(fn on-curve-move [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-curve-move c.f c.edit data))))

(fn on-curve-delete [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-curve-delete c.f c.edit data))))

(fn on-curve-add [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-curve-add c.f c.edit data))))

(fn on-curve-tangent [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-curve-tangent c.f c.edit data))))

(fn on-curve-ease [s data]
  (let [c s.clips] (when (and c c.edit) (edit.on-curve-ease c.f c.edit data))))

(fn set-original [f s on]
  "„Original“ an oder aus: die Animation ohne Nachbesserung."
  (edit.set-original s on)
  (when s.clips (refresh f s)))

(fn set-bones [s on]
  (set s.bones on)
  (let [c s.clips]
    (when c
      (set c.bones on)
      (set c.bones-time nil))))

(fn on-scrub [s data]
  (let [c s.clips]
    (when (and c data)
      (set-time c data.time)
      (follow-key-here c))))

(fn on-track [s data]
  (let [c s.clips]
    (when (and c data)
      (let [node (edit.node-of-track data.id)
            curve (edit.curve-of-track data.id)
            track (accumulate [found nil _ track (ipairs c.tracks) &until found]
                    ;; Die Spur des Versatzes wählt ihren Knochen.
                    (when (if node (= track.name node) (= track.id data.id)) track))]
        ;; Die Spur einer Wertkurve wählt die Kurve (kein Knochen).
        (set c.curve curve)
        (set c.node (and track track.node))
        (refresh-values c)
        (place-right c.f c c.rects)))))

(fn pick-clip [f s node rects]
  (let [c s.clips]
    (when (and c node node.clip (not= node.clip c.clip))
      (set c.wanted-name nil)
      (select-clip f c node.clip rects))))

(fn open-context [f s node point]
  "Rechtsklick auf eine Animation: „Gespiegelt ableiten“ (wie Unity „Mirror“ am Clip), nur wenn sie sich
  nachbessern lässt (aus einer glb) und „Original“ aus ist."
  (let [c s.clips
        clip (and c node node.clip (. c.clips node.clip))]
    (when (and clip (not s.clips-original) (edit.source-glb c clip))
      (close-menu c)
      (set c.menu-clip node.clip)
      (set c.menu (menus.context {:point (or point [0 0]) :area [f.width f.height]
                                  :items [{:id :derive-mirrored :label (t :app.model.edit.derive_mirrored)}]
                                  :font (. f.fonts :body) :size (metrics.get :font-body)
                                  :on-action "model-animation-menu" :band-under true})))))

(fn on-menu [f s id]
  "Wahl im Menü der Liste: der gespiegelte Ablauf entsteht (ein Schritt der Geschichte); nach dem Neubau ist er
  gewählt."
  (let [c s.clips
        clip (and c c.menu-clip (. c.clips c.menu-clip))]
    (when c (set c.menu nil))
    (when (and clip (= id :derive-mirrored))
      (let [made (edit.derive-mirrored f s c clip)]
        (when made
          (set c.wanted-name (.. (or (clip.name:match "^([^/]*/)") "") made)))))))

{: set-curves : on-curve-move : on-curve-delete : on-curve-add : on-curve-tangent : on-curve-ease : on-select : open-context : on-menu : on-key-move : on-key-delete : build : remove : place : step : set-bones : on-scrub : on-track : pick-clip : on-range : on-marker : on-tool
 : set-original : refresh : node-values : decompose
 : inverse-affine : multiply : rate-of}
