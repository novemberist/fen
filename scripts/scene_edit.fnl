;; Sitzung der Szenenvorschau — der Weg vom offenen Dokument (Format :scene) in die Welt: aufstellen aus der
;; Datei, Änderungen über scenes.follow-documents nachziehen, eine Kamera je Dokument, die Auswahl (eine Kennung der
;; Szenendatei) mit Hervorheben und Griff (scripts/gizmo.fnl). Dazu die Befehle auf der Auswahl (neu, duplizieren,
;; löschen, Komponente hinzufügen/entfernen), die über das Dokumentmodell laufen; schreibt die Anwendung über die
;; Sitzung (editor_session.fnl), landet jede Änderung in der editorweiten Aktionsliste.
;;
;;   (local scene-edit (require :scene_edit))
;;   (local record (scene-edit.activate "scenes/yard.scene" doc))
;;   (scene-edit.select record "kiste")
;;   (scene-edit.follow record)                    ; nach Dokumentänderungen (Befehl, Rückgängig)
;;   (scene-edit.pick record x y)                  ; Kennung unter dem Zeiger oder nil
;;   (scene-edit.add-entity session entry record "kiste")
;;   (scene-edit.deactivate)
;;
;; Je Dokument ein Datensatz (Pfad -> record); aufgestellt ist immer nur eins (ein aktives Ansichtsfenster).
;; Kamera und Auswahl je Pfad überleben das Umschalten und F5 (Bestand in _G). Ein Weltleeren räumt die Exemplare ab
;; (engine.on-clear). Ohne Szene ändert sich kein Weg; kein Spiel bindet das Modul ein.
(local engine (require :engine))
(local {: t} (require :lang))
(local documents (require :documents))
;; Der Editor stellt Szenen auf, führt ihre Skripte aber nicht aus (wie Godot ohne @tool).
(local entity-scripts (require :entity_scripts))
(local entity-audio (require :entity_audio))
(entity-scripts.set-editing true)
(entity-audio.set-editing true)
(local session-lib (require :editor_session))
(local panes (require :editor_panes))
(local scenes (require :scenes))
(local bindings (require :scene_bindings))
(local gizmo (require :gizmo))
(local cv (require :component_values))
(local pick (require :component_pick))
(local model (require :ui_widgets_editor_model))
(local sd (require :scene_document))
(local sn (require :scene_nodes))
(local camera-math (require :viewport_camera))
(local {: sorted-keys} (require :keys))
(local inherit (require :scene_inherit))

;; Hervorhebungsfarbe der Auswahl (1 Gold).
(local HIGHLIGHT 1)
;; So weit reicht die Kamera der Vorschau (Meter); Szenen der Engine sind darauf ausgelegt.
(local FAR 400)

(local state (or (rawget _G :__engine-scene-edit)
                 (let [fresh {:records {} :current nil :cameras {} :selections {}
                              :loaded 0 :step 0 :locks {}}]
                   (rawset _G :__engine-scene-edit fresh)
                   fresh)))
(when (not state.locks) (set state.locks {}))
;; Zählt die Fassungen des Skripts (F5): die Anwendung baut ihre Oberfläche neu, wenn die Zahl steigt.
(set state.loaded (+ (or state.loaded 0) 1))

(fn vector? [value]
  (and (= (type value) :table) (= (length value) 3)
       (= (type (. value 1)) :number) (= (type (. value 2)) :number) (= (type (. value 3)) :number)))

(fn alive? [entity] (and (= (type entity) :number) (engine.alive? entity)))

;;; Kamera

;; Vorwärtsverweis (Isoliermodus, unten): sichert die Kamera der Wurzel oder der Szene.
(var save-camera nil)
(var root-camera nil)

(fn camera-copy [camera]
  {:eye [(. camera.eye 1) (. camera.eye 2) (. camera.eye 3)]
   :target [(. camera.target 1) (. camera.target 2) (. camera.target 3)]
   :fov (or camera.fov 55) :near (or camera.near 0.1) :far (or camera.far FAR)})

(fn valid-camera? [camera]
  (and (= (type camera) :table) (vector? camera.eye) (vector? camera.target)
       (= (type (or camera.fov 55)) :number) (= (type (or camera.near 0.1)) :number)))

(fn node-position [node]
  (and node.position (vector? node.position) node.position))

(fn bounds-camera [instance]
  "Eine ruhige Dreiviertelansicht auf die Mitte der aufgestellten Knoten (ohne Flächen)."
  (let [nodes (or instance.nodes [])]
    (var count 0)
    (var sx 0) (var sy 0) (var sz 0)
    (each [_ node (ipairs nodes)]
      (let [position (node-position node)]
        (when position
          (set count (+ count 1))
          (set sx (+ sx (. position 1)))
          (set sy (+ sy (. position 2)))
          (set sz (+ sz (. position 3))))))
    (if (= count 0)
        {:eye [0 2 6] :target [0 1 0] :fov 55 :near 0.1 :far FAR}
        (let [cx (/ sx count) cy (/ sy count) cz (/ sz count)]
          (var radius 0)
          (each [_ node (ipairs nodes)]
            (let [position (node-position node)]
              (when position
                (let [dx (- (. position 1) cx) dy (- (. position 2) cy) dz (- (. position 3) cz)]
                  (set radius (math.max radius (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))))))
          (let [r (math.max 1.5 (+ 0.5 radius))]
            {:eye [(+ cx (* 0.9 r)) (+ cy (* 0.7 r)) (+ cz (* 1.8 r))]
             :target [cx cy cz] :fov 55 :near 0.1 :far FAR})))))

(fn camera-node-camera [instance]
  "Die Kamera der Szene, wenn die Datei eine nennt (Komponente camera); Blick entlang ihrer Richtung. Der
  Öffnungswinkel des Knotens steht im Bogenmaß, die Vorschau nimmt Grad wie die Skript-API."
  (let [node instance.camera]
    (when (and node node.forward (node-position node) (vector? node.forward))
      (let [p node.position f node.forward cam (or node.camera {})
            (x y z) (values (. p 1) (. p 2) (. p 3))
            (fx fy fz) (values (. f 1) (. f 2) (. f 3))
            fov (if (= (type cam.fov) :number) (math.deg cam.fov) 55)]
        {:eye [x y z] :target [(+ x (* 8 fx)) (+ y (* 8 fy)) (+ z (* 8 fz))]
         :fov fov :near (or cam.near 0.1) :far (or cam.far FAR)}))))

(fn default-camera [instance]
  (or (camera-node-camera instance) (bounds-camera instance)))

;;; Bezugsrahmen der Wurzel (Isoliermodus): Lage und Drehung der isolierten Wurzel ohne ihre Skala, zwölf
;;; Zahlen wie sn.matrix-of in record.iso-frame. Alle Werkzeuge rechnen über diese beiden Funktionen.

(fn to-root [record x y z]
  "Weltpunkt in den Raum der Wurzel; ohne Isoliermodus unverändert."
  (let [m record.iso-frame]
    (if (not m) (values x y z)
        (let [dx (- x (. m 10)) dy (- y (. m 11)) dz (- z (. m 12))]
          (values (+ (* (. m 1) dx) (* (. m 2) dy) (* (. m 3) dz))
                  (+ (* (. m 4) dx) (* (. m 5) dy) (* (. m 6) dz))
                  (+ (* (. m 7) dx) (* (. m 8) dy) (* (. m 9) dz)))))))

(fn from-root [record x y z]
  "Punkt im Raum der Wurzel in die Welt; ohne Isoliermodus unverändert."
  (let [m record.iso-frame]
    (if (not m) (values x y z)
        (values (+ (. m 10) (* (. m 1) x) (* (. m 4) y) (* (. m 7) z))
                (+ (. m 11) (* (. m 2) x) (* (. m 5) y) (* (. m 8) z))
                (+ (. m 12) (* (. m 3) x) (* (. m 6) y) (* (. m 9) z))))))

;;; Ansichten: Teilung je Pfad und Wurzel — :single (3D), :top, :front, :side (ein Rechteck orthografisch) oder
;;; :quad (3D und die drei ortho-Ansichten auf den Plätzen 1 bis 4). Ohne Isoliermodus gilt der Schlüssel :scene und
;;; die Weltachsen, im Modus die Wurzel und ihre Achsen (welt = wurzel · kamera, Oben-Vektor aus der Wurzel). Bestand
;;; in state.views[pfad][wurzel oder :scene] = {:mode :orthos {2 3 4}}, übersteht F5 und Reiterwechsel.

(when (not state.views) (set state.views {}))

(local ORTHO-PLACE {:top 2 :front 3 :side 4})
(local VIEW-MODES {:single true :top true :front true :side true :quad true})

(fn view-state [record]
  (when (not (. state.views record.path)) (tset state.views record.path {}))
  (let [by-path (. state.views record.path)
        key (or record.iso-root :scene)]
    (when (not (. by-path key))
      (tset by-path key {:mode :single}))
    (. by-path key)))

(fn view-mode [record]
  "Teilung der Ansicht: :single, :top, :front, :side oder :quad (ohne Wahl :single). Eine Kamera ohne Szenenpfad (Reiter
  des Modells, editor_model) hat immer ein Rechteck in 3D."
  (if (and record record.path) (. (view-state record) :mode) :single))

(fn ortho-camera [record place]
  "Die ortho-Kamera eines Platzes 2 bis 4 (oben, vorn, seitlich) im Raum der Kamera (Wurzel oder Welt); beim ersten
  Gebrauch auf das Ziel der 3D-Kamera, Ausschnitt nach deren Abstand."
  (let [views (view-state record)]
    (when (not views.orthos) (set views.orthos {}))
    (or (. views.orthos place)
      (let [c record.camera
            e c.eye g c.target
            distance (math.sqrt (+ (^ (- (. e 1) (. g 1)) 2) (^ (- (. e 2) (. g 2)) 2) (^ (- (. e 3) (. g 3)) 2)))
            fresh (camera-math.ortho-view place g (math.max 1 (/ distance 3)) FAR)]
        (tset views.orthos place fresh)
        fresh))))

(fn place-up [record direction]
  "Oben-Vektor einer Ansicht (direction 1: 3D, 2 bis 4 ortho): im Isoliermodus die Achse der Wurzel (oben: ihr −z,
  sonst ihr y), ohne ihn 0 0 0 (Weltsenkrechte, Bild wie ohne Oben-Vektor)."
  (let [m record.iso-frame]
    (if (not m) (values 0 0 0)
        (= direction 2) (values (- (. m 7)) (- (. m 8)) (- (. m 9)))
        (values (. m 4) (. m 5) (. m 6)))))

(fn apply-place [record place view direction]
  (let [(ex ey ez) (from-root record (. view.eye 1) (. view.eye 2) (. view.eye 3))
        (tx ty tz) (from-root record (. view.target 1) (. view.target 2) (. view.target 3))
        (ux uy uz) (place-up record direction)]
    (engine.set-viewport-camera ex ey ez tx ty tz place)
    (engine.set-viewport-lens (or view.fov record.camera.fov) (or view.near 0.1) (or view.far FAR) place)
    (engine.set-viewport-ortho place (> direction 1) (or view.height 10))
    (engine.set-viewport-up ux uy uz place)))

(fn apply-camera [record]
  "Gibt die Kameras der Vorschau an die Engine; im Isoliermodus stehen sie im Raum der Wurzel (welt = wurzel · kamera)
  und tragen ihren Oben-Vektor. Rechtecke setzt die Anwendung (Plätze 2 bis 4 nur bei :quad)."
  (let [mode (view-mode record)
        single-ortho (. ORTHO-PLACE mode)]
    (if single-ortho
        (apply-place record 1 (ortho-camera record single-ortho) single-ortho)
        (apply-place record 1 record.camera 1))
    (when (= mode :quad)
      (for [place 2 4] (apply-place record place (ortho-camera record place) place)))
    true))

(fn set-view-mode [record mode]
  "Wählt die Teilung (unbekannte Werte: :single) und setzt die Kameras; liefert die Teilung."
  (let [views (view-state record)]
    (set views.mode (if (. VIEW-MODES mode) mode :single))
    (apply-camera record)
    views.mode))

(fn view-direction [record place]
  "Welche Ansicht ein Platz zeigt: 1 (3D) oder 2 bis 4 (oben, vorn, seitlich)."
  (let [mode (view-mode record)]
    (if (= mode :quad) place
        (or (. ORTHO-PLACE mode) 1))))

(fn ortho-zoom [record direction wheel]
  "Rad in einer ortho-Ansicht: nur deren Ausschnitthöhe ändert sich (0,05 bis 5000 m)."
  (let [view (ortho-camera record direction)]
    (set view.height (math.max 0.05 (math.min 5000 (* view.height (math.pow 0.88 wheel)))))
    (apply-camera record)
    view))

(fn ortho-pan [record direction dx dy rect-height]
  "Mittlere Taste in einer ortho-Ansicht: Augpunkt und Ziel wandern in der Bildebene (im Raum der Kamera); der Punkt
  unter dem Zeiger bleibt am Zeiger (Ausschnitthöhe je Rechteckhöhe in Einheiten der Zeichenfläche)."
  (let [view (ortho-camera record direction)
        (right up) (camera-math.ortho-axes direction)
        scale (/ view.height (math.max (or rect-height 1) 1))
        ox (+ (* (. right 1) (- dx) scale) (* (. up 1) dy scale))
        oy (+ (* (. right 2) (- dx) scale) (* (. up 2) dy scale))
        oz (+ (* (. right 3) (- dx) scale) (* (. up 3) dy scale))]
    (each [_ point (ipairs [view.eye view.target])]
      (set (. point 1) (+ (. point 1) ox))
      (set (. point 2) (+ (. point 2) oy))
      (set (. point 3) (+ (. point 3) oz)))
    (apply-camera record)
    view))

(fn camera [record] record.camera)

(fn set-camera [record eye target fov near far]
  "Setzt die Kamera der Vorschau (Augpunkt, Blickziel, Öffnungswinkel, nah, fern); nil bei falschen Werten."
  (when (and (vector? eye) (vector? target) (= (type fov) :number))
    (set record.camera (camera-copy {:eye eye :target target :fov fov
                                     :near (or near 0.1) :far (or far FAR)}))
    (save-camera record)
    (apply-camera record)
    record.camera))

(fn reset-camera [record]
  (set record.camera (if record.iso-root (root-camera record) (default-camera record.instance)))
  (save-camera record)
  (apply-camera record)
  record.camera)

(fn set-view-camera [record camera]
  "Setzt die Kamera der Vorschau, ohne sie im Bestand zu sichern (Kamera folgt der Zeitleiste). So kehrt der
  Aufrufer danach an seinen gemerkten Stand zurück, statt den zuletzt gesicherten zu übernehmen."
  (when (and record (valid-camera? camera))
    (set record.camera (camera-copy camera))
    (apply-camera record)
    record.camera))

(fn save-state [record]
  "Sichert Kamera und Auswahl des Datensatzes im Bestand (vor einem Neuaufstellen durch den Aufrufer): So
  springen sie nach `activate` nicht auf den zuletzt gesicherten Stand."
  (when record
    (save-camera record)
    (tset state.selections record.path record.selected))
  true)

;;; Sperre: Zustand des Editors je Pfad (Kennung -> true), kein Feld der Datei. Sie gilt nur im 3D-Fenster:
;;; Der Strahl überspringt gesperrte Entities, der Griff erscheint an ihnen nicht; im Baum bleiben sie wählbar.

(fn locks [path]
  "Die Tabelle der gesperrten Kennungen eines Pfads (dieselbe Tabelle für Baum und Ansicht; übersteht F5)."
  (when (not (. state.locks path)) (tset state.locks path {}))
  (. state.locks path))

(fn outside? [record key]
  "Isoliermodus: ob die Kennung außerhalb des isolierten Teilbaums liegt (Kontext: nicht wählbar, kein Griff)."
  (and record record.iso-members key (not (. record.iso-members key))))

(fn locked? [record key]
  (and record key (or (= (. (locks record.path) key) true) (outside? record key) false)))

(fn gizmo-locked? [record key]
  "Gesperrt für den Griff: wie locked?, dazu die isolierte Wurzel (ihre Lage gehört zur äußeren Szene)."
  (or (locked? record key) (and record.iso-root (= key record.iso-root))))

;;; Auswahl

(fn node-of-key [record key]
  "Der aufgestellte Knoten zur Kennung der Szenendatei (nach scenes.follow-documents neu aus dem Dokument gebaut)."
  (var found nil)
  (each [_ node (ipairs (or record.instance.nodes [])) &until found]
    (when (= node.key key) (set found node)))
  found)

(fn key-position [record key]
  (let [node (node-of-key record key)]
    (when (and node node.position)
      (values (. node.position 1) (. node.position 2) (. node.position 3)))))

(fn document-key? [record key]
  "Ob die Kennung in der Datei des aufgestellten Dokuments steht. Eine eben angelegte Entity steht schon im
  Dokument, aber erst der nächste follow bringt sie in das Exemplar (nach dem „+“ wäre sonst
  nichts gewählt, wenn die Auswahl nur im Exemplar suchte)."
  (let [data (and record record.doc record.doc.data)]
    (and key data data.by-key (. data.by-key key) true)))

(fn node-of-entity [instance entity]
  (var found nil)
  (each [_ node (ipairs (or instance.nodes [])) &until found]
    (when (and node.entity (= node.entity entity)) (set found node)))
  found)

(fn key-of-entity [record entity]
  "Die Kennung der Szenendatei zu einer Entity: die eigene oder die des nächsten Vorfahren mit Kennung (ein Netz
  einer glb unter import trägt keine)."
  (var found nil)
  (when (= (. record.instance.ids entity) nil)
    (let [nodes (or record.instance.nodes [])
          node (node-of-entity record.instance entity)]
      (var current node)
      (for [_ 1 64 &until (or found (not current))]
        (if current.key (set found current.key)
            (set current (and current.parent (. nodes current.parent)))))))
  (or (. record.instance.ids entity) found))

(fn scene-instance? [what]
  "Ob what eine aufgestellte Szene ist (by-id einer eingebetteten Szene); sie ist ein Struct mit festen Feldern."
  (let [meta (and (= (type what) :table) (getmetatable what))]
    (and (= (type meta) :table) (= (. meta :struct-type) scenes.Scene))))

(fn entity-of-what [what]
  "Die Entity zu dem, was by-id führt: Thing (Feld entity), Entity (Zahl) oder nil (geschachtelte Szene, Marke)."
  (if (= (type what) :number) what
      (and (= (type what) :table) (not (scene-instance? what))) what.entity))

(fn entity-of-key [record key]
  (entity-of-what (and key (. record.instance.by-id key))))

(fn set-outline [on]
  "Schaltet den Umriss der Auswahl (Hervorheben) ein oder aus; gilt auch für spätere Auswahlen. Ohne Aufruf ist er an."
  (set state.outline (not= on false))
  (let [record state.current]
    (when (and record (alive? record.highlight))
      (engine.set-entity-highlight record.highlight (if state.outline HIGHLIGHT 0)))))

(fn clear-highlight [record]
  (let [entity record.highlight]
    (when (alive? entity) (engine.set-entity-highlight entity 0)))
  (set record.highlight nil))

(fn select-key [record key]
  "Wählt eine Kennung der Szenendatei: Hervorheben, Griff an die Entity. nil nimmt die Auswahl weg. Liefert die
  Auswahl (Kennung) oder nil, wenn es sie in der Szene nicht (mehr) gibt."
  (clear-highlight record)
  (gizmo.clear-targets!)
  ;; Zonen, Decals, Wasser und andere Flächen haben im Editor keine Entity und stehen nicht in by-id: Auch sie lassen sich
  ;; wählen und im Inspektor bearbeiten (nur ohne Griff).
  (let [what (and key (or (. record.instance.by-id key) (node-of-key record key) (document-key? record key)))
        entity (entity-of-what what)]
    (if (and key what (or (not entity) (alive? entity)))
        (do
          (set record.selected key)
          (tset state.selections record.path key)
          ;; Ohne Entity kein Griff: Der der vorigen Auswahl blieb sonst gezeichnet (nicht mehr klickbar).
          (when (not (alive? entity)) (gizmo.hide!))
          (when (alive? entity)
            (when (not= state.outline false) (engine.set-entity-highlight entity HIGHLIGHT))
            (set record.highlight entity)
            ;; Gesperrt: hervorgehoben, aber ohne Griff; ebenso die isolierte Wurzel und der Kontext des Isoliermodus.
            (if (gizmo-locked? record key)
                (gizmo.hide!)
                (do (gizmo.track! record.instance key)
                    (gizmo.show!))))
          key)
        (do
          (set record.selected nil)
          (tset state.selections record.path nil)
          (gizmo.hide!)
          nil))))

(fn selected [record] record.selected)

(fn refresh-targets [record]
  "Nach scenes.follow-documents: Auswahl prüfen, Hervorheben und Griff neu setzen (ganze Szenen tauschen ihre Entities)."
  (let [key record.selected]
    (when key (select-key record key))
    record))

(fn entity-alive? [record key]
  (let [entity (entity-of-key record key)]
    (or (and entity (alive? entity))
        (and (. record.instance.by-id key) true)
        ;; Zonen und andere Flächen haben hier keine Entity und stehen nicht in by-id.
        (and (node-of-key record key) true)
        ;; Eben angelegt: steht im Dokument, das Exemplar folgt im nächsten Schritt.
        (document-key? record key))))

(fn selection-key [record]
  "Kennung und Komponente der gemeinsamen Auswahl (editor_panes), wenn sie zu diesem Dokument gehört."
  (let [(parsed _) (panes.parse-selection (panes.selection))]
    (when (and parsed (= parsed.source record.path)
               (or (= parsed.kind :entity) (= parsed.kind :component) (= parsed.kind :field)))
      ;; Die Kennung eines Kinds eines Exemplars enthält selbst Schrägstriche (lampe-1/birne); der Pfad zerlegt sie
      ;; als Kennung und Komponente. Was als längere Kennung aufgestellt ist, ist die Entity.
      (let [by-id record.instance.by-id
            two (and parsed.component (.. parsed.id "/" parsed.component))
            three (and parsed.field (.. two "/" parsed.field))]
        (if (and three (. by-id three)) (values three nil nil)
            (and two (. by-id two)) (values two parsed.field nil)
            (values parsed.id parsed.component parsed.field))))))

(fn component-path [record key component field]
  (panes.format-selection {:kind (if field :field (if component :component :entity))
                           :source record.path :id key :component component :field field}))

;;; Aufstellen und Abräumen

;; Vorwärtsverweise auf den Isoliermodus (unten): Kette neu anwenden, Ausgeblendetes zurücknehmen.
(var settle nil)
(var show-hidden nil)

(fn release-record [record]
  (show-hidden record)
  (clear-highlight record)
  (gizmo.clear-targets!)
  (when record.instance (scenes.release record.instance))
  (set record.instance nil)
  (tset state.records record.path nil)
  (when (= state.current record) (set state.current nil))
  true)

;; Vorwärtsverweis: activate bricht eine andere Vorschau ab.
(var deactivate nil)

(fn follow-record [record]
  "Zieht die Änderungen des offenen Dokuments nach (scenes.follow-documents); liefert Zahl und Art oder nil und die Ursache."
  (let [instance record.instance
        (count kind cause) (scenes.follow-documents instance)]
    (set record.last-revision (documents.revision record.doc))
    (if count
        (do
          ;; Die Reflexionsproben folgen dem Dokument wie die Entities. bind-reflection-probes liest nur bei
          ;; geänderter Signatur neu, ohne Proben geschieht nichts; während eines Zugs läuft follow-record nicht.
          (bindings.bind-reflection-probes instance record.path (or instance.nodes []))
          (when (or (= kind :whole) (> count 0))
            (scenes.prepare-light record.path (or instance.nodes [])
                                  (and record.doc.data.imports (. record.doc.data.imports 1)
                                       (. record.doc.data.imports 1 :path)) instance {:placed true}))
          (when (> count 0)
            (set record.last-follow [count kind])
            (set record.follow-total (+ (or record.follow-total 0) count)))
          (when (or (= kind :whole) (> count 0))
            ;; Wurzelrahmen, Teilbaum und Kontext nach jedem follow neu (neue Entities wären sonst sichtbar).
            (settle record)
            (refresh-targets record)
            (gizmo.resync!))
          count)
        (do
          (set record.last-follow nil)
          (values nil (or cause (t :ed.scene_edit.cannot_build)))))))

(fn activate [path doc]
  "Stellt die Szene des offenen Dokuments auf (ein Exemplar je Zeit) und macht sie zur Vorschau. nil und die Ursache,
  wenn sie sich nicht aufstellen lässt. Kamera und Auswahl des Pfads gelten weiter."
  (when (and state.current (not= state.current.path path)) (deactivate))
  (let [old (. state.records path)]
    (when old (release-record old))
    ;; Ego-Modelle stehen im Editor an der Kamera der Szene, statt der Kamera des Editors zu folgen.
    ;; Reflexionsproben bekommen im Editor einen unsichtbaren Träger, damit der Skaliergriff sie fasst.
    (let [instance (scenes.instantiate path {:view-models false :probe-holders true})]
      (if (not instance)
          (values nil (t :ed.scene_edit.cannot_build_path {:path path}))
          (let [record {:path path :doc doc :instance instance
                        :camera (camera-copy (or (. state.cameras path) (default-camera instance)))
                        :selected nil :highlight nil :last-revision -1 :last-follow nil :follow-total 0
                        ;; Quellen des Exemplars beim Aufstellen; wechselt die Tabelle, hat F6 neu aufgestellt.
                        :sources instance.sources :structure 0}]
            (tset state.records path record)
            (set state.current record)
            (apply-camera record)
            (follow-record record)
            ;; Ein isolierter Teilbaum dieses Pfads gilt weiter (Reiterwechsel, F5).
            (settle record)
            (refresh-targets record)
            (let [key (. state.selections path)]
              (when (and key (entity-alive? record key)) (select-key record key)))
            record)))))

(set deactivate
     (fn []
       "Nimmt die Vorschau weg: Exemplar abräumen, Kamera und Auswahl im Bestand lassen (beim nächsten Öffnen gelten
       sie)."
       (let [record state.current]
         (when record
           (save-camera record)
           (tset state.selections record.path record.selected)
           (release-record record))
         (set state.current nil)
         (gizmo.hide!)
         true)))

(fn drop [path]
  "Ein Dokument ist geschlossen: sein Exemplar und seine Auswahl fallen weg (die Kamera bleibt für ein erneutes
  Öffnen)."
  (let [record (. state.records path)]
    (when record (release-record record)))
  (tset state.selections path nil)
  (tset state.isolation path nil)
  true)

(fn current [] state.current)

(fn release-all []
  "Räumt alle Exemplare ab (Weltleeren, Projektwechsel); Kameras und Auswahlen bleiben."
  (each [_ path (ipairs (sorted-keys state.records))]
    (let [record (. state.records path)]
      (when record
        (save-camera record)
        (tset state.selections path record.selected)
        (release-record record))))
  (set state.current nil)
  true)

(engine.on-clear :editor-scene (fn [] (release-all)))

;;; Abfragen

;; Eine Marke (Entity nur mit Lage, wie das Symbol im Baum: kein Modell, keine Komponente der Engine wie Licht, Zone,
;; Gelände, keine Kinder, kein Exemplar) hat kein Netz, das der Strahl träfe: Sie gilt als getroffen, wenn ihre Lage
;; höchstens MARK-UNITS Einheiten der Zeichenfläche (720 hoch) neben dem Klick liegt, gemessen über einen zweiten
;; Strahl so weit daneben (stimmt perspektivisch und orthografisch), mindestens MARK-NEAR Meter, und kein Netz sie
;; verdeckt (ein Strahl vom Auge zu ihr; eine Marke auf dem Boden streift ihn erst an ihrer Lage, deshalb endet er
;; MARK-NEAR davor).
(local MARK-UNITS 12)
(local MARK-NEAR 0.1)

(fn mark? [record node]
  "Ob der Knoten eine Marke im Sinn von mark-at ist."
  (let [(block _) (model.block-of record.doc.data node.key)]
    (and block (not block.prefab) (not node.model) (not (. (or node.properties {}) :model))
         (accumulate [plain true _ component (ipairs (or block.components [])) &until (not plain)]
           (not (cv.rank component.name))))))

(fn mark-at [record x y]
  "Die Kennung der vordersten Marke nahe dem Klick (x, y), die kein Netz verdeckt; sonst nil."
  (let [(ox oy oz dx dy dz) (engine.view-ray x y)
        (sx sy sz ex ey ez) (engine.view-ray (+ x MARK-UNITS) y)
        nodes (or record.instance.nodes [])
        parents {}]
    (each [_ node (ipairs nodes)]
      (when node.parent (tset parents node.parent true)))
    (var found nil)
    (var best math.huge)
    (var target nil)
    (each [index node (ipairs nodes)]
      (let [key node.key
            entity node.entity
            ;; Marken haben im Editor meist keine Entity: dann die Lage des Knotens (im Raum der Wurzel, wie F).
            place (and key (not (. parents index)) (not (locked? record key)) (mark? record node)
                       (if (alive? entity) (engine.slot entity) (vector? node.position) :node nil))]
        (when place
          (let [(wx wy wz) (if (= place :node)
                               (to-root record (. node.position 1) (. node.position 2) (. node.position 3))
                               (values (. engine.position-x place) (. engine.position-y place)
                                       (. engine.position-z place)))
                vx (- wx ox)
                vy (- wy oy)
                vz (- wz oz)
                along (+ (* vx dx) (* vy dy) (* vz dz))]
            (when (and (> along MARK-NEAR) (< along best))
              (let [px (- vx (* along dx))
                    py (- vy (* along dy))
                    pz (- vz (* along dz))
                    aside (math.sqrt (+ (* px px) (* py py) (* pz pz)))
                    ;; So weit liegen MARK-UNITS der Zeichenfläche in der Tiefe der Marke auseinander.
                    qx (- (+ sx (* along ex)) (+ ox (* along dx)))
                    qy (- (+ sy (* along ey)) (+ oy (* along dy)))
                    qz (- (+ sz (* along ez)) (+ oz (* along dz)))
                    reach (math.sqrt (+ (* qx qx) (* qy qy) (* qz qz)))]
                (when (<= aside (math.max MARK-NEAR reach))
                  (set best along)
                  (set target [vx vy vz])
                  (set found key))))))))
    (when found
      (let [[vx vy vz] target
            distance (math.sqrt (+ (* vx vx) (* vy vy) (* vz vz)))
            hits (engine.scene-pick ox oy oz (/ vx distance) (/ vy distance) (/ vz distance)
                                    (math.max 0 (- distance MARK-NEAR)))]
        (when (> hits 0) (set found nil))))
    found))

(fn key-at [record x y]
  "Kennung der Szenendatei unter dem Zeiger (Rechteck der Vorschau), sonst nil. Gesperrte Entities überspringt
  der Strahl: Es gilt der nächste Treffer dahinter. Eine Marke ohne Modell nahe dem Strahl geht vor, wenn kein
  Netz sie verdeckt (mark-at; Auswahl wie Pipette)."
  (let [count (engine.pick x y)]
    (var found nil)
    (for [index 1 count &until found]
      (let [entity (engine.pick-entity index)]
        (when (alive? entity)
          (let [key (key-of-entity record entity)]
            (when (and key (. record.instance.by-id key) (not (locked? record key)))
              (set found key))))))
    (or (mark-at record x y) found)))

(fn world-of [record key]
  "Weltmatrix des aufgestellten Knotens einer Kennung (für das Umhängen; scene_transforms), sonst nil."
  (let [node (node-of-key record key)]
    (when (and node (vector? node.position))
      (sn.matrix-of node.position (if (vector? node.rotation) node.rotation [0 0 0])
                    (if (vector? node.scale) node.scale [1 1 1])))))

(fn entity-position [record key]
  (let [entity (entity-of-key record key)]
    (when (alive? entity)
      (let [place (engine.slot entity)]
        (when place
          (values (. engine.position-x place) (. engine.position-y place) (. engine.position-z place)))))))

;;; Isoliermodus: ein Teilbaum desselben Dokuments im
;;; Raum seiner Wurzel. Zustand des Editors je Pfad in state.isolation (Kette der Kennungen, Kontextstufe :off oder
;;; :visible), nichts im Dokument; übersteht F5 und Reiterwechsel. Am Datensatz stehen nur abgeleitete Felder:
;;; iso-root, iso-frame (Lage und Drehung der Wurzel), iso-members (Kennungen des Teilbaums), iso-hidden (vom Modus
;;; ausgeblendete Entities), iso-version (zählt jede Änderung für die Oberfläche), iso-notice (Meldung).

(when (not state.isolation) (set state.isolation {}))
(when (not state.iso-cameras) (set state.iso-cameras {}))

(fn isolation [path] (. state.isolation path))

(fn isolated? [record] (and record record.iso-root true))

(fn isolation-chain [record]
  (let [info (and record (isolation record.path))]
    (or (and info info.chain) [])))

(fn context-level [record]
  (let [info (and record (isolation record.path))]
    (or (and info info.context) :off)))

(fn node-key [record node]
  "Die Kennung eines Knotens oder seines nächsten Vorfahren mit Kennung (Netze einer glb tragen keine)."
  (let [nodes (or record.instance.nodes [])]
    (var current node)
    (var found nil)
    (for [_ 1 64 &until (or found (not current))]
      (if current.key (set found current.key)
          (set current (and current.parent (. nodes current.parent)))))
    found))

(fn exemplar-path [record key]
  "Pfad der Vorlage, zu deren Exemplar der Knoten key gehört (er selbst oder ein Vorfahre), sonst nil. Die
  Pfadleiste kennzeichnet so ein Exemplar; Änderungen darin sind Überschreibungen der Szene."
  (if (not (and record record.instance)) nil
      (let [nodes (or record.instance.nodes [])]
        (var current (node-of-key record key))
        (var found nil)
        (for [_ 1 64 &until (or found (not current))]
          (if current.prefab (set found current.prefab)
              (set current (and current.parent (. nodes current.parent)))))
        found)))

(fn glb-cache [record]
  (when (not record.glb-cache) (set record.glb-cache {}))
  record.glb-cache)

(fn template-block [record key]
  "Der Block, den die Vorlage dem Exemplar oder Kind key gibt (geschachtelte Vorlagen samt ihrer override aufgelöst,
  ohne die Zeilen der Szene selbst), sonst nil. Liest die Vorlage über denselben Leser wie das Aufstellen. Erbe:
  für einen Knoten einer glb (@Name) der Block, den er aus der glb mitbringt (scene_inherit.glb-block)."
  (if (inherit.node-name key)
      (and record record.doc
           (inherit.glb-block (glb-cache record) scenes.document-reader record.doc.data key (or record.structure 0)))
  (let [head (and record record.doc key (key:match "^[^/]+"))
        block (and head (. record.doc.data.by-key head))
        path (and block block.prefab block.prefab.path)
        (blocks _cause) (if path (sn.prefab-blocks scenes.document-reader path head))]
    (var found nil)
    (each [_ candidate (ipairs (or blocks [])) &until found]
      (when (= candidate.key key) (set found candidate)))
    found)))

(fn import-children [record]
  "Erbe: die Zeilen import der Szene mit den Knoten ihrer glb (scene_inherit.import-children), für den Szenenbaum."
  (when (and record record.doc)
    (inherit.import-children (glb-cache record) scenes.document-reader record.doc.data (or record.structure 0))))

(fn field-state [record data unit component field occurrence]
  "Erbe je Feld für den Inspektor (:field-state): nil für eigene Entities. occurrence zählt
  mehrere Exemplare derselben Art einzeln."
  (inherit.field-state data unit component field (template-block record unit) occurrence))

(fn settle-field [record data unit component field occurrence]
  "Nach einer Änderung im Inspektor: Gleicht der Wert dem geerbten, der Befehl, der die Abweichung herausnimmt (mit
  demselben Vorkommen)."
  (let [source (template-block record unit)]
    (inherit.settle data unit component field source
                    (and record.doc (documents.value-at record.doc unit component field occurrence))
                    occurrence)))

(fn cleanup-command [record data unit component occurrence]
  "Nach dem Zurücksetzen: leere Zeile und leeren Block entity @Knoten mitnehmen (dasselbe Vorkommen)."
  (inherit.cleanup data unit component (template-block record unit) occurrence))

;; Während eines Neubaus der Baumzeilen: jede Vorlage einmal lesen, gleich wie viele Exemplare sie hat. Außerhalb liest
;; jeder Aufruf frisch; der nächste Neubau sieht also jede Änderung der Datei oder des Reiters der Vorlage.
(var pass-reader nil)

(fn template-pass [on]
  "Beginnt (on) oder beendet einen Neubau der Baumzeilen; `template-children` liest in dieser Zeit jede Vorlage einmal."
  (set pass-reader
       (when on
         (let [base scenes.document-reader
               seen {}]
           {:glb-nodes base.glb-nodes :model-node base.model-node :model-bounds base.model-bounds
            :scene-document (fn [path]
                              (when (not (. seen path))
                                (let [(document cause) (base.scene-document path)]
                                  (tset seen path {: document : cause})))
                              (let [entry (. seen path)]
                                (values entry.document entry.cause)))}))))

(fn template-children [record key]
  "Die Kinder des Exemplars key aus seiner Vorlage, geschachtelt: je {:id :label :block :children}. Quelle ist
  `sn.prefab-blocks` (wie `template-block`), die Eltern aus der Komponente parent der aufgelösten Blöcke. nil ohne
  Block oder ohne prefab. Der Szenenbaum führt diese Zeilen."
  (let [block (and record record.doc (. record.doc.data.by-key key))
        path (and block block.prefab block.prefab.path)
        (blocks _cause) (if path (sn.prefab-blocks (or pass-reader scenes.document-reader) path key))]
    (when (and block blocks)
      (let [children {}
            ;; Die Zeilen `remove <Kind>` der Szene: Das Kind samt seinem Zweig steht nicht im Exemplar.
            gone {}]
        (each [_ remove (ipairs (or block.removes []))]
          (when (not remove.component) (tset gone (.. key "/" remove.target) true)))
        (each [_ candidate (ipairs blocks)]
          (let [parent (. candidate.by-component :parent)
                parent-values (and parent parent.values)
                target (and parent-values (. parent-values :entity))]
            (when target
              (when (not (. children target)) (tset children target []))
              (table.insert (. children target) candidate))))
        (var build nil)
        (set build (fn [parent]
                     (icollect [_ candidate (ipairs (or (. children parent) []))]
                       (when (not (. gone candidate.key))
                         {:id candidate.key :label (or candidate.name candidate.key) :block candidate
                          :children (build candidate.key)}))))
        (build key)))))

(fn reloaded? [record]
  "Ob das Exemplar seit dem letzten Blick neu aufgestellt wurde (F6, `scenes.refresh` → `renew`: fill setzt
  instance.sources neu). Merkt die neuen Quellen und zählt die Fassung der Vorschau; der Baum und der Inspektor der
  Anwendung bauen daran neu, damit ein neuer Vorlagenwert sofort erscheint."
  (when (and record record.instance)
    (let [sources record.instance.sources]
      (when (not= record.sources sources)
        (set record.sources sources)
        (set record.structure (if record.structure (+ record.structure 1) 1))
        true))))

(fn structure-version [record]
  "Wie oft das Exemplar neu aufgestellt wurde (F6); eine Zahl für den Vergleich der Oberfläche."
  (or (and record record.structure) 0))

(fn adopt-reload [record]
  "Nach einem Neuaufstellen (F6): Rahmen, Teilbaum, Kontext, Hervorheben und Griff an den neuen Knoten ausrichten.
  Das Dokument bleibt, wie es ist; nur die Vorschau folgt der Datei. Der Aufrufer hat `reloaded?` schon gemeldet
  (es merkt sich die neuen Quellen und meldet sie nur einmal)."
  (settle record)
  (refresh-targets record)
  (gizmo.resync!)
  true)

(fn member-set [record root]
  "Kennungen des Teilbaums unter root (root eingeschlossen), aus den Eltern der aufgestellten Knoten."
  (let [nodes (or record.instance.nodes [])
        members {}]
    (each [_ node (ipairs nodes)]
      (when node.key
        (var current node)
        (var inside false)
        (for [_ 1 64 &until (or inside (not current))]
          (if (= current.key root) (set inside true)
              (set current (and current.parent (. nodes current.parent)))))
        (when inside (tset members node.key true))))
    members))

(fn root-frame [record key]
  (let [node (node-of-key record key)]
    (when (and node (vector? node.position))
      (sn.matrix-of node.position (if (vector? node.rotation) node.rotation [0 0 0]) [1 1 1]))))

(fn root-scaled? [record]
  "Ob die isolierte Wurzel eine Skala trägt (sie gehört nicht zum Bezugsrahmen; die Pfadleiste weist darauf hin)."
  (let [node (and record record.iso-root (node-of-key record record.iso-root))
        s (and node (vector? node.scale) node.scale)]
    (and s (or (> (math.abs (- (. s 1) 1)) 1e-6) (> (math.abs (- (. s 2) 1)) 1e-6)
               (> (math.abs (- (. s 3) 1)) 1e-6)))))

(fn file-hidden? [node]
  (or node.probe-holder
      (= (scenes.property-flag (and node.properties node.properties.visible)) false)))

(set show-hidden
     (fn [record]
       "Blendet wieder ein, was der Modus selbst ausgeblendet hat (der Stand visible der Datei bleibt). Was die Datei
       inzwischen verbirgt (Auge im Baum, Rückgängig während des Modus), bleibt aus."
       (when record.iso-hidden
         (let [hidden-by-file {}]
           (each [_ node (ipairs (or (and record.instance record.instance.nodes) []))]
             (when (and node.entity (file-hidden? node)) (tset hidden-by-file node.entity true)))
           (each [_ entity (ipairs record.iso-hidden)]
             (when (and (alive? entity) (not (. hidden-by-file entity))) (engine.set-visible entity true)))))
       (set record.iso-hidden nil)))

(fn apply-context [record]
  "Kontext aus: alles außerhalb des Teilbaums ausblenden (Kollision bleibt). Nur, was sichtbar war, wird gemerkt."
  (show-hidden record)
  (when (and record.iso-members (= (context-level record) :off))
    (let [hidden []]
      (each [_ node (ipairs (or record.instance.nodes []))]
        (let [entity node.entity
              key (node-key record node)]
          (when (and (alive? entity) (not (and key (. record.iso-members key))) (not (file-hidden? node)))
            (engine.set-visible entity false)
            (table.insert hidden entity))))
      (set record.iso-hidden hidden))))

(set root-camera (fn [record]
  "Vorgabe der Kamera einer Wurzel: Dreiviertelansicht auf die Mitte des Teilbaums, im Raum der Wurzel."
  (var count 0)
  (var sx 0) (var sy 0) (var sz 0)
  (local points [])
  (each [_ node (ipairs (or record.instance.nodes []))]
    (when (and node.key (. record.iso-members node.key) (node-position node))
      (let [(x y z) (to-root record (. node.position 1) (. node.position 2) (. node.position 3))]
        (table.insert points [x y z])
        (set count (+ count 1))
        (set sx (+ sx x)) (set sy (+ sy y)) (set sz (+ sz z)))))
  (let [cx (/ sx (math.max count 1)) cy (/ sy (math.max count 1)) cz (/ sz (math.max count 1))]
    (var radius 0)
    (each [_ p (ipairs points)]
      (let [dx (- (. p 1) cx) dy (- (. p 2) cy) dz (- (. p 3) cz)]
        (set radius (math.max radius (math.sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))))
    (let [r (math.max 1.5 (+ 0.5 radius))]
      {:eye [(+ cx (* 0.9 r)) (+ cy (* 0.7 r)) (+ cz (* 1.8 r))]
       :target [cx cy cz] :fov (or record.camera.fov 55) :near 0.1 :far FAR}))))

(set save-camera
     (fn [record]
       "Sichert die Kamera des Datensatzes: im Isoliermodus die der Wurzel, sonst die der Szene."
       (if record.iso-root
           (do (when (not (. state.iso-cameras record.path)) (tset state.iso-cameras record.path {}))
               (tset (. state.iso-cameras record.path) record.iso-root (camera-copy record.camera)))
           (tset state.cameras record.path (camera-copy record.camera)))))

(set settle
     (fn [record]
       "Wendet die Kette des Pfads an: Glieder, deren Entity fehlt oder aus dem Teilbaum davor fiel, fallen weg (mit
       Meldung in iso-notice); Rahmen, Teilbaum, Kontext und Kamera folgen. Liefert die Zahl weggefallener Glieder."
       (let [info (isolation record.path)
             chain (or (and info info.chain) [])
             before record.iso-root]
        (if (and (not info) (not before))
         0
         (do
         (var keep 0)
         (var members nil)
         (var stop false)
         (each [index key (ipairs chain) &until stop]
           (if (and (node-of-key record key) (or (= index 1) (and members (. members key))))
               (do (set keep index) (set members (member-set record key)))
               (set stop true)))
         (local dropped (- (length chain) keep))
         (when (> dropped 0)
           (set record.iso-notice {:dropped dropped :name (tostring (. chain (+ keep 1)))})
           (for [index (length chain) (+ keep 1) -1] (table.remove chain index)))
         (local root (. chain keep))
         (save-camera record)
         (if root
             (do (set record.iso-root root)
                 (set record.iso-members members)
                 (set record.iso-frame (root-frame record root)))
             (do (set record.iso-root nil)
                 (set record.iso-members nil)
                 (set record.iso-frame nil)
                 (when info (tset state.isolation record.path nil))))
         (when (not= root before)
           (let [stored (if root
                            (. (or (. state.iso-cameras record.path) {}) root)
                            (. state.cameras record.path))]
             (set record.camera (camera-copy (if (valid-camera? stored) stored
                                                 root (root-camera record)
                                                 (default-camera record.instance))))))
         (apply-context record)
         (apply-camera record)
         (set record.iso-version (+ (or record.iso-version 0) 1))
         dropped)))))

(fn isolate [record key]
  "Isoliert key (eine Ebene tiefer, wenn schon isoliert: dann nur ein Kind im Teilbaum). Kein Schritt der Geschichte.
  Liefert die Wurzel oder nil und den Grund."
  (if (not (and key (node-of-key record key))) (values nil (t :ed.scene_edit.isolate_missing))
      (= key record.iso-root) (values nil (t :ed.scene_edit.isolate_same))
      (outside? record key) (values nil (t :ed.scene_edit.isolate_outside))
      (do
        (when (not (isolation record.path)) (tset state.isolation record.path {:chain [] :context :off}))
        (table.insert (. (isolation record.path) :chain) key)
        (settle record)
        (when (and record.selected (outside? record record.selected)) (select-key record nil))
        (refresh-targets record)
        key)))

(fn leave [record depth]
  "Geht auf die Tiefe depth (0: die ganze Szene; ohne Angabe eine Ebene hinaus). Liefert die neue Tiefe."
  (let [chain (isolation-chain record)
        wanted (math.max 0 (math.min (length chain) (or depth (- (length chain) 1))))]
    (for [index (length chain) (+ wanted 1) -1] (table.remove chain index))
    (settle record)
    (refresh-targets record)
    wanted))

(fn set-context [record level]
  "Kontextstufe :off (ausgeblendet) oder :visible (sichtbar, nicht wählbar)."
  (let [info (isolation record.path)]
    (when info
      (set info.context (if (= level :visible) :visible :off))
      (apply-context record)
      (set record.iso-version (+ (or record.iso-version 0) 1))
      info.context)))

(fn forget-isolation [path]
  "Dokument geschlossen: der Isoliermodus des Pfads endet (Kamera und Auswahl bleiben wie bisher im Bestand)."
  (tset state.isolation path nil))

(fn take-notice [record]
  (let [notice (and record record.iso-notice)]
    (when notice (set record.iso-notice nil))
    notice))

(fn parent-allowed? [record key target]
  "Umhängen im Isoliermodus: nur innerhalb des Teilbaums, die Wurzel selbst nicht (sie gehört zur äußeren Szene).
  nil und Grund, wenn gesperrt."
  (if (not record.iso-root) true
      (or (= key record.iso-root) (outside? record key)) (values nil (t :ed.scene_edit.isolate_no_reparent))
      (or (= target nil) (outside? record target)) (values nil (t :ed.scene_edit.isolate_no_reparent))
      true))

;;; Befehle auf der Auswahl (über das Dokumentmodell)

(fn draw-id []
  (math.random 0 16777215))

(fn changed [s entry command]
  (if s
      (session-lib.replace s entry command)
      (documents.replace entry.doc command)))

(fn single [s entry command]
  (if s
      (session-lib.run s entry command)
      (documents.run entry.doc command)))

(fn end-drag! [session entry]
  "Beendet einen laufenden Griffzug als eigenen Schritt. Für Befehle, die die Auswahl ändern: Sonst gehörte ihr Befehl der
  offenen Gruppe des Zugs, und dessen Abbruch (die Auswahl wechselt, der Griff wird weggenommen) nähme ihn wieder zurück,
  obwohl er ausgeführt meldet. Dieselbe Folge wie am Ende eines Zugs in editor_scene: erst
  der Zug, dann die Sitzung."
  (when (gizmo.dragging?)
    (gizmo.finish!)
    (when session (session-lib.end-group session entry))))

(fn add-entity [session entry record after parent extra options]
  "Neue Entity hinter der genannten Kennung (sonst am Ende) mit leerer Lage; mit parent als Kind dieser Kennung
  (Lage relativ zum Elternteil). extra (freiwillig): weitere Komponenten {:name :fields}. options (freiwillig): :name (Vorgabe „Entity“) und :position (Vorgabe 0,0,0), etwa für den
  Eintrag „Reflexionsprobe“ am Zielpunkt der Ansicht. Liefert ihre Kennung."
  (end-drag! session entry)
  (let [options (or options {})
        doc entry.doc
        id (sd.new-id doc draw-id)
        components [{:name :transform :fields {:position (or options.position [0 0 0])}}]
        ;; Im Isoliermodus wird jede neue Entity Kind der Wurzel, wenn keine Eltern genannt sind.
        parent (or parent record.iso-root)]
    (when parent (table.insert components {:name :parent :fields {:entity parent}}))
    (each [_ component (ipairs (or extra []))] (table.insert components component))
    (if (not id)
        (values nil (t :ed.scene_edit.no_free_id))
        (let [(units reason) (changed session entry
                                      {:do :add-entity :entity id :name (or options.name "Entity")
                                       :components components
                                       :after after})]
          (if units
              (do (select-key record id) id)
              (values nil reason))))))

;; Kopierhilfen des Duplizierens stehen in scene_clipboard.fnl (auch für Einfügen).
(local clipboard (require :scene_clipboard))
(local scene-text (require :scene_text))

(fn parent-key-of [block]
  "Die Kennung im Feld entity der Komponente parent eines Blocks, sonst nil."
  (let [parent (and block block.by-component (. block.by-component :parent))]
    (and parent parent.values (. parent.values :entity))))

(fn subtree [data key]
  "Die Nachfahren von key in der Datei (Blöcke, deren Kette über parent zu key führt, auch über ein Kind eines
  Exemplars key/…), in Dateifolge, je mit ihrer Tiefe unter key: Liste {:block :depth}. key selbst gehört nicht dazu."
  (let [result []
        prefix (.. key "/")]
    (each [_ block (ipairs (or data.entities []))]
      (when (not= block.key key)
        (var current (parent-key-of block))
        (var depth 1)
        (var found false)
        (for [_ 1 64 &until (or found (not current))]
          (if (or (= current key) (= (current:sub 1 (length prefix)) prefix)) (set found true)
              ;; Ein Elternteil kind/inner (Kind eines Exemplars im Teilbaum) hat keinen eigenen Block: weiter beim
              ;; Exemplar kind.
              (let [above (or (. data.by-key current) (. data.by-key (current:match "^[^/]+")))]
                (set depth (+ depth 1))
                (set current (and above (parent-key-of above))))))
        (when found (table.insert result {: block : depth}))))
    result))

(fn in-group [session entry label body]
  "Führt body als einen Schritt der Geschichte aus (eine Gruppe, ein Rückgängig). Liefert body seinen Fehler (nil und
  Grund), ist die Gruppe ganz zurückgenommen."
  (if session (session-lib.begin-group session entry label) (documents.begin-group entry.doc label))
  (let [(result reason) (body)]
    (if result
        (do (if session (session-lib.end-group session entry) (documents.end-group entry.doc))
            (values result reason))
        (do (if session (session-lib.cancel-group session entry) (documents.cancel-group entry.doc))
            (values nil reason)))))

(fn duplicate [session entry record]
  "Kopiert die gewählte Entity samt ihren Kindern (eigene Kennungen, keine Vorlagenkinder, kein @Knoten) hinter ihren
  Teilbaum, als ein Schritt der Geschichte (wie Godot, Unity und Unreal). Ein Exemplar
  einer Vorlage bleibt ein Exemplar: prefab und seine Abweichungen (overrides, removes) kommen mit (Strg+D). Nur die
  Kopie der Wurzel bekommt einen neuen Namen; die Kinder behalten ihren unter der neuen Wurzel."
  (end-drag! session entry)
  (let [key record.selected
        data entry.doc.data
        block (and key (. data.by-key key))
        below (if block (subtree data key) [])
        blocked (accumulate [found nil _ item (ipairs below) &until found]
                  (when (or item.block.node (not item.block.id)) item.block))]
    (if (not key) (values nil (t :ed.scene_edit.no_selection))
        (not block) (values nil (t :ed.scene_edit.not_in_file {:key (tostring key)}))
        ;; Die Kopie der Wurzel läge außerhalb des Teilbaums (ausgeblendet, nicht wählbar).
        (= key record.iso-root) (values nil (t :ed.scene_edit.isolate_no_duplicate_root))
        block.node (values nil (t :ed.scene_edit.no_duplicate_node))
        (not block.id) (values nil (t :ed.scene_edit.no_duplicate_id))
        blocked (values nil (t :ed.scene_edit.no_duplicate_child_node))
        (let [renamed {}
              used {}
              fresh-id (fn []
                         ;; new-id sieht die noch nicht angelegten Kopien nicht; deshalb hier gegen sie prüfen.
                         (var found nil)
                         (for [_ 1 16 &until found]
                           (let [candidate (sd.new-id entry.doc draw-id)]
                             (when (and candidate (not (. used candidate))) (set found candidate))))
                         (when found (tset used found true))
                         found)
              id (fresh-id)]
          (when id (tset renamed key id))
          (var missing (not id))
          (each [_ item (ipairs below) &until missing]
            (let [fresh (fresh-id)]
              (if fresh (tset renamed item.block.key fresh) (set missing true))))
          (if missing
              (values nil (t :ed.scene_edit.no_free_id))
              (let [last (let [item (. below (length below))] (if item item.block.key key))
                    sources (let [list [block]]
                              (each [_ item (ipairs below)] (table.insert list item.block))
                              list)
                    (ok reason)
                    (in-group session entry (t :ed.scene_edit.duplicate_label)
                              (fn []
                                (var failure nil)
                                (var after last)
                                (each [_ source (ipairs sources) &until failure]
                                  (let [new-id (. renamed source.key)
                                        name (if (= source block) (clipboard.copy-name entry.doc.data block.name) source.name)
                                        (units why) (single session entry
                                                            (clipboard.copy-command source new-id name after
                                                                                    renamed))]
                                    (if units (set after new-id) (set failure why))))
                                (if failure (values nil failure) true)))]
                (if ok
                    (do (select-key record id) id)
                    (values nil reason))))))))

(fn reference-commands [data keys]
  "Befehle, die jeden Verweis auf die Kennungen in keys (Menge) leeren: ein Feld der Art entity zurücksetzen, aus
  einer Liste die Einträge nehmen (der letzte nimmt das Feld heraus, wie ✕ im Inspektor), parent lösen. Dazu die
  Verweiser außerhalb von keys als Texte „kennung (Komponente.Feld)“ für die Statuszeile; Verweise innerhalb des
  gelöschten Teilbaums fallen mit ihm und werden nicht genannt. Ein Eintrag einer Liste, der eine dieser Entities
  beim eindeutigen Namen nennt, fällt mit (nur hier; das Dokument sperrt nur über Kennungen)."
  (let [commands []
        shown []]
    (each [_ hit (ipairs (scene-text.referrers data keys true))]
      (let [unit (if hit.entity.node (.. "@" hit.entity.node) hit.entity.key)
            occurrence (when (> hit.count 1) hit.occurrence)]
        ;; parent innerhalb des Teilbaums bleibt (die Kinder fallen ohnehin, die tiefsten zuerst); einen anderen Verweis
        ;; innerhalb leeren, sonst sperrte er das Herausnehmen eines tieferen Ziels (Npc.goal der Wurzel auf ihr Kind).
        (when (not (and (= hit.component :parent) (. keys unit)))
          (table.insert commands
                        (if (= hit.component :parent) {:do :remove-component :entity unit :component :parent}
                            (and hit.list? (> (length hit.kept) 0))
                            {:do :set-field :entity unit :component hit.component :field hit.field :value hit.kept
                             : occurrence}
                            {:do :reset-field :entity unit :component hit.component :field hit.field : occurrence})))
        (when (not (. keys unit))
          (table.insert shown (.. unit " (" hit.component "." hit.field ")")))))
    (values commands shown)))

(fn delete [session entry record label]
  "Nimmt die gewählte Entity samt ihren Kindern heraus (auch @Knoten und Vorlagenkinder), als ein Schritt der
  Geschichte: erst werden alle Verweise auf eine der herausgenommenen Entities geleert (wie Godot
  und Unity löscht Löschen auch ein Ziel), dann die tiefsten zuerst herausgenommen, damit kein Kind auf ein schon
  entferntes Elternteil zeigt. Liefert true und die Liste der Verweiser außerhalb des
  Teilbaums (für die Statuszeile) oder nil und den Grund; dann ändert sich nichts."
  (end-drag! session entry)
  (let [key record.selected
        data entry.doc.data
        below (if key (subtree data key) [])]
    (if (not key)
        (values nil (t :ed.scene_edit.no_selection))
        (let [order (icollect [_ item (ipairs below)] item)
              keys {key true}]
          (table.sort order (fn [a b] (> a.depth b.depth)))
          (each [_ item (ipairs below)] (tset keys item.block.key true))
          (let [(clearing shown) (reference-commands data keys)
                (units reason)
                (in-group session entry (or label (t :ed.scene_edit.delete_label))
                          (fn []
                            (var failure nil)
                            (each [_ command (ipairs clearing) &until failure]
                              (let [(done why) (single session entry command)]
                                (when (not done) (set failure why))))
                            (each [_ item (ipairs order) &until failure]
                              (let [(done why) (single session entry {:do :remove-entity :entity item.block.key})]
                                (when (not done) (set failure why))))
                            (if failure (values nil failure)
                                (single session entry {:do :remove-entity :entity key}))))]
            (if units
                (do (select-key record nil) (values true shown))
                (values nil reason)))))))

(fn referrers-text [shown]
  "Die Verweiser aus delete für die Statuszeile: alle mit Komma, ab sechs die ersten fünf und die Zahl der übrigen
  (wie die Meldung des Dokuments)."
  (if (> (length shown) 5)
      (t :ed.scene_edit.referrers_more {:list (table.concat [(table.unpack shown 1 5)] ", ") :n (- (length shown) 5)})
      (table.concat shown ", ")))

;;; Kopieren, Ausschneiden, Einfügen als Szenentext (scene_clipboard.fnl)

(fn copy-text [entry record]
  "Szenentext der gewählten Entity samt Kindern für die Zwischenablage, oder nil und der Grund."
  (if (not record.selected) (values nil (t :ed.scene_edit.no_selection))
      (clipboard.copy-text entry.doc.data record.selected)))

(fn cut [session entry record]
  "Ausschneiden: der Szenentext der Auswahl, dann Löschen als ein Schritt der Geschichte („Ausschneiden“). Liefert den
  Text und die Liste der Verweiser, deren Verweise das Löschen geleert hat, erst, wenn es gelang."
  (let [(text reason) (copy-text entry record)]
    (if (not text) (values nil reason)
        (let [(ok why) (delete session entry record (t :ed.scene_edit.cut_label))]
          (if ok (values text why) (values nil why))))))

(fn last-of-subtree [data key]
  "Die Kennung des letzten Blocks von key und seinen Nachfahren in der Datei (hinter ihm kommt Eingefügtes), sonst nil."
  (let [below (subtree data key)
        item (. below (length below))]
    (if item item.block.key
        (. data.by-key key) key
        nil)))

(fn paste [session entry record text sibling]
  "Fügt den Szenentext text ein: als letztes Kind der Auswahl (wie Godot, Strg+V), mit sibling als Bruder hinter ihr;
  ohne Auswahl oben (im Isoliermodus unter der Wurzel). Ein Schritt der Geschichte; die erste eingefügte Wurzel wird
  gewählt. Liefert ihre Kennung und die Zahl der Wurzeln oder nil und den Grund."
  (end-drag! session entry)
  (let [data entry.doc.data
        key record.selected
        block (and key (. data.by-key key))
        (parent after problem)
        (if (not key) (if record.iso-root
                          (values record.iso-root (last-of-subtree data record.iso-root) nil)
                          (values nil nil nil))
            (and (not block) (key:find "^@") (not sibling)) (values key nil nil)
            (not block) (values nil nil (if (key:find "/" 1 true) (t :ed.scene_edit.paste_template)
                                            (key:find "^@") (t :ed.scene_edit.paste_beside_node)
                                            (t :ed.scene_edit.not_in_file {:key key})))
            (not sibling) (values key (last-of-subtree data key) nil)
            block.node (values nil nil (t :ed.scene_edit.paste_beside_node))
            (or (= key record.iso-root)) (values nil nil (t :ed.scene_edit.paste_outside))
            ;; Hinter den Teilbaum, soweit er direkt dahinter steht (ein Kind weit hinten in der Datei
            ;; zählt nicht, sonst landete der Bruder hinter anderen Geschwistern).
            (values (parent-key-of block) (. (scene-text.behind data key {}) :key) nil))]
    ;; Ein Knoten der glb ohne eigenen Block: als Kind (parent entity=@Knoten), ans Ende der Datei.
    (if problem (values nil problem)
        (let [(plan reason) (clipboard.paste-plan data text {: parent : after
                                                             :new-id (fn [] (sd.new-id entry.doc draw-id))})]
          (if (not plan) (values nil reason)
              (let [(ok why) (in-group session entry (t :ed.scene_edit.paste_label)
                                       (fn []
                                         (var failure nil)
                                         (each [_ command (ipairs plan.commands) &until failure]
                                           (let [(units reason) (single session entry command)]
                                             (when (not units) (set failure reason))))
                                         (if failure (values nil failure) true)))]
                (if ok
                    (let [first (. plan.roots 1)]
                      (select-key record first)
                      (values first (length plan.roots)))
                    (values nil why))))))))

(fn required-fields [name]
  (let [component (cv.component name)]
    (icollect [_ field (ipairs (or (and component component.fields) []))]
      (when field.required field.name))))

(fn addable-components []
  "Komponenten, die sich ohne Pfadangabe anlegen lassen; body bekommt kind=static (die übrigen Pflichtfelder
  brauchen eine Datei und der Editor rät sie nicht)."
  (icollect [_ name (ipairs (cv.component-names))]
    (let [required (required-fields name)]
      (when (and (not (cv.hidden? name)) (not (cv.required? name))
                 (or (= (length required) 0)
                     (and (= name :body) (= (length required) 1) (= (. required 1) :kind))))
        name))))

(fn component-fields [name]
  (if (= name :body) {:kind :static} {}))

(fn components-of [record key]
  "Die Komponenten einer Einheit; am Kind eines Exemplars auch die der Vorlage ohne eigene Zeile."
  (and key record.doc
       (model.component-names record.doc.data key nil (template-block record key))))

(fn field-value [record key component field]
  "Der gelesene Wert eines Felds einer Einheit im Dokument oder nil."
  (and key record.doc (documents.value-at record.doc key component field)))

(fn component-count [block name]
  "Wie oft die Art im Block steht."
  (accumulate [count 0 _ component (ipairs (or (and block block.components) []))]
    (if (= (tostring component.name) (tostring name)) (+ count 1) count)))

(fn carries? [record key name]
  "Ob die Einheit die Art gerade trägt (am Kind eines Exemplars auch die der Vorlage, ohne `remove`). Nur dann füllt
  „+ Komponente“ auf: Eine mit `remove @Knoten komp` herausgenommene holt der alte Weg zurück, ohne Vorgaben des
  Menüs."
  (var found false)
  (each [_ other (ipairs (or (components-of record key) [])) &until found]
    (when (= (tostring other) (tostring name)) (set found true)))
  found)

(fn add-component [session entry record name]
  "Hängt eine Komponente an die Auswahl; eine Verhaltensart darf mehrfach stehen (neue Zeile hinter der letzten),
  eine Datenkomponente der Engine nicht (scene_text lehnt sie ab). Bringt die Quelle (Vorlage, glb) die Art schon und
  trägt die Einheit sie gerade, füllt der Weg erst leere Zeilen auf, bis die neue ein Vorkommen mehr ist als die
  Quelle hat: Die Laufzeit schichtet Rang gegen Rang (scene_nodes.layer), eine neue Zeile ohne die Ränge davor hätte
  keine Wirkung. Sonst der einzelne Befehl: Eine herausgenommene Engine-Komponente kommt
  nur als `remove`-Zeile zurück, keine zweite Zeile und keine Menüvorgaben wie kind=static. Alles ein Schritt
  der Geschichte."
  (let [key record.selected
        own? (and (= (type key) :string) (not (key:find "/" 1 true)))
        own-block (and own? (and entry entry.doc (. entry.doc.data.by-key key)))
        source (and own? (template-block record key))
        ;; Auffüllen nur für Arten, die mehrfach stehen dürfen (Spielkomponenten), und nur, wenn die Einheit die Art
        ;; gerade trägt; Engine-Komponenten sind einmalig, eine herausgenommene holt der Befehl selbst zurück.
        fill? (and (not (cv.component (tostring name))) (carries? record key name))
        own (component-count own-block name)
        wanted (if fill? (math.max own (component-count source name)) own)
        fills (math.max 0 (- wanted own))
        add (fn [fields] (single session entry {:do :add-component :entity key :component name :fields fields}))]
    (if (not key)
        (values nil (t :ed.scene_edit.no_selection))
        (= fills 0)
        (let [(units reason) (add (component-fields name))]
          (if units true (values nil reason)))
        (in-group session entry nil
                  (fn []
                    (var failure nil)
                    (for [_ 1 fills &until failure]
                      (let [(units reason) (add {})]
                        (if units nil (set failure reason))))
                    (if failure (values nil failure) (add (component-fields name))))))))

(fn child-key? [key]
  "Ob die Kennung ein Kind eines Exemplars nennt (kennung/pfad); @Knoten und eigene Kennungen haben keinen /."
  (and (= (type key) :string) (not= nil (key:find "/" 1 true))))

(fn commented-line? [data component block]
  "Ob eine Komponentenzeile einen Kommentar trägt: am Zeilenende oder als Kommentarzeile direkt darüber (demselben
  Besitzer). Solche Zeilen nimmt auch die Aufräumung nicht (Kommentare bleiben immer)."
  (or (and component.line component.line.tail (not= nil (component.line.tail:find "#" 1 true)))
      (let []
        (var at nil)
        (each [index other (ipairs data.lines) &until at]
          (when (= other component.line) (set at index)))
        (let [above (and at (. data.lines (- at 1)))]
          (and above (= above.kind :comment) (or (= above.owner block) (= above.owner nil)))))))

(fn named-lines [block name]
  "Die Zeilen der Art im Block in Dateifolge."
  (icollect [_ component (ipairs (or (and block block.components) []))]
    (when (= (tostring component.name) (tostring name)) component)))

(fn source-occurrence-error [record key name occurrence source-total]
  "Der Grund, aus dem ein Vorkommen nicht einzeln herausgeht, oder nil: Bringt die Quelle (Vorlage, glb) dieses
  Vorkommen (Rang gegen Rang, wie scene_nodes.layer schichtet), bliebe es zurück, und ein eigenes Vorkommen dahinter
  rückte still auf seinen Rang und verschmölze mit ihm. Ein Vorkommen der Quelle lässt sich nicht einzeln
  herausnehmen; am Kind eines Exemplars gilt die Zeile override ohnehin für die ganze Art (kein
  stilles Verschmelzen)."
  (when (and occurrence (not (child-key? key)) (> source-total 0) (<= occurrence source-total))
    (if (inherit.node-name key)
        (t :ed.scene_edit.glb_occurrence {:name (tostring name) :occurrence occurrence})
        (let [block (and record.doc (. record.doc.data.by-key key))]
          (t :ed.scene_edit.template_occurrence
             {:name (tostring name) :occurrence occurrence
              :path (or (and block block.prefab block.prefab.path) "")})))))

(fn remove-component [session entry record name occurrence unit]
  "Nimmt die Komponente heraus; occurrence wählt bei mehreren Exemplaren derselben Art die Zeile, unit die
  Einheit (Vorgabe: die Auswahl). Ein Vorkommen aus der Quelle wird abgelehnt (source-occurrence-error). Leere
  Auffüllzeilen am Blockende, die keinen Rang mehr halten und nichts ändern, fallen mit; am @Knoten nimmt die
  Aufräumung nur die Zeile (`:line`), nie `remove @Knoten komp`, und danach den leeren, vom Editor angelegten Block.
  Alles ein Schritt der Geschichte."
  (let [key (or unit record.selected)]
    (if (not key)
        (values nil (t :ed.scene_edit.no_selection))
        (cv.required? (tostring name))
        (values nil (t :ed.scene_edit.required {:name (tostring name)}))
        ;; Eine Komponente, die eine andere der Entity voraussetzt (body braucht model), bleibt, bis jene fort ist.
        (let [users (pick.dependents (tostring name)
                                     (icollect [_ other (ipairs (or (components-of record key) []))] (tostring other)))]
          (> (length users) 0))
        (values nil (t :ed.scene_edit.needed_by
                       {:name (tostring name)
                        :users (table.concat (pick.dependents (tostring name)
                                                              (icollect [_ other (ipairs (or (components-of record key) []))]
                                                                (tostring other))) ", ")}))
        (let [source-total (component-count (template-block record key) name)
              problem (source-occurrence-error record key name occurrence source-total)]
          (if problem (values nil problem)
              (in-group session entry nil
                        (fn []
                          ;; Am @Knoten nimmt die Aufräumung nur die Zeile (:line): Ein `remove @Knoten komp` für
                          ;; die letzte Auffüllzeile nähme sonst die ganze Art der glb heraus.
                          ;; Danach fällt ein leerer, vom Editor angelegter Block wie bei settle.
                          (let [line-only (not (not (inherit.node-name key)))]
                            (var failure nil)
                            (var more true)
                            (let [(units reason) (single session entry {:do :remove-component :entity key
                                                                        :component name :occurrence occurrence})]
                              (when (not units) (set failure reason)))
                            ;; Auffüllzeilen: leer, ohne Kommentar, und ihr Rang reicht nicht über die Quelle
                            ;; hinaus — sie halten keinen Rang mehr und ändern nichts. Eine Zeile mit Inhalt oder
                            ;; ein eigenes Vorkommen dahinter bleibt (sonst verschmölze es).
                            (while (and more (not failure))
                              (let [block (and entry.doc (. entry.doc.data.by-key key))
                                    list (named-lines block name)
                                    last (. list (length list))
                                    rank (length list)]
                                (if (and last (= (length last.fields) 0) (<= rank source-total)
                                         (not (commented-line? entry.doc.data last block)))
                                    (let [(gone why) (single session entry {:do :remove-component :entity key
                                                                            :component name :occurrence rank
                                                                            :line line-only})]
                                      (if gone nil (set failure why)))
                                    (set more false))))
                            (if failure (values nil failure) true)))))))))

{: activate : deactivate : drop : current : release-all
 : camera : set-camera : reset-camera : set-view-camera : apply-camera : default-camera
 : view-mode : set-view-mode : view-direction : ortho-camera : ortho-zoom : ortho-pan
 : set-outline : select-key : selected : refresh-targets : key-at : key-of-entity : entity-of-key : entity-position : node-of-key : key-position
 : entity-alive? : selection-key : component-path : locks : locked? : gizmo-locked? : world-of
 : to-root : from-root : isolated? : isolation-chain : context-level : isolate : leave : set-context : take-notice
 : root-scaled? : parent-allowed? : outside? : forget-isolation : exemplar-path : template-block : template-children : template-pass
 : import-children : field-state : settle-field : cleanup-command
 : reloaded? : structure-version : adopt-reload
 : follow-record : add-entity : duplicate : delete : referrers-text : add-component : remove-component : copy-text : cut : paste
 : addable-components : components-of : field-value : save-state :state state :store (fn [] state)}
