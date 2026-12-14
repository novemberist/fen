;; Drehbuch für Zeitleiste, Modell mit Abläufen und Animationsgraph: In der Zeitleiste setzt die Raute eines Felds im
;; Inspektor einen Schlüssel, Strg+Z nimmt ihn zurück; der Reiter eines Modells zeigt die Abläufe der glb und leitet
;; einen gespiegelten ab (ein Schritt der Geschichte); im Animationsgraph benennt der Inspektor einen Parameter um und
;; die Datei folgt. Am Ende steht eine Zeile mit dem Ergebnis.
;;   fen --editor <projekt> --script scripts/test_editor_animation.fnl --size 1280 720 --frames 900
;; Das Projekt: scenes/yard.scene (Lampe lamp, Komponente timeline der Entity show), scenes/yard.timeline,
;; assets/models/walker.glb und assets/animations/figure.animgraph.
(local engine (require :engine))
(local kit (require :test_editor_kit))
(local app (require :editor))
(local session-lib (require :editor_session))
(local editor-widgets (require :ui_widgets_editor))
(local timeline-view (require :editor_timeline_view))
(local record-lib (require :editor_timeline_record))
(local model-ui (require :editor_model))
(local clips-ui (require :editor_model_clips))
(local graph-ui (require :editor_animgraph))

(local TIMELINE "scenes/yard.timeline")
(local MODEL "assets/models/walker.glb")
(local GRAPH "assets/animations/figure.animgraph")
(local k (kit.new "editor_animation"))

(fn f [] (app.frame))
(fn text-of [entry] (or (and entry (session-lib.text entry)) ""))
(fn has? [text part] (not= nil (string.find (or text "") part 1 true)))
(fn timeline-text [] (text-of (timeline-view.current-entry (f))))
(fn inspector [] (?. (app.scene-state) :ui :inspector))
(fn model-state [] (. (f) :model-settings))
(fn clips [] (?. (model-state) :clips))
(fn clips-text []
  (let [s (app.session)
        e (and s (session-lib.find-entry s "assets/models/walker.clips"))]
    (text-of e)))
(fn graph-state [] (graph-ui.state (f)))
(fn graph-text [] (let [s (app.session)] (text-of (and s (session-lib.find-entry s GRAPH)))))
(fn param-row [name field]
  (let [insp (. (graph-state) :inspector)]
    (and insp (editor-widgets.find-row insp (.. "parameter " name) field))))
(fn now [line]
  "Setzt die Kurzform line als nächsten Schritt (für Ziele, die erst im Ablauf feststehen)."
  (k.input line)
  (table.insert k.steps 2 (table.remove k.steps)))
(fn click-row [row]
  (let [root (and row row.widget (or row.widget.field row.widget.root))]
    (k.check "Feld gefunden" root)
    (when root
      (let [(x y w h) (engine.element-rect root)]
        (now (string.format "click %d %d" (+ x (* 0.5 w)) (+ y (* 0.5 h))))))))
(fn clip-index [name]
  (let [c (clips)]
    (accumulate [found nil index clip (pairs (or (and c c.clips) {})) &until found]
      (when (= clip.name name) index))))

(var before nil)

(k.plan
  (fn []
    ;; Zeitleiste: offen über denselben Weg wie Schnellöffnen; die Lampe gewählt, die Raute ihrer Farbe.
    (k.wait-for "Szene offen" (fn [] (?. (app.scene-state) :ui :tree)))
    (k.later (fn [] (app.open-document TIMELINE)))
    (k.wait-for "Zeitleiste offen" (fn [] (has? (timeline-text) "track gate transform.rotation")))
    (k.later (fn [] (set before (timeline-text)) (app.scene-select "lamp")))
    (k.wait-for "Inspektor der Lampe" (fn [] (let [insp (inspector)] (and insp (editor-widgets.find-row insp :light :color)))))
    (k.later (fn [] (let [insp (inspector)]
                      (k.check "Raute an der Farbe" (record-lib.key-of (f) nil "lamp" :light :color))
                      (record-lib.press-key (f) insp (editor-widgets.find-row insp :light :color)))))
    (k.wait-for "Schlüssel der Lampe" (fn [] (has? (timeline-text) "track lamp light.color")))
    (k.later (fn [] (app.undo)))
    (k.wait-for "Rückgängig in der Zeitleiste" (fn [] (= (timeline-text) before)))
    ;; Modell mit Abläufen: Bereich Animationen, Liste aus der glb, gespiegelt ableiten.
    (k.later (fn [] (model-ui.open (f) MODEL nil :clips)))
    (k.wait-for "Abläufe des Modells" (fn [] (clip-index "Gehen")))
    (k.idle 10)
    (k.later (fn []
               (let [c (clips)]
                 (k.check "Liste und Zeitleiste stehen" (and c c.tree c.timeline))
                 (set c.menu-clip (clip-index "Gehen"))
                 (clips-ui.on-menu (f) (model-state) :derive-mirrored))))
    (k.wait-for "gespiegelter Ablauf in der .clips" (fn [] (has? (clips-text) "mirror axis=x")))
    (k.idle 10)
    (k.later (fn [] (k.check "abgeleiteter Ablauf in der Liste" (clip-index "Gehen gespiegelt"))))
    ;; Animationsgraph: Parameter wählen und im Inspektor umbenennen; Verweise folgen.
    (k.later (fn [] (app.open-document GRAPH)))
    (k.wait-for "Graph offen" (fn [] (and (has? (graph-text) "parameter speed number") (. (graph-state) :surface))))
    (k.idle 5)
    (k.input "click #animgraph.parameter.speed")
    (k.wait-for "Parameter gewählt" (fn [] (param-row "speed" "name")))
    (k.later (fn [] (click-row (param-row "speed" "name"))))
    (k.input "key ctrl+a")
    (k.input "type velocity")
    (k.input "key return")
    (k.wait-for "Parameter umbenannt" (fn [] (has? (graph-text) "parameter velocity number")))
    (k.later (fn [] (k.check "Verweise folgen" (not (has? (graph-text) "speed >")))))
    (k.idle 10)))
