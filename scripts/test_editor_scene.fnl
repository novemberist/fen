;; Drehbuch der Szenenansicht: Knoten im Baum wählen, mit dem Griff verschieben, rückgängig machen, ein Feld einer
;; Komponente im Inspektor setzen und speichern; dann die Umgebung der Szene öffnen, ein Feld setzen, rückgängig
;; machen, den Quelltext unter dem Bild zeigen (er folgt Wiederholen); in einer kleinen Szene Licht backen und wieder zur Szene. Am Ende steht eine Zeile mit dem Ergebnis.
;;   fen --editor <projekt> --script scripts/test_editor_scene.fnl --size 1280 720 --frames 900
;; Das Projekt ist eine Kopie von examples/crystal_hunt (Szene scenes/arena.scene mit der Entity player).
(local engine (require :engine))
(local kit (require :test_editor_kit))
(local app (require :editor))
(local session-lib (require :editor_session))
(local scene-edit (require :scene_edit))
(local editor-widgets (require :ui_widgets_editor))

(local env-ui (require :editor_environment))
(local probe-ui (require :editor_probe_panel))
(local code (require :ui_widgets_code))

(local SCENE "scenes/arena.scene")
(local BAKE-SCENE "scenes/bake_room.scene")
(local ENVIRONMENT "scenes/arena.environment")
(local k (kit.new "editor_scene"))

(fn entry [] (let [s (app.session)] (and s (session-lib.find-entry s SCENE))))
(fn text [] (let [e (entry)] (or (and e (session-lib.text e)) "")))
(fn record [] (scene-edit.current))
(fn has? [part] (not= nil (string.find (text) part 1 true)))
(fn inspector [] (?. (app.scene-state) :ui :inspector))
(fn env-entry [] (let [s (app.session)] (and s (session-lib.find-entry s ENVIRONMENT))))
(fn env-text [] (let [e (env-entry)] (or (and e (session-lib.text e)) "")))
(fn env-inspector [] (. (env-ui.state (app.frame)) :inspector))
(fn env-code [] (let [c (. (env-ui.state (app.frame)) :code)] (and c (engine.element? c.root) c)))

(fn gizmo-point [part]
  "Ein Punkt der Zeichenfläche auf dem Teil part des Griffs (Suche im Raster über der Ansicht), sonst nil."
  (var found nil)
  (for [y 80 490 4 &until found]
    (for [x 290 900 4 &until found]
      (when (= (engine.gizmo-hit x y) (engine.gizmo-part part)) (set found [x y]))))
  found)

(fn now [line]
  "Setzt die Kurzform line als nächsten Schritt (für Ziele, die erst im Ablauf feststehen)."
  (k.input line)
  (table.insert k.steps 2 (table.remove k.steps)))

(fn row-point [component field insp fraction]
  "Punkt im Eingabefeld der Zeile component.field im Inspektor (Einheit der Oberfläche; fraction der Breite, Vorgabe
  die Mitte), sonst nil."
  (let [insp (or insp (inspector))
        row (and insp (editor-widgets.find-row insp component field))
        root (and row row.widget row.widget.root)]
    (when (and root (engine.element? root))
      (let [(x y w h) (engine.element-rect root)] [(+ x (* (or fraction 0.5) w)) (+ y (* 0.5 h))]))))

(var original nil)
(var depth nil)

(k.plan
  (fn []
    (k.wait-for "Szene offen" (fn [] (and (entry) (record) (?. (record) :instance))))
    (k.idle 5)
    (k.later (fn [] (set original (text))))
    ;; Wählen über den Baum: Inspektor zeigt die Lage, der Griff steht an der Figur.
    (k.input "click \"Spieler\"")
    (k.wait-for "Spieler gewählt" (fn [] (= (scene-edit.selected (record)) "player")))
    (k.idle 5)
    (k.later (fn []
               (k.check "Inspektor zeigt die Lage"
                        (not= nil (let [insp (inspector)] (and insp (editor-widgets.find-row insp :transform :position)))))
               (k.check "Griff sichtbar" (engine.gizmo-visible?))
               (set depth (session-lib.undo-depth (app.session)))))
    ;; Verschieben mit dem Griff: Zug an der x-Achse nach rechts.
    (k.later (fn []
               (let [p (gizmo-point :x)]
                 (k.check "x-Achse des Griffs gefunden" p)
                 (when p
                   (now (string.format "drag %d %d %d %d 12" (. p 1) (. p 2) (+ (. p 1) 80) (. p 2)))))))
    (k.idle 5)
    (k.later (fn []
               (k.check "Lage in der Datei geändert" (not (has? "transform position=0,-0.35,0 scale=0.6")))
               (k.check "ein Schritt der Geschichte" (= (session-lib.undo-depth (app.session)) (+ depth 1)))))
    (k.input "key ctrl+z")
    (k.idle 3)
    (k.later (fn [] (k.check "Rückgängig stellt den Text her" (= (text) original))))
    ;; Ein Feld einer Komponente im Inspektor: Reichweite der Berührung.
    (k.later (fn []
               (let [p (row-point :touch :radius)]
                 (k.check "Feld touch.radius gefunden" p)
                 (when p
                   (now (string.format "click %d %d" (. p 1) (. p 2)))))))
    (k.input "key ctrl+a")
    (k.input "type 0.5")
    (k.input "key return")
    (k.idle 5)
    (k.later (fn [] (k.check "Feld in der Datei" (has? "touch radius=0.5"))))
    (k.input "key ctrl+s")
    (k.idle 5)
    (k.later (fn [] (k.check "gespeichert" (k.file-has? SCENE "touch radius=0.5"))))
    ;; Umgebung: Hintergrundfarbe als Text im Inspektor setzen, Rückgängig gibt die Datei zurück.
    (k.later (fn [] (app.open-document ENVIRONMENT)))
    (k.wait-for "Umgebung offen" (fn [] (and (env-entry) (env-inspector) (row-point :background :color (env-inspector)))))
    (k.later (fn []
               (set original (env-text))
               (let [p (row-point :background :color (env-inspector) 0.6)]
                 (now (string.format "click %d %d" (. p 1) (. p 2))))))
    (k.input "key ctrl+a")
    (k.input "type #203040")
    (k.input "key return")
    (k.wait-for "Farbe in der Umgebung" (fn [] (and (not= (env-text) original) (string.find (env-text) "background color="))))
    (k.later (fn [] (app.undo)))
    (k.wait-for "Rückgängig in der Umgebung" (fn [] (= (env-text) original)))
    ;; Quelltext: Der Schalter der Leiste zeigt die Datei im Skripteditor unter dem Bild; sie folgt Wiederholen.
    (k.input "click \"Quelltext\"")
    (k.idle 3)
    (k.later (fn [] (let [c (env-code)] (k.check "Quelltext zeigt die Umgebung" (and c (= (code.text c) original))))))
    (k.later (fn [] (app.redo)))
    (k.idle 3)
    (k.later (fn [] (let [c (env-code)]
                      (k.check "Quelltext folgt Wiederholen"
                               (and c (not= (env-text) original) (= (code.text c) (env-text)))))))
    (k.later (fn [] (app.undo)))
    (k.wait-for "wieder rückgängig" (fn [] (= (env-text) original)))
    (k.input "click \"Quelltext\"")
    (k.idle 3)
    (k.later (fn [] (k.check "Quelltext wieder zu" (not (. (env-ui.state (app.frame)) :source)))))
    ;; Licht backen: eine kleine Szene mit Lichtgitter und Reflexionsprobe; der Editor startet das Hauptprogramm als
    ;; Auftrag (--bake-scene), am Ende liegen .probes und der Würfel. Frist des Auftrags 30 s statt 30 min.
    (k.later (fn [] (tset engine.state :editor-bake-limit-ms 30000) (app.open-document BAKE-SCENE)))
    (k.wait-for "Backszene offen" (fn [] (let [r (record)] (and r (= r.path BAKE-SCENE) r.instance))))
    (k.later (fn [] (probe-ui.run (app.frame) nil)
               (k.check "Backauftrag gestartet" (not= nil (. engine.state :editor-bake)))))
    (k.wait-for "Backauftrag beendet" (fn [] (= nil (. engine.state :editor-bake))))
    (k.later (fn []
               (k.check "Lichtgitter gebacken" (< 0 (length (or (k.file-text "scenes/bake_room.probes") ""))))
               (k.check "Würfel gebacken" (< 0 (length (or (k.file-text "scenes/bake_room.reflections/mirror.fmip") ""))))
               (k.check "Rückmeldung in der Konsole"
                        (accumulate [found false _ line (ipairs (or (?. (app.frame) :messages) [])) &until found]
                          (not= nil (string.find (tostring (if (= (type line) :table) line.text line)) "Reflexionsproben gebacken" 1 true))))))
    ;; Zurück zur Szene für das Bild.
    (k.later (fn [] (app.open-document SCENE)))
    (k.wait-for "Szene vorn" (fn [] (and (record) (?. (record) :instance))))
    (k.idle 10)))
