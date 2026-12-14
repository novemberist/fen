;; Blickmodus und Kreiszentrum der Szenenansicht: Kreiszentrum auf die Blickachse legen, Auswahl
;; fokussieren (F), Kreisen/Fliegen/Gehen umschalten, Strg und Kontextpunkt der rechten Taste, Empfindlichkeit aus den
;; Einstellungen. Die Kamerarechnung selbst steht in editor_scene_camera.fnl. Aus editor_scene.fnl ausgegliedert
;; (Grenze von 200 lokalen Namen je Lua-Datei). Auch der Reiter des Modells (editor_model) nimmt recenter-orbit und sensitivity von hier.
;;
;;   (nav-ui.install {: state : message : canvas-rect : viewport-rect})   ; editor_scene beim Laden
(local engine (require :engine))
(local {: t} (require :lang))
(local scene-edit (require :scene_edit))
(local model (require :ui_widgets_editor_model))
(local cam (require :editor_scene_camera))

;; Von install gesetzt (editor_scene): Zustand, Meldung und die Rechtecke der Ansicht. F5 lädt beide Module neu und
;; ruft install wieder.
(local deps {})
(fn state [f] (deps.state f))
(fn message [text] (deps.message text))
(fn canvas-rect [f rect window] (deps.canvas-rect f rect window))
(fn viewport-rect [f] (deps.viewport-rect f))

;;; Kamera (rechte Taste fliegen, mittlere kreisen, Umschalt+mittlere verschieben, Rad zoomen)


(local ORBIT-FALLBACK 10)
(local ORBIT-NEAR 0.5)
(local ORBIT-FAR 500)

(fn axis-distance [f]
  "Abstand des ersten Treffers der Blickachse in der Szene, sonst nil. Der Strahl geht durch die Mitte des
  Ansichtsfensters (Einheiten der Zeichenfläche, wie engine.pick sie nimmt)."
  (let [rect (canvas-rect f (viewport-rect f))
        x (+ (. rect 1) (/ (. rect 3) 2))
        y (+ (. rect 2) (/ (. rect 4) 2))
        count (engine.pick x y ORBIT-FAR)]
    (when (> count 0)
      (let [(_entity distance) (engine.pick-hit 1)]
        (when (and distance (> distance ORBIT-NEAR)) distance)))))

(fn recenter-orbit [f record]
  "Setzt das Kreizzentrum auf die Blickachse in sinnvoller Entfernung: erster Treffer in der Szene, sonst
  ORBIT-FALLBACK. Sonst stünde nach dem Fliegen an eine andere Stelle das alte Zentrum weit abseits, und das Kreisen
  wirkte unnatürlich. Eine Ansicht außerhalb der Welt (Modellreiter auf seiner Bühne, die der Strahl nicht
  trifft) nennt den Abstand selbst (record.axis-distance)."
  (let [record (or record (scene-edit.current))]
    (when record
      (let [(fx fy fz) (cam.forward-of record)
            (ex ey ez) (values (. record.camera.eye 1) (. record.camera.eye 2) (. record.camera.eye 3))
            distance (or (if record.axis-distance (record.axis-distance record) (axis-distance f)) ORBIT-FALLBACK)]
        (cam.apply-target record (+ ex (* fx distance)) (+ ey (* fy distance)) (+ ez (* fz distance)))))))

(local FOCUS-MARGIN 2.4)
(local FOCUS-FALLBACK 4)
(local FOCUS-NEAR 0.8)

(fn focus-selection [f]
  "Zentriert die Kamera auf die Auswahl (F, wie in Blender/Godot): Blickziel auf ihre Lage, Auge im selben Abstand
  davor, der aus der Hülle folgt. Die Hülle ist der Körper des Ziels (halbe Kanten, ohne seine Größe); ohne Körper
  gilt ein fester Abstand. Die Blickrichtung bleibt."
  (let [record (scene-edit.current)
        key (and record record.selected)
        (wx wy wz) (if key (scene-edit.key-position record key) (values nil nil nil))
        (x y z) (if wx (scene-edit.to-root record wx wy wz) (values nil nil nil))]
    (if (not (and record key))
        (do (message (t :app.scene.focus_no_selection)) false)
        (if (not x)
            (do (message (t :app.scene.focus_no_position)) false)
            (let [(fx fy fz) (cam.forward-of record)
                  entity (scene-edit.entity-of-key record key)
                  (hx hy hz) (if entity (engine.body-half entity) (values 0 0 0))
                  diagonal (math.sqrt (+ (* hx hx) (* hy hy) (* hz hz)))
                  wanted (if (> diagonal 0.05) (* FOCUS-MARGIN diagonal) FOCUS-FALLBACK)
                  distance (math.max FOCUS-NEAR (math.min ORBIT-FAR wanted))]
              ;; Das Ziel liegt vor der Kamera: Auge = Ziel minus Blickrichtung mal Abstand (Richtung bleibt).
              (cam.apply-target record x y z)
              (cam.apply-eye record (- x (* fx distance)) (- y (* fy distance)) (- z (* fz distance)))
              (message (t :app.scene.focused {:key (model.block-name record.doc.data key)}))
              true)))))

(fn set-nav [f nav]
  "Schaltet den Blickmodus (:orbit, :fly, :walk); Gehen setzt das Auge sofort auf Augenhöhe, der Rückweg ins
  Kreisen legt das Zentrum auf die Blickachse."
  (let [s (state f)
        before s.nav]
    (set s.nav nav)
    (if (= nav :walk)
        (let [record (scene-edit.current)] (when record (cam.walk-step record s)))
        (when (= before :walk) (cam.drop-walker s)))
    ;; Zurück aus Fliegen oder Gehen: Das Zentrum neu setzen, damit das Kreisen um das vor der Kamera
    ;; Liegende läuft, nicht um einen alten Punkt weit daneben.
    (when (and (= nav :orbit) (or (= before :fly) (= before :walk)))
      (recenter-orbit f))
    (set f.revision (+ f.revision 1))
    (message (case nav :fly (t :app.scene.nav_fly) :walk (t :app.scene.nav_walk) _ (t :app.scene.nav_orbit)))
    nav))

(fn toggle-nav [f nav]
  "Werkzeugleiste und Kürzel: derselbe Modus schaltet zurück auf Kreisen."
  (let [s (state f)]
    (set-nav f (if (= s.nav nav) :orbit nav))))

(fn ctrl-down? []
  "Strg der Tastatur (links oder rechts); der Modifier des Kontextmenüs der 3D-Ansicht."
  (or (engine.key-down? :lctrl) (engine.key-down? :rctrl)))

(fn context-point? [record mx my]
  "Ob der Zeiger auf der gewählten Entity steht (dort öffnet Strg+rechte Taste das Kontextmenü)."
  (and record.selected (= (scene-edit.key-at record mx my) record.selected)))

(fn sensitivity [f]
  "Empfindlichkeit des Umsehens und Kreisens aus den Editor-Einstellungen; 1 ist das bisherige Verhalten."
  (or (and f f.settings f.settings.editor f.settings.editor.camera) 1))

(fn install [given]
  (each [key value (pairs given)] (tset deps key value)))

{: install : ORBIT-FAR : FOCUS-MARGIN : FOCUS-NEAR : recenter-orbit : focus-selection : set-nav : toggle-nav
 : ctrl-down? : context-point? : sensitivity}
