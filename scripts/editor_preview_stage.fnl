;; Vorschauen des Editors auf einer Bühne der Engine: Materialreiter, Modellreiter und die Kleinbilder der Materialien
;; (Projekt-Dock, Materialwahl) zeigen ihren Körper in einer eigenen Ansicht mit eigenem Licht, nicht in der Welt. Die Welt (Szene, Sonne, Nebel, Schatten, Verdeckung) bleibt dabei, wie sie ist; nichts wird gemerkt und
;; zurückgestellt, und der Körper steht am Ursprung seiner Bühne.
;;
;;   (local preview-stage (require :editor_preview_stage))
;;   (local p (preview-stage.open :editor-material {:size [0 0]}))   ; Größe 0 0: folgt dem Kasten mit :view
;;   (preview-stage.set-environment p :studio)                        ; Datei unter assets/environments/
;;   (preview-stage.add p entity)  (preview-stage.set-camera p eye target 50 0.05 1000)
;;   (preview-stage.close p)
;;
;; Die drei Umgebungen sind `.environment`-Dateien des Editors (`assets/editor/environments/preview_*.environment`):
;; Sonne, Umgebungslicht und Himmelsfarben als Licht. Punktlampen gibt es nicht: Das Schlüssellicht ist die eine Sonne der
;; Bühne; ihre Gierung folgt der Ansicht (Versatz links über der Kamera), ihre Höhe steht über der Welt fest. Fülle und
;; Kante kommen aus dem Himmelsverlauf. So ist jede Seite gleich beleuchtet, und ein gerichtetes Licht skaliert mit
;; jeder Modellgröße.
(local engine (require :engine))

(local ENVIRONMENTS {:studio "assets/editor/environments/preview_studio.environment"
                     :day "assets/editor/environments/preview_day.environment"
                     :night "assets/editor/environments/preview_night.environment"})
;; Das Schlüssellicht der Bühne: Versatz der Gierung gegenüber der Ansicht und Höhe über der Welt, in Radiant. Negativ
;; heißt links: Die Kamera blickt aus der Gierung g entlang −(sin g, cos g), ihre rechte Hand ist (cos g, −sin g), und
;; ein positiver Versatz dreht die Sonne dorthin. −0,8 rad (rund 46°) links, Höhe 0,7 rad (rund 40°): Licht von links
;; oben, die rechte Hälfte zeigt die Schattenseite mit dem Verlauf als Kante. Die
;; Fassung der Kleinbilder hasht die Tabelle (editor_material_thumbnails); :formula zählt hoch, wenn sun-direction sich
;; ändert.
(local SUN {:yaw-offset -0.8 :height 0.7 :formula 1})
;; Licht einer frisch angelegten Bühnenansicht (die Vorgabe der Engine, `stage_lighting` in engine_views.f90). Vor jeder
;; Datei hergestellt: set-view-environment übernimmt nur, was die Datei nennt, und ohne diesen Schritt blieb beim Wechsel
;; Belichtung oder Umgebungslicht der vorigen stehen (Nacht → Tag 2,83-fach belichtet). Dazu nennen die drei
;; Dateien alles, was eine Bühne übernimmt. Die Sonnenrichtung setzt danach die Ansicht (apply-sun).
(local DEFAULT-LIGHT {:sun [0.4 0.8 0.5] :sun-color [0.75 0.75 0.75] :ambient [0.25 0.25 0.25] :sky false
                      :exposure 1})
;; Glättung des durchsichtigen Rands; die Vorschauen sind klein, die 4-fache Abtastung kostet dort wenig.
(local SAMPLES 4)

(fn sun-direction [eye target]
  "Richtung zur Sonne der Bühne (Einheitsvektor, wie `sun direction` der Umgebung): Die Gierung folgt der Ansicht
  (Auge → Ziel), um SUN.yaw-offset versetzt (negativ: links); die Höhe über der Welt steht fest, unabhängig von der Neigung.
  Die waagerechte Blickrichtung kommt allein aus Auge und Ziel. Die Formel gehört zur Fassung der Kleinbilder
  (editor_material_thumbnails hasht nur SUN): Wer sie ändert, ändert auch einen Wert in SUN (etwa :formula), sonst
  bleiben alte Kleinbilder stehen."
  (let [dx (- (. eye 1) (. target 1))
        dz (- (. eye 3) (. target 3))
        yaw (if (and (= dx 0) (= dz 0)) 0 (math.atan2 dx dz))
        angle (+ yaw SUN.yaw-offset)
        flat (math.cos SUN.height)]
    [(* flat (math.sin angle)) (math.sin SUN.height) (* flat (math.cos angle))]))

(fn apply-sun [p]
  "Setzt die Sonne der Bühne auf die Gierung der zuletzt gesetzten Kamera (auch nach einem Wechsel der Umgebung, der
  sonst die Richtung der Datei ließe)."
  (when (and p p.eye p.target)
    (set p.sun (sun-direction p.eye p.target))
    (engine.set-view-light p.view {:sun p.sun})))

(fn open [stage options]
  "Legt die Ansicht der Bühne stage an (options.size [w h], Vorgabe 0 0: folgt dem Kasten, der sie zeigt). Liefert
  den Halter oder nil mit Grund."
  (let [[w h] (or (and options options.size) [0 0])
        (view why) (engine.view w h {:stage stage :samples SAMPLES})]
    (if (and view (>= view 0))
        {: stage : view :entities [] :environment nil :eye nil :target nil :sun nil}
        (values nil why))))

(fn set-environment [p name]
  "Studio, Tag oder Nacht: Licht der Datei an die Ansicht, die Sonne folgt wieder der Kamera. Punktlampen gibt es
  nicht mehr: Schlüssellicht ist die Sonne, Fülle und Kante kommen aus dem Himmelsverlauf."
  (when p
    (set p.environment name)
    (engine.set-view-light p.view DEFAULT-LIGHT)
    (let [path (or (. ENVIRONMENTS name) (. ENVIRONMENTS :studio))
          (done why) (engine.set-view-environment p.view path)]
      (when (not done) (print (.. "Vorschau: Umgebung " path " nicht gesetzt (" (tostring why) ")"))))
    (apply-sun p))
  name)

(fn add [p entity]
  "Stellt die Entity (samt angehängten Kindern) auf die Bühne der Vorschau."
  (when (and p entity (>= entity 0))
    (engine.set-entity-stage entity p.stage)))

(fn set-camera [p eye target fov near far]
  "Kamera der Ansicht; die Sonne übernimmt ihre Gierung (set-view-light :sun) im selben Schritt."
  (when p
    (set p.eye eye)
    (set p.target target)
    (engine.set-view-camera p.view (. eye 1) (. eye 2) (. eye 3) (. target 1) (. target 2) (. target 3))
    (engine.set-view-lens p.view fov near far)
    (apply-sun p)))

(fn set-visible [p on]
  (when p (engine.set-view-visible p.view on)))

(fn close [p]
  "Die Ansicht fort; die Entities entfernt ihr Besitzer (despawn stellt sie zurück in die Welt)."
  (when p
    (engine.remove-view p.view)
    (set p.view nil))
  nil)

(fn project [p rect eye target fov x y z]
  "Ort (x, y, z) der Bühne im Kasten rect [x y w h] (Einheiten der Oberfläche) für eine Kamera von eye auf target mit
  senkrechtem Öffnungswinkel fov in Grad, oben die Weltsenkrechte; nil hinter der Kamera. Für Zeichnungen über dem
  Bild (Knochen im Modellreiter), weil Linien der Welt (draw-line) eine Bühne nicht treffen."
  (let [[ex ey ez] eye
        [tx ty tz] target
        [rx ry rw rh] rect
        norm (fn [a b c] (let [l (math.sqrt (+ (* a a) (* b b) (* c c)))] (if (> l 0) (values (/ a l) (/ b l) (/ c l)) (values 0 0 0))))
        (fx fy fz) (norm (- tx ex) (- ty ey) (- tz ez))
        ;; rechts = vorn × oben (0 1 0), oben = rechts × vorn
        (sx sy sz) (norm (- (* fy 0) (* fz 1)) (- (* fz 0) (* fx 0)) (- (* fx 1) (* fy 0)))
        (ux uy uz) (values (- (* sy fz) (* sz fy)) (- (* sz fx) (* sx fz)) (- (* sx fy) (* sy fx)))
        dx (- x ex) dy (- y ey) dz (- z ez)
        depth (+ (* dx fx) (* dy fy) (* dz fz))]
    (when (and p (> depth 1e-4))
      (let [half (math.tan (* 0.5 (math.rad fov)))
            aspect (/ rw (math.max 1 rh))
            px (/ (+ (* dx sx) (* dy sy) (* dz sz)) (* depth half aspect))
            py (/ (+ (* dx ux) (* dy uy) (* dz uz)) (* depth half))]
        (values (+ rx (* rw 0.5 (+ 1 px))) (+ ry (* rh 0.5 (- 1 py))))))))

{: open : close : set-environment : add : set-camera : set-visible : project : sun-direction
 : ENVIRONMENTS : SUN : DEFAULT-LIGHT}
