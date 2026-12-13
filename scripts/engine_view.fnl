;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Kamera, Sonne,
;; Himmel, Wetter, Dunst, indirektes Licht, Lampen, Schatten, Nachbearbeitung des Bildes, Bildschirmfoto; Vollbild,
;; Fenstergröße und die Auflösung, in der die Szene gerechnet wird.
;; Engine-Seite: src/engine/api_view.f90, api_views.f90, api_light.f90, api_capture.f90.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))
;; Native Ergebnisfelder mit fester Adresse, ohne neue Zeigerobjekte je Abfrage.
(local read-camera-values (fixed-result :camera_values "void (*)(void)" c.engine_camera_values))
(local read-image-camera-values (fixed-result :camera_image_values "void (*)(void)" c.engine_camera_image_values))
(local read-image-camera-basis (fixed-result :camera_image_basis "void (*)(void)" c.engine_camera_image_basis))
(local read-viewport-values (fixed-result :viewport_camera_values "void (*)(int)" c.engine_viewport_camera_values_at))
(local read-viewport-up (fixed-result :viewport_up_values "void (*)(int)" c.engine_viewport_up_values_at))
(local read-light-probe (fixed-result :light_probe "void (*)(int, int, int, int)" c.engine_light_probe))
(local read-light-probe-depth (fixed-result :light_probe_depth "void (*)(int, int, int, float, float, float)" c.engine_light_probe_depth))
(local read-ui-pixel (fixed-result :ui_pixel "void (*)(int)" c.engine_ui_pixel))
(local read-window-values (fixed-result :window_values "void (*)(void)" c.engine_window_values))
(local read-view-values (fixed-result :view_values "void (*)(int)" c.engine_view_values))
(local read-wind-at (fixed-result :wind_at "void (*)(float, float, float)" c.engine_wind_at))
;; Ein Bildpunkt aus einem Bildschirmfoto (Pipette). Der Zeiger zeigt auf ein festes Feld der Engine; die
;; Argumente dürfen sich je Aufruf ändern.
(local read-image-pixel (fixed-result :image_pixel "void (*)(const char *, float, float)"
                                      c.engine_image_pixel))
(local {: slot : code-of : text : layer-mask : layer-list} (require :engine_base))

;; Für chase: Zeiger auf Arrays der Engine, Index ist der Platz der Entity (dieselben Adressen wie in
;; engine_entities.fnl, hier unter eigenen lokalen Namen: kein Zugriff je Schritt geht über eine Tabelle).
(local position-x (c.engine_entity_array 0))
(local position-y (c.engine_entity_array 1))
(local position-z (c.engine_entity_array 2))
(local rotation-y (c.engine_entity_array 4))

;; Schablonenmasken: ein geschlossenes Volumen als Maske eines Licht- oder Materialbeitrags. Nummern 1 bis 8;
;; 0 nimmt die Marke zurück.
(fn set-model-stencil-volume [model mask]
  "Markiert ein Modell als geschlossenes Schablonenvolumen der Maske (1 bis 8), 0 nimmt die Marke zurück. Netz und
  Pose kommen wie bei jedem Modell, auch mit Haut; das Volumen wird gegen die vorhandene Szenentiefe gezeichnet und
  schreibt weder Farbe noch Tiefe. Gilt für alle Entities mit dem Modell und seine Detailstufen."
  (c.engine_model_set_stencil_volume model (or mask 0)))

(fn set-model-stencil-gate [model mask]
  "Die Teile dieses Modells zeichnen nur, wo der Zähler der Maske (1 bis 8) null ist: der ausdrücklich gewählte
  Licht- oder Materialbeitrag. 0 nimmt die Bedingung zurück. Gilt für alle Entities mit dem Modell."
  (c.engine_model_set_stencil_gate model (or mask 0)))

(fn set-stencil-mask-clear [mask on]
  "Ob die Maske vor dem Aufbau ihres Volumens gelöscht wird (Vorgabe true), je Maske getrennt. Mit false zählt sie
  auf dem Stand der vorigen Maske weiter."
  (c.engine_set_stencil_mask_clear mask (not= on false)))

(fn set-stencil-mask-compare [mask on]
  "Ob die Beiträge der Maske gegen den Zähler geprüft werden (Vorgabe true), je Maske getrennt; mit false zeichnen
  sie wie ohne Wahl."
  (c.engine_set_stencil_mask_compare mask (not= on false)))

(fn camera-position []
  "Der Standort der Kamera (x, y, z), wie set-camera ihn zuletzt gesetzt hat: der Stand des Schritts, nicht die fürs
  Bild gemischte Lage. Damit stellt ein Skript etwa einen Hintergrund um die Kamera."
  (let [v (read-camera-values)]
    (values (. v 0) (. v 1) (. v 2))))

(fn camera-target []
  "Der Punkt, auf den die Kamera blickt (x, y, z), wie set-camera ihn zuletzt gesetzt hat."
  (let [v (read-camera-values)]
    (values (. v 3) (. v 4) (. v 5))))

(fn camera-direction []
  "Die Blickrichtung der Kamera als Einheitsvektor (x, y, z); fallen Standort und Blickziel zusammen, entlang -z."
  (let [v (read-camera-values)
        x (- (. v 3) (. v 0))
        y (- (. v 4) (. v 1))
        z (- (. v 5) (. v 2))
        away (math.sqrt (+ (* x x) (* y y) (* z z)))]
    (if (> away 1e-6)
        (values (/ x away) (/ y away) (/ z away))
        (values 0 0 -1))))

(fn set-camera-ortho [height]
  "Sichtbare Höhe in Welteinheiten. nil oder 0 schaltet auf Perspektive zurück."
  (c.engine_set_camera_ortho (or height 0)))

(fn camera-ortho []
  "Sichtbare Höhe der orthografischen Spielkamera oder nil bei Perspektive."
  (let [height (c.engine_camera_ortho)]
    (when (> height 0) height)))

(fn camera-lens []
  "Öffnungswinkel in Grad, nah und fern, wie set-camera-lens sie zuletzt gesetzt hat."
  (let [v (read-camera-values)]
    (values (. v 6) (. v 7) (. v 8))))

(fn camera-roll []
  "Die Neigung der Kamera um ihre Blickachse im Bogenmaß, wie set-camera-roll sie zuletzt gesetzt hat (positiv: nach
  rechts geneigt)."
  (. (read-camera-values) 9))

(fn camera-up []
  "Der zuletzt gesetzte Oben-Vektor der Kamera (x, y, z); lauter Nullen, solange keiner gesetzt ist (dann gilt die
  Weltsenkrechte)."
  (let [v (read-camera-values)]
    (values (. v 10) (. v 11) (. v 12))))

(fn set-camera [eye-x eye-y eye-z target-x target-y target-z up-x up-y up-z]
  "Standort der Kamera und der Punkt, auf den sie blickt. Optional ein Oben-Vektor: Er bestimmt die Hochachse
  des Bildes, auch wenn der Blick auf der Weltsenkrechten liegt; der Hörer nimmt ihn mit, eine Nebenansicht hat
  ihren eigenen (set-view-camera-up). Ohne ihn gilt die Weltsenkrechte; (set-camera-up 0 0 0) nimmt einen zurück."
  (c.engine_set_camera eye-x eye-y eye-z target-x target-y target-z)
  (when (not= up-x nil)
    (c.engine_set_camera_up up-x (or up-y 0) (or up-z 0))))

(fn set-camera-up [up-x up-y up-z]
  "Oben-Vektor der Kamera allein, etwa nach set-camera; lauter Nullen nimmt ihn zurück (Weltsenkrechte)."
  (c.engine_set_camera_up (or up-x 0) (or up-y 0) (or up-z 0)))

(fn camera-image-up []
  "Die Hochachse, mit der das letzte Bild zusammengestellt wurde (Einheitsvektor); vor dem ersten Bild Nullen."
  (let [v (read-image-camera-basis)]
    (values (. v 3) (. v 4) (. v 5))))

(fn camera-image-right []
  "Die Rechtsachse, mit der das letzte Bild zusammengestellt wurde (Einheitsvektor); vor dem ersten Bild Nullen."
  (let [v (read-image-camera-basis)]
    (values (. v 0) (. v 1) (. v 2))))

(fn set-camera-look-per-frame [on]
  "Blickrichtung je Bild statt gemischt. Ohne den Aufruf mischt die Kamera Stand vor und nach dem Schritt;
  mit true folgt die Blickrichtung der Mausdrehung des letzten Schritts sofort, der Standort mischt weiter. Damit
  sich das Bild auch in Bildern ohne Schritt dreht, nennt die Steuerung mit set-camera-look-sensitivity ihre
  Empfindlichkeit; ohne sie steht die Kamera im Bild wie im Schritt."
  (c.engine_set_camera_look_per_frame (not= on false)))

(fn camera-look-per-frame? []
  "Ob der Blick je Bild gilt."
  (c.engine_camera_look_per_frame))

(fn set-camera-look-sensitivity [gain-x gain-y pitch-limit]
  "Empfindlichkeit der Maus je Achse für den Blick je Bild (Bogenmaß je Bildpunkt, Vorzeichen wie die Achse im
  Schritt) und die Neigungsgrenze der Steuerung. Die Steuerung nennt sie in jedem Schritt neu; nur eine Angabe aus dem
  letzten Schritt dreht das Bild vor, eine ausgesetzte Steuerung also nicht. Der Aufschlag gilt ferner nur bei
  gefangener Maus und nicht in der Pause der Entwicklung. Damit dreht sich das Bild auch in Bildern ohne Schritt schon
  um die Mausbewegung seit dem letzten Schritt. 0 heißt: Die Kamera steht im Bild wie im Schritt."
  (c.engine_set_camera_look_sensitivity (or gain-x 0) (or gain-y 0) (or pitch-limit 1.5707963)))

(fn camera-image-direction []
  "Die Blickrichtung der Kamera, mit der das letzte Bild zusammengestellt wurde (gemischt, mit Blick je Bild); vor
  dem ersten Bild eine Nullrichtung. Nach dem Schritt abgefragt zeigt sie, was das vorige Bild zeigte."
  (let [v (read-image-camera-values)
        x (- (. v 3) (. v 0))
        y (- (. v 4) (. v 1))
        z (- (. v 5) (. v 2))
        away (math.sqrt (+ (* x x) (* y y) (* z z)))]
    (if (> away 1e-9)
        (values (/ x away) (/ y away) (/ z away))
        (values 0 0 0))))

(fn chase [entity distance height]
  "Stellt die Kamera hinter die Entity (gegen ihre Blickrichtung) und lässt sie auf die Entity blicken."
  (let [place (slot entity)]
    (when place
      (let [heading (. rotation-y place)
            x (. position-x place)
            y (. position-y place)
            z (. position-z place)]
        (c.engine_set_camera (- x (* distance (math.sin heading))) (+ y height) (- z (* distance (math.cos heading)))
                             x y z)))))

(fn viewport-camera [place]
  "Stand der Kamera des Rechtecks und das Rechteck, wie zuletzt gesetzt: Standort und Blickziel (x, y, z), der
  senkrechte Öffnungswinkel in Grad, nah und fern, das Rechteck (x, y, Breite, Höhe) in Einheiten der Zeichenfläche
  und ob es an ist, danach Ortho-Schalter und Ausschnitthöhe. Der optionale Platz ist 1 bis 4.
  Wie camera-position liest es den Stand des Schritts, nicht die fürs Bild gemischte Lage."
  (let [v (read-viewport-values (or place 1))]
    (values (. v 0) (. v 1) (. v 2) (. v 3) (. v 4) (. v 5) (. v 6) (. v 7) (. v 8)
            (. v 10) (. v 11) (. v 12) (. v 13) (> (. v 14) 0.5) (> (. v 15) 0.5) (. v 16))))

(fn set-viewport [x y width height place]
  "Lässt die Szene in einem Rechteck des Fensters entstehen (x, y, Breite, Höhe in Einheiten der Zeichenfläche, 720
  hoch, Ursprung links oben); der Rest des Fensters gehört der Oberfläche. Die Kamera dafür setzt set-viewport-camera.
  width oder height nil oder 0 schaltet das Rechteck ab; dann bleibt jedes Bild wie ohne diesen Aufruf."
  (c.engine_set_viewport_at (or place 1) (or x 0) (or y 0) (or width 0) (or height 0)))

(fn set-viewport-camera [eye-x eye-y eye-z target-x target-y target-z place]
  "Standort der Kamera des Rechtecks und der Punkt, auf den sie blickt; getrennt von set-camera und wie diese
  zwischen zwei Schritten gemischt. Linse mit set-viewport-lens."
  (c.engine_set_viewport_camera_at (or place 1) eye-x eye-y eye-z target-x target-y target-z))

(fn set-viewport-up [x y z place]
  "Oben-Vektor der Kamera des Rechtecks: Die Hochachse des Bildes ist dieser Vektor, senkrecht zum Blick
  gemacht, auch bei Blick entlang der Weltsenkrechten; Strahl, Griffe, Auswahl und ortho rechnen mit derselben
  Basis. Ohne Werte oder 0 0 0 gilt die Weltsenkrechte (Vorgabe). Gemischt wie die Kamera. Platz 1 bis 4."
  (c.engine_set_viewport_up_at (or place 1) (or x 0) (or y 0) (or z 0)))

(fn viewport-up [place]
  "Der gesetzte Oben-Vektor der Kamera des Rechtecks (x, y, z); 0 0 0 heißt Weltsenkrechte."
  (let [v (read-viewport-up (or place 1))]
    (values (. v 0) (. v 1) (. v 2))))

(fn set-viewport-lens [fov near far place]
  "Senkrechter Öffnungswinkel in Grad und Sichtweite der Kamera des Rechtecks; wie set-camera-lens."
  (c.engine_set_viewport_lens_at (or place 1) fov near far))

(fn set-occlusion [strength radius]
  "Umgebungsverdeckung: Stärke von 0 (aus) bis 1 und, wenn angegeben, der Radius in der Welt."
  (c.engine_set_occlusion strength (or radius 0)))

(fn set-dynamic-light-lamps [on limit]
  (c.engine_set_dynamic_light_lamps (not= on false) (or limit 16)))

(fn set-dynamic-light [on probes-per-frame]
  "Indirektes Licht zur Laufzeit an oder aus; dazu, wenn angegeben, wie viele Messpunkte je Bild neu gerechnet werden."
  (c.engine_set_dynamic_light (not= on false) (or probes-per-frame 0)))

(fn set-diffuse-model [name]
  "Diffusmodell des direkten Lichts für die ganze Welt: :lambert, :burley (Vorgabe), :burley-renormalized,
  :oren-nayar, :chan oder :hammon. Teile mit eigenem Modell (set-model-diffuse) behalten es; Umgebung, Himmel,
  Lichtkarten und Glanz bleiben unberührt. Ein unbekannter Name ist ein Fehler."
  (when (< (c.engine_set_diffuse_model (tostring name)) 0)
    (error (.. "unbekanntes Diffusmodell: " (tostring name)) 2)))

(fn diffuse-model []
  "Das gewählte Diffusmodell der Welt als Schlüsselwort (:burley und so weiter)."
  (text (c.engine_diffuse_model)))

(fn set-edge-filter [name]
  "Kantenfilter des fertigen Bildes: :smaa (Vorgabe, SMAA 1x: schärfere Kanten), :fxaa (weicher, etwas billiger) oder :off.
  Die Nebenansicht glättet mit FXAA, solange ein Filter gewählt ist. Ein unbekannter Name ist ein Fehler."
  (when (< (c.engine_set_edge_filter (tostring name)) 0)
    (error (.. "unbekannter Kantenfilter: " (tostring name)) 2)))

(fn edge-filter []
  "Der gewählte Kantenfilter als Schlüsselwort (:fxaa, :smaa oder :off)."
  (text (c.engine_edge_filter)))

(fn set-sharpening [strength]
  "Kontrastadaptives Nachschärfen (CAS) des fertigen Bildes nach Kantenglättung und Vergrößern: strength von 0 (aus,
  Vorgabe) bis 1 (stark). Hebt Kanten und feine Strukturen und begrenzt jeden Bildpunkt auf die Spannweite seiner
  Nachbarschaft, schießt also nicht darüber hinaus; flache Flächen bleiben unverändert. Gilt ab dem nächsten Bild;
  eine Zahl außerhalb 0..1 ist ein Fehler und lässt den Stand. Gehört zum Fenster: Weltleeren und F5 lassen es stehen.
  Liefert die wirksame Stärke."
  (if (c.engine_set_sharpening strength)
      strength
      (error (.. "Nachschärfen kennt 0 bis 1, nicht " (tostring strength)) 2)))

(fn sharpening []
  "Die eingestellte Stärke des Nachschärfens (0: aus, 1: stark)."
  (c.engine_sharpening))

(fn set-multisampling [samples]
  "Mehrfachabtastung (MSAA) des Szenendurchgangs: 2 oder 4 Abtastungen je Bildpunkt, 1 oder 0 schaltet ab (Vorgabe).
  Glättet die Kanten der Geometrie, auch dünne Stangen; Durchsichtiges, Partikel und Effekte kommen danach mit einer
  Abtastung (dort hilft :smaa). Kann das Gerät es nicht, bleibt es mit einer Zeile bei einer. Liefert die wirksame
  Zahl; eine andere Angabe ist ein Fehler. Gehört zum Fenster: Weltleeren und F5 lassen sie stehen."
  (let [effective (c.engine_set_multisampling (or samples 1))]
    (when (< effective 0)
      (error (.. "Mehrfachabtastung kennt 1, 2 oder 4 Abtastungen, nicht " (tostring samples)) 2))
    effective))

(fn light-of [entity]
  "Die Nummer des Punktlichts, das die Szene aus der Komponente light an dieser Entity angelegt hat, sonst nil.
  Damit lassen sich set-light-color, set-light-range und set-light-visible auf ein Licht der Szene anwenden. Gilt
  nach dem Neuladen, dem Übertragen einer geänderten Entity und dem Zurücksetzen eines Spielstands; nach
  remove-light nil."
  (let [id (c.engine_light_of (or entity -1))]
    (when (>= id 0) id)))

(fn set-entity-light [entity light]
  "Trägt ein, dass dieses Punktlicht zur Entity gehört (light-of nennt es dann). scenes.instantiate ruft es
  für jede Komponente light selbst; ein Skript braucht es nur für eigene Lichter an einer Entity."
  (c.engine_set_entity_light entity (or light -1)))

(fn light [x y z range]
  "Legt ein Punktlicht an diesem Ort an und liefert seine Nummer; höchstens 1024. set-light-cone macht daraus
  einen Strahler."
  (let [id (c.engine_light_create)]
    (c.engine_light_set_position id x y z)
    (c.engine_light_set_range id range)
    id))

;; Fenster und Auflösung der Szene. Alles hier gehört zum Fenster, nicht zur Welt: clear-world lässt es stehen.
(fn set-scene-resolution [share]
  "Rechnet die Szene in einem Anteil der Breite und Höhe des Fensters (0.25 bis 1; 1 oder nil: wie das Fenster) und
  vergrößert sie weich auf das Fenster. Text, Flächen, Menüs, Mauszeiger und Debug-Linien bleiben in der Auflösung
  des Fensters scharf. Eine feste Höhe (set-scene-height) entfällt damit."
  (c.engine_set_scene_resolution (or share 1)))

(fn set-scene-height [lines]
  "Rechnet die Szene in einer festen Höhe in Bildpunkten (etwa 720), gleich wie groß das Fenster ist: die Auflösung
  aus dem Menü eines Spiels. Die Breite folgt dem Fenster; höher als das Fenster wird nie gerechnet. nil oder 0:
  wieder wie das Fenster."
  (c.engine_set_scene_height (or lines 0)))

(local pixel-modes {:integer 1 :sharp 2 :area 3 :fit-height 4})
(fn set-blend [mode]
  (assert (or (= mode :steps) (= mode :smooth)) "set-blend: steps oder smooth erwartet")
  (c.engine_set_step_blend (= mode :steps)))
(fn set-scene-pixels [width height mode options]
  "Interne Auflösung der Szene. :integer zentriert das ganzzahlig vergrößerte Bild im Fenster.
  {:smooth-scroll false} zeigt beim Kameraschwenk nur ganze interne Bildpunkte."
  (let [opts (if (= (type mode) :table) mode options)
        filter (if (= (type mode) :table) (or mode.mode :integer) (or mode :integer))]
    (and (= (type width) :number) (= (type height) :number)
         (<= 64 width 16384) (<= 64 height 16384)
         (= width (math.floor width)) (= height (math.floor height))
         (c.engine_set_scene_pixels width height (or (. pixel-modes filter) 0))
         (do (c.engine_set_smooth_scroll (not= false (and opts opts.smooth-scroll))) true))))

(fn ui-pixel [viewport]
  "Breite und Höhe eines Szenenpixels in dp, nach Skalierung und Balken. Ohne Platz gilt das Hauptfenster.
  Für ein aktives Ansichtsrechteck den Platz 1 bis 4 angeben. Ein ungültiger oder inaktiver Platz liefert nil."
  (let [id (if (= viewport nil) 0 viewport)]
    (when (and (= (type id) :number) (<= 0 id 4) (= id (math.floor id)))
      (let [v (read-ui-pixel id)]
        (when (> (. v 0) 0) (values (. v 0) (. v 1)))))))

(fn scene-resolution []
  "Wie die Szene gerechnet wird: der gewünschte Anteil, die gewünschte feste Höhe (nil: keine) und Breite und Höhe in
  Bildpunkten, die sich daraus beim jetzigen Fenster ergeben."
  (let [v (read-window-values)
        lines (. v 8)]
    (values (. v 7) (if (> lines 0) lines nil) (. v 9) (. v 10))))


(fn occlusion []
  "Der Stand von set-occlusion: Stärke und Radius."
  (let [v (c.engine_occlusion_values)]
    (values (. v 0) (. v 1))))

(fn set-fullscreen [on]
  "Vollbild ein (true oder nil) oder aus (false): randlos in der Auflösung des Bildschirms, der Bildschirm wird nie
  umgeschaltet; weniger rechnen ist Sache von set-scene-height. Liefert, ob es gilt."
  (c.engine_set_fullscreen (not= on false)))

(fn fullscreen? []
  "Ob das Fenster gerade im Vollbild ist."
  (> (. (read-window-values) 0) 0.5))

(fn window-size []
  "Breite und Höhe des Fensters in den Einheiten des Systems (was set-window-size setzt)."
  (let [v (read-window-values)]
    (values (. v 1) (. v 2))))

(fn window-pixels []
  "Breite und Höhe der Zeichenfläche des Fensters in Bildpunkten (auf Bildschirmen mit hoher Dichte mehr als
  window-size)."
  (let [v (read-window-values)]
    (values (. v 3) (. v 4))))

(fn display-size []
  "Breite und Höhe des Bildschirms, auf dem das Fenster liegt, in Bildpunkten; nil, wenn sie nicht zu erfahren ist
  (ohne Fenster)."
  (let [v (read-window-values)]
    (when (> (. v 5) 0)
      (values (. v 5) (. v 6)))))

(fn display-resolutions []
  "Vorschläge für das Menü eines Spiels: eine Liste von Paaren [Breite Höhe], absteigend, keine größer als der
  Bildschirm (ohne Auskunft über ihn: als das Fenster). Die Höhen sind die, die der Bildschirm anbietet, und die
  üblichen; die Breiten folgen dem Seitenverhältnis des Bildschirms und sind gerade. Die erste ist der Bildschirm
  selbst. Die Höhe ist für set-scene-height (im Vollbild) oder beides für set-window-size (im Fenster). Legt eine
  Tabelle an: beim Öffnen des Menüs rufen, nicht je Schritt."
  (let [v (read-window-values)
        count (. v 11)
        wide (if (> (. v 5) 0) (. v 5) (. v 3))
        high (if (> (. v 6) 0) (. v 6) (. v 4))
        list []]
    (for [i 0 (- count 1)]
      (let [lines (c.engine_display_height i)
            width (if (= lines high) wide (* 2 (math.floor (+ 0.5 (/ (* lines wide) high 2)))))]
        (table.insert list [width lines])))
    list))

(fn view [width height]
  "Legt eine weltzugehörige Ansicht an, bis acht zugleich. Ohne Größe (oder 0 0) folgt sie dem ersten sichtbaren Kasten,
  der sie zeigt, in Bildpunkten des Fensters (ein Bild Verzug; bis dahin 320 × 180); sonst fest 16..2048 je Seite.
  Die neunte Ansicht und ein Aufruf ohne GPU liefern nil mit Grund. F5 erhält sie, clear-world entfernt sie."
  (c.engine_view_create (or width 0) (or height 0)))

(fn view-values [id]
  (let [v (read-view-values id)]
    (when (> (. v 13) 0) v)))

(fn view-position [id]
  "Standort der Nebenansicht im Schritt, als x, y, z."
  (let [v (view-values id)] (when v (values (. v 0) (. v 1) (. v 2)))))
(fn view-target [id]
  "Blickziel der Nebenansicht im Schritt, als x, y, z."
  (let [v (view-values id)] (when v (values (. v 3) (. v 4) (. v 5)))))
(fn view-direction [id]
  "Blickrichtung der Nebenansicht als Einheitsvektor."
  (let [v (view-values id)]
    (when v
      (let [x (- (. v 3) (. v 0)) y (- (. v 4) (. v 1)) z (- (. v 5) (. v 2))
            distance (math.sqrt (+ (* x x) (* y y) (* z z)))]
        (values (/ x distance) (/ y distance) (/ z distance))))))
(fn view-lens [id]
  "Senkrechter Öffnungswinkel in Grad, nahe und ferne Schnittebene der Nebenansicht."
  (let [v (view-values id)] (when v (values (. v 6) (. v 7) (. v 8)))))
(fn view-roll [id]
  "Rollwinkel der Nebenansicht im Bogenmaß."
  (let [v (view-values id)] (when v (. v 9))))
(fn view-size [id]
  "Absolute Breite und Höhe des Nebenbilds, unabhängig von Fenster und Szenenauflösung."
  (let [v (view-values id)] (when v (values (. v 10) (. v 11)))))
(fn view-visible? [id]
  "Ob die Nebenansicht eingeschaltet ist; ungültige Kennung: nil."
  (let [v (view-values id)] (when v (> (. v 12) 0))))
(fn set-view-direction [id ex ey ez dx dy dz]
  "Standort und Blickrichtung statt Blickziel; degenerierte Richtungen bleiben ohne Wirkung."
  (c.engine_view_set_camera id ex ey ez (+ ex dx) (+ ey dy) (+ ez dz)))
(fn set-view-camera-up [id up-x up-y up-z]
  "Oben-Vektor der Nebenansicht id; lauter Nullen nimmt ihn zurück (Weltsenkrechte). Erst mit ihm nimmt die
  Ansicht auch einen Blick auf der Weltsenkrechten an."
  (when id (c.engine_view_set_camera_up id (or up-x 0) (or up-y 0) (or up-z 0))))

(fn follow-view [entity id node right up ahead pitch yaw]
  "Hängt die Nebenansicht id an eine Entity, optional an deren Modellknoten. Folgt am Schrittende;
  entity nil löst die Bindung, id nil bleibt ohne Wirkung. Versatz rechts/hoch/voraus, Neigung/Schwenk im Bogenmaß."
  (when id
    (c.engine_view_follow (or entity -1) id (or node "") (or right 0) (or up 0) (or ahead 0)
                          (or pitch 0) (or yaw 0))))
(local view-counts {:visible 0 :batches 1 :triangles 2 :poses 3 :scatter 4 :batches-missed 5
                    :instances-missed 6 :poses-missed 7 :decals-missed 8 :scatter-missed 9 :cut-frames 10
                    :members 11 :transforms 12 :sets 13})
(fn view-count [id kind]
  "Zahlen des zuletzt aufbereiteten Nebenbilds, etwa :visible, :batches, :triangles oder :poses-missed; :sets zählt,
  wie oft der Renderer die Ziele des Platzes angelegt hat."
  (c.engine_view_count id (code-of view-counts kind "Zahl der Nebenansicht")))

;; Licht einer Bühnenansicht (view mit {:stage name}). Fehlende Felder behalten ihren Wert.
(local view-light-parts [[:sun 1] [:sun-color 2] [:ambient 3]])
(fn view-light-triple [id part v what]
  (when (not= (type v) :table) (error (.. "set-view-light: " what " braucht drei Zahlen") 3))
  (c.engine_view_set_light id part (or (. v 1) 0) (or (. v 2) 0) (or (. v 3) 0)))
(local view-light-keys {:sun true :sun-color true :ambient true :sky true :exposure true})
(fn set-view-light [id light]
  "Licht einer Ansicht mit Bühne: :sun Richtung zum Licht, :sun-color Farbe mit Stärke, :ambient Umgebungslicht,
  :sky [zenit horizont boden] (je drei Zahlen) für Umgebungslicht und Glanz ohne gezeichneten Himmel (false schaltet
  sie ab), :exposure. Fehlende Felder behalten ihren Wert; Vorgabe wie die Engine (Sonne (0,4 0,8 0,5) mit 0,75,
  Umgebung 0,25). An einer Weltansicht wirkt es nicht (Meldung). Liefert true, wenn alles galt."
  (var ok true)
  (each [key (pairs light)]
    (when (not (. view-light-keys key)) (error (.. "set-view-light: unbekanntes Feld " (tostring key)) 2)))
  (each [_ [key part] (ipairs view-light-parts)]
    (when (not= (. light key) nil)
      (when (not (view-light-triple id part (. light key) (tostring key))) (set ok false))))
  (let [sky (. light :sky)]
    (if (= sky false)
        (when (not (c.engine_view_set_light id 8 0 0 0)) (set ok false))
        (not= sky nil)
        (each [k part (ipairs [4 5 6])]
          (when (not (view-light-triple id part (. sky k) "sky")) (set ok false)))))
  (when (not= (. light :exposure) nil)
    (when (not (c.engine_view_set_light id 7 (. light :exposure) 0 0)) (set ok false)))
  ok)

(fn set-view-samples [id samples]
  "Abtastungen einer Ansicht mit Bühne: 4 glättet ihren durchsichtigen Rand (Mehrfachabtastung), 1 (Vorgabe) zeichnet
  mit einer. Andere Zahlen sind ein Fehler. An einer Weltansicht wirkt es nicht (Meldung). Liefert true, wenn es galt."
  (when (and (not= samples 1) (not= samples 4))
    (error (.. "set-view-samples: 1 oder 4, nicht " (tostring samples)) 2))
  (c.engine_view_set_samples id samples))

(fn save-view [id name]
  "Merkt das fertige Bild der Ansicht nach dem Bild dieses Schritts als PNG unter build/screenshots/ vor (mit
  --release screenshots/); eine Bühne mit ihrer Deckung im Alpha. Name wie bei screenshot. Ohne Warten auf die
  Karte; die Datei erscheint einige Bilder später. Liefert eine Nummer für view-save-state oder false."
  (let [ticket (c.engine_view_save id name)]
    (if (> ticket 0) ticket false)))

(local SAVE-STATES [:queued :pending :done :failed])

(fn view-save-state [ticket]
  "Stand eines Bilds aus save-view: :queued (vorgemerkt), :pending (Rücklesen unterwegs, Datei noch nicht da),
  :done (geschrieben), :failed; nil für eine unbekannte oder zu alte Nummer."
  (. SAVE-STATES (c.engine_view_save_state (or ticket 0))))

{: view
 : set-view-light
 : set-view-samples
 :view-samples c.engine_view_samples
 : save-view
 : view-save-state
 : follow-view
 :step-view c.engine_view_follow_step
 :remove-view c.engine_remove_view
 :set-view-camera c.engine_view_set_camera
 : set-view-camera-up
 : set-view-direction
 :set-view-lens c.engine_view_set_lens
 :set-view-roll c.engine_view_set_roll
 :set-view-size c.engine_view_set_size
 :set-view-visible (fn [id on] (c.engine_view_set_visible id (not= on false)))
 : view-position : view-target : view-direction : view-lens : view-roll : view-size : view-visible? : view-count
 : set-scene-resolution
 : ui-pixel : set-blend : set-scene-pixels :set-scene-border c.engine_set_scene_border
 : set-scene-height
 : scene-resolution
 : set-fullscreen
 : fullscreen?
 :set-window-size c.engine_set_window_size
 :set-window-min-size c.engine_set_window_min_size
 : window-size
 : window-pixels
 : display-size
 : display-resolutions
 :set-camera set-camera
 : set-camera-up
 : camera-up
 : set-camera-look-per-frame
 : set-camera-look-sensitivity
 : camera-look-per-frame?
 : camera-image-direction
 : camera-image-right
 : camera-image-up
 : camera-position
 : camera-target
 : camera-direction
 : camera-ortho : set-camera-ortho
 : camera-lens
 :set-camera-lens c.engine_set_camera_lens
 :set-camera-roll c.engine_set_camera_roll
 : camera-roll
 : chase
 : set-viewport
 : set-viewport-camera
 : set-viewport-lens
 : set-viewport-up
 : viewport-up
 : viewport-camera
 :set-viewport-ortho c.engine_set_viewport_ortho
 :viewport-at c.engine_viewport_at
 :viewport-under-pointer c.engine_viewport_under_pointer
 : occlusion
 :wind-at read-wind-at
 : set-diffuse-model
 : diffuse-model
 : set-occlusion
 ;; Reflexionsproben; aus der Komponente reflection-probe setzt sie scripts/scene_bindings.fnl.
 :reflection-probes-begin c.engine_reflection_probes_begin
 :reflection-probe-add c.engine_reflection_probe_add
 :reflection-probes-commit c.engine_reflection_probes_commit
 :reflection-probes-clear c.engine_reflection_probes_clear
 :set-reflection-probes (fn [on] (c.engine_set_reflection_probes (not (not on))))
 :reflection-probes-info c.engine_reflection_probes_info
 :set-view-blur (fn [strength seconds] (c.engine_set_view_blur strength (or seconds 0.2)))
 :hold-afterimage c.engine_hold_afterimage
 :set-view-distortion c.engine_set_view_distortion
 :set-antialiasing c.engine_set_antialiasing
 : set-edge-filter
 : edge-filter
 : set-sharpening
 : sharpening
 : set-multisampling
 :multisampling c.engine_multisampling
 ;; Indirektes Licht.
 :set-light-probes c.engine_set_light_probes
 :light-grid c.engine_light_grid
 : set-dynamic-light
 : set-dynamic-light-lamps
 :light-window c.engine_light_window
 :set-lightmaps (fn [on] (c.engine_set_lightmaps (not= on false)))
 :use-baked-lightmaps (fn [path] (c.engine_use_baked_lightmaps (or path "")))
 ;; Pfad der zuletzt geladenen Liste, wie er genannt war; "" ohne Liste.
 :baked-lightmaps (fn [] (text (c.engine_baked_lightmaps)))
 :light-add c.engine_light_add
 ;; Lampen und Schatten.
 : light
 :light-of light-of
 :light-identity c.engine_light_identity
 :set-entity-light set-entity-light
 :remove-light c.engine_light_remove
 :set-light-position c.engine_light_set_position
 :set-light-color c.engine_light_set_color
 :set-light-range c.engine_light_set_range
 :set-light-near c.engine_light_set_near
 ;; Einfallswinkel und Abfallkurve je Licht.
 :set-light-incidence (fn [id on] (c.engine_light_set_incidence id (not= on false)))
 ;; Das Licht steckt schon in den Lichtkarten.
 :set-light-baked (fn [id on] (c.engine_light_set_baked id (not= on false)))
 ;; Lichtebenen als Folge von Ebenen 1 bis 8; nil stellt alle wieder her (Vorgabe).
 :set-light-layers (fn [id layers]
                     (c.engine_light_set_layers id (if (= layers nil) 255 (layer-mask layers "set-light-layers"))))
 :light-layers (fn [id] (when id (layer-list (c.engine_light_layers id))))
 :set-light-falloff (fn [id curve]
                      (when (not= curve nil)
                        (if (or (= curve :smooth) (= curve "smooth"))
                            (c.engine_light_set_falloff id 1)
                            (if (or (= curve :default) (= curve "default"))
                                (c.engine_light_set_falloff id 0)
                                (error (.. "set-light-falloff: unbekannte Kurve " (tostring curve)) 2)))))
 ;; Schatten für Punktlichter: (set-point-shadows anzahl [feldgröße]), Vorgabe 512; eine Angabe, die nicht
 ;; gilt, ist ein Fehler. (point-shadows) liefert Plätze, Feldgröße, Lichter mit Schatten und den Fehlzähler.
 :set-point-shadows (fn [count size]
                      (let [whole? (fn [x] (and (= (type x) :number) (= x (math.floor x))))]
                        (when (not (and (whole? (or count 0)) (whole? (or size 512))))
                          (error (.. "set-point-shadows: ganze Zahlen erwartet, nicht " (tostring count) " "
                                     (tostring size)) 2)))
                      (when (not (c.engine_set_point_shadows (or count 0) (or size 512)))
                        (error (.. "set-point-shadows: ungültige Angabe " (tostring count) " " (tostring size)
                                   " (0 bis 8 Lichter, Feldgröße 512 oder 1024, 1024 nur bis 4)") 2))
                      true)
 :point-shadows (fn []
                  (values (c.engine_point_shadows_info 0) (c.engine_point_shadows_info 1)
                          (c.engine_point_shadows_info 2) (c.engine_point_shadows_info 3)))
 ;; Röhrenlicht: (set-light-tube id ax ay az bx by bz); (set-light-tube id nil) macht es wieder
 ;; zum Punktlicht. Beliebig im Raum; eine lange senkrechte Strecke ergibt das Zylinderlicht.
 :set-light-tube (fn [id ax ay az bx by bz]
                   "Macht das Licht zur Röhre, die entlang der Strecke von a nach b leuchtet. Ohne ax wird es
                   wieder zum Punktlicht."
                   (if (= ax nil)
                       (c.engine_light_set_tube_off id)
                       (c.engine_light_set_tube id ax ay az bx by bz)))
 :set-light-tube-off c.engine_light_set_tube_off
 ;; Lichtwelle: Tabelle mit :distance-frequency, :distance-speed, :distance-depth, :angle-count,
 ;; :angle-speed, :angle-depth; nil nimmt sie zurück.
 :set-light-wave (fn [id wave]
                   (if (= wave nil)
                       (c.engine_light_set_wave id 0 0 0 0 0 0)
                       (let [field (fn [key] (or (. wave key) (. wave (tostring key)) 0))]
                         (c.engine_light_set_wave id (field :distance-frequency) (field :distance-speed)
                                                  (field :distance-depth) (field :angle-count)
                                                  (field :angle-speed) (field :angle-depth)))))
 :set-light-visible c.engine_light_set_visible
 :set-light-cone c.engine_light_set_cone
 :set-light-shadow c.engine_light_set_shadow
 ;; Ausgabegamma nach Tonwertkurve und sRGB-Kodierung (1: aus). (set-display-gamma g) oder
 ;; (set-display-gamma g :ui false) für eine unveränderte Oberfläche; ungültige Werte sind ein Fehler.
 :set-display-gamma (fn [g a b]
                      (let [ui (if (= a :ui) (not= b false)
                                 (= a nil) true
                                 (not= a false))]
                        (when (not (c.engine_set_display_gamma g ui))
                          (error (.. "set-display-gamma: ungültiges Gamma " (tostring g) " (0,1 bis 4)") 2))
                        true))
 :display-gamma (fn []
                  "Liefert das eingestellte Ausgabegamma (1: aus) und ob die Oberfläche dabei mitgeht."
                  (values (c.engine_display_gamma) (c.engine_display_gamma_ui)))
 ;; Farbfilter bei Farbsehschwäche (nach Unreal r.Color.Deficiency). (set-color-vision :deuteranopia) korrigiert
 ;; voll samt Oberfläche; (set-color-vision :protanopia :simulate 0.6 :ui false) zeigt, wie Betroffene die Szene sehen;
 ;; (set-color-vision :none) oder nil schaltet aus. Ungültiges ist ein Fehler, der Stand bleibt.
 :set-color-vision (fn [kind mode strength a b]
                     "Farbfilter bei Farbsehschwäche: Art :none (oder nil), :protanopia, :deuteranopia oder :tritanopia, Weg
  :correct (Vorgabe) oder :simulate, Stärke 0 bis 1 (Vorgabe 1), danach :ui true (Vorgabe) oder :ui false, ob die
  Oberfläche mitgeht. Ungültiges ist ein Fehler, der Stand bleibt."
                     (let [kinds {:none 0 :protanopia 1 :deuteranopia 2 :tritanopia 3}
                           modes {:correct 0 :simulate 1}
                           code (if (= kind nil) 0 (. kinds kind))
                           way (if (= mode nil) 0 (. modes mode))
                           amount (if (= strength nil) 1 strength)
                           ui (if (= a :ui) (not= b false) true)]
                       (when (or (= code nil) (= way nil) (not= (type amount) :number)
                                 (and (not= a nil) (not= a :ui))
                                 (and (= a :ui) (not= b nil) (not= (type b) :boolean))
                                 (not (c.engine_set_color_vision code way amount ui)))
                         (error (.. "set-color-vision: ungültige Angabe " (tostring kind) " " (tostring mode) " "
                                    (tostring strength) " (Art none/protanopia/deuteranopia/tritanopia, Weg "
                                    "correct/simulate, Stärke 0 bis 1)") 2))
                       true))
 :color-vision (fn []
                 "Liefert Art (:none, :protanopia, :deuteranopia, :tritanopia), Weg, Stärke und ob die Oberfläche mitgeht."
                 (values (. [:none :protanopia :deuteranopia :tritanopia] (+ 1 (c.engine_color_vision_value 0)))
                         (if (= (c.engine_color_vision_value 1) 1) :simulate :correct)
                         (c.engine_color_vision_value 2)
                         (= (c.engine_color_vision_value 3) 1)))
 ;; Schablonenmasken.
 : set-model-stencil-volume
 : set-model-stencil-gate
 : set-stencil-mask-clear
 : set-stencil-mask-compare
 :stencil-mask-clear c.engine_stencil_mask_clear
 :stencil-mask-compare c.engine_stencil_mask_compare
 ;; Bildschirmfoto des laufenden Schritts unter dem Verzeichnis der Bildschirmfotos; die folgenden Bilder ändert es nicht.
 ;; Licht eines Messpunkts (Nummern ab 0, Richtung 0 bis 5: +x -x +y -y +z -z) als r, g, b.
 :light-probe (fn [x y z face]
                (let [v (read-light-probe x y z face)]
                  (values (. v 0) (. v 1) (. v 2))))
 ;; Tiefenfeld der Messpunkte. Ein Feld im Texel der Richtung als Mittel, Mittel des Quadrats, steckt?; nil ohne Feld.
 :set-light-visibility (fn [on] (c.engine_set_light_visibility (not= on false)))
 :light-depth-pending c.engine_light_depth_pending
 :light-probe-depth (fn [x y z dx dy dz]
                      (let [v (read-light-probe-depth x y z dx dy dz)]
                        (when (> (. v 3) 0.5)
                          (values (. v 0) (. v 1) (> (. v 2) 0.5)))))
 :write-light-probes c.engine_write_light_probes
 ;; Die Szene des Backlaufs (Option --bake-scene); nil ohne sie. scripts/bake_light.fnl stellt sie auf.
 :bake-scene (fn [] (text (c.engine_bake_scene)))
 :set-palette-dither (fn [matrix strength grid]
                       (and (or (= matrix 0) (= matrix 4) (= matrix 8))
                            (or (= grid nil) (= grid :screen) (= grid :world))
                            (c.engine_set_palette_dither matrix (or strength 0.0625) (= grid :world))))
 :screenshot c.engine_screenshot
 ;; Ein Bild der Szene allein (ohne Oberfläche) mit eigener Kamera und Größe, für die Kleinbilder des
 ;; Materialbrowsers; Standort und Blickziel wie set-viewport-camera, Maße 16 bis 2048 je Seite.
 :screenshot-scene c.engine_screenshot_scene
 ;; Ein Bildpunkt eines Bildschirmfotos (Anteile 0 bis 1, links oben) als r, g, b, a (0 bis 255); -1 ohne Bild.
 :image-pixel (fn [name fx fy]
                (let [pixel (read-image-pixel name (or fx 0) (or fy 0))]
                  (values (. pixel 0) (. pixel 1) (. pixel 2) (. pixel 3))))}
