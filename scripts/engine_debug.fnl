;; Teil des Moduls engine (scripts/engine.fnl führt die Teile zusammen; Skripte binden engine ein): Debug-Ansichten
;; und Linien, Zeiten und Zahlen des Bildes, Zahlen zum Nachladen, Abzug als Text, Zeit zum Hinsehen, Ablauf des
;; Programms. Engine-Seite: src/engine/api_debug.f90, api_report.f90, api_time.f90, für den Ablauf api_view.f90.
(local c (require :engine_c))
(local fixed-result (require :engine_buffers))
;; Native Ergebnisfelder mit fester Adresse, ohne neue Zeigerobjekte je Abfrage.
(local read-frame-counts (fixed-result :frame_counts "void (*)(void)" c.engine_frame_counts))
(local read-stream-stats (fixed-result :stream_stats "void (*)(void)" c.engine_stream_stats))
(local ffi (require :ffi))

;; Zeiten des Bildes in Millisekunden (siehe frame-time).
(local frame-times (c.engine_frame_times))
(local shadow-counts (c.engine_shadow_counts))

;; Debug-Ansichten: Linien zum Hinsehen beim Entwickeln. Farben sind linear; ohne Farbe weiß. seconds: so lange
;; bleibt die Strecke stehen; ohne Angabe bis zum nächsten Schritt, wer sie dauernd sehen will, zeichnet sie also in
;; jedem Schritt neu.
(local debug-views {:bodies 1 :zones 2 :nav 3 :probes 4 :lights 5 :shadows 6 :paths 8 :contacts 11})

(fn view-number [view]
  (if (= (type view) :number) view (. debug-views view)))

(fn set-debug-view [view on]
  "Schaltet eine Debug-Ansicht ein (oder mit false aus): :bodies feste Körper, :zones Zonen, :nav das Gitter der
  Wegfindung, :probes Messpunkte des indirekten Lichts, :lights Lampen, :shadows Schattenstufen der Sonne,
  :paths Wege der NPCs (npcs.fnl zeichnet sie), :contacts Kontaktpunkte, Normalen und Normaldruck."
  (let [number (view-number view)]
    (when number (c.engine_set_debug_view number (not= on false)))))

(fn debug-view? [view]
  "Ob die Debug-Ansicht eingeschaltet ist."
  (let [number (view-number view)]
    (and (not= number nil) (c.engine_debug_view number))))

(fn draw-line [from-x from-y from-z to-x to-y to-z red green blue seconds]
  "Zeichnet eine Strecke ins Bild, ohne Licht und Dunst; wo etwas davorsteht, erscheint sie blass."
  (c.engine_draw_line from-x from-y from-z to-x to-y to-z (or red 1) (or green 1) (or blue 1) (or seconds 0)))

(fn draw-box [x y z half-x half-y half-z yaw red green blue seconds]
  "Zeichnet die Kanten eines Quaders um (x, y, z) mit diesen halben Kantenlängen, um yaw um die Hochachse gedreht."
  (c.engine_draw_box x y z half-x half-y half-z (or yaw 0) (or red 1) (or green 1) (or blue 1) (or seconds 0)))

(fn draw-sphere [x y z radius red green blue seconds]
  "Zeichnet eine Kugel als drei Kreise."
  (c.engine_draw_sphere x y z radius (or red 1) (or green 1) (or blue 1) (or seconds 0)))

(fn draw-point [x y z size red green blue seconds]
  "Zeichnet einen Punkt als Kreuz der Größe size (Vorgabe 0,2)."
  (c.engine_draw_point x y z (or size 0.2) (or red 1) (or green 1) (or blue 1) (or seconds 0)))

(fn draw-cone [x y z direction-x direction-y direction-z reach half-angle red green blue seconds]
  "Zeichnet einen Kegel von der Spitze (x, y, z) in diese Richtung, reach lang, mit dem halben Öffnungswinkel
  half-angle im Bogenmaß (Blickfelder, Strahler)."
  (c.engine_draw_cone x y z direction-x direction-y direction-z reach half-angle (or red 1) (or green 1) (or blue 1)
                      (or seconds 0)))

(local time-sections {:frame 0 :physics 1 :script 2 :scene 3 :draw 4 :shadows 5 :worst 6})
(local count-kinds {:entities 0 :visible 1 :batches 2 :shadow-batches 3 :bodies 4 :awake 5 :lights 6 :particles 7
                    :scatter 8 :lines 9 :contacts 10 :body-contacts 11 :lines-dropped 12
                    :batches-missed 13 :shadow-batches-missed 14 :instances-missed 15 :poses-missed 16
                    :scatter-missed 17 :decals-missed 18 :cut-frames 19 :batch-room 20 :shadow-batch-room 21
                    :camera-calls 22 :camera-before 23 :camera-joinable 24
                    :view-calls 25 :view-before 26 :view-joinable 27})

(fn frame-time [section]
  "Zeit eines Abschnitts des Bildes in Millisekunden, über etwa zehn Bilder geglättet: :frame das ganze Bild,
  :physics feste Körper und Berührungen, :script, :scene Szene aufbereiten, :draw Hochladen und Zeichnen (mit VSync
  samt Warten auf den Bildaufbau), :shadows davon der Schattendurchgang (die Abgabe seiner Zeichenaufrufe; die
  Arbeit der Grafikkarte steckt nicht darin), :worst das längste Bild der letzten 120."
  (. frame-times (. time-sections section)))

(fn frame-count [kind]
  "Eine Zahl des letzten Bildes: :entities, :visible, :batches (Zeichenaufträge), :shadow-batches, :bodies
  (bewegliche Körper), :awake, :lights, :particles, :scatter, :lines (Debug-Strecken), :contacts, :body-contacts,
  :lines-dropped. Was im letzten Bild fehlte, weil ein Vorrat der Engine voll war (jede Art meldet auch das
  Terminal): :batches-missed (Zeichenaufträge), :shadow-batches-missed, :instances-missed (Einträge der Liste der
  Exemplare), :poses-missed (bewegte Modelle), :scatter-missed (Bewuchs), :decals-missed; :cut-frames zählt die
  Bilder seit dem Start, in denen etwas fehlte. :batch-room und :shadow-batch-room nennen die Größe der Vorräte an
  Aufträgen (sie wachsen bei Bedarf bis zu einer festen Obergrenze). :camera-calls und :view-calls zählen wirkliche
  Netzaufrufe des letzten gezeichneten Bildes, :camera-before/:view-before dieselben vor Zusammenfassung,
  :camera-joinable/:view-joinable die mögliche Ersparnis. Ohne Grafik sind sie null; Himmel, Schatten, Partikel und
  Decals zählen nicht mit."
  (. (read-frame-counts) (. count-kinds kind)))

;; Zahlen zum Nachladen und zur Schattenkarte.
(local stream-kinds {:models 0 :textures 1 :mesh-mb 2 :texture-mb 3 :sync-reads 4 :pending 5 :memory-mb 6
                     :triangles 7 :triangles-lod1 8 :triangles-lod2 9 :triangles-lod3 10 :triangles-fine 11
                     :shadow-triangles 12 :hidden 13 :occluders 14 :hidden-triangles 15 :mesh-edit-mb 16})
(local shadow-kinds {:batches 0 :instances 1 :triangles 2})

(fn stream-stat [kind]
  "Eine Zahl zum Speicher, für Welten, die nachladen: :models (Modelle im Cache), :textures, :mesh-mb und
  :texture-mb (Megabyte auf der Grafikkarte), :discarded (verworfene Vorladeaufträge seit Start des
  Hintergrundthreads), :sync-reads (wie oft das Hauptprogramm seit dem Start eine
  Modelldatei selbst lesen musste), :pending (offene Aufträge des Ladens im Hintergrund), :memory-mb
  (Hauptspeicher des Prozesses); dazu die Dreiecke der Entities im letzten Bild (ohne Schatten, Bewuchs, Partikel):
  :triangles (alle), :triangles-fine, :triangles-lod1, :triangles-lod2, :triangles-lod3 (je Detailstufe, von Hand
  gemacht oder automatisch); :shadow-triangles die Dreiecke in der Schattenkarte; :hidden verdeckte Entities der Hauptkamera,
  :occluders gerasterte Verdecker, :hidden-triangles ihre eingesparten Dreiecke (auch beide Stufen im Band);
  :mesh-edit-mb die Megabyte, die die Schicht bearbeitbarer Netze für ihre Einträge hält (Zähler der Engine)."
  (if (= kind :discarded)
      (c.engine_preload_discarded)
      (. (read-stream-stats) (. stream-kinds kind))))

(fn shadow-count [view kind]
  "Eine Zahl der Schattenkarte im letzten Bild für die Ansicht view (1 bis 4: Stufen der Sonne von der
  feinsten an, 5 bis 8: Strahler mit Schatten): :batches (Zeichenaufträge), :instances (Exemplare),
  :triangles. Außerhalb von 1 bis 8: 0."
  (if (and (>= view 1) (<= view 8))
      (. shadow-counts (+ (* 3 (- view 1)) (. shadow-kinds kind)))
      0))

;; Abzug als Text (scripts/reports.fnl): was die Engine zu einer Entity, einem Gelenk, einem Licht, einer Zone,
;; einem Fahrzeug und zur Welt weiß, als Zeilen; nil, wenn es das Ding nicht gibt.
(fn text-or-nil [pointer]
  (when (not= pointer nil)
    (let [text (ffi.string pointer)]
      (when (not= text "") text))))

{: debug-views : set-debug-view : debug-view?
 :set-debug-range c.engine_set_debug_range
 :set-debug-nav-area c.engine_set_debug_nav_area
 : draw-line : draw-box : draw-sphere : draw-point : draw-cone
 : frame-time : frame-count : stream-stat : shadow-count
 :set-guards (fn [on jump extent] (c.engine_set_guards on (or jump 3) (or extent 100000)))
 :guard-report (fn [] (ffi.string (c.engine_guard_report)))
 :set-physics-sleep c.engine_set_physics_sleep
 :set-physics-diagnostics c.engine_set_physics_diagnostics
 :physics-stat c.engine_physics_stat
 :physics-report (fn [times] (ffi.string (c.engine_physics_report (= times true))))
 :step-number c.engine_step_number
 :entity-report (fn [entity] (text-or-nil (c.engine_entity_report entity)))
 :entity-model (fn [entity] (text-or-nil (c.engine_entity_model entity)))
 :attached-pairs (fn [] (ffi.string (c.engine_attached_pairs)))
 :entity-revision c.engine_entity_revision
 :light-owners (fn [] (ffi.string (c.engine_light_owners)))
 :joint-report (fn [joint] (text-or-nil (c.engine_joint_report joint)))
 :light-report (fn [light] (text-or-nil (c.engine_light_report light)))
 :zone-report (fn [zone] (text-or-nil (c.engine_zone_report zone)))
 :vehicle-report (fn [vehicle] (text-or-nil (c.engine_vehicle_report vehicle)))
 :particles-report (fn [] (ffi.string (c.engine_particles_report)))
 :sound-report (fn [] (ffi.string (c.engine_sound_report)))
 :greenery-report (fn [] (ffi.string (c.engine_greenery_report)))
 :report-model-loaded? c.engine_report_model_loaded
 :world-report (fn [] (ffi.string (c.engine_world_report)))
 :fixed-steps? c.engine_fixed_steps
 ;; Zeit zum Hinsehen (src/engine/api_time.f90): Zeitfaktor, die Pause der Entwicklung (alles steht, auch das
 ;; Skript; etwas anderes als set-paused, die Pause eines Spiels), Einzelschritt, freie Kamera.
 :set-time-scale c.engine_set_time_scale
 :time-scale c.engine_time_scale
 :pause-time c.engine_pause_time
 :resume-time c.engine_resume_time
 :time-paused? c.engine_time_paused
 ;; Zeichnen nur bei Änderung (redraw = on-demand, src/core/redraw.f90).
 :request-redraw c.engine_request_redraw
 :wake-in c.engine_wake_in
 :keep-awake c.engine_keep_awake
 :drawn-frames c.engine_drawn_frames
 ;; Echte Zeit zum Messen und für Fristen; engine.raw.engine_monotonic_ns liefert dieselbe Uhr als int64 (cdata).
 :monotonic-ns (fn []
                 "Monotone Uhr in Nanosekunden (Frequenz fest 1e9) seit dem ersten Aufruf im Prozess, als Lua-Zahl: genau bis rund 104 Tage, danach weiter nicht fallend. Laden, clear-world, Pause und Läufe ohne Fenster setzen sie nicht zurück; -1 ohne Uhr. Echte Zeit, nicht wiederholbar: nicht für Spielzustand oder Bild. Die vollen 64 Bit: engine.raw.engine_monotonic_ns."
                 (tonumber (c.engine_monotonic_ns)))
 :redraw-on-demand? c.engine_redraw_on_demand
 :step-once (fn [count] (c.engine_step_once (or count 1)))
 :set-free-camera c.engine_set_free_camera
 :remove-free-camera c.engine_remove_free_camera
 :free-camera? c.engine_free_camera_active
 ;; Grafikkarte, Treiber und Compiler für „Über den Editor“; nil, wenn unbekannt.
 :system-info (fn [kind]
                "Angabe über das System für „Über den Editor“: kind :gpu (Grafikkarte), :driver (Fassung des Treibers, etwa „Mesa 26.2.7“), :driver-name, :compiler (compiler_version), :compiler-options (compiler_options, daraus das Profil), :version (Fassung der Engine, wie fen --version); nil, wenn unbekannt."
                (let [number (. {:gpu 1 :driver-name 2 :driver 3 :compiler 4 :compiler-options 5 :version 6} kind)
                      value (and number (ffi.string (c.engine_system_info number)))]
                  (and value (not= value "") value)))
 ;; Ablauf des Programms.
 :set-escape-quits c.engine_set_escape_quits
 :quit c.engine_quit
 :set-paused c.engine_set_paused
 :paused? c.engine_paused
 ;; Fennel im laufenden Programm auswerten (Editor-Konsole). Die Brücke steht in scripts/dev_bootstrap.lua und gibt es
 ;; nur im Entwicklungsmodus; `--release` liefert false und den Grund.
 :eval-available? (fn []
                    "Ob eval Fennel auswerten kann; das gibt es nur im Entwicklungsmodus."
                    (not= nil (. _G :engine_eval_fennel)))
 :eval (fn [source]
         "Wertet Fennel-Quelltext im laufenden Programm aus. Nur im Entwicklungsmodus, sonst false und der Grund."
         (let [bridge (. _G :engine_eval_fennel)]
           (if bridge
               (bridge source)
               (values false "nur im Entwicklungsmodus"))))}
