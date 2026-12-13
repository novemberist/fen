;; Die Engine aus Sicht der Skripte. Die Funktionen der C-Schnittstelle (scripts/engine_c.lua, erzeugt aus
;; api/script_api.txt) bekommen sprechende Namen; dazu kommen Helfer, die direkt auf den Entity-Arrays der Engine
;; rechnen. Skripte binden dieses Modul ein (oder things.fnl darüber) und sehen eine Tabelle mit allem.
;;
;; Die Funktionen selbst stehen nach Themen in den Teilen engine_*.fnl; diese Datei führt sie zusammen und trägt, was
;; für alle gilt: engine.state, das Leeren der Welt und die Regel „mit nil geschieht nichts“ am Ende. Geteilt ist
;; das Modul, weil Lua je Datei höchstens 200 lokale Namen zulässt und damit eine neue Funktion nur die Datei ihres
;; Gebiets berührt.
;;
;; Alles hier darf jeden Frame aufgerufen werden: Es entstehen keine Tabellen und keine Closures.
(local c (require :engine_c))
(local types (require :types))
(local switches (require :switches))
(local {: sorted-keys} (require :keys))
(local {: made} (require :engine_base))
(local {: read-table} (require :data_tables))

;; Die Teile, je Gebiet einer. Jeder liefert eine Tabelle mit seinen Namen; ein Name darf nur in einem stehen.
(local parts [:engine_entities    ; Entities, Lage, Berührungen
              :engine_mix         ; Mischprogramme je Entity
              :engine_world_text  ; Text in der 3D-Welt (SDF-Schriften)
              :engine_ribbons     ; Bänder: Strecken mit Breite zur Kamera
              :engine_input       ; Tasten, Maus, Gamepad, Mauszeiger
              :engine_heights     ; Gemeinsame Höhe
              :engine_uv_programs ; UV-Programme, Materialuhren, CPU-Orakel
              :engine_textures    ; Prozedurale Textursätze
              :engine_models      ; Modelle und ihre Teile, Detailstufen, Nachladen, Szenendateien
              :engine_animation   ; Bewegungsabläufe, Knoten, Posen
              :engine_queries     ; Filter und Volumenabfragen
              :engine_bodies      ; feste Körper, Strahlen, Gelenke, Glieder, Fahrzeuge
              :engine_nav         ; Zonen und Wegfindung
              :engine_land        ; Gelände, Bewuchs, Decals, Partikel
              :engine_sky_time    ; UTC-Uhr und Sonnenbahn
              :engine_flares      ; Gezielte Flares
              :engine_view        ; Kamera, Himmel, Licht, Schatten, Bild
              :engine_display     ; Beschriftungen, Flächen, Schriften, Videos
              :engine_ui          ; Flacher Elementspeicher
              :engine_boxes       ; Zeichenliste der Oberfläche: Kästen und Zeichnungen
              :engine_audio       ; Klänge und Musik
              :engine_text :engine_saves ; 3D-Text, Spielstandordner
              :engine_meshes      ; Netz aus dem Skript: Eckpunkte lesen, schreiben, hochladen
              :engine_files       ; Verzeichnisliste für Editoren
              :engine_process :engine_window_frame ; Kindprozess (Spiel starten); eigene Fensterleiste
              :engine_pick        ; Strahl aus dem Zeiger, Auswahl, Hervorheben
              :engine_gizmo       ; Griffe und Ziehen
              :engine_debug])     ; Debug-Ansichten, Zahlen des Bildes, Abzug, Zeit und Ablauf

;; Überlebt das Neuladen mit F5: Hier merkt sich ein Skript, was es in init angelegt hat.
(set _G.engine-state (or _G.engine-state {}))

;; Die Welt leeren: Die Engine räumt ab, was Skripte angelegt haben (engine_world_clear), und jede Skriptschicht
;; vergisst ihren Stand. Dafür meldet sich eine Schicht beim Laden mit ihrem Namen an; die Anmeldungen überleben F5,
;; und dieselbe Schicht ersetzt beim Neuladen ihre eigene.
(local cleaners (or (rawget _G :__engine-clear)
                    (let [fresh {}]
                      (rawset _G :__engine-clear fresh)
                      fresh)))

(fn on-clear [name action]
  "Meldet an, was die Schicht name tut, wenn die Welt geleert wird (ihre Listen leeren, gemerkte Nummern vergessen)."
  (tset cleaners name action))

(fn empty [list]
  "Leert eine Tabelle an Ort und Stelle (für Zustände, die andere Module als Wert halten)."
  (each [key (pairs list)]
    (tset list key nil)))

(fn clear-world []
  "Leert die Welt für die nächste Mission: alle Entities, Körper, Lichter, Quellen, Stimmen, Musik, Videos, Decals,
  Gelände, Bewuchs, Zonen, die Wegfindung, Nebenansicht, Anzeigen und Menüs. Geladene Modelle, Texturen und Klänge
  bleiben (Modelle gibt release-unused-models frei), ebenso die Einstellungen (Sonne, Dunst, Kamera) und engine.state:
  Was das Spiel dort an Nummern und Structs hält, wirft es selbst weg."
  (c.engine_world_clear)
  ;; In fester Folge (nach Namen), nicht in der von pairs: Ein Aufräumer, der etwas anlegt, täte es sonst in jedem
  ;; Lauf an anderer Stelle der Reihe.
  (each [_ name (ipairs (sorted-keys cleaners))]
    ;; Mit Namen gerufen: So steht in der Meldung zu einem Fehler im Aufräumer „in action“.
    (let [action (. cleaners name)]
      (action)))
  ;; Konsole und Inspektor der Entwicklung legen ihre Flächen neu an.
  (when _G.engine_dev_cleared (_G.engine_dev_cleared)))

(local exports
  {:state _G.engine-state
   : on-clear
   : clear-world
   :empty-table empty
   :raw c
   ;; Schalter und Werte aus der Umgebung (scripts/switches.fnl): leer, 0, false, off und no gelten als aus.
   :switch? switches.switch?
   :setting switches.setting
   ;; Die Laufzeitfunktionen der Typen (type-of, isa? ...); die Schreibweise dazu liefert types-macros.
   : types})

(each [_ part (ipairs parts)]
  (each [name value (pairs (require part))]
    (when (not= (. exports name) nil)
      (error (.. "engine: Der Name " (tostring name) " steht in zwei Teilen des Moduls (zuletzt in scripts/" part
                 ".fnl)")))
    (tset exports name value)))
;; Exemplarbindung überlebt F5, ohne das öffentliche Feld probes oder den Konstruktor zu ändern.
(local probe-bindings (or exports.state.probe-bindings (setmetatable {} {:__mode :k})))
(set exports.state.probe-bindings probe-bindings)
(each [name field (pairs {:set-light-probes :grid :light-grid :grid :light-window :grid
                          :set-dynamic-light :dynamic :set-dynamic-light-lamps :lamps :set-light-visibility :visibility})]
  ;; Ein erfolgreicher Skriptsetzer übernimmt nur seine Einstellung vom Szenenexemplar.
  (let [apply (. exports name)]
    (tset exports name
          (fn [...]
            (let [owner exports.state.probe-owner
                  record (and owner (. probe-bindings owner))
                  result (apply ...)]
              (when (and record
                         (or (not= result false) (and (= name :set-light-probes) (= (pick-values 1 ...) ""))))
                (tset record field false))
              result)))))
(on-clear :scene-probes
          (fn []
            (let [owner exports.state.probe-owner]
              (when owner ((. (require :scene_probes) :release) owner)))))
;; Textmodelle vergessen und freigeben, was niemand mehr zeigt.
(on-clear :text3d (. exports :text-model-clear))

;; Datentabelle eines Spiels laden (scripts/data_tables.fnl: was die Datei kann und was nicht).
(local asset-file exports.asset-file)
(tset exports :load-data
      (fn [path]
        "Führt eine Lua-Datei, die eine Tabelle liefert (vom Umwandler eines Spiels erzeugt), ohne Zugriff auf
        irgendetwas aus. path wie bei Assets: im Verzeichnis des laufenden Spiels, wenn die Datei dort liegt, sonst in
        dem der Engine. Liefert die Tabelle oder nil und die Ursache, die mit path beginnt."
        (read-table (asset-file path) path)))

;; Die aktive Umgebung (scripts/environments.fnl): Himmel, Sonne, Wolken, Wind, Wetter, Nebel, Belichtung, Tonwerte, Leuchten, Farbe, Linseneffekte und Bildrand als eine Datei .environment. Hier
;; und in keinem Teil, weil ein Teil kein anderes Modul einbindet.
(local environments (require :environments))
;; Pfade der Umgebung (Look, Linsendreck) löst die Schicht wie Assets auf; sie kennt asset-file nicht.
(environments.set-resolver asset-file)
(tset exports :set-environment
      (fn [path seconds]
        "Macht die Umgebungsdatei path (Pfad wie bei Assets; nil: die Vorgabe) zur aktiven Umgebung, mit seconds
        überblendet (Zahlen und Farben gleiten in festen Schritten, Wörter, Pfade und Wahrheitswerte wechseln am
        Anfang). Liefert true oder nil und den Grund; dann bleibt alles, wie es war."
        (environments.use (and path (asset-file path)) seconds path)))
(tset exports :set-environment-value environments.set-value)
(tset exports :environment-value environments.value)
(tset exports :environment-path environments.path)
;; Die ganze Umgebung als reine Daten für einen Spielstand und zurück (saves.encode/save).
(tset exports :set-zone-environment
      (fn [zone source blend]
        "Macht die Zone (Nummer oder Zone aus zones.fnl) zu einem Bereich mit eigener Umgebung: source ist eine
        .environment (Pfad wie bei Assets) oder eine Tabelle im Format der Umgebung ({:ambient {:color [r g b]}
        :fog {:start 5 :end 40 :color [r g b]}}), nil nimmt sie weg. Was darin gezeichnet wird, bekommt die genannten
        Felder von ambient, sun.color und fog; steht die Kamera darin, gelten die genannten Felder von Belichtung, Farbe,
        Leuchten, Tonwerten, Bildrand, Linse, Spiegelungen, volumetrischem Nebel und Hintergrund. Alles Ungenannte bleibt
        das der Szene. blend: Breite des Übergangs nach innen in Metern (Vorgabe 0: hart). Liefert true oder nil und
        den Grund."
        (let [id (if (= (type zone) :table) zone.id zone)]
          ;; set-area meldet eine fehlende Zone (nil, entfernte Zone aus zones.fnl) mit Grund.
          (environments.set-area id source blend (and (= (type source) :string) (asset-file source))))))
(tset exports :environment-capture environments.capture)
(tset exports :environment-restore environments.restore)
;; Weltleeren nimmt den Bildrand der Engine zurück; die Umgebung folgt.
(on-clear :environment environments.after-clear-world)

;; Bühnen je Entity (scripts/stages.fnl): Skripte nennen sie mit Namen, die Engine mit
;; Nummern. Hier und in keinem Teil, weil ein Teil kein anderes Modul einbindet.
(local stages (require :stages))
(tset exports :set-entity-stage
      (fn [entity name]
        "Stellt die Entity auf die Bühne name (nil oder :world: zurück in die Welt). Die Welt sieht sie dann nicht mehr
        (Bild, Schatten, Auswahl, Hervorheben, Beschriftungen); Körper und Klang bleiben in der Welt.
        Angehängte Kinder auf derselben Bühne folgen. Liefert true, sonst false oder nil und den Grund."
        (let [(n why) (stages.number name)]
          (if n
              (c.engine_set_entity_stage entity n)
              (values nil why)))))
(tset exports :entity-stage
      (fn [entity]
        "Der Name der Bühne, auf der die Entity steht; nil für die Welt (und wenn es sie nicht gibt)."
        (let [n (c.engine_entity_stage entity)]
          (when (> n 0) (or (stages.name-of n) n)))))

;; Ansichten und Lampen einer Bühne, ebenfalls mit Namen.
(let [plain-view exports.view]
  (tset exports :view
        (fn [width height options]
          "Legt eine Ansicht an, bis acht zugleich. Ohne Größe (oder 0 0) folgt sie dem ersten sichtbaren Kasten, der sie
          zeigt. Mit {:stage name} zeigt sie statt der Welt die Bühne name: nur deren Entities (set-entity-stage), mit
          eigenem Licht (set-view-light) und durchsichtigem Grund über dem, was unter ihrem Kasten liegt; {:samples 4}
          glättet deren Rand (set-view-samples). Liefert die Kennung oder nil mit Grund."
          (let [id (plain-view width height)]
            (when (and id (>= id 0) options (not= options.stage nil) (not= options.stage :world))
              (let [(n why) (stages.number options.stage)]
                (if n
                    (c.engine_view_set_stage id n)
                    (do (c.engine_remove_view id)
                        (error (.. "view: " (tostring why)) 2)))))
            (when (and id (>= id 0) options (not= options.samples nil))
              (when (and (not= options.samples 1) (not= options.samples 4))
                (c.engine_remove_view id)
                (error (.. "view: :samples 1 oder 4, nicht " (tostring options.samples)) 2))
              (exports.set-view-samples id options.samples))
            id))))
(tset exports :view-stage
      (fn [view]
        "Der Name der Bühne, die die Ansicht zeigt; nil für die Welt (und wenn es sie nicht gibt)."
        (let [n (c.engine_view_stage view)]
          (when (> n 0) (or (stages.name-of n) n)))))
(tset exports :set-light-stage
      (fn [light name]
        "Das Licht leuchtet nur auf der Bühne name und nur in deren Ansichten (nil oder :world: in der Welt).
        Liefert true, sonst false oder nil und den Grund."
        (let [(n why) (stages.number name)]
          (if n
              (c.engine_light_set_stage light n)
              (values nil why)))))
(tset exports :set-view-environment
      (fn [view path]
        "Übernimmt von einer .environment für die Bühnenansicht view Sonne (Richtung, Farbe), Umgebungslicht, Himmelsfarben
        (nur als Licht) und Belichtung (Faktor, EV) wie set-view-light; was die Datei sonst nennt, meldet eine Zeile.
        Liefert true oder nil und den Grund."
        (stages.set-environment view (asset-file path) exports.set-view-light)))
(tset exports :light-stage
      (fn [light]
        "Der Name der Bühne des Lichts; nil für die Welt (und wenn es das Licht nicht gibt)."
        (let [n (c.engine_light_stage light)]
          (when (> n 0) (or (stages.name-of n) n)))))

;; Was nicht da ist, ist nil, und mit nil geschieht nichts: Misslingt ein Anlegen (zu viele Lichter, eine fehlende
;; Klangdatei), liefert es nil; alles, was danach mit dieser Nummer gerufen wird, tut dann einfach nichts, statt mit
;; einem Skriptfehler abzubrechen. Ein Spiel mit einem Licht zu viel läuft so weiter, nur ohne dieses Licht.
(fn quiet [action]
  "Dieselbe Funktion, die mit nil als erstem Wert nichts tut und nil liefert."
  (fn [id ...]
    (when (not= id nil) (action id ...))))

;; Die Arten von Dingen, die eine Nummer haben: Für sie gilt das bei allem, was sie einstellt oder entfernt.
(local numbered [:emitter :light :sound :decal :scatter :vehicle :joint :terrain :nav-door
                 :video :music :zone :ladder :nav-ladder :view :texture :height-map
                 :uv-program :material-program :material-grid :drawing-texture :flare :flare-profile :box :drawing :element
                 :world-text :ribbon])
(each [name action (pairs exports)]
  (when (= (type name) :string)
    (each [_ kind (ipairs numbered)]
      (when (or (= name (.. "remove-" kind)) (= (name:sub 1 (+ 5 (length kind))) (.. "set-" kind "-")))
        (tset exports name (quiet action))))))
;; Dazu, was sonst eine solche Nummer als ersten Wert nimmt.
(each [_ name (ipairs [:retain-uv-program :drop-uv-program :set-entity-stage :entity-stage :view-stage :save-view :light-stage :mix-program :mix-clear :mix-slot :set-entity-material-clock :entity-material-clock :entity-material-clock-routes :set-entity-material-params :clear-entity-material-params :entity-material-param :entity-material-params :set-entity-material-extra :clear-entity-material-extra :entity-material-extra :entity-material-extras :set-entity-program-map :clear-entity-program-map :entity-program-map :entity-program-maps :set-entity-blend :entity-blend :entity-blends :height-map-sample :evaluate-uv-program :evaluate-material-program :texture-height :ground-part :ground-body :set-body-impacts :set-occluder :occluder? :burst :play-sound :play-sound-at :play-sound-on :stop-sound :sound-playing? :sound-duration :sound-channels :animation-boundary :animation-name :animation-source :animation-node-keys :animation-root-delta :animation-root-at :animation-root-motion :animation-pace :animation-curve-names :animation-curve-value :animation-curve-at :hinge-from-clips :puppet-delay :set-animation-boundary :pose-transition :restore-pose-transition :puppet-partial :puppet-spring :set-body-filter :body-filter :set-body-solid :body-solid :raycast-body :set-body-ccd :body-ccd? :set-body-offset :body-offset :body-center :move-body-to :move-figure
                       :zone-contains? :watch-zones :set-nav-character-kind
                       :play-music :pause-music :music-time :music-duration :music-playing?
                       :play-video :pause-video :video-time :video-duration :video-playing? :video-size
                       :fill-scatter :remove-scatter-part :place-decal :turn-decal :decal-serial :add-wheel :control-vehicle :vehicle-speed :vehicle-wheel
                       :vehicle-state :restore-vehicle
                       :terrain-height :nav-door-open? :nav-door-locked?
                       :view-position :view-target :view-direction :view-lens :view-roll :view-size :view-visible? :view-count :step-view
                       :set-entity-highlight :entity-highlight :entity-drawn-age :pick-entity :light-of :set-entity-light :set-view-model :view-model :set-sky-model :sky-model
                       :flare-place :flare-profile-size
                       :push-ui-focus :ui-shortcut :raise-element :element-state :element? :element-rect :element-content :element-visual :element-parent :element-owner :element-rotation :box-owner :drawing-owner
                       :configure-cells :cells-columns :cells-rows :cells-codes :cells-fore :cells-back :cells-row-back
                       :cells-hidden :cells-column-chars :cells-column-gap :cells-row-height :cells-changed
                       :cells-geometry-changed :cells-set-scroll :cells-scroll :cells-hit :set-cell :set-cell-column
                       :set-cell-row-height :set-cell-column-hidden :set-cells-background :cell-palette
                       :box? :drawing? :begin-drawing :end-drawing :drawing-rect :drawing-line :drawing-triangle
                       :drawing-text :drawing-symbol
                       :clear-box-world
                       :world-text-width :world-text-height])]
  (tset exports name (quiet (. exports name))))

;; Anlegen liefert die Nummer oder nil.
;; (Auch das Abspielen legt etwas an: eine Stimme.)
(each [_ name (ipairs [:height-map :uv-program :material-program :texture-height :derived-height-map :load-texture-set :decal-texture :make-texture :view :spawn :emitter :light :sound :play-sound :play-sound-at :play-sound-on :video :music :zone-box :zone-sphere :zone-mesh :box :text-box :drawing :element])]
  (let [create (. exports name)]
    (tset exports name (fn [...]
                         (let [id (create ...)]
                           (when id (made id)))))))
;; Materialdateien: Modelle nehmen <modell>.materials/<Name>.material und
;; materials/<Name>.material des Projekts ohne weitere Angabe.
((. (require :materials) :install) exports)
;; Globale Vorgabe für abgeleitete Karten (die Regeln je Modell stehen in <modell>.model, die je Material in der
;; .material; beide gewinnen). Teile dürfen model_rules nicht einbinden, engine.fnl schon.
(let [rules (require :model_rules)]
  (set exports.set-derived-maps (fn [options]
                                  "Setzt die globale Vorgabe für fehlende PBR-Karten, die aus der Farbtextur entstehen.
                                  Mit false aus; Regeln je Modell und Material gewinnen."
                                  (rules.derived-maps nil nil options))))
;; Einstellungen je Modell: <modell>.model neben der Datei, ohne weitere Angabe.
((. (require :model_files) :install) exports)

exports
