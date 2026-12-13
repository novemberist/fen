! Der gemeinsame Zustand der laufenden Engine: Szene, Caches, Kamera, Licht, Eingabe, feste Körper, Bewegungsabläufe.
! Hier stehen nur Daten. Was pro Frame mit ihnen geschieht, steht in engine_frame; die Funktionen der Skript-API
! stehen nach Themen geordnet in den Modulen api_*. Hauptprogramm und Skript-Schnittstelle benutzen engine_state,
! das alles zusammenführt.
module engine_world
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t, c_null_ptr, c_ptr, c_char, c_loc, c_null_char
    use :: platform, only: MOUSE_BUTTONS, PAD_AXES, PAD_BUTTONS
    use, intrinsic :: iso_fortran_env, only: int8, int64, real64
    use :: scene_source, only: scene_description
    use :: string_map_module, only: string_map
    use :: bodies, only: body_world
    use :: entities, only: entity_store
    use :: models, only: model, model_cache
    use :: light_compute, only: light_computer
    use :: light_field, only: voxel_field
    use :: zones, only: zone_set
    use :: light_probes, only: probe_grid
    use :: pipelines, only: SHADOW_VIEWS
    use :: effects, only: MAX_EMITTERS, MAX_PARTICLES, SPRITE_FLOATS, effect_system
    use :: light_cells, only: MAX_LIGHTS
    use :: nav_grid, only: MAX_PATH_POINTS, nav_field
    use :: scatter, only: scatter_field
    use :: sky_time, only: sky_clock, sky_light
    use :: wind, only: wind_state
    use :: renderer, only: camera_view, decal_draw, draw_batch, light_setup, MAX_STENCIL_MASKS
    use :: decals, only: DECAL_FLOATS, MAX_GROUPS, MAX_SHOWN, decal_set, decal_text
    use :: debug_lines, only: line_set
    use :: text_overlay, only: text_layer
    use :: textures, only: texture_cache
    use :: color_lut, only: lut_store
    use :: view_effects, only: view_effect_state
    implicit none
    public



    ! Größe der Entity-Arrays. Sie steht fest, weil Skripte die Adressen der Arrays behalten.
    integer, parameter :: ENTITY_CAPACITY = 131072
    ! Bewegte Modelle brauchen pro sichtbarem Exemplar eine Matrix je Knoten und pro Teil einen Eintrag in der
    ! Liste der Exemplare; dafür ist hinter den Plätzen der Entities dieser Vorrat.
    integer, parameter :: POSE_CAPACITY = 32768
    integer, parameter :: POSE_INSTANCE_CAPACITY = 65536
    ! Bewuchs und Kleinkram: so viele Exemplare können zugleich im Bild stehen; ihre Matrizen und Listeneinträge
    ! liegen hinter denen der bewegten Modelle.
    integer, parameter :: SCATTER_VISIBLE = 131072
    integer, parameter :: TRANSFORM_CAPACITY = ENTITY_CAPACITY + POSE_CAPACITY + SCATTER_VISIBLE
    ! Die Liste der Exemplare: einmal aus Sicht der Kamera, einmal je Schattenstufe, dahinter die bewegter Modelle.
    integer, parameter :: INSTANCE_CAPACITY = (1 + SHADOW_VIEWS) * ENTITY_CAPACITY + POSE_INSTANCE_CAPACITY + SCATTER_VISIBLE
    integer, parameter :: MAX_MODELS = 16384
    ! Zeichenaufträge je Bild: Der Vorrat beginnt mit BATCH_START (für die Schattenkarte SHADOW_VIEWS mal so viele)
    ! und wächst bei Bedarf bis batch_limit (engine_limits.f90; Vorgabe BATCH_CEILING).
    integer, parameter :: BATCH_START = 4096
    integer, parameter :: BATCH_CEILING = 131072
    integer :: batch_limit = BATCH_CEILING
    integer, parameter :: CONTACT_CAPACITY = 4096
    character(len=*), parameter :: FONT_ATLAS = "assets/fonts/mono.png"
    ! SDL-Scancodes liegen unter 512.
    integer, parameter :: KEY_COUNT = 512

    type(entity_store), target :: scene_entities
    type(lut_store) :: color_lut_files
    type(texture_cache) :: texture_files
    type(model_cache), target :: model_files
    ! Zahl der Ansichten (view), die gerade sammeln und zeichnen (angelegt und sichtbar, bis acht); nur mit
    ! mindestens einer ruft engine_scene engine_views auf, dessen Besitzer alle Nebenfelder hält.
    integer :: secondary_active = 0
    type(camera_view) :: camera
    ! Die Kamera, mit der das Bild entsteht: zwischen dem Stand zu Beginn des laufenden Schritts der Spiellogik und
    ! dem jetzigen, so wie die Entities.
    type(camera_view) :: view_camera
    type(camera_view) :: previous_camera
    ! Ansicht der Szene im Rechteck (Elementart viewport). Eigene Kamera, getrennt von camera, wie diese
    ! zwischen zwei Schritten gemischt; das Rechteck in Einheiten der Zeichenfläche (720 hoch), y nach unten. Gehört
    ! zum Fenster, nicht zur Welt: clear-world lässt beides stehen. Ohne aktives Rechteck ist jedes Bild das alte.
    integer :: collecting_viewport = 1
    type(camera_view) :: viewport_camera(4)
    type(camera_view) :: previous_viewport_camera(4)
    logical :: viewport_active(4) = .false.
    real(c_float) :: viewport_rect(4, 4) = 0.0_c_float
    ! Hervorheben der Auswahl. Je Entity-Platz (ab 0) eine Farbnummer: 0 aus, 1 bis 8 die Farben der Auswahl
    ! (api_pick). highlight_used zählt die markierten Plätze; ist es 0, kostet das Hervorheben je Bild nichts.
    ! Der Vorrat gehört zur Welt: clear-world setzt ihn zurück, spawn auf einem wiedervergebenen Platz ebenso.
    integer(c_int32_t), allocatable :: highlight(:)
    integer :: highlight_used = 0
    ! Länge eines Schritts der Spiellogik in Sekunden.
    real(c_float), parameter :: TICK = 1.0_c_float / 60.0_c_float
    ! Das Grafikgerät, für alles, was zur Laufzeit eigene Texturen anlegt (Videos).
    type(c_ptr) :: gpu_device = c_null_ptr
    ! Zonen (Bereiche, die wissen, was in ihnen liegt) und die Liste der zuletzt gesuchten (api_zones_at).
    type(zone_set), target :: zone_world
    integer(c_int32_t), target :: zone_found(64) = -1
    ! Text im Bild; der Renderer zeichnet ihn über die Szene.
    type(text_layer) :: hud
    ! Vorberechnetes indirektes Licht der gerade geladenen Szene.
    type(probe_grid) :: light_grid
    ! Indirektes Licht zur Laufzeit: Voxel der festen Geometrie; ob und wie viele Messpunkte je Bild neu beleuchtet
    ! werden; wo die Runde im Bereich um die Kamera steht und die wievielte es ist.
    type(voxel_field) :: light_voxels
    ! Welche Messpunkte unter dem Boden, in einem Körper oder außerhalb des Baus stecken (Befund der letzten Runde).
    logical, allocatable :: light_buried(:, :, :)
    logical :: dynamic_light = .false.
    ! Das Gitter als Fenster um die Kamera (light_set_window): Es rückt mit ihr, jeweils um light_window_step
    ! Messpunkte (ein Viertel seiner Breite). light_static merkt je Entity (Platz ab 1), ob sie als feste
    ! Geometrie in den Voxeln steht: Solche trägt das Rücken im neuen Streifen nach, und beim Entfernen der Entity
    ! geht ihre Geometrie wieder heraus.
    logical :: light_window_on = .false.
    integer :: light_window_step = 0
    logical, allocatable :: light_static(:)
    ! Ob Lichtkarten der Modelle gelten (vorberechnetes Licht des Originals) oder die Engine alles selbst beleuchtet.
    logical :: lightmaps_on = .true.
    ! Das Rechnen dafür auf der Grafikkarte, und ob sie es tun soll (--light-cpu am Hauptprogramm verbietet es).
    type(light_computer) :: light_card
    logical :: light_on_card = .true.
    integer :: relight_budget = 256
    integer :: relight_cursor = 0
    integer :: relight_far_cursor = 0
    integer :: relight_round = 0
    real(c_float) :: clear_color(3) = [0.004_c_float, 0.010_c_float, 0.030_c_float]
    ! Vom Hauptprogramm pro Frame aus den Tastatur-Ereignissen gepflegt; Index ist der Scancode.
    logical :: keys_down(0:KEY_COUNT - 1) = .false.
    ! Stand der Tasten im vorigen Frame; daraus ergibt sich, was neu gedrückt wurde.
    logical :: keys_before(0:KEY_COUNT - 1) = .false.
    ! Tasten, für die das System seit dem vorigen Schritt eine Wiederholung gemeldet hat (SDL `repeat`); gilt für
    ! einen Schritt und geht nur an Fokusziele mit key-events (ui_focus).
    logical :: keys_repeat(0:KEY_COUNT - 1) = .false.
    ! Maus und Gamepad für den laufenden Schritt der Spiellogik. mouse_values für Skripte: Bewegung x, y seit dem
    ! vorigen Schritt, Ort x, y im Fenster, Rad.
    logical :: mouse_now(MOUSE_BUTTONS) = .false., mouse_before(MOUSE_BUTTONS) = .false.
    real(c_float), target :: mouse_values(7) = 0.0_c_float
    ! Vom Skript gesetzt: ob Escape das Programm beendet, und der Wunsch, es jetzt zu beenden.
    logical :: escape_quits = .true.
    ! Breite der Zeichenfläche für Text und Flächen beim jetzigen Fenster (ihre Höhe ist fest).
    real(c_float) :: canvas_width = 1280.0_c_float
    ! Höhe des Fensters in Bildpunkten, für Oberflächen, die in Bildpunkten rechnen.
    real(c_float) :: window_pixels = 720.0_c_float
    ! Bildschirmskalierung (Bildpunkte je logischem Punkt), gewählte Skalierung und die daraus folgende Skalierung
    ! der Einheit dp (display_scale * ui_scale). ui_units: 0 die 720er-Zeichenfläche (Vorgabe), 1 dp, 2 Bildpunkte.
    ! scale_changed merkt einen Wechsel der Bildschirmskalierung bis zum Lesen durch das Skript.
    real(c_float) :: display_scale = 1.0_c_float
    real(c_float) :: ui_scale = 1.0_c_float
    integer :: ui_units = 0
    logical :: scale_changed = .false.
    ! Auflösung der Szene (api_view, das Hauptprogramm gibt sie je Bild an den Renderer): Anteil an der Größe des
    ! Fensters (1: wie das Fenster) oder, wenn scene_lines > 0, eine feste Höhe in Bildpunkten. Gehört wie Vollbild
    ! und Fenstergröße zum Fenster, nicht zur Welt (clear-world lässt sie). window_format: die Größe, die ein Skript
    ! dem Fenster zuletzt gegeben hat (0: keine); Bildschirmfotos haben von da an dieses Format.
    real(c_float) :: scene_share = 1.0_c_float
    integer :: scene_lines = 0
    logical :: pixel_bloom_requested = .false.
    logical :: smooth_scroll = .true., step_blend = .false.
    integer :: scene_pixels(3) = 0
    real(c_float) :: scene_border(3) = 0
    integer :: window_format(2) = 0
    logical :: quit_requested = .false.
    ! Ob die Zeit in festen Schritten läuft (ein Schritt je Bild: Bildschirmfotos, Mitschnitte, Prüfläufe). Dann darf
    ! nichts davon abhängen, wie schnell das Laden im Hintergrund ist.
    logical :: fixed_steps = .false.
    ! Optionale Gesamtdauer vor der Vorladefertigstellung in Millisekunden; 0 aus.
    ! Einstellung: F5 und Weltleeren erhalten sie, Engine-Start setzt sie zurück.
    real(c_float) :: preload_frame_budget_ms = 0.0_c_float
    ! Pause: Feste Körper und Bewegungsabläufe stehen, Skript und Bild laufen weiter.
    logical :: paused = .false.
    ! Zeit zum Hinsehen (api_time, das Hauptprogramm setzt sie um): der Faktor auf die Zeit vor dem Sammler der festen
    ! Schritte (1: wie immer), die Pause der Entwicklung (nichts läuft, auch das Skript nicht; etwas anderes als
    ! paused, die Pause eines Spiels), die Schritte, die in der Pause noch einzeln zu gehen sind (je Bild einer), und
    ! ob es Pause und Einzelschritt überhaupt gibt (nur im Entwicklungsmodus: Mit --release käme aus der Pause
    ! niemand heraus, weil das Skript in ihr nicht läuft).
    real(c_float) :: time_scale = 1.0_c_float
    logical :: time_paused = .false.
    integer :: time_steps = 0
    logical :: time_tools = .false.
    ! Die freie Kamera der Entwicklung: Solange sie an ist, entsteht das Bild aus ihr statt aus der Kamera des
    ! Spiels (free_view: Standort und Blickziel; Linse wie die des Spiels). camera selbst bleibt unberührt.
    logical :: free_camera_on = .false.
    real(c_float) :: free_view(6) = 0.0_c_float
    logical :: pad_present = .false.
    logical :: pad_now(0:PAD_BUTTONS - 1) = .false., pad_before(0:PAD_BUTTONS - 1) = .false.
    real(c_float) :: pad_stick(0:PAD_AXES - 1) = 0.0_c_float
    ! Texteingabe für Skripte: ob eines Text annehmen will (das Hauptprogramm setzt es am Fenster um), und was seit
    ! dem letzten Schritt der Spiellogik getippt wurde (UTF-8, dazwischen Steuerzeichen, siehe TYPED_* in platform).
    logical :: text_input_wanted = .false.
    character(len=4096) :: typed_text = ""   ! wie events%typed: lange eingefügte Pfade ungekürzt
    integer :: typed_count = 0
    ! Ausführlicher Textbetrieb für Skripte (set_text_input_mode): 0 einfach, 1 mit Auswahl-, Bearbeitungs- und
    ! Worttasten als Steuerzeichen und mit dem Vorschlag des IME.
    integer :: text_input_mode = 0
    ! Vorschlag des IME, zuletzt vom Fenster gemeldet: activ, wenn einer gilt (auch ein leerer); Start und Auswahl in
    ! Bytes. Skripte lesen ihn je Schritt, bis das Fenster einen neuen meldet.
    logical :: proposal_active = .false.
    character(len=4096) :: proposal_text = ""
    integer :: proposal_count = 0, proposal_start = -1, proposal_select = -1
    ! Ob das Skript die Maus gefangen haben will; das Hauptprogramm setzt es am Fenster um.
    logical :: mouse_capture_wanted = .false.
    ! Eigener Mauszeiger (api_cursor): der Ausschnitt des Bilds in seinen eigenen Maßen (4 Bytes je Bildpunkt, Spalte,
    ! Zeile), die Spitze darin (ab 0), die verlangte Höhe (in Einheiten der Zeichenfläche oder, mit cursor_in_pixels,
    ! in Bildpunkten des Fensters; 0: wie der Ausschnitt), und ob der Zeiger zu sehen sein soll. Gehört zum Fenster,
    ! nicht zur Welt.
    integer(c_int8_t), allocatable :: cursor_source(:, :, :)
    integer :: cursor_hot(2) = 0
    real(c_float) :: cursor_size = 0.0_c_float
    logical :: cursor_in_pixels = .false.
    logical :: cursor_custom = .false.
    logical :: cursor_shown = .true.

    real(c_float), allocatable, target :: matrices(:, :, :)
    ! Sichtbare Entities nach Modell geordnet und die Zeichenaufträge des laufenden Frames.
    integer(c_int32_t), allocatable, target :: order(:)
    type(draw_batch), allocatable, target :: batches(:)
    integer :: batch_count = 0
    integer :: model_first(MAX_MODELS) = 0, model_instances(MAX_MODELS) = 0
    real(c_float) :: model_bounds(MAX_MODELS) = 0.0_c_float
    real(c_float) :: model_centers(3, MAX_MODELS) = 0.0_c_float
    ! Hüllquader je Modell im Raum des Modells (models%low, high), für die Prüfung auf Verdeckung; bei bewegten
    ! Modellen der Würfel um ihre Kugel.
    real(c_float) :: model_low(3, MAX_MODELS) = 0.0_c_float, model_high(3, MAX_MODELS) = 0.0_c_float
    ! Detailstufen je Modell: das gröbere Modell für die Ferne (0: keines), die Entfernung, ab der es gilt, und die,
    ! ab der das Modell nicht mehr erscheint (0: unbegrenzt); jeweils für eine Entity der Größe 1.
    integer :: model_far(MAX_MODELS) = 0
    real(c_float) :: model_far_distance(MAX_MODELS) = 0.0_c_float
    real(c_float) :: model_draw_distance(MAX_MODELS) = 0.0_c_float
    ! Wie stark sich Entities mit diesem Modell im Wind wiegen (Bäume, Masten; 0: gar nicht).
    real(c_float) :: model_sway(MAX_MODELS) = 0.0_c_float
    ! Weiches Überblenden der Detailstufen: Anteil der Wechselentfernung, über den zwei Stufen ineinander
    ! übergehen und über den vor der Sichtweite ausgeblendet wird (0: harter Wechsel).
    real(c_float) :: detail_band = 0.15_c_float
    ! Beleuchtung: Sonne und Umgebungslicht stehen in lights; die Punktlichter liegen hier mit ihrem Schalter und
    ! werden pro Frame ohne die ausgeschalteten in lights übertragen.
    type(view_effect_state) :: view_effect
    type(sky_clock) :: world_clock
    type(sky_light) :: world_light
    real(c_float) :: legacy_sun_direction(3)
    type(light_setup) :: lights
    real(c_float) :: light_position(3, MAX_LIGHTS) = 0.0_c_float
    real(c_float) :: light_color(3, MAX_LIGHTS) = 1.0_c_float
    real(c_float) :: light_range(MAX_LIGHTS) = 5.0_c_float
    ! Strahler: wohin sie leuchten und der Kosinus ihres inneren und äußeren Kegelwinkels (äußerer 0: Punktlicht).
    real(c_float) :: light_direction(3, MAX_LIGHTS) = 0.0_c_float
    real(c_float) :: light_cone(2, MAX_LIGHTS) = 0.0_c_float
    logical :: light_on(MAX_LIGHTS) = .false.
    ! Ob der Platz vergeben ist; ein zurückgegebenes Licht (light_remove) macht ihn für das nächste frei.
    logical :: light_used(MAX_LIGHTS) = .false.
    ! Ob ein Strahler Schatten werfen darf; die nächsten SPOT_SHADOWS davon tun es.
    logical :: light_shadow(MAX_LIGHTS) = .false.
    ! Schablonenmasken (set-stencil-mask-clear/-compare): je Maske, ob ihr Volumen vor dem Aufbau die Schablone
    ! löscht und ob die Beiträge gegen den Zähler geprüft werden. Einstellungen wie die Schatten: Weltleeren und F5
    ! lassen sie stehen. Welche Modelle Volumen aufbauen und welche Beiträge geprüft werden, steht am Modell
    ! (models%model%stencil_volume/stencil_gate).
    logical :: stencil_mask_clear(MAX_STENCIL_MASKS) = .true.
    logical :: stencil_mask_compare(MAX_STENCIL_MASKS) = .true.
    ! Die Lichter, für den Shader in ihr Gitter sortiert (light_cells.f90); pro Frame neu gefüllt.
    real(c_float), allocatable, target :: light_data(:)
    ! Partikel (Wetter, Rauch, Feuer) und ihre Zahlenreihe für den Renderer, pro Frame neu gefüllt.
    type(effect_system) :: particles
    ! Wegfindung: das Gitter über dem Boden und die Wegpunkte der letzten Suche (x, Höhe, z).
    type(nav_field) :: navigation
    ! Der Auftrag, aus dem jedes Gitter entsteht (api_nav: Start, Vorrücken in Portionen, Mitwandern, Neubau nach
    ! geänderter Kollision): Einstellungen des letzten Abtastens, das Gitter, das gerade entsteht, und wie weit es
    ! ist. Die Fassung zählt jedes neue Gitter, damit Skripte neu planen.
    type :: nav_scan
        ! halbe Kantenlänge, Zelle, Höhe der Strahlen, Stufe, Abstand, Platz nach oben (wie bei nav_build)
        real(c_float) :: settings(6) = 0.0_c_float
        real(c_float) :: centre(2) = 0.0_c_float
        real(c_float) :: corner(2) = 0.0_c_float
        real(c_float) :: size = 1.0_c_float
        integer :: cells = 0
        ! 0: nichts zu tun, 1: Böden abtasten (Zeilen row bis last), 2: Trennungen prüfen; row ist die nächste Zeile
        integer :: stage = 0
        integer :: row = 1
        integer :: last = 0
        ! Erledigte und geplante Zeilen des laufenden Auftrags (Fortschritt).
        integer :: done = 0
        integer :: planned = 0
        ! watch: Ändert sich die unbewegliche Kollision im Bereich, entsteht das Gitter ab der ersten betroffenen
        ! Zeile neu (die Höhen des letzten Abtastens bleiben dafür liegen). carry_old: am Ende carry statt settle.
        logical :: watch = .false.
        logical :: carry_old = .false.
        ! Grundriss (min x, min z, max x, max z) der unbeweglichen Körper, die seit dem letzten Vorrücken kamen oder
        ! gingen (note_static_change); leer, solange min > max.
        real(c_float) :: changed(4) = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
        real(c_float), allocatable :: heights(:, :, :)
        integer, allocatable :: counts(:, :)
        type(nav_field) :: field
    end type nav_scan
    type(nav_scan) :: nav_job
    integer :: nav_version = 0
    ! Schichten aus Bewuchs und Kleinkram und wie viele Exemplare davon im letzten Bild standen.
    type(scatter_field) :: greenery
    ! Decals: die Decals selbst, ihre Bilder (jede Datei einmal; die Nummer steht im Decal), die Zahlenreihe und
    ! die Gruppen für den Renderer.
    integer, parameter :: MAX_DECAL_IMAGES = 256
    type(decal_set) :: scene_decals
    type(c_ptr) :: decal_images(MAX_DECAL_IMAGES) = c_null_ptr
    ! Namen ohne feste Länge, damit lange Bildnamen nicht still abgeschnitten werden.
    type(decal_text) :: decal_image_paths(MAX_DECAL_IMAGES)
    ! Platz des Dateibilds im Texturvorrat (release_decal); 0: keiner oder ein Textursatz.
    integer :: decal_image_slots(MAX_DECAL_IMAGES) = 0
    integer :: decal_image_count = 0
    real(c_float), target :: decal_data(MAX_SHOWN * DECAL_FLOATS) = 0.0_c_float
    type(decal_draw), target :: decal_groups(MAX_GROUPS)
    ! Der Wind über der Welt. Die Wolken ziehen mit einem Vielfachen davon, solange ihnen das Skript keinen
    ! eigenen Wind gegeben hat (cloud_wind_fixed).
    type(wind_state) :: air
    logical :: cloud_wind_fixed = .false.
    integer :: scatter_shown = 0
    real(c_float), target :: nav_points(3, MAX_PATH_POINTS) = 0.0_c_float
    ! Je Wegpunkt der letzten Suche die Tür auf dem Weg dorthin (0: keine).
    integer :: nav_doors(MAX_PATH_POINTS) = 0
    real(c_float), allocatable, target :: sprite_data(:)
    ! Bilder der Partikelquellen (c_null_ptr: Scheibchen) und die Gruppen der Partikel nach Bild für den Renderer.
    type(c_ptr) :: emitter_images(MAX_EMITTERS) = c_null_ptr
    integer, target :: sprite_group_first(MAX_EMITTERS + 1) = 0, sprite_group_count(MAX_EMITTERS + 1) = 0
    integer :: sprite_group_emitter(MAX_EMITTERS + 1) = 0
    type(c_ptr), target :: sprite_group_image(MAX_EMITTERS + 1) = c_null_ptr
    integer :: light_count = 0
    ! Schatten der Sonne: an oder aus, halber Durchmesser des beschatteten Bereichs um den Blickpunkt, Stärke.
    logical :: shadows_on = .true.
    ! Bis in diese Entfernung vor der Kamera reichen die Schatten der Sonne.
    real(c_float) :: shadow_reach = 100.0_c_float
    real(c_float) :: shadow_strength = 1.0_c_float
    ! Wie weich der Rand der Sonnenschatten ist: 0 scharf (klarer Himmel), 1 breit verwaschen (bedeckt).
    real(c_float) :: shadow_softness = 0.0_c_float
    type(draw_batch), allocatable, target :: shadow_batches(:)
    integer :: shadow_batch_count = 0
    ! Je Schattenstufe: wo in der Liste der Exemplare ihre Modelle stehen und wie viele es je Modell sind.
    integer :: shadow_first(MAX_MODELS, SHADOW_VIEWS) = 0, shadow_instances(MAX_MODELS, SHADOW_VIEWS) = 0
    ! Der Bereich (kleinstes x und z, größtes x und z), in dem seit dem letzten Abtasten unbewegliche Körper
    ! dazugekommen oder verschwunden sind: Die Karte der obersten Höhen für Regen und Schnee tastet nur dort neu ab.
    real(c_float) :: static_changed(4) = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
    ! Zahl der im letzten Frame sichtbaren Entities, für Messungen.
    integer :: last_visible = 0
    type(c_ptr) :: window_handle = c_null_ptr
    ! Paare sich berührender Entities, zu Beginn jedes Frames neu bestimmt.
    integer(c_int32_t), allocatable, target :: contact_first(:), contact_second(:)
    integer :: contacts = 0

    ! Feste Körper der Entities und das Ergebnis des letzten Strahls für Skripte: Entfernung, Trefferpunkt, Normale,
    ! Untergrund.
    type(body_world), target :: physics
    real(c_float), target :: last_ray(8) = 0.0_c_float
    ! Abzug einer Entity für Spielstände (Aufbau in api_snapshot): entity_snapshot schreibt hierher, entity_restore
    ! liest von hier.
    integer, parameter :: SNAPSHOT_FLOATS = 40
    real(c_float), target :: snapshot_values(SNAPSHOT_FLOATS) = 0.0_c_float
    ! Dazu die gehaltene Pose der Entity des Abzugs (eine liegende Gliederpuppe): je Knoten zwölf Zahlen, die oberen
    ! drei Zeilen seiner Lage gegenüber dem Elternknoten, spaltenweise. Die Zahl der Knoten steht im Abzug selbst.
    ! Ein Gerüst mit mehr Knoten als SNAPSHOT_POSE_NODES kommt ohne seine Pose in den Abzug.
    integer, parameter :: SNAPSHOT_POSE_NODES = 256
    real(c_float), target :: snapshot_pose_values(12 * SNAPSHOT_POSE_NODES) = 0.0_c_float

    ! Ereignisse in Bewegungsabläufen (ein Schritt, ein Schuss), seit dem letzten Schritt der Spiellogik überschritten:
    ! je eines die Kennung der Entity und die Nummer seiner Art. Arten sind Namen, nummeriert ab 1 in der Reihenfolge,
    ! in der sie zuerst vorkommen (event_kinds); dieselbe Art hat in allen Modellen dieselbe Nummer.
    integer, parameter :: MAX_EVENTS = 1024
    integer(c_int32_t), target :: event_entity(MAX_EVENTS) = 0, event_kind(MAX_EVENTS) = 0
    integer :: event_count = 0
    type(string_map) :: event_kinds
    integer :: event_kind_count = 0

    ! Geladene Szenenbeschreibungen nach Pfad; Skripte fragen ihre Knoten einzeln ab. Texte gehen als C-Zeichenkette
    ! in text_buffer zurück, Zahlen eines Knotens in node_values; beide gelten bis zum nächsten Aufruf.
    integer, parameter :: NODE_VALUE_COUNT = 32
    type :: scene_origin
        character(len=:), allocatable :: path
        integer(int64) :: signature = -1          ! Kennzahl des Dateiinhalts beim Laden
        integer :: version = 0                    ! zählt, wie oft die Datei neu gelesen wurde
    end type scene_origin
    type(scene_description), allocatable, target :: scenes(:)
    type(scene_origin), allocatable :: scene_origins(:)
    type(string_map) :: scene_by_path
    integer :: scene_count = 0
    ! Der Puffer wächst mit dem längsten Text (shared_text); Skripte kopieren den Text sofort und halten keine Adresse.
    character(kind=c_char), allocatable, target :: text_buffer(:)
    real(c_float), target :: node_values(NODE_VALUE_COUNT) = 0.0_c_float
    integer :: orphans(256)
    real(c_float), parameter :: CAMERA_JUMP_SQUARED = 9.0_c_float

    ! Bewegungsablauf jeder Entity (Index ist die Entity-Nummer): Ablauf ab 1 (0: Ruhelage), Zeit darin, Tempo.
    integer, allocatable :: animation_clip(:)
    real(c_float), allocatable :: animation_time(:), animation_speed(:), animation_duration(:)
    logical, allocatable :: animation_loop(:)
    ! Überblenden: der Ablauf, aus dem eine Entity gerade kommt (0: keiner), sein Zeitpunkt, seine Dauer und ob er
    ! sich wiederholt; dazu wie lange das Überblenden schon läuft und wie lange es dauert.
    integer, allocatable :: animation_from(:)
    real(c_float), allocatable :: animation_from_time(:), animation_from_duration(:), animation_fade(:), animation_fade_length(:)
    logical, allocatable :: animation_from_loop(:)
    logical :: animations_used = .false.
    ! Dichte Liste der Plätze (ab 0) mit laufendem Ablauf oder Überblenden, nach Platz geordnet; animation_listed je
    ! Platz. Der Animationsschritt läuft über sie statt bis zur Hochwassermarke (engine_animation_list).
    integer, allocatable :: animation_list(:)
    logical, allocatable :: animation_listed(:)
    integer :: animation_count = 0
    ! Zeit des Bildes für wandernde Texturen (uv_scroll der Materialien), in doppelter Genauigkeit: Die
    ! Verschiebung ist Tempo mal diese Zeit, auf eine Kachel gekürzt, und bleibt so auch nach Stunden glatt.
    real(real64) :: scroll_clock = 0.0_real64
    ! Entities, die sich im Bild der Kamera zudrehen (Index ist die Entity-Nummer): 0 nicht, BILLBOARD_UPRIGHT nur
    ! um die Hochachse (Bäume, Büsche), BILLBOARD_FULL ganz zum Auge (Lichtschein, Rauch als Bild), BILLBOARD_VIEW
    ! parallel zur Bildebene mit Quer- und Hochachse der Kamera (Sprite wie im Bildrechteck alter Renderer).
    ! billboards_used sagt, ob es je eine gab.
    integer, parameter :: BILLBOARD_UPRIGHT = 1, BILLBOARD_FULL = 2, BILLBOARD_VIEW = 3
    integer(int8), allocatable :: billboard_mode(:)
    logical :: billboards_used = .false.
    ! Ein- und ausgeblendete Knoten je Entity (Skript set_node_visible): je Entity (ab 0) eine verkettete Liste von
    ! Einträgen, node_mark_head nennt den ersten oder 0. Ein Eintrag nennt den Knoten (ab 1), ob er ausgeblendet ist
    ! (er überstimmt die Vorgabe der Datei, rig%hidden) und den nächsten Eintrag der Entity. Freie Einträge hängen
    ! über node_mark_next an node_mark_free; node_mark_used ist der höchste je vergebene. Die Prozeduren dazu
    ! stehen in engine_poses (mark_node, forget_marks, concealed_nodes).
    integer, parameter :: MAX_NODE_MARKS = 4096
    integer, allocatable :: node_mark_head(:)
    integer :: node_mark_node(MAX_NODE_MARKS) = 0, node_mark_next(MAX_NODE_MARKS) = 0
    logical :: node_mark_hidden(MAX_NODE_MARKS) = .false.
    integer :: node_mark_free = 0, node_mark_used = 0
    ! Getauschte Farbtexturen je Entity (Skript entity_set_texture): Einträge aus dem Platz der Entity (ab 0), dem
    ! Teil ihres Modells (ab 1) und der Textur, die sie dort statt der des Modells zeigt. swap_marks zählt je Entity
    ! ihre Einträge, damit das Zusammenstellen der Szene nur bei denen nachsieht, die welche haben. Die Texturen hat
    ! ein Skript verlangt, nicht ein Modell: Der Textur-Cache gibt sie deshalb nie frei. Die Prozeduren dazu stehen
    ! in api_models (api_entity_set_texture, forget_texture_swaps).
    integer, parameter :: MAX_TEXTURE_SWAPS = 1024
    integer :: swap_entity(MAX_TEXTURE_SWAPS) = -1, swap_part(MAX_TEXTURE_SWAPS) = 0
    type(c_ptr) :: swap_texture(MAX_TEXTURE_SWAPS) = c_null_ptr
    integer :: swap_count = 0
    integer, allocatable :: swap_marks(:)
    ! Gewichte von Verformungen, die ein Skript festhält (Verformung, Entity ab 0); MORPH_FREE: Es gilt, was der
    ! Bewegungsablauf vorgibt. Erst angelegt, wenn ein Skript das erste Gewicht setzt.
    real(c_float), allocatable :: morph_held(:, :)
    real(c_float), parameter :: MORPH_FREE = -1.0e30_c_float
    ! Entities, die an einem Knoten im Gerüst einer anderen hängen (eine Waffe in der Hand): Kennungen von Kind und
    ! Eltern, Nummer des Knotens und die Lage des Kinds im Raum des Knotens.
    integer, parameter :: MAX_NODE_LINKS = 1024
    integer :: link_count = 0
    integer :: link_child(MAX_NODE_LINKS) = -1, link_parent(MAX_NODE_LINKS) = -1, link_node(MAX_NODE_LINKS) = 0
    real(c_float) :: link_offset(4, 4, MAX_NODE_LINKS) = 0.0_c_float
    ! Die Umkehrung: Knoten im Gerüst einer Entity, die der Lage einer anderen Entity folgen (einem Glied: ein Arm
    ! seinem Körper, ein Schild in einem Modell seinem Pendel). Je Eintrag die Kennungen der Entity mit dem Gerüst
    ! (drive_owner) und des Glieds (drive_limb), die Nummer des Knotens und der feste Versatz vom Glied zum Knoten.
    ! Der erste Eintrag einer Entity nennt ihr erstes Glied: Dessen Ort nimmt sie je Schritt an.
    integer, parameter :: MAX_NODE_DRIVES = 1024
    integer :: drive_count = 0
    integer :: drive_owner(MAX_NODE_DRIVES) = -1, drive_limb(MAX_NODE_DRIVES) = -1, drive_node(MAX_NODE_DRIVES) = 0
    real(c_float) :: drive_offset(4, 4, MAX_NODE_DRIVES) = 0.0_c_float
    ! Der gehaltene Stand solcher Gerüste: die Lage jedes Knotens gegenüber seinem Elternknoten, beim ersten
    ! drive_node aus dem Ablauf genommen und bei jedem Lösen neu. Solange es ihn gibt, kommt die Pose der Entity
    ! aus ihm statt aus dem Ablauf, auch wenn kein Knoten mehr folgt (so bleibt eine Gefallene liegen).
    ! Alle Stände liegen hintereinander in held_local: held_first ist der Platz vor dem ersten Knoten, held_nodes
    ! ihre Zahl, held_owner die Kennung der Entity und held_slot ihr Platz (ab 0), held_driven die Zahl ihrer
    ! Einträge in drive_*.
    ! held_index nennt je Entity (ab 0) ihren Stand oder 0.
    ! Zurück zum Ablauf (release_pose, das Aufstehen einer Gliederpuppe): Mit held_fade_length über 0 geht die Pose
    ! über diese Zeit vom gehaltenen Stand in den Ablauf der Entity über; held_fade ist die Zeit, die davon um ist.
    ! Ist sie um, entfällt der Stand, und die Pose kommt wieder ganz aus dem Ablauf.
    integer, parameter :: MAX_HELD_POSES = 256, HELD_NODE_CAPACITY = 16384
    real(c_float) :: held_fade(MAX_HELD_POSES) = 0.0_c_float, held_fade_length(MAX_HELD_POSES) = 0.0_c_float
    integer :: held_count = 0, held_used = 0
    integer :: held_owner(MAX_HELD_POSES) = -1, held_first(MAX_HELD_POSES) = 0, held_nodes(MAX_HELD_POSES) = 0
    integer :: held_driven(MAX_HELD_POSES) = 0, held_slot(MAX_HELD_POSES) = 0
    real(c_float), allocatable :: held_local(:, :, :)
    integer, allocatable :: held_index(:)
    ! Geführte Ketten (im Skript reach: die Hand einer Figur an einen Punkt führen; src/scene/reach.f90 rechnet,
    ! engine_poses bindet es in entity_pose ein). Je Eintrag: die Kennung der Entity mit dem Gerüst (reach_owner),
    ! die drei Knoten der Kette (reach_root, reach_middle, reach_tip; tip ist der Name, unter dem Skripte die Führung
    ! ansprechen), ihr Platz ab 0 (reach_slot), das Ziel (reach_target: die Kennung einer Entity oder -1 für einen Ort in der Welt;
    ! reach_target_node: ein Knoten ihres Gerüsts oder 0 für ihren eigenen Raum; reach_offset: die Lage des Ziels in
    ! diesem Raum), die Polrichtung im Raum des Modells (reach_pole, 0: die Beugeseite der Pose bleibt), das Gewicht
    ! (reach_weight), der Anteil, zu dem das Ende die Drehung des Ziels annimmt (reach_facing), und das weiche Stück
    ! vor der vollen Streckung (reach_softness). Die Einträge einer Entity hängen in der Reihenfolge ihres Anlegens
    ! aneinander (reach_head je Entity ab 0, reach_next); in dieser Reihenfolge gelten sie auch. Freie Einträge
    ! hängen an reach_free; reach_used ist der höchste je benutzte, reach_count die Zahl der bestehenden.
    ! reach_shown ist der größte Abstand zwischen Ende und Ziel in den Bildern seit der letzten Frage danach
    ! (-1: in keinem Bild gemessen), geführt nur, solange reach_watch gesetzt ist (ein Werkzeug für Prüfungen).
    integer, parameter :: MAX_REACHES = 512
    integer :: reach_count = 0, reach_used = 0, reach_free = 0
    integer, allocatable :: reach_head(:)
    integer :: reach_next(MAX_REACHES) = 0, reach_owner(MAX_REACHES) = -1, reach_target(MAX_REACHES) = -1
    integer :: reach_root(MAX_REACHES) = 0, reach_middle(MAX_REACHES) = 0, reach_tip(MAX_REACHES) = 0
    integer :: reach_target_node(MAX_REACHES) = 0, reach_slot(MAX_REACHES) = 0
    real(c_float) :: reach_offset(4, 4, MAX_REACHES) = 0.0_c_float, reach_pole(3, MAX_REACHES) = 0.0_c_float
    real(c_float) :: reach_weight(MAX_REACHES) = 0.0_c_float, reach_facing(MAX_REACHES) = 0.0_c_float
    real(c_float) :: reach_softness(MAX_REACHES) = 0.0_c_float, reach_shown(MAX_REACHES) = -1.0_c_float
    logical :: reach_watch = .false.
    ! Pose eines Exemplars in diesem Frame: pose_slot ist die Nummer (ab 0) der Matrix seines ersten Knotens,
    ! gültig, wenn pose_stamp dem laufenden Frame entspricht; -1, wenn der Vorrat erschöpft war.
    integer, allocatable :: pose_slot(:), pose_stamp(:)
    ! Die Exemplare, deren Pose in diesem Frame zu rechnen ist: Entity (ab 0) und Modell.
    integer, allocatable :: pose_job_entity(:), pose_job_model(:)
    integer :: pose_jobs = 0
    ! Stücke der Posen nach Arbeit: Unter so vielen Matrizen (Knoten und Gelenke aller Posen eines Stücks) lohnt
    ! ein weiterer Thread nicht (gemessen). Erster Auftrag je Stück, höchstens MAX_POSE_CHUNKS Stücke.
    integer, parameter :: POSE_WORK_PER_THREAD = 1024, MAX_POSE_CHUNKS = 64
    ! Nebenansichten (engine_views) teilen noch nach Zahl: unter so vielen Posen lohnt ein weiterer Thread nicht.
    integer, parameter :: POSES_PER_THREAD = 128
    integer :: pose_chunk_first(MAX_POSE_CHUNKS + 1) = 1
    integer :: frame_stamp = 0, pose_used = 0, extra_used = 0
    ! Was im Bild fehlt, weil ein Vorrat voll ist (engine_limits.f90), je Art: im letzten Bild (limit_missed), der
    ! Vorrat, an dem es lag (limit_room), der größte Fehlbestand und die Zahl der betroffenen Bilder seit dem Start
    ! (limit_worst, limit_frames), der zuletzt gemeldete Fehlbestand, das Bild der Meldung und die Zahl der
    ! Meldungen (limit_told, limit_told_at, limit_tellings). limit_frame zählt die Bilder, cut_frames die, in denen
    ! irgendetwas fehlte.
    integer, parameter :: LIMIT_BATCHES = 1, LIMIT_SHADOW_BATCHES = 2, LIMIT_INSTANCES = 3, LIMIT_POSES = 4, &
        LIMIT_SCATTER = 5, LIMIT_DECALS = 6, LIMIT_KINDS = 6
    integer :: limit_missed(LIMIT_KINDS) = 0, limit_room(LIMIT_KINDS) = 0, limit_worst(LIMIT_KINDS) = 0
    integer :: limit_frames(LIMIT_KINDS) = 0, limit_told(LIMIT_KINDS) = 0, limit_told_at(LIMIT_KINDS) = 0
    integer :: limit_tellings(LIMIT_KINDS) = 0
    integer :: limit_frame = 0, cut_frames = 0
    integer :: node_list_first = 0, node_list_count = 0

    ! Debug-Ansichten: debug_views hält je Ansicht ein Bit (Nummern in api_debug); bis in diese Entfernung von der
    ! Kamera zeichnen sie. debug_held sind die Strecken, die Skripte verlangt haben (sie leben einen Schritt oder
    ! so lange, wie verlangt), debug_shown die des laufenden Bildes: die der Ansichten und dahinter die gehaltenen.
    integer :: debug_views = 0
    real(c_float) :: debug_range = 30.0_c_float
    type(line_set) :: debug_held
    type(line_set), target :: debug_shown
    ! Zeiten des Bildes in Millisekunden, geglättet, für die Anzeige beim Entwickeln (Nummern der Abschnitte in
    ! api_debug), dahinter das längste Bild der letzten zwei Sekunden; time_running sammelt das laufende Bild.
    integer, parameter :: TIME_SECTIONS = 6
    real(c_float), target :: frame_times(TIME_SECTIONS + 1) = 0.0_c_float
    real(c_float) :: time_running(TIME_SECTIONS) = 0.0_c_float
    real(c_float) :: worst_frames(120) = 0.0_c_float
    integer :: worst_cursor = 0
    integer(c_int32_t), target :: frame_counts(24) = 0
    ! Verdeckung ist eine Einstellung (Vorgabe aus); die Kennungen der markierten Verdecker gehören zur Welt.
    ! Anlage erst bei der ersten Markierung; veraltete Kennungen werden beim Sammeln entfernt.
    logical :: occlusion_on = .false.
    integer :: occluder_count = 0, occlusion_hidden = 0, occlusion_rastered = 0
    integer(int64) :: occlusion_triangles = 0
    integer, allocatable :: occluder_handles(:), occluder_kinds(:)

    ! Zahlen zum Speicher (api_stream_stats).
    real(c_float), target :: stream_stats(17) = 0.0_c_float
    ! Kennzahlen der Schattenkarte im letzten Bild: je Ansicht (erst die Stufen der Sonne, dann die Strahler)
    ! Aufträge, Exemplare, Dreiecke. engine_collect_scene füllt sie, api_shadow_counts nennt sie Skripten.
    integer(c_int32_t), target :: shadow_stats(3, SHADOW_VIEWS) = 0


contains

    ! Text als C-Zeichenkette im gemeinsamen Puffer; gilt bis zum nächsten Aufruf, der Text liefert. Der Puffer
    ! wächst, statt zu kürzen (sonst käme eine lange Eigenschaft einer Szene abgeschnitten im Skript an).
    function shared_text(text) result(address)
        character(len=*), intent(in) :: text
        type(c_ptr) :: address

        integer :: i

        if (allocated(text_buffer)) then
            if (size(text_buffer) < len(text) + 1) deallocate (text_buffer)
        end if
        if (.not. allocated(text_buffer)) allocate (text_buffer(max(1024, 2 * (len(text) + 1))))
        do i = 1, len(text)
            text_buffer(i) = text(i:i)
        end do
        text_buffer(len(text) + 1) = c_null_char
        address = c_loc(text_buffer)
    end function shared_text

end module engine_world
