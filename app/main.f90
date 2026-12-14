! Hauptprogramm der Engine: Fenster öffnen, Skript laden, pro Frame Skript ausführen und zeichnen.
! Die Szene bestimmt das Skript scripts/main.fnl über die Skript-API (api/script_api.txt).
! Aufruf aus dem Projektverzeichnis: fen [Optionen]. Die Optionen stehen unten in der Tabelle HELP, und nur dort:
! --help druckt sie.
program fen
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_double, c_float, c_int
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: audio_output, only: audio_record, audio_set_device_buffer, audio_streaming
    use :: parallel, only: set_thread_count, thread_count
    use :: project, only: PROJECT_FILE, game_project, read_project, set_game_root, &
        set_start_scene_override, canonical_directory, choose_write_root, &
        enter_engine_root, normalized_absolute, set_environment, unset_environment, switch_on, &
        dev_key_rule
    use :: engine_views, only: views_any_ready, views_refs
    use :: api_views, only: views_fit_boxes
    use :: engine_reflection_probes, only: shown_array, shown_info, shown_rows, reflection_probes_quiet
    use :: image_sources, only: image_development, observing_images,begin_images,end_images
    use :: blend_watch, only: blender_changed, scan_blend_paths
    use :: engine_state
    use :: pixel_canvas, only: PIXEL_INTEGER
    use :: engine_scene, only: engine_release_scene
    use :: engine_viewports, only: collect_viewports, release_viewports, release_owned_scene
    use :: models, only: model
    use :: frame_timing, only: frame_timer
    use :: frame_steps, only: step_plan, plan_on_demand
    use :: load_messages, only: flush_load_messages
    use :: load_timing, only: load_log_start, load_log_finish, load_log_active, load_log_path_valid
    use :: load_hint, only: hint_start, hint_stop, hint_closed, hint_report
    use :: platform, only: frame_events, game_window, input_state, &
                          open_workspace, window_extent, wait_for_event, WINDOW_FRONT, WINDOW_BEHIND, WINDOW_HIDDEN
    use :: api_time, only: TIME_SCALE_MAX, TIME_SCALE_MIN
    use :: renderer, only: MAX_VIEW_SAVES, SCENE_LINES_LEAST, SCENE_SHARE_LEAST, frame_scene, scene_renderer, camera_report, &
        viewport_pixels, camera_view, secondary_ref, MAX_VIEWS
    use :: multisampling, only: multisampling_samples
    use :: script_api, only: script_api_keep
    use :: scripting, only: script_vm
    use :: sdl3_stdinc, only: uint32, uint64
    use :: sdl3_timer, only: sdl_delay, sdl_delay_precise, sdl_get_ticks_ns
    use :: redraw, only: redraw_count_drawn, redraw_set_active, redraw_take
    use :: api_input, only: control_dev_keys_take, control_motion_waiting, rumble_hold
    use :: api_view, only: api_paused
    use :: process_control, only: PROCESS_RUNNING, process_default_child_signal, process_ignore_file_size_signal, &
        process_own_program, process_replace
    use :: build_version, only: FEN_VERSION
    use :: job_control, only: JOB_ASSET_EXPORT, job_await, job_exit_code, job_forget, job_pid, job_start, job_state
    use :: scratch_files, only: stream_close_checked
    implicit none

    ! Längste Zeit, die ein Bild der Spiellogik anrechnet, und Höchstzahl der Schritte, die ein Bild nachholt.
    real(c_double), parameter :: MAX_DT = 0.25_c_double
    integer, parameter :: MAX_TICKS = 5
    real(c_double), parameter :: TICK_SECONDS = real(TICK, c_double)
    real(c_double), parameter :: FIXED_DT = 1.0_c_double / 60.0_c_double
    integer, parameter :: WARMUP_FRAMES = 30
    ! Höchstzahl der Fotos, die --screenshot-at in einem Lauf vormerken kann.
    integer, parameter :: MAX_SHOTS = 512
    ! Höchstzahl der Abzüge, die --report-at in einem Lauf vormerken kann.
    integer, parameter :: MAX_REPORTS = 64
    ! Höchstzahl der Entityauswahlen mit --track-select in einem Lauf.
    integer, parameter :: MAX_TRACK_SELECTIONS = 64
    ! Zeit zum Hinsehen in festen Schritten: Die Lage des Bildes zwischen zwei Schritten zählt in Schritten; näher
    ! als das an einem ganzen Schritt gilt als genau dort. Der Faktor ist eine Zahl einfacher Genauigkeit: Zehnmal
    ! 0,1 liegt um 1,5e-8 über 1, und ohne die Schwelle liefe der nächste Schritt ein Bild zu früh.
    real(c_double), parameter :: PHASE_SNAP = 1.0e-6_c_double
    ! Tasten der freien Kamera (SDL-Scancodes): W, A, S, D und die Pfeile fliegen, Q und E sinken und steigen,
    ! Umschalt eilt.
    integer, parameter :: KEY_A = 4, KEY_D = 7, KEY_E = 8, KEY_Q = 20, KEY_S = 22, KEY_W = 26, KEY_RIGHT = 79, &
        KEY_LEFT = 80, KEY_DOWN = 81, KEY_UP = 82, KEY_SHIFT_LEFT = 225, KEY_SHIFT_RIGHT = 229
    ! Kamera des Modell-Betrachters (VIEWER_EYE).
    ! Zeichen, aus denen der Name eines Befehlskanals (--listen) bestehen darf: Er wird ein Verzeichnisname.
    character(len=*), parameter :: LISTEN_CHARACTERS = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-"
    ! So viele Millisekunden ruht ein lauschender Lauf ohne Aufsicht je Bild, solange die Zeit steht: Sonst zeichnete
    ! er in der Pause Hunderte gleicher Bilder je Sekunde, während er auf die nächste Anfrage wartet.
    integer, parameter :: LISTEN_REST = 5
    ! Bildrate: background-fps des Editors (Projekte: Vorgabe 0, unverändert); Bilder je Sekunde, mit denen die Schleife läuft, solange nichts
    ! gezeichnet wird (Fenster minimiert oder verdeckt) und kein background-fps gilt; längste Wartezeit am Stück,
    ! bevor der Ton wieder aufgefüllt wird.
    integer, parameter :: EDITOR_BACKGROUND_FPS = 10, HIDDEN_LOOP_FPS = 60
    ! Zeichnen nur bei Änderung (redraw = on-demand): Bilder zum Beruhigen nach der letzten
    ! Änderung, Bilder am Anfang (der Aufbau der Oberfläche braucht einige Durchgänge), Durchgänge je Sekunde im
    ! Ruhezustand (die Spiellogik läuft in festen Schritten weiter) und die kürzeste Wartezeit, die Ereignisse abwartet.
    integer, parameter :: SETTLE_FRAMES = 2, STARTUP_FRAMES = 3, IDLE_LOOP_FPS = 60, ON_DEMAND_MAX_FPS = 360
    integer(int64), parameter :: EVENT_WAIT_LEAST_NS = 1500000_int64
    integer(int64), parameter :: AUDIO_SLICE_NS = 15000000_int64
    real(c_float), parameter :: VIEWER_EYE(3) = [1.6_c_float, 1.1_c_float, 2.4_c_float]

    ! Die Optionen des Hauptprogramms. Eine Zeile, die mit „--“ beginnt, nennt eine Option, ihre Werte und nach
    ! wenigstens zwei Leerzeichen die Beschreibung (die Zeile „verzeichnis“ den Wert ohne Option); Zeilen, die mit
    ! Leerzeichen beginnen, setzen sie fort. Wer eine Option einbaut, trägt sie hier ein (Tabelle und read_arguments
    ! gehören zusammen).
    character(len=*), parameter :: HELP(*) = [character(len=128) :: &
        "--help                diese Liste drucken und beenden", &
        "--version             Name und Fassung drucken, in einer Installation (build.sh install) dazu Commit und", &
        "                      Profil, und beenden", &
        "--frames n            nach n Frames beenden (für Prüfläufe); gibt am Ende Frame-Zeiten und Cache-Zahlen aus", &
        "--frame-log datei     Zeitabschnitte je Bild als CSV unter build/ schreiben (Millisekunden)", &
        "--load-log datei      Ladeabschnitte bis zur ersten Bildabgabe als CSV unter build/ schreiben (Sekunden)", &
        "--release             vorab kompilierte Skripte laden; ohne die Option Entwicklungsmodus mit Hot-Reload (F5)", &
        "--runtime-fennel      mit --release zusätzlich .fnl-Module und Fennel-eval laden (Compiler im Paket nötig)", &
        "--no-validation       GPU-Prüfschicht abschalten; F5, Konsole, Debug-Ansichten und Bildzeiten bleiben verfügbar", &
        "--no-vsync            nicht auf den Bildaufbau warten (für Zeitmessungen)", &
        "--max-fps n           höchstens n Bilder je Sekunde (0 aus); gilt vor max-fps in project.game, mit VSync das Kleinere", &
        "--background-fps n    n Bilder je Sekunde ohne Eingabefokus des Fensters (0 unverändert); gilt vor", &
        "                      background-fps in project.game (Vorgabe 0, im Editor 10)", &
        "--redraw always|on-demand  jedes Bild zeichnen (Vorgabe) oder nur bei Änderung (nicht in festen Schritten);", &
        "                      gilt vor redraw in project.game", &
        "--screenshot datei    am Ende ein Bild der Szene speichern; die Zeit läuft dann in festen Schritten von 1/60 s,", &
        "                      damit dieselbe Frame-Zahl immer dasselbe Bild ergibt", &
        "--screenshot-at n datei  nach dem Bild des Schritts n ein Bild der Szene speichern und weiterlaufen (mehrfach", &
        "                      möglich, für Filmstreifen); die folgenden Bilder ändert das nicht, die Zeit läuft wie bei", &
        "                      --screenshot in festen Schritten", &
        "--screenshot-internal datei  internes Pixelbild vor Vergrößerung und Oberfläche speichern", &
        "--screenshot-internal-at n datei  internes Pixelbild des Schritts n speichern", &
        "--track datei         ausgewählte Messreihen und Diagnoseereignisse nach build/<datei> als TSV schreiben;", &
        "                      Skripte wählen mit tracks.follow/measure; ohne Auswahl Orte und Tempo aller Entities", &
        "--track-select id felder  Entitykennung und kommagetrennte Felder, etwa 38 x,y,z,vx; mehrfach möglich", &
        "                      (x/y/z, vx/vy/vz, rx/ry/rz); braucht --track, ergänzt die Auswahl des Skripts", &
        "--report-at n was     nach dem Schritt n einen Abzug als Text schreiben (mehrfach möglich): was ist world,", &
        "                      things, npcs, puppets, movers, lights, joints …, ein Suchtext wie bei find-things", &
        "                      oder ein Fennel-Ausdruck in Klammern, etwa '(changes :a)'. Der Text steht in", &
        "                      build/reports/<Schritt>-<was>.txt, das Terminal nennt Pfad und Zeilenzahl. Nur im", &
        "                      Entwicklungsmodus; die Zeit läuft wie bei --screenshot in festen Schritten", &
        "--model datei         Modell-Betrachter: zeigt nur dieses Modell im Ursprung, ohne Skript; bringt es", &
        "                      Bewegungsabläufe mit, läuft der erste in Schleife", &
        "--pose-time s         hält die Bewegungsabläufe an und zeigt im Modell-Betrachter den ersten Ablauf zum", &
        "                      Zeitpunkt s (Sekunden)", &
        "--audio-out datei     schneidet den Ton mit und speichert ihn am Ende als WAV; die Zeit läuft dann wie bei", &
        "                      --screenshot in festen Schritten, derselbe Ablauf ergibt denselben Mitschnitt", &
        "--audio-buffer n      Puffergröße des Audiogeräts in Abtastwerten (32 bis 4096, vor audio-buffer in project.game);", &
        "                      kleiner verkürzt die Latenz, hängt aber an Treiber und Soundserver (Handbuch klang.md)", &
        "--watch-assets        lädt Modelle und Szenen von selbst neu, sobald sich eine .blend-Datei unter assets/", &
        "                      ändert (einmal pro Sekunde geprüft); ohne die Option macht das die Taste F6", &
        "--threads n           so viele Threads für die großen Schleifen der Engine; ohne die Option die halbe Zahl der", &
        "                      logischen Prozessoren, höchstens acht; 1 rechnet alles auf einem Kern", &
        "--headless            Betrieb ohne Grafik: kein Fenster, kein GPU-Gerät, kein Zeichnen; Skript, Physik,", &
        "                      Wegfindung, Bewegungsabläufe und Klang laufen wie sonst (für Prüfläufe und Server); nicht", &
        "                      mit --screenshot oder --screenshot-at", &
        "--bake-light datei    rechnet am Ende das indirekte Licht der Szene vor (alle Messpunkte ihres Gitters, mit", &
        "                      Strahlen gegen die Dreiecke der festen Geometrie) und schreibt es als .probes-Datei", &
        "--bake-paths n        Pfade je Messpunkt für --bake-light (Vorgabe 512)", &
        "--bake-scene datei    die Szene, die scripts/bake_light.fnl für einen Backlauf aufstellt (--bake-reflections;", &
        "                      ohne --game wie auf der Befehlszeile, mit --game relativ zum Projekt); ohne --script", &
        "                      nimmt der Lauf immer scripts/bake_light.fnl der Engine, nie eine Datei des Projekts", &
        "--bake-reflections    backt am Ende die Würfel aller gesetzten Reflexionsproben in ihre Dateien", &
        "--bake-reflection-paths n  Pfade je getroffenem Bildpunkt für --bake-reflections (Vorgabe 16)", &
        "--bake-lightmaps verzeichnis  rechnet am Ende die Lichtkarten der Szene neu (Sonne mit Schatten, Himmel,", &
        "                      zurückgeworfenes Licht) und schreibt sie als PNG-Dateien samt der Liste lightmaps.lightmaps in", &
        "                      das Verzeichnis, das bestehen muss; ein Skript lädt sie mit use-baked-lightmaps", &
        "--bake-lightmap-paths n  Pfade je Bildpunkt für --bake-lightmaps (Vorgabe 128)", &
        "--bake-lightmap-detail n  rechnet die Lichtkarten in n-facher Auflösung der Karten aus den Dateien (Vorgabe 1)", &
        "--bake-lamp-light     nimmt bei --bake-lightmaps auch das direkte Licht der Lampen in die Karten auf; das Spiel", &
        "                      schaltet diese Lampen dann aus, sonst zählen sie doppelt", &
        "--size b h            Fenster und Bildschirmfotos in dieser Größe statt der aus project.game (für Messungen)", &
        "--fullscreen          im Vollbild starten: randlos in der Auflösung des Bildschirms, der Bildschirm wird nie", &
        "                      umgeschaltet (wie set-fullscreen im Skript); nicht in Läufen ohne Aufsicht mit echtem", &
        "                      Fenster", &
        "--window-decoration art  own: Fenster ohne Rahmen des Systems, die Leiste zeichnet das Skript (Ziehflächen", &
        "                      und Rand über set-window-drag-areas); native: Rahmen des Systems. Gilt vor", &
        "                      window-decoration in project.game", &
        "--scene-resolution x  rechnet die Szene kleiner als das Fenster und vergrößert sie weich; Text, Menüs und", &
        "                      Debug-Linien bleiben in der Auflösung des Fensters. x bis 1 ist der Anteil an Breite und", &
        "                      Höhe (0.25 bis 1, wie set-scene-resolution), ab 90 eine feste Höhe in Bildpunkten (wie", &
        "                      set-scene-height)", &
        "--game verzeichnis    startet das Spiel in diesem Verzeichnis (mit project.game, scripts/ und assets/); Assets und", &
        "                      --script gelten dann relativ dazu; fehlt das Skript dort,", &
        "                      gilt das unter scripts/ der Engine", &
        "verzeichnis           ohne Option davor: wie --game verzeichnis (fen <projekt>); mit --editor öffnet der", &
        "                      Editor dieses Projekt (fen <projekt> --editor wie fen --editor <projekt>). Statt des", &
        "                      Verzeichnisses darf hier und bei --editor seine Datei project.game stehen", &
        "--editor [verzeichnis]  startet den Editor; mit Verzeichnis (mit project.game) öffnet er dieses Projekt, ohne", &
        "                      die Projektwahl. Fenster 1280 × 720 mit eigener Leiste, Zeichnen nur bei Änderung,", &
        "                      Entwicklertasten nur mit Strg+Umschalt; --script nimmt ein Drehbuch statt des Editors", &
        "--open verzeichnis    öffnet ein Projekt (Verzeichnis mit project.game) als", &
        "                      Arbeitsbereich für Werkzeuge; Assets und Verzeichnislisten suchen dann zuerst dort, dann in", &
        "                      dem Spiel, dann in der Engine", &
        "--start-scene pfad    andere Startszene als start-scene in project.game (relativ zum Spiel, ohne ..); wirkt bei", &
        "                      Spielen, die ihre Szene mit scenes.start-scene aufstellen", &
        "--script datei        anderes Skript aus scripts/ statt main.fnl (für Prüfskripte)", &
        "--time-scale x        Zeitfaktor von Beginn an (1/256 bis 16; 0.1 ist Zehntelzeit), wie set-time-scale im Skript.", &
        "                      In festen Schritten ist dann nicht mehr jedes Bild ein Schritt: --frames und", &
        "                      --screenshot-at zählen Bilder; mit 0.25 liegen drei Bilder mit gemischtem Stand zwischen", &
        "                      zwei Schritten, und jedes vierte gleicht dem Bild des gewöhnlichen Laufs", &
        "--listen [name]       Befehlskanal: Das laufende Spiel beantwortet Anfragen (Abzug, Foto, Pause,", &
        "                      Schritte, Fennel-Ausdruck) über Dateien in build/control/<name>/ (ohne Name: main), in", &
        "                      jedem Bild, auch in der Pause; jede Anfrage steht mit Schritt in build/control/<name>/log.", &
        "                      Ein Wert mit / ist das Verzeichnis des Kanals selbst (so gibt der Editor seinem Spiel", &
        "                      den Ort vor). Nur im Entwicklungsmodus", &
        "--mcp                 MCP-Server auf stdin/stdout (JSON-RPC, eine Zeile je Nachricht) statt eines Spiels: Er startet", &
        "                      Engine-Programme und steuert sie über den Befehlskanal (Werkzeuge launch, attach, eval, shot,", &
        "                      click, find …); setzt --headless, stdout trägt nur JSON-RPC. Nur im Entwicklungsmodus"]

    type(game_window) :: window
    type(scene_renderer) :: scene
    type(script_vm) :: vm
    type(frame_events) :: events
    type(frame_timer) :: timer, contact_timer, script_timer, scene_timer, draw_timer, shadow_timer, gpu_wait_timer
    type(frame_scene) :: shown
    ! Aufträge der Ansichten je Platz für das nächste Zeichnen (views_refs füllt sie unmittelbar davor).
    type(secondary_ref) :: view_refs(MAX_VIEWS)
    character(len=:), allocatable :: internal_path, screenshot_path, model_path, script_source, script_compiled, audio_path, bake_path, lightmap_directory
    character(len=:), allocatable :: game_directory
    character(len=:), allocatable :: workspace_argument, workspace_error, start_scene_argument
    ! --bake-scene: die Szene, die scripts/bake_light.fnl für den Backlauf aufstellt.
    character(len=:), allocatable :: bake_scene_argument
    ! --window-decoration: own oder native gilt vor der Angabe in project.game; leer: keine Angabe.
    character(len=:), allocatable :: decoration_argument
    logical :: script_explicit
    ! --editor: Start des Editors (scripts/editor.fnl) mit seinen Fenstereinstellungen statt einer Projektdatei.
    logical :: editor_mode
    ! Ob das Projekt ohne Option davor genannt war (fen <projekt>).
    logical :: positional_project
    ! Die Option, die den Arbeitsbereich nannte (für die Fehlermeldung).
    character(len=8) :: workspace_option
    character(len=:), allocatable :: frame_log_path, load_log_path
    integer :: frame_log_unit, frame_log_status
    real(c_double) :: logged_physics, logged_script
    type(game_project) :: settings
    integer(c_int) :: diffuse_code, edge_code
    logical :: pixel_size_set, sharpening_set
    ! Tiefenformat, mit dem die Textschicht angelegt ist (wechselt es, legt sie neu an).
    integer(c_int) :: hud_depth_format = 0
    logical :: fixed_step, watch_assets, exporting
    integer :: requested_threads, requested_size(2)
    integer :: window_size_now(2) = 0, window_pixels_now(2) = 0
    real(c_double) :: next_watch
    logical :: polled_keys(0:KEY_COUNT - 1), pressed_keys(0:KEY_COUNT - 1)
    real(c_double) :: accumulator
    type(input_state) :: input
    logical :: mouse_captured
    real(c_float) :: blend
    integer :: ticks
    real(c_double) :: dt, time
    ! Bildrate: Angaben der Befehlszeile (-1: keine), die geltenden Obergrenzen, der Stand des
    ! Fensters (WINDOW_*), Zähler und der Beginn des laufenden Bildes.
    integer :: max_fps_argument, background_fps_argument, max_fps_now, background_fps_now, window_mode
    integer :: drawn_count, skipped_count, slowed_count, idle_count
    ! on-demand: Ereignisse, die nach einer Ruhephase einen Schritt der Spiellogik vorgezogen
    ! haben, und davon die Durchgänge, die ihn anschließend gezeichnet haben (das Bild zeigt den neuen Stand).
    integer :: wake_step_count, wake_drawn_count
    type(step_plan) :: steps
    real(real64) :: planned_blend
    integer :: redraw_argument, previous_window_mode, settle_left
    ! --audio-buffer: gewünschte Puffergröße des Audiogeräts (0: keine Angabe); gilt vor audio-buffer in project.game.
    integer :: audio_buffer_argument
    logical :: on_demand, draw_wanted, channel_busy, wake, noticed, have_look, idling, jumped_now
    real(real64) :: look_now(4), look_before(4)
    integer(int64) :: wall_now
    integer(int64) :: pace_start
    logical :: skip_draw, draw_now
    ! Zeit zum Hinsehen (Zeitfaktor, Pause, Einzelschritt; src/engine/api_time.f90): ob die Zeit in diesem Bild
    ! steht, ob es einen einzelnen Schritt geht, ob das vorige Bild noch stand (das erste danach setzt ungemischt
    ! an), die Lage des Bildes zwischen zwei Schritten in festen Schritten (-1 bis 0, in Schritten), die Zahl aller
    ! Schritte, die Eingabe für die freie Kamera und die leere Eingabe, die das Spiel bekommt, solange sie fliegt.
    logical :: halted, stepping, resumed
    real(c_double) :: phase
    real(c_float) :: fly(6)
    integer :: tick_count, tick_limit
    type(input_state) :: quiet_input
    real(c_float) :: pose_time
    ! Fotos mitten im Lauf (--screenshot-at): je Foto der Schritt und die Datei; dazu das Verzeichnis, das zuletzt
    ! für ein Foto angelegt wurde.
    logical :: internal_shot(MAX_SHOTS)
    integer :: shot_frames(MAX_SHOTS), shot_count
    character(len=1024) :: shot_paths(MAX_SHOTS)
    character(len=:), allocatable :: made_directory
    ! Abzüge als Text mitten im Lauf (--report-at): je Abzug der Schritt und was er zeigen soll.
    integer :: report_steps(MAX_REPORTS), report_count, report_index
    character(len=1024) :: report_wishes(MAX_REPORTS)
    ! Befehlskanal (--listen): der Name des Kanals (leer: keiner) und ob der Lauf lauscht; dazu das Foto, das die
    ! Merktaste vom entstehenden Bild verlangt.
    integer :: track_selection_count, track_index, track_ids(MAX_TRACK_SELECTIONS)
    character(len=1024) :: track_fields(MAX_TRACK_SELECTIONS)
    character(len=:), allocatable :: track_path
    character(len=:), allocatable :: listen_name, wanted_photo
    logical :: listening, photo_noted, mcp_server
    logical :: bake_cubes
    integer :: bake_cube_paths
    integer :: max_frames, frame_count, argument_index, bake_paths, lightmap_paths, lightmap_detail
    logical :: no_validation, runtime_fennel
    logical :: dev_mode, vsync, use_script, repl_running, headless, ok, bake_lamp_light, start_fullscreen
    ! Drücke der Entwicklertasten aus dem Kanal (control_dev_key) je Bild.
    integer :: dev_index, dev_count, dev_codes(16)
    logical :: dev_shifts(16)
    ! Ob der letzte Durchgang shown zusammengestellt hat, es also nichts Freigegebenes nennt (ensure_scene, Ansichten).
    logical :: scene_fresh

    ! Vor jedem Kind (Spiel, Auftrag): ein vom Starter geerbtes „SIGCHLD ignorieren“ aufheben, sonst sammelt der Kern
    ! die Kinder selbst ein und kein Code kommt an.
    call process_default_child_signal()
    ! Über der Grenze der Dateigröße eine Meldung statt des Todes am Signal (process_control.f90).
    call process_ignore_file_size_signal()
    call read_arguments()
    ! Vor dem Skript: scripts/bake_light.fnl liest die Szene des Backlaufs über bake_scene().
    call set_bake_scene(bake_scene_argument)
    ! Skripte und Shader liest das Programm relativ zum Verzeichnis, in dem es läuft (Projektverzeichnis, Paket oder
    ! Benutzerverzeichnis des Pakets). Fehlen sie dort, eine Zeile statt Dutzender „Shader nicht gefunden“ und einer
    ! leeren Meldung des Renderers.
    call require_run_directory(headless)
    if (len(load_log_path) > 0) then
        call make_directory(load_log_path)
        call load_log_start(load_log_path)
    end if
    if (len(frame_log_path) > 0) then
        call make_directory(frame_log_path)
        ! Als Strom, damit das Ende die Größe prüfen kann (gfortran meldet eine volle Platte nicht).
        open (newunit=frame_log_unit, file=frame_log_path, access="stream", form="formatted", status="replace", &
              action="write", iostat=frame_log_status)
        if (frame_log_status /= 0) error stop "--frame-log: Datei nicht schreibbar"
        write (frame_log_unit, '(a)', iostat=frame_log_status) &
            "frame,step,ticks,frame_ms,physics_ms,script_ms,scene_ms,draw_ms,shadows_ms,gpu_wait_ms"
        if (frame_log_status /= 0) error stop "--frame-log: Schreibfehler im Kopf"
    end if
    call set_thread_count(requested_threads)
    call script_api_keep()
    use_script = len(model_path) == 0
    ! Pause, Einzelschritt und freie Kamera gibt es nur, wo das Entwicklungs-Skript wieder herausführt.
    image_development=dev_mode
    time_tools = dev_mode .and. use_script
    call capture_setup(release=.not. dev_mode, headless=headless)

    ! Puffergröße des Audiogeräts vor audio_start setzen (project.game audio-buffer, --audio-buffer gilt davor).
    ! Ohne Angabe wird kein Hinweis gesetzt, dann wählt SDL selbst.
    if (audio_buffer_argument > 0) then
        if (.not. audio_set_device_buffer(audio_buffer_argument)) print '(a)', &
            "Hinweis: --audio-buffer nicht angenommen; das Gerät wählt seine Puffergröße selbst"
    else if (settings%audio_buffer > 0) then
        if (.not. audio_set_device_buffer(settings%audio_buffer)) print '(a)', &
            "Hinweis: audio-buffer aus project.game nicht angenommen; das Gerät wählt seine Puffergröße selbst"
    end if

    ok = window%open(settings%title, settings%width, settings%height, gpu_debug=dev_mode .and. .not. no_validation, &
                     unattended=unattended(), &
                     headless=headless, fullscreen=start_fullscreen, high_density=settings%high_density, &
                     own_frame=settings%own_frame)
    if (ok .and. dev_mode .and. .not. no_validation .and. .not. headless) then
        print '(a)', "Hinweis: GPU-Prüfschicht an; Bildzeiten sind verfälscht. Abschalten mit --no-validation."
    end if
    if (ok .and. .not. vsync .and. .not. headless) then
        if (.not. window%set_vsync(.false.)) print '(a)', "Hinweis: Der Treiber bietet keinen Modus ohne VSync an."
    end if
    ! Ohne Grafik gibt es keinen Renderer; die Engine bekommt kein Gerät und nimmt das überall hin.
    ! Der Ladehinweis steht, bevor der Renderer seine Pipelines anlegt; er erneuert sich beim Laden (load_hint.f90).
    if (ok .and. .not. headless) call hint_start(window%sdl_window(), window%gpu_device(), settings%title)
    if (ok .and. .not. headless) ok = scene%init(window, TRANSFORM_CAPACITY, INSTANCE_CAPACITY)
    if (ok .and. headless) ok = engine_start(window%gpu_device(), window%sdl_window(), 0_c_int, 0_c_int)
    if (ok .and. .not. headless) ok = engine_start(window%gpu_device(), window%sdl_window(), scene%color_target_format(), &
                                                  scene%depth_target_format())
    hud_depth_format = scene%depth_target_format()
    ! Feste Zeitschritte (genau ein Schritt der Spiellogik pro Bild) für alles, was reproduzierbar sein soll:
    ! Bildschirmfotos, Mitschnitte und unbeaufsichtigte Prüfläufe.
    window%console_allowed = dev_mode
    ! project.game `dev-keys` entscheidet, wann F1, F2 und F7 bis F11 der Engine gehören; ohne Angabe mit jeder
    ! Kombination der Umschalter.
    window%dev_key_rule = settings%dev_keys
    fixed_step = len(internal_path) > 0 .or. len(screenshot_path) > 0 .or. len(audio_path) > 0 .or. unattended() .or. shot_count > 0 .or. report_count > 0
    fixed_steps = fixed_step
    if (ok .and. len(audio_path) > 0) call audio_record(audio_path)
    ! Mit high-density zeichnet das Fenster in Bildpunkten; Bildschirmfotos haben von da an dieses Format.
    if (ok .and. settings%high_density .and. .not. headless) then
        call window_extent(window%sdl_window(), window_size_now, window_pixels_now)
        if (all(window_pixels_now > 0)) then
            settings%width = window_pixels_now(1)
            settings%height = window_pixels_now(2)
        end if
    end if
    ! Die echten Fenstermaße vor dem ersten Skript, damit die Oberfläche in dp schon im init stimmt. Ohne
    ! Fenster (headless) gilt die gewünschte Höhe; die Skalierung ist dort 1.
    if (ok) then
        if (.not. headless) then
            call window_extent(window%sdl_window(), window_size_now, window_pixels_now)
            if (all(window_pixels_now > 0)) call engine_set_window_pixels(int(window_pixels_now(2), c_int))
        else
            call engine_set_window_pixels(int(settings%height, c_int))
        end if
    end if
    if (ok) call engine_set_canvas(window%aspect())
    ! Diffusmodell aus project.game, vor dem ersten Skript und dem ersten Bild; ein Skript kann es danach ändern.
    if (ok .and. len(settings%diffuse) > 0) diffuse_code = api_set_diffuse_model(settings%diffuse)
    ! Kantenfilter aus project.game (edge_filter = smaa), ebenso vor dem ersten Skript.
    if (ok .and. len(settings%edge_filter) > 0) edge_code = api_set_edge_filter(settings%edge_filter)
    ! Mehrfachabtastung aus project.game (multisampling = 4), ebenso vor dem ersten Skript.
    if (ok .and. settings%multisampling >= 0) edge_code = api_set_multisampling(int(settings%multisampling, c_int))
    if (ok .and. settings%scene_pixels(1)>0) then
        pixel_size_set = api_set_scene_pixels(int(settings%scene_pixels(1),c_int), int(settings%scene_pixels(2),c_int), PIXEL_INTEGER)
        if (.not. pixel_size_set) print '(a)', "project.game: scene-pixels ließ sich nicht setzen"
    end if
    ! Nachschärfen aus project.game (sharpening = 0,8), ebenso vor dem ersten Skript und dem ersten Bild. project.f90
    ! nimmt nur Zahlen von 0 bis 1 an, deshalb kann der Setzer hier nicht ablehnen.
    if (ok .and. settings%sharpening >= 0.0) then
        sharpening_set = api_set_sharpening(real(settings%sharpening, c_float))
        if (.not. sharpening_set) print '(a)', "project.game: sharpening ließ sich nicht setzen"
    end if
    ! Textgröße und Farbfilter aus project.game, ebenso vor dem ersten Skript; project.f90 prüft die Bereiche.
    if (ok .and. settings%ui_text_scale > 0.0) then
        if (.not. api_ui_set_text_scale(real(settings%ui_text_scale, c_float))) &
            print '(a)', "project.game: ui-text-scale ließ sich nicht setzen"
    end if
    if (ok .and. settings%color_vision_given) then
        if (.not. api_set_color_vision(int(settings%color_vision, c_int), int(settings%color_vision_mode, c_int), &
                real(settings%color_vision_strength, c_float), logical(settings%color_vision_ui, c_bool))) &
            print '(a)', "project.game: color-vision ließ sich nicht setzen"
    end if
    ! Fenster beim Laden geschlossen: kein Skript, keine Schleife, gewöhnliches Ende.
    if (ok .and. hint_closed()) print '(a)', "Ladehinweis: Fenster beim Laden geschlossen; Ende ohne Spielstart"
    if (ok .and. use_script .and. .not. hint_closed()) then
        ok = vm%start(dev_mode, runtime_fennel)
        if (ok .and. len(game_directory) > 0) ok = vm%add_game(game_directory)
        if (ok .and. len(track_path) > 0) ok = vm%start_tracks(track_path)
        if (ok) then
            ok = vm%load(script_source, script_compiled, run_init=.true.)
        end if
        if (ok) then
            do track_index = 1, track_selection_count
                ok = vm%select_track(track_ids(track_index), trim(track_fields(track_index)))
                if (.not. ok) exit
            end do
        end if
        ! Die REPL meldet sich selbst im Terminal; ohne Terminal (oder mit --release) bleibt sie aus.
        if (ok) repl_running = vm%start_repl()
        ! Der Befehlskanal: von hier an sieht das Spiel in jedem Bild nach einer Anfrage (ein Systemaufruf).
        if (ok .and. len(listen_name) > 0) listening = vm%listen(listen_name)
    else if (ok .and. .not. hint_closed()) then
        call show_single_model()
    end if

    if (ok .and. .not. hint_closed()) then
        time = 0.0_c_double
        dt = FIXED_DT
        accumulator = 0.0_c_double
        phase = 0.0_c_double
        halted = .false.
        tick_count = 0
        polled_keys = .false.
        pressed_keys = .false.
        frame_count = 0
        drawn_count = 0
        wake_step_count = 0
        wake_drawn_count = 0
        steps = step_plan()
        skipped_count = 0
        idle_count = 0
        settle_left = 0
        have_look = .false.
        scene_fresh = .false.
        idling = .false.
        previous_window_mode = WINDOW_FRONT
        look_before = 0.0_real64
        slowed_count = 0
        call setup_frame_rate()
        pace_start = int(sdl_get_ticks_ns(), int64)
        call timer%start()
        call contact_timer%start()
        call script_timer%start()
        call scene_timer%start()
        call draw_timer%start()
        call shadow_timer%start()
        call gpu_wait_timer%start()

        do
            channel_busy = .false.
            events = window%poll(polled_keys, pressed_keys, input)
            window_mode = window%window_state()
            ! Rumpeln am Gamepad hält bei Pause (Spiel oder Entwicklung) und Fokusverlust an (api_input.f90).
            ! Bis zum ersten echten Fokus gilt das Fenster als im Hintergrund (window_state meldet dann noch vorn).
            call rumble_hold(logical(api_paused()) .or. time_paused, &
                             window_mode /= WINDOW_FRONT .or. .not. window%focus_seen())
            ! Die Maße der Oberfläche folgen der Fenstergröße in jedem Bild, auch wenn in ihm kein Schritt der
            ! Spiellogik läuft; sonst käme ein Ziehen am Fensterrand ein Bild zu spät an.
            call engine_surface_size(input)
            ! Entwicklertasten aus dem Kanal (control_dev_key) wirken wie aus dem Fenster.
            call control_dev_keys_take(dev_codes, dev_shifts, dev_count)
            do dev_index = 1, dev_count
                call window%press_dev_key(dev_codes(dev_index), dev_shifts(dev_index), polled_keys, events)
            end do
            if ((mouse_capture_wanted .or. free_camera_on) .neqv. mouse_captured) then
                mouse_captured = mouse_capture_wanted .or. free_camera_on
                call window%capture_mouse(mouse_captured)
            end if
            call window%set_escape_quits(escape_quits)
            ! Nimmt ein Skript Text an, geht Getipptes an die Engine (solange die Konsole zu ist, die es sonst bekommt).
            call window%set_text_input(text_input_wanted)
            call window%set_text_editing(text_input_wanted .and. text_input_mode == 1)
            if (text_input_wanted .and. .not. events%console_open .and. events%typed_length > 0) then
                call engine_take_text(events%typed(:events%typed_length))
            end if
            ! Vorschlag des IME (auch ein leerer) und die Stelle der Kandidatenliste am Fenster.
            if (text_input_wanted .and. .not. events%console_open .and. events%composing_changed) then
                call engine_set_proposal(events%composing(:events%composing_length), events%composing_start, &
                                         events%composing_select)
            end if
            if (text_input_wanted .and. text_input_mode == 1 .and. .not. events%console_open) then
                call place_text_input_area()
            end if
            ! Die Konsole im Fenster (F1): was getippt wurde, geht ans Entwicklungs-Skript.
            if (dev_mode .and. use_script) then
                call console_input(events%console_open, events%typed(:events%typed_length))
                ! Die Anzeigen zum Hinsehen: F3 zeigt die Zeiten des Bildes, F4 schaltet die Debug-Ansichten durch.
                call vm%inspector(events%stats_requested, events%views_requested)
                ! Zeit zum Hinsehen: Tasten (F7 bis F11, F2), Anzeige und die freie Kamera, die mit der echten Zeit
                ! fliegt, auch in der Pause. Solange sie fliegt, sieht das Spiel weder Tasten noch Maus.
                fly = 0.0_c_float
                if (free_camera_on .and. .not. events%console_open) call read_flight()
                call vm%time_tools(events%time_key, dt, fly)
                if (free_camera_on) then
                    input%mouse_motion = 0.0_c_float
                    input%wheel = 0.0_c_float
                    input%wheel_x = 0.0_c_float
                    input%mouse_clicks = 0
                    input%mouse_went_down = .false.
                    input%pad_went_down = .false.
                    input%key_repeat = .false.
                    pressed_keys = .false.
                end if
            end if
            if (events%quit .or. quit_requested) exit
            if (events%reload_requested .and. dev_mode .and. use_script) then
                if (vm%load(script_source, script_compiled, run_init=.false.)) print '(a)', "Skript neu geladen"
            end if
            if(watch_assets.and.dev_mode.and..not.exporting) call scan_blend_paths()
            if (exporting) then
                ! Blender arbeitet im Hintergrund als Auftrag auf eigenem Platz; sein Ende und sein Code kommen von
                ! der Prozesskontrolle (job_control), nicht aus einer Datei.
                if (job_state(JOB_ASSET_EXPORT) /= PROCESS_RUNNING) call finish_export()
            else if (watch_assets .and. dev_mode .and. time >= next_watch) then
                ! Gibt es eine .blend-Datei, die neuer ist als der letzte Export?
                next_watch = time + 1.0_c_double
                if(blender_changed('build/.assets_stamp')) events%assets_requested=.true.
                if(observing_images()) then
                    block
                        logical :: images_changed
                        call begin_images()
                        images_changed=texture_files%images_touched()
                        if(model_files%extra_images_touched()) images_changed=.true.
                        if(images_changed.and..not.events%assets_requested) call finish_reload(0,'')
                        call end_images()
                    end block
                end if
            end if
            if (events%assets_requested .and. .not. exporting .and. dev_mode) then
                call reload_assets()
            end if

            ! Die Spiellogik (feste Körper, Berührungen, Skript) läuft in festen Schritten von TICK Sekunden, so viele,
            ! wie in die verstrichene Zeit passen: keiner, einer oder mehrere pro Bild. So verhält sich ein Spiel
            ! bei jeder Bildrate gleich. Davor liegt die Zeit zum Hinsehen: Der Zeitfaktor streckt oder staucht die
            ! verstrichene Zeit, die Pause der Entwicklung hält sie an, ein Einzelschritt geht in der Pause genau
            ! einen Schritt.
            if (len(frame_log_path) > 0) then
                logged_physics = 0.0_c_double
                logged_script = 0.0_c_double
            end if
            resumed = halted .and. .not. time_paused
            halted = time_paused
            stepping = halted .and. time_steps > 0
            ticks = 0
            jumped_now = .false.
            if (halted) then
                ! Ein Einzelschritt ist ein Bild wie in festen Schritten: die Zeit des Bildes um einen Schritt
                ! weiter, ein Schritt der Spiellogik, und das Bild zeigt dessen Stand. Geht es danach weiter,
                ! schließt der nächste Schritt gleich an.
                if (stepping) then
                    time_steps = time_steps - 1
                    if (pose_time < 0.0_c_float) call engine_advance_animations(real(FIXED_DT, c_float))
                    call run_tick()
                    phase = 0.0_c_double
                    accumulator = TICK_SECONDS
                else if (use_script) then
                    ! Ohne Schritt kein update: Kanal, Konsole und Zeitwerkzeuge legen in der Pause trotzdem an.
                    call vm%collect_garbage()
                end if
                ! In der Pause zeigt das Bild den Stand nach dem letzten Schritt, ungemischt: Sonst stünden Änderungen
                ! während der Pause (Konsole, Skript) nur zum Teil des zuletzt gehaltenen Mischverhältnisses im Bild
                ! und im Foto.
                blend = 1.0_c_float
            else if (fixed_step) then
                ! Feste Schritte: Ein Bild ist time_scale Schritte lang (ohne Faktor genau einer). Ein Schritt
                ! läuft, sobald das Bild über den Stand des letzten hinaus ist; bis das Bild ihn erreicht, mischt
                ! es den Stand davor mit seinem. Was mit der Zeit des Bildes läuft (Bewegungsabläufe, Partikel,
                ! Wind), rückt hier mit jedem Schritt um dessen Dauer vor und nicht in Teile je Bild: So gleicht
                ! das Bild, das einen Schritt genau erreicht, bei jedem Faktor dem des gewöhnlichen Laufs.
                ! Ohne Faktor ist wieder jedes Bild ein Schritt, auch wenn der Faktor mitten zwischen zwei Schritten
                ! auf 1 zurückging: Der Lauf gleicht von da an dem gewöhnlichen.
                if (resumed .and. phase < 0.0_c_double) then
                    ! Die Pause zeigte den Stand nach dem letzten Schritt, ungemischt. Das erste Bild danach setzt
                    ! dort an und rückt nicht schon im selben Bild weiter: Sonst nähme es die vor der Pause
                    ! angesammelte Lage wieder auf und spränge um diesen Rest zurück.
                    phase = 0.0_c_double
                    blend = 1.0_c_float
                else
                    if (time_scale == 1.0_c_float) phase = 0.0_c_double
                    phase = phase + real(time_scale, c_double)
                    do while (phase > PHASE_SNAP)
                        phase = phase - 1.0_c_double
                        if (pose_time < 0.0_c_float) call engine_advance_animations(real(FIXED_DT, c_float))
                        call run_tick()
                    end do
                    if (abs(phase) < PHASE_SNAP) phase = 0.0_c_double
                    blend = real(1.0_c_double + phase, c_float)
                end if
            else
                ! Bewegungsabläufe gehören zum Bild und laufen mit der Zeit des Bildes.
                if (pose_time < 0.0_c_float) call engine_advance_animations(real(dt * real(time_scale, c_double), c_float))
                if (on_demand) then
                    ! Zeichnen nur bei Änderung: höchstens ein Schritt je Durchgang, der Zeitrest
                    ! bleibt stehen (nur echter Rückstand über MAX_TICKS Schritte wird begrenzt), und ein Ereignis nach
                    ! einer Ruhephase zieht den nächsten Schritt vor, damit das Bild den neuen Stand zeigt. Die Regeln
                    ! selbst stehen in frame_steps (mit vorgegebener Uhr geprüft).
                    call plan_on_demand(steps, dt, real(time_scale, real64), MAX_TICKS, idling, events%count > 0, &
                                        ticks, planned_blend)
                    ! Vor dem Schritt lesen: run_tick zählt ticks weiter.
                    jumped_now = steps%jumped .and. ticks > 0
                    if (jumped_now) wake_step_count = wake_step_count + 1
                    if (ticks > 0) call run_tick()
                    blend = real(planned_blend, c_float)
                else
                    accumulator = accumulator + dt * real(time_scale, c_double)
                    tick_limit = max(MAX_TICKS, ceiling(MAX_TICKS * time_scale))
                    ! Bei begrenzter Bildrate gehören die Schritte eines ganzen Bildes dazu (bei 10 Bildern sechs),
                    ! sonst verfiele jedes Mal der Rest.
                    if (frame_limit() > 0) tick_limit = max(tick_limit, &
                        ceiling(1.0_c_double / (frame_limit() * TICK_SECONDS)) + 1)
                    do while (accumulator >= TICK_SECONDS * 0.999_c_double .and. ticks < tick_limit)
                        accumulator = max(0.0_c_double, accumulator - TICK_SECONDS)
                        call run_tick()
                    end do
                    ! Kommt das Programm nicht hinterher, verfällt der Rückstand, statt immer mehr Schritte nachzuholen.
                    if (ticks == tick_limit) accumulator = 0.0_c_double
                    ! Das Bild liegt zwischen dem vorletzten und dem letzten Schritt.
                    blend = real(accumulator / TICK_SECONDS, c_float)
                end if
            end if
            ! Die REPL im Terminal fragt sonst jeder Schritt ab; ohne Schritte (Pause, Zeitlupe) das Bild, damit sie
            ! aus der Pause wieder herausführt.
            if (ticks == 0 .and. use_script .and. (halted .or. time_scale /= 1.0_c_float)) call vm%poll_repl()

            ! Merktaste und Befehlskanal (scripts/dev_bootstrap.lua, engine_channel): nach den Schritten dieses Bildes
            ! und vor dem Zusammenstellen, damit Abzug, Antwort und Foto denselben Stand zeigen; in jedem Bild, also
            ! auch in der Pause und bei offenem Menü eines Spiels. Ohne --listen und ohne Wunsch kostet der Aufruf
            ! keinen Systemaufruf und ändert nichts.
            if (dev_mode .and. use_script) then
                wanted_photo = vm%channel(events%remember_requested, .not. headless, channel_busy)
                if (len(wanted_photo) > 0 .and. .not. headless) photo_noted = capture_request(wanted_photo)
            end if

            ! In der Pause schweigt der Ton (ein Block blendet aus, der erste danach wieder ein); in Zeitlupe läuft
            ! er mit der echten Zeit weiter.
            if (halted) then
                call engine_update_audio(real(FIXED_DT, c_float), fixed_step, hold=.true., advance=stepping)
            else
                call engine_update_audio(real(dt, c_float), fixed_step)
            end if

            ! Zeichnen nur bei Änderung: Die Spiellogik lief in festen Schritten wie immer; gezeichnet wird nur, wenn
            ! ein Ereignis kam, der Kanal arbeitet, ein Skript ein Bild verlangt, die Zeichenliste der Oberfläche etwas
            ! Neues hat oder sich Entities, Kamera, Abläufe oder gehaltene Linien verändert haben,
            ! dazu wenige Bilder zum Beruhigen. Sonst entfallen Zusammenstellen und Zeichnen, und das Ende des Bildes
            ! wartet auf ein Ereignis (pace_frame).
            ! Die Mausbewegung seit dem letzten Schritt, jeden Frame (auch ohne Zeichnen): Ein Schritt leert sie in
            ! engine_take_input, und das nächste Bild zeigt dann den Stand des Schritts statt einer alten Bewegung.
            call scene_set_look_motion(look_motion_now())
            draw_wanted = .true.
            if (on_demand) then
                wall_now = int(sdl_get_ticks_ns(), int64)
                wake = events%count > 0 .or. channel_busy .or. window_mode /= previous_window_mode .or. &
                       frame_count < STARTUP_FRAMES .or. mouse_captured .or. free_camera_on .or. shot_count > 0 .or. &
                       capture_count() > 0
                if (allocated(wanted_photo)) wake = wake .or. len(wanted_photo) > 0
                if (redraw_take(wall_now)) wake = .true.
                ! Was die Engine selbst bemerkt (neue Zeichenliste, andere Lage der Entities), zeigt das Bild gleich ganz;
                ! es braucht kein Beruhigen danach.
                noticed = hud%changed()
                if (engine_loading()) noticed = .true.
                call engine_look_sum(look_now)
                if (have_look .and. any(look_now /= look_before)) noticed = .true.
                look_before = look_now
                have_look = .true.
                previous_window_mode = window_mode
                if (wake) then
                    settle_left = SETTLE_FRAMES
                else if (settle_left > 0) then
                    settle_left = settle_left - 1
                else if (.not. noticed) then
                    draw_wanted = .false.
                end if
                idling = .not. draw_wanted
            end if
            call scene_timer%begin_section()
            ! Mit freier Kamera entsteht das Bild aus ihr; die Kamera des Spiels steht danach wieder wie zuvor.
            if (draw_wanted) call time_view_begin()
            ! Ohne Simulationsschritt: im Uhrweg mit Vorladebudget, was das Laden im Hintergrund fertig hat
            ! (engine_finish_preloads_without_step). Mit Schritten hat engine_end_frame dieselbe FIFO bedient.
            if (ticks == 0) call engine_finish_preloads_without_step()
            scene_fresh = draw_wanted
            if (draw_wanted) then
                ! Steht ein Bild der Szene allein aus, überschreibt es die Zusammenstellung danach mit eigener
                ! Kamera; dann behält sie ihre Felder selbst (own), damit ein Foto desselben Schritts den Stand des
                ! Bildes sieht.
                ! Ansichten, deren Größe dem Kasten folgt, nehmen die Größe aus dem letzten Bild.
                call views_fit_boxes()
                if (step_blend) blend=1.0_c_float
                call collect_viewports(scene, scene_aspect(), shown, blend, own=scene_capture_pending())
                call engine_fill_flares(shown)
            end if
            if (draw_wanted) call time_view_end()
            shown%frame_seconds = real(dt, c_float)
            shown%simulation_step = int(tick_count, int64)
            call scene_timer%end_section()
            call engine_note_time(TIME_SCENE, real(scene_timer%last_seconds(), c_float))

            call draw_timer%begin_section()
            ! Fenster minimiert oder verdeckt: Logik und Ton laufen weiter, gezeichnet wird nichts (wie ohne Grafik,
            ! --headless). Ein Foto, das verlangt ist, entsteht trotzdem.
            skip_draw = window_mode == WINDOW_HIDDEN .and. .not. fixed_step .and. .not. headless
            if (skip_draw) then
                skip_draw = shot_count == 0 .and. capture_count() == 0
                if (skip_draw .and. allocated(wanted_photo)) skip_draw = len(wanted_photo) == 0
            end if
            draw_now = .not. headless .and. .not. skip_draw .and. draw_wanted
            ! Ein vorgezogener Schritt (Ereignis nach der Ruhe) muss im Bild stehen: nur dann zählt er als gezeichnet.
            if (draw_now .and. jumped_now) wake_drawn_count = wake_drawn_count + 1
            ! Die Auflösung der Szene, wie Skript oder --scene-resolution sie wünschen; ohne Wunsch die des Fensters.
            if (draw_now) call scene%set_scene_resolution(scene_share, scene_lines, scene_pixels, scene_border)
            if (draw_now) call scene%set_multisampling(merge(1,multisampling_samples,scene_pixels(3)>0))
            ! Schablonenmasken dieser Szene (die Tiefe bekommt beim ersten Mal ihre Schablone).
            if (draw_now) call scene%set_stencil_masks(shown%stencil_active, window)
            ! Reflexionsproben (engine_reflection_probes) reisen mit: NULL, wenn keine im Bild sind.
            if (draw_now) call scene%set_reflection_probes(shown_array(), shown_info(), shown_rows)
            ! Hat die Tiefe ihre Schablone bekommen, legt die Textschicht ihre GPU-Objekte mit dem neuen Format an.
            if (draw_now) then
                if (scene%depth_target_format() /= hud_depth_format) then
                    call engine_refresh_hud(scene%color_target_format(), scene%depth_target_format())
                    hud_depth_format = scene%depth_target_format()
                end if
            end if
            if (draw_now) call scene%set_scene_viewport(viewport_rect(1, 1), viewport_rect(2, 1), viewport_rect(3, 1), viewport_rect(4, 1))
            ! Ohne scene%draw bleibt das Warten auf die Karte dieses Bildes null.
            scene%gpu_wait_seconds = 0.0_c_double
            if (draw_now) then
                if (views_gpu_pending) call views_sync_gpu(scene)
                ! Nebenansichten nur aus der Zusammenstellung dieses Durchgangs; im Spiel behalten sie ihr letztes Bild.
                if (views_any_ready() .and. scene_fresh) then
                    call views_refs(view_refs)
                    ok = scene%draw(window, view_camera, shown, clear_color, hud, view_refs)
                else
                    ok = scene%draw(window, view_camera, shown, clear_color, hud)
                end if
            else if (.not. draw_wanted) then
                idle_count = idle_count + 1
            else
                ! Ohne Gerät fehlt das prepare des Renderers (so auch, wenn im Hintergrund nichts gezeichnet wird); die
                ! Zeichenliste wird hier am Bildende nachgeführt wie dort, damit box-stat mit und ohne Gerät denselben
                ! Zeitraum zählt.
                call engine_settle_hud()
                if (skip_draw) skipped_count = skipped_count + 1
            end if
            if (draw_now) call redraw_count_drawn()
            if (.not. skip_draw .and. draw_wanted) drawn_count = drawn_count + 1
            call draw_timer%end_section()
            call engine_note_time(TIME_DRAW, real(draw_timer%last_seconds(), c_float))
            if (.not. ok) exit
            ! Bis zur ersten erfolgreichen Bildabgabe; ohne Grafik bis zur ersten Szenenaufbereitung.
            ! Die Datei wird erst danach geschrieben und gehört deshalb nicht zur gemessenen Ladezeit.
            if (len(load_log_path) > 0) call load_log_finish()
            if (frame_count == 0) call flush_load_messages()
            ! Der Schattendurchgang für sich: ein Teil von „Hochladen und Zeichnen“.
            if (draw_now) then
                call shadow_timer%record(scene%shadow_seconds)
                call engine_note_time(TIME_SHADOWS, real(scene%shadow_seconds, c_float))
                call gpu_wait_timer%record(scene%gpu_wait_seconds)
            end if
            ! Bildrate begrenzen (eine Stelle): warten, bis das Bild so lang war, wie die
            ! Obergrenze verlangt. Das Warten zählt zur Zeit des Bildes, die Schritte der Logik holen sie nach.
            call pace_frame()
            dt = min(timer%tick(), MAX_DT)
            call engine_note_time(TIME_FRAME, real(timer%last_seconds(), c_float))
            call engine_close_times()
            if (fixed_step) dt = FIXED_DT
            frame_count = frame_count + 1
            if (len(frame_log_path) > 0) then
                ! Physik und Skript summieren alle Schritte dieses Bildes; ohne Schritt bleiben sie null.
                ! gpu_wait_ms: Warten auf ein Bild der Swapchain (ein Teil von draw_ms); ohne Zeichnen null.
                write (frame_log_unit, '(i0,2(",",i0),7(",",es24.16e3))', decimal="point", &
                       iostat=frame_log_status) frame_count, tick_count, ticks, &
                    1000.0_c_double * timer%last_seconds(), 1000.0_c_double * logged_physics, &
                    1000.0_c_double * logged_script, 1000.0_c_double * scene_timer%last_seconds(), &
                    1000.0_c_double * draw_timer%last_seconds(), 1000.0_c_double * shadow_timer%last_seconds(), &
                    1000.0_c_double * merge(scene%gpu_wait_seconds, 0.0_c_double, draw_now)
                if (frame_log_status /= 0) error stop "--frame-log: Schreibfehler"
            end if
            ! Fotos mitten im Lauf, von --screenshot-at für diesen Schritt und von Skripten (screenshot) in ihm
            ! verlangt.
            ! Fertig zurückgelesene Bilder aus save-view früherer Bilder schreiben (ohne Warten), dann die Fotos
            ! dieses Bildes.
            if (.not. headless) then
                if (scene%view_saves_pending() > 0) call collect_view_saves(.false.)
            end if
            if (shot_count > 0 .or. capture_count() > 0) call take_photos()
            if (.not. ok) exit
            if (max_frames > 0 .and. frame_count >= max_frames) exit
            if (listening .and. fixed_step .and. halted .and. .not. stepping) call sdl_delay(int(LISTEN_REST, uint32))
        end do

        ! Am Laufende wartet die Engine auf alle offenen Bilder aus save-view und schreibt sie.
        if (.not. headless) then
            if (scene%view_saves_pending() > 0) call collect_view_saves(.true.)
        end if
        if (ok) then
            print '(a, i0, a)', "main: ", frame_count, " Frames gezeichnet"
            ! Nur wo Zeitfaktor, Pause oder Einzelschritt im Spiel waren (in festen Schritten ist sonst jedes Bild
            ! ein Schritt).
            if (fixed_step .and. use_script .and. tick_count /= frame_count) then
                print '(a, i0, a, i0, a)', "Zeit zum Hinsehen: ", tick_count, " Schritte der Spiellogik in ", frame_count, " Bildern"
            end if
            if (max_fps_now > 0 .or. skipped_count > 0 .or. slowed_count > 0 .or. on_demand) then
                print '(a, i0, a, i0, a, i0, a, i0, a)', "Bildrate: ", drawn_count, " Bilder gezeichnet, ", skipped_count, &
                    " ausgelassen (Fenster verdeckt), ", slowed_count, " gedrosselt (Hintergrund), ", tick_count, &
                    " Schritte der Logik"
                if (on_demand) print '(a, i0, a)', "Ruhezustand: ", idle_count, " Durchgänge ohne Zeichnen (redraw = on-demand)"
                ! Diese Schritte zog ein Ereignis nach der Ruhe vor; „mit dem neuen Stand gezeichnet“ zählt nur, wenn das
                ! Bild des Durchgangs wirklich entstand (draw_now) und damit den Stand blend 1 zeigt.
                if (on_demand) print '(a, i0, a, i0, a)', "Ereignisse: ", wake_step_count, &
                    " Schritte sofort durch ein Ereignis (redraw = on-demand), davon ", wake_drawn_count, &
                    " mit dem neuen Stand gezeichnet"
            end if
            if (max_frames > 0) then
                call timer%report("Frame-Zeit", WARMUP_FRAMES, count_missed=vsync .and. .not. headless)
                if (use_script) call contact_timer%report("Physik und Kollisionen", WARMUP_FRAMES, count_missed=.false.)
                if (use_script) call script_timer%report("Skript", WARMUP_FRAMES, count_missed=.false.)
                call scene_timer%report("Szene aufbereiten", WARMUP_FRAMES, count_missed=.false.)
                call draw_timer%report("Hochladen und Zeichnen", WARMUP_FRAMES, count_missed=.false.)
                if (.not. headless) call shadow_timer%report("Schattendurchgang", WARMUP_FRAMES, count_missed=.false.)
                call hint_report()
                ! Nur mit --frame-log, damit die Ausgabe gewöhnlicher Läufe knapp bleibt.
                if (.not. headless .and. len(frame_log_path) > 0) &
                    call gpu_wait_timer%report("Warten auf die Karte", WARMUP_FRAMES, count_missed=.false.)
                call camera_report()
                call limits_report()
                print '(a, i0, a, i0)', "Entities: ", scene_entities%count(), ", davon sichtbar ", last_visible
                print '(a, i0)', "Threads: ", thread_count()
                call model_files%report()
                call texture_files%report()
                call audio_report()
                if (use_script) print '(a, i0, a)', "Lua-Heap: ", vm%heap_bytes(), " B"
            end if
        end if
        if (ok .and. len(bake_path) > 0) ok = engine_bake_light(bake_path, bake_paths)
        if (ok .and. bake_cubes) ok = engine_bake_reflections(bake_cube_paths)
        if (ok .and. len(lightmap_directory) > 0) ok = engine_bake_lightmaps(lightmap_directory, lightmap_paths, lightmap_detail, &
                                                                             bake_lamp_light)
        if (ok .and. len(internal_path) > 0) then
            call make_directory(internal_path)
            ok = scene%save_internal(internal_path)
            if (ok) print '(2a)', "Internes Bild gespeichert: ", internal_path
        end if
        if (ok .and. len(screenshot_path) > 0) then
            ! Das Foto am Laufende geht denselben Weg wie die Fotos mitten im Lauf: das zuletzt gezeigte Bild, als
            ! Standbild. Nur wenn der Lauf endete, bevor ein Bild entstand, stellt es die Szene selbst zusammen
            ! (ensure_scene).
            ok = photo_of(screenshot_path)
            if (ok) print '(2a)', "Bildschirmfoto gespeichert: ", screenshot_path
        end if
    end if

    if (tracks_running) call vm%call_hook("engine_tracks_stop")
    call flush_load_messages()
    call vm%stop()
    call release_viewports()
    ! Steht noch ein Bild der Szene allein aus, gehören die Felder von shown dieser Kopie; sie gehen hier zurück.
    call release_owned_scene(shown)
    call engine_release_scene(shown)
    call engine_stop()
    if (.not. headless) call hint_stop()
    if (.not. headless) call scene%destroy(window)
    call window%close()
    if (no_validation .and. .not. headless) print '(a)', "Prüfschicht: aus (--no-validation)"
    if (.not. ok) error stop 1

    if (load_log_active() .and. .not. hint_closed()) error stop '--load-log: kein erstes Bild, Ladeaufteilung unvollständig'
    if (len(frame_log_path) > 0) then
        if (.not. stream_close_checked(frame_log_unit, frame_log_path)) &
            error stop "--frame-log: unvollständig geschrieben (Platte voll?)"
    end if

contains

    ! Wert von --listen: ein Name (Buchstaben, Ziffern, _ und -, höchstens 64 Zeichen) oder, mit /, das Verzeichnis
    ! des Kanals. Das Verzeichnis landet in einem Lua-Text und in einfachen Anführungszeichen der Shell: keine
    ! Anführungszeichen, kein Rückstrich, keine Steuerzeichen, kein Glied .., und sein letztes Glied ist ein Name.
    pure logical function listen_value_ok(value) result(ok)
        character(len=*), intent(in) :: value
        integer :: i, last

        if (index(value, "/") == 0) then
            ok = len(value) > 0 .and. len(value) <= 64 .and. verify(value, LISTEN_CHARACTERS) == 0
            return
        end if
        ok = .false.
        if (len(value) > 1024 .or. index(value, "..") > 0) return
        do i = 1, len(value)
            if (iachar(value(i:i)) < 32 .or. index('"''\', value(i:i)) > 0) return
        end do
        last = index(value, "/", back=.true.)
        if (last == len(value)) return
        ok = len(value) - last <= 64 .and. verify(value(last + 1:), LISTEN_CHARACTERS) == 0
    end function listen_value_ok

    ! Legt die geltenden Obergrenzen fest: Befehlszeile vor project.game; background-fps ohne Angabe 0.
    subroutine setup_frame_rate()

        max_fps_now = max(settings%max_fps, 0)
        if (max_fps_argument >= 0) max_fps_now = max_fps_argument
        background_fps_now = max(settings%background_fps, 0)
        if (background_fps_argument >= 0) background_fps_now = background_fps_argument
        ! Zeichnen nur bei Änderung: Befehlszeile vor project.game; nie in festen Schritten und ohne Fenster.
        on_demand = settings%redraw == 1
        if (redraw_argument >= 0) on_demand = redraw_argument == 1
        on_demand = on_demand .and. .not. fixed_step .and. .not. headless
        call redraw_set_active(on_demand)
        window_mode = WINDOW_FRONT
    end subroutine setup_frame_rate

    ! Bilder je Sekunde, mit denen die Schleife gerade höchstens laufen soll (0: so schnell wie möglich, mit VSync so
    ! schnell wie der Bildschirm). Das Kleinste der Obergrenzen gilt; in festen Schritten (Prüfläufe, Fotos) nie eine.
    function frame_limit() result(fps)
        integer :: fps

        fps = 0
        if (fixed_step) return
        fps = max_fps_now
        if (window_mode == WINDOW_BEHIND .or. window_mode == WINDOW_HIDDEN) then
            if (background_fps_now > 0) fps = merge(background_fps_now, min(fps, background_fps_now), fps == 0)
        end if
        ! Zeichnen nur bei Änderung: Ohne VSync (Treiber offscreen, Mailbox) liefe die Schleife sonst frei.
        if (on_demand .and. window_mode /= WINDOW_HIDDEN) then
            if (fps == 0 .or. fps > ON_DEMAND_MAX_FPS) fps = ON_DEMAND_MAX_FPS
        end if
        ! Ohne Zeichnen bremst kein VSync mehr: Dann läuft die Schleife nicht schneller als mit 60 Bildern.
        if (window_mode == WINDOW_HIDDEN .and. .not. headless) then
            if (fps == 0 .or. fps > HIDDEN_LOOP_FPS) fps = HIDDEN_LOOP_FPS
        end if
    end function frame_limit

    ! Wartet am Ende des Bildes, bis seit seinem Beginn (pace_start) die Zeit nach frame_limit vergangen ist. Die einzige
    ! Stelle, an der die Schleife zwischen zwei Bildern wartet. Währenddessen füllt sie den Ton in Stücken auf: Ein
    ! Bild von 100 ms ließe sonst den Vorrat des Geräts (60 ms) leerlaufen.
    subroutine pace_frame()
        integer :: fps
        integer(int64) :: target, now, slice

        fps = frame_limit()
        now = int(sdl_get_ticks_ns(), int64)
        ! Im Ruhezustand (redraw = on-demand, nichts gezeichnet) gibt keine Vorführung den Takt vor: Die Schleife läuft mit
        ! den festen Schritten der Spiellogik und wartet auf ein Ereignis statt auf die Zeit.
        if (idling .and. on_demand) then
            if (fps == 0 .or. fps > IDLE_LOOP_FPS) fps = IDLE_LOOP_FPS
        end if
        if (fps > 0) then
            if (window_mode /= WINDOW_FRONT .and. background_fps_now > 0) slowed_count = slowed_count + 1
            target = pace_start + 1000000000_int64 / int(fps, int64)
            do
                now = int(sdl_get_ticks_ns(), int64)
                if (target - now <= 0) exit
                slice = min(target - now, AUDIO_SLICE_NS)
                if (audio_streaming()) then
                    call engine_update_audio(real(slice, c_float) * 1.0e-9_c_float, .false., hold=time_paused, &
                                             advance=.false.)
                end if
                if (idling .and. on_demand .and. slice >= EVENT_WAIT_LEAST_NS) then
                    if (wait_for_event(int(slice / 1000000_int64))) exit
                else
                    call sdl_delay_precise(int(slice, uint64))
                end if
            end do
        end if
        pace_start = now
    end subroutine pace_frame

    ! Ein Schritt der Spiellogik: Eingabe übernehmen, feste Körper und Berührungen, Skript.
    subroutine run_tick()
        time = time + TICK_SECONDS
        ticks = ticks + 1
        tick_count = tick_count + 1
        ! Auch ein Tastendruck, der kürzer war als ein Bild, kommt im nächsten Schritt an.
        keys_down = polled_keys .or. pressed_keys
        pressed_keys = .false.
        if (free_camera_on) then
            ! Die freie Kamera fliegt: Das Spiel sieht keine Eingabe, wie bei offener Konsole.
            keys_down = .false.
            quiet_input = input
            quiet_input%mouse_down = .false.
            quiet_input%mouse_went_down = .false.
            quiet_input%mouse_motion = 0.0_c_float
            quiet_input%wheel = 0.0_c_float
            quiet_input%wheel_x = 0.0_c_float
            quiet_input%mouse_clicks = 0
            quiet_input%pad_down = .false.
            quiet_input%pad_went_down = .false.
            quiet_input%key_repeat = .false.
            input%key_repeat = .false.
            quiet_input%pad_axis = 0.0_c_float
            call engine_take_input(quiet_input)
        else
            call engine_take_input(input)
        end if
        if (use_script) then
            call contact_timer%begin_section()
            if (guards_on) call guard_step(.false.)
            call engine_begin_frame(TICK)
            call contact_timer%end_section()
            if (len(frame_log_path) > 0) logged_physics = logged_physics + contact_timer%last_seconds()
            call engine_note_time(TIME_PHYSICS, real(contact_timer%last_seconds(), c_float))
            call script_timer%begin_section()
            call vm%poll_repl()
            call vm%update(TICK_SECONDS, time)
            call engine_end_frame()
            if (guards_on) call guard_step(.true.)
            if (tracks_running) call vm%call_hook("engine_tracks_step")
            ! Abzüge, die --report-at für diesen Schritt verlangt: der Stand nach dem Schritt.
            do report_index = 1, report_count
                if (report_steps(report_index) == tick_count) call vm%command(trim(report_wishes(report_index)))
            end do
            call script_timer%end_section()
            if (len(frame_log_path) > 0) logged_script = logged_script + script_timer%last_seconds()
            call engine_note_time(TIME_SCRIPT, real(script_timer%last_seconds(), c_float))
        end if
    end subroutine run_tick

    ! Seitenverhältnis, mit dem die Szene zusammengestellt und gezeichnet wird: das des Fensters oder, mit einem
    ! aktiven viewport-Rechteck das des Rechtecks (Breite durch Höhe, wie gesetzt, in Einheiten der Zeichenfläche).
    function scene_aspect() result(aspect)
        use :: pixel_canvas, only: pixel_extent
        real(c_float) :: aspect
        integer :: extent(2), size_now(2), pixels_now(2), area(4)

        aspect = window%aspect()
        if (viewport_active(1) .and. viewport_rect(4, 1) > 0.0_c_float) aspect = viewport_rect(3, 1) / viewport_rect(4, 1)
        if (scene_pixels(3) > 0) then
            call window_extent(window%sdl_window(), size_now, pixels_now)
            if (viewport_active(1)) then
                area = viewport_pixels(viewport_rect(:,1),pixels_now(1),pixels_now(2))
                pixels_now = area(3:4)
            end if
            extent = pixel_extent(scene_pixels, pixels_now)
            aspect = real(extent(1), c_float) / extent(2)
        end if
    end function scene_aspect

    ! Eingabe für die freie Kamera aus den Tasten, wie sie gerade stehen, und der Maus.
    subroutine read_flight()
        logical :: down(0:KEY_COUNT - 1)
        real(c_float) :: motion(2)

        down = polled_keys
        motion = input%mouse_motion
        fly(1) = axis(down(KEY_W) .or. down(KEY_UP), down(KEY_S) .or. down(KEY_DOWN))
        fly(2) = axis(down(KEY_D) .or. down(KEY_RIGHT), down(KEY_A) .or. down(KEY_LEFT))
        fly(3) = axis(down(KEY_E), down(KEY_Q))
        fly(4) = merge(1.0_c_float, 0.0_c_float, down(KEY_SHIFT_LEFT) .or. down(KEY_SHIFT_RIGHT))
        fly(5:6) = motion
    end subroutine read_flight

    ! Die Mausbewegung seit dem letzten Schritt, die das Bild schon zeigen soll: die des Fensters und die, die der
    ! Befehlskanal geschickt hat (control_motion; sie wartet in api_input auf den nächsten Schritt). Beide Wege
    ! sammeln seit dem letzten Schritt und werden von ihm verbraucht.
    function look_motion_now() result(motion)
        real(c_float) :: motion(2), waiting(2)

        call control_motion_waiting(waiting)
        motion = input%mouse_motion + waiting
    end function look_motion_now

    pure function axis(more, less) result(value)
        logical, intent(in) :: more, less
        real(c_float) :: value

        value = merge(1.0_c_float, 0.0_c_float, more) - merge(1.0_c_float, 0.0_c_float, less)
    end function axis

    ! Setzt das Rechteck der Schreibmarke (in Bildpunkten des Fensters) am Fenster, damit das Fenstersystem die
    ! Kandidatenliste des IME dorthin stellt. Rechnet von der Zeichenfläche (720 hoch) in Fensterbildpunkte um.
    subroutine place_text_input_area()
        real(c_float) :: area(4)
        logical :: ok
        real(c_float) :: scale
        integer :: x, y, width, height

        call ui_caret_area(int(api_ui_focused()), area, ok)
        if (.not. ok) return
        if (window_pixels <= 0.0_c_float) return
        scale = window_pixels / 720.0_c_float
        x = nint(area(1) * scale)
        y = nint(area(2) * scale)
        width = max(1, nint(area(3) * scale))
        height = max(1, nint(area(4) * scale))
        call window%set_text_input_area(x, y, width, height, 0)
    end subroutine place_text_input_area

    ! F6: exportiert geänderte .blend-Dateien, liest geänderte Modelle und Szenen neu und sagt es dem Skript
    ! (globale Funktion engine-assets-reloaded, die scripts/materials.fnl anlegt). Blender zu starten dauert einige
    ! Sekunden; der Export läuft deshalb als Auftrag auf dem eigenen Platz JOB_ASSET_EXPORT (job_control.f90: eigene
    ! Sitzung und Gruppe, eigene Nummer, Code aus dem Ende des Prozesses), und das Spiel läuft weiter, bis er fertig
    ! ist. Der Platz der Skript-API (Export, Neues Projekt, Backen) bleibt davon frei. Die Ausgabe des Exports steht in
    ! build/export.log.
    subroutine reload_assets()
        character(len=:), allocatable :: error
        logical :: started

        if (exporting) then
            ! Ein Export aus F6 läuft noch: Erst ihn abwarten und abschließen, dann der verlangte.
            do while (.not. job_await(1000, JOB_ASSET_EXPORT))
            end do
            call finish_export()
        end if
        started = job_start('tools/export_assets.sh', '', 'build/export.log', error, JOB_ASSET_EXPORT)
        if (.not. started) then
            call finish_reload(-1, error)
            return
        end if
        print '(a, i0, a)', "Assets: Export gestartet (Prozess ", job_pid(JOB_ASSET_EXPORT), ") ..."
        exporting = .true.
    end subroutine reload_assets

    ! Der Auftrag des Exports ist beendet: Code holen, Platz freigeben, neu laden.
    subroutine finish_export()
        character(len=:), allocatable :: error
        integer :: code

        code = int(job_exit_code(JOB_ASSET_EXPORT))
        if (.not. job_forget(error, JOB_ASSET_EXPORT)) print '(a)', "Assets: " // error
        call finish_reload(code, '')
    end subroutine finish_export

    ! Der Export ist fertig (code 0) oder gescheitert (sonst; reason nennt eine Ursache vor dem Start): Geändertes
    ! neu laden, dem Skript Bescheid sagen.
    subroutine finish_reload(code, reason)
        integer, intent(in) :: code
        character(len=*), intent(in) :: reason

        integer :: changed

        exporting = .false.
        if (len(reason) > 0) then
            print '(a)', "Assets: " // reason // "; es bleibt beim alten Stand."
        else if (code /= 0) then
            print '(a, i0, a)', "Assets: Export fehlgeschlagen (Code ", code, &
                ", Ausgabe in build/export.log); es bleibt beim alten Stand."
        end if
        ! Vorher liest das Skript geänderte Begleitdateien (<Datei>.clips) und meldet sie der Engine, damit das
        ! Neuladen die betroffenen Modelle neu baut (globale Funktion engine-assets-reloading, scripts/clip_files.fnl).
        if (use_script) call vm%call_hook("engine-assets-reloading")
        changed = engine_reload_assets()
        if(model_files%round_active) call model_files%round_end(texture_files)
        print '(a, i0, a)', "Assets neu geladen: ", changed, " geänderte Modelle und Szenen"
        ! Auch ohne geänderte Modelle: Szenendateien als Text (.scene) liest erst das Skript neu (scenes.refresh).
        if (use_script) call vm%call_hook("engine-assets-reloaded")
        ! Das Laden selbst soll nicht als ein riesiger Zeitschritt im Spiel ankommen.
        dt = min(timer%tick(), MAX_DT)
        if (fixed_step) dt = FIXED_DT
    end subroutine finish_reload

    ! Steht in diesem Schritt ein Bild der Szene allein aus? Es stellt die Szene danach mit eigener Kamera neu
    ! zusammen und überschreibt damit die gemeinsamen Felder; der Sammler behält sie deshalb selbst (own).
    function scene_capture_pending() result(pending)
        logical :: pending
        integer :: i

        pending = .false.
        do i = 1, capture_count()
            if (capture_scene(i)) pending = .true.
        end do
    end function scene_capture_pending

    ! Speichert die Fotos, die für das eben gezeigte Bild vorgemerkt sind (--screenshot-at für diesen Schritt,
    ! screenshot aus dem Skript).
    subroutine take_photos()
        integer :: i
        logical :: taken
        integer :: scene_pixels(2)
        real(c_float) :: scene_eye(6)

        do i = 1, shot_count
            if (shot_frames(i) /= frame_count) cycle
            if (internal_shot(i)) then
                call make_directory(trim(shot_paths(i)))
                taken = scene%save_internal(trim(shot_paths(i)))
                if (.not. taken) ok = .false.
            else
                taken = capture_request(trim(shot_paths(i)))
            end if
        end do
        if (capture_count() == 0) return
        do i = 1, capture_count()
            if (capture_view(i) > 0) then
                ! view-save: das fertige Bild der Ansicht, eine Bühne mit Deckung im Alpha. Rücklesen nur einreichen;
                ! geschrieben wird in einem späteren Bild (collect_view_saves), die Zeile kommt dann. Ist die Ansicht im selben Schritt entfernt worden (und der Platz vielleicht schon einer
                ! neuen gegeben), entsteht kein Bild.
                if (view_place(capture_view_id(i)) /= capture_view(i)) then
                    print '(3a)', "Nebenbild (", capture_path(i), "): Die Ansicht gibt es nicht mehr."
                    call capture_note_view(capture_ticket(i), VIEW_SAVE_FAILED)
                    if (shot_count > 0) ok = .false.
                    cycle
                end if
                call make_directory(capture_path(i))
                ! Alle Plätze belegt: das älteste abholen (wartet).
                if (scene%view_saves_pending() >= MAX_VIEW_SAVES) call collect_view_saves(.true., 1)
                if (scene%begin_view_save(capture_path(i), capture_view(i), capture_ticket(i), &
                                        int(frame_count, int64))) then
                    call capture_note_view(capture_ticket(i), VIEW_SAVE_PENDING)
                    cycle
                end if
                taken = .false.
                call capture_note_view(capture_ticket(i), VIEW_SAVE_FAILED)
            else if (capture_scene(i)) then
                scene_pixels = capture_size(i)
                scene_eye = capture_camera(i)
                taken = scene_photo(capture_path(i), scene_pixels(1), scene_pixels(2), scene_eye)
            else
                taken = photo_of(capture_path(i))
            end if
            if (taken) then
                print '(a, i0, 2a)', "Bildschirmfoto im Schritt ", frame_count, ": ", capture_path(i)
            else if (shot_count > 0) then
                ! Ein Lauf, der eigens für Fotos gestartet ist, soll nicht ohne sie als gelungen gelten.
                ok = .false.
            end if
        end do
        call capture_clear()
        ! Die Zeit für das Foto gehört nicht zum Spiel: Ohne feste Schritte holte das nächste Bild sie sonst nach.
        call timer%skip()
    end subroutine take_photos

    ! Schreibt die Bilder aus save-view, deren Rücklesen fertig ist, in der Folge ihrer Abgabe; wait wartet auf
    ! jedes (höchstens limit, Vorgabe alle). Meldet Stand und Zeile wie ein Foto (Schritt des Bildes, nicht des Schreibens).
    subroutine collect_view_saves(wait, limit)
        logical, intent(in) :: wait
        integer, intent(in), optional :: limit

        integer :: ticket, taken_count
        integer(int64) :: shot_frame
        character(len=:), allocatable :: saved_path
        logical :: saved

        taken_count = 0
        do while (scene%take_view_save(wait, ticket, shot_frame, saved_path, saved))
            call capture_note_view(ticket, merge(VIEW_SAVE_DONE, VIEW_SAVE_FAILED, saved))
            if (saved) then
                print '(a, i0, 2a)', "Bildschirmfoto im Schritt ", shot_frame, ": ", saved_path
            else if (shot_count > 0) then
                ok = .false.
            end if
            taken_count = taken_count + 1
            if (present(limit)) then
                if (taken_count >= limit) exit
            end if
        end do
        ! Das Schreiben gehört wie ein Foto nicht zur Zeit des Spiels (take_photos): Ohne feste Schritte holte das nächste
        ! Bild sie sonst nach, und --frame-log zählte sie einmal ja, einmal nicht.
        if (taken_count > 0) call timer%skip()
    end subroutine collect_view_saves

    ! Die Konsole im Fenster. Eine Eingabe kann ein Modell neu bauen und den Lauf beenden, noch vor dem Sammeln: Das Foto
    ! am Laufende stellt dann selbst zusammen (ensure_scene). Ohne Eingabe bleibt scene_fresh vom letzten Durchgang.
    subroutine console_input(open, typed)
        logical, intent(in) :: open
        character(len=*), intent(in) :: typed

        if (open .and. len(typed) > 0) scene_fresh = .false.
        call vm%console(open, typed)
    end subroutine console_input

    ! Ein Foto zeichnet aus shown. Hat der letzte Durchgang nicht zusammengestellt (Lauf ohne ein Bild), geschieht es
    ! hier: shown nennt sonst womöglich Freigegebenes. Nach jedem gewöhnlichen Bild kehrt der Aufruf sofort zurück.
    subroutine ensure_scene()
        if (scene_fresh) return
        call scene%set_scene_viewport(viewport_rect(1, 1), viewport_rect(2, 1), viewport_rect(3, 1), viewport_rect(4, 1))
        call scene_set_look_motion(look_motion_now())
        ! Dasselbe Seitenverhältnis wie jedes gezeichnete Bild (Pixelansicht, Rechteck 1).
        call collect_viewports(scene, scene_aspect(), shown, 1.0_c_float, own=scene_capture_pending())
        call engine_fill_flares(shown)
        scene_fresh = .true.
    end subroutine ensure_scene

    ! Foto des Fensters (save_photo), nachdem die Szene sicher zusammengestellt ist.
    function photo_of(path) result(saved)
        character(len=*), intent(in) :: path
        logical :: saved

        call ensure_scene()
        saved = save_photo(path)
    end function photo_of

    ! Ein Bild der Szene allein (ohne Oberfläche) mit eigener Kamera und Größe, für die Kleinbilder des
    ! Materialbrowsers. Es nimmt denselben Weg wie jedes Foto, ändert aber weder die gezeigte Ansicht noch das
    ! nächste Bild: Rechteck und Kamera der Ansicht bleiben, die Kamera kommt aus dem Wunsch.
    function scene_photo(path, width, height, values) result(saved)
        character(len=*), intent(in) :: path
        integer, intent(in) :: width, height
        real(c_float), intent(in) :: values(6)
        logical :: saved

        type(camera_view) :: camera, saved_camera, saved_previous, saved_view
        type(frame_scene) :: temp
        real(c_float) :: saved_rect(4)
        logical :: saved_active

        saved = .false.
        if (width < 16 .or. height < 16) return
        call make_directory(path)
        ! Die Szene wird für die eigene Kamera neu zusammengestellt: Die Zusammenstellung des Fensters ist auf dessen
        ! Kamera zugeschnitten (Culling), und das Bild der Bühne läge sonst außerhalb. Der gezeigte Stand ist zu
        ! diesem Zeitpunkt schon gezeichnet und abgegeben; Rechteck und Kamera kehren danach zurück, sodass das
        ! nächste Bild wie zuvor entsteht. Das indirekte Licht der Welt rückt dabei um eine Runde vor (wie jedes
        ! Zusammenstellen); das Foto selbst bleibt ein Standbild.
        saved_camera = viewport_camera(1)
        saved_previous = previous_viewport_camera(1)
        saved_view = view_camera
        saved_rect = viewport_rect(:, 1)
        saved_active = viewport_active(1)
        call api_set_viewport_camera(values(1), values(2), values(3), values(4), values(5), values(6))
        call api_set_viewport_lens(50.0_c_float, 0.05_c_float, 1000.0_c_float)
        ! Ohne aktives Rechteck nähme die Zusammenstellung die Kamera des Spiels; ein winziges aktives Rechteck
        ! macht die eigene Kamera gültig (das Fenster ist bereits gezeichnet).
        if (.not. viewport_active(1)) call api_set_viewport(0.0_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float)
        call collect_viewports(scene, real(width, c_float) / real(height, c_float), temp, 1.0_c_float)
        camera = viewport_camera(1)
        camera%eye = values(1:3)
        camera%target = values(4:6)
        camera%ortho = .false.
        saved = scene%screenshot(window, camera, temp, clear_color, hud, width, height, path, full_frame=.true.)
        call engine_release_scene(temp)
        viewport_camera(1) = saved_camera
        previous_viewport_camera(1) = saved_previous
        viewport_rect(:, 1) = saved_rect
        viewport_active(1) = saved_active
        view_camera = saved_view
    end function scene_photo

    ! Speichert das eben gezeigte Bild als PNG: der eine Weg für jedes Foto, mitten im Lauf wie an seinem Ende
    ! (--screenshot). Ein Foto darf kein folgendes Bild ändern und soll zeigen, was das Fenster zeigt: Es entsteht
    ! deshalb aus der Zusammenstellung shown, die das Fenster gerade gezeigt hat (ein zweites engine_collect_scene
    ! rückte das indirekte Licht zur Laufzeit eine Runde weiter), und der Renderer zeichnet es als Standbild (die
    ! anpassende Belichtung misst nicht noch einmal). So gleicht das Foto am Ende eines Laufs mit --frames n dem
    ! Foto im Schritt n eines längeren Laufs Byte für Byte.
    function save_photo(path) result(saved)
        character(len=*), intent(in) :: path
        logical :: saved

        integer :: width, height

        ! Das feste Format des Spiels. Hat das Fenster ein anderes Seitenverhältnis (von Hand verändert), richtet
        ! sich die Breite nach ihm: Die Szene ist für seinen Sichtkegel zusammengestellt.
        height = settings%height
        width = settings%width
        ! Hat ein Skript dem Fenster eine Größe gegeben (set-window-size), ist sie von da an das Format.
        if (all(window_format > 0)) then
            width = window_format(1)
            height = window_format(2)
        end if
        if (abs(window%aspect() * real(height, c_float) - real(width, c_float)) > 0.5_c_float) then
            width = max(16, nint(window%aspect() * real(height, c_float)))
        end if
        call make_directory(path)
        call prepare_photo()
        ! Nur vor der allerersten Ausgabe einmal aufbauen. Gewöhnliche Fotos lesen das gehaltene Nebenbild.
        if (frame_count == 0 .and. views_any_ready()) then
            if (.not. c_associated(scene%secondary_image())) then
                call views_refs(view_refs)
                saved = scene%screenshot(window, view_camera, shown, clear_color, hud, width, height, path, view_refs)
            else
                saved = scene%screenshot(window, view_camera, shown, clear_color, hud, width, height, path)
            end if
        else
            saved = scene%screenshot(window, view_camera, shown, clear_color, hud, width, height, path)
        end if
    end function save_photo

    ! Was jedes Foto vor dem Zeichnen einstellt (save_photo, ein Weg): Auflösung der Szene, Abtastungen, Schablonen,
    ! Reflexionsproben, Textschicht, Rechteck, Nebenansichten.
    subroutine prepare_photo()
        call scene%set_scene_resolution(scene_share, scene_lines, scene_pixels, scene_border)
        call scene%set_multisampling(merge(1,multisampling_samples,scene_pixels(3)>0))
        call scene%set_stencil_masks(shown%stencil_active, window)
        call scene%set_reflection_probes(shown_array(), shown_info(), shown_rows)
        if (scene%depth_target_format() /= hud_depth_format) then
            call engine_refresh_hud(scene%color_target_format(), scene%depth_target_format())
            hud_depth_format = scene%depth_target_format()
        end if
        call scene%set_scene_viewport(viewport_rect(1, 1), viewport_rect(2, 1), viewport_rect(3, 1), viewport_rect(4, 1))
        if (views_gpu_pending) call views_sync_gpu(scene)
    end subroutine prepare_photo

    ! FEN_ROOT: Engine-Wurzel (Checkout oder Installation mit build/scripts, build/shaders, scripts/, assets/); das
    ! Programm löst die Pfade der Kommandozeile gegen das ursprüngliche Arbeitsverzeichnis auf und wechselt dann dorthin.
    ! FEN_WRITE_DIR: Schreibwurzel für einen Lauf (Spielstände unter saves/, Abzüge, Befehlskanal, Fotos aus Skripten,
    ! Erststart-Assets, mods/) statt build/ der Engine oder des Projekts.
    ! Ohne beide Variablen ändert sich nichts (choose_write_root lässt W leer).
    subroutine enter_roots()
        character(len=:), allocatable :: root_text, given, start, root_path, canonical, lexical, message
        integer :: i, length, status

        call get_environment_variable("FEN_ROOT", length=length, status=status)
        if (status /= 0) length = 0
        root_text = repeat(" ", length)
        if (length > 0) call get_environment_variable("FEN_ROOT", root_text)
        call get_environment_variable("FEN_WRITE_DIR", length=length, status=status)
        if (status /= 0) length = 0
        given = repeat(" ", length)
        if (length > 0) call get_environment_variable("FEN_WRITE_DIR", given)
        start = ""
        if (len(root_text) > 0 .or. len(given) > 0) then
            start = canonical_directory(".")
            if (len(start) == 0) then
                print '(a)', "FEN_ROOT: Das Arbeitsverzeichnis lässt sich nicht bestimmen"
                error stop 2
            end if
        end if
        ! Lexikalisch vereinfacht: Der Umwandler lehnt ein Ziel mit .. ab (Ausgabestamm „unsicher“).
        if (len(given) > 0) given = normalized_absolute(from_start(start, given))
        if (len(root_text) > 0) then
            root_path = canonical_directory(root_text)
            if (len(root_path) == 0) then
                print '(3a)', "FEN_ROOT: ", root_text, " ist kein Verzeichnis"
                error stop 2
            end if
            if (len(game_directory) > 0) then
                do while (len(game_directory) > 1 .and. game_directory(len(game_directory):) == "/")
                    game_directory = game_directory(:len(game_directory) - 1)
                end do
                game_directory = from_start(start, game_directory)
                ! Unter R relativ zu R (übersetzte Skripte, Rezepte, Spielstände wie im Checkout), sonst absolut. Zuerst
                ! lexikalisch (ein Verweis im Pfad bleibt, wie er genannt ist), dann über den aufgelösten Pfad, falls R
                ! selbst über einen Verweis genannt war; R selbst gilt als „unter R“ (--game .).
                lexical = below_root(normalized_absolute(game_directory), root_path)
                if (lexical(1:1) /= "/") then
                    game_directory = lexical
                else
                    game_directory = normalized_absolute(game_directory)
                    canonical = canonical_directory(game_directory)
                    if (len(canonical) > 0) then
                        canonical = below_root(canonical, root_path)
                        if (canonical(1:1) /= "/") game_directory = canonical
                    end if
                end if
            end if
            if (len(workspace_argument) > 0) workspace_argument = from_start(start, workspace_argument)
            ! Lesepfade nur, wenn es die Datei im Arbeitsverzeichnis gibt (sonst meinen sie die Engine), und
            ! unter R relativ zu R: Ein Starter aus R behält Dateinamen in Fehlern und Schlüssel des Fennel-Caches.
            ! Mit --game meinen --script und --bake-scene das Projekt (--help), --model zuerst das Projekt und nur, wenn die
            ! Datei dort fehlt, das Arbeitsverzeichnis: nie eine gleichnamige Datei im Arbeitsverzeichnis statt der des
            ! Projekts.
            if (start /= root_path) then
                if (len(game_directory) == 0) then
                    if (script_explicit .and. .not. mcp_server .and. len(script_source) > 0) &
                        script_source = start_file(start, script_source, root_path)
                    if (len(bake_scene_argument) > 0) &
                        bake_scene_argument = start_file(start, bake_scene_argument, root_path)
                end if
                if (len(model_path) > 0) then
                    if (.not. in_project(model_path, game_directory, root_path)) &
                        model_path = start_file(start, model_path, root_path)
                end if
            end if
            ! Schreib- und Quellpfade immer.
            if (len(screenshot_path) > 0) screenshot_path = from_start(start, screenshot_path)
            if (len(internal_path) > 0) internal_path = from_start(start, internal_path)
            if (len(audio_path) > 0) audio_path = from_start(start, audio_path)
            if (len(bake_path) > 0) bake_path = from_start(start, bake_path)
            if (len(lightmap_directory) > 0) lightmap_directory = from_start(start, lightmap_directory)
            if (len(frame_log_path) > 0) frame_log_path = from_start(start, frame_log_path)
            if (len(load_log_path) > 0) load_log_path = from_start(start, load_log_path)
            do i = 1, shot_count
                if (len(from_start(start, trim(shot_paths(i)))) > len(shot_paths(i))) then
                    print '(a, i0, a)', "--screenshot-at: Pfad im Arbeitsverzeichnis länger als ", len(shot_paths(i)), &
                        " Zeichen"
                    error stop 2
                end if
                shot_paths(i) = from_start(start, trim(shot_paths(i)))
            end do
            if (.not. enter_engine_root(root_path)) then
                print '(3a)', "FEN_ROOT: Wechsel nach ", root_path, " gescheitert"
                error stop 2
            end if
            ! Kinder (process-start) erben die Umgebung und
            ! starten in R: ein relatives FEN_ROOT meinte dort etwas anderes.
            if (.not. set_environment("FEN_ROOT", root_path)) print '(a)', "FEN_ROOT: ließ sich nicht absolut setzen"
        end if
        ! W gehört zu diesem Lauf und seinem Projekt; ein Kind mit anderem Projekt bestimmt sein eigenes.
        if (len(given) > 0) call unset_environment("FEN_WRITE_DIR")
        call choose_write_root(given, game_directory, message)
        if (len(message) > 0) print '(a)', message

    end subroutine enter_roots

    ! Ob es die Datei path (relativ) im Projekt game gibt (unter R relativ zu root, sonst absolut); ohne Projekt nie.
    function in_project(path, game, root) result(found)
        character(len=*), intent(in) :: path, game, root
        logical :: found

        character(len=:), allocatable :: base

        found = .false.
        if (len(game) == 0 .or. len(path) == 0) return
        if (path(1:1) == "/") return
        if (game(1:1) == "/") then
            base = game
        else if (game == ".") then
            base = root
        else
            base = root // "/" // game
        end if
        inquire (file=base // "/" // path, exist=found)
    end function in_project

    ! Eine Datei im Arbeitsverzeichnis start als absoluter Pfad, wenn es sie dort gibt; sonst unverändert (meint R).
    ! Unter R kommt er relativ zu R zurück (wie --game).
    function start_file(start, path, root) result(resolved)
        character(len=*), intent(in) :: start, path, root
        character(len=:), allocatable :: resolved

        logical :: found

        resolved = path
        inquire (file=from_start(start, path), exist=found)
        if (found) resolved = below_root(normalized_absolute(from_start(start, path)), root)
    end function start_file

    ! path (absolut, ohne . und ..) relativ zu root, wenn er darunter liegt; root selbst ist „.“. Sonst unverändert.
    pure function below_root(path, root) result(relative)
        character(len=*), intent(in) :: path, root
        character(len=:), allocatable :: relative

        relative = path
        if (path == root) then
            relative = "."
        else if (len(path) > len(root) + 1) then
            if (path(:len(root) + 1) == root // "/") relative = path(len(root) + 2:)
        end if
    end function below_root

    ! path im Arbeitsverzeichnis start (absolut); absolute und leere Pfade bleiben, wie sie sind.
    pure function from_start(start, path) result(absolute)
        character(len=*), intent(in) :: start, path
        character(len=:), allocatable :: absolute

        absolute = path
        if (len(path) == 0) return
        if (path(1:1) == "/") return
        ! Lexikalisch vereinfacht (. und ..), wie die Shell den Pfad nennt; der Umwandler lehnt Ziele mit .. ab.
        absolute = normalized_absolute(start // "/" // path)
    end function from_start

    ! Hält mit einer Zeile an, wenn das Verzeichnis, in dem das Programm läuft, kein build/scripts (und mit Grafik kein
    ! build/shaders) hat: Start aus einem anderen Verzeichnis als dem des Projekts oder vor dem ersten ./build.sh.
    subroutine require_run_directory(without_graphics)
        logical, intent(in) :: without_graphics

        logical :: scripts_found, shaders_found

        inquire (file="build/scripts/.", exist=scripts_found)
        shaders_found = .true.
        if (.not. without_graphics) inquire (file="build/shaders/.", exist=shaders_found)
        if (scripts_found .and. shaders_found) return
        if (.not. scripts_found) then
            print '(a)', "build/scripts fehlt im Arbeitsverzeichnis: aus dem Projektverzeichnis starten (./run.sh), " // &
                "ein Paket über start.sh, vorher ./build.sh"
        else
            print '(a)', "build/shaders fehlt im Arbeitsverzeichnis: aus dem Projektverzeichnis starten (./run.sh), " // &
                "ein Paket über start.sh, vorher ./build.sh"
        end if
        error stop 2
    end subroutine require_run_directory

    ! Legt das Verzeichnis an, in dem die Datei path liegen soll, wenn es fehlt.
    subroutine make_directory(path)
        character(len=*), intent(in) :: path

        integer :: last
        logical :: exists

        last = index(path, "/", back=.true.)
        if (last <= 1) return
        if (path(:last - 1) == made_directory) return
        made_directory = path(:last - 1)
        inquire (file=made_directory // "/.", exist=exists)
        ! Ein Pfad mit Anführungszeichen ginge nicht heil durch die Shell; dann bleibt es beim Fehler des Speicherns.
        if (exists .or. index(made_directory, "'") > 0) return
        call execute_command_line("mkdir -p '" // made_directory // "'")
    end subroutine make_directory

    ! Ob die Umgebungsvariable FEN_UNATTENDED an ist: gesetzt und nicht leer, 0, false, off oder no, wie jeder
    ! Schalter (switch_on in src/core/project.f90). An für Läufe ohne Aufsicht: Tastatur gilt nicht, kein Fokus, feste
    ! Zeitschritte (ein Schritt je Bild).
    function unattended() result(flag)
        logical :: flag

        flag = switch_on("FEN_UNATTENDED")
    end function unattended

    ! Modell-Betrachter: eine Entity mit dem Modell im Ursprung, ohne Skript.
    subroutine show_single_model()
        integer(c_int) :: entity
        type(model), pointer :: shown
        real(c_float) :: radius, distance, half_angle, aspect
        integer :: slot

        entity = api_spawn(model_path)
        ok = entity >= 0
        camera%eye = VIEWER_EYE
        ! Ein Modell mit Haut rahmt nach der gezeichneten Ruhelage: Die Hülle `animated_bounds` rechnet der
        ! Lader bereits über die gehäutete Ruhelage und alle Abläufe, als Kugel um den Ursprung. Die feste
        ! Kamera der Blender-Vergleichsbilder bleibt, solange die Hülle in ihr liegt; Modelle ohne Haut
        ! behalten sie immer unverändert.
        if (ok) then
            slot = scene_entities%resolve(int(entity))
            if (slot >= 0) then
                shown => model_files%loaded_model(scene_entities%model_of(slot + 1))
                if (allocated(shown%skeleton)) then
                    if (allocated(shown%skeleton%skins)) then
                        radius = shown%bound
                        if (radius > 0.0_c_float) then
                            half_angle = 0.5_c_float * camera%fov_y
                            aspect = window%aspect()
                            if (aspect > 0.0_c_float) half_angle = min(half_angle, atan(aspect * tan(half_angle)))
                            distance = radius / sin(half_angle)
                            if (distance > norm2(VIEWER_EYE)) then
                                camera%eye = VIEWER_EYE * (distance / norm2(VIEWER_EYE))
                                print '(a, f0.2, a, f0.2, a)', "Rahmung: Hülle ", radius, " m, Kameraabstand ", distance, " m"
                            end if
                        end if
                    end if
                end if
            end if
        end if
        ! Der Betrachter dient dem Vergleich mit Blender: nur das Modell im Licht, ohne Nachbearbeitung.
        call api_set_bloom(0.0_c_float, 0.0_c_float)
        call api_set_occlusion(0.0_c_float, 0.0_c_float)
        call api_set_antialiasing(.false._c_bool)
        ! Bringt das Modell Bewegungsabläufe mit, läuft der erste; mit --pose-time steht er an diesem Zeitpunkt.
        if (ok) then
            if (api_animation_count(entity) > 0) then
                call api_animation_play(entity, 1_c_int, .true._c_bool)
                print '(a, i0, a, f0.2, a)', "Bewegungsabläufe: ", api_animation_count(entity), ", der erste dauert ", &
                    api_animation_duration(entity, 1_c_int), " s"
                if (pose_time >= 0.0_c_float) call api_animation_set_time(entity, pose_time)
            end if
        end if
    end subroutine show_single_model

    subroutine check_track_fields(fields)
        character(len=*), intent(in) :: fields
        integer :: first, last, comma
        character(len=:), allocatable :: field
        first = 1
        do
            comma = index(fields(first:), ",")
            last = len(fields)
            if (comma > 0) last = first + comma - 2
            field = fields(first:last)
            select case (field)
            case ("x", "y", "z", "vx", "vy", "vz", "rx", "ry", "rz")
            case default
                print '(a)', "--track-select: x,y,z,vx,vy,vz,rx,ry,rz ohne leere Felder erwartet"
                error stop 2
            end select
            if (comma == 0) exit
            first = last + 2
        end do
    end subroutine check_track_fields

    subroutine read_arguments()
        character(len=1024) :: argument
        character(len=:), allocatable :: text
        integer :: name_start, name_end, status
        logical :: script_in_game, script_in_engine, script_from_engine, bake_script, resolution_given

        if (command_argument_count() > 0) then
            call get_command_argument(1, argument)
            if (argument == "package") call run_packer()
        end if
        resolution_given = .false.
        script_from_engine = .false.
        bake_script = .false.
        frame_log_path = ""
        load_log_path = ""
        max_frames = 0
        dev_mode = .true.
        runtime_fennel = .false.
        no_validation = .false.
        vsync = .true.
        headless = .false.
        start_fullscreen = .false.
        internal_path = ""
        internal_shot = .false.
        screenshot_path = ""
        shot_count = 0
        report_count = 0
        track_selection_count = 0
        track_path = ""
        listen_name = ""
        mcp_server = .false.
        editor_mode = .false.
        positional_project = .false.
        workspace_option = "--open"
        listening = .false.
        made_directory = ""
        model_path = ""
        bake_path = ""
        bake_paths = 512
        bake_cubes = .false.
        bake_cube_paths = 16
        lightmap_directory = ""
        lightmap_paths = 128
        lightmap_detail = 1
        bake_lamp_light = .false.
        audio_path = ""
        watch_assets = .false.
        exporting = .false.
        requested_threads = 0
        requested_size = 0
        next_watch = 0.0_c_double
        pose_time = -1.0_c_float
        script_source = ""
        script_explicit = .false.
        settings%diffuse = ""
        settings%edge_filter = ""
        settings%multisampling = -1
        settings%sharpening = -1.0
        settings%ui_text_scale = -1.0
        settings%color_vision_given = .false.
        game_directory = ""
        workspace_argument = ""
        workspace_error = ""
        start_scene_argument = ""
        bake_scene_argument = ""
        decoration_argument = ""
        max_fps_argument = -1
        redraw_argument = -1
        background_fps_argument = -1
        audio_buffer_argument = 0
        settings%title = "Fen"
        settings%script = "scripts/main.fnl"
        mouse_captured = .false.
        argument_index = 1
        do while (argument_index <= command_argument_count())
            call get_command_argument(argument_index, argument)
            select case (argument)
            case ("--release")
                dev_mode = .false.
            case ("--runtime-fennel")
                runtime_fennel = .true.
            case ("--no-validation")
                no_validation = .true.
            case ("--no-vsync")
                vsync = .false.
            case ("--redraw")
                select case (text_value("--redraw"))
                case ("always")
                    redraw_argument = 0
                case ("on-demand")
                    redraw_argument = 1
                case default
                    error stop "--redraw erwartet always oder on-demand"
                end select
            case ("--max-fps")
                max_fps_argument = integer_value("--max-fps", 0, 1000)
            case ("--background-fps")
                background_fps_argument = integer_value("--background-fps", 0, 1000)
            case ("--headless")
                headless = .true.
            case ("--frame-log")
                frame_log_path = text_value("--frame-log")
                if (index(frame_log_path, "build/") /= 1 .or. index(frame_log_path, "/../") > 0 .or. &
                    index(frame_log_path, "/./") > 0 .or. index(frame_log_path, "//") > 0 .or. &
                    frame_log_path(len(frame_log_path):) == "/" .or. &
                    frame_log_path(max(1, len(frame_log_path) - 2):) == "/.." .or. &
                    frame_log_path(max(1, len(frame_log_path) - 1):) == "/.") then
                    error stop "--frame-log erwartet eine Datei unter build/ ohne .. oder . als Pfadteil"
                end if
            case ("--load-log")
                load_log_path = text_value("--load-log")
                if (.not. load_log_path_valid(load_log_path)) then
                    error stop "--load-log erwartet eine Datei unter build/ ohne .. oder . als Pfadteil"
                end if
            case ("--frames")
                max_frames = integer_value("--frames", 0, huge(0))
            case ("--screenshot")
                screenshot_path = text_value("--screenshot")
            case ("--screenshot-internal")
                internal_path = text_value(argument)
            case ("--screenshot-at")
                call read_shot_at("--screenshot-at", .false.)
            case ("--screenshot-internal-at")
                call read_shot_at("--screenshot-internal-at", .true.)
            case ("--track")
                track_path = text_value("--track")
                if (len(track_path) == 0) then
                    print '(a)', "--track: Dateiname fehlt"
                    error stop 2
                end if
                if (verify(track_path, LISTEN_CHARACTERS // "./") /= 0 .or. &
                    index(track_path, "..") > 0 .or. track_path(1:1) == "/") then
                    print '(a)', "--track: relativer Dateiname aus Buchstaben, Ziffern und . _ - / nötig"
                    error stop 2
                end if
            case ("--track-select")
                if (track_selection_count == MAX_TRACK_SELECTIONS) then
                    print '(a, i0, a)', "--track-select geht höchstens ", MAX_TRACK_SELECTIONS, "-mal"
                    error stop 2
                end if
                track_selection_count = track_selection_count + 1
                track_ids(track_selection_count) = integer_value("--track-select", 0, huge(0))
                text = text_value("--track-select", len(track_fields))
                call check_track_fields(text)
                track_fields(track_selection_count) = text
            case ("--report-at")
                if (report_count == MAX_REPORTS) then
                    print '(a, i0, a)', "--report-at geht höchstens ", MAX_REPORTS, "-mal"
                    error stop 2
                end if
                report_count = report_count + 1
                report_steps(report_count) = integer_value("--report-at", 1, huge(0))
                report_wishes(report_count) = text_value("--report-at", len(report_wishes))
            case ("--bake-light")
                bake_path = text_value("--bake-light")
            case ("--bake-paths")
                bake_paths = integer_value("--bake-paths", 1, 1000000)
            case ("--bake-scene")
                bake_scene_argument = text_value("--bake-scene")
            case ("--bake-reflections")
                bake_cubes = .true.
                ! Im Backlauf fehlen die Würfel anfangs: Das Setzen der Tabelle schweigt dann.
                reflection_probes_quiet = .true.
            case ("--bake-reflection-paths")
                bake_cube_paths = integer_value("--bake-reflection-paths", 1, 1000000)
            case ("--bake-lightmaps")
                lightmap_directory = text_value("--bake-lightmaps")
            case ("--bake-lightmap-paths")
                lightmap_paths = integer_value("--bake-lightmap-paths", 1, 1000000)
            case ("--bake-lightmap-detail")
                lightmap_detail = integer_value("--bake-lightmap-detail", 1, 16)
            case ("--bake-lamp-light")
                bake_lamp_light = .true.
            case ("--model")
                model_path = text_value("--model")
            case ("--script")
                script_source = text_value("--script")
                script_explicit = .true.
            case ("--mcp")
                ! Der MCP-Server ist ein Skript der Engine ohne Grafik (scripts/mcp_server.fnl).
                mcp_server = .true.
                headless = .true.
                script_source = "scripts/mcp_server.fnl"
                script_explicit = .true.
            case ("--listen")
                ! Der Name ist freigestellt: Was folgt und nicht mit „--“ beginnt, ist er.
                listen_name = "main"
                if (argument_index < command_argument_count()) then
                    call get_command_argument(argument_index + 1, argument)
                    if (argument(1:2) /= "--") listen_name = text_value("--listen")
                end if
                if (.not. listen_value_ok(listen_name)) then
                    print '(a)', "--listen erwartet einen Namen aus Buchstaben, Ziffern, _ und - (höchstens 64 Zeichen)" &
                        // " oder ein Verzeichnis mit / (ohne Anführungszeichen, Rückstrich und ..)"
                    error stop 2
                end if
            case ("--threads")
                requested_threads = integer_value("--threads", 1, 256)
            case ("--size")
                requested_size(1) = integer_value("--size", 16, 16384)
                requested_size(2) = integer_value("--size", 16, 16384)
            case ("--fullscreen")
                start_fullscreen = .true.
            case ("--window-decoration")
                decoration_argument = text_value("--window-decoration")
                if (decoration_argument /= "own" .and. decoration_argument /= "native") then
                    print '(a)', "--window-decoration erwartet own oder native"
                    error stop 2
                end if
            case ("--scene-resolution")
                resolution_given = .true.
                text = text_value("--scene-resolution")
                read (text, *, iostat=status) scene_share
                if (status == 0) then
                    if (scene_share >= real(SCENE_LINES_LEAST, c_float) .and. scene_share <= 16384.0_c_float) then
                        scene_lines = nint(scene_share)
                        scene_share = 1.0_c_float
                    else if (scene_share < SCENE_SHARE_LEAST .or. scene_share > 1.0_c_float) then
                        status = 1
                    else
                        scene_lines = 0
                    end if
                end if
                if (status /= 0) then
                    print '(a)', "--scene-resolution erwartet einen Anteil von 0.25 bis 1 oder eine Höhe in Bildpunkten ab 90"
                    error stop 2
                end if
            case ("--game")
                game_directory = text_value("--game")
            case ("--editor")
                ! Das Projekt ist freigestellt: Was folgt und nicht mit „--“ beginnt, ist es.
                editor_mode = .true.
                if (argument_index < command_argument_count()) then
                    call get_command_argument(argument_index + 1, argument)
                    if (argument(1:2) /= "--") then
                        workspace_argument = text_value("--editor")
                        workspace_option = "--editor"
                    end if
                end if
            case ("--open")
                workspace_argument = text_value("--open")
                workspace_option = "--open"
            case ("--start-scene")
                start_scene_argument = text_value("--start-scene")
                ! Bedingungen verschachtelt: .or. wertet nicht verkürzt aus (ein leerer Text hätte kein erstes Zeichen).
                if (len(start_scene_argument) == 0) then
                    error stop "--start-scene erwartet einen Pfad im Spiel, relativ und ohne .."
                else if (start_scene_argument(1:1) == "/" .or. &
                         index("/" // start_scene_argument // "/", "/../") > 0) then
                    error stop "--start-scene erwartet einen Pfad im Spiel, relativ und ohne .."
                end if
            case ("--watch-assets")
                watch_assets = .true.
            case ("--audio-out")
                audio_path = text_value("--audio-out")
            case ("--audio-buffer")
                audio_buffer_argument = integer_value("--audio-buffer", 32, 4096)
            case ("--time-scale")
                text = text_value("--time-scale")
                read (text, *, iostat=status) time_scale
                if (status == 0) then
                    if (time_scale < TIME_SCALE_MIN .or. time_scale > TIME_SCALE_MAX) status = 1
                end if
                if (status /= 0) then
                    print '(a)', "--time-scale erwartet einen Faktor von 1/256 bis 16, etwa 0.1"
                    error stop 2
                end if
            case ("--pose-time")
                text = text_value("--pose-time")
                read (text, *, iostat=status) pose_time
                if (status /= 0 .or. pose_time < 0.0_c_float) then
                    print '(a)', "--pose-time erwartet eine Zeit in Sekunden ab 0"
                    error stop 2
                end if
            case ("--help")
                call print_help()
                stop
            case ("--version")
                call print_version()
                stop
            case default
                ! Ein Wert ohne Option davor ist das Projekt, wie mit --game.
                if (argument(1:1) /= "-" .and. len(game_directory) == 0) then
                    argument_index = argument_index - 1
                    game_directory = text_value("--game")
                    positional_project = .true.
                else
                    print '(3a)', "Unbekannte Option: ", trim(argument), " (--help nennt alle)"
                    error stop 2
                end if
            end select
            argument_index = argument_index + 1
        end do
        ! Die Projektdatei steht für ihr Verzeichnis (fen <…/project.game>, fen --editor <…/project.game>): eine Stelle
        ! für Kommandozeile, Starter und Dateimanager. Andere Dateien scheitern wie bisher als Verzeichnis ohne Projekt.
        if (positional_project) game_directory = project_folder_of(game_directory)
        if (workspace_option == "--editor") workspace_argument = project_folder_of(workspace_argument)
        ! fen <projekt> --editor öffnet das Projekt im Editor wie fen --editor <projekt> (godot -e <pfad>).
        if (editor_mode .and. positional_project .and. len(workspace_argument) == 0) then
            workspace_argument = game_directory
            workspace_option = "--editor"
            game_directory = ""
        end if

        if (len(load_log_path) > 0) then
            if (load_log_path == frame_log_path) error stop "--load-log und --frame-log brauchen verschiedene Dateien"
        end if

        if (headless .and. (len(screenshot_path) > 0 .or. len(internal_path) > 0)) then
            print '(a)', "--screenshot geht nicht mit --headless: Ohne Grafik entsteht kein Bild."
            error stop 2
        end if
        ! Ein Foto nach dem Ende des Laufs entstünde nie: lieber gleich sagen als still nichts schreiben.
        if (max_frames > 0 .and. shot_count > 0) then
            if (maxval(shot_frames(:shot_count)) > max_frames) then
                print '(a, i0, a, i0, a)', "--screenshot-at ", maxval(shot_frames(:shot_count)), ": Der Lauf endet nach ", &
                    max_frames, " Schritten (--frames), das Bild entstünde nie."
                error stop 2
            end if
        end if
        ! Den Abzug schreibt die Skriptschicht der Entwicklung; ein Paket hat sie nicht.
        if (report_count > 0 .and. .not. dev_mode) then
            print '(a)', "--report-at gibt es nur im Entwicklungsmodus (ohne --release); es entsteht kein Abzug."
            report_count = 0
        end if
        if (track_selection_count > 0 .and. len(track_path) == 0) then
            print '(a)', "--track-select braucht --track"
            error stop 2
        end if
        if (len(track_path) > 0 .and. len(model_path) > 0) then
            print '(a)', "--track braucht ein Skript"
            error stop 2
        end if
        if (mcp_server .and. .not. dev_mode) then
            print '(a)', "--mcp gibt es nur im Entwicklungsmodus (ohne --release): Der Server steuert Programme über den Befehlskanal."
            error stop 2
        end if
        if (editor_mode .and. (len(game_directory) > 0 .or. len(model_path) > 0 .or. mcp_server)) then
            print '(a)', "--editor startet den Editor selbst und läuft ohne --game, --model und --mcp."
            error stop 2
        end if
        if (mcp_server .and. (len(game_directory) > 0 .or. len(model_path) > 0)) then
            print '(a)', "--mcp ist der Server selbst und läuft ohne --game und --model; Spiele startet sein Werkzeug launch."
            error stop 2
        end if
        ! Der Kanal gehört zur Entwicklung (dieselbe Macht wie die REPL); ein Paket lauscht nie.
        if (len(listen_name) > 0 .and. .not. dev_mode) then
            print '(a)', "--listen gibt es nur im Entwicklungsmodus (ohne --release); dieser Lauf lauscht nicht."
            listen_name = ""
        end if
        if (len(listen_name) > 0 .and. len(model_path) > 0) then
            print '(a)', "--listen braucht ein Skript; der Modell-Betrachter (--model) lauscht nicht."
            listen_name = ""
        end if
        if (headless .and. shot_count > 0) then
            print '(a)', "--screenshot-at geht nicht mit --headless: Ohne Grafik entsteht kein Bild."
            error stop 2
        end if

        ! Mit FEN_ROOT gelten die Pfade der Kommandozeile im ursprünglichen
        ! Arbeitsverzeichnis; danach wechselt das Programm in die Engine-Wurzel und bestimmt die Schreibwurzel.
        call enter_roots()

        ! --bake-scene ohne --script nimmt den Backeinstieg der Engine; ein gleichnamiges scripts/bake_light.fnl des
        ! Projekts verdrängt ihn nicht.
        if (len(bake_scene_argument) > 0 .and. .not. script_explicit) then
            script_source = "scripts/bake_light.fnl"
            script_explicit = .true.
            bake_script = .true.
        end if

        ! Ein Spiel bringt Titel und Startskript in seiner Projektdatei mit; seine Skripte und Assets liegen in seinem
        ! Verzeichnis, und --script meint dann eine Datei dort.
        if (len(game_directory) > 0) then
            do while (len(game_directory) > 1 .and. game_directory(len(game_directory):) == "/")
                game_directory = game_directory(:len(game_directory) - 1)
            end do
            if (.not. read_project(game_directory, settings)) then
                print '(5a)', "--game: ", game_directory, "/", PROJECT_FILE, " fehlt oder ist nicht lesbar"
                error stop 2
            end if
            if (resolution_given) settings%scene_pixels = 0
            call set_game_root(game_directory)
            if (len(script_source) == 0) script_source = settings%script
            ! Ein ausdrückliches --script unter scripts/, das im Projekt fehlt, nimmt die Datei der Engine (wie asset_path):
            ! So läuft ein Drehbuch der Engine gegen jedes Projekt. Das Projekt geht vor.
            script_in_game = .false.
            script_in_engine = .false.
            if (bake_script) then
                script_in_engine = .true.
            else if (script_explicit .and. len(script_source) > 0) then
                inquire (file=game_directory // "/" // script_source, exist=script_in_game)
                ! Nur Drehbücher unter scripts/ der Engine, ohne Weg nach oben (sonst nähme es Dateien anderer Projekte).
                if (.not. script_in_game .and. index(script_source, "scripts/") == 1 .and. &
                    index(script_source, "..") == 0) inquire (file=script_source, exist=script_in_engine)
            end if
            if (script_in_engine) then
                script_from_engine = .true.
            else
                script_source = game_directory // "/" // script_source
            end if
        else if (len(script_source) == 0) then
            script_source = settings%script
        end if

        ! Der Editor hat keine Projektdatei: Seine Einstellungen stehen hier, ein geöffnetes Projekt ist sein
        ! Arbeitsbereich (wie --open).
        if (editor_mode) then
            settings%title = "Fen Editor"
            settings%width = 1280
            settings%height = 720
            settings%redraw = 1
            settings%own_frame = .true.
            settings%dev_keys = dev_key_rule("ctrl+shift")
            settings%background_fps = EDITOR_BACKGROUND_FPS
            if (.not. script_explicit) script_source = "scripts/editor.fnl"
        end if

        ! Ein ausdrücklich geöffnetes Projekt ist der Arbeitsbereich der Werkzeuge; Assets und Verzeichnislisten
        ! suchen zuerst dort, dann im Projekt, dann in der Engine. Ohne --open gilt nur Projekt und Engine.
        ! Die Startszene aus --start-scene gilt vor der aus project.game (nur, was Skripte über project-setting lesen).
        if (len(start_scene_argument) > 0) call set_start_scene_override(start_scene_argument)
        if (len(decoration_argument) > 0) settings%own_frame = decoration_argument == "own"

        if (len(workspace_argument) > 0) then
            if (.not. open_workspace(workspace_argument, workspace_error)) then
                print '(3a)', trim(workspace_option), ": ", workspace_error
                error stop 2
            end if
        end if

        if (all(requested_size > 0)) then
            settings%width = requested_size(1)
            settings%height = requested_size(2)
        end if

        ! build.sh legt die kompilierte Fassung unter gleichem Namen in build/scripts/ ab, die eines Spiels unter
        ! build/<Verzeichnis des Spiels>/scripts/.
        name_start = index(script_source, "/", back=.true.) + 1
        name_end = index(script_source, ".fnl", back=.true.) - 1
        if (name_end < name_start) then
            print '(a)', "--script erwartet eine Datei mit der Endung .fnl"
            error stop 2
        end if
        if (len(game_directory) > 0 .and. .not. script_from_engine) then
            script_compiled = "build/" // game_directory // "/scripts/" // script_source(name_start:name_end) // ".lua"
        else
            script_compiled = "build/scripts/" // script_source(name_start:name_end) // ".lua"
        end if
    end subroutine read_arguments

    ! Ein Pfad, der auf die Projektdatei (project.game, kein Verzeichnis) zeigt, steht für deren Verzeichnis; jeder
    ! andere Pfad bleibt, wie er ist.
    function project_folder_of(path) result(folder)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: folder

        integer :: slash
        logical :: directory

        folder = path
        slash = index(path, "/", back=.true.)
        if (path(slash + 1:) /= PROJECT_FILE) return
        inquire (file=path // "/.", exist=directory)
        if (directory) return
        if (slash == 0) then
            folder = "."
        else if (slash == 1) then
            folder = "/"
        else
            folder = path(:slash - 1)
        end if
    end function project_folder_of

    ! fen package <projekt> [ziel] [Packer-Argumente]: ersetzt sich durch den Packer der Engine-Wurzel (FEN_ROOT, sonst
    ! das Arbeitsverzeichnis wie im Checkout) und gibt ihm dieses Programm als --program; die Pfade gelten im
    ! Arbeitsverzeichnis des Aufrufs. Kehrt nicht zurück.
    subroutine run_packer()
        character(len=:), allocatable :: root, packer, program, arguments, error
        character(len=4096) :: argument
        integer :: i, length, status
        logical :: found

        call get_environment_variable("FEN_ROOT", length=length, status=status)
        if (status == 0 .and. length > 0) then
            allocate (character(len=length) :: root)
            call get_environment_variable("FEN_ROOT", root)
        else
            root = "."
        end if
        packer = root // "/tools/package.sh"
        inquire (file=packer, exist=found)
        if (.not. found) then
            print '(3a)', "fen package: ", packer, " fehlt (packen geht im Checkout und in einer Installation)"
            error stop 2
        end if
        call process_own_program(program, error)
        if (len(program) == 0) then
            print '(2a)', "fen package: ", error
            error stop 2
        end if
        arguments = "--program" // achar(10) // program
        do i = 2, command_argument_count()
            call get_command_argument(i, argument, length, status)
            ! Verschachtelt: Bei einem zu langen Argument ist length größer als der Puffer.
            if (status == 0) then
                if (index(argument(:length), achar(10)) > 0) status = 1
            end if
            if (status /= 0) then
                print '(a, i0, a)', "fen package: Argument ", i, " ist zu lang oder enthält einen Zeilenumbruch"
                error stop 2
            end if
            arguments = arguments // achar(10) // argument(:length)
        end do
        call process_replace(packer, arguments, error)
        print '(2a)', "fen package: ", error
        error stop 2
    end subroutine run_packer

    ! --help: die Tabelle der Optionen, dazu, was sich im Entwicklungsmodus mit Tasten tun lässt.
    subroutine print_help()
        integer :: i

        print '(a)', "Aufruf: ./run.sh [-- Optionen]   oder   fen [Optionen] [projekt]"
        print '(a)', "        fen package projekt [ziel] [--program datei]"
        print '(a)', "          packt ein Projekt (tools/package.sh der Engine-Wurzel); ein Projektordner package: fen ./package"
        do i = 1, size(HELP)
            print '(2a)', "  ", trim(HELP(i))
        end do
        print '(a)', "Im Entwicklungsmodus (ohne --release): F1 Konsole, F3 Zeiten des Bildes, F4 Debug-Ansichten (Körper,"
        print '(a)', "  Wegfindung, Zonen, Licht), F5 Skript neu laden, F6 Assets neu exportieren und laden."
        print '(a)', "  Zeit zum Hinsehen: F8 Pause, F9 ein Schritt weiter, F7 langsamer, F10 schneller, F11 einfache Zeit,"
        print '(a)', "  F2 freie Kamera (W A S D, Q und E, Umschalt, Maus); sie fliegt auch in der Pause."
        print '(a)', "  Merktaste Umschalt+F8: Foto, Abzug der Welt und der Bildmitte, Kamera und Zeiten nach build/reports/<Schritt>/;"
        print '(a)', "  eine Notiz dazu in der Konsole: (note ""Tür schwingt falsch"")."
        print '(a)', "Ohne Fenster und Ton: SDL_VIDEODRIVER=offscreen SDL_AUDIODRIVER=dummy FEN_UNATTENDED=1 davor."
    end subroutine print_help

    ! Druckt Name und Fassung; eine Installation nennt dazu Commit und Profil aus build/version unter FEN_ROOT
    ! (geschrieben von build.sh install). Läuft vor enter_roots, darum über die Variable statt des Arbeitsverzeichnisses.
    subroutine print_version()
        character(len=:), allocatable :: root
        character(len=256) :: line
        integer :: length, status, unit

        call get_environment_variable("FEN_ROOT", length=length, status=status)
        if (status /= 0 .or. length == 0) then
            print '(a)', "fen " // FEN_VERSION
            return
        end if
        allocate(character(len=length) :: root)
        call get_environment_variable("FEN_ROOT", root)
        line = ""
        open (newunit=unit, file=root // "/build/version", action="read", status="old", iostat=status)
        if (status == 0) then
            read (unit, '(a)', iostat=status) line
            close (unit)
        end if
        if (len_trim(line) == 0) then
            print '(a)', "fen " // FEN_VERSION
        else
            print '(a)', "fen " // FEN_VERSION // " (" // trim(line) // ")"
        end if
    end subroutine print_version

    ! Liest den Wert hinter der Option an der Stelle argument_index als ganze Zahl im Bereich lowest..highest.
    function integer_value(option, lowest, highest) result(value)
        character(len=*), intent(in) :: option
        integer, intent(in) :: lowest, highest
        integer :: value

        character(len=64) :: argument
        integer :: status

        argument_index = argument_index + 1
        call get_command_argument(argument_index, argument)
        read (argument, *, iostat=status) value
        if (status /= 0 .or. value < lowest .or. value > highest) then
            print '(2a, i0, a, i0)', option, " erwartet eine ganze Zahl von ", lowest, " bis ", highest
            error stop 2
        end if
    end function integer_value

    ! Liest den Wert hinter der Option an der Stelle argument_index als Text.
    ! limit: Länge des Felds, in das der Wert kommt. Ein längerer Wert ist ein Fehler, statt still abgeschnitten zu
    ! werden (ein Foto landete sonst unter einem anderen, gekürzten Pfad).
    subroutine read_shot_at(option, internal)
        character(len=*), intent(in) :: option
        logical, intent(in) :: internal
        if (shot_count == MAX_SHOTS) then
            print '(2a,i0,a)', option, " geht höchstens ", MAX_SHOTS, "-mal"
            error stop 2
        end if
        shot_count = shot_count + 1
        internal_shot(shot_count) = internal
        shot_frames(shot_count) = integer_value(option, 1, huge(0))
        shot_paths(shot_count) = text_value(option, len(shot_paths))
    end subroutine read_shot_at

    function text_value(option, limit) result(value)
        character(len=*), intent(in) :: option
        integer, intent(in), optional :: limit
        character(len=:), allocatable :: value

        character(len=:), allocatable :: argument
        integer :: argument_length, argument_status

        argument_index = argument_index + 1
        call get_command_argument(argument_index, length=argument_length, status=argument_status)
        if (argument_status /= 0) argument_length = 0
        allocate(character(len=argument_length) :: argument)
        call get_command_argument(argument_index, argument, status=argument_status)
        value = trim(argument)
        if (len(value) == 0) then
            print '(2a)', option, " erwartet einen Wert"
            error stop 2
        end if
        if (present(limit)) then
            if (len(value) > limit) then
                print '(2a, i0, a)', option, ": höchstens ", limit, " Zeichen"
                error stop 2
            end if
        end if
    end function text_value

end program fen
