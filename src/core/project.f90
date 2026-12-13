! Das Spiel, das gerade läuft: ein Verzeichnis mit Skripten, Assets und einer Projektdatei project.game.
! Ohne Spiel (die Prüfskripte und Beispiele der Engine) gelten alle Pfade relativ zum Verzeichnis der Engine.
! Dazu der Arbeitsbereich der Werkzeuge: ein zweites Projektverzeichnis, das --open beziehungsweise
! open-workspace öffnet; seine Pfade werden vor denen des Spiels und der Engine gesucht.
module project
    use, intrinsic :: iso_c_binding, only: c_char, c_ptr, c_null_char, c_associated, c_long, c_size_t, c_int
    use :: diffuse_models, only: diffuse_model_code, diffuse_model_name, DIFFUSE_DEFAULT
    use :: pixel_canvas, only: pixel_size_allowed
    use :: edge_filters, only: edge_filter_code, edge_filter_name, EDGE_DEFAULT
    use :: multisampling, only: multisampling_allowed, MULTISAMPLING_DEFAULT
    use :: threads, only: mutex
    implicit none
    private

    public :: game_project, read_project, set_game_root, asset_path, game_directory, save_directory, project_value
    public :: project_default, background_fps_default
    public :: set_workspace_root, workspace_directory, set_start_scene_override, pin_asset_generation
    public :: dev_key_rule, project_file_path, project_file_exists
    public :: asset_dependency_path, find_dependency_path, share_dependency_paths, asset_source_directory, is_symbolic_link
    public :: canonical_directory, choose_write_root, enter_engine_root, engine_root_directory, write_root_directory
    public :: fennel_cache_directory, generated_assets_directory, set_environment, unset_environment
    public :: normalized_absolute, switch_on, write_root_rest

    ! Die Projektdatei heißt project.game.
    character(len=*), parameter, public :: PROJECT_FILE = "project.game"

    type :: game_project
        character(len=:), allocatable :: title     ! Titel des Fensters
        character(len=:), allocatable :: script    ! Startskript relativ zum Verzeichnis des Spiels
        character(len=:), allocatable :: convert   ! Kompiliertes Rezept für CLI und Erststartkennung
        ! Diffusmodell der Welt vor dem ersten Bild (diffuse = lambert …, Namen in diffuse_models.f90); leer: Vorgabe
        character(len=:), allocatable :: diffuse
        ! Kantenfilter des fertigen Bildes vor dem ersten Bild (edge_filter = smaa, fxaa, off; edge_filters.f90);
        ! leer: Vorgabe SMAA (FXAA mit edge_filter = fxaa)
        character(len=:), allocatable :: edge_filter
        ! Mehrfachabtastung des Szenendurchgangs vor dem ersten Bild (multisampling = 2 oder 4; multisampling.f90);
        ! -1: keine Angabe (Vorgabe aus)
        integer :: multisampling = -1
        ! Kontrastadaptives Nachschärfen des fertigen Bildes vor dem ersten Bild (sharpening = 0 bis 1; cas.frag);
        ! negativ: keine Angabe (Vorgabe aus)
        real :: sharpening = -1.0
        ! Barrierefreiheit: Faktor der Textgröße der Oberfläche (ui-text-scale = 1.25; 0,5 bis 4); negativ: keine
        ! Angabe. Farbfilter bei Farbsehschwäche (color-vision = deuteranopia [correct|simulate] [Stärke] [scene]):
        ! Art 1 bis 3 (0: keine Angabe), Weg 0 Korrektur/1 Simulation, Stärke 0 bis 1, scene: Oberfläche bleibt.
        real :: ui_text_scale = -1.0
        integer :: color_vision = 0, color_vision_mode = 0
        real :: color_vision_strength = 1.0
        logical :: color_vision_ui = .true.
        logical :: color_vision_given = .false.
        ! Szenenangaben (Entitäten mit Komponenten); die Engine liest sie nur und reicht sie an Skripte weiter
        ! (project_value, Skript-API project-setting), ohne sie selbst zu deuten. Leer: nicht angegeben.
        character(len=:), allocatable :: start_scene        ! start-scene: Szenendatei, mit der das Spiel beginnt
        character(len=:), allocatable :: scenes             ! scenes: Verzeichnisse mit Szenendateien, durch Leerzeichen getrennt
        ! Exportangaben sind Text für Werkzeuge; erst der Packer prüft ihre Werte.
        character(len=:), allocatable :: export_path, export_target, export_form, export_fennel
        integer :: width = 1280                    ! Größe des Fensters beim Start und der Bildschirmfotos
        integer :: height = 720
        integer :: pixels_per_unit = 16
        integer :: scene_pixels(2) = 0
        ! high-density = true zeichnet in den Bildpunkten des Fensters (SDL_WINDOW_HIGH_PIXEL_DENSITY) statt in
        ! seinen logischen Einheiten. Ohne den Schlüssel: logische Einheiten.
        logical :: high_density = .false.
        ! window-decoration = own: Fenster ohne Rahmen des Systems, die Leiste zeichnet das Skript (Trefferzonen:
        ! window_frame.f90); native (Vorgabe) lässt den Rahmen des Systems. Ohne den Schlüssel: Rahmen des Systems.
        logical :: own_frame = .false.
        ! max-fps = n: Obergrenze der Bilder je Sekunde (0 aus); background-fps = n: Bilder je Sekunde, solange das
        ! Fenster die Eingabe verloren hat (0 unverändert). -1: nicht angegeben.
        integer :: max_fps = -1
        integer :: background_fps = -1
        ! redraw = always (Vorgabe, jedes Bild) oder on-demand (nur bei Änderung). -1: nicht angegeben, 0: always,
        ! 1: on-demand.
        integer :: redraw = -1
        ! audio-buffer = n: gewünschte Puffergröße des Audiogeräts in Abtastwerten (32 bis 4096). 0: keine
        ! Angabe, dann setzt die Engine keinen Hinweis und SDL wählt selbst.
        integer :: audio_buffer = 0
        ! dev-keys = on (Vorgabe), off, none (genau ohne Umschalter) oder eine Kombination wie ctrl+shift: wann F1
        ! (Konsole), F2 (freie Kamera) und F7 bis F11 (Zeit) der Engine gehören. -2: keine Angabe, jede Kombination
        ! wirkt; -1: aus; 0 bis 15: genau diese Umschalter (1 ctrl, 2 shift, 4 alt, 8 gui).
        integer :: dev_keys = -2
    end type game_project

    ! Regeln für dev-keys: -2 jede Kombination, -1 aus, 0 bis 15 genau diese Umschalter, -3 ungültig.
    integer, parameter, public :: DEV_KEYS_ANY = -2, DEV_KEYS_OFF = -1, DEV_KEYS_INVALID = -3

    ! Vorgaben der Projektdatei, die read_project ohne Zeile setzt (auch project_default meldet sie von hier).
    character(len=*), parameter :: DEFAULT_TITLE = "Fortran Game Engine"
    character(len=*), parameter :: DEFAULT_SCRIPT = "scripts/main.fnl"
    ! Vorgabe von background-fps für Anwendungen unter applications/ (Spiele: 0). Dieselbe Regel gilt beim Start
    ! (app/main.f90) und im Einstellungsformular (project_default), deshalb steht sie hier an einer Stelle.
    integer, parameter, public :: APPLICATION_BACKGROUND_FPS = 10

    ! Verzeichnis des Spiels ohne Schrägstrich am Ende; leer, wenn kein Spiel läuft.
    character(len=:), allocatable :: root

    ! Projektwurzel der Werkzeuge ohne Schrägstrich am Ende (--open und open-workspace); leer, wenn keine
    ! geöffnet ist. Sie gehört zum Prozess: F5 und Weltleeren lassen sie stehen.
    character(len=:), allocatable :: workspace_root

    ! Die Umwandlergeneration, die dieser Lauf mit gemeinsamer Sperre hält (absoluter Pfad), und der Assetverweis
    ! des Spiels, an ihrer Stelle; leer: keine, asset_path nimmt die Pfade wie sie sind. pinned_link steht so, wie das
    ! Spielverzeichnis genannt ist (bei --game auch relativ), pinned_link_abs als aufgelöster absoluter Pfad: Nur so
    ! trifft die Festlegung auch absolute Skriptpfade.
    character(len=:), allocatable :: pinned_generation, pinned_link, pinned_link_abs

    ! Drei Wurzeln. Engine-Wurzel R (FEN_ROOT, absolut; leer ohne die Variable: das Arbeitsverzeichnis), Projektwurzel
    ! (root oben) und Schreibwurzel W: Sie ersetzt für alles, was ein Lauf schreibt, das Verzeichnis build/
    ! (Spielstände, --listen, Abzüge ohne Pfad, Fotos aus Skripten, Verläufe, Erststart-Assets, mods/). Leer heißt
    ! build/ relativ zum Arbeitsverzeichnis: so ohne FEN_ROOT und FEN_WRITE_DIR und für Projekte unter R in einem
    ! Checkout. choose_write_root bestimmt sie an dieser einen Stelle; fennel_cache_directory ist der Cache der Engine
    ! (leer: build/fennel-cache, in einer Installation ~/.cache/fen/fennel-cache).
    character(len=*), parameter :: ENGINE_FOLDER = "fen"
    character(len=:), allocatable :: engine_root_path, write_root, cache_root

    ! gfortran legt die Länge jedes Funktionsergebnisses mit deferred-length character an der Aufrufstelle statisch an
    ! (slen.N): Zwei Threads an derselben Stelle überschreiben sich die Länge und kopieren zu viel (Heap-Beschädigung).
    ! Hauptprogramm und Vorladethread lösen Pfade gleichzeitig auf (Bildquellen, glTF-Bilder);
    ! die Sperre hält die Rechnung von asset_dependency_path auf einem Thread. Angelegt mit dem Vorladethread.
    type(mutex), save :: path_lock

    interface
        function c_chdir(path) bind(C, name="chdir") result(status)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function
        function c_setenv(name, value, overwrite) bind(C, name="setenv") result(status)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value, intent(in) :: overwrite
            integer(c_int) :: status
        end function
        function c_unsetenv(name) bind(C, name="unsetenv") result(status)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int) :: status
        end function
        function c_access(path, mode) bind(C, name="access") result(status)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value, intent(in) :: mode
            integer(c_int) :: status
        end function
        function c_realpath(path, buffer) bind(C, name="realpath") result(address)
            import :: c_char, c_ptr
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(out) :: buffer(*)
            type(c_ptr) :: address
        end function
        function c_readlink(path, buffer, capacity) bind(C, name="readlink") result(count)
            import :: c_char, c_long, c_size_t
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(out) :: buffer(*)
            integer(c_size_t), value, intent(in) :: capacity
            integer(c_long) :: count
        end function
    end interface

    ! Die Szenenangaben des Projekts, das read_project zuletzt gelesen hat (für project_value); sonst leer.
    character(len=:), allocatable :: given_start_scene, given_scenes
    character(len=:), allocatable :: given_export_path, given_export_target, given_export_form, given_export_fennel

    ! --start-scene nennt für diesen Lauf eine andere Startszene als project.game („Diese Szene spielen“ im Editor);
    ! leer: keine Angabe, project_value liefert dann den Wert der Projektdatei.
    character(len=:), allocatable :: start_scene_override

contains

    ! Die Projektdatei im Verzeichnis: immer project.game, auch wenn sie fehlt (der Aufrufer meldet das Fehlen).
    function project_file_path(directory) result(path)
        character(len=*), intent(in) :: directory
        character(len=:), allocatable :: path

        path = directory // "/" // PROJECT_FILE
    end function project_file_path

    ! Ob das Verzeichnis eine Projektdatei hat (project.game).
    function project_file_exists(directory) result(exists)
        character(len=*), intent(in) :: directory
        logical :: exists

        inquire (file=directory // "/" // PROJECT_FILE, exist=exists)
    end function project_file_exists

    ! Liest directory/project.game: Zeilen der Form "schlüssel = wert"; Leerzeilen und Zeilen mit # zählen nicht.
    ! Bekannt sind title, script, convert, width, height, high-density, window-decoration, max-fps, background-fps, redraw, diffuse, edge_filter,
    ! multisampling, sharpening, ui-text-scale, color-vision, audio-buffer, die Szenenangaben start-scene und scenes sowie die vier Exportangaben;
    ! Fehlendes bekommt eine Vorgabe.
    function read_project(directory, settings) result(ok)
        character(len=*), intent(in) :: directory
        type(game_project), intent(out) :: settings
        logical :: ok

        character(len=1024) :: line
        character(len=:), allocatable :: key, value, file_path
        integer :: unit, status, split, number, number_status
        real :: amount
        integer :: extent(2)
        logical :: script_given

        script_given = .false.
        settings%convert = ""
        settings%diffuse = ""
        settings%edge_filter = ""
        settings%start_scene = ""
        settings%scenes = ""
        settings%export_path = ""
        settings%export_target = ""
        settings%export_form = ""
        settings%export_fennel = ""
        given_export_path = ""
        given_export_target = ""
        given_export_form = ""
        given_export_fennel = ""
        settings%title = DEFAULT_TITLE
        settings%script = DEFAULT_SCRIPT
        file_path = project_file_path(directory)
        open (newunit=unit, file=file_path, status="old", action="read", iostat=status)
        ok = status == 0
        if (.not. ok) return
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            line = adjustl(line)
            split = index(line, "=")
            if (len_trim(line) == 0 .or. line(1:1) == "#" .or. split < 2) cycle
            key = trim(adjustl(line(:split - 1)))
            value = trim(adjustl(line(split + 1:)))
            select case (key)
            case ("title")
                settings%title = value
            case ("script")
                script_given = .true.
                settings%script = value
            case ("convert")
                settings%convert = value
            case ("width")
                read (value, *, iostat=number_status) number
                if (number_status == 0 .and. number >= 320 .and. number <= 7680) settings%width = number
            case ("height")
                read (value, *, iostat=number_status) number
                if (number_status == 0 .and. number >= 200 .and. number <= 4320) settings%height = number
            case ("scene-pixels")
                extent = parse_pixel_size(value)
                if (pixel_size_allowed(extent)) settings%scene_pixels = extent
            case ("pixels-per-unit")
                if (len(value) == 0 .or. verify(value, "0123456789") /= 0) cycle
                read (value, *, iostat=number_status) number
                if (number_status == 0) then
                    if (number > 0) settings%pixels_per_unit = number
                end if
            case ("high-density")
                select case (value)
                case ("true", "yes", "1")
                    settings%high_density = .true.
                case ("false", "no", "0")
                    settings%high_density = .false.
                end select
            case ("window-decoration")
                select case (value)
                case ("own")
                    settings%own_frame = .true.
                case ("native")
                    settings%own_frame = .false.
                case default
                    print '(4a)', file_path, ": window-decoration erwartet own oder native, nicht '", &
                        value, "'"
                end select
            case ("max-fps", "background-fps")
                read (value, *, iostat=number_status) number
                if (number_status == 0 .and. number >= 0 .and. number <= 1000) then
                    if (key == "max-fps") then
                        settings%max_fps = number
                    else
                        settings%background_fps = number
                    end if
                else
                    ! Sechs Ausgaben (Verzeichnis, Zwischentexte, Schlüssel, Wert): Mit '(5a)' begänne gfortran für den
                    ! letzten Teil eine neue Zeile, die Meldung zerfiele also.
                    print '(6a)', file_path, ": ", key, " erwartet eine Zahl von 0 bis 1000, nicht '", &
                        value, "'"
                end if
            case ("redraw")
                select case (value)
                case ("always")
                    settings%redraw = 0
                case ("on-demand")
                    settings%redraw = 1
                case default
                    print '(4a)', file_path, ": redraw erwartet always oder on-demand, nicht '", &
                        value, "'"
                end select
            case ("audio-buffer")
                read (value, *, iostat=number_status) number
                if (number_status == 0 .and. number >= 32 .and. number <= 4096) then
                    settings%audio_buffer = number
                else
                    print '(4a)', file_path, &
                        ": audio-buffer erwartet eine Zahl von 32 bis 4096, nicht '", value, "'"
                end if
            case ("dev-keys")
                settings%dev_keys = dev_key_rule(value)
                if (settings%dev_keys == DEV_KEYS_INVALID) then
                    settings%dev_keys = DEV_KEYS_ANY
                    print '(4a)', file_path, &
                        ": dev-keys erwartet on, off, none oder Umschalter wie ctrl+shift, nicht '", value, "'"
                end if
            case ("diffuse")
                if (diffuse_model_code(value) >= 0) then
                    settings%diffuse = value
                else
                    print '(4a)', file_path, ": unbekanntes Diffusmodell '", value, &
                        "' (lambert, burley, burley-renormalized, oren-nayar, chan, hammon)"
                end if
            case ("edge_filter")
                if (edge_filter_code(value) >= 0) then
                    settings%edge_filter = value
                else
                    print '(4a)', file_path, ": unbekannter Kantenfilter '", value, "' (smaa, fxaa, off)"
                end if
            case ("multisampling")
                read (value, *, iostat=number_status) number
                if (number_status == 0) then
                    if (multisampling_allowed(number)) settings%multisampling = number
                end if
                if (settings%multisampling < 0) print '(4a)', file_path, &
                    ": unbekannte Zahl der Abtastungen '", value, "' (1, 2 oder 4)"
            case ("sharpening")
                read (value, *, iostat=number_status) amount
                if (number_status == 0 .and. amount >= 0.0 .and. amount <= 1.0) then
                    settings%sharpening = amount
                else
                    print '(4a)', file_path, &
                        ": sharpening erwartet eine Zahl von 0 bis 1, nicht '", value, "'"
                end if
            case ("ui-text-scale")
                ! Nur eine Zahl: Ein Listenlesen nähme "/" oder "," ohne Fehler hin und ließe amount stehen.
                number_status = 1
                if (len(value) > 0) then
                    if (verify(value, "0123456789.") == 0) read (value, *, iostat=number_status) amount
                end if
                if (number_status == 0 .and. amount >= 0.5 .and. amount <= 4.0) then
                    settings%ui_text_scale = amount
                else
                    print '(4a)', file_path, &
                        ": ui-text-scale erwartet eine Zahl von 0.5 bis 4, nicht '", value, "'"
                end if
            case ("color-vision")
                if (.not. parse_color_vision(value, settings)) print '(4a)', file_path, &
                    ": color-vision erwartet protanopia, deuteranopia oder tritanopia, dazu wahlweise correct oder ", &
                    "simulate, eine Stärke von 0 bis 1 und scene, nicht '" // value // "'"
            case ("start-scene")
                settings%start_scene = value
            case ("scenes")
                settings%scenes = value
            case ("export-path")
                settings%export_path = value
            case ("export-target")
                settings%export_target = value
            case ("export-form")
                settings%export_form = value
            case ("export-fennel")
                settings%export_fennel = value
            case default
                print '(4a)', file_path, ": unbekannter Schlüssel '", key, "'"
            end select
        end do
        close (unit)
        given_start_scene = settings%start_scene
        given_scenes = settings%scenes
        given_export_path = settings%export_path
        given_export_target = settings%export_target
        given_export_form = settings%export_form
        given_export_fennel = settings%export_fennel
        ! Ein reiner Rezeptprüfstein hat noch kein Spielskript; nach Einrichtung zeigt ihn die Engine neutral an.
        if (.not.script_given.and.len(settings%convert)>0) settings%script = ""
    end function read_project

    ! Zeile color-vision: genau eine Art (protanopia, deuteranopia, tritanopia, none), wahlweise ein Weg
    ! (correct, Vorgabe, oder simulate), eine Stärke von 0 bis 1 (Vorgabe 1) und scene (Oberfläche bleibt
    ! ungefiltert), in beliebiger Folge. Falsch bei anderem: Dann gilt keine Angabe.
    function parse_color_vision(value, settings) result(ok)
        character(len=*), intent(in) :: value
        type(game_project), intent(inout) :: settings
        logical :: ok
        character(len=:), allocatable :: rest, word
        integer :: kind, mode, cut, status
        real :: strength
        logical :: ui, kind_given

        ok = .false.
        kind = 0
        mode = 0
        strength = 1.0
        ui = .true.
        kind_given = .false.
        rest = trim(adjustl(value))
        do while (len(rest) > 0)
            cut = index(rest, " ")
            if (cut == 0) cut = len(rest) + 1
            word = rest(:cut - 1)
            rest = trim(adjustl(rest(min(cut, len(rest) + 1):)))
            select case (word)
            case ("none", "protanopia", "deuteranopia", "tritanopia")
                if (kind_given) return
                kind_given = .true.
                kind = merge(0, merge(1, merge(2, 3, word == "deuteranopia"), word == "protanopia"), word == "none")
            case ("correct")
                mode = 0
            case ("simulate")
                mode = 1
            case ("scene")
                ui = .false.
            case default
                if (len(word) == 0) return
                if (verify(word, "0123456789.") /= 0) return
                read (word, *, iostat=status) strength
                if (status /= 0) return
                if (.not. (strength >= 0.0 .and. strength <= 1.0)) return
            end select
        end do
        if (.not. kind_given) return
        settings%color_vision = kind
        settings%color_vision_mode = mode
        settings%color_vision_strength = strength
        settings%color_vision_ui = ui
        settings%color_vision_given = .true.
        ok = .true.
    end function parse_color_vision

    pure function parse_pixel_size(value) result(extent)
        character(len=*), intent(in) :: value
        integer :: extent(2), status
        character(len=:), allocatable :: fields
        character(len=1) :: last
        extent = 0
        if (verify(value,"0123456789 "//achar(9)) /= 0) return
        ! Die Endmarke prüft, dass genau zwei Zahlen angegeben sind.
        fields = value // " X"
        read(fields, *, iostat=status) extent, last
        if (status /= 0) then
            extent = 0
        else if (last /= "X") then
            extent = 0
        end if
    end function

    ! Eine Szenen- oder Exportangabe der Projektdatei als Text; leer, wenn das
    ! Projekt sie nicht nennt (oder keines gelesen wurde) und für jeden anderen Namen.
    function project_value(name) result(value)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: value

        value = ""
        select case (name)
        case ("start-scene")
            if (allocated(given_start_scene)) value = given_start_scene
            if (allocated(start_scene_override)) then
                if (len(start_scene_override) > 0) value = start_scene_override
            end if
        case ("scenes")
            if (allocated(given_scenes)) value = given_scenes
        case ("export-path")
            if (allocated(given_export_path)) value = given_export_path
        case ("export-target")
            if (allocated(given_export_target)) value = given_export_target
        case ("export-form")
            if (allocated(given_export_form)) value = given_export_form
        case ("export-fennel")
            if (allocated(given_export_fennel)) value = given_export_fennel
        end select
    end function project_value

    ! Liegt das Projektverzeichnis unmittelbar unter einem Verzeichnis applications? (gilt auch im Paket)
    function in_applications(directory) result(yes)
        character(len=*), intent(in) :: directory
        logical :: yes

        integer :: last, before, start

        yes = .false.
        last = len_trim(directory)
        if (last == 0) return
        before = index(directory(:last), "/", back=.true.)
        if (before <= 1) return
        start = index(directory(:before - 1), "/", back=.true.)
        yes = directory(start + 1:before - 1) == "applications"
    end function in_applications

    ! Die wirksame Vorgabe von background-fps ohne Zeile in der Projektdatei: 10 für Anwendungen unter
    ! applications/, sonst 0 (Spiele, Engine-Verzeichnis). Der Start (app/main.f90) und das Einstellungsformular
    ! (project_default) fragen hier.
    function background_fps_default(directory) result(fps)
        character(len=*), intent(in) :: directory
        integer :: fps

        fps = 0
        if (in_applications(directory)) fps = APPLICATION_BACKGROUND_FPS
    end function background_fps_default

    ! Der wirksame Vorgabewert einer Angabe der Projektdatei, wenn keine Zeile sie nennt (Skript-API
    ! project-default, für das Einstellungsformular des Editors). Dieselbe Stelle wie die Vorgaben von read_project:
    ! die Initialisierung des Typs game_project. Die Zahlen -1 (nicht angegeben) und negativ (aus) werden dabei zu
    ! ihrem wirksamen Wert 0. Leer für unbekannte Namen und für Angaben ohne Vorgabe (start-scene, scenes, convert).
    function project_default(name) result(value)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: value

        type(game_project) :: defaults
        character(len=32) :: number
        character(len=:), allocatable :: directory

        value = ""
        select case (trim(adjustl(name)))
        case ("export-path")
            directory = game_directory()
            value = "dist/" // directory(index(directory, "/", back=.true.) + 1:)
        case ("export-target")
            value = "native"
        case ("export-form")
            value = "folder"
        case ("export-fennel")
            value = "off"
        case ("title")
            value = DEFAULT_TITLE
        case ("script")
            value = DEFAULT_SCRIPT
        case ("width")
            write (number, '(i0)') defaults%width
            value = trim(number)
        case ("pixels-per-unit")
            write (number, '(i0)') defaults%pixels_per_unit
            value = trim(number)
        case ("height")
            write (number, '(i0)') defaults%height
            value = trim(number)
        case ("max-fps")
            write (number, '(i0)') max(0, defaults%max_fps)
            value = trim(number)
        case ("background-fps")
            if (allocated(root)) then
                write (number, '(i0)') background_fps_default(root)
            else
                write (number, '(i0)') 0
            end if
            value = trim(number)
        case ("sharpening")
            ! Wie number-text im Formular: ganze Zahlen ohne Nachkommastellen.
            if (nint(max(0.0, defaults%sharpening)) == max(0.0, defaults%sharpening)) then
                write (number, '(i0)') nint(max(0.0, defaults%sharpening))
            else
                write (number, '(f0.2)') max(0.0, defaults%sharpening)
            end if
            value = trim(number)
        case ("high-density")
            if (defaults%high_density) then
                value = "true"
            else
                value = "false"
            end if
        case ("window-decoration")
            if (defaults%own_frame) then
                value = "own"
            else
                value = "native"
            end if
        case ("diffuse")
            value = diffuse_model_name(DIFFUSE_DEFAULT)
        case ("edge_filter")
            value = edge_filter_name(EDGE_DEFAULT)
        case ("multisampling")
            write (number, '(i0)') MULTISAMPLING_DEFAULT
            value = trim(number)
        end select
    end function project_default

    ! Setzt die Startszene dieses Laufs (--start-scene); sie gilt vor start-scene aus project.game. Leer nimmt sie zurück.
    subroutine set_start_scene_override(path)
        character(len=*), intent(in) :: path

        start_scene_override = path
    end subroutine set_start_scene_override

    subroutine set_game_root(directory)
        character(len=*), intent(in) :: directory

        root = directory
        do while (len(root) > 1)
            if (root(len(root):len(root)) /= "/") exit
            root = root(:len(root) - 1)
        end do
    end subroutine set_game_root

    ! Setzt die Projektwurzel der Werkzeuge ohne Schrägstrich am Ende. Die Prüfung des Verzeichnisses und seiner
    ! project.game macht platform%open_workspace; ein leerer Pfad schließt keinen Bereich (es gibt dafür keinen Weg).
    subroutine set_workspace_root(directory)
        character(len=*), intent(in) :: directory

        workspace_root = directory
        do while (len(workspace_root) > 1)
            if (workspace_root(len(workspace_root):len(workspace_root)) /= "/") exit
            workspace_root = workspace_root(:len(workspace_root) - 1)
        end do
    end subroutine set_workspace_root

    function workspace_directory() result(directory)
        character(len=:), allocatable :: directory

        directory = ""
        if (allocated(workspace_root)) directory = workspace_root
    end function workspace_directory

    function game_directory() result(directory)
        character(len=:), allocatable :: directory

        directory = ""
        if (allocated(root)) directory = root
    end function game_directory

    ! Relative Schreibpfade nutzen dieselbe Laufumgebung wie der Paketstarter (dort unter XDG).
    ! Ohne Aufruf wird weder ein Verzeichnis angelegt noch eine Datei geöffnet.
    function save_directory(name, create) result(directory)
        character(len=*), intent(in) :: name
        logical, intent(in) :: create
        character(len=:), allocatable :: directory

        character(len=:), allocatable :: game_name, candidate
        integer :: command_status, exit_status
        logical :: exists

        directory = ""
        if (len(name) > 0) then
            if (.not. safe_save_name(name)) return
        end if
        ! Mit Schreibwurzel: W/saves/ ohne den Namen des Spiels (W gehört schon zu genau einem Projekt). Der
        ! Ordnername des Projekts zählt dort nicht: Ein Projekt „Mein Spiel“ außerhalb von R (W = P/build) hat
        ! Spielstände.
        if (len(write_root_directory()) > 0) then
            candidate = write_root // "/saves/"
        else
            game_name = project_folder_name(game_directory())
            if (.not. safe_save_name(game_name)) return
            candidate = "build/saves/" // game_name // "/"
        end if
        if (len(name) > 0) candidate = candidate // name // "/"
        if (create) then
            ! Nur geprüfte Namensbestandteile, kein Shelltext aus dem Skript.
            call execute_command_line("mkdir -p -- '" // candidate // "'", &
                exitstat=exit_status, cmdstat=command_status)
            if (command_status /= 0) return
            if (exit_status /= 0) return
            inquire (file=candidate // ".", exist=exists)
            if (.not. exists) return
        end if
        directory = candidate
    end function save_directory

    ! Setzt die Engine-Wurzel R (absolut, ohne Schrägstrich am Ende) und wechselt dorthin. Das Hauptprogramm ruft das
    ! nur mit gesetztem FEN_ROOT und erst, nachdem es die Pfade der Kommandozeile gegen das ursprüngliche
    ! Arbeitsverzeichnis aufgelöst hat; alle Lesestellen (build/shaders, build/scripts, scripts/, assets/) bleiben
    ! relativ und meinen danach R. Liefert, ob der Wechsel gelang.
    function enter_engine_root(directory) result(ok)
        character(len=*), intent(in) :: directory
        logical :: ok

        ok = .false.
        if (len(directory) == 0 .or. index(directory, c_null_char) /= 0) return
        ok = c_chdir(directory // c_null_char) == 0
        if (.not. ok) return
        engine_root_path = directory
        ! PWD nennt danach R: Skripte ergänzen relative Pfade mit PWD (Papierkorb in
        ! editor_project_files.fnl, Sprachdateien in lang.fnl), Kinder starten in R und erben die Umgebung.
        if (.not. set_environment("PWD", directory)) print '(a)', "FEN_ROOT: PWD ließ sich nicht setzen"
    end function enter_engine_root

    ! Setzt eine Umgebungsvariable dieses Prozesses (erben alle Kinder: process_control, Umwandler der Einrichtung).
    ! Nach enter_roots stehen dort aufgelöste Pfade (für Kindprozesse). Liefert, ob es gelang.
    function set_environment(name, value) result(ok)
        character(len=*), intent(in) :: name, value
        logical :: ok

        ok = .false.
        if (index(name, c_null_char) /= 0 .or. index(value, c_null_char) /= 0) return
        ok = c_setenv(name // c_null_char, value // c_null_char, 1_c_int) == 0
    end function set_environment

    subroutine unset_environment(name)
        character(len=*), intent(in) :: name

        integer(c_int) :: ignored

        if (index(name, c_null_char) /= 0) return
        ignored = c_unsetenv(name // c_null_char)
    end subroutine unset_environment

    ! R oder leer (ohne FEN_ROOT).
    function engine_root_directory() result(directory)
        character(len=:), allocatable :: directory

        directory = ""
        if (allocated(engine_root_path)) directory = engine_root_path
    end function engine_root_directory

    ! W ohne Schrägstrich am Ende oder leer (build/ relativ zum Arbeitsverzeichnis).
    function write_root_directory() result(directory)
        character(len=:), allocatable :: directory

        directory = ""
        if (allocated(write_root)) directory = write_root
    end function write_root_directory

    ! Verzeichnis des Fennel-Caches im Entwicklungsmodus; leer: der Ort im Checkout (build/fennel-cache oder
    ! FEN_FENNEL_CACHE_DIR, fennel_cache.lua).
    function fennel_cache_directory() result(directory)
        character(len=:), allocatable :: directory

        directory = ""
        if (allocated(cache_root)) directory = cache_root
    end function fennel_cache_directory

    ! Wohin der Erststart die Assets eines Projekts mit Rezept legt und welche Generation ein Lauf hält: ohne
    ! Schreibwurzel <Projekt>/assets; mit Schreibwurzel W/assets, außer das Projekt hat selbst assets/ und unter W
    ! liegt noch keines (ein Port in der Entwicklung behält seine Umwandlung im Projekt).
    function generated_assets_directory(game) result(directory)
        character(len=*), intent(in) :: game
        character(len=:), allocatable :: directory

        logical :: in_project, in_write_root

        directory = game // "/assets"
        if (len(write_root_directory()) == 0) return
        inquire (file=directory // "/.", exist=in_project)
        inquire (file=write_root // "/assets/.", exist=in_write_root)
        if (in_project .and. .not. in_write_root) return
        directory = write_root // "/assets"
    end function generated_assets_directory

    ! Bestimmt W und den Cache. given: FEN_WRITE_DIR, schon absolut gemacht (leer: nicht gesetzt); game:
    ! Projektverzeichnis, unter R relativ zu R, außerhalb absolut (leer: kein Projekt). Ohne FEN_ROOT und
    ! FEN_WRITE_DIR ändert sich nichts. message: eine Zeile für den Start, wenn W fehlt, wo es eines bräuchte (sonst
    ! leer).
    subroutine choose_write_root(given, game, message)
        character(len=*), intent(in) :: given, game
        character(len=:), allocatable, intent(out) :: message

        character(len=:), allocatable :: base, name, cache_base
        logical :: checkout, unattended

        message = ""
        write_root = ""
        cache_root = ""
        if (len(given) > 0) then
            write_root = without_slash(given)
        end if
        if (len(engine_root_directory()) == 0) then
            call refuse_quotes()
            return
        end if
        ! Checkout oder Installation: eine Installation ist für ihre Nutzer schreibgeschützt (W_OK = 2).
        checkout = c_access(engine_root_path // "/build" // c_null_char, 2_c_int) == 0
        unattended = switch_on("FEN_UNATTENDED")
        if (.not. checkout) then
            cache_base = absolute_environment("XDG_CACHE_HOME")
            if (len(cache_base) == 0) then
                cache_base = absolute_environment("HOME")
                if (len(cache_base) > 0) cache_base = cache_base // "/.cache"
            end if
            if (len(cache_base) > 0) cache_root = cache_base // "/" // ENGINE_FOLDER // "/fennel-cache"
        end if
        if (len(write_root) > 0) then
            call refuse_quotes()
            return
        end if
        if (len(game) > 0) then
            if (game(1:1) == "/") then
                ! Projekt außerhalb von R: sein eigenes build/.
                write_root = without_slash(game) // "/build"
                call refuse_quotes()
                return
            end if
        end if
        ! Projekt unter R (oder keines): im Checkout build/ von R.
        if (checkout) return
        name = project_folder_name(game)
        if (.not. safe_save_name(name)) then
            message = "Schreibwurzel: keine (Projektname " // name // " taugt nicht als Ordnername)"
            return
        end if
        ! Installation: Benutzerordner; unbeaufsichtigt nur ein ausdrücklich gesetztes XDG_DATA_HOME (Läufe
        ! ohne Aufsicht schreiben nichts nach ~/.local/share).
        base = absolute_environment("XDG_DATA_HOME")
        if (len(base) == 0 .and. .not. unattended) then
            base = absolute_environment("HOME")
            if (len(base) > 0) base = base // "/.local/share"
        end if
        if (len(base) == 0) then
            message = "Schreibwurzel: keine (FEN_UNATTENDED ohne XDG_DATA_HOME und FEN_WRITE_DIR); " // &
                "Ausgaben unter build/ der Engine-Wurzel scheitern"
            return
        end if
        write_root = base // "/" // ENGINE_FOLDER // "/userdata/" // name
        call refuse_quotes()

    contains

        ! Die Shellaufrufe (mkdir -p) setzen Pfade in einfache Anführungszeichen; ein solcher Pfad wird abgelehnt.
        ! Das Wurzelverzeichnis selbst taugt nicht (W = / schriebe saves/, control/ … nach /).
        subroutine refuse_quotes()
            if (write_root == "/") then
                message = "Schreibwurzel: / taugt nicht; Ausgaben bleiben unter build/"
                write_root = ""
                return
            end if
            if (index(write_root, "'") == 0 .and. index(write_root, achar(10)) == 0) return
            message = "Schreibwurzel: " // write_root // " enthält ' oder einen Zeilenumbruch; Ausgaben bleiben unter build/"
            write_root = ""
        end subroutine refuse_quotes
    end subroutine choose_write_root

    ! Wert einer Umgebungsvariable, wenn er ein absoluter Pfad ist; sonst leer (wie XDG es verlangt).
    function absolute_environment(variable) result(value)
        character(len=*), intent(in) :: variable
        character(len=:), allocatable :: value

        integer :: length, status

        value = ""
        call get_environment_variable(variable, length=length, status=status)
        if (status /= 0 .or. length == 0) return
        value = repeat(" ", length)
        call get_environment_variable(variable, value, status=status)
        if (status /= 0) then
            value = ""
        else if (value(1:1) /= "/") then
            value = ""
        else
            value = without_slash(value)
        end if
    end function absolute_environment

    ! Schalter wie in scripts/switches.fnl: gesetzt und nicht leer, 0, false, off, no (gleich wie geschrieben). Ein
    ! längerer Wert als das Feld ist an (status -1). Einzige Lesestelle für FEN_UNATTENDED in Fortran.
    function switch_on(variable) result(on)
        character(len=*), intent(in) :: variable
        logical :: on

        character(len=8) :: value
        integer :: length, status, i, code

        on = .false.
        call get_environment_variable(variable, value, length, status)
        if (status /= 0 .and. status /= -1) return
        if (length == 0) return
        do i = 1, len(value)
            code = iachar(value(i:i))
            if (code >= iachar("A") .and. code <= iachar("Z")) value(i:i) = achar(code + 32)
        end do
        ! Fortran vergleicht aufgefüllt; Leerraum am Ende heißt an wie in switches.fnl („0 “).
        ! Verschachtelt: Mit status -1 ist length größer als das Feld.
        if (status == 0) then
            if (value(length:length) /= " ") then
                select case (value(:length))
                case ("0", "false", "off", "no")
                    return
                end select
            end if
        end if
        on = .true.
    end function switch_on

    ! Der Rest eines Ziels unter build/ oder unter der Schreibwurzel W (ohne den Schrägstrich dazwischen); leer, wenn
    ! path unter keinem der beiden liegt. Für Ziele der Form build/<Name> (texture-save, Kleinbilder, Aufnahmen): Mit
    ! W meinen sie W/<Name>, build/ bleibt erlaubt.
    function write_root_rest(path) result(rest)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: rest

        integer :: n

        rest = ""
        if (len(path) > 6) then
            if (path(:6) == "build/") then
                rest = path(7:)
                return
            end if
        end if
        if (len(write_root_directory()) == 0) return
        n = len(write_root) + 1
        if (len(path) <= n) return
        if (path(:n) == write_root // "/") rest = path(n + 1:)
    end function write_root_rest

    pure function without_slash(path) result(trimmed)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: trimmed

        trimmed = path
        do while (len(trimmed) > 1)
            if (trimmed(len(trimmed):len(trimmed)) /= "/") exit
            trimmed = trimmed(:len(trimmed) - 1)
        end do
    end function without_slash

    ! Name des Projekts für Ordner unter build/saves/ und userdata/: der letzte Teil des Projektpfads; ohne Projekt
    ! und für R selbst (--game . oder --game <R>, enter_roots macht daraus „.“) „engine“ („.“ taugt
    ! nicht als Ordnername, W bliebe in einer Installation leer).
    pure function project_folder_name(game) result(name)
        character(len=*), intent(in) :: game
        character(len=:), allocatable :: name

        character(len=:), allocatable :: trimmed

        name = "engine"
        trimmed = without_slash(game)
        ! games/a/. meint games/a (ohne FEN_ROOT wird --game nicht vereinfacht).
        do while (len(trimmed) > 2)
            if (trimmed(len(trimmed) - 1:) /= "/.") exit
            trimmed = without_slash(trimmed(:len(trimmed) - 2))
        end do
        if (len(trimmed) == 0 .or. trimmed == ".") return
        name = trimmed(index(trimmed, "/", back=.true.) + 1:)
    end function project_folder_name

    pure function safe_save_name(name) result(ok)
        character(len=*), intent(in) :: name
        logical :: ok

        character(len=*), parameter :: ALLOWED = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._-"

        ok = .false.
        if (len(name) == 0) return
        if (name == "." .or. index(name, "..") > 0) return
        if (verify(name, ALLOWED) /= 0) return
        ok = .true.
    end function safe_save_name

    ! Legt die Assets des Spiels auf die Generation fest, die der Lauf hält: Eine spätere Veröffentlichung biegt nur den
    ! Verweis um, der Lauf liest weiter denselben Stand. Leer nimmt die Festlegung zurück.
    subroutine pin_asset_generation(generation)
        character(len=*), intent(in) :: generation

        character(len=:), allocatable :: game_absolute

        pinned_generation = generation
        pinned_link = ""
        pinned_link_abs = ""
        if (len(generation) == 0 .or. .not. allocated(root)) return
        ! Ohne Schreibwurzel <Projekt>/assets, sonst womöglich W/assets (generated_assets_directory).
        pinned_link = generated_assets_directory(root)
        ! Der Verweis selbst wird nicht aufgelöst (er zeigt auf die Generation), nur sein Verzeichnis.
        game_absolute = canonical_directory(pinned_link(:len(pinned_link) - len("/assets")))
        if (len(game_absolute) > 0) pinned_link_abs = joined(game_absolute, "assets")
    end subroutine pin_asset_generation

    ! path mit dem Assetverweis des Spiels vorn zeigt auf die gehaltene Generation; alles andere bleibt, wie es ist.
    ! Der Pfad darf relativ (wie das Spielverzeichnis) oder absolut genannt sein; absolute Pfade werden dafür
    ! lexikalisch vereinfacht, damit //, /./ und /.. den Vergleich nicht umgehen.
    function pinned_path(path) result(mapped)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: mapped

        character(len=:), allocatable :: candidate

        mapped = path
        if (.not. allocated(pinned_link)) return
        if (len(pinned_link) == 0) return
        if (path == pinned_link) then
            mapped = pinned_generation
            return
        else if (begins_with_root(path, pinned_link)) then
            mapped = pinned_generation // path(len(pinned_link) + 1:)
            return
        end if
        if (len(pinned_link_abs) == 0 .or. len(path) == 0) return
        if (path(1:1) /= "/") return
        candidate = normalized_absolute(path)
        if (candidate == pinned_link_abs) then
            mapped = pinned_generation
        else if (begins_with_root(candidate, pinned_link_abs)) then
            mapped = pinned_generation // candidate(len(pinned_link_abs) + 1:)
        end if
    end function pinned_path

    ! Verzeichnis als absoluter Pfad ohne symbolische Verweise; leer, wenn es ihn nicht gibt. Der letzte Bestandteil
    ! (etwa assets) wird nicht aufgelöst, weil ihn erst der Aufrufer anfügt.
    function canonical_directory(path) result(resolved)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: resolved

        character(kind=c_char) :: buffer(4096)
        type(c_ptr) :: address
        integer :: i, last

        resolved = ""
        if (len(path) == 0 .or. len(path) > 4095) return
        if (index(path, achar(0)) /= 0) return
        address = c_realpath(path // c_null_char, buffer)
        if (.not. c_associated(address)) return
        do last = 1, size(buffer)
            if (buffer(last) == c_null_char) exit
        end do
        resolved = repeat(" ", last - 1)
        do i = 1, last - 1
            resolved(i:i) = buffer(i)
        end do
    end function canonical_directory

    ! Absolute Pfade lexikalisch vereinfachen: //, /./ und /.. fallen weg. Für den Vergleich mit dem gemerkten Verweis
    ! genügt das; symbolische Verweise in anderen Teilen des Pfades deutet es nicht um.
    pure function normalized_absolute(path) result(normalized)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: normalized

        character(len=:), allocatable :: part
        integer :: position, start, split

        normalized = ""
        if (len(path) == 0) then
            normalized = path
            return
        end if
        if (path(1:1) /= "/") then
            normalized = path
            return
        end if
        position = 1
        do while (position <= len(path))
            start = position
            do while (position <= len(path))
                if (path(position:position) == "/") exit
                position = position + 1
            end do
            part = path(start:position - 1)
            if (len(part) > 0 .and. part /= ".") then
                if (part == "..") then
                    if (len(normalized) > 0) then
                        split = index(normalized, "/", back=.true.)
                        if (split <= 1) then
                            normalized = ""
                        else
                            normalized = normalized(:split - 1)
                        end if
                    end if
                else
                    normalized = normalized // "/" // part
                end if
            end if
            position = position + 1
        end do
        if (len(normalized) == 0) normalized = "/"
    end function normalized_absolute

    ! Pfad eines Assets, wie das Skript ihn nennt, als Pfad vom Verzeichnis der Engine aus: Zuerst im Arbeitsbereich
    ! der Werkzeuge (--open oder open-workspace), dann im Verzeichnis des Spiels, zuletzt in dem der Engine. Liegt der
    ! Pfad schon in einer dieser Wurzeln, bleibt er unverändert; absolute Pfade ebenso. Ohne Arbeitsbereich ist die
    ! Suche genau wie zuvor (Spiel, dann Engine). Ein Anhang hinter der Raute ("datei.glb#mesh3", "datei.glb#Knoten")
    ! gehört nicht zur Datei: Gesucht wird nur der Teil davor, der Anhang kommt an das Ergebnis.
    function asset_path(path) result(resolved)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: resolved

        character(len=:), allocatable :: candidate, file, suffix
        integer :: marker
        logical :: workspace_open, game_open, found

        ! Ein Bildname aus einem Rezept (recipe:1;…) ist keine Datei; er geht unverändert weiter
        ! (images.decode_plain_file rechnet das Bild aus ihm), wie ein absoluter Pfad.
        if (len(path) > 7) then
            if (path(:7) == "recipe:") then
                resolved = path
                return
            end if
        end if
        file = path
        suffix = ""
        marker = index(path, "#")
        if (marker > 0) then
            file = path(:marker - 1)
            suffix = path(marker:)
        end if
        resolved = pinned_path(file) // suffix
        if (len(file) == 0) return
        if (file(1:1) == "/") return
        workspace_open = .false.
        if (allocated(workspace_root)) then
            if (len(workspace_root) > 0) workspace_open = .true.
        end if
        game_open = .false.
        if (allocated(root)) then
            if (len(root) > 0) game_open = .true.
        end if
        ! Ohne beide Wurzeln bleibt der Pfad, wie er ist (die Prüfskripte der Engine).
        if (.not. workspace_open .and. .not. game_open) return
        if (workspace_open) then
            if (begins_with_root(file, workspace_root)) return
        end if
        if (game_open) then
            if (begins_with_root(file, root)) return
        end if
        ! Mit Schreibwurzel kommt sie für assets/ und mods/ vor allen anderen (Erststart eines Pakets):
        ! W → Projekt → Engine.
        ! Nur assets/ (Erststart) und mods/: Was sonst unter W liegt (P/build/scripts, saves/ …), verdeckt keine Assets.
        if (len(write_root_directory()) > 0 .and. game_open .and. &
            (begins_with_root(file, "assets") .or. begins_with_root(file, "mods"))) then
            if (begins_with_root(file, write_root)) return
            candidate = pinned_path(joined(write_root, file))
            inquire (file=candidate, exist=found)
            if (found) then
                resolved = candidate // suffix
                return
            end if
        end if
        ! Suchfolge Projekt → Anwendung → Engine.
        if (workspace_open) then
            candidate = joined(workspace_root, file)
            inquire (file=candidate, exist=found)
            if (found) then
                resolved = candidate // suffix
                return
            end if
        end if
        if (game_open) then
            candidate = pinned_path(joined(root, file))
            inquire (file=candidate, exist=found)
            if (found) then
                resolved = candidate // suffix
                return
            end if
        end if
        inquire (file=file, exist=found)
        if (found) then
            resolved = file // suffix
            return
        end if
        ! Nichts gefunden: Der Pfad der ersten Wurzel weist die Meldung an die richtige Stelle (wie beim Spiel).
        if (workspace_open) then
            resolved = joined(workspace_root, file) // suffix
        else if (game_open) then
            resolved = pinned_path(joined(root, file)) // suffix
        end if
    end function asset_path

    ! Ob path ein symbolischer Verweis ist (nur lesen; ein fehlender Eintrag ist keiner). Für Prüfungen außerhalb
    ! dieses Moduls (save-texture), damit die Schnittstelle zu readlink nur hier steht.
    function is_symbolic_link(path) result(linked)
        character(len=*), intent(in) :: path
        logical :: linked
        character(kind=c_char) :: link_byte(1)

        linked = c_readlink(path // c_null_char, link_byte, 1_c_size_t) >= 0
    end function is_symbolic_link

    ! Für einen Dateiverweis liegen Modell und Nachbardateien am Ziel. Ein Verzeichnisverweis
    ! behält seine bisherige Projektgrenze, ebenso ein Dateiverweis in einen fremden Baum.
    function asset_source_directory(path, engine_assets_only) result(directory)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: directory, target, assets
        logical, intent(out) :: engine_assets_only
        character(kind=c_char) :: link_byte(1)
        integer :: slash

        engine_assets_only = .false.
        slash = index(path, "/", back=.true.)
        directory = path(:slash)
        if (c_readlink(path // c_null_char, link_byte, 1_c_size_t) < 0) return
        target = asset_dependency_path(directory, path(slash + 1:))
        if (len(target) == 0) then
            assets = canonical_directory("assets")
            target = canonical_directory(path)
            if (len(assets) == 0 .or. len(target) == 0) return
            if (.not. begins_with_root(target, assets)) return
            engine_assets_only = .true.
        end if
        directory = target(:index(target, "/", back=.true.))
    end function asset_source_directory

    ! Ab jetzt lösen mehrere Threads Pfade auf (share_model_reader): legt die Sperre an. Vorher kostet sie nichts.
    subroutine share_dependency_paths()
        call path_lock%create()
    end subroutine share_dependency_paths

    function asset_dependency_path(directory, reference, keep_name, allow_missing, engine_assets_only, descriptor) result(resolved)
        character(len=*), intent(in) :: directory, reference
        character(len=*), optional, intent(in) :: descriptor
        logical, optional, intent(in) :: keep_name, allow_missing, engine_assets_only
        character(len=:), allocatable :: resolved

        call find_dependency_path(directory, reference, resolved, keep_name, allow_missing, engine_assets_only, descriptor)
    end function asset_dependency_path

    ! Wie asset_dependency_path, aber als Unterprogramm: Die Länge von resolved liegt beim Aufrufer, nicht in einer
    ! statischen Länge der Aufrufstelle. Für Stellen, die beide Threads durchlaufen (read_snapshot).
    subroutine find_dependency_path(directory, reference, resolved, keep_name, allow_missing, engine_assets_only, descriptor)
        character(len=*), intent(in) :: directory, reference
        character(len=:), allocatable, intent(out) :: resolved
        logical, optional, intent(in) :: keep_name, allow_missing, engine_assets_only
        character(len=*), optional, intent(in) :: descriptor

        call path_lock%lock()
        call resolve_dependency_path(directory, reference, resolved, keep_name, allow_missing, engine_assets_only, descriptor)
        call path_lock%unlock()
    end subroutine find_dependency_path

    ! Nur unter path_lock: Jede Rechnung hier ruft Funktionen mit deferred-length Ergebnis.
    subroutine resolve_dependency_path(directory, reference, resolved, keep_name, allow_missing, engine_assets_only, descriptor)
        character(len=*), intent(in) :: directory, reference
        character(len=:), allocatable, intent(out) :: resolved
        logical, optional, intent(in) :: keep_name, allow_missing, engine_assets_only
        ! /proc/self/fd eines bereits gebundenen Inodes. Sein Ziel gilt auch bei gleichzeitigem Umbenennen.
        character(len=*), optional, intent(in) :: descriptor

        character(len=:), allocatable :: cwd, source, lexical, boundary, candidate, requested, parent
        character(kind=c_char) :: link_byte(1)
        integer :: root_length, slash
        character(kind=c_char,len=4096) :: physical
        integer(c_long) :: length
        logical :: plain_allowed

        resolved = ""
        if (len(reference) == 0) return
        if (index(reference, c_null_char) /= 0 .or. index(directory, c_null_char) /= 0) return
        if (reference(1:1) == "/" .or. reference(1:1) == achar(92)) return
        if (len(reference) >= 2) then
            if (reference(2:2) == ":") return
        end if
        cwd = canonical_directory(".")
        if (len(cwd) == 0) return
        source = cwd
        if (len(directory) > 0) then
            source = directory
            if (directory(1:1) /= "/") source = joined(cwd, directory)
        end if
        requested = joined(source, reference)
        if (reference(:min(2,len(reference))) == "./") requested = joined(source, reference(3:))
        if (present(descriptor)) then
            length = c_readlink(descriptor // c_null_char, physical, len(physical,kind=c_size_t))
            if (length <= 0 .or. length >= len(physical)) return
            candidate = physical(:length)
        else
            candidate = canonical_directory(requested)
        end if
        ! Ein physisch unveränderter Pfad liegt unter seinem Quellverzeichnis. Verweise, .. und
        ! die strengere Engine-Grenze durchlaufen die gemeinsame Wurzelauswahl.
        plain_allowed = .true.
        if (present(engine_assets_only)) plain_allowed = .not.engine_assets_only
        if (plain_allowed .and. candidate == requested .and. len(candidate) == len(requested)) then
            resolved = candidate
            if (present(keep_name)) then
                if (keep_name) then
                    resolved = reference
                    if (len(directory) > 0) resolved = joined(directory, reference)
                end if
            end if
            return
        end if
        lexical = normalized_absolute(source)
        boundary = ""
        root_length = -1
        call consider(cwd)
        call consider(joined(cwd, "assets/external"), joined(cwd, "assets/external"))
        if (allocated(root)) then
            if (len(root) > 0) then
                call consider(root)
                call consider(joined(root, "assets"), joined(canonical_directory(root), "assets"))
            end if
        end if
        if (allocated(workspace_root)) call consider(workspace_root)
        if (len(write_root_directory()) > 0) then
            call consider(write_root)
            call consider(joined(write_root, "assets"), joined(canonical_directory(write_root), "assets"))
        end if
        if (allocated(pinned_generation)) call consider(pinned_generation)
        if (root_length < 0) boundary = canonical_directory(source)
        if (len(boundary) == 0) return
        if (len(candidate) == 0 .and. present(allow_missing)) then
            if (allow_missing) then
                slash = index(requested, "/", back=.true.)
                if (slash < len(requested)) then
                    parent = canonical_directory(requested(:slash))
                    if (len(parent) > 0) then
                        if (c_readlink(requested // c_null_char, link_byte, 1_c_size_t) < 0) then
                            candidate = joined(parent, requested(slash + 1:))
                        end if
                    end if
                end if
            end if
        end if
        if (len(candidate) == 0) return
        if (boundary /= "/" .and. .not. begins_with_root(candidate, boundary)) return
        if (present(engine_assets_only)) then
            if (engine_assets_only) then
                parent = canonical_directory("assets")
                if (len(parent) == 0) return
                if (.not. begins_with_root(candidate, parent)) return
            end if
        end if
        resolved = candidate
        if (.not. present(keep_name)) return
        if (.not. keep_name) return
        if (candidate /= normalized_absolute(requested)) then
            parent = canonical_directory(source)
            if (len(parent) == 0) return
            if (candidate /= normalized_absolute(joined(parent, reference))) return
        end if
        resolved = reference
        if (len(directory) > 0) resolved = joined(directory, reference)

    contains

        subroutine consider(configured_root, ordinary_path)
            character(len=*), intent(in) :: configured_root
            character(len=*), intent(in), optional :: ordinary_path
            character(len=:), allocatable :: absolute_root, canonical_root
            integer :: match_length

            if (len(configured_root) == 0) return
            absolute_root = configured_root
            if (absolute_root(1:1) /= "/") absolute_root = joined(cwd, absolute_root)
            absolute_root = normalized_absolute(absolute_root)
            canonical_root = canonical_directory(absolute_root)
            if (present(ordinary_path)) then
                if (len(canonical_root) == 0 .or. canonical_root == ordinary_path) return
            end if
            match_length = -1
            if (lexical == absolute_root .or. begins_with_root(lexical, absolute_root)) match_length = len(absolute_root)
            if (len(canonical_root) > 0) then
                if (lexical == canonical_root .or. begins_with_root(lexical, canonical_root)) &
                    match_length = max(match_length, len(canonical_root))
            end if
            if (match_length <= root_length) return
            boundary = canonical_root
            root_length = match_length
        end subroutine consider
    end subroutine resolve_dependency_path

    ! base und path mit genau einem Schrägstrich dazwischen.
    pure function joined(base, path) result(result_path)
        character(len=*), intent(in) :: base, path
        character(len=:), allocatable :: result_path

        result_path = base // "/" // path
        if (len(base) > 0) then
            if (base(len(base):len(base)) == "/") result_path = base // path
        end if
    end function joined

    ! Ob path schon mit base und einem Schrägstrich beginnt; ein Pfad, der dorthin zeigt, bleibt unverändert.
    pure function begins_with_root(path, base) result(inside)
        character(len=*), intent(in) :: path, base
        logical :: inside

        inside = .false.
        if (len(path) <= len(base)) return
        if (path(:len(base) + 1) == base // "/") inside = .true.
    end function begins_with_root

    ! Regel zur Angabe dev-keys. `on` (auch fehlend) lässt jede Kombination wirken, `off` schaltet
    ! die Entwicklertasten der Engine aus, `none` verlangt genau keine Umschalter, und eine Kombination wie
    ! `ctrl+shift` (Trennzeichen + oder -) verlangt genau diese. Ungültiges ergibt DEV_KEYS_INVALID.
    pure function dev_key_rule(value) result(rule)
        character(len=*), intent(in) :: value
        integer :: rule
        character(len=:), allocatable :: text
        integer :: i, start, part

        text = ""
        do i = 1, len_trim(value)
            if (value(i:i) >= "A" .and. value(i:i) <= "Z") then
                text = text // achar(iachar(value(i:i)) + 32)
            else
                text = text // value(i:i)
            end if
        end do
        text = trim(text)
        rule = DEV_KEYS_INVALID
        if (len(text) == 0) return
        select case (text)
        case ("on", "yes", "true", "1")
            rule = DEV_KEYS_ANY
        case ("off", "no", "false", "0")
            rule = DEV_KEYS_OFF
        case ("none", "plain")
            rule = 0
        case default
            rule = 0
            start = 1
            do i = 1, len(text) + 1
                if (i <= len(text)) then
                    if (text(i:i) /= "+" .and. text(i:i) /= "-") cycle
                end if
                part = dev_modifier(text(start:i - 1))
                if (part < 0) then
                    rule = DEV_KEYS_INVALID
                    return
                end if
                rule = ior(rule, part)
                start = i + 1
            end do
        end select
    end function dev_key_rule

    ! Eine Umschalterangabe als Bit 1 ctrl, 2 shift, 4 alt, 8 gui; -1 heißt unbekannt.
    pure function dev_modifier(name) result(bit)
        character(len=*), intent(in) :: name
        integer :: bit

        select case (trim(name))
        case ("ctrl", "control", "strg")
            bit = 1
        case ("shift", "umschalt")
            bit = 2
        case ("alt")
            bit = 4
        case ("gui", "super", "meta", "win")
            bit = 8
        case default
            bit = -1
        end select
    end function dev_modifier

end module project
