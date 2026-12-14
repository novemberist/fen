! Fenster, GPU-Device und Ereignisse: die Verbindung der Engine zu SDL3.
module platform
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_loc, c_size_t, c_float, c_int, c_int16_t, &
                                           c_int32_t, c_int64_t, c_null_ptr, c_ptr, c_char, c_null_char
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_events
    use :: sdl3_filesystem, only: enumerate_directory, path_information, SDL_PATHTYPE_FILE, SDL_PATHTYPE_DIRECTORY, &
        SDL_PATHTYPE_OTHER, SDL_ENTRY_NAME_MAX, sdl_path_info
    use :: sdl3_gpu
    use :: sdl3_init
    use :: sdl3_clipboard, only: sdl_get_clipboard_text_, sdl_get_primary_selection_text_, sdl_set_clipboard_text, &
        sdl_set_primary_selection_text
    use :: sdl3_keycode, only: SDL_KMOD_ALT, SDL_KMOD_CTRL, SDL_KMOD_GUI, SDL_KMOD_SHIFT, SDLK_A, SDLK_BACKSPACE, SDLK_C, SDLK_DELETE, SDLK_DOWN, SDLK_END, &
        SDLK_ESCAPE, SDLK_F1, SDLK_F2, SDLK_F3, SDLK_F4, SDLK_F5, SDLK_F6, SDLK_F7, SDLK_F8, SDLK_F9, SDLK_F10, SDLK_F11, &
        SDLK_HOME, SDLK_KP_ENTER, SDLK_LEFT, SDLK_RETURN, SDLK_RIGHT, SDLK_UP, SDLK_V, SDLK_X, SDLK_Z
    use :: sdl3_mouse, only: sdl_set_window_relative_mouse_mode
    use :: sdl3_rect, only: sdl_rect
    use :: sdl3_stdinc, only: f_c_str, c_f_str_ptr
    use :: sdl3_properties, only: sdl_properties_id, sdl_get_string_property, sdl_has_property
    use :: sdl3_video
    use :: gpu_helpers, only: key_from_scancode, key_name_pointer, sdl_scancode_from_key, sdl_set_text_input_area
    use :: project, only: project_file_exists, asset_path, set_workspace_root, workspace_directory
    use :: validation_log, only: validation_begin, validation_device_ready, validation_finish, validation_poll
    use :: window_frame, only: frame_hit_test, frame_request, frame_requested, frame_set_window, frame_note_pointer, &
        frame_pointer_left, frame_pointer_entered, frame_button_down, frame_button_up, frame_tick, &
        frame_trace, frame_trace_callback, frame_trace_flush, frame_leave_second, frame_bind, frame_unbind, &
        frame_check_note, frame_close_asks, frame_note_close, ENTER_PLAIN, ENTER_CLICK, CHECK_NONE, CHECK_DRAG, CHECK_CLICK
    use :: sdl3_timer, only: sdl_get_ticks
    use :: process_control, only: process_file_size_limited
    use :: gamepad_rumble, only: rumble_set_pad, rumble_stop, virtual_pad_attached, virtual_pad_id
    implicit none
    private

    public :: keyboard_key_name, keyboard_scancode_from_key, wait_for_event
    public :: game_window, frame_events, input_state
    public :: window_set_fullscreen, window_is_fullscreen, window_resize, window_extent, display_extent, display_heights
    public :: window_set_minimum, window_minimum
    public :: clipboard_text, set_clipboard_text, primary_selection_text, set_primary_selection_text
    public :: gpu_description, property_text
    public :: directory_entry, directory_listing
    public :: open_workspace, workspace_file, file_details, file_information
    public :: absolute_directory_listing, absolute_file_information, home_directory
    public :: dev_key_owned

    integer, parameter, public :: MOUSE_BUTTONS = 5
    ! Arten eines Eintrags der Verzeichnisliste. Anderes sind etwa Geräteknoten oder benannte Röhren; symbolischen
    ! Verweisen folgt SDL, sie erscheinen als das, worauf sie zeigen.
    integer, parameter, public :: ENTRY_FILE = 0
    integer, parameter, public :: ENTRY_DIRECTORY = 1
    integer, parameter, public :: ENTRY_OTHER = 2
    ! Achsen und Tasten eines Gamepads, in der Zählung von SDL (ab 0): Achsen linker Stick x, y, rechter Stick x, y,
    ! linker und rechter Abzug; Tasten unten, rechts, links, oben, Zurück, Home, Start, Sticks, Schultern, Steuerkreuz.
    integer, parameter, public :: PAD_AXES = 6
    integer, parameter, public :: PAD_BUTTONS = 26

    ! Maus und Gamepad. Bewegung und Rad sammeln sich an, bis der Aufrufer sie verbraucht und auf null setzt;
    ! went_down merkt sich wie bei den Tasten jeden Druck, auch einen sehr kurzen.
    type :: input_state
        logical :: mouse_down(MOUSE_BUTTONS) = .false.
        logical :: mouse_went_down(MOUSE_BUTTONS) = .false.
        real(c_float) :: mouse_motion(2) = 0.0_c_float      ! Bewegung in Bildpunkten: nach rechts, nach unten
        real(c_float) :: mouse_position(2) = 0.0_c_float    ! Ort im Fenster in Bildpunkten, Ursprung links oben
        real(c_float) :: window_size(2) = 1.0_c_float       ! Größe des Fensters in Bildpunkten
        ! Bildschirmskalierung des Fensters (Bildpunkte je logischem Punkt) und ob sie sich seit dem letzten Bild
        ! geändert hat; die Engine führt daraus dp und meldet das Ereignis an Skripte.
        real(c_float) :: display_scale = 1.0_c_float
        logical :: scale_changed = .false.
        real(c_float) :: mouse_density = 1.0_c_float
        real(c_float) :: wheel = 0.0_c_float                ! positiv: vom Nutzer weg
        real(c_float) :: wheel_x = 0.0_c_float              ! waagerechtes Rad, getrennt von wheel
        integer :: mouse_clicks(MOUSE_BUTTONS) = 0          ! SDL-Klickzahl, bis zum nächsten Schritt
        logical :: pad_connected = .false.
        real(c_float) :: pad_axis(0:PAD_AXES - 1) = 0.0_c_float   ! Sticks -1 bis 1 (y nach unten positiv), Abzüge 0 bis 1
        logical :: pad_down(0:PAD_BUTTONS - 1) = .false.
        logical :: pad_went_down(0:PAD_BUTTONS - 1) = .false.
        ! Tasten, für die SDL seit dem letzten Verbrauch eine Wiederholung (`repeat`) meldete; die Engine verbraucht
        ! sie je Schritt wie went_down.
        logical :: key_repeat(0:511) = .false.
    end type input_state

    ! Ein Eintrag einer Verzeichnisliste: Name ohne Pfad, Art und Größe in Bytes, wie das Dateisystem sie meldet.
    ! Die Größe eines Verzeichnisses ist vom Dateisystem abhängig und keine Summe seines Inhalts.
    type :: directory_entry
        character(len=:), allocatable :: name
        integer :: kind = ENTRY_FILE
        integer(c_int64_t) :: bytes = 0_c_int64_t
    end type directory_entry

    ! Angaben zu einem Pfad (file-info): Art, Größe und Änderungszeit in ganzen Sekunden seit 1970 (UTC).
    ! Die Zeit steht in ganzen Sekunden, weil LuaJIT sie als Zahl (double) genau bis 2^53 trägt; Nanosekunden wären
    ! dort schon nach 1970 nicht mehr darstellbar.
    type :: file_details
        integer :: kind = ENTRY_OTHER
        integer(c_int64_t) :: bytes = 0_c_int64_t
        integer(c_int64_t) :: modified = 0_c_int64_t
    end type file_details

    ! Das Binding hat kein Modul für Gamepads; die wenigen Funktionen, die die Engine braucht, stehen hier.
    interface
        function sdl_get_gamepads(count) bind(C, name="SDL_GetGamepads") result(ids)
            import :: c_int, c_ptr
            implicit none
            integer(c_int), intent(out) :: count
            type(c_ptr) :: ids
        end function sdl_get_gamepads

        function sdl_open_gamepad(instance_id) bind(C, name="SDL_OpenGamepad") result(gamepad)
            import :: c_int32_t, c_ptr
            implicit none
            integer(c_int32_t), value, intent(in) :: instance_id
            type(c_ptr) :: gamepad
        end function sdl_open_gamepad

        function sdl_gamepad_connected(gamepad) bind(C, name="SDL_GamepadConnected") result(connected)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            logical(c_bool) :: connected
        end function sdl_gamepad_connected

        function sdl_get_gamepad_axis(gamepad, axis) bind(C, name="SDL_GetGamepadAxis") result(value)
            import :: c_int, c_int16_t, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            integer(c_int), value, intent(in) :: axis
            integer(c_int16_t) :: value
        end function sdl_get_gamepad_axis

        function sdl_get_gamepad_button(gamepad, button) bind(C, name="SDL_GetGamepadButton") result(down)
            import :: c_bool, c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            integer(c_int), value, intent(in) :: button
            logical(c_bool) :: down
        end function sdl_get_gamepad_button

        subroutine sdl_close_gamepad(gamepad) bind(C, name="SDL_CloseGamepad")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
        end subroutine sdl_close_gamepad

        subroutine sdl_free_memory(memory) bind(C, name="SDL_free")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: memory
        end subroutine sdl_free_memory
    end interface

    ! Texteingabe (für die Konsole im Fenster): Das Binding kennt das Ereignis, aber nicht die Funktionen, die es
    ! ein- und ausschalten.
    interface
        function sdl_start_text_input(window) bind(C, name="SDL_StartTextInput") result(ok)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value :: window
            logical(c_bool) :: ok
        end function sdl_start_text_input

        function sdl_stop_text_input(window) bind(C, name="SDL_StopTextInput") result(ok)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value :: window
            logical(c_bool) :: ok
        end function sdl_stop_text_input

        ! void SDL_free(void *mem): gibt Speicher zurück, den SDL angelegt hat (der Text der Zwischenablage). Im
        ! Binding fehlt die Funktion, und sdl_get_clipboard_text dort gibt den Text nicht frei.
        subroutine sdl_free(memory) bind(C, name="SDL_free")
            import :: c_ptr
            type(c_ptr), value, intent(in) :: memory
        end subroutine sdl_free

        function c_strlen(text) bind(C, name="strlen") result(length)
            import :: c_ptr, c_size_t
            implicit none
            type(c_ptr), value :: text
            integer(c_size_t) :: length
        end function c_strlen
    end interface

    ! Zeichen, mit denen poll der Konsole Tasten meldet, die keinen Text ergeben.
    character, parameter, public :: CONSOLE_UP = achar(1), CONSOLE_DOWN = achar(2), CONSOLE_BACK = achar(8), &
        CONSOLE_ENTER = achar(10)
    ! Dieselbe Art Zeichen für Skripte, die Text annehmen (set_text_input): dazu Pfeil links und rechts, Pos1, Ende
    ! und Entf. Rücktaste und Eingabe sind CONSOLE_BACK und CONSOLE_ENTER. Die Marke unten gilt nur im ausführlichen
    ! Textbetrieb (set_text_editing): Umschalt und Pfeile wählen aus, Strg und Pfeile springen über Wörter, Strg+A,
    ! C, X, V und Z sind die Bearbeitungstasten. Der Satz 16 bis 28 kollidiert mit keinem bisherigen Zeichen (1 bis 10
    ! und 127); wer den ausführlichen Betrieb nicht einschaltet, sieht keines davon.
    character, parameter, public :: TYPED_LEFT = achar(3), TYPED_RIGHT = achar(4), TYPED_HOME = achar(5), &
        TYPED_END = achar(6), TYPED_DELETE = achar(127)
    character, parameter, public :: TYPED_SELECT_ALL = achar(16), TYPED_SELECT_LEFT = achar(17), TYPED_COPY = achar(18), &
        TYPED_SELECT_RIGHT = achar(19), TYPED_WORD_LEFT = achar(20), TYPED_SELECT_HOME = achar(21), &
        TYPED_PASTE = achar(22), TYPED_SELECT_END = achar(23), TYPED_CUT = achar(24), TYPED_WORD_RIGHT = achar(25), &
        TYPED_UNDO = achar(26), TYPED_SELECT_WORD_LEFT = achar(27), TYPED_SELECT_WORD_RIGHT = achar(28)

    type :: game_window
        private
        type(c_ptr) :: window = c_null_ptr
        type(c_ptr) :: device = c_null_ptr
        integer(c_int) :: composition = SDL_GPU_SWAPCHAINCOMPOSITION_SDR
        logical :: sdl_started = .false.
        logical :: unattended = .false.
        ! Betrieb ohne Grafik (--headless): kein Fenster, kein Gerät; Größe und Seitenverhältnis sind die verlangten.
        logical :: headless = .false.
        integer(c_int) :: wanted_size(2) = 1
        ! Das erste angeschlossene Gamepad; pad_search zählt die Abfragen bis zur nächsten Suche herunter.
        type(c_ptr) :: gamepad = c_null_ptr
        integer :: pad_search = 0
        ! Ob Escape das Programm beendet (Vorgabe) oder dem Spiel als gewöhnliche Taste gehört, etwa für ein Menü.
        logical :: escape_quits = .true.
        ! Die Konsole im Fenster (nur, wenn console_allowed): F1 öffnet und schließt sie. Solange sie offen ist,
        ! geht die Tastatur an sie und nicht ans Spiel.
        logical, public :: console_allowed = .false.
        ! Wann F1, F2 und F7 bis F11 der Engine gehören (project.game `dev-keys`): -2 jede Kombination (Vorgabe),
        ! -1 aus, 0 bis 15 genau diese Umschalter (1 ctrl, 2 shift, 4 alt, 8 gui).
        integer, public :: dev_key_rule = -2
        logical :: console_open = .false.
        ! Ein Skript nimmt Text an (set_text_input): Getipptes und die Tasten zum Bearbeiten kommen dann wie bei der
        ! Konsole in events%typed, die Tasten sieht das Spiel aber weiter. text_active: ob SDL gerade Text liefert.
        logical :: text_wanted = .false.
        logical :: text_active = .false.
        ! Ausführlicher Textbetrieb (set_text_editing): Auswahl mit Umschalt, Wortsprung mit Strg, Kopieren, Ausschneiden,
        ! Einfügen, Alles wählen und Rückgängig als eigene Steuerzeichen statt des Einfügens als Text; dazu
        ! der Vorschlag des IME. Vorgabe aus: Dann kommt Eingefügtes als Text.
        logical :: text_structured = .false.
        ! Ob das Fenster schon einmal die Eingabe hatte (window_state): Wer sie nie bekam (ein Fenstermanager, der keinen
        ! Fokus vergibt), gilt nicht als im Hintergrund.
        logical :: was_focused = .false.
    contains
        procedure :: set_text_input
        procedure :: set_text_editing
        procedure :: set_text_input_area
        procedure :: open
        procedure :: close
        procedure :: poll
        procedure :: set_vsync
        procedure :: window_state
        procedure :: focus_seen
        procedure :: capture_mouse
        procedure :: set_escape_quits
        procedure :: press_dev_key
        procedure :: aspect
        procedure :: sdl_window
        procedure :: gpu_device
    end type game_window

    ! Tasten der Zeit zum Hinsehen im Entwicklungsmodus: F8 Pause ein
    ! und aus, F9 ein Schritt weiter, F7 langsamer, F10 schneller, F11 zurück auf einfache Zeit, F2 freie Kamera.
    integer, parameter, public :: TIME_KEY_PAUSE = 1, TIME_KEY_STEP = 2, TIME_KEY_SLOWER = 3, TIME_KEY_FASTER = 4, &
        TIME_KEY_NORMAL = 5, TIME_KEY_CAMERA = 6

    ! F1 bis F11 als SDL-Scancodes (press_dev_key).
    integer, parameter, public :: DEV_SCANCODE_FIRST = 58, DEV_SCANCODE_LAST = 68

    ! Was seit dem letzten Aufruf von poll passiert ist.
    type :: frame_events
        logical :: quit = .false.              ! Fenster geschlossen oder Escape gedrückt
        integer :: count = 0                   ! wie viele SDL-Ereignisse jeder Art kamen (redraw = on-demand: weckt)
        logical :: reload_requested = .false.  ! F5 gedrückt
        logical :: assets_requested = .false.  ! F6 gedrückt
        logical :: stats_requested = .false.   ! F3 gedrückt: Anzeige der Zeiten ein oder aus
        logical :: views_requested = .false.   ! F4 gedrückt: nächste Debug-Ansicht
        ! Tasten der Zeit zum Hinsehen (nur, wenn console_allowed, also im Entwicklungsmodus; das Spiel sieht sie
        ! dann nicht): eine der Nummern TIME_KEY_* oder 0.
        integer :: time_key = 0
        ! Merktaste (Umschalt und F8, nur im Entwicklungsmodus): Der Stand dieses Augenblicks soll als Ordner unter
        ! build/reports/ festgehalten werden.
        logical :: remember_requested = .false.
        ! Die Konsole: ob sie offen ist und was seit der letzten Abfrage getippt wurde (UTF-8; dazwischen die
        ! Zeichen CONSOLE_* für Eingabe, Rücktaste und Pfeile).
        logical :: console_open = .false.
        ! 4096 Bytes: ein eingefügter Installationspfad (bis 4095 Bytes, Erststart) kommt in einem Bild ganz an.
        character(len=4096) :: typed = ""
        integer :: typed_length = 0
        ! Vorschlag des IME (SDL_EVENT_TEXT_EDITING, nur im ausführlichen Textbetrieb): der bearbeitete Text, die
        ! Auswahl darin (Bytes; -1: unbestimmt) und ob in diesem Bild einer kam (auch ein leerer beendet ihn).
        character(len=4096) :: composing = ""
        integer :: composing_length = 0, composing_start = -1, composing_select = -1
        logical :: composing_changed = .false.
    end type frame_events

    ! Stand des Fensters für window_state.
    integer, parameter, public :: WINDOW_FRONT = 0, WINDOW_BEHIND = 1, WINDOW_HIDDEN = 2

    ! Ob window_set_fullscreen ins Vollbild darf (open setzt es).
    logical :: fullscreen_allowed = .true.
    ! Zwischenablage und Auswahl für Prüfläufe ohne Fenstersystem: Was ein Skript setzt, steht hier zusätzlich, und
    ! ohne Text vom System (offscreen, ohne Fenster) liefert die Abfrage diesen Stand. Mit echtem Fenster hat der
    ! Text des Systems Vorrang, damit Einfügen aus anderen Anwendungen weiter funktioniert.
    character(len=:), allocatable :: clipboard_fallback, primary_fallback
    ! Ob das Videosystem läuft (ohne Fenster, --headless, gibt es keine Zwischenablage des Systems).
    logical :: video_started = .false.
    ! Für „Über den Editor“: Grafikkarte und Treiber, wie SDL sie beim Öffnen des Geräts meldet
    ! (SDL_GetGPUDeviceProperties); leer ohne Gerät (--headless) oder wenn der Treiber nichts nennt.
    character(len=:), allocatable :: gpu_device_name, gpu_driver_name, gpu_driver_version, gpu_driver_info
    ! Vorgabe für SDL_GetStringProperty: Fehlt die Eigenschaft, liefert SDL genau diesen Zeiger zurück; er muss deshalb
    ! über den Aufruf hinaus gelten (ein Temporär wie f_c_str('') wäre danach freigegeben: heap-use-after-free).
    character(kind=c_char), target, save :: empty_c_string(1) = [c_null_char]

    interface
        ! SDL_WaitEventTimeout mit NULL als Ereignis: wartet, ohne das Ereignis aus der Schlange zu nehmen (das
        ! Binding verlangt ein Ereignis und nähme es dabei weg).
        function sdl_wait_event_peek(event, timeout_ms) bind(c, name='SDL_WaitEventTimeout')
            import :: c_bool, c_int32_t, c_ptr
            implicit none
            type(c_ptr), intent(in), value :: event
            integer(c_int32_t), intent(in), value :: timeout_ms
            logical(c_bool) :: sdl_wait_event_peek
        end function sdl_wait_event_peek
    end interface

contains

    ! Wartet höchstens milliseconds auf ein SDL-Ereignis (Ruhezustand bei redraw = on-demand), ohne es abzuholen: poll
    ! holt es danach. Liefert, ob eines wartet. Pumpt die Ereignisse des Systems, wie poll es tut.
    function wait_for_event(milliseconds) result(arrived)
        integer, intent(in) :: milliseconds
        logical :: arrived

        arrived = sdl_wait_event_peek(c_null_ptr, int(max(milliseconds, 0), c_int32_t))
    end function wait_for_event

    ! Anzeige nach der aktuellen Belegung, ohne Umschalter; kein gespeicherter Name und keine Eingabeänderung.
    function keyboard_key_name(scancode) result(name)
        integer(c_int), intent(in) :: scancode
        character(len=:), allocatable :: name
        type(c_ptr) :: address
        integer(c_int32_t) :: key

        name = ''
        if (scancode < 0 .or. scancode >= 512) return
        key = key_from_scancode(scancode, 0_c_int16_t, .false._c_bool)
        if (key == 0_c_int32_t) return
        address = key_name_pointer(key)
        if (c_associated(address)) call c_f_str_ptr(address, name)
    end function keyboard_key_name

    ! Tastaturplatz (SDL-Scancode) des Zeichens key (SDL-Keycode) nach der aktuellen Belegung; -1, wenn die Belegung
    ! keinen Platz dafür kennt. Die Umkehrung zu keyboard_key_name; sie liest die Belegung bei jedem Aufruf neu.
    ! SDL_SCANCODE_UNKNOWN (0) ist kein Platz: Als „Platz“ gemeldet, bände eine Zeichenquelle stumm
    ! eine Taste, die es nicht gibt. Mit unshifted_only = .true. gilt nur ein Zeichen, das die Belegung ohne Umschalter
    ! erzeugt (SDL meldet die nötigen Umschalter im zweiten Argument); „!“ (Umschalt+1) oder ein Zeichen, das es auf
    ! der Belegung gar nicht gibt, liefert dann -1.
    function keyboard_scancode_from_key(key, unshifted_only) result(number)
        integer(c_int32_t), intent(in) :: key
        logical, intent(in), optional :: unshifted_only
        integer(c_int32_t) :: number
        integer(c_int16_t), target :: mods

        number = -1_c_int32_t
        if (key <= 0_c_int32_t) return
        mods = 0_c_int16_t
        number = sdl_scancode_from_key(key, c_loc(mods))
        if (number <= 0_c_int32_t .or. number >= 512_c_int32_t) number = -1_c_int32_t
        if (present(unshifted_only)) then
            if (unshifted_only .and. mods /= 0_c_int16_t) number = -1_c_int32_t
        end if
    end function keyboard_scancode_from_key

    ! Einträge eines Verzeichnisses, nach Namen aufsteigend sortiert (byteweise, unabhängig von der Sprache des
    ! Rechners). path wird wie ein Assetpfad aufgelöst (erst im Spiel, sonst in der Engine). Absolute Pfade und Pfade
    ! mit .. sind nicht erlaubt, damit eine Liste nicht aus dem Projekt führt; symbolischen Verweisen folgt SDL.
    ! Bei einem Fehler ist entries leer und error nennt den Pfad und die Ursache.
    subroutine directory_listing(path, entries, error)
        character(len=*), intent(in) :: path
        type(directory_entry), allocatable, intent(out) :: entries(:)
        character(len=:), allocatable, intent(out) :: error

        error = ''
        allocate (entries(0))
        if (.not. project_relative(path, 'Verzeichnis', error)) return
        call read_directory(path, asset_path(path), .false., entries, error)
    end subroutine directory_listing

    ! Einträge eines Verzeichnisses mit absolutem Pfad, auch außerhalb von Projekt, Anwendung und Engine (Dateien
    ! des Nutzers, Projekte öffnen). Nur Lesen; sonst wie directory_listing (Sortierung, Grenzen,
    ! Fehler). Der Pfad muss mit / beginnen; ein Pfadteil .. ist erlaubt, weil ein absoluter Pfad ohnehin nirgends
    ! mehr eingeschränkt wird. directory_listing bleibt auf Projektpfade beschränkt.
    subroutine absolute_directory_listing(path, entries, error)
        character(len=*), intent(in) :: path
        type(directory_entry), allocatable, intent(out) :: entries(:)
        character(len=:), allocatable, intent(out) :: error

        error = ''
        allocate (entries(0))
        if (.not. absolute_path(path, 'Verzeichnis', error)) return
        call read_directory(path, path, .true., entries, error)
    end subroutine absolute_directory_listing

    ! Gemeinsamer Teil: liest das Verzeichnis resolved; path steht in der Ursache eines Fehlers.
    ! tolerant (Verzeichnisse des Nutzers): Ein Eintrag, dessen Angaben SDL nicht holen kann (ein Verweis ins Leere,
    ! etwa die Sperrdatei eines Editors), steht als Art „anderes“ mit Größe 0 in der Liste, statt die ganze Liste zu
    ! kippen; im Projekt (tolerant = .false.) bleibt es ein Fehler.
    subroutine read_directory(path, resolved_path, tolerant, entries, error)
        character(len=*), intent(in) :: path, resolved_path
        logical, intent(in) :: tolerant
        type(directory_entry), allocatable, intent(inout) :: entries(:)
        character(len=:), allocatable, intent(out) :: error

        character(len=SDL_ENTRY_NAME_MAX), allocatable :: names(:)
        character(len=:), allocatable :: resolved, full, cause
        type(sdl_path_info) :: information
        integer :: count, index
        logical :: readable

        error = ''
        resolved = resolved_path
        do while (len(resolved) > 1)
            if (resolved(len(resolved):len(resolved)) /= "/") exit
            resolved = resolved(:len(resolved) - 1)
        end do
        call enumerate_directory(resolved, names, count, cause)
        if (len(cause) > 0) then
            error = "Verzeichnis '" // path // "': " // cause
            return
        end if
        deallocate (entries)
        allocate (entries(count))
        do index = 1, count
            entries(index)%name = trim(names(index))
            full = resolved // "/" // entries(index)%name
            readable = path_information(full, information)
            if (.not. readable .and. tolerant) then
                entries(index)%kind = ENTRY_OTHER
                entries(index)%bytes = 0_c_int64_t
                cycle
            end if
            if (.not. readable) then
                error = "Verzeichnis '" // path // "': '" // entries(index)%name // "' ist nicht lesbar: " // &
                    sdl_get_error()
                deallocate (entries)
                allocate (entries(0))
                return
            end if
            select case (information%path_type)
            case (SDL_PATHTYPE_FILE)
                entries(index)%kind = ENTRY_FILE
            case (SDL_PATHTYPE_DIRECTORY)
                entries(index)%kind = ENTRY_DIRECTORY
            case default
                entries(index)%kind = ENTRY_OTHER
            end select
            entries(index)%bytes = information%size
        end do
        call sort_entries(entries)
    end subroutine read_directory

    ! Das Benutzerverzeichnis aus HOME, ohne Schrägstrich am Ende; leer, wenn HOME fehlt oder nicht absolut ist.
    function home_directory() result(home)
        character(len=:), allocatable :: home

        integer :: length, status

        home = ''
        call get_environment_variable('HOME', length=length, status=status)
        if (status /= 0 .or. length <= 0) return
        home = repeat(' ', length)
        call get_environment_variable('HOME', home, status=status)
        if (status /= 0) then
            home = ''
            return
        end if
        do while (len(home) > 1)
            if (home(len(home):len(home)) /= "/") exit
            home = home(:len(home) - 1)
        end do
        if (home(1:1) /= '/') home = ''
    end function home_directory

    ! Ob ein Pfadteil genau .. lautet: Ein solcher Pfad führte aus dem Projekt heraus.
    function escapes_project(path) result(escapes)
        character(len=*), intent(in) :: path
        logical :: escapes

        integer :: at, finish

        escapes = .false.
        at = 1
        do
            finish = index(path(at:), "/")
            if (finish == 0) then
                if (path(at:) == "..") escapes = .true.
                return
            end if
            if (path(at:at + finish - 2) == "..") escapes = .true.
            at = at + finish
            if (at > len(path)) return
        end do
    end function escapes_project

    ! Shellsort über die Namen: schnell genug für Verzeichnisse und ohne zweiten Speicher für die ganze Liste.
    subroutine sort_entries(entries)
        type(directory_entry), intent(inout) :: entries(:)
        type(directory_entry) :: temporary
        integer :: gap, index, other

        gap = size(entries) / 2
        do while (gap > 0)
            do index = gap + 1, size(entries)
                temporary = entries(index)
                other = index
                do while (other > gap)
                    if (entries(other - gap)%name <= temporary%name) exit
                    entries(other) = entries(other - gap)
                    other = other - gap
                end do
                entries(other) = temporary
            end do
            gap = gap / 2
        end do
    end subroutine sort_entries

    ! Öffnet ein Projektverzeichnis als Arbeitsbereich der Werkzeuge. Der Pfad darf absolut sein; ein
    ! Pfadteil .. ist abgelehnt, weil er aus dem angegebenen Projekt führte. Verlangt eine project.game im Verzeichnis.
    ! Scheitert der Aufruf, bleibt der bisherige Arbeitsbereich geöffnet.
    function open_workspace(directory, error) result(ok)
        character(len=*), intent(in) :: directory
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        character(len=:), allocatable :: normalized
        logical :: exists

        ok = .false.
        error = ''
        if (len(directory) == 0) then
            error = 'Arbeitsbereich: leerer Pfad'
            return
        end if
        if (escapes_project(directory)) then
            error = "Arbeitsbereich '" // directory // "': der Pfad führt mit .. aus dem Projekt"
            return
        end if
        normalized = workspace_form(directory)
        exists = project_file_exists(normalized)
        if (.not. exists) then
            error = "Arbeitsbereich '" // normalized // "': project.game fehlt oder ist nicht lesbar"
            return
        end if
        call set_workspace_root(normalized)
        ok = .true.
    end function open_workspace

    ! Eine Form je Projekt, gleich ob absolut oder relativ angegeben. Schrägstriche am Ende und führende „./“ fallen
    ! weg; ein absoluter Pfad unter dem Arbeitsverzeichnis der Engine wird relativ (wie ihn Prüfläufe und die Liste der
    ! zuletzt geöffneten Projekte ohnehin führen).
    function workspace_form(directory) result(normalized)
        character(len=*), intent(in) :: directory
        character(len=:), allocatable :: normalized

        character(len=4096) :: current
        character(len=:), allocatable :: base
        integer :: status

        normalized = directory
        do while (len(normalized) > 1)
            if (normalized(len(normalized):len(normalized)) /= "/") exit
            normalized = normalized(:len(normalized) - 1)
        end do
        do while (len(normalized) > 2)
            if (normalized(1:2) /= "./") exit
            normalized = normalized(3:)
        end do
        if (len(normalized) < 2) return
        if (normalized(1:1) /= "/") return
        call getcwd(current, status)
        if (status /= 0) return
        base = trim(current)
        if (len(base) < 2) return
        if (base(len(base):len(base)) == "/") base = base(:len(base) - 1)
        if (len(normalized) <= len(base) + 1) return
        if (normalized(:len(base) + 1) == base // "/") normalized = normalized(len(base) + 2:)
    end function workspace_form

    ! Ob path ein absoluter Pfad unter der Wurzel des Arbeitsbereichs ist (was workspace-file für ein Projekt
    ! außerhalb des Arbeitsverzeichnisses der Engine liefert); ohne Pfadteil .. und nur bei absoluter Wurzel.
    logical function inside_workspace(path)
        character(len=*), intent(in) :: path

        character(len=:), allocatable :: base

        inside_workspace = .false.
        base = workspace_directory()
        if (len(base) < 2 .or. len(path) <= len(base) + 1) return
        if (base(1:1) /= "/") return
        if (path(:len(base) + 1) /= base // "/") return
        if (escapes_project(path)) return
        if (index(path, achar(0)) > 0) return
        inside_workspace = .true.
    end function inside_workspace

    ! Der Pfad im Dateisystem zu path innerhalb des Arbeitsbereichs; die Datei muss nicht bestehen. Absolute Pfade
    ! und Pfadteile .. sind abgelehnt, und es wird nur unter der Projektwurzel gesucht (nicht in Anwendung oder
    ! Engine): workspace-file bleibt im Projekt, auch wenn eine andere Wurzel die Datei hat.
    subroutine workspace_file(path, resolved, error)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: resolved
        character(len=:), allocatable, intent(out) :: error

        character(len=:), allocatable :: base

        resolved = ''
        error = ''
        if (.not. project_relative(path, 'Arbeitsbereich', error)) return
        base = workspace_directory()
        if (len(base) == 0) then
            error = 'Arbeitsbereich: kein Projekt geöffnet (--open oder open-workspace)'
            return
        end if
        resolved = under(base, path)
    end subroutine workspace_file

    ! Angaben zu einem Pfad, der wie bei Assets aufgelöst wird (Arbeitsbereich, dann Anwendung, dann Engine). Die
    ! Änderungszeit kommt in ganzen Sekunden seit 1970 (UTC); Nanosekunden trüge LuaJIT nicht genau.
    subroutine file_information(path, details, error)
        character(len=*), intent(in) :: path
        type(file_details), intent(out) :: details
        character(len=:), allocatable, intent(out) :: error

        details = file_details()
        error = ''
        ! Ein Pfad aus workspace-file eines Projekts außerhalb des Arbeitsverzeichnisses ist absolut und gilt.
        if (inside_workspace(path)) then
            call describe_path(path, path, details, error)
            return
        end if
        if (.not. project_relative(path, 'Datei', error)) return
        call describe_path(path, asset_path(path), details, error)
    end subroutine file_information

    ! Angaben zu einem Pfad mit absoluter Angabe, wo auch immer er liegt (nur Lesen, wie file_information).
    subroutine absolute_file_information(path, details, error)
        character(len=*), intent(in) :: path
        type(file_details), intent(out) :: details
        character(len=:), allocatable, intent(out) :: error

        details = file_details()
        error = ''
        if (.not. absolute_path(path, 'Datei', error)) return
        call describe_path(path, path, details, error)
    end subroutine absolute_file_information

    subroutine describe_path(path, resolved, details, error)
        character(len=*), intent(in) :: path, resolved
        type(file_details), intent(inout) :: details
        character(len=:), allocatable, intent(out) :: error

        type(sdl_path_info) :: information

        error = ''
        if (.not. path_information(resolved, information)) then
            error = "Datei '" // path // "': " // sdl_get_error()
            return
        end if
        select case (information%path_type)
        case (SDL_PATHTYPE_FILE)
            details%kind = ENTRY_FILE
        case (SDL_PATHTYPE_DIRECTORY)
            details%kind = ENTRY_DIRECTORY
        case default
            details%kind = ENTRY_OTHER
        end select
        details%bytes = information%size
        details%modified = information%modify_time / 1000000000_c_int64_t
    end subroutine describe_path

    ! Prüft einen absoluten Pfad der Lese-Zugänge: nicht leer, beginnt mit /, enthält kein NUL-Zeichen.
    logical function absolute_path(path, what, error)
        character(len=*), intent(in) :: path, what
        character(len=:), allocatable, intent(out) :: error

        error = ''
        absolute_path = .false.
        if (len(path) == 0) then
            error = what // ': leerer Pfad'
            return
        end if
        if (path(1:1) /= '/') then
            error = what // " '" // path // "': nur absolute Pfade (mit / am Anfang)"
            return
        end if
        if (index(path, achar(0)) > 0) then
            error = what // ': der Pfad enthält ein NUL-Zeichen'
            return
        end if
        absolute_path = .true.
    end function absolute_path

    ! Prüft einen Pfad, der im Projekt bleiben muss: nicht leer, nicht absolut, ohne Pfadteil ..; what (etwa
    ! „Verzeichnis“) steht am Anfang der Ursache.
    logical function project_relative(path, what, error)
        character(len=*), intent(in) :: path, what
        character(len=:), allocatable, intent(out) :: error

        error = ''
        project_relative = .false.
        if (len(path) == 0) then
            error = what // ': leerer Pfad'
            return
        end if
        if (path(1:1) == '/') then
            error = what // " '" // path // "': absolute Pfade führen aus dem Projekt"
            return
        end if
        if (escapes_project(path)) then
            error = what // " '" // path // "': der Pfad führt mit .. aus dem Projekt"
            return
        end if
        project_relative = .true.
    end function project_relative

    ! base und path mit genau einem Schrägstrich dazwischen.
    pure function under(base, path) result(full)
        character(len=*), intent(in) :: base, path
        character(len=:), allocatable :: full

        full = base // "/" // path
        if (len(base) > 0) then
            if (base(len(base):len(base)) == "/") full = base // path
        end if
    end function under

    ! Öffnet Fenster und GPU-Device (Vulkan). gpu_debug schaltet die Prüfungen von SDL und die
    ! Vulkan-Validierung ein, sofern installiert. Bei Fehlern wird die Ursache ausgegeben und aufgeräumt.
    ! unattended ist für Prüfläufe: Das Fenster verlangt keinen Tastaturfokus, und Tastendrücke werden ignoriert,
    ! damit Eingaben am Rechner weder den Lauf verändern noch im Prüffenster landen.
    ! headless öffnet weder Fenster noch Gerät (Betrieb ohne Grafik); Ereignisse und Gamepads gibt es weiter.
    ! fullscreen öffnet das Fenster gleich im Vollbild (randlos, in der Auflösung des Bildschirms); width und height
    ! sind dann die Größe, in die es aus dem Vollbild zurückkehrt.
    ! own_frame (window-decoration = own): Fenster ohne Rahmen des Systems, Verschieben und Größe über die Trefferzonen
    ! aus window_frame.f90 (SDL_SetWindowHitTest); ohne die Angabe der Rahmen des Systems.
    function open(self, title, width, height, gpu_debug, unattended, headless, fullscreen, high_density, own_frame) &
        result(ok)
        class(game_window), intent(inout) :: self
        character(len=*), intent(in) :: title
        integer, intent(in) :: width, height
        logical, intent(in) :: gpu_debug, unattended
        logical, intent(in), optional :: headless, fullscreen, high_density, own_frame
        logical :: ok, validation_ready

        integer(sdl_window_flags) :: flags

        ok = .false.
        self%headless = .false.
        if (present(headless)) self%headless = headless
        self%wanted_size = [max(width, 1), max(height, 1)]
        ! Die Skript-API meldet die verlangte Leiste auch ohne Fenster, damit eine Oberfläche dieselben Zonen setzt.
        if (present(own_frame)) call frame_request(own_frame)
        if (self%headless) then
            if (.not. sdl_init(SDL_INIT_EVENTS)) then
                print '(2a)', "SDL_Init: ", sdl_get_error()
                return
            end if
        else
            if (.not. sdl_init(SDL_INIT_VIDEO)) then
                print '(2a)', "SDL_Init: ", sdl_get_error()
                return
            end if
            video_started = .true.
        end if
        self%sdl_started = .true.
        ! Ohne Gamepad-Unterstützung läuft alles andere weiter.
        if (.not. sdl_init_sub_system(SDL_INIT_GAMEPAD)) print '(2a)', "Hinweis: keine Gamepads: ", sdl_get_error()

        self%unattended = unattended
        if (self%headless) then
            ok = .true.
            return
        end if
        flags = SDL_WINDOW_RESIZABLE
        if (unattended) flags = ior(flags, SDL_WINDOW_NOT_FOCUSABLE)
        ! high-density in project.game zeichnet die Szene in den Bildpunkten des Fensters statt in seinen logischen
        ! Einheiten; ohne den Schlüssel in logischen Einheiten.
        if (present(high_density)) then
            if (high_density) flags = ior(flags, SDL_WINDOW_HIGH_PIXEL_DENSITY)
        end if
        if (present(own_frame)) then
            if (own_frame) flags = ior(flags, SDL_WINDOW_BORDERLESS)
        end if
        ! Ein Lauf ohne Aufsicht in einem echten Fenster nimmt dem Nutzer nicht den Bildschirm; ohne Fenster
        ! (Treiber offscreen) darf er es versuchen.
        fullscreen_allowed = .not. unattended .or. video_driver() == "offscreen"
        if (present(fullscreen)) then
            if (fullscreen .and. fullscreen_allowed) flags = ior(flags, SDL_WINDOW_FULLSCREEN)
            if (fullscreen .and. .not. fullscreen_allowed) then
                print '(a)', "Vollbild: nicht in einem Lauf ohne Aufsicht (FEN_UNATTENDED) mit echtem Fenster."
            end if
        end if
        self%window = sdl_create_window(f_c_str(title), width, height, flags)
        if (.not. c_associated(self%window)) then
            print '(2a)', "SDL_CreateWindow: ", sdl_get_error()
            call self%close()
            return
        end if
        ! Der Rückruf findet über den Fensterzeiger seinen Platz (0: Hauptfenster).
        call frame_bind(0, self%window)
        ! Eigene Leiste: Der Fenstermanager verschiebt und ändert die Größe über die Zonen des Rückrufs. Der Treiber
        ! offscreen kennt keine Trefferabfrage; dann bleibt es bei einem Hinweis.
        if (present(own_frame)) then
            if (own_frame) then
                if (.not. sdl_set_window_hit_test(self%window, frame_hit_test, self%window)) &
                    print '(2a)', "Hinweis: eigene Fensterleiste ohne Trefferzonen (SDL_SetWindowHitTest): ", sdl_get_error()
            end if
        end if

        ! Mit Prüfschicht: Ihre Meldungen gehen in eine Datei, die validation_log je Bild liest und zusammenfasst.
        if (gpu_debug) call validation_begin()
        self%device = sdl_create_gpu_device(SDL_GPU_SHADERFORMAT_SPIRV, logical(gpu_debug, c_bool), f_c_str("vulkan"))
        call validation_device_ready(validation_ready)
        if (.not. validation_ready) then
            call self%close()
            error stop "Prüfschicht: Umgebung oder Standardausgabe nicht wiederhergestellt"
        end if
        if (.not. c_associated(self%device)) then
            print '(2a)', "SDL_CreateGPUDevice: ", sdl_get_error()
            ! Ohne Vulkan-Gerät (Treiber fehlt, ICD kaputt, Karte ohne Vulkan) läuft nichts mit Bild; was der Nutzer
            ! prüfen kann, in einer Zeile.
            if (process_file_size_limited()) then
                print '(a)', "Hinweis: Eine Grenze der Dateigröße ist gesetzt (ulimit -f); Vulkan-Treiber brauchen beim " // &
                    "Start große Dateien im Speicher. Ohne die Grenze starten, oder ohne Grafik mit --headless"
            else
                print '(a)', "Kein Grafikgerät mit Vulkan: Treiber prüfen (vulkaninfo --summary); ohne Grafik startet " // &
                    "das Programm mit --headless"
            end if
            call self%close()
            return
        end if

        if (.not. sdl_claim_window_for_gpu_device(self%device, self%window)) then
            print '(2a)', "SDL_ClaimWindowForGPUDevice: ", sdl_get_error()
            call self%close()
            return
        end if
        call note_gpu_properties(self%device)

        ! Swapchain im sRGB-Format: Die Shader rechnen linear, die GPU wandelt beim Schreiben.
        ! Bietet der Treiber das nicht an, bleibt es beim Standard, und der Renderer rechnet am Ende selbst um
        ! (shaders/present.frag).
        if (sdl_window_supports_gpu_swapchain_composition(self%device, self%window, &
                                                                SDL_GPU_SWAPCHAINCOMPOSITION_SDR_LINEAR)) then
            self%composition = SDL_GPU_SWAPCHAINCOMPOSITION_SDR_LINEAR
            if (.not. sdl_set_gpu_swapchain_parameters(self%device, self%window, self%composition, &
                                                       SDL_GPU_PRESENTMODE_VSYNC)) then
                print '(2a)', "SDL_SetGPUSwapchainParameters: ", sdl_get_error()
                call self%close()
                return
            end if
        else
            print '(a)', "Hinweis: Der Treiber bietet keine lineare Swapchain an; die Engine rechnet die Farben selbst um."
        end if

        ok = .true.
    end function open

    ! Gibt alles frei, was open angelegt hat. GPU-Objekte der Engine müssen vorher freigegeben sein.
    ! Liest Achsen und Tasten des Gamepads. Ist keines offen, wird etwa einmal pro Sekunde nach einem gesucht.
    subroutine read_gamepad(self, input)
        class(game_window), intent(inout) :: self
        type(input_state), intent(inout) :: input

        integer, parameter :: SEARCH_INTERVAL = 60
        type(c_ptr) :: list
        integer(c_int32_t), pointer :: ids(:)
        integer(c_int) :: count
        integer :: i
        logical :: down

        if (c_associated(self%gamepad)) then
            if (.not. sdl_gamepad_connected(self%gamepad)) then
                call rumble_set_pad(c_null_ptr)
                call sdl_close_gamepad(self%gamepad)
                self%gamepad = c_null_ptr
                print '(a)', "Gamepad getrennt"
            end if
        end if
        if (.not. c_associated(self%gamepad)) then
            input%pad_connected = .false.
            input%pad_axis = 0.0_c_float
            input%pad_down = .false.
            self%pad_search = self%pad_search - 1
            if (self%pad_search > 0) return
            self%pad_search = SEARCH_INTERVAL
            list = sdl_get_gamepads(count)
            if (c_associated(list)) then
                if (count > 0) then
                    call c_f_pointer(list, ids, [count])
                    ! Mit --virtual-pad nur das virtuelle: Ein echtes Gamepad des Nutzers rumpelt im Prüflauf nicht.
                    if (virtual_pad_attached()) then
                        self%gamepad = sdl_open_gamepad(virtual_pad_id())
                    else
                        self%gamepad = sdl_open_gamepad(ids(1))
                    end if
                    if (c_associated(self%gamepad)) print '(a)', "Gamepad verbunden"
                    call rumble_set_pad(self%gamepad)
                end if
                call sdl_free_memory(list)
            end if
            if (.not. c_associated(self%gamepad)) return
        end if

        input%pad_connected = .true.
        do i = 0, PAD_AXES - 1
            input%pad_axis(i) = max(-1.0_c_float, real(sdl_get_gamepad_axis(self%gamepad, int(i, c_int)), c_float) / 32767.0_c_float)
        end do
        do i = 0, PAD_BUTTONS - 1
            down = sdl_get_gamepad_button(self%gamepad, int(i, c_int))
            if (down .and. .not. input%pad_down(i)) input%pad_went_down(i) = .true.
            input%pad_down(i) = down
        end do
    end subroutine read_gamepad

    ! Fängt die Maus im Fenster: Der Zeiger verschwindet, und die Maus meldet nur noch Bewegung, ohne an den
    ! Fensterrand zu stoßen (für eine Kamera, die der Maus folgt). Mit .false. ist sie wieder frei.
    subroutine capture_mouse(self, captured)
        class(game_window), intent(inout) :: self
        logical, intent(in) :: captured

        if (.not. c_associated(self%window) .or. self%unattended) return
        if (.not. sdl_set_window_relative_mouse_mode(self%window, logical(captured, c_bool))) then
            print '(2a)', "SDL_SetWindowRelativeMouseMode: ", sdl_get_error()
        end if
    end subroutine capture_mouse

    subroutine close(self)
        class(game_window), intent(inout) :: self
        logical :: validation_ok

        ! Eigene Fensterleiste: die letzten Zeilen der Diagnose (frame_set_trace), damit das Ende eines Tests steht.
        call frame_trace_flush()
        ! Die Bindung des Fensters gilt nur, solange es steht.
        call frame_unbind(0)
        if (c_associated(self%device) .and. c_associated(self%window)) then
            call sdl_release_window_from_gpu_device(self%device, self%window)
        end if
        ! Beide Motorpaare ausdrücklich anhalten: SDL tut das beim Schließen nur für Aufträge mit Ablaufzeit.
        if (virtual_pad_attached()) print '(a)', "Virtuelles Gamepad: Programmende"
        call rumble_stop()
        call rumble_set_pad(c_null_ptr)
        if (c_associated(self%gamepad)) call sdl_close_gamepad(self%gamepad)
        self%gamepad = c_null_ptr
        if (c_associated(self%device)) call sdl_destroy_gpu_device(self%device)
        ! Was die Prüfschicht gemeldet hat, auch beim Freigeben: die Summe je Art.
        call validation_finish(ok=validation_ok)
        if (c_associated(self%window)) call sdl_destroy_window(self%window)
        if (self%sdl_started) call sdl_quit()
        self%device = c_null_ptr
        self%window = c_null_ptr
        self%sdl_started = .false.
        video_started = .false.
        if (.not. validation_ok) error stop 1
    end subroutine close

    ! Arbeitet alle wartenden SDL-Ereignisse ab und führt in keys_down nach, welche Tasten gedrückt sind
    ! (Index ist der SDL-Scancode).
    ! keys_down führt den Stand der Tasten fort. went_down merkt sich zusätzlich jede Taste, die seit dem letzten
    ! Löschen gedrückt wurde, auch wenn sie schon wieder oben ist; der Aufrufer löscht es, wenn er es verbraucht hat.
    function poll(self, keys_down, went_down, input) result(events)
        class(game_window), intent(inout) :: self
        logical, intent(inout) :: keys_down(0:), went_down(0:)
        type(input_state), intent(inout) :: input
        type(frame_events) :: events

        type(sdl_event) :: event
        integer :: button
        character, pointer :: typed_bytes(:)
        logical(c_bool) :: ignored
        integer(c_int) :: window_width, window_height
        real(c_float) :: density, scale
        integer(sdl_window_flags) :: flags
        integer(c_int64_t) :: now
        logical :: own_frame, counted, window_known, close_taken
        integer(c_int) :: window_x, window_y
        integer :: entered, checked
        character(len=64) :: place, note

        input%scale_changed = .false.
        if (self%headless) then
            input%window_size = real(self%wanted_size, c_float)
        else
            if (.not. c_associated(self%window)) return
            ! Die Engine rechnet überall in Bildpunkten des Ziels; ohne high-density ist das dieselbe Zahl wie die
            ! Fenstergröße. Die Maus kommt dagegen in logischen Einheiten und wird mit der Pixeldichte umgerechnet.
            if (sdl_get_window_size_in_pixels(self%window, window_width, window_height)) then
                input%window_size = real([max(window_width, 1_c_int), max(window_height, 1_c_int)], c_float)
            end if
            density = sdl_get_window_pixel_density(self%window)
            if (.not. density > 0.0_c_float) density = 1.0_c_float
            scale = sdl_get_window_display_scale(self%window)
            if (.not. scale > 0.0_c_float) scale = 1.0_c_float
            if (scale /= input%display_scale) then
                input%display_scale = scale
                input%scale_changed = .true.
            end if
            input%mouse_density = density
            ! Eigene Fensterleiste: Größe in Punkten (Einheit der Trefferabfrage) und Zustand für den Rückruf.
            if (frame_requested()) then
                if (sdl_get_window_size(self%window, window_width, window_height)) then
                    flags = sdl_get_window_flags(self%window)
                    call frame_set_window(real(window_width, c_float), real(window_height, c_float), &
                                          iand(flags, SDL_WINDOW_MAXIMIZED) /= 0, iand(flags, SDL_WINDOW_FULLSCREEN) /= 0)
                end if
            end if
        end if
        call validation_poll()
        ! Eigene Fensterleiste: Uhr für die Pause der Ziehflächen nach einem ersten Druck (window_frame.f90).
        own_frame = frame_requested() .and. .not. self%headless
        close_taken = .false.
        now = 0_c_int64_t
        if (own_frame) then
            now = int(sdl_get_ticks(), c_int64_t)
            checked = frame_tick(now)
            if (checked /= CHECK_NONE) call frame_trace(now, "ohne Bewegung", -1.0_c_float, -1.0_c_float, &
                                                        frame_check_note(checked))
        end if
        do while (sdl_poll_event(event))
            events%count = events%count + 1
            select case (event%type)
            case (SDL_EVENT_QUIT)
                ! Schließen des Fensters oder ein Signal (SIGTERM): SDL schickt beim letzten Fenster SDL_EVENT_QUIT.
                ! Wartet der Schließwunsch des Fensters auf das Skript, gehört das SDL_EVENT_QUIT, das SDL ihm im
                ! selben Durchlauf nachschickt, zu ihm; ein Signal (SIGTERM) beendet weiter.
                if (.not. close_taken) events%quit = .true.
            case (SDL_EVENT_WINDOW_CLOSE_REQUESTED)
                ! Mit set-window-close-asks wartet der Wunsch auf das Skript (Rückfrage bei ungespeicherten
                ! Dokumenten), das dann quit ruft; sonst folgt ihm SDL_EVENT_QUIT im selben Durchlauf.
                if (frame_close_asks()) then
                    call frame_note_close()
                    close_taken = .true.
                end if
            case (SDL_EVENT_KEY_DOWN)
                if (self%unattended) cycle
                if (event%key%key == SDLK_F1 .and. self%console_allowed .and. &
                    dev_key_owned(self%dev_key_rule, int(event%key%mod))) then
                    self%console_open = .not. self%console_open
                    if (self%console_open) then
                        ignored = sdl_start_text_input(self%window)
                        ! Was gerade gehalten wird, gilt als losgelassen: Das Loslassen sähe das Spiel nicht mehr.
                        keys_down = .false.
                    else
                        ignored = sdl_stop_text_input(self%window)
                    end if
                    self%text_active = self%console_open
                    cycle
                end if
                ! Die Tasten der Zeit zum Hinsehen gehören im Entwicklungsmodus der Engine, auch bei offener Konsole,
                ! und nur bei den Umschaltern, die project.game `dev-keys` nennt. Gehalten wiederholt sich nur der
                ! Einzelschritt.
                if (self%console_allowed .and. dev_key_owned(self%dev_key_rule, int(event%key%mod))) then
                    button = time_key_of(event%key%key)
                    ! Mit Umschalt ist F8 die Merktaste: festhalten statt anhalten.
                    if (button == TIME_KEY_PAUSE .and. iand(int(event%key%mod), int(SDL_KMOD_SHIFT)) /= 0) then
                        if (.not. event%key%repeat) events%remember_requested = .true.
                        cycle
                    end if
                    if (button /= 0) then
                        if (button == TIME_KEY_STEP .or. .not. event%key%repeat) events%time_key = button
                        cycle
                    end if
                end if
                if (self%console_open) then
                    select case (event%key%key)
                    case (SDLK_ESCAPE)
                        self%console_open = .false.
                        ignored = sdl_stop_text_input(self%window)
                        self%text_active = .false.
                    case (SDLK_RETURN, SDLK_KP_ENTER)
                        call type_text(CONSOLE_ENTER)
                    case (SDLK_BACKSPACE)
                        call type_text(CONSOLE_BACK)
                    case (SDLK_UP)
                        call type_text(CONSOLE_UP)
                    case (SDLK_DOWN)
                        call type_text(CONSOLE_DOWN)
                    end select
                    cycle
                end if
                ! Ein Skript nimmt Text an: Die Tasten zum Bearbeiten kommen als Steuerzeichen zum Getippten (auch bei
                ! gehaltener Taste, so oft das System sie wiederholt); das Spiel sieht sie trotzdem.
                if (self%text_wanted) then
                    if (self%text_structured) then
                        call structured_key(event%key%key, int(event%key%mod))
                    else
                        select case (event%key%key)
                        case (SDLK_BACKSPACE)
                            call type_text(CONSOLE_BACK)
                        case (SDLK_DELETE)
                            call type_text(TYPED_DELETE)
                        case (SDLK_LEFT)
                            call type_text(TYPED_LEFT)
                        case (SDLK_RIGHT)
                            call type_text(TYPED_RIGHT)
                        case (SDLK_HOME)
                            call type_text(TYPED_HOME)
                        case (SDLK_END)
                            call type_text(TYPED_END)
                        case (SDLK_RETURN, SDLK_KP_ENTER)
                            call type_text(CONSOLE_ENTER)
                        case (SDLK_V)
                            if (iand(int(event%key%mod), int(SDL_KMOD_CTRL)) /= 0) call paste()
                        end select
                    end if
                end if
                if (event%key%key == SDLK_ESCAPE .and. self%escape_quits) events%quit = .true.
                if (event%key%key == SDLK_F5) events%reload_requested = .true.
                if (event%key%key == SDLK_F6) events%assets_requested = .true.
                if (event%key%key == SDLK_F3) events%stats_requested = .true.
                if (event%key%key == SDLK_F4) events%views_requested = .true.
                if (event%key%scancode >= 0 .and. event%key%scancode < size(keys_down)) then
                    keys_down(event%key%scancode) = .true.
                    went_down(event%key%scancode) = .true.
                    if (event%key%repeat .and. event%key%scancode < size(input%key_repeat)) &
                        input%key_repeat(event%key%scancode) = .true.
                end if
            case (SDL_EVENT_KEY_UP)
                if (self%unattended) cycle
                if (event%key%scancode >= 0 .and. event%key%scancode < size(keys_down)) then
                    keys_down(event%key%scancode) = .false.
                end if
            case (SDL_EVENT_TEXT_INPUT)
                if (self%unattended .or. .not. c_associated(event%text%text)) cycle
                if (.not. (self%console_open .or. self%text_wanted)) cycle
                call c_f_pointer(event%text%text, typed_bytes, [int(c_strlen(event%text%text))])
                do button = 1, size(typed_bytes)
                    call type_text(typed_bytes(button))
                end do
            case (SDL_EVENT_TEXT_EDITING)
                ! Vorschlag des IME: Der bearbeitete Text steht an der Schreibmarke, seine Auswahl in start/length.
                ! Nur im ausführlichen Textbetrieb; sonst wird der Vorschlag nicht gelesen.
                if (self%unattended .or. .not. self%text_wanted .or. .not. self%text_structured) cycle
                events%composing_changed = .true.
                events%composing_length = 0
                events%composing_start = -1
                events%composing_select = -1
                if (c_associated(event%edit%text)) then
                    call c_f_pointer(event%edit%text, typed_bytes, [int(c_strlen(event%edit%text))])
                    events%composing_length = min(size(typed_bytes), len(events%composing))
                    if (events%composing_length > 0) &
                        events%composing(1:events%composing_length) = achar(0)
                    do button = 1, events%composing_length
                        events%composing(button:button) = typed_bytes(button)
                    end do
                end if
                events%composing_start = int(event%edit%start)
                events%composing_select = int(event%edit%length)
            case (SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED)
                ! Der Bildschirm des Fensters hat seine Skalierung gewechselt (Bildschirm gewechselt, Anzeige
                ! umgestellt). Die nächste Abfrage oben setzt den neuen Wert; hier gilt das Ereignis schon.
                input%scale_changed = .true.
            case (SDL_EVENT_WINDOW_RESIZED, SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED)
                ! Ein Ziehen am Fensterrand liefert je Bild mehrere Größenereignisse. Die Oberfläche (Bereiche,
                ! Teiler, Fenster) soll ihnen im selben Bild folgen, nicht erst dem letzten Stand des nächsten
                ! Bildes: Die Bildpunkte des Ereignisses gelten sofort, sonst wird die Größe gleich abgefragt.
                if (self%headless) cycle
                if (event%type == SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED .and. event%window%data1 > 0 &
                    .and. event%window%data2 > 0) then
                    input%window_size = real([event%window%data1, event%window%data2], c_float)
                else if (sdl_get_window_size_in_pixels(self%window, window_width, window_height)) then
                    input%window_size = real([max(window_width, 1_c_int), max(window_height, 1_c_int)], c_float)
                end if
            case (SDL_EVENT_MOUSE_MOTION)
                if (self%unattended) cycle
                if (own_frame) call frame_motion(event%motion%timestamp, event%motion%x, event%motion%y)
                input%mouse_motion = input%mouse_motion + [event%motion%xrel, event%motion%yrel] * input%mouse_density
                input%mouse_position = [event%motion%x, event%motion%y] * input%mouse_density
            case (SDL_EVENT_MOUSE_BUTTON_DOWN, SDL_EVENT_MOUSE_BUTTON_UP)
                if (self%unattended) cycle
                button = int(event%button%button)
                if (own_frame .and. button == 1) call frame_button(event%button)
                if (button >= 1 .and. button <= MOUSE_BUTTONS) then
                    input%mouse_down(button) = event%type == SDL_EVENT_MOUSE_BUTTON_DOWN
                    if (input%mouse_down(button)) input%mouse_went_down(button) = .true.
                    if (input%mouse_down(button)) input%mouse_clicks(button) = int(event%button%clicks)
                end if
            case (SDL_EVENT_WINDOW_MOUSE_LEAVE, SDL_EVENT_WINDOW_MOUSE_ENTER)
                if (.not. own_frame .or. self%unattended) cycle
                ! Lage des Fensters zum Vergleich vor und nach einem Zug (unter Wayland meist ohne Auskunft: 0, 0).
                window_known = sdl_get_window_position(self%window, window_x, window_y)
                write (place, '(a, i0, a, i0)') "Fenster bei ", window_x, ",", window_y
                if (.not. window_known) place = "Fenster ohne Lage"
                if (event%type == SDL_EVENT_WINDOW_MOUSE_LEAVE) then
                    counted = frame_pointer_left(event_ms(event%window%timestamp), [int(window_x), int(window_y)], &
                                                 window_known)
                    note = "kein Druck"
                    if (counted) note = "Druck (Zug beginnt), Pause"
                    if (counted .and. frame_leave_second()) note = "zweiter Druck (zählt, wenn er ein Klick ist)"
                    call frame_trace(event_ms(event%window%timestamp), "Zeiger verlässt das Fenster", -1.0_c_float, &
                                     -1.0_c_float, trim(note) // ", " // trim(place))
                else
                    entered = frame_pointer_entered(event_ms(event%window%timestamp), [int(window_x), int(window_y)], &
                                                    window_known)
                    if (entered == ENTER_PLAIN) then
                        note = "nach keinem Druck"
                    else if (entered == ENTER_CLICK) then
                        note = "Loslassen, vorläufig ein Klick"
                    else
                        note = "Zug (Fenster verschoben), Klickzustand weg"
                    end if
                    call frame_trace(event_ms(event%window%timestamp), "Zeiger betritt das Fenster", -1.0_c_float, &
                                     -1.0_c_float, trim(note) // ", " // trim(place))
                end if
            case (SDL_EVENT_MOUSE_WHEEL)
                if (self%unattended) cycle
                input%wheel = input%wheel + event%wheel%y
                input%wheel_x = input%wheel_x + event%wheel%x
            end select
        end do
        if (own_frame) call frame_trace_callback(now)
        ! Nach dem Abarbeiten der Liste noch einmal lesen. Was das Fenstersystem während des Durchlaufs gesetzt
        ! hat, ohne dass ein Ereignis dafür ankam, gilt damit auch in diesem Bild; die Abfrage oben stand davor.
        if (.not. self%headless .and. c_associated(self%window)) then
            if (sdl_get_window_size_in_pixels(self%window, window_width, window_height)) then
                if (window_width > 0 .and. window_height > 0) then
                    if (real(window_width, c_float) /= input%window_size(1) .or. &
                        real(window_height, c_float) /= input%window_size(2)) then
                        input%window_size = real([window_width, window_height], c_float)
                    end if
                end if
            end if
        end if
        ! Ohne Aufsicht kein echtes Gamepad (Tasten des Nutzers kämen sonst in den Prüflauf), wohl aber das virtuelle
        ! aus --virtual-pad (gamepad_rumble.f90).
        if (.not. self%unattended .or. virtual_pad_attached()) call read_gamepad(self, input)
        events%console_open = self%console_open

    contains

        ! Die Nummer TIME_KEY_* zu einer Taste oder 0.
        function time_key_of(key) result(number)
            integer(kind(event%key%key)), intent(in) :: key
            integer :: number

            number = 0
            if (key == SDLK_F8) number = TIME_KEY_PAUSE
            if (key == SDLK_F9) number = TIME_KEY_STEP
            if (key == SDLK_F7) number = TIME_KEY_SLOWER
            if (key == SDLK_F10) number = TIME_KEY_FASTER
            if (key == SDLK_F11) number = TIME_KEY_NORMAL
            if (key == SDLK_F2) number = TIME_KEY_CAMERA
        end function time_key_of

        ! Ausführlicher Textbetrieb: Bearbeitungstasten als eigene Steuerzeichen (TYPED_*). Einfügen liest das Skript
        ! selbst über die Zwischenablage, damit es die Auswahl ersetzen und seine Längengrenze achten kann.
        subroutine structured_key(key, mods)
            integer(kind(event%key%key)), intent(in) :: key
            integer, intent(in) :: mods

            logical :: shift, ctrl

            shift = iand(mods, int(SDL_KMOD_SHIFT)) /= 0
            ctrl = iand(mods, int(SDL_KMOD_CTRL)) /= 0
            select case (key)
            case (SDLK_BACKSPACE)
                call type_text(CONSOLE_BACK)
            case (SDLK_DELETE)
                call type_text(TYPED_DELETE)
            case (SDLK_LEFT)
                if (ctrl .and. shift) then
                    call type_text(TYPED_SELECT_WORD_LEFT)
                else if (ctrl) then
                    call type_text(TYPED_WORD_LEFT)
                else if (shift) then
                    call type_text(TYPED_SELECT_LEFT)
                else
                    call type_text(TYPED_LEFT)
                end if
            case (SDLK_RIGHT)
                if (ctrl .and. shift) then
                    call type_text(TYPED_SELECT_WORD_RIGHT)
                else if (ctrl) then
                    call type_text(TYPED_WORD_RIGHT)
                else if (shift) then
                    call type_text(TYPED_SELECT_RIGHT)
                else
                    call type_text(TYPED_RIGHT)
                end if
            case (SDLK_HOME)
                if (shift) then
                    call type_text(TYPED_SELECT_HOME)
                else
                    call type_text(TYPED_HOME)
                end if
            case (SDLK_END)
                if (shift) then
                    call type_text(TYPED_SELECT_END)
                else
                    call type_text(TYPED_END)
                end if
            case (SDLK_RETURN, SDLK_KP_ENTER)
                call type_text(CONSOLE_ENTER)
            case (SDLK_A)
                if (ctrl) call type_text(TYPED_SELECT_ALL)
            case (SDLK_C)
                if (ctrl) call type_text(TYPED_COPY)
            case (SDLK_X)
                if (ctrl) call type_text(TYPED_CUT)
            case (SDLK_V)
                if (ctrl) call type_text(TYPED_PASTE)
            case (SDLK_Z)
                if (ctrl) call type_text(TYPED_UNDO)
            end select
        end subroutine structured_key

        ! Hängt den Text der Zwischenablage an das Getippte an, ohne Steuerzeichen (aus Zeilenumbrüchen werden
        ! Leerzeichen).
        ! Eigene Fensterleiste: Druck und Loslassen der linken Taste für den Doppelklick und die Diagnose.
        subroutine frame_button(button_event)
            type(sdl_mouse_button_event), intent(in) :: button_event

            logical :: double

            if (button_event%down) then
                double = frame_button_down(event_ms(button_event%timestamp), button_event%x, button_event%y)
                call frame_trace(event_ms(button_event%timestamp), "Druck", button_event%x, button_event%y, &
                                 merge("Doppelklick erkannt", "                   ", double))
            else
                double = frame_button_up(event_ms(button_event%timestamp), button_event%x, button_event%y)
                call frame_trace(event_ms(button_event%timestamp), "Loslassen", button_event%x, button_event%y, &
                                 merge("Klick, Doppelklickzeit läuft", "                             ", double))
            end if
        end subroutine frame_button

        ! Eigene Fensterleiste: Bewegung; die erste nach dem Betreten prüft, ob der Klick doch ein Zug war.
        subroutine frame_motion(stamp, x, y)
            integer(c_int64_t), intent(in) :: stamp
            real(c_float), intent(in) :: x, y

            real(c_float) :: distance
            integer :: outcome
            character(len=16) :: amount

            distance = frame_note_pointer(x, y, outcome)
            if (distance < 0.0_c_float) return
            write (amount, '(f0.1)') distance
            call frame_trace(event_ms(stamp), "erste Bewegung", x, y, "Abstand zum Verlassen " // trim(amount) // &
                             ": " // frame_check_note(outcome))
        end subroutine frame_motion

        pure function event_ms(stamp) result(ms)
            integer(c_int64_t), intent(in) :: stamp
            integer(c_int64_t) :: ms

            ms = stamp / 1000000_c_int64_t
        end function event_ms

        subroutine paste()
            type(c_ptr) :: text
            character, pointer :: bytes(:)
            integer :: k

            text = sdl_get_clipboard_text_()
            if (.not. c_associated(text)) return
            call c_f_pointer(text, bytes, [int(c_strlen(text))])
            do k = 1, size(bytes)
                if (iachar(bytes(k)) == 10) then
                    call type_text(" ")
                else if (iachar(bytes(k)) >= 32 .and. iachar(bytes(k)) /= 127) then
                    call type_text(bytes(k))
                end if
            end do
            call sdl_free(text)
        end subroutine paste

        subroutine type_text(letter)
            character, intent(in) :: letter

            if (events%typed_length == len(events%typed)) return
            events%typed_length = events%typed_length + 1
            events%typed(events%typed_length:events%typed_length) = letter
        end subroutine type_text

    end function poll

    ! Wo das Fenster gerade steht (für die Bildrate im Hintergrund): WINDOW_FRONT, wenn es die Eingabe
    ! hat; WINDOW_BEHIND, wenn es sie verloren hat, aber zu sehen ist; WINDOW_HIDDEN, wenn es minimiert, verdeckt oder
    ! verborgen ist. Ohne Fenster (--headless), im Lauf ohne Aufsicht und mit dem Treiber offscreen immer WINDOW_FRONT:
    ! Dort gibt es keinen Fenstermanager, der Fokus vergäbe, und Prüfläufe sollen sich nicht danach richten.
    function window_state(self) result(state)
        class(game_window), intent(inout) :: self
        integer :: state

        integer(sdl_window_flags) :: flags

        state = WINDOW_FRONT
        if (self%headless .or. self%unattended .or. .not. c_associated(self%window)) return
        if (video_driver() == "offscreen") return
        flags = sdl_get_window_flags(self%window)
        if (iand(flags, SDL_WINDOW_INPUT_FOCUS) /= 0) self%was_focused = .true.
        if (iand(flags, ior(ior(SDL_WINDOW_MINIMIZED, SDL_WINDOW_OCCLUDED), SDL_WINDOW_HIDDEN)) /= 0) then
            state = WINDOW_HIDDEN
        else if (self%was_focused .and. iand(flags, SDL_WINDOW_INPUT_FOCUS) == 0) then
            state = WINDOW_BEHIND
        end if
    end function window_state

    ! Ob das Fenster schon einmal die Eingabe hatte (Rumpeln erst danach); ohne Fenster, ohne Aufsicht und mit dem
    ! Treiber offscreen immer wahr, wie window_state dort immer WINDOW_FRONT meldet. Zu rufen nach window_state.
    function focus_seen(self) result(seen)
        class(game_window), intent(in) :: self
        logical :: seen

        seen = .true.
        if (self%headless .or. self%unattended .or. .not. c_associated(self%window)) return
        if (video_driver() == "offscreen") return
        seen = self%was_focused
    end function focus_seen

    ! Eine Entwicklertaste (F1 bis F11 als SDL-Scancode, shift: Umschalt gehalten), die nicht aus dem Fenster kommt
    ! (Befehlskanal, Drehbuch: control_dev_key): wirkt wie der Druck im Fenster in poll, auch ohne Aufsicht. Anders
    ! als im Fenster sieht das Spiel F3 bis F6 dabei nicht als Taste. keys_down: die gehaltenen Tasten (die Konsole lässt sie beim Öffnen los wie poll).
    subroutine press_dev_key(self, scancode, shift, keys_down, events)
        class(game_window), intent(inout) :: self
        integer, intent(in) :: scancode
        logical, intent(in) :: shift
        logical, intent(inout) :: keys_down(0:)
        type(frame_events), intent(inout) :: events

        integer :: button
        logical(c_bool) :: ignored

        if (scancode < DEV_SCANCODE_FIRST .or. scancode > DEV_SCANCODE_LAST) return
        if (scancode == DEV_SCANCODE_FIRST) then
            if (.not. self%console_allowed) return
            ! Der Befehlskanal nennt von den Umschaltern nur Umschalt; sonst wirkt er wie ein Druck ohne.
            if (.not. dev_key_owned(self%dev_key_rule, merge(int(SDL_KMOD_SHIFT), 0, shift))) return
            self%console_open = .not. self%console_open
            if (c_associated(self%window)) then
                if (self%console_open) then
                    ignored = sdl_start_text_input(self%window)
                else
                    ignored = sdl_stop_text_input(self%window)
                end if
            end if
            if (self%console_open) keys_down = .false.
            self%text_active = self%console_open
            events%console_open = self%console_open
            return
        end if
        button = dev_time_key(scancode)
        if (self%console_allowed .and. button /= 0 .and. &
            dev_key_owned(self%dev_key_rule, merge(int(SDL_KMOD_SHIFT), 0, shift))) then
            if (button == TIME_KEY_PAUSE .and. shift) then
                events%remember_requested = .true.
            else
                events%time_key = button
            end if
            return
        end if
        if (self%console_open) return
        select case (scancode - DEV_SCANCODE_FIRST + 1)
        case (3)
            events%stats_requested = .true.
        case (4)
            events%views_requested = .true.
        case (5)
            events%reload_requested = .true.
        case (6)
            events%assets_requested = .true.
        end select
    end subroutine press_dev_key

    ! Nummer TIME_KEY_* zu einem Scancode F1 bis F11 (wie time_key_of in poll für die Tastencodes), sonst 0.
    pure function dev_time_key(scancode) result(number)
        integer, intent(in) :: scancode
        integer :: number

        select case (scancode - DEV_SCANCODE_FIRST + 1)
        case (8)
            number = TIME_KEY_PAUSE
        case (9)
            number = TIME_KEY_STEP
        case (7)
            number = TIME_KEY_SLOWER
        case (10)
            number = TIME_KEY_FASTER
        case (11)
            number = TIME_KEY_NORMAL
        case (2)
            number = TIME_KEY_CAMERA
        case default
            number = 0
        end select
    end function dev_time_key

    ! Ob F1, F2 und F7 bis F11 bei diesen Umschaltern (SDL-Maske) der Engine gehören.
    pure function dev_key_owned(rule, mods) result(owned)
        integer, intent(in) :: rule, mods
        logical :: owned

        integer :: pressed

        pressed = 0
        if (iand(mods, int(SDL_KMOD_CTRL)) /= 0) pressed = pressed + 1
        if (iand(mods, int(SDL_KMOD_SHIFT)) /= 0) pressed = pressed + 2
        if (iand(mods, int(SDL_KMOD_ALT)) /= 0) pressed = pressed + 4
        if (iand(mods, int(SDL_KMOD_GUI)) /= 0) pressed = pressed + 8
        owned = .true.
        if (rule == -1) then
            owned = .false.
        else if (rule >= 0) then
            owned = pressed == rule
        end if
    end function dev_key_owned

    ! Schaltet das Warten auf den Bildaufbau ein oder aus. Ohne VSync laufen die Frames so schnell wie möglich,
    ! was für Zeitmessungen gedacht ist: bevorzugt ganz ohne Synchronisation, sonst im Mailbox-Modus (der
    ! Compositor zeigt jeweils den neuesten Frame). Liefert .false., wenn der Treiber nichts davon anbietet.
    function set_vsync(self, enabled) result(ok)
        class(game_window), intent(in) :: self
        logical, intent(in) :: enabled
        logical :: ok

        integer(c_int), parameter :: WITHOUT_VSYNC(2) = [SDL_GPU_PRESENTMODE_IMMEDIATE, SDL_GPU_PRESENTMODE_MAILBOX]
        integer(c_int) :: mode
        integer :: i

        mode = SDL_GPU_PRESENTMODE_VSYNC
        ok = enabled
        if (.not. c_associated(self%device)) return
        if (.not. enabled) then
            do i = 1, size(WITHOUT_VSYNC)
                mode = WITHOUT_VSYNC(i)
                ok = sdl_window_supports_gpu_present_mode(self%device, self%window, mode)
                if (ok) exit
            end do
        end if
        if (ok) ok = sdl_set_gpu_swapchain_parameters(self%device, self%window, self%composition, mode)
    end function set_vsync

    ! Ob ein Skript Text annimmt. Jedes Bild aufzurufen: Hat die Konsole die Texteingabe beendet, beginnt sie hier
    ! wieder.
    subroutine set_text_input(self, wanted)
        class(game_window), intent(inout) :: self
        logical, intent(in) :: wanted

        logical(c_bool) :: ignored

        self%text_wanted = wanted
        if (.not. c_associated(self%window) .or. self%unattended .or. self%console_open) return
        if (wanted .and. .not. self%text_active) then
            ignored = sdl_start_text_input(self%window)
            self%text_active = .true.
        else if (self%text_active .and. .not. wanted) then
            ignored = sdl_stop_text_input(self%window)
            self%text_active = .false.
        end if
    end subroutine set_text_input

    ! Schaltet den ausführlichen Textbetrieb ein oder aus (siehe TYPED_* und frame_events%composing). Ohne ihn ist die
    ! Texteingabe genau wie bisher; die Umschaltung wirkt nur, solange ein Skript Text annimmt.
    subroutine set_text_editing(self, structured)
        class(game_window), intent(inout) :: self
        logical, intent(in) :: structured

        self%text_structured = structured
    end subroutine set_text_editing

    ! Rechteck der Schreibmarke in Bildpunkten des Fensters, damit das Fenstersystem die Kandidatenliste des IME
    ! dorthin setzt; cursor ist der Abstand der Schreibmarke von der linken Kante. Ohne Fenster ohne Wirkung.
    subroutine set_text_input_area(self, x, y, width, height, cursor)
        class(game_window), intent(in) :: self
        integer, intent(in) :: x, y, width, height, cursor

        type(sdl_rect), target :: area
        logical(c_bool) :: ignored

        if (.not. c_associated(self%window)) return
        area = sdl_rect(max(x, 0), max(y, 0), max(width, 1), max(height, 1))
        ignored = sdl_set_text_input_area(self%window, c_loc(area), int(cursor, c_int))
    end subroutine set_text_input_area

    ! Text der Zwischenablage (UTF-8): der des Systems, sonst der zuletzt von einem Skript gesetzte. Der Zeiger von
    ! SDL gehört SDL und wird sofort kopiert und freigegeben.
    function clipboard_text() result(text)
        character(len=:), allocatable :: text

        text = ''
        if (video_started) text = system_text(sdl_get_clipboard_text_())
        if (len(text) == 0 .and. allocated(clipboard_fallback)) text = clipboard_fallback
    end function clipboard_text

    ! Merkt Name des Geräts und Angaben des Treibers. Die Texte gehören SDL und werden kopiert, nicht freigegeben.
    subroutine note_gpu_properties(device)
        type(c_ptr), intent(in) :: device

        integer(sdl_properties_id) :: properties

        gpu_device_name = ''
        gpu_driver_name = ''
        gpu_driver_version = ''
        gpu_driver_info = ''
        properties = sdl_get_gpu_device_properties(device)
        if (properties == 0) return
        gpu_device_name = property_text(properties, "SDL.gpu.device.name")
        gpu_driver_name = property_text(properties, "SDL.gpu.device.driver_name")
        gpu_driver_version = property_text(properties, "SDL.gpu.device.driver_version")
        gpu_driver_info = property_text(properties, "SDL.gpu.device.driver_info")
    end subroutine note_gpu_properties

    ! Text einer Eigenschaft von SDL, leer, wenn sie fehlt (öffentlich für den Modultest gpu_property_check).
    function property_text(properties, name) result(text)
        integer(sdl_properties_id), intent(in) :: properties
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text

        type(c_ptr) :: pointer
        character(len=:), allocatable :: key

        text = ''
        key = f_c_str(name)
        if (.not. sdl_has_property(properties, key)) return
        pointer = sdl_get_string_property(properties, key, empty_c_string(1))
        if (c_associated(pointer)) call c_f_str_ptr(pointer, text)
        ! Mehrzeilige Angaben (manche Treiber) in eine Zeile, ohne Zeilenende am Schluss.
        text = trim(adjustl(text))
        do while (index(text, achar(10)) > 0)
            text(index(text, achar(10)):index(text, achar(10))) = ' '
        end do
        text = trim(text)
    end function property_text

    ! Grafikkarte und Treiber für „Über den Editor“: 1 Name des Geräts, 2 Name des Treibers, 3 Fassung des Treibers
    ! (ausführlich, etwa „Mesa 26.2.7“; sonst die kurze Fassung). Leer, wenn es kein Gerät gibt oder SDL nichts nennt.
    function gpu_description(kind) result(text)
        integer, intent(in) :: kind
        character(len=:), allocatable :: text

        text = ''
        select case (kind)
        case (1)
            if (allocated(gpu_device_name)) text = gpu_device_name
        case (2)
            if (allocated(gpu_driver_name)) text = gpu_driver_name
        case (3)
            if (allocated(gpu_driver_info)) text = gpu_driver_info
            if (len(text) == 0 .and. allocated(gpu_driver_version)) text = gpu_driver_version
        end select
    end function gpu_description

    ! Setzt die Zwischenablage; ohne Fenstersystem bleibt der Text hier für Prüfläufe lesbar.
    subroutine set_clipboard_text(text)
        character(len=*), intent(in) :: text

        logical(c_bool) :: ignored

        clipboard_fallback = text
        ! Ohne trim: f_c_str der Bindung schneidet Leerzeichen am Ende ab, und Einfügen verlöre sie.
        if (video_started) ignored = sdl_set_clipboard_text(text // c_null_char)
    end subroutine set_clipboard_text

    ! Die Auswahl unter Linux (primary selection): wie die Zwischenablage, mit eigenem Vorrat für Prüfläufe.
    function primary_selection_text() result(text)
        character(len=:), allocatable :: text

        text = ''
        if (video_started) text = system_text(sdl_get_primary_selection_text_())
        if (len(text) == 0 .and. allocated(primary_fallback)) text = primary_fallback
    end function primary_selection_text

    subroutine set_primary_selection_text(text)
        character(len=*), intent(in) :: text

        logical(c_bool) :: ignored

        primary_fallback = text
        if (video_started) ignored = sdl_set_primary_selection_text(text // c_null_char)
    end subroutine set_primary_selection_text

    ! Kopiert den von SDL geliehenen Text und gibt ihn frei; leer, wenn es keinen gibt.
    function system_text(pointer) result(text)
        type(c_ptr), intent(in) :: pointer
        character(len=:), allocatable :: text

        character, pointer :: bytes(:)
        integer :: i

        text = ''
        if (.not. c_associated(pointer)) return
        call c_f_pointer(pointer, bytes, [int(c_strlen(pointer))])
        text = repeat(' ', size(bytes))
        do i = 1, size(bytes)
            text(i:i) = bytes(i)
        end do
        call sdl_free(pointer)
    end function system_text

    subroutine set_escape_quits(self, quits)
        class(game_window), intent(inout) :: self
        logical, intent(in) :: quits

        self%escape_quits = quits
    end subroutine set_escape_quits

    ! Name des Videotreibers von SDL („wayland“, „x11“, „offscreen“) oder leer.
    function video_driver() result(name)
        character(len=:), allocatable :: name

        type(c_ptr) :: text
        character, pointer :: bytes(:)
        integer :: i

        name = ""
        text = sdl_get_current_video_driver()
        if (.not. c_associated(text)) return
        call c_f_pointer(text, bytes, [int(c_strlen(text))])
        name = repeat(" ", size(bytes))
        do i = 1, size(bytes)
            name(i:i) = bytes(i)
        end do
    end function video_driver

    ! Vollbild ein oder aus für das Fenster handle (game_window%sdl_window): immer randlos in der Auflösung des
    ! Bildschirms, auf dem das Fenster liegt; der Bildschirm wird nie umgeschaltet. Aus dem Vollbild kehrt das
    ! Fenster in seine vorige Größe zurück. Wartet, bis das System den Wechsel vollzogen hat (höchstens so lange,
    ! wie SDL dafür vorsieht), damit das nächste Bild schon die neue Größe hat. Liefert .false. mit einer Zeile im
    ! Terminal, wenn es kein Fenster gibt, der Lauf ohne Aufsicht in einem echten Fenster läuft oder das System
    ! ablehnt; das Fenster bleibt dann, wie es war.
    function window_set_fullscreen(handle, on) result(ok)
        type(c_ptr), intent(in) :: handle
        logical, intent(in) :: on
        logical :: ok

        logical :: settled

        ok = .false.
        if (.not. c_associated(handle)) then
            print '(a)', "Vollbild: Ohne Fenster (--headless) gibt es keines."
            return
        end if
        if (on .and. .not. fullscreen_allowed) then
            print '(a)', "Vollbild: nicht in einem Lauf ohne Aufsicht (FEN_UNATTENDED) mit echtem Fenster."
            return
        end if
        ok = sdl_set_window_fullscreen(handle, logical(on, c_bool))
        if (.not. ok) then
            print '(2a)', "Vollbild (SDL_SetWindowFullscreen): ", sdl_get_error()
            return
        end if
        ! Das System darf den Wunsch später erfüllen oder ablehnen; was gilt, sagt danach window_is_fullscreen.
        settled = sdl_sync_window(handle)
        ok = window_is_fullscreen(handle) .eqv. on
        if (.not. ok .and. settled) print '(a)', "Vollbild: Das System hat den Wechsel nicht vollzogen."
        if (.not. ok .and. .not. settled) print '(a)', "Vollbild: Das System hat den Wechsel noch nicht vollzogen."
    end function window_set_fullscreen

    ! Ob das Fenster gerade im Vollbild ist.
    function window_is_fullscreen(handle) result(on)
        type(c_ptr), intent(in) :: handle
        logical :: on

        on = .false.
        if (c_associated(handle)) on = iand(sdl_get_window_flags(handle), SDL_WINDOW_FULLSCREEN) /= 0
    end function window_is_fullscreen

    ! Setzt die Größe des Fensters (in den Einheiten des Systems; auf Bildschirmen mit hoher Dichte sind das nicht
    ! Bildpunkte). Im Vollbild gilt sie für die Rückkehr ins Fenster. Wartet wie window_set_fullscreen. Liefert
    ! .false. mit einer Zeile im Terminal, wenn es kein Fenster gibt oder das System ablehnt; ein System, das eine
    ! andere Größe gibt als verlangt (Fenster in Kacheln), gilt nicht als Fehler: window_extent nennt, was gilt.
    function window_resize(handle, width, height) result(ok)
        type(c_ptr), intent(in) :: handle
        integer, intent(in) :: width, height
        logical :: ok

        logical :: settled

        ok = .false.
        if (.not. c_associated(handle)) then
            print '(a)', "Fenstergröße: Ohne Fenster (--headless) gibt es keines."
            return
        end if
        ok = sdl_set_window_size(handle, int(max(width, 16), c_int), int(max(height, 16), c_int))
        if (.not. ok) then
            print '(2a)', "Fenstergröße (SDL_SetWindowSize): ", sdl_get_error()
            return
        end if
        settled = sdl_sync_window(handle)
    end function window_resize

    ! Mindestgröße des Fensters in den Einheiten des Systems (der Editor überlappte unter etwa 400 x 300 seine
    ! Leisten). 0, 0 hebt sie auf. Liefert, ob SDL den Wunsch angenommen hat.
    function window_set_minimum(handle, width, height) result(ok)
        type(c_ptr), intent(in) :: handle
        integer, intent(in) :: width, height
        logical :: ok

        ok = .false.
        if (.not. c_associated(handle)) then
            print '(a)', "Mindestgröße des Fensters: Ohne Fenster (--headless) gibt es keines."
            return
        end if
        ok = sdl_set_window_minimum_size(handle, int(max(width, 0), c_int), int(max(height, 0), c_int))
        if (.not. ok) print '(2a)', "Mindestgröße des Fensters (SDL_SetWindowMinimumSize): ", sdl_get_error()
    end function window_set_minimum

    ! Die gesetzte Mindestgröße des Fensters (0, 0: keine; ohne Fenster ebenso).
    function window_minimum(handle) result(size)
        type(c_ptr), intent(in) :: handle
        integer :: size(2)

        integer(c_int) :: width, height

        size = 0
        if (.not. c_associated(handle)) return
        if (sdl_get_window_minimum_size(handle, width, height)) size = [int(width), int(height)]
    end function window_minimum

    ! Größe des Fensters in den Einheiten des Systems (size) und die seiner Zeichenfläche in Bildpunkten (pixels);
    ! ohne Fenster beide 0.
    subroutine window_extent(handle, size, pixels)
        type(c_ptr), intent(in) :: handle
        integer, intent(out) :: size(2), pixels(2)

        integer(c_int) :: width, height

        size = 0
        pixels = 0
        if (.not. c_associated(handle)) return
        if (sdl_get_window_size(handle, width, height)) size = [int(width), int(height)]
        if (sdl_get_window_size_in_pixels(handle, width, height)) pixels = [int(width), int(height)]
    end subroutine window_extent

    ! Größe des Bildschirms, auf dem das Fenster liegt, in Bildpunkten (die des Schreibtischs: Dorthin geht das
    ! Vollbild); 0, wenn sie nicht zu erfahren ist.
    function display_extent(handle) result(pixels)
        type(c_ptr), intent(in) :: handle
        integer :: pixels(2)

        type(c_ptr) :: address
        type(sdl_display_mode), pointer :: mode
        integer(sdl_display_id) :: display
        real(c_float) :: density

        pixels = 0
        if (.not. c_associated(handle)) return
        display = sdl_get_display_for_window(handle)
        if (display == 0) return
        address = sdl_get_desktop_display_mode(display)
        if (.not. c_associated(address)) return
        call c_f_pointer(address, mode)
        density = mode%pixel_density
        if (.not. density > 0.0_c_float) density = 1.0_c_float
        pixels = [nint(real(mode%w, c_float) * density), nint(real(mode%h, c_float) * density)]
    end function display_extent

    ! Die Höhen der Auflösungen, die der Bildschirm des Fensters selbst anbietet, in Bildpunkten, absteigend und jede
    ! einmal, in heights(:count). Manche Systeme (Wayland) nennen nur die eine, die gerade gilt, oder keine.
    subroutine display_heights(handle, heights, count)
        type(c_ptr), intent(in) :: handle
        integer, intent(out) :: heights(:)
        integer, intent(out) :: count

        type(c_ptr) :: list
        type(c_ptr), pointer :: entries(:)
        type(sdl_display_mode), pointer :: mode
        integer(sdl_display_id) :: display
        integer(c_int) :: mode_count
        integer :: i, k, lines, place
        real(c_float) :: density

        heights = 0
        count = 0
        if (.not. c_associated(handle)) return
        display = sdl_get_display_for_window(handle)
        if (display == 0) return
        list = sdl_get_fullscreen_display_modes(display, mode_count)
        if (.not. c_associated(list)) return
        if (mode_count > 0) then
            call c_f_pointer(list, entries, [mode_count])
            do i = 1, int(mode_count)
                if (.not. c_associated(entries(i))) cycle
                call c_f_pointer(entries(i), mode)
                density = mode%pixel_density
                if (.not. density > 0.0_c_float) density = 1.0_c_float
                lines = nint(real(mode%h, c_float) * density)
                if (lines <= 0) cycle
                ! Absteigend einsortieren, Gleiches nur einmal.
                place = count + 1
                do k = 1, count
                    if (heights(k) <= lines) then
                        place = k
                        exit
                    end if
                end do
                if (place <= count) then
                    if (heights(place) == lines) cycle
                end if
                if (count == size(heights)) cycle
                heights(place + 1:count + 1) = heights(place:count)
                heights(place) = lines
                count = count + 1
            end do
        end if
        call sdl_free(list)
    end subroutine display_heights

    ! Seitenverhältnis des Fensters in Pixeln, Breite durch Höhe; 1, solange es keines gibt.
    function aspect(self) result(ratio)
        class(game_window), intent(in) :: self
        real(c_float) :: ratio

        integer(c_int) :: width, height

        ratio = 1.0_c_float
        if (self%headless) ratio = real(self%wanted_size(1), c_float) / real(self%wanted_size(2), c_float)
        if (.not. c_associated(self%window)) return
        if (sdl_get_window_size_in_pixels(self%window, width, height)) then
            if (width > 0 .and. height > 0) ratio = real(width, c_float) / real(height, c_float)
        end if
    end function aspect

    pure function sdl_window(self) result(handle)
        class(game_window), intent(in) :: self
        type(c_ptr) :: handle

        handle = self%window
    end function sdl_window

    pure function gpu_device(self) result(handle)
        class(game_window), intent(in) :: self
        type(c_ptr) :: handle

        handle = self%device
    end function gpu_device

end module platform
