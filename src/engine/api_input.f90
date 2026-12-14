! Skript-API: Tastatur, Maus und Gamepad.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_input
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_int32_t, c_loc, c_ptr
    use :: platform, only: keyboard_key_name, keyboard_scancode_from_key, MOUSE_BUTTONS, PAD_AXES, PAD_BUTTONS, &
        clipboard_text, set_clipboard_text, &
        primary_selection_text, set_primary_selection_text
    use :: engine_world, only: free_camera_on, window_pixels, KEY_COUNT, &
        keys_before, keys_down, keys_repeat, mouse_before, mouse_capture_wanted, mouse_now, &
        mouse_values, pad_before, pad_now, pad_present, pad_stick, shared_text, text_input_wanted, time_tools, &
        typed_count, typed_text, text_input_mode, proposal_active, proposal_text, proposal_count, proposal_start, &
        proposal_select
    use :: gamepad_rumble, only: rumble_motors, rumble_trigger_motors, rumble_stop
    implicit none
    private

    public :: api_gamepad_axis, api_gamepad_axis_pressed, api_gamepad_connected, api_gamepad_down, api_gamepad_pressed, &
        api_key_name, api_key_scancode, api_key_down, api_key_pressed, api_mouse_down, api_mouse_pressed, api_mouse_state, &
        api_pressed_input, &
        api_press_input, api_set_mouse_captured, api_mouse_captured, api_set_text_input, api_typed_text, api_type_text, &
        engine_take_text, &
        input_step_begin, input_step_end
    public :: api_set_text_input_mode, api_text_input_mode, api_proposal_active, api_proposed_text, api_proposed_start, &
        api_proposed_length, api_clear_proposal, api_type_proposal, engine_set_proposal, api_clipboard_text, &
        api_set_clipboard_text, api_primary_selection_text, api_set_primary_selection_text
    public :: api_control_pointer, api_control_release, api_control_button, api_control_key, api_control_wheel, &
        api_control_repeat, control_wheel_x_take
    ! Befehlskanal: Bewegung bei gefangener Maus, Entwicklertasten.
    public :: api_control_motion, api_control_dev_key, control_dev_keys_take, control_motion_waiting
    ! Rumpeln am Gamepad.
    public :: api_gamepad_rumble, api_gamepad_rumble_triggers, api_gamepad_stop_rumble, rumble_hold

    ! Arten von Eingaben in api_pressed_input und api_press_input (dieselben Nummern wie input-kinds in
    ! scripts/engine_input.fnl).
    integer, parameter :: INPUT_KEY = 1, INPUT_MOUSE = 2, INPUT_PAD = 3, INPUT_PAD_AXIS = 4, INPUT_WHEEL = 5
    ! Eine gepackte Eingabe: Art mal INPUT_SPAN plus Nummer; bei Achsen kommt für die negative Richtung INPUT_BACK dazu.
    integer, parameter :: INPUT_SPAN = 4096, INPUT_BACK = 2048
    ! Ab dieser Auslenkung zählt eine Achse als gedrückt (wie press-point in scripts/actions.fnl).
    real(c_float), parameter :: AXIS_PRESS = 0.5_c_float
    ! Die Tasten, die die Engine im Entwicklungsmodus selbst nimmt: F1 bis F11 (SDL-Scancodes; Umschalt und F8 ist F8).
    integer, parameter :: DEV_KEY_FIRST = 58, DEV_KEY_LAST = 68

    ! Stellung der Achsen im vorigen Schritt: daraus ergibt sich, welche neu über die Schwelle ging.
    real(c_float) :: stick_before(0:PAD_AXES - 1) = 0.0_c_float
    ! Vorgetäuschte Eingaben (api_press_input): Sie gelten im nächsten Schritt der Spiellogik, einen Schritt lang.
    logical :: fake_waiting = .false.
    logical :: fake_keys(0:KEY_COUNT - 1) = .false.
    logical :: fake_mouse(MOUSE_BUTTONS) = .false.
    logical :: fake_pad(0:PAD_BUTTONS - 1) = .false.
    logical :: fake_axis_set(0:PAD_AXES - 1) = .false.
    real(c_float) :: fake_axis(0:PAD_AXES - 1) = 0.0_c_float
    real(c_float) :: fake_wheel = 0.0_c_float

    ! Eingaben des Befehlskanals (Entwicklungsmodus): Sie halten Stand, bis der Kanal sie löst, und gehen
    ! denselben Weg wie echte Eingabe (input_step_begin). Ohne einen Aufruf von api_control_* ändert sich nichts.
    logical :: control_pointer_on = .false.
    real(c_float) :: control_position(2) = 0.0_c_float, control_before(2) = 0.0_c_float
    logical :: control_buttons(MOUSE_BUTTONS) = .false.
    logical :: control_keys(0:KEY_COUNT - 1) = .false.
    ! Vom Kanal vorgetäuschte Wiederholungen (SDL `repeat`) für den nächsten Schritt.
    logical :: control_repeats(0:KEY_COUNT - 1) = .false.
    ! Steuerzeichen der vom Kanal gedrückten Tasten (Eingabe, Rücktaste …): Sie kommen im selben Schritt an wie die
    ! Taste selbst, wie bei einem Fenster. Sonst schlösse Eingabe einen Dialog einen Schritt vor dem Tastenereignis,
    ! und dieses träfe das Element, das danach den Fokus hat.
    character(len=64) :: control_text = ""
    integer :: control_text_count = 0
    real(c_float) :: control_wheel_pending = 0.0_c_float, control_wheel_x = 0.0_c_float
    ! Bewegung ohne Ortswechsel (gefangene Maus, control_motion) für den nächsten Schritt, und Drücke von
    ! Entwicklertasten (control_dev_key), die das Hauptprogramm im nächsten Bild abholt (höchstens 16).
    real(c_float) :: control_motion_pending(2) = 0.0_c_float
    integer, parameter :: DEV_PRESSES = 16
    integer :: control_dev_count = 0
    integer :: control_dev_codes(DEV_PRESSES) = 0
    logical :: control_dev_shifts(DEV_PRESSES) = .false.
    ! Rumpeln: ob seit dem letzten Stopp etwas lief (dann stoppt rumble_hold beim Pausieren und bei Fokusverlust), ob
    ! das Fenster gerade im Hintergrund steht (dann rumpelt nichts) und, je getrennt, ob im letzten Bild Pause oder
    ! Hintergrund galt: Verliert das Fenster in einer Pause den Fokus, hält auch das an, was das Pausenmenü startete.
    logical :: rumble_running = .false.
    logical :: rumble_background = .false.
    logical :: rumble_was_paused = .false.
    ! Längste Dauer, die SDL hält (SDL_MAX_RUMBLE_DURATION_MS), in Sekunden; auch „ohne Dauer“ heißt so lange (wie
    ! Godot): 0 ms gäbe SDL keine Ablaufzeit und keine Wiederholung, manche Geräte hörten dann von selbst auf.
    real(c_float), parameter :: RUMBLE_LONGEST = 65.535_c_float
    ! Scancodes, die als Steuerzeichen des Textbetriebs gelten (wie platform.f90 sie aus SDL-Tasten macht), und Umschalter.
    integer, parameter :: SC_A = 4, SC_C = 6, SC_V = 25, SC_X = 27, SC_Z = 29, SC_RETURN = 40, SC_BACKSPACE = 42, &
        SC_HOME = 74, SC_DELETE = 76, SC_END = 77, SC_RIGHT = 79, SC_LEFT = 80, SC_KP_ENTER = 88, &
        SC_LCTRL = 224, SC_LSHIFT = 225, SC_RCTRL = 228, SC_RSHIFT = 229

contains

    ! UTF-8 im gemeinsamen Textpuffer; leer, wenn SDL keinen Namen für den Platz kennt.
    function api_key_name(scancode) result(address)
        integer(c_int), intent(in) :: scancode
        type(c_ptr) :: address

        address = shared_text(keyboard_key_name(scancode))
    end function api_key_name

    ! SDL-Scancode des Tastaturplatzes, auf dem die aktuelle Belegung das Zeichen keycode hat (SDL-Keycode, für
    ! Buchstaben und Ziffern der ASCII-Wert des Zeichens ohne Umschalt); -1, wenn die Belegung keinen Platz kennt oder
    ! das Zeichen nur mit Umschalter/AltGr erzeugt („!“ ist Umschalt+1, kein eigener Platz). Damit bindet ein Skript
    ! ein Zeichen statt eines Platzes (actions.fnl, [:char "z"]).
    function api_key_scancode(keycode) result(scancode)
        integer(c_int), intent(in) :: keycode
        integer(c_int) :: scancode

        scancode = keyboard_scancode_from_key(int(keycode, c_int32_t), .true.)
    end function api_key_scancode

    ! Zu Beginn jedes Schritts der Spiellogik, nachdem das Hauptprogramm Tasten, Maus und Gamepad übergeben hat
    ! (engine_take_input): legt darüber, was ein Skript mit press_input vorgetäuscht hat, und verbraucht es.
    subroutine input_step_begin()
        integer :: i

        ! Befehlskanal: Ort des Zeigers, gehaltene Tasten und Maustasten (ohne freie Kamera, wie echte Eingabe).
        if (control_pointer_on) then
            mouse_values(1:2) = control_position - control_before
            mouse_values(3:4) = control_position
            mouse_values(6:7) = control_position * 720.0_c_float / max(window_pixels, 1.0_c_float)
            control_before = control_position
        end if
        ! Bewegung der gefangenen Maus kommt zur Bewegung des Schritts dazu, der Ort bleibt.
        if (any(control_motion_pending /= 0.0_c_float)) then
            if (.not. free_camera_on) mouse_values(1:2) = mouse_values(1:2) + control_motion_pending
            control_motion_pending = 0.0_c_float
        end if
        if (.not. free_camera_on) then
            keys_down = keys_down .or. control_keys
            mouse_now = mouse_now .or. control_buttons
            keys_repeat = keys_repeat .or. control_repeats
        end if
        control_repeats = .false.
        if (control_text_count > 0) then
            call engine_take_text(control_text(:control_text_count))
            control_text_count = 0
        end if
        if (control_wheel_pending /= 0.0_c_float) then
            if (.not. free_camera_on) mouse_values(5) = mouse_values(5) + control_wheel_pending
            control_wheel_pending = 0.0_c_float
        end if
        if (.not. fake_waiting) return
        ! Fliegt die freie Kamera, sieht das Spiel keine Eingabe, auch keine vorgetäuschte: Sie verfällt.
        if (.not. free_camera_on) then
            keys_down = keys_down .or. fake_keys
            mouse_now = mouse_now .or. fake_mouse
            pad_now = pad_now .or. fake_pad
            do i = 0, PAD_AXES - 1
                if (fake_axis_set(i)) pad_stick(i) = fake_axis(i)
            end do
            mouse_values(5) = mouse_values(5) + fake_wheel
        end if
        fake_keys = .false.
        fake_mouse = .false.
        fake_pad = .false.
        fake_axis_set = .false.
        fake_wheel = 0.0_c_float
        fake_waiting = .false.
    end subroutine input_step_begin

    ! Am Ende jedes Schritts (engine_end_frame): merkt die Stellung der Achsen für den nächsten.
    subroutine input_step_end()
        stick_before = pad_stick
    end subroutine input_step_end

    ! Das waagerechte Rad des Kanals für den Zeigerschritt (engine_take_input): einmal, dann null.
    function control_wheel_x_take() result(amount)
        real(c_float) :: amount

        amount = control_wheel_x
        control_wheel_x = 0.0_c_float
    end function control_wheel_x_take

    ! Befehlskanal: setzt den Zeiger auf diesen Ort in Bildpunkten des Fensters (Ursprung links oben); ab dem nächsten
    ! Schritt gilt er statt der Maus des Fensters, mit der Bewegung seit dem vorigen Ort.
    subroutine api_control_pointer(x, y)
        real(c_float), intent(in) :: x, y

        if (.not. all(abs([x, y]) <= 1.0e6_c_float)) return
        if (.not. control_pointer_on) control_before = [x, y]
        control_position = [x, y]
        control_pointer_on = .true.
    end subroutine api_control_pointer

    ! Befehlskanal: gibt alles zurück (Zeiger, Maustasten, Tasten); das Fenster gilt wieder.
    subroutine api_control_release()
        control_pointer_on = .false.
        control_buttons = .false.
        control_keys = .false.
        control_repeats = .false.
        control_text_count = 0
        control_wheel_pending = 0.0_c_float
        control_wheel_x = 0.0_c_float
        control_motion_pending = 0.0_c_float
    end subroutine api_control_release

    ! Bewegung um dx, dy Bildpunkte im nächsten Schritt, ohne dass der Ort sich ändert (wie die Maus in gefangenem
    ! Zustand, capture-mouse). Mehrere Aufrufe vor einem Schritt summieren sich.
    subroutine api_control_motion(dx, dy)
        real(c_float), intent(in) :: dx, dy

        if (.not. all(abs([dx, dy]) <= 1.0e6_c_float)) return
        control_motion_pending = control_motion_pending + [dx, dy]
    end subroutine api_control_motion

    ! Die Bewegung, die der Befehlskanal seit dem letzten Schritt geschickt hat und
    ! die der nächste Schritt verbraucht, ohne sie zu nehmen. Das Hauptprogramm reicht sie wie die eigene Mausbewegung
    ! des Fensters an den Blick je Bild; beide Wege sammeln seit dem letzten Schritt, deshalb zählt sie nur einmal.
    subroutine control_motion_waiting(motion)
        real(c_float), intent(out) :: motion(2)

        motion = control_motion_pending
    end subroutine control_motion_waiting

    ! Ein Druck der Entwicklertaste mit SDL-Scancode scancode (F1 58 bis F11 68; shift: mit Umschalt, F8 ist dann
    ! die Merktaste), wie aus dem Fenster: Das Hauptprogramm wertet sie im nächsten Bild aus. Andere Scancodes und
    ! mehr als 16 Drücke je Bild entfallen.
    subroutine api_control_dev_key(scancode, shift)
        integer(c_int), intent(in) :: scancode
        logical(c_bool), intent(in) :: shift

        if (scancode < DEV_KEY_FIRST .or. scancode > DEV_KEY_LAST) return
        if (control_dev_count >= DEV_PRESSES) return
        control_dev_count = control_dev_count + 1
        control_dev_codes(control_dev_count) = int(scancode)
        control_dev_shifts(control_dev_count) = logical(shift)
    end subroutine api_control_dev_key

    ! Für das Hauptprogramm: die gemerkten Drücke der Entwicklertasten (codes, shifts ab 1, count Stück); danach leer.
    subroutine control_dev_keys_take(codes, shifts, count)
        integer, intent(out) :: codes(DEV_PRESSES)
        logical, intent(out) :: shifts(DEV_PRESSES)
        integer, intent(out) :: count

        codes = control_dev_codes
        shifts = control_dev_shifts
        count = control_dev_count
        control_dev_count = 0
    end subroutine control_dev_keys_take

    ! Befehlskanal: hält die Maustaste (1 links, 2 Mitte, 3 rechts) oder lässt sie los.
    subroutine api_control_button(button, down)
        integer(c_int), intent(in) :: button
        logical(c_bool), intent(in) :: down

        if (button < 1 .or. button > MOUSE_BUTTONS) return
        control_buttons(button) = logical(down)
    end subroutine api_control_button

    ! Befehlskanal: hält die Taste (SDL-Scancode) oder lässt sie los. Nimmt ein Skript Text an, kommt beim Drücken
    ! dazu das Steuerzeichen, das ein Fenster für diese Taste liefern würde (Rücktaste, Pfeile, Eingabe, Strg+C …).
    subroutine api_control_key(code, down)
        integer(c_int), intent(in) :: code
        logical(c_bool), intent(in) :: down

        logical :: fresh
        character :: control

        if (code < 0 .or. code >= KEY_COUNT) return
        fresh = logical(down) .and. .not. control_keys(code)
        control_keys(code) = logical(down)
        if (.not. fresh .or. .not. text_input_wanted) return
        control = text_control(int(code))
        if (control /= achar(0)) call control_text_add(control)
    end subroutine api_control_key

    ! Befehlskanal: täuscht im nächsten Schritt eine Wiederholung der gehaltenen Taste vor, wie SDL sie nach der
    ! Verzögerung des Systems meldet (`repeat` im Tastenereignis). Eine nicht gehaltene Taste wiederholt sich nicht.
    ! Nimmt ein Skript Text an, kommt dazu dasselbe Steuerzeichen wie bei einem Fenster (es wiederholt sich dort ebenso).
    subroutine api_control_repeat(code)
        integer(c_int), intent(in) :: code

        character :: control

        if (code < 0 .or. code >= KEY_COUNT) return
        if (.not. control_keys(code)) return
        control_repeats(code) = .true.
        if (.not. text_input_wanted) return
        control = text_control(int(code))
        if (control /= achar(0)) call control_text_add(control)
    end subroutine api_control_repeat

    ! Merkt ein Steuerzeichen des Kanals für den nächsten Schritt (input_step_begin); ein voller Puffer verwirft.
    subroutine control_text_add(control)
        character, intent(in) :: control

        if (control_text_count >= len(control_text)) return
        control_text_count = control_text_count + 1
        control_text(control_text_count:control_text_count) = control
    end subroutine control_text_add

    ! Das Steuerzeichen des Textbetriebs zu einer Taste und den gehaltenen Umschaltern, sonst achar(0).
    function text_control(code) result(control)
        integer, intent(in) :: code
        character :: control

        logical :: ctrl, shift

        ctrl = control_keys(SC_LCTRL) .or. control_keys(SC_RCTRL)
        shift = control_keys(SC_LSHIFT) .or. control_keys(SC_RSHIFT)
        control = achar(0)
        select case (code)
        case (SC_BACKSPACE)
            control = achar(8)
        case (SC_DELETE)
            control = achar(127)
        case (SC_RETURN, SC_KP_ENTER)
            control = achar(10)
        case (SC_LEFT)
            control = merge(achar(20), achar(3), ctrl .and. text_input_mode == 1)
            if (text_input_mode == 1) then
                if (ctrl .and. shift) then
                    control = achar(27)
                else if (shift .and. .not. ctrl) then
                    control = achar(17)
                end if
            end if
        case (SC_RIGHT)
            control = merge(achar(25), achar(4), ctrl .and. text_input_mode == 1)
            if (text_input_mode == 1) then
                if (ctrl .and. shift) then
                    control = achar(28)
                else if (shift .and. .not. ctrl) then
                    control = achar(19)
                end if
            end if
        case (SC_HOME)
            control = merge(achar(21), achar(5), shift .and. text_input_mode == 1)
        case (SC_END)
            control = merge(achar(23), achar(6), shift .and. text_input_mode == 1)
        case (SC_A)
            if (ctrl .and. text_input_mode == 1) control = achar(16)
        case (SC_C)
            if (ctrl .and. text_input_mode == 1) control = achar(18)
        case (SC_X)
            if (ctrl .and. text_input_mode == 1) control = achar(24)
        case (SC_V)
            if (ctrl .and. text_input_mode == 1) control = achar(22)
        case (SC_Z)
            if (ctrl .and. text_input_mode == 1) control = achar(26)
        end select
    end function text_control

    ! Befehlskanal: dreht das Rad im nächsten Schritt (senkrecht positiv vom Nutzer weg, waagerecht).
    subroutine api_control_wheel(x, y)
        real(c_float), intent(in) :: x, y

        control_wheel_x = control_wheel_x + x
        control_wheel_pending = control_wheel_pending + y
    end subroutine api_control_wheel

    ! Ob die Achse in diesem Schritt neu über die Schwelle ging, in der Richtung direction (ab 0 positiv, sonst negativ).
    pure function axis_crossed(axis, direction) result(crossed)
        integer, intent(in) :: axis, direction
        logical :: crossed

        if (direction >= 0) then
            crossed = pad_stick(axis) > AXIS_PRESS .and. stick_before(axis) <= AXIS_PRESS
        else
            crossed = pad_stick(axis) < -AXIS_PRESS .and. stick_before(axis) >= -AXIS_PRESS
        end if
    end function axis_crossed

    ! Die Eingabe Nummer index (ab 0) unter denen, die in diesem Schritt neu gedrückt wurden, gepackt (INPUT_SPAN),
    ! oder -1. Feste Folge: Tasten nach Scancode, Maustasten, Tasten des Gamepads, Achsen des Gamepads (je erst
    ! positiv, dann negativ), Mausrad. Gelesen wird derselbe Stand wie in key_pressed und Verwandten: Was das Spiel
    ! nicht sieht (offene Konsole, freie Kamera, im Entwicklungsmodus geschluckte Tasten), kommt auch hier nicht vor.
    ! Im Entwicklungsmodus bleiben F1 bis F11 ganz aus, auch die, die das Spiel zusätzlich sieht (F3 bis F6).
    function api_pressed_input(index) result(packed)
        integer(c_int), intent(in) :: index
        integer(c_int) :: packed

        integer :: i, remaining

        packed = -1_c_int
        if (index < 0) return
        remaining = index
        do i = 0, KEY_COUNT - 1
            if (.not. keys_down(i) .or. keys_before(i)) cycle
            if (time_tools .and. i >= DEV_KEY_FIRST .and. i <= DEV_KEY_LAST) cycle
            if (found(INPUT_KEY * INPUT_SPAN + i)) return
        end do
        do i = 1, MOUSE_BUTTONS
            if (.not. mouse_now(i) .or. mouse_before(i)) cycle
            if (found(INPUT_MOUSE * INPUT_SPAN + i)) return
        end do
        do i = 0, PAD_BUTTONS - 1
            if (.not. pad_now(i) .or. pad_before(i)) cycle
            if (found(INPUT_PAD * INPUT_SPAN + i)) return
        end do
        do i = 0, PAD_AXES - 1
            if (axis_crossed(i, 1)) then
                if (found(INPUT_PAD_AXIS * INPUT_SPAN + i)) return
            end if
            if (axis_crossed(i, -1)) then
                if (found(INPUT_PAD_AXIS * INPUT_SPAN + INPUT_BACK + i)) return
            end if
        end do
        ! Das Rad: Nummer 1 vom Nutzer weg, 0 zu ihm hin.
        if (mouse_values(5) > 0.0_c_float) then
            if (found(INPUT_WHEEL * INPUT_SPAN + 1)) return
        else if (mouse_values(5) < 0.0_c_float) then
            if (found(INPUT_WHEEL * INPUT_SPAN)) return
        end if

    contains

        ! Zählt eine gefundene Eingabe; bei der verlangten setzt es das Ergebnis und liefert .true.
        function found(value) result(done)
            integer, intent(in) :: value
            logical :: done

            done = remaining == 0
            if (done) packed = int(value, c_int)
            remaining = remaining - 1
        end function found

    end function api_pressed_input

    ! Tut so, als würde die Eingabe im nächsten Schritt der Spiellogik gedrückt, einen Schritt lang (für Drehbücher,
    ! wie type_text für Getipptes). kind wie in api_pressed_input; value ist bei Achsen die Stellung (-1 bis 1), beim
    ! Rad die Drehung, sonst ohne Bedeutung. Unbekanntes tut nichts.
    subroutine api_press_input(kind, code, value)
        integer(c_int), intent(in) :: kind, code
        real(c_float), intent(in) :: value

        select case (kind)
        case (INPUT_KEY)
            if (code < 0 .or. code >= KEY_COUNT) return
            fake_keys(code) = .true.
        case (INPUT_MOUSE)
            if (code < 1 .or. code > MOUSE_BUTTONS) return
            fake_mouse(code) = .true.
        case (INPUT_PAD)
            if (code < 0 .or. code >= PAD_BUTTONS) return
            fake_pad(code) = .true.
        case (INPUT_PAD_AXIS)
            if (code < 0 .or. code >= PAD_AXES) return
            fake_axis_set(code) = .true.
            fake_axis(code) = max(-1.0_c_float, min(1.0_c_float, value))
        case (INPUT_WHEEL)
            fake_wheel = fake_wheel + value
        case default
            return
        end select
        fake_waiting = .true.
    end subroutine api_press_input

    ! Ob die Achse in diesem Schritt neu als gedrückt zählt (über die halbe Auslenkung ging), in der Richtung
    ! direction: ab 0 die positive, darunter die negative.
    function api_gamepad_axis_pressed(axis, direction) result(pressed)
        integer(c_int), intent(in) :: axis, direction
        logical(c_bool) :: pressed

        pressed = .false.
        if (axis >= 0 .and. axis < PAD_AXES) pressed = axis_crossed(int(axis), int(direction))
    end function api_gamepad_axis_pressed

    subroutine api_set_text_input(wanted)
        logical(c_bool), intent(in) :: wanted

        text_input_wanted = logical(wanted)
    end subroutine api_set_text_input

    ! 0: einfache Texteingabe (Strg+V fügt als Text ein, Vorschläge des IME werden nicht gelesen). 1: ausführlich,
    ! mit Auswahl, Wortsprung, Kopieren, Ausschneiden, Einfügen, Alles wählen und Rückgängig als Steuerzeichen und mit
    ! dem Vorschlag des IME. Anderes lässt den Stand unverändert.
    subroutine api_set_text_input_mode(mode)
        integer(c_int), intent(in) :: mode

        if (mode == 0 .or. mode == 1) text_input_mode = int(mode)
    end subroutine api_set_text_input_mode

    function api_text_input_mode() result(mode)
        integer(c_int) :: mode

        mode = int(text_input_mode, c_int)
    end function api_text_input_mode

    ! Ob ein Vorschlag gilt (auch ein leerer beendet einen laufenden).
    function api_proposal_active() result(active)
        logical(c_bool) :: active

        active = logical(proposal_active, c_bool)
    end function api_proposal_active

    ! Der Vorschlag des IME als C-Zeichenkette im gemeinsamen Puffer; Start und Auswahl liefern die beiden Leser.
    function api_proposed_text() result(address)
        type(c_ptr) :: address

        address = shared_text(proposal_text(:proposal_count))
    end function api_proposed_text

    function api_proposed_start() result(start)
        integer(c_int) :: start

        start = int(proposal_start, c_int)
    end function api_proposed_start

    function api_proposed_length() result(length)
        integer(c_int) :: length

        length = int(proposal_select, c_int)
    end function api_proposed_length

    ! Meldet einen neuen Vorschlag (auch einen leeren); er gilt, bis ein Skript ihn löscht oder ein neuer kommt.
    subroutine engine_set_proposal(text, start, select)
        character(len=*), intent(in) :: text
        integer, intent(in) :: start, select

        proposal_count = min(len(text), len(proposal_text))
        proposal_text = ""
        if (proposal_count > 0) proposal_text(:proposal_count) = text(:proposal_count)
        proposal_start = start
        proposal_select = select
        proposal_active = .true.
    end subroutine engine_set_proposal

    ! Tut so, als hätte das IME diesen Vorschlag gemeldet (für Drehbücher).
    subroutine api_type_proposal(text, start, select)
        character(len=*), intent(in) :: text
        integer(c_int), intent(in) :: start, select

        call engine_set_proposal(text, int(start), int(select))
    end subroutine api_type_proposal

    subroutine api_clear_proposal()
        proposal_active = .false.
    end subroutine api_clear_proposal

    function api_clipboard_text() result(address)
        type(c_ptr) :: address

        address = shared_text(clipboard_text())
    end function api_clipboard_text

    subroutine api_set_clipboard_text(text)
        character(len=*), intent(in) :: text

        call set_clipboard_text(text)
    end subroutine api_set_clipboard_text

    function api_primary_selection_text() result(address)
        type(c_ptr) :: address

        address = shared_text(primary_selection_text())
    end function api_primary_selection_text

    subroutine api_set_primary_selection_text(text)
        character(len=*), intent(in) :: text

        call set_primary_selection_text(text)
    end subroutine api_set_primary_selection_text

    ! Was seit dem letzten Schritt getippt wurde, als C-Zeichenkette im gemeinsamen Puffer.
    function api_typed_text() result(address)
        type(c_ptr) :: address

        address = shared_text(typed_text(:typed_count))
    end function api_typed_text

    ! Tut so, als wäre der Text getippt worden (für Drehbücher und Tastaturen auf dem Bildschirm).
    subroutine api_type_text(text)
        character(len=*), intent(in) :: text

        call engine_take_text(text)
    end subroutine api_type_text

    ! Vom Hauptprogramm je Bild: was das Fenster an Getipptem gesammelt hat. Es bleibt liegen, bis ein Schritt der
    ! Spiellogik es gesehen hat.
    subroutine engine_take_text(text)
        character(len=*), intent(in) :: text

        integer :: taken

        taken = min(len(text), len(typed_text) - typed_count)
        if (taken <= 0) return
        typed_text(typed_count + 1:typed_count + taken) = text(:taken)
        typed_count = typed_count + taken
    end subroutine engine_take_text

    function api_mouse_down(button) result(down)
        integer(c_int), intent(in) :: button
        logical(c_bool) :: down

        down = .false.
        if (button >= 1 .and. button <= MOUSE_BUTTONS) down = mouse_now(button)
    end function api_mouse_down

    function api_mouse_pressed(button) result(pressed)
        integer(c_int), intent(in) :: button
        logical(c_bool) :: pressed

        pressed = .false.
        if (button >= 1 .and. button <= MOUSE_BUTTONS) pressed = mouse_now(button) .and. .not. mouse_before(button)
    end function api_mouse_pressed

    function api_mouse_state() result(address)
        type(c_ptr) :: address

        address = c_loc(mouse_values)
    end function api_mouse_state

    subroutine api_set_mouse_captured(captured)
        logical(c_bool), intent(in) :: captured

        mouse_capture_wanted = logical(captured)
    end subroutine api_set_mouse_captured

    ! Ob die Maus gefangen sein soll (der Wunsch aus set_mouse_captured, nicht der Zustand des Fensters).
    function api_mouse_captured() result(captured)
        logical(c_bool) :: captured

        captured = logical(mouse_capture_wanted, c_bool)
    end function api_mouse_captured

    function api_gamepad_connected() result(connected)
        logical(c_bool) :: connected

        connected = pad_present
    end function api_gamepad_connected

    ! Rumpeln beider Motoren (tief, hoch; je 0 bis 1, geklemmt) für seconds Sekunden; 0 und mehr als die Grenze von
    ! SDL: so lange wie diese. Liefert falsch ohne Gamepad, mit einem, das nicht rumpeln kann, und im Hintergrund.
    function api_gamepad_rumble(low, high, seconds) result(ok)
        real(c_float), intent(in) :: low, high, seconds
        logical(c_bool) :: ok

        ok = .false.
        if (rumble_background) return
        ok = logical(rumble_motors(real(clamped(low)), real(clamped(high)), milliseconds(seconds)), c_bool)
        if (ok .and. (clamped(low) > 0.0_c_float .or. clamped(high) > 0.0_c_float)) rumble_running = .true.
    end function api_gamepad_rumble

    ! Dasselbe für die Motoren in den Abzügen (links, rechts), die nur manche Gamepads haben.
    function api_gamepad_rumble_triggers(left, right, seconds) result(ok)
        real(c_float), intent(in) :: left, right, seconds
        logical(c_bool) :: ok

        ok = .false.
        if (rumble_background) return
        ok = logical(rumble_trigger_motors(real(clamped(left)), real(clamped(right)), milliseconds(seconds)), c_bool)
        if (ok .and. (clamped(left) > 0.0_c_float .or. clamped(right) > 0.0_c_float)) rumble_running = .true.
    end function api_gamepad_rumble_triggers

    ! Hält alle Motoren an (auch die der Abzüge). Ohne Gamepad wirkungslos.
    subroutine api_gamepad_stop_rumble()
        call stop_all()
    end subroutine api_gamepad_stop_rumble

    ! Je Bild aus dem Hauptprogramm: Wird das Spiel pausiert (Pause des Spiels oder der Entwicklung) oder verliert das
    ! Fenster den Fokus, hält das Rumpeln an; im Hintergrund nimmt es kein neues an. Beide Übergänge zählen getrennt.
    subroutine rumble_hold(paused_now, background)
        logical, intent(in) :: paused_now, background

        if (rumble_running) then
            if ((paused_now .and. .not. rumble_was_paused) .or. (background .and. .not. rumble_background)) call stop_all()
        end if
        rumble_was_paused = paused_now
        rumble_background = background
    end subroutine rumble_hold

    subroutine stop_all()
        call rumble_stop()
        rumble_running = .false.
    end subroutine stop_all

    ! Stärke 0 bis 1; was keine Zahl ist, gilt als 0.
    pure function clamped(value) result(inside)
        real(c_float), intent(in) :: value
        real(c_float) :: inside

        inside = 0.0_c_float
        if (value > 0.0_c_float) inside = min(1.0_c_float, value)
    end function clamped

    ! Dauer für SDL: wenigstens 1 ms, höchstens die Grenze von SDL; ohne Dauer (keine Zahl, 0 oder weniger) die Grenze.
    pure function milliseconds(seconds) result(count)
        real(c_float), intent(in) :: seconds
        integer :: count

        count = nint(RUMBLE_LONGEST * 1000.0_c_float)
        if (seconds > 0.0_c_float) count = max(1, nint(min(seconds, RUMBLE_LONGEST) * 1000.0_c_float))
    end function milliseconds

    function api_gamepad_down(button) result(down)
        integer(c_int), intent(in) :: button
        logical(c_bool) :: down

        down = .false.
        if (button >= 0 .and. button < PAD_BUTTONS) down = pad_now(button)
    end function api_gamepad_down

    function api_gamepad_pressed(button) result(pressed)
        integer(c_int), intent(in) :: button
        logical(c_bool) :: pressed

        pressed = .false.
        if (button >= 0 .and. button < PAD_BUTTONS) pressed = pad_now(button) .and. .not. pad_before(button)
    end function api_gamepad_pressed

    function api_gamepad_axis(axis) result(value)
        integer(c_int), intent(in) :: axis
        real(c_float) :: value

        value = 0.0_c_float
        if (axis >= 0 .and. axis < PAD_AXES) value = pad_stick(axis)
    end function api_gamepad_axis

    function api_key_down(scancode) result(down)
        integer(c_int), intent(in) :: scancode
        logical(c_bool) :: down

        down = .false.
        if (scancode >= 0 .and. scancode < KEY_COUNT) down = keys_down(scancode)
    end function api_key_down

    function api_key_pressed(scancode) result(pressed)
        integer(c_int), intent(in) :: scancode
        logical(c_bool) :: pressed

        pressed = .false.
        if (scancode >= 0 .and. scancode < KEY_COUNT) pressed = keys_down(scancode) .and. .not. keys_before(scancode)
    end function api_key_pressed

end module api_input
