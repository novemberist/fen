! Rumpeln (Vibration) am Gamepad über SDL, dazu ein virtuelles Gamepad für Prüfläufe ohne Gerät.
! platform.f90 nennt hier das offene Gamepad (rumble_set_pad), api_input.f90 rumpelt damit. Das Binding hat kein
! Gamepad-Modul; die beiden Funktionen dafür stehen hier.
module gamepad_rumble
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_funloc, c_int16_t, c_int32_t, c_loc, &
                                           c_null_char, c_null_ptr, c_ptr, c_sizeof
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_joystick, only: sdl_attach_virtual_joystick, sdl_virtual_joystick_desc
    use :: sdl3_properties, only: sdl_properties_id, sdl_get_boolean_property
    implicit none
    private

    public :: rumble_set_pad, rumble_motors, rumble_trigger_motors, rumble_stop, attach_virtual_pad, virtual_pad_attached, &
        virtual_pad_id

    ! SDL_JOYSTICK_TYPE_GAMEPAD: Ein virtueller Joystick dieser Art bekommt von SDL selbst eine Gamepad-Zuordnung.
    integer, parameter :: JOYSTICK_TYPE_GAMEPAD = 1
    ! Fähigkeiten des Geräts (SDL_PROP_GAMEPAD_CAP_RUMBLE_BOOLEAN, ..._TRIGGER_RUMBLE_BOOLEAN).
    character(len=*), parameter :: CAP_RUMBLE = "SDL.joystick.cap.rumble" // c_null_char
    character(len=*), parameter :: CAP_TRIGGER_RUMBLE = "SDL.joystick.cap.trigger_rumble" // c_null_char

    interface
        ! bool SDL_RumbleGamepad(SDL_Gamepad *gamepad, Uint16 low, Uint16 high, Uint32 duration_ms)
        function sdl_rumble_gamepad(gamepad, low, high, duration) bind(C, name="SDL_RumbleGamepad") result(ok)
            import :: c_bool, c_int16_t, c_int32_t, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            integer(c_int16_t), value, intent(in) :: low, high
            integer(c_int32_t), value, intent(in) :: duration
            logical(c_bool) :: ok
        end function sdl_rumble_gamepad

        ! bool SDL_RumbleGamepadTriggers(SDL_Gamepad *gamepad, Uint16 left, Uint16 right, Uint32 duration_ms)
        function sdl_rumble_gamepad_triggers(gamepad, left, right, duration) bind(C, name="SDL_RumbleGamepadTriggers") &
                result(ok)
            import :: c_bool, c_int16_t, c_int32_t, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            integer(c_int16_t), value, intent(in) :: left, right
            integer(c_int32_t), value, intent(in) :: duration
            logical(c_bool) :: ok
        end function sdl_rumble_gamepad_triggers

        ! SDL_PropertiesID SDL_GetGamepadProperties(SDL_Gamepad *gamepad)
        function sdl_get_gamepad_properties(gamepad) bind(C, name="SDL_GetGamepadProperties") result(props)
            import :: c_ptr, sdl_properties_id
            implicit none
            type(c_ptr), value, intent(in) :: gamepad
            integer(sdl_properties_id) :: props
        end function sdl_get_gamepad_properties
    end interface

    ! Das offene Gamepad (das erste angeschlossene, platform.f90) oder c_null_ptr.
    type(c_ptr) :: pad = c_null_ptr
    ! Das virtuelle Gamepad (--virtual-pad): Beschreibung und Name müssen leben, solange es angehängt ist.
    logical :: virtual_attached = .false.
    integer(c_int32_t) :: virtual_id = 0
    type(sdl_virtual_joystick_desc), target, save :: virtual_desc
    character(kind=c_char, len=16), target, save :: virtual_name = "Fen test pad" // achar(0)
    ! Was das virtuelle Gamepad zuletzt bekam (Motoren tief, hoch; Abzüge links, rechts), als Zahl 0 bis 65535.
    integer :: virtual_values(4) = 0

contains

    subroutine rumble_set_pad(gamepad)
        type(c_ptr), intent(in) :: gamepad

        pad = gamepad
    end subroutine rumble_set_pad

    ! Beide Motoren (tief, hoch; je 0 bis 1) für milliseconds Millisekunden. Liefert, ob ein Gamepad da ist, das nach
    ! seinen Fähigkeiten rumpeln kann, und SDL den Auftrag annahm.
    function rumble_motors(low, high, milliseconds) result(ok)
        real, intent(in) :: low, high
        integer, intent(in) :: milliseconds
        logical :: ok

        ok = .false.
        if (.not. able(CAP_RUMBLE)) return
        ok = sdl_rumble_gamepad(pad, strength(low), strength(high), int(milliseconds, c_int32_t))
    end function rumble_motors

    ! Dasselbe für die Motoren in den Abzügen (nur manche Gamepads, etwa die der Xbox One).
    function rumble_trigger_motors(left, right, milliseconds) result(ok)
        real, intent(in) :: left, right
        integer, intent(in) :: milliseconds
        logical :: ok

        ok = .false.
        if (.not. able(CAP_TRIGGER_RUMBLE)) return
        ok = sdl_rumble_gamepad_triggers(pad, strength(left), strength(right), int(milliseconds, c_int32_t))
    end function rumble_trigger_motors

    ! Hält beide Motorpaare an, soweit das Gerät sie hat. Ohne Gamepad wirkungslos.
    subroutine rumble_stop()
        logical :: ignored

        ignored = rumble_motors(0.0, 0.0, 0)
        ignored = rumble_trigger_motors(0.0, 0.0, 0)
    end subroutine rumble_stop

    ! Ob ein Gamepad offen ist und SDL ihm diese Fähigkeit zuschreibt.
    function able(capability) result(yes)
        character(len=*), intent(in) :: capability
        logical :: yes

        yes = .false.
        if (.not. c_associated(pad)) return
        yes = sdl_get_boolean_property(sdl_get_gamepad_properties(pad), capability, .false._c_bool)
    end function able

    ! 0 bis 1 als Uint16 von SDL (0 bis 65535), in einer Zahl mit Vorzeichen gleicher Breite. Der Aufrufer klemmt.
    pure function strength(value) result(code)
        real, intent(in) :: value
        integer(c_int16_t) :: code
        integer :: whole

        whole = nint(max(0.0, min(1.0, value)) * 65535.0)
        if (whole > 32767) whole = whole - 65536
        code = int(whole, c_int16_t)
    end function strength

    ! Hängt ein virtuelles Gamepad an (Prüfläufe ohne Gerät): SDL meldet es wie ein echtes, platform.f90 öffnet es
    ! auch im Lauf ohne Aufsicht, und jede Änderung des Rumpelns steht als eine Zeile im Terminal.
    function attach_virtual_pad() result(ok)
        logical :: ok

        ok = .true.
        if (virtual_attached) return
        virtual_desc = sdl_virtual_joystick_desc()
        virtual_desc%version = int(c_sizeof(virtual_desc))
        virtual_desc%type = JOYSTICK_TYPE_GAMEPAD
        virtual_desc%naxes = 6
        virtual_desc%nbuttons = 15
        virtual_desc%name = c_loc(virtual_name)
        virtual_desc%rumble = c_funloc(virtual_rumble)
        virtual_desc%rumble_triggers = c_funloc(virtual_rumble_triggers)
        virtual_id = int(sdl_attach_virtual_joystick(virtual_desc), c_int32_t)
        if (virtual_id == 0) then
            print '(2a)', "Virtuelles Gamepad: nicht angehängt: ", sdl_get_error()
            ok = .false.
            return
        end if
        virtual_attached = .true.
        print '(a)', "Virtuelles Gamepad angehängt"
    end function attach_virtual_pad

    ! Die Kennung des virtuellen Gamepads bei SDL (SDL_JoystickID), 0 ohne.
    function virtual_pad_id() result(id)
        integer(c_int32_t) :: id

        id = virtual_id
    end function virtual_pad_id

    function virtual_pad_attached() result(attached)
        logical :: attached

        attached = virtual_attached
    end function virtual_pad_attached

    ! Rückrufe des virtuellen Gamepads; SDL ruft sie im Hauptthread aus SDL_RumbleGamepad und beim Ablauf der Dauer.
    ! Gemeldet wird nur eine Änderung: SDL wiederholt dieselben Werte von sich aus.
    function virtual_rumble(user_data, low, high) bind(C) result(ok)
        type(c_ptr), value, intent(in) :: user_data
        integer(c_int16_t), value, intent(in) :: low, high
        logical(c_bool) :: ok

        if (c_associated(user_data)) continue
        call note_virtual(1, low, high, "Motoren")
        ok = .true.
    end function virtual_rumble

    function virtual_rumble_triggers(user_data, left, right) bind(C) result(ok)
        type(c_ptr), value, intent(in) :: user_data
        integer(c_int16_t), value, intent(in) :: left, right
        logical(c_bool) :: ok

        if (c_associated(user_data)) continue
        call note_virtual(3, left, right, "Abzüge")
        ok = .true.
    end function virtual_rumble_triggers

    subroutine note_virtual(first, a, b, what)
        integer, intent(in) :: first
        integer(c_int16_t), intent(in) :: a, b
        character(len=*), intent(in) :: what
        integer :: values(2)

        values = [unsigned(a), unsigned(b)]
        if (all(values == virtual_values(first:first + 1))) return
        virtual_values(first:first + 1) = values
        print '(3a,i0,a,i0)', "Virtuelles Gamepad: ", what, " ", values(1), " ", values(2)
    end subroutine note_virtual

    pure function unsigned(code) result(whole)
        integer(c_int16_t), intent(in) :: code
        integer :: whole

        whole = int(code)
        if (whole < 0) whole = whole + 65536
    end function unsigned
end module gamepad_rumble
