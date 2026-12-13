! Area: core
! Prüft die Umkehrung der Tastennamen: SDL_GetScancodeFromKey ist die Umkehrung von SDL_GetKeyFromScancode nach der
! aktuellen Tastaturbelegung. Die Bindung nimmt in SDL3 zwei Argumente (Keycode und einen Zeiger auf die
! Umschaftermaske, NULL erlaubt); mit nur einem Argument läse die C-Funktion einen erfundenen Zeiger und stürzte im
! Release ab.
program keyboard_scancode_check
    use, intrinsic :: iso_c_binding, only: c_bool, c_int16_t, c_int32_t
    use :: gpu_helpers, only: key_from_scancode
    use :: platform, only: keyboard_scancode_from_key
    implicit none

    integer :: checks, failures, scancode, back
    integer(c_int32_t) :: key

    checks = 0
    failures = 0

    ! Jeder Platz, für den SDL ein Zeichen kennt, führt über den Keycode zu sich selbst zurück.
    do scancode = 0, 511
        key = key_from_scancode(int(scancode, c_int32_t), 0_c_int16_t, .false._c_bool)
        if (key /= 0_c_int32_t) then
            checks = checks + 1
            back = keyboard_scancode_from_key(key)
            if (back /= scancode) then
                failures = failures + 1
                if (failures <= 5) print '(a,i0,a,i0)', 'Scancode ', scancode, ' kehrt nicht zurück, sondern ', back
            end if
        end if
    end do
    if (checks < 100) then
        failures = failures + 1
        print '(a,i0)', 'zu wenige belegte Plätze: ', checks
    end if

    ! Das Zeichen z (SDL-Keycode 122) hat einen Platz, und dieser Platz erzeugt wieder z. Auf einer deutschen
    ! Tastatur ist das der Platz 28 (US-Y), auf einer amerikanischen 29; der Test hängt an keiner der beiden.
    do scancode = 122, 121, -1
        checks = checks + 1
        back = keyboard_scancode_from_key(int(scancode, c_int32_t))
        if (back < 0 .or. back > 511) then
            failures = failures + 1
            print '(a,i0,a,i0)', 'Zeichen ', scancode, ' hat keinen Platz: ', back
        else
            key = key_from_scancode(int(back, c_int32_t), 0_c_int16_t, .false._c_bool)
            if (key /= int(scancode, c_int32_t)) then
                failures = failures + 1
                print '(a,i0,a,i0,a,i0)', 'Platz ', back, ' erzeugt Keycode ', key, ' statt ', scancode
            end if
        end if
    end do

    ! Ein unbekannter Keycode liefert -1, kein erfundener Platz. SDL_SCANCODE_UNKNOWN (0) ist ebenfalls kein
    ! Platz: Vor der Prüfung gab keyboard_scancode_from_key ihn als 0 weiter, und eine Zeichenquelle band dann
    ! stumm den Platz 0, den keine Taste erzeugt.
    checks = checks + 1
    if (keyboard_scancode_from_key(0_c_int32_t) /= -1) then
        failures = failures + 1
        print '(a)', 'Keycode 0 hat einen Platz'
    end if
    checks = checks + 1
    if (keyboard_scancode_from_key(2147483647_c_int32_t) /= -1) then
        failures = failures + 1
        print '(a)', 'ein unbekannter Keycode liefert keinen Platz -1'
    end if

    ! Ein Zeichen, das die Belegung nur mit Umschalter erzeugt (etwa ! als Umschalt+1), ist keine Zeichenquelle
    ! ohne Umschalter; mit unshifted_only liefert es -1. Ohne die Angabe bleibt die Umkehrung für jeden Platz.
    checks = checks + 1
    if (keyboard_scancode_from_key(33_c_int32_t, .true.) /= -1) then
        failures = failures + 1
        print '(a)', 'Zeichen ! gilt als Zeichen ohne Umschalter'
    end if
    checks = checks + 1
    if (keyboard_scancode_from_key(122_c_int32_t, .true.) < 0) then
        failures = failures + 1
        print '(a)', 'Zeichen z hat ohne Angabe keinen Platz'
    end if


    if (failures == 0) then
        print '(a,i0,a)', 'keyboard_scancode_check: alle Prüfungen bestanden (', checks, ')'
    else
        print '(a,i0)', 'keyboard_scancode_check: ', failures, ' Fehler'
        error stop 1
    end if
end program keyboard_scancode_check
