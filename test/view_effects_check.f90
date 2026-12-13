! Area: render
! Die Zeit der Blickwirkungen ohne GPU: Aus, Halbzeit, Umkehr im Übergang, erneutes Halten und Leeren.
program view_effects_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: view_effects, only: view_effect_state
    implicit none
    type(view_effect_state) :: effect
    integer(int64) :: stamp
    integer :: i
    real(c_float) :: nan

    call require(effect%blur == 0 .and. effect%afterimage == 0, "ohne Auftrag aus")
    call effect%set_blur(0.0_c_float, 1.0_c_float)
    call effect%advance(0.5_c_float)
    call require(effect%blur == 0, "Stärke null bleibt aus")
    call effect%set_blur(1.0_c_float, 1.0_c_float)
    call require(effect%blur == 0, "Übergang beginnt ohne Sprung")
    call effect%advance(0.5_c_float)
    call require(abs(effect%blur - 0.5_c_float) < 1e-6, "halber Übergang")
    call effect%set_blur(0.0_c_float, 1.0_c_float)
    call require(effect%blur == 0.5_c_float, "Umkehr ohne Sprung")
    call effect%advance(0.5_c_float)
    call require(abs(effect%blur - 0.25_c_float) < 1e-6, "Umkehr gleitet vom jetzigen Stand")
    call effect%advance(0.5_c_float)
    call require(effect%blur == 0, "Übergang endet genau auf null")
    call effect%set_blur(2.0_c_float, 0.0_c_float)
    call require(effect%blur == 1, "Stärke begrenzt, null Sekunden sofort")
    call effect%hold(1.0_c_float, 2.0_c_float)
    stamp = effect%stamp
    call effect%advance(1.0_c_float)
    call require(effect%afterimage == 0.5_c_float, "Nachbild halb verblasst")
    call effect%hold(0.8_c_float, 1.0_c_float)
    call require(effect%stamp /= stamp .and. effect%afterimage == 0.8_c_float, "neues Bild ersetzt das alte")
    do i = 1, 61
        call effect%advance(1.0_c_float / 60.0_c_float)
    end do
    call require(effect%afterimage == 0, "Nachbild klingt vollständig ab")
    call effect%hold(1.0_c_float, 0.0_c_float)
    call require(effect%afterimage == 0, "null Sekunden nimmt das Bild weg")
    nan = ieee_value(0.0_c_float, ieee_quiet_nan)
    call effect%set_blur(nan, 1.0_c_float)
    call require(effect%blur == 1, "NaN bleibt ohne Wirkung")
    call effect%hold(nan, 1.0_c_float)
    call require(effect%afterimage == 0, "ungültiges Nachbild bleibt aus")
    call effect%clear()
    call require(effect%blur == 0 .and. effect%afterimage == 0, "Leeren nimmt beide Wirkungen zurück")
    print '(a)', "view_effects_check: alle Prüfungen bestanden"
contains
    subroutine require(ok, label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if (.not. ok) then
            print '(2a)', "FEHLER: ", label
            error stop 1
        end if
    end subroutine require
end program view_effects_check
