! Farbfilter bei Farbsehschwäche (Barrierefreiheit B10, nach Unreal r.Color.Deficiency.*): Art (Protanopie,
! Deuteranopie, Tritanopie), Weg (Korrektur nach Daltonisierung oder Simulation zum Prüfen), Stärke 0 bis 1 und ob die
! Oberfläche mitgeht. Vorgabe aus: kein Durchgang, kein Bild ändert sich. Die Einstellung gehört der Ansicht wie das
! Ausgabegamma (engine_display_gamma.f90): Weltleeren und F5 lassen sie stehen. Das Bild wendet sie im Abschluss der
! Nachbearbeitung an (src/render/post.f90, shaders/color_vision.frag), im selben Durchgang wie das Ausgabegamma; Fotos
! und Fenster gleich, Nebenansichten nicht.
module engine_color_vision
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: set_color_vision, color_vision_kind, color_vision_mode, color_vision_strength, color_vision_ui

    ! Arten: 0 aus, 1 Protanopie (rot), 2 Deuteranopie (grün), 3 Tritanopie (blau). Wege: 0 Korrektur, 1 Simulation.
    integer, parameter, public :: COLOR_VISION_NONE = 0, COLOR_VISION_PROTANOPIA = 1, COLOR_VISION_DEUTERANOPIA = 2
    integer, parameter, public :: COLOR_VISION_TRITANOPIA = 3
    integer, parameter, public :: COLOR_VISION_CORRECT = 0, COLOR_VISION_SIMULATE = 1

    integer, save :: kind = COLOR_VISION_NONE
    integer, save :: mode = COLOR_VISION_CORRECT
    real(c_float), save :: strength = 1.0_c_float
    logical, save :: with_ui = .true.

contains

    ! Setzt alle vier Werte zugleich; falsch bei unbekannter Art oder unbekanntem Weg oder einer Stärke außerhalb 0
    ! bis 1 (auch NaN): Dann bleibt der ganze Stand, wie er war. Art 0 schaltet aus (die übrigen Werte gelten weiter).
    function set_color_vision(new_kind, new_mode, new_strength, ui) result(ok)
        integer, intent(in) :: new_kind, new_mode
        real(c_float), intent(in) :: new_strength
        logical, intent(in) :: ui
        logical :: ok

        ok = .false.
        if (new_kind < COLOR_VISION_NONE .or. new_kind > COLOR_VISION_TRITANOPIA) return
        if (new_mode /= COLOR_VISION_CORRECT .and. new_mode /= COLOR_VISION_SIMULATE) return
        if (.not. (new_strength >= 0.0_c_float .and. new_strength <= 1.0_c_float)) return
        kind = new_kind
        mode = new_mode
        strength = new_strength
        with_ui = ui
        ok = .true.
    end function set_color_vision

    pure function color_vision_kind() result(value)
        integer :: value
        value = kind
    end function color_vision_kind

    pure function color_vision_mode() result(value)
        integer :: value
        value = mode
    end function color_vision_mode

    pure function color_vision_strength() result(value)
        real(c_float) :: value
        value = strength
    end function color_vision_strength

    pure function color_vision_ui() result(on)
        logical :: on
        on = with_ui
    end function color_vision_ui

end module engine_color_vision
