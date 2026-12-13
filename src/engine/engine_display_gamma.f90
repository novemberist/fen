! Ausgabegamma: Nach Tonwertkurve und sRGB-Kodierung wird der Bildschirmwert mit einer Potenz belegt, Ausgabe =
! Bildschirmwert^g. Vorgabe 1: kein Durchgang, kein Bild ändert sich). Die Einstellung gehört der Engine wie die übrigen
! der Ansicht: Weltleeren und F5 lassen sie stehen. Das Bild wendet sie im Abschluss der Nachbearbeitung an
! (src/render/post.f90, shaders/display_gamma.frag), Fotos und Fenster gleich. Ein zweiter Wert sagt, ob die Oberfläche
! (Text, Kästen, Zeichnungen) mit transformiert wird; ohne Angabe ja. Er gilt nur, solange das Gamma selbst wirkt.
module engine_display_gamma
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: display_gamma_value, display_gamma_ui, set_display_gamma

    ! Bereich, in dem ein Gamma gilt: außerhalb wäre das Bild schwarz oder jede Stufe gespreizt.
    real(c_float), parameter, public :: DISPLAY_GAMMA_LEAST = 0.1_c_float
    real(c_float), parameter, public :: DISPLAY_GAMMA_MOST = 4.0_c_float

    real(c_float), save :: gamma = 1.0_c_float
    logical, save :: with_ui = .true.

contains

    ! Setzt das Ausgabegamma (0,1 bis 4, endlich) und ob die Oberfläche mitgeht; die Angabe gilt nur vollständig.
    ! Falsch bei ungültigem Wert: Dann bleibt der ganze Stand, wie er war.
    function set_display_gamma(value, ui) result(ok)
        real(c_float), intent(in) :: value
        logical, intent(in) :: ui
        logical :: ok

        ok = .false.
        ! NaN und Unendlich fallen hier durch (die Vergleiche sind dann falsch).
        if (.not. (value >= DISPLAY_GAMMA_LEAST .and. value <= DISPLAY_GAMMA_MOST)) return
        gamma = value
        with_ui = ui
        ok = .true.
    end function set_display_gamma

    ! Das eingestellte Ausgabegamma (1: aus).
    pure function display_gamma_value() result(value)
        real(c_float) :: value

        value = gamma
    end function display_gamma_value

    ! Ob die Oberfläche mit transformiert wird (nur wirksam, solange das Gamma nicht 1 ist).
    pure function display_gamma_ui() result(on)
        logical :: on

        on = with_ui
    end function display_gamma_ui

end module engine_display_gamma
