! Optionale Belichtungsadaption; reine Konfiguration ohne GPU- oder Weltzustand.
module exposure_control
    use, intrinsic :: iso_c_binding, only: c_float, c_double
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: exposure_settings, configure_exposure, configure_metering, automatic_limits, automatic_ceiling
    ! Messung nach ausdrücklicher Konfiguration: Mittel aller Felder des Rasters (das misst die Automatik ohne
    ! Konfiguration immer) oder als Vorgabe Mittel zwischen zwei
    ! Anteilen der nach Helligkeit geordneten Felder (Ausreißergrenze, shaders/exposure_percentile.glsl).
    integer, parameter, public :: METER_MEAN=0, METER_PERCENTILE=1
    ! Vorgaben des Fensters: die dunkelsten 30 % und die hellsten 10 % zählen nicht.
    real(c_float), parameter, public :: METER_LOW=0.3_c_float, METER_HIGH=0.9_c_float
    type :: exposure_settings
        logical :: enabled=.false.
        real(c_float) :: bright_seconds=0.5_c_float, dark_seconds=3.0_c_float
        real(c_float) :: minimum_ev=-12.0_c_float, maximum_ev=20.0_c_float
        integer :: metering=METER_PERCENTILE
        real(c_float) :: low_share=METER_LOW, high_share=METER_HIGH
    end type
contains
    logical function configure_exposure(settings,values) result(ok)
        type(exposure_settings), intent(inout) :: settings
        real(c_double), intent(in) :: values(4)
        ok=.false.
        if(.not.all(ieee_is_finite(values))) return
        if(any(values(1:2)<0) .or. any(values(1:2)>60)) return
        if(any(abs(values(3:4))>24) .or. values(3)>values(4)) return
        settings%bright_seconds=real(values(1),c_float)
        settings%dark_seconds=real(values(2),c_float)
        settings%minimum_ev=real(values(3),c_float)
        settings%maximum_ev=real(values(4),c_float)
        settings%enabled=.true.
        ok=.true.
    end function
    ! Messart 0 (Mittel) oder 1 (Fenster low..high, 0 ≤ low, low + 0,01 ≤ high ≤ 1); atomar, schaltet nichts ein.
    logical function configure_metering(settings,method,low,high) result(ok)
        type(exposure_settings), intent(inout) :: settings
        real(c_double), intent(in) :: method,low,high
        ok=.false.
        if(.not.(ieee_is_finite(method) .and. ieee_is_finite(low) .and. ieee_is_finite(high))) return
        if(method/=METER_MEAN .and. method/=METER_PERCENTILE) return
        if(low<0 .or. high>1 .or. high-low<0.01_c_double) return
        settings%metering=nint(method)
        settings%low_share=real(low,c_float)
        settings%high_share=real(high,c_float)
        ok=.true.
    end function
    ! Grenzen des Automatikfaktors für den Abschluss: nach ausdrücklicher Konfiguration 2^EV, sonst die Faktoren
    ! least/most von set_auto_exposure.
    ! Einzige Stelle der Wahl; automatic_ceiling rechnet dieselbe Obergrenze doppelt genau für den HDR-Speicherfaktor.
    pure function automatic_limits(settings,least,most) result(limits)
        type(exposure_settings), intent(in) :: settings
        real(c_float), intent(in) :: least,most
        real(c_float) :: limits(2)
        limits=[least,most]
        if(settings%enabled) limits=[2.0_c_float**settings%minimum_ev,2.0_c_float**settings%maximum_ev]
    end function
    pure function automatic_ceiling(settings,most) result(ceiling)
        type(exposure_settings), intent(in) :: settings
        real(c_float), intent(in) :: most
        real(c_double) :: ceiling
        ceiling=real(most,c_double)
        if(settings%enabled) ceiling=2.0_c_double**settings%maximum_ev
    end function
end module
