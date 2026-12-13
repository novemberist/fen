! Optionale Hell-/Dunkeladaption; F5 und Weltleeren behalten die native Lichtkonfiguration.
module api_exposure
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_int
    use :: engine_world, only: lights
    use :: exposure_control, only: configure_exposure, configure_metering, exposure_settings
    implicit none
    private
    public :: api_set_exposure_adaptation, api_clear_exposure_adaptation, api_exposure_value, api_set_exposure_metering
contains
    function api_set_exposure_adaptation(bright,dark,minimum,maximum) result(ok)
        real(c_double), intent(in) :: bright,dark,minimum,maximum
        logical(c_bool) :: ok
        ok=configure_exposure(lights%exposure_adaptation,[bright,dark,minimum,maximum])
    end function
    ! Messart der neuen Adaption (0 Mittel, 1 Fenster low..high); wirkt nur mit set_exposure_adaptation.
    function api_set_exposure_metering(method,low,high) result(ok)
        real(c_double), intent(in) :: method,low,high
        logical(c_bool) :: ok
        ok=configure_metering(lights%exposure_adaptation,method,low,high)
    end function
    subroutine api_clear_exposure_adaptation()
        lights%exposure_adaptation=exposure_settings()
    end subroutine
    function api_exposure_value(index) result(value)
        integer(c_int), intent(in) :: index
        real(c_double) :: value
        value=0
        select case(index)
        case(1)
            value=merge(1.0_c_double,0.0_c_double,lights%exposure_adaptation%enabled)
        case(2)
            value=real(lights%exposure_adaptation%bright_seconds,c_double)
        case(3)
            value=real(lights%exposure_adaptation%dark_seconds,c_double)
        case(4)
            value=real(lights%exposure_adaptation%minimum_ev,c_double)
        case(5)
            value=real(lights%exposure_adaptation%maximum_ev,c_double)
        case(6)
            value=real(lights%exposure_adaptation%metering,c_double)
        case(7)
            value=real(lights%exposure_adaptation%low_share,c_double)
        case(8)
            value=real(lights%exposure_adaptation%high_share,c_double)
        end select
    end function
end module
