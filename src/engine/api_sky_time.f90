! Zeit-/Lichtvertrag: dauerhafter CPU-Zustand, keine GPU-Ressourcen.
module api_sky_time
    use, intrinsic :: iso_c_binding, only: c_double, c_int, c_bool, c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: atmosphere_light, only: sky_cache
    use :: atmosphere_reference, only: earth_transmission
    use :: exposure_control, only: exposure_settings,configure_exposure
    use :: math3d, only: normalize
    use :: sky_time, only: calendar_day, sky_configure, sky_sample, sky_clock, sky_light
    use :: engine_world, only: world_clock, world_light, lights, legacy_sun_direction
    implicit none
    private
    type(sky_cache), save :: supply_cache
    public :: api_set_atmosphere, api_atmosphere_mode
    public :: api_world_date, api_sky_configure, api_sky_value, prepare_sky_light
    public :: directional_shadow_direction
    public :: api_sky_restore_exposure
    public :: api_sky_restore
contains
    ! Dieselbe vorbereitete Zeichenzeit wie die Quellen; der Besitzer stammt aus dem festen Spielschritt.
    function directional_shadow_direction() result(direction)
        real(c_float) :: direction(3)
        direction=lights%sun_direction
    end function
    function api_set_atmosphere(mode,aerosol) result(ok)
        integer(c_int), intent(in) :: mode
        real(c_float), intent(in) :: aerosol
        logical(c_bool) :: ok
        ok=.false.
        if(mode<0 .or. mode>1) return
        if(.not. ieee_is_finite(aerosol)) return
        if(aerosol<0 .or. aerosol>10) return
        lights%atmosphere=mode==1
        lights%atmosphere_aerosol=aerosol
        lights%atmosphere_sea_level=real(world_clock%sea_level,c_float)
        call prepare_sky_light(1.0_c_double)
        ok=.true.
    end function
    function api_atmosphere_mode() result(mode)
        integer(c_int) :: mode
        mode=merge(1_c_int,0_c_int,lights%atmosphere)
    end function
    function api_world_date(year, month, day, seconds) result(value)
        integer(c_int), intent(in) :: year, month, day
        real(c_double), intent(in) :: seconds
        real(c_double) :: value
        value = calendar_day(int(year),int(month),int(day),seconds)
    end function

    function api_sky_configure(enabled, manual, epoch, elapsed, rate, latitude, longitude, sea_level, &
                               north, refraction, pressure, temperature, azimuth, altitude) result(ok)
        real(c_double), intent(in) :: enabled, manual, epoch, elapsed, rate, latitude, longitude, sea_level
        real(c_double), intent(in) :: north, refraction, pressure, temperature, azimuth, altitude
        logical(c_bool) :: ok
        logical :: was_enabled
        was_enabled = world_clock%enabled
        ok = sky_configure(world_clock, [enabled,manual,epoch,elapsed,rate,latitude,longitude,sea_level, &
                                        north,refraction,pressure,temperature,azimuth,altitude])
        if (.not. ok) return
        if (.not. was_enabled .and. world_clock%enabled) legacy_sun_direction = lights%sun_direction
        if (was_enabled .and. .not. world_clock%enabled) lights%sun_direction = legacy_sun_direction
        call prepare_sky_light(1.0_c_double)
    end function

    ! Einzelne Double-Werte: kein FFI-Zeiger und kein temporäres Ergebnisfeld.
    function api_sky_value(index) result(value)
        integer(c_int), intent(in) :: index
        real(c_double) :: value
        real(c_double) :: v(14)
        v = [merge(1.0_c_double,0.0_c_double,world_clock%enabled), &
             merge(1.0_c_double,0.0_c_double,world_clock%manual),world_clock%epoch,world_clock%elapsed, &
             world_clock%rate,world_clock%latitude,world_clock%longitude,world_clock%sea_level,world_clock%north, &
             merge(1.0_c_double,0.0_c_double,world_clock%refraction),world_clock%pressure,world_clock%temperature, &
             world_clock%azimuth,world_clock%altitude]
        value = 0
        if (index >= 1 .and. index <= 14) then
            value = v(index)
        else
            block
                use :: sky_time, only: sky_light
                type(sky_light) :: current
                current = sky_sample(world_clock,1.0_c_double)
                select case(index)
                case(15:17)
                    value = current%sun_direction(index-14)
                case(18)
                    value = current%sun_azimuth
                case(19)
                    value = current%sun_altitude
                case(20)
                    value = current%sun_apparent_altitude
                case(21)
                    value = current%sun_distance_au
                end select
            end block
        end if
    end function

    ! Den Stand eines Spielstands zuerst prüfen; ein Fehler setzt die Uhr nicht teilweise.
    function api_sky_restore(enabled, manual, epoch, elapsed, rate, latitude, longitude, sea_level, &
        north, refraction, pressure, temperature, azimuth, altitude) result(ok)
        real(c_double), intent(in) :: enabled, manual, epoch, elapsed, rate, latitude
        real(c_double), intent(in) :: longitude, sea_level, north, refraction, pressure, temperature
        real(c_double), intent(in) :: azimuth, altitude
        logical(c_bool) :: ok
        logical :: was_enabled
        type(sky_clock) :: new_clock
        new_clock=world_clock
        ok=sky_configure(new_clock,[enabled, manual, epoch, elapsed, rate, latitude, longitude, &
            sea_level, north, refraction, pressure, temperature, azimuth, altitude])
        if(.not.ok) return
        was_enabled=world_clock%enabled
        world_clock=new_clock
        if(.not.was_enabled .and. world_clock%enabled) legacy_sun_direction=lights%sun_direction
        if(was_enabled .and. .not.world_clock%enabled) lights%sun_direction=legacy_sun_direction
        call prepare_sky_light(1.0_c_double)
    end function

    function api_sky_restore_exposure(enabled, manual, epoch, elapsed, rate, latitude, &
        longitude, sea_level, north, refraction, pressure, temperature, &
        azimuth, altitude, adaptation_enabled, bright_seconds, dark_seconds, minimum_ev, maximum_ev) result(ok)
        real(c_double), intent(in) :: enabled, manual, epoch, elapsed, rate, latitude
        real(c_double), intent(in) :: longitude, sea_level, north, refraction, pressure, temperature
        real(c_double), intent(in) :: azimuth, altitude, adaptation_enabled, bright_seconds, dark_seconds, minimum_ev, maximum_ev
        logical(c_bool) :: ok
        type(exposure_settings) :: candidate
        ok=.false.
        if(.not.ieee_is_finite(adaptation_enabled)) return
        if(adaptation_enabled/=0 .and. adaptation_enabled/=1) return
        ! Die Messart gehört nicht zum Spielstand (Spielkonfiguration wie der Automatikschalter) und bleibt stehen.
        candidate=lights%exposure_adaptation
        if(.not.configure_exposure(candidate,[bright_seconds,dark_seconds,minimum_ev,maximum_ev])) return
        candidate%enabled=adaptation_enabled==1
        ! Alle neuen Felder sind gültig, bevor der bestehende atomare Uhrsetzer übernehmen darf.
        ok=api_sky_restore(enabled, manual, epoch, elapsed, rate, latitude, &
        longitude, sea_level, north, refraction, pressure, temperature, &
        azimuth, altitude)
        if(ok) lights%exposure_adaptation=candidate
    end function

    ! Ein gemeinsamer abgeleiteter Lichtstand für Haupt-/Nebenbild und Fotos.
    ! Die abgeschaltete Option schreibt keinerlei alte Lichtwerte.
    subroutine prepare_sky_light(blend)
        real(c_double), intent(in) :: blend
        if (world_clock%enabled) then
            world_light = sky_sample(world_clock,blend)
            lights%sun_direction = real(world_light%sun_direction,c_float)
        end if
        if (lights%atmosphere) then
            lights%atmosphere_sea_level=real(world_clock%sea_level,c_float)
            lights%atmosphere_source=1.0_c_float
            if(world_clock%enabled) lights%atmosphere_source=real(1.0_c_double/world_light%sun_distance_au**2,c_float)
            lights%atmosphere_sun_color=lights%atmosphere_source*real(earth_transmission(1.0_c_double, &
                real(normalized_sun_y(),c_double),real(lights%atmosphere_aerosol,c_double)),c_float)
            call supply_cache%update(normalize(lights%sun_direction),lights%atmosphere_source, &
                lights%atmosphere_aerosol,lights%cloud_cover,lights%cloud_height,lights%atmosphere_sea_level)
            lights%atmosphere_light=supply_cache%supply
        end if
    end subroutine
    function normalized_sun_y() result(y)
        real(c_float) :: y, direction(3)
        direction=normalize(lights%sun_direction)
        y=direction(2)
    end function
end module api_sky_time
