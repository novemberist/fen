! Uhr und Sonnenbahn ohne Renderer. Eigene Umsetzung der Bahnelemente aus
! https://stjarnhimlen.se/comp/ppcomp.html (Schlyter), kein übernommener Code.
module sky_time
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: sky_clock, sky_light, calendar_day, solar_position, sky_configure, sky_sample
    real(real64), parameter :: RAD = acos(-1.0_real64) / 180.0_real64
    real(real64), parameter :: FIRST_DAY = -36523.0_real64, LAST_DAY = 36891.0_real64

    ! Richtungen zeigen zum Körper; Azimut ab Nord nach Ost, Höhe über geometrischem Horizont.
    ! Welt: y oben, Nord bei Winkel 0 entlang -z, Ost +x. north dreht Nord nach +x (Grad).
    ! Licht bleibt in Engineeinheiten; photometrische Umrechnung folgt erst mit Atmosphäre.
    type :: sky_light
        real(real64) :: sun_direction(3) = [0.0_real64, 1.0_real64, 0.0_real64]
        real(real64) :: sun_azimuth = 0, sun_altitude = 90, sun_apparent_altitude = 90
        real(real64) :: sun_distance_au = 1
    end type
    type :: sky_clock
        logical :: enabled = .false., manual = .false., refraction = .false.
        real(real64) :: epoch = 1, elapsed = 0, previous = 0, rate = 1
        real(real64) :: latitude = 51.62_real64, longitude = 12.33_real64
        real(real64) :: sea_level = 0, north = 0, pressure = 1010, temperature = 10
        real(real64) :: azimuth = 180, altitude = 45
    contains
        procedure :: advance
    end type
contains
    ! Voller gregorianischer Kalender; Epoche 1999-12-31 00:00 UTC = 0.
    pure function calendar_day(year, month, day, seconds) result(value)
        integer, intent(in) :: year, month, day
        real(real64), intent(in) :: seconds
        real(real64) :: value
        integer :: lengths(12), y, m, a, jdn
        value = -1.0e9_real64
        if (year < 1900 .or. year > 2100 .or. month < 1 .or. month > 12) return
        if (.not. ieee_is_finite(seconds)) return
        if (seconds < 0 .or. seconds >= 86400) return
        lengths = [31,28,31,30,31,30,31,31,30,31,30,31]
        if (mod(year,4) == 0 .and. (mod(year,100) /= 0 .or. mod(year,400) == 0)) lengths(2) = 29
        if (day < 1 .or. day > lengths(month)) return
        a = (14-month)/12
        y = year+4800-a
        m = month+12*a-3
        jdn = day+(153*m+2)/5+365*y+y/4-y/100+y/400-32045
        value = real(jdn-2451544,real64)+seconds/86400.0_real64
    end function

    ! Alle Felder atomar prüfen, auch beim Laden. Kein teilweiser Zustand bei kaputtem Spielstand.
    logical function sky_configure(clock, v) result(ok)
        type(sky_clock), intent(inout) :: clock
        real(real64), intent(in) :: v(14)
        real(real64) :: day
        ok = .false.
        if (.not. all(ieee_is_finite(v))) return
        if (any(v([1,2,10]) /= 0 .and. v([1,2,10]) /= 1)) return
        if (v(3) < FIRST_DAY .or. v(3) >= LAST_DAY) return
        if (abs(v(4)) > 7.0e9_real64) return
        day = v(3)+v(4)/86400.0_real64
        if (day < FIRST_DAY .or. day >= LAST_DAY) return
        if (v(5) < 0 .or. v(5) > 120 .or. abs(v(6)) > 90 .or. abs(v(7)) > 180) return
        if (v(8) < -500 .or. v(8) > 10000 .or. abs(v(9)) > 360) return
        if (v(11) < 0 .or. v(11) > 1100 .or. v(12) < -100 .or. v(12) > 100) return
        if (abs(v(13)) > 360 .or. abs(v(14)) > 90) return
        clock%enabled = v(1) == 1
        clock%manual = v(2) == 1
        clock%epoch = v(3)
        clock%elapsed = v(4)
        clock%previous = v(4)
        clock%rate = v(5)
        clock%latitude = v(6)
        clock%longitude = v(7)
        clock%sea_level = v(8)
        clock%north = v(9)
        clock%refraction = v(10) == 1
        clock%pressure = v(11)
        clock%temperature = v(12)
        clock%azimuth = v(13)
        clock%altitude = v(14)
        ok = .true.
    end function

    subroutine advance(self, dt)
        class(sky_clock), intent(inout) :: self
        real(real64), intent(in) :: dt
        real(real64) :: next
        if (.not. self%enabled) return
        self%previous = self%elapsed
        if (.not. ieee_is_finite(dt)) return
        if (dt < 0 .or. dt > 1) return
        next = self%elapsed+dt*self%rate
        ! Am Ende des zugesicherten Zeitraums anhalten, nicht in ungültige Jahre laufen.
        if (self%epoch+next/86400.0_real64 >= LAST_DAY) then
            self%rate = 0
            return
        end if
        self%elapsed = next
    end subroutine

    pure subroutine solar_position(day, latitude, longitude, azimuth, altitude, distance)
        real(real64), intent(in) :: day, latitude, longitude
        real(real64), intent(out) :: azimuth, altitude, distance
        real(real64) :: peri, ecc, anomaly, eccentric, delta, x, y, lon, oblique, ra, dec, hour, lat
        real(real64) :: east, north, up, sidereal
        integer :: i
        peri = (282.9404_real64+4.70935e-5_real64*day)*RAD
        ecc = 0.016709_real64-1.151e-9_real64*day
        anomaly = modulo(356.0470_real64+0.9856002585_real64*day,360.0_real64)*RAD
        eccentric = anomaly
        do i = 1, 5
            delta = (eccentric-ecc*sin(eccentric)-anomaly)/(1-ecc*cos(eccentric))
            eccentric = eccentric-delta
        end do
        x = cos(eccentric)-ecc
        y = sqrt(1-ecc*ecc)*sin(eccentric)
        distance = sqrt(x*x+y*y)
        lon = atan2(y,x)+peri
        oblique = (23.4393_real64-3.563e-7_real64*day)*RAD
        ra = atan2(sin(lon)*cos(oblique),cos(lon))
        dec = asin(sin(lon)*sin(oblique))
        ! Greenwich-Sternzeit, mittleres Äquinoktium des Datums; UTC als UT1-Näherung.
        sidereal = modulo(280.46061837_real64+360.98564736629_real64*(day-1.5_real64),360.0_real64)
        hour = (sidereal+longitude)*RAD-ra
        lat = latitude*RAD
        east = -cos(dec)*sin(hour)
        north = sin(dec)*cos(lat)-cos(dec)*cos(hour)*sin(lat)
        up = sin(dec)*sin(lat)+cos(dec)*cos(hour)*cos(lat)
        azimuth = modulo(atan2(east,north)/RAD,360.0_real64)
        altitude = atan2(up,sqrt(east*east+north*north))/RAD
    end subroutine

    pure function sky_sample(clock, blend) result(light)
        type(sky_clock), intent(in) :: clock
        real(real64), intent(in) :: blend
        type(sky_light) :: light
        real(real64) :: elapsed, height, angle, correction
        elapsed = clock%previous+(clock%elapsed-clock%previous)*max(0.0_real64,min(1.0_real64,blend))
        if (clock%manual) then
            light%sun_azimuth = clock%azimuth
            light%sun_altitude = clock%altitude
        else
            call solar_position(clock%epoch+elapsed/86400.0_real64,clock%latitude,clock%longitude, &
                                light%sun_azimuth,light%sun_altitude,light%sun_distance_au)
        end if
        height = light%sun_altitude
        ! Bennett/Sæmundsson-Näherung, unter -1 Grad sanft auf null bei -2 Grad begrenzt.
        ! Keine Horizontabsenkung: Bezugshöhe ordnet später Welt-y dem Atmosphärenradius zu.
        correction = 0
        if (clock%refraction .and. height > -2 .and. height < 90) then
            angle = max(-1.0_real64,height)
            correction = (1.02_real64/60)/tan((angle+10.3_real64/(angle+5.11_real64))*RAD)
            correction = correction*(clock%pressure/1010)*(283/(273+clock%temperature))
            correction = max(0.0_real64,correction)*min(1.0_real64,height+2)
        end if
        light%sun_apparent_altitude = min(90.0_real64,height+correction)
        height = light%sun_apparent_altitude*RAD
        angle = (light%sun_azimuth+clock%north)*RAD
        light%sun_direction = [cos(height)*sin(angle),sin(height),-cos(height)*cos(angle)]
    end function
end module sky_time
