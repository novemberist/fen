! Area: sky
! Kalender, Sonnenrichtung gegen feste unabhängige Meeus/NOAA-Referenzen und Zustandsvertrag.
program sky_time_check
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: sky_time, only: sky_clock, sky_light, calendar_day, solar_position, sky_configure, sky_sample
    implicit none
    type(sky_clock) :: clock, saved
    type(sky_light) :: a, b
    real(real64) :: v(14), day, lat, lon, az, alt, distance, expected_az, expected_alt, dot, error, worst
    real(real64), parameter :: RAD = acos(-1.0_real64)/180
    integer :: unit, status, rows, i, year

    call check(calendar_day(2000,1,1,43200.0_real64) == 1.5_real64,'J2000')
    call check(calendar_day(1900,1,1,0.0_real64) == -36523.0_real64,'1900 Januar')
    call check(calendar_day(2100,12,31,0.0_real64) == 36890.0_real64,'2100 Dezember')
    call check(calendar_day(1900,2,29,0.0_real64) == -1.0e9_real64,'1900 kein Schaltjahr')
    call check(calendar_day(2100,2,29,0.0_real64) == -1.0e9_real64,'2100 kein Schaltjahr')
    call check(calendar_day(2000,2,29,0.0_real64)+1 == calendar_day(2000,3,1,0.0_real64),'2000 Schaltjahr')
    call check(calendar_day(2024,2,29,0.0_real64)+1 == calendar_day(2024,3,1,0.0_real64),'2024 Schaltjahr')
    call check(calendar_day(2024,0,1,0.0_real64) == -1.0e9_real64,'Monat null')
    call check(calendar_day(2024,13,1,0.0_real64) == -1.0e9_real64,'Monat 13')
    call check(calendar_day(2024,4,31,0.0_real64) == -1.0e9_real64,'April 31')
    call check(calendar_day(2024,1,1,86400.0_real64) == -1.0e9_real64,'Schaltsekunde abweisen')
    call check(calendar_day(2024,1,1,ieee_value(0.0_real64,ieee_quiet_nan)) == -1.0e9_real64,'NaN')
    do year = 1900, 2099
        day = calendar_day(year+1,1,1,0.0_real64)-calendar_day(year,1,1,0.0_real64)
        if (mod(year,4) == 0 .and. year /= 1900) then
            call check(day == 366,'Länge Schaltjahr')
        else
            call check(day == 365,'Länge Gemeinjahr')
        end if
    end do
    open(newunit=unit,file='test/reference/sky_time.txt',status='old',action='read')
    rows = 0
    worst = 0
    do
        read(unit,*,iostat=status) day,lat,lon,expected_az,expected_alt
        if (status < 0) exit
        call check(status == 0,'Referenz lesbar')
        call solar_position(day,lat,lon,az,alt,distance)
        dot = sin(alt*RAD)*sin(expected_alt*RAD)+cos(alt*RAD)*cos(expected_alt*RAD)*cos((az-expected_az)*RAD)
        error = acos(max(-1.0_real64,min(1.0_real64,dot)))/RAD
        worst = max(worst,error)
        if (error > 0.1_real64) print *, day,lat,lon,az,alt,expected_az,expected_alt,error
        call check(error <= 0.1_real64,'Sonnenrichtung höchstens 0,1 Grad')
        call check(distance > 0.98 .and. distance < 1.02,'Entfernung AE')
        rows = rows+1
    end do
    close(unit)
    call check(rows == 1682,'Vollständige unabhängige Tabelle')

    v = [1.0_real64,0.0_real64,9000.0_real64,0.0_real64,120.0_real64,51.62_real64,12.33_real64, &
         100.0_real64,0.0_real64,0.0_real64,1010.0_real64,10.0_real64,90.0_real64,0.0_real64]
    call check(sky_configure(clock,v),'Konfiguration')
    do i = 1, 60
        call clock%advance(1.0_real64/60)
    end do
    call check(abs(clock%elapsed-120) < 1e-10_real64,'Zeitraffer')
    a = sky_sample(clock,0.5_real64)
    saved = clock
    saved%elapsed = (clock%previous+clock%elapsed)/2
    b = sky_sample(saved,1.0_real64)
    call check(maxval(abs(a%sun_direction-b%sun_direction)) < 1e-12_real64,'Interpolation der Zeit')
    clock%rate = 0
    call clock%advance(1.0_real64/60)
    call check(clock%elapsed == 120,'Pause')
    v(4) = 123.125_real64
    call check(sky_configure(clock,v),'Schnitt')
    call check(clock%previous == clock%elapsed,'Schnitt ohne Zwischenzeit')
    saved = clock
    v(6) = ieee_value(0.0_real64,ieee_quiet_nan)
    call check(.not. sky_configure(clock,v),'NaN abweisen')
    call check(clock%elapsed == saved%elapsed .and. clock%latitude == saved%latitude,'Atomar')
    v(6) = 51.62_real64
    v(2) = 1
    v(14) = 0
    call check(sky_configure(clock,v),'Freie Regie')
    a = sky_sample(clock,1.0_real64)
    call check(maxval(abs(a%sun_direction-[1.0_real64,0.0_real64,0.0_real64])) < 1e-12_real64,'Ost +x')
    v(13) = 0
    call check(sky_configure(clock,v),'Nord')
    a = sky_sample(clock,1.0_real64)
    call check(a%sun_direction(3) == -1,'Nord -z')
    v(9) = 90
    call check(sky_configure(clock,v),'Nord gedreht')
    a = sky_sample(clock,1.0_real64)
    call check(abs(a%sun_direction(1)-1) < 1e-12_real64,'Nordwinkel nach +x')
    v(10) = 1
    call check(sky_configure(clock,v),'Refraktion')
    a = sky_sample(clock,1.0_real64)
    call check(a%sun_altitude == 0 .and. a%sun_apparent_altitude > 0.4_real64,'Geometrisch getrennt')
    v(14) = -2
    call check(sky_configure(clock,v),'Tiefe Sonne')
    a = sky_sample(clock,1.0_real64)
    call check(a%sun_apparent_altitude == -2,'Refraktion begrenzt')
    clock%enabled = .false.
    call clock%advance(1.0_real64/60)
    call check(clock%elapsed == v(4),'Ausgeschaltet keine Uhr')
    clock%enabled = .true.
    clock%manual = .false.
    clock%refraction = .false.
    clock%epoch = calendar_day(2000,2,29,86399.0_real64)
    clock%elapsed = 0
    clock%rate = 120
    call clock%advance(1.0_real64/60)
    call check(abs(clock%epoch+clock%elapsed/86400-calendar_day(2000,3,1,1.0_real64)) < 1e-10_real64, &
               'Mitternacht am Schalttag')
    saved = clock
    do i = 1, 10
        call clock%advance(1.0_real64/60)
    end do
    a = sky_sample(clock,1.0_real64)
    clock = saved
    do i = 1, 10
        call clock%advance(1.0_real64/60)
    end do
    b = sky_sample(clock,1.0_real64)
    call check(all(a%sun_direction == b%sun_direction),'Gespeicherter Lauf setzt exakt fort')
    clock%epoch = calendar_day(2100,12,31,86399.0_real64)
    clock%elapsed = 0
    call clock%advance(1.0_real64/60)
    call check(clock%elapsed == 0 .and. clock%rate == 0,'Zeitbereich endet kontrolliert')
    print '(a,f9.6,a)', 'Sonnenreferenzen: größte Abweichung ',worst,' Grad'
    print '(a)', 'sky_time_check: alle Prüfungen bestanden'
contains
    subroutine check(ok, message)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: message
        if (.not. ok) then
            print '(2a)', 'FEHLER: ',message
            stop 1
        end if
    end subroutine
end program sky_time_check
