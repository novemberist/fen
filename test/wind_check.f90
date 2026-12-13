! Area: world
! Modultest für wind: Grundströmung, Böen in ihren Grenzen, Böen wandern mit dem Wind.
program wind_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: wind
    implicit none

    type(wind_state) :: air, later
    real(c_float) :: v(3), lowest, highest, total, swell
    integer :: failures, i

    failures = 0

    call aim(air, [4.0_c_float, 3.0_c_float], 0.0_c_float)
    v = wind_at(air, [10.0_c_float, 5.0_c_float, -7.0_c_float])
    call check("ohne Böen überall die Grundströmung, waagerecht", all(abs(v - [4.0_c_float, 0.0_c_float, 3.0_c_float]) < 1.0e-5))

    call aim(air, [4.0_c_float, 3.0_c_float], 0.6_c_float)
    lowest = huge(1.0_c_float)
    highest = -huge(1.0_c_float)
    total = 0.0_c_float
    do i = 1, 4000
        swell = gust(air, real(i, c_float) * 1.7_c_float, real(mod(i * 37, 400), c_float))
        lowest = min(lowest, swell)
        highest = max(highest, swell)
        total = total + swell
    end do
    call check("Böen bleiben zwischen -1 und 1 und nutzen den Bereich", lowest >= -1.0_c_float .and. highest <= 1.0_c_float &
               .and. lowest < -0.6_c_float .and. highest > 0.6_c_float)
    call check("und heben sich im Mittel auf", abs(total / 4000.0_c_float) < 0.05_c_float)
    v = wind_at(air, [10.0_c_float, 0.0_c_float, -7.0_c_float])
    call check("mit Böen: dieselbe Richtung, Stärke im erlaubten Bereich", abs(v(1) * 3.0_c_float - v(3) * 4.0_c_float) < 1.0e-4 &
               .and. norm2(v) >= 5.0_c_float * 0.4_c_float - 1.0e-4 .and. norm2(v) <= 5.0_c_float * 1.6_c_float + 1.0e-4)

    ! Eine Bö wandert mit dem Wind: Zwei Sekunden später steht sie zwei Sekunden Weg weiter.
    later = air
    do i = 1, 120
        call advance(later, 1.0_c_float / 60.0_c_float)
    end do
    call check("Böen wandern mit dem Wind", abs(gust(later, 10.0_c_float + 8.0_c_float, -7.0_c_float + 6.0_c_float) &
                                               - gust(air, 10.0_c_float, -7.0_c_float)) < 1.0e-4_c_float)
    call check("und sind an derselben Stelle später anders", abs(gust(later, 10.0_c_float, -7.0_c_float) &
                                                               - gust(air, 10.0_c_float, -7.0_c_float)) > 0.01_c_float)

    ! Eine neue Einstellung gilt nicht schlagartig: Der Wind frischt auf, und die Böen springen dabei nicht.
    call aim(later, [16.0_c_float, 12.0_c_float], 0.9_c_float)
    call check("neue Einstellung: zunächst weht es wie zuvor", all(abs(later%flow - [4.0_c_float, 3.0_c_float]) < 1.0e-4))
    swell = gust(later, 10.0_c_float, -7.0_c_float)
    call advance(later, 1.0_c_float / 60.0_c_float)
    call check("einen Schritt später kaum anders", abs(gust(later, 10.0_c_float, -7.0_c_float) - swell) < 0.05_c_float &
               .and. norm2(later%flow) > 5.0_c_float .and. norm2(later%flow) < 5.2_c_float)
    do i = 1, 900
        call advance(later, 1.0_c_float / 60.0_c_float)
    end do
    call check("nach einer Weile ist er angekommen", all(abs(later%flow - [16.0_c_float, 12.0_c_float]) < 0.1_c_float) &
               .and. abs(later%gusts - 0.9_c_float) < 0.01_c_float)
    air = wind_state()
    call aim(air, [9.0_c_float, 0.0_c_float], 0.2_c_float)
    call check("vor dem ersten Schritt gilt eine Einstellung sofort", all(air%flow == [9.0_c_float, 0.0_c_float]) &
               .and. air%gusts == 0.2_c_float)

    air%flow = 0.0_c_float
    call check("Windstille: nichts", all(wind_at(air, [1.0_c_float, 2.0_c_float, 3.0_c_float]) == 0.0_c_float))

    if (failures == 0) then
        print '(a)', "wind_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "wind_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program wind_check
