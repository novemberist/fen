! Area: materials
! Parallax: Welt-nach-UV-Metrik, Suche und Abblendung des CPU-Gegenstücks zu mesh.frag an ausrechenbaren Fällen,
! dazu Regeln und die 16-Bit-Mipkette der Höhen auf der Grafikkarte. Ohne Grafikkarte.
program height_parallax_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int16_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: height_maps, only: height_data, height_assignment, height_from_float
    use :: height_parallax, only: parallax_per_height, parallax_weight, parallax_search32, parallax_steps
    use :: height_parallax_rules, only: parallax_registry, valid_parallax_settings
    use :: height_import, only: height_parallax_settings
    use :: height_textures, only: height_mip_words, height_mip_levels
    implicit none
    integer :: failures = 0, checks = 0
    real(c_float), parameter :: N(3) = [0.0_c_float, 0.0_c_float, 1.0_c_float]

    call metric_cases()
    call search_cases()
    call weight_cases()
    call rule_cases()
    call mip_cases()
    if (failures == 0) then
        print '(a,i0,a)', 'height_parallax_check: alle Prüfungen bestanden (', checks, ')'
    else
        print '(a,i0,a)', 'height_parallax_check: ', failures, ' Fehler'
        error stop 1
    end if
contains
    subroutine check(ok, text)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: text
        checks = checks + 1
        if (.not. ok) then
            failures = failures + 1
            print '(2a)', 'FEHLER: ', text
        end if
    end subroutine check

    ! Ableitungen eines ebenen Stücks mit dP/du = a, dP/dv = b für gewählte UV-Ableitungen nach dem Bildpunkt.
    subroutine derivatives(a, b, ux, uy, px, py)
        real(c_float), intent(in) :: a(3), b(3), ux(2), uy(2)
        real(c_float), intent(out) :: px(3), py(3)
        px = a * ux(1) + b * ux(2)
        py = a * uy(1) + b * uy(2)
    end subroutine derivatives

    ! Der Versatz je Meter Höhe muss genau den tangentialen Weltversatz des Strahls ergeben: a·du + b·dv = (V − N c)/c.
    subroutine expect_metric(a, b, ux, uy, view, text)
        real(c_float), intent(in) :: a(3), b(3), ux(2), uy(2), view(3)
        character(len=*), intent(in) :: text
        real(c_float) :: px(3), py(3), per(2), c, v(3), world(3), wanted(3)
        logical :: ok
        v = view / norm2(view)
        call derivatives(a, b, ux, uy, px, py)
        call parallax_per_height(px, py, ux, uy, N, v, per, c, ok)
        ! Gegen die Fläche projizierte Achsen: Nur deren Ebene trägt den Versatz.
        world = (a - N * dot_product(N, a)) * per(1) + (b - N * dot_product(N, b)) * per(2)
        wanted = (v - N * c) / c
        call check(ok .and. norm2(world - wanted) <= 2e-5_c_float * max(1.0_c_float, norm2(wanted)), text)
    end subroutine expect_metric

    subroutine metric_cases()
        real(c_float) :: px(3), py(3), per(2), c
        real(c_float), parameter :: UX(2) = [0.013_c_float, -0.004_c_float], UY(2) = [0.002_c_float, 0.011_c_float]
        logical :: ok
        call expect_metric([2.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, -2.0_c_float, 0.0_c_float], UX, UY, &
                           [0.6_c_float, 0.3_c_float, 0.7_c_float], 'Metrik: Wand x, −y, 2 m je UV')
        call expect_metric([-2.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, -2.0_c_float, 0.0_c_float], UX, UY, &
                           [0.6_c_float, 0.3_c_float, 0.7_c_float], 'Metrik: u gespiegelt')
        call expect_metric([0.0_c_float, 1.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], UX, UY, &
                           [-0.5_c_float, 0.2_c_float, 0.8_c_float], 'Metrik: um 90° gedreht')
        call expect_metric([3.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, -0.5_c_float, 0.0_c_float], UX, UY, &
                           [0.3_c_float, -0.6_c_float, 0.5_c_float], 'Metrik: ungleiche Achsen')
        call expect_metric([1.0_c_float, 0.0_c_float, 0.0_c_float], [0.6_c_float, 0.8_c_float, 0.0_c_float], UX, UY, &
                           [0.4_c_float, 0.4_c_float, 0.6_c_float], 'Metrik: geschert')
        ! Weltachsen mit Anteil entlang der Normale (gekrümmt angenähert): die Projektion auf die Fläche zählt.
        call expect_metric([1.0_c_float, 0.0_c_float, 0.3_c_float], [0.0_c_float, -1.0_c_float, -0.2_c_float], UX, UY, &
                           [0.3_c_float, 0.2_c_float, 0.9_c_float], 'Metrik: Ableitungen mit Normalanteil')
        ! Frontal: kein Versatz.
        call derivatives([1.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], UX, UY, px, py)
        call parallax_per_height(px, py, UX, UY, N, N, per, c, ok)
        call check(ok .and. all(per == 0.0_c_float), 'Metrik: frontal null')
        ! Streifend unter 0,08: abgewiesen.
        call parallax_per_height(px, py, UX, UY, N, [0.997_c_float, 0.0_c_float, 0.0775_c_float], per, c, ok)
        call check(.not. ok .and. all(per == 0.0_c_float), 'Metrik: streifend abgewiesen')
        ! Entartete UV (beide Ableitungen parallel) und Null-UV.
        call parallax_per_height(px, py, [0.01_c_float, 0.02_c_float], [0.02_c_float, 0.04_c_float], N, &
                                 [0.3_c_float, 0.0_c_float, 0.95_c_float], per, c, ok)
        call check(.not. ok, 'Metrik: entartete UV abgewiesen')
        call parallax_per_height(px, py, [0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float], N, &
                                 [0.3_c_float, 0.0_c_float, 0.95_c_float], per, c, ok)
        call check(.not. ok, 'Metrik: Null-UV abgewiesen')
        ! Ort ohne Ausdehnung entlang einer UV-Achse (Gram-Determinante null).
        call derivatives([1.0_c_float, 0.0_c_float, 0.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], UX, UY, px, py)
        call parallax_per_height(px, py, UX, UY, N, [0.3_c_float, 0.0_c_float, 0.95_c_float], per, c, ok)
        call check(.not. ok, 'Metrik: Gram-Determinante null abgewiesen')
        call check(parallax_steps(1.0_c_float, 8, 32) == 8 .and. parallax_steps(0.0_c_float, 8, 32) == 32 &
                   .and. parallax_steps(0.5_c_float, 8, 32) == 20 .and. parallax_steps(0.3_c_float, 4, 4) == 4, &
                   'Schrittzahl nach Winkel')
    end subroutine metric_cases

    function field_of(kind, width) result(data)
        character(len=*), intent(in) :: kind
        integer, intent(in) :: width
        type(height_data) :: data
        real(c_float), allocatable :: values(:, :)
        character(len=:), allocatable :: error
        integer :: x
        allocate (values(width, 4))
        select case (kind)
        case ('low')
            values = 0.0_c_float
        case ('half')
            values = 0.5_c_float
        case ('high')
            values = 1.0_c_float
        case ('ramp')
            ! Linear in u über die Texelmitten: bilinear exakt h(u) = u im Inneren.
            do x = 1, width
                values(x, :) = (real(x, c_float) - 0.5_c_float) / real(width, c_float)
            end do
        case ('step')
            do x = 1, width
                values(x, :) = merge(1.0_c_float, 0.0_c_float, x <= width / 2)
            end do
        end select
        call height_from_float(values, kind, kind /= 'ramp', data, error)
        if (len(error) > 0) error stop 'Testhöhe'
    end function field_of

    subroutine search_cases()
        type(height_data) :: data
        type(height_assignment) :: p
        real(c_float) :: shift(2), per(2), z, fine_z, depth, u0, t, f, lowest_f
        integer :: samples, count, i
        p%midlevel = 1.0_c_float
        per = [0.4_c_float, -0.15_c_float]
        depth = 0.05_c_float
        ! Konstant 0 mit Bezug 1: genau der ganze Hub tiefer.
        data = field_of('low', 8)
        call parallax_search32(data, p, depth, [0.3_c_float, 0.6_c_float], per, 16, shift, samples)
        call check(all(abs(shift - (-per * depth)) <= 1e-7_c_float), 'Suche: konstant 0 ergibt den ganzen Hub')
        call check(samples <= 16 + 3, 'Suche: höchstens Schritte + 3 Proben')
        ! Konstant 1/2: halber Hub.
        data = field_of('half', 8)
        call parallax_search32(data, p, depth, [0.3_c_float, 0.6_c_float], per, 8, shift, samples)
        call check(all(abs(shift - (-per * depth * 0.5_c_float)) <= 1e-7_c_float), 'Suche: konstant 1/2')
        ! Konstant 1 (Bezugshöhe): keine Verschiebung, eine Probe.
        data = field_of('high', 8)
        call parallax_search32(data, p, depth, [0.3_c_float, 0.6_c_float], per, 8, shift, samples)
        call check(all(shift == 0.0_c_float) .and. samples == 1, 'Suche: Bezugshöhe neutral')
        ! Bezug 1/2 auf flacher Höhe 1/2: ebenfalls neutral.
        p%midlevel = 0.5_c_float
        data = field_of('half', 8)
        call parallax_search32(data, p, depth, [0.3_c_float, 0.6_c_float], per, 8, shift, samples)
        call check(all(abs(shift) <= 1e-8_c_float), 'Suche: Bezug 1/2 auf flacher Höhe neutral')
        p%midlevel = 1.0_c_float
        ! Lineare Rampe h = u: z = depth·(u0 + pu·z − 1) hat die Lösung z = depth·(u0 − 1)/(1 − depth·pu).
        data = field_of('ramp', 256)
        u0 = 0.55_c_float
        call parallax_search32(data, p, depth, [u0, 0.5_c_float], per, 12, shift, samples)
        z = depth * (u0 - 1.0_c_float) / (1.0_c_float - depth * per(1))
        call check(all(abs(shift - per * z) <= 2e-6_c_float), 'Suche: Rampe exakt (Sekante)')
        ! Stufe (Kante einer Höhe 1 neben 0): Ergebnis gleich einer sehr feinen Suche, solange kein Schritt die
        ! Kante überspringt; dann im Abstand eines Schritts.
        data = field_of('step', 64)
        per = [6.0_c_float, 0.0_c_float]
        do i = 0, 20
            u0 = 0.40_c_float + 0.01_c_float * real(i, c_float)
            count = 8
            call parallax_search32(data, p, depth, [u0, 0.5_c_float], per, count, shift, samples)
            ! Feine Referenz: erste Stelle t mit f(t) >= 0 in 20000 Schritten.
            fine_z = -depth
            lowest_f = -1.0_c_float
            do samples = 0, 20000
                t = depth * real(samples, c_float) / 20000.0_c_float
                f = t - depth * (1.0_c_float - data%sample32([u0 + per(1) * (-t), 0.5_c_float]))
                if (f >= 0.0_c_float) then
                    fine_z = -t
                    exit
                end if
            end do
            call check(abs(shift(1) / per(1) - fine_z) <= depth / real(count, c_float) + 1e-6_c_float, &
                       'Suche: Stufe innerhalb eines Schritts der feinen Suche')
        end do
        ! Hub unter der Schranke: nichts.
        call parallax_search32(field_of('low', 8), p, 1e-6_c_float, [0.3_c_float, 0.6_c_float], per, 8, shift, samples)
        call check(all(shift == 0.0_c_float) .and. samples == 0, 'Suche: Hub unter der Schranke unverändert')
    end subroutine search_cases

    subroutine weight_cases()
        call check(parallax_weight(0.5_c_float, 5.0_c_float, 8.0_c_float, 15.0_c_float, 0.0_c_float, 0.01_c_float) &
                   == 1.0_c_float, 'Gewicht: nah und steil voll')
        call check(parallax_weight(0.08_c_float, 5.0_c_float, 8.0_c_float, 15.0_c_float, 0.0_c_float, 0.01_c_float) &
                   == 0.0_c_float, 'Gewicht: streifend null')
        call check(parallax_weight(0.5_c_float, 15.0_c_float, 8.0_c_float, 15.0_c_float, 0.0_c_float, 0.01_c_float) &
                   == 0.0_c_float, 'Gewicht: ab Ende der Abblendung null')
        call check(parallax_weight(0.5_c_float, 5.0_c_float, 8.0_c_float, 15.0_c_float, 4.0_c_float, 0.01_c_float) &
                   == 0.0_c_float, 'Gewicht: ab Mipstufe 4 null')
        call check(parallax_weight(0.5_c_float, 5.0_c_float, 8.0_c_float, 15.0_c_float, 0.0_c_float, 0.1_c_float) &
                   == 0.0_c_float, 'Gewicht: UV-Versatz 0,10 null')
        ! Stetig: kleine Schritte ändern wenig.
        call check(abs(parallax_weight(0.5_c_float, 11.5_c_float, 8.0_c_float, 15.0_c_float, 3.0_c_float, 0.05_c_float) &
                       - parallax_weight(0.5_c_float, 11.5001_c_float, 8.0_c_float, 15.0_c_float, 3.0001_c_float, &
                                         0.05_c_float)) < 1e-3_c_float, 'Gewicht: stetig')
    end subroutine weight_cases

    subroutine rule_cases()
        type(parallax_registry) :: rules
        type(height_parallax_settings) :: settings, got
        logical :: found, enabled
        settings = height_parallax_settings(6, 20, 4.0_c_float, 9.0_c_float)
        call check(valid_parallax_settings(settings), 'Regel: gültige Werte')
        call check(.not. valid_parallax_settings(height_parallax_settings(3, 20, 4.0_c_float, 9.0_c_float)) .and. &
                   .not. valid_parallax_settings(height_parallax_settings(8, 33, 4.0_c_float, 9.0_c_float)) .and. &
                   .not. valid_parallax_settings(height_parallax_settings(20, 8, 4.0_c_float, 9.0_c_float)) .and. &
                   .not. valid_parallax_settings(height_parallax_settings(8, 32, 9.0_c_float, 9.0_c_float)) .and. &
                   .not. valid_parallax_settings(height_parallax_settings(8, 32, 1.0_c_float, 1001.0_c_float)), &
                   'Regel: Grenzen abgewiesen')
        call check(.not. rules%set('a.gltf', '', .false., .true., height_parallax_settings(2, 3, 0.0_c_float, &
                   1.0_c_float)) .and. rules%changes == 0, 'Regel: Fehler ändert nichts')
        call check(rules%set('a.gltf', '', .false., .true., settings), 'Regel: Modell')
        call check(rules%set('a.gltf', 'Stein', .false., .false., settings), 'Regel: Sperre je Material')
        call rules%get('a.gltf', 'Stein', got, found, enabled)
        call check(found .and. .not. enabled, 'Regel: Material vor Modell')
        call rules%get('a.gltf', 'Holz', got, found, enabled)
        call check(found .and. enabled .and. got%min_steps == 6 .and. got%fade_end == 9.0_c_float, 'Regel: Modell erbt')
        call check(rules%set('a.gltf', 'Stein', .true., .false., settings), 'Regel: Rücknahme')
        call rules%get('a.gltf', 'Stein', got, found, enabled)
        call check(found .and. enabled, 'Regel: nach Rücknahme gilt das Modell')
        call rules%get('b.gltf', 'Stein', got, found, enabled)
        call check(.not. found, 'Regel: fremder Pfad ohne Regel')
        call check(rules%changes == 3, 'Regel: Zähler je Änderung')
    end subroutine rule_cases

    subroutine mip_cases()
        real(c_float) :: values(5, 3)
        integer(c_int16_t), allocatable :: words(:)
        integer(int64), allocatable :: offsets(:)
        integer, allocatable :: dims(:, :)
        integer :: x, y
        do y = 1, 3
            do x = 1, 5
                values(x, y) = real(x + 5 * (y - 1) - 1, c_float) / 14.0_c_float
            end do
        end do
        call height_mip_words(values, words, offsets, dims)
        call check(height_mip_levels(5, 3) == 3 .and. size(offsets) == 3, 'Mips: Zahl der Stufen')
        call check(all(dims(:, 1) == [5, 3]) .and. all(dims(:, 2) == [2, 1]) .and. all(dims(:, 3) == [1, 1]), &
                   'Mips: Maße')
        call check(all(mod(offsets, 16_int64) == 0), 'Mips: Versätze ausgerichtet')
        call check(word(words, offsets(1), 1) == 0 .and. word(words, offsets(1), 15) == 65535, 'Mips: 0 und 1 exakt')
        ! Stufe 2, Texel 1: Mittel der Texel (1,1), (2,1), (1,2), (2,2) = (0 + 1 + 5 + 6)/4 /14.
        call check(word(words, offsets(2), 1) == nint(3.0 / 14.0 * 65535.0), 'Mips: Mittel über 2 × 2')
        call check(word(words, offsets(2), 2) == nint(5.0 / 14.0 * 65535.0), 'Mips: ungerade Seite ohne letzte Spalte')
    end subroutine mip_cases

    integer function word(words, offset, index) result(n)
        integer(c_int16_t), intent(in) :: words(:)
        integer(int64), intent(in) :: offset
        integer, intent(in) :: index
        n = int(words(offset / 2 + index))
        if (n < 0) n = n + 65536
    end function word
end program height_parallax_check
