! Area: materials
! Prozedurales live im Materialprogramm: die Farbrampe (Operation 59). Nummern und Stufen (nur Fragment, nur
! Materialregel; 58 ist das Rauschen), der Prüfer (Angabe, Platz, Lagen, Farben, sich überschneidende Rampen), die
! Werte, die die Engine beim Anlegen schreibt (Kehrwerte, HSV-Punkte wie hsv_of, Rot → Cyan), das Orakel gegen den
! Rezeptkern (evaluate_recipe mit einem Konstantenknoten) über alle Übergänge × RGB/HSV, Flush to zero, Fehlerbits,
! Double = Float32, die Materialregel (Bit 27 in Wort 9, kein Lichtprogramm daneben) und die Umrechnung der Angabe in
! der Spezialisierung (Programm auf Platz 256). Ohne GPU.
program material_procedural_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: uv_programs
    use :: uv_program_rules
    use :: procedural_recipe, only: texture_recipe, evaluate_recipe, hsv_of
    use :: uv_specialization, only: specialize_uv_programs, UV_SPECIAL_RAMP, UV_SPECIAL_VALUES, UV_SPECIAL_OK, &
                                    UV_FAMILY_SHORT, UV_FAMILY_SPEC, UV_FAMILY_NONE, UV_SPECIAL_BROKEN, &
                                    UV_FAMILY_PROC, UV_SPECIAL_TOO_LONG, UV_SPECIAL_EMIT
    implicit none
    integer :: checks
    integer(int64) :: seed
    character(len=:), allocatable :: error
    checks = 0
    seed = 20261124_int64

    call check_numbers()
    call check_validator()
    call check_derived()
    call check_against_kernel()
    call check_failures()
    call check_rules()
    call check_specialized()
    print '(a, i0, a)', 'material_procedural_check: ', checks, ' Prüfungen'
    print '(a)', 'material_procedural_check: alle Prüfungen bestanden'

contains

    subroutine check_numbers()
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 2)
        real(c_float) :: k(4, 4)
        call check(UV_OP_RAMP == 59 .and. UV_SPECIAL_RAMP == UV_OP_RAMP, 'ramp ist 59 in Lader und Renderer')
        call check(uv_ramp_given(5, 8, UV_RAMP_EASE, .true.) == 5 + 8 * 131072 + 2 * 2097152 + 8388608, &
                   'Angabe: Verweis 0–16, Punktzahl 17–20, Übergang 21–22, HSV 23')
        call check(uv_ramp_vectors(2, .false.) == 4 .and. uv_ramp_vectors(8, .false.) == 12 .and. &
                   uv_ramp_vectors(5, .true.) == 2 + 1 + 10, 'Vierer je Rampe: Lagen, Kehrwerte, Farben, HSV')
        k = 0
        call ramp_constants(k, [0.0, 1.0], reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0], [3, 2]))
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0 .and. q%procedural .and. q%material .and. q%extended, &
                   'Fragment: angenommen, Stufe 2, nur Materialregel')
        call make_material_program(UV_STAGE_VERTEX, code, k, [UV_OUT_VERTEX], [1], q, error)
        call check(index(error, 'nur im Fragmentprogramm') > 0, 'Eckpunkt abgewiesen')
        call make_material_program(UV_STAGE_LIGHT, code, k, [UV_OUT_DIFFUSE], [1], q, error)
        call check(index(error, 'nur im Fragmentprogramm') > 0, 'Licht abgewiesen')
        call make_uv_program(UV_STAGE_FRAGMENT, code, k, 1, q, error)
        call check(len(error) == 0 .and. q%material, 'als UV-Programm nur über eine Materialregel')
        code(1, 2) = 58
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(index(error, 'Anweisung 2') > 0, '58 (Rauschen) weist Rampenangabe und -vierer ab')
        code(:, 2) = ins(UV_OP_ADD, 1, [0, 0], 0)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0 .and. .not. q%procedural, 'ohne Rampe keine Stufe 2')
    end subroutine check_numbers

    subroutine check_validator()
        real(c_float) :: k(4, 16)
        real(c_float) :: colors(3, 3)
        colors = reshape([0.0, 0.0, 0.0, 0.5, 0.5, 0.5, 1.0, 1.0, 1.0], [3, 3])
        k = 0
        call ramp_constants(k, [0.0, 0.5, 1.0], colors)
        call expect_ok(k, uv_ramp_given(0, 3, 0, .false.), 'drei Punkte linear')
        call expect_ok(k, uv_ramp_given(0, 3, 1, .false.), 'drei Punkte konstant')
        call expect_ok(k, uv_ramp_given(0, 3, 2, .false.), 'drei Punkte weich')
        call expect_refused(k, uv_ramp_given(0, 1, 0, .false.), 'Angabe außerhalb', 'ein Punkt')
        call expect_refused(k, uv_ramp_given(0, 9, 0, .false.), 'Angabe außerhalb', 'neun Punkte')
        call expect_refused(k, uv_ramp_given(0, 3, 3, .false.), 'Angabe außerhalb', 'Übergang 3')
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.) + 16777216, 'Angabe außerhalb', 'Bit 24')
        call expect_refused(k, -1, 'Angabe außerhalb', 'negative Angabe')
        call expect_refused(k, uv_ramp_given(13, 3, 0, .false.), 'Angabe außerhalb', 'Vierer über das Ende hinaus')
        call expect_ok(k(:, 1:5), uv_ramp_given(0, 3, 0, .false.), 'Vierer genau bis zum Ende')
        call expect_refused(k(:, 1:4), uv_ramp_given(0, 3, 0, .false.), 'Angabe außerhalb', 'ein Vierer zu wenig')
        call expect_refused(k(:, 1:5), uv_ramp_given(0, 3, 0, .true.), 'Angabe außerhalb', 'HSV ohne Platz')
        k(2, 1) = 0.0
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), 'streng steigend', 'Lagen gleich')
        k(2, 1) = 0.75; k(3, 1) = 0.5
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), 'streng steigend', 'Lagen fallend')
        k(2, 1) = 0.5; k(3, 1) = 0.999
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), 'letzte 1', 'letzte Lage nicht 1')
        k(3, 1) = 1.0; k(1, 1) = 0.25
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), 'erste 0', 'erste Lage nicht 0')
        k(1, 1) = 0.0; k(2, 1) = tiny(1.0_c_float) * 0.5_c_float
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), 'streng steigend', &
                            'nicht normale Lage wird null und ist dann gleich der ersten')
        k(2, 1) = 0.5
        k(1, 3) = 2.0_c_float**65
        call expect_refused(k, uv_ramp_given(0, 3, 0, .false.), '2^64', 'Farbe über 2^64')
        k(1, 3) = 1.5
        call expect_ok(k, uv_ramp_given(0, 3, 0, .false.), 'RGB über 1 (Leuchten) angenommen')
        call expect_refused(k, uv_ramp_given(0, 3, 0, .true.), 'mit HSV in 0..1', 'HSV mit Farbe über 1')
        k(1, 3) = 0.0
        call expect_ok(k, uv_ramp_given(0, 3, 0, .true.), 'HSV in 0..1 angenommen')
        call check_overlap()
    end subroutine check_validator

    ! Zwei Rampen mit getrennten Vierern, dieselbe Angabe zweimal, sich überschneidende Blöcke.
    subroutine check_overlap()
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 3)
        real(c_float) :: k(4, 8)
        k = 0
        call ramp_constants(k(:, 1:4), [0.0, 1.0], reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0], [3, 2]))
        call ramp_constants(k(:, 5:8), [0.0, 1.0], reshape([0.0, 0.0, 1.0, 1.0, 1.0, 1.0], [3, 2]))
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 2, 0, .false.))
        code(:, 3) = ins(UV_OP_RAMP, 1, [1], uv_ramp_given(4, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0, 'zwei Rampen mit getrennten Vierern')
        code(:, 3) = ins(UV_OP_RAMP, 1, [1], uv_ramp_given(0, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0, 'dieselbe Rampe zweimal')
        code(:, 3) = ins(UV_OP_RAMP, 1, [1], uv_ramp_given(0, 2, UV_RAMP_EASE, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(index(error, 'überschneiden') > 0, 'gleicher Verweis, anderer Übergang: als Überschneidung abgewiesen')
        code(:, 3) = ins(UV_OP_RAMP, 1, [1], uv_ramp_given(2, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(index(error, 'überschneiden') > 0 .and. index(error, 'Anweisung 3') > 0, &
                   'überschneidende Rampen abgewiesen')
    end subroutine check_overlap

    ! Kehrwerte und HSV-Punkte schreibt die Engine; const liest die abgeleiteten Werte.
    subroutine check_derived()
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 3)
        real(c_float) :: k(4, 16), got(4), red(3), cyan(3), rgba(4), want(3), t
        real(c_float) :: v32(4, MAX_UV_OUTPUTS)
        integer :: s32(MAX_UV_OUTPUTS), i
        type(uv_inputs) :: g
        real(c_float), parameter :: LAGS(6) = [0.0, 0.1, 0.3, 0.35, 0.7, 1.0]
        k = 0
        call ramp_constants(k, LAGS, reshape([(real(i) / 18.0, i = 1, 18)], [3, 6]))
        k(:, 3) = -7.0 ! Kehrwerte: die Engine überschreibt, was dort steht.
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 6, 0, .true.))
        code(:, 3) = ins(UV_OP_CONST, 2, [integer ::], 3)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO, UV_OUT_EMISSION], [1, 2], q, error)
        call check(len(error) == 0, 'sechs Punkte HSV angenommen')
        do i = 1, 5
            got(1) = q%constants(modulo(i - 1, 4) + 1, 2 + 1 + (i - 1) / 4)
            call check(got(1) == 1.0_c_float / (LAGS(i + 1) - LAGS(i)), 'Kehrwert der Lücke korrekt gerundet')
        end do
        do i = 0, 5
            got = q%constants(:, 5 + 6 + i)
            call check(all(got(1:3) == hsv_of(q%constants(1:3, 5 + i))) .and. got(4) == 1, 'HSV-Punkt wie hsv_of')
        end do
        g%uv(:, 0) = 0
        call evaluate_program32(q, g, v32, s32)
        call check(s32(2) == UV_OK .and. all(v32(1:3, 2) == q%constants(1:3, 4)), &
                   'const liest den abgeleiteten Kehrwertvierer')
        ! Rot → Cyan: Farbtöne genau 0,5 auseinander; der kürzere Weg kippt nicht (0,5 ist nicht mehr als 0,5).
        red = [1.0, 0.0, 0.0]; cyan = [0.0, 1.0, 1.0]
        k = 0
        call ramp_constants(k, [0.0, 1.0], reshape([red, cyan], [3, 2]))
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 2, 0, .true.))
        call make_material_program(UV_STAGE_FRAGMENT, code(:, 1:2), k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0, 'Rot → Cyan angenommen')
        call check(all(q%constants(1:3, 5) == [0.0, 1.0, 1.0]) .and. all(q%constants(1:3, 6) == [0.5, 1.0, 1.0]), &
                   'HSV von Rot (0, 1, 1) und Cyan (0,5, 1, 1)')
        rgba = uv_ramp32(q%constants, uv_ramp_given(0, 2, 0, .true.), 0.5_c_float)
        want = recipe_color([0.0, 1.0], reshape([red, cyan], [3, 2]), 2, 0, 1, 0.5_c_float)
        call check(all(rgba(1:3) == want) .and. rgba(4) == 1, 'Rot → Cyan bei 0,5 wie der Rezeptkern')
        call check(rgba(1) > 0.4 .and. rgba(2) > 0.9 .and. rgba(3) < 0.1, 'Rot → Cyan über Gelbgrün (Farbton 0,25)')
        ! Flush to zero: nicht normale Farbe und Eingabe gelten als null.
        k = 0
        call ramp_constants(k, [0.0, 1.0], reshape([tiny(1.0) / 4, 0.25, 0.5, 1.0, 1.0, 1.0], [3, 2]))
        call make_material_program(UV_STAGE_FRAGMENT, code(:, 1:2), k, [UV_OUT_ALBEDO], [1], q, error)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code(:, 1:2), k, [UV_OUT_ALBEDO], [1], q, error)
        call check(q%constants(1, 3) == 0, 'nicht normale Farbe wird beim Anlegen null')
        t = tiny(1.0_c_float) / 8
        rgba = uv_ramp32(q%constants, uv_ramp_given(0, 2, 0, .false.), t)
        call check(all(rgba == [0.0, 0.25, 0.5, 1.0]), 'nicht normale Eingabe gilt als 0')
        rgba = uv_ramp32(q%constants, uv_ramp_given(0, 2, 0, .false.), -3.0_c_float)
        call check(all(rgba == [0.0, 0.25, 0.5, 1.0]), 'unter 0 begrenzt')
        rgba = uv_ramp32(q%constants, uv_ramp_given(0, 2, 0, .false.), 7.0_c_float)
        call check(all(rgba == [1.0, 1.0, 1.0, 1.0]), 'über 1 begrenzt')
        ! Am rechten Stützpunkt genau dessen Farbe. Mit der Lücke 0,85 ist 0,85 · Float32(1/0,85) = 1 − 2⁻²⁴; das
        ! Gewicht 2⁻²⁴ der linken Farbe 2²⁴ ergäbe sonst Rot 1 statt 0.
        do i = 0, 2, 2
            k = 0
            call ramp_constants(k, [0.0, 0.85, 1.0], reshape([2.0**24, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0], [3, 3]))
            call derive(k, uv_ramp_given(0, 3, i, .false.))
            call check(0.85_c_float * k(1, 2) < 1, 'Kehrwert der Lücke 0,85 ist abgerundet (Voraussetzung)')
            rgba = uv_ramp32(k, uv_ramp_given(0, 3, i, .false.), 0.85_c_float)
            if (any(rgba /= [0.0, 0.0, 0.0, 1.0])) print '(a, i0, 4es16.8)', 'Rampe am Stützpunkt, Übergang ', i, rgba
            call check(all(rgba == [0.0, 0.0, 0.0, 1.0]), 'am rechten Stützpunkt genau dessen Farbe (linear, weich)')
        end do
        ! Der Float32-Wert vor dem Stützpunkt ist nicht der Stützpunkt. Mit p = 2⁻²⁵ links ergibt er dieselbe gerundete
        ! Lücke l; gezwungen werden darf s = 1 nur bei t = p_i, davor gilt l · k_i (hier 1 − 2⁻²⁴, Rot 1).
        ! Nur linear: weich rundet (s·s)·(3 − 2s) aus 1 − 2⁻²⁴ ohnehin zu 1.
        do i = 0, 0
            k = 0
            call ramp_constants(k, [0.0, 2.0**(-25), 0.8500000834465027, 1.0], &
                                reshape([0.0, 0.0, 0.0, 2.0**24, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0, 1.0], [3, 4]))
            call derive(k, uv_ramp_given(0, 4, i, .false.))
            t = nearest(0.8500000834465027_c_float, -1.0_c_float)
            call check(t - 2.0_c_float**(-25) == 0.8500000834465027_c_float - 2.0_c_float**(-25), &
                       'gleiche gerundete Lücke vor dem Stützpunkt (Voraussetzung)')
            rgba = uv_ramp32(k, uv_ramp_given(0, 4, i, .false.), t)
            if (rgba(1) == 0) print '(a, i0)', 'Rampe vor dem Stützpunkt gezwungen, Übergang ', i
            call check(rgba(1) > 0, 'vor dem Stützpunkt nicht auf 1 gezwungen (linear)')
            rgba = uv_ramp32(k, uv_ramp_given(0, 4, i, .false.), 0.8500000834465027_c_float)
            call check(all(rgba == [0.0, 0.0, 0.0, 1.0]), 'am Stützpunkt 0,85000008 genau dessen Farbe')
        end do
    end subroutine check_derived

    ! Orakel gegen den Rezeptkern: je Übergang und Farbraum zufällige Rampen (2..8 Punkte, Farben 0..1) über 4096 t,
    ! dazu die Lagen selbst und ihre Nachbarn. Konstant exakt; sonst gemessen in 2^-24 (Kehrwert statt Teilung ändert
    ! das Mischgewicht um höchstens wenige Rundungen; HSV verstärkt den Farbton mit 6).
    subroutine check_against_kernel()
        real(c_float) :: k(4, 20), lags(8), colors(3, 8), t, live(4), baked(3)
        real :: worst(0:2, 0:1)
        integer :: blend, space, n, trial, j, p, ulp
        logical :: hsv
        worst = 0
        do blend = 0, 2
            do space = 0, 1
                hsv = space == 1
                do trial = 1, 16
                    n = 2 + modulo(trial, 7)
                    lags(1) = 0; lags(n) = 1
                    do j = 2, n - 1
                        lags(j) = lags(j - 1) + real(random() * 0.9 + 0.05, c_float) * (1 - lags(j - 1)) / (n - j + 1)
                    end do
                    do j = 1, n
                        colors(:, j) = [real(random(), c_float), real(random(), c_float), real(random(), c_float)]
                    end do
                    if (trial == 1) colors(:, 1:2) = reshape([1.0, 0.0, 0.0, 0.0, 1.0, 1.0], [3, 2])
                    k = 0
                    call ramp_constants(k, lags(:n), colors(:, :n))
                    p = uv_ramp_given(0, n, blend, hsv)
                    call derive(k, p)
                    do j = 1, 256 + 3 * n
                        if (j <= 256) then
                            t = real(random(), c_float)
                        else
                            t = lags(1 + (j - 257) / 3)
                            if (modulo(j - 257, 3) == 1) t = nearest(t, -1.0)
                            if (modulo(j - 257, 3) == 2) t = nearest(t, 1.0)
                            t = min(max(t, 0.0), 1.0)
                        end if
                        live = uv_ramp32(k, p, t)
                        baked = recipe_color(lags(:n), colors(:, :n), n, blend, space, t)
                        ulp = maxval(ulps(live(1:3), baked))
                        worst(blend, space) = max(worst(blend, space), real(ulp))
                        if (blend == UV_RAMP_CONSTANT .and. ulp /= 0) then
                            print '(a, 3i3, es16.8, 6es16.8)', 'FEHLER: konstant', n, blend, space, t, live(1:3), baked
                            call check(.false., 'konstant exakt wie der Rezeptkern')
                        end if
                        call check(live(4) == 1, 'Alpha 1')
                    end do
                end do
            end do
        end do
        print '(a, 6f6.1)', 'material_procedural_check: Abstand zum Rezeptkern in 2^-24 (lin/konst/weich × RGB/HSV):', &
            worst(0, 0), worst(0, 1), worst(1, 0), worst(1, 1), worst(2, 0), worst(2, 1)
        call check(all(worst(:, 0) <= 2), 'RGB höchstens 2·2^-24 vom Rezeptkern')
        call check(all(worst(:, 1) <= 16), 'HSV höchstens 16·2^-24 vom Rezeptkern')
    end subroutine check_against_kernel

    ! Fehlerbits: nicht endliches x und das Bit einer Teilung durch null scheitern in allen vier; Double = Float32.
    subroutine check_failures()
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 4)
        real(c_float) :: k(4, 6), v32(4, MAX_UV_OUTPUTS)
        real(real64) :: v64(4, MAX_UV_OUTPUTS)
        integer :: s32(MAX_UV_OUTPUTS), s64(MAX_UV_OUTPUTS), i
        type(uv_inputs) :: g
        k = 0
        call ramp_constants(k(:, 1:5), [0.0, 0.25, 1.0], reshape([0.1, 0.2, 0.3, 0.9, 0.5, 0.0, 2.0, 1.0, 0.5], [3, 3]))
        k(:, 6) = [1.0, 0.0, 1.0, 1.0]
        code(:, 1) = ins(UV_OP_COLOR, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_CONST, 2, [integer ::], 5)
        code(:, 3) = ins(UV_OP_DIV, 3, [0, 2], 0)
        code(:, 4) = ins(UV_OP_RAMP, 1, [3], uv_ramp_given(0, 3, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0, 'Rampe hinter einer Teilung angenommen')
        do i = 1, 200
            g%color = [random() * 3 - 1, random(), random(), random()]
            if (i == 1) g%color(1) = ieee_value(1.0_real64, ieee_quiet_nan)
            if (i == 2) g%color(1) = 1.0e300_real64
            ! Grenze nach Float32: die Mitte zwischen huge und 2^128 rundet nach ∞, knapp darunter zu huge.
            if (i == 4) g%color(1) = 2.0_real64**128 - 2.0_real64**103
            if (i == 5) g%color(1) = 2.0_real64**128 - 2.0_real64**103 - 2.0_real64**80
            if (i == 3) g%color(2) = ieee_value(1.0_real64, ieee_quiet_nan)
            call evaluate_program32(q, g, v32, s32)
            call evaluate_program64(q, g, v64, s64)
            call check(s32(1) == s64(1) .and. all(real(v32(:, 1), real64) == v64(:, 1)), 'Double = Float32-Kern')
            if (i <= 2) call check(s32(1) == UV_FAILED .and. all(v32(:, 1) == [0.0, 0.0, 0.0, 1.0]), &
                                   'nicht endliches x: albedo (0, 0, 0, 1)')
            if (i == 3) call check(s32(1) == UV_OK, 'nur x zählt (y darf NaN sein)')
            if (i == 4) call check(s32(1) == UV_FAILED, 'x rundet nach Float32 zu ∞: scheitert')
            if (i == 5) call check(s32(1) == UV_OK, 'x knapp unter der Grenze rundet zu huge: rechnet (wie 1)')
        end do
        k(:, 6) = [0.0, 1.0, 1.0, 1.0]
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        g%color = 0.5_real64
        call evaluate_program32(q, g, v32, s32)
        call check(s32(1) == UV_FAILED, 'Fehlerbit von x (Teilen durch null) scheitert')
        k(:, 6) = [1.0, 0.0, 0.0, 0.0]
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call evaluate_program32(q, g, v32, s32)
        call check(s32(1) == UV_OK, 'Fehlerbits von y bis w zählen nicht')
    end subroutine check_failures

    ! Materialregel: Bit 27 in Wort 9 mit Rampe, nicht ohne; neben einem Lichtprogramm abgewiesen.
    subroutine check_rules()
        type(uv_program_registry) :: r
        type(uv_program) :: q
        type(material_assignment) :: a
        integer(c_int32_t) :: code(4, 2), descriptor(UV_PART_WORDS)
        real(c_float) :: k(4, 4)
        integer :: ramp_id, plain_id, light_id, maps_found, inputs_found
        k = 0
        call ramp_constants(k, [0.0, 1.0], reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0], [3, 2]))
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], uv_ramp_given(0, 2, 0, .false.))
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        ramp_id = r%programs%publish(q, error)
        code(:, 2) = ins(UV_OP_ADD, 1, [0, 0], 0)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        plain_id = r%programs%publish(q, error)
        code(:, 1) = ins(UV_OP_CONST, 0, [integer ::], 0)
        call make_material_program(UV_STAGE_LIGHT, code(:, 1:1), k, [UV_OUT_DIFFUSE], [0], q, error)
        light_id = r%programs%publish(q, error)
        call check(ramp_id > 0 .and. plain_id > 0 .and. light_id > 0, 'drei Programme im Vorrat')
        a = material_assignment(color=ramp_id)
        call check(r%set_material('r.gltf', '', .false., a, error), 'Regel mit Rampe angenommen')
        call r%describe('r.gltf', '', descriptor, maps_found, inputs_found, error)
        call check(len(error) == 0 .and. btest(descriptor(UV_PART_COLOR), UV_PART_PROCEDURAL_BIT) .and. &
                   btest(descriptor(UV_PART_COLOR), UV_PART_EXTENDED_BIT), 'Wort 9: Bit 27 und Bit 21')
        a = material_assignment(color=plain_id)
        call check(r%set_material('p.gltf', '', .false., a, error), 'Regel ohne Rampe angenommen')
        call r%describe('p.gltf', '', descriptor, maps_found, inputs_found, error)
        call check(.not. btest(descriptor(UV_PART_COLOR), UV_PART_PROCEDURAL_BIT), 'ohne Rampe kein Bit 27')
        a = material_assignment(color=ramp_id, light=light_id)
        call check(.not. r%set_material('l.gltf', '', .false., a, error) .and. index(error, 'Lichtprogramm') > 0, &
                   'Rampe neben Lichtprogramm abgewiesen')
        a = material_assignment(color=plain_id, light=light_id)
        call check(r%set_material('l.gltf', '', .false., a, error), 'Lichtprogramm ohne Rampe angenommen')
        call check(UV_PART_PROCEDURAL_BIT == 27, 'Bit 27')
    end subroutine check_rules

    ! Spezialisierung: Angabe trägt Auswahl · 256 + Vierer in den Bits 0–16 (das Farbprogramm hat Auswahl 7, auch auf
    ! Platz 256), die Felder darüber bleiben. Der Strom meldet die Familie *_uvspecproc.
    subroutine check_specialized()
        type(uv_program_pool) :: pool
        type(uv_program) :: q, filler
        integer(c_int32_t) :: code(4, 2), maps(12), values(0:UV_SPECIAL_VALUES - 1)
        integer(c_int32_t), allocatable :: words(:, :)
        real(c_float) :: k(4, 6)
        integer :: i, id, status, given, family
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_ADD, 1, [0, 0], 0)
        call make_material_program(UV_STAGE_FRAGMENT, code, k(:, 1:0), [UV_OUT_ALBEDO], [1], filler, error)
        do i = 1, 255
            id = pool%publish(filler, error)
        end do
        k = 0
        call ramp_constants(k(:, 3:6), [0.0, 1.0], reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0], [3, 2]))
        given = uv_ramp_given(2, 2, UV_RAMP_EASE, .false.)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], given)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        id = pool%publish(q, error)
        call check(pool%resolve(id) == 256, 'Rampe auf Platz 256')
        call pool%gpu_words(words)
        maps = 0
        maps(4) = int(z'ffff', c_int32_t)
        maps(9) = 256
        call specialize_uv_programs(words, maps, values, status, family=family)
        call check(status == UV_SPECIAL_OK .and. values(16) == UV_OP_RAMP .and. &
                   values(19) == 7 * 256 + 2 + 2 * 131072 + 2 * 2097152, &
                   'Platz 256: Verweis mit Auswahl 7 (1.794) in Bits 0–16, Punktzahl und Übergang unverändert')
        call check(all(values(4:15) == 0) .and. all(values(24:197) == 0) .and. all(values(199:) == 0), &
                   'Kurzer Strom: alle freien Plätze und der Rest des Schlüssels sind null')
        call check(family == UV_FAMILY_SHORT, 'Strom mit Rampe: Familie *_uvspecshort')
        maps(9) = 255
        call specialize_uv_programs(words, maps, values, status, family=family)
        call check(status == UV_SPECIAL_OK .and. family == UV_FAMILY_SPEC, 'ohne Rampe nicht')
        ! Schutz für jeden Aufrufer: Rampe (3 Schritte, also unter 64) neben einem Lichtprogramm. Der Kopf von Platz 255
        ! wird dafür zum Lichtprogramm (Ausgang diffuse, Register 0); der Ladeweg weist das schon ab, direkt gerufen muss
        ! specialize_uv_programs es selbst tun: UV_SPECIAL_BROKEN, keine Werte, keine Familie.
        words(4, 255) = 5 * 8
        maps(9) = 256
        maps(10) = 255
        call specialize_uv_programs(words, maps, values, status, family=family)
        call check(status == UV_SPECIAL_BROKEN .and. all(values == 0) .and. family == UV_FAMILY_NONE, &
                   'Rampe neben Lichtprogramm direkt abgewiesen (BROKEN, keine Werte, keine Familie)')
        call check_boundaries()
    end subroutine check_specialized

    subroutine check_boundaries()
        integer(c_int32_t) :: words(4, 400), maps(12), values(0:518), expected(0:518)
        integer :: length, family, status, i, slot
        ! Fester Sollplan ab Platz null, unabhängig vom Suchlauf in pack_short.
        integer, parameter :: ordinary(40) = [0,1,2,3, 5,6,7,8, 10,11,12,13, 15,16,17,18, &
                                              20,21,22,23, 25,26,27,28, 30,31,32,33, 35,36,37,38, 40,41,42,43,44,45,46,47]
        integer, parameter :: heavy(8) = [4,9,14,19,24,29,34,39]

        call check_short_case('chain9', 1, 9, 1)
        call check_short_case('chain8tail8', 1, 8, 8, [0, heavy, ordinary(33:40)])
        call check_short_case('chain8tail9', 1, 8, 9)
        call check_short_case('prefix32', 32, 1, 1, [ordinary(:32), 39, 40])
        call check_short_case('prefix33', 33, 1, 1)
        call check_short_case('prefix34', 34, 1, 1)
        call check_short_case('40 gewöhnliche Plätze', 4, 1, 36, [ordinary(:4), 4, ordinary(5:)])
        call check_short_case('41 gewöhnliche Plätze wie editor-coating', 4, 1, 37)
        words = 0
        maps = 0
        maps(9) = 1
        words(:, 1) = [256, 9, 0, 16 + 256 * 25]
        words(:, 257) = [UV_OP_PARAM, 0, 0, 0]
        words(1, 258:265) = UV_OP_RAMP
        expected = 0
        expected(0:3) = words(:, 257)
        do i = 1, 8
            slot = 5 * i - 1
            expected(4 * slot:4 * slot + 3) = [UV_OP_RAMP, 0, 0, 7 * 256]
        end do
        expected(160:167) = [UV_SPECIAL_EMIT, 0, 0, 4, UV_SPECIAL_EMIT, 0, 1, 5]
        expected(198) = 3
        do i = 1, 2
            values = i * 1234
            call specialize_uv_programs(words, maps, values, status, family=family)
            call check(status == UV_SPECIAL_OK .and. family == UV_FAMILY_SHORT .and. all(values == expected), &
                       'Acht schwere Plätze, zwei Ausgänge und vollständiger Schlüssel')
        end do
        words(4, 1) = 16
        words(1, 257:) = UV_OP_PARAM
        do length = 64, 129
            if (all(length /= [64, 65, 120, 121, 122, 128, 129])) cycle
            words(2, 1) = length - 1
            call specialize_uv_programs(words, maps, values, status, family=family)
            if (length == 129) then
                call check(status == UV_SPECIAL_TOO_LONG .and. all(values == 0), '129 logische Schritte abgewiesen')
            else
                call check(status == UV_SPECIAL_OK .and. family == merge(UV_FAMILY_SPEC, UV_FAMILY_PROC, length == 64) &
                           .and. values(4 * (length - 1)) == UV_SPECIAL_EMIT, 'Grenze des logischen Stroms mit EMIT')
            end if
        end do
    end subroutine check_boundaries

    ! tail zählt den letzten, vom Packer erzeugten EMIT mit. short_slots nennt die erwarteten Plätze;
    ! ohne diese Liste muss der vollständige proc-Strom einschließlich seines Nullrests entstehen.
    subroutine check_short_case(label, prefix, ramps, tail, short_slots)
        character(len=*), intent(in) :: label
        integer, intent(in) :: prefix, ramps, tail
        integer, intent(in), optional :: short_slots(:)
        integer(c_int32_t) :: words(4, 320), maps(12), values(0:518), expected(0:518), instruction(4)
        integer :: length, step, slot, fill, family, status, wanted
        length = prefix + ramps + tail
        words = 0
        maps = 0
        maps(9) = 1
        words(:, 1) = [256, length - 1, 0, 16]  ! Ein Farbausgang albedo aus r0.
        expected = 0
        wanted = UV_FAMILY_PROC
        if (present(short_slots)) then
            call check(size(short_slots) == length, label // ': Zahl der Sollplätze')
            wanted = UV_FAMILY_SHORT
        end if
        do step = 1, length
            slot = step - 1
            if (present(short_slots)) slot = short_slots(step)
            if (step == length) then
                instruction = [UV_SPECIAL_EMIT, 0, 0, 4]
            else if (step > prefix .and. step <= prefix + ramps) then
                instruction = [UV_OP_RAMP, 0, 0, 2 * 131072]
                words(:, 256 + step) = instruction
                instruction(4) = instruction(4) + 7 * 256
            else
                instruction = [UV_OP_PARAM, 0, 0, modulo(step, 4)]
                words(:, 256 + step) = instruction
            end if
            expected(4 * slot:4 * slot + 3) = instruction
        end do
        expected(merge(198, 518, present(short_slots))) = 1
        do fill = -1, 1, 2
            values = fill * 12345
            call specialize_uv_programs(words, maps, values, status, family=family)
            call check(status == UV_SPECIAL_OK .and. family == wanted, label // ': Familienwahl')
            if (wanted == UV_FAMILY_PROC) call check(all(values(4 * length:511) == 0), label // ': Rest nach pack_short')
            call check(all(values == expected), label // ': vollständiger 519-Wort-Schlüssel')
        end do
    end subroutine check_short_case

    ! --- Helfer ---

    ! Lagen und Farben einer Rampe ab Vierer 1 (Verweis 0) in k; Kehrwerte und HSV bleiben null (die Engine schreibt).
    subroutine ramp_constants(k, lags, colors)
        real(c_float), intent(inout) :: k(:, :)
        real, intent(in) :: lags(:), colors(:, :)
        integer :: n, i, first_color
        n = size(lags)
        do i = 0, n - 1
            k(modulo(i, 4) + 1, i / 4 + 1) = lags(i + 1)
        end do
        first_color = (n + 3) / 4 + (n + 2) / 4
        do i = 0, n - 1
            k(:, first_color + i + 1) = [real(colors(:, i + 1), c_float), 1.0_c_float]
        end do
    end subroutine ramp_constants

    ! Die Werte der Engine über das Anlegen eines Programms in k schreiben.
    subroutine derive(k, p)
        real(c_float), intent(inout) :: k(:, :)
        integer, intent(in) :: p
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 2)
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], p)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        call check(len(error) == 0, 'Rampe angenommen')
        k = q%constants
    end subroutine derive

    ! Die gebackene Farbe des Rezeptkerns: ein Konstantenknoten mit Wert t vor der Rampe des Rezepts.
    function recipe_color(lags, colors, n, blend, space, t) result(rgb)
        real, intent(in) :: lags(:), colors(:, :)
        integer, intent(in) :: n, blend, space
        real(c_float), intent(in) :: t
        real(c_float) :: rgb(3), fields(7)
        type(texture_recipe) :: r
        integer :: i
        r%count = 1
        r%nodes(1)%kind = 19
        r%nodes(1)%constant = t
        r%stops = n
        do i = 1, n
            r%ramp(:, i) = [real(lags(i), c_float), real(colors(:, i), c_float)]
        end do
        r%ramp_mode = blend
        r%ramp_space = space
        call evaluate_recipe(r, [0.5_c_float, 0.5_c_float, 0.0_c_float], 2, fields)
        rgb = fields(1:3)
    end function recipe_color

    subroutine expect_ok(k, given, what)
        real(c_float), intent(in) :: k(:, :)
        integer, intent(in) :: given
        character(len=*), intent(in) :: what
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 2)
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], given)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        if (len(error) > 0) print '(2a)', 'Meldung: ', error
        call check(len(error) == 0, what)
    end subroutine expect_ok

    subroutine expect_refused(k, given, reason, what)
        real(c_float), intent(in) :: k(:, :)
        integer, intent(in) :: given
        character(len=*), intent(in) :: reason, what
        type(uv_program) :: q
        integer(c_int32_t) :: code(4, 2)
        code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
        code(:, 2) = ins(UV_OP_RAMP, 1, [0], given)
        call make_material_program(UV_STAGE_FRAGMENT, code, k, [UV_OUT_ALBEDO], [1], q, error)
        if (index(error, reason) == 0) print '(4a)', 'Meldung: ', error, ' erwartet: ', reason
        call check(index(error, reason) > 0 .and. .not. q%valid(), what)
    end subroutine expect_refused

    function ins(operation, target, sources, parameter) result(word)
        integer, intent(in) :: operation, target, sources(:), parameter
        integer(c_int32_t) :: word(4)
        integer :: packed, j
        packed = 0
        do j = size(sources), 1, -1
            packed = packed * 8 + sources(j)
        end do
        word = int([operation, target, packed, parameter], c_int32_t)
    end function ins

    ! Abstand in Einheiten von 2^-24 (die halbe ULP von 1): Farben liegen in 0..1, die Rechnung des Kerns und die
    ! der Rampe weichen um wenige Rundungen der Mischgewichte ab, nicht relativ zum (womöglich kleinen) Ergebnis.
    elemental integer function ulps(a, b) result(n)
        real(c_float), intent(in) :: a, b
        n = ceiling(abs(real(a, real64) - real(b, real64)) / 2.0_real64**(-24))
    end function ulps

    ! Gleichverteilt in [0, 1), eigener Generator (wiederholbar).
    real(real64) function random() result(x)
        ! Xorshift64: nur Schieben und Xor, also ohne Überlauf vorzeichenbehafteter Zahlen (Sanitize).
        seed = ieor(seed, ishft(seed, 13))
        seed = ieor(seed, ishft(seed, -7))
        seed = ieor(seed, ishft(seed, 17))
        x = real(modulo(ishft(seed, -11), 2_int64**40), real64) / 2.0_real64**40
    end function random

    subroutine check(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        checks = checks + 1
        if (condition) return
        print '(2a)', 'FEHLER: ', message
        error stop 1
    end subroutine check
end program material_procedural_check
