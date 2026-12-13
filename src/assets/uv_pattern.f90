! Muster live im Materialprogramm: Operation 60 `pattern` für die sieben
! Kachelmuster des Rezeptkerns (procedural_patterns.f90: brick, tile, hex, checker, stripes, dots; radial ist die
! Rezeptart 21). Ergebnis (out, mortar, cell, out), mit Ruhe in der Ferne ohne TAA in zwei Stufen: harte Kanten auf den
! Fußabdruck eines Bildpunkts geweitet (ein Achsfilter für Streifen und Schachbrett, zentrierte Verbreiterung des
! Übergangs bei den übrigen), dann die Blende zum Kachelmittel wie beim Rauschen.
! Hier stehen der Float32-Kern (uv_pattern32, das Orakel und Vorbild von uv_procedural_pattern in
! shaders/uv_pattern.glsl), die Angabe und der Prüfer mit den abgeleiteten Werten (derive_pattern: Kehrwerte und die
! Mittelwerte über die Zellen der Kachel). Hash und Startwerte sind die des Rezeptkerns (scatter).
!
! Vertrag: jeder Schritt einzeln in Float32 gerundet, ohne FMA (volatile),
! mit Flush to zero (an den markierten S/P-Schritten durch kept32 belegt); nur +, −, ·, Vergleiche, floor, Bit- und
! Ganzzahlrechnung; Wurzel und Kehrwert sind die festen Folgen aus uv_procedural.f90. So rechnet die GPU Bit für Bit
! dasselbe.
module uv_pattern
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: scatter, only: noise_bits, cell_seed_of
    use :: uv_procedural, only: uv_distance32, uv_reciprocal32, uv_noise_seed, flush => uv_flush32, &
        floor32 => uv_floor32, curve32 => uv_curve32, kept32
    implicit none
    private
    public :: uv_pattern_fields, uv_pattern_given, derive_pattern, uv_pattern32, uv_pattern_table
    ! Arten (Bits 17–19 der Angabe).
    integer, parameter, public :: UV_PATTERN_BRICK = 1, UV_PATTERN_TILE = 2, UV_PATTERN_HEX = 3, UV_PATTERN_CHECKER = 4, &
                                  UV_PATTERN_STRIPES = 5, UV_PATTERN_DOTS = 6, UV_PATTERN_RADIAL = 7
    ! Vierer ab dem Verweis: c (Pₓ, P_y, Startwert Bits 0–15, Bits 16–31), c+1 (gap, bevel, jitter, vary), c+2 (offset,
    ! k = fl(1/max(bevel, 10⁻⁵)), s₀, s₁), c+3 (fl(1/(s₁ − s₀)), m_out, m_mortar, m_cell). k, c+3 und bei radial gap
    ! (= bevel) schreibt die Engine.
    integer, parameter, public :: UV_PATTERN_VECTORS = 4, UV_PATTERN_AT_MASK = 131071, UV_PATTERN_MAX_PERIOD = 128
    ! Float32(10⁻⁵) (kleinste Breite des Übergangs wie max(bevel, 1e-5) im Kern), Float32(√3/2) (Zeilenhöhe des
    ! Sechsecks), Float32(0,2) (Versatz des Steins), 2⁻¹⁶ (unterhalb gilt beim Kastenfilter die harte Kante): als Bits,
    ! damit Shader und Orakel dieselben Zahlen lesen.
    integer(c_int32_t), parameter :: NARROW_BITS = int(z'3727C5AC', c_int32_t), ROW_BITS = int(z'3F5DB3D7', c_int32_t), &
                                     FIFTH_BITS = int(z'3E4CCCCD', c_int32_t), SHARP_BITS = int(z'37800000', c_int32_t)
    ! Stützstellen der Mittelwerte: Versätze der Tabelle (0 bis 0,2 · jitter) und Simpson-Intervalle je Integral.
    integer, parameter :: TABLE_SHIFTS = 64, SIMPSON_STEPS = 1024
contains
    ! Angabe zerlegen: Bits 0–16 Verweis, 17–19 Art; darüber nichts.
    pure subroutine uv_pattern_fields(p, at, kind, ok)
        integer, intent(in) :: p
        integer, intent(out) :: at, kind
        logical, intent(out) :: ok
        at = iand(p, UV_PATTERN_AT_MASK)
        kind = iand(ishft(p, -17), 7)
        ok = p >= 0 .and. ishft(p, -20) == 0 .and. kind >= UV_PATTERN_BRICK .and. kind <= UV_PATTERN_RADIAL
    end subroutine uv_pattern_fields

    pure integer function uv_pattern_given(at, kind) result(p)
        integer, intent(in) :: at, kind
        p = at + kind * 2**17
    end function uv_pattern_given

    ! Prüft die vier Vierer des Musters mit Angabe p in work (Spalten ab 1, Verweis ab 0) und schreibt, was die Engine
    ! ableitet: k = fl(1/max(bevel, 10⁻⁵)), fl(1/(s₁ − s₀)), die Mittelwerte m_out, m_mortar, m_cell über die Zellen der
    ! Kachel (s = 0) und bei radial gap = bevel. Nicht normale Felder werden 0. reason leer: angenommen.
    subroutine derive_pattern(p, work, reason)
        integer, intent(in) :: p
        real(c_float), intent(inout) :: work(:,:)
        character(len=:), allocatable, intent(out) :: reason
        integer :: at, kind, period(2)
        logical :: ok
        real(c_float), volatile :: gap, narrow
        real(c_float) :: c0(4), c1(4), c2(4), c3(4), means(3)
        call uv_pattern_fields(p, at, kind, ok)
        reason = 'Angabe des Musters außerhalb ihres Bereichs'
        if (.not. ok) return
        if (at + UV_PATTERN_VECTORS > size(work, 2)) return
        c0 = flush(work(:, at + 1)); c1 = flush(work(:, at + 2)); c2 = flush(work(:, at + 3))
        reason = 'Perioden des Musters: ganze Zahlen 1..128'
        if (.not. all(c0(1:2) >= 1 .and. c0(1:2) <= UV_PATTERN_MAX_PERIOD .and. c0(1:2) == aint(c0(1:2)))) return
        period = nint(c0(1:2))
        reason = 'Perioden des Musters: y gerade bei brick, hex und checker, x gerade bei checker, radial 1, 1'
        if (any(kind == [UV_PATTERN_BRICK, UV_PATTERN_HEX, UV_PATTERN_CHECKER]) .and. modulo(period(2), 2) /= 0) return
        if (kind == UV_PATTERN_CHECKER .and. modulo(period(1), 2) /= 0) return
        if (kind == UV_PATTERN_RADIAL .and. any(period /= 1)) return
        reason = 'Startwert des Musters: zwei ganze Hälften 0..65535 (radial 0)'
        if (.not. all(c0(3:4) >= 0 .and. c0(3:4) <= 65535 .and. c0(3:4) == aint(c0(3:4)))) return
        if (kind == UV_PATTERN_RADIAL .and. any(c0(3:4) /= 0)) return
        reason = 'Muster: gap 0..0,49, bevel 0..0,5, jitter, vary und offset 0..1'
        if (.not. (c1(1) >= 0 .and. c1(1) <= 0.49_c_float .and. c1(2) >= 0 .and. c1(2) <= 0.5_c_float)) return
        if (.not. all([c1(3:4), c2(1)] >= 0 .and. [c1(3:4), c2(1)] <= 1)) return
        reason = 'Blende des Musters: Anfang ab 0, Ende über dem Anfang'
        if (.not. (c2(3) >= 0 .and. c2(4) <= huge(c2(4)))) return
        gap = flush(c2(4) - c2(3))
        if (.not. (gap >= tiny(1.0_c_float))) return
        c3 = 0
        c3(1) = flush(1.0_c_float / gap)
        ! Wie derive_noise: ein Kehrwert unter der kleinsten Normalen hielte die Blende aus.
        if (c3(1) == 0) return
        if (kind == UV_PATTERN_RADIAL) c1(1) = c1(2)
        narrow = c1(2)
        if (.not. (narrow > transfer(NARROW_BITS, 1.0_c_float))) narrow = transfer(NARROW_BITS, 1.0_c_float)
        c2(2) = flush(1.0_c_float / narrow)
        call pattern_means(kind, period, uv_noise_seed(c0(3), c0(4)), c1, narrow, means)
        c3(2:4) = flush(means)
        work(:, at + 1) = c0; work(:, at + 2) = c1; work(:, at + 3) = c2; work(:, at + 4) = c3
        reason = ''
    end subroutine derive_pattern

    ! Mittelwerte (out, mortar, cell) bei s = 0 über die ganze Kachel. brick, tile und hex: Der Kantenabstand d hat in
    ! jeder Zelle die Dichte 8(0,5 − d) auf [0, 0,5] (ein nach innen versetztes Quadrat oder reguläres Sechseck mit
    ! Inkreis 0,5 − d hat den Flächenanteil (1 − 2d)²); die Tabelle über 65 Versätze (uv_pattern_table) wird je Zelle
    ! mit ihrem echten Versatz linear gelesen und mit ihrem Ton gewichtet. dots und radial: Abstand r vom Zellmittelpunkt
    ! im Einheitsquadrat. checker 0,5, stripes 1 − gap. cell: Mittel der dritten Zufallszahl über die Zellen (radial 0).
    subroutine pattern_means(kind, period, seed, c1, narrow, means)
        integer, intent(in) :: kind, period(2), seed
        real(c_float), intent(in) :: c1(4), narrow
        real(c_float), intent(out) :: means(3)
        real(real64) :: table(0:TABLE_SHIFTS), reach, sum_out, sum_mortar, sum_cell, u, value
        real(c_float), volatile :: shift, tone, t
        integer :: i, j, h, n
        means = 0
        sum_out = 0; sum_mortar = 0; sum_cell = 0
        reach = 0.2_real64 * real(c1(3), real64)
        ! Nur rechnen, was gelesen wird (checker und stripes keine Tabelle; dots, radial und jitter 0 nur den
        ! ersten Eintrag).
        table = 0
        if (kind /= UV_PATTERN_CHECKER .and. kind /= UV_PATTERN_STRIPES) then
            table(0) = uv_pattern_table(kind, real(c1(1), real64), real(narrow, real64), 0.0_real64)
            if (reach > 0 .and. kind /= UV_PATTERN_DOTS .and. kind /= UV_PATTERN_RADIAL) then
                do i = 1, TABLE_SHIFTS
                    table(i) = uv_pattern_table(kind, real(c1(1), real64), real(narrow, real64), reach * i / TABLE_SHIFTS)
                end do
            end if
        end if
        do j = 0, period(2) - 1
            do i = 0, period(1) - 1
                h = cell_seed_of(seed, i, j)
                sum_cell = sum_cell + real(noise_bits(h, 3), real64) * 2.0_real64**(-24)
                if (kind == UV_PATTERN_BRICK .or. kind == UV_PATTERN_TILE .or. kind == UV_PATTERN_HEX) then
                    ! Versatz und Ton wie im Kern (Float32, Flush to zero).
                    t = real(noise_bits(h, 1), c_float) * 2.0_c_float**(-24)
                    t = flush(c1(3) * t)
                    shift = flush(t * transfer(FIFTH_BITS, 1.0_c_float))
                    t = real(noise_bits(h, 2), c_float) * 2.0_c_float**(-24)
                    t = flush(c1(4) * t)
                    tone = flush(1.0_c_float - t)
                    if (reach > 0) then
                        u = min(real(TABLE_SHIFTS, real64), real(shift, real64) / reach * TABLE_SHIFTS)
                        n = min(TABLE_SHIFTS - 1, int(u))
                        value = table(n) + (table(n + 1) - table(n)) * (u - n)
                    else
                        value = table(0)
                    end if
                    sum_out = sum_out + value * real(tone, real64)
                    sum_mortar = sum_mortar + (1 - value)
                end if
            end do
        end do
        n = period(1) * period(2)
        select case (kind)
        case (UV_PATTERN_CHECKER)
            means = real([0.5_real64, 0.5_real64, sum_cell / n], c_float)
        case (UV_PATTERN_STRIPES)
            means = real([1 - real(c1(1), real64), real(c1(1), real64), sum_cell / n], c_float)
        case (UV_PATTERN_DOTS, UV_PATTERN_RADIAL)
            value = table(0)
            means(1:2) = real([value, 1 - value], c_float)
            if (kind == UV_PATTERN_DOTS) means(3) = real(sum_cell / n, c_float)
        case default
            means = real([sum_out / n, sum_mortar / n, sum_cell / n], c_float)
        end select
    end subroutine pattern_means

    ! Flächenmittel des Profils einer Zelle in Double: brick, tile, hex ∫ S((d − gap − shift)/b) · 8(0,5 − d) über
    ! d in [0, 0,5]; dots und radial ∫ (1 − S((r − (0,5 − gap))/b)) · ρ(r) über r in [0, √0,5] mit ρ = 2πr bis 0,5 und
    ! 2r(π − 4 arccos(0,5/r)) darüber. Wo S fest 0 oder 1 ist, geschlossen; im Übergang Simpson über 1.024 Intervalle
    ! (dort ist der Integrand glatt; bei dots an r = 0,5 geteilt).
    real(real64) function uv_pattern_table(kind, gap, b, shift) result(mean)
        integer, intent(in) :: kind
        real(real64), intent(in) :: gap, b, shift
        real(real64), parameter :: PI = 3.141592653589793_real64, CORNER = 0.7071067811865476_real64
        real(real64) :: low, high, start
        if (kind == UV_PATTERN_DOTS .or. kind == UV_PATTERN_RADIAL) then
            start = 0.5_real64 - gap
            ! Innen (r < start) ganz 1: die Fläche der Scheibe im Quadrat; im Übergang Simpson.
            mean = disk_area(start)
            low = start
            high = min(start + b, CORNER)
            if (low < 0.5_real64 .and. high > 0.5_real64) then
                mean = mean + simpson(low, 0.5_real64) + simpson(0.5_real64, high)
            else if (high > low) then
                mean = mean + simpson(low, high)
            end if
            return
        end if
        start = gap + shift
        low = min(0.5_real64, start)
        high = min(0.5_real64, start + b)
        ! Außen (d > start + b) ganz 1: ∫ 8(0,5 − d) von start + b bis 0,5 = 4 (0,5 − start − b)².
        mean = 4 * (0.5_real64 - high)**2
        if (high > low) mean = mean + simpson(low, high)
    contains
        real(real64) function disk_area(r) result(area)
            real(real64), intent(in) :: r
            if (r <= 0) then
                area = 0
            else if (r <= 0.5_real64) then
                area = PI * r * r
            else if (r < CORNER) then
                area = PI * r * r - 4 * (r * r * acos(0.5_real64 / r) - 0.5_real64 * sqrt(r * r - 0.25_real64))
            else
                area = 1
            end if
        end function disk_area

        real(real64) function profile(x) result(y)
            real(real64), intent(in) :: x
            real(real64) :: t
            t = min(1.0_real64, max(0.0_real64, (x - start) / b))
            t = t * t * t * (t * (6 * t - 15) + 10)
            if (kind == UV_PATTERN_DOTS .or. kind == UV_PATTERN_RADIAL) then
                if (x <= 0.5_real64) then
                    y = (1 - t) * 2 * PI * x
                else
                    y = (1 - t) * 2 * x * (PI - 4 * acos(min(1.0_real64, 0.5_real64 / x)))
                end if
            else
                y = t * 8 * (0.5_real64 - x)
            end if
        end function profile

        real(real64) function simpson(a, z) result(area)
            real(real64), intent(in) :: a, z
            real(real64) :: step
            integer :: k
            step = (z - a) / SIMPSON_STEPS
            area = profile(a) + profile(z)
            do k = 1, SIMPSON_STEPS - 1
                area = area + merge(4, 2, modulo(k, 2) == 1) * profile(a + k * step)
            end do
            area = area * step / 3
        end function simpson
    end function uv_pattern_table

    ! Operation 60 in Float32: a die Koordinate (xy, endlich, vom Aufrufer geprüft), footprint die Größe des Bildpunkts
    ! in Zellen. q = a − floor(a) je Achse, p = q · P, Zelle floor(p) ganzzahlig umgebrochen, Rest f. Ergebnis (out,
    ! mortar, cell, out), jede Komponente in 0..1.
    function uv_pattern32(constants, p, a, footprint) result(v)
        real(c_float), intent(in) :: constants(:,:), a(2), footprint
        integer, intent(in) :: p
        real(c_float) :: v(4)
        real(c_float) :: c0(4), c1(4), c2(4), c3(4), o(2), cellf, row_height
        real(c_float), volatile :: x, pc(2), f(2), s, sigma, rw, e, t, d, r, dx, dy, dd, best, bx, by, wide, half, l, z
        real(c_float), volatile :: shift, tone, curve, out, mortar, cell_value, fade, rest, g
        integer :: at, kind, period(2), seed, cell(2), wrapped(2), h, axis, i, j, row, column, bi, bj, k
        logical :: ok
        v = 0
        call uv_pattern_fields(p, at, kind, ok)
        if (.not. ok .or. at + UV_PATTERN_VECTORS > size(constants, 2)) return
        c0 = constants(:, at + 1); c1 = constants(:, at + 2); c2 = constants(:, at + 3); c3 = constants(:, at + 4)
        period = nint(c0(1:2))
        seed = uv_noise_seed(c0(3), c0(4))
        do axis = 1, 2
            x = flush(a(axis))
            x = kept32(x - floor32(x))  ! S: ganzzahliger Boden
            pc(axis) = kept32(x * real(period(axis), c_float))  ! P: Periode ≥ 1
            cellf = floor32(pc(axis))
            f(axis) = kept32(pc(axis) - cellf)  ! S: ganzzahlige Zelle
            cell(axis) = int(cellf)
        end do
        ! Stufe 1 nimmt σ = saturate(s) mit NaN → 0; die Blende (Stufe 2) s ungeklemmt.
        s = flush(footprint)
        if (s >= 1) then
            sigma = 1
        else if (s > 0) then
            sigma = s
        else
            sigma = 0
        end if
        ! 1/σ ab 10⁻⁵ (dort beginnt die Verbreiterung bei bevel < 2⁻¹⁶), nicht erst ab 2⁻¹⁶.
        rw = 1
        if (sigma >= transfer(NARROW_BITS, 1.0_c_float)) rw = uv_reciprocal32(sigma)
        tone = 1; cell_value = 0
        if (kind == UV_PATTERN_CHECKER .or. kind == UV_PATTERN_STRIPES) then
            ! Ein Achsfilter für beide (der Shadergröße wegen): je Achse ist die Zelle auf [g, 1) gefüllt
            ! (Streifen g = gap; Schachbrett g = 0, dort zählen die Nachbarn mit der anderen Parität). Kastenfilter der
            ! Breite σ über das Fenster [f − σ/2, f + σ/2]: a der Anteil in den Nachbarzellen ([g − 1, 0) und
            ! [1 + g, 2)), b der in der eigenen ([g, 1)), je mal 1/σ. Unter 2⁻¹⁶ gilt die harte Kante des Kerns.
            half = flush(0.5_c_float * sigma)
            g = 0
            if (kind == UV_PATTERN_STRIPES) g = c1(1)
            do axis = 1, merge(2, 1, kind == UV_PATTERN_CHECKER)
                o(axis) = real(iand(cell(axis), 1), c_float)
                if (sigma >= transfer(SHARP_BITS, 1.0_c_float)) then
                    l = kept32(half - f(axis))  ! S: σ/2 ≥ 2⁻¹⁷
                    if (l < 0) l = 0
                    r = kept32(f(axis) + half)  ! S: σ/2 ≥ 2⁻¹⁷
                    wide = kept32(f(axis) - half)  ! S: σ/2 ≥ 2⁻¹⁷
                    t = r
                    if (t > 1) t = 1
                    if (wide < g) wide = g
                    t = kept32(t - wide)  ! S: min(1, f + σ/2) ≥ 2⁻¹⁷
                    if (t < 0) t = 0
                    e = kept32(1.0_c_float + g)  ! S: 1
                    r = kept32(r - e)  ! S: 1 + g ≥ 1
                    if (r < 0) r = 0
                    l = flush(l + r)
                    l = flush(l * rw)
                    t = flush(t * rw)
                    if (kind == UV_PATTERN_STRIPES) then
                        out = flush(l + t)
                        if (out > 1) out = 1
                    else if (o(axis) == 1) then
                        o(axis) = kept32(1.0_c_float - l)  ! S: 1
                    else
                        o(axis) = l
                    end if
                else if (kind == UV_PATTERN_STRIPES) then
                    out = merge(1.0_c_float, 0.0_c_float, f(1) >= g)
                end if
            end do
            if (kind == UV_PATTERN_CHECKER) then
                ! o = oₓ · (1 − o_y) + (1 − oₓ) · o_y (hart die Parität von Zelle x + Zelle y).
                t = kept32(1.0_c_float - o(2))  ! S: 1
                t = flush(o(1) * t)
                e = kept32(1.0_c_float - o(1))  ! S: 1
                e = flush(e * o(2))
                out = flush(t + e)
            end if
            mortar = kept32(1.0_c_float - out)  ! S: 1
            wrapped = modulo(cell, period)
            cell_value = real(noise_bits(cell_seed_of(seed, wrapped(1), wrapped(2)), 3), c_float) * 2.0_c_float**(-24)
        else
            if (kind == UV_PATTERN_DOTS .or. kind == UV_PATTERN_RADIAL) then
                ! u = r − (0,5 − gap) mit r = |f − 0,5| über die Abstandswurzel; radial: gap = bevel (die Engine).
                dx = kept32(f(1) - 0.5_c_float)  ! S: 0,5
                dy = kept32(f(2) - 0.5_c_float)  ! S: 0,5
                dd = flush(dx * dx)
                t = flush(dy * dy)
                dd = kept32(dd + t)  ! S: dx² ist null oder mindestens 2⁻⁵⁰ (Abstand zu 0,5)
                r = uv_distance32(dd)
                e = kept32(0.5_c_float - c1(1))  ! S: 0,5
                e = kept32(r - e)  ! S: 0,5 − gap ist null oder mindestens 2⁻²⁵
                wrapped = modulo(cell, period)
            else
                if (kind == UV_PATTERN_HEX) then
                    ! Nächster von 3 × 3 Mittelpunkten (Zeile j: x = i + 0,5 · (j & 1), y = j · h) über
                    ! Abstandsquadrate mit strengem Kleiner; d = 0,5 − max(|δx|, 0,5 · |δx| + h · |δy|) (Bit für Bit das
                    ! Maximum der sechs Skalarprodukte); die Zelle erst danach umgebrochen.
                    row_height = transfer(ROW_BITS, 1.0_c_float)
                    z = flush(pc(2) * row_height)
                    row = cell(2)
                    column = cell(1)
                    best = 1.0e30_c_float
                    bi = column; bj = row; bx = 0; by = 0
                    do j = row - 1, row + 1
                        do i = column - 1, column + 1
                            ! S: ganze Spalte und halbes Zeilenbit
                            x = kept32(real(i, c_float) + 0.5_c_float * real(iand(j, 1), c_float))
                            dx = kept32(pc(1) - x)  ! S: Mittelpunkt auf dem Halbraster
                            x = kept32(real(j, c_float) * row_height)  ! P: ganze Zeile, null oder mindestens 1 im Betrag
                            dy = kept32(z - x)  ! S: Zeilenmitte null oder mindestens eine Zeilenhöhe im Betrag
                            dd = flush(dx * dx)
                            t = flush(dy * dy)
                            dd = flush(dd + t)
                            if (dd < best) then
                                best = dd
                                bi = i; bj = j; bx = dx; by = dy
                            end if
                        end do
                    end do
                    t = abs(bx)
                    e = flush(0.5_c_float * t)
                    x = flush(row_height * abs(by))
                    e = flush(e + x)
                    if (e > t) t = e
                    d = kept32(0.5_c_float - t)  ! S: 0,5
                    wrapped = [modulo(bi, period(1)), modulo(bj, period(2))]
                else
                    if (kind == UV_PATTERN_BRICK) then
                        ! Ungerade Zeilen um offset verschoben; unter 0 eine Periode weiter.
                        x = pc(1)
                        if (iand(cell(2), 1) == 1) x = flush(x - c2(1))
                        if (x < 0) x = kept32(x + real(period(1), c_float))  ! S: ganze Periode
                        cellf = floor32(x)
                        f(1) = kept32(x - cellf)  ! S: ganzzahlige Zelle
                        cell(1) = int(cellf)
                    end if
                    t = kept32(1.0_c_float - f(1))  ! S: 1
                    if (f(1) < t) t = f(1)
                    e = kept32(1.0_c_float - f(2))  ! S: 1
                    if (f(2) < e) e = f(2)
                    d = t
                    if (e < d) d = e
                    wrapped = modulo(cell, period)
                end if
                h = cell_seed_of(seed, wrapped(1), wrapped(2))
                t = real(noise_bits(h, 1), c_float) * 2.0_c_float**(-24)
                t = flush(c1(3) * t)
                shift = flush(t * transfer(FIFTH_BITS, 1.0_c_float))
                t = real(noise_bits(h, 2), c_float) * 2.0_c_float**(-24)
                t = flush(c1(4) * t)
                tone = kept32(1.0_c_float - t)  ! S: 1
                e = flush(d - c1(1))
                e = flush(e - shift)
            end if
            ! Profil: bis σ ≤ b genau der Kern (e · k), sonst um die Mitte auf σ verbreitert.
            wide = c1(2)
            if (.not. (wide > transfer(NARROW_BITS, 1.0_c_float))) wide = transfer(NARROW_BITS, 1.0_c_float)
            if (sigma <= wide) then
                t = kept32(e * c2(2))  ! P: Kehrwert der Breite ≥ 2
            else
                half = flush(0.5_c_float * wide)
                e = kept32(e - half)  ! S: halbe Mindestbreite ≥ 0,5 · 10⁻⁵ (Float32)
                half = flush(0.5_c_float * sigma)
                e = kept32(e + half)  ! S: σ größer als die Mindestbreite
                t = flush(e * rw)
            end if
            if (t < 0) t = 0
            if (t > 1) t = 1
            curve = curve32(t)
            if (kind == UV_PATTERN_DOTS .or. kind == UV_PATTERN_RADIAL) then
                out = kept32(1.0_c_float - curve)  ! S: 1
                mortar = kept32(1.0_c_float - out)  ! S: 1
            else
                out = flush(curve * tone)
                mortar = kept32(1.0_c_float - curve)  ! S: 1
            end if
            if (kind /= UV_PATTERN_RADIAL) cell_value = &
                real(noise_bits(cell_seed_of(seed, wrapped(1), wrapped(2)), 3), c_float) * 2.0_c_float**(-24)
        end if
        ! Stufe 2, Blende zum Mittelwert wie beim Rauschen: bei s = 0 Bit für Bit (v · 1 + m · 0); NaN oder ∞ ganz m.
        fade = flush(s - c2(3))
        fade = flush(fade * c3(1))
        if (.not. (fade < 1)) fade = 1
        if (fade < 0) fade = 0
        fade = kept32(1.0_c_float - fade)  ! S: 1
        rest = kept32(1.0_c_float - fade)  ! S: 1
        v(1:3) = [out, mortar, cell_value]
        do k = 1, 3
            g = flush(c3(1 + k) * rest)
            x = flush(v(k) * fade)
            x = flush(x + g)
            if (x < 0) x = 0
            if (x > 1) x = 1
            v(k) = x
        end do
        v(4) = v(1)
    end function uv_pattern32
end module uv_pattern
