! Rauschen live im Materialprogramm: Operation 58 `noise`, Wert- und Perlin-Rauschen in 2D und 3D mit Oktaven, Modus
! (fbm, ridged, turbulence), Verzerren und der Blende in der Ferne; Worley (F1, F2, Differenz in 2D mit 5 × 5 und
! in 3D mit 3 × 3 × 3 Zellen, Kante nur in 2D).
! Hier stehen der Float32-Kern (uv_noise32, das Orakel und das Vorbild von uv_procedural_noise in
! shaders/uv_procedural.glsl), die Angabe, der Prüfer mit den abgeleiteten Konstanten (derive_noise) und die festen
! Folgen für Wurzel, Kosinus und Sinus. Hash und Startwerte sind die des Rezeptkerns (scatter: noise_bits,
! cell_seed_of; procedural_noise.f90): gleiches Muster gebacken und live, nahtlos je Kachel.
!
! Vertrag: jeder Schritt einzeln in Float32 gerundet, ohne FMA (volatile), mit Flush to zero; nur +, −, ·, Vergleiche,
! floor, Bit- und Ganzzahlrechnung. Wurzel und die Winkelfunktionen sind feste Folgen daraus. Entfallene Flushes nach
! S/P belegt kept32 im Modultest (Flush nach Wertebereich).
module uv_procedural
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: scatter, only: noise_bits, cell_seed_of
    implicit none
    private
    public :: uv_noise_fields, uv_noise_given, derive_noise, uv_noise32, uv_noise_reads
    public :: uv_sqrt32, uv_quarter_turn32, uv_noise_seed, uv_distance32, uv_reciprocal32
    ! Flush to zero, floor und die Kurve auch für die Muster (uv_pattern.f90), unter eigenen Namen.
    public :: uv_flush32, uv_floor32, uv_curve32
    public :: kept32, begin_kept32_check, end_kept32_check
    ! Nur die seriellen Modultests schalten den Zähler ein. Im Betrieb bleibt er bei −1 (auch bei parallelen Aufrufen).
    integer :: kept_violations = -1
    interface uv_flush32
        module procedure flush
    end interface uv_flush32
    interface uv_floor32
        module procedure floor32
    end interface uv_floor32
    interface uv_curve32
        module procedure curve32
    end interface uv_curve32
    ! Arten (Bits 17–19 der Angabe; 3..6 Worley F1, F2, Differenz F2 − F1, Kante) und Modi (Bits 24–25).
    integer, parameter, public :: UV_NOISE_VALUE = 1, UV_NOISE_PERLIN = 2, UV_NOISE_F1 = 3, UV_NOISE_F2 = 4, &
                                  UV_NOISE_DIFFERENCE = 5, UV_NOISE_EDGE = 6
    integer, parameter, public :: UV_NOISE_FBM = 0, UV_NOISE_RIDGED = 1, UV_NOISE_TURBULENCE = 2
    ! Vierer ab dem Verweis: c (Pₓ, P_y, P_z, Startwert Bits 0–15), c+1 (Startwert Bits 16–31, warp, gain, fl(1/total)),
    ! c+2 (Mittelwert m, Blende Anfang s₀, Ende s₁, fl(1/(s₁ − s₀))). Die w von c+1 und c+2 schreibt die Engine.
    integer, parameter, public :: UV_NOISE_VECTORS = 3, UV_NOISE_AT_MASK = 131071, UV_NOISE_MAX_PERIOD = 128
    ! Feste Folgen: Startwert der Kehrwurzel aus den Bits, Polynome für cos(πx/2) (Grad 8) und sin(πx/2) (Grad 9) auf
    ! x in [0, 1) als Float32-Bits (Ausgleich nach dem kleinsten größten Fehler, ≈ 2,3·10⁻⁷).
    integer(c_int32_t), parameter :: RSQRT_MAGIC = int(z'5F375A86', c_int32_t)
    ! Startwert des festen Kehrwerts aus den Bits; Abstandsquadrate unter 2⁻⁶⁰ zieht die Abstandswurzel mit 2⁶⁴
    ! hoch (exakt) und das Ergebnis mit 2⁻³² herunter; Paare mit Abstandsquadrat unter Float32(10⁻¹⁰) zählen für die
    ! Kante nicht (der Rezeptkern: Abstand unter 10⁻⁵). Alle als Bits, damit Shader und Orakel dieselben Zahlen lesen.
    integer(c_int32_t), parameter :: RECIPROCAL_MAGIC = int(z'7EF311C7', c_int32_t)
    integer(c_int32_t), parameter :: SMALL_SQUARE_BITS = int(z'21800000', c_int32_t), UP_BITS = int(z'5F800000', c_int32_t), &
                                     DOWN_BITS = int(z'2F800000', c_int32_t), SAME_SPOT_BITS = int(z'2EDBE6FF', c_int32_t)
    integer(c_int32_t), parameter :: COS_BITS(0:4) = [int(z'3F7FFFFF', c_int32_t), int(z'BF9DE9D3', c_int32_t), &
        int(z'3E81DE83', c_int32_t), int(z'BCAA7B18', c_int32_t), int(z'3A60F901', c_int32_t)]
    integer(c_int32_t), parameter :: SIN_BITS(0:4) = [int(z'3FC90FDA', c_int32_t), int(z'BF255DDB', c_int32_t), &
        int(z'3DA333B7', c_int32_t), int(z'BB991984', c_int32_t), int(z'391E2604', c_int32_t)]
contains
    ! Flush to zero: Exponentenbits null (±0 und Subnormale) werden +0 (wie uv_normal32 in uv_programs.f90).
    elemental real(c_float) function flush(x) result(y)
        real(c_float), intent(in) :: x
        y = x
        if (iand(transfer(x, 0_c_int32_t), int(z'7f800000', c_int32_t)) == 0) y = 0.0_c_float
    end function flush

    ! Identität an jeder im Shader eingesparten Normalisierung. S gilt für Summen/Differenzen mit einem
    ! Operanden null oder |x| ≥ 2⁻¹⁰², P für Produkte mit einem Faktor null oder |x| ≥ 1. Eingänge sind normalisiert.
    ! Der Modultest zählt subnormale Werte und unerwartete negative Nullen anhand ihres Bitmusters.
    impure elemental real(c_float) function kept32(x, allow_negative_zero) result(y)
        real(c_float), intent(in) :: x
        logical, intent(in), optional :: allow_negative_zero
        integer(c_int32_t) :: bits
        y = x
        if (kept_violations < 0) return
        bits = transfer(x, 0_c_int32_t)
        if (bits == 0 .or. ibits(bits, 23, 8) /= 0) return
        if (bits == int(z'80000000', c_int32_t) .and. present(allow_negative_zero)) then
            if (allow_negative_zero) return
        end if
        kept_violations = kept_violations + 1
    end function kept32

    subroutine begin_kept32_check()
        kept_violations = 0
    end subroutine begin_kept32_check

    integer function end_kept32_check() result(count)
        count = kept_violations
        kept_violations = -1
    end function end_kept32_check

    elemental real(c_float) function floor32(x) result(y)
        real(c_float), intent(in) :: x
        y = aint(x)
        if (y > x) y = y - 1
    end function floor32

    ! Angabe zerlegen: Bits 0–16 Verweis, 17–19 Art, 20 3D, 21–23 Oktaven − 1, 24–25 Modus, 26 Verzerren; darüber nichts.
    pure subroutine uv_noise_fields(p, at, kind, three, octaves, mode, warp, ok)
        integer, intent(in) :: p
        integer, intent(out) :: at, kind, octaves, mode
        logical, intent(out) :: three, warp, ok
        at = iand(p, UV_NOISE_AT_MASK)
        kind = iand(ishft(p, -17), 7)
        three = btest(p, 20)
        octaves = iand(ishft(p, -21), 7) + 1
        mode = iand(ishft(p, -24), 3)
        warp = btest(p, 26)
        ok = p >= 0 .and. ishft(p, -27) == 0 .and. kind >= UV_NOISE_VALUE .and. kind <= UV_NOISE_EDGE .and. &
             mode <= UV_NOISE_TURBULENCE
    end subroutine uv_noise_fields

    pure integer function uv_noise_given(at, kind, three, octaves, mode, warp) result(p)
        integer, intent(in) :: at, kind, octaves, mode
        logical, intent(in) :: three, warp
        p = at + kind * 2**17 + merge(2**20, 0, three) + (octaves - 1) * 2**21 + mode * 2**24 + merge(2**26, 0, warp)
    end function uv_noise_given

    ! Wie viele Komponenten der Quelle die Operation liest (2 oder 3).
    pure integer function uv_noise_reads(p) result(n)
        integer, intent(in) :: p
        n = merge(3, 2, btest(p, 20))
    end function uv_noise_reads

    ! Startwert aus seinen beiden Hälften (Float32-Zahlen 0..65535) als 32-Bit-Zahl mit Vorzeichen wie cell_seed_of.
    pure integer function uv_noise_seed(low, high) result(seed)
        real(c_float), intent(in) :: low, high
        integer(int64) :: wide
        wide = int(nint(low), int64) + 65536_int64 * int(nint(high), int64)
        if (wide >= 2_int64**31) wide = wide - 2_int64**32
        seed = int(wide)
    end function uv_noise_seed

    ! Prüft die drei Vierer des Rauschens mit Angabe p in work (Spalten ab 1, Verweis ab 0) und schreibt, was die Engine
    ! ableitet: fl(1/total) mit total = Σ gainᵏ⁻¹ in Oktavfolge (jeder Schritt Float32 mit Flush to zero; eine korrekt
    ! gerundete Teilung der CPU) und fl(1/(s₁ − s₀)). Abgewiesen: Perioden nicht ganz oder außerhalb 1..128,
    ! Startwerthälften nicht ganz in 0..65535, gain außerhalb 0..1, warp über ±4, Mittelwert außerhalb 0..1, s₀ negativ,
    ! s₁ − s₀ in Float32 unter der kleinsten Normalen oder so groß, dass sein Kehrwert subnormal wird, die Worley-Kante in
    ! 3D (nur 2D). reason leer: angenommen.
    subroutine derive_noise(p, work, reason)
        integer, intent(in) :: p
        real(c_float), intent(inout) :: work(:,:)
        character(len=:), allocatable, intent(out) :: reason
        integer :: at, kind, octaves, mode, k
        logical :: three, warp, ok
        real(c_float), volatile :: total, weight, gap
        real(c_float) :: c0(4), c1(4), c2(4)
        call uv_noise_fields(p, at, kind, three, octaves, mode, warp, ok)
        reason = 'Angabe des Rauschens außerhalb ihres Bereichs'
        if (.not. ok) return
        if (at + UV_NOISE_VECTORS > size(work, 2)) return
        reason = 'Worley-Kante nur in 2D'
        if (kind == UV_NOISE_EDGE .and. three) return
        c0 = flush(work(:, at + 1)); c1 = flush(work(:, at + 2)); c2 = flush(work(:, at + 3))
        reason = 'Perioden des Rauschens: ganze Zahlen 1..128'
        if (.not. all(c0(1:3) >= 1 .and. c0(1:3) <= UV_NOISE_MAX_PERIOD .and. c0(1:3) == aint(c0(1:3)))) return
        reason = 'Startwert des Rauschens: zwei ganze Hälften 0..65535'
        if (.not. all([c0(4), c1(1)] >= 0 .and. [c0(4), c1(1)] <= 65535 .and. [c0(4), c1(1)] == aint([c0(4), c1(1)]))) return
        reason = 'Rauschen: warp höchstens 4 im Betrag, gain 0..1'
        if (.not. (abs(c1(2)) <= 4 .and. c1(3) >= 0 .and. c1(3) <= 1)) return
        reason = 'Blende des Rauschens: Mittelwert 0..1, Anfang ab 0, Ende über dem Anfang'
        if (.not. (c2(1) >= 0 .and. c2(1) <= 1 .and. c2(2) >= 0 .and. c2(3) <= huge(c2(3)))) return
        gap = flush(c2(3) - c2(2))
        if (.not. (gap >= tiny(1.0_c_float))) return
        total = 0; weight = 1
        do k = 1, octaves
            total = flush(total + weight)
            weight = flush(weight * c1(3))
        end do
        c1(4) = flush(1.0_c_float / total)
        c2(4) = flush(1.0_c_float / gap)
        ! Ein Kehrwert unter der kleinsten Normalen (s₁ − s₀ über 2¹²⁶) würde null und hielte die Blende aus.
        if (c2(4) == 0) return
        work(:, at + 1) = c0; work(:, at + 2) = c1; work(:, at + 3) = c2
        reason = ''
    end subroutine derive_noise

    ! Feste Wurzel: 0 bei x = 0 (auch nach Flush to zero); sonst Kehrwurzel mit Startwert aus den Bits und drei
    ! Newton-Schritten y = y · (1,5 − ((0,5 · x) · y) · y), dann r = x · y und eine Korrektur r + (0,5 · y) · (x − r · r)
    ! (ohne sie bis 3 ULP, mit ihr höchstens 1 ULP gegen die korrekt gerundete Wurzel). Nur für x ≥ 0.
    real(c_float) function uv_sqrt32(x) result(r)
        real(c_float), intent(in) :: x
        real(c_float), volatile :: y, h, t, v, e
        integer :: k
        v = flush(x)
        r = 0
        if (v == 0) return
        y = transfer(RSQRT_MAGIC - ishft(transfer(v, 0_c_int32_t), -1), 1.0_c_float)
        h = flush(0.5_c_float * v)
        do k = 1, 3
            t = flush(h * y)
            t = flush(t * y)
            t = flush(1.5_c_float - t)
            y = flush(y * t)
        end do
        r = flush(v * y)
        e = flush(r * r)
        e = flush(v - e)
        h = flush(0.5_c_float * y)
        e = flush(h * e)
        r = flush(r + e)
    end function uv_sqrt32

    ! cos und sin des Hash-Winkels 2π · u / 2²⁴ (u: 24 Bit): Viertel aus den oberen zwei Bits (exakt), im Viertel
    ! x = Rest / 2²² in [0, 1) und die festen Polynome für cos(πx/2), sin(πx/2) nach Horner.
    subroutine uv_quarter_turn32(u, c, s)
        integer, intent(in) :: u
        real(c_float), intent(out) :: c, s
        real(c_float), volatile :: x, y, a, b
        integer :: k
        x = real(iand(u, 4194303), c_float) * 2.0_c_float**(-22)
        y = flush(x * x)
        a = transfer(COS_BITS(4), 1.0_c_float)
        b = transfer(SIN_BITS(4), 1.0_c_float)
        do k = 3, 0, -1
            a = flush(a * y)
            a = flush(a + transfer(COS_BITS(k), 1.0_c_float))
            b = flush(b * y)
            b = flush(b + transfer(SIN_BITS(k), 1.0_c_float))
        end do
        b = flush(b * x)
        select case (iand(ishft(u, -22), 3))
        case (0); c = a; s = b
        case (1); c = -b; s = a
        case (2); c = -a; s = -b
        case default; c = b; s = -a
        end select
    end subroutine uv_quarter_turn32

    ! Wurzel eines Abstandsquadrats (Worley). Wie uv_sqrt32, aber Quadrate unter 2⁻⁶⁰ erst mal 2⁶⁴, das Ergebnis
    ! mal 2⁻³² (beides exakt): So bleibt jeder Zwischenwert der festen Folge normal (sonst flushte
    ! 0,5 · x unter 2⁻¹²⁵ im Orakel, der Shader ohne Flush nicht), und das Ergebnis ist auch dort höchstens 1 ULP neben der
    ! korrekt gerundeten Wurzel. Nur für x ≥ 0.
    real(c_float) function uv_distance32(x) result(r)
        real(c_float), intent(in) :: x
        real(c_float), volatile :: v
        v = flush(x)
        if (v < transfer(SMALL_SQUARE_BITS, 1.0_c_float)) then
            v = flush(v * transfer(UP_BITS, 1.0_c_float))
            r = uv_sqrt32(v)
            r = flush(r * transfer(DOWN_BITS, 1.0_c_float))
        else
            r = uv_sqrt32(v)
        end if
    end function uv_distance32

    ! Fester Kehrwert 1/d für d > 0 normal (Worley-Kante: d ist ein Abstand ab 10⁻⁵): Startwert 0x7EF311C7 − Bits,
    ! drei Newton-Schritte r = r · (2 − d · r), dann eine Korrektur r + r · (1 − d · r).
    real(c_float) function uv_reciprocal32(d) result(r)
        real(c_float), intent(in) :: d
        real(c_float), volatile :: y, t, v
        integer :: k
        v = flush(d)
        y = transfer(RECIPROCAL_MAGIC - transfer(v, 0_c_int32_t), 1.0_c_float)
        do k = 1, 3
            t = flush(v * y)
            t = flush(2.0_c_float - t)
            y = flush(y * t)
        end do
        t = flush(v * y)
        t = flush(1.0_c_float - t)
        t = flush(y * t)
        r = flush(y + t)
    end function uv_reciprocal32

    ! Eine Oktave Worley an p (in Zellen) wie worley in procedural_noise.f90, aber in Zellkoordinaten relativ zum
    ! Rest f = p − floor(p): je Nachbarzelle (2D 5 × 5, 3D 3 × 3 × 3; Folge z, y, x wie der Kern) der Punkt
    ! (Versatz + Zufallszahl der Achse) − f, Hash wie cell_random (Zelle ganzzahlig umgebrochen, Spur = Achse). Auswahl
    ! über Abstandsquadrate (exakt, strenges Kleiner wie der Kern), F1/F2 über die Abstandswurzel, Kante über alle Punkte
    ! außer dem nächsten (Abstandsquadrat unter 10⁻¹⁰ zählt nicht): ((s + c) · 0,5) · (s − c) achsweise summiert, mal
    ! 1/|s − c|, nie unter 0, das Kleinste. Ergebnis begrenzt auf 0..1.
    real(c_float) function worley32(p, period, seed, dims, kind) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dims, kind
        real(c_float), volatile :: f(3), t, dd, d1, d2, span, dot, m, e(3), w
        real(c_float) :: cellf, spots(3, 27), c(3)
        integer :: cell(3), wrapped(3), off(3), i, j, k, axis, reach, zreach, n, best, h
        cell = 0; f = 0
        do axis = 1, dims
            cellf = floor32(p(axis))
            f(axis) = kept32(p(axis) - cellf)  ! S: ganzzahlige Zelle
            cell(axis) = int(cellf)
        end do
        reach = merge(1, 2, dims == 3)
        zreach = merge(1, 0, dims == 3)
        d1 = 1.0e30_c_float; d2 = 1.0e30_c_float
        n = 0; best = 1
        spots = 0
        do k = -zreach, zreach
            do j = -reach, reach
                do i = -reach, reach
                    n = n + 1
                    off = [i, j, k]
                    wrapped = 0
                    do axis = 1, dims
                        wrapped(axis) = modulo(cell(axis) + off(axis), period(axis))
                    end do
                    dd = 0
                    do axis = 1, dims
                        h = cell_seed_of(cell_seed_of(seed, wrapped(1), wrapped(2)), wrapped(3), axis)
                        t = real(noise_bits(h, axis), c_float) * 2.0_c_float**(-24)
                        t = kept32(real(off(axis), c_float) + t)  ! S: ganzzahliger Versatz, Hash auf dem 2⁻²⁴-Raster
                        t = kept32(t - f(axis))  ! S: Versatz + Hash ist null oder mindestens 2⁻²⁴ im Betrag
                        spots(axis, n) = t
                        t = flush(t * t)
                        dd = flush(dd + t)
                    end do
                    if (dd < d1) then
                        d2 = d1
                        d1 = dd
                        best = n
                    else if (dd < d2) then
                        d2 = dd
                    end if
                end do
            end do
        end do
        select case (kind)
        case (UV_NOISE_F1)
            value = uv_distance32(d1)
        case (UV_NOISE_F2)
            value = uv_distance32(d2)
        case (UV_NOISE_DIFFERENCE)
            t = uv_distance32(d2)
            w = uv_distance32(d1)
            value = kept32(t - w)  ! S: Abstand aus geflushtem Quadrat, null oder mindestens 2⁻⁶³
        case default
            c = spots(:, best)
            value = 1
            do k = 1, n
                span = 0
                do axis = 1, dims
                    w = flush(spots(axis, k) - c(axis))
                    e(axis) = w
                    w = flush(w * w)
                    span = flush(span + w)
                end do
                if (span < transfer(SAME_SPOT_BITS, 1.0_c_float)) cycle
                span = uv_distance32(span)
                w = uv_reciprocal32(span)
                dot = 0
                do axis = 1, dims
                    m = flush(spots(axis, k) + c(axis))
                    m = flush(0.5_c_float * m)
                    m = flush(m * e(axis))
                    dot = flush(dot + m)
                end do
                dot = flush(dot * w)
                if (dot < 0) dot = 0
                if (dot < value) value = dot
            end do
        end select
        if (value < 0) value = 0
        if (value > 1) value = 1
    end function worley32

    ! Quintische Kurve t³(t(6t − 15) + 10) in der Folge des Rezeptkerns: ((t·t)·t)·((t·(6t − 15)) + 10).
    real(c_float) function curve32(t) result(y)
        real(c_float), intent(in) :: t
        real(c_float), volatile :: a, b
        a = kept32(6.0_c_float * t)  ! P: Faktor 6
        a = kept32(a - 15.0_c_float)  ! S: 15
        a = kept32(t * a, allow_negative_zero=(t == 0))  ! P: |6t − 15| ≥ 9, bei t = 0 verschwindet −0 im folgenden +10
        a = kept32(a + 10.0_c_float)  ! S: 10
        b = flush(t * t)
        b = flush(b * t)
        y = flush(b * a)
    end function curve32

    ! Eine Oktave Wert- oder Perlin-Rauschen an p (in Zellen) mit ganzzahliger Periode je Achse und Startwert seed, wie
    ! lattice_noise in procedural_noise.f90: Zellen ganzzahlig umgebrochen, Ecken in Bitfolge, Gewichte achsweise.
    real(c_float) function lattice32(p, period, seed, dims, kind) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dims, kind
        real(c_float), volatile :: f(3), s(3), weight, t, d, dot, z, radius, gc, gs
        real(c_float) :: cellf
        integer :: cell(3), wrapped(3), corner, axis, bit, h, u
        cell = 0; f = 0; s = 0
        do axis = 1, dims
            cellf = floor32(p(axis))
            f(axis) = kept32(p(axis) - cellf)  ! S: ganzzahlige Zelle
            cell(axis) = int(cellf)
            s(axis) = curve32(f(axis))
        end do
        value = 0
        do corner = 0, 2**dims - 1
            weight = 1
            wrapped = 0
            do axis = 1, dims
                bit = ibits(corner, axis - 1, 1)
                wrapped(axis) = modulo(cell(axis) + bit, period(axis))
                if (bit == 0) then
                    t = kept32(1.0_c_float - s(axis))  ! S: 1
                else
                    t = s(axis)
                end if
                weight = flush(weight * t)
            end do
            if (kind == UV_NOISE_VALUE) then
                h = cell_seed_of(cell_seed_of(seed, wrapped(1), wrapped(2)), wrapped(3), 0)
                t = real(noise_bits(h, 0), c_float) * 2.0_c_float**(-24)
            else
                h = cell_seed_of(cell_seed_of(seed, wrapped(1), wrapped(2)), wrapped(3), 1)
                u = noise_bits(h, 1)
                call uv_quarter_turn32(u, gc, gs)
                if (dims == 3) then
                    h = cell_seed_of(cell_seed_of(seed, wrapped(1), wrapped(2)), wrapped(3), 2)
                    z = real(noise_bits(h, 2), c_float) * 2.0_c_float**(-24)
                    z = kept32(2.0_c_float * z)  ! P: Faktor 2
                    z = kept32(z - 1.0_c_float)  ! S: 1
                    t = flush(z * z)
                    t = kept32(1.0_c_float - t)  ! S: 1
                    radius = uv_sqrt32(t)
                    gc = flush(radius * gc)
                    gs = flush(radius * gs)
                end if
                d = kept32(f(1) - real(ibits(corner, 0, 1), c_float))  ! S: Eckbit 0 oder 1
                dot = flush(gc * d)
                d = kept32(f(2) - real(ibits(corner, 1, 1), c_float))  ! S: Eckbit 0 oder 1
                t = flush(gs * d)
                dot = flush(dot + t)
                if (dims == 3) then
                    d = kept32(f(3) - real(ibits(corner, 2, 1), c_float))  ! S: Eckbit 0 oder 1
                    t = flush(z * d)
                    dot = flush(dot + t)
                end if
                t = dot
            end if
            t = flush(weight * t)
            value = flush(value + t)
        end do
        if (kind == UV_NOISE_PERLIN) then
            value = flush(0.5_c_float * value)
            value = kept32(0.5_c_float + value)  ! S: 0,5
        end if
        if (value < 0) value = 0
        if (value > 1) value = 1
    end function lattice32

    ! Operation 58 in Float32: a die Koordinate (xy, mit 3D xyz; endlich, vom Aufrufer geprüft), footprint die Größe des
    ! Bildpunkts in Zellen der ersten Oktave (0: volle Schärfe). q = a − floor(a) je Achse; mit Verzerren je Achse ein
    ! Perlin mit cell_seed_of(seed, Achse, 93), q + warp · (n − 0,5); je Oktave k Startwert cell_seed_of(seed, k, 0),
    ! Periode P · 2ᵏ⁻¹, p = q · Pₖ; Modus je Oktave; Blende fₖ = 1 − saturate((s · 2ᵏ⁻¹ − s₀) · 1/(s₁ − s₀)),
    ! vₖ · fₖ + m · (1 − fₖ); Summe Σ weightₖ · vₖ, weightₖ₊₁ = weightₖ · gain; Ergebnis saturate(Summe · fl(1/total)).
    real(c_float) function uv_noise32(constants, p, a, footprint) result(v)
        real(c_float), intent(in) :: constants(:,:), a(3), footprint
        integer, intent(in) :: p
        real(c_float), volatile :: q(3), x, t, acc, weight, s, f, g, shift(3)
        real(c_float) :: c0(4), c1(4), c2(4), pk(3)
        integer :: at, kind, octaves, mode, dims, k, axis, seed, period(3)
        logical :: three, warp, ok
        v = 0
        call uv_noise_fields(p, at, kind, three, octaves, mode, warp, ok)
        if (.not. ok .or. at + UV_NOISE_VECTORS > size(constants, 2)) return
        c0 = constants(:, at + 1); c1 = constants(:, at + 2); c2 = constants(:, at + 3)
        dims = merge(3, 2, three)
        period = 1
        period(:dims) = nint(c0(:dims))
        seed = uv_noise_seed(c0(4), c1(1))
        q = 0
        do axis = 1, dims
            x = flush(a(axis))
            q(axis) = kept32(x - floor32(x))  ! S: ganzzahliger Boden
        end do
        if (warp) then
            shift = 0
            do axis = 1, dims
                pk = 0
                pk(:dims) = kept32(q(:dims) * real(period(:dims), c_float))  ! P: Periode ≥ 1
                x = lattice32(pk, period, cell_seed_of(seed, axis, 93), dims, UV_NOISE_PERLIN)
                shift(axis) = kept32(x - 0.5_c_float)  ! S: 0,5
            end do
            do axis = 1, dims
                t = flush(c1(2) * shift(axis))
                q(axis) = flush(q(axis) + t)
            end do
        end if
        acc = 0; weight = 1; s = flush(footprint)
        do k = 1, octaves
            pk = 0
            pk(:dims) = kept32(q(:dims) * real(period(:dims) * 2**(k - 1), c_float))  ! P: Oktavperiode ≥ 1
            if (kind <= UV_NOISE_PERLIN) then
                x = lattice32(pk, period * 2**(k - 1), cell_seed_of(seed, k, 0), dims, kind)
            else
                x = worley32(pk, period * 2**(k - 1), cell_seed_of(seed, k, 0), dims, kind)
            end if
            select case (mode)
            case (UV_NOISE_RIDGED)
                t = kept32(2.0_c_float * x)  ! P: Faktor 2
                t = kept32(t - 1.0_c_float)  ! S: 1
                t = kept32(1.0_c_float - abs(t))  ! S: 1
                x = flush(t * t)
            case (UV_NOISE_TURBULENCE)
                t = kept32(2.0_c_float * x)  ! P: Faktor 2
                t = kept32(t - 1.0_c_float)  ! S: 1
                x = abs(t)
            end select
            ! Blende: bei s = 0 ist f = 1 und vₖ bleibt Bit für Bit (v · 1 + m · 0).
            f = flush(s - c2(2))
            f = flush(f * c2(4))
            if (.not. (f < 1)) f = 1
            if (f < 0) f = 0
            f = kept32(1.0_c_float - f)  ! S: 1
            g = kept32(1.0_c_float - f)  ! S: 1
            g = flush(c2(1) * g)
            x = flush(x * f)
            x = flush(x + g)
            t = flush(weight * x)
            acc = flush(acc + t)
            weight = flush(weight * c1(3))
            s = kept32(s * 2.0_c_float)  ! P: Faktor 2
        end do
        v = flush(acc * c1(4))
        if (v > 1) v = 1
        if (v < 0) v = 0
    end function uv_noise32
end module uv_procedural
