! Area: materials
! UV-Programme: jede Operation Double gegen Float32, Reihenfolge, Fehlerergebnisse, Grenzen, Prüfer, Kennungen, Regeln
! und Materialuhren; Eckpunktprogramme mit vollem Vierer, dot3, cross, view und normalize im Eckpunkt und die
! Eckpunktprogramme je Teil; die Karte als Daten (Rand, Filter, Farbraum), sample an ihr, die Basis aus Normale und
! Tangente, Regeln der Abhängigkeitskarte und die Basis je Teil. Ohne GPU und ohne Welt.
program uv_programs_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use :: uv_programs
    use :: uv_program_rules
    use :: uv_program_maps
    implicit none
    type(uv_program) :: p
    type(uv_program_pool) :: pool
    type(uv_program_registry) :: registry
    type(uv_inputs) :: in
    type(uv_assignment) :: a, got
    type(uv_clock_set) :: clocks
    character(len=:), allocatable :: error
    integer(c_int32_t) :: code(4, 120)
    real(c_float) :: k(4, 65), u32(2), x32, a32, b32, nested, folded, w32(4), s32, q32
    real(real64) :: u64(2), t3(3), w64(4)
    integer :: status, op, i, id, ids(MAX_UV_PROGRAMS), frag, vert, vert2, frags(5)
    logical :: found, differs
    integer(c_int32_t), allocatable :: words(:, :)
    integer(c_int32_t) :: descriptor(UV_PART_WORDS)
    integer :: version, maps_found, inputs_found
    integer, parameter :: BINARY(4) = [UV_OP_ADD, UV_OP_SUB, UV_OP_MUL, UV_OP_DIV]
    integer, parameter :: UNARY(5) = [UV_OP_FRAC, UV_OP_FLOOR, UV_OP_ABS, UV_OP_SIN, UV_OP_COS]

    ! Eingaben, die genau als Float32 darstellbar sind: Double und Float32 rechnen dann auf denselben Zahlen.
    in%uv(:, 0) = f([1.1, -2.7]); in%uv(:, 1) = f([0.3, 7.9]); in%uv(:, 2) = f([-0.45, 0.6])
    in%color = f([1.7, -0.2, 3.25, 0.5]); in%normal = f([0.4, -1.3, 2.0]); in%view = f([-3.0, 1.5, 4.0])
    in%vertex(:, 0) = f([0.125, -9.5, 0.75, -3.0]); in%vertex(:, 1) = f([2.5, 0.75, -1.5, 6.25])
    in%vertex(:, 2) = f([-0.5, 1.25, 3.0, 0.375]); in%vertex(:, 3) = f([7.0, -0.125, 0.5, -2.0])
    k = 0
    k(:, 1) = [0.3_c_float, 7.9_c_float, 0.0_c_float, 1.0_c_float]
    k(:, 2) = [-1.25_c_float, 0.1_c_float, 2.0_c_float, -3.0_c_float]

    ! 1. Jede komponentenweise Operation: Float32 gleich der einmal gerundeten Double-Rechnung derselben Zahlen.
    do i = 1, size(BINARY)
        op = BINARY(i)
        code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
        code(:, 2) = ins(UV_OP_CONST, 1, [0], 0)
        code(:, 3) = ins(op, 2, [0, 1], 0)
        call make(UV_STAGE_FRAGMENT, 3, 1, 2)
        call both()
        call check(status == UV_OK, 'Zweistellige Operation rechnet')
        call check(all(u32 == real(u64, c_float)), 'Float32 gleich gerundetem Double (zweistellig)')
    end do
    do i = 1, size(UNARY)
        op = UNARY(i)
        code(:, 1) = ins(UV_OP_COLOR, 3, [0], 0)
        code(:, 2) = ins(op, 3, [3], 0)
        call make(UV_STAGE_FRAGMENT, 2, 0, 3)
        call both()
        call check(status == UV_OK, 'Einstellige Operation rechnet')
        call check(all(u32 == real(u64, c_float)), 'Float32 gleich gerundetem Double (einstellig)')
    end do
    ! Bekannte Werte: frac negativ richtig, floor ohne Ganzzahlüberlauf, abs.
    in%color = f([-0.25, -2.5, 3.25, 0.5])
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 0)
    code(:, 2) = ins(UV_OP_FRAC, 0, [0], 0)
    call make(UV_STAGE_FRAGMENT, 2, 0, 0)
    call both()
    call check(all(u64 == [0.75_real64, 0.5_real64]), 'frac negativ = x - floor(x)')
    call check(uv_floor64(-1.0e20_real64) == -1.0e20_real64 .and. uv_floor32(2.5e20_c_float) == 2.5e20_c_float, &
               'floor großer Werte ohne Ganzzahl')
    call check(uv_floor64(-0.5_real64) == -1 .and. uv_floor32(-0.0_c_float) == 0, 'floor negativ')

    ! 2. Eingaben: drei UV-Lagen roh, Farbe, Normale (w = 0), Blick, Eckpunktergebnisse, Uhr vierfach.
    in%color = f([1.7, -0.2, 3.25, 0.5])
    in%clocks(5) = -2.5_real64
    code(:, 1) = ins(UV_OP_UV, 0, [0], 2)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    call both()
    call check(all(u64 == in%uv(:, 2)), 'uv 2 roh')
    code(:, 1) = ins(UV_OP_NORMAL, 0, [0], 0)
    code(:, 2) = ins(UV_OP_SWIZZLE, 0, [0], sw([1, 3, 2, 0]))
    call make(UV_STAGE_FRAGMENT, 2, 0, 0)
    call both()
    call check(u64(1) == in%normal(2) .and. u64(2) == 0, 'Normale unnormiert mit w = 0, Kanalwahl')
    code(:, 1) = ins(UV_OP_TIME, 4, [0], 5)
    call make(UV_STAGE_VERTEX, 1, 0, 4)
    call both()
    call check(all(u64 == -2.5_real64) .and. all(u32 == -2.5_c_float), 'negative Zeit, skalar weitergegeben')
    call check(p%clocks == 2**5 .and. p%inputs == 0, 'Uhrnutzung als Bit')
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 1)
    code(:, 2) = ins(UV_OP_VIEW, 1, [0], 0)
    code(:, 3) = ins(UV_OP_COMBINE, 2, [0, 1, 0, 0], sw([0, 2, 0, 0]))
    call make(UV_STAGE_FRAGMENT, 3, 0, 2)
    call both()
    call check(u64(1) == in%vertex(1, 1) .and. u64(2) == in%view(3), 'combine aus zwei Registern')
    call check(p%inputs == ior(UV_USES_VERTEX1, UV_USES_VIEW), 'Eingaben als Bits')
    code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
    code(:, 2) = ins(UV_OP_SWIZZLE, 1, [0], sw([5, 4, 1, 0]))
    call make(UV_STAGE_FRAGMENT, 2, 0, 1)
    call both()
    call check(u64(1) == 1 .and. u64(2) == 0, 'swizzle mit festen 1 und 0')

    ! 3. Reihenfolge: (x·a)·b ist in Float32 nicht x·(a·b); das Programm hält die gegebene Folge.
    differs = .false.
    do i = 1, 40
        x32 = real(1.0_real64 + 0.0173_real64 * i, c_float)
        a32 = real(3.3_real64 + 0.11_real64 * i, c_float)
        b32 = real(0.7_real64 - 0.013_real64 * i, c_float)
        nested = real(real(real(real(x32, real64) * a32, c_float), real64) * b32, c_float)
        folded = real(real(x32, real64) * real(real(real(a32, real64) * b32, c_float), real64), c_float)
        if (nested == folded) cycle
        differs = .true.
        in%uv(:, 0) = [real(x32, real64), 0.0_real64]
        k(:, 3) = [a32, 0.0_c_float, 0.0_c_float, 0.0_c_float]
        k(:, 4) = [b32, 0.0_c_float, 0.0_c_float, 0.0_c_float]
        code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
        code(:, 2) = ins(UV_OP_CONST, 1, [0], 2)
        code(:, 3) = ins(UV_OP_MUL, 0, [0, 1], 0)
        code(:, 4) = ins(UV_OP_CONST, 1, [0], 3)
        code(:, 5) = ins(UV_OP_MUL, 0, [0, 1], 0)
        call make(UV_STAGE_FRAGMENT, 5, 4, 0)
        call both()
        call check(u32(1) == nested, 'verschachteltes Produkt in gegebener Folge')
        exit
    end do
    call check(differs, 'Reihenfolge-empfindlicher Fall gefunden')
    ! Kein Zusammenziehen zu FMA: x·x − 1 mit x = 1 + 2⁻¹² ergibt getrennt gerundet 2⁻¹¹, zusammengezogen mehr.
    in%uv(:, 0) = [1.0_real64 + 2.0_real64**(-12), 0.0_real64]
    k(:, 3) = [-1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_MUL, 1, [0, 0], 0)
    code(:, 3) = ins(UV_OP_CONST, 2, [0], 2)
    code(:, 4) = ins(UV_OP_ADD, 1, [1, 2], 0)
    call make(UV_STAGE_FRAGMENT, 4, 3, 1)
    call both()
    call check(u32(1) == 2.0_c_float**(-11), 'Float32 ohne zusammengezogene Multiplikation und Addition')
    call check(u64(1) == 2.0_real64**(-11) + 2.0_real64**(-24), 'Double rechnet genau')

    ! 4. Basis (Zeilenvektor mal Spalten T, B, N) und Normieren in fester Folge.
    in%basis = reshape(f([1.0, 0.5, 0.0, -0.25, 2.0, 0.0, 0.1, 0.2, 3.0]), [3, 3])
    in%view = f([-3.0, 1.5, 4.0])
    code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
    code(:, 2) = ins(UV_OP_BASIS, 1, [0], 0)
    call make(UV_STAGE_FRAGMENT, 2, 0, 1)
    call both()
    call check(abs(u64(1) - (-3.0_real64 * 1 + 1.5_real64 * 0.5_real64)) < 1.0e-6_real64, 'basis: v·T')
    call check(abs(u64(2) - (-3.0_real64 * (-0.25_real64) + 1.5_real64 * 2)) < 1.0e-6_real64, 'basis: v·B')
    call check(all(abs(u32 - real(u64, c_float)) <= 4 * spacing(abs(real(u64, c_float)))), 'basis Float32 nahe Double')
    code(:, 3) = ins(UV_OP_NORMALIZE, 1, [1], 0)
    call make(UV_STAGE_FRAGMENT, 3, 0, 1)
    call both()
    t3 = [dot_product(in%view, in%basis(:, 1)), dot_product(in%view, in%basis(:, 2)), &
          dot_product(in%view, in%basis(:, 3))]
    call check(all(abs(u64 - t3(1:2) / norm2(t3)) < 1.0e-12_real64), 'normalize: Ergebnis der Basis, Länge 1')
    call check(all(abs(u32 - real(u64, c_float)) <= 4 * spacing(1.0_c_float)), 'normalize Float32 nahe Double')

    ! 5. Abtastung mit Dienst: Alpha über Kanalwahl, 2a − 1 wie bei der Parallaxe aus der Höhe.
    code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
    code(:, 2) = ins(UV_OP_SAMPLE, 1, [0], 0)
    code(:, 3) = ins(UV_OP_SWIZZLE, 1, [1], sw([3, 3, 3, 3]))
    code(:, 4) = ins(UV_OP_CONST, 2, [0], 0)
    code(:, 5) = ins(UV_OP_SWIZZLE, 2, [2], sw([3, 3, 3, 3]))
    code(:, 6) = ins(UV_OP_ADD, 3, [2, 2], 0)
    code(:, 7) = ins(UV_OP_MUL, 1, [1, 3], 0)
    code(:, 8) = ins(UV_OP_SUB, 1, [1, 2], 0)
    call make(UV_STAGE_FRAGMENT, 8, 1, 1)
    call evaluate_uv64(p, in, u64, status, probe)
    call check(status == UV_OK .and. abs(u64(1) - (2 * (2 * in%uv(1, 1)) - 1)) < 1.0e-12_real64, &
               'sample liest Alpha des Dienstes')
    call evaluate_uv32(p, in, u32, status, probe)
    call check(status == UV_OK .and. abs(u32(1) - real(u64(1), c_float)) < 1.0e-6, 'sample Float32')
    in%sampled = [0.0_real64, 0.0_real64, 0.0_real64, 0.5_real64]
    call evaluate_uv64(p, in, u64, status)
    call check(status == UV_OK .and. u64(1) == 0, 'Alpha 0,5 ohne Versatz (fester Abtastwert)')

    ! 6. Feste Fehlerergebnisse zur Laufzeit: Teilen durch null, Nullrichtung, nicht endliches Ergebnis.
    in%uv(:, 0) = f([1.1, -2.7]); in%uv(:, 1) = [0.0_real64, 7.9_real64]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_UV, 1, [0], 1)
    code(:, 3) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call make(UV_STAGE_FRAGMENT, 3, 0, 2)
    call both()
    call check(status == UV_FAILED .and. all(u64 == 0) .and. all(u32 == 0), 'Teilen durch null: (0, 0)')
    ! Nur die nicht gelesene Komponente teilt durch null (z/w der UV-Lagen): kein Fehler.
    in%uv(:, 1) = f([0.5, 7.9])
    call both()
    call check(status == UV_OK, 'Nullteiler in z/w erreicht das Ergebnis nicht')
    ! Der Fehler reist über Kanalwahl mit, und wird von ihr auch weggelassen.
    in%uv(:, 1) = [0.5_real64, 0.0_real64]
    code(:, 4) = ins(UV_OP_SWIZZLE, 2, [2], sw([0, 0, 0, 0]))
    call make(UV_STAGE_FRAGMENT, 4, 0, 2)
    call both()
    call check(status == UV_OK, 'Kanalwahl lässt fehlerhafte Komponente weg')
    code(:, 4) = ins(UV_OP_SWIZZLE, 2, [2], sw([4, 1, 0, 0]))
    call make(UV_STAGE_FRAGMENT, 4, 0, 2)
    call both()
    call check(status == UV_FAILED, 'Kanalwahl trägt den Fehler weiter')
    code(:, 1) = ins(UV_OP_UV, 0, [0], 2)
    code(:, 2) = ins(UV_OP_NORMALIZE, 0, [0], 0)
    call make(UV_STAGE_FRAGMENT, 2, 0, 0)
    in%uv(:, 2) = 0
    call both()
    call check(status == UV_FAILED .and. all(u64 == 0), 'Normieren der Nullrichtung: (0, 0)')
    in%uv(:, 0) = [1.0e30_real64, 1.0_real64]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_MUL, 0, [0, 0], 0)
    call make(UV_STAGE_FRAGMENT, 2, 0, 0)
    call evaluate_uv32(p, in, u32, status)
    call check(status == UV_FAILED .and. all(u32 == 0), 'Überlauf in Float32: festes Fehlerergebnis')
    call evaluate_uv64(p, in, u64, status)
    call check(status == UV_OK, 'Double läuft nicht über')

    ! 7. Prüfer: Grenzen genau und überschritten.
    do i = 1, 113
        code(:, i) = ins(UV_OP_UV, modulo(i, 8), [0], 0)
    end do
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    ! 112 Anweisungen im Fragment, 113 abgewiesen.
    call make(UV_STAGE_FRAGMENT, 112, 0, 0)
    call check(p%instruction_count() == 112, '112 Fragmentanweisungen')
    call refuse(UV_STAGE_FRAGMENT, 113, 0, 0, 'Anweisungen')
    code(:, 24) = ins(UV_OP_UV, 0, [0], 0)
    ! Eckpunktprogramme dürfen 64 Anweisungen haben.
    call make(UV_STAGE_VERTEX, 64, 0, 0)
    call check(p%instruction_count() == 64, '64 Eckpunktanweisungen')
    call refuse(UV_STAGE_VERTEX, 65, 0, 0, 'Anweisungen')
    call refuse(UV_STAGE_FRAGMENT, 0, 0, 0, 'Anweisungen')
    call make(UV_STAGE_FRAGMENT, 1, 64, 0)
    call check(p%constant_count() == 64, '64 Konstantenvierer')
    call make_uv_program(UV_STAGE_FRAGMENT, code(:, 1:1), k(:, 1:65), 0, p, error)
    call check(index(error, 'Konstantenvierer') > 0 .and. .not. p%valid(), '65 Konstantenvierer abgewiesen')
    call refuse(2, 1, 0, 0, 'Stufe')
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 8, 'Ergebnisregister')
    code(:, 1) = ins(UV_OP_UV, 7, [0], 0)
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'nie geschrieben')
    code(:, 1) = [UV_OP_UV, 8, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Zielregister')
    code(:, 1) = [0, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'unbekannte Operation')
    ! 23 und 25..57 sind Operationen der Materialprogramme; 32 bleibt dem Ausgabeschritt EMIT des spezialisierten Stroms
    ! vorbehalten, 40 ist keine Operation.
    code(:, 1) = [UV_OP_EMIT, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'unbekannte Operation')
    code(:, 1) = [40, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'unbekannte Operation')
    ! 58 ist noise, 60 pattern (Angabe 0 abgewiesen), 61 uv-frame, 62 unbekannt.
    code(:, 1) = [58, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = [60, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = [62, 0, 0, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'unbekannte Operation')
    code(:, 1) = [UV_OP_UV, 0, 1, 0]
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Quellfeld')
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = [UV_OP_ADD, 1, 64, 0]
    call refuse(UV_STAGE_FRAGMENT, 2, 0, 1, 'Quellfeld')
    code(:, 2) = ins(UV_OP_ADD, 1, [0, 2], 0)
    call refuse(UV_STAGE_FRAGMENT, 2, 0, 1, 'ungeschriebenes Register')
    ! Angaben außerhalb ihres Bereichs.
    code(:, 1) = ins(UV_OP_UV, 0, [0], 3)
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = ins(UV_OP_TIME, 0, [0], 16)
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 4)
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = ins(UV_OP_CONST, 0, [0], 2)
    call refuse(UV_STAGE_FRAGMENT, 1, 2, 0, 'Angabe')
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 1)
    call refuse(UV_STAGE_FRAGMENT, 1, 0, 0, 'Angabe')
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_SWIZZLE, 0, [0], sw([6, 0, 0, 0]))
    call refuse(UV_STAGE_FRAGMENT, 2, 0, 0, 'Angabe')
    code(:, 2) = ins(UV_OP_COMBINE, 0, [0, 0, 0, 0], sw([4, 0, 0, 0]))
    call refuse(UV_STAGE_FRAGMENT, 2, 0, 0, 'Angabe')
    code(:, 2) = ins(UV_OP_SAMPLE, 0, [0], 3)
    call refuse(UV_STAGE_FRAGMENT, 2, 0, 0, 'Angabe')
    ! Stufenfremde Operationen im Eckpunktprogramm: sample und basis; view und normalize gehen.
    do op = UV_OP_SAMPLE, UV_OP_BASIS, UV_OP_BASIS - UV_OP_SAMPLE
        code(:, 2) = ins(op, 0, [0], 0)
        call refuse(UV_STAGE_VERTEX, 2, 0, 0, 'Fragmentprogramm')
    end do
    code(:, 1) = ins(UV_OP_VERTEX, 0, [integer ::], 0)
    call refuse(UV_STAGE_VERTEX, 1, 0, 0, 'Fragmentprogramm')
    ! Nicht endliche Konstanten.
    k(1, 5) = ieee_value(1.0_c_float, ieee_quiet_nan)
    code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
    call refuse(UV_STAGE_FRAGMENT, 1, 5, 0, 'nicht endlich')
    k(1, 5) = ieee_value(1.0_c_float, ieee_positive_inf)
    call refuse(UV_STAGE_FRAGMENT, 1, 5, 0, 'nicht endlich')
    k(1, 5) = 0
    ! Nullperiode: Teilen durch eine feste Null, die das Ergebnis erreicht, scheitert beim Anlegen.
    k(:, 3) = [0.0_c_float, 2.0_c_float, 0.0_c_float, 0.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
    code(:, 2) = ins(UV_OP_CONST, 1, [integer ::], 2)
    code(:, 3) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call refuse(UV_STAGE_VERTEX, 3, 3, 2, 'Nullperiode')
    ! Dieselbe Null nur in x, gelesen wird über Kanalwahl allein y (z, w fest null): angenommen, auch im Eckpunkt.
    code(:, 4) = ins(UV_OP_SWIZZLE, 2, [2], sw([1, 1, 4, 4]))
    call make(UV_STAGE_VERTEX, 4, 3, 2)
    ! Ein Eckpunktprogramm liefert alle vier Komponenten. Feste Nullen in z/w des Teilers (Periode (2, 2, 0, 0))
    ! erreichen dort das Ergebnis und scheitern, im Fragment (nur xy) nicht.
    k(:, 3) = [2.0_c_float, 2.0_c_float, 0.0_c_float, 0.0_c_float]
    call refuse(UV_STAGE_VERTEX, 3, 3, 2, 'Nullperiode')
    call make(UV_STAGE_FRAGMENT, 3, 3, 2)
    k(:, 3) = [0.0_c_float, 2.0_c_float, 0.0_c_float, 0.0_c_float]
    ! Eine erst berechnete feste Null (c − c) wird ebenso erkannt.
    code(:, 2) = ins(UV_OP_CONST, 1, [integer ::], 1)
    code(:, 3) = ins(UV_OP_SUB, 1, [1, 1], 0)
    code(:, 4) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call refuse(UV_STAGE_FRAGMENT, 4, 3, 2, 'Nullperiode')
    code(:, 1) = ins(UV_OP_CONST, 0, [integer ::], 2)
    code(:, 2) = ins(UV_OP_SWIZZLE, 0, [0], sw([0, 2, 3, 4]))
    code(:, 3) = ins(UV_OP_NORMALIZE, 0, [0], 0)
    call refuse(UV_STAGE_FRAGMENT, 3, 3, 0, 'Nullrichtung')

    ! 8. Vorrat: Kennungen aus Generation und Platz, Halter, Grenzen genau und überschritten.
    code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    id = pool%publish(p, error)
    call check(id == 1 .and. pool%resolve(id) == 1, 'erste Kennung')
    call check(pool%retain(id), 'Halter')
    call pool%remove(id)
    call check(pool%resolve(id) == 1, 'Halter hält nach Entfernen')
    call pool%drop(id)
    call check(pool%resolve(id) == 0 .and. pool%count() == 0, 'letzter Halter gibt frei')
    i = pool%publish(p, error)
    call check(i == MAX_UV_PROGRAMS + 1 .and. pool%resolve(id) == 0, 'neue Generation am alten Platz')
    call pool%remove(id)
    call check(pool%resolve(i) == 1, 'alte Kennung trifft keine neue Belegung')
    call pool%remove(i)
    do i = 1, MAX_UV_PROGRAMS
        ids(i) = pool%publish(p, error)
        call check(ids(i) > 0, '256 Programme')
    end do
    call check(pool%publish(p, error) == -1 .and. index(error, '256') > 0, '257. Programm abgewiesen')
    do i = 1, MAX_UV_PROGRAMS
        call pool%remove(ids(i))
    end do
    call check(pool%count() == 0 .and. pool%instructions() == 0, 'Vorrat leer')
    do i = 1, 48
        code(:, i) = ins(UV_OP_UV, 0, [integer ::], 0)
    end do
    call make(UV_STAGE_FRAGMENT, 48, 0, 0)
    do i = 1, MAX_UV_POOL_INSTRUCTIONS / 48
        ids(i) = pool%publish(p, error)
    end do
    call check(pool%instructions() == 8160, '170 Programme zu 48 Anweisungen')
    call check(pool%publish(p, error) == -1 .and. index(error, '8192') > 0, 'Anweisungsvorrat genau begrenzt')
    call make(UV_STAGE_FRAGMENT, 32, 0, 0)
    call check(pool%publish(p, error) > 0 .and. pool%instructions() == 8192, '8192 Anweisungen genau')
    call pool%destroy()
    call check(pool%count() == 0 .and. pool%resolve(ids(1)) == 0, 'Abbau macht alle Kennungen ungültig')
    call make(UV_STAGE_FRAGMENT, 1, 64, 0)
    do i = 1, MAX_UV_POOL_CONSTANTS / 64
        call check(pool%publish(p, error) > 0, '64 Programme zu 64 Konstantenvierern')
    end do
    call make(UV_STAGE_FRAGMENT, 1, 1, 0)
    call check(pool%publish(p, error) == -1 .and. index(error, '4096') > 0, 'Konstantenvorrat genau begrenzt')
    call pool%destroy()

    ! 9. Regeln: Stufen, gelesene Eckpunktergebnisse, Basis, Rangfolge, Halter, atomarer Fehler, Grenzen je Teil.
    code(:, 1) = ins(UV_OP_VERTEX, 0, [integer ::], 0)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    frag = registry%programs%publish(p, error)
    code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 1)
    call make(UV_STAGE_VERTEX, 1, 0, 0)
    vert = registry%programs%publish(p, error)
    vert2 = registry%programs%publish(p, error)
    a = uv_assignment(fragment=vert)
    call check(.not. registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error), 'Eckpunktprogramm als Karte abgewiesen')
    a = uv_assignment(fragment=frag)
    call check(.not. registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error), 'vertex 0 ohne Eckpunktprogramm')
    a = uv_assignment(fragment=frag, vertex=[0, vert, 0, 0])
    call check(.not. registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error) .and. index(error, 'Lücke') > 0, &
               'Liste der Eckpunktprogramme mit Lücke')
    a = uv_assignment(fragment=frag, vertex=[frag, 0, 0, 0])
    call check(.not. registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error), 'Fragment als Eckpunktprogramm')
    a = uv_assignment(fragment=frag, vertex=[vert, 0, 0, 0], basis=UV_BASIS_NATIVE)
    call check(.not. registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error), 'Basis ohne basis-Operation')
    call check(.not. registry%set('m.gltf', '', UV_MAPS, .false., uv_assignment(fragment=frag, vertex=[vert, 0, 0, 0]), &
                                  error), 'Karte 6 (Licht/Umgebung) abgewiesen')
    a = uv_assignment(fragment=frag, vertex=[vert, 0, 0, 0])
    call check(registry%set('m.gltf', '', UV_MAP_COLOR, .false., a, error), 'Modellregel')
    call check(.not. registry%set('m.gltf', 'Glas', UV_MAP_COLOR, .false., uv_assignment(vertex=[vert, 0, 0, 0]), &
                                  error), '„kein Programm“ nimmt keine Eckpunktprogramme')
    call check(registry%set('m.gltf', 'Glas', UV_MAP_COLOR, .false., uv_assignment(), error), 'ausdrücklich keins')
    call registry%get('m.gltf', 'Stein', UV_MAP_COLOR, got, found)
    call check(found .and. got%fragment == frag .and. got%vertex(1) == vert, 'Modellregel gilt für jedes Material')
    call registry%get('m.gltf', 'Glas', UV_MAP_COLOR, got, found)
    call check(found .and. got%fragment == 0, 'Materialregel geht vor')
    call registry%get('m.gltf', 'Stein', UV_MAP_NORMAL, got, found)
    call check(.not. found, 'andere Karte ohne Regel')
    call registry%programs%remove(frag)
    call registry%programs%remove(vert)
    call check(registry%programs%resolve(frag) > 0 .and. registry%programs%resolve(vert) > 0, 'Regel hält Programme')
    call check(.not. registry%set('m.gltf', 'Stein', UV_MAP_COLOR, .false., uv_assignment(fragment=vert2), error) &
               .and. registry%rule_count() == 2, 'Fehler ändert nichts')
    call check(registry%set('m.gltf', '', UV_MAP_COLOR, .true., uv_assignment(), error), 'Rücknahme')
    call check(registry%programs%resolve(frag) == 0 .and. registry%programs%resolve(vert) == 0, &
               'letzter Halter gibt Programme frei')
    call check(registry%set('m.gltf', 'Glas', UV_MAP_COLOR, .true., uv_assignment(), error) .and. &
               registry%rule_count() == 0, 'Rücknahme der Materialregel')
    call check(registry%set('m.gltf', 'never', UV_MAP_COLOR, .true., uv_assignment(), error), 'Rücknahme ohne Regel')
    ! Höchstens vier verschiedene Fragmentprogramme je Teil, auch über Modell- und Materialregeln hinweg.
    code(:, 1) = ins(UV_OP_UV, 0, [integer ::], 0)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    do i = 1, 5
        frags(i) = registry%programs%publish(p, error)
    end do
    do i = 1, 4
        call check(registry%set('n.gltf', '', i - 1, .false., uv_assignment(fragment=frags(i)), error), 'vier Programme')
    end do
    call check(registry%set('n.gltf', '', 4, .false., uv_assignment(fragment=frags(1)), error), 'gleiches Programm zählt einmal')
    call check(.not. registry%set('n.gltf', 'Holz', 5, .false., uv_assignment(fragment=frags(5)), error) &
               .and. index(error, 'höchstens 4') > 0, 'fünftes verschiedenes Programm je Teil abgewiesen')
    call check(registry%set('n.gltf', 'Holz', 1, .false., uv_assignment(fragment=frags(5)), error), &
               'Materialregel ersetzt eines der vier')
    call check(.not. registry%set('n.gltf', '', 0, .false., uv_assignment(fragment=frags(5)), error), &
               'Modellregel ebenso begrenzt')
    call registry%destroy()
    call check(registry%programs%count() == 0 .and. registry%rule_count() == 0, 'Abbau des Caches')

    ! 10. Materialuhren: Grenzen, Fortschreiten ohne Kürzen, Rücksetzen.
    call check(clocks%set(15, 1.0e6_real64, -2.0_real64), 'Uhr 15')
    call check(.not. clocks%set(16, 0.0_real64, 0.0_real64) .and. .not. clocks%set(-1, 0.0_real64, 0.0_real64), &
               'Uhrnummer außerhalb 0..15')
    call check(.not. clocks%set(1, ieee_value(1.0_real64, ieee_quiet_nan), 0.0_real64), 'NaN abgewiesen')
    call check(.not. clocks%set(1, 0.0_real64, ieee_value(1.0_real64, ieee_positive_inf)), 'Unendlich abgewiesen')
    call check(.not. clocks%set(1, 1.0e39_real64, 0.0_real64), 'außerhalb Float32 abgewiesen')
    call check(clocks%value(1) == 0 .and. clocks%rate(1) == 0, 'Fehler ändert die Uhr nicht')
    call check(clocks%set(3, 0.75_real64, 0.5_real64), 'Uhr 3')
    call clocks%advance(1.0_real64)
    call clocks%advance(2.0_real64)
    call check(clocks%value(3) == 2.25_real64 .and. clocks%value(15) == 1.0e6_real64 - 6, 'ohne Kürzen')
    call clocks%reset()
    call check(all(clocks%value == 0) .and. all(clocks%rate == 0), 'Rücksetzen')

    ! 11. Vorrat als Vierer für den Shader, Stand, Vierer je Teil (describe), Grenze der Uhren je Teil.
    version = registry%programs%version()
    code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 3)
    code(:, 3) = ins(UV_OP_ADD, 2, [0, 1], 0)
    call make(UV_STAGE_FRAGMENT, 3, 0, 2)
    frag = registry%programs%publish(p, error)
    k(:, 1) = [0.5_c_float, -1.25_c_float, 3.0e-7_c_float, 2.0_c_float]
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 0)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 5)
    code(:, 3) = ins(UV_OP_CONST, 3, [0], 0)
    code(:, 4) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 5) = ins(UV_OP_ADD, 2, [2, 3], 0)
    call make(UV_STAGE_FRAGMENT, 5, 1, 2)
    frags(1) = registry%programs%publish(p, error)
    call check(registry%programs%version() == version + 2, 'Anlegen zählt den Stand weiter')
    call registry%programs%gpu_words(words)
    call check(size(words, 2) == MAX_UV_PROGRAMS + 8 + 1, 'Köpfe, acht Anweisungen, ein Konstantenvierer')
    i = registry%programs%resolve(frag); id = registry%programs%resolve(frags(1))
    call check(all(words(:, i) == [MAX_UV_PROGRAMS, 3, MAX_UV_PROGRAMS + 8, 2]) .and. &
               all(words(:, id) == [MAX_UV_PROGRAMS + 3, 5, MAX_UV_PROGRAMS + 8, 2]), 'Köpfe in Platzfolge')
    call check(all(words(:, MAX_UV_PROGRAMS + 4) == ins(UV_OP_COLOR, 0, [0], 0)), 'Anweisungen unverändert')
    call check(all(transfer(words(:, MAX_UV_PROGRAMS + 9), 1.0_c_float, 4) == k(:, 1)), 'Konstanten als Float32-Bits')
    call check(registry%set('d.gltf', '', 0, .false., uv_assignment(fragment=frag), error) .and. &
               registry%set('d.gltf', '', 2, .false., uv_assignment(fragment=frag), error) .and. &
               registry%set('d.gltf', '', 5, .false., uv_assignment(fragment=frags(1)), error), 'Regeln für d.gltf')
    call check(registry%has_programs('d.gltf') .and. .not. registry%has_programs('e.gltf'), 'has_programs')
    call registry%describe('d.gltf', 'Stein', descriptor, maps_found, inputs_found, error)
    call check(len(error) == 0 .and. all(descriptor(1:4) == [i, i, 65536 * id, 2**3 + 2**5]) .and. &
               all(descriptor(5:8) == 0), 'Vierer je Teil')
    call check(maps_found == 1 + 4 + 32 .and. inputs_found == UV_USES_UV1 + UV_USES_COLOR, 'Karten und Eingaben')
    call check(registry%set('d.gltf', 'Stein', 0, .false., uv_assignment(), error), 'Material sperrt Karte 0')
    call registry%describe('d.gltf', 'Stein', descriptor, maps_found, inputs_found, error)
    call check(descriptor(1) == 0 .and. descriptor(2) == i, 'Sperre im Vierer')
    ! Eckpunktprogramme je Teil. Die Liste gilt dem ganzen Teil, eine Karte liest daraus, was sie braucht.
    code(:, 1) = ins(UV_OP_UV, 0, [0], 2)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 7)
    code(:, 3) = ins(UV_OP_ADD, 0, [0, 1], 0)
    call make(UV_STAGE_VERTEX, 3, 0, 0)
    vert = registry%programs%publish(p, error)
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 0)
    call make(UV_STAGE_VERTEX, 1, 0, 0)
    vert2 = registry%programs%publish(p, error)
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 0)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    frags(2) = registry%programs%publish(p, error)
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 1)
    call make(UV_STAGE_FRAGMENT, 1, 0, 0)
    frags(5) = registry%programs%publish(p, error)
    call check(registry%set('v.gltf', '', 1, .false., uv_assignment(fragment=frags(2), vertex=[vert, vert2, 0, 0]), &
                            error), 'Regel mit zwei Eckpunktprogrammen, die Karte liest das erste')
    call registry%describe('v.gltf', '', descriptor, maps_found, inputs_found, error)
    call check(index(error, 'keiner Karte') > 0 .and. all(descriptor == 0), 'ungelesenes Eckpunktprogramm beim Laden')
    call check(registry%set('v.gltf', '', 5, .false., uv_assignment(fragment=frags(2), vertex=[vert, 0, 0, 0]), &
                            error), 'andere Liste auf einer anderen Karte: erst beim Laden geprüft')
    call registry%describe('v.gltf', '', descriptor, maps_found, inputs_found, error)
    call check(index(error, 'verschiedene') > 0, 'verschiedene Listen eines Teils beim Laden abgewiesen')
    call check(.not. registry%set('v.gltf', '', 5, .false., uv_assignment(fragment=frags(5), vertex=[vert, 0, 0, 0]), &
                                  error), 'vertex 1 ohne zweites Eckpunktprogramm')
    call check(registry%set('v.gltf', '', 5, .false., uv_assignment(fragment=frags(5), vertex=[vert, vert2, 0, 0]), &
                            error), 'gleiche Liste auf beiden Karten')
    call registry%describe('v.gltf', '', descriptor, maps_found, inputs_found, error)
    call check(len(error) == 0 .and. descriptor(5) == registry%programs%resolve(vert) .and. &
               descriptor(6) == registry%programs%resolve(vert2) .and. all(descriptor(7:8) == 0), &
               'Plätze der Eckpunktprogramme im Teil')
    call check(descriptor(4) == 2**7 .and. maps_found == 2 + 32, 'Uhr des Eckpunktprogramms in der Maske')
    call check(iand(inputs_found, UV_USES_UV2 + UV_USES_COLOR + UV_USES_VERTEX0 + UV_USES_VERTEX1) == &
               UV_USES_UV2 + UV_USES_COLOR + UV_USES_VERTEX0 + UV_USES_VERTEX1, 'Eingaben der Eckpunktprogramme zählen')
    ! Höchstens zwölf Uhren je Teil: 0..6 und 6..12 sind zusammen dreizehn.
    do i = 1, 7
        code(:, i) = ins(UV_OP_TIME, 0, [0], i - 1)
    end do
    call make(UV_STAGE_FRAGMENT, 7, 0, 0)
    frags(3) = registry%programs%publish(p, error)
    do i = 1, 7
        code(:, i) = ins(UV_OP_TIME, 0, [0], i + 5)
    end do
    call make(UV_STAGE_FRAGMENT, 7, 0, 0)
    frags(4) = registry%programs%publish(p, error)
    call check(registry%set('c.gltf', '', 0, .false., uv_assignment(fragment=frags(3)), error), 'sieben Uhren')
    call check(.not. registry%set('c.gltf', '', 1, .false., uv_assignment(fragment=frags(4)), error) &
               .and. index(error, '12 Materialuhren') > 0, 'dreizehn Uhren je Teil abgewiesen')
    version = registry%programs%version()
    call registry%programs%remove(frags(4))
    call check(registry%programs%version() == version + 1, 'Freigeben zählt den Stand weiter')
    call registry%destroy()

    ! 12. dot3 und cross in fester Folge, Eckpunktergebnis als ganzer Vierer, Fehler über alle vier Komponenten,
    ! view und normalize im Eckpunkt, Datenfluss durch das Kreuzprodukt.
    in%normal = f([0.4, -1.3, 2.0]); in%view = f([-3.0, 1.5, 4.0])
    code(:, 1) = ins(UV_OP_NORMAL, 0, [0], 0)
    code(:, 2) = ins(UV_OP_VIEW, 1, [0], 0)
    code(:, 3) = ins(UV_OP_DOT3, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_CROSS, 3, [0, 1], 0)
    code(:, 5) = ins(UV_OP_COMBINE, 4, [2, 3, 3, 3], sw([0, 0, 1, 2]))
    call make(UV_STAGE_VERTEX, 5, 0, 4)
    call check(p%inputs == UV_USES_NORMAL + UV_USES_VIEW, 'Eckpunkt liest Normale und Blick')
    call evaluate_uv32(p, in, u32, status, whole=w32)
    s32 = real(in%normal(1) * in%view(1), c_float)
    q32 = real(in%normal(2) * in%view(2), c_float)
    s32 = s32 + q32
    q32 = real(in%normal(3) * in%view(3), c_float)
    s32 = s32 + q32
    call check(status == UV_OK .and. w32(1) == s32, 'dot3 Float32 in der Folge ((x·a + y·b) + z·c)')
    call check(w32(2) == real(in%normal(2) * in%view(3), c_float) - real(in%normal(3) * in%view(2), c_float) .and. &
               w32(3) == real(in%normal(3) * in%view(1), c_float) - real(in%normal(1) * in%view(3), c_float) .and. &
               w32(4) == real(in%normal(1) * in%view(2), c_float) - real(in%normal(2) * in%view(1), c_float), &
               'cross Float32: beide Produkte gerundet, dann die Differenz')
    call evaluate_uv64(p, in, u64, status, whole=w64)
    call check(status == UV_OK .and. abs(w64(1) - dot_product(in%normal, in%view)) < 1.0e-12_real64 .and. &
               abs(w64(4) - (in%normal(1) * in%view(2) - in%normal(2) * in%view(1))) < 1.0e-12_real64, &
               'dot3 und cross in Double')
    call check(all(abs(w32 - real(w64, c_float)) <= 4 * spacing(abs(real(w64, c_float)))), 'Float32 nahe Double')
    ! Kein FMA im Dreierprodukt: dot3((x, 0, 0), (x, 0, 0)) − 1 mit x = 1 + 2⁻¹².
    in%uv(:, 0) = [1.0_real64 + 2.0_real64**(-12), 0.0_real64]
    k(:, 3) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_DOT3, 1, [0, 0], 0)
    code(:, 3) = ins(UV_OP_CONST, 2, [0], 2)
    code(:, 4) = ins(UV_OP_SUB, 1, [1, 2], 0)
    call make(UV_STAGE_FRAGMENT, 4, 3, 1)
    call evaluate_uv32(p, in, u32, status)
    call check(u32(1) == 2.0_c_float**(-11), 'dot3 ohne zusammengezogene Multiplikation und Addition')
    ! Eckpunkt: das ganze Register; ein Teilen durch eine je Eckpunkt entstehende Null in w scheitert dort ganz, im
    ! Fragment (nur xy) nicht.
    in%uv(:, 1) = f([0.5, 7.9])
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 0)
    code(:, 2) = ins(UV_OP_UV, 1, [0], 1)
    code(:, 3) = ins(UV_OP_SWIZZLE, 1, [1], sw([0, 1, 5, 1]))
    code(:, 4) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call make(UV_STAGE_VERTEX, 4, 0, 2)
    call evaluate_uv32(p, in, u32, status, whole=w32)
    call evaluate_uv64(p, in, u64, i, whole=w64)
    call check(status == UV_OK .and. i == UV_OK .and. w32(3) == real(in%color(3), c_float) .and. &
               w32(4) == real(in%color(4) / in%uv(2, 1), c_float), 'Eckpunkt: ganzer Vierer')
    in%uv(:, 1) = [0.5_real64, 0.0_real64]
    call evaluate_uv32(p, in, u32, status, whole=w32)
    call evaluate_uv64(p, in, u64, i, whole=w64)
    call check(status == UV_FAILED .and. i == UV_FAILED .and. all(w32 == 0) .and. all(w64 == 0) .and. all(u32 == 0), &
               'Eckpunkt: Fehler in y (und w) ergibt (0, 0, 0, 0)')
    code(:, 3) = ins(UV_OP_SWIZZLE, 1, [1], sw([0, 5, 5, 1]))
    call make(UV_STAGE_VERTEX, 4, 0, 2)
    call evaluate_uv32(p, in, u32, status, whole=w32)
    call check(status == UV_FAILED .and. all(w32 == 0), 'Eckpunkt: Fehler allein in w ergibt (0, 0, 0, 0)')
    call make(UV_STAGE_FRAGMENT, 4, 0, 2)
    call evaluate_uv32(p, in, u32, status, whole=w32)
    call check(status == UV_OK .and. u32(1) == real(in%color(1) / 0.5_real64, c_float), &
               'Fragment: Fehler allein in w erreicht das Ergebnis nicht')
    ! view und normalize im Eckpunkt, vertex 2 und 3 als ganze Vierer im Fragment.
    code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
    code(:, 2) = ins(UV_OP_NORMALIZE, 1, [0], 0)
    call make(UV_STAGE_VERTEX, 2, 0, 1)
    call evaluate_uv64(p, in, u64, status, whole=w64)
    call check(status == UV_OK .and. all(abs(w64(1:3) - in%view / norm2(in%view)) < 1.0e-12_real64) .and. &
               w64(4) == 0, 'Eckpunkt: normierter Blick')
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 2)
    code(:, 2) = ins(UV_OP_VERTEX, 1, [0], 3)
    code(:, 3) = ins(UV_OP_COMBINE, 2, [0, 0, 1, 1], sw([2, 3, 2, 3]))
    call make(UV_STAGE_FRAGMENT, 3, 0, 2)
    call check(p%inputs == UV_USES_VERTEX2 + UV_USES_VERTEX3, 'vertex 2 und 3 als Bits')
    call evaluate_uv32(p, in, u32, status)
    call check(status == UV_OK .and. u32(1) == real(in%vertex(3, 2), c_float) .and. &
               u32(2) == real(in%vertex(4, 2), c_float), 'vertex k liefert auch z und w')
    ! Datenfluss: cross einer festen Richtung mit sich selbst ist eine feste Nullrichtung.
    code(:, 1) = ins(UV_OP_CONST, 0, [0], 1)
    code(:, 2) = ins(UV_OP_CROSS, 1, [0, 0], 0)
    code(:, 3) = ins(UV_OP_NORMALIZE, 2, [1], 0)
    call refuse(UV_STAGE_VERTEX, 3, 3, 2, 'Nullrichtung')
    ! dot3 einer festen Null als Teiler: Nullperiode.
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_CONST, 1, [0], 2)
    code(:, 3) = ins(UV_OP_SUB, 1, [1, 1], 0)
    code(:, 4) = ins(UV_OP_DOT3, 1, [1, 1], 0)
    code(:, 5) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call refuse(UV_STAGE_FRAGMENT, 5, 3, 2, 'Nullperiode')

    call check_dependent()

    print '(a)', 'uv_programs_check: alle Prüfungen bestanden'
contains
    ! 13. Karte als Daten, sample an ihr, die Formeln der Parallaxe und der Vektorkarte, Basis, Regeln, Basis je Teil.
    subroutine check_dependent()
        type(uv_sample_map) :: map
        type(uv_dependent_map) :: dm, got_map
        real(real64) :: stored(4, 3, 2), rgba(4), expected(4), view(3), dir(3), basis(3, 3), uv_in(2), row(3, 2), n(3)
        real(c_float) :: frame(3, 3)
        logical :: bad
        integer :: i, j, fa, fb, fragment_basis
        do j = 1, 2
            do i = 1, 3
                stored(:, i, j) = [i / 10.0_real64, j / 10.0_real64, (i + j) / 20.0_real64, 1 - i / 10.0_real64]
            end do
        end do
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_REPEAT, UV_WRAP_CLAMP], .true., map, error)
        call check(len(error) == 0 .and. map%valid(), 'Karte als Daten angelegt')
        ! Nächster Nachbar an Texelmitten, Wiederholen in u, Rand in v; Double und Float32 gleich.
        do j = 1, 2
            do i = 1, 3
                uv_in = [(i - 0.5_real64) / 3 + 2, (j - 0.5_real64) / 2]
                call check(all(sample_map64(map, uv_in) == stored(:, i, j)) .and. &
                           all(sample_map32(map, uv_in) == real(real(stored(:, i, j), c_float), real64)), &
                           'nächster Nachbar an der Texelmitte, wiederholt')
            end do
        end do
        call check(all(sample_map64(map, [-0.1_real64, 7.0_real64]) == stored(:, 3, 2)) .and. &
                   all(sample_map64(map, [0.1_real64, -3.0_real64]) == stored(:, 1, 1)), 'wiederholen in u, Rand in v')
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_MIRROR, UV_WRAP_MIRROR], .true., map, error)
        call check(all(sample_map64(map, [1.1_real64, 0.25_real64]) == stored(:, 3, 1)) .and. &
                   all(sample_map64(map, [-0.1_real64, -0.25_real64]) == stored(:, 1, 1)) .and. &
                   all(sample_map64(map, [1.5_real64, 1.75_real64]) == stored(:, 2, 1)), 'spiegeln wie Vulkan')
        ! Linear: genau zwischen zwei Texelmitten das Mittel, an der Mitte der Texel selbst; Float32 nahe.
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_CLAMP, UV_WRAP_CLAMP], .false., map, error)
        rgba = sample_map64(map, [1.0_real64 / 3, 0.25_real64])
        call check(all(abs(rgba - (stored(:, 1, 1) + stored(:, 2, 1)) / 2) < 1.0e-12_real64), 'linear: Mittel zweier Texel')
        call check(all(abs(sample_map64(map, [0.5_real64, 0.75_real64]) - stored(:, 2, 2)) < 1.0e-12_real64), &
                   'linear an der Texelmitte')
        call check(all(abs(sample_map32(map, [0.4_real64, 0.6_real64]) - sample_map64(map, [0.4_real64, 0.6_real64])) &
                       < 1.0e-6_real64), 'linear Float32 nahe Double')
        ! Farbraum: Farbe dekodiert rgb nach sRGB, Alpha bleibt; Zahlen unverändert.
        call make_uv_sample_map(stored, UV_COLOR_SRGB, [UV_WRAP_REPEAT, UV_WRAP_REPEAT], .true., map, error)
        rgba = sample_map64(map, [0.5_real64, 0.25_real64])
        call check(all(abs(rgba(1:3) - uv_srgb_decode(stored(1:3, 2, 1))) < 1.0e-15_real64) .and. &
                   rgba(4) == stored(4, 2, 1), 'Farbe: rgb dekodiert, Alpha linear')
        call check(abs(uv_srgb_decode(0.5_real64) - 0.21404114048223255_real64) < 1.0e-12_real64 .and. &
                   abs(uv_srgb_decode(0.04_real64) - 0.04_real64 / 12.92_real64) < 1.0e-15_real64, 'sRGB-Kurve')
        stored(1, 1, 1) = 1.5_real64
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [1, 1], .true., map, error)
        call check(index(error, '0..1') > 0 .and. .not. map%valid(), 'Werte über 1 abgewiesen')
        stored(1, 1, 1) = 0.1_real64
        call make_uv_sample_map(stored, 2, [1, 1], .true., map, error)
        call check(index(error, 'Farbraum') > 0, 'unbekannter Farbraum abgewiesen')
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [1, 5], .true., map, error)
        call check(index(error, 'Rand') > 0, 'unbekannter Rand abgewiesen')

        ! sample an der Karte: Programm liest den Texel an UV1, Ergebnis seine xy; an einer nicht endlichen
        ! Koordinate das feste Fehlerergebnis.
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_REPEAT, UV_WRAP_REPEAT], .true., map, error)
        in%uv(:, 1) = f([0.8, 0.3])
        code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
        code(:, 2) = ins(UV_OP_SAMPLE, 1, [0], 0)
        call make(UV_STAGE_FRAGMENT, 2, 0, 1)
        call evaluate_uv64(p, in, u64, status, whole=w64, texels=map)
        call check(status == UV_OK .and. all(w64 == stored(:, 3, 1)), 'sample liest die Karte (Double)')
        call evaluate_uv32(p, in, u32, status, whole=w32, texels=map)
        call check(status == UV_OK .and. all(w32 == real(stored(:, 3, 1), c_float)), 'sample liest die Karte (Float32)')
        k(:, 4) = 1.0e30_c_float
        code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
        code(:, 2) = ins(UV_OP_CONST, 1, [0], 3)
        code(:, 3) = ins(UV_OP_MUL, 0, [0, 1], 0)
        code(:, 4) = ins(UV_OP_MUL, 0, [0, 1], 0)
        code(:, 5) = ins(UV_OP_SAMPLE, 2, [0], 0)
        code(:, 6) = ins(UV_OP_SWIZZLE, 3, [2], sw([3, 3, 4, 4]))
        call make(UV_STAGE_FRAGMENT, 6, 4, 3)
        call evaluate_uv32(p, in, u32, status, texels=map)
        call evaluate_uv64(p, in, u64, i, texels=map)
        call check(status == UV_FAILED .and. i == UV_OK, 'nicht endliche Koordinate: Fehler in Float32 (nur dort)')

        ! Parallaxe nachgebildet: Höhe aus Alpha an UV1, 2a − 1, Zeile −view mal Basis, normiert, xy mal zwei
        ! Stärken, zur UV0.
        k(:, 1) = 2.0_c_float; k(:, 2) = 1.0_c_float
        k(:, 3) = [-1.0_c_float, -1.0_c_float, -1.0_c_float, 0.0_c_float]
        k(:, 4) = [0.08_c_float, -0.05_c_float, 0.0_c_float, 0.0_c_float]
        code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
        code(:, 2) = ins(UV_OP_UV, 1, [0], 1)
        code(:, 3) = ins(UV_OP_SAMPLE, 1, [1], 0)
        code(:, 4) = ins(UV_OP_SWIZZLE, 1, [1], sw([3, 3, 3, 3]))
        code(:, 5) = ins(UV_OP_CONST, 2, [0], 0)
        code(:, 6) = ins(UV_OP_MUL, 1, [1, 2], 0)
        code(:, 7) = ins(UV_OP_CONST, 2, [0], 1)
        code(:, 8) = ins(UV_OP_SUB, 1, [1, 2], 0)
        code(:, 9) = ins(UV_OP_VIEW, 3, [0], 0)
        code(:, 10) = ins(UV_OP_CONST, 4, [0], 2)
        code(:, 11) = ins(UV_OP_MUL, 3, [3, 4], 0)
        code(:, 12) = ins(UV_OP_BASIS, 3, [3], 0)
        code(:, 13) = ins(UV_OP_NORMALIZE, 3, [3], 0)
        code(:, 14) = ins(UV_OP_MUL, 3, [3, 1], 0)
        code(:, 15) = ins(UV_OP_CONST, 4, [0], 3)
        code(:, 16) = ins(UV_OP_MUL, 3, [3, 4], 0)
        code(:, 17) = ins(UV_OP_ADD, 5, [0, 3], 0)
        call make(UV_STAGE_FRAGMENT, 17, 4, 5)
        call check(p%inputs == UV_USES_UV0 + UV_USES_UV1 + UV_USES_SAMPLE + UV_USES_VIEW + UV_USES_BASIS, &
                   'Parallaxe: Eingaben')
        in%view = f([0.6, -1.4, 3.0])
        in%basis = reshape(f([0.9, 0.3, 0.1, -0.2, 0.8, 0.4, 0.1, -0.1, 1.0]), [3, 3])
        call evaluate_uv64(p, in, u64, status, texels=map)
        view = -in%view
        dir = [dot_product(view, in%basis(:, 1)), dot_product(view, in%basis(:, 2)), dot_product(view, in%basis(:, 3))]
        dir = dir / norm2(dir)
        expected(1:2) = in%uv(:, 0) + dir(1:2) * (2 * stored(4, 3, 1) - 1) * real(k(1:2, 4), real64)
        call check(status == UV_OK .and. all(abs(u64 - expected(1:2)) < 1.0e-12_real64), 'Parallaxe: Formel in Double')
        call evaluate_uv32(p, in, u32, status, texels=map)
        call check(status == UV_OK .and. all(abs(u32 - real(expected(1:2), c_float)) < 1.0e-6), 'Parallaxe: Float32 nahe')
        ! Ohne Z-Division: Blick fast entlang der Fläche ändert nur die Richtung, nicht ihre Länge.
        in%view = f([30.0, -0.5, 0.01])
        call evaluate_uv64(p, in, u64, status, texels=map)
        call check(status == UV_OK .and. all(abs(u64 - in%uv(:, 0)) <= 0.0801_real64), 'Parallaxe: seitlich ohne Z-Division')
        ! Alpha 1 (2a − 1 = 1, stored(4, 1, :) = 0,9 → 0,8) gegen Alpha 0 (Versatz entgegengesetzt): eigene Karte.
        stored(4, :, :) = 0
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_REPEAT, UV_WRAP_REPEAT], .true., map, error)
        call evaluate_uv64(p, in, w64(1:2), status, texels=map)
        stored(4, :, :) = 1
        call make_uv_sample_map(stored, UV_COLOR_NUMERIC, [UV_WRAP_REPEAT, UV_WRAP_REPEAT], .true., map, error)
        call evaluate_uv64(p, in, u64, status, texels=map)
        call check(all(abs((u64 - in%uv(:, 0)) + (w64(1:2) - in%uv(:, 0))) < 1.0e-12_real64), &
                   'Parallaxe: Alpha 0 und 1 versetzen gegengleich')

        ! Vektorkarte nachgebildet: Vektortexel 2·RGB − 1, zwei Dreierzeilen (vertex 0 und 1) per dot3, (u, v) ohne
        ! Normieren.
        k(:, 1) = 2.0_c_float; k(:, 2) = 1.0_c_float
        code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
        code(:, 2) = ins(UV_OP_SAMPLE, 1, [0], 0)
        code(:, 3) = ins(UV_OP_CONST, 2, [0], 0)
        code(:, 4) = ins(UV_OP_MUL, 1, [1, 2], 0)
        code(:, 5) = ins(UV_OP_CONST, 2, [0], 1)
        code(:, 6) = ins(UV_OP_SUB, 1, [1, 2], 0)
        code(:, 7) = ins(UV_OP_VERTEX, 3, [0], 0)
        code(:, 8) = ins(UV_OP_VERTEX, 4, [0], 1)
        code(:, 9) = ins(UV_OP_DOT3, 3, [1, 3], 0)
        code(:, 10) = ins(UV_OP_DOT3, 4, [1, 4], 0)
        code(:, 11) = ins(UV_OP_COMBINE, 5, [3, 4, 3, 4], sw([0, 0, 0, 0]))
        call make(UV_STAGE_FRAGMENT, 11, 2, 5)
        in%uv(:, 0) = f([0.4, 0.7])
        in%vertex(:, 0) = f([3.0, -0.5, 0.25, 0.0]); in%vertex(:, 1) = f([0.125, 2.0, -4.0, 9.0])
        call evaluate_uv64(p, in, u64, status, texels=map)
        n = 2 * stored(1:3, 2, 2) - 1
        row(:, 1) = in%vertex(1:3, 0); row(:, 2) = in%vertex(1:3, 1)
        call check(status == UV_OK .and. abs(u64(1) - dot_product(n, row(:, 1))) < 1.0e-12_real64 .and. &
                   abs(u64(2) - dot_product(n, row(:, 2))) < 1.0e-12_real64, 'Vektorkarte: UV aus zwei Dreierprodukten')
        call evaluate_uv32(p, in, u32, status, texels=map)
        call check(status == UV_OK .and. all(abs(u32 - real(u64, c_float)) < 1.0e-5), 'Vektorkarte: Float32 nahe Double')

        ! Basis aus Normale und Tangente (uv_frame32): native ohne Orthogonalisieren, engine wie die Normalenkarte.
        call uv_frame32(UV_FRAME_NATIVE, [0.0_c_float, 0.0_c_float, 3.0_c_float], &
                        [2.0_c_float, 0.0_c_float, 0.0_c_float, -1.0_c_float], .false., frame, bad)
        call check(.not. bad .and. all(frame(:, 1) == [1, 0, 0]) .and. all(frame(:, 2) == [0, -1, 0]) .and. &
                   all(frame(:, 3) == [0, 0, 1]), 'native: T, B = (N × T) · w, N')
        call uv_frame32(UV_FRAME_NATIVE, [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                        [1.0_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float], .false., frame, bad)
        basis = real(frame, real64)
        call check(.not. bad .and. abs(basis(3, 1) - sqrt(0.5_real64)) < 1.0e-6_real64 .and. &
                   abs(basis(2, 2) - sqrt(0.5_real64)) < 1.0e-6_real64, 'native: nicht orthogonale T bleibt schräg')
        call uv_frame32(UV_FRAME_ENGINE, [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                        [1.0_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float], .false., frame, bad)
        call check(.not. bad .and. all(frame(:, 1) == [1, 0, 0]) .and. all(frame(:, 2) == [0, 1, 0]), &
                   'engine: T gegen N orthogonalisiert')
        call uv_frame32(UV_FRAME_ENGINE, [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                        [1.0_c_float, 0.0_c_float, 0.0_c_float, 0.3_c_float], .false., frame, bad)
        call check(bad, 'engine ohne interpoliertes w: |w| ≤ 0,5 ungültig')
        call uv_frame32(UV_FRAME_ENGINE, [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                        [1.0_c_float, 0.0_c_float, 0.0_c_float, 0.3_c_float], .true., frame, bad)
        call check(.not. bad .and. abs(frame(2, 2) - 0.3_c_float) < 1.0e-7, 'engine mit interpoliertem w: B mal interpoliertem w')
        call uv_frame32(UV_FRAME_NATIVE, [0.0_c_float, 0.0_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, &
                        0.0_c_float, 1.0_c_float], .false., frame, bad)
        call check(bad .and. all(frame == 0), 'Nulltangente ungültig')
        call uv_frame32(UV_FRAME_ENGINE, [0.0_c_float, 0.0_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, &
                        2.0_c_float, 1.0_c_float], .true., frame, bad)
        call check(bad, 'engine: Tangente entlang der Normale ungültig')

        ! Regeln der Abhängigkeitskarte: Material vor Modell, ausdrücklich keine, Rücknahme, Farbraum Pflicht.
        dm%image = 'height.png'; dm%color_space = 7
        call check(.not. registry%set_dependent('a.gltf', '', .false., dm, error) .and. index(error, 'Farbraum') > 0, &
                   'Abhängigkeitskarte ohne gültigen Farbraum abgewiesen')
        dm%color_space = UV_COLOR_SRGB; dm%wrap = [UV_WRAP_CLAMP, UV_WRAP_MIRROR]; dm%nearest = .true.
        call check(registry%set_dependent('a.gltf', '', .false., dm, error), 'Modellregel')
        dm%image = 'stein.png'; dm%color_space = UV_COLOR_NUMERIC
        call check(registry%set_dependent('a.gltf', 'Stein', .false., dm, error), 'Materialregel')
        call registry%get_dependent('a.gltf', 'Stein', got_map, found)
        call check(found .and. got_map%image == 'stein.png' .and. got_map%color_space == UV_COLOR_NUMERIC, &
                   'Material vor Modell')
        call registry%get_dependent('a.gltf', 'Holz', got_map, found)
        call check(found .and. got_map%image == 'height.png' .and. got_map%nearest .and. &
                   all(got_map%wrap == [UV_WRAP_CLAMP, UV_WRAP_MIRROR]), 'Modellregel für andere Materialien')
        dm%image = ''
        call check(registry%set_dependent('a.gltf', 'Stein', .false., dm, error), 'ausdrücklich keine Karte')
        call registry%get_dependent('a.gltf', 'Stein', got_map, found)
        call check(found .and. len(got_map%image) == 0, 'Sperre gilt dem Material')
        call check(registry%set_dependent('a.gltf', 'Stein', .true., dm, error) .and. registry%dependent_count() == 1, &
                   'Rücknahme')
        call registry%get_dependent('b.gltf', '', got_map, found)
        call check(.not. found, 'ohne Regel keine Karte')

        ! Basis je Teil im Vierer (Bit 20): eine Karte mit basis native, eine zweite Karte mit engine wird abgewiesen;
        ! sample braucht im Vierer nichts (die Karte prüft der Ladeweg).
        code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
        code(:, 2) = ins(UV_OP_BASIS, 1, [0], 0)
        call make(UV_STAGE_FRAGMENT, 2, 0, 1)
        fragment_basis = registry%programs%publish(p, error)
        code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
        code(:, 2) = ins(UV_OP_SAMPLE, 1, [0], 0)
        call make(UV_STAGE_FRAGMENT, 2, 0, 1)
        fa = registry%programs%publish(p, error)
        call check(registry%set('w.gltf', '', 0, .false., uv_assignment(fragment=fragment_basis, &
                                basis=UV_BASIS_NATIVE), error) .and. &
                   registry%set('w.gltf', '', 1, .false., uv_assignment(fragment=fa), error), 'Regeln mit basis und sample')
        call registry%describe('w.gltf', '', descriptor, maps_found, inputs_found, error)
        call check(len(error) == 0 .and. descriptor(4) == 2**UV_BASIS_SHIFT * UV_BASIS_NATIVE .and. &
                   iand(inputs_found, UV_USES_SAMPLE + UV_USES_BASIS) == UV_USES_SAMPLE + UV_USES_BASIS, &
                   'sample und basis beim Laden angenommen, Basis im Vierer')
        call check(registry%set('w.gltf', '', 2, .false., uv_assignment(fragment=fragment_basis, &
                                basis=UV_BASIS_ENGINE), error), 'zweite Karte mit anderer Basis: erst beim Laden geprüft')
        call registry%describe('w.gltf', '', descriptor, maps_found, inputs_found, error)
        call check(index(error, 'verschiedene Basen') > 0 .and. all(descriptor == 0), 'verschiedene Basen abgewiesen')
        fb = registry%programs%resolve(fa)
        call check(fb > 0, 'Programm mit sample im Vorrat')
        call registry%destroy()
    end subroutine check_dependent

    function f(values) result(exact)
        real, intent(in) :: values(:)
        real(real64) :: exact(size(values))
        exact = real(real(values, c_float), real64)
    end function
    ! Eine Anweisung: Quellen zur Basis 8 gepackt.
    function ins(operation, target, sources, parameter) result(word)
        integer, intent(in) :: operation, target, sources(:), parameter
        integer(c_int32_t) :: word(4)
        integer :: j, packed
        packed = 0
        do j = size(sources), 1, -1
            packed = packed * 8 + sources(j)
        end do
        word = int([operation, target, packed, parameter], c_int32_t)
    end function
    integer function sw(selectors) result(packed)
        integer, intent(in) :: selectors(4)
        integer :: j
        packed = 0
        do j = 4, 1, -1
            packed = packed * 8 + selectors(j)
        end do
    end function
    subroutine make(stage, n, m, result)
        integer, intent(in) :: stage, n, m, result
        call make_uv_program(stage, code(:, 1:n), k(:, 1:m), result, p, error)
        if (len(error) > 0) print '(a)', error
        call check(len(error) == 0 .and. p%valid(), 'Programm angenommen')
    end subroutine
    subroutine refuse(stage, n, m, result, reason)
        integer, intent(in) :: stage, n, m, result
        character(len=*), intent(in) :: reason
        call make_uv_program(stage, code(:, 1:n), k(:, 1:m), result, p, error)
        if (index(error, reason) == 0) print '(4a)', 'erwartet: ', reason, ', erhalten: ', error
        call check(index(error, reason) > 0 .and. .not. p%valid(), 'Prüfer weist ab')
    end subroutine
    subroutine both()
        integer :: s32
        call evaluate_uv32(p, in, u32, s32)
        call evaluate_uv64(p, in, u64, status)
        call check(s32 == status, 'Double und Float32 gleicher Status')
    end subroutine
    function probe(map, uv) result(rgba)
        integer, intent(in) :: map
        real(real64), intent(in) :: uv(2)
        real(real64) :: rgba(4)
        rgba = [uv(1), uv(2), 0.25_real64, 2 * uv(1)]
        if (map /= 0) rgba = -1
    end function
    subroutine check(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if (condition) return
        print '(2a)', 'FEHLER: ', message
        error stop 1
    end subroutine
end program uv_programs_check
