! Area: materials
! UV-Programme auf einer echten Grafikkarte: derselbe Interpreter wie in mesh.frag (shaders/uv_program.glsl, hier über
! den Prüfkern uv_program_probe.comp) gegen das CPU-Orakel evaluate_uv32 über einige tausend Eingabesätze und alle
! Operationsklassen. Toleranzen: add/sub/mul/floor/frac/abs/swizzle/combine/basis und alle Eingaben exakt, div höchstens
! 3 ULP, normalize höchstens 4 ULP, sin/cos absolut höchstens 1e-3 für |x| <= 64; das feste Fehlerergebnis (Teilen durch
! null, Nullrichtung, nicht endlich) in jedem Satz gleich. Ein FMA-empfindlicher Fall (x·x − 1 bei x = 1 + 2⁻¹²) belegt,
! dass precise wirkt. Dazu jedes Programm spezialisiert (uv_program_probe_special.comp, Werte aus uv_specialization):
! Bit für Bit gleich dem Interpreter. Eckpunktprogramme (view, normalize, dot3, cross, volle Vierer, Fehler über alle
! vier Komponenten), Fragmentprogramme mit vier vollen Eckpunktergebnissen und der Strom der Eckpunktprogramme
! (uv_program_probe_vertex.comp). `sample` an einer echten Textur gegen die Karte als Daten (uv_program_maps): nächster
! Nachbar an sicheren Stellen im Texel exakt, mit allen Rändern, Zahlen und sRGB, linear in einer Toleranz; Vektortexel
! und Höhenversatz; die Basis aus Normale und Tangente (uv_program_frame gegen uv_frame32). Braucht Vulkan.
program uv_program_gpu_check
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_int8_t, c_int32_t, c_loc, c_ptr, &
                                           c_sizeof
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: compute
    use :: uv_programs
    use :: uv_program_maps
    use :: textures, only: texture_cache
    use :: uv_specialization
    use :: spirv_patch, only: set_spec_constants
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_init, only: SDL_INIT_VIDEO, sdl_init, sdl_quit
    use :: sdl3_stdinc, only: f_c_str
    implicit none

    integer, parameter :: CASES = 4096, GROUP = 64
    ! Vierer je Eingabesatz und je Ergebnis (Satz, Programm) im Prüfkern.
    integer, parameter :: CASE_FLOATS = 44, RESULT_FLOATS = 8
    ! Toleranzklassen je Programm.
    ! SAMPLED: gegen das Orakel nur in check_samples an Stellen, die in jedem Texel sicher liegen; im Hauptlauf mit
    ! zufälligen Koordinaten nur spezialisiert gegen Interpreter.
    integer, parameter :: EXACT = 0, DIVIDE = 1, TRIG = 2, NORMED = 3, SAMPLED = 4
    integer, parameter :: MAX_PROGRAMS = 20
    ! Abhängigkeitskarte des Prüfkerns: Breite und Höhe (nicht quadratisch).
    integer, parameter :: MAP_W = 8, MAP_H = 4

    type, bind(C) :: probe_uniforms
        integer(c_int32_t) :: counts(4)
        real(c_float) :: clocks(16)
        ! Die Wörter 1..12 des Teils (Probe.parts); spezialisiert liest der Kern dort den Platz zur Auswahl.
        integer(c_int32_t) :: parts(12)
    end type probe_uniforms

    type(uv_program_pool) :: pool
    type(uv_program) :: programs(MAX_PROGRAMS)
    integer :: classes(MAX_PROGRAMS), stages(MAX_PROGRAMS), program_count
    character(len=40) :: names(MAX_PROGRAMS)
    type(uv_inputs) :: given(CASES)
    real(c_float), allocatable :: case_values(:), word_values(:), results(:)
    integer(c_int32_t), allocatable :: words(:, :)
    integer(c_int32_t) :: code(4, 24)
    real(c_float) :: constants(4, 4)
    type(probe_uniforms), target :: probe
    type(compute_kernel) :: kernel
    type(compute_bindings) :: bound
    type(c_ptr) :: device, program_buffer, case_buffer, result_buffer, commands
    logical(c_bool) :: done
    logical :: ok
    integer :: failures, i, p, status, at, worst_ulp(MAX_PROGRAMS), failed_cases(MAX_PROGRAMS), gpu_failed, reach
    real(c_float) :: cpu(4), gpu(4), cpu_uv(2), worst_abs(MAX_PROGRAMS)
    real(real64) :: clocks(0:UV_CLOCKS - 1)
    integer(int64) :: seed
    ! Programme mit sample (Nummern in programs), Textur, Bytes und Sampler.
    integer :: p_texel, p_w9, p_w13, p_wild
    type(texture_cache) :: texture_files
    integer(c_int8_t) :: map_bytes(4, MAP_W, MAP_H)
    type(c_ptr) :: numeric_map, color_map, map_sampler
    integer :: values4(4)

    failures = 0
    program_count = 0
    seed = 20261019_int64
    worst_abs = 0
    clocks = [0.0_real64, 1.25_real64, -3.5_real64, 1234.5678_real64, 0.1_real64, -0.75_real64, 64.0_real64, &
              2.0_real64**(-12), 7.0_real64, -1000.25_real64, 0.5_real64, 3.0_real64, -0.0_real64, 9.75_real64, &
              -12.5_real64, 1.0e-3_real64]

    ! --- Programme, je eine Toleranzklasse ---
    ! Arithmetik in fester Folge: (uv0 · uv1 + color − normal) · dasselbe.
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_UV, 1, [0], 1)
    code(:, 3) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_COLOR, 3, [0], 0)
    code(:, 5) = ins(UV_OP_ADD, 4, [2, 3], 0)
    code(:, 6) = ins(UV_OP_NORMAL, 5, [0], 0)
    code(:, 7) = ins(UV_OP_SUB, 6, [4, 5], 0)
    code(:, 8) = ins(UV_OP_MUL, 7, [6, 6], 0)
    call add('Produkt, Summe, Differenz', EXACT, 8, 0, 7)
    ! FMA-empfindlich: x·x − 1.
    constants(:, 1) = 1.0_c_float
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_MUL, 1, [0, 0], 0)
    code(:, 3) = ins(UV_OP_CONST, 2, [0], 0)
    code(:, 4) = ins(UV_OP_SUB, 3, [1, 2], 0)
    call add('x·x − 1 ohne FMA', EXACT, 4, 1, 3)
    ! Teilen (Nenner aus der Farbe, manchmal null).
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_COLOR, 1, [0], 0)
    code(:, 3) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call add('Teilen', DIVIDE, 3, 0, 2)
    ! Teilen durch null in x, z, w, das Ergebnis liest nur y: Es bleibt gültig.
    code(:, 4) = ins(UV_OP_SWIZZLE, 3, [2], sel([1, 1, 4, 5]))
    call add('Teilen, Fehler außerhalb des Ergebnisses', DIVIDE, 4, 0, 3)
    ! Zeit, frac, floor, abs und die Dreieckswelle abs(frac(x · f) − 0,5) · a.
    constants(:, 1) = [0.5_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float]
    constants(:, 2) = [3.0_c_float, -1.75_c_float, 0.0_c_float, 0.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 3)
    code(:, 3) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_FRAC, 3, [2], 0)
    code(:, 5) = ins(UV_OP_CONST, 4, [0], 0)
    code(:, 6) = ins(UV_OP_SUB, 5, [3, 4], 0)
    code(:, 7) = ins(UV_OP_ABS, 6, [5], 0)
    code(:, 8) = ins(UV_OP_CONST, 7, [0], 1)
    code(:, 9) = ins(UV_OP_MUL, 6, [6, 7], 0)
    code(:, 10) = ins(UV_OP_FLOOR, 7, [2], 0)
    code(:, 11) = ins(UV_OP_COMBINE, 5, [6, 7, 6, 7], sel([0, 1, 2, 3]))
    call add('Zeit, frac, floor, abs, Welle', EXACT, 11, 2, 5)
    ! Kanalwahl und Zusammensetzen mit festen 0/1.
    code(:, 1) = ins(UV_OP_COLOR, 0, [0], 0)
    code(:, 2) = ins(UV_OP_NORMAL, 1, [0], 0)
    code(:, 3) = ins(UV_OP_SWIZZLE, 2, [0], sel([3, 2, 4, 5]))
    code(:, 4) = ins(UV_OP_COMBINE, 3, [1, 0, 2, 1], sel([0, 1, 2, 1]))
    code(:, 5) = ins(UV_OP_ADD, 4, [2, 3], 0)
    call add('Kanalwahl, Zusammensetzen', EXACT, 5, 0, 4)
    ! Winkelfunktionen, Argument höchstens 40.
    constants(:, 1) = 10.0_c_float
    code(:, 1) = ins(UV_OP_UV, 0, [0], 2)
    code(:, 2) = ins(UV_OP_CONST, 1, [0], 0)
    code(:, 3) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_SIN, 3, [2], 0)
    code(:, 5) = ins(UV_OP_COS, 4, [2], 0)
    code(:, 6) = ins(UV_OP_COMBINE, 5, [3, 4, 3, 4], sel([0, 1, 2, 3]))
    call add('sin, cos', TRIG, 6, 1, 5)
    ! Normieren (Nullrichtung ergibt das Fehlerergebnis).
    code(:, 1) = ins(UV_OP_NORMAL, 0, [0], 0)
    code(:, 2) = ins(UV_OP_NORMALIZE, 1, [0], 0)
    call add('normalize', NORMED, 2, 0, 1)
    ! Blickvektor als Zeile mal Basis.
    code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
    code(:, 2) = ins(UV_OP_BASIS, 1, [0], 0)
    call add('view, basis', EXACT, 2, 0, 1)
    ! Eingaben: Uhren, Eckpunktergebnisse, dritter Satz Texturkoordinaten, Konstante.
    constants(:, 1) = [0.3_c_float, -7.9_c_float, 1.0e-3_c_float, 4.0_c_float]
    code(:, 1) = ins(UV_OP_TIME, 0, [0], 0)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 15)
    code(:, 3) = ins(UV_OP_VERTEX, 2, [0], 0)
    code(:, 4) = ins(UV_OP_VERTEX, 3, [0], 1)
    code(:, 5) = ins(UV_OP_UV, 4, [0], 2)
    code(:, 6) = ins(UV_OP_CONST, 5, [0], 0)
    code(:, 7) = ins(UV_OP_COMBINE, 6, [0, 1, 2, 3], sel([0, 1, 0, 1]))
    code(:, 8) = ins(UV_OP_COMBINE, 7, [4, 5, 6, 6], sel([1, 1, 2, 3]))
    code(:, 9) = ins(UV_OP_ADD, 0, [6, 7], 0)
    call add('Uhren, Eckpunkt, UV2, Konstante', EXACT, 9, 1, 0)
    ! Überlauf ohne Teilen: nicht endlich ergibt das Fehlerergebnis.
    constants(:, 1) = 1.0e30_c_float
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_CONST, 1, [0], 0)
    code(:, 3) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_MUL, 3, [2, 1], 0)
    call add('Überlauf', EXACT, 4, 1, 3)
    ! Eckpunktprogramme (ganzer Vierer, Fehler über alle vier Komponenten). Blick, Kreuz- und Dreierprodukt.
    code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
    code(:, 2) = ins(UV_OP_NORMAL, 1, [0], 0)
    code(:, 3) = ins(UV_OP_CROSS, 2, [1, 0], 0)
    code(:, 4) = ins(UV_OP_DOT3, 3, [0, 1], 0)
    code(:, 5) = ins(UV_OP_COMBINE, 4, [2, 2, 2, 3], sel([0, 1, 2, 3]))
    call add('Eckpunkt: view, cross, dot3', EXACT, 5, 0, 4, UV_STAGE_VERTEX)
    ! Normieren des Blicks im Eckpunkt.
    code(:, 1) = ins(UV_OP_VIEW, 0, [0], 0)
    code(:, 2) = ins(UV_OP_NORMALIZE, 1, [0], 0)
    call add('Eckpunkt: normalize', NORMED, 2, 0, 1, UV_STAGE_VERTEX)
    ! Atlas: Phase aus Uhr durch Periode (Zweierpotenz, damit Teilen exakt bleibt und floor/frac vergleichbar), Zelle
    ! aus floor, Rest aus frac, gedruckter Drittel-Kehrwert.
    constants(:, 1) = [0.5_c_float, 0.5_c_float, 1.0_c_float, 1.0_c_float]
    constants(:, 2) = [0.25_c_float, 0.333333343_c_float, 1.0_c_float, 1.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_TIME, 1, [0], 9)
    code(:, 3) = ins(UV_OP_CONST, 2, [0], 0)
    code(:, 4) = ins(UV_OP_DIV, 3, [1, 2], 0)
    code(:, 5) = ins(UV_OP_FLOOR, 4, [3], 0)
    code(:, 6) = ins(UV_OP_FRAC, 5, [3], 0)
    code(:, 7) = ins(UV_OP_CONST, 6, [0], 1)
    code(:, 8) = ins(UV_OP_MUL, 7, [4, 6], 0)
    code(:, 9) = ins(UV_OP_ADD, 0, [0, 7], 0)
    code(:, 10) = ins(UV_OP_COMBINE, 1, [0, 0, 5, 4], sel([0, 1, 2, 3]))
    call add('Eckpunkt: Atlas', EXACT, 10, 2, 1, UV_STAGE_VERTEX)
    ! Teilen im Eckpunkt: eine Null in irgendeiner Komponente ergibt (0, 0, 0, 0).
    code(:, 1) = ins(UV_OP_UV, 0, [0], 1)
    code(:, 2) = ins(UV_OP_COLOR, 1, [0], 0)
    code(:, 3) = ins(UV_OP_DIV, 2, [0, 1], 0)
    call add('Eckpunkt: Teilen', DIVIDE, 3, 0, 2, UV_STAGE_VERTEX)
    ! Fragment: alle vier Eckpunktergebnisse als volle Vierer.
    code(:, 1) = ins(UV_OP_VERTEX, 0, [0], 2)
    code(:, 2) = ins(UV_OP_VERTEX, 1, [0], 3)
    code(:, 3) = ins(UV_OP_VERTEX, 2, [0], 0)
    code(:, 4) = ins(UV_OP_VERTEX, 3, [0], 1)
    code(:, 5) = ins(UV_OP_COMBINE, 4, [0, 1, 2, 3], sel([2, 3, 3, 2]))
    code(:, 6) = ins(UV_OP_ADD, 5, [4, 0], 0)
    call add('Fragment: vertex 0..3 ganz', EXACT, 6, 0, 5)
    ! Abhängige Abtastung. Der Texel an UV0 als ganzer Vierer (das Ergebnis liest whole).
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_SAMPLE, 1, [0], 0)
    call add('sample: Texel an UV0', SAMPLED, 2, 0, 1)
    p_texel = program_count
    ! Vektortexel 2·RGB − 1, zwei Dreierzeilen (vertex 0, 1) per dot3, (u, v) ohne Normieren und Begrenzen.
    constants(:, 1) = 2.0_c_float; constants(:, 2) = 1.0_c_float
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
    code(:, 11) = ins(UV_OP_COMBINE, 5, [3, 4, 3, 4], sel([0, 0, 0, 0]))
    call add('Vektortexel, dot3, dot3', SAMPLED, 11, 2, 5)
    p_w9 = program_count
    ! Höhenversatz: Höhe aus Alpha an UV1, 2a − 1, −view mal Basis, normiert, xy mal zwei Stärken, zur UV0.
    constants(:, 1) = 2.0_c_float; constants(:, 2) = 1.0_c_float
    constants(:, 3) = [-1.0_c_float, -1.0_c_float, -1.0_c_float, 0.0_c_float]
    constants(:, 4) = [0.08_c_float, -0.05_c_float, 0.0_c_float, 0.0_c_float]
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_UV, 1, [0], 1)
    code(:, 3) = ins(UV_OP_SAMPLE, 1, [1], 0)
    code(:, 4) = ins(UV_OP_SWIZZLE, 1, [1], sel([3, 3, 3, 3]))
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
    call add('Höhenversatz: Alpha, Basis, normalize', SAMPLED, 17, 4, 5)
    p_w13 = program_count
    ! Abtasten an einer nicht endlichen Koordinate: festes Fehlerergebnis (im Hauptlauf null mal groß nicht).
    constants(:, 1) = 1.0e30_c_float
    code(:, 1) = ins(UV_OP_UV, 0, [0], 0)
    code(:, 2) = ins(UV_OP_CONST, 1, [0], 0)
    code(:, 3) = ins(UV_OP_MUL, 2, [0, 1], 0)
    code(:, 4) = ins(UV_OP_MUL, 2, [2, 1], 0)
    code(:, 5) = ins(UV_OP_SAMPLE, 3, [2], 0)
    call add('sample: nicht endliche Koordinate', SAMPLED, 5, 1, 3)
    p_wild = program_count
    if (failures > 0) call give_up('Programme nicht angelegt')

    ! --- Eingabesätze: fest gewürfelt, als Float32 darstellbar, ohne denormalisierte Werte ---
    do i = 1, CASES
        given(i)%uv(:, 0) = [number(-4.0, 4.0), number(-4.0, 4.0)]
        given(i)%uv(:, 1) = [number(-4.0, 4.0), number(-4.0, 4.0)]
        given(i)%uv(:, 2) = [number(-4.0, 4.0), number(-4.0, 4.0)]
        given(i)%color = [number(-2.0, 4.0), number(-2.0, 4.0), number(-2.0, 4.0), number(-2.0, 4.0)]
        given(i)%normal = [number(-3.0, 3.0), number(-3.0, 3.0), number(-3.0, 3.0)]
        given(i)%view = [number(-50.0, 50.0), number(-50.0, 50.0), number(-50.0, 50.0)]
        do p = 0, UV_VERTEX_RESULTS - 1
            given(i)%vertex(:, p) = [number(-2.0, 2.0), number(-2.0, 2.0), number(-2.0, 2.0), number(-2.0, 2.0)]
        end do
        do p = 1, 3
            given(i)%basis(:, p) = [number(-1.5, 1.5), number(-1.5, 1.5), number(-1.5, 1.5)]
        end do
        given(i)%clocks = real(real(clocks, c_float), real64)
        ! Jeder siebte Satz mit Nullen in der Farbe (Teilen) und jeder elfte mit Nullnormale.
        if (mod(i, 7) == 0) given(i)%color = [0.0_real64, 1.0_real64, 0.0_real64, -0.0_real64]
        if (mod(i, 11) == 0) given(i)%normal = 0.0_real64
    end do
    ! Feste Fälle: FMA-empfindlich, negative frac, null mal Überlauf.
    given(1)%uv(:, 0) = 1.0_real64 + 2.0_real64**(-12)
    given(2)%uv(:, 0) = [-0.25_real64, -2.5_real64]
    given(3)%uv(:, 0) = 0.0_real64

    ! --- GPU ---
    if (.not. sdl_init(SDL_INIT_VIDEO)) call give_up('SDL_Init')
    device = sdl_create_gpu_device(SDL_GPU_SHADERFORMAT_SPIRV, .false._c_bool, f_c_str('vulkan'))
    if (.not. c_associated(device)) call give_up('SDL_CreateGPUDevice')
    call kernel%load(device, 'build/shaders/uv_program_probe.comp.spv', [GROUP, 1, 1], ok, samplers=1, &
                     read_buffers=2, write_buffers=1, uniforms=1)
    call check(ok .and. kernel%ready(), 'der Prüfkern lässt sich laden')
    if (.not. ok) call give_up('Compute-Pipeline')

    call pool%gpu_words(words)
    call check(size(words, 2) == MAX_UV_PROGRAMS + pool%instructions() + pool%constant_vectors(), &
               'gepackter Vorrat: Köpfe, Anweisungen, Konstanten')
    word_values = transfer(reshape(words, [size(words)]), 0.0_c_float, size(words))
    allocate (case_values(CASE_FLOATS * CASES), results(RESULT_FLOATS * CASES * program_count))
    do i = 1, CASES
        at = CASE_FLOATS * (i - 1)
        case_values(at + 1:at + CASE_FLOATS) = 0.0_c_float
        case_values(at + 1:at + 4) = real([given(i)%uv(:, 0), given(i)%uv(:, 1)], c_float)
        case_values(at + 5:at + 8) = real([given(i)%uv(:, 2), given(i)%view(1:2)], c_float)
        case_values(at + 9:at + 12) = real(given(i)%color, c_float)
        case_values(at + 13:at + 16) = real([given(i)%normal, given(i)%view(3)], c_float)
        case_values(at + 17:at + 32) = real(reshape(given(i)%vertex, [16]), c_float)
        case_values(at + 33:at + 41) = real(reshape(given(i)%basis, [9]), c_float)
    end do
    program_buffer = storage_buffer(device, size(word_values))
    case_buffer = storage_buffer(device, size(case_values))
    result_buffer = storage_buffer(device, size(results))
    call upload_floats(device, program_buffer, word_values)
    call upload_floats(device, case_buffer, case_values)
    probe%counts = int([CASES, program_count, 0, 0], c_int32_t)
    probe%clocks = real(clocks, c_float)
    probe%parts = 0
    ! Die Abhängigkeitskarte als Zahlen (UNORM) und als Farbe (sRGB) aus denselben Bytes; Alpha verschieden von RGB.
    if (.not. texture_files%init(device)) call give_up('Texturvorrat')
    do i = 1, MAP_H
        do p = 1, MAP_W
            values4 = [modulo(37 * p + 59 * i + 11, 256), modulo(83 * p + 29 * i + 7, 256), &
                       modulo(13 * p * i + 151, 256), modulo(211 * p + 97 * i + 3, 256)]
            map_bytes(:, p, i) = int(merge(values4 - 256, values4, values4 > 127), c_int8_t)
        end do
    end do
    numeric_map = texture_files%from_pixels('uv-probe-numeric', map_bytes, linear=.true.)
    color_map = texture_files%from_pixels('uv-probe-color', map_bytes, linear=.false.)
    map_sampler = make_sampler(UV_WRAP_REPEAT, UV_WRAP_REPEAT, .true.)
    call check(c_associated(numeric_map) .and. c_associated(color_map) .and. c_associated(map_sampler), &
               'Abhängigkeitskarte und Sampler angelegt')
    bound%sampled(1) = numeric_map
    bound%samplers(1) = map_sampler
    bound%read_buffers(1) = program_buffer
    bound%read_buffers(2) = case_buffer
    bound%write_buffers(1) = result_buffer
    commands = sdl_acquire_gpu_command_buffer(device)
    call kernel%run(commands, bound, kernel%groups_for([CASES * program_count, 1, 1]), c_loc(probe), &
                    int(c_sizeof(probe)))
    done = sdl_submit_gpu_command_buffer(commands)
    done = sdl_wait_for_gpu_idle(device)
    call download_floats(device, result_buffer, results)

    ! --- Vergleich mit dem Orakel ---
    worst_ulp = 0; worst_abs = 0; failed_cases = 0
    do p = 1, program_count
        ! Fragment: u, v und das Fehlerergebnis (0, 0); Eckpunkt: der ganze Vierer und (0, 0, 0, 0).
        reach = merge(4, 2, stages(p) == UV_STAGE_VERTEX)
        do i = 1, CASES
            call evaluate_uv32(programs(p), given(i), cpu_uv, status, whole=cpu)
            at = RESULT_FLOATS * ((p - 1) * CASES + i - 1)
            if (reach == 2) then
                gpu(1:2) = results(at + 1:at + 2)
                gpu_failed = nint(results(at + 3))
            else
                gpu = results(at + 5:at + 8)
                gpu_failed = nint(results(at + 4))
            end if
            if (classes(p) == SAMPLED) cycle
            if ((gpu_failed == 1) .neqv. (status == UV_FAILED)) then
                call fail_case(p, i, 'Fehlerergebnis anders als im Orakel')
                cycle
            end if
            if (status == UV_FAILED) then
                failed_cases(p) = failed_cases(p) + 1
                if (any(gpu(1:reach) /= 0.0_c_float)) call fail_case(p, i, 'Fehlerergebnis nicht null')
                cycle
            end if
            select case (classes(p))
            case (EXACT)
                if (any(gpu(1:reach) /= cpu(1:reach))) call fail_case(p, i, 'nicht exakt gleich')
            case (DIVIDE, NORMED)
                worst_ulp(p) = max(worst_ulp(p), maxval(ulps(gpu(1:reach), cpu(1:reach))))
            case (TRIG)
                worst_abs(p) = max(worst_abs(p), maxval(abs(gpu(1:reach) - cpu(1:reach))))
            end select
        end do
        if (classes(p) == SAMPLED) cycle
        select case (classes(p))
        case (DIVIDE)
            call check(worst_ulp(p) <= 3, trim(names(p)) // ': höchstens 3 ULP')
        case (NORMED)
            call check(worst_ulp(p) <= 4, trim(names(p)) // ': höchstens 4 ULP')
        case (TRIG)
            call check(worst_abs(p) <= 1.0e-3_c_float, trim(names(p)) // ': absolut höchstens 1e-3')
        end select
    end do
    call check(failed_cases(3) > 0 .and. failed_cases(4) == 0, 'Teilen durch null: Fehler nur, wo es das Ergebnis erreicht')
    call check(failed_cases(8) > 0, 'Nullrichtung ergibt das Fehlerergebnis')
    call check(failed_cases(11) > 0 .and. failed_cases(11) < CASES, 'Überlauf ergibt das Fehlerergebnis, null mal groß nicht')
    call check(failed_cases(15) > 0 .and. failed_cases(15) < CASES .and. failed_cases(14) == 0 .and. &
               failed_cases(12) == 0, &
               'Eckpunkt: Teilen durch null in einer Komponente ergibt (0, 0, 0, 0), sonst kein Fehler')
    print '(a, i0, a, i0, a)', 'uv_program_gpu_check: ', program_count, ' Programme, ', CASES, ' Sätze'
    print '(a, i0, a, i0, a, es9.2)', 'uv_program_gpu_check: div höchstens ', maxval([worst_ulp(3:4), worst_ulp(15)]), &
        ' ULP, normalize ', max(worst_ulp(8), worst_ulp(13)), ' ULP, sin/cos absolut ', worst_abs(7)

    call check_special()
    call check_samples()

    call sdl_release_gpu_sampler(device, map_sampler)
    call texture_files%destroy()
    call sdl_release_gpu_buffer(device, program_buffer)
    call sdl_release_gpu_buffer(device, case_buffer)
    call sdl_release_gpu_buffer(device, result_buffer)
    call kernel%release(device)
    call sdl_destroy_gpu_device(device)
    call sdl_quit()
    if (failures == 0) then
        print '(a)', 'uv_program_gpu_check: alle Prüfungen bestanden'
    else
        print '(a, i0, a)', 'uv_program_gpu_check: ', failures, ' Prüfungen fehlgeschlagen'
        error stop 1
    end if

contains

    ! Spezialisiert: je Programm eine Pipeline des Prüfkerns uv_program_probe_special.comp mit den Werten aus
    ! specialize_uv_programs; Ergebnis und Fehlerergebnis Bit für Bit gleich dem Interpreter, allein (Ausgang 0) und hinter
    ! Programm 1, das alle acht Register beschreibt (Ausgang 1). Ebenso der Strom der Eckpunktprogramme
    ! (uv_program_probe_vertex.comp, ganzer Vierer nach der Regel des Eckpunkts). Dazu die Grenzen des Aufbaus und des
    ! Patchens.
    subroutine check_special()
        type(compute_kernel) :: special
        integer(c_int32_t) :: maps(8), values(0:UV_SPECIAL_VALUES - 1), wide(0:UV_SPECIAL_CONSTANTS)
        integer(c_int32_t) :: vertex_values(0:UV_VERTEX_SPECIAL_CONSTANTS - 1)
        ! Der breite Eckpunktstrom (96 Schritte) und seine Angabe.
        integer(c_int32_t) :: vertex_wide_values(0:UV_VERTEX_WIDE_CONSTANTS - 1)
        logical :: vertex_wide
        integer(c_int32_t), allocatable :: fake(:, :)
        real(c_float), allocatable :: special_results(:)
        integer :: q, place, pick, base, status, differences, stream, k, signed, family
        integer(int64) :: started, finished, rate
        real(real64) :: seconds, slowest, total
        logical :: wrong
        character(len=*), parameter :: KERNELS(2) = [character(len=48) :: &
            'build/shaders/uv_program_probe_special.comp.spv', 'build/shaders/uv_program_probe_vertex.comp.spv']
        character(len=*), parameter :: STREAMS(2) = [character(len=9) :: 'Fragment', 'Eckpunkt']

        allocate (special_results(RESULT_FLOATS * CASES))
        slowest = 0; total = 0; signed = 0
        do stream = 1, 2
            differences = 0
            do q = 1, program_count
                do place = 1, 2
                    if (place == 2 .and. q == 1) cycle
                    maps = 0
                    maps(4) = int(z'ffff', c_int32_t)
                    pick = place - 1
                    if (stream == 1) then
                        maps(1) = int(merge(q, 1 + q * 65536, place == 1), c_int32_t)
                    else if (place == 1) then
                        maps(1) = 1
                        maps(5) = int(q, c_int32_t)
                    else
                        maps(1) = 1
                        maps(5:6) = int([1, q], c_int32_t)
                    end if
                    call specialize_uv_programs(words, maps, values, status, vertex_values)
                    call check(status == UV_SPECIAL_OK, trim(names(q)) // ': spezialisierbar')
                    if (status /= UV_SPECIAL_OK) cycle
                    call system_clock(started, rate)
                    if (stream == 1) then
                        call special%load(device, trim(KERNELS(stream)), [GROUP, 1, 1], ok, samplers=1, read_buffers=2, &
                                          write_buffers=1, uniforms=1, specialization=values(:UV_LIGHT_FIRST - 1), strict=.true.)
                    else
                        call special%load(device, trim(KERNELS(stream)), [GROUP, 1, 1], ok, samplers=1, read_buffers=2, &
                                          write_buffers=1, uniforms=1, specialization=vertex_values)
                    end if
                    call system_clock(finished)
                    seconds = real(finished - started, real64) / real(rate, real64)
                    slowest = max(slowest, seconds); total = total + seconds
                    call check(ok .and. special%ready(), trim(names(q)) // ': spezialisierter Prüfkern lässt sich laden')
                    if (.not. ok) cycle
                    probe%counts = int([CASES, 1, pick, 0], c_int32_t)
                    ! Karte 1 nennt ihren Platz in den oberen 16 Bit von maps.x (Auswahl 2); der Kern maskiert.
                    probe%parts = 0
                    probe%parts(1:8) = maps
                    commands = sdl_acquire_gpu_command_buffer(device)
                    call special%run(commands, bound, special%groups_for([CASES, 1, 1]), c_loc(probe), &
                                     int(c_sizeof(probe)))
                    done = sdl_submit_gpu_command_buffer(commands)
                    done = sdl_wait_for_gpu_idle(device)
                    call download_floats(device, result_buffer, special_results)
                    call special%release(device)
                    base = RESULT_FLOATS * (q - 1) * CASES
                    do i = 1, CASES
                        k = RESULT_FLOATS * (i - 1)
                        if (stream == 1) then
                            ! u, v und Fehlerergebnis des Fragments.
                            wrong = any(transfer(special_results(k + 1:k + 3), 0_c_int32_t, 3) /= &
                                        transfer(results(base + k + 1:base + k + 3), 0_c_int32_t, 3))
                        else
                            ! Fehlerergebnis des Eckpunkts und der ganze Vierer, bis auf das Vorzeichen einer Null:
                            ! Mesa faltet im Strom 0 / x zu +0, wo eine Komponente schon beim Übersetzen null ist
                            ! (z, w einer UV-Lage); Vulkan verlangt ohne SignedZeroInfNanPreserve kein Vorzeichen.
                            wrong = any(transfer(special_results(k + 4:k + 8), 0_c_int32_t, 5) /= &
                                        transfer(results(base + k + 4:base + k + 8), 0_c_int32_t, 5) .and. &
                                        .not. (special_results(k + 4:k + 8) == 0 .and. &
                                               results(base + k + 4:base + k + 8) == 0))
                            if (any(transfer(special_results(k + 4:k + 8), 0_c_int32_t, 5) /= &
                                    transfer(results(base + k + 4:base + k + 8), 0_c_int32_t, 5))) signed = signed + 1
                        end if
                        if (wrong) then
                            differences = differences + 1
                            if (differences <= 4) print '(5a, i0, a, i0, a, 8es12.4, a, 8es12.4)', 'FEHLER: ', &
                                trim(STREAMS(stream)), ' ', trim(names(q)), ' Satz ', i, ' Ausgang ', pick, &
                                ': spezialisiert', special_results(k + 1:k + 8), ', Interpreter', &
                                results(base + k + 1:base + k + 8)
                        end if
                    end do
                end do
            end do
            call check(differences == 0, trim(STREAMS(stream)) // ': spezialisiert Bit für Bit gleich dem Interpreter')
        end do
        print '(a, i0, a)', 'uv_program_gpu_check: Eckpunktstrom: ', signed, &
            ' Sätze unterscheiden sich nur im Vorzeichen einer Null'
        print '(a, f7.1, a, f7.1, a)', 'uv_program_gpu_check: spezialisierte Prüfkerne höchstens ', 1000 * slowest, &
            ' ms, zusammen ', 1000 * total, ' ms'

        ! Aufbau: zu lang, leerer Platz, fünf verschiedene Programme, Uhr außerhalb der Maske.
        allocate (fake(4, MAX_UV_PROGRAMS + 200))
        fake = 0
        fake(:, 1) = int([MAX_UV_PROGRAMS, 40, 0, 0], c_int32_t)
        fake(:, 2) = int([MAX_UV_PROGRAMS + 40, 40, 0, 0], c_int32_t)
        fake(1, MAX_UV_PROGRAMS + 1:) = UV_OP_UV
        maps = int([1 + 2 * 65536, 0, 0, 0, 0, 0, 0, 0], c_int32_t)
        ! 82 Schritte (zwei Programme zu 40 und je ein Ausgabeschritt) nimmt die Familie proc mit 128 Schritten.
        call specialize_uv_programs(fake, maps, values, status, family=family)
        call check(status == UV_SPECIAL_OK .and. family == UV_FAMILY_PROC .and. values(4 * 81) == 32 .and. &
                   values(4 * MAX_UV_PROC_STEPS) == 1 .and. values(4 * MAX_UV_PROC_STEPS + 1) == 2 .and. &
                   all(values(4 * 82:4 * MAX_UV_PROC_STEPS - 1) == 0), &
                   '82 Schritte ohne Rampe: Familie proc, Karten hinter 128 Schritten')
        maps = int([1, 0, 0, 0, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, family=family)
        call check(status == UV_SPECIAL_OK .and. family == UV_FAMILY_SPEC .and. values(4 * 40) == 32 .and. &
                   values(4 * UV_SPECIAL_STEPS) == 1 .and. all(values(4 * UV_SPECIAL_STEPS + 1:) == 0), &
                   '41 Schritte: Anweisungen, Ausgang, Karte 0, Familie spec')
        ! Mehr als 128 Schritte (vier Programme zu 40) bleibt beim Interpreter, mit 128 in der Meldung.
        fake(:, 3) = int([MAX_UV_PROGRAMS, 40, 0, 0], c_int32_t)
        fake(:, 4) = int([MAX_UV_PROGRAMS + 40, 40, 0, 0], c_int32_t)
        maps = int([1 + 2 * 65536, 3 + 4 * 65536, 0, 0, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, family=family)
        call check(status == UV_SPECIAL_TOO_LONG .and. all(values == 0) .and. family == UV_FAMILY_NONE, &
                   '164 Schritte, über 128: Interpreter')
        fake(:, 3:4) = 0
        ! Eckpunkt: 40 Anweisungen passen nicht in 32 Schritte; zwei Ergebnisse mit demselben Programm rechnen es
        ! einmal und geben es zweimal aus.
        maps = int([1, 0, 0, 0, 2, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, vertex_values)
        call check(status == UV_SPECIAL_TOO_LONG .and. all(values == 0) .and. all(vertex_values == 0), &
                   'Eckpunkt mit schmalem Puffer: mehr als 32 Schritte: Interpreter')
        ! Mit dem Puffer des breiten Stroms passen dieselben 40 Anweisungen, und vertex_wide nennt ihn.
        call specialize_uv_programs(fake, maps, values, status, vertex_wide_values, vertex_wide)
        call check(status == UV_SPECIAL_OK, 'Eckpunkt breit: 40 Anweisungen spezialisierbar')
        call check(vertex_wide, 'Eckpunkt breit: wide gemeldet')
        call check(vertex_wide_values(4 * 40) == 32 .and. vertex_wide_values(4 * 40 + 3) == 0 .and. &
                   all(vertex_wide_values(4 * 41:) == 0), &
                   'Eckpunkt breit: 40 Anweisungen und ein Ausgabeschritt')
        ! Ein Programm mit 96 Anweisungen und ein Ausgabeschritt sind 97 Schritte: über dem breiten Strom.
        fake(:, 6) = int([MAX_UV_PROGRAMS + 81, 96, 0, 0], c_int32_t)
        fake(1, MAX_UV_PROGRAMS + 81:MAX_UV_PROGRAMS + 176) = UV_OP_UV
        maps = int([1, 0, 0, 0, 6, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, vertex_wide_values, vertex_wide)
        call check(status == UV_SPECIAL_OK .or. status == UV_SPECIAL_TOO_LONG, 'Eckpunkt breit: 97 Schritte geprüft')
        call check(status == UV_SPECIAL_TOO_LONG, 'Eckpunkt breit: 97 Schritte, über 96: Interpreter')
        call check(all(vertex_wide_values == 0), 'Eckpunkt breit: 97 Schritte, keine Werte')
        call check(.not. vertex_wide, 'Eckpunkt breit: 97 Schritte, wide nicht gemeldet')
        fake(:, 6) = int([MAX_UV_PROGRAMS + 70, 3, 0, 0], c_int32_t)
        maps = int([1, 0, 0, 0, 6, 0, 6, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, vertex_values)
        call check(status == UV_SPECIAL_OK .and. vertex_values(4 * 3) == 32 .and. vertex_values(4 * 3 + 3) == 0 .and. &
                   vertex_values(4 * 4) == 32 .and. vertex_values(4 * 4 + 3) == 2 .and. all(vertex_values(4 * 5:) == 0), &
                   'Eckpunkt: ein Programm für Ergebnis 0 und 2 einmal gerechnet')
        maps = int([1, 0, 0, 0, 3, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status, vertex_values)
        call check(status == UV_SPECIAL_BROKEN .and. all(vertex_values == 0), 'Eckpunkt: leerer Platz abgewiesen')
        maps = int([3, 0, 0, 0, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status)
        call check(status == UV_SPECIAL_BROKEN, 'leerer Platz abgewiesen')
        fake(:, 3:5) = fake(:, 1:3)
        fake(2, 1:5) = 1
        maps = int([1 + 2 * 65536, 3 + 4 * 65536, 5, 0, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status)
        call check(status == UV_SPECIAL_BROKEN, 'fünf verschiedene Programme abgewiesen')
        fake(1, MAX_UV_PROGRAMS + 1) = UV_OP_TIME
        fake(4, MAX_UV_PROGRAMS + 1) = 3
        maps = int([1, 0, 0, 4, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status)
        call check(status == UV_SPECIAL_BROKEN, 'Uhr außerhalb der Maske abgewiesen')
        maps = int([1, 0, 0, 8 + 4 + 1, 0, 0, 0, 0], c_int32_t)
        call specialize_uv_programs(fake, maps, values, status)
        call check(status == UV_SPECIAL_OK .and. values(3) == 2, 'Uhr 3 an Stelle 2 der Maske')

        ! Patchen: eine Nummer mehr, als der Prüfkern hat, scheitert ohne Änderung; die passenden setzen jedes Wort.
        wide = 7
        call patch_check(KERNELS(1), wide, UV_LIGHT_FIRST, 'SpecId 263')
        call patch_check(KERNELS(2), wide(:UV_VERTEX_SPECIAL_CONSTANTS), UV_VERTEX_SPECIAL_CONSTANTS, 'SpecId 128')
    end subroutine check_special

    ! sample an der echten Textur gegen die Karte als Daten. Je Lage (Farbraum, Rand, Filter, Basis) eigene Sätze:
    ! UV0 und UV1 an Stellen, die in jedem Texel 0,2 Texel von dessen Rand entfernt liegen, um ganze Kacheln verschoben
    ! (prüft den Rand). Nächster Nachbar: Texel aus Zahlen und Vektortexel exakt, aus sRGB in der Toleranz des Dekodierens, Höhenversatz
    ! absolut höchstens 2e-6 (normalize); mit Basis aus Normale und Tangente (counts.w) gegen uv_frame32 höchstens 4e-6
    ! (Teilen und Wurzeln der Basis kommen hinzu). Linear: Texel in einer Toleranz der Filtergewichte.
    subroutine check_samples()
        character(len=*), parameter :: CASE_NAMES(7) = [character(len=36) :: 'Zahlen, wiederholen', &
            'Zahlen, Rand u, spiegeln v', 'Farbe (sRGB), spiegeln u, Rand v', 'Zahlen, linear', &
            'Basis native', 'Basis engine', 'Basis engine mit interpoliertem w']
        integer, parameter :: WRAPS(2, 7) = reshape([1, 1, 2, 3, 3, 2, 1, 1, 1, 1, 1, 1, 1, 1], [2, 7])
        type(uv_sample_map) :: map
        type(uv_inputs) :: sets(CASES)
        real(real64) :: stored(4, MAP_W, MAP_H)
        real(c_float) :: frame(3, 3), cpu4(4), gpu4(4), worst_linear, worst_color, worst_w13, worst_frame
        character(len=:), allocatable :: error
        logical :: bad, nearest
        integer :: variant, i, n, at, status, mode, bad_frames, differ
        stored = real(modulo(int(map_bytes), 256), real64) / 255
        worst_linear = 0; worst_color = 0; worst_w13 = 0; worst_frame = 0; bad_frames = 0
        do variant = 1, 7
            nearest = variant /= 4
            mode = max(0, variant - 4)
            call make_uv_sample_map(stored, merge(UV_COLOR_SRGB, UV_COLOR_NUMERIC, variant == 3), WRAPS(:, variant), nearest, &
                                    map, error)
            call check(len(error) == 0, 'Karte des Orakels ' // trim(CASE_NAMES(variant)))
            do i = 1, CASES
                sets(i) = given(i)
                sets(i)%uv(:, 0) = [inside(MAP_W), inside(MAP_H)]
                sets(i)%uv(:, 1) = [inside(MAP_W), inside(MAP_H)]
                if (.not. nearest) sets(i)%uv(:, 0) = [number(-3.0, 3.0), number(-3.0, 3.0)]
                if (mode > 0) then
                    sets(i)%vertex(4, 0) = number(-1.5, 1.5)
                    call uv_frame32(min(mode, 2), real(sets(i)%normal, c_float), real(sets(i)%vertex(:, 0), c_float), &
                                    mode == 3, frame, bad)
                    sets(i)%basis = real(frame, real64)
                    if (bad) bad_frames = bad_frames + 1
                end if
            end do
            do i = 1, CASES
                at = CASE_FLOATS * (i - 1)
                case_values(at + 1:at + CASE_FLOATS) = 0.0_c_float
                case_values(at + 1:at + 4) = real([sets(i)%uv(:, 0), sets(i)%uv(:, 1)], c_float)
                case_values(at + 5:at + 8) = real([sets(i)%uv(:, 2), sets(i)%view(1:2)], c_float)
                case_values(at + 9:at + 12) = real(sets(i)%color, c_float)
                case_values(at + 13:at + 16) = real([sets(i)%normal, sets(i)%view(3)], c_float)
                case_values(at + 17:at + 32) = real(reshape(sets(i)%vertex, [16]), c_float)
                case_values(at + 33:at + 41) = real(reshape(sets(i)%basis, [9]), c_float)
            end do
            call upload_floats(device, case_buffer, case_values)
            map_sampler_for: block
                type(c_ptr) :: sampler
                sampler = make_sampler(WRAPS(1, variant), WRAPS(2, variant), nearest)
                bound%sampled(1) = merge_ptr(color_map, numeric_map, variant == 3)
                bound%samplers(1) = sampler
                probe%counts = int([CASES, program_count, 0, mode], c_int32_t)
                commands = sdl_acquire_gpu_command_buffer(device)
                call kernel%run(commands, bound, kernel%groups_for([CASES * program_count, 1, 1]), c_loc(probe), &
                                int(c_sizeof(probe)))
                done = sdl_submit_gpu_command_buffer(commands)
                done = sdl_wait_for_gpu_idle(device)
                call download_floats(device, result_buffer, results)
                call sdl_release_gpu_sampler(device, sampler)
            end block map_sampler_for
            differ = 0
            do i = 1, CASES
                ! Texel als ganzer Vierer.
                n = RESULT_FLOATS * ((p_texel - 1) * CASES + i - 1)
                call evaluate_uv32(programs(p_texel), sets(i), cpu_uv, status, whole=cpu4, texels=map)
                gpu4 = results(n + 5:n + 8)
                if (mode == 0) then
                    if (variant == 3) then
                        worst_color = max(worst_color, maxval(abs(gpu4 - cpu4)))
                    else if (nearest) then
                        if (any(gpu4 /= cpu4)) differ = differ + 1
                    else
                        worst_linear = max(worst_linear, maxval(abs(gpu4 - cpu4)))
                    end if
                end if
                if (.not. nearest .or. variant == 3) cycle
                ! Vektortexel exakt, Höhenversatz in ULP; das Fehlerergebnis gleich.
                if (mode == 0) then
                    n = RESULT_FLOATS * ((p_w9 - 1) * CASES + i - 1)
                    call evaluate_uv32(programs(p_w9), sets(i), cpu_uv, status, texels=map)
                    if (any(results(n + 1:n + 2) /= cpu_uv) .or. (nint(results(n + 3)) == 1 .neqv. status == UV_FAILED)) &
                        differ = differ + 1
                    n = RESULT_FLOATS * ((p_wild - 1) * CASES + i - 1)
                    call evaluate_uv32(programs(p_wild), sets(i), cpu_uv, status, texels=map)
                    if ((nint(results(n + 3)) == 1) .neqv. (status == UV_FAILED)) differ = differ + 1
                end if
                n = RESULT_FLOATS * ((p_w13 - 1) * CASES + i - 1)
                call evaluate_uv32(programs(p_w13), sets(i), cpu_uv, status, texels=map)
                if ((nint(results(n + 3)) == 1) .neqv. (status == UV_FAILED)) then
                    differ = differ + 1
                else if (status == UV_OK) then
                    if (mode == 0) then
                        worst_w13 = max(worst_w13, maxval(abs(results(n + 1:n + 2) - cpu_uv)))
                    else
                        worst_frame = max(worst_frame, maxval(abs(results(n + 1:n + 2) - cpu_uv)))
                    end if
                end if
            end do
            call check(differ == 0, 'sample: ' // trim(CASE_NAMES(variant)) // ' wie das Orakel')
            if (differ > 0) print '(a, i0, a)', 'uv_program_gpu_check: ', differ, ' Abweichungen'
        end do
        call check(worst_linear <= 5.0e-3_c_float, 'sample linear: höchstens 5e-3 (Festkommagewichte)')
        call check(worst_color <= 2.0e-3_c_float, 'sample sRGB: höchstens 2e-3 gegen die Kurve (Dekodieren der Karte)')
        call check(worst_w13 <= 2.0e-6_c_float, 'Höhenversatz: absolut höchstens 2e-6 (UV bis ±4, normalize)')
        call check(worst_frame <= 4.0e-6_c_float, 'Höhenversatz mit Basis aus Normale und Tangente: absolut höchstens 4e-6')
        call check(bad_frames > 0, 'ungültige Basen kommen vor (Fehlerergebnis geprüft)')
        print '(a, es9.2, a, es9.2, a, es9.2, a, es9.2)', 'uv_program_gpu_check: sample linear ', worst_linear, &
            ', sRGB ', worst_color, ', Höhenversatz ', worst_w13, ', mit Basis ', worst_frame
    end subroutine check_samples

    ! Koordinate in einem zufälligen Texel (0,2 Texel vom Rand) einer Karte mit n Texeln, um −3..3 Kacheln verschoben.
    real(real64) function inside(n) result(x)
        integer, intent(in) :: n
        real(real64) :: texel, shift
        texel = aint(number(0.0, real(n) - 0.001))
        shift = uv_floor64(number(-3.0, 3.999))
        x = real(real((texel + 0.5_real64 + real(number(-0.3, 0.3), real64)) / n + shift, c_float), real64)
    end function inside

    type(c_ptr) function merge_ptr(a, b, first) result(c)
        type(c_ptr), intent(in) :: a, b
        logical, intent(in) :: first
        c = b
        if (first) c = a
    end function merge_ptr

    ! Sampler wie dependent_sampler im Renderer, ohne Mips (Stufe 0).
    type(c_ptr) function make_sampler(wrap_u, wrap_v, nearest) result(sampler)
        integer, intent(in) :: wrap_u, wrap_v
        logical, intent(in) :: nearest
        type(sdl_gpu_sampler_create_info) :: info
        integer(c_int), parameter :: MODES(3) = [SDL_GPU_SAMPLERADDRESSMODE_REPEAT, &
            SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE, SDL_GPU_SAMPLERADDRESSMODE_MIRRORED_REPEAT]
        info%min_filter = merge(SDL_GPU_FILTER_NEAREST, SDL_GPU_FILTER_LINEAR, nearest)
        info%mag_filter = info%min_filter
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%max_lod = 0.0_c_float
        info%address_mode_u = MODES(wrap_u)
        info%address_mode_v = MODES(wrap_v)
        info%address_mode_w = MODES(wrap_u)
        sampler = sdl_create_gpu_sampler(device, info)
    end function make_sampler

    ! Patchen des Prüfkerns file: mit values (eine SpecId zu viel) scheitert es ohne Änderung, mit den ersten wanted
    ! setzt es genau so viele Wörter.
    subroutine patch_check(file, values, wanted, unknown)
        character(len=*), intent(in) :: file, unknown
        integer(c_int32_t), intent(in) :: values(0:)
        integer, intent(in) :: wanted
        integer(c_int32_t), allocatable :: spirv(:)
        integer(c_int8_t), allocatable :: bytes(:)
        character(len=:), allocatable :: error
        integer :: unit, file_size
        logical :: patched

        open (newunit=unit, file=trim(file), access='stream', form='unformatted', status='old', action='read')
        inquire (unit=unit, size=file_size)
        allocate (bytes(file_size))
        read (unit) bytes
        close (unit)
        spirv = transfer(bytes, 0_c_int32_t, file_size / 4)
        call set_spec_constants(spirv, values, patched, error)
        call check(.not. patched .and. index(error, unknown) > 0 .and. &
                   all(spirv == transfer(bytes, 0_c_int32_t, file_size / 4)), &
                   trim(file) // ': unbekannte SpecId scheitert unverändert')
        call set_spec_constants(spirv, values(:wanted - 1), patched, error)
        call check(patched .and. count(spirv /= transfer(bytes, 0_c_int32_t, file_size / 4)) == wanted, &
                   trim(file) // ': alle Spezialisierungskonstanten gesetzt, sonst nichts')
    end subroutine patch_check

    ! Eine Anweisung: Operation, Ziel, Quellen (bis zu vier), Angabe.
    function ins(op, target, sources, parameter) result(word)
        integer, intent(in) :: op, target, sources(:), parameter
        integer(c_int32_t) :: word(4)
        integer :: k, packed
        packed = 0
        do k = size(sources), 1, -1
            packed = packed * 8 + sources(k)
        end do
        if (op == UV_OP_UV .or. op == UV_OP_CONST .or. op == UV_OP_COLOR .or. op == UV_OP_NORMAL .or. &
            op == UV_OP_TIME .or. op == UV_OP_VERTEX .or. op == UV_OP_VIEW) packed = 0
        word = int([op, target, packed, parameter], c_int32_t)
    end function ins

    ! Kanalwahl zur Basis 8, erste Zielkomponente zuerst.
    pure integer function sel(picks) result(packed)
        integer, intent(in) :: picks(4)
        integer :: k
        packed = 0
        do k = 4, 1, -1
            packed = packed * 8 + picks(k)
        end do
    end function sel

    subroutine add(name, class, instructions, constant_count, result, stage)
        character(len=*), intent(in) :: name
        integer, intent(in) :: class, instructions, constant_count, result
        integer, intent(in), optional :: stage
        character(len=:), allocatable :: error
        integer :: id
        id = 0
        program_count = program_count + 1
        stages(program_count) = UV_STAGE_FRAGMENT
        if (present(stage)) stages(program_count) = stage
        call make_uv_program(stages(program_count), code(:, :instructions), constants(:, :constant_count), result, &
                             programs(program_count), error)
        if (len(error) == 0) id = pool%publish(programs(program_count), error)
        call check(len(error) == 0, 'Programm ' // name // ' angelegt ' // error)
        call check(pool%resolve(id) == program_count, 'Programm ' // name // ' auf Platz in Folge')
        names(program_count) = name
        classes(program_count) = class
    end subroutine add

    ! Gleichverteilt in [low, high), als Float32 gerundet (lineare Kongruenz, feste Folge).
    real(real64) function number(low, high) result(x)
        real, intent(in) :: low, high
        seed = modulo(seed * 1103515245_int64 + 12345_int64, 2147483648_int64)
        x = real(real(low + (high - low) * real(modulo(seed / 256_int64, 1000003_int64)) / 1000003.0, &
                      c_float), real64)
    end function number

    ! Abstand in Einheiten der letzten Stelle (gleiches Vorzeichen vorausgesetzt, sonst groß).
    elemental integer function ulps(a, b) result(n)
        real(c_float), intent(in) :: a, b
        integer(c_int32_t) :: ia, ib
        ia = transfer(a, ia); ib = transfer(b, ib)
        if ((ia < 0) .neqv. (ib < 0)) then
            n = merge(0, huge(0), a == b)
        else
            n = abs(ia - ib)
        end if
    end function ulps

    subroutine fail_case(p, i, what)
        integer, intent(in) :: p, i
        character(len=*), intent(in) :: what
        integer, save :: shown = 0
        failures = failures + 1
        shown = shown + 1
        if (shown <= 8) print '(3a, i0, a, 4es16.8, a, 4es16.8)', 'FEHLER: ', trim(names(p)), ' Satz ', i, ': ' // &
            what // ', GPU', gpu, ', CPU', cpu
    end subroutine fail_case

    subroutine check(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what
        if (.not. condition) then
            failures = failures + 1
            print '(2a)', 'FEHLER: ', what
        end if
    end subroutine check

    subroutine give_up(what)
        character(len=*), intent(in) :: what
        print '(4a)', 'uv_program_gpu_check: ', what, ': ', sdl_get_error()
        error stop 1
    end subroutine give_up
end program uv_program_gpu_check
