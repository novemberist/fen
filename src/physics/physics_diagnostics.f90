! Zuschaltbare Buchführung der Körperwelt. Jeder Kandidat gehört genau einem Löseraufruf;
! nach der parallelen Phase werden seine ganzzahligen Zähler in Kandidatenfolge übernommen.
! Keine Uhrabfrage am Kontaktpunkt und keine Speicheranforderung im Schritt.
module physics_diagnostics
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private
    public :: physics_diagnostic, contact_sample, diagnostic_clock
    integer, parameter, public :: DIAG_COUNTERS = 12, DIAG_PHASES = 9, DIAG_LIMITS = 16
    integer, parameter, public :: DIAG_FORMS = 1, DIAG_TRIANGLES = 2, DIAG_POINTS = 3, DIAG_ROUNDS = 4, &
        DIAG_HITS = 5, DIAG_MISSES = 6, DIAG_FALLBACKS = 7, DIAG_DYNAMIC = 8, DIAG_STATIC = 9, &
        DIAG_JOINT_ROUNDS = 10, DIAG_SETTLE_ROUNDS = 11, DIAG_SUBSTEPS = 12
    integer, parameter, public :: LIMIT_CANDIDATES = 1, LIMIT_STATIC = 2, LIMIT_TRIANGLES = 3, &
        LIMIT_KEYS = 4, LIMIT_OUTPUT = 5, LIMIT_REST = 6, LIMIT_CACHE = 7, LIMIT_PRESSURE = 8, &
        LIMIT_JOINTS = 9, LIMIT_VEHICLES = 10, LIMIT_RAYS = 11, LIMIT_MESH_RAYS = 12, &
        LIMIT_WHEELS = 13, LIMIT_LINES = 14, LIMIT_ENTITY_OUTPUT = 15, LIMIT_CCD = 16
    character(len=24), parameter, public :: DIAG_NAMES(DIAG_COUNTERS) = [character(len=24) :: &
        'form-tests', 'triangle-tests', 'contact-points', 'contact-rounds', 'cache-hits', 'cache-misses', &
        'cache-fallbacks', 'dynamic-candidates', 'static-candidates', 'joint-rounds', 'settle-rounds', 'substeps']
    character(len=24), parameter, public :: PHASE_NAMES(DIAG_PHASES) = [character(len=24) :: &
        'refresh', 'vehicles', 'joints-ahead', 'move', 'dynamic-search', 'static-search', 'contacts', 'joints-after', 'output']
    character(len=24), parameter :: LIMIT_NAMES(DIAG_LIMITS) = [character(len=24) :: &
        'Kandidaten', 'Statische Bereichsliste', 'Nahe Dreiecke', 'Paarschlüssel', 'Kontakt-Ausgabe', &
        'Schlafkontakte', 'Kontaktgedächtnis', 'Drucktabelle', 'Gelenke', 'Fahrzeuge', 'Strahlausgabe', 'Strahldreiecke', 'Räder', 'Kontaktlinien', 'Entity-Kontaktausgabe', 'CCD-Restweg']

    logical, save :: run_warned(DIAG_LIMITS) = .false.
    integer(int64), save :: run_overflows(DIAG_LIMITS) = 0_int64

    ! Letzte tatsächlich gelöste Mannigfaltigkeit je Kandidat, keine erneute Geometrieprüfung.
    ! Bei Netzen zeigt sie das zuletzt gelöste Dreieck; die Zähler zählen alle Dreiecke und Punkte.
    type :: contact_sample
        integer(int64) :: counters(7) = 0_int64
        integer(int64) :: full_triangles = 0_int64
        integer :: count = 0
        real(c_float) :: points(3, 4) = 0.0_c_float, normal(3) = 0.0_c_float, loads(4) = 0.0_c_float
        real(real64) :: impulse = 0.0_real64
        ! Abstand zu den geschriebenen Feldern des nächsten Kandidaten, auch bei ungerichteter Basisadresse.
        integer(int64) :: padding(8) = 0_int64
    end type contact_sample

    type :: physics_diagnostic
        logical :: enabled = .false.
        type(contact_sample), allocatable :: pairs(:)
        integer :: sample_count = 0
        integer(int64) :: ccd_casts = 0, ccd_hits = 0, ccd_stops = 0
        integer(int64) :: counters(DIAG_COUNTERS) = 0_int64
        integer :: active = 0, fixed = 0, sleeping = 0, held = 0
        real(real64) :: milliseconds(DIAG_PHASES) = 0.0_real64
        real(real64) :: normal_impulse = 0.0_real64
        ! Meldungen bleiben über Abschalten und Weltleeren bestehen: einmal je Lauf und Vorrat.
        logical :: warned(DIAG_LIMITS) = .false.
        integer(int64) :: overflows(DIAG_LIMITS) = 0_int64
        integer(int64) :: full(DIAG_LIMITS) = 0_int64
    contains
        procedure :: enable => diagnostic_enable
        procedure :: reset => diagnostic_reset
        procedure :: overflow => diagnostic_overflow
        procedure :: collect => diagnostic_collect
        procedure :: elapsed => diagnostic_elapsed
    end type physics_diagnostic
contains
    subroutine diagnostic_enable(self, on, capacity)
        class(physics_diagnostic), intent(inout) :: self
        logical, intent(in) :: on
        integer, intent(in) :: capacity
        if (on .and. .not. allocated(self%pairs)) allocate(self%pairs(capacity))
        self%warned = run_warned
        self%overflows = run_overflows
        self%enabled = on
        call self%reset()
    end subroutine diagnostic_enable

    subroutine diagnostic_reset(self)
        class(physics_diagnostic), intent(inout) :: self
        self%ccd_casts = 0; self%ccd_hits = 0; self%ccd_stops = 0
        self%full = 0_int64
        self%counters = 0_int64
        self%milliseconds = 0.0_real64
        self%normal_impulse = 0.0_real64
        self%sample_count = 0
        self%active = 0
        self%fixed = 0
        self%sleeping = 0
        self%held = 0
    end subroutine diagnostic_reset

    subroutine diagnostic_overflow(self, supply, count)
        class(physics_diagnostic), intent(inout) :: self
        integer, intent(in) :: supply
        integer, intent(in), optional :: count
        integer :: missed

        missed = 1
        if (present(count)) missed = count
        if (missed <= 0) return
        run_overflows(supply) = run_overflows(supply) + int(missed, int64)
        self%overflows = run_overflows
        self%warned(supply) = .true.
        if (run_warned(supply)) return
        run_warned(supply) = .true.
        write(*, '(a)') 'Physikvorrat überfüllt: ' // trim(LIMIT_NAMES(supply)) // '; bisherige Auswahl bleibt.'
    end subroutine diagnostic_overflow

    subroutine diagnostic_collect(self, count)
        class(physics_diagnostic), intent(inout) :: self
        integer, intent(in) :: count
        integer :: candidate
        if (.not. self%enabled) return
        self%sample_count = count
        do candidate = 1, count
            self%full(LIMIT_TRIANGLES) = self%full(LIMIT_TRIANGLES) + self%pairs(candidate)%full_triangles
            self%counters(:7) = self%counters(:7) + self%pairs(candidate)%counters
            self%normal_impulse = self%normal_impulse + self%pairs(candidate)%impulse
        end do
    end subroutine diagnostic_collect

    function diagnostic_clock() result(now)
        real(real64) :: now
        integer(int64) :: ticks, rate
        call system_clock(ticks, rate)
        now = real(ticks, real64) / real(rate, real64)
    end function diagnostic_clock

    subroutine diagnostic_elapsed(self, phase, started)
        class(physics_diagnostic), intent(inout) :: self
        integer, intent(in) :: phase
        real(real64), intent(in) :: started
        self%milliseconds(phase) = self%milliseconds(phase) + 1000.0_real64 * (diagnostic_clock() - started)
    end subroutine diagnostic_elapsed
end module physics_diagnostics
