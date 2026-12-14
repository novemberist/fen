! Optionale Wandzeitaufteilung vom Engine-Start bis zur ersten Bildabgabe. Nur der Hauptthread zählt:
! Nebenläufige Arbeit würde sonst mehrfach in derselben Wandzeit stehen. Warten bleibt beim Aufrufer.
module load_timing
    use, intrinsic :: iso_c_binding, only: c_int64_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: scratch_files, only: stream_close_checked
    implicit none
    private

    public :: load_scope, load_enter, load_leave, load_log_start, load_log_finish, load_log_active, load_log_path_valid
    public :: load_wait, load_set_wait, load_pulse
    integer, parameter, public :: LOAD_TIME_GLTF = 1, LOAD_TIME_BUFFERS = 2, LOAD_TIME_ANIMATION = 3, LOAD_TIME_BOUNDS = 4, &
        LOAD_TIME_DECODE = 5, LOAD_TIME_MIPMAPS = 6, LOAD_TIME_UPLOAD = 7, LOAD_TIME_PIPELINES = 8, LOAD_TIME_COMPILE = 9, &
        LOAD_TIME_NAV = 10, LOAD_TIME_LIGHTMAPS = 11, LOAD_TIME_SCRIPT = 12, LOAD_TIME_REST = 13, &
        LOAD_TIME_PLANT_SKELETON = 14, LOAD_TIME_PLANT_WOOD = 15, LOAD_TIME_PLANT_LEAVES = 16, &
        LOAD_TIME_PLANT_JOINTS = 17, LOAD_TIME_PLANT_LODS = 18, LOAD_TIME_PLANT_MAPS = 19, LOAD_TIME_PLANT_CACHE = 20
    character(len=24), parameter :: NAMES(*) = [character(len=24) :: &
        'gltf_json', 'buffers', 'animations_skins', 'bounds', 'texture_decode', 'mipmaps', 'gpu_upload', &
        'pipelines_shaders', 'script_compile', 'navigation', 'lightmaps', 'script_setup', 'rest', &
        'plant_skeleton', 'plant_wood', 'plant_leaves', 'plant_joints', 'plant_lods', 'plant_maps', 'plant_cache_read']

    ! Automatisch beim Verlassen der Prozedur/des BLOCKs beendet, auch bei RETURN oder Fehler-Rückgaben.
    ! Nicht kopieren und nicht als Funktionswert zurückgeben; jeder Bereich besitzt seinen eigenen Wächter.
    type :: load_scope
        private
        integer :: previous = LOAD_TIME_REST
        integer :: level = 0
        ! Abschnitt, den load_enter dem Wartehaken gemeldet hat (0: keiner); load_leave meldet sein Ende.
        integer :: waited = 0
    contains
        final :: load_leave
    end type load_scope

    logical, save :: active = .false.
    integer(c_int64_t), save :: owner = 0
    integer(int64), save :: started = 0, stamp = 0, rate = 0, elapsed(size(NAMES)) = 0
    integer, save :: current = LOAD_TIME_REST, depth = 0, calls(size(NAMES)) = 0, log_unit
    character(len=:), allocatable, save :: log_path

    ! Wartehaken: Beginn und Ende jedes Abschnitts im Hauptthread, auch ohne --load-log. Der Ladehinweis (load_hint.f90)
    ! holt dort Ereignisse und zeichnet neu, solange die Engine lädt.
    abstract interface
        subroutine load_wait(section, leaving)
            integer, intent(in) :: section
            logical, intent(in) :: leaving
        end subroutine load_wait
    end interface
    procedure(load_wait), pointer, save :: wait_hook => null()
    integer(c_int64_t), save :: wait_thread = 0

    interface
        ! SDL_ThreadID ist Uint64 (SDL_thread.h); nur Gleichheit wird geprüft.
        function current_thread_id() bind(C, name="SDL_GetCurrentThreadID") result(id)
            import :: c_int64_t
            integer(c_int64_t) :: id
        end function current_thread_id
    end interface

contains

    logical function load_log_path_valid(path) result(valid)
        character(len=*), intent(in) :: path
        integer :: first, last

        valid = .false.
        if (index(path, 'build/') /= 1 .or. len(path) <= 6) return
        first = 1
        do
            last = index(path(first:), '/')
            if (last == 0) last = len(path) - first + 2
            if (last == 1) return
            if (path(first:first + last - 2) == '.' .or. path(first:first + last - 2) == '..') return
            first = first + last
            if (first > len(path)) exit
        end do
        if (path(len(path):) == '/') return
        valid = .true.
    end function load_log_path_valid

    subroutine load_log_start(path)
        character(len=*), intent(in) :: path
        integer :: status

        ! Ein absoluter Pfad kommt nur vom Hauptprogramm, das den relativen schon geprüft und mit der Wurzel der Engine gegen das
        ! ursprüngliche Arbeitsverzeichnis aufgelöst hat.
        if (path(1:1) /= '/') then
            if (.not. load_log_path_valid(path)) error stop '--load-log erwartet eine Datei unter build/ ohne . oder ..'
        end if
        ! Als Strom, damit load_log_finish die Größe prüfen kann (gfortran meldet eine volle Platte nicht).
        open(newunit=log_unit, file=path, access='stream', form='formatted', status='replace', action='write', iostat=status)
        log_path = path
        if (status /= 0) error stop '--load-log: Datei nicht schreibbar'
        write(log_unit, '(a)', iostat=status) 'section,seconds,calls'
        if (status /= 0) error stop '--load-log: Schreibfehler'
        owner = current_thread_id()
        elapsed = 0
        calls = 0
        current = LOAD_TIME_REST
        depth = 0
        call system_clock(started, rate)
        if (rate <= 0) error stop '--load-log: Wandzeit-Uhr fehlt'
        stamp = started
        !$omp atomic write
        active = .true.
    end subroutine load_log_start

    logical function load_log_active() result(enabled)
        !$omp atomic read
        enabled = active
    end function load_log_active

    ! Setzt den Wartehaken für den aufrufenden Thread (den Hauptthread); ohne hook ist er aus.
    subroutine load_set_wait(hook)
        procedure(load_wait), optional :: hook

        if (present(hook)) then
            wait_thread = current_thread_id()
            wait_hook => hook
        else
            nullify (wait_hook)
        end if
    end subroutine load_set_wait

    ! Lebenszeichen aus einem langen Abschnitt ohne eigene Unterabschnitte (Skript beim Laden): meldet dem Wartehaken
    ! section erneut als begonnen, ohne Zeitmessung.
    subroutine load_pulse(section)
        integer, intent(in) :: section

        if (.not. associated(wait_hook)) return
        if (current_thread_id() == wait_thread) call wait_hook(section, .false.)
    end subroutine load_pulse

    subroutine load_enter(scope, section)
        type(load_scope), intent(inout) :: scope
        integer, intent(in) :: section
        integer(int64) :: now

        if (associated(wait_hook)) then
            if (current_thread_id() == wait_thread) then
                if (scope%waited /= 0) call wait_hook(scope%waited, .true.)
                scope%waited = section
                call wait_hook(section, .false.)
            end if
        end if
        if (.not. load_log_active()) return
        if (current_thread_id() /= owner) return
        if (scope%level /= 0) error stop '--load-log: Bereich bereits offen'
        if (section < 1 .or. section > size(NAMES)) error stop '--load-log: unbekannter Abschnitt'
        call system_clock(now)
        elapsed(current) = elapsed(current) + now - stamp
        stamp = now
        scope%previous = current
        depth = depth + 1
        scope%level = depth
        current = section
        calls(section) = calls(section) + 1
    end subroutine load_enter

    subroutine load_leave(scope)
        type(load_scope), intent(inout) :: scope
        integer(int64) :: now

        if (scope%waited /= 0) then
            if (associated(wait_hook)) call wait_hook(scope%waited, .true.)
            scope%waited = 0
        end if
        if (scope%level == 0) return
        if (scope%level /= depth) error stop '--load-log: Bereiche nicht geschachtelt'
        call system_clock(now)
        elapsed(current) = elapsed(current) + now - stamp
        stamp = now
        current = scope%previous
        depth = depth - 1
        scope%level = 0
    end subroutine load_leave

    subroutine load_log_finish()
        integer(int64) :: now
        integer :: i, status

        if (.not. load_log_active()) return
        if (depth /= 0) error stop '--load-log: offener Bereich am ersten Bild'
        call system_clock(now)
        elapsed(current) = elapsed(current) + now - stamp
        !$omp atomic write
        active = .false.
        do i = 1, size(NAMES)
            write(log_unit, '(a,",",es24.16e3,",",i0)', decimal='point', iostat=status) &
                trim(NAMES(i)), real(elapsed(i), real64) / real(rate, real64), calls(i)
            if (status /= 0) error stop '--load-log: Schreibfehler'
        end do
        write(log_unit, '(a,",",es24.16e3,",0")', decimal='point', iostat=status) &
            'total', real(now - started, real64) / real(rate, real64)
        if (status /= 0) error stop '--load-log: Schreibfehler'
        if (.not. stream_close_checked(log_unit, log_path)) error stop '--load-log: unvollständig geschrieben (Platte voll?)'
    end subroutine load_log_finish
end module load_timing
