! Area: core
! Modultest für die Plätze der Aufträge (job_control.f90): Der Platz der Skript-API (JOB_SCRIPT, Vorgabe ohne
! Angabe) und der des Exports (JOB_ASSET_EXPORT) laufen gleichzeitig mit eigener Nummer, eigener Kennung und
! eigenem Code; ein Stopp trifft nur die Gruppe des eigenen Platzes (samt Enkel), ein laufender Auftrag sperrt nur
! seinen Platz. Dazu geerbte Ausgabe (inherit_output), unbekannte Plätze, job_await und job_shutdown je Platz und
! für alle (Rückgabe ended), Zustand bei erschöpften Deskriptoren (ein Fehler beim Lesen gilt nie als
! Ende; das Ende kommt über waitid, nicht über /proc). Startet nur /bin/sh und sleep.
program job_control_check
    use, intrinsic :: iso_c_binding, only: c_int, c_int64_t
    use :: job_control, only: JOB_ASSET_EXPORT, JOB_HANDLES, JOB_SCRIPT, job_await, job_exit_code, job_forget, &
        job_identity, job_pid, job_shutdown, job_start, job_state, job_stop
    use :: process_control, only: PROCESS_FINISHED, PROCESS_NONE, PROCESS_RUNNING, process_default_child_signal
    use :: sdl3_stdinc, only: uint32
    use :: sdl3_timer, only: sdl_delay
    implicit none

    interface
        function c_getpid() bind(C, name="getpid") result(pid)
            import :: c_int
            implicit none
            integer(c_int) :: pid
        end function c_getpid

        ! int getrlimit/setrlimit(int resource, struct rlimit *): rlim_cur, rlim_max als 64-Bit-Zahlen.
        function c_getrlimit(resource, limits) bind(C, name="getrlimit") result(status)
            import :: c_int, c_int64_t
            implicit none
            integer(c_int), value, intent(in) :: resource
            integer(c_int64_t), intent(inout) :: limits(2)
            integer(c_int) :: status
        end function c_getrlimit

        function c_setrlimit(resource, limits) bind(C, name="setrlimit") result(status)
            import :: c_int, c_int64_t
            implicit none
            integer(c_int), value, intent(in) :: resource
            integer(c_int64_t), intent(in) :: limits(2)
            integer(c_int) :: status
        end function c_setrlimit
    end interface

    integer(c_int), parameter :: LIMIT_OPEN_FILES = 7_c_int
    integer, parameter :: MOST_UNITS = 256

    character(len=*), parameter :: SHELL = '/bin/sh'
    character(len=*), parameter :: DIR = 'build/tmp/job_control_check'
    character(len=*), parameter :: LOG = DIR // '/job.log'
    character(len=*), parameter :: RELEASE = DIR // '/release'
    character(len=*), parameter :: GRANDCHILD = DIR // '/grandchild.pid'
    character(len=*), parameter :: OWN_OUT = DIR // '/own_stdout.txt', CHILD_OUT = DIR // '/child_stdout.txt'

    character(len=:), allocatable :: error, own_link, child_link
    integer :: failures, script_pid, export_pid, grandchild_pid, unit, status, units(MOST_UNITS), opened, i
    integer(c_int) :: script_identity, export_identity
    integer(c_int64_t) :: saved_limits(2), low_limits(2)
    logical :: ok, ended, stays_running

    failures = 0
    call process_default_child_signal()
    call execute_command_line('rm -rf ' // DIR // ' && mkdir -p ' // DIR)

    ! --- Unbekannte Plätze -----------------------------------------------------------------------------------------
    call check('Platz 0: Start abgelehnt', .not. job_start(SHELL, '-c' // char(10) // 'exit 0', LOG, error, 0))
    call check('Platz 0: Ursache genannt', index(error, 'Platz') > 0)
    call check('Platz außerhalb: Start abgelehnt', &
               .not. job_start(SHELL, '-c' // char(10) // 'exit 0', LOG, error, JOB_HANDLES + 1))
    call check('Platz außerhalb: kein Zustand', job_state(JOB_HANDLES + 1) == PROCESS_NONE)
    call check('Platz außerhalb: keine Nummer', job_pid(JOB_HANDLES + 1) == -1)
    call check('Platz außerhalb: kein Stopp', .not. job_stop(.true., error, JOB_HANDLES + 1))
    call check('Platz außerhalb: kein Freigeben', .not. job_forget(error, JOB_HANDLES + 1))
    call check('Platz außerhalb: Warten sofort fertig', job_await(0, JOB_HANDLES + 1))

    ! --- Beide Plätze zugleich; ohne Angabe gilt JOB_SCRIPT ----------------------------------------------------------
    call check('Skriptplatz startet (ohne Angabe)', job_start(SHELL, '-c' // char(10) // &
               'while [ ! -e ' // RELEASE // ' ]; do sleep 0.02; done; exit 7', LOG, error))
    script_pid = job_pid()
    script_identity = job_identity()
    call check('ohne Angabe ist der Skriptplatz', script_pid == job_pid(JOB_SCRIPT) .and. script_pid > 1)
    call check('Exportplatz ist frei', job_state(JOB_ASSET_EXPORT) == PROCESS_NONE .and. job_pid(JOB_ASSET_EXPORT) == -1)
    call check('zweiter Start auf dem Skriptplatz abgelehnt', &
               .not. job_start(SHELL, '-c' // char(10) // 'exit 0', LOG, error, JOB_SCRIPT))
    call check('Ursache „läuft noch“', index(error, 'läuft noch') > 0)
    call check('Exportplatz startet neben dem Skriptplatz (mit Enkel)', job_start(SHELL, '-c' // char(10) // &
               'sleep 30 & echo $! > ' // GRANDCHILD // '; wait', DIR // '/export.log', error, JOB_ASSET_EXPORT))
    export_pid = job_pid(JOB_ASSET_EXPORT)
    export_identity = job_identity(JOB_ASSET_EXPORT)
    call check('eigene Nummern', export_pid > 1 .and. export_pid /= script_pid)
    call check('eigene Kennungen', export_identity > 0 .and. export_identity /= script_identity)
    call check('beide laufen', job_state(JOB_SCRIPT) == PROCESS_RUNNING .and. &
               job_state(JOB_ASSET_EXPORT) == PROCESS_RUNNING)
    call check('Code erst nach dem Ende', job_exit_code(JOB_ASSET_EXPORT) == -1_c_int)
    call check('Enkel des Exports hat seine Nummer geschrieben', wait_for_file(GRANDCHILD, 5000))
    grandchild_pid = read_number(GRANDCHILD)
    call check('Enkel lebt', alive(grandchild_pid))

    ! --- Stopp des Exportplatzes trifft seine Gruppe, nicht den Skriptplatz -------------------------------------------
    call check('Stopp des Exportplatzes', job_stop(.false., error, JOB_ASSET_EXPORT))
    call check('Export endet', job_await(5000, JOB_ASSET_EXPORT))
    call check('Export: Code -15 (SIGTERM)', job_exit_code(JOB_ASSET_EXPORT) == -15_c_int)
    call check('Enkel des Exports ist fort', gone_within(grandchild_pid, 3000))
    call check('Skriptplatz läuft weiter', job_state() == PROCESS_RUNNING .and. job_pid() == script_pid)
    call check('Skriptplatz: dieselbe Kennung', job_identity() == script_identity)
    call check('Skriptplatz: Warten mit Frist endet ohne Ende', .not. job_await(50, JOB_SCRIPT))
    call check('Exportplatz: Freigeben', job_forget(error, JOB_ASSET_EXPORT))
    call check('Exportplatz frei', job_state(JOB_ASSET_EXPORT) == PROCESS_NONE .and. &
               job_identity(JOB_ASSET_EXPORT) == 0_c_int)
    call check('Skriptplatz: Freigeben abgelehnt, solange er läuft', .not. job_forget(error))

    ! --- Geerbte Ausgabe: derselbe Deskriptor 1 wie der Aufrufer, keine Ausgabedatei nötig ---------------------------
    call check('ohne Datei und ohne Erben abgelehnt', &
               .not. job_start(SHELL, '-c' // char(10) // 'exit 0', '', error, JOB_ASSET_EXPORT))
    call check('Ursache „Ausgabedatei fehlt“', index(error, 'Ausgabedatei fehlt') > 0)
    call check('geerbte Ausgabe startet ohne Datei', job_start(SHELL, '-c' // char(10) // &
               'readlink /proc/$$/fd/1 > ' // CHILD_OUT // '; exit 0', '', error, JOB_ASSET_EXPORT, &
               inherit_output=.true.))
    call check('geerbte Ausgabe: Ende', job_await(5000, JOB_ASSET_EXPORT))
    call check('geerbte Ausgabe: Code 0', job_exit_code(JOB_ASSET_EXPORT) == 0_c_int)
    call execute_command_line('readlink /proc/' // number_text(int(c_getpid())) // '/fd/1 > ' // OWN_OUT, &
                              exitstat=status)
    own_link = read_line(OWN_OUT)
    child_link = read_line(CHILD_OUT)
    call check('geerbte Ausgabe: dieselbe Standardausgabe', len(own_link) > 0 .and. own_link == child_link)
    call check('Exportplatz: Freigeben nach geerbter Ausgabe', job_forget(error, JOB_ASSET_EXPORT))

    ! --- Code des Skriptplatzes, danach eigener Code am Exportplatz -------------------------------------------------
    open (newunit=unit, file=RELEASE, action='write', status='replace')
    close (unit)
    call check('Skriptplatz endet nach der Freigabe', job_await(5000))
    call check('Skriptplatz: Code 7', job_exit_code() == 7_c_int)
    call check('Exportplatz: Code 3', job_start(SHELL, '-c' // char(10) // 'exit 3', LOG, error, JOB_ASSET_EXPORT))
    call check('Exportplatz: Ende', job_await(5000, JOB_ASSET_EXPORT))
    call check('beide Codes getrennt', job_exit_code(JOB_ASSET_EXPORT) == 3_c_int .and. job_exit_code() == 7_c_int)
    call check('beide freigegeben', job_forget(error) .and. job_forget(error, JOB_ASSET_EXPORT))

    ! --- job_shutdown je Platz und für alle --------------------------------------------------------------------------
    call check('Skriptplatz: langer Auftrag', job_start(SHELL, '-c' // char(10) // 'sleep 30', LOG, error))
    call check('Exportplatz: langer Auftrag', &
               job_start(SHELL, '-c' // char(10) // 'sleep 30', LOG, error, JOB_ASSET_EXPORT))
    script_pid = job_pid()
    export_pid = job_pid(JOB_ASSET_EXPORT)
    call job_shutdown(JOB_ASSET_EXPORT)
    call check('Abbau eines Platzes: Exportplatz frei', job_state(JOB_ASSET_EXPORT) == PROCESS_NONE)
    call check('Abbau eines Platzes: Export fort', gone_within(export_pid, 3000))
    call check('Abbau eines Platzes: Skriptplatz läuft weiter', job_state() == PROCESS_RUNNING)
    call check('Exportplatz: neuer Auftrag nach dem Abbau', &
               job_start(SHELL, '-c' // char(10) // 'sleep 30', LOG, error, JOB_ASSET_EXPORT))
    export_pid = job_pid(JOB_ASSET_EXPORT)
    call job_shutdown(ended=ended)
    call check('Abbau aller: Ende bestätigt', ended)
    call check('Abbau aller: beide frei', job_state() == PROCESS_NONE .and. job_state(JOB_ASSET_EXPORT) == PROCESS_NONE)
    call check('Abbau aller: beide Prozesse fort', gone_within(script_pid, 3000) .and. gone_within(export_pid, 3000))

    ! --- Erschöpfte Deskriptoren: Der laufende Auftrag bleibt laufend, und der Abbau beendet ihn ----------------------
    call check('langer Auftrag für die Deskriptorprobe', job_start(SHELL, '-c' // char(10) // 'sleep 30', LOG, error))
    script_pid = job_pid()
    saved_limits = 0_c_int64_t
    call check('Grenze der Deskriptoren lesbar', c_getrlimit(LIMIT_OPEN_FILES, saved_limits) == 0_c_int)
    low_limits = [64_c_int64_t, saved_limits(2)]
    call check('Grenze auf 64 gesenkt', c_setrlimit(LIMIT_OPEN_FILES, low_limits) == 0_c_int)
    opened = 0
    do i = 1, MOST_UNITS
        open (newunit=units(i), file='/dev/null', action='read', status='old', iostat=status)
        if (status /= 0) exit
        opened = i
    end do
    stays_running = .true.
    do i = 1, 20
        if (job_state() /= PROCESS_RUNNING) stays_running = .false.
        call sdl_delay(5_uint32)
    end do
    call job_shutdown(JOB_SCRIPT, ended)
    do i = 1, opened
        close (units(i))
    end do
    call check('Grenze zurück', c_setrlimit(LIMIT_OPEN_FILES, saved_limits) == 0_c_int)
    call check('Deskriptoren erschöpft (die Probe greift)', opened < MOST_UNITS)
    call check('ohne freie Deskriptoren läuft der Auftrag weiter', stays_running)
    call check('ohne freie Deskriptoren: Abbau bestätigt', ended .and. job_state() == PROCESS_NONE)
    call check('ohne freie Deskriptoren: Prozess fort', gone_within(script_pid, 3000))

    call execute_command_line('rm -rf ' // DIR)
    if (failures == 0) then
        print '(a)', 'job_control_check: alle Prüfungen bestanden'
    else
        print '(a, i0, a)', 'job_control_check: ', failures, ' Fehler'
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(a)', 'FEHLER: ' // label
        end if
    end subroutine check

    ! Ob es den Prozess pid gibt und er kein Zombie ist (/proc/<pid>/stat, drittes Feld).
    function alive(pid) result(living)
        integer, intent(in) :: pid
        logical :: living

        character(len=512) :: line
        integer :: unit, status, close_paren

        living = .false.
        if (pid <= 1) return
        open (newunit=unit, file='/proc/' // number_text(pid) // '/stat', action='read', status='old', iostat=status)
        if (status /= 0) return
        read (unit, '(a)', iostat=status) line
        close (unit)
        if (status /= 0) return
        close_paren = index(line, ')', back=.true.)
        if (close_paren == 0) return
        living = line(close_paren + 2:close_paren + 2) /= 'Z'
    end function alive

    function gone_within(pid, milliseconds) result(gone)
        integer, intent(in) :: pid, milliseconds
        logical :: gone

        integer :: waited

        waited = 0
        gone = .not. alive(pid)
        do while (.not. gone .and. waited < milliseconds)
            call sdl_delay(10_uint32)
            waited = waited + 10
            gone = .not. alive(pid)
        end do
    end function gone_within

    function wait_for_file(path, milliseconds) result(found)
        character(len=*), intent(in) :: path
        integer, intent(in) :: milliseconds
        logical :: found

        integer :: waited

        waited = 0
        inquire (file=path, exist=found)
        do while (.not. found .and. waited < milliseconds)
            call sdl_delay(10_uint32)
            waited = waited + 10
            inquire (file=path, exist=found)
        end do
        ! Die Shell schreibt die Zeile nach dem Anlegen; einen Augenblick für den Inhalt.
        if (found) call sdl_delay(50_uint32)
    end function wait_for_file

    function read_number(path) result(value)
        character(len=*), intent(in) :: path
        integer :: value

        integer :: unit, status

        value = -1
        open (newunit=unit, file=path, action='read', status='old', iostat=status)
        if (status /= 0) return
        read (unit, *, iostat=status) value
        close (unit)
        if (status /= 0) value = -1
    end function read_number

    function read_line(path) result(text)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: text

        character(len=4096) :: line
        integer :: unit, status

        text = ''
        open (newunit=unit, file=path, action='read', status='old', iostat=status)
        if (status /= 0) return
        read (unit, '(a)', iostat=status) line
        close (unit)
        if (status == 0) text = trim(line)
    end function read_line

    function number_text(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text

        character(len=16) :: buffer

        write (buffer, '(i0)') value
        text = trim(buffer)
    end function number_text

end program job_control_check
