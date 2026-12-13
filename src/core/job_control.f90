! Ein Auftrag der Engine: ein Werkzeug als Kind neben dem Spielplatz von process_control.f90. Es läuft in
! einer eigenen Sitzung (setsid aus util-linux vor dem Programm, ohne Shell), seine Standard- und Fehlerausgabe gehen in
! eine Datei, die Standardeingabe ist leer. Stoppen trifft die ganze Prozessgruppe des Auftrags (auch Enkel wie fpm und
! gfortran unter build.sh), nie die des Aufrufers. Endet der Auftrag (auch durch einen Absturz), beendet die Engine
! übrig gebliebene Glieder seiner Gruppe, bevor sie ihn einsammelt; so bleiben weder Waisen noch Zombies. Je Platz
! (handle) höchstens ein Auftrag: JOB_SCRIPT gehört der Skript-API (api_process.f90, nur im Entwicklungsmodus),
! JOB_ASSET_EXPORT dem Export in app/main.f90. Jeder Platz hat eigene Nummer, eigenen Code und eigenen
! Stopp; ein Platz sieht den anderen nie.
module job_control
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_int, c_int32_t, c_int64_t, c_loc, &
        c_null_char, c_null_ptr, c_ptr
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_process, only: PROP_CREATE_ARGS, PROP_CREATE_STDERR_TO_STDOUT, PROP_CREATE_STDIN, PROP_CREATE_STDOUT, &
        PROP_CREATE_STDOUT_SOURCE, PROP_PROCESS_PID, SDL_PROCESS_STDIO_NULL, SDL_PROCESS_STDIO_REDIRECT, &
        sdl_close_io, sdl_create_properties_id, sdl_destroy_properties_id, sdl_get_number_property_id, &
        sdl_io_from_file, sdl_process_create_with_properties, sdl_process_destroy, sdl_process_properties_id, &
        sdl_process_wait, sdl_set_boolean_property_id, sdl_set_number_property_id, sdl_set_pointer_property_id
    use :: process_control, only: PROCESS_EXIT_UNKNOWN, PROCESS_FINISHED, PROCESS_NONE, PROCESS_RUNNING, &
        process_argument_vector, process_child_ended
    use :: sdl3_stdinc, only: uint32, uint64
    use :: sdl3_timer, only: sdl_delay, sdl_get_ticks
    implicit none
    private

    public :: job_start, job_state, job_exit_code, job_stop, job_forget, job_shutdown, job_pid, job_identity, job_await

    ! Die Plätze. Ohne Angabe meint jede Funktion JOB_SCRIPT (die Skript-API und ihre Aufrufer bleiben unverändert).
    integer, parameter, public :: JOB_SCRIPT = 1, JOB_ASSET_EXPORT = 2, JOB_HANDLES = 2

    ! Code eines Auftrags, dessen Ende die Engine nicht einsammeln konnte (der Kern hat das Kind selbst eingesammelt,
    ! weil SIGCHLD ignoriert ist): derselbe Wert wie beim Spielplatz (-256; echte Codes -64 … 255).
    integer(c_int), parameter, public :: JOB_EXIT_UNKNOWN = PROCESS_EXIT_UNKNOWN
    ! Die drei eigenen Argumente vor dem Programm (-w, --, Programm) zählen nicht gegen die Grenze des Aufrufers.
    integer, parameter :: OWN_ARGUMENTS = 3
    ! Zeitgrenzen beim Engine-Ende: so lange nach SIGTERM, dann nach SIGKILL (Millisekunden).
    integer, parameter :: SHUTDOWN_TERM_MS = 2000, SHUTDOWN_KILL_MS = 1000

    ! Signale (Linux): geordnet und sofort.
    integer(c_int), parameter :: SIGNAL_TERM = 15_c_int, SIGNAL_KILL = 9_c_int
    ! Wer dem Programm die eigene Sitzung gibt (util-linux; -w wartet, falls setsid doch einmal einen neuen Prozess
    ! anlegen muss, und gibt dessen Code weiter).
    character(len=*), parameter :: SESSION_PROGRAM = 'setsid'

    ! Ein Platz. Die Angaben gelten bis job_forget beziehungsweise job_shutdown und überstehen Weltleeren und F5.
    type :: job_place
        type(c_ptr) :: process = c_null_ptr
        logical :: running = .false.
        logical :: exit_known = .false.
        integer(c_int) :: exit = -1_c_int
        integer(c_int) :: serial = 0_c_int
        ! Prozessnummer des Kindes; nach setsid ist sie auch die Nummer seiner Gruppe und Sitzung.
        integer(c_int) :: leader = -1_c_int
    end type job_place

    type(job_place), save :: places(JOB_HANDLES)
    ! Kennungen zählen über alle Plätze, damit zwei Aufträge nie dieselbe tragen (next_serial).
    integer(c_int), save :: job_serial = 0_c_int

    interface
        ! int kill(pid_t pid, int sig): pid < 0 trifft die Prozessgruppe -pid.
        function c_kill(pid, signal) bind(C, name="kill") result(status)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: pid, signal
            integer(c_int) :: status
        end function c_kill

        ! pid_t getpgid(pid_t pid): Prozessgruppe eines Prozesses (auch eines noch nicht eingesammelten Zombies).
        function c_getpgid(pid) bind(C, name="getpgid") result(group)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: pid
            integer(c_int) :: group
        end function c_getpgid

        ! int access(const char *path, int mode): mode 1 (X_OK) prüft das Ausführungsrecht; 0 bei Erfolg.
        function c_access(path, mode) bind(C, name="access") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value, intent(in) :: mode
            integer(c_int) :: status
        end function c_access

        ! pid_t getpgrp(void): die eigene Prozessgruppe (nie als Ziel eines Stopps).
        function c_getpgrp() bind(C, name="getpgrp") result(group)
            import :: c_int
            implicit none
            integer(c_int) :: group
        end function c_getpgrp

        ! int fflush(FILE *): mit NULL leert es alle Ströme der C-Bibliothek (LuaJIT print, SDL_Log auf stdout).
        function c_fflush(stream) bind(C, name="fflush") result(status)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: stream
            integer(c_int) :: status
        end function c_fflush

    end interface


contains

    ! Startet executable mit der Argumentliste arguments (ein Argument je Zeile, ohne Shell) als Auftrag in eigener
    ! Sitzung auf dem Platz handle (Vorgabe JOB_SCRIPT); Standard- und Fehlerausgabe schreiben in log_path (angelegt
    ! oder geleert; der Ordner muss bestehen). Mit inherit_output wahr erben sie stattdessen die Ausgabe des Aufrufers,
    ! und log_path bleibt unbenutzt (der Export von --reload-assets-at schreibt so wie vorher ins Protokoll des Laufs).
    ! Ein laufender Auftrag auf demselben Platz wird abgelehnt, ein beendeter zuvor freigegeben; andere Plätze bleiben
    ! unberührt. ok ist falsch bei einem Fehler, dessen Ursache dann in error steht.
    function job_start(executable, arguments, log_path, error, handle, inherit_output) result(ok)
        character(len=*), intent(in) :: executable, arguments, log_path
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: handle
        logical, intent(in), optional :: inherit_output
        logical :: ok

        character(kind=c_char), allocatable, target :: strings(:, :)
        type(c_ptr), allocatable, target :: argv(:)
        character(len=:), allocatable :: wrapper, target_path, list
        type(c_ptr) :: stream, started
        integer(c_int32_t) :: properties
        integer :: p
        logical :: made, inherit

        ok = .false.
        error = ''
        p = place_of(handle)
        if (p == 0) then
            error = 'Auftrag: Diesen Platz gibt es nicht.'
            return
        end if
        inherit = .false.
        if (present(inherit_output)) inherit = inherit_output
        if (c_associated(places(p)%process)) then
            if (job_state(p) == PROCESS_RUNNING) then
                error = 'Auftrag: Es läuft noch ein Auftrag; erst stoppen oder auf sein Ende warten.'
                return
            end if
            call release(p)
        end if
        if (.not. inherit) then
            if (len_trim(log_path) == 0) then
                error = 'Auftrag: Die Ausgabedatei fehlt.'
                return
            end if
            if (index(log_path, c_null_char) > 0) then
                error = 'Auftrag: Der Pfad der Ausgabedatei enthält ein Nullzeichen.'
                return
            end if
        end if
        if (len_trim(executable) == 0) then
            error = 'Auftrag: Das Programm fehlt.'
            return
        end if
        call find_program(trim(executable), target_path)
        if (len(target_path) == 0) then
            error = 'Auftrag: Das Programm ' // trim(executable) // ' gibt es nicht oder es ist nicht ausführbar.'
            return
        end if
        call find_program(SESSION_PROGRAM, wrapper)
        if (len(wrapper) == 0) then
            error = 'Auftrag: ' // SESSION_PROGRAM // ' (util-linux) fehlt im Suchpfad; ohne eigene Sitzung startet ' // &
                'kein Auftrag.'
            return
        end if

        ! setsid -w -- Programm Argumente: setsid macht den Prozess zum Anführer einer neuen Sitzung und ersetzt sich
        ! durch das Programm (ohne neuen Prozess, weil SDL das Kind nicht als Gruppenanführer startet).
        list = '-w' // char(10) // '--' // char(10) // target_path
        if (len(arguments) > 0) list = list // char(10) // arguments
        if (.not. process_argument_vector(wrapper, list, strings, argv, error, OWN_ARGUMENTS)) then
            error = 'Auftrag: ' // strip_prefix(error)
            return
        end if

        stream = c_null_ptr
        if (.not. inherit) then
            stream = sdl_io_from_file(trim(log_path) // c_null_char, 'w' // c_null_char)
            if (.not. c_associated(stream)) then
                error = 'Auftrag: Die Ausgabedatei ' // trim(log_path) // ' lässt sich nicht anlegen: ' // sdl_reason()
                deallocate (argv, strings)
                return
            end if
        end if
        properties = sdl_create_properties_id()
        if (properties == 0_c_int32_t) then
            error = 'Auftrag: SDL_CreateProperties: ' // sdl_reason()
            if (c_associated(stream)) then
                if (sdl_close_io(stream)) continue
            end if
            deallocate (argv, strings)
            return
        end if
        started = c_null_ptr
        made = logical(sdl_set_pointer_property_id(properties, PROP_CREATE_ARGS, argv_address(argv)))
        if (made) made = logical(sdl_set_number_property_id(properties, PROP_CREATE_STDIN, SDL_PROCESS_STDIO_NULL))
        ! Ohne Angabe erben Standard- und Fehlerausgabe die des Aufrufers (Vorgabe von SDL).
        if (.not. inherit) then
            if (made) made = logical(sdl_set_number_property_id(properties, PROP_CREATE_STDOUT, &
                                                                SDL_PROCESS_STDIO_REDIRECT))
            if (made) made = logical(sdl_set_pointer_property_id(properties, PROP_CREATE_STDOUT_SOURCE, stream))
            if (made) made = logical(sdl_set_boolean_property_id(properties, PROP_CREATE_STDERR_TO_STDOUT, &
                                                                 .true._c_bool))
        end if
        if (made) then
            ! Geerbte Ausgabe: Was die Engine bis hier gedruckt und gepuffert hat, steht vor der des Kindes (sonst kam
            ! bei umgeleiteter Ausgabe die Zeile des Kindes vor früheren Zeilen der Engine).
            if (inherit) then
                flush (output_unit)
                flush (error_unit)
                if (c_fflush(c_null_ptr) /= 0_c_int) continue
            end if
            started = sdl_process_create_with_properties(properties)
            if (.not. c_associated(started)) error = 'Auftrag: Das Programm ließ sich nicht starten: ' // sdl_reason()
        else
            error = 'Auftrag: Eigenschaften des Starts: ' // sdl_reason()
        end if
        call sdl_destroy_properties_id(properties)
        ! Das Kind hält seine eigene Kopie des Deskriptors; der Strom des Aufrufers schließt sofort (SDL_process.h).
        if (c_associated(stream)) then
            if (sdl_close_io(stream)) continue
        end if
        deallocate (argv, strings)
        if (len(error) > 0) return

        places(p)%process = started
        places(p)%leader = int(sdl_get_number_property_id(sdl_process_properties_id(started), PROP_PROCESS_PID, &
                                                          -1_c_int64_t), c_int)
        places(p)%running = .true.
        places(p)%exit_known = .false.
        places(p)%exit = -1_c_int
        places(p)%serial = next_serial()
        ok = .true.
    end function job_start

    ! Zustand des Auftrags auf dem Platz handle, ohne zu warten: PROCESS_NONE, PROCESS_RUNNING oder PROCESS_FINISHED
    ! (ein unbekannter Platz: PROCESS_NONE). Darf je Schritt laufen (ein Systemaufruf waitid ohne Einsammeln, kein /proc:
    ! Das Ende steht so auch in einem fremden PID-Namensraum und ohne freie Deskriptoren fest). Ist das Kind beendet,
    ! aber noch nicht eingesammelt, beendet der Aufruf zuerst übrig gebliebene Glieder seiner Gruppe (die Nummer kann
    ! noch niemand anderes tragen) und sammelt es dann über SDL ein. Voraussetzung: Niemand außer SDL sammelt das Kind
    ! ein. Ist SIGCHLD ignoriert, tut es der Kern (waitid: ECHILD); dann gilt der Auftrag als beendet mit
    ! JOB_EXIT_UNKNOWN, und es gibt kein Aufräumen der Gruppe.
    function job_state(handle) result(state)
        integer, intent(in), optional :: handle
        integer :: state

        integer(c_int) :: code
        integer :: p
        logical :: ended, lost

        state = PROCESS_NONE
        p = place_of(handle)
        if (p == 0) return
        if (.not. c_associated(places(p)%process)) return
        if (places(p)%running) then
            if (places(p)%leader > 1) then
                ended = child_ended(p, lost)
                if (lost) then
                    ! ECHILD: Der Kern hat das Kind schon eingesammelt (SIGCHLD ignoriert). Es gilt als beendet, Code
                    ! unbekannt, und seine Nummer ist nie mehr Ziel.
                    places(p)%running = .false.
                    places(p)%exit = JOB_EXIT_UNKNOWN
                    places(p)%exit_known = .true.
                    places(p)%leader = -1_c_int
                else if (ended) then
                    ! Das Kind ist beendet, aber noch nicht eingesammelt: Seine Nummer ist sicher festgehalten, also
                    ! darf die Gruppe (übrige Enkel) noch ein Signal bekommen, dann sammelt SDL ein.
                    if (signal_group(p, SIGNAL_KILL, .true.)) continue
                    code = -1_c_int
                    if (logical(sdl_process_wait(places(p)%process, .true._c_bool, code))) then
                        places(p)%running = .false.
                        places(p)%exit = code
                        places(p)%exit_known = .true.
                    end if
                end if
            else
                ! Ohne bekannte Nummer bleibt nur SDL selbst (ohne Aufräumen der Gruppe).
                code = -1_c_int
                if (logical(sdl_process_wait(places(p)%process, .false._c_bool, code))) then
                    places(p)%running = .false.
                    places(p)%exit = code
                    places(p)%exit_known = .true.
                end if
            end if
        end if
        if (places(p)%running) then
            state = PROCESS_RUNNING
        else
            state = PROCESS_FINISHED
        end if
    end function job_state

    ! Code des beendeten Auftrags auf dem Platz handle (bei einem Signal der negative Signalwert, JOB_EXIT_UNKNOWN,
    ! wenn der Kern ihn eingesammelt hat); -1, solange er läuft oder keiner geführt wird; deshalb nur nach
    ! PROCESS_FINISHED als Code lesen.
    function job_exit_code(handle) result(code)
        integer, intent(in), optional :: handle
        integer(c_int) :: code

        integer :: p

        code = -1_c_int
        p = place_of(handle)
        if (p == 0) return
        if (.not. c_associated(places(p)%process)) return
        if (.not. places(p)%exit_known) return
        code = places(p)%exit
    end function job_exit_code

    ! Bittet den laufenden Auftrag auf dem Platz handle samt seiner Gruppe zu enden (force false: SIGTERM, true:
    ! SIGKILL). Blockiert nicht; das Ende zeigt der nächste job_state. ok ist falsch ohne laufenden Auftrag oder wenn das
    ! Signal scheitert.
    function job_stop(force, error, handle) result(ok)
        logical, intent(in) :: force
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: handle
        logical :: ok

        integer :: p

        ok = .false.
        error = ''
        p = place_of(handle)
        if (p == 0) then
            error = 'Auftrag: Diesen Platz gibt es nicht.'
            return
        end if
        if (.not. c_associated(places(p)%process)) then
            error = 'Auftrag: Es läuft kein Auftrag.'
            return
        end if
        if (job_state(p) /= PROCESS_RUNNING) then
            error = 'Auftrag: Der Auftrag ist bereits beendet.'
            return
        end if
        if (force) then
            ok = signal_group(p, SIGNAL_KILL, .false.)
        else
            ok = signal_group(p, SIGNAL_TERM, .false.)
        end if
        if (.not. ok) error = 'Auftrag: Das Signal an den Auftrag ließ sich nicht senden.'
    end function job_stop

    ! Gibt einen beendeten Auftrag auf dem Platz handle frei und vergisst seinen Code; ein laufender wird abgelehnt.
    ! Ohne Auftrag ohne Wirkung und Erfolg.
    function job_forget(error, handle) result(ok)
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: handle
        logical :: ok

        integer :: p

        ok = .true.
        error = ''
        p = place_of(handle)
        if (p == 0) then
            error = 'Auftrag: Diesen Platz gibt es nicht.'
            ok = .false.
            return
        end if
        if (.not. c_associated(places(p)%process)) return
        if (job_state(p) == PROCESS_RUNNING) then
            error = 'Auftrag: Der Auftrag läuft noch; erst stoppen oder auf sein Ende warten.'
            ok = .false.
            return
        end if
        call release(p)
    end function job_forget

    ! Prozessnummer des Auftrags auf dem Platz handle (Prüfungen, Meldungen); -1 ohne Auftrag.
    function job_pid(handle) result(pid)
        integer, intent(in), optional :: handle
        integer :: pid

        integer :: p

        pid = -1
        p = place_of(handle)
        if (p == 0) return
        if (c_associated(places(p)%process)) pid = int(places(p)%leader)
    end function job_pid

    ! Kennung des Auftrags auf dem Platz handle bis zu seiner Freigabe (über alle Plätze eindeutig); 0 ohne Auftrag.
    function job_identity(handle) result(identity)
        integer, intent(in), optional :: handle
        integer(c_int) :: identity

        integer :: p

        identity = 0_c_int
        p = place_of(handle)
        if (p == 0) return
        if (c_associated(places(p)%process)) identity = places(p)%serial
    end function job_identity

    ! Wartet höchstens milliseconds (in Schritten von 1 ms), bis job_state(handle) das Ende sieht; wahr, wenn der
    ! Auftrag beendet ist oder keiner läuft. Für Aufrufer, die an einer Stelle warten müssen (--reload-assets-at).
    function job_await(milliseconds, handle) result(ended)
        integer, intent(in) :: milliseconds
        integer, intent(in), optional :: handle
        logical :: ended

        integer :: p

        ended = .true.
        p = place_of(handle)
        if (p == 0) return
        ended = ended_within(p, milliseconds)
    end function job_await

    ! Am Ende der Engine (engine_frame%engine_stop, neben process_shutdown) für jeden Platz, mit handle nur für diesen:
    ! einen laufenden Auftrag samt Gruppe beenden (SIGTERM, nach SHUTDOWN_TERM_MS SIGKILL, danach höchstens
    ! SHUTDOWN_KILL_MS warten), einsammeln und freigeben, damit weder Prozess noch Zombie zurückbleibt. Ohne Auftrag
    ! ohne Wirkung. ended (wahlweise) ist falsch, wenn ein Ende nach beiden Fristen nicht feststeht; dieser Platz bleibt
    ! dann belegt.
    subroutine job_shutdown(handle, ended)
        integer, intent(in), optional :: handle
        logical, intent(out), optional :: ended

        integer :: p
        logical :: all_ended

        all_ended = .true.
        if (present(handle)) then
            p = place_of(handle)
            if (p /= 0) all_ended = shut_down(p)
        else
            do p = 1, JOB_HANDLES
                if (.not. shut_down(p)) all_ended = .false.
            end do
        end if
        if (present(ended)) ended = all_ended
    end subroutine job_shutdown

    ! Beendet und gibt den Platz p frei (job_shutdown); falsch, wenn das Ende nach beiden Fristen nicht feststeht. Dann
    ! bleibt der Platz belegt (job_state meldet weiter PROCESS_RUNNING), statt einen lebenden Prozess zu vergessen.
    function shut_down(p) result(ended)
        integer, intent(in) :: p
        logical :: ended

        ended = .true.
        if (.not. c_associated(places(p)%process)) return
        if (job_state(p) == PROCESS_RUNNING) then
            if (signal_group(p, SIGNAL_TERM, .false.)) continue
            ended = ended_within(p, SHUTDOWN_TERM_MS)
            if (.not. ended) then
                if (signal_group(p, SIGNAL_KILL, .false.)) continue
                ended = ended_within(p, SHUTDOWN_KILL_MS)
            end if
        end if
        if (ended) call release(p)
    end function shut_down

    ! Die nächste Kennung: nach dem Überlauf wieder ab 1, aber nie eine, die ein anderer belegter Platz noch trägt.
    function next_serial() result(serial)
        integer(c_int) :: serial

        do
            if (job_serial == huge(job_serial)) job_serial = 0_c_int
            job_serial = job_serial + 1_c_int
            if (.not. any(places%serial == job_serial)) exit
        end do
        serial = job_serial
    end function next_serial

    ! Ob das Kind des Platzes p beendet ist, ohne es einzusammeln (process_child_ended: waitid mit WNOWAIT).
    ! lost: Der Kern hat es schon eingesammelt (ECHILD, SIGCHLD ignoriert). Ein Fehler gilt nie als Ende.
    function child_ended(p, lost) result(ended)
        integer, intent(in) :: p
        logical, intent(out) :: lost
        logical :: ended

        ended = process_child_ended(places(p)%leader, lost)
    end function child_ended

    ! Index des Platzes handle (ohne Angabe JOB_SCRIPT); 0 für einen unbekannten.
    pure function place_of(handle) result(p)
        integer, intent(in), optional :: handle
        integer :: p

        p = JOB_SCRIPT
        if (present(handle)) p = handle
        if (p < 1 .or. p > JOB_HANDLES) p = 0
    end function place_of

    ! Wartet höchstens milliseconds (in Schritten von 1 ms), bis job_state das Ende sieht; wahr, wenn es kam.
    function ended_within(p, milliseconds) result(ended)
        integer, intent(in) :: p, milliseconds
        logical :: ended

        integer(uint64) :: started

        started = sdl_get_ticks()
        ended = job_state(p) /= PROCESS_RUNNING
        do while (.not. ended)
            if (sdl_get_ticks() - started >= int(max(milliseconds, 0), uint64)) exit
            call sdl_delay(1_uint32)
            ended = job_state(p) /= PROCESS_RUNNING
        end do
    end function ended_within

    ! Gibt das SDL-Objekt des Platzes p frei und setzt seine Angaben zurück.
    subroutine release(p)
        integer, intent(in) :: p

        if (c_associated(places(p)%process)) call sdl_process_destroy(places(p)%process)
        places(p)%process = c_null_ptr
        places(p)%running = .false.
        places(p)%exit_known = .false.
        places(p)%exit = -1_c_int
        places(p)%leader = -1_c_int
        places(p)%serial = 0_c_int
    end subroutine release

    ! Schickt signal an die Gruppe des Auftrags auf dem Platz p, wenn das Kind schon Anführer seiner eigenen Gruppe ist
    ! (nach setsid), sonst nur an das Kind (zwischen Start und setsid steht es noch in der Gruppe des Aufrufers, die nie
    ! ein Ziel ist). quiet: „gibt es nicht mehr“ gilt als Erfolg.
    function signal_group(p, signal, quiet) result(ok)
        integer, intent(in) :: p
        integer(c_int), intent(in) :: signal
        logical, intent(in) :: quiet
        logical :: ok

        integer(c_int) :: group, status, leader

        ok = .false.
        leader = places(p)%leader
        ! 1 ist init; 0 und negative Werte hießen „eigene Gruppe“ oder „alle“ und sind nie ein Ziel.
        if (leader <= 1) return
        group = c_getpgid(leader)
        if (group == leader .and. group /= c_getpgrp()) then
            status = c_kill(-group, signal)
        else if (quiet) then
            ! Beim Aufräumen nach dem Ende gibt es nichts zu tun, wenn das Kind nie Anführer wurde.
            ok = .true.
            return
        else
            status = c_kill(leader, signal)
        end if
        ok = status == 0_c_int .or. quiet
    end function signal_group

    ! Pfad eines Programms: mit Schrägstrich wie angegeben, sonst gesucht in PATH; nur eine ausführbare Datei, kein
    ! Verzeichnis. Leer, wenn nichts gefunden wurde.
    subroutine find_program(name, path)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: path

        character(len=:), allocatable :: search, folder
        integer :: length, status, start, finish
        path = ''
        if (index(name, '/') > 0) then
            if (runnable(name)) path = name
            return
        end if
        call get_environment_variable('PATH', length=length, status=status)
        if (status /= 0 .or. length <= 0) return
        allocate (character(len=length) :: search)
        call get_environment_variable('PATH', value=search, status=status)
        if (status /= 0) return
        start = 1
        do while (start <= len(search))
            finish = index(search(start:), ':')
            if (finish == 0) then
                finish = len(search) + 1
            else
                finish = start + finish - 1
            end if
            folder = search(start:finish - 1)
            if (len(folder) > 0) then
                if (runnable(folder // '/' // name)) then
                    path = folder // '/' // name
                    return
                end if
            end if
            start = finish + 1
        end do
    end subroutine find_program

    ! Ob path eine ausführbare Datei ist (kein Verzeichnis: „path/.“ gibt es nur bei einem Verzeichnis).
    function runnable(path) result(ok)
        character(len=*), intent(in) :: path
        logical :: ok

        logical :: found, folder

        ok = .false.
        inquire (file=path, exist=found)
        if (.not. found) return
        inquire (file=path // '/.', exist=folder)
        if (folder) return
        ok = c_access(path // c_null_char, 1_c_int) == 0_c_int
    end function runnable

    ! Der Zeiger auf die Liste der Argumente, wie ihn SDL_PROP_PROCESS_CREATE_ARGS_POINTER erwartet.
    function argv_address(argv) result(address)
        type(c_ptr), intent(in), target :: argv(:)
        type(c_ptr) :: address

        address = c_loc(argv(1))
    end function argv_address

    ! Fehlertexte von process_control tragen den Vorsatz „Prozess: “; hier heißt er „Auftrag: “.
    function strip_prefix(text) result(rest)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: rest

        if (index(text, 'Prozess: ') == 1) then
            rest = text(10:)
        else
            rest = text
        end if
    end function strip_prefix

    ! Ursache aus SDL; ein leerer Text wird verständlich.
    function sdl_reason() result(text)
        character(len=:), allocatable :: text

        text = sdl_get_error()
        if (len(text) == 0) text = 'unbekannte Ursache'
    end function sdl_reason

end module job_control
