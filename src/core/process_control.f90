! Ein Kindprozess der Engine: starten mit einer Argumentliste, seinen Zustand abfragen, ihn stoppen und freigeben.
! Der Wrapper um die SDL3-Prozess-API (src/bindings/sdl3_process.f90) führt höchstens ein Kind je Prozess; die
! Skriptseite api_process.f90 erlaubt den Start nur im Entwicklungsmodus. Kein Shell-Aufruf: Jedes Argument wird genau
! ein Eintrag der Argumentliste des Kindes. Der Wrapper selbst schreibt nichts aufs Terminal; Ursachen stehen im
! Fehlertext.
! process_start_with fügt ein Rohr für die Standardeingabe des Kindes, zusätzliche
! Umgebungsvariablen hinzu; process_start bleibt unverändert. Wahlweise ein Rohr für die Ausgabe
! des Kindes (Standard- und Fehlerausgabe zusammen), das process_read_output ohne Warten liest.
module process_control
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_f_pointer, c_funptr, c_int, c_int32_t, &
        c_int64_t, c_loc, c_intptr_t, c_long, c_null_char, c_null_funptr, c_null_ptr, c_ptr, c_short, c_size_t
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_process, only: PROP_CREATE_ARGS, PROP_CREATE_ENVIRONMENT, PROP_CREATE_STDIN, PROP_IO_DESCRIPTOR, PROP_PROCESS_PID, &
        PROP_CREATE_STDOUT, PROP_CREATE_STDERR_TO_STDOUT, sdl_process_output, sdl_set_boolean_property_id, &
        SDL_PROCESS_STDIO_APP, SDL_PROCESS_STDIO_INHERITED, sdl_base_path, sdl_create_properties_id, &
        sdl_destroy_properties_id, sdl_environment_create, sdl_environment_destroy, sdl_environment_set, &
        sdl_get_number_property_id, sdl_io_properties_id, sdl_process_properties_id, sdl_process_create, sdl_process_create_with_properties, &
        sdl_process_destroy, sdl_process_input, sdl_process_kill, sdl_process_wait, sdl_set_number_property_id, &
        sdl_set_pointer_property_id
    use :: sdl3_stdinc, only: c_f_str_ptr, uint32, uint64
    use :: sdl3_timer, only: sdl_delay, sdl_get_ticks
    implicit none
    private

    ! Zustand eines Kindes: keines, läuft, beendet (der Code steht dann bereit).
    integer, parameter, public :: PROCESS_NONE = 0, PROCESS_RUNNING = 1, PROCESS_FINISHED = 2
    ! Code eines Kindes, dessen Ende die Engine nicht einsammeln konnte: Der Kern hat es selbst eingesammelt, weil
    ! SIGCHLD ignoriert ist (process_default_child_signal stellt das beim Start zurück; dies ist die zweite Linie). SDL
    ! liefert sonst 0 … 255, bei einem Signal -1 … -64; -255 heißt „weder beendet noch Signal“ und seit SDL 3.4.22 auch
    ! „schon eingesammelt“ (waitpid: ECHILD). Erkannt wird der Fall deshalb vor SDL (process_child_ended), nie an einem
    ! Code von SDL. Gemeinsam für Spielplatz und Auftrag (job_control: JOB_EXIT_UNKNOWN).
    integer(c_int), parameter, public :: PROCESS_EXIT_UNKNOWN = -256_c_int

    public :: process_start, process_state, process_exit_code, process_stop, process_wait, process_forget, &
        process_own_program, process_shutdown, process_start_with, process_stdin_descriptor, process_pid, &
        process_read_output, &
        process_argument_vector, process_child_ended, process_default_child_signal, process_ignore_file_size_signal, &
        process_file_size_limited, &
        process_signal_count, process_replace

    ! Grenzen eines Starts. Mehr Argumente oder längere Zeilen sind ein Fehler, keine stille Kürzung; die Grenzen
    ! reichen für einen Programmpfad und eine Handvoll Schalter.
    integer, parameter :: MAX_ARGUMENTS = 64
    integer, parameter :: MAX_ARGUMENT_BYTES = 4096
    character(len=1), parameter :: NEWLINE = char(10)

    ! Das eine Kind. Die Angaben gelten bis process_forget beziehungsweise process_shutdown und überstehen
    ! Weltleeren und F5 (sie gehören zum Prozess, nicht zur Welt).
    type(c_ptr) :: child = c_null_ptr
    logical :: child_running = .false.
    logical :: exit_known = .false.
    integer(c_int) :: child_exit_code = -1_c_int
    ! Prozessnummer des Kindes aus SDL (-1: keines oder vergessen). Ist das Ende nicht einsammelbar (SIGCHLD ignoriert),
    ! wird sie -1 und ist nie mehr Ziel eines Signals; die Nummer kann dann schon ein fremder Prozess tragen.
    integer(c_int) :: child_pid = -1_c_int
    ! Der Deskriptor des Rohrs zur Standardeingabe des Kindes (-1: keines); der Strom gehört SDL und endet mit dem
    ! Prozessobjekt (process_forget, process_shutdown).
    integer :: stdin_descriptor = -1
    ! Der Deskriptor des Rohrs, aus dem die Ausgabe des Kindes kommt (-1: keines oder zu Ende
    ! gelesen); der Strom gehört SDL wie der der Eingabe.
    integer :: output_descriptor = -1
    ! Wie oft process_stop und process_shutdown SDL_KillProcess gerufen haben (Modultest: kein Signal an eine tote
    ! Nummer).
    integer :: signals_sent = 0
    ! Linux: Nummer von SIGCHLD.
    integer(c_int), parameter :: SIGNAL_CHILD = 17_c_int
    ! Linux: Nummer von SIGXFSZ (Grenze der Dateigröße, RLIMIT_FSIZE, `ulimit -f`).
    integer(c_int), parameter :: SIGNAL_FILE_SIZE = 25_c_int
    ! Linux: Nummer der Grenze RLIMIT_FSIZE für getrlimit.
    integer(c_int), parameter :: RESOURCE_FILE_SIZE = 1_c_int
    ! waitid (Linux): P_PID, WEXITED, WNOHANG, WNOWAIT; errno ECHILD; si_pid steht in siginfo_t bei Byte 16 (Element 5).
    integer(c_int), parameter :: WAIT_P_PID = 1_c_int, WAIT_EXITED = 4_c_int, WAIT_NO_HANG = 1_c_int, &
        WAIT_NO_WAIT = int(z'01000000', c_int), ERRNO_NO_CHILD = 10_c_int
    integer, parameter :: INFO_PID = 5

    type, bind(C) :: poll_entry
        integer(c_int) :: fd
        integer(c_short) :: events
        integer(c_short) :: revents
    end type poll_entry
    integer(c_short), parameter :: POLL_IN = 1_c_short

    interface
        function c_poll(fds, count, timeout) bind(C, name="poll") result(ready)
            import :: c_int, c_long, poll_entry
            implicit none
            type(poll_entry), intent(inout) :: fds(*)
            integer(c_long), value, intent(in) :: count
            integer(c_int), value, intent(in) :: timeout
            integer(c_int) :: ready
        end function c_poll

        function c_read(fd, buffer, count) bind(C, name="read") result(got)
            import :: c_char, c_int, c_long, c_size_t
            implicit none
            integer(c_int), value, intent(in) :: fd
            character(kind=c_char), intent(out) :: buffer(*)
            integer(c_size_t), value, intent(in) :: count
            integer(c_long) :: got
        end function c_read

        ! int waitid(idtype_t, id_t, siginfo_t *, int): mit WNOWAIT fragt es nach dem Ende eines eigenen Kindes, ohne es
        ! einzusammeln (das bleibt SDL); unabhängig von /proc, vom PID-Namensraum, von freien Deskriptoren und von der
        ! Fassung von SDL.
        function c_waitid(kind, id, info, options) bind(C, name="waitid") result(status)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: kind, id, options
            integer(c_int), intent(inout) :: info(32)
            integer(c_int) :: status
        end function c_waitid

        ! int *__errno_location(void): die errno der glibc (ECHILD nach waitid).
        function c_errno_location() bind(C, name="__errno_location") result(location)
            import :: c_ptr
            implicit none
            type(c_ptr) :: location
        end function c_errno_location

        ! int getrlimit(int, struct rlimit *): zwei unsigned long, weiche und harte Grenze.
        function c_getrlimit(resource, limits) bind(C, name="getrlimit") result(status)
            import :: c_int, c_long
            implicit none
            integer(c_int), value, intent(in) :: resource
            integer(c_long), intent(out) :: limits(2)
            integer(c_int) :: status
        end function c_getrlimit

        ! int execv(const char *path, char *const argv[]): kehrt nur bei einem Fehler zurück.
        function c_execv(path, argv) bind(C, name="execv") result(status)
            import :: c_char, c_int, c_ptr
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            type(c_ptr), intent(in) :: argv(*)
            integer(c_int) :: status
        end function c_execv

        ! char *strerror(int): die Ursache zu einer errno als Text.
        function c_strerror(number) bind(C, name="strerror") result(text)
            import :: c_int, c_ptr
            implicit none
            integer(c_int), value, intent(in) :: number
            type(c_ptr) :: text
        end function c_strerror

        ! sighandler_t signal(int, sighandler_t): SIG_DFL ist der Nullzeiger.
        function c_signal(number, handler) bind(C, name="signal") result(previous)
            import :: c_funptr, c_int
            implicit none
            integer(c_int), value, intent(in) :: number
            type(c_funptr), value, intent(in) :: handler
            type(c_funptr) :: previous
        end function c_signal
    end interface

contains

    ! Wie process_start, mit Erweiterungen (alle ohne Wirkung, wenn leer beziehungsweise falsch):
    !  - environment: eine Zeile „NAME=WERT“ je Variable, zusätzlich zur Umgebung des Aufrufers (gleicher Name
    !    ersetzt); der Wert darf Leerzeichen und „=“ enthalten, der Name nicht „=“; höchstens 64 Zeilen.
    !    Deskriptoren erbt das Kind nie: SDL schließt im Kind jeden außer 0, 1 und 2 (geprüft); Speicher und
    !    Rohr des Kindes öffnet es selbst über /proc/<Elternprozess>/fd/<n> (shared_image_attach_peer,
    !    embed_open_peer).
    !  - stdin_pipe: die Standardeingabe des Kindes ist ein Rohr; process_stdin_descriptor nennt das Schreibende
    !    (Eigentum von SDL, endet mit process_forget).
    !  - output_pipe: Standard- und Fehlerausgabe des Kindes gehen in ein Rohr, das
    !    process_read_output liest; ohne Leser bleibt das Kind stehen, sobald das Rohr voll ist (64 KiB).
    ! Ohne diese Angaben erbt das Kind wie bei process_start die Standardeingabe und -ausgabe des Aufrufers.
    function process_start_with(executable, arguments, environment, stdin_pipe, error, output_pipe) result(ok)
        character(len=*), intent(in) :: executable, arguments, environment
        logical, intent(in) :: stdin_pipe
        character(len=:), allocatable, intent(out) :: error
        logical, intent(in), optional :: output_pipe
        logical :: ok

        logical :: piped

        piped = .false.
        if (present(output_pipe)) piped = output_pipe
        ok = start_child(executable, arguments, environment, stdin_pipe, .true., error, piped)
    end function process_start_with

    ! Liest ohne Warten höchstens max_bytes der Ausgabe des Kindes (nach process_start_with mit
    ! output_pipe). text ist leer, wenn gerade nichts da ist; finished wird wahr, sobald das Rohr zu Ende ist (Kind
    ! beendet und alles gelesen) oder es keines gibt. Ereignisarbeit je Schritt: ein poll ohne Wartezeit und ein read.
    subroutine process_read_output(max_bytes, text, finished)
        integer, intent(in) :: max_bytes
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: finished

        type(poll_entry) :: fds(1)
        character(kind=c_char), allocatable :: buffer(:)
        integer(c_long) :: got
        integer :: i

        text = ''
        finished = output_descriptor < 0 .or. .not. c_associated(child)
        if (finished .or. max_bytes <= 0) return
        fds(1)%fd = int(output_descriptor, c_int)
        fds(1)%events = POLL_IN
        fds(1)%revents = 0_c_short
        if (c_poll(fds, 1_c_long, 0_c_int) <= 0) return
        allocate (buffer(max_bytes))
        got = c_read(int(output_descriptor, c_int), buffer, int(max_bytes, c_size_t))
        if (got == 0_c_long) then
            ! Ende des Rohrs: Das Kind hat seine Ausgabe geschlossen (beendet). Der Strom bleibt Eigentum von SDL.
            output_descriptor = -1
            finished = .true.
            return
        end if
        if (got < 0_c_long) return
        text = repeat(' ', int(got))
        do i = 1, int(got)
            text(i:i) = buffer(i)
        end do
    end subroutine process_read_output

    ! Deskriptor, auf den der Aufrufer die Standardeingabe des Kindes schreibt (nach process_start_with mit
    ! stdin_pipe); -1 ohne Kind oder ohne Rohr. Nicht schließen: SDL besitzt ihn.
    function process_stdin_descriptor() result(descriptor)
        integer :: descriptor

        descriptor = -1
        if (.not. c_associated(child)) return
        descriptor = stdin_descriptor
    end function process_stdin_descriptor

    ! Prozessnummer des Kindes; -1 ohne Kind und nach einem Ende,
    ! das der Kern eingesammelt hat (PROCESS_EXIT_UNKNOWN: die Nummer ist vergessen).
    function process_pid() result(pid)
        integer :: pid

        pid = -1
        if (.not. c_associated(child)) return
        pid = int(child_pid)
    end function process_pid

    ! Startet executable mit der Argumentliste arguments (ein Argument je Zeile, ohne leere Zeilen; keine Shell).
    ! Ein noch laufendes Kind wird abgelehnt; ein beendetes wird zuvor freigegeben. ok ist falsch bei einem Fehler,
    ! dessen Ursache dann in error steht.
    function process_start(executable, arguments, error) result(ok)
        character(len=*), intent(in) :: executable, arguments
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        ok = start_child(executable, arguments, '', .false., .false., error, .false.)
    end function process_start

    ! Die Argumentliste für SDL: executable und je Zeile von arguments ein Eintrag (ohne leere Zeilen, keine Shell),
    ! abgeschlossen mit NULL. Jede Zeichenkette liegt nullterminiert in block; argv zeigt hinein und gilt, solange
    ! block lebt (der Aufrufer gibt beides nach dem Start frei). Auch für Aufträge (job_control.f90). ok ist falsch
    ! bei einem Fehler, dessen Ursache dann in error steht (Vorsatz „Prozess:“).
    function process_argument_vector(executable, arguments, block, argv, error, reserved) result(ok)
        character(len=*), intent(in) :: executable, arguments
        character(kind=c_char), allocatable, target, intent(out) :: block(:, :)
        type(c_ptr), allocatable, intent(out) :: argv(:)
        character(len=:), allocatable, intent(out) :: error
        ! Wie viele der Zeilen der Aufrufer selbst voranstellt (job_control: -w, --, Programm); sie zählen nicht gegen
        ! MAX_ARGUMENTS. Ohne Angabe 0.
        integer, intent(in), optional :: reserved
        logical :: ok

        character(len=MAX_ARGUMENT_BYTES), allocatable :: values(:)
        character(len=:), allocatable :: name
        integer :: count, position, start, width, i, j, extra

        ok = .false.
        error = ''
        if (len_trim(executable) == 0) then
            error = 'Prozess: Das Programm fehlt.'
            return
        end if
        if (len(executable) > MAX_ARGUMENT_BYTES) then
            error = 'Prozess: Der Programmpfad ist länger als ' // number_text(MAX_ARGUMENT_BYTES) // ' Bytes.'
            return
        end if
        if (index(executable, c_null_char) > 0) then
            error = 'Prozess: Der Programmpfad enthält ein Nullzeichen.'
            return
        end if

        ! Ab hier gilt ok als „bisher ohne Fehler“; add_argument setzt es bei einem Fehler auf falsch.
        ok = .true.
        extra = 0
        if (present(reserved)) extra = max(0, reserved)
        allocate (values(MAX_ARGUMENTS + extra))
        count = 0
        start = 1
        do position = 1, len(arguments)
            if (arguments(position:position) == NEWLINE) then
                call add_argument(values, count, arguments(start:position - 1), error, ok, extra)
                if (.not. ok) return
                start = position + 1
            end if
        end do
        ! Das letzte Argument steht nach dem letzten Zeilenumbruch; ein Umbruch am Ende fügt keines hinzu.
        if (start <= len(arguments)) then
            call add_argument(values, count, arguments(start:len(arguments)), error, ok, extra)
            if (.not. ok) return
        end if

        ! argv: Programm, Argumente, NULL. SDL liest die Zeichenketten nur während des Aufrufs.
        width = len_trim(executable) + 1
        do i = 1, count
            width = max(width, len_trim(values(i)) + 1)
        end do
        allocate (block(width, count + 2))
        allocate (argv(count + 2))
        block = c_null_char
        do i = 0, count
            if (i == 0) then
                name = trim(executable)
            else
                name = trim(values(i))
            end if
            do j = 1, len(name)
                block(j, i + 1) = name(j:j)
            end do
            block(len(name) + 1, i + 1) = c_null_char
            argv(i + 1) = c_loc(block(1, i + 1))
        end do
        argv(count + 2) = c_null_ptr
    end function process_argument_vector

    ! Der gemeinsame Start: extended falsch ist der Weg von process_start (SDL_CreateProcess, Standardeingabe
    ! geerbt), wahr der Weg mit Eigenschaften.
    function start_child(executable, arguments, environment, stdin_pipe, extended, error, output_pipe) result(ok)
        character(len=*), intent(in) :: executable, arguments, environment
        logical, intent(in) :: stdin_pipe, extended, output_pipe
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        character(kind=c_char), allocatable, target :: block(:, :)
        type(c_ptr), allocatable, target :: argv(:)

        ok = process_argument_vector(executable, arguments, block, argv, error)
        if (.not. ok) return

        ! Ein beendetes Kind zuvor freigeben; ein laufendes ist ein Fehler (höchstens ein Kind).
        if (c_associated(child)) then
            if (process_state() == PROCESS_RUNNING) then
                error = 'Prozess: Es läuft noch ein Kindprozess; erst stoppen oder auf sein Ende warten.'
                ok = .false.
                return
            end if
            call release_child()
        end if

        if (.not. extended) then
            child = sdl_process_create(argv, .false._c_bool)
            deallocate (argv, block)
        else
            call start_extended(argv, environment, stdin_pipe, output_pipe, error)
            deallocate (argv, block)
            if (len(error) > 0) then
                ok = .false.
                return
            end if
        end if
        if (.not. c_associated(child)) then
            error = 'Prozess: Das Programm ließ sich nicht starten: ' // sdl_reason()
            ok = .false.
            return
        end if
        child_pid = int(sdl_get_number_property_id(sdl_process_properties_id(child), PROP_PROCESS_PID, -1_c_int64_t), &
            c_int)
        child_running = .true.
        exit_known = .false.
        child_exit_code = -1_c_int
    end function start_child

    ! Der Start mit Eigenschaften: Umgebung, Rohr für die Standardeingabe. Setzt child (oder
    ! lässt es leer, dann nennt error die Ursache oder SDL im Aufrufer) und stdin_descriptor.
    subroutine start_extended(argv, environment, stdin_pipe, output_pipe, error)
        type(c_ptr), intent(in), target :: argv(:)
        character(len=*), intent(in) :: environment
        logical, intent(in) :: stdin_pipe, output_pipe
        character(len=:), allocatable, intent(inout) :: error

        type(c_ptr) :: environment_object, stream
        integer(c_int32_t) :: properties, stream_properties
        integer(c_int64_t) :: descriptor
        logical :: made

        error = ''
        environment_object = c_null_ptr
        stdin_descriptor = -1
        output_descriptor = -1
        if (len(environment) > 0) then
            call build_environment(environment, environment_object, error)
            if (len(error) > 0) return
        end if
        properties = sdl_create_properties_id()
        if (properties == 0_c_int32_t) then
            error = 'Prozess: SDL_CreateProperties: ' // sdl_reason()
            if (c_associated(environment_object)) call sdl_environment_destroy(environment_object)
            return
        end if
        made = logical(sdl_set_pointer_property_id(properties, PROP_CREATE_ARGS, argv_pointer(argv)))
        if (made .and. c_associated(environment_object)) then
            made = logical(sdl_set_pointer_property_id(properties, PROP_CREATE_ENVIRONMENT, environment_object))
        end if
        if (made) then
            if (stdin_pipe) then
                made = logical(sdl_set_number_property_id(properties, PROP_CREATE_STDIN, SDL_PROCESS_STDIO_APP))
            else
                made = logical(sdl_set_number_property_id(properties, PROP_CREATE_STDIN, SDL_PROCESS_STDIO_INHERITED))
            end if
        end if
        if (made .and. output_pipe) then
            made = logical(sdl_set_number_property_id(properties, PROP_CREATE_STDOUT, SDL_PROCESS_STDIO_APP))
            if (made) made = logical(sdl_set_boolean_property_id(properties, PROP_CREATE_STDERR_TO_STDOUT, .true._c_bool))
        end if
        if (.not. made) then
            error = 'Prozess: Eigenschaften des Starts: ' // sdl_reason()
        else
            child = sdl_process_create_with_properties(properties)
        end if
        call sdl_destroy_properties_id(properties)
        if (c_associated(environment_object)) call sdl_environment_destroy(environment_object)
        if (len(error) > 0) return
        if (c_associated(child) .and. stdin_pipe) then
            stream = sdl_process_input(child)
            if (c_associated(stream)) then
                stream_properties = sdl_io_properties_id(stream)
                descriptor = sdl_get_number_property_id(stream_properties, PROP_IO_DESCRIPTOR, -1_c_int64_t)
                stdin_descriptor = int(descriptor)
            end if
        end if
        if (c_associated(child) .and. output_pipe) then
            stream = sdl_process_output(child)
            if (c_associated(stream)) then
                stream_properties = sdl_io_properties_id(stream)
                descriptor = sdl_get_number_property_id(stream_properties, PROP_IO_DESCRIPTOR, -1_c_int64_t)
                output_descriptor = int(descriptor)
            end if
        end if
    end subroutine start_extended

    ! Der Zeiger auf die Liste der Argumente, wie ihn SDL_PROP_PROCESS_CREATE_ARGS_POINTER erwartet.
    function argv_pointer(argv) result(pointer_to_list)
        type(c_ptr), intent(in), target :: argv(:)
        type(c_ptr) :: pointer_to_list

        pointer_to_list = c_loc(argv(1))
    end function argv_pointer

    ! Baut aus Zeilen „NAME=WERT“ eine SDL-Umgebung auf der Grundlage der des Aufrufers.
    subroutine build_environment(text, environment_object, error)
        character(len=*), intent(in) :: text
        type(c_ptr), intent(out) :: environment_object
        character(len=:), allocatable, intent(inout) :: error

        integer :: start, position, count
        logical :: ok

        error = ''
        count = 0
        environment_object = sdl_environment_create(.true._c_bool)
        if (.not. c_associated(environment_object)) then
            error = 'Prozess: SDL_CreateEnvironment: ' // sdl_reason()
            return
        end if
        start = 1
        ok = .true.
        do position = 1, len(text)
            if (text(position:position) == NEWLINE) then
                call add_variable(environment_object, text(start:position - 1), count, error, ok)
                if (.not. ok) exit
                start = position + 1
            end if
        end do
        if (ok .and. start <= len(text)) call add_variable(environment_object, text(start:len(text)), count, error, ok)
        if (.not. ok) then
            call sdl_environment_destroy(environment_object)
            environment_object = c_null_ptr
        end if
    end subroutine build_environment

    ! Setzt eine Variable aus „NAME=WERT“; leere Zeilen, fehlender oder leerer Name, Nullzeichen und zu viele Zeilen
    ! sind Fehler.
    subroutine add_variable(environment_object, line, count, error, ok)
        type(c_ptr), intent(in) :: environment_object
        character(len=*), intent(in) :: line
        integer, intent(inout) :: count
        character(len=:), allocatable, intent(inout) :: error
        logical, intent(inout) :: ok

        integer :: equals

        equals = index(line, '=')
        if (len(line) == 0 .or. equals <= 1) then
            error = 'Prozess: Eine Umgebungszeile braucht die Form NAME=WERT.'
            ok = .false.
        else if (len(line) > MAX_ARGUMENT_BYTES .or. index(line, c_null_char) > 0) then
            error = 'Prozess: Eine Umgebungszeile ist zu lang oder enthält ein Nullzeichen.'
            ok = .false.
        else if (count >= MAX_ARGUMENTS) then
            error = 'Prozess: Mehr als ' // number_text(MAX_ARGUMENTS) // ' Umgebungsvariablen sind nicht vorgesehen.'
            ok = .false.
        else
            count = count + 1
            if (.not. logical(sdl_environment_set(environment_object, line(1:equals - 1) // c_null_char, &
                    line(equals + 1:) // c_null_char, .true._c_bool))) then
                error = 'Prozess: SDL_SetEnvironmentVariable: ' // sdl_reason()
                ok = .false.
            end if
        end if
    end subroutine add_variable

    ! Zustand des Kindes, ohne zu warten: PROCESS_NONE, PROCESS_RUNNING oder PROCESS_FINISHED. Ein beendetes Kind
    ! behält seinen Code, bis process_forget es freigibt. Der Aufruf fragt zuerst selbst (process_child_ended, waitid
    ! ohne Einsammeln) und ruft SDL_WaitProcess nur, wenn das Kind als Zombie auf sein Einsammeln wartet; dann liefert
    ! SDL den echten Code, in jeder Fassung. Hat der Kern es schon eingesammelt (SIGCHLD ignoriert: ECHILD), gilt es als
    ! beendet mit PROCESS_EXIT_UNKNOWN, und seine Nummer wird vergessen (nie mehr Ziel von process_stop oder
    ! process_shutdown). SDL wird dann nicht gefragt: Bis 3.4.20 meldete es nie ein Ende, seit 3.4.22 „beendet“ mit -255.
    function process_state() result(state)
        integer :: state

        integer(c_int) :: code
        logical :: ended, lost

        if (.not. c_associated(child)) then
            state = PROCESS_NONE
            return
        end if
        if (child_running) then
            if (child_pid > 1_c_int) then
                ended = process_child_ended(child_pid, lost)
                if (lost) then
                    child_running = .false.
                    child_exit_code = PROCESS_EXIT_UNKNOWN
                    exit_known = .true.
                    child_pid = -1_c_int
                else if (ended) then
                    ! Ein Zombie hält seine Nummer fest; SDL sammelt ihn ein und nennt den Code.
                    code = -1_c_int
                    if (logical(sdl_process_wait(child, .false._c_bool, code))) then
                        child_running = .false.
                        child_exit_code = code
                        exit_known = .true.
                    end if
                end if
            else
                ! Ohne bekannte Nummer (SDL nannte keine) bleibt nur SDL selbst.
                code = -1_c_int
                if (logical(sdl_process_wait(child, .false._c_bool, code))) then
                    child_running = .false.
                    child_exit_code = code
                    exit_known = .true.
                end if
            end if
        end if
        if (child_running) then
            state = PROCESS_RUNNING
        else
            state = PROCESS_FINISHED
        end if
    end function process_state

    ! Code des beendeten Kindes: bei einem Signal der negative Signalwert, sonst der Rückgabewert, PROCESS_EXIT_UNKNOWN
    ! (-256), wenn der Kern es eingesammelt hat. -1, solange es läuft oder keines geführt wird; deshalb nur nach
    ! PROCESS_FINISHED als Code lesen.
    function process_exit_code() result(code)
        integer(c_int) :: code

        code = -1_c_int
        if (.not. c_associated(child)) return
        if (.not. exit_known) return
        code = child_exit_code
    end function process_exit_code

    ! Bittet das laufende Kind zu enden (force false: geordnet, true: sofort). Der Aufruf blockiert nicht; das Ende
    ! sieht der nächste process_state (oder process_wait). ok ist falsch, wenn kein Kind läuft oder SDL ablehnt.
    function process_stop(force, error) result(ok)
        logical, intent(in) :: force
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        ok = .false.
        error = ''
        if (.not. c_associated(child)) then
            error = 'Prozess: Es läuft kein Kindprozess.'
            return
        end if
        if (process_state() /= PROCESS_RUNNING) then
            error = 'Prozess: Der Kindprozess ist bereits beendet.'
            return
        end if
        ! SDL_KillProcess ruft kill mit der Nummer aus dem Start. Läuft das Kind laut process_state, ist sie seine (eine
        ! eingesammelte ist vergessen, child_pid -1, und process_state meldet dann PROCESS_FINISHED); 0, 1 und negative
        ! Nummern (eigene Gruppe, init, alle) wären nie ein Ziel. Eine positive Nummer trifft nie eine Gruppe.
        if (child_pid <= 1_c_int) then
            error = 'Prozess: Die Prozessnummer des Kindes ist unbekannt; kein Signal.'
            return
        end if
        signals_sent = signals_sent + 1
        ok = logical(sdl_process_kill(child, logical(force, c_bool)))
        if (.not. ok) then
            error = 'Prozess: SDL_KillProcess: ' // sdl_reason()
            return
        end if
        ! Nicht blockieren: Der Aufrufer fragt den Zustand im nächsten Schritt und sieht das Ende dann.
    end function process_stop

    ! Wartet höchstens milliseconds auf das Ende des Kindes und zieht dabei den Zustand nach. true, wenn es beendet
    ! ist (auch schon vorher); false bei fehlendem Kind oder nach Ablauf der Zeit (Ursache in error). Für Aufrufe bei
    ! einem Ereignis gedacht (Stopp), nicht je Schritt.
    function process_wait(milliseconds, error) result(ok)
        integer, intent(in) :: milliseconds
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        integer(uint64) :: started, now

        ok = .false.
        error = ''
        if (.not. c_associated(child)) then
            error = 'Prozess: Es läuft kein Kindprozess.'
            return
        end if
        if (process_state() == PROCESS_FINISHED) then
            ok = .true.
            return
        end if
        if (milliseconds <= 0) then
            error = 'Prozess: Das Kind läuft noch; die Wartezeit ist abgelaufen.'
            return
        end if
        started = sdl_get_ticks()
        do
            call sdl_delay(1_uint32)
            if (process_state() == PROCESS_FINISHED) then
                ok = .true.
                return
            end if
            now = sdl_get_ticks()
            if (now - started >= int(milliseconds, uint64)) then
                error = 'Prozess: Das Kind ist innerhalb von ' // number_text(milliseconds) // ' ms nicht beendet.'
                return
            end if
        end do
    end function process_wait

    ! Gibt ein beendetes Kind frei und vergisst seinen Code. Ein laufendes Kind wird abgelehnt; ohne Kind ist der
    ! Aufruf ohne Wirkung und gilt als Erfolg.
    function process_forget(error) result(ok)
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        ok = .true.
        error = ''
        if (.not. c_associated(child)) return
        if (process_state() == PROCESS_RUNNING) then
            error = 'Prozess: Der Kindprozess läuft noch; erst stoppen oder auf sein Ende warten.'
            ok = .false.
            return
        end if
        call release_child()
    end function process_forget

    ! Pfad des laufenden Programms: Ordner aus SDL_GetBasePath (mit Schrägstrich am Ende), Name aus dem Aufruf
    ! (argv[0], ohne Verzeichnis). Der Aufrufer muss den Pfad nicht prüfen; ein Start mit einem falschen Pfad scheitert
    ! mit der Ursache von SDL. path bleibt leer und error nennt den Grund, wenn SDL keinen Ordner liefert.
    subroutine process_own_program(path, error)
        character(len=:), allocatable, intent(out) :: path
        character(len=:), allocatable, intent(out) :: error

        type(c_ptr) :: base
        character(len=:), allocatable :: directory, name
        character(len=4096) :: argument
        integer :: length, last_slash, status

        path = ''
        error = ''
        base = sdl_base_path()
        if (.not. c_associated(base)) then
            error = 'Prozess: SDL_GetBasePath: ' // sdl_reason()
            return
        end if
        call c_f_str_ptr(base, directory)
        if (len(directory) == 0) then
            error = 'Prozess: SDL_GetBasePath liefert keinen Ordner.'
            return
        end if
        ! Der Name des laufenden Programms steht in argv[0]; der Ordner kommt von SDL. Zusammengesetzt ergibt das den
        ! Pfad auch dann, wenn das Programm beim Packen umbenannt wurde.
        call get_command_argument(0, argument, length, status)
        if (status /= 0 .or. length <= 0) then
            name = 'main'
        else
            last_slash = index(argument(1:length), '/', back=.true.)
            name = argument(last_slash + 1:length)
            if (len(name) == 0) name = 'main'
        end if
        if (directory(len(directory):len(directory)) /= '/') directory = directory // '/'
        path = directory // name
    end subroutine process_own_program

    ! Ersetzt den laufenden Prozess durch executable mit den Argumenten (eines je Zeile, ohne Shell); Umgebung,
    ! Arbeitsverzeichnis und ignorierte Signale bleiben. Wie bei jedem Start über process_argument_vector fallen
    ! Leerzeichen am Ende eines Arguments weg. Kehrt nur zurück, wenn das scheitert, mit der Ursache in error.
    subroutine process_replace(executable, arguments, error)
        character(len=*), intent(in) :: executable, arguments
        character(len=:), allocatable, intent(out) :: error

        character(kind=c_char), allocatable, target :: block(:, :)
        type(c_ptr), allocatable :: argv(:)
        integer(c_int), pointer :: errno_value
        character(len=:), allocatable :: reason
        integer :: number

        if (.not. process_argument_vector(executable, arguments, block, argv, error)) return
        flush (output_unit)
        flush (error_unit)
        if (c_execv(trim(executable) // c_null_char, argv) /= 0_c_int) continue
        call c_f_pointer(c_errno_location(), errno_value)
        ! Erst die Nummer festhalten: strerror selbst darf errno ändern.
        number = int(errno_value)
        call c_f_str_ptr(c_strerror(int(number, c_int)), reason)
        error = 'Prozess: ' // trim(executable) // ' ließ sich nicht starten: ' // reason // ' (errno ' // &
            number_text(number) // ').'
    end subroutine process_replace

    ! Am Ende der Engine: ein laufendes Kind sofort beenden und das Objekt freigeben, damit kein Prozess zurückbleibt.
    ! Gibt nichts aus und meldet keinen Fehler; der Aufruf ist ohne Kind ohne Wirkung. Der Zustand wird vorher frisch
    ! gefragt: Ein schon vom Kern eingesammeltes Kind bekommt kein Signal mehr (process_state).
    subroutine process_shutdown()
        integer(c_int) :: code

        if (.not. c_associated(child)) return
        if (process_state() == PROCESS_RUNNING) then
            if (child_pid > 1_c_int) then
                signals_sent = signals_sent + 1
                if (logical(sdl_process_kill(child, .true._c_bool))) then
                    code = -1_c_int
                    child_running = logical(sdl_process_wait(child, .true._c_bool, code))
                end if
            end if
        end if
        call release_child()
    end subroutine process_shutdown

    ! Gibt das SDL-Objekt frei (der Strom der Eingabe und der Ausgabe enden mit ihm) und setzt die Angaben zurück.
    subroutine release_child()
        if (c_associated(child)) call sdl_process_destroy(child)
        child = c_null_ptr
        child_running = .false.
        exit_known = .false.
        child_exit_code = -1_c_int
        child_pid = -1_c_int
        stdin_descriptor = -1
        output_descriptor = -1
    end subroutine release_child

    ! Ob das eigene Kind mit der Nummer pid beendet ist, ohne es einzusammeln (waitid mit WNOWAIT; das Einsammeln
    ! bleibt SDL). Gemeinsam für Spielplatz und Auftrag (job_control.f90):
    !  - Beendet, noch nicht eingesammelt (Zombie): wahr, lost falsch; nur dann hält das Kind seine Nummer sicher fest.
    !  - ECHILD: Die Nummer gehört keinem eigenen Kind (mehr); der Kern hat es eingesammelt, weil SIGCHLD ignoriert ist.
    !    Wahr, lost wahr; die Nummer kann inzwischen ein fremder Prozess tragen.
    !  - Läuft (auch angehalten), oder ein anderer Fehler (EINTR): falsch; ein Fehler gilt nie als Ende.
    ! Eine Nummer unter 2 (keine, init) gilt als beendet und verloren: Sie ist nie ein Ziel.
    function process_child_ended(pid, lost) result(ended)
        integer(c_int), intent(in) :: pid
        logical, intent(out) :: lost
        logical :: ended

        integer(c_int) :: info(32), status
        integer(c_int), pointer :: errno_value

        ended = .true.
        lost = .true.
        if (pid <= 1_c_int) return
        ended = .false.
        lost = .false.
        info = 0_c_int
        status = c_waitid(WAIT_P_PID, pid, info, ior(WAIT_EXITED, ior(WAIT_NO_HANG, WAIT_NO_WAIT)))
        if (status == 0_c_int) then
            ! Mit WNOHANG steht si_pid nur bei einem beendeten Kind; sonst bleibt es 0.
            ended = info(INFO_PID) /= 0_c_int
        else
            call c_f_pointer(c_errno_location(), errno_value)
            if (errno_value == ERRNO_NO_CHILD) then
                ended = .true.
                lost = .true.
            end if
        end if
    end function process_child_ended

    ! Beim Start der Engine (app/main.f90, vor jedem Kind): SIGCHLD auf die Vorgabe SIG_DFL zurückstellen. Ein vom
    ! Starter geerbtes Ignorieren (über exec, etwa `trap '' CHLD`) ließe den Kern jedes Kind selbst einsammeln: SDL
    ! (Spielplatz, Auftrag), waitpid der Umwandler und execute_command_line sähen dann kein Ende und keinen Code. Über
    ! exec erbt ein Programm nur SIG_IGN oder SIG_DFL, nie einen Handler; beim Start gibt es also nichts anderes zu
    ! bewahren.
    subroutine process_default_child_signal()
        type(c_funptr) :: previous

        previous = c_signal(SIGNAL_CHILD, c_null_funptr)
    end subroutine process_default_child_signal

    ! Beim Start der Engine (app/main.f90): SIGXFSZ ignorieren. Schreibt das Programm über die Grenze der Dateigröße
    ! (RLIMIT_FSIZE, `ulimit -f`, auch eine Quote mancher Umgebungen), beendet das Signal es sonst sofort (libgfortran:
    ! „Program received signal SIGXFSZ“), mitten im Schreiben und ohne Meldung. Ignoriert, liefert dasselbe write()
    ! EFBIG, und jeder Schreibweg nimmt seinen Fehlerweg wie bei voller Platte (ENOSPC): Foto, Spielstand, Dokument,
    ! Vorberechnetes bleiben unberührt, es kommt eine Meldung. Muss nach dem Start
    ! der Laufzeit von gfortran laufen (die setzt ihre Handler vor dem Hauptprogramm); Kinder erben SIG_IGN über exec.
    subroutine process_ignore_file_size_signal()
        type(c_funptr) :: previous

        previous = c_signal(SIGNAL_FILE_SIZE, transfer(1_c_intptr_t, c_null_funptr))
    end subroutine process_ignore_file_size_signal

    ! Ob eine Grenze der Dateigröße gilt (weiche Grenze von RLIMIT_FSIZE nicht unbegrenzt). Für Hinweise: Vulkan-Treiber
    ! legen beim Anlegen des Geräts große Dateien im Speicher an (memfd) und scheitern an jeder Grenze, die hier
    ! gemessen wurde (bis 64 MiB).
    function process_file_size_limited() result(limited)
        logical :: limited

        integer(c_long) :: limits(2)

        limited = .false.
        if (c_getrlimit(RESOURCE_FILE_SIZE, limits) /= 0) return
        ! RLIM_INFINITY ist auf Linux (unsigned long) alle Bits gesetzt, als vorzeichenbehaftete Zahl -1.
        limited = limits(1) /= -1_c_long
    end function process_file_size_limited

    ! Wie oft process_stop und process_shutdown SDL_KillProcess gerufen haben, seit das Programm läuft (Modultest).
    function process_signal_count() result(count)
        integer :: count

        count = signals_sent
    end function process_signal_count

    ! Nimmt ein Argument in den Vorrat auf; leere Zeilen, Nullen, überlange Zeilen und zu viele Argumente sind
    ! Fehler mit Ursache in error.
    subroutine add_argument(values, count, value, error, ok, extra)
        character(len=MAX_ARGUMENT_BYTES), intent(inout) :: values(:)
        integer, intent(inout) :: count
        character(len=*), intent(in) :: value
        character(len=:), allocatable, intent(inout) :: error
        logical, intent(inout) :: ok
        ! Vom Aufrufer vorangestellte Zeilen, die nicht gegen MAX_ARGUMENTS zählen.
        integer, intent(in) :: extra

        if (.not. ok) return
        if (len(value) == 0) then
            error = 'Prozess: Ein Argument ist leer; jede Zeile der Liste nennt genau ein Argument.'
            ok = .false.
            return
        end if
        if (len(value) > MAX_ARGUMENT_BYTES) then
            error = 'Prozess: Ein Argument ist länger als ' // number_text(MAX_ARGUMENT_BYTES) // ' Bytes.'
            ok = .false.
            return
        end if
        if (index(value, c_null_char) > 0) then
            error = 'Prozess: Ein Argument enthält ein Nullzeichen.'
            ok = .false.
            return
        end if
        if (count >= MAX_ARGUMENTS + extra) then
            error = 'Prozess: Mehr als ' // number_text(MAX_ARGUMENTS) // ' Argumente sind nicht vorgesehen.'
            ok = .false.
            return
        end if
        count = count + 1
        values(count) = value
    end subroutine add_argument

    ! Ursache aus SDL; ein leerer Text wird verständlich.
    function sdl_reason() result(text)
        character(len=:), allocatable :: text

        text = sdl_get_error()
        if (len(text) == 0) text = 'unbekannte Ursache'
    end function sdl_reason

    ! Eine Zahl als Text für Fehlermeldungen (ohne Formatierung einer Ausgabe).
    function number_text(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text

        character(len=16) :: buffer

        ! Gekürzt: Vorher stand die Zahl mit 14 Leerzeichen dahinter in der Meldung.
        write (buffer, '(i0)') value
        text = trim(buffer)
    end function number_text

end module process_control
