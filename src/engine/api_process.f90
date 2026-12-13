! Skript-API für einen Kindprozess: Der Editor startet das Spiel mit derselben Programmdatei und --game in einem
! eigenen Fenster. Die OS-Arbeit macht process_control.f90; dieses Modul erlaubt den Start nur im Entwicklungsmodus,
! merkt die letzte Ursache und gibt Texte über shared_text heraus. Höchstens ein Kind je Prozess; der Zustand gehört
! zum Prozess und übersteht Weltleeren und F5.
module api_process
    use, intrinsic :: iso_c_binding, only: c_bool, c_int, c_null_ptr, c_ptr
    use :: engine_world, only: shared_text, time_tools
    use :: process_control, only: process_exit_code, process_forget, process_own_program, process_start, process_state, &
        process_stop, process_wait, process_start_with, process_read_output
    use :: job_control, only: job_exit_code, job_forget, job_identity, job_start, job_state, job_stop
    implicit none
    private

    public :: api_process_program, api_process_start, api_process_error, api_process_state, api_process_exit_code, &
        api_process_stop, api_process_wait, api_process_forget, api_process_start_captured, api_process_output, &
        api_process_output_done
    ! Auftrag: ein Werkzeug neben dem Spielplatz, eigene Sitzung, Ausgabe in eine Datei.
    public :: api_job_start, api_job_state, api_job_exit_code, api_job_stop, api_job_forget, api_job_error, api_job_identity

    ! Ursache des letzten Fehlers; leer nach einem Erfolg.
    character(len=:), allocatable :: last_error
    ! Ursache des letzten Fehlers der Auftragsfunktionen; leer nach einem Erfolg.
    character(len=:), allocatable :: last_job_error
    ! Ob das Rohr der Ausgabe zu Ende ist (nach dem letzten api_process_output).
    logical :: output_done = .true.
    ! Umgebung des Kindes mit Ausgaberohr: gfortran schreibt seine Einheiten ungepuffert (LuaJIT print schreibt immer
    ! zeilenweise, scripting.f90). Sonst kämen Zeilen erst beim Ende des Kindes und durcheinander.
    character(len=*), parameter :: CAPTURE_ENVIRONMENT = 'GFORTRAN_UNBUFFERED_PRECONNECTED=y'

contains

    ! Pfad des laufenden Programms (Ordner aus SDL_GetBasePath, Name aus dem Aufruf); NULL, wenn SDL keinen Ordner
    ! nennt. Die Ursache holt api_process_error.
    function api_process_program() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: path, error

        call process_own_program(path, error)
        last_error = error
        address = c_null_ptr
        if (len(path) > 0) address = shared_text(path)
    end function api_process_program

    ! Startet program mit der Argumentliste arguments (ein Argument je Zeile, ohne leere Zeilen). Kein Shell-Aufruf.
    ! Nur im Entwicklungsmodus; ein laufendes Kind wird abgelehnt, ein beendetes zuvor freigegeben. Die Ursache eines
    ! Fehlschlags holt api_process_error.
    function api_process_start(program, arguments) result(ok)
        character(len=*), intent(in) :: program, arguments
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: started

        if (.not. time_tools) then
            last_error = 'Prozess: Ein Kindprozess startet nur im Entwicklungsmodus (ohne --release).'
            ok = .false._c_bool
            return
        end if
        started = process_start(program, arguments, error)
        last_error = error
        ok = logical(started, c_bool)
    end function api_process_start

    ! Wie api_process_start, nur gehen Standard- und Fehlerausgabe des Kindes in ein Rohr, das
    ! api_process_output liest (der Editor zeigt sie in seiner Konsole). Die Standardeingabe bleibt geerbt.
    function api_process_start_captured(program, arguments) result(ok)
        character(len=*), intent(in) :: program, arguments
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: started

        if (.not. time_tools) then
            last_error = 'Prozess: Ein Kindprozess startet nur im Entwicklungsmodus (ohne --release).'
            ok = .false._c_bool
            return
        end if
        started = process_start_with(program, arguments, CAPTURE_ENVIRONMENT, .false., error, output_pipe=.true.)
        last_error = error
        output_done = .not. started
        ok = logical(started, c_bool)
    end function api_process_start_captured

    ! Höchstens max_bytes der Ausgabe des Kindes ohne Warten (Bytes wie geschrieben, Zeilen mit LF,
    ! eine Zeile kann über zwei Aufrufe reichen); NULL, wenn gerade nichts da ist. Nullzeichen werden zu „?“.
    function api_process_output(max_bytes) result(address)
        integer(c_int), intent(in) :: max_bytes
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        integer :: i

        call process_read_output(int(max_bytes), text, output_done)
        address = c_null_ptr
        if (len(text) == 0) return
        do i = 1, len(text)
            if (text(i:i) == char(0)) text(i:i) = '?'
        end do
        address = shared_text(text)
    end function api_process_output

    ! Wahr, wenn das Rohr der Ausgabe zu Ende gelesen ist oder es keines gibt.
    function api_process_output_done() result(done)
        logical(c_bool) :: done

        done = logical(output_done, c_bool)
    end function api_process_output_done

    ! Ursache des letzten Fehlers von api_process_program oder api_process_start (und der übrigen Aufrufe); NULL,
    ! wenn es keinen gab.
    function api_process_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (len(last_error) > 0) address = shared_text(last_error)
    end function api_process_error

    ! Zustand des Kindes: PROCESS_NONE (0), PROCESS_RUNNING (1) oder PROCESS_FINISHED (2). Fragt ohne Warten bei SDL
    ! nach; ein beendetes Kind behält seinen Code, bis api_process_forget es freigibt.
    function api_process_state() result(state)
        integer(c_int) :: state

        state = int(process_state(), c_int)
    end function api_process_state

    ! Code des beendeten Kindes (bei einem Signal der negative Signalwert); -1, solange es läuft oder keines geführt
    ! wird. Nur nach dem Zustand PROCESS_FINISHED als Code lesen.
    function api_process_exit_code() result(code)
        integer(c_int) :: code

        code = int(process_exit_code(), c_int)
    end function api_process_exit_code

    ! Bittet das laufende Kind zu enden: force false geordnet, true sofort. Das Ende kann einen Schritt später
    ! sichtbar werden. Die Ursache eines Fehlschlags holt api_process_error.
    function api_process_stop(force) result(ok)
        logical(c_bool), intent(in) :: force
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: stopped

        stopped = process_stop(logical(force), error)
        last_error = error
        ok = logical(stopped, c_bool)
    end function api_process_stop

    ! Wartet höchstens milliseconds auf das Ende des Kindes; true, wenn es beendet ist (auch schon vorher), sonst
    ! false nach Ablauf der Zeit oder ohne Kind. Für einen Aufruf beim Stopp gedacht, nicht je Schritt. Die Ursache
    ! eines Fehlschlags holt api_process_error.
    function api_process_wait(milliseconds) result(ok)
        integer(c_int), intent(in) :: milliseconds
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: waited

        waited = process_wait(int(milliseconds), error)
        last_error = error
        ok = logical(waited, c_bool)
    end function api_process_wait

    ! Gibt ein beendetes Kind frei und vergisst seinen Code; ein laufendes wird abgelehnt. Ohne Kind ohne Wirkung
    ! und Erfolg. Die Ursache eines Fehlschlags holt api_process_error.
    function api_process_forget() result(ok)
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: forgotten

        forgotten = process_forget(error)
        last_error = error
        ok = logical(forgotten, c_bool)
    end function api_process_forget

    ! Startet program mit der Argumentliste arguments (ein Argument je Zeile, ohne Shell) als Auftrag in eigener
    ! Sitzung; Standard- und Fehlerausgabe schreiben in log_path. Nur im Entwicklungsmodus, höchstens ein Auftrag
    ! (unabhängig vom Spielplatz). Die Ursache eines Fehlschlags holt api_job_error.
    function api_job_start(program, arguments, log_path) result(ok)
        character(len=*), intent(in) :: program, arguments, log_path
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: started

        if (.not. time_tools) then
            last_job_error = 'Auftrag: Ein Auftrag startet nur im Entwicklungsmodus (ohne --release).'
            ok = .false._c_bool
            return
        end if
        started = job_start(program, arguments, log_path, error)
        last_job_error = error
        ok = logical(started, c_bool)
    end function api_job_start

    ! Zustand des Auftrags: 0 keiner, 1 läuft, 2 beendet. Darf je Schritt laufen.
    function api_job_state() result(state)
        integer(c_int) :: state

        state = int(job_state(), c_int)
    end function api_job_state

    function api_job_identity() result(identity)
        integer(c_int) :: identity

        identity = job_identity()
    end function api_job_identity

    ! Code des beendeten Auftrags (bei einem Signal der negative Signalwert); -1 sonst.
    function api_job_exit_code() result(code)
        integer(c_int) :: code

        code = int(job_exit_code(), c_int)
    end function api_job_exit_code

    ! Bittet den Auftrag samt seiner Prozessgruppe zu enden: force false SIGTERM, true SIGKILL. Blockiert nicht.
    function api_job_stop(force) result(ok)
        logical(c_bool), intent(in) :: force
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: stopped

        stopped = job_stop(logical(force), error)
        last_job_error = error
        ok = logical(stopped, c_bool)
    end function api_job_stop

    ! Gibt einen beendeten Auftrag frei; ein laufender wird abgelehnt. Ohne Auftrag ohne Wirkung und Erfolg.
    function api_job_forget() result(ok)
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: forgotten

        forgotten = job_forget(error)
        last_job_error = error
        ok = logical(forgotten, c_bool)
    end function api_job_forget

    ! Ursache des letzten Fehlers der Auftragsfunktionen; NULL, wenn es keinen gab.
    function api_job_error() result(address)
        type(c_ptr) :: address

        address = c_null_ptr
        if (allocated(last_job_error)) then
            if (len(last_job_error) > 0) address = shared_text(last_job_error)
        end if
    end function api_job_error

end module api_process
