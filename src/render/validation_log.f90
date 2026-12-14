! Meldungen der Vulkan-Prüfschicht: sammeln, je Art einmal in einer Zeile zeigen, zählen, am Ende zusammenfassen.
!
! Die Prüfschicht schreibt ihre Meldungen selbst auf die Standardausgabe, an SDLs Protokoll vorbei (SDL meldet dort
! nur „Validation layers enabled“); ein Rückruf über SDL_SetLogOutputFunction sieht sie deshalb nie. Sie lässt sich
! aber über die Umgebung in eine Datei umleiten (VK_LAYER_LOG_FILENAME). Das nutzt dieses Modul:
!   validation_begin   vor dem Anlegen des Geräts: setzt den Pfad in einem eigenen Verzeichnis unter build/
!   validation_device_ready stellt die Umgebung wieder her, sobald Vulkan seine Datei geöffnet hat
!   validation_poll    je Bild: liest, was dazugekommen ist, und druckt die erste Meldung jeder Art in einer Zeile
!   validation_finish  nach dem Freigeben des Geräts: liest den Rest, druckt die Summe und löscht die Datei
! Am Ende stehen eine Zeile „Prüfschicht: 2 Arten, 240 Meldungen“ und je Art eine Zeile mit ihrer Zahl; ohne
! Meldungen nichts. Ein Prüflauf kann diese Zeilen auswerten.
! Bei error stop meldet der libc-Rückruf die verbleibende Datei. Ein Prüfwerkzeug kann sie nach Prozessende lesen.
module validation_log
    use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_funloc, c_funptr, c_int, c_null_char, c_null_ptr, c_ptr, &
        c_size_t
    use, intrinsic :: iso_fortran_env, only: int64, output_unit, error_unit
    use :: gpu_helpers, only: set_environment, unset_environment
    implicit none
    private

    public :: validation_begin, validation_device_ready, validation_poll, validation_finish
    public :: validation_summary, validation_file

    ! So viele Arten führt das Modul einzeln; was darüber hinausgeht, zählt gemeinsam als „weitere“.
    integer, parameter :: MAX_KINDS = 64
    ! Länge der Kernaussage in der Zeile zur ersten Meldung einer Art.
    integer, parameter :: TEXT_LENGTH = 200
    integer, parameter :: SUMMARY_LENGTH = 200
    character(len=*), parameter :: SETTING = "VK_LAYER_LOG_FILENAME"
    character(len=*), parameter :: HEADER = "Validation "
    ! Meldungen, deren Ursache in SDL3 liegt und die harmlos sind; sie zählen nicht. SDL legt jede 3D-Textur mit
    ! VK_IMAGE_CREATE_2D_ARRAY_COMPATIBLE_BIT an (die Engine fordert es nicht) und setzt in Barrieren layerCount 1.
    ! Ohne maintenance9 gilt die Barriere wie gewollt für alle Schichten; die Prüfschicht warnt nur vor der Deutung
    ! unter maintenance9. Neu prüfen, sobald SDL maintenance9 einschaltet.
    character(len=*), parameter :: SDL_KNOWN = "WARNING-VkImageSubresourceRange-layerCount-compatibility"

    type :: message_kind
        character(len=:), allocatable :: id, severity
        integer :: count = 0
        logical :: shown = .false.
    end type message_kind

    type(message_kind) :: kinds(MAX_KINDS)
    integer :: kind_count = 0, others = 0
    character(len=:), allocatable :: log_directory, log_path, pending
    character(kind=c_char, len=:), allocatable :: exit_notice
    integer(int64) :: consumed = 0
    logical :: active = .false., environment_changed = .false., was_empty = .false., output_ok = .true.
    logical :: exit_handler_registered = .false.
    integer :: owner_pid = 0
    ! Die Art, deren Kopfzeile zuletzt gelesen wurde und deren Text noch aussteht (0: keine).
    integer :: awaiting = 0
    ! Die Standardausgabe, solange sie für das Anlegen des Geräts beiseitegelegt ist (-1: nicht).
    integer(c_int) :: saved_output = -1

    ! Linux fcntl: Kopie des Deskriptors mit atomar gesetztem FD_CLOEXEC.
    integer(c_int), parameter :: DUPFD_CLOEXEC = 1030_c_int
    interface
        function c_fcntl(descriptor, command, argument) bind(C, name="fcntl") result(status)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: descriptor, command, argument
            integer(c_int) :: status
        end function c_fcntl

        function c_dup2(descriptor, target) bind(C, name="dup2") result(status)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: descriptor, target
            integer(c_int) :: status
        end function c_dup2

        function c_close(descriptor) bind(C, name="close") result(status)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: descriptor
            integer(c_int) :: status
        end function c_close

        function c_fflush(stream) bind(C, name="fflush") result(status)
            import :: c_int, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: stream
            integer(c_int) :: status
        end function c_fflush

        function c_mkdtemp(template) bind(C, name="mkdtemp") result(directory)
            import :: c_char, c_ptr
            implicit none
            character(kind=c_char), intent(inout) :: template(*)
            type(c_ptr) :: directory
        end function c_mkdtemp

        function c_rmdir(path) bind(C, name="rmdir") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function c_rmdir

        function c_unlink(path) bind(C, name="unlink") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function c_unlink

        function c_atexit(callback) bind(C, name="atexit") result(status)
            import :: c_funptr, c_int
            implicit none
            type(c_funptr), value, intent(in) :: callback
            integer(c_int) :: status
        end function c_atexit

        function c_write(descriptor, buffer, length) bind(C, name="write") result(written)
            import :: c_int, c_char, c_size_t
            implicit none
            integer(c_int), value, intent(in) :: descriptor
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_size_t), value, intent(in) :: length
            integer(c_size_t) :: written
        end function c_write
    end interface

contains

    ! Vor dem Anlegen des Geräts: Die Prüfschicht liest die Umgebung, wenn SDL die Vulkan-Instanz anlegt. Beim Öffnen
    ! ihrer Datei meldet sie das mit einer Zeile je Instanz auf der Standardausgabe; die liegt deshalb beiseite, bis
    ! validation_device_ready sie zurückholt (Fehler beim Anlegen meldet SDL über sdl_get_error, nicht dort).
    subroutine validation_begin()
        character(len=32) :: number
        character(kind=c_char, len=:), allocatable :: template, directory
        integer :: length, status, env_status, unit, sink
        integer(c_int) :: ignored

        if (active) return
        output_ok = .true.
        kind_count = 0
        others = 0
        consumed = 0
        awaiting = 0
        pending = ""
        ! Nur die Länge fragen: Ein gesetzter Name bleibt stehen, auch ein langer. Mit einem kurzen Puffer gälte ein
        ! Name über dessen Länge als nicht gesetzt (status -1) und würde überschrieben, die rohe Datei der
        ! Prüfschicht wäre dann fort.
        call get_environment_variable(SETTING, length=length, status=env_status)
        if (env_status /= 0 .and. env_status /= 1) return
        if (env_status == 0 .and. length > 0) return
        was_empty = env_status == 0
        ! Die Datei liegt unter build/ des Arbeitsverzeichnisses; fehlt es, schreibt die Schicht wie von sich aus.
        directory = "build"
        owner_pid = getpid()
        write (number, '(i0)') owner_pid
        if (.not. exit_handler_registered) then
            if (c_atexit(c_funloc(validation_exit)) /= 0) return
            exit_handler_registered = .true.
        end if
        template = directory // "/validation_" // trim(number) // "_XXXXXX" // c_null_char
        if (.not. c_associated(c_mkdtemp(template))) return
        log_directory = template(:len(template) - 1)
        log_path = log_directory // "/vulkan.log"
        exit_notice = new_line("a") // "Prüfschicht: Logdatei nach Prozessende: " // log_path // new_line("a")
        active = .true.
        open (newunit=unit, file=log_path, status="new", action="write", iostat=status)
        if (status == 0) close (unit, iostat=status)
        if (status == 0) status = set_environment(SETTING // c_null_char, log_path // c_null_char, 1_c_int)
        if (status /= 0) then
            if (.not. remove_log()) error stop "Prüfschicht: Logverzeichnis nicht entfernt"
            return
        end if
        environment_changed = .true.

        open (newunit=sink, file="/dev/null", action="write", status="old", iostat=status)
        if (status /= 0) return
        flush (output_unit)
        ignored = c_fflush(c_null_ptr)
        saved_output = c_fcntl(1_c_int, DUPFD_CLOEXEC, 3_c_int)
        if (saved_output >= 0) ignored = c_dup2(int(fnum(sink), c_int), 1_c_int)
        close (sink)
    end subroutine validation_begin

    ! Vulkan hält die geöffnete Datei. Erst nach der Rückgabe starten Skripte und Kindprozesse.
    subroutine validation_device_ready(ok)
        logical, intent(out), optional :: ok
        logical :: restored

        if (saved_output >= 0) then
            if (c_fflush(c_null_ptr) /= 0) output_ok = .false.
            if (c_dup2(saved_output, 1_c_int) < 0) output_ok = .false.
            if (c_close(saved_output) /= 0) output_ok = .false.
            saved_output = -1
        end if
        restored = restore_environment()
        if (present(ok)) then
            ok = restored .and. output_ok
        else if (.not. restored .or. .not. output_ok) then
            error stop "Prüfschicht: Umgebung oder Standardausgabe nicht wiederhergestellt"
        end if
    end subroutine validation_device_ready

    logical function restore_environment() result(ok)
        integer(c_int) :: status

        ok = .true.
        if (.not. environment_changed) return
        if (was_empty) then
            status = set_environment(SETTING // c_null_char, c_null_char, 1_c_int)
        else
            status = unset_environment(SETTING // c_null_char)
        end if
        ok = status == 0
        if (ok) environment_changed = .false.
    end function restore_environment

    logical function remove_log() result(ok)
        integer(c_int) :: ignored

        ok = .true.
        if (.not. active) return
        ignored = c_unlink(log_path // c_null_char)
        ! Ein erfolgreich entferntes Verzeichnis ist leer, auch wenn die Datei schon fehlte.
        ok = c_rmdir(log_directory // c_null_char) == 0
        if (ok) active = .false.
    end function remove_log

    subroutine validation_exit() bind(C)
        integer(c_size_t) :: ignored

        ! Auch error stop erreicht libc exit, möglicherweise mitten in der Fortran-Ein-/Ausgabe.
        ! Der Prüftreiber liest die unveränderte Datei nach Prozessende.
        if (.not. active .or. getpid() /= owner_pid) return
        ignored = c_write(2_c_int, exit_notice, len(exit_notice, kind=c_size_t))
    end subroutine validation_exit

    ! Liest, was die Prüfschicht seit dem letzten Aufruf geschrieben hat. Ohne Neues kostet das eine Abfrage der
    ! Dateigröße.
    subroutine validation_poll(ok, silent)
        logical, intent(out), optional :: ok
        logical, intent(in), optional :: silent

        integer(int64) :: length
        integer :: unit, status, close_status, line_end
        character(len=:), allocatable :: chunk
        logical :: quiet

        if (present(ok)) ok = .true.
        if (.not. active) return
        if (present(ok)) ok = .false.
        inquire (file=log_path, size=length, iostat=status)
        if (status /= 0) return
        if (length < consumed) return
        if (length == consumed) then
            if (present(ok)) ok = .true.
            return
        end if
        open (newunit=unit, file=log_path, access="stream", form="unformatted", action="read", status="old", iostat=status)
        if (status /= 0) return
        allocate (character(len=int(length - consumed)) :: chunk)
        read (unit, pos=consumed + 1, iostat=status) chunk
        close (unit, iostat=close_status)
        if (status /= 0 .or. close_status /= 0) return
        if (present(ok)) ok = .true.
        consumed = length
        pending = pending // chunk

        quiet = .false.
        if (present(silent)) quiet = silent
        ! Nur ganze Zeilen; ein angefangener Rest wartet auf den nächsten Aufruf.
        do
            line_end = index(pending, new_line("a"))
            if (line_end == 0) exit
            call take_line(pending(:line_end - 1), quiet)
            pending = pending(line_end + 1:)
        end do
    end subroutine validation_poll

    ! Eine Zeile der Datei. Eine Meldung beginnt mit „Validation <Schwere>: [ <Kennung> ] | MessageID = …“, die
    ! Zeile danach ist ihr Text; was folgt (Objekte, Leerzeile), zählt nicht.
    subroutine take_line(line, quiet, complete)
        character(len=*), intent(in) :: line
        logical, intent(in) :: quiet
        logical, intent(out), optional :: complete

        integer :: colon, open_at, close_at, i
        character(len=:), allocatable :: id, severity

        if (present(complete)) complete = .true.
        if (index(line, HEADER) /= 1) then
            if (awaiting > 0 .and. .not. quiet) then
                if (.not. kinds(awaiting)%shown) then
                    kinds(awaiting)%shown = .true.
                    if (len(line) > TEXT_LENGTH) then
                        print '(7a)', "Prüfschicht (", kinds(awaiting)%severity, ") ", kinds(awaiting)%id, ": ", &
                            line(:TEXT_LENGTH), " ..."
                    else
                        print '(6a)', "Prüfschicht (", kinds(awaiting)%severity, ") ", kinds(awaiting)%id, ": ", line
                    end if
                end if
            end if
            awaiting = 0
            return
        end if

        awaiting = 0
        if (present(complete)) complete = .false.
        colon = index(line, ": [ ")
        if (colon == 0) return
        open_at = colon + 4
        close_at = index(line(open_at:), " ]")
        if (close_at == 0) return
        id = line(open_at:open_at + close_at - 2)
        if (len(id) == 0) return
        if (present(complete)) complete = .true.
        severity = named(line(len(HEADER) + 1:colon - 1))
        if (id == SDL_KNOWN) return

        do i = 1, kind_count
            if (kinds(i)%id == id) then
                kinds(i)%count = kinds(i)%count + 1
                awaiting = i
                return
            end if
        end do
        if (kind_count == MAX_KINDS) then
            others = others + 1
            awaiting = -1
            return
        end if
        kind_count = kind_count + 1
        kinds(kind_count)%id = id
        kinds(kind_count)%severity = severity
        kinds(kind_count)%count = 1
        kinds(kind_count)%shown = .false.
        awaiting = kind_count
    end subroutine take_line

    ! Die Schwere, wie die Prüfschicht sie nennt, auf Deutsch.
    pure function named(severity) result(name)
        character(len=*), intent(in) :: severity
        character(len=:), allocatable :: name

        select case (severity)
        case ("Error")
            name = "Fehler"
        case ("Warning")
            name = "Warnung"
        case ("Performance Warning")
            name = "Leistung"
        case ("Information")
            name = "Hinweis"
        case default
            name = severity
        end select
    end function named

    ! Nach dem Freigeben des Geräts: den Rest lesen, die Summe drucken, die Datei löschen. Mit silent ohne Ausgabe
    ! (für den Modultest, der die Zeilen über validation_summary prüft).
    subroutine validation_finish(silent, ok)
        logical, intent(in), optional :: silent
        logical, intent(out), optional :: ok

        character(len=SUMMARY_LENGTH), allocatable :: lines(:)
        integer :: i
        logical :: quiet, ready, read_ok, removed, finished

        if (present(ok)) ok = .true.
        call validation_device_ready(ready)
        if (.not. active) return
        quiet = .false.
        if (present(silent)) quiet = silent
        call validation_poll(read_ok, silent=quiet)
        if (read_ok .and. len(pending) > 0) call take_line(pending, quiet, complete=read_ok)
        if (.not. quiet) then
            lines = validation_summary()
            do i = 1, size(lines)
                print '(a)', trim(lines(i))
            end do
        end if
        removed = remove_log()

        finished = ready .and. read_ok .and. removed
        if (.not. output_ok) write (error_unit, '(a)') "Prüfschicht: Standardausgabe nicht sauber wiederhergestellt"
        if (.not. read_ok) then
            write (error_unit, '(2a)') "Prüfschicht: Logdatei nicht vollständig gelesen: ", log_path
        end if
        if (.not. removed) write (error_unit, '(2a)') "Prüfschicht: Logverzeichnis nicht entfernt: ", log_directory
        if (environment_changed) then
            write (error_unit, '(3a)') "Prüfschicht: ", SETTING, " nicht wiederhergestellt"
        end if
        if (present(ok)) then
            ok = finished
        else if (.not. finished) then
            error stop 1
        end if
    end subroutine validation_finish

    ! Die Zeilen der Summe: „Prüfschicht: 2 Arten, 240 Meldungen“, dann je Art „Prüfschicht: 235 x Warnung KENNUNG“.
    ! Ohne Meldungen keine Zeile.
    function validation_summary() result(lines)
        character(len=SUMMARY_LENGTH), allocatable :: lines(:)

        integer :: i, total, shown_kinds

        total = others
        do i = 1, kind_count
            total = total + kinds(i)%count
        end do
        if (total == 0) then
            allocate (lines(0))
            return
        end if
        shown_kinds = kind_count + merge(1, 0, others > 0)
        allocate (lines(1 + shown_kinds))
        write (lines(1), '(a, i0, a, i0, a)') "Prüfschicht: ", shown_kinds, trim(merge(" Art,   ", " Arten, ", shown_kinds == 1)) // " ", &
            total, trim(merge(" Meldung  ", " Meldungen", total == 1))
        do i = 1, kind_count
            write (lines(1 + i), '(a, i0, 4a)') "Prüfschicht: ", kinds(i)%count, " x ", kinds(i)%severity, " ", kinds(i)%id
        end do
        if (others > 0) write (lines(shown_kinds + 1), '(a, i0, a)') "Prüfschicht: ", others, " x weitere Arten (nicht einzeln geführt)"
    end function validation_summary

    ! Die Datei, in die die Prüfschicht gerade schreibt (leer: keine); für den Modultest.
    function validation_file() result(path)
        character(len=:), allocatable :: path

        path = ""
        if (active) path = log_path
    end function validation_file

end module validation_log
