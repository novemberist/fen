! Area: render
! Modultest für validation_log: Meldungen der Vulkan-Prüfschicht aus ihrer Datei lesen, je Art zählen, zusammenfassen.
! Der Test schreibt selbst in die Datei, was sonst die Prüfschicht schreibt (ihr Format: Kopfzeile mit Schwere und
! Kennung, darunter der Text, dann die Objekte und eine Leerzeile), auch in Stücken, die mitten in einer Zeile enden.
! Das Ende mit error stop prüft er an sich selbst als Kind (Argument errorstop oder fork, Ausgabe in eine Datei): Der
! libc-Rückruf nennt dann die Logdatei unter build/, und die Datei bleibt unverändert liegen.
program validation_check
    use, intrinsic :: iso_c_binding, only: c_int, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use :: validation_log
    use :: gpu_helpers, only: set_environment, unset_environment
    implicit none

    character(len=*), parameter :: NL = new_line("a")

    character(len=*), parameter :: SETTING = "VK_LAYER_LOG_FILENAME"
    character(len=*), parameter :: FIRST = "Validation Warning: [ WARNING-erfunden-eins ] | MessageID = 0x1" // NL // &
        "vkCmdErfunden(): der Text der ersten Art" // NL // "Objects: 1" // NL // "    [0] VkCommandBuffer 0x1" // NL // NL
    character(len=*), parameter :: SECOND = "Validation Error: [ VUID-erfunden-zwei ] | MessageID = 0x2" // NL // &
        "vkErfunden(): der Text der zweiten Art" // NL // "The Vulkan spec states: nichts" // NL // "Objects: 0" // NL // NL
    character(len=*), parameter :: LAST = "Validation Error: [ VUID-erfunden-stilles-ende ] | MessageID = 0x3" // NL // &
        "Diese Erstmeldung bleibt beim stillen Abschluss stumm." // NL
    ! Eine Meldung, deren Ursache in SDL3 liegt: zählt nicht (validation_log, SDL_KNOWN).
    character(len=*), parameter :: SDL_KNOWN = "Validation Warning: [ WARNING-VkImageSubresourceRange-layerCount-" // &
        "compatibility ] | MessageID = 0x5" // NL // "vkCmdPipelineBarrier(): layerCount is 1 for a 3D image" // NL // NL
    character(len=*), parameter :: HINT = "Prüfschicht: Logdatei nach Prozessende: "
    character(len=*), parameter :: FINAL_HEADER = "Validation Error: [ VUID-erfunden-letzter-kopf ] | MessageID = 0x4"
    ! Länger als acht Zeichen: Mit einem kurzen Puffer gälte ein solcher Name als nicht gesetzt und würde
    ! überschrieben (die rohe Datei der Prüfschicht wäre dann fort).
    character(len=96) :: user_path
    character(len=*), parameter :: SENTINEL = "Inhalt der Nutzerdatei"
    character(len=:), allocatable :: path, previous_path
    character(len=200), allocatable :: lines(:)
    character(len=200) :: kept = ""
    integer :: failures, unit, status, kept_length
    integer(int64) :: output_before(13), output_after(13)
    integer(int64) :: stat_status
    integer(c_int) :: free_fds(2)
    character(len=32) :: mode
    logical :: open_before(3:255), copied, closing
    integer(c_int) :: flags
    integer :: fd
    logical :: ok, exists

    interface
        function dup(fd) bind(C) result(copy)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: fd
            integer(c_int) :: copy
        end function dup
        function close_fd(fd) bind(C, name="close") result(rc)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: fd
            integer(c_int) :: rc
        end function close_fd
        function c_fcntl(fd, command, argument) bind(C, name="fcntl") result(flags)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: fd, command, argument
            integer(c_int) :: flags
        end function c_fcntl
        function c_fork() bind(C, name="fork") result(pid)
            import :: c_int
            implicit none
            integer(c_int) :: pid
        end function c_fork
        function c_waitpid(pid, status, options) bind(C, name="waitpid") result(done)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int) :: done
        end function c_waitpid
    end interface

    failures = 0
    call get_command_argument(1, mode)
    select case (mode)
    case ("errorstop")
        call child_error_stop()
    case ("fork")
        call child_fork()
        stop
    end select

    ! Ein selbst gesetzter Name bleibt stehen, auch ein langer: Das Modul richtet dann keine eigene Umleitung ein.
    write (user_path, '(a,i0,a)') "build/tmp/validation_user_owned_", getpid(), ".log"
    open (newunit=unit, file=user_path, status="new")
    write (unit, '(a)') SENTINEL
    close (unit)
    call check(set_environment(SETTING // c_null_char, trim(user_path) // c_null_char, 1_c_int) == 0, "Nutzerpfad setzen")
    call validation_begin()
    call check(len(validation_file()) == 0, "ein selbst gesetzter Name bleibt (keine eigene Umleitung)")
    call validation_finish()
    call get_environment_variable(SETTING, kept, length=kept_length, status=status)
    call check(status == 0 .and. kept_length == len_trim(user_path) .and. kept == user_path, "Nutzerpfad nach Abschluss")
    open (newunit=unit, file=user_path, status="old")
    read (unit, '(a)') kept
    close (unit, status="delete")
    call check(kept == SENTINEL, "Inhalt der Nutzerdatei erhalten")

    call check(set_environment(SETTING // c_null_char, c_null_char, 1_c_int) == 0, "leere Umgebung setzen")
    free_fds = next_fds()
    call stat("/proc/self/fd/1", output_before, stat_status)
    call check(stat_status == 0, "Standardausgabe vor der Umleitung")

    do fd = lbound(open_before, 1), ubound(open_before, 1)
        open_before(fd) = c_fcntl(int(fd, c_int), 1_c_int, 0_c_int) >= 0
    end do
    call validation_begin()
    ! Die beiseitegelegte Standardausgabe (jeder neue Deskriptor) schließt sich beim Ersetzen des Programms (FD_CLOEXEC).
    copied = .false.
    closing = .true.
    do fd = lbound(open_before, 1), ubound(open_before, 1)
        flags = c_fcntl(int(fd, c_int), 1_c_int, 0_c_int)
        if (flags < 0 .or. open_before(fd)) cycle
        copied = .true.
        closing = closing .and. iand(flags, 1_c_int) == 1_c_int
    end do
    path = validation_file()
    call check(len(path) > 0, "die Umleitung ist eingerichtet (braucht das Verzeichnis build)")
    if (len(path) == 0) error stop 1

    call get_environment_variable(SETTING, kept, status=status)
    call check(status == 0 .and. kept == path, "die Prüfschicht schreibt in die eigene Datei")
    call validation_device_ready()
    ! Erst jetzt ist die Standardausgabe zurück und eine Meldung zu sehen.
    call check(copied, "die Standardausgabe lag während des Geräteaufbaus beiseite")
    call check(closing, "die Kopie der Standardausgabe trägt FD_CLOEXEC")
    call get_environment_variable(SETTING, length=kept_length, status=status)
    call check(status == 0 .and. kept_length == 0, "ursprünglich leerer Wert vor dem Start von Kindern")
    call validation_poll()
    call check(size(validation_summary()) == 0, "ohne Meldungen keine Zeile")

    ! Zwei Meldungen der ersten Art, dazwischen eine bekannte aus SDL3 (zählt nicht), und der Anfang einer dritten
    ! Meldung, mitten in der Kopfzeile abgebrochen.
    call append(FIRST // SDL_KNOWN // FIRST // SECOND(:20))
    call validation_poll()
    call validation_begin()  ! Ein zweiter Aufruf darf den laufenden Zähler und die eigene Umleitung nicht verlieren.
    lines = validation_summary()
    call check(size(lines) == 2, "eine Art ergibt zwei Zeilen")
    if (size(lines) == 2) then
        call check(trim(lines(1)) == "Prüfschicht: 1 Art, 2 Meldungen", "Summe bei einer Art: " // trim(lines(1)))
        call check(trim(lines(2)) == "Prüfschicht: 2 x Warnung WARNING-erfunden-eins", "Zeile der Art: " // trim(lines(2)))
    end if

    ! Der Rest der abgebrochenen Meldung und noch eine der ersten Art.
    call append(SECOND(21:) // FIRST)
    call validation_poll()
    lines = validation_summary()
    call check(size(lines) == 3, "zwei Arten ergeben drei Zeilen")
    if (size(lines) == 3) then
        call check(trim(lines(1)) == "Prüfschicht: 2 Arten, 4 Meldungen", "Summe bei zwei Arten: " // trim(lines(1)))
        call check(trim(lines(2)) == "Prüfschicht: 3 x Warnung WARNING-erfunden-eins", "erste Art: " // trim(lines(2)))
        call check(trim(lines(3)) == "Prüfschicht: 1 x Fehler VUID-erfunden-zwei", "zweite Art: " // trim(lines(3)))
    end if

    ! Die Summe selbst druckt der Test nicht: tools/check.sh wertete die erfundenen Arten sonst als Fund.
    ! Diese Meldung kommt wie beim Geräteabbau nach dem letzten Bild.
    call append(SECOND // LAST // FINAL_HEADER)
    call validation_finish(silent=.true.)
    lines = validation_summary()
    call check(size(lines) == 5, "neue Arten beim Geräteabbau")
    if (size(lines) == 5) then
        call check(trim(lines(3)) == "Prüfschicht: 2 x Fehler VUID-erfunden-zwei", "bekannte Meldung beim Abschluss gezählt")
        call check(trim(lines(4)) == "Prüfschicht: 1 x Fehler VUID-erfunden-stilles-ende", "Erstmeldung beim Abschluss gezählt")
        call check(trim(lines(5)) == "Prüfschicht: 1 x Fehler VUID-erfunden-letzter-kopf", &
            "letzten Kopf ohne Zeilenumbruch gezählt")
    end if
    call get_environment_variable(SETTING, length=kept_length, status=status)
    call check(status == 0 .and. kept_length == 0, "ursprünglich leere Umgebung nach stillem Ende")
    call check(len(validation_file()) == 0, "nach dem Ende ist die Umleitung fort")
    open (newunit=unit, file=path, status="old", iostat=status)
    if (status == 0) close (unit)
    call check(status /= 0, "die Datei der Prüfschicht ist gelöscht")

    call check(unset_environment(SETTING // c_null_char) == 0, "Vorgabe vor dem zweiten Start entfernen")
    previous_path = path
    call validation_begin()
    path = validation_file()
    call check(len(path) > 0 .and. path /= previous_path, "nächster Start erhält ein eigenes Logverzeichnis")
    call check(size(validation_summary()) == 0, "nächster Start zählt von null")
    ! Frühes Ende noch vor device_ready: finish muss auch die Standardausgabe zurückholen.
    call validation_finish()
    call get_environment_variable(SETTING, status=status)
    call check(status == 1, "ursprünglich fehlende Umgebung nach regulärem Ende")
    inquire (file=path, exist=exists)
    call check(.not. exists, "auch die zweite Datei ist entfernt")
    call stat("/proc/self/fd/1", output_after, stat_status)
    call check(stat_status == 0 .and. all(output_after(:2) == output_before(:2)), "Standardausgabe zeigt wieder auf dasselbe Ziel")
    call check(all(next_fds() == free_fds), "keine offenen Deskriptoren der Umleitung")

    ! Eine gekürzte Datei ist ein Lesefehler, auch wenn sie sich noch löschen lässt.
    call validation_begin()
    path = validation_file()
    call validation_device_ready()
    call append(FIRST)
    call validation_poll(silent=.true.)
    open (newunit=unit, file=path, status="replace")
    close (unit)
    call validation_finish(silent=.true., ok=ok)
    call check(.not. ok, "gekürzte Logdatei als Abschlussfehler gemeldet")
    inquire (file=path, exist=exists)
    call check(.not. exists, "gekürzte eigene Logdatei entfernt")

    ! Eine fehlende Logdatei muss den Abschlussfehler melden und die eigene Umgebung trotzdem zurücknehmen.
    call validation_begin()
    path = validation_file()
    call validation_device_ready()
    open (newunit=unit, file=path, status="old")
    close (unit, status="delete")
    call validation_finish(ok=ok)
    call check(.not. ok, "verlorene Logdatei als Abschlussfehler gemeldet")
    call get_environment_variable(SETTING, status=status)
    call check(status == 1, "Umgebung auch nach Abschlussfehler bereinigt")
    call check(len(validation_file()) == 0, "Logverzeichnis nach fehlender Datei entfernt")

    ! Ein angeschnittener Kopf am Ende ist ein Lesefehler: Seine Kennung ging verloren.
    call validation_begin()
    path = validation_file()
    call validation_device_ready()
    call append(FIRST // "Validation Error: [ VUID-angeschn")
    call validation_finish(silent=.true., ok=ok)
    call check(.not. ok, "angeschnittener Kopf als Abschlussfehler gemeldet")
    inquire (file=path, exist=exists)
    call check(.not. exists, "Logdatei mit angeschnittenem Kopf entfernt")

    ! Mehr als 64 Arten: Der Rest zählt gemeinsam und in der Kopfsumme mit.
    call validation_begin()
    path = validation_file()
    call validation_device_ready()
    do fd = 1, 70
        write (mode, '(i0)') fd
        call append("Validation Error: [ VUID-erfunden-art-" // trim(mode) // " ] | MessageID = 0x5" // NL)
    end do
    call validation_finish(silent=.true.)
    lines = validation_summary()
    call check(size(lines) == 66, "64 Arten einzeln, der Rest gemeinsam")
    if (size(lines) == 66) then
        call check(trim(lines(1)) == "Prüfschicht: 65 Arten, 70 Meldungen", "Kopfsumme mit weiteren Arten: " // trim(lines(1)))
        call check(index(lines(66), "Prüfschicht: 6 x weitere Arten") == 1, "weitere Arten gezählt: " // trim(lines(66)))
    end if

    call check_children()

    if (failures > 0) error stop 1
    print '(a)', "validation_check: alle Prüfungen bestanden"

contains

    ! Kind: eine Meldung steht in der Datei, dann endet das Programm hart.
    subroutine child_error_stop()
        call validation_begin()
        path = validation_file()
        call validation_device_ready()
        call append(FIRST)
        error stop 3
    end subroutine child_error_stop

    ! Kind, das sich teilt: Der Abkömmling endet hart, die Datei gehört aber seinem Elternprozess, der sie danach
    ! regulär abschließt.
    subroutine child_fork()
        integer(c_int) :: pid, ended
        logical :: closed

        call validation_begin()
        path = validation_file()
        call validation_device_ready()
        call append(FIRST)
        flush (6)
        pid = c_fork()
        if (pid == 0) error stop 4
        if (pid < 0) error stop 5
        if (c_waitpid(pid, ended, 0_c_int) /= pid) error stop 6
        call validation_finish(silent=.true., ok=closed)
        if (.not. closed) error stop 7
        print '(a)', "Elternprozess schloss ab"
    end subroutine child_fork

    subroutine check_children()
        character(len=1024) :: program, directory
        character(len=:), allocatable :: work, said, log, text
        character(len=24) :: number
        integer :: ended, at

        call get_command_argument(0, program)
        call getcwd(directory)
        write (number, '(i0)') getpid()
        work = trim(directory) // "/build/tmp/validation_child_" // trim(number)
        call execute_command_line("mkdir -p '" // work // "'", exitstat=ended)
        call check(ended == 0, "Verzeichnis für die Ausgabe der Kinder")

        call execute_command_line("'" // trim(program) // "' errorstop > '" // work // "/said' 2>&1", exitstat=ended)
        said = content(work // "/said")
        call check(ended == 3, "error stop behält seinen Status")
        at = index(said, HINT // "build/validation_")
        call check(at > 0, "der Rückruf nennt die Logdatei unter build/")
        if (at > 0) then
            log = said(at + len(HINT):)
            log = log(:index(log, NL) - 1)
            text = content(log)
            call check(text == FIRST, "die Logdatei liegt nach error stop unverändert da")
            call check(log(len(log) - len("/vulkan.log") + 1:) == "/vulkan.log", "Name der Logdatei")
            call execute_command_line("rm -f '" // log // "' && rmdir '" // log(:len(log) - len("/vulkan.log")) // "'", &
                exitstat=ended)
            call check(ended == 0, "das Verzeichnis hält nur die Logdatei")
        end if

        call execute_command_line("'" // trim(program) // "' fork > '" // work // "/said' 2>&1", exitstat=ended)
        said = content(work // "/said")
        call check(ended == 0 .and. index(said, "Elternprozess schloss ab") > 0, "nach dem Ende des Abkömmlings schließt der Elternprozess ab")
        call check(index(said, HINT) == 0, "der Abkömmling nennt die Logdatei des Elternprozesses nicht")
        call execute_command_line("rm -f '" // work // "/said' && rmdir '" // work // "'", exitstat=ended)
        call check(ended == 0, "von den Kindern bleibt nichts liegen")
    end subroutine check_children

    function content(name) result(text)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text
        integer :: file, length, state

        text = ""
        open (newunit=file, file=name, access="stream", form="unformatted", action="read", status="old", iostat=state)
        if (state /= 0) return
        inquire (unit=file, size=length)
        deallocate (text)
        allocate (character(len=length) :: text)
        if (length > 0) read (file, iostat=state) text
        close (file)
    end function content

    function next_fds() result(fds)
        integer(c_int) :: fds(2)
        integer :: i

        do i = 1, size(fds)
            fds(i) = dup(1_c_int)
            if (fds(i) < 0) error stop "dup"
        end do
        do i = 1, size(fds)
            if (close_fd(fds(i)) /= 0) error stop "close"
        end do
    end function next_fds

    subroutine append(text)
        character(len=*), intent(in) :: text

        integer :: file

        open (newunit=file, file=path, access="stream", form="unformatted", position="append", status="old")
        write (file) text
        close (file)
    end subroutine append

    subroutine check(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (condition) return
        print '(2a)', "FEHLER: ", what
        failures = failures + 1
    end subroutine check

end program validation_check
