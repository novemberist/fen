! Dateien ersetzen, ohne eine vorhandene zu zerstören: erst in eine eigene Nebendatei neben dem Ziel schreiben
! (`<ziel>.<prozess>.<zähler>.neu`, ausschließlich angelegt; bei einem Zielnamen an der Längengrenze ein kurzer Name
! im selben Verzeichnis), nach vollständigem Schreiben umbenennen. Bricht das
! Programm mitten im Schreiben ab (Signal, Absturz) oder scheitert das Schreiben (volle Platte: ENOSPC, Grenze der
! Dateigröße: EFBIG), bleibt die alte Datei Byte für Byte stehen. Zwei Schreiber teilen sich nie eine Nebendatei, und
! ein vorhandener Eintrag unter ihrem Namen (auch eine Verknüpfung) wird nie befolgt oder überschrieben; alte
! Nebendateien fremder Läufe bleiben unangetastet. Die Laufzeit von gfortran (16.2.1) verschluckt Schreibfehler:
! write, flush und close melden bei ENOSPC und EFBIG iostat 0, und die Datei ist abgeschnitten. Darum vergleicht
! scratch_finish die Größe der Nebendatei mit der Position der Einheit, bevor es umbenennt. Kein fsync: gegen
! Stromausfall sichert erst `atomic_write.fnl` (Dokumente, Spielstände). Benutzt von Fotos und Bildern
! (`save_png_atomic` in `images.f90`), vorberechneten Dateien (Messpunkte, Würfel der Reflexionsproben, Liste der
! Lichtkarten), Mitschnitten (`--audio-out`) und dem Zeiger `next-slot` des Textur-Bakers.
module scratch_files
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private
    public :: scratch_claim, scratch_finish, scratch_publish, scratch_discard, stream_close_checked

    ! Zähler für den Namen der Nebendatei; ein laufendes Programm schreibt solche Dateien nacheinander.
    integer, save :: scratch_serial = 0
    ! So lang darf eine Dateinamenskomponente auf Linux sein (NAME_MAX). Der Zusatz für die Nebendatei darf einen
    ! gültigen Zielnamen nicht darüber verlängern; dann bekommt sie einen kurzen Namen im selben Verzeichnis.
    integer, parameter :: NAME_LIMIT = 255

    interface
        function c_rename(from, to) bind(C, name="rename") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: from(*), to(*)
            integer(c_int) :: status
        end function c_rename
        function c_getpid() bind(C, name="getpid") result(pid)
            import :: c_int
            implicit none
            integer(c_int) :: pid
        end function c_getpid
        function c_unlink(path) bind(C, name="unlink") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: status
        end function c_unlink
    end interface

contains

    ! Legt die Nebendatei zu path an (leer, wieder geschlossen) und nennt ihren Namen in temporary; ok ist falsch, wenn
    ! keiner von 64 Namen frei war oder das Verzeichnis kein Anlegen erlaubt (fehlt, keine Rechte, voll). Heißt der
    ! Zielname schon so lang, dass der Zusatz die Grenze einer Namenskomponente überschritte, bekommt die Nebendatei
    ! einen kurzen Namen im selben Verzeichnis.
    subroutine scratch_claim(path, temporary, ok)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: temporary
        logical, intent(out) :: ok

        character(len=32) :: process_text, serial_text
        character(len=:), allocatable :: target, directory, short_name
        integer :: unit, status, attempt, slash, base_length

        ok = .false.
        temporary = ""
        target = path(1:len_trim(path))
        slash = scan(target, "/", back=.true.)
        if (slash > 0) then
            ! Mit Schrägstrich: dieses Verzeichnis bleibt auch für den kurzen Namen.
            directory = target(1:slash)
            base_length = len(target) - slash
        else
            directory = ""
            base_length = len(target)
        end if
        write (process_text, '(i0)') c_getpid()
        do attempt = 1, 64
            scratch_serial = scratch_serial + 1
            write (serial_text, '(i0)') scratch_serial
            short_name = "." // trim(process_text) // "." // trim(serial_text) // ".neu"
            if (base_length + len(short_name) > NAME_LIMIT) then
                temporary = directory // short_name
            else
                temporary = target // short_name
            end if
            open (newunit=unit, file=temporary, status="new", action="write", iostat=status)
            if (status == 0) then
                close (unit)
                ok = .true.
                return
            end if
        end do
    end subroutine scratch_claim

    ! Schließt eine Nebendatei, die als Strom (access="stream") geschrieben wurde, und benennt sie in path um, wenn
    ! written wahr ist und die Datei so groß ist, wie die Einheit geschrieben zu haben glaubt (stream_close_checked);
    ! sonst wird sie entfernt. Liefert, ob die neue Datei unter path steht; die alte bleibt sonst unberührt. bytes wie
    ! bei stream_close_checked.
    function scratch_finish(unit, temporary, path, written, bytes) result(ok)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: temporary, path
        logical, intent(in) :: written
        integer(int64), intent(in), optional :: bytes
        logical :: ok

        integer :: status

        if (written) then
            ok = stream_close_checked(unit, temporary, bytes)
        else
            close (unit, iostat=status)
            ok = .false.
        end if
        if (ok) then
            ok = scratch_publish(temporary, path)
        else
            call scratch_discard(temporary)
        end if
    end function scratch_finish

    ! Schließt eine Einheit, die als Strom (access="stream", formatiert oder nicht) in die Datei path schreibt, und
    ! liefert, ob die Datei danach so groß ist, wie die Einheit geschrieben zu haben glaubt (Position - 1). bytes nennt
    ! die erwartete Größe statt der Position, für Schreiber, die zuletzt weiter vorn schreiben (Kopf einer WAV-Datei
    ! mit der wahren Länge). Für Protokolle eines Laufs, die direkt in ihr Ziel schreiben (--frame-log, --load-log):
    ! gfortran meldet eine volle Platte oder die Grenze der Dateigröße bei write, flush und close nicht.
    function stream_close_checked(unit, path, bytes) result(ok)
        integer, intent(in) :: unit
        character(len=*), intent(in) :: path
        integer(int64), intent(in), optional :: bytes
        logical :: ok

        integer(int64) :: next, actual
        integer :: status

        ok = .true.
        next = 0
        if (present(bytes)) then
            next = bytes + 1
        else
            inquire (unit=unit, pos=next, iostat=status)
            ok = status == 0
        end if
        flush (unit, iostat=status)
        if (status /= 0) ok = .false.
        close (unit, iostat=status)
        if (status /= 0) ok = .false.
        if (ok) then
            inquire (file=path, size=actual, iostat=status)
            ok = status == 0
            if (ok) ok = actual == next - 1
        end if
    end function stream_close_checked

    ! Benennt die fertige Nebendatei in path um (ersetzt eine alte Datei in einem Schritt). Scheitert das, ist die
    ! Nebendatei entfernt und ok falsch; die alte Datei steht dann unverändert.
    function scratch_publish(temporary, path) result(ok)
        character(len=*), intent(in) :: temporary, path
        logical :: ok

        ok = c_rename(trim(temporary) // c_null_char, path(1:len_trim(path)) // c_null_char) == 0
        if (.not. ok) call scratch_discard(temporary)
    end function scratch_publish

    ! Entfernt die eigene Nebendatei (nach einem Fehler) und meldet einen Löschfehler; fehlt sie, geschieht nichts.
    ! Direkt unlink: Löschen braucht nur Schreibrecht am Verzeichnis, nicht Leserecht an der Datei; ein open zum
    ! Lesen scheiterte an einer Datei ohne Rechte und ließ sie liegen.
    subroutine scratch_discard(temporary)
        character(len=*), intent(in) :: temporary

        character(len=:), allocatable :: name

        if (len_trim(temporary) == 0) return
        name = temporary(1:len_trim(temporary))
        if (c_unlink(name // c_null_char) /= 0) print '(3a)', "Nebendatei nicht entfernbar (", name, ")"
    end subroutine scratch_discard
end module scratch_files
