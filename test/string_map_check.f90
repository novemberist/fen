! Area: core
! Modultest für string_map: Eintragen, Finden, Ersetzen, Wachsen, Entfernen und Sonderfälle bei Schlüsseln.
program string_map_check
    use :: string_map_module, only: string_map
    implicit none

    integer, parameter :: MANY = 5000

    type(string_map) :: map
    character(len=32) :: buffer
    integer :: failures, i, value, before
    logical :: all_found, all_correct, removed

    failures = 0

    call check("leere Tabelle findet nichts", .not. map%find("anything", value) .and. value == 0)
    call check("leere Tabelle hat keine Einträge", map%count() == 0)

    ! Deutlich mehr Einträge als die Anfangsgröße, damit die Tabelle mehrfach wächst.
    do i = 1, MANY
        write (buffer, '(a, i0)') "assets/textures/image_", i
        call map%set(trim(buffer), i)
    end do
    call check("Anzahl nach vielen Einträgen", map%count() == MANY)

    all_found = .true.
    all_correct = .true.
    do i = 1, MANY
        write (buffer, '(a, i0)') "assets/textures/image_", i
        if (.not. map%find(trim(buffer), value)) all_found = .false.
        if (value /= i) all_correct = .false.
    end do
    call check("alle Einträge werden gefunden", all_found)
    call check("alle Werte stimmen", all_correct)

    call check("unbekannter Schlüssel wird nicht gefunden", .not. map%find("assets/textures/image_0", value))

    call map%set("assets/textures/image_7", -7)
    call check("Ersetzen ändert den Wert", map%find("assets/textures/image_7", value) .and. value == -7)
    call check("Ersetzen ändert die Anzahl nicht", map%count() == MANY)

    call map%set("", 11)
    call check("leerer Schlüssel ist erlaubt", map%find("", value) .and. value == 11)

    call map%set("a", 1)
    call map%set("a ", 2)
    call check("Leerzeichen am Ende unterscheiden Schlüssel", map%find("a", value) .and. value == 1)
    call check("Schlüssel mit Leerzeichen am Ende", map%find("a ", value) .and. value == 2)

    call map%set("Groß", 3)
    call check("Groß- und Kleinschreibung unterscheiden Schlüssel", .not. map%find("groß", value))

    call map%set(repeat("long/path/", 200), 4)
    call check("sehr langer Schlüssel", map%find(repeat("long/path/", 200), value) .and. value == 4)

    ! Entfernen: jeder dritte Eintrag geht; die übrigen müssen auffindbar bleiben, auch die, die beim Eintragen
    ! hinter einem entfernten zu liegen kamen.
    before = map%count()
    removed = .true.
    do i = 1, MANY, 3
        write (buffer, '(a, i0)') "assets/textures/image_", i
        if (.not. map%remove(trim(buffer))) removed = .false.
    end do
    call check("Entfernen meldet, dass es den Eintrag gab", removed)
    call check("die Anzahl sinkt um die entfernten", map%count() == before - (MANY + 2) / 3)
    all_found = .true.
    all_correct = .true.
    do i = 1, MANY
        write (buffer, '(a, i0)') "assets/textures/image_", i
        if (mod(i - 1, 3) == 0) then
            if (map%find(trim(buffer), value)) all_correct = .false.
        else
            if (.not. map%find(trim(buffer), value)) all_found = .false.
            if (i /= 7 .and. value /= i) all_found = .false.
        end if
    end do
    call check("entfernte Einträge sind fort", all_correct)
    call check("alle übrigen werden weiter gefunden, mit ihrem Wert", all_found)
    call check("zweimal entfernen meldet beim zweiten Mal nichts", .not. map%remove("assets/textures/image_1"))
    call check("was es nie gab, auch nicht", .not. map%remove("does/not/exist"))
    call map%set("assets/textures/image_1", 1001)
    call check("ein entfernter Schlüssel lässt sich neu eintragen", map%find("assets/textures/image_1", value) &
               .and. value == 1001)
    ! Alles entfernen und neu eintragen: Die Tabelle bleibt benutzbar.
    do i = 1, MANY
        write (buffer, '(a, i0)') "assets/textures/image_", i
        removed = map%remove(trim(buffer))
    end do
    call check("nach dem Entfernen aller bleibt, was sonst darin stand", map%find(repeat("long/path/", 200), value) &
               .and. map%find("a ", value) .and. .not. map%find("assets/textures/image_2", value))

    if (failures > 0) then
        print '(a, i0, a)', "string_map_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "string_map_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program string_map_check
