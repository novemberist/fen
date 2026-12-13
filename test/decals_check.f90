! Area: render
! Modultest für decals: Aufstellen, Auswahl nach Blick und Entfernung, Gruppen, die Zahlenreihe für den Renderer.
program decals_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: culling, only: frustum_planes
    use :: decals
    use :: math3d, only: look_at, perspective
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)
    type(decal_set) :: set, other
    type(decal_group) :: groups(MAX_GROUPS)
    real(c_float) :: data(DECAL_FLOATS * 16), planes(4, 6), eye(3), local(3), world(4)
    integer :: failures, a, b, c, shown, group_count, i, missed, first

    failures = 0
    eye = [0.0_c_float, 2.0_c_float, 10.0_c_float]
    planes = frustum_planes(matmul(perspective(1.0_c_float, 1.5_c_float, 0.1_c_float, 500.0_c_float), &
                                   look_at(eye, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float])))

    a = set%create(1)
    b = set%create(1)
    c = set%create(2)
    call check("drei Decals mit den Nummern 1 bis 3", a == 1 .and. b == 2 .and. c == 3)
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("ohne Ort kommt keines ins Bild", shown == 0 .and. group_count == 0)

    ! Ein Fleck auf dem Boden: zwei mal zwei groß, einen halben tief, um 90 Grad um die Hochachse gedreht.
    call set%place(a, [1.0_c_float, 0.0_c_float, 2.0_c_float], [0.0_c_float, 0.5_c_float * PI, 0.0_c_float], &
                   [2.0_c_float, 0.5_c_float, 2.0_c_float])
    call set%place(b, [-3.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                   [1.0_c_float, 0.5_c_float, 1.0_c_float])
    call set%place(c, [0.0_c_float, 0.0_c_float, -2.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                   [1.0_c_float, 0.5_c_float, 1.0_c_float])
    set%items(c)%multiply = .true.
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("alle drei im Bild, in zwei Gruppen nach Bild und Mischart", shown == 3 .and. group_count == 2 &
               .and. groups(1)%image == 1 .and. groups(1)%first == 0 .and. groups(1)%count == 2 &
               .and. groups(2)%image == 2 .and. groups(2)%first == 2 .and. groups(2)%count == 1 .and. groups(2)%multiply)

    ! Die ersten drei Zeilen bringen einen Punkt der Welt in den Quader: Seine Mitte wird 0, eine Ecke am Boden
    ! liegt bei einer halben Kantenlänge (hier um die Hochachse gedreht: Welt-x wird Quader-z).
    world = [1.0_c_float, 0.0_c_float, 2.0_c_float, 1.0_c_float]
    local = [dot_product(data(1:4), world), dot_product(data(5:8), world), dot_product(data(9:12), world)]
    call check("die Mitte des Decals liegt im Quader bei 0", all(abs(local) < 1.0e-5_c_float))
    world = [2.0_c_float, 0.25_c_float, 2.0_c_float, 1.0_c_float]
    local = [dot_product(data(1:4), world), dot_product(data(5:8), world), dot_product(data(9:12), world)]
    call check("ein Punkt am Rand liegt bei einer halben Kantenlänge, gedreht", abs(local(1)) < 1.0e-5_c_float &
               .and. abs(local(2) - 0.5_c_float) < 1.0e-5_c_float .and. abs(abs(local(3)) - 0.5_c_float) < 1.0e-5_c_float)
    ! Die nächsten drei Zeilen bringen ihn zurück.
    world = [local, 1.0_c_float]
    call check("und die Zeilen danach bringen ihn zurück in die Welt", &
               abs(dot_product(data(13:16), world) - 2.0_c_float) < 1.0e-5_c_float &
               .and. abs(dot_product(data(17:20), world) - 0.25_c_float) < 1.0e-5_c_float &
               .and. abs(dot_product(data(21:24), world) - 2.0_c_float) < 1.0e-5_c_float)
    call check("Farbe und Einstellungen stehen dahinter", all(data(25:28) == 1.0_c_float) .and. data(29) == 1.0_c_float &
               .and. data(31) == 0.0_c_float .and. data(2 * DECAL_FLOATS + 31) == 1.0_c_float)

    ! In die Ferne blendet ein Decal aus und entfällt dann.
    set%items(b)%far = 11.0_c_float
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("kurz vor seiner Sichtweite: halb ausgeblendet", shown == 3 .and. data(DECAL_FLOATS + 29) > 0.05_c_float &
               .and. data(DECAL_FLOATS + 29) < 0.95_c_float)
    set%items(b)%far = 8.0_c_float
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("jenseits davon entfällt es; die anderen bilden weiter zwei Gruppen", shown == 2 .and. group_count == 2 &
               .and. groups(1)%count == 1 .and. groups(2)%first == 1)
    ! Hinter der Kamera.
    call set%place(a, [1.0_c_float, 0.0_c_float, 30.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                   [2.0_c_float, 0.5_c_float, 2.0_c_float])
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("hinter der Kamera: nicht im Bild", shown == 1 .and. groups(1)%image == 2)
    first = set%items(c)%serial
    call set%remove(c)
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("entfernt: nichts mehr im Bild, der Platz ist wieder frei", shown == 0 .and. set%create(5) == 3)
    ! Nummer der Entstehung, verschieden nach Entfernen und Neuvergabe des Platzes und nach einem neuen Satz
    ! (Weltleeren): Der Zähler steht außerhalb des Satzes.
    call check("Entstehung: belegt und je Decal verschieden", first > 0 .and. set%items(a)%serial > 0 &
               .and. set%items(a)%serial /= set%items(b)%serial)
    call check("Entstehung: derselbe Platz, neues Decal, andere Nummer", set%items(3)%serial > first)
    call set%remove(3)
    call check("Entstehung: ein freier Platz hat keine", set%items(3)%serial == 0)
    c = other%create(1)
    call check("Entstehung: ein neuer Satz zählt weiter", c == 1 .and. other%items(1)%serial > first + 1)

    ! Mehr Decals im Blick, als die Zahlenreihe fasst (hier 16): Die ersten kommen ins Bild, die übrigen zählt
    ! missed, damit die Engine es melden kann.
    do i = 1, 20
        a = set%create(1)
        call set%place(a, [real(i, c_float) * 0.2_c_float - 2.0_c_float, 0.0_c_float, 0.0_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.5_c_float, 1.0_c_float])
    end do
    call set%fill(planes, eye, data, shown, groups, group_count, missed)
    call check("voller Vorrat: sechzehn im Bild, vier gezählt", shown == 16 .and. missed == 4)
    call set%fill(planes, eye, data, shown, groups, group_count)
    call check("ohne die Frage danach dasselbe Bild", shown == 16)

    if (failures == 0) then
        print '(a)', "decals_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "decals_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program decals_check
