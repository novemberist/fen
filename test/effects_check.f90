! Area: render
! Modultest für effects: Quellen, Lebensdauer, Kräfte und die Zahlenreihe für den Renderer.
program effects_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: effects
    implicit none

    real(c_float), parameter :: EYE(3) = [10.0_c_float, 0.0_c_float, 0.0_c_float], DT = 0.1_c_float
    type(effect_system) :: system
    real(c_float), allocatable :: data(:)
    integer :: failures, id, other, listed, i, near
    real(c_float) :: flight(3), middle(2)
    real(c_float), allocatable :: roof(:, :)
    integer :: under, groups, group_first(8), group_count(8), group_emitter(8)

    failures = 0
    allocate (data(MAX_PARTICLES * SPRITE_FLOATS))
    call system%init()
    id = system%create()
    call check("die erste Quelle hat die Nummer 1", id == 1)
    associate (e => system%emitters(id))
        e%position = [1.0_c_float, 2.0_c_float, 3.0_c_float]
        e%velocity = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        e%life = 1.0_c_float
        e%life_variation = 0.0_c_float
        e%rate = 20.0_c_float
        e%size = [0.2_c_float, 0.6_c_float]
        e%color(:, 1) = [1.0_c_float, 0.5_c_float, 0.25_c_float, 0.8_c_float]
        e%color(:, 2) = [1.0_c_float, 0.5_c_float, 0.25_c_float, 0.0_c_float]
    end associate

    call system%step(DT, EYE)
    call check("zwanzig je Sekunde sind zwei in einer Zehntelsekunde", system%count == 2)
    do i = 1, 4
        call system%step(DT, EYE)
    end do
    call check("nach einer halben Sekunde leben zehn", system%count == 10)
    call system%fill(data, listed)
    ! Das älteste Partikel entstand am Ende des ersten Schritts, ist also vier Schritte alt (0,4 s) und mit 1 je
    ! Sekunde aufgestiegen.
    call check("die Reihe nennt alle", listed == 10)
    call check("das älteste ist aufgestiegen und nicht gefallen (keine Schwerkraft eingestellt)", &
               abs(data(1) - 1.0_c_float) < 1.0e-5 .and. abs(data(2) - 2.4_c_float) < 1.0e-4 .and. abs(data(3) - 3.0_c_float) < 1.0e-5)
    call check("die Größe wächst mit dem Alter vom Anfangs- zum Endwert", abs(data(4) - 0.36_c_float) < 1.0e-4)
    call check("die Farbe ist mit der Deckkraft malgenommen, die Deckkraft entsprechend verblasst", &
               abs(data(5) - 0.48_c_float) < 1.0e-4 .and. abs(data(6) - 0.24_c_float) < 1.0e-4 &
               .and. abs(data(8) - 0.48_c_float) < 1.0e-4)
    do i = 1, 10
        call system%step(DT, EYE)
    end do
    call check("im Gleichgewicht leben so viele, wie in einer Lebensdauer entstehen", abs(system%count - 20) <= 1)

    ! Schwerkraft und eine Quelle, die der Kamera folgt.
    other = system%create()
    associate (e => system%emitters(other))
        e%follow = .true.
        e%position = [0.0_c_float, 5.0_c_float, 0.0_c_float]
        e%gravity = 1.0_c_float
        e%life = 10.0_c_float
        e%life_variation = 0.0_c_float
        e%additive = .true.
    end associate
    system%emitters(id)%rate = 0.0_c_float
    do i = 1, 12
        call system%step(DT, EYE)
    end do
    call check("ohne Nachschub sterben alle nach ihrer Lebensdauer", system%count == 0)
    call system%burst(other, 5, EYE)
    call check("ein Stoß bringt genau so viele", system%count == 5)
    do i = 1, 10
        call system%step(DT, EYE)
    end do
    call system%fill(data, listed)
    call check("die folgende Quelle setzt bei der Kamera an", abs(data(1) - 10.0_c_float) < 1.0e-4)
    ! Eine Sekunde freier Fall in Schritten von einer Zehntelsekunde: 9,81 * (0,1 * 0,1) * (1 + 2 + ... + 10).
    call check("mit Schwerkraft fällt es wie erwartet", abs(data(2) - (5.0_c_float - 5.3955_c_float)) < 1.0e-3)
    call check("was zum Bild dazukommt, hat die Deckkraft 0", data(8) == 0.0_c_float)
    call system%remove(other)
    call check("eine entfernte Quelle ist wieder frei", system%create() == other)

    ! Regen im Sturm bei schnellem Flug: Die Quelle folgt der Kamera, der Wind trägt die Tropfen ab (12 entlang x),
    ! und die Kamera fliegt mit 30 entlang z. Was gerade auf Höhe der Kamera ankommt, muss trotzdem um sie herum
    ! liegen, nicht windabwärts und nicht hinter ihr.
    call system%init()
    id = system%create()
    associate (e => system%emitters(id))
        e%follow = .true.
        e%position = [0.0_c_float, 9.0_c_float, 0.0_c_float]
        e%velocity = [0.0_c_float, -18.0_c_float, 0.0_c_float]
        e%life = 1.0_c_float
        e%life_variation = 0.0_c_float
        e%windy = 1.0_c_float
        e%rate = 600.0_c_float
    end associate
    do i = 1, 120
        flight = [0.0_c_float, 0.0_c_float, 30.0_c_float * real(i, c_float) / 60.0_c_float]
        call system%step(1.0_c_float / 60.0_c_float, flight, [12.0_c_float, 0.0_c_float, 0.0_c_float])
    end do
    near = 0
    middle = 0.0_c_float
    do i = 1, system%count
        if (abs(system%y(i) - flight(2)) > 0.5_c_float) cycle
        near = near + 1
        middle = middle + [system%x(i), system%z(i)]
    end do
    middle = middle / real(max(near, 1), c_float)
    call check("Regen kommt um die Kamera herum an, trotz Wind und Flug", near > 10 .and. abs(middle(1) - flight(1)) < 1.0_c_float &
               .and. abs(middle(2) - flight(3)) < 1.5_c_float)
    call check("und fällt dabei mit dem Wind schräg", all(abs(system%vx(:system%count) - 12.0_c_float) < 1.0e-4))

    ! Aufschlagen an der Karte der obersten Höhen: Links von x = 0 liegt ein Dach auf 5, rechts der Boden auf 0.
    ! Tropfen fallen aus 8 Höhe über beiden; ein Aufschlag stößt aus einer zweiten Quelle genau ein Partikel aus.
    call system%init()
    system%strikes = 0
    id = system%create()
    other = system%create()
    allocate (roof(8, 8))
    roof(1:4, :) = 5.0_c_float
    roof(5:8, :) = 0.0_c_float
    call system%set_cover([-4.0_c_float, -4.0_c_float], 1.0_c_float, roof)
    associate (drops => system%emitters(id), rings => system%emitters(other))
        drops%position = [0.0_c_float, 8.0_c_float, 0.0_c_float]
        drops%box = [3.5_c_float, 0.0_c_float, 3.5_c_float]
        drops%velocity = [0.0_c_float, -10.0_c_float, 0.0_c_float]
        drops%life = 5.0_c_float
        drops%life_variation = 0.0_c_float
        drops%collide = COLLIDE_COVER
        drops%splash = other
        drops%splash_count = 1.0_c_float
        rings%life = 100.0_c_float
        rings%life_variation = 0.0_c_float
        rings%shape = SHAPE_RING
    end associate
    call system%burst(id, 200, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    do i = 1, 12
        call system%step(DT, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    end do
    ! Nach 1,2 Sekunden ist alles gefallen: Es bleiben nur die Ringe, je einer, wo ein Tropfen aufschlug.
    call check("jeder Tropfen ist aufgeschlagen und vergangen", system%strikes == 200 .and. system%count == 200 &
               .and. all(system%source(:system%count) == other))
    under = 0
    do i = 1, system%count
        if (system%x(i) < 0.0_c_float .and. abs(system%y(i) - 5.02_c_float) < 1.0e-3) under = under + 1
        if (system%x(i) >= 0.0_c_float .and. abs(system%y(i) - 0.02_c_float) < 1.0e-3) under = under + 1
    end do
    call check("die Ringe liegen knapp über der Fläche: links auf dem Dach, rechts am Boden", under == 200)
    call system%fill(data, listed)
    call check("ein Ring steht als Gestalt in der Zahlenreihe", data(12) == 2.0_c_float * real(SHAPE_RING, c_float))

    ! Abspringen: ein Partikel, das mit 10 senkrecht auf den Boden trifft, steigt mit dem halben Tempo wieder auf
    ! und behält, was es längs der Fläche hatte; ein langsames bleibt liegen und vergeht.
    call system%init()
    id = system%create()
    associate (e => system%emitters(id))
        e%velocity = [3.0_c_float, -10.0_c_float, 0.0_c_float]
        e%life = 10.0_c_float
        e%life_variation = 0.0_c_float
        e%collide = COLLIDE_SOLID
        e%bounce = 0.5_c_float
    end associate
    call system%burst(id, 1, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call system%strike(1, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call check("abgesprungen: halbes Tempo nach oben, längs unverändert", abs(system%vy(1) - 5.0_c_float) < 1.0e-4 &
               .and. abs(system%vx(1) - 3.0_c_float) < 1.0e-4 .and. system%age(1) < system%life(1))
    system%vy(1) = -0.4_c_float
    call system%strike(1, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call check("zu langsam zum Abspringen: Es vergeht", system%age(1) >= system%life(1))

    ! Dritte Stützstelle und Bilder: zwei Quellen, die zweite mit Bild. Je drei Partikel, eine halbe Sekunde alt
    ! bei einem Leben von 1 s. Deckkraft 0 am Anfang, 0,8 bei 0,25, 0 am Ende: nach der Hälfte also zwei Drittel
    ! davon.
    call system%init()
    id = system%create()
    other = system%create()
    do i = id, other
        associate (e => system%emitters(i))
            e%life = 1.0_c_float
            e%life_variation = 0.0_c_float
            e%color(:, 1) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
            e%color(:, 2) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
            e%middle = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.8_c_float]
            e%middle_at = 0.25_c_float
        end associate
    end do
    system%emitters(other)%imaged = .true.
    ! Abwechselnd, damit die Reihenfolge des Entstehens nicht schon die der Gruppen ist.
    do i = 1, 3
        call system%burst(other, 1, EYE)
        call system%burst(id, 1, EYE)
    end do
    do i = 1, 5
        call system%step(DT, EYE)
    end do
    call system%fill(data, listed, group_first, group_count, group_emitter, groups)
    call check("zwei Gruppen: ohne Bild und die Quelle mit Bild", groups == 2 .and. listed == 6 &
               .and. all(group_first(:2) == [0, 3]) .and. all(group_count(:2) == [3, 3]) &
               .and. all(group_emitter(:2) == [0, other]))
    call check("in der ersten Gruppe Scheibchen, in der zweiten Bilder", data(12) == 0.0_c_float &
               .and. data(3 * SPRITE_FLOATS + 12) == 6.0_c_float)
    call check("mit der dritten Stützstelle steigt die Deckkraft und fällt wieder", &
               abs(data(8) - 0.8_c_float * 2.0_c_float / 3.0_c_float) < 1.0e-4)
    system%emitters(other)%shape = SHAPE_FLAT
    call system%fill(data, listed, group_first, group_count, group_emitter, groups)
    call check("ein Bild kann flach liegen", data(3 * SPRITE_FLOATS + 12) == 8.0_c_float)
    call system%fill(data, listed)
    call check("ohne Gruppen bleibt die Reihenfolge des Entstehens", listed == 6)

    ! Grenze der Quellen: 512 je Welt (170 Feuer zu je drei); die 513. gibt es nicht, eine entfernte ist wieder frei.
    call system%init()
    near = 0
    do i = 1, MAX_EMITTERS
        if (system%create() == i) near = near + 1
    end do
    call check("512 Quellen lassen sich anlegen, in aufsteigender Nummer", MAX_EMITTERS == 512 .and. near == MAX_EMITTERS)
    call check("die nächste gibt es nicht", system%create() == 0)
    call system%remove(300)
    call check("eine entfernte unter vielen ist wieder frei", system%create() == 300 .and. system%create() == 0)

    ! Viele Quellen mit Bild: Jede Gruppe enthält genau die Partikel ihrer Quelle in der Reihenfolge des Entstehens,
    ! verglichen mit der Reihe ohne Gruppen; eine entfernte Quelle mit Bild fehlt; zu wenig Platz in der Reihe oder
    ! in den Gruppen kürzt hinten.
    call system%init()
    do i = 1, 300
        id = system%create()
        system%emitters(id)%life = 10.0_c_float
        system%emitters(id)%imaged = mod(i, 3) == 0
        ! Eigener Ort und Quader je Quelle: Jedes Partikel ist ein anderes, der Vergleich prüft also auch Reihenfolge
        ! und Zuordnung zur Gruppe, nicht nur Zahlen.
        system%emitters(id)%position = [real(i, c_float), 0.0_c_float, 0.0_c_float]
        system%emitters(id)%box = 0.4_c_float
    end do
    do near = 1, 4
        do i = 1, 300
            call system%burst(i, 1, EYE)
        end do
    end do
    call system%remove(150)
    call check_groups(system, system%count, MAX_EMITTERS + 1, "alle Partikel, alle Gruppen")
    call check_groups(system, 700, MAX_EMITTERS + 1, "Reihe für 700 Partikel")
    call check_groups(system, system%count, 40, "nur 40 Gruppen")
    ! Gruppen verlangt, aber keine genutzte Quelle mit Bild (die eine mit Bild ist entfernt, ihre Partikel leben
    ! noch): eine Gruppe mit allen übrigen Partikeln, auch bei kurzer Reihe.
    call system%init()
    do i = 1, 5
        id = system%create()
        system%emitters(id)%life = 10.0_c_float
        system%emitters(id)%position = [real(i, c_float), 0.0_c_float, 0.0_c_float]
        system%emitters(id)%box = 0.4_c_float
    end do
    system%emitters(3)%imaged = .true.
    do near = 1, 6
        do i = 1, 5
            call system%burst(i, 1, EYE)
        end do
    end do
    call system%remove(3)
    call check_groups(system, system%count, MAX_EMITTERS + 1, "ohne Quelle mit Bild")
    call check_groups(system, 10, MAX_EMITTERS + 1, "ohne Quelle mit Bild, Reihe für 10")

    if (failures == 0) then
        print '(a)', "effects_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "effects_check: ", failures, " Prüfungen fehlgeschlagen"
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

    ! Vergleicht fill mit Gruppen (Platz für room Partikel und group_room Gruppen) mit der Erwartung aus der Reihe
    ! ohne Gruppen: erst alle ohne Bild, dann je Quelle mit Bild (genutzt, in aufsteigender Nummer) ihre Partikel,
    ! jeweils in der Reihenfolge des Entstehens, bis die Reihe voll ist.
    subroutine check_groups(particles, room, group_room, label)
        type(effect_system), intent(in) :: particles
        integer, intent(in) :: room, group_room
        character(len=*), intent(in) :: label

        real(c_float), allocatable :: plain(:), grouped(:)
        integer, allocatable :: first(:), amount(:), owner(:)
        integer :: plain_count, grouped_count, group_total, expected_groups, k, n, place, from, wanted
        logical :: same

        allocate (plain(particles%count * SPRITE_FLOATS), grouped(room * SPRITE_FLOATS))
        allocate (first(group_room), amount(group_room), owner(group_room))
        call particles%fill(plain, plain_count)
        call particles%fill(grouped, grouped_count, first, amount, owner, group_total)
        expected_groups = 1
        do k = 1, MAX_EMITTERS
            if (particles%emitters(k)%used .and. particles%emitters(k)%imaged .and. expected_groups < group_room) &
                expected_groups = expected_groups + 1
        end do
        same = group_total == expected_groups .and. owner(1) == 0
        place = 0
        do k = 1, group_total
            if (.not. same) exit
            wanted = owner(k)
            same = first(k) == place
            do n = 1, particles%count
                if (k == 1) then
                    if (particles%emitters(particles%source(n))%imaged) cycle
                else if (particles%source(n) /= wanted) then
                    cycle
                end if
                if (place >= room) exit
                place = place + 1
                from = (n - 1) * SPRITE_FLOATS
                ! Gleich bis auf die Gestalt (Zahl 12): Bild zur Kamera statt Scheibchen.
                same = same .and. all(grouped((place - 1) * SPRITE_FLOATS + 1:(place - 1) * SPRITE_FLOATS + 11) &
                                      == plain(from + 1:from + 11))
                if (k > 1) same = same .and. grouped(place * SPRITE_FLOATS) == 6.0_c_float
            end do
            same = same .and. amount(k) == place - first(k)
            if (k > 1) same = same .and. wanted > 0 .and. particles%emitters(max(wanted, 1))%imaged &
                                    .and. particles%emitters(max(wanted, 1))%used
        end do
        call check("Gruppen der Bilder (" // label // ")", same .and. grouped_count == place)
    end subroutine check_groups

end program effects_check
