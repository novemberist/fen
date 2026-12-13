! Area: world
! Modultest für broadphase: Das Gitter muss dieselben Paare finden wie die Prüfung jeder gegen jede.
program broadphase_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: broadphase
    use :: parallel, only: set_thread_count
    use :: runtime_limits, only: runtime_limit_count
    implicit none

    integer, parameter :: COUNT = 4000, CAPACITY = 200000
    real(c_float) :: x(COUNT), y(COUNT), z(COUNT), r(COUNT)
    integer :: id(COUNT)
    integer(c_int32_t), allocatable :: first_a(:), second_a(:), first_b(:), second_b(:)
    integer(int64), allocatable :: codes_a(:), codes_b(:)
    integer :: failures, count_a, count_b, i, seed_size
    integer, allocatable :: seed(:)
    type(ray_grid) :: rays
    real(c_float) :: centers(3, 4), radii(4), edge
    integer :: ranks(4), candidate_count
    logical :: usable, overflow

    failures = 0
    allocate (first_a(CAPACITY), second_a(CAPACITY), first_b(CAPACITY), second_b(CAPACITY))

    ! Feste Zufallsfolge: Kugeln verschiedener Größe in einem Würfel, auch mit negativen Koordinaten.
    call random_seed(size=seed_size)
    allocate (seed(seed_size))
    seed = 20261008
    call random_seed(put=seed)
    call random_number(x)
    call random_number(y)
    call random_number(z)
    call random_number(r)
    x = 40.0_c_float * (x - 0.5_c_float)
    y = 40.0_c_float * (y - 0.5_c_float)
    z = 40.0_c_float * (z - 0.5_c_float)
    r = 0.2_c_float + 0.8_c_float * r
    id = [(3 * i, i = 1, COUNT)]

    call all_pairs_contacts(x, y, z, r, id, first_a, second_a, count_a)
    call grid_contacts(x, y, z, r, id, first_b, second_b, count_b)
    call check("die Probe enthält überhaupt Paare", count_a > 1000)
    call check("gleiche Zahl von Paaren", count_a == count_b)
    call check("im Gitter steht die kleinere Nummer vorn", all(first_b(:count_b) < second_b(:count_b)))

    ! Jedes Paar als eine Zahl, sortiert: Dann müssen beide Listen gleich sein.
    codes_a = int(first_a(:count_a), int64) * 100000_int64 + int(second_a(:count_a), int64)
    codes_b = int(first_b(:count_b), int64) * 100000_int64 + int(second_b(:count_b), int64)
    call sort(codes_a)
    call sort(codes_b)
    if (count_a == count_b) then
        call check("dieselben Paare", all(codes_a == codes_b))
    end if
    call check("kein Paar doppelt", all(codes_b(2:) /= codes_b(:count_b - 1)))

    call sphere_contacts(x, y, z, r, id, first_b, second_b, count_b)
    call check("die Auswahl des Verfahrens ändert die Zahl nicht", count_b == count_a)

    call grid_contacts(x(:1), y(:1), z(:1), r(:1), id(:1), first_b, second_b, count_b)
    call check("eine einzelne Kugel hat kein Paar", count_b == 0)
    call grid_contacts(x(:0), y(:0), z(:0), r(:0), id(:0), first_b, second_b, count_b)
    call check("keine Kugeln, kein Paar", count_b == 0)

    ! Alle Kugeln an einem Punkt: jedes mit jedem, und die Ergebnis-Arrays laufen voll.
    x(:100) = 1.0_c_float
    y(:100) = 2.0_c_float
    z(:100) = 3.0_c_float
    call grid_contacts(x(:100), y(:100), z(:100), r(:100), id(:100), first_b, second_b, count_b)
    call check("hundert Kugeln an einem Punkt: 4950 Paare", count_b == 4950)
    call grid_contacts(x(:100), y(:100), z(:100), r(:100), id(:100), first_b(:10), second_b(:10), count_b)
    call check("volle Ergebnis-Arrays: es bleibt bei ihrer Größe", count_b == 10)

    x = 1.0_c_float
    y = 2.0_c_float
    z = 3.0_c_float
    call set_thread_count(1)
    call grid_contacts(x, y, z, r, id, first_a(:10), second_a(:10), count_a, overflow, "Haufen ein Thread")
    call check("dichter Haufen: Ausgabe voll", overflow .and. count_a == 10)
    call set_thread_count(4)
    call grid_contacts(x, y, z, r, id, first_b(:10), second_b(:10), count_b, overflow, "Haufen vier Threads")
    call check("dichter Haufen: Präfix unabhängig von der Threadzahl", overflow .and. count_b == count_a .and. &
               all(first_a(:10) == first_b(:10)) .and. all(second_a(:10) == second_b(:10)))
    call check("dichter Haufen: alle verworfenen Paare gezählt", &
               runtime_limit_count("Haufen ein Thread") == int(COUNT, int64) * (COUNT - 1) / 2 - 10 .and. &
               runtime_limit_count("Haufen vier Threads") == runtime_limit_count("Haufen ein Thread"))

    ! Zellnummern außerhalb des Ganzzahlbereichs: Rückfall vor floor und vor der Nachbaraddition.
    r(:4) = 0.5_c_float
    y(:4) = 0.0_c_float
    z(:4) = 0.0_c_float
    do i = 1, 3
        select case (i)
        case (1)
            x(:4) = real(huge(1), c_float)
        case (2)
            x(:4) = -real(huge(1), c_float)
        case (3)
            x(:4) = 1.0e30_c_float
        end select
        call all_pairs_contacts(x(:4), y(:4), z(:4), r(:4), id(:4), first_a, second_a, count_a)
        call grid_contacts(x(:4), y(:4), z(:4), r(:4), id(:4), first_b, second_b, count_b)
        call check("große Zellnummern: alle sechs Paare in gewohnter Folge", count_a == 6 .and. count_b == 6 .and. &
                   all(first_a(:6) == first_b(:6)) .and. all(second_a(:6) == second_b(:6)))
    end do

    ! Größte nahe der 32-Bit-Grenze noch passende c_float-Zellen, inklusive negativer Produkte.
    edge = real(huge(1) - 127, c_float)
    centers(:, 1) = [edge, 0.0_c_float, 0.0_c_float]
    centers(:, 2) = [-edge, 0.0_c_float, 0.0_c_float]
    centers(:, 3) = [0.0_c_float, edge, -edge]
    centers(:, 4) = [edge, -edge, edge]
    radii = 0.0_c_float
    call rays%build(centers, radii)
    call check("große darstellbare Zellnummern: Gitter gültig", rays%valid)
    if (rays%valid) then
        ! Vorherige Streufunktion: Plätze 3, 4, 0, 3, mit stabiler Reihenfolge innerhalb eines Platzes.
        call check("Streubits an beiden Ganzzahlgrenzen unverändert", &
                   all(rays%first == [0, 1, 1, 1, 3, 4, 4, 4, 4]) .and. all(rays%order == [3, 1, 4, 2]))
    end if
    centers = 1.0e30_c_float
    call rays%build(centers, radii)
    call check("beliebig große Orte: Strahlgitter verweigert Umwandlung", .not. rays%valid)
    centers = 0.0_c_float
    call rays%build(centers, radii)
    call rays%query([1.0e30_c_float, 0.0_c_float, 0.0_c_float], &
                    [0.0_c_float, 0.0_c_float, 1.0_c_float], 1.0_c_float, ranks, candidate_count, usable)
    call check("beliebig großer Strahlanfang: sicherer Rückfall", .not. usable)

    ! Große Form weit weg (Fangboden 1e6 unter der Welt): zählt immer als Kandidat, schaltet die Grobphase aber
    ! nicht ab. Bisher ging span = 1e6 in die Rundungsschranke ein, und jeder Strahl lief linear.
    centers(:, 1) = [5.0_c_float, 0.0_c_float, 0.0_c_float]
    centers(:, 2) = [0.0_c_float, 0.0_c_float, 500.0_c_float]
    centers(:, 3) = [0.0_c_float, 0.0_c_float, -500.0_c_float]
    centers(:, 4) = [0.0_c_float, -1.0e6_c_float, 0.0_c_float]
    radii = [0.5_c_float, 0.5_c_float, 0.5_c_float, 1.0e7_c_float]
    call rays%build(centers, radii)
    call check("ferne große Form: Gitter gültig, eine Form in large", rays%valid .and. rays%large_count == 1)
    call rays%query([0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                    10.0_c_float, ranks, candidate_count, usable)
    call check("ferne große Form: Gitter benutzt, Kandidaten 1 und 4", usable .and. candidate_count == 2)
    if (usable .and. candidate_count == 2) call check("ferne große Form: Ränge geordnet", all(ranks(:2) == [1, 4]))
    ! Eine große Form jenseits jeder Zellnummer macht das Gitter nicht mehr ungültig; kleine Formen dort weiterhin.
    centers(:, 4) = [0.0_c_float, -1.0e30_c_float, 0.0_c_float]
    radii(4) = 1.0e31_c_float
    call rays%build(centers, radii)
    call check("große Form bei 1e30: Gitter gültig", rays%valid)
    radii(4) = 0.5_c_float
    call rays%build(centers, radii)
    call check("kleine Form bei 1e30: Gitter verweigert Umwandlung", .not. rays%valid)

    if (failures > 0) then
        print '(a, i0, a)', "broadphase_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "broadphase_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    pure recursive subroutine sort(values)
        integer(int64), intent(inout) :: values(:)

        integer(int64) :: pivot, swap
        integer :: low, high

        if (size(values) < 2) return
        pivot = values((size(values) + 1) / 2)
        low = 1
        high = size(values)
        do while (low <= high)
            do while (values(low) < pivot)
                low = low + 1
            end do
            do while (values(high) > pivot)
                high = high - 1
            end do
            if (low <= high) then
                swap = values(low)
                values(low) = values(high)
                values(high) = swap
                low = low + 1
                high = high - 1
            end if
        end do
        call sort(values(:high))
        call sort(values(low:))
    end subroutine sort

end program broadphase_check
