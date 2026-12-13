! Area: world
! Modultest für zones: Punkte in Quadern (auch gedrehten) und Kugeln, die Suche nach den Zonen eines Punkts, und
! Meldungen beim Betreten und Verlassen für beobachtete Punkte; Zonen aus konvexen Netzteilen (anlegen, versetzen,
! melden, entfernen, Platz neu vergeben).
program zones_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: zones
    use :: convex_parts, only: convex_set, build_convex_set
    use :: math3d, only: compose
    implicit none

    real(c_float), parameter :: QUARTER = 0.78539816_c_float
    type(zone_set), allocatable :: set
    integer :: failures, room, hall, ball, turned, list(4), count
    real(c_float) :: points(3, 2)
    logical :: ok
    type(convex_set) :: mesh
    character(len=:), allocatable :: problem
    integer :: crate, i

    failures = 0
    allocate (set)
    room = set%add_box(at(0.0, 1.0, 0.0), at(2.0, 1.0, 3.0), 0.0_c_float)
    hall = set%add_box(at(3.0, 1.0, 0.0), at(2.0, 1.0, 1.0), 0.0_c_float)
    ball = set%add_sphere(at(0.0, 10.0, 0.0), 1.5_c_float)
    turned = set%add_box(at(20.0, 0.0, 0.0), at(3.0, 1.0, 0.2), QUARTER)
    call check("vier Zonen mit Nummern ab 0", all([room, hall, ball, turned] == [0, 1, 2, 3]))

    call check("ein Punkt im Quader", set%contains(room, at(1.9, 1.9, -2.9)))
    call check("der Rand zählt dazu, knapp daneben nicht", set%contains(room, at(2.0, 1.0, 0.0)) &
               .and. .not. set%contains(room, at(2.01, 1.0, 0.0)) .and. .not. set%contains(room, at(0.0, 2.1, 0.0)))
    call check("die Kugel misst den Abstand", set%contains(ball, at(1.0, 11.0, 0.0)) &
               .and. .not. set%contains(ball, at(1.2, 11.0, 0.0)))
    ! Der gedrehte Quader ist ein schmaler Streifen schräg im Raum: Entlang seiner Länge liegt man drin, quer nicht.
    call check("ein gedrehter Quader folgt seiner Drehung", set%contains(turned, at(21.5, 0.0, -1.5)) &
               .and. .not. set%contains(turned, at(21.5, 0.0, 1.5)) .and. .not. set%contains(turned, at(22.9, 0.0, 0.0)))
    call check("eine Zone, die es nicht gibt, enthält nichts", .not. set%contains(77, at(0.0, 0.0, 0.0)) &
               .and. .not. set%contains(-1, at(0.0, 0.0, 0.0)))

    call set%find(at(1.5, 1.0, 0.0), list, count)
    call check("wo Raum und Flur sich überlappen, liegt man in beiden", count == 2 .and. all(list(:2) == [room, hall]))
    call set%find(at(50.0, 0.0, 0.0), list, count)
    call check("im Freien in keiner", count == 0)

    ! Zwei Beobachtete mit den Kennungen 100 und 200.
    ok = set%watch(100)
    ok = set%watch(200) .and. ok
    call check("zwei Punkte werden beobachtet, doppelt anmelden ändert nichts", ok .and. set%watch(100) &
               .and. set%watched_count == 2)
    points(:, 1) = at(-1.0, 1.0, 0.0)
    points(:, 2) = at(50.0, 0.0, 0.0)
    call set%update(points)
    call check("der erste betritt den Raum", set%event_count == 1 .and. all(set%events(:, 1) == [100, room, EVENT_ENTERED]))
    call set%update(points)
    call check("wer bleibt, wird nicht noch einmal gemeldet", set%event_count == 0)
    points(:, 1) = at(1.5, 1.0, 0.0)
    points(:, 2) = at(0.0, 10.0, 0.0)
    call set%update(points)
    call check("in die Überlappung: der Flur kommt dazu; der zweite betritt die Kugel", set%event_count == 2 &
               .and. all(set%events(:, 1) == [100, hall, EVENT_ENTERED]) .and. all(set%events(:, 2) == [200, ball, EVENT_ENTERED]))
    points(:, 1) = at(4.0, 1.0, 0.0)
    call set%update(points)
    call check("weiter in den Flur: Der Raum wird verlassen", set%event_count == 1 &
               .and. all(set%events(:, 1) == [100, room, EVENT_LEFT]))
    points(:, 1) = at(-1.0, 1.0, 0.0)
    call set%update(points)
    call check("zurück: erst verlassen, dann betreten", set%event_count == 2 &
               .and. all(set%events(:, 1) == [100, hall, EVENT_LEFT]) .and. all(set%events(:, 2) == [100, room, EVENT_ENTERED]))

    ! Eine Zone wandert unter einem Stehenden weg; eine entfernte meldet nichts.
    call set%move(room, at(100.0, 1.0, 0.0))
    call set%update(points)
    call check("versetzt man die Zone, verlässt sie, wer stehen bleibt", set%event_count == 1 &
               .and. all(set%events(:, 1) == [100, room, EVENT_LEFT]))
    call set%remove(ball)
    call set%update(points)
    call check("eine entfernte Zone verlässt man ohne Meldung", set%event_count == 0 .and. .not. set%exists(ball))
    call check("ihr Platz wird neu vergeben", set%add_sphere(at(0.0, 0.0, 0.0), 1.0_c_float) == ball)
    call set%unwatch(100)
    call check("wer nicht mehr beobachtet wird, ist aus der Liste", set%watched_count == 1 .and. set%watching(100) == 0 &
               .and. set%watching(200) == 1)
    ! Ein Quader-Netz (halbe Kanten 1) als Zone bei (50, 0, 0): anlegen, melden, versetzen, entfernen.
    call build_convex_set(reshape([(real(merge(1, -1, btest(i, 0)), c_float), real(merge(1, -1, btest(i, 1)), c_float), &
                                    real(merge(1, -1, btest(i, 2)), c_float), i = 0, 7)], [3, 8]), &
                          int([0, 2, 3, 0, 3, 1, 4, 5, 7, 4, 7, 6, 0, 1, 5, 0, 5, 4, 2, 6, 7, 2, 7, 3, 0, 4, 6, 0, 6, 2, &
                               1, 3, 7, 1, 7, 5], c_int32_t), [(1, i = 1, 12)], &
                          compose(at(50.0, 0.0, 0.0), at(0.0, 0.0, 0.0), at(1.0, 1.0, 1.0)), mesh, problem)
    crate = set%add_mesh(mesh, at(50.0, 0.0, 0.0))
    call check("eine Netzzone entsteht und hat die Form 3", crate >= 0 .and. set%shape(crate) == ZONE_MESH &
               .and. .not. allocated(mesh%planes))
    call check("die Netzzone enthält ihren Würfel samt Rand", set%contains(crate, at(51.0, 1.0, -1.0)) &
               .and. .not. set%contains(crate, at(51.01, 0.0, 0.0)))
    points(:, 1) = at(50.5, 0.0, 0.0)
    call set%update(points(:, 1:1))
    call check("wer in die Netzzone tritt, wird gemeldet", set%event_count == 1 &
               .and. all(set%events(:, 1) == [200, crate, EVENT_ENTERED]))
    call set%move(crate, at(60.0, 0.0, 0.0))
    call check("versetzt liegt sie am neuen Ort", set%contains(crate, at(60.9, 0.0, 0.0)) &
               .and. .not. set%contains(crate, at(50.5, 0.0, 0.0)))
    call set%update(points(:, 1:1))
    call check("versetzt man sie, verlässt sie, wer stehen bleibt", set%event_count == 1 &
               .and. all(set%events(:, 1) == [200, crate, EVENT_LEFT]))
    call set%remove(crate)
    call check("entfernt gibt sie ihre Ebenen frei", .not. set%exists(crate) .and. .not. allocated(set%meshes(crate)%planes))
    call check("ihr Platz wird als Quader neu vergeben", set%add_box(at(50.0, 0.0, 0.0), at(1.0, 1.0, 1.0), 0.0_c_float) &
               == crate .and. set%contains(crate, at(50.5, 0.0, 0.0)))
    call set%clear()
    call check("nach clear ist alles leer", .not. set%exists(room) .and. set%watched_count == 0)

    if (failures > 0) then
        print '(a, i0, a)', "zones_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "zones_check: alle Prüfungen bestanden"

contains

    pure function at(x, y, z) result(point)
        real, intent(in) :: x, y, z
        real(c_float) :: point(3)

        point = real([x, y, z], c_float)
    end function at

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program zones_check
