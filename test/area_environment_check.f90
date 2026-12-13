! Area: sky
! Modultest für area_environment (Umgebung je Bereich): Bereiche anlegen, ersetzen, wegnehmen; welcher Bereich an einem
! Punkt gilt (Quader, Kugel, Netz; Vorrang kleinster Rauminhalt, dann Zonennummer; nur Bereiche mit Feldern der
! gefragten Art), Gewicht im Übergangsband, verschwundene und versetzte Zonen, volle Tabelle.
program area_environment_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: zones
    use :: area_environment
    use :: convex_parts, only: convex_set, build_convex_set
    use :: math3d, only: identity
    implicit none

    type(zone_set), allocatable :: world
    type(area_table), allocatable :: table
    type(convex_set) :: mesh
    character(len=:), allocatable :: problem
    real(c_float), allocatable :: points(:, :)
    integer(c_int32_t), allocatable :: indices(:)
    integer, allocatable :: parts(:)
    integer :: failures, hall, room, ball, crate, area, revision, k, extra
    real(c_float) :: weight
    real(c_float), parameter :: NONE3(3) = 0.0_c_float
    logical :: ok

    failures = 0
    allocate (world, table)
    hall = world%add_box(at(0.0, 0.0, 0.0), at(10.0, 4.0, 10.0), 0.0_c_float)
    room = world%add_box(at(2.0, 0.0, 0.0), at(2.0, 2.0, 2.0), 0.0_c_float)
    ball = world%add_sphere(at(30.0, 0.0, 0.0), 2.0_c_float)

    call check("ohne Bereiche gilt keiner", locate_at(at(0.0, 0.0, 0.0)) == 0)
    ok = table%put(world, hall, AREA_AMBIENT, at(0.5, 0.5, 0.5), NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, &
                   0.0_c_float)
    call check("Bereich an der Halle", ok .and. table%count == 1)
    ok = table%put(world, room, ior(AREA_SUN, AREA_FOG_RANGE), NONE3, at(0.1, 0.2, 0.3), 0.0_c_float, 1.0_c_float, &
                   8.0_c_float, NONE3, 0.0_c_float)
    call check("Bereich am Raum in der Halle", ok .and. table%count == 2)
    call check("Satz: Felder, Gewicht 1, Werte", table%values(4, 2) == real(ior(AREA_SUN, AREA_FOG_RANGE), c_float) &
               .and. table%values(8, 2) == 1.0_c_float .and. all(table%values(5:7, 2) == at(0.1, 0.2, 0.3)) &
               .and. table%values(13, 2) == 1.0_c_float .and. table%values(14, 2) == 8.0_c_float)
    call check("in beiden gilt der kleinere (Raum)", table%zone(locate_at(at(2.5, 0.0, 0.0))) == room)
    call check("in der Halle allein die Halle", table%zone(locate_at(at(-5.0, 0.0, 0.0))) == hall)
    call check("außerhalb keiner", locate_at(at(50.0, 0.0, 0.0)) == 0)

    ! Gleich groß: die kleinere Zonennummer gewinnt, gleich in welcher Reihenfolge die Bereiche entstanden.
    extra = world%add_box(at(2.0, 0.0, 0.0), at(2.0, 2.0, 2.0), 0.0_c_float)
    ok = table%put(world, extra, AREA_AMBIENT, NONE3, NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, 0.0_c_float)
    call check("gleicher Rauminhalt: kleinere Zonennummer", table%zone(locate_at(at(2.5, 0.0, 0.0))) == room)
    call table%drop(extra)
    call world%remove(extra)

    ! Nur Bereiche mit Feldern der gefragten Art: ein innerer Bereich nur mit Feldern der Kamera lässt den äußeren gelten.
    ok = table%put(world, room, AREA_CAMERA, NONE3, NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, 0.0_c_float)
    call check("ersetzen behält die Zahl", ok .and. table%count == 2)
    call check("Entity im Raum ohne Felder je Entity: die Halle", table%zone(locate_at(at(2.5, 0.0, 0.0))) == hall)
    call table%locate(world, at(2.5, 0.0, 0.0), AREA_CAMERA, area, weight)
    call check("Kamera im Raum: der Raum", area > 0 .and. table%zone(max(area, 1)) == room)
    call table%locate(world, at(-5.0, 0.0, 0.0), AREA_CAMERA, area, weight)
    call check("Kamera in der Halle: kein Bereich mit Feldern der Kamera", area == 0)
    call check("der Satz trägt nur die Bits je Entity", table%values(4, table%slot_of(room)) == 0.0_c_float)

    ! Übergangsband: Gewicht = Tiefe / blend.
    ok = table%put(world, ball, AREA_AMBIENT, NONE3, NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, 1.0_c_float)
    call table%locate(world, at(30.0, 0.0, 0.0), AREA_ENTITY_FIELDS, area, weight)
    call check("Kugel, Mitte (Tiefe 2, Band 1): Gewicht 1", weight == 1.0_c_float)
    call table%locate(world, at(31.5, 0.0, 0.0), AREA_ENTITY_FIELDS, area, weight)
    call check("Kugel, 0,5 tief: Gewicht 0,5", abs(weight - 0.5_c_float) < 1.0e-6_c_float)
    ok = table%put(world, hall, AREA_AMBIENT, NONE3, NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, 4.0_c_float)
    call table%locate(world, at(-8.0, 3.0, 0.0), AREA_ENTITY_FIELDS, area, weight)
    call check("Quader: die nächste Wand zählt (y 1 tief, Band 4: 0,25)", abs(weight - 0.25_c_float) < 1.0e-6_c_float)
    call check("Gewicht 0 am Rand", area_depth(world, hall, at(10.0, 0.0, 0.0)) == 0.0_c_float)

    ! Netz: ein Quader aus Dreiecken (halbe Kanten 2, 1, 3 um 50, 0, 0); Tiefe zur nächsten Ebene.
    call box(at(48.0, -1.0, -3.0), at(52.0, 1.0, 3.0), points, indices)
    parts = [(1, k = 1, size(indices) / 3)]
    call build_convex_set(points, indices, parts, identity(), mesh, problem)
    crate = world%add_mesh(mesh, at(50.0, 0.0, 0.0))
    call check("Netzzone", len(problem) == 0 .and. crate >= 0)
    ok = table%put(world, crate, AREA_FOG_DENSITY, NONE3, NONE3, 0.5_c_float, 0.0_c_float, 0.0_c_float, NONE3, &
                   2.0_c_float)
    ! Der Hüllquader des Raums ist um die Duldung des Netzes größer (convex_parts.f90).
    call check("Rauminhalt des Netzes aus dem Hüllquader (48)", &
               abs(table%volume(table%slot_of(crate)) - 48.0d0) < 5.0d-2)
    call table%locate(world, at(50.5, 0.0, 0.0), AREA_ENTITY_FIELDS, area, weight)
    call check("Netz: in der Mitte 1 tief (y), Band 2: 0,5", table%zone(max(area, 1)) == crate &
               .and. abs(weight - 0.5_c_float) < 1.0e-5_c_float)

    ! Versetzen und Wegnehmen.
    revision = table%revision
    call world%move(ball, at(30.0, 5.0, 0.0))
    call table%refresh(world)
    call check("versetzte Zone zählt als Änderung", table%revision > revision)
    k = table%count
    call world%remove(ball)
    call table%refresh(world)
    call check("verschwundene Zone verliert ihren Bereich", table%count == k - 1 .and. table%slot_of(ball) == 0)
    call table%drop(room)
    call check("drop nimmt den Bereich, die Halle bleibt", table%slot_of(room) == 0 .and. table%slot_of(hall) > 0)
    call check("put ohne Zone: abgelehnt", .not. table%put(world, 999, AREA_AMBIENT, NONE3, NONE3, 0.0_c_float, &
                                                            0.0_c_float, 0.0_c_float, NONE3, 0.0_c_float))

    ! Volle Tabelle: der Bereich 257 wird abgelehnt, der Stand bleibt.
    call table%clear()
    do k = 1, MAX_AREAS + 1
        extra = world%add_sphere(at(real(100 + k), 0.0, 0.0), 0.1_c_float)
        ok = table%put(world, extra, AREA_AMBIENT, NONE3, NONE3, 0.0_c_float, 0.0_c_float, 0.0_c_float, NONE3, &
                       0.0_c_float)
    end do
    call check("höchstens 256 Bereiche, der 257. abgelehnt", .not. ok .and. table%count == MAX_AREAS)

    if (failures > 0) then
        print '(a, i0, a)', "area_environment_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "area_environment_check: alle Prüfungen bestanden"

contains

    function locate_at(point) result(found)
        real(c_float), intent(in) :: point(3)
        integer :: found

        real(c_float) :: share

        call table%locate(world, point, AREA_ENTITY_FIELDS, found, share)
    end function locate_at

    pure function at(x, y, z) result(point)
        real, intent(in) :: x, y, z
        real(c_float) :: point(3)

        point = real([x, y, z], c_float)
    end function at

    subroutine box(low, high, corners, triangles)
        real(c_float), intent(in) :: low(3), high(3)
        real(c_float), allocatable, intent(out) :: corners(:, :)
        integer(c_int32_t), allocatable, intent(out) :: triangles(:)

        integer :: c

        allocate (corners(3, 8))
        do c = 0, 7
            corners(:, c + 1) = merge(high, low, [btest(c, 0), btest(c, 1), btest(c, 2)])
        end do
        triangles = [0, 2, 3, 0, 3, 1, 4, 5, 7, 4, 7, 6, 0, 1, 5, 0, 5, 4, 2, 6, 7, 2, 7, 3, 0, 4, 6, 0, 6, 2, &
                     1, 3, 7, 1, 7, 5]
    end subroutine box

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program area_environment_check
