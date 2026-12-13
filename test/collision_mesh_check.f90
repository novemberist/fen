! Area: physics
! Modultest für collision_mesh: Abstand zwischen Punkt, Strecke und Dreieck, Suche im Quader, Strahlen (der erste Treffer und alle).
program collision_mesh_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: collision_mesh
    implicit none

    integer, parameter :: SIDE = 20
    type(triangle_mesh) :: mesh, stacked, lifted, compact, reference
    real(c_float) :: identity(4, 4)
    real(c_float) :: positions(3, (SIDE + 1)**2), transform(4, 4), a(3), b(3), c(3), nearest(3), other(3)
    real(c_float) :: distance, normal(3), low(3), high(3)
    integer(c_int32_t) :: indices(6 * SIDE**2)
    integer :: found(64), count, expected, failures, i, j, k, t
    logical :: inside, struck, backs(8)
    real(c_float) :: ways(8), facing(3, 8)

    failures = 0
    a = [0.0_c_float, 0.0_c_float, 0.0_c_float]
    b = [2.0_c_float, 0.0_c_float, 0.0_c_float]
    c = [0.0_c_float, 0.0_c_float, 2.0_c_float]

    call closest_on_triangle([0.5_c_float, 3.0_c_float, 0.5_c_float], a, b, c, nearest, inside)
    call check("Punkt über der Fläche: Lot auf die Fläche", close_to(nearest, [0.5, 0.0, 0.5]) .and. inside)
    call closest_on_triangle([-1.0_c_float, 1.0_c_float, -1.0_c_float], a, b, c, nearest, inside)
    call check("Punkt jenseits einer Ecke: die Ecke", close_to(nearest, [0.0, 0.0, 0.0]) .and. .not. inside)
    call closest_on_triangle([1.0_c_float, 1.0_c_float, -2.0_c_float], a, b, c, nearest, inside)
    call check("Punkt neben einer Kante: Punkt auf der Kante", close_to(nearest, [1.0, 0.0, 0.0]) .and. .not. inside)
    call closest_on_triangle([2.0_c_float, 0.0_c_float, 2.0_c_float], a, b, c, nearest, inside)
    call check("Punkt vor der schrägen Kante", close_to(nearest, [1.0, 0.0, 1.0]) .and. .not. inside)

    call closest_segment_triangle([0.5_c_float, 1.0_c_float, 0.5_c_float], [0.5_c_float, 3.0_c_float, 0.5_c_float], a, b, c, &
                                  nearest, other, inside)
    call check("senkrechte Strecke über der Fläche: unteres Ende", close_to(nearest, [0.5, 1.0, 0.5]) .and. &
               close_to(other, [0.5, 0.0, 0.5]) .and. inside)
    call closest_segment_triangle([0.5_c_float, -1.0_c_float, 0.5_c_float], [0.5_c_float, 1.0_c_float, 0.5_c_float], a, b, c, &
                                  nearest, other, inside)
    call check("Strecke durchstößt die Fläche: beide Punkte am Durchstoß", close_to(nearest, [0.5, 0.0, 0.5]) .and. &
               close_to(other, [0.5, 0.0, 0.5]) .and. inside)
    call closest_segment_triangle([1.0_c_float, 1.0_c_float, -3.0_c_float], [1.0_c_float, 1.0_c_float, -1.0_c_float], a, b, c, &
                                  nearest, other, inside)
    call check("waagrechte Strecke vor einer Kante: ihr nahes Ende", close_to(nearest, [1.0, 1.0, -1.0]) .and. &
               close_to(other, [1.0, 0.0, 0.0]) .and. .not. inside)
    call closest_segment_triangle([-1.0_c_float, 1.0_c_float, 3.0_c_float], [3.0_c_float, 1.0_c_float, -1.0_c_float], a, b, c, &
                                  nearest, other, inside)
    call check("Strecke längs über der schrägen Kante: Abstand 1 nach oben", abs(norm2(nearest - other) - 1.0_c_float) < 1.0e-4)

    ! Ein Gitter aus 20 mal 20 Feldern, je zwei Dreiecke, von -10 bis 10 in x und z, als sanfter Hang: y = 0,1 x.
    do j = 0, SIDE
        do i = 0, SIDE
            positions(:, j * (SIDE + 1) + i + 1) = [real(i, c_float) - 10.0_c_float, 0.0_c_float, real(j, c_float) - 10.0_c_float]
        end do
    end do
    k = 0
    do j = 0, SIDE - 1
        do i = 0, SIDE - 1
            t = j * (SIDE + 1) + i
            indices(k + 1:k + 6) = int([t, t + SIDE + 1, t + 1, t + 1, t + SIDE + 1, t + SIDE + 2], c_int32_t)
            k = k + 6
        end do
    end do
    transform = 0.0_c_float
    transform(1, 1) = 1.0_c_float
    transform(2, 2) = 1.0_c_float
    transform(3, 3) = 1.0_c_float
    transform(4, 4) = 1.0_c_float
    transform(2, 1) = 0.1_c_float
    call mesh%build(positions, indices, transform)
    identity = transform
    identity(2, 1) = 0.0_c_float
    call check("alle Dreiecke übernommen", mesh%triangle_count() == 2 * SIDE**2)
    call check("Quader um das Netz", close_to(mesh%low, [-10.0, -1.0, -10.0]) .and. close_to(mesh%high, [10.0, 1.0, 10.0]))
    call check("Normalen zeigen nach oben, Länge 1", all(mesh%normal(2, :) > 0.9_c_float) .and. &
               all(abs(norm2(mesh%normal, dim=1) - 1.0_c_float) < 1.0e-5))

    ! Die Suche im Quader findet dasselbe wie das Prüfen jedes einzelnen Dreiecks.
    low = [2.2_c_float, -5.0_c_float, -3.7_c_float]
    high = [4.4_c_float, 5.0_c_float, -1.2_c_float]
    call mesh%triangles_in_box(low, high, found, count)
    expected = 0
    do t = 1, mesh%triangle_count()
        if (all(minval(mesh%corner(:, :, t), dim=2) <= high) .and. all(maxval(mesh%corner(:, :, t), dim=2) >= low)) &
            expected = expected + 1
    end do
    call check("Suche im Quader findet genau die überlappenden Dreiecke", count == expected .and. count > 0 .and. count < 64)
    call mesh%triangles_in_box([50.0_c_float, 0.0_c_float, 0.0_c_float], [51.0_c_float, 1.0_c_float, 1.0_c_float], found, count)
    call check("Quader neben dem Netz findet nichts", count == 0)
    call mesh%triangles_in_box(mesh%low, mesh%high, found(:8), count)
    call check("volle Ergebnisliste: es bleibt bei ihrer Länge", count == 8)

    call mesh%raycast([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                      struck, distance, normal)
    call check("Strahl nach unten trifft den Hang in der richtigen Höhe", struck .and. abs(distance - (10.0_c_float - 0.33_c_float)) < 1.0e-3)
    call check("Normale zeigt dem Strahl entgegen", normal(2) > 0.9_c_float)
    call mesh%raycast([3.3_c_float, -10.0_c_float, -2.6_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], 50.0_c_float, &
                      struck, distance, normal)
    call check("von unten wird die Rückseite getroffen, Normale nach unten", struck .and. normal(2) < -0.9_c_float)
    call mesh%raycast([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 5.0_c_float, &
                      struck, distance, normal)
    call check("zu kurzer Strahl trifft nichts", .not. struck)
    call mesh%raycast([30.0_c_float, 10.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                      struck, distance, normal)
    call check("Strahl neben dem Netz trifft nichts", .not. struck)
    call mesh%raycast([-20.0_c_float, 0.5_c_float, 0.5_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], 50.0_c_float, &
                      struck, distance, normal)
    ! Waagrecht in Höhe 0,5: Der Hang erreicht diese Höhe bei x = 5.
    call check("flacher Strahl trifft den Hang, wo er die Höhe erreicht", struck .and. abs(distance - 25.0_c_float) < 1.0e-2)

    ! Alle Treffer eines Strahls: Der Hang y = 0,1 x wird einmal getroffen; drei Lagen übereinander (dasselbe Gitter
    ! noch zweimal, um 2 und 5 angehoben) ergeben drei Treffer in der Reihenfolge der Entfernung.
    call mesh%raycast_all([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                          ways, facing, backs, count)
    call check("alle Treffer: der Hang einmal, von vorn", count == 1 .and. abs(ways(1) - 9.67_c_float) < 1.0e-3 .and. &
               .not. backs(1) .and. facing(2, 1) > 0.9_c_float)
    call mesh%raycast_all([3.3_c_float, -10.0_c_float, -2.6_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], 50.0_c_float, &
                          ways, facing, backs, count)
    call check("alle Treffer: von unten von hinten, Normale dem Strahl entgegen", count == 1 .and. backs(1) .and. &
               facing(2, 1) < -0.9_c_float)
    ! Flach durch den Hang; er erreicht die Höhe auf einer Gitterlinie (x = 5), wo zwei Dreiecke zählen.
    call mesh%raycast_all([-20.0_c_float, 0.5_c_float, 0.5_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], 50.0_c_float, &
                          ways, facing, backs, count)
    call check("alle Treffer: derselbe erste Treffer wie raycast", count >= 1 .and. ways(1) == distance)
    call stacked%build(positions, [indices, indices, indices], transform)
    do t = 1, stacked%triangle_count()
        if (t > 2 * SIDE**2) stacked%corner(2, :, t) = stacked%corner(2, :, t) + merge(2.0_c_float, 5.0_c_float, t <= 4 * SIDE**2)
    end do
    call lifted%build(reshape(stacked%corner, [3, 3 * stacked%triangle_count()]), &
                      int([(t, t = 0, 3 * stacked%triangle_count() - 1)], c_int32_t), identity)
    call lifted%raycast_all([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                            ways, facing, backs, count)
    call check("drei Lagen: drei Treffer, die nächste zuerst", count == 3 .and. abs(ways(1) - 4.67_c_float) < 1.0e-3 .and. &
               abs(ways(2) - 7.67_c_float) < 1.0e-3 .and. abs(ways(3) - 9.67_c_float) < 1.0e-3)
    call lifted%raycast_all([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                            ways(:2), facing(:, :2), backs(:2), count)
    call check("volle Liste: die beiden nächsten bleiben", count == 2 .and. abs(ways(1) - 4.67_c_float) < 1.0e-3 .and. &
               abs(ways(2) - 7.67_c_float) < 1.0e-3)
    call lifted%raycast_all([3.3_c_float, 10.0_c_float, -2.6_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 6.0_c_float, &
                            ways, facing, backs, count)
    call check("die Reichweite begrenzt", count == 1)
    ! Genau auf einer Gitterlinie (x = 3, z = -2,5 ist ein Eckpunkt): Jedes Dreieck dort zählt für sich, alle in
    ! derselben Entfernung, in fester Folge.
    call mesh%raycast_all([3.0_c_float, 10.0_c_float, -2.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], 50.0_c_float, &
                          ways, facing, backs, count)
    call check("auf einem Eckpunkt: mehrere Dreiecke in derselben Entfernung", count >= 2 .and. &
               all(abs(ways(:count) - 9.7_c_float) < 1.0e-3))

    ! Kürzen ohne Selbstzuweisung: gültige Dreiecke behalten ihre Bits, auch zwischen entarteten Einträgen.
    call reference%build(reshape([a, b, c], [3, 3]), [0_c_int32_t, 1_c_int32_t, 2_c_int32_t], identity)
    do i = 1, 6
        call compact%build(reshape([a, b, c], [3, 3]), &
                           [0_c_int32_t, 0_c_int32_t, 0_c_int32_t, 0_c_int32_t, 1_c_int32_t, 2_c_int32_t, &
                            2_c_int32_t, 2_c_int32_t, 2_c_int32_t], identity)
        call check("entartete Dreiecke entfernt, genaue Feldgrößen", compact%triangle_count() == 1 .and. &
                   size(compact%corner, 3) == 1 .and. size(compact%normal, 2) == 1)
        call check("Kürzen erhält Ecken und Normalen bitgleich", &
                   all(transfer(compact%corner, [0_c_int32_t]) == transfer(reference%corner, [0_c_int32_t])) .and. &
                   all(transfer(compact%normal, [0_c_int32_t]) == transfer(reference%normal, [0_c_int32_t])))
        call compact%build(reshape([a, b, c], [3, 3]), [0_c_int32_t, 0_c_int32_t, 0_c_int32_t], identity)
        call check("nur entartete Dreiecke: leere Felder und kein Baum", compact%triangle_count() == 0 .and. &
                   size(compact%normal) == 0 .and. compact%node_total == 0)
    end do

    ! Tritt-Prüfung der Spielfigur: Eine begehbare Rampe vor einer Wand im selben Netz. raycast liefert nur die
    ! Rampe; raycast_blocking muss die Wand dahinter finden, sonst gälte eine zu kurze Trittfläche als Setzstufe.
    block
        type(triangle_mesh) :: ramp_wall
        real(c_float) :: block_points(3, 8), block_distance, block_normal(3)
        integer(c_int32_t) :: block_faces(12)

        block_points = reshape([0.0_c_float, 0.0_c_float, 4.0_c_float, 1.0_c_float, 0.8_c_float, 4.0_c_float, &
                                1.0_c_float, 0.8_c_float, -4.0_c_float, 0.0_c_float, 0.0_c_float, -4.0_c_float, &
                                1.5_c_float, 0.0_c_float, 4.0_c_float, 1.5_c_float, 2.0_c_float, 4.0_c_float, &
                                1.5_c_float, 2.0_c_float, -4.0_c_float, 1.5_c_float, 0.0_c_float, -4.0_c_float], [3, 8])
        block_faces = int([0, 1, 2, 0, 2, 3, 4, 5, 6, 4, 6, 7], c_int32_t)
        call ramp_wall%build(block_points, block_faces, identity)
        call ramp_wall%raycast([-1.0_c_float, 0.1_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                               10.0_c_float, struck, block_distance, block_normal)
        call check("erster Treffer ist die begehbare Rampe", struck .and. block_normal(2) > 0.7_c_float .and. &
                   abs(block_distance - 1.125_c_float) < 1.0e-3)
        call ramp_wall%raycast_blocking([-1.0_c_float, 0.1_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                                        10.0_c_float, 0.707_c_float, struck, block_distance, block_normal)
        call check("hinter der Rampe blockiert die Wand", struck .and. abs(block_normal(2)) < 1.0e-3_c_float .and. &
                   abs(block_distance - 2.5_c_float) < 1.0e-3)
        call ramp_wall%raycast_blocking([-1.0_c_float, 0.1_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                                        2.0_c_float, 0.707_c_float, struck, block_distance, block_normal)
        call check("nur die Rampe im Weg: keine Wand", .not. struck)
    end block

    call compare_box_searches()

    if (failures > 0) then
        print '(a, i0, a)', "collision_mesh_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "collision_mesh_check: alle Prüfungen bestanden"

contains

    ! Feste Zufallsfolge, volle Listen und kurze Präfixe: nicht nur Trefferzahl, sondern jede Nummer und Reihenfolge.
    subroutine compare_box_searches()
        integer, parameter :: TRIANGLES = 257
        type(triangle_mesh) :: random_mesh
        real(c_float) :: points(3, 3 * TRIANGLES), box_low(3), box_high(3), point(3), radius(3)
        integer(c_int32_t) :: faces(3 * TRIANGLES)
        integer :: old(TRIANGLES + 2), new(TRIANGLES + 2), old_count, new_count, scene, trial, axis, vertex, total, room
        integer(int64) :: seed

        seed = 104729_int64
        faces = int([(vertex - 1, vertex = 1, size(faces))], c_int32_t)
        do scene = 0, 24
            total = TRIANGLES
            if (scene == 0) total = 0
            if (scene == 1) total = 1
            do vertex = 1, 3 * total
                do axis = 1, 3
                    points(axis, vertex) = 20.0_c_float * random_unit(seed) - 10.0_c_float
                end do
                ! Entartete Dreiecke zwischen gültigen, im dritten Netz ausschließlich entartete.
                if (mod(vertex, 3) /= 0) cycle
                if (scene == 2 .or. mod(vertex, 15) == 0) then
                    points(:, vertex - 1) = points(:, vertex - 2)
                    points(:, vertex) = points(:, vertex - 2)
                end if
            end do
            call random_mesh%build(points(:, :3 * total), faces(:3 * total), identity)
            do trial = 1, 204
                do axis = 1, 3
                    point(axis) = 40.0_c_float * random_unit(seed) - 20.0_c_float
                    radius(axis) = 8.0_c_float * random_unit(seed)
                end do
                box_low = point - radius
                box_high = point + radius
                if (trial == 1) then
                    box_low = -100.0_c_float
                    box_high = 100.0_c_float
                else if (trial == 2) then
                    box_low = 100.0_c_float
                    box_high = 101.0_c_float
                else if (trial == 3) then
                    box_low = random_mesh%low
                    box_high = random_mesh%high
                else if (trial == 4 .and. random_mesh%triangle_count() > 0) then
                    box_low = random_mesh%corner(:, 1, 1)
                    box_high = box_low
                end if
                ! Auch 0, 1 und 96 Plätze; unbeschriebene Plätze müssen unverändert bleiben.
                do room = 0, TRIANGLES, 1
                    if (room > 1 .and. room /= 96 .and. room /= TRIANGLES) cycle
                    old = -777
                    new = -777
                    call random_mesh%triangles_in_box_reference(box_low, box_high, old(:room), old_count)
                    call random_mesh%triangles_in_box(box_low, box_high, new(:room), new_count)
                    call check("Kastensuche alt/neu: Anzahl, Folge und unbeschriebene Plätze gleich", &
                               old_count == new_count .and. all(old == new))
                end do
            end do
            ! Umschalten darf auch bei einem wiederverwendeten Netz die Suche nicht ändern.
            random_mesh%reference_boxes = .true.
            call random_mesh%triangles_in_box(box_low, box_high, new, new_count)
            call random_mesh%triangles_in_box_reference(box_low, box_high, old, old_count)
            call check("benannter Prüfweg über die normale Schnittstelle", &
                       old_count == new_count .and. all(old(:old_count) == new(:new_count)))
        end do
    end subroutine compare_box_searches

    function random_unit(seed) result(value)
        integer(int64), intent(inout) :: seed
        real(c_float) :: value

        ! Das Produkt passt vollständig in int64, keine undefinierte Überlauf-Zufallsfolge.
        seed = modulo(seed * 48271_int64, 2147483647_int64)
        value = real(seed, c_float) / 2147483647.0_c_float
    end function random_unit

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-4_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program collision_mesh_check
