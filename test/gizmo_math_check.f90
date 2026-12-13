! Area: editor
! Modultest der reinen Griffrechnung: Raster in Welt und lokal, Winkel über mehrere Umdrehungen, streifender Blick,
! nächster Punkt einer Achse, Drehen und Skalieren um einen Drehpunkt, Umrechnung in die lokale Lage über eine gedrehte
! und skalierte Elternmatrix, Projektion und Trefferdistanzen im Bildraum. Rechnet ohne Grafik.
program gizmo_math_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: compose, perspective, rotation_y, rotation_z, translation
    use :: gizmo_math
    implicit none

    integer :: checks = 0, failures = 0

    call check_snapping()
    call check_angles()
    call check_rays()
    call check_transforms()
    call check_local_pose()
    call check_projection()
    if (failures == 0) then
        print '(a)', 'gizmo_math_check: alle Prüfungen bestanden'
    else
        print '(a, i0, a, i0, a)', 'gizmo_math_check: ', failures, ' von ', checks, ' Prüfungen fehlgeschlagen'
        error stop 1
    end if

contains

    subroutine expectation(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (condition) return
        failures = failures + 1
        print '(2a)', 'FEHLER: ', label
    end subroutine expectation

    function near(a, b) result(equal)
        real(c_float), intent(in) :: a, b
        logical :: equal

        equal = abs(a - b) < 1.0e-4_c_float
    end function near

    function near_vector(a, b) result(equal)
        real(c_float), intent(in) :: a(3), b(3)
        logical :: equal

        equal = all(abs(a - b) < 1.0e-4_c_float)
    end function near_vector

    function degrees(value) result(radians)
        real(c_float), intent(in) :: value
        real(c_float) :: radians

        radians = value * GIZMO_PI / 180.0_c_float
    end function degrees

    ! Punkt einer 4x4-Matrix auf einen Weltpunkt anwenden.
    function apply(matrix, point) result(moved)
        real(c_float), intent(in) :: matrix(4, 4), point(3)
        real(c_float) :: moved(3)

        moved = matmul(matrix(1:3, 1:3), point) + matrix(1:3, 4)
    end function apply

    subroutine check_snapping()
        real(c_float) :: axes(3, 3), delta(3), snapped(3), expected(3)

        call expectation("Raster: 1,24 auf 0,5 ist 1,0", near(snap_value(1.24_c_float, 0.5_c_float), 1.0_c_float))
        call expectation("Raster: 1,26 auf 0,5 ist 1,5", near(snap_value(1.26_c_float, 0.5_c_float), 1.5_c_float))
        call expectation("Raster: -1,3 auf 0,5 ist -1,5", near(snap_value(-1.3_c_float, 0.5_c_float), -1.5_c_float))
        call expectation("Raster aus lässt den Wert stehen", near(snap_value(0.37_c_float, 0.0_c_float), 0.37_c_float))
        call expectation("Faktor: 1,26 auf 0,1 ist 1,3", near(snap_factor(1.26_c_float, 0.1_c_float), 1.3_c_float))
        call expectation("Faktor: 1,0 bleibt 1,0", near(snap_factor(1.0_c_float, 0.1_c_float), 1.0_c_float))
        call expectation("Winkel: 44 Grad auf 15 ist 45", near(snap_angle(degrees(44.0_c_float), 15.0_c_float), &
                                                              degrees(45.0_c_float)))
        call expectation("Winkel: 100 Grad auf 90 ist 90", near(snap_angle(degrees(100.0_c_float), 90.0_c_float), &
                                                                degrees(90.0_c_float)))
        ! Welt: die Zahlen selbst liegen auf dem Raster.
        delta = [0.62_c_float, -0.38_c_float, 0.1_c_float]
        snapped = snap_frame([0.7,1.2,-0.4], identity_frame(), [0.5,0.75,0.0])
        call expectation("Rechteckiges Raster: eigene Schrittweite je Achse", near_vector(snapped, [0.5,1.5,-0.4]))
        snapped = snap_frame(delta, identity_frame(), 0.5_c_float)
        call expectation("Fangen in Welt: x auf 0,5", near(snapped(1), 0.5_c_float))
        call expectation("Fangen in Welt: y auf -0,5", near(snapped(2), -0.5_c_float))
        call expectation("Fangen in Welt: z bleibt nah 0", near(snapped(3), 0.0_c_float))
        ! Lokal: ein um 45 Grad gedrehter Rahmen; der Versatz wird dort gerastert und zurückgedreht.
        axes = frame_from_rotation([0.0_c_float, 0.0_c_float, degrees(45.0_c_float)])
        delta = [0.7_c_float, 0.7_c_float, 0.0_c_float]
        snapped = snap_frame(delta, axes, 0.5_c_float)
        expected = matmul(axes, [1.0_c_float, 0.0_c_float, 0.0_c_float])
        call expectation("Fangen lokal: Raster im gedrehten Rahmen", near_vector(snapped, expected))
        call expectation("Fangen lokal: Betrag 1", near(norm2(snapped), 1.0_c_float))
    end subroutine check_snapping

    function identity_frame() result(axes)
        real(c_float) :: axes(3, 3)

        axes = 0.0_c_float
        axes(1, 1) = 1.0_c_float
        axes(2, 2) = 1.0_c_float
        axes(3, 3) = 1.0_c_float
    end function identity_frame

    subroutine check_angles()
        real(c_float) :: angle, previous

        call expectation("Winkel: roh -3 bei vorher 3 ergibt 3,283", &
                         near(continue_angle(3.0_c_float, -3.0_c_float), 3.2831853_c_float))
        call expectation("Winkel: roh 0,1 bei vorher 6,2 ergibt 6,383", &
                         near(continue_angle(6.2_c_float, 0.1_c_float), 6.3831853_c_float))
        call expectation("Winkel: roh -0,1 bei vorher -6,2 ergibt -6,383", &
                         near(continue_angle(-6.2_c_float, -0.1_c_float), -6.3831853_c_float))
        ! Mehrere Umdrehungen: 0 bis 4 pi in kleinen Schritten; der fortgeführte Winkel zählt weiter.
        previous = 0.0_c_float
        do angle = 0.3_c_float, 4.0_c_float * GIZMO_PI, 0.3_c_float
            previous = continue_angle(previous, modulo(angle + GIZMO_PI, 2.0_c_float * GIZMO_PI) - GIZMO_PI)
        end do
        call expectation("Winkel: über zwei Umdrehungen fortgeführt", previous > 4.0_c_float * GIZMO_PI - 0.3_c_float)
        ! Bildraum: rechts nach unten ist bei einer Achse zum Betrachter eine negative Drehung.
        call expectation("Bildwinkel: rechts nach unten bei Achse zum Betrachter", &
                         near(screen_rotation_angle([0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float], &
                                                    [0.0_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                                                    [0.0_c_float, 0.0_c_float, -1.0_c_float]), -0.5_c_float * GIZMO_PI))
        call expectation("Bildwinkel: dieselbe Bewegung bei Achse vom Betrachter weg", &
                         near(screen_rotation_angle([0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float], &
                                                    [0.0_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                                                    [0.0_c_float, 0.0_c_float, -1.0_c_float]), 0.5_c_float * GIZMO_PI))
        call expectation("Bildwinkel: ohne Zeigervektor 0", near(screen_rotation_angle([0.0_c_float, 0.0_c_float], &
                                                                                      [0.0_c_float, 0.0_c_float], &
                                                                                      [1.0_c_float, 0.0_c_float], &
                                                                                      [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                                                                                      [0.0_c_float, 0.0_c_float, -1.0_c_float]), &
                                                                     0.0_c_float))
    end subroutine check_angles

    subroutine check_rays()
        real(c_float) :: point(3)
        logical :: ok
        real(c_float) :: origin(3), direction(3)

        call ray_plane([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], point, ok)
        call expectation("Ebene: Schnitt im Ursprung", ok .and. near_vector(point, [0.0_c_float, 0.0_c_float, 0.0_c_float]))
        call ray_plane([5.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, -0.01_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], point, ok)
        call expectation("Ebene: streifender Blick ist kein Treffer", .not. ok)
        call ray_plane([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                       [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], point, ok)
        call expectation("Ebene: hinter dem Ursprung ist kein Treffer", .not. ok)
        call closest_on_axis([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], point, ok)
        call expectation("Achse: nächster Punkt bei x=0", ok .and. near_vector(point, [0.0_c_float, 0.0_c_float, 0.0_c_float]))
        call closest_on_axis([1.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], point, ok)
        call expectation("Achse: nächster Punkt bei x=1", ok .and. near(point(1), 1.0_c_float))
        call closest_on_axis([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                             [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], point, ok)
        call expectation("Achse: parallel zum Strahl ist nicht bestimmt", .not. ok)
        origin = [0.0_c_float, 0.0_c_float, 0.0_c_float]
        direction = [2.0_c_float, 0.0_c_float, 0.0_c_float]
        call expectation("Achsenlage: 2 Einheiten auf x", near(axis_position([2.0_c_float, 0.0_c_float, 0.0_c_float], &
                                                                            origin, direction), 2.0_c_float))
    end subroutine check_rays

    subroutine check_transforms()
        real(c_float) :: matrix(4, 4), axes(3, 3)

        matrix = rotation_about([1.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                degrees(90.0_c_float))
        call expectation("Drehen: Punkt um den Drehpunkt", near_vector(apply(matrix, [2.0_c_float, 0.0_c_float, 0.0_c_float]), &
                                                                        [1.0_c_float, 0.0_c_float, -1.0_c_float]))
        call expectation("Drehen: Drehpunkt bleibt", near_vector(apply(matrix, [1.0_c_float, 0.0_c_float, 0.0_c_float]), &
                                                                  [1.0_c_float, 0.0_c_float, 0.0_c_float]))
        matrix = scale_about([1.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], 2.0_c_float)
        call expectation("Skalieren: nur die Achse wächst", near_vector(apply(matrix, [2.0_c_float, 1.0_c_float, 0.0_c_float]), &
                                                                         [3.0_c_float, 1.0_c_float, 0.0_c_float]))
        matrix = uniform_scale_about([1.0_c_float, 0.0_c_float, 0.0_c_float], 2.0_c_float)
        call expectation("Skalieren: gleichmäßig um den Drehpunkt", near_vector(apply(matrix, [1.0_c_float, 1.0_c_float, 0.0_c_float]), &
                                                                                 [1.0_c_float, 2.0_c_float, 0.0_c_float]))
        axes = frame_from_rotation([0.0_c_float, degrees(90.0_c_float), 0.0_c_float])
        call expectation("Rahmen: x zeigt nach -z", near_vector(axes(:, 1), [0.0_c_float, 0.0_c_float, -1.0_c_float]))
        call expectation("Rahmen: z zeigt nach +x", near_vector(axes(:, 3), [1.0_c_float, 0.0_c_float, 0.0_c_float]))
        call expectation("Größe in Bildpunkten: 96 bei Tiefe 10", &
                         near(world_size_for_pixels(10.0_c_float, degrees(90.0_c_float), 720.0_c_float, &
                                                    96.0_c_float, 720.0_c_float), 2.6666667_c_float))
        call expectation("Größe in Bildpunkten: doppelte Tiefe, doppelte Länge", &
                         near(world_size_for_pixels(20.0_c_float, degrees(90.0_c_float), 720.0_c_float, &
                                                    96.0_c_float, 720.0_c_float), 5.3333333_c_float))
        call expectation("Größe in Bildpunkten: doppelte Fensterhöhe, halbe Länge", &
                         near(world_size_for_pixels(10.0_c_float, degrees(90.0_c_float), 720.0_c_float, &
                                                    96.0_c_float, 1440.0_c_float), 1.3333333_c_float))
    end subroutine check_transforms

    subroutine check_local_pose()
        real(c_float) :: reference(4, 4), world(4, 4), position(3), rotation(3), scale(3)
        logical :: ok
        real(c_float) :: values(12)

        reference = compose([2.0_c_float, 0.0_c_float, -2.0_c_float], [0.0_c_float, degrees(90.0_c_float), 0.0_c_float], &
                            [2.0_c_float, 2.0_c_float, 2.0_c_float])
        world = local_to_world(reference, [1.0_c_float, 0.5_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                               [1.0_c_float, 1.0_c_float, 1.0_c_float])
        call world_to_local(reference, world, position, rotation, scale, ok)
        call expectation("Eltern gedreht und skaliert: örtliche Lage kommt zurück", ok .and. &
                         near_vector(position, [1.0_c_float, 0.5_c_float, 0.0_c_float]))
        call expectation("Eltern gedreht und skaliert: Größe 1", near_vector(scale, [1.0_c_float, 1.0_c_float, 1.0_c_float]))
        call expectation("Eltern gedreht und skaliert: Drehung 0", near(rotation(2), 0.0_c_float))
        ! Ein Weltversatz nach oben ist im um 90 Grad um z gedrehten Elternraum ein Versatz nach x.
        reference = compose([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, degrees(90.0_c_float)], &
                            [1.0_c_float, 1.0_c_float, 1.0_c_float])
        world = compose([0.0_c_float, 1.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                        [1.0_c_float, 1.0_c_float, 1.0_c_float])
        call world_to_local(reference, world, position, rotation, scale, ok)
        call expectation("Eltern um z gedreht: oben wird lokal x", ok .and. &
                         near_vector(position, [1.0_c_float, 0.0_c_float, 0.0_c_float]))
        ! Eine nicht umkehrbare Elternmatrix wird abgelehnt.
        reference = 0.0_c_float
        reference(4, 4) = 1.0_c_float
        call world_to_local(reference, world, position, rotation, scale, ok)
        call expectation("Eltern ohne Volumen wird abgelehnt", .not. ok)
        ! Zwölf Zahlen der Skripte werden zur spaltenweisen Matrix.
        values = [1.0_c_float, 2.0_c_float, 3.0_c_float, 4.0_c_float, 5.0_c_float, 6.0_c_float, &
                  7.0_c_float, 8.0_c_float, 9.0_c_float, 10.0_c_float, 11.0_c_float, 12.0_c_float]
        world = pack_affine(values)
        call expectation("Packen: erste Spalte", near_vector(world(1:3, 1), [1.0_c_float, 2.0_c_float, 3.0_c_float]))
        call expectation("Packen: Ort", near_vector(world(1:3, 4), [10.0_c_float, 11.0_c_float, 12.0_c_float]))
        call expectation("Packen: letzte Zeile", near(world(4, 4), 1.0_c_float) .and. near(world(4, 1), 0.0_c_float))
    end subroutine check_local_pose

    subroutine check_projection()
        real(c_float) :: view_projection(4, 4), x, y
        logical :: ok
        real(c_float) :: corners(2, 4), points(2, 5)

        view_projection = perspective(degrees(90.0_c_float), 1.0_c_float, 0.1_c_float, 100.0_c_float)
        call project_point(view_projection, [0.0_c_float, 0.0_c_float, -1.0_c_float], x, y, ok)
        call expectation("Projektion: Mitte", ok .and. near(x, 0.5_c_float) .and. near(y, 0.5_c_float))
        call project_point(view_projection, [1.0_c_float, 0.0_c_float, -1.0_c_float], x, y, ok)
        call expectation("Projektion: rechter Rand", ok .and. near(x, 1.0_c_float) .and. near(y, 0.5_c_float))
        call project_point(view_projection, [0.0_c_float, -1.0_c_float, -1.0_c_float], x, y, ok)
        call expectation("Projektion: unten ist größeres y", ok .and. near(y, 1.0_c_float))
        call project_point(view_projection, [0.0_c_float, 0.0_c_float, 1.0_c_float], x, y, ok)
        call expectation("Projektion: hinter der Kamera", .not. ok)
        call expectation("Strecke: Abstand senkrecht", near(distance_to_segment(5.0_c_float, 3.0_c_float, 0.0_c_float, &
                                                                               0.0_c_float, 10.0_c_float, 0.0_c_float), 3.0_c_float))
        call expectation("Strecke: Abstand hinter dem Anfang", near(distance_to_segment(-3.0_c_float, 4.0_c_float, 0.0_c_float, &
                                                                                       0.0_c_float, 10.0_c_float, 0.0_c_float), 5.0_c_float))
        corners = reshape([0.0_c_float, 0.0_c_float, 10.0_c_float, 0.0_c_float, 10.0_c_float, 10.0_c_float, &
                           0.0_c_float, 10.0_c_float], [2, 4])
        call expectation("Viereck: innen", point_in_quad(5.0_c_float, 5.0_c_float, corners))
        call expectation("Viereck: außen", .not. point_in_quad(12.0_c_float, 5.0_c_float, corners))
        call expectation("Viereck: Abstand zur Kante", near(distance_to_quad(12.0_c_float, 5.0_c_float, corners), 2.0_c_float))
        call expectation("Viereck: Abstand zur Ecke", near(distance_to_quad(12.0_c_float, 12.0_c_float, corners), &
                                                          2.8284271_c_float))
        points = reshape([0.0_c_float, 0.0_c_float, 10.0_c_float, 0.0_c_float, 10.0_c_float, 10.0_c_float, &
                          0.0_c_float, 10.0_c_float, 0.0_c_float, 0.0_c_float], [2, 5])
        call expectation("Ring: Abstand zum Umriss", near(distance_to_polyline(points, 5, 5.0_c_float, 13.0_c_float), &
                                                          3.0_c_float))
        call expectation("Ring: auf dem Umriss 0", near(distance_to_polyline(points, 5, 10.0_c_float, 5.0_c_float), &
                                                        0.0_c_float))
    end subroutine check_projection

end program gizmo_math_check
