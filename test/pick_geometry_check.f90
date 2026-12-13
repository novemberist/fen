! Area: world
! Modultest für die Auswahlgeometrie: Strahl gegen Quader und Dreieck, der Strahl aus dem Zeiger und der Umriss eines
! Würfels. Rechnet ohne Grafik und ohne Welt.
program pick_geometry_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: pick_geometry, only: ray_box, ray_triangle, view_ray_direction, view_ray_ortho
    use :: mesh_outline, only: outline_mesh
    implicit none

    integer :: checks = 0, failures = 0

    call check_box()
    call check_triangle()
    call check_outline()
    call check_view_ray()
    call check_parallel_ray()
    if (failures == 0) then
        print '(a)', 'pick_geometry_check: alle Prüfungen bestanden'
    else
        print '(a, i0, a, i0, a)', 'pick_geometry_check: ', failures, ' von ', checks, ' Prüfungen fehlgeschlagen'
        error stop 1
    end if

contains

    subroutine check_parallel_ray()
        real(c_float) :: first(3), second(3), a(3), b(3)
        real(c_float), parameter :: eye(3) = [0.0_c_float, 0.0_c_float, 10.0_c_float], target(3) = 0.0_c_float
        call view_ray_ortho(eye, target, 0.0_c_float, 4.0_c_float, 0.1_c_float, &
                            1.0_c_float, -0.5_c_float, 0.0_c_float, first, a)
        call view_ray_ortho(eye, target, 0.0_c_float, 4.0_c_float, 0.1_c_float, &
                            1.0_c_float, 0.5_c_float, 0.0_c_float, second, b)
        call expectation('Ortho: gleiche Richtung, zwei Meter Abstand', all(a == b) .and. &
                         abs(norm2(second - first) - 2.0_c_float) < 1.0e-6_c_float)
    end subroutine check_parallel_ray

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

    subroutine check_box()
        real(c_float) :: entry, exit_distance, normal(3)
        logical :: starts_inside, hit

        call ray_box([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                     [-1.0_c_float, -1.0_c_float, -1.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], 10.0_c_float, &
                     entry, exit_distance, normal, starts_inside, hit)
        call expectation("Quader: Treffer", hit)
        call expectation("Quader: Eintritt bei 4", near(entry, 4.0_c_float))
        call expectation("Quader: Austritt bei 6", near(exit_distance, 6.0_c_float))
        call expectation("Quader: Normale der Vorderfläche", near(normal(3), 1.0_c_float))
        call expectation("Quader: nicht von innen", .not. starts_inside)
        call ray_box([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                     [-1.0_c_float, -1.0_c_float, -1.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], 10.0_c_float, &
                     entry, exit_distance, normal, starts_inside, hit)
        call expectation("Quader: Strahl davon weg trifft nicht", .not. hit)
        call ray_box([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                     [-1.0_c_float, -1.0_c_float, -1.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], 10.0_c_float, &
                     entry, exit_distance, normal, starts_inside, hit)
        call expectation("Quader: Anfang innen", hit .and. starts_inside .and. near(entry, 0.0_c_float))
        call ray_box([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                     [-1.0_c_float, -1.0_c_float, -1.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], 2.0_c_float, &
                     entry, exit_distance, normal, starts_inside, hit)
        call expectation("Quader: hinter der Reichweite", .not. hit)
    end subroutine check_box

    subroutine check_triangle()
        real(c_float) :: distance, normal(3)
        logical :: hit

        call ray_triangle([0.25_c_float, 0.25_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                          [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], 10.0_c_float, distance, normal, hit)
        call expectation("Dreieck: Treffer in der Mitte", hit)
        call expectation("Dreieck: Entfernung 1", near(distance, 1.0_c_float))
        call expectation("Dreieck: Normale +z", near(normal(3), 1.0_c_float))
        call ray_triangle([0.9_c_float, 0.9_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                          [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], 10.0_c_float, distance, normal, hit)
        call expectation("Dreieck: außerhalb trifft nicht", .not. hit)
        call ray_triangle([0.25_c_float, 0.25_c_float, -1.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float], &
                          [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], 10.0_c_float, distance, normal, hit)
        call expectation("Dreieck: Rückseite zählt auch", hit)
    end subroutine check_triangle

    subroutine cube(points, indices)
        real(c_float), intent(out) :: points(:, :)
        integer(c_int32_t), intent(out) :: indices(:)

        points(:, 1) = [-1.0_c_float, -1.0_c_float, -1.0_c_float]
        points(:, 2) = [1.0_c_float, -1.0_c_float, -1.0_c_float]
        points(:, 3) = [1.0_c_float, 1.0_c_float, -1.0_c_float]
        points(:, 4) = [-1.0_c_float, 1.0_c_float, -1.0_c_float]
        points(:, 5) = [-1.0_c_float, -1.0_c_float, 1.0_c_float]
        points(:, 6) = [1.0_c_float, -1.0_c_float, 1.0_c_float]
        points(:, 7) = [1.0_c_float, 1.0_c_float, 1.0_c_float]
        points(:, 8) = [-1.0_c_float, 1.0_c_float, 1.0_c_float]
        indices = [0, 1, 2, 0, 2, 3, 4, 6, 5, 4, 7, 6, 0, 4, 5, 0, 5, 1, &
                   1, 5, 6, 1, 6, 2, 2, 6, 7, 2, 7, 3, 3, 7, 4, 3, 4, 0]
    end subroutine cube

    subroutine check_outline()
        real(c_float) :: points(3, 8), matrix(4, 4), from(3, 64), to(3, 64)
        integer(c_int32_t) :: indices(36)
        integer :: count, produced
        type(outline_mesh) :: mesh

        call cube(points, indices)
        call expectation("Umriss: Bau liefert Kanten", mesh%build(points, indices) == 18)
        matrix = 0.0_c_float
        matrix(1, 1) = 1.0_c_float
        matrix(2, 2) = 1.0_c_float
        matrix(3, 3) = 1.0_c_float
        matrix(4, 4) = 1.0_c_float
        call mesh%segments(matrix, [0.0_c_float, 0.0_c_float, 5.0_c_float], from, to, 64, produced, count)
        call expectation("Umriss: Würfel von vorn hat vier Kanten", produced == 4 .and. count == 4)
        call mesh%segments(matrix, [5.0_c_float, 5.0_c_float, 5.0_c_float], from, to, 64, produced, count)
        call expectation("Umriss: Würfel schräg hat sechs Kanten", produced == 6)
        call mesh%clear()
    end subroutine check_outline

    subroutine check_view_ray()
        real(c_float) :: direction(3)

        call view_ray_direction([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                1.5707963_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, direction)
        call expectation("Strahl: aus der Mitte gerade nach -z", near(direction(1), 0.0_c_float) .and. &
                         near(direction(2), 0.0_c_float) .and. near(direction(3), -1.0_c_float))
        call view_ray_direction([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                1.5707963_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float, direction)
        call expectation("Strahl: rechter Rand zeigt nach +x", near(direction(1), 0.70710678_c_float) .and. &
                         near(direction(3), -0.70710678_c_float))
        call view_ray_direction([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                1.5707963_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, 1.0_c_float, direction)
        call expectation("Strahl: oben zeigt nach +y", near(direction(2), 0.70710678_c_float) .and. &
                         near(direction(3), -0.70710678_c_float))
        call view_ray_direction([0.0_c_float, 0.0_c_float, 5.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                1.5707963_c_float, 1.5707963_c_float, 1.0_c_float, 0.0_c_float, 1.0_c_float, direction)
        call expectation("Strahl: Neigung dreht die Hochachse nach rechts", near(direction(1), 0.70710678_c_float))
        call view_ray_direction([1.0_c_float, 2.0_c_float, 3.0_c_float], [1.0_c_float, 2.0_c_float, 3.0_c_float], &
                                1.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, direction)
        call expectation("Strahl: gleicher Standort und Blick fallen auf -z zurück", near(direction(3), -1.0_c_float))
        call view_ray_direction([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                1.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, direction)
        call expectation("Strahl: senkrecht nach oben bleibt aufrecht", near(direction(2), 1.0_c_float))
    end subroutine check_view_ray

end program pick_geometry_check
