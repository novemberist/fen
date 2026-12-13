! Area: world
! Modultest für terrain: Höhe und Neigung aus dem Raster, Netz eines Stücks in zwei Feinheiten mit Schürze.
program terrain_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: terrain
    implicit none

    type(terrain_field) :: land
    real(c_float), allocatable :: vertices(:, :), coarse(:, :)
    integer(c_int32_t), allocatable :: indices(:), coarse_indices(:)
    real(c_float) :: height, n(3), a(3), b(3), c(3), up(3)
    integer :: failures, i, j, surface, coarse_surface, k
    logical :: inside, all_up

    failures = 0
    ! Ein Hang: 9 mal 9 Höhen im Abstand 2, die Höhe steigt entlang x um 1 je Rasterschritt (Steigung 1 zu 2); die
    ! Ecke liegt bei (10, 5, -8).
    allocate (land%heights(9, 9))
    do j = 1, 9
        do i = 1, 9
            land%heights(i, j) = real(i - 1, c_float)
        end do
    end do
    land%origin = [10.0_c_float, 5.0_c_float, -8.0_c_float]
    land%spacing = 2.0_c_float

    call land%height_at(10.0_c_float, -8.0_c_float, height, inside)
    call check("an der Ecke gilt die erste Höhe", inside .and. abs(height - 5.0_c_float) < 1.0e-5)
    call land%height_at(15.0_c_float, 0.0_c_float, height, inside)
    call check("zwischen den Rasterstellen wird gemittelt", inside .and. abs(height - 7.5_c_float) < 1.0e-5)
    call land%height_at(26.0_c_float, 8.0_c_float, height, inside)
    call check("die gegenüberliegende Ecke gehört dazu", inside .and. abs(height - 13.0_c_float) < 1.0e-5)
    call land%height_at(40.0_c_float, 0.0_c_float, height, inside)
    call check("außerhalb gilt die Höhe am Rand, und es ist gemeldet", .not. inside .and. abs(height - 13.0_c_float) < 1.0e-5)
    n = land%normal_at(5, 5)
    call check("die Normale steht senkrecht auf dem Hang", maxval(abs(n - [-1.0_c_float, 2.0_c_float, 0.0_c_float] &
                                                                    / sqrt(5.0_c_float))) < 1.0e-5)

    ! Das ganze Raster als ein Stück, fein und in halber Feinheit; die Entity stünde bei (18, 5, 0).
    call land%chunk(1, 1, 8, 8, 1, [18.0_c_float, 5.0_c_float, 0.0_c_float], 4.0_c_float, 3.0_c_float, vertices, indices, &
                    surface)
    call land%chunk(1, 1, 8, 8, 2, [18.0_c_float, 5.0_c_float, 0.0_c_float], 4.0_c_float, 3.0_c_float, coarse, &
                    coarse_indices, coarse_surface)
    call check("fein: 81 Eckpunkte und 32 für die Schürze, 128 Dreiecke der Oberfläche", size(vertices, 2) == 113 &
               .and. surface == 384 .and. size(indices) == 384 + 12 * 32)
    call check("grob: 25 Eckpunkte und 16 für die Schürze, 32 Dreiecke", size(coarse, 2) == 41 .and. coarse_surface == 96)
    call check("die erste Ecke liegt um die Mitte herum", maxval(abs(vertices(1:3, 1) - [-8.0_c_float, 0.0_c_float, &
                                                                                         -8.0_c_float])) < 1.0e-5)
    call check("die letzte der Oberfläche auch, acht höher", maxval(abs(vertices(1:3, 81) - [8.0_c_float, 8.0_c_float, &
                                                                                             8.0_c_float])) < 1.0e-5)
    call check("grobe und feine Ecken stimmen überein", maxval(abs(coarse(1:3, 25) - vertices(1:3, 81))) < 1.0e-5 &
               .and. maxval(abs(coarse(1:3, 2) - vertices(1:3, 3))) < 1.0e-5)
    call check("Texturkoordinaten laufen über das Ganze bis zur Kachelzahl", maxval(abs(vertices(7:8, 81) - 4.0_c_float)) &
               < 1.0e-5 .and. all(vertices(7:8, 1) == 0.0_c_float))
    call check("die Schürze hängt drei tiefer unter dem Rand", abs(vertices(2, 82) - (vertices(2, 1) - 3.0_c_float)) < 1.0e-5 &
               .and. all(vertices([1, 3], 82) == vertices([1, 3], 1)))
    ! Jedes Dreieck der Oberfläche zeigt nach oben (von oben gesehen gegen den Uhrzeigersinn).
    all_up = .true.
    do k = 1, surface, 3
        a = vertices(1:3, indices(k) + 1)
        b = vertices(1:3, indices(k + 1) + 1)
        c = vertices(1:3, indices(k + 2) + 1)
        up = cross(b - a, c - a)
        if (up(2) <= 0.0_c_float) all_up = .false.
    end do
    call check("alle Dreiecke der Oberfläche zeigen nach oben", all_up)
    call check("kein Index zeigt ins Leere", minval(indices) == 0 .and. maxval(indices) == size(vertices, 2) - 1)

    if (failures == 0) then
        print '(a)', "terrain_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "terrain_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    pure function cross(u, v) result(w)
        real(c_float), intent(in) :: u(3), v(3)
        real(c_float) :: w(3)

        w = [u(2) * v(3) - u(3) * v(2), u(3) * v(1) - u(1) * v(3), u(1) * v(2) - u(2) * v(1)]
    end function cross

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program terrain_check
