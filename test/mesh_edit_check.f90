! Area: render
! Netz aus dem Skript, Kern ohne Gerät (meshes.f90): Verschachteln samt Rückseitenkopien, Schweißliste, Normalen über
! sie, Hülle, Prüfen einer Indexliste. Alles an von Hand gerechneten Fällen; Vergleiche Bit für Bit, wo der Vertrag
! es verspricht.
program mesh_edit_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: meshes, only: mesh_data, compute_normals, interleave_vertices, weld_points, welded_normals, indices_valid, &
        mesh_hull
    implicit none

    integer :: failures = 0, checks = 0

    call seam_cube()
    call identity_weld()
    call back_copies()
    call weld_groups()
    call hull()
    call index_lists()
    if (failures == 0) then
        print '(a, i0, a)', 'mesh_edit_check: alle Prüfungen bestanden (', checks, ')'
    else
        print '(a, i0, a)', 'mesh_edit_check: ', failures, ' Fehler'
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            print '(2a)', 'FEHLER: ', label
        end if
    end subroutine check

    logical function same_bits(a, b)
        real(c_float), intent(in) :: a(:, :), b(:, :)

        same_bits = all(transfer(a, 0_c_int32_t, size(a)) == transfer(b, 0_c_int32_t, size(b)))
    end function same_bits

    ! Würfel (Kante 2, um den Ursprung): Ecke k hat die Lage corner(k). Je Seite zwei Dreiecke über vier Ecken.
    subroutine cube(corner, faces)
        real(c_float), intent(out) :: corner(3, 8)
        integer, intent(out) :: faces(4, 6)

        integer :: k

        do k = 1, 8
            corner(:, k) = [merge(1.0, -1.0, btest(k - 1, 0)), merge(1.0, -1.0, btest(k - 1, 1)), &
                            merge(1.0, -1.0, btest(k - 1, 2))]
        end do
        ! Je Seite die vier Ecken gegen den Uhrzeigersinn von außen gesehen.
        faces(:, 1) = [2, 4, 8, 6]   ! +x
        faces(:, 2) = [1, 5, 7, 3]   ! -x
        faces(:, 3) = [3, 7, 8, 4]   ! +y
        faces(:, 4) = [1, 2, 6, 5]   ! -y
        faces(:, 5) = [5, 6, 8, 7]   ! +z
        faces(:, 6) = [1, 3, 4, 2]   ! -z
    end subroutine cube

    ! Würfel mit UV-Nähten (24 Eckpunkte, je Seite eigene) gegen denselben Würfel mit 8 geteilten Eckpunkten und
    ! derselben Folge der Dreiecke: geschweißt sind die Normalen Bit für Bit die von compute_normals.
    subroutine seam_cube()
        real(c_float) :: corner(3, 8), positions(3, 24), normals(3, 24), sum(3, 24)
        integer :: faces(4, 6), weld(24), side, k, t
        integer(c_int32_t) :: split(36)
        type(mesh_data) :: shared

        call cube(corner, faces)
        allocate (shared%vertices(8, 8), shared%indices(36))
        shared%vertices = 0.0_c_float
        shared%vertices(1:3, :) = corner
        t = 0
        do side = 1, 6
            do k = 1, 4
                positions(:, 4 * (side - 1) + k) = corner(:, faces(k, side))
            end do
            shared%indices(t + 1:t + 6) = int([faces(1, side), faces(2, side), faces(3, side), &
                                              faces(1, side), faces(3, side), faces(4, side)] - 1, c_int32_t)
            split(t + 1:t + 6) = int(4 * (side - 1) + [1, 2, 3, 1, 3, 4] - 1, c_int32_t)
            t = t + 6
        end do
        call compute_normals(shared)
        call weld_points(positions, weld)
        call check('Schweißliste: drei Seiten je Ecke, kleinster Eckpunkt vorn', &
                   all([(count(weld == weld(k)) == 3, k = 1, 24)]) .and. all(weld <= [(k, k = 1, 24)]))
        call check('Schweißliste: gleiche Bits, gleicher Vertreter', &
                   all([(all(positions(:, weld(k)) == positions(:, k)), k = 1, 24)]))
        call welded_normals(positions, split, weld, normals, sum)
        call check('geschweißte Normalen gleich compute_normals ohne Nähte (Bit für Bit)', &
                   same_bits(normals, shared%vertices(4:6, (int(split_corner(faces))))))
        ! Je Seite zwei Dreiecke: Ecken auf der Diagonale bekommen beide, die übrigen eines; die Normale zeigt also
        ! nur ungefähr entlang der Raumdiagonale, hat aber die Länge 1.
        call check('Ecknormale: Länge 1, nach außen', abs(norm2(normals(:, 1)) - 1.0_c_float) < 1.0e-6_c_float .and. &
                   dot_product(normals(:, 1), corner(:, faces(1, 1))) / sqrt(3.0_c_float) > 0.9_c_float)
    end subroutine seam_cube

    ! Ecke (1..8) jedes der 24 Eckpunkte mit Nähten.
    function split_corner(faces) result(corners)
        integer, intent(in) :: faces(4, 6)
        integer :: corners(24)

        integer :: side, k

        do side = 1, 6
            do k = 1, 4
                corners(4 * (side - 1) + k) = faces(k, side)
            end do
        end do
    end function split_corner

    ! Ohne Schweißen (jeder Eckpunkt sein eigener Vertreter) Bit für Bit compute_normals am selben Netz.
    subroutine identity_weld()
        real(c_float) :: corner(3, 8), positions(3, 24), normals(3, 24), sum(3, 24)
        integer :: faces(4, 6), own(24), side, k, t
        type(mesh_data) :: plain

        call cube(corner, faces)
        allocate (plain%vertices(8, 24), plain%indices(36))
        plain%vertices = 0.0_c_float
        t = 0
        do side = 1, 6
            do k = 1, 4
                positions(:, 4 * (side - 1) + k) = corner(:, faces(k, side))
            end do
            plain%indices(t + 1:t + 6) = int(4 * (side - 1) + [1, 2, 3, 1, 3, 4] - 1, c_int32_t)
            t = t + 6
        end do
        plain%vertices(1:3, :) = positions
        own = [(k, k = 1, 24)]
        call compute_normals(plain)
        call welded_normals(positions, plain%indices, own, normals, sum)
        call check('ungeschweißt Bit für Bit compute_normals', same_bits(normals, plain%vertices(4:6, :)))
        call check('ungeschweißt: Seitennormale +x', all(normals(:, 1) == [1.0_c_float, 0.0_c_float, 0.0_c_float]))
    end subroutine identity_weld

    ! Gleiche Lage in verschiedenen Gruppen (Räume zweier Knoten) schweißt nicht, in derselben schon.
    subroutine weld_groups()
        real(c_float) :: positions(3, 4)
        integer :: weld(4)

        positions = 0.0_c_float
        positions(1, 4) = 1.0_c_float
        call weld_points(positions, weld, [1, 2, 1, 2])
        call check('Gruppen: gleiche Lage, andere Gruppe bleibt getrennt', all(weld == [1, 2, 1, 4]))
        call weld_points(positions, weld)
        call check('ohne Gruppen: gleiche Lage geschweißt', all(weld == [1, 1, 1, 4]))
    end subroutine weld_groups

    ! Zwei Eckpunkte und ihre Rückseitenkopien (origin -1, -2): Lage und UV gleich, Normale Bit für Bit umgekehrt.
    subroutine back_copies()
        real(c_float) :: positions(3, 2), normals(3, 2), uvs(2, 2), vertices(8, 4)

        positions = reshape([1.0, 2.0, 3.0, -4.0, 0.5, 0.0], [3, 2])
        normals = reshape([0.0, 0.6, 0.8, -0.0, 0.0, 1.0], [3, 2])
        uvs = reshape([0.25, 0.75, 1.0, 0.0], [2, 2])
        vertices = -7.0_c_float
        call interleave_vertices(positions, normals, uvs, [1, 2, -1, -2], vertices)
        call check('Vorderseite: Lage, Normale, UV', same_bits(vertices(1:3, 1:2), positions) .and. &
                   same_bits(vertices(4:6, 1:2), normals) .and. same_bits(vertices(7:8, 1:2), uvs))
        call check('Rückseite: dieselbe Lage und UV', same_bits(vertices(1:3, 3:4), positions) .and. &
                   same_bits(vertices(7:8, 3:4), uvs))
        call check('Rückseite: Normale umgekehrt (auch -0 zu +0)', same_bits(vertices(4:6, 3:4), -normals))
        call check('Rückseite von -0 ist +0', transfer(vertices(4, 4), 0_c_int32_t) == 0_c_int32_t)
    end subroutine back_copies

    ! Quader von (-1, 0, 2) bis (3, 4, 2): Mitte (1, 2, 2), Kugel durch die Ecken (Wurzel aus 8).
    subroutine hull()
        real(c_float) :: positions(3, 3), center(3), bound, low(3), high(3)

        positions = reshape([-1.0, 0.0, 2.0, 3.0, 4.0, 2.0, 1.0, 2.0, 2.0], [3, 3])
        call mesh_hull(positions, center, bound, low, high)
        call check('Hülle: Quader', all(low == [-1.0, 0.0, 2.0]) .and. all(high == [3.0, 4.0, 2.0]))
        call check('Hülle: Mitte', all(center == [1.0, 2.0, 2.0]))
        call check('Hülle: Kugel', bound == sqrt(8.0_c_float))
        call mesh_hull(positions(:, :0), center, bound, low, high)
        call check('Hülle ohne Eckpunkte: null', bound == 0.0_c_float .and. all(center == 0.0_c_float))
    end subroutine hull

    subroutine index_lists()
        call check('Indexliste gültig', indices_valid([0_c_int32_t, 1_c_int32_t, 2_c_int32_t], 3))
        call check('leere Liste gültig', indices_valid([integer(c_int32_t) ::], 3))
        call check('Index außerhalb abgewiesen', .not. indices_valid([0_c_int32_t, 1_c_int32_t, 3_c_int32_t], 3))
        call check('negativer Index abgewiesen', .not. indices_valid([0_c_int32_t, -1_c_int32_t, 2_c_int32_t], 3))
        call check('Länge nicht durch 3 abgewiesen', .not. indices_valid([0_c_int32_t, 1_c_int32_t], 3))
    end subroutine index_lists

end program mesh_edit_check
