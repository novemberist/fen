! Erzeugt einfache Grundkörper als Dreiecksnetz.
module primitives
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: math3d, only: cross
    use :: meshes, only: FLOATS_PER_VERTEX, mesh_data
    implicit none
    private

    public :: make_cube

contains

    ! Würfel mit Kantenlänge 1 um den Ursprung. Jede Seite hat eigene Ecken, damit Normalen und
    ! Texturkoordinaten pro Seite stimmen. Dreiecke sind von außen gesehen gegen den Uhrzeigersinn.
    function make_cube() result(cube)
        type(mesh_data) :: cube

        ! Pro Seite zwei Kantenrichtungen: u zeigt im Bild nach rechts, v nach oben; die Normale ist u × v und
        ! zeigt nach außen. Reihenfolge der Seiten: +x, -x, +y, -y, +z, -z. Auf den vier Seitenflächen ist v die
        ! y-Achse, das Bild steht dort also aufrecht.
        real(c_float), parameter :: U(3, 6) = reshape([ &
            0.0, 0.0, -1.0,  0.0, 0.0, 1.0,  1.0, 0.0, 0.0,  1.0, 0.0, 0.0,  1.0, 0.0, 0.0,  -1.0, 0.0, 0.0], shape(U))
        real(c_float), parameter :: V(3, 6) = reshape([ &
            0.0, 1.0, 0.0,  0.0, 1.0, 0.0,  0.0, 0.0, -1.0,  0.0, 0.0, 1.0,  0.0, 1.0, 0.0,  0.0, 1.0, 0.0], shape(V))
        real(c_float), parameter :: CORNERS(2, 4) = reshape([-1.0, -1.0, 1.0, -1.0, 1.0, 1.0, -1.0, 1.0], shape(CORNERS))
        integer, parameter :: TRIANGLES(6) = [0, 1, 2, 0, 2, 3]
        real(c_float) :: normal(3)
        integer :: face, corner, vertex

        allocate (cube%vertices(FLOATS_PER_VERTEX, 24), cube%indices(36))
        do face = 1, 6
            normal = cross(U(:, face), V(:, face))
            do corner = 1, 4
                vertex = 4 * (face - 1) + corner
                cube%vertices(1:3, vertex) = 0.5_c_float * (normal + CORNERS(1, corner) * U(:, face) &
                                                            + CORNERS(2, corner) * V(:, face))
                cube%vertices(4:6, vertex) = normal
                ! Texturkoordinaten haben den Ursprung links oben, deshalb läuft die zweite gegen v.
                cube%vertices(7:8, vertex) = [0.5_c_float * (CORNERS(1, corner) + 1.0_c_float), &
                                              0.5_c_float * (1.0_c_float - CORNERS(2, corner))]
            end do
            cube%indices(6 * (face - 1) + 1:6 * face) = int(4 * (face - 1) + TRIANGLES, c_int32_t)
        end do
    end function make_cube

end module primitives
