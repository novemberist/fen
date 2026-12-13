! Umriss eines Netzes für die Auswahl: die Kanten zwischen einer sichtbaren und einer abgewandten Fläche, einmal je
! Modell gebaut und dann je Bild gesammelt. Ohne Grafik und ohne Engine-Zustand; der Aufrufer hält den Umriss in seinem
! Vorrat (engine_highlight).
!
! Kanten stehen im Raum des Modells. Beim Sammeln wird die Blickseite einer Kante in der Welt geprüft (Normale über
! die Umkehrung der linearen Abbildung), damit auch gestreckte Entities stimmen; die Endpunkte kommen in Weltlage
! heraus.
module mesh_outline
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: math3d, only: inverse_affine
    implicit none
    private
    public :: outline_mesh, box_segments

    ! Größere Netze bekommen keinen Umriss (der Aufrufer nimmt dann den Hüllquader): Ein Umriss ist Gedächtnis und
    ! Rechnung je Bild, und für ein ganzes Level lohnt er nicht.
    integer, parameter, public :: MAX_OUTLINE_TRIANGLES = 100000

    type :: outline_mesh
        integer :: triangles = 0
        integer :: edge_count = 0
        ! (3, Kanten) im Raum des Modells; normal_b ist null bei einer Randkante.
        real(c_float), allocatable :: from(:, :), to(:, :)
        real(c_float), allocatable :: normal_a(:, :), normal_b(:, :)
    contains
        procedure :: build
        procedure :: segments
        procedure :: clear
    end type outline_mesh

contains

    subroutine clear(self)
        class(outline_mesh), intent(inout) :: self

        if (allocated(self%from)) deallocate (self%from)
        if (allocated(self%to)) deallocate (self%to)
        if (allocated(self%normal_a)) deallocate (self%normal_a)
        if (allocated(self%normal_b)) deallocate (self%normal_b)
        self%triangles = 0
        self%edge_count = 0
    end subroutine clear

    ! Baut die Kanten aus points (3, n) und indices (je drei Nummern ab 0). Dreiecke ohne Fläche zählen nicht mit;
    ! eine Kante gehört zu ihren ein bis zwei Dreiecken (mehr werden nicht paarweise verfolgt). Liefert die Zahl der
    ! Kanten oder -1, wenn das Netz zu groß für den Vorrat ist.
    integer function build(self, points, indices) result(edges)
        class(outline_mesh), intent(inout) :: self
        real(c_float), intent(in) :: points(:, :)
        integer(c_int32_t), intent(in) :: indices(:)

        real(c_float), allocatable :: normals(:, :), midpoints(:, :)
        integer(int64), allocatable :: keys(:)
        integer(c_int32_t), allocatable :: owner(:)
        integer :: tri, corner, records, i, j, first, second, lo, hi, a, b, c
        real(c_float) :: normal(3), length
        integer(int64) :: span

        edges = -1
        call self%clear()
        if (size(points, 1) < 3) return
        if (size(indices) < 3) then
            edges = 0
            return
        end if
        tri = size(indices) / 3
        if (tri > MAX_OUTLINE_TRIANGLES) return
        allocate (normals(3, tri), midpoints(3, tri))
        do tri = 1, size(indices) / 3
            a = indices(3 * tri - 2) + 1
            b = indices(3 * tri - 1) + 1
            c = indices(3 * tri) + 1
            normal = cross(points(:, b) - points(:, a), points(:, c) - points(:, a))
            length = norm2(normal)
            if (length > 0.0_c_float) normals(:, tri) = normal / length
            midpoints(:, tri) = (points(:, a) + points(:, b) + points(:, c)) / 3.0_c_float
        end do
        records = 3 * size(normals, 2)
        allocate (keys(records), owner(records))
        span = int(size(points, 2), int64) + 1
        j = 0
        do tri = 1, size(normals, 2)
            do corner = 1, 3
                a = indices(3 * tri - 3 + corner) + 1
                b = indices(3 * tri - 3 + modulo(corner, 3) + 1) + 1
                lo = min(a, b)
                hi = max(a, b)
                j = j + 1
                keys(j) = int(lo, int64) * span + int(hi, int64)
                owner(j) = int(tri, c_int32_t)
            end do
        end do
        call sort_records(keys, owner, records)
        ! Zählen, wie viele verschiedene Kanten es gibt.
        edges = 0
        i = 1
        do while (i <= records)
            j = i
            do while (j < records)
                if (keys(j + 1) /= keys(i)) exit
                j = j + 1
            end do
            if (keys(i) > 0) edges = edges + 1
            i = j + 1
        end do
        self%triangles = size(normals, 2)
        self%edge_count = edges
        if (edges == 0) then
            deallocate (normals, midpoints, keys, owner)
            return
        end if
        allocate (self%from(3, edges), self%to(3, edges), self%normal_a(3, edges), self%normal_b(3, edges))
        i = 1
        tri = 0
        do while (i <= records)
            j = i
            do while (j < records)
                if (keys(j + 1) /= keys(i)) exit
                j = j + 1
            end do
            lo = int(keys(i) / span)
            hi = int(keys(i) - int(lo, int64) * span)
            tri = tri + 1
            self%from(:, tri) = points(:, lo)
            self%to(:, tri) = points(:, hi)
            first = owner(i)
            self%normal_a(:, tri) = normals(:, first)
            self%normal_b(:, tri) = 0.0_c_float
            if (j > i) then
                second = owner(i + 1)
                self%normal_b(:, tri) = normals(:, second)
            end if
            i = j + 1
        end do
        deallocate (normals, midpoints, keys, owner)
    end function build

    ! Heapsort fester Folge: aufsteigende Schlüssel; die Dreiecksnummern wandern mit. Kein Bedarf an Stabilität,
    ! weil gleiche Schlüssel anschließend ohnehin gruppiert werden.
    subroutine sort_records(keys, owner, count)
        integer(int64), intent(inout) :: keys(:)
        integer(c_int32_t), intent(inout) :: owner(:)
        integer, intent(in) :: count

        integer :: start, last

        if (count < 2) return
        do start = count / 2, 1, -1
            call sift_down(keys, owner, count, start)
        end do
        do last = count, 2, -1
            call swap_records(keys, owner, 1, last)
            call sift_down(keys, owner, last - 1, 1)
        end do
    end subroutine sort_records

    subroutine sift_down(keys, owner, count, start)
        integer(int64), intent(inout) :: keys(:)
        integer(c_int32_t), intent(inout) :: owner(:)
        integer, intent(in) :: count, start

        integer :: root, child

        root = start
        do
            child = 2 * root
            if (child > count) exit
            if (child + 1 <= count) then
                if (keys(child + 1) > keys(child)) child = child + 1
            end if
            if (keys(child) <= keys(root)) exit
            call swap_records(keys, owner, root, child)
            root = child
        end do
    end subroutine sift_down

    subroutine swap_records(keys, owner, i, j)
        integer(int64), intent(inout) :: keys(:)
        integer(c_int32_t), intent(inout) :: owner(:)
        integer, intent(in) :: i, j

        integer(int64) :: held_key
        integer(c_int32_t) :: held_owner

        held_key = keys(i)
        keys(i) = keys(j)
        keys(j) = held_key
        held_owner = owner(i)
        owner(i) = owner(j)
        owner(j) = held_owner
    end subroutine swap_records

    ! Sammelt die Umrisskanten in Weltlage: matrix ist die Modellmatrix der Entity, eye der Standort der Kamera.
    ! Liefert höchstens capacity Strecken und ihre Zahl; reicht der Platz nicht, fehlen die weiteren.
    subroutine segments(self, matrix, eye, from_out, to_out, capacity, produced, count, direction)
        class(outline_mesh), intent(in) :: self
        real(c_float), intent(in) :: matrix(4, 4), eye(3)
        real(c_float), intent(inout) :: from_out(:, :), to_out(:, :)
        integer, intent(in) :: capacity
        integer, intent(out) :: produced, count
        real(c_float), optional, intent(in) :: direction(3)

        real(c_float) :: inverse(4, 4), normal_matrix(3, 3), normal_a(3), normal_b(3), mid(3), mid_world(3)
        real(c_float) :: toward(3)
        logical :: front_a, front_b
        integer :: e

        produced = 0
        count = 0
        if (.not. allocated(self%from)) return
        inverse = inverse_affine(matrix)
        normal_matrix = transpose(inverse(1:3, 1:3))
        do e = 1, self%edge_count
            mid = (self%from(:, e) + self%to(:, e)) * 0.5_c_float
            mid_world = matmul(matrix(1:3, 1:3), mid) + matrix(1:3, 4)
            normal_a = matmul(normal_matrix, self%normal_a(:, e))
            toward = mid_world - eye
            if (present(direction)) toward = direction
            front_a = dot_product(normal_a, toward) < 0.0_c_float
            front_b = .false.
            if (any(self%normal_b(:, e) /= 0.0_c_float)) then
                normal_b = matmul(normal_matrix, self%normal_b(:, e))
                front_b = dot_product(normal_b, toward) < 0.0_c_float
            end if
            if (front_a .eqv. front_b) cycle
            produced = produced + 1
            if (count >= capacity) cycle
            count = count + 1
            from_out(:, count) = matmul(matrix(1:3, 1:3), self%from(:, e)) + matrix(1:3, 4)
            to_out(:, count) = matmul(matrix(1:3, 1:3), self%to(:, e)) + matrix(1:3, 4)
        end do
    end subroutine segments

    ! Die zwölf Kanten eines Quaders in Weltlage (für Modelle ohne Umriss und bewegte Modelle).
    subroutine box_segments(matrix, low, high, from_out, to_out, capacity, count)
        real(c_float), intent(in) :: matrix(4, 4), low(3), high(3)
        real(c_float), intent(inout) :: from_out(:, :), to_out(:, :)
        integer, intent(in) :: capacity
        integer, intent(out) :: count

        real(c_float) :: corners(3, 8)
        ! Die Ecken sind nach Bits nummeriert (Ecke - 1: Bit 0 x, Bit 1 y, Bit 2 z); eine Kante verbindet zwei Ecken,
        ! die sich in genau einem Bit unterscheiden. Liefe die Liste ringsum (1-2-3-4), lägen zwei Kanten je Fläche als
        ! Diagonalen im Quader (sichtbar als Kreuz im Hüllquader bewegter Modelle).
        integer, parameter :: EDGES(2, 12) = reshape([1, 2, 3, 4, 5, 6, 7, 8, &
                                                       1, 3, 2, 4, 5, 7, 6, 8, &
                                                       1, 5, 2, 6, 3, 7, 4, 8], [2, 12])
        integer :: corner, e, bit

        count = 0
        do corner = 1, 8
            do bit = 1, 3
                if (btest(corner - 1, bit - 1)) then
                    corners(bit, corner) = high(bit)
                else
                    corners(bit, corner) = low(bit)
                end if
            end do
            corners(:, corner) = matmul(matrix(1:3, 1:3), corners(:, corner)) + matrix(1:3, 4)
        end do
        do e = 1, 12
            if (count >= capacity) return
            count = count + 1
            from_out(:, count) = corners(:, EDGES(1, e))
            to_out(:, count) = corners(:, EDGES(2, e))
        end do
    end subroutine box_segments

    pure function cross(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

end module mesh_outline
