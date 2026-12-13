! Sonnensicht der Voxel für das indirekte Licht zur Laufzeit, gegen die Dreiecke statt gegen die Voxel: Ein
! Schattenstrahl durch die Voxel verlöre in engen Gängen viel Licht, weil die Voxel Bögen und Säulen verdicken und an
! Ecken eine falsche Normale tragen. Hier tastet ein Durchgang jedes Dreieck der festen Geometrie an denselben Stellen
! ab wie stamp in light_field.f90; je Seite und Achtel eines Voxels prüft ein Strahl gegen die Dreiecke, ob die Sonne
! die Stelle sieht, die der Mitte des Achtels am nächsten liegt, und das gilt für alle Stellen des Achtels. Je Voxel
! zählen alle Stellen, die in ihm liegen, gewichtet mit der Fläche, die sie vertreten: Die Sonnensicht ist das Mittel
! von Kosinus zur Sonne mal frei, getrennt für die Flächen, die zur Normale des Voxels zeigen, und für die Gegenflächen
! eines zweiseitigen Voxels. Ganzzahlige Summen und die Wahl nach Lage machen das Ergebnis unabhängig von der
! Reihenfolge der Lagen und Dreiecke, von Bändern, Schichten und Threads.
!
! Die Dreiecke liegen zweistufig vor: je Modell ein Baum in Modellkoordinaten (traced_scene aus ray_scene.f90, Marke
! = Materialteil), je Entity eine Lage (Matrix, Kehrmatrix, Quader in der Welt) und über den Lagen
! ein kleiner Baum. So kostet eine neue oder entfernte Entity keinen Neubau eines Modells, und Modelle, die viele
! Entities teilen (Stadt), stehen nur einmal im Speicher. Reine Rechnung ohne Grafik; was eine Entity ist, weiß der
! Aufrufer (engine_light.f90).
module light_sun
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: light_field, only: voxel_field, triangle_face, lattice_steps, EMPTY, TWO_SIDED, BACK_SUN_STEPS
    use :: ray_scene, only: traced_scene
    implicit none
    private

    public :: sun_scene, sun_layer

    ! Lagen je Blatt des oberen Baums und Tiefe seines Stapels.
    integer, parameter :: LEAF_INSTANCES = 2
    integer, parameter :: STACK_DEPTH = 64

    type :: sun_scene
        ! Je Modell (Platz frei wählbar, etwa die Nummer des Modells) ein Baum der Dreiecke in Modellkoordinaten.
        type(traced_scene), allocatable :: shapes(:)
        ! Lagen: Modell, Matrix in die Welt, Kehrmatrix (3 × 4: Modell = inverse(:, 1:3) · Welt + inverse(:, 4)),
        ! Quader in der Welt.
        integer :: count = 0
        integer, allocatable :: shape(:)
        real(c_float), allocatable :: matrix(:, :, :), inverse(:, :, :), low(:, :), high(:, :)
        ! Oberer Baum über den Quadern der Lagen: Knoten mit Quader, erstem Kind (inner) oder erster Lage in order
        ! (Blatt) und Zahl der Lagen (0 bei einem inneren Knoten, das rechte Kind folgt dem linken).
        integer :: nodes = 0
        real(c_float), allocatable :: node_bounds(:, :)
        integer, allocatable :: node_first(:), node_total(:), order(:)
    contains
        procedure :: ensure_shapes
        procedure :: clear_instances
        procedure :: add_instance
        procedure :: build
        procedure :: occluded
    end type sun_scene

contains

    ! Sorgt für mindestens count Plätze für Modelle (vorhandene bleiben).
    subroutine ensure_shapes(self, count)
        class(sun_scene), intent(inout) :: self
        integer, intent(in) :: count

        type(traced_scene), allocatable :: grown(:)
        integer :: i

        if (allocated(self%shapes)) then
            if (size(self%shapes) >= count) return
            allocate (grown(max(count, 2 * size(self%shapes))))
            do i = 1, size(self%shapes)
                call move_shape(self%shapes(i), grown(i))
            end do
            call move_alloc(grown, self%shapes)
        else
            allocate (self%shapes(max(count, 16)))
        end if
    end subroutine ensure_shapes

    ! Verschiebt einen Baum ohne Kopie der Felder.
    subroutine move_shape(from, to)
        type(traced_scene), intent(inout) :: from, to

        if (allocated(from%corner)) call move_alloc(from%corner, to%corner)
        if (allocated(from%normal)) call move_alloc(from%normal, to%normal)
        if (allocated(from%tag)) call move_alloc(from%tag, to%tag)
        if (allocated(from%uv)) call move_alloc(from%uv, to%uv)
        if (allocated(from%bounds)) call move_alloc(from%bounds, to%bounds)
        if (allocated(from%first)) call move_alloc(from%first, to%first)
        if (allocated(from%total)) call move_alloc(from%total, to%total)
        if (allocated(from%work%centroid)) call move_alloc(from%work%centroid, to%work%centroid)
        if (allocated(from%work%low_of)) call move_alloc(from%work%low_of, to%work%low_of)
        if (allocated(from%work%high_of)) call move_alloc(from%work%high_of, to%work%high_of)
        if (allocated(from%work%order)) call move_alloc(from%work%order, to%work%order)
        if (allocated(from%work%corner)) call move_alloc(from%work%corner, to%work%corner)
        if (allocated(from%work%normal)) call move_alloc(from%work%normal, to%work%normal)
        if (allocated(from%work%tag)) call move_alloc(from%work%tag, to%work%tag)
        if (allocated(from%work%uv)) call move_alloc(from%work%uv, to%work%uv)
        to%work%item = from%work%item
        to%work%top = from%work%top
        to%work%phase = from%work%phase
        to%work%cursor = from%work%cursor
        to%work%used = from%work%used
        to%work%a = from%work%a
        to%work%b = from%work%b
        to%work%best_axis = from%work%best_axis
        to%work%best_bin = from%work%best_bin
        to%work%low = from%work%low
        to%work%high = from%work%high
        to%work%center_low = from%work%center_low
        to%work%center_high = from%work%center_high
        to%work%best_cost = from%work%best_cost
        to%work%bin_count = from%work%bin_count
        to%work%bin_low = from%work%bin_low
        to%work%bin_high = from%work%bin_high
        to%count = from%count
        to%nodes = from%nodes
        to%built = from%built
    end subroutine move_shape

    ! Vergisst alle Lagen (die Modelle bleiben).
    subroutine clear_instances(self)
        class(sun_scene), intent(inout) :: self

        self%count = 0
        self%nodes = 0
    end subroutine clear_instances

    ! Eine Lage des Modells shape (gebaut) mit matrix in die Welt. Ein Modell ohne Dreiecke oder mit einer Matrix, die
    ! sich nicht umkehren lässt, entfällt.
    subroutine add_instance(self, shape, matrix)
        class(sun_scene), intent(inout) :: self
        integer, intent(in) :: shape
        real(c_float), intent(in) :: matrix(4, 4)

        integer :: room, n, corner
        real(c_float) :: m(3, 3), inverse(3, 3), det, point(3), low(3), high(3)
        integer, allocatable :: shapes(:)
        real(c_float), allocatable :: matrices(:, :, :), inverses(:, :, :), lows(:, :), highs(:, :)

        if (.not. allocated(self%shapes)) return
        if (shape < 1 .or. shape > size(self%shapes)) return
        if (self%shapes(shape)%nodes == 0) return
        m = matrix(1:3, 1:3)
        det = m(1, 1) * (m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2)) - m(1, 2) * (m(2, 1) * m(3, 3) - m(2, 3) * m(3, 1)) &
              + m(1, 3) * (m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1))
        if (abs(det) < 1.0e-20_c_float) return
        inverse(1, :) = [m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2), m(1, 3) * m(3, 2) - m(1, 2) * m(3, 3), &
                         m(1, 2) * m(2, 3) - m(1, 3) * m(2, 2)] / det
        inverse(2, :) = [m(2, 3) * m(3, 1) - m(2, 1) * m(3, 3), m(1, 1) * m(3, 3) - m(1, 3) * m(3, 1), &
                         m(1, 3) * m(2, 1) - m(1, 1) * m(2, 3)] / det
        inverse(3, :) = [m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1), m(1, 2) * m(3, 1) - m(1, 1) * m(3, 2), &
                         m(1, 1) * m(2, 2) - m(1, 2) * m(2, 1)] / det

        room = 0
        if (allocated(self%shape)) room = size(self%shape)
        if (self%count + 1 > room) then
            room = max(64, 2 * room)
            allocate (shapes(room), matrices(4, 4, room), inverses(3, 4, room), &
                      lows(3, room), highs(3, room))
            n = self%count
            if (n > 0) then
                shapes(:n) = self%shape(:n)
                matrices(:, :, :n) = self%matrix(:, :, :n)
                inverses(:, :, :n) = self%inverse(:, :, :n)
                lows(:, :n) = self%low(:, :n)
                highs(:, :n) = self%high(:, :n)
            end if
            call move_alloc(shapes, self%shape)
            call move_alloc(matrices, self%matrix)
            call move_alloc(inverses, self%inverse)
            call move_alloc(lows, self%low)
            call move_alloc(highs, self%high)
        end if

        n = self%count + 1
        self%count = n
        self%shape(n) = shape
        self%matrix(:, :, n) = matrix
        self%inverse(:, 1:3, n) = inverse
        self%inverse(:, 4, n) = -matmul(inverse, matrix(1:3, 4))
        ! Quader in der Welt: die acht Ecken des Wurzelquaders des Modells.
        low = huge(1.0_c_float)
        high = -huge(1.0_c_float)
        associate (box => self%shapes(shape)%bounds(:, 1))
            do corner = 0, 7
                point = [merge(box(4), box(1), btest(corner, 0)), merge(box(5), box(2), btest(corner, 1)), &
                         merge(box(6), box(3), btest(corner, 2))]
                point = matmul(matrix(1:3, 1:3), point) + matrix(1:3, 4)
                low = min(low, point)
                high = max(high, point)
            end do
        end associate
        self%low(:, n) = low
        self%high(:, n) = high
    end subroutine add_instance

    ! Baut den oberen Baum über den Lagen (Teilung an der Mitte der Schwerpunkte entlang der längsten Achse).
    subroutine build(self)
        class(sun_scene), intent(inout) :: self

        integer :: i

        if (allocated(self%node_bounds)) deallocate (self%node_bounds, self%node_first, self%node_total, self%order)
        allocate (self%node_bounds(6, 2 * max(self%count, 1)), self%node_first(2 * max(self%count, 1)), &
                  self%node_total(2 * max(self%count, 1)), self%order(max(self%count, 1)))
        self%nodes = 0
        if (self%count == 0) return
        self%order = [(i, i=1, self%count)]
        self%nodes = 1
        call split(1, 1, self%count, 1)

    contains

        recursive subroutine split(node, first, last, depth)
            integer, intent(in) :: node, first, last, depth

            real(c_float) :: low(3), high(3), middle(3), centre_low(3), centre_high(3), cut
            integer :: i, axis, a, b, held, child, half

            low = huge(1.0_c_float)
            high = -huge(1.0_c_float)
            centre_low = huge(1.0_c_float)
            centre_high = -huge(1.0_c_float)
            do i = first, last
                low = min(low, self%low(:, self%order(i)))
                high = max(high, self%high(:, self%order(i)))
                middle = 0.5_c_float * (self%low(:, self%order(i)) + self%high(:, self%order(i)))
                centre_low = min(centre_low, middle)
                centre_high = max(centre_high, middle)
            end do
            self%node_bounds(1:3, node) = low
            self%node_bounds(4:6, node) = high
            self%node_first(node) = first
            self%node_total(node) = last - first + 1
            if (last - first + 1 <= LEAF_INSTANCES .or. depth >= STACK_DEPTH - 4) return
            axis = maxloc(centre_high - centre_low, dim=1)
            cut = 0.5_c_float * (centre_low(axis) + centre_high(axis))
            a = first
            b = last
            do while (a <= b)
                if (0.5_c_float * (self%low(axis, self%order(a)) + self%high(axis, self%order(a))) <= cut) then
                    a = a + 1
                else
                    held = self%order(a)
                    self%order(a) = self%order(b)
                    self%order(b) = held
                    b = b - 1
                end if
            end do
            half = a - 1
            ! Liegen alle Schwerpunkte auf einer Seite, teilt die Mitte der Liste.
            if (half < first .or. half >= last) half = (first + last) / 2
            child = self%nodes + 1
            self%nodes = self%nodes + 2
            self%node_first(node) = child
            self%node_total(node) = 0
            call split(child, first, half, depth + 1)
            call split(child + 1, half + 1, last, depth + 1)
        end subroutine split

    end subroutine build

    ! Ob von origin in Richtung direction irgendein Dreieck einer Lage steht (Schattenstrahl, unbegrenzt weit).
    pure logical function occluded(self, origin, direction) result(blocked)
        class(sun_scene), intent(in) :: self
        real(c_float), intent(in) :: origin(3), direction(3)

        real(c_float) :: inverse(3), local_origin(3), local_direction(3)
        integer :: stack(STACK_DEPTH), top, node, i, k

        blocked = .false.
        if (self%nodes == 0) return
        inverse = 1.0_c_float / merge(direction, sign(1.0e-20_c_float, direction), abs(direction) > 1.0e-20_c_float)
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (.not. enters(origin, inverse, self%node_bounds(:, node))) cycle
            if (self%node_total(node) == 0) then
                stack(top + 1) = self%node_first(node)
                stack(top + 2) = self%node_first(node) + 1
                top = top + 2
                cycle
            end if
            do k = self%node_first(node), self%node_first(node) + self%node_total(node) - 1
                i = self%order(k)
                if (.not. enters(origin, inverse, [self%low(:, i), self%high(:, i)])) cycle
                local_origin = matmul(self%inverse(:, 1:3, i), origin) + self%inverse(:, 4, i)
                local_direction = matmul(self%inverse(:, 1:3, i), direction)
                if (self%shapes(self%shape(i))%occluded(local_origin, local_direction, huge(1.0_c_float))) then
                    blocked = .true.
                    return
                end if
            end do
        end do
    end function occluded

    ! Ob der Strahl (unbegrenzt) den Quader bounds (untere Ecke 1:3, obere 4:6) erreicht.
    pure logical function enters(origin, inverse, bounds)
        real(c_float), intent(in) :: origin(3), inverse(3), bounds(6)

        real(c_float) :: near(3), far(3)

        near = (bounds(1:3) - origin) * inverse
        far = (bounds(4:6) - origin) * inverse
        enters = max(0.0_c_float, maxval(min(near, far))) <= minval(max(near, far))
    end function enters

    ! Ein Stück eines Durchgangs: die Voxel der Schicht z mit x von first_x bis last_x und y von first_y bis last_y
    ! (ohne Angabe die ganze Höhe). Tastet die Dreiecke aller Lagen, die es berühren, an den Stellen von stamp ab und
    ! rechnet je Voxel front (Sonnensicht der Vorderseite, 0 bis 255) und back (Rückseite eines zweiseitigen Voxels, 0
    ! bis BACK_SUN_STEPS), je (x - first_x + 1, y - first_y + 1); -1, wo keine Stelle lag. sun_direction zur Sonne,
    ! Länge 1. Liest die Voxel nur; Stücke dürfen nebeneinander laufen und ergeben, wie man sie auch schneidet,
    ! dasselbe (Summen je Voxel, und die Achtel eines Voxels liegen immer im selben Stück). rays, sites und triangles
    ! zählen Schattenstrahlen, abgetastete Stellen und Dreiecke im Stück: Daraus schätzt der Aufrufer, was das Stück
    ! beim nächsten Mal kostet (die Stellen hängen nicht von der Sonne ab).
    pure subroutine sun_layer(field, scene, sun_direction, z, first_x, last_x, front, back, rays, first_y, last_y, sites, &
                              triangles)
        type(voxel_field), intent(in) :: field
        type(sun_scene), intent(in) :: scene
        real(c_float), intent(in) :: sun_direction(3)
        integer, intent(in) :: z, first_x, last_x
        integer, intent(out) :: front(:, :), back(:, :)
        integer, intent(out), optional :: rays, sites, triangles
        integer, intent(in), optional :: first_y, last_y

        integer, allocatable :: lit(:, :, :), points(:, :, :)
        ! Je Seite und Achtel eines Voxels (halbe Kantenlänge) ein Schattenstrahl statt einen je Stelle: von der Stelle,
        ! die zur Sonne zeigt und der Mitte des Achtels am nächsten liegt (bei Gleichstand die mit den kleinsten
        ! Koordinaten, dann der kleinsten Normale; chosen: Abstand², Ort, Normale), so dass die Wahl nicht von der
        ! Reihenfolge der Lagen und Dreiecke abhängt. Die Stelle mit den kleinsten Koordinaten allein läge immer in
        ! der Ecke des Achtels, oft in einer Kehle, deren Nachbarfläche den Strahl abfängt (Teststadt 0,98 → 0,93). Die Stellen des Achtels sammeln
        ! Gewicht mal Kosinus in gathered; ist der Strahl frei, zählt die Summe für ihr Voxel.
        real(c_float), allocatable :: chosen(:, :, :, :, :)
        integer, allocatable :: gathered(:, :, :, :)
        logical, allocatable :: taken(:, :, :, :)
        real(c_float) :: m(3, 3), shift(3), slack, candidate(7), middle(3)
        integer :: sub(3), traced, k
        real(c_float) :: bottom, top, corners(3, 8), box_low(3), box_high(3), a(3), b(3), c(3), face(3), point(3)
        real(c_float) :: u, v, facing, offset, left, right
        integer :: instance, corner, steps, i, j, cell(3), side, stack(STACK_DEPTH), height
        integer :: node, t, weight, j_low, j_high, j_from, j_to
        logical :: kept

        integer :: wide, x, tall, y0, y1, yl, counted_sites, counted_triangles
        real(c_float) :: low_y, high_y

        y0 = 1
        y1 = field%counts(2)
        if (present(first_y)) y0 = max(1, first_y)
        if (present(last_y)) y1 = min(field%counts(2), last_y)
        wide = last_x - first_x + 1
        tall = max(y1 - y0 + 1, 0)
        counted_sites = 0
        counted_triangles = 0
        allocate (lit(2, wide, tall), points(2, wide, tall))
        allocate (chosen(7, 2, 2 * wide, 2 * tall, 2), gathered(2, 2 * wide, 2 * tall, 2), &
                  taken(2, 2 * wide, 2 * tall, 2))
        lit = 0
        points = 0
        gathered = 0
        taken = .false.
        traced = 0
        slack = 1.0e-3_c_float * field%size
        bottom = field%origin(3) + real(z - 1, c_float) * field%size
        top = bottom + field%size
        left = field%origin(1) + real(first_x - 1, c_float) * field%size
        right = field%origin(1) + real(last_x, c_float) * field%size
        low_y = field%origin(2) + real(y0 - 1, c_float) * field%size
        high_y = field%origin(2) + real(y1, c_float) * field%size
        do instance = 1, scene%count
            if (scene%low(3, instance) > top + slack .or. scene%high(3, instance) < bottom - slack) cycle
            if (scene%low(1, instance) > right + slack .or. scene%high(1, instance) < left - slack) cycle
            if (scene%low(2, instance) > high_y + slack .or. scene%high(2, instance) < low_y - slack) cycle
            ! Die Schicht als Quader, in Modellkoordinaten umschlossen: nur Blätter, die ihn berühren.
            do corner = 0, 7
                point = [merge(right, left, btest(corner, 0)), &
                         merge(high_y, low_y, btest(corner, 1)), &
                         merge(top, bottom, btest(corner, 2))]
                corners(:, corner + 1) = matmul(scene%inverse(:, 1:3, instance), point) + scene%inverse(:, 4, instance)
            end do
            box_low = minval(corners, dim=2) - 1.0e-3_c_float * field%size
            box_high = maxval(corners, dim=2) + 1.0e-3_c_float * field%size
            m = scene%matrix(1:3, 1:3, instance)
            shift = scene%matrix(1:3, 4, instance)
            associate (shape => scene%shapes(scene%shape(instance)))
                height = 1
                stack(1) = 1
                do while (height > 0)
                    node = stack(height)
                    height = height - 1
                    if (any(shape%bounds(1:3, node) > box_high) .or. any(shape%bounds(4:6, node) < box_low)) cycle
                    if (shape%total(node) == 0) then
                        stack(height + 1) = shape%first(node)
                        stack(height + 2) = shape%first(node) + 1
                        height = height + 2
                        cycle
                    end if
                    do t = shape%first(node), shape%first(node) + shape%total(node) - 1
                        ! Dieselbe Rechnung wie stamp: Ecken in die Welt, Normale, Schritte, Stellen.
                        a = matmul(m, shape%corner(:, 1, t)) + shift
                        b = matmul(m, shape%corner(:, 2, t)) + shift
                        c = matmul(m, shape%corner(:, 3, t)) + shift
                        if (max(a(3), b(3), c(3)) < bottom - slack .or. min(a(3), b(3), c(3)) > top + slack) cycle
                        if (max(a(1), b(1), c(1)) < left - slack .or. min(a(1), b(1), c(1)) > right + slack) cycle
                        if (max(a(2), b(2), c(2)) < low_y - slack .or. min(a(2), b(2), c(2)) > high_y + slack) cycle
                        counted_triangles = counted_triangles + 1
                        call triangle_face(a, b, c, face, kept)
                        if (.not. kept) cycle
                        facing = dot_product(face, sun_direction)
                        steps = lattice_steps(a, b, c, field%size)
                        ! Jede Stelle zählt mit dem Anteil der Fläche, den sie vertritt, in 1/1024 der Fläche eines
                        ! Voxels, mindestens 1: Ein kleines Dreieck hat immer seine drei Ecken als Stellen und wöge
                        ! sonst so viel wie ein großes Stück Boden (feine Verzierungen bestimmten ein ganzes Voxel).
                        weight = max(1, nint(1024.0_c_float * 0.5_c_float * norm2(cross_of(b - a, c - a)) &
                                             / (0.5_c_float * real(steps + 1, c_float) * real(steps + 2, c_float) &
                                                * field%size**2)))
                        do i = 0, steps
                            ! Nur die Stellen dieser Zeile, die in Schicht und Band fallen können: z und x sind entlang
                            ! j linear; der Bereich ist um eine Stelle weiter, die genaue Prüfung folgt je Stelle. Ein
                            ! Boden über das ganze Gitter zählte sonst je Schicht alle seine Stellen ab.
                            call row_range(a, b, c, i, steps, bottom, top, slack, 3, j_low, j_high)
                            call row_range(a, b, c, i, steps, left, right, slack, 1, j_from, j_to)
                            j_low = max(j_low, j_from)
                            j_high = min(j_high, j_to)
                            call row_range(a, b, c, i, steps, low_y, high_y, slack, 2, j_from, j_to)
                            j_low = max(j_low, j_from)
                            j_high = min(j_high, j_to)
                            do j = j_low, j_high
                                u = real(i, c_float) / real(steps, c_float)
                                v = real(j, c_float) / real(steps, c_float)
                                point = a + u * (b - a) + v * (c - a)
                                cell = floor((point - field%origin) / field%size) + 1
                                if (cell(3) /= z) cycle
                                if (cell(1) < first_x .or. cell(1) > last_x .or. cell(2) < y0 .or. cell(2) > y1) cycle
                                x = cell(1) - first_x + 1
                                yl = cell(2) - y0 + 1
                                if (field%kind(cell(1), cell(2), cell(3)) == EMPTY) cycle
                                ! Seite wie in stamp: gegenläufig zur Normale des Voxels heißt Rückseite.
                                side = 1
                                if (field%kind(cell(1), cell(2), cell(3)) == TWO_SIDED) then
                                    if (dot_product(real(field%normal(:, cell(1), cell(2), cell(3)), c_float), face) &
                                        < -60.0_c_float) side = 2
                                end if
                                points(side, x, yl) = points(side, x, yl) + weight
                                counted_sites = counted_sites + 1
                                if (facing <= 0.0_c_float) cycle
                                sub = floor((point - field%origin) * (2.0_c_float / field%size)) + 1
                                sub(1:2) = min(max(sub(1:2), 2 * cell(1:2) - 1), 2 * cell(1:2))
                                sub(1) = sub(1) - 2 * (first_x - 1)
                                sub(2) = sub(2) - 2 * (y0 - 1)
                                sub(3) = min(max(sub(3) - 2 * (z - 1), 1), 2)
                                middle = field%origin + (real(sub + [2 * (first_x - 1), 2 * (y0 - 1), 2 * (z - 1)], c_float) &
                                                         - 0.5_c_float) * (0.5_c_float * field%size)
                                candidate = [sum((point - middle)**2), point, face]
                                if (.not. taken(side, sub(1), sub(2), sub(3))) then
                                    taken(side, sub(1), sub(2), sub(3)) = .true.
                                    chosen(:, side, sub(1), sub(2), sub(3)) = candidate
                                else if (smaller(candidate, chosen(:, side, sub(1), sub(2), sub(3)))) then
                                    chosen(:, side, sub(1), sub(2), sub(3)) = candidate
                                end if
                                gathered(side, sub(1), sub(2), sub(3)) = gathered(side, sub(1), sub(2), sub(3)) &
                                                                         + weight * nint(facing * 255.0_c_float)
                            end do
                        end do
                    end do
                end do
            end associate
        end do
        ! Ein Strahl je besetztem Achtel; knapp über der Fläche beginnen, der Versatz wächst mit dem Betrag der Lage,
        ! damit er auch fern vom Ursprung über der Rundung liegt.
        do k = 1, 2
            do j = 1, 2 * tall
                do i = 1, 2 * wide
                    do side = 1, 2
                        if (.not. taken(side, i, j, k)) cycle
                        point = chosen(2:4, side, i, j, k)
                        offset = 1.0e-3_c_float + 2.0e-6_c_float * maxval(abs(point))
                        traced = traced + 1
                        if (scene%occluded(point + chosen(5:7, side, i, j, k) * offset, sun_direction)) cycle
                        x = (i + 1) / 2
                        lit(side, x, (j + 1) / 2) = lit(side, x, (j + 1) / 2) + gathered(side, i, j, k)
                    end do
                end do
            end do
        end do
        if (present(rays)) rays = traced
        if (present(sites)) sites = counted_sites
        if (present(triangles)) triangles = counted_triangles
        front = -1
        back = -1
        do j = 1, tall
            do i = 1, wide
                if (points(1, i, j) > 0) then
                    front(i, j) = nint(real(lit(1, i, j), c_float) / real(points(1, i, j), c_float))
                end if
                if (points(2, i, j) > 0) back(i, j) = nint(real(lit(2, i, j), c_float) * real(BACK_SUN_STEPS, c_float) &
                                                            / (255.0_c_float * real(points(2, i, j), c_float)))
            end do
        end do
    end subroutine sun_layer

    ! Die Stellen j (0 bis steps - i) der Zeile i eines Dreiecks, deren Koordinate axis zwischen low und high (um slack
    ! weiter) liegen kann, eine Stelle mehr auf jeder Seite; leer: j_low > j_high.
    pure subroutine row_range(a, b, c, i, steps, low, high, slack, axis, j_low, j_high)
        real(c_float), intent(in) :: a(3), b(3), c(3), low, high, slack
        integer, intent(in) :: i, steps, axis
        integer, intent(out) :: j_low, j_high

        real(c_float) :: start, stride, first, last

        start = a(axis) + real(i, c_float) / real(steps, c_float) * (b(axis) - a(axis))
        stride = (c(axis) - a(axis)) / real(steps, c_float)
        j_low = 0
        j_high = steps - i
        if (abs(stride) < 1.0e-12_c_float) then
            if (start < low - slack .or. start > high + slack) j_high = -1
            return
        end if
        first = (low - slack - start) / stride
        last = (high + slack - start) / stride
        if (stride < 0.0_c_float) then
            start = first
            first = last
            last = start
        end if
        ! Weit außerhalb (Überlauf beim Umwandeln vermeiden): leer.
        if (first > real(steps + 1, c_float) .or. last < -1.0_c_float) then
            j_high = -1
            return
        end if
        j_low = max(0, floor(max(first, -1.0_c_float)) - 1)
        j_high = min(steps - i, ceiling(min(last, real(steps + 1, c_float))) + 1)
    end subroutine row_range

    ! Ob a vor b liegt: Abstand², Koordinaten der Stelle, dann der Normale, der Reihe nach.
    pure logical function smaller(a, b)
        real(c_float), intent(in) :: a(7), b(7)

        integer :: k

        smaller = .false.
        do k = 1, 7
            if (a(k) < b(k)) then
                smaller = .true.
                return
            end if
            if (a(k) > b(k)) return
        end do
    end function smaller

    pure function cross_of(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross_of

end module light_sun
