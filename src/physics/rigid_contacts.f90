! Berührungen gedrehter Körper: wo und wie tief sich ein beliebig gedrehter Quader mit einem anderen Quader, einer
! Kugel oder einem Dreieck durchdringt, und dasselbe für beliebig gedrehte Kapseln. Anders als body_shapes (ein
! Punkt, an den Achsen ausgerichtet) liefert das hier mehrere Auflagepunkte: Ein Quader, der flach aufliegt,
! braucht vier, eine liegende Kapsel zwei, sonst kippeln sie.
! Eine Drehung ist eine Matrix, deren Spalten die Achsen des Körpers in der Welt sind. Eine Kapsel ist ihre Mitte,
! die Richtung ihrer Strecke (Länge 1), deren halbe Länge und der Radius; eine aufrechte Kapsel (Spielfigur) ist
! nur der Sonderfall der Richtung (0, 1, 0). Die Normale zeigt immer vom ersten zum zweiten Körper; depth ist die
! Tiefe der Durchdringung an jedem Punkt, und jeder Punkt liegt mitten in der Durchdringung.
module rigid_contacts
    use, intrinsic :: iso_c_binding, only: c_float
    use :: collision_mesh, only: closest_segment_triangle
    implicit none
    private

    public :: box_box, box_sphere, box_triangle, rotation_matrix
    public :: capsule_sphere, capsule_capsule, capsule_box, capsule_triangle

    ! So viele Auflagepunkte liefert eine Berührung höchstens.
    integer, parameter, public :: MAX_POINTS = 4
    ! Kanten gelten nur als trennende Richtung, wenn sie deutlich besser sind als jede Fläche: Flächen ergeben
    ! mehrere Auflagepunkte und damit ruhigeres Liegen.
    real(c_float), parameter :: EDGE_PREFERENCE = 0.95_c_float
    real(c_float), parameter :: EDGE_SLACK = 0.01_c_float
    ! Zwei Kapseln gelten als gleichlaufend, wenn das Quadrat des Sinus ihres Winkels darunter liegt (rund 3 Grad):
    ! Dann liegen sie auf zwei Punkten aneinander, den Enden ihrer Überlappung.
    real(c_float), parameter :: ALONGSIDE = 3.0e-3_c_float
    ! Liegen zwei Auflagepunkte einer Kapsel näher beisammen als das, sind sie einer.
    real(c_float), parameter :: SAME_POINT = 1.0e-4_c_float

contains

    ! Drehmatrix zu einem Quaternion (x, y, z, w).
    pure function rotation_matrix(q) result(r)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: r(3, 3)

        real(c_float) :: x, y, z, w

        x = q(1)
        y = q(2)
        z = q(3)
        w = q(4)
        r(:, 1) = [1.0_c_float - 2.0_c_float * (y * y + z * z), 2.0_c_float * (x * y + z * w), 2.0_c_float * (x * z - y * w)]
        r(:, 2) = [2.0_c_float * (x * y - z * w), 1.0_c_float - 2.0_c_float * (x * x + z * z), 2.0_c_float * (y * z + x * w)]
        r(:, 3) = [2.0_c_float * (x * z + y * w), 2.0_c_float * (y * z - x * w), 1.0_c_float - 2.0_c_float * (x * x + y * y)]
    end function rotation_matrix

    pure function cross(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! Zwei Quader: Mitte, Drehung, halbe Kanten. margin: so weit dürfen sie noch auseinander sein und gelten doch
    ! als berührend (mit negativer Tiefe). count 0: keine Berührung.
    pure subroutine box_box(center_a, turn_a, half_a, center_b, turn_b, half_b, margin, count, points, normal, depths)
        real(c_float), intent(in) :: center_a(3), turn_a(3, 3), half_a(3), center_b(3), turn_b(3, 3), half_b(3), margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: offset(3), axis(3), overlap, best_face, best_edge, length, reach_a, reach_b
        real(c_float) :: edge_axis(3), spot_a(3), spot_b(3), along_a(3), along_b(3), on_a(3), on_b(3)
        integer :: i, j, face, edge_i, edge_j
        logical :: face_of_a

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        normal = 0.0_c_float
        offset = center_b - center_a

        ! Trennende Richtungen: die drei Flächennormalen jedes Quaders, dann die neun Kreuzprodukte ihrer Kanten.
        best_face = huge(1.0_c_float)
        face = 0
        face_of_a = .true.
        do i = 1, 3
            axis = turn_a(:, i)
            overlap = half_a(i) + reach(turn_b, half_b, axis) - abs(dot_product(offset, axis))
            if (overlap < -margin) return
            if (overlap < best_face) then
                best_face = overlap
                face = i
                face_of_a = .true.
            end if
        end do
        do j = 1, 3
            axis = turn_b(:, j)
            overlap = reach(turn_a, half_a, axis) + half_b(j) - abs(dot_product(offset, axis))
            if (overlap < -margin) return
            if (overlap < best_face) then
                best_face = overlap
                face = j
                face_of_a = .false.
            end if
        end do
        best_edge = huge(1.0_c_float)
        edge_i = 0
        edge_j = 0
        edge_axis = 0.0_c_float
        do i = 1, 3
            do j = 1, 3
                axis = cross(turn_a(:, i), turn_b(:, j))
                length = norm2(axis)
                ! Fast gleichlaufende Kanten ergeben keine brauchbare Richtung; die Flächen decken den Fall ab.
                if (length < 1.0e-4_c_float) cycle
                axis = axis / length
                reach_a = reach(turn_a, half_a, axis)
                reach_b = reach(turn_b, half_b, axis)
                overlap = reach_a + reach_b - abs(dot_product(offset, axis))
                if (overlap < -margin) return
                if (overlap < best_edge) then
                    best_edge = overlap
                    edge_i = i
                    edge_j = j
                    edge_axis = axis
                end if
            end do
        end do

        if (edge_i > 0 .and. best_edge < EDGE_PREFERENCE * best_face - EDGE_SLACK) then
            ! Kante auf Kante: ein Punkt, mitten zwischen den beiden Kanten, die einander am nächsten liegen.
            normal = edge_axis
            if (dot_product(normal, offset) < 0.0_c_float) normal = -normal
            spot_a = center_a
            spot_b = center_b
            do i = 1, 3
                if (i /= edge_i) spot_a = spot_a + sign(half_a(i), dot_product(normal, turn_a(:, i))) * turn_a(:, i)
                if (i /= edge_j) spot_b = spot_b - sign(half_b(i), dot_product(normal, turn_b(:, i))) * turn_b(:, i)
            end do
            along_a = turn_a(:, edge_i)
            along_b = turn_b(:, edge_j)
            call closest_on_lines(spot_a, along_a, half_a(edge_i), spot_b, along_b, half_b(edge_j), on_a, on_b)
            count = 1
            points(:, 1) = 0.5_c_float * (on_a + on_b)
            depths(1) = best_edge
            return
        end if

        ! Fläche auf etwas: Die Fläche des anderen Quaders, die ihr am ehesten gegenüberliegt, wird an ihren vier
        ! Rändern beschnitten; was davon unter ihr liegt, sind die Auflagepunkte.
        if (face_of_a) then
            call face_points(center_a, turn_a, half_a, face, center_b, turn_b, half_b, margin, count, points, normal, depths)
        else
            call face_points(center_b, turn_b, half_b, face, center_a, turn_a, half_a, margin, count, points, normal, depths)
            normal = -normal
        end if
    end subroutine box_box

    ! Halbe Ausdehnung eines gedrehten Quaders entlang einer Richtung.
    pure function reach(turn, half, axis) result(extent)
        real(c_float), intent(in) :: turn(3, 3), half(3), axis(3)
        real(c_float) :: extent

        extent = half(1) * abs(dot_product(turn(:, 1), axis)) + half(2) * abs(dot_product(turn(:, 2), axis)) &
                 + half(3) * abs(dot_product(turn(:, 3), axis))
    end function reach

    ! Auflagepunkte, wenn die Fläche face des Bezugsquaders die trennende ist: Die Fläche des anderen Quaders, die ihr
    ! am ehesten gegenüberliegt, wird an ihren Rändern beschnitten. normal zeigt vom Bezugsquader zum anderen.
    pure subroutine face_points(center_r, turn_r, half_r, face, center_i, turn_i, half_i, margin, count, points, normal, &
                                depths)
        real(c_float), intent(in) :: center_r(3), turn_r(3, 3), half_r(3), center_i(3), turn_i(3, 3), half_i(3), margin
        integer, intent(in) :: face
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: polygon(3, 16)

        normal = turn_r(:, face)
        if (dot_product(normal, center_i - center_r) < 0.0_c_float) normal = -normal
        call facing_corners(center_i, turn_i, half_i, -normal, polygon)
        call clip_to_face(center_r, turn_r, half_r, face, normal, polygon, 4, margin, count, points, depths)
    end subroutine face_points

    ! Die vier Ecken der Fläche eines Quaders, die am stärksten in die Richtung toward weist.
    pure subroutine facing_corners(center, turn, half, toward, polygon)
        real(c_float), intent(in) :: center(3), turn(3, 3), half(3), toward(3)
        real(c_float), intent(out) :: polygon(3, 16)

        real(c_float) :: best, along, middle(3)
        integer :: j, k, facing

        best = -1.0_c_float
        facing = 1
        do j = 1, 3
            along = abs(dot_product(turn(:, j), toward))
            if (along > best) then
                best = along
                facing = j
            end if
        end do
        middle = center + sign(half(facing), dot_product(turn(:, facing), toward)) * turn(:, facing)
        j = mod(facing, 3) + 1
        k = mod(facing + 1, 3) + 1
        polygon = 0.0_c_float
        polygon(:, 1) = middle + half(j) * turn(:, j) + half(k) * turn(:, k)
        polygon(:, 2) = middle - half(j) * turn(:, j) + half(k) * turn(:, k)
        polygon(:, 3) = middle - half(j) * turn(:, j) - half(k) * turn(:, k)
        polygon(:, 4) = middle + half(j) * turn(:, j) - half(k) * turn(:, k)
    end subroutine facing_corners

    ! Beschneidet ein Vieleck (corners Ecken) an den vier Rändern der Fläche face eines Quaders (Sutherland-Hodgman)
    ! und liefert, was davon unter der Fläche liegt. normal ist die Normale der Fläche nach außen.
    pure subroutine clip_to_face(center, turn, half, face, normal, polygon_in, corners_in, margin, count, points, depths)
        real(c_float), intent(in) :: center(3), turn(3, 3), half(3), normal(3), polygon_in(3, 16), margin
        integer, intent(in) :: face, corners_in
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), depths(MAX_POINTS)

        real(c_float) :: polygon(3, 16), clipped(3, 16), side(3), limit, depth, here, there
        real(c_float) :: found(3, 16), found_depth(16)
        integer :: corners, kept, i, k, u, v, pass, total

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        u = mod(face, 3) + 1
        v = mod(face + 1, 3) + 1
        polygon = polygon_in
        corners = corners_in
        do pass = 1, 4
            side = turn(:, merge(u, v, pass <= 2))
            if (mod(pass, 2) == 0) side = -side
            limit = merge(half(u), half(v), pass <= 2)
            kept = 0
            do i = 1, corners
                k = mod(i, corners) + 1
                here = dot_product(polygon(:, i) - center, side) - limit
                there = dot_product(polygon(:, k) - center, side) - limit
                if (here <= 0.0_c_float) then
                    kept = kept + 1
                    clipped(:, kept) = polygon(:, i)
                end if
                if ((here < 0.0_c_float .and. there > 0.0_c_float) .or. (here > 0.0_c_float .and. there < 0.0_c_float)) then
                    kept = kept + 1
                    clipped(:, kept) = polygon(:, i) + (polygon(:, k) - polygon(:, i)) * (here / (here - there))
                end if
            end do
            corners = kept
            if (corners == 0) return
            polygon(:, :corners) = clipped(:, :corners)
        end do

        ! Was unter der Fläche liegt, zählt; der Punkt selbst liegt mitten in der Durchdringung.
        total = 0
        do i = 1, corners
            depth = half(face) - dot_product(polygon(:, i) - center, normal)
            if (depth < -margin) cycle
            total = total + 1
            found(:, total) = polygon(:, i) + 0.5_c_float * depth * normal
            found_depth(total) = depth
        end do
        call keep_four(found, found_depth, total, center, turn(:, u), turn(:, v), count, points, depths)
    end subroutine clip_to_face

    ! Von total Punkten höchstens vier: die äußersten entlang zweier Richtungen; sie spannen die Auflage auf.
    pure subroutine keep_four(found, found_depth, total, origin, along_u, along_v, count, points, depths)
        real(c_float), intent(in) :: found(3, 16), found_depth(16), origin(3), along_u(3), along_v(3)
        integer, intent(in) :: total
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), depths(MAX_POINTS)

        real(c_float) :: u, v, low_u, high_u, low_v, high_v
        integer :: i, pick(4)

        points = 0.0_c_float
        depths = 0.0_c_float
        count = min(total, MAX_POINTS)
        if (total <= MAX_POINTS) then
            points(:, :total) = found(:, :total)
            depths(:total) = found_depth(:total)
            return
        end if
        pick = 1
        low_u = huge(1.0_c_float)
        high_u = -huge(1.0_c_float)
        low_v = huge(1.0_c_float)
        high_v = -huge(1.0_c_float)
        do i = 1, total
            u = dot_product(found(:, i) - origin, along_u)
            v = dot_product(found(:, i) - origin, along_v)
            if (u < low_u) then
                low_u = u
                pick(1) = i
            end if
            if (u > high_u) then
                high_u = u
                pick(2) = i
            end if
            if (v < low_v) then
                low_v = v
                pick(3) = i
            end if
            if (v > high_v) then
                high_v = v
                pick(4) = i
            end if
        end do
        count = 0
        do i = 1, 4
            if (any(pick(:i - 1) == pick(i))) cycle
            count = count + 1
            points(:, count) = found(:, pick(i))
            depths(count) = found_depth(pick(i))
        end do
    end subroutine keep_four

    ! Die Punkte zweier Strecken (Mitte, Richtung, halbe Länge), die einander am nächsten liegen.
    pure subroutine closest_on_lines(middle_a, along_a, half_a, middle_b, along_b, half_b, on_a, on_b)
        real(c_float), intent(in) :: middle_a(3), along_a(3), half_a, middle_b(3), along_b(3), half_b
        real(c_float), intent(out) :: on_a(3), on_b(3)

        real(c_float) :: between(3), mix, tilt, s, t

        between = middle_b - middle_a
        mix = dot_product(along_a, along_b)
        tilt = 1.0_c_float - mix * mix
        if (tilt < 1.0e-6_c_float) then
            s = 0.0_c_float
        else
            s = (dot_product(between, along_a) - mix * dot_product(between, along_b)) / tilt
        end if
        s = min(max(s, -half_a), half_a)
        t = min(max(dot_product(middle_a + s * along_a - middle_b, along_b), -half_b), half_b)
        s = min(max(dot_product(middle_b + t * along_b - middle_a, along_a), -half_a), half_a)
        on_a = middle_a + s * along_a
        on_b = middle_b + t * along_b
    end subroutine closest_on_lines

    ! Gedrehter Quader gegen Kugel: normal zeigt vom Quader zur Kugel, point liegt auf der Oberfläche des Quaders.
    pure subroutine box_sphere(center, turn, half, ball, radius, margin, touching, point, normal, depth)
        real(c_float), intent(in) :: center(3), turn(3, 3), half(3), ball(3), radius, margin
        logical, intent(out) :: touching
        real(c_float), intent(out) :: point(3), normal(3), depth

        real(c_float) :: local(3), nearest(3), away(3), distance, room(3)
        integer :: axis

        local = matmul(transpose(turn), ball - center)
        nearest = min(max(local, -half), half)
        away = local - nearest
        distance = norm2(away)
        if (distance > 1.0e-6_c_float) then
            depth = radius - distance
            normal = matmul(turn, away / distance)
        else
            ! Der Mittelpunkt steckt im Quader: hinaus durch die nächste Fläche.
            room = half - abs(local)
            axis = minloc(room, 1)
            away = 0.0_c_float
            away(axis) = sign(1.0_c_float, local(axis))
            nearest = local
            nearest(axis) = sign(half(axis), local(axis))
            depth = radius + room(axis)
            normal = matmul(turn, away)
        end if
        point = center + matmul(turn, nearest)
        touching = depth > -margin
    end subroutine box_sphere

    ! Gedrehter Quader gegen ein Dreieck (Ecken corner, Normale face_normal, gleich wie herum). normal zeigt vom
    ! Quader zum Dreieck. Geprüft werden die Ebene des Dreiecks, die Flächen des Quaders und die Kreuzprodukte der
    ! Kanten. Die Ebene des Dreiecks hat Vorrang, solange der Quader nicht deutlich in ihr steckt: Sonst hielten ihn
    ! auf ebenem Boden die Nähte zwischen den Dreiecken auf.
    pure subroutine box_triangle(center, turn, half, corner, face_normal, margin, count, points, normal, depths)
        real(c_float), intent(in) :: center(3), turn(3, 3), half(3), corner(3, 3), face_normal(3), margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: axis(3), overlap, way, plane_overlap, plane_normal(3), box_overlap, box_normal(3)
        real(c_float) :: edge_overlap, edge_normal(3), along(3), length, chosen
        real(c_float) :: polygon(3, 16), spot(3), middle(3), on_box(3), on_edge(3)
        integer :: i, j, next, face, edge_i, edge_j

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        normal = 0.0_c_float

        call overlap_on(face_normal, plane_overlap, way)
        if (plane_overlap < -margin) return
        plane_normal = way * face_normal
        box_overlap = huge(1.0_c_float)
        face = 1
        box_normal = 0.0_c_float
        do i = 1, 3
            call overlap_on(turn(:, i), overlap, way)
            if (overlap < -margin) return
            if (overlap < box_overlap) then
                box_overlap = overlap
                face = i
                box_normal = way * turn(:, i)
            end if
        end do
        edge_overlap = huge(1.0_c_float)
        edge_i = 0
        edge_j = 0
        edge_normal = 0.0_c_float
        do i = 1, 3
            do j = 1, 3
                next = mod(j, 3) + 1
                axis = cross(turn(:, i), corner(:, next) - corner(:, j))
                length = norm2(axis)
                if (length < 1.0e-4_c_float * norm2(corner(:, next) - corner(:, j))) cycle
                axis = axis / length
                call overlap_on(axis, overlap, way)
                if (overlap < -margin) return
                if (overlap < edge_overlap) then
                    edge_overlap = overlap
                    edge_i = i
                    edge_j = j
                    edge_normal = way * axis
                end if
            end do
        end do

        chosen = plane_overlap
        if (box_overlap < EDGE_PREFERENCE * chosen - EDGE_SLACK) chosen = box_overlap
        if (edge_i > 0 .and. edge_overlap < EDGE_PREFERENCE * chosen - EDGE_SLACK) chosen = edge_overlap

        if (chosen == plane_overlap) then
            ! Die Fläche des Quaders, die dem Dreieck zugewandt ist, an dessen drei Seiten beschnitten.
            normal = plane_normal
            call facing_corners(center, turn, half, normal, polygon)
            call clip_to_triangle(polygon, corner, normal, margin, count, points, depths)
            if (count > 0) return
            ! Nichts davon liegt über dem Dreieck: Dann berührt er es mit einer Seite oder Kante.
            chosen = box_overlap
            if (edge_i > 0 .and. edge_overlap < EDGE_PREFERENCE * chosen - EDGE_SLACK) chosen = edge_overlap
        end if
        if (chosen == box_overlap) then
            normal = box_normal
            polygon = 0.0_c_float
            polygon(:, 1:3) = corner
            call clip_to_face(center, turn, half, face, normal, polygon, 3, margin, count, points, depths)
            if (count > 0 .or. edge_i == 0) return
        end if
        ! Kante des Quaders auf Kante des Dreiecks: ein Punkt zwischen den beiden.
        normal = edge_normal
        spot = center
        do i = 1, 3
            if (i /= edge_i) spot = spot + sign(half(i), dot_product(normal, turn(:, i))) * turn(:, i)
        end do
        next = mod(edge_j, 3) + 1
        along = corner(:, next) - corner(:, edge_j)
        length = norm2(along)
        middle = 0.5_c_float * (corner(:, next) + corner(:, edge_j))
        call closest_on_lines(spot, turn(:, edge_i), half(edge_i), middle, along / length, 0.5_c_float * length, on_box, on_edge)
        count = 1
        points(:, 1) = 0.5_c_float * (on_box + on_edge)
        depths(1) = edge_overlap

    contains

        ! Wie weit sich Quader und Dreieck entlang axis überlappen und in welche Richtung (way mal axis) das Dreieck
        ! vom Quader aus auf dem kürzeren Weg hinausgeschoben wäre.
        pure subroutine overlap_on(axis, overlap, way)
            real(c_float), intent(in) :: axis(3)
            real(c_float), intent(out) :: overlap, way

            real(c_float) :: middle, extent, low, high, at
            integer :: k

            middle = dot_product(center, axis)
            extent = reach(turn, half, axis)
            low = huge(1.0_c_float)
            high = -huge(1.0_c_float)
            do k = 1, 3
                at = dot_product(corner(:, k), axis)
                low = min(low, at)
                high = max(high, at)
            end do
            if (middle + extent - low < high - middle + extent) then
                overlap = middle + extent - low
                way = 1.0_c_float
            else
                overlap = high - middle + extent
                way = -1.0_c_float
            end if
        end subroutine overlap_on

    end subroutine box_triangle

    ! Beschneidet ein Viereck an den drei Seiten eines Dreiecks und liefert, was davon jenseits seiner Ebene liegt
    ! (in Richtung normal, die vom Quader zum Dreieck zeigt).
    pure subroutine clip_to_triangle(polygon_in, corner, normal, margin, count, points, depths)
        real(c_float), intent(in) :: polygon_in(3, 16), corner(3, 3), normal(3), margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), depths(MAX_POINTS)

        real(c_float) :: polygon(3, 16), clipped(3, 16), side(3), depth, here, there, found(3, 16), found_depth(16)
        real(c_float) :: along(3)
        integer :: corners, kept, i, k, pass, next, third, total

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        polygon = polygon_in
        corners = 4
        do pass = 1, 3
            next = mod(pass, 3) + 1
            third = mod(pass + 1, 3) + 1
            ! Nach außen: weg von der dritten Ecke.
            side = cross(corner(:, next) - corner(:, pass), normal)
            if (dot_product(side, corner(:, third) - corner(:, pass)) > 0.0_c_float) side = -side
            kept = 0
            do i = 1, corners
                k = mod(i, corners) + 1
                here = dot_product(polygon(:, i) - corner(:, pass), side)
                there = dot_product(polygon(:, k) - corner(:, pass), side)
                if (here <= 0.0_c_float) then
                    kept = kept + 1
                    clipped(:, kept) = polygon(:, i)
                end if
                if ((here < 0.0_c_float .and. there > 0.0_c_float) .or. (here > 0.0_c_float .and. there < 0.0_c_float)) then
                    kept = kept + 1
                    clipped(:, kept) = polygon(:, i) + (polygon(:, k) - polygon(:, i)) * (here / (here - there))
                end if
            end do
            corners = kept
            if (corners == 0) return
            polygon(:, :corners) = clipped(:, :corners)
        end do
        total = 0
        do i = 1, corners
            depth = dot_product(polygon(:, i) - corner(:, 1), normal)
            if (depth < -margin) cycle
            total = total + 1
            found(:, total) = polygon(:, i) - 0.5_c_float * depth * normal
            found_depth(total) = depth
        end do
        along = corner(:, 2) - corner(:, 1)
        along = along / max(norm2(along), 1.0e-12_c_float)
        call keep_four(found, found_depth, total, corner(:, 1), along, cross(normal, along), count, points, depths)
    end subroutine clip_to_triangle

    ! Eine Richtung der Länge 1 quer zu axis: nach oben, soweit es geht.
    pure function across(axis) result(side)
        real(c_float), intent(in) :: axis(3)
        real(c_float) :: side(3)

        if (abs(axis(2)) < 0.9_c_float) then
            side = [0.0_c_float, 1.0_c_float, 0.0_c_float] - axis(2) * axis
        else
            side = [1.0_c_float, 0.0_c_float, 0.0_c_float] - axis(1) * axis
        end if
        side = side / norm2(side)
    end function across

    ! Kapsel gegen Kugel: der Punkt der Strecke, der der Kugel am nächsten liegt. normal zeigt von der Kapsel zur
    ! Kugel.
    pure subroutine capsule_sphere(center, axis, half_length, radius, ball, ball_radius, margin, touching, point, normal, &
                                   depth)
        real(c_float), intent(in) :: center(3), axis(3), half_length, radius, ball(3), ball_radius, margin
        logical, intent(out) :: touching
        real(c_float), intent(out) :: point(3), normal(3), depth

        real(c_float) :: nearest(3), away(3), distance

        nearest = center + min(max(dot_product(ball - center, axis), -half_length), half_length) * axis
        away = ball - nearest
        distance = norm2(away)
        if (distance > 1.0e-6_c_float) then
            normal = away / distance
        else
            normal = across(axis)
        end if
        depth = radius + ball_radius - distance
        point = nearest + normal * (radius - 0.5_c_float * depth)
        touching = depth > -margin
    end subroutine capsule_sphere

    ! Zwei Kapseln: die Punkte ihrer Strecken, die einander am nächsten liegen. Laufen sie fast gleich, sind es zwei
    ! Punkte, die Enden des Stücks, auf dem sie nebeneinanderliegen; jeder hat seine eigene Tiefe.
    pure subroutine capsule_capsule(center_a, axis_a, half_a, radius_a, center_b, axis_b, half_b, radius_b, margin, count, &
                                    points, normal, depths)
        real(c_float), intent(in) :: center_a(3), axis_a(3), half_a, radius_a, center_b(3), axis_b(3), half_b, radius_b
        real(c_float), intent(in) :: margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: on_a(3), on_b(3), away(3), distance, depth, mix, middle, low, high, at, side(3), length
        integer :: i

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        normal = 0.0_c_float
        mix = dot_product(axis_a, axis_b)
        if (1.0_c_float - mix * mix < ALONGSIDE) then
            ! Das Stück der ersten Strecke, neben dem die zweite liegt.
            middle = dot_product(center_b - center_a, axis_a)
            low = max(-half_a, middle - half_b * abs(mix))
            high = min(half_a, middle + half_b * abs(mix))
            side = center_b - center_a - middle * axis_a
            length = norm2(side)
            if (high - low > SAME_POINT .and. length > 1.0e-6_c_float) then
                normal = side / length
                do i = 1, 2
                    at = merge(low, high, i == 1)
                    on_a = center_a + at * axis_a
                    on_b = center_b + min(max(dot_product(on_a - center_b, axis_b), -half_b), half_b) * axis_b
                    depth = radius_a + radius_b - dot_product(on_b - on_a, normal)
                    if (depth < -margin) cycle
                    count = count + 1
                    depths(count) = depth
                    points(:, count) = on_a + normal * (radius_a - 0.5_c_float * depth)
                end do
                return
            end if
        end if
        call closest_on_lines(center_a, axis_a, half_a, center_b, axis_b, half_b, on_a, on_b)
        away = on_b - on_a
        distance = norm2(away)
        depth = radius_a + radius_b - distance
        if (depth < -margin) return
        if (distance > 1.0e-6_c_float) then
            normal = away / distance
        else
            ! Die Strecken schneiden sich: hinaus quer zu beiden.
            side = cross(axis_a, axis_b)
            length = norm2(side)
            if (length > 1.0e-4_c_float) then
                normal = side / length
            else
                normal = across(axis_a)
            end if
        end if
        count = 1
        depths(1) = depth
        points(:, 1) = on_a + normal * (radius_a - 0.5_c_float * depth)
    end subroutine capsule_capsule

    ! Kapsel gegen gedrehten Quader; normal zeigt von der Kapsel zum Quader. Gerechnet wird im Raum des Quaders:
    ! Der Abstand eines Punkts der Strecke vom Quader ist entlang der Strecke stückweise eine Parabel, mit
    ! Stützstellen dort, wo die Strecke eine der sechs Ebenen des Quaders kreuzt; das Minimum jedes Stücks lässt sich
    ! ausrechnen. Liegt der nächste Punkt über einer Seite des Quaders, zählen beide Enden des Stücks der Strecke
    ! über dieser Seite, jedes mit seiner Tiefe: Eine flach aufliegende Kapsel hat so zwei Auflagepunkte, eine
    ! schräg stehende nur den unteren.
    pure subroutine capsule_box(center, axis, half_length, radius, box_center, turn, half, margin, count, points, normal, &
                                depths)
        real(c_float), intent(in) :: center(3), axis(3), half_length, radius, box_center(3), turn(3, 3), half(3), margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: origin(3), along(3), cuts(8), at, low, high, middle(3), bend, lean, limit, spot(3), gap
        real(c_float) :: best, best_at, nearest(3), away(3), distance, depth, toward(3), room(3), enter, leave, swap
        real(c_float) :: tie_low, tie_high
        integer :: i, k, n, side, face, outside

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        normal = 0.0_c_float
        origin = matmul(transpose(turn), center - box_center)
        along = matmul(transpose(turn), axis)

        n = 1
        cuts(1) = -half_length
        do i = 1, 3
            if (abs(along(i)) < 1.0e-8_c_float) cycle
            do side = -1, 1, 2
                at = (real(side, c_float) * half(i) - origin(i)) / along(i)
                if (at <= -half_length .or. at >= half_length) cycle
                ! Einsortieren.
                k = n
                do while (k >= 1)
                    if (cuts(k) <= at) exit
                    cuts(k + 1) = cuts(k)
                    k = k - 1
                end do
                cuts(k + 1) = at
                n = n + 1
            end do
        end do
        n = n + 1
        cuts(n) = half_length

        best = huge(1.0_c_float)
        tie_low = 0.0_c_float
        tie_high = 0.0_c_float
        do k = 1, n - 1
            low = cuts(k)
            high = cuts(k + 1)
            middle = origin + 0.5_c_float * (low + high) * along
            bend = 0.0_c_float
            lean = 0.0_c_float
            do i = 1, 3
                if (abs(middle(i)) <= half(i)) cycle
                limit = sign(half(i), middle(i))
                bend = bend + along(i)**2
                lean = lean + along(i) * (origin(i) - limit)
            end do
            ! Ändert sich der Abstand auf dem Stück nicht (die Strecke läuft neben einer Seite oder Kante her), ist
            ! das ganze Stück gleich nah; von allen gleich nahen Stellen gilt am Ende die Mitte.
            at = 0.5_c_float * (low + high)
            if (bend > 1.0e-10_c_float) then
                at = min(max(-lean / bend, low), high)
                low = at
                high = at
            end if
            spot = origin + at * along
            gap = sum((spot - min(max(spot, -half), half))**2)
            if (gap < best - (1.0e-8_c_float + 1.0e-5_c_float * best)) then
                best = gap
                tie_low = low
                tie_high = high
            else if (gap <= best + (1.0e-8_c_float + 1.0e-5_c_float * best)) then
                tie_low = min(tie_low, low)
                tie_high = max(tie_high, high)
            end if
        end do
        best_at = 0.5_c_float * (tie_low + tie_high)
        spot = origin + best_at * along
        best = sum((spot - min(max(spot, -half), half))**2)

        spot = origin + best_at * along
        nearest = min(max(spot, -half), half)
        away = nearest - spot
        distance = sqrt(best)
        outside = count_outside(spot)
        face = 0
        if (distance <= 1.0e-6_c_float) then
            ! Die Strecke selbst steckt im Quader: hinaus durch die Seite, die ihr dort am nächsten ist.
            room = half - abs(spot)
            face = minloc(room, 1)
        else if (outside == 1) then
            face = maxloc(abs(away), 1)
        end if
        if (face > 0) then
            ! Das Stück der Strecke über dieser Seite: an den vier Rändern der Seite beschnitten.
            toward = 0.0_c_float
            toward(face) = -sign(1.0_c_float, spot(face))
            low = -half_length
            high = half_length
            do i = 1, 3
                if (i == face) cycle
                if (abs(along(i)) < 1.0e-8_c_float) then
                    if (abs(origin(i)) > half(i)) high = low - 1.0_c_float
                    cycle
                end if
                enter = (-half(i) - origin(i)) / along(i)
                leave = (half(i) - origin(i)) / along(i)
                if (enter > leave) then
                    swap = enter
                    enter = leave
                    leave = swap
                end if
                low = max(low, enter)
                high = min(high, leave)
            end do
            if (low <= high) then
                normal = matmul(turn, toward)
                do k = 1, 2
                    if (k == 2 .and. high - low < SAME_POINT) exit
                    at = merge(low, high, k == 1)
                    spot = origin + at * along
                    ! Höhe des Punkts über der Seite; darunter (im Quader) ist sie negativ.
                    depth = radius - (-toward(face) * spot(face) - half(face))
                    if (depth < -margin) cycle
                    count = count + 1
                    depths(count) = depth
                    points(:, count) = box_center + matmul(turn, spot + toward * (radius - 0.5_c_float * depth))
                end do
                return
            end if
            spot = origin + best_at * along
            if (distance <= 1.0e-6_c_float) then
                normal = matmul(turn, toward)
                count = 1
                depths(1) = radius + room(face)
                points(:, 1) = box_center + matmul(turn, spot + toward * (radius - 0.5_c_float * depths(1)))
                return
            end if
        end if
        ! Kante oder Ecke des Quaders: ein Punkt.
        depth = radius - distance
        if (depth < -margin) return
        normal = matmul(turn, away / distance)
        count = 1
        depths(1) = depth
        points(:, 1) = box_center + matmul(turn, spot + (away / distance) * (radius - 0.5_c_float * depth))

    contains

        ! Auf wie vielen Achsen der Punkt außerhalb des Quaders liegt.
        pure function count_outside(place) result(axes)
            real(c_float), intent(in) :: place(3)
            integer :: axes

            integer :: j

            axes = 0
            do j = 1, 3
                if (abs(place(j)) > half(j)) axes = axes + 1
            end do
        end function count_outside

    end subroutine capsule_box

    ! Kapsel gegen ein Dreieck (Ecken corner, Normale face_normal, gleich wie herum); normal zeigt von der Kapsel zum
    ! Dreieck. Liegt der nächste Punkt im Inneren der Fläche (interior), zählt deren Ebene, und Auflagepunkte sind
    ! beide Enden des Stücks der Strecke über dem Dreieck, jedes mit seiner Tiefe; sonst ist es ein Punkt an einer
    ! Kante oder Ecke. Der Aufrufer nimmt wie bei Kugeln erst das Innere der Flächen, dann die Kanten.
    pure subroutine capsule_triangle(center, axis, half_length, radius, corner, face_normal, margin, count, points, normal, &
                                     depths, interior)
        real(c_float), intent(in) :: center(3), axis(3), half_length, radius, corner(3, 3), face_normal(3), margin
        integer, intent(out) :: count
        real(c_float), intent(out) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)
        logical, intent(out) :: interior

        real(c_float) :: facing(3), on_segment(3), on_triangle(3), side(3), here, slope, low, high, at, spot(3), depth
        real(c_float) :: away(3), distance
        integer :: edge, next, third, k

        count = 0
        points = 0.0_c_float
        depths = 0.0_c_float
        normal = 0.0_c_float
        ! Die Flächennormale, zur Seite der Kapsel gedreht.
        facing = face_normal
        if (dot_product(center - corner(:, 1), facing) < 0.0_c_float) facing = -facing
        call closest_segment_triangle(center - half_length * axis, center + half_length * axis, corner(:, 1), corner(:, 2), &
                                      corner(:, 3), on_segment, on_triangle, interior)
        if (interior) then
            low = -half_length
            high = half_length
            do edge = 1, 3
                next = mod(edge, 3) + 1
                third = mod(edge + 1, 3) + 1
                ! Nach außen: weg von der dritten Ecke.
                side = cross(corner(:, next) - corner(:, edge), facing)
                if (dot_product(side, corner(:, third) - corner(:, edge)) > 0.0_c_float) side = -side
                here = dot_product(center - corner(:, edge), side)
                slope = dot_product(axis, side)
                if (abs(slope) < 1.0e-7_c_float * norm2(side)) then
                    if (here > 0.0_c_float) high = low - 1.0_c_float
                else if (slope > 0.0_c_float) then
                    high = min(high, -here / slope)
                else
                    low = max(low, -here / slope)
                end if
            end do
            if (low <= high) then
                normal = -facing
                do k = 1, 2
                    if (k == 2 .and. high - low < SAME_POINT) exit
                    at = merge(low, high, k == 1)
                    spot = center + at * axis
                    depth = radius - dot_product(spot - corner(:, 1), facing)
                    if (depth < -margin) cycle
                    count = count + 1
                    depths(count) = depth
                    points(:, count) = spot - facing * (radius - 0.5_c_float * depth)
                end do
                return
            end if
        end if
        away = on_triangle - on_segment
        distance = norm2(away)
        depth = radius - distance
        if (depth < -margin) return
        if (distance > 1.0e-6_c_float) then
            normal = away / distance
        else
            normal = -facing
        end if
        count = 1
        depths(1) = depth
        points(:, 1) = on_segment + normal * (radius - 0.5_c_float * depth)
    end subroutine capsule_triangle

end module rigid_contacts
