! Geometrie der Formen fester Körper: ob und wie tief sich zwei Formen durchdringen, Berührung mit einem Dreieck,
! Strahl gegen Kugel, Kapsel und Quader. Reine Rechnung ohne Zustand; die Welt der Körper steht in bodies.
module body_shapes
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: collision_mesh, only: closest_on_triangle, closest_segment_triangle
    implicit none
    private

    public :: collide, triangle_contact, ray_sphere, ray_capsule, ray_box, cross_product, turn

    ! Kapseln stehen immer aufrecht: eine senkrechte Strecke mit Radius. Netze sind unbeweglich (Level-Geometrie).
    integer, parameter, public :: SHAPE_SPHERE = 1, SHAPE_BOX = 2, SHAPE_CAPSULE = 3, SHAPE_MESH = 4
    ! Körper, die sich bis auf diesen Abstand nahe sind, gelten als berührend (und werden gemeldet).
    real(c_float), parameter, public :: MARGIN = 0.01_c_float

contains

    pure function cross_product(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross_product

    ! Dreht das Quaternion q weiter um die Achse von rotation, um deren Länge als Winkel im Bogenmaß.
    pure subroutine turn(q, rotation)
        real(c_float), intent(inout) :: q(4)
        real(c_float), intent(in) :: rotation(3)

        real(c_float) :: angle, d(4), axis(3)

        angle = norm2(rotation)
        if (angle < 1.0e-8_c_float) return
        axis = rotation / angle
        d = [axis * sin(0.5_c_float * angle), cos(0.5_c_float * angle)]
        ! Produkt d mal q: erst die bisherige Drehung, dann die neue.
        q = [d(4) * q(1:3) + q(4) * d(1:3) + cross_product(d(1:3), q(1:3)), d(4) * q(4) - dot_product(d(1:3), q(1:3))]
        q = q / norm2(q)
    end subroutine turn

    ! Ob sich zwei Körper berühren; normal zeigt vom ersten zum zweiten, depth ist die Tiefe der Durchdringung
    ! (negativ: noch dieser Abstand, aber innerhalb der Duldung MARGIN).
    pure subroutine collide(shape_a, center_a, half_a, shape_b, center_b, half_b, touching, normal, depth, contact)
        integer, intent(in) :: shape_a, shape_b
        real(c_float), intent(in) :: center_a(3), half_a(3), center_b(3), half_b(3)
        logical, intent(out) :: touching
        real(c_float), intent(out) :: normal(3), depth, contact(3)

        real(c_float) :: offset(3), distance, overlap(3), ca(3), cb(3), ha(3), hb(3)
        real(c_float) :: low_a, high_a, low_b, high_b, low, high, level_a, level_b
        integer :: axis, sa, sb

        sa = shape_a
        sb = shape_b
        ca = center_a
        cb = center_b
        ha = half_a
        hb = half_b
        ! Eine Kapsel ist eine senkrechte Strecke mit Radius. Gegen einen anderen Körper zählt die Kugel um den Punkt
        ! ihrer Strecke, der ihm in der Höhe am nächsten liegt; damit bleibt nur Kugel gegen Kugel oder Quader.
        if (sa == SHAPE_CAPSULE .or. sb == SHAPE_CAPSULE) then
            call height_range(sa, ca, ha, low_a, high_a)
            call height_range(sb, cb, hb, low_b, high_b)
            low = max(low_a, low_b)
            high = min(high_a, high_b)
            if (low <= high) then
                level_a = 0.5_c_float * (low + high)
                level_b = level_a
            else if (low_a > high_b) then
                level_a = low_a
                level_b = high_b
            else
                level_a = high_a
                level_b = low_b
            end if
            if (sa == SHAPE_CAPSULE) then
                ca(2) = level_a
                ha = ha(1)
                sa = SHAPE_SPHERE
            end if
            if (sb == SHAPE_CAPSULE) then
                cb(2) = level_b
                hb = hb(1)
                sb = SHAPE_SPHERE
            end if
        end if

        normal = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        if (sa == SHAPE_SPHERE .and. sb == SHAPE_SPHERE) then
            offset = cb - ca
            distance = norm2(offset)
            depth = ha(1) + hb(1) - distance
            if (distance > 1.0e-6_c_float) normal = offset / distance
            contact = ca + normal * (ha(1) - depth)
        else if (sa == SHAPE_BOX .and. sb == SHAPE_BOX) then
            offset = cb - ca
            overlap = ha + hb - abs(offset)
            axis = minloc(overlap, dim=1)
            depth = overlap(axis)
            normal = 0.0_c_float
            normal(axis) = sign(1.0_c_float, offset(axis))
            contact = 0.5_c_float * (ca + cb)
        else if (sa == SHAPE_SPHERE) then
            call sphere_box(ca, ha(1), cb, hb, normal, depth)
            contact = ca + normal * (ha(1) - depth)
        else
            call sphere_box(cb, hb(1), ca, ha, normal, depth)
            normal = -normal
            contact = cb - normal * (hb(1) - depth)
        end if
        touching = depth > -MARGIN
    end subroutine collide

    ! Höhenbereich, in dem die Mitte der Form liegt: bei der Kapsel ihre Strecke, beim Quader seine Höhe, bei der
    ! Kugel ihr Mittelpunkt.
    pure subroutine height_range(shape, center, half, low, high)
        integer, intent(in) :: shape
        real(c_float), intent(in) :: center(3), half(3)
        real(c_float), intent(out) :: low, high

        low = center(2)
        high = center(2)
        if (shape == SHAPE_CAPSULE .or. shape == SHAPE_BOX) then
            low = center(2) - half(2)
            high = center(2) + half(2)
        end if
    end subroutine height_range

    ! Berührung eines beweglichen Körpers (Form shape, Mitte center, halbe Maße half) mit einem Dreieck. normal zeigt
    ! vom Körper zum Dreieck, contact ist der Punkt auf dem Dreieck, interior: Er liegt im Inneren der Fläche.
    pure subroutine triangle_contact(shape, center, half, corner, face_normal, touching, normal, depth, contact, interior)
        integer, intent(in) :: shape
        real(c_float), intent(in) :: center(3), half(3), corner(3, 3), face_normal(3)
        logical, intent(out) :: touching, interior
        real(c_float), intent(out) :: normal(3), depth, contact(3)

        real(c_float) :: nearest(3), away(3), distance, reach, facing(3), lift(3)
        real(c_float) :: inset(3)
        integer :: axis

        ! Die Flächennormale, zur Seite des Körpers gedreht; sie gilt, wenn der Körper das Dreieck durchstößt.
        facing = face_normal
        if (dot_product(center - corner(:, 1), facing) < 0.0_c_float) facing = -facing
        if (shape == SHAPE_CAPSULE) then
            lift = [0.0_c_float, half(2), 0.0_c_float]
            call closest_segment_triangle(center - lift, center + lift, corner(:, 1), corner(:, 2), corner(:, 3), nearest, &
                                          contact, interior)
        else
            nearest = center
            call closest_on_triangle(center, corner(:, 1), corner(:, 2), corner(:, 3), contact, interior)
        end if
        away = nearest - contact
        distance = norm2(away)
        if (distance > 1.0e-6_c_float) then
            away = away / distance
        else
            away = facing
        end if
        if (shape == SHAPE_BOX .and. .not. interior) then
            ! Der nächste Punkt liegt auf einer Kante oder Ecke des Dreiecks. Er zählt nur, wenn er wirklich im
            ! Quader steckt; hinausgeschoben wird dann über die Seite, die ihm am nächsten ist. (Die Ausdehnung des
            ! Quaders entlang der Richtung zum Punkt, wie unten für Flächen, hielte auch Punkte für eingedrungen,
            ! die neben ihm liegen: Eine Kiste auf ebenem Netz würde von den Kanten der Nachbardreiecke angehoben.)
            inset = half - abs(contact - center)
            axis = minloc(inset, dim=1)
            depth = inset(axis)
            normal = 0.0_c_float
            normal(axis) = sign(1.0_c_float, contact(axis) - center(axis))
            touching = depth > -MARGIN
            return
        end if
        ! Wie weit der Körper in dieser Richtung reicht: Radius, beim Quader seine Ausdehnung entlang der Richtung
        ! (für die Berührung mit dem Inneren einer Fläche ist das genau die Ecke, die am tiefsten steht).
        reach = half(1)
        if (shape == SHAPE_BOX) reach = dot_product(abs(away), half)
        depth = reach - distance
        normal = -away
        touching = depth > -MARGIN
    end subroutine triangle_contact

    ! Kugel gegen Quader; normal zeigt von der Kugel zum Quader.
    pure subroutine sphere_box(center, radius, box_center, box_half, normal, depth)
        real(c_float), intent(in) :: center(3), radius, box_center(3), box_half(3)
        real(c_float), intent(out) :: normal(3), depth

        real(c_float) :: local(3), nearest(3), offset(3), distance, inside(3)
        integer :: axis

        local = center - box_center
        nearest = min(max(local, -box_half), box_half)
        offset = nearest - local
        distance = norm2(offset)
        if (distance > 1.0e-6_c_float) then
            normal = offset / distance
            depth = radius - distance
        else
            ! Der Mittelpunkt steckt im Quader: auf dem kürzesten Weg hinaus.
            inside = box_half - abs(local)
            axis = minloc(inside, dim=1)
            normal = 0.0_c_float
            normal(axis) = -sign(1.0_c_float, local(axis))
            depth = radius + inside(axis)
        end if
    end subroutine sphere_box

    ! Strahl gegen eine Kugel um den Ursprung; origin ist der Anfang des Strahls relativ zum Mittelpunkt.
    pure subroutine ray_sphere(origin, unit, radius, struck, distance, normal)
        real(c_float), intent(in) :: origin(3), unit(3), radius
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)

        real(real64) :: along, off, entry, half_chord, start(3), direction(3), rest(3), r, unit_square

        struck = .false.
        distance = 0.0_c_float
        normal = 0.0_c_float
        start = real(origin, real64)
        direction = real(unit, real64)
        unit_square = dot_product(direction, direction)
        if (.not. (unit_square > 0.0_real64)) return
        r = real(radius, real64)
        along = -dot_product(start, direction) / unit_square
        rest = start + along * direction
        off = dot_product(rest, rest)
        if (off > r**2 .or. dot_product(start, start) < r**2) return
        half_chord = sqrt((r**2 - off) / unit_square)
        entry = along - half_chord
        distance = real(entry, c_float)
        if (entry < 0.0_real64) return
        struck = .true.
        normal = real((rest - half_chord * direction) / r, c_float)
    end subroutine ray_sphere

    ! Ob ein Punkt in der aufrechten Kapsel um den Ursprung liegt: näher an ihrer Strecke als der Radius.
    ! Nicht einbetten (NOINLINE): Eingebettet in ray_capsule fasst gfortran im Profil release dessen übrige Rechnung
    ! anders zusammen, und Strahlen von außen bekämen andere letzte Bits.
    pure function in_capsule(point, radius, half_length) result(inside)
        !GCC$ ATTRIBUTES NOINLINE :: in_capsule
        real(c_float), intent(in) :: point(3), radius, half_length
        logical :: inside

        real(c_float) :: beside

        beside = point(2) - min(max(point(2), -half_length), half_length)
        inside = point(1)**2 + beside**2 + point(3)**2 < radius**2
    end function in_capsule

    ! Strahl gegen eine aufrechte Kapsel um den Ursprung: ihr Mantel, sonst ihre beiden Kuppen. Beginnt der Strahl in
    ! der Kapsel, trifft er sie nicht (wie bei Kugel und Quader).
    pure subroutine ray_capsule(origin, unit, radius, half_length, struck, distance, normal)
        real(c_float), intent(in) :: origin(3), unit(3), radius, half_length
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)

        real(c_float) :: a, b, c, root, t, height, lift(3), cap_distance, cap_normal(3)
        logical :: cap_struck
        integer :: side

        struck = .false.
        distance = huge(1.0_c_float)
        normal = 0.0_c_float
        ! Ohne diese Abfrage träfe ein Strahl aus dem Inneren die Kugel einer Kuppe dort, wo sie in der Kapsel liegt
        ! und keine Fläche ist (von der Mitte nach oben nach half_length - radius). Für Strahlen,
        ! die außerhalb beginnen, ändert sie nichts, auch kein letztes Bit: Deshalb steht die Rechnung in einer
        ! eigenen Funktion, die nicht eingebettet wird (in_capsule).
        if (in_capsule(origin, radius, half_length)) then
            distance = 0.0_c_float
            return
        end if
        a = unit(1)**2 + unit(3)**2
        b = origin(1) * unit(1) + origin(3) * unit(3)
        c = origin(1)**2 + origin(3)**2 - radius**2
        if (a > 1.0e-9_c_float .and. b * b - a * c >= 0.0_c_float .and. c > 0.0_c_float) then
            root = sqrt(b * b - a * c)
            t = (-b - root) / a
            height = origin(2) + t * unit(2)
            if (t >= 0.0_c_float .and. abs(height) <= half_length) then
                struck = .true.
                distance = t
                normal = [origin(1) + t * unit(1), 0.0_c_float, origin(3) + t * unit(3)] / radius
            end if
        end if
        do side = -1, 1, 2
            lift = [0.0_c_float, real(side, c_float) * half_length, 0.0_c_float]
            call ray_sphere(origin - lift, unit, radius, cap_struck, cap_distance, cap_normal)
            if (cap_struck .and. cap_distance < distance) then
                struck = .true.
                distance = cap_distance
                normal = cap_normal
            end if
        end do
        if (.not. struck) distance = 0.0_c_float
    end subroutine ray_capsule

    ! Strahl gegen einen Quader um den Ursprung: Eintritt und Austritt je Achse, der späteste Eintritt gilt.
    pure subroutine ray_box(origin, unit, half, struck, distance, normal)
        real(c_float), intent(in) :: origin(3), unit(3), half(3)
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)

        real(c_float) :: enter, leave, near, far, swap
        integer :: axis, enter_axis

        struck = .false.
        distance = 0.0_c_float
        normal = 0.0_c_float
        enter = -huge(1.0_c_float)
        leave = huge(1.0_c_float)
        enter_axis = 0
        do axis = 1, 3
            if (abs(unit(axis)) < 1.0e-8_c_float) then
                if (abs(origin(axis)) > half(axis)) return
                cycle
            end if
            near = (-half(axis) - origin(axis)) / unit(axis)
            far = (half(axis) - origin(axis)) / unit(axis)
            if (near > far) then
                swap = near
                near = far
                far = swap
            end if
            if (near > enter) then
                enter = near
                enter_axis = axis
            end if
            leave = min(leave, far)
        end do
        ! enter < 0: Der Strahl beginnt im Quader oder der Quader liegt hinter ihm.
        if (enter_axis == 0 .or. enter > leave .or. enter < 0.0_c_float) return
        struck = .true.
        distance = enter
        normal(enter_axis) = -sign(1.0_c_float, unit(enter_axis))
    end subroutine ray_box

end module body_shapes
