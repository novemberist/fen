! Reine Geometrie für die Auswahl: Strahl aus dem Zeiger, Strahl gegen Quader und Dreieck. Ohne Grafik, Engine-Zustand
! oder Allokation.
!
! Längen: Ein T-Parameter folgt dem gegebenen Strahl. Rechnet der Aufrufer den Strahl in den Raum eines Modells um
! (Richtung = Umkehrung der linearen Abbildung mal Weltrichtung), bleibt t die Weltlänge, weil die Umrechnung die
! Streckung mitnimmt.
module pick_geometry
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: cross, normalize, roll_axes, hinted_axes
    implicit none
    private
    public :: view_ray_ortho, viewport_at
    public :: ray_box, ray_triangle, view_ray_direction

contains

    ! Richtung (Länge 1) eines Strahls durch einen Punkt in normierten Bildkoordinaten (nx, ny: -1 links/unten bis 1
    ! rechts/oben) für eine Kamera. Dieselbe Rechnung wie Kamera und Projektion des Bildes (math3d%perspective mit dem
    ! senkrechten Öffnungswinkel), damit ein Punkt im Bild und der Strahl durch ihn zusammenpassen; die Neigung roll
    ! dreht Quer- und Hochachse. up_hint: Oben-Vektor der Kamera (camera_view%up); fehlt er oder ist er null, gilt die
    ! Weltsenkrechte.
    pure subroutine view_ray_direction(eye, target, fov_y, roll, aspect, nx, ny, direction, up_hint)
        real(c_float), intent(in) :: eye(3), target(3), fov_y, roll, aspect, nx, ny
        real(c_float), intent(out) :: direction(3)
        real(c_float), intent(in), optional :: up_hint(3)

        real(c_float) :: forward(3), right(3), up(3), length, tan_half

        forward = target - eye
        length = norm2(forward)
        if (length < 1.0e-6_c_float) then
            forward = [0.0_c_float, 0.0_c_float, -1.0_c_float]
        else
            forward = forward / length
        end if
        right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        length = norm2(right)
        if (length < 1.0e-6_c_float) then
            right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        else
            right = right / length
        end if
        up = cross(right, forward)
        if (present(up_hint)) then
            if (any(up_hint /= 0.0_c_float)) call hinted_axes(forward, up_hint, right, up)
        end if
        if (roll /= 0.0_c_float) call roll_axes(roll, right, up)
        tan_half = tan(0.5_c_float * max(fov_y, 1.0e-4_c_float))
        direction = normalize(forward + right * (nx * tan_half * aspect) + up * (ny * tan_half))
    end subroutine view_ray_direction

    ! Paralleler Strahl: Ursprung auf der Nah-Ebene, gleiche Richtung für alle Bildpunkte.
    pure subroutine view_ray_ortho(eye, target, roll, height, near, aspect, nx, ny, origin, direction, up_hint)
        real(c_float), intent(in) :: eye(3), target(3), roll, height, near, aspect, nx, ny
        real(c_float), intent(out) :: origin(3), direction(3)
        real(c_float), intent(in), optional :: up_hint(3)
        real(c_float) :: right(3), up(3)

        direction = normalize(target - eye)
        right = cross(direction, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        if (norm2(right) < 1.0e-6_c_float) right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        right = normalize(right)
        up = cross(right, direction)
        if (present(up_hint)) then
            if (any(up_hint /= 0.0_c_float)) call hinted_axes(direction, up_hint, right, up)
        end if
        call roll_axes(roll, right, up)
        origin = eye + near * direction + 0.5_c_float * height * (nx * aspect * right + ny * up)
    end subroutine view_ray_ortho

    ! Halboffene Rechtecke: gemeinsame Kanten gehören genau einem Platz; bei Überlappung gewinnt der letzte.
    pure integer function viewport_at(rects, active, x, y) result(slot)
        use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
        real(c_float), intent(in) :: rects(:, :), x, y
        logical, intent(in) :: active(:)
        integer :: i

        slot = 0
        if (.not. ieee_is_finite(x) .or. .not. ieee_is_finite(y)) return
        do i = size(active), 1, -1
            if (.not. active(i)) cycle
            if (x < rects(1, i) .or. y < rects(2, i)) cycle
            if (x >= rects(1, i) + rects(3, i) .or. y >= rects(2, i) + rects(4, i)) cycle
            slot = i
            return
        end do
    end function viewport_at

    ! Strahl gegen einen achsenparallelen Quader. Liefert Eintritt (bei einem Anfang im Quader 0), Austritt, die
    ! Normale der Eintrittsfläche (zeigt nach außen; null beim Anfang im Quader) und ob der Anfang im Quader lag.
    ! Kein Treffer, wenn der Strahl den Quader nicht trifft oder nur hinter max_distance.
    pure subroutine ray_box(origin, direction, low, high, max_distance, entry, exit_distance, normal, starts_inside, hit)
        real(c_float), intent(in) :: origin(3), direction(3), low(3), high(3), max_distance
        real(c_float), intent(out) :: entry, exit_distance, normal(3)
        logical, intent(out) :: starts_inside, hit

        real(c_float) :: near_t, far_t, t0, t1, swap
        integer :: k, near_axis

        entry = 0.0_c_float
        exit_distance = 0.0_c_float
        normal = 0.0_c_float
        hit = .false.
        starts_inside = .false.
        near_t = -huge(near_t)
        far_t = huge(far_t)
        near_axis = 0
        do k = 1, 3
            if (abs(direction(k)) < 1.0e-12_c_float) then
                ! Ohne Bewegung auf dieser Achse muss der Anfang zwischen den Flächen liegen.
                if (origin(k) < low(k)) return
                if (origin(k) > high(k)) return
                cycle
            end if
            t0 = (low(k) - origin(k)) / direction(k)
            t1 = (high(k) - origin(k)) / direction(k)
            if (t0 > t1) then
                swap = t0
                t0 = t1
                t1 = swap
            end if
            if (t0 > near_t) then
                near_t = t0
                near_axis = k
            end if
            far_t = min(far_t, t1)
            if (near_t > far_t) return
        end do
        if (far_t < 0.0_c_float) return
        entry = max(near_t, 0.0_c_float)
        if (entry > max_distance) return
        exit_distance = far_t
        starts_inside = near_t < 0.0_c_float
        if (near_axis >= 1 .and. near_axis <= 3) then
            if (direction(near_axis) > 0.0_c_float) then
                normal(near_axis) = -1.0_c_float
            else
                normal(near_axis) = 1.0_c_float
            end if
        end if
        if (starts_inside) normal = 0.0_c_float
        hit = .true.
    end subroutine ray_box

    ! Möller-Trumbore, beide Seiten zählen. normal ist die geometrische Flächennormale der Folge (a, b, c); der
    ! Aufrufer dreht sie bei Bedarf gegen den Strahl.
    pure subroutine ray_triangle(origin, direction, a, b, c, max_distance, distance, normal, hit)
        real(c_float), intent(in) :: origin(3), direction(3), a(3), b(3), c(3), max_distance
        real(c_float), intent(out) :: distance, normal(3)
        logical, intent(out) :: hit

        real(c_float) :: edge1(3), edge2(3), pvec(3), tvec(3), qvec(3), determinant, inverse, u, v, t, length

        edge1 = b - a
        edge2 = c - a
        pvec = cross_product(direction, edge2)
        determinant = dot_product(edge1, pvec)
        distance = 0.0_c_float
        normal = 0.0_c_float
        hit = .false.
        if (abs(determinant) < 1.0e-12_c_float) return
        inverse = 1.0_c_float / determinant
        tvec = origin - a
        u = dot_product(tvec, pvec) * inverse
        if (u < -1.0e-6_c_float .or. u > 1.0_c_float + 1.0e-6_c_float) return
        qvec = cross_product(tvec, edge1)
        v = dot_product(direction, qvec) * inverse
        if (v < -1.0e-6_c_float .or. u + v > 1.0_c_float + 1.0e-6_c_float) return
        t = dot_product(edge2, qvec) * inverse
        if (t < 0.0_c_float .or. t > max_distance) return
        distance = t
        normal = cross_product(edge1, edge2)
        length = norm2(normal)
        if (length > 0.0_c_float) normal = normal / length
        hit = .true.
    end subroutine ray_triangle

    pure function cross_product(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross_product

end module pick_geometry
