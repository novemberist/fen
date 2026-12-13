! Reine Rechnung für Griffe und Ziehen: Raster, Winkel über mehrere Umdrehungen, Schnitt von Strahl und Ebene, nächster
! Punkt einer Achse zum Strahl, Umrechnung einer Weltlage in die lokale Lage über eine Elternmatrix, Drehen und
! Skalieren um einen Drehpunkt sowie die Projektion der Teile in den Bildraum. Ohne Grafik, Engine-Zustand oder
! Allokation; jeder Fall ist im Modultest ausrechenbar.
!
! Matrizen sind wie in math3d spaltenweise abgelegt: m(Zeile, Spalte), ein Punkt wird von rechts multipliziert.
! Bildkoordinaten sind Einheiten der Zeichenfläche (720 hoch, Ursprung links oben, y nach unten).
module gizmo_math
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: math3d, only: compose, cross, decompose, identity, inverse_affine, normalize, rotation_axis, scaling, &
        translation
    implicit none
    private

    ! Teile eines Griffs. Die Nummern stehen in der Zeichenliste und in den Skripten (Mitte, Achsen, Ebenen).
    integer, parameter, public :: GIZMO_NONE = 0, GIZMO_CENTER = 1, GIZMO_X = 2, GIZMO_Y = 3, GIZMO_Z = 4, &
        GIZMO_PLANE_YZ = 5, GIZMO_PLANE_XZ = 6, GIZMO_PLANE_XY = 7
    ! So viele Strecken hat ein Ring im Bild (ein Vielfaches von 8, damit die Hauptrichtungen getroffen werden).
    integer, parameter, public :: GIZMO_RING_SEGMENTS = 48
    ! Unter diesem Betrag des Kosinus zwischen Strahl und Ebenennormale gilt die Ebene als streifend; dann rechnet der
    ! Aufrufer über die Bewegung im Bildraum.
    real(c_float), parameter, public :: GIZMO_GLANCING = 0.15_c_float
    real(c_float), parameter, public :: GIZMO_PI = 3.14159265358979323846_c_float
    ! Kleinster Betrag einer Determinante, bei dem eine Elternmatrix noch umkehrbar ist.
    real(c_float), parameter :: GIZMO_DETERMINANT_FLOOR = 1.0e-12_c_float

    public :: snap_value, snap_factor, snap_angle, snap_frame, continue_angle
    interface snap_frame
        module procedure snap_frame_uniform, snap_frame_axes
    end interface
    public :: ray_plane, closest_on_axis, axis_position, screen_rotation_angle
    public :: rotation_about, scale_about, uniform_scale_about, world_to_local, local_to_world
    public :: frame_from_rotation, world_size_for_pixels
    public :: project_point, distance_to_segment, distance_to_polyline, point_in_quad, distance_to_quad
    public :: projected_axis, projected_plane, projected_ring
    public :: pack_affine

contains

    ! Nächster Wert auf dem Raster step; step <= 0 oder kein endlicher Wert lässt den Wert stehen.
    pure function snap_value(value, step) result(snapped)
        real(c_float), intent(in) :: value, step
        real(c_float) :: snapped

        snapped = value
        if (.not. ieee_is_finite(value)) return
        if (.not. ieee_is_finite(step)) return
        if (step <= 0.0_c_float) return
        snapped = anint(value / step) * step
    end function snap_value

    ! Faktor, dessen Änderung gegenüber 1 auf dem Raster liegt (1,1 bei step 0,1: 1,1 1,2 …).
    pure function snap_factor(factor, step) result(snapped)
        real(c_float), intent(in) :: factor, step
        real(c_float) :: snapped

        snapped = factor
        if (.not. ieee_is_finite(factor)) return
        if (step <= 0.0_c_float) return
        snapped = 1.0_c_float + snap_value(factor - 1.0_c_float, step)
    end function snap_factor

    ! Winkel im Bogenmaß auf ein Raster in Grad; gerastet wird in Grad, damit ein Vielfaches der Schrittweite auch als
    ! Gradzahl sauber dasteht (90 statt 90,00001).
    pure function snap_angle(angle, step_degrees) result(snapped)
        real(c_float), intent(in) :: angle, step_degrees
        real(c_float) :: snapped

        snapped = angle
        if (.not. ieee_is_finite(angle)) return
        if (step_degrees <= 0.0_c_float) return
        snapped = snap_value(angle * 180.0_c_float / GIZMO_PI, step_degrees) * GIZMO_PI / 180.0_c_float
    end function snap_angle

    ! Ein Versatz, je Achse des Rahmens (Spalten von axes, Einheitsvektoren) auf dem Raster.
    pure function snap_frame_uniform(delta, axes, step) result(snapped)
        real(c_float), intent(in) :: delta(3), axes(3, 3), step
        real(c_float) :: snapped(3)

        snapped = snap_frame_axes(delta, axes, [step, step, step])
    end function snap_frame_uniform

    pure function snap_frame_axes(delta, axes, step) result(snapped)
        real(c_float), intent(in) :: delta(3), axes(3, 3), step(3)
        real(c_float) :: snapped(3), local(3)
        integer :: i

        snapped = delta
        if (all(step <= 0.0_c_float)) return
        local = matmul(transpose(axes), delta)
        do i = 1, 3
            local(i) = snap_value(local(i), step(i))
        end do
        snapped = matmul(axes, local)
    end function snap_frame_axes

    ! Führt einen rohen Winkel (atan2, -pi bis pi) so fort, dass er dem vorigen am nächsten liegt: Ein Zug über
    ! mehrere Umdrehungen zählt weiter (0, 2pi, 4pi …).
    pure function continue_angle(previous, raw) result(angle)
        real(c_float), intent(in) :: previous, raw
        real(c_float) :: angle

        angle = raw
        if (.not. ieee_is_finite(previous)) return
        if (.not. ieee_is_finite(raw)) return
        angle = raw + 2.0_c_float * GIZMO_PI * anint((previous - raw) / (2.0_c_float * GIZMO_PI))
    end function continue_angle

    ! Schnitt eines Strahls mit einer Ebene. ok falsch, wenn der Strahl die Ebene streift (Betrag des Kosinus unter
    ! GIZMO_GLANCING), hinter dem Ursprung liegt oder die Richtung keine Länge hat. point ist der Schnittpunkt.
    pure subroutine ray_plane(origin, direction, plane_origin, plane_normal, point, ok)
        real(c_float), intent(in) :: origin(3), direction(3), plane_origin(3), plane_normal(3)
        real(c_float), intent(out) :: point(3)
        logical, intent(out) :: ok

        real(c_float) :: length, normal_length, denominator, distance

        point = 0.0_c_float
        ok = .false.
        length = norm2(direction)
        normal_length = norm2(plane_normal)
        if (length < 1.0e-9_c_float) return
        if (normal_length < 1.0e-9_c_float) return
        denominator = dot_product(direction / length, plane_normal / normal_length)
        if (abs(denominator) < GIZMO_GLANCING) return
        distance = dot_product(plane_origin - origin, plane_normal / normal_length) / denominator
        if (distance < 0.0_c_float) return
        point = origin + direction * (distance / length)
        ok = .true.
    end subroutine ray_plane

    ! Nächster Punkt einer Achsengeraden zum Strahl (zwei windschiefe Geraden). ok falsch, wenn beide fast parallel
    ! sind; dann ist der Punkt nicht bestimmt. axis_direction braucht keine Länge 1, point liegt auf der Achse.
    pure subroutine closest_on_axis(ray_origin, ray_direction, axis_origin, axis_direction, point, ok)
        real(c_float), intent(in) :: ray_origin(3), ray_direction(3), axis_origin(3), axis_direction(3)
        real(c_float), intent(out) :: point(3)
        logical, intent(out) :: ok

        real(c_float) :: ray_length, axis_length, cosine, w0(3), d, e, denominator, along

        point = axis_origin
        ok = .false.
        ray_length = norm2(ray_direction)
        axis_length = norm2(axis_direction)
        if (ray_length < 1.0e-9_c_float) return
        if (axis_length < 1.0e-9_c_float) return
        w0 = ray_origin - axis_origin
        cosine = dot_product(ray_direction / ray_length, axis_direction / axis_length)
        d = dot_product(ray_direction / ray_length, w0)
        e = dot_product(axis_direction / axis_length, w0)
        denominator = 1.0_c_float - cosine * cosine
        if (denominator < 1.0e-6_c_float) return
        along = (e - cosine * d) / denominator
        point = axis_origin + (axis_direction / axis_length) * along
        ok = .true.
    end subroutine closest_on_axis

    ! Lage eines Punkts entlang einer Achse gegenüber einem Anfangspunkt.
    pure function axis_position(point, start_point, axis_direction) result(distance)
        real(c_float), intent(in) :: point(3), start_point(3), axis_direction(3)
        real(c_float) :: distance

        real(c_float) :: unit(3)

        unit = normalize(axis_direction)
        distance = dot_product(point - start_point, unit)
    end function axis_position

    ! Drehwinkel im Bildraum um den projizierten Drehpunkt, mit dem Vorzeichen einer Rechtsdrehung um axis. Die
    ! Bildkoordinaten haben y nach unten; zeigt axis zum Betrachter (Skalarprodukt mit der Blickrichtung negativ),
    ! erscheint die Rechtsdrehung gegen den Uhrzeigersinn, also mit negativem Kreuzprodukt. ok falsch, wenn ein
    ! Zeigervektor keine Länge hat.
    pure function screen_rotation_angle(pivot, from, to, axis, forward) result(angle)
        real(c_float), intent(in) :: pivot(2), from(2), to(2), axis(3), forward(3)
        real(c_float) :: angle

        real(c_float) :: a(2), b(2), turn

        a = from - pivot
        b = to - pivot
        angle = 0.0_c_float
        if (norm2(a) < 1.0e-6_c_float) return
        if (norm2(b) < 1.0e-6_c_float) return
        turn = atan2(a(1) * b(2) - a(2) * b(1), dot_product(a, b))
        if (dot_product(axis, forward) < 0.0_c_float) turn = -turn
        angle = turn
    end function screen_rotation_angle

    ! Die drei Achsen einer Drehung (Spalten der Drehmatrix, ohne Größe): Einheit von x, y, z im Raum der Entity.
    pure function frame_from_rotation(rotation) result(axes)
        real(c_float), intent(in) :: rotation(3)
        real(c_float) :: axes(3, 3)

        real(c_float) :: matrix(4, 4)

        matrix = compose([0.0_c_float, 0.0_c_float, 0.0_c_float], rotation, &
                         [1.0_c_float, 1.0_c_float, 1.0_c_float])
        axes = matrix(1:3, 1:3)
    end function frame_from_rotation

    ! Drehung um die Achse durch den Drehpunkt.
    pure function rotation_about(pivot, axis, angle) result(matrix)
        real(c_float), intent(in) :: pivot(3), axis(3), angle
        real(c_float) :: matrix(4, 4)

        matrix = matmul(translation(pivot), matmul(rotation_axis(axis, angle), translation(-pivot)))
    end function rotation_about

    ! Skalierung um den Faktor entlang einer Achse durch den Drehpunkt (nur diese Richtung).
    pure function scale_about(pivot, axis, factor) result(matrix)
        real(c_float), intent(in) :: pivot(3), axis(3), factor
        real(c_float) :: matrix(4, 4)

        real(c_float) :: unit(3), stretch(3, 3)
        integer :: i, j

        unit = normalize(axis)
        stretch = 0.0_c_float
        do i = 1, 3
            do j = 1, 3
                stretch(i, j) = (factor - 1.0_c_float) * unit(i) * unit(j)
            end do
            stretch(i, i) = stretch(i, i) + 1.0_c_float
        end do
        matrix = translation(pivot)
        matrix(1:3, 1:3) = matmul(matrix(1:3, 1:3), stretch)
        matrix = matmul(matrix, translation(-pivot))
    end function scale_about

    ! Gleichmäßige Skalierung um den Drehpunkt.
    pure function uniform_scale_about(pivot, factor) result(matrix)
        real(c_float), intent(in) :: pivot(3), factor
        real(c_float) :: matrix(4, 4)

        matrix = matmul(translation(pivot), &
                        matmul(scaling([factor, factor, factor]), translation(-pivot)))
    end function uniform_scale_about

    ! Die lokale Lage einer Weltlage über eine Elternmatrix: local = inverse(reference) * world, zerlegt in Ort,
    ! Drehung (Bogenmaß, Reihenfolge der Entity) und Größe je Achse. ok falsch, wenn die Elternmatrix nicht
    ! umkehrbar ist; dann bleiben die Werte 0 und 1.
    pure subroutine world_to_local(reference, world, position, rotation, scale, ok)
        real(c_float), intent(in) :: reference(4, 4), world(4, 4)
        real(c_float), intent(out) :: position(3), rotation(3), scale(3)
        logical, intent(out) :: ok

        real(c_float) :: local(4, 4), determinant

        position = 0.0_c_float
        rotation = 0.0_c_float
        scale = 1.0_c_float
        determinant = dot_product(reference(1:3, 1), cross(reference(1:3, 2), reference(1:3, 3)))
        ok = abs(determinant) >= GIZMO_DETERMINANT_FLOOR
        if (.not. ok) return
        local = matmul(inverse_affine(reference), world)
        call decompose(local, position, rotation, scale)
    end subroutine world_to_local

    ! Die Weltlage aus einer lokalen Lage über eine Elternmatrix.
    pure function local_to_world(reference, position, rotation, scale) result(world)
        real(c_float), intent(in) :: reference(4, 4), position(3), rotation(3), scale(3)
        real(c_float) :: world(4, 4)

        world = matmul(reference, compose(position, rotation, scale))
    end function local_to_world

    ! Länge in der Welt, die size_pixels Bildpunkte einnimmt: Der Griff ist in Bildpunkten konstant groß. distance ist
    ! die Tiefe des Drehpunkts, fov_y der senkrechte Öffnungswinkel, rect_height die Höhe des Rechtecks in Einheiten
    ! der Zeichenfläche, window_pixels die Höhe des Ziels in Bildpunkten.
    pure function world_size_for_pixels(distance, fov_y, rect_height, size_pixels, window_pixels) result(world)
        real(c_float), intent(in) :: distance, fov_y, rect_height, size_pixels, window_pixels
        real(c_float) :: world

        world = 0.0_c_float
        if (rect_height <= 0.0_c_float) return
        if (window_pixels <= 0.0_c_float) return
        world = 2.0_c_float * max(distance, 1.0e-4_c_float) * tan(0.5_c_float * fov_y) &
                * size_pixels * 720.0_c_float / (rect_height * window_pixels)
    end function world_size_for_pixels

    ! Weltpunkt in normierten Bildkoordinaten des Rechtecks (0 links/oben, 1 rechts/unten); ok falsch hinter der
    ! Kamera.
    pure subroutine project_point(view_projection, point, x, y, ok)
        real(c_float), intent(in) :: view_projection(4, 4), point(3)
        real(c_float), intent(out) :: x, y
        logical, intent(out) :: ok

        real(c_float) :: clip(4)

        clip = matmul(view_projection, [point, 1.0_c_float])
        ok = clip(4) > 1.0e-5_c_float
        if (view_projection(4, 4) == 1.0_c_float .and. all(view_projection(4, 1:3) == 0.0_c_float)) &
            ok = ok .and. clip(3) >= 0.0_c_float .and. clip(3) <= 1.0_c_float
        x = 0.0_c_float
        y = 0.0_c_float
        if (.not. ok) return
        x = 0.5_c_float + 0.5_c_float * clip(1) / clip(4)
        y = 0.5_c_float - 0.5_c_float * clip(2) / clip(4)
    end subroutine project_point

    ! Abstand eines Punkts zur Strecke in der Ebene.
    pure function distance_to_segment(px, py, x0, y0, x1, y1) result(distance)
        real(c_float), intent(in) :: px, py, x0, y0, x1, y1
        real(c_float) :: distance

        real(c_float) :: dx, dy, length_squared, t, qx, qy

        dx = x1 - x0
        dy = y1 - y0
        length_squared = dx * dx + dy * dy
        if (length_squared < 1.0e-12_c_float) then
            distance = norm2([px - x0, py - y0])
            return
        end if
        t = ((px - x0) * dx + (py - y0) * dy) / length_squared
        t = min(max(t, 0.0_c_float), 1.0_c_float)
        qx = x0 + t * dx
        qy = y0 + t * dy
        distance = norm2([px - qx, py - qy])
    end function distance_to_segment

    ! Kleinster Abstand eines Punkts zu einer Folge von Strecken (Ring im Bild).
    pure function distance_to_polyline(points, count, px, py) result(distance)
        integer, intent(in) :: count
        real(c_float), intent(in) :: points(2, count), px, py
        real(c_float) :: distance

        integer :: i, next

        distance = huge(distance)
        if (count < 2) return
        do i = 1, count
            next = i + 1
            if (next > count) next = 1
            distance = min(distance, distance_to_segment(px, py, points(1, i), points(2, i), &
                                                         points(1, next), points(2, next)))
        end do
    end function distance_to_polyline

    ! Ob ein Punkt in einem konvexen Viereck liegt (Ecken in Umlaufrichtung, beide Umläufe erlaubt).
    pure function point_in_quad(px, py, corners) result(inside)
        real(c_float), intent(in) :: px, py, corners(2, 4)
        logical :: inside

        real(c_float) :: side(4)
        integer :: i, next
        logical :: positive, negative

        inside = .true.
        positive = .false.
        negative = .false.
        do i = 1, 4
            next = i + 1
            if (next > 4) next = 1
            side(i) = (corners(1, next) - corners(1, i)) * (py - corners(2, i)) &
                      - (corners(2, next) - corners(2, i)) * (px - corners(1, i))
            if (side(i) > 1.0e-6_c_float) positive = .true.
            if (side(i) < -1.0e-6_c_float) negative = .true.
        end do
        if (positive .and. negative) inside = .false.
    end function point_in_quad

    ! Abstand eines Punkts zu einem konvexen Viereck: 0 im Inneren, sonst der Abstand zur nächsten Kante.
    pure function distance_to_quad(px, py, corners) result(distance)
        real(c_float), intent(in) :: px, py, corners(2, 4)
        real(c_float) :: distance

        integer :: i, next

        if (point_in_quad(px, py, corners)) then
            distance = 0.0_c_float
            return
        end if
        distance = huge(distance)
        do i = 1, 4
            next = i + 1
            if (next > 4) next = 1
            distance = min(distance, distance_to_segment(px, py, corners(1, i), corners(2, i), &
                                                         corners(1, next), corners(2, next)))
        end do
    end function distance_to_quad

    ! Die affine 4x4-Matrix aus zwölf Zahlen der Skripte: drei Spalten (x, y, z) und der Ort, wie die Matrix in
    ! scene_nodes.fnl; die letzte Zeile ist 0 0 0 1.
    pure function pack_affine(values) result(matrix)
        real(c_float), intent(in) :: values(12)
        real(c_float) :: matrix(4, 4)

        integer :: column

        matrix = 0.0_c_float
        do column = 1, 3
            matrix(1:3, column) = values(3 * (column - 1) + 1:3 * column)
        end do
        matrix(1:3, 4) = values(10:12)
        matrix(4, 4) = 1.0_c_float
    end function pack_affine

    ! Eine Achse des Griffs im Bild: von und nach in Einheiten der Zeichenfläche. ok falsch, wenn ein Ende hinter der
    ! Kamera liegt.
    pure subroutine projected_axis(view_projection, rect, pivot, axis, length, from, to, ok)
        real(c_float), intent(in) :: view_projection(4, 4), rect(4), pivot(3), axis(3), length
        real(c_float), intent(out) :: from(2), to(2)
        logical, intent(out) :: ok

        real(c_float) :: x, y
        logical :: first_ok, last_ok

        from = 0.0_c_float
        to = 0.0_c_float
        call project_point(view_projection, pivot, x, y, first_ok)
        call to_canvas(rect, x, y, from)
        call project_point(view_projection, pivot + normalize(axis) * length, x, y, last_ok)
        call to_canvas(rect, x, y, to)
        ok = first_ok .and. last_ok
    end subroutine projected_axis

    ! Eine Ebenenfläche des Griffs im Bild: ein Quadrat im Abstand offset von der Mitte, size breit, in den beiden
    ! Achsen u und v. Ecken in Umlaufrichtung; ok falsch, wenn eine Ecke hinter der Kamera liegt.
    pure subroutine projected_plane(view_projection, rect, pivot, u, v, offset, size, corners, ok)
        real(c_float), intent(in) :: view_projection(4, 4), rect(4), pivot(3), u(3), v(3), offset, size
        real(c_float), intent(out) :: corners(2, 4)
        logical, intent(out) :: ok

        real(c_float) :: points(3, 4), x, y
        integer :: corner
        logical :: corner_ok

        corners = 0.0_c_float
        points(:, 1) = pivot + u * offset + v * offset
        points(:, 2) = pivot + u * (offset + size) + v * offset
        points(:, 3) = pivot + u * (offset + size) + v * (offset + size)
        points(:, 4) = pivot + u * offset + v * (offset + size)
        ok = .true.
        do corner = 1, 4
            call project_point(view_projection, points(:, corner), x, y, corner_ok)
            if (.not. corner_ok) ok = .false.
            call to_canvas(rect, x, y, corners(:, corner))
        end do
    end subroutine projected_plane

    ! Ein Ring des Griffs im Bild: count Punkte auf dem Kreis um die Mitte mit Radius in der Ebene von u und v.
    pure subroutine projected_ring(view_projection, rect, pivot, u, v, radius, points, ok)
        real(c_float), intent(in) :: view_projection(4, 4), rect(4), pivot(3), u(3), v(3), radius
        real(c_float), intent(out) :: points(2, GIZMO_RING_SEGMENTS)
        logical, intent(out) :: ok

        real(c_float) :: angle, x, y, point(3)
        integer :: index
        logical :: point_ok

        points = 0.0_c_float
        ok = .true.
        do index = 1, GIZMO_RING_SEGMENTS
            angle = 2.0_c_float * GIZMO_PI * real(index - 1, c_float) / real(GIZMO_RING_SEGMENTS, c_float)
            point = pivot + (u * cos(angle) + v * sin(angle)) * radius
            call project_point(view_projection, point, x, y, point_ok)
            if (.not. point_ok) ok = .false.
            call to_canvas(rect, x, y, points(:, index))
        end do
    end subroutine projected_ring

    ! Normierte Bildkoordinaten in Einheiten der Zeichenfläche: das Rechteck füllt rect.
    pure subroutine to_canvas(rect, x, y, canvas)
        real(c_float), intent(in) :: rect(4), x, y
        real(c_float), intent(out) :: canvas(2)

        canvas(1) = rect(1) + x * rect(3)
        canvas(2) = rect(2) + y * rect(4)
    end subroutine to_canvas

end module gizmo_math
