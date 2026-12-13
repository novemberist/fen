! Zeichnen der Griffe: Jeder Teil (Mitte, Achsen mit Spitzen, Ebenenquadrate, Ringe) wird in den Bildraum des
! Ansichtsfensters projiziert und als Formen der Zeichenliste gezeichnet — Strecken mit Breite und glatter Kante,
! Dreiecke für Spitzen, Rechtecke für die Mitte. Die Größe ist in Bildpunkten konstant, der Griff liegt über der Szene
! und über den Umrissen der Auswahl, unter den Fenstern der Oberfläche. Der Zustand (Hover, gezogen) färbt die Teile; es
! entsteht keine Zeichnung, solange der Griff unsichtbar ist, und jedes Bild bleibt dann gleich.
module engine_gizmo
    use, intrinsic :: iso_c_binding, only: c_float
    use :: engine_world, only: canvas_width, hud, ui_scale, ui_units, view_camera, viewport_active, viewport_rect, collecting_viewport
    use :: engine_world, only: window_pixels
    use :: engine_highlight, only: canvas_rect_units
    use :: renderer, only: camera_matrix, camera_view
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: math3d, only: cross, normalize
    use :: gizmo_math, only: GIZMO_NONE, GIZMO_CENTER, GIZMO_X, GIZMO_Y, GIZMO_Z, GIZMO_PLANE_YZ, GIZMO_PLANE_XZ, &
        GIZMO_PLANE_XY, GIZMO_RING_SEGMENTS, project_point, projected_axis, projected_plane, projected_ring, &
        world_size_for_pixels
    use :: api_gizmo, only: GIZMO_ROTATE, GIZMO_SCALE, GIZMO_TRANSLATE, GIZMO_LAYER, GIZMO_ORDER, gizmo_axes, &
        gizmo_drag_part, gizmo_dragging, gizmo_hover_part, gizmo_mode, gizmo_pivot, gizmo_size_pixels, gizmo_visible
    use :: ui_shapes, only: ui_pen
    implicit none
    private
    public :: draw_gizmos

    ! Breite der Linien in Bildpunkten (hervorgehoben etwas breiter) und Kantenlänge der Mitte.
    real(c_float), parameter :: LINE_PIXELS = 3.0_c_float
    real(c_float), parameter :: HOVER_LINE_PIXELS = 4.5_c_float
    real(c_float), parameter :: CENTER_PIXELS = 12.0_c_float
    ! Anteil der Armlänge für Spitze und Ebenenquadrat.
    real(c_float), parameter :: ARROW_LENGTH = 0.18_c_float
    real(c_float), parameter :: ARROW_WIDTH = 0.07_c_float
    real(c_float), parameter :: PLANE_OFFSET = 0.35_c_float
    real(c_float), parameter :: PLANE_SIZE = 0.30_c_float
    ! Farben der Teile (linear) und die Farbe des Teils unter dem Zeiger.
    real(c_float), parameter :: COLOR_X(4) = [0.85_c_float, 0.20_c_float, 0.20_c_float, 1.0_c_float]
    real(c_float), parameter :: COLOR_Y(4) = [0.25_c_float, 0.75_c_float, 0.25_c_float, 1.0_c_float]
    real(c_float), parameter :: COLOR_Z(4) = [0.25_c_float, 0.45_c_float, 0.95_c_float, 1.0_c_float]
    real(c_float), parameter :: COLOR_CENTER(4) = [0.85_c_float, 0.85_c_float, 0.85_c_float, 1.0_c_float]
    real(c_float), parameter :: COLOR_HOVER(4) = [1.0_c_float, 0.85_c_float, 0.15_c_float, 1.0_c_float]
    real(c_float), parameter :: PLANE_ALPHA = 0.35_c_float
    real(c_float), parameter :: HOVER_PLANE_ALPHA = 0.60_c_float

    integer, save :: drawing(4) = -1
    ! Höhe des Fensters der 3D-Ansicht in Bildpunkten für das laufende Bild (das Hauptfenster: window_pixels).
    real(c_float), save :: view_pixels = 720.0_c_float

contains

    ! Je Bild nach dem Zusammenstellen der Szene (wie die Auswahlumrisse). aspect ist das Seitenverhältnis des Bildes.
    subroutine draw_gizmos(aspect)
        real(c_float), intent(in) :: aspect

        real(c_float) :: rect(4), view_projection(4, 4), unit_scale, length, depth, forward(3)
        type(camera_view) :: cam
        integer :: section, part, hover

        if (collecting_viewport > 1) then
            if (.not. viewport_active(collecting_viewport)) then
                call drop_drawing()
                return
            end if
        end if
        if (.not. gizmo_visible) then
            call drop_drawing()
            return
        end if
        call ensure_drawing(section)
        if (section == 0) return
        view_pixels = window_pixels
        rect = canvas_rect()
        cam = view_camera
        view_projection = camera_matrix(cam, aspect)
        forward = normalize(cam%target - cam%eye)
        depth = dot_product(gizmo_pivot - cam%eye, forward)
        length = world_size_for_pixels(depth, cam%fov_y, rect(4), gizmo_size_pixels, view_pixels)
        if (cam%ortho) length = cam%ortho_height * gizmo_size_pixels * 720.0_c_float / (rect(4) * view_pixels)
        unit_scale = 1.0_c_float
        if (ui_units == 1) unit_scale = (max(view_pixels, 1.0_c_float) / max(ui_scale, 1.0e-3_c_float)) / CANVAS_HEIGHT
        if (ui_units == 2) unit_scale = max(view_pixels, 1.0_c_float) / CANVAS_HEIGHT
        if (gizmo_dragging) then
            hover = gizmo_drag_part
        else
            hover = gizmo_hover_part
        end if
        call hud%boxes%begin_drawing(section)
        ! Erst alles außer dem Teil unter dem Zeiger, dann dieser zuletzt und in seiner Farbe.
        do part = 1, 7
            if (part == hover) cycle
            call draw_part(section, part, .false., view_projection, rect, unit_scale, length, forward)
        end do
        if (hover /= GIZMO_NONE) then
            call draw_part(section, hover, .true., view_projection, rect, unit_scale, length, forward)
        end if
        call hud%boxes%end_drawing(section)
    end subroutine draw_gizmos

    ! Zeichnet einen Teil, wenn er zur Art des Griffs gehört.
    subroutine draw_part(section, part, emphasized, view_projection, rect, unit_scale, length, forward)
        integer, intent(in) :: section, part
        logical, intent(in) :: emphasized
        real(c_float), intent(in) :: view_projection(4, 4), rect(4), unit_scale, length, forward(3)

        real(c_float) :: color(4), width, u(3), v(3), axis(3), corners(2, 4), from(2), to(2), ring(2, GIZMO_RING_SEGMENTS)
        real(c_float) :: tip(3), back(3), side(3), triangle(3, 3)
        logical :: ok

        color = part_color(part, emphasized)
        width = LINE_PIXELS
        if (emphasized) width = HOVER_LINE_PIXELS
        ! Ebenen gibt es nur beim Verschieben; beim Drehen und Skalieren sind nur Mitte und Achsen da.
        if (part >= GIZMO_PLANE_YZ .and. gizmo_mode /= GIZMO_TRANSLATE) return
        select case (gizmo_mode)
        case (GIZMO_TRANSLATE)
            if (part >= GIZMO_PLANE_YZ .and. part <= GIZMO_PLANE_XY) then
                call plane_axes(part, u, v)
                call projected_plane(view_projection, rect, gizmo_pivot, u, v, PLANE_OFFSET * length, &
                                     PLANE_SIZE * length, corners, ok)
                if (.not. ok) return
                color(4) = PLANE_ALPHA
                if (emphasized) color(4) = HOVER_PLANE_ALPHA
                call draw_quad(section, color, corners, rect, unit_scale)
                return
            end if
            if (part == GIZMO_CENTER) then
                call draw_center(section, color, view_projection, rect, unit_scale)
                return
            end if
            axis = gizmo_axes(:, part - GIZMO_X + 1)
            call draw_world_segment(section, color, width, view_projection, rect, unit_scale, gizmo_pivot, &
                                    gizmo_pivot + axis * length)
            tip = gizmo_pivot + axis * length
            back = tip - axis * (ARROW_LENGTH * length)
            side = cross(normalize(axis), forward)
            if (norm2(side) < 1.0e-6_c_float) then
                side = cross(normalize(axis), [0.0_c_float, 0.0_c_float, 1.0_c_float])
            end if
            if (norm2(side) > 1.0e-6_c_float) then
                side = normalize(side) * (ARROW_WIDTH * length)
                triangle(:, 1) = tip
                triangle(:, 2) = back + side
                triangle(:, 3) = back - side
                call draw_world_triangle(section, color, view_projection, rect, unit_scale, triangle)
            end if
        case (GIZMO_ROTATE)
            if (part == GIZMO_CENTER) then
                call draw_center(section, color, view_projection, rect, unit_scale)
                return
            end if
            call ring_axes(part - GIZMO_X + 1, u, v)
            call projected_ring(view_projection, rect, gizmo_pivot, u, v, length, ring, ok)
            if (.not. ok) return
            call draw_ring(section, color, width, ring, rect, unit_scale)
        case (GIZMO_SCALE)
            if (part == GIZMO_CENTER) then
                call draw_center(section, color, view_projection, rect, unit_scale)
                return
            end if
            axis = gizmo_axes(:, part - GIZMO_X + 1)
            call draw_world_segment(section, color, width, view_projection, rect, unit_scale, gizmo_pivot, &
                                    gizmo_pivot + axis * length)
            call project_point(view_projection, gizmo_pivot + axis * length, from(1), from(2), ok)
            if (.not. ok) return
            call to_canvas(rect, from(1), from(2), to)
            call draw_screen_square(section, color, to, CENTER_PIXELS, rect, unit_scale)
        end select
    end subroutine draw_part

    ! Farbe eines Teils (hervorgehoben die Farbe des Zeigers).
    pure function part_color(part, emphasized) result(color)
        integer, intent(in) :: part
        logical, intent(in) :: emphasized
        real(c_float) :: color(4)

        color = COLOR_CENTER
        select case (part)
        case (GIZMO_X)
            color = COLOR_X
        case (GIZMO_Y)
            color = COLOR_Y
        case (GIZMO_Z)
            color = COLOR_Z
        case (GIZMO_PLANE_YZ)
            color = COLOR_X
        case (GIZMO_PLANE_XZ)
            color = COLOR_Y
        case (GIZMO_PLANE_XY)
            color = COLOR_Z
        end select
        if (emphasized) color = COLOR_HOVER
    end function part_color

    subroutine plane_axes(part, u, v)
        integer, intent(in) :: part
        real(c_float), intent(out) :: u(3), v(3)

        select case (part)
        case (GIZMO_PLANE_YZ)
            u = gizmo_axes(:, 2)
            v = gizmo_axes(:, 3)
        case (GIZMO_PLANE_XZ)
            u = gizmo_axes(:, 1)
            v = gizmo_axes(:, 3)
        case default
            u = gizmo_axes(:, 1)
            v = gizmo_axes(:, 2)
        end select
    end subroutine plane_axes

    subroutine ring_axes(which, u, v)
        integer, intent(in) :: which
        real(c_float), intent(out) :: u(3), v(3)

        select case (which)
        case (1)
            u = gizmo_axes(:, 2)
            v = gizmo_axes(:, 3)
        case (2)
            u = gizmo_axes(:, 1)
            v = gizmo_axes(:, 3)
        case default
            u = gizmo_axes(:, 1)
            v = gizmo_axes(:, 2)
        end select
    end subroutine ring_axes

    ! Die Mitte als kleines, bildparalleles Quadrat.
    subroutine draw_center(section, color, view_projection, rect, unit_scale)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), view_projection(4, 4), rect(4), unit_scale

        real(c_float) :: point(2), x, y
        logical :: ok

        call project_point(view_projection, gizmo_pivot, x, y, ok)
        if (.not. ok) return
        call to_canvas(rect, x, y, point)
        call draw_screen_square(section, color, point, CENTER_PIXELS, rect, unit_scale)
    end subroutine draw_center

    ! Ein bildparalleles Quadrat um einen Punkt der Zeichenfläche.
    subroutine draw_screen_square(section, color, center, pixels, rect, unit_scale)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), center(2), pixels, rect(4), unit_scale

        real(c_float) :: size, x, y
        type(ui_pen) :: pen

        size = pixels * 720.0_c_float / max(view_pixels, 1.0_c_float)
        x = center(1) - 0.5_c_float * size
        y = center(2) - 0.5_c_float * size
        if (outside(x, y, rect)) return
        if (outside(x + size, y + size, rect)) return
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        call hud%boxes%drawing_rect(section, x * unit_scale, y * unit_scale, size * unit_scale, size * unit_scale)
    end subroutine draw_screen_square

    ! Eine Strecke zwischen zwei Weltpunkten.
    subroutine draw_world_segment(section, color, width_pixels, view_projection, rect, unit_scale, a, b)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), width_pixels, view_projection(4, 4), rect(4), unit_scale, a(3), b(3)

        real(c_float) :: from(2), to(2), width
        type(ui_pen) :: pen
        logical :: ok

        call projected_axis(view_projection, rect, a, b - a, norm2(b - a), from, to, ok)
        if (.not. ok) return
        if (outside(from(1), from(2), rect)) return
        if (outside(to(1), to(2), rect)) return
        width = width_pixels * 720.0_c_float / max(view_pixels, 1.0_c_float)
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        call hud%boxes%drawing_line(section, from(1) * unit_scale, from(2) * unit_scale, to(1) * unit_scale, &
                                    to(2) * unit_scale, width * unit_scale)
    end subroutine draw_world_segment

    ! Ein Dreieck aus drei Weltpunkten (Spitze einer Achse).
    subroutine draw_world_triangle(section, color, view_projection, rect, unit_scale, points)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), view_projection(4, 4), rect(4), unit_scale, points(3, 3)

        real(c_float) :: corners(6), x, y
        type(ui_pen) :: pen
        integer :: corner
        logical :: ok

        do corner = 1, 3
            call project_point(view_projection, points(:, corner), x, y, ok)
            if (.not. ok) return
            call to_canvas(rect, x, y, corners(2 * corner - 1:2 * corner))
            if (outside(corners(2 * corner - 1), corners(2 * corner), rect)) return
        end do
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        call hud%boxes%drawing_triangle(section, corners * unit_scale)
    end subroutine draw_world_triangle

    ! Das projizierte Ebenenquadrat als zwei Dreiecke.
    subroutine draw_quad(section, color, corners, rect, unit_scale)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), corners(2, 4), rect(4), unit_scale

        type(ui_pen) :: pen

        if (any_outside(corners, rect)) return
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        call hud%boxes%drawing_triangle(section, [corners(1, 1), corners(2, 1), corners(1, 2), corners(2, 2), &
                                                  corners(1, 3), corners(2, 3)] * unit_scale)
        call hud%boxes%drawing_triangle(section, [corners(1, 1), corners(2, 1), corners(1, 3), corners(2, 3), &
                                                  corners(1, 4), corners(2, 4)] * unit_scale)
    end subroutine draw_quad

    ! Ein Ring als Folge von Strecken.
    subroutine draw_ring(section, color, width_pixels, points, rect, unit_scale)
        integer, intent(in) :: section
        real(c_float), intent(in) :: color(4), width_pixels, points(2, GIZMO_RING_SEGMENTS), rect(4), unit_scale

        real(c_float) :: width
        type(ui_pen) :: pen
        integer :: i, next

        width = width_pixels * 720.0_c_float / max(view_pixels, 1.0_c_float)
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        do i = 1, GIZMO_RING_SEGMENTS
            next = i + 1
            if (next > GIZMO_RING_SEGMENTS) next = 1
            if (outside(points(1, i), points(2, i), rect)) cycle
            if (outside(points(1, next), points(2, next), rect)) cycle
            call hud%boxes%drawing_line(section, points(1, i) * unit_scale, points(2, i) * unit_scale, &
                                        points(1, next) * unit_scale, points(2, next) * unit_scale, width * unit_scale)
        end do
    end subroutine draw_ring

    pure function any_outside(corners, rect) result(away)
        real(c_float), intent(in) :: corners(2, 4), rect(4)
        logical :: away
        integer :: i

        away = .false.
        do i = 1, 4
            if (outside(corners(1, i), corners(2, i), rect)) away = .true.
        end do
    end function any_outside

    pure function outside(x, y, rect) result(away)
        real(c_float), intent(in) :: x, y, rect(4)
        logical :: away

        away = .false.
        if (x < rect(1)) away = .true.
        if (x > rect(1) + rect(3)) away = .true.
        if (y < rect(2)) away = .true.
        if (y > rect(2) + rect(4)) away = .true.
    end function outside

    pure subroutine to_canvas(rect, x, y, canvas)
        real(c_float), intent(in) :: rect(4), x, y
        real(c_float), intent(out) :: canvas(2)

        canvas(1) = rect(1) + x * rect(3)
        canvas(2) = rect(2) + y * rect(4)
    end subroutine to_canvas

    function canvas_rect() result(rect)
        real(c_float) :: rect(4)

        rect = [0.0_c_float, 0.0_c_float, max(canvas_width, 1.0_c_float), CANVAS_HEIGHT]
        if (viewport_active(1)) then
            if (viewport_rect(3, 1) > 0.0_c_float .and. viewport_rect(4, 1) > 0.0_c_float) rect = viewport_rect(:, 1)
        end if
    end function canvas_rect

    ! Legt die Zeichnung beim ersten sichtbaren Griff an (und nach einem Weltleeren neu).
    subroutine ensure_drawing(section)
        integer, intent(out) :: section

        section = 0
        if (drawing(collecting_viewport) >= 0) section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        if (section == 0) then
            drawing(collecting_viewport) = hud%boxes%create_drawing(GIZMO_LAYER, GIZMO_ORDER)
            if (drawing(collecting_viewport) < 0) return
            section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        end if
        if (section > 0) call hud%boxes%set_drawing_visible(section, .true.)
        if (section > 0) call place_drawing(section)
    end subroutine ensure_drawing

    ! Zeigt ein Kasten das Bild dieses Rechtecks (gelöstes Szenenfenster), gehört der Griff über dieses Bild und an die
    ! Stelle des Kastens in der Reihenfolge der Oberfläche; ohne ihn bleibt es bei Ebene 4, Reihenfolge 1 (jedes Bild
    ! ohne gelöstes Fenster ist Byte für Byte das alte).
    subroutine place_drawing(section)
        integer, intent(in) :: section

        integer :: layer, order
        logical :: found

        call hud%boxes%viewport_layer(collecting_viewport, canvas_rect_units(canvas_rect()), layer, order, found)
        if (found) then
            call hud%boxes%set_drawing_layer(section, layer, order + 1)
        else
            call hud%boxes%set_drawing_layer(section, GIZMO_LAYER, GIZMO_ORDER)
        end if
    end subroutine place_drawing

    ! Nimmt die Zeichnung bei unsichtbarem Griff ganz aus der Liste, damit das Bild Byte für Byte das alte bleibt.
    subroutine drop_drawing()
        integer :: section

        if (drawing(collecting_viewport) < 0) return
        section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        if (section > 0) call hud%boxes%remove_drawing(drawing(collecting_viewport))
        drawing(collecting_viewport) = -1
    end subroutine drop_drawing

end module engine_gizmo
