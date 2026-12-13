! Skript-API der Griffe und des Ziehens: ein Griff am Ansichtsfenster (Mitte, Achsen, Ebenen oder Ringe), sein
! Treffertest im Bildraum, der Zug mit Raster in Welt oder lokal und die Umrechnung der neuen Weltlage in die lokale
! Lage über die Eltern (für die Befehle des Dokumentmodells). Der Zug setzt die Laufzeit über den schnellen Weg
! (set_transform, angehängte Entities über ihre lokale Lage); Karten, Körper und Detailstufen folgen am Ende über
! scenes.follow. Ohne sichtbaren Griff entsteht keine Zeichnung und kein Bild ändert sich.
module api_gizmo
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_int32_t, c_loc, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: engine_world, only: hud, mouse_values, scene_entities, viewport_active, viewport_camera, viewport_rect, &
        collecting_viewport, window_pixels
    use :: engine_highlight, only: canvas_rect_units
    use :: renderer, only: camera_matrix, camera_view
    use :: math3d, only: cross, decompose, identity, inverse_affine, normalize, hinted_axes
    use :: pick_geometry, only: view_ray_direction, view_ray_ortho, viewport_at
    use :: gizmo_math, only: GIZMO_NONE, GIZMO_CENTER, GIZMO_X, GIZMO_PLANE_YZ, GIZMO_PLANE_XZ, GIZMO_PLANE_XY, &
        GIZMO_GLANCING, GIZMO_PI, GIZMO_RING_SEGMENTS, axis_position, closest_on_axis, continue_angle, &
        distance_to_polyline, distance_to_quad, distance_to_segment, pack_affine, projected_axis, projected_plane, &
        projected_ring, project_point, ray_plane, rotation_about, scale_about, screen_rotation_angle, snap_angle, &
        snap_factor, snap_frame, snap_value, uniform_scale_about, world_size_for_pixels, world_to_local
    use :: api_pick, only: pick_camera_of
    use :: ui_pointer_data, only: UI_MOUSE_MASK
    implicit none
    private
    public :: api_gizmo_show, api_gizmo_visible, api_gizmo_set_mode, api_gizmo_mode, api_gizmo_set_space, &
        api_gizmo_set_pivot, api_gizmo_set_axes, api_gizmo_set_size, api_gizmo_set_snap, api_gizmo_clear_targets, &
        api_gizmo_add_target, api_gizmo_target_count, api_gizmo_hover, api_gizmo_hit, api_gizmo_dragging, &
        api_gizmo_drag_part, api_gizmo_begin, api_gizmo_move, api_gizmo_end, api_gizmo_cancel, api_gizmo_locals, &
        api_gizmo_changed, api_gizmo_set_viewport_element
    public :: api_gizmo_set_move_grid
    public :: gizmo_step, gizmo_axes, gizmo_drag_part, gizmo_dragging, gizmo_hover_part, gizmo_mode, gizmo_pivot, &
        gizmo_size_pixels, gizmo_space, gizmo_visible

    ! So viele Entities trägt ein Griff (dieselbe Grenze wie die Auswahl).
    integer, parameter, public :: MAX_GIZMO_TARGETS = 64
    ! Ebene und Reihenfolge der Griffzeichnung (über der Szene und den Auswahlumrissen, unter den Fenstern). Zeigt ein
    ! Kasten das Bild des Rechtecks, gilt dessen Stelle (engine_gizmo, viewport_layer).
    integer, parameter, public :: GIZMO_LAYER = 4, GIZMO_ORDER = 1
    ! Arten: verschieben, drehen, skalieren; Räume: Welt, lokal.
    integer, parameter, public :: GIZMO_TRANSLATE = 0, GIZMO_ROTATE = 1, GIZMO_SCALE = 2
    integer, parameter, public :: GIZMO_WORLD = 0, GIZMO_LOCAL = 1
    ! Vorgaben für Größe (Bildpunkte) und Raster (Meter, Grad, Faktor).
    real(c_float), parameter :: DEFAULT_SIZE = 96.0_c_float
    real(c_float), parameter :: DEFAULT_MOVE_STEP = 0.5_c_float
    real(c_float), parameter :: DEFAULT_ANGLE_STEP = 15.0_c_float
    real(c_float), parameter :: DEFAULT_SCALE_STEP = 0.1_c_float
    ! Treffertoleranz und Halbmesser der Mitte in Bildpunkten.
    real(c_float), parameter :: HIT_PIXELS = 8.0_c_float
    real(c_float), parameter :: CENTER_PIXELS = 10.0_c_float
    ! Ebenenquadrat: Abstand der inneren Ecke und Kantenlänge, als Anteil der Armlänge.
    real(c_float), parameter :: PLANE_OFFSET = 0.35_c_float
    real(c_float), parameter :: PLANE_SIZE = 0.30_c_float
    ! Kleinster und größter Skalierungsfaktor eines Zugs.
    real(c_float), parameter :: MIN_SCALE_FACTOR = 0.01_c_float
    real(c_float), parameter :: MAX_SCALE_FACTOR = 100.0_c_float
    ! Ab dieser Änderung einer lokalen Zahl gilt ein Ziel als geändert (Befehle des Dokuments).
    real(c_float), parameter :: CHANGE_EPSILON = 1.0e-6_c_float

    ! Zustand des Griffs.
    logical, save :: gizmo_visible = .false.
    integer, save :: gizmo_mode = GIZMO_TRANSLATE, gizmo_space = GIZMO_WORLD
    real(c_float), save :: gizmo_pivot(3) = 0.0_c_float
    real(c_float), save :: gizmo_axes(3, 3) = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, &
        0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float], [3, 3])
    real(c_float), save :: gizmo_size_pixels = DEFAULT_SIZE
    logical, save :: gizmo_snap = .false.
    real(c_float), save :: gizmo_snap_move(3) = DEFAULT_MOVE_STEP, gizmo_snap_angle = DEFAULT_ANGLE_STEP, &
        gizmo_snap_scale = DEFAULT_SCALE_STEP
    integer, save :: gizmo_viewport_element = 0
    integer, save :: gizmo_hover_part = GIZMO_NONE, gizmo_drag_part = GIZMO_NONE
    logical, save :: gizmo_dragging = .false.
    ! Platz des Rechtecks, in dem der Zug begann (0: keins); der Zug rechnet weiter mit dessen Kamera, auch
    ! wenn der Zeiger in ein anderes Rechteck wandert.
    integer, save :: drag_place = 0
    ! Ziele: Kennung, Platz, Bezugsmatrix (Eltern), Anfangslage in der Welt.
    integer, save :: target_count = 0
    integer(c_int32_t), save :: target_entity(MAX_GIZMO_TARGETS) = -1
    integer, save :: target_slot(MAX_GIZMO_TARGETS) = -1
    real(c_float), save :: target_reference(4, 4, MAX_GIZMO_TARGETS) = 0.0_c_float
    real(c_float), save :: target_start(4, 4, MAX_GIZMO_TARGETS) = 0.0_c_float
    ! Stand zu Beginn des Zugs.
    real(c_float), save :: start_pointer(2) = 0.0_c_float, start_point(3) = 0.0_c_float
    real(c_float), save :: start_distance = 1.0_c_float
    real(c_float), save :: last_angle = 0.0_c_float
    real(c_float), save :: drag_axis(3) = 0.0_c_float
    logical, save :: rotate_screen = .false.
    ! Ergebnisse für die Skripte: je Ziel neun Zahlen (Ort, Drehung in Grad, Größe) und ein Änderungsbit.
    real(c_float), target, save :: gizmo_local_values(9, MAX_GIZMO_TARGETS) = 0.0_c_float
    real(c_float), save :: gizmo_local_before(9, MAX_GIZMO_TARGETS) = 0.0_c_float
    integer(c_int32_t), target, save :: gizmo_changed_flags(MAX_GIZMO_TARGETS) = 0
    ! Arbeitsfeld der neuen Weltlagen eines Zugs.
    real(c_float), save :: moved_world(4, 4, MAX_GIZMO_TARGETS) = 0.0_c_float

contains

    ! --- Einrichtung ---------------------------------------------------------------------------------------------

    subroutine api_gizmo_show(value)
        logical(c_bool), intent(in) :: value

        gizmo_visible = value
        if (.not. gizmo_visible) then
            gizmo_hover_part = GIZMO_NONE
            gizmo_dragging = .false.
            gizmo_drag_part = GIZMO_NONE
        end if
    end subroutine api_gizmo_show

    function api_gizmo_visible() result(value)
        logical(c_bool) :: value

        value = gizmo_visible
    end function api_gizmo_visible

    subroutine api_gizmo_set_mode(mode)
        integer(c_int), intent(in) :: mode

        gizmo_mode = min(max(int(mode), GIZMO_TRANSLATE), GIZMO_SCALE)
    end subroutine api_gizmo_set_mode

    function api_gizmo_mode() result(mode)
        integer(c_int) :: mode

        mode = int(gizmo_mode, c_int)
    end function api_gizmo_mode

    subroutine api_gizmo_set_space(space)
        integer(c_int), intent(in) :: space

        gizmo_space = min(max(int(space), GIZMO_WORLD), GIZMO_LOCAL)
    end subroutine api_gizmo_set_space

    subroutine api_gizmo_set_pivot(x, y, z)
        real(c_float), intent(in) :: x, y, z

        if (.not. ieee_is_finite(x)) return
        if (.not. ieee_is_finite(y)) return
        if (.not. ieee_is_finite(z)) return
        gizmo_pivot = [x, y, z]
    end subroutine api_gizmo_set_pivot

    ! Drei Achsen (Einheitsvektoren) des Rahmens; jede wird normiert, eine ohne Länge wird zur Weltsache.
    subroutine api_gizmo_set_axes(ax, ay, az, bx, by, bz, cx, cy, cz)
        real(c_float), intent(in) :: ax, ay, az, bx, by, bz, cx, cy, cz

        real(c_float) :: values(3, 3)
        integer :: column

        values(:, 1) = [ax, ay, az]
        values(:, 2) = [bx, by, bz]
        values(:, 3) = [cx, cy, cz]
        do column = 1, 3
            if (norm2(values(:, column)) < 1.0e-6_c_float) values(:, column) = unit_axis(column)
            values(:, column) = normalize(values(:, column))
        end do
        gizmo_axes = values
    end subroutine api_gizmo_set_axes

    pure function unit_axis(column) result(axis)
        integer, intent(in) :: column
        real(c_float) :: axis(3)

        axis = 0.0_c_float
        axis(column) = 1.0_c_float
    end function unit_axis

    subroutine api_gizmo_set_size(pixels)
        real(c_float), intent(in) :: pixels

        if (.not. ieee_is_finite(pixels)) return
        gizmo_size_pixels = min(max(pixels, 8.0_c_float), 512.0_c_float)
    end subroutine api_gizmo_set_size

    subroutine api_gizmo_set_snap(enabled, move_step, angle_degrees, scale_step)
        logical(c_bool), intent(in) :: enabled
        real(c_float), intent(in) :: move_step, angle_degrees, scale_step

        gizmo_snap = enabled
        if (ieee_is_finite(move_step)) gizmo_snap_move = max(move_step, 0.0_c_float)
        if (ieee_is_finite(angle_degrees)) gizmo_snap_angle = max(angle_degrees, 0.0_c_float)
        if (ieee_is_finite(scale_step)) gizmo_snap_scale = max(scale_step, 0.0_c_float)
    end subroutine api_gizmo_set_snap

    ! Schrittweite je Griffachse für rechteckige Kacheln. set_snap setzt wieder alle drei gemeinsam.
    subroutine api_gizmo_set_move_grid(x, y, z)
        real(c_float), intent(in) :: x, y, z

        if (all(ieee_is_finite([x,y,z]))) gizmo_snap_move = max([x,y,z], 0.0_c_float)
    end subroutine api_gizmo_set_move_grid

    ! Welches Element der Oberfläche das Ansichtsfenster ist (0: keins). Kinder und andere Elemente unter dem Zeiger
    ! haben Vorrang vor dem Griff; das Rechteck selbst lässt ihn zu.
    subroutine api_gizmo_set_viewport_element(element)
        integer(c_int), intent(in) :: element

        gizmo_viewport_element = int(element)
    end subroutine api_gizmo_set_viewport_element

    ! --- Ziele ---------------------------------------------------------------------------------------------------

    subroutine api_gizmo_clear_targets()
        target_count = 0
        target_entity = -1
        target_slot = -1
        gizmo_dragging = .false.
        gizmo_drag_part = GIZMO_NONE
        gizmo_changed_flags = 0
    end subroutine api_gizmo_clear_targets

    ! Ein Ziel mit seiner Bezugsmatrix (Elternlage in der Welt, zwölf Zahlen wie scene_nodes.fnl). Wahr, wenn noch
    ! Platz ist.
    function api_gizmo_add_target(entity, m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12) result(added)
        integer(c_int), intent(in) :: entity
        real(c_float), intent(in) :: m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12
        logical(c_bool) :: added

        real(c_float) :: values(12)

        added = .false.
        if (target_count >= MAX_GIZMO_TARGETS) return
        target_count = target_count + 1
        target_entity(target_count) = int(entity, c_int32_t)
        target_slot(target_count) = -1
        values = [m1, m2, m3, m4, m5, m6, m7, m8, m9, m10, m11, m12]
        target_reference(:, :, target_count) = pack_affine(values)
        target_start(:, :, target_count) = identity()
        added = .true.
    end function api_gizmo_add_target

    function api_gizmo_target_count() result(count)
        integer(c_int) :: count

        count = int(target_count, c_int)
    end function api_gizmo_target_count

    ! --- Treffer und Zeiger --------------------------------------------------------------------------------------

    ! Der Teil unter dem Zeiger, ohne den Zeigerzustand der Oberfläche zu ändern (für Drehbücher und Abfragen).
    function api_gizmo_hit(x, y) result(part)
        real(c_float), intent(in) :: x, y
        integer(c_int) :: part
        integer :: found

        part = GIZMO_NONE
        if (.not. gizmo_visible) return
        call hit_parts(x, y, found)
        part = int(found, c_int)
    end function api_gizmo_hit

    function api_gizmo_hover() result(part)
        integer(c_int) :: part

        part = int(gizmo_hover_part, c_int)
    end function api_gizmo_hover

    function api_gizmo_dragging() result(value)
        logical(c_bool) :: value

        value = gizmo_dragging
    end function api_gizmo_dragging

    function api_gizmo_drag_part() result(part)
        integer(c_int) :: part

        part = int(gizmo_drag_part, c_int)
    end function api_gizmo_drag_part

    ! Je Schritt vor dem Skript-update: Hover aus dem Zeiger, Verbrauch der Maus, wenn der Griff ihn nimmt.
    subroutine gizmo_step()
        real(c_float) :: x, y
        integer :: part

        if (.not. gizmo_visible) then
            gizmo_hover_part = GIZMO_NONE
            return
        end if
        if (gizmo_dragging) then
            gizmo_hover_part = gizmo_drag_part
            call consume_mouse()
            return
        end if
        x = mouse_values(6)
        y = mouse_values(7)
        if (.not. inside_viewport(x, y)) then
            gizmo_hover_part = GIZMO_NONE
            return
        end if
        if (element_blocks()) then
            gizmo_hover_part = GIZMO_NONE
            return
        end if
        call hit_parts(x, y, part)
        gizmo_hover_part = part
        if (part /= GIZMO_NONE) call consume_mouse()
    end subroutine gizmo_step

    ! Ob ein Element der Oberfläche unter dem Zeiger liegt, das nicht das Ansichtsfenster selbst ist. Nur was über dem
    ! Griff steht, nimmt ihm den Zeiger: Ein Element darunter ist im Bild unter ihm, auch wenn der Treffertest der
    ! Elemente es nimmt (er kennt die Zeichnung des Griffs nicht). Dieselbe Stelle wie die Zeichnung (viewport_layer).
    function element_blocks() result(blocks)
        logical :: blocks
        integer :: hover, element, slot, layer, order, drawing_layer, drawing_order

        blocks = .false.
        hover = hud%boxes%elements%pointer%hover
        if (hover < 0) return
        if (hover == gizmo_viewport_element) return
        ! hover ist eine Kennung (Platz und Generation), kein Platz.
        element = hud%boxes%elements%resolve(hover)
        if (element == 0) then
            blocks = .true.
            return
        end if
        slot = hud%boxes%box_slot(hud%boxes%elements%visual(element))
        if (slot == 0) then
            blocks = .true.
            return
        end if
        call hud%boxes%box_layer(slot, layer, order)
        call gizmo_drawing_layer(drawing_layer, drawing_order)
        blocks = layer > drawing_layer .or. (layer == drawing_layer .and. order >= drawing_order)
    end function element_blocks

    ! Ebene und Reihenfolge der Griffzeichnung, wie engine_gizmo sie legt: an der Stelle des Kastens, der das
    ! Ansichtsrechteck zeigt, sonst 4/1. Der Griff liegt eine Reihenfolge über dem Kasten.
    subroutine gizmo_drawing_layer(layer, order)
        integer, intent(out) :: layer, order

        logical :: found

        call hud%boxes%viewport_layer(collecting_viewport, canvas_rect_units(canvas_rect()), layer, order, found)
        if (found) then
            order = order + 1
        else
            layer = GIZMO_LAYER
            order = GIZMO_ORDER
        end if
    end subroutine gizmo_drawing_layer

    subroutine consume_mouse()
        hud%boxes%elements%pointer%consumed = ior(hud%boxes%elements%pointer%consumed, UI_MOUSE_MASK)
    end subroutine consume_mouse

    ! Ob ein Punkt der Zeichenfläche im Rechteck des Ansichtsfensters (oder ohne Rechteck im ganzen Bild) liegt.
    function inside_viewport(x, y) result(inside)
        real(c_float), intent(in) :: x, y
        logical :: inside

        real(c_float) :: rect(4)

        rect = canvas_rect()
        inside = x >= rect(1) .and. x <= rect(1) + rect(3)
        if (.not. inside) return
        inside = y >= rect(2) .and. y <= rect(2) + rect(4)
    end function inside_viewport

    function canvas_rect() result(rect)
        real(c_float) :: rect(4)

        type(camera_view) :: cam
        real(c_float) :: aspect

        call pick_camera_of(0, cam, rect, aspect)
    end function canvas_rect

    ! Teil unter (x, y) mit Vorrang der Mitte, dann der Ebenen, dann der Achsen; bei mehreren der nächste.
    subroutine hit_parts(x, y, part)
        real(c_float), intent(in) :: x, y
        integer, intent(out) :: part

        type(camera_view) :: cam
        real(c_float) :: rect(4), aspect, view_projection(4, 4), length, depth, tolerance, radius
        real(c_float) :: from(2), to(2), corners(2, 4), ring(2, GIZMO_RING_SEGMENTS), distance, best
        real(c_float) :: u(3), v(3), axis(3), forward(3), px, py, point(2), view_pixels
        integer :: candidate
        logical :: ok

        part = GIZMO_NONE
        if (target_count < 1) return
        call pick_camera_of(0, cam, rect, aspect, x, y)
        view_projection = camera_matrix(cam, aspect)
        forward = normalize(cam%target - cam%eye)
        depth = dot_product(gizmo_pivot - cam%eye, forward)
        view_pixels = window_pixels
        length = world_size_for_pixels(depth, cam%fov_y, rect(4), gizmo_size_pixels, view_pixels)
        if (cam%ortho) length = cam%ortho_height * gizmo_size_pixels * 720.0_c_float / (rect(4) * view_pixels)
        tolerance = HIT_PIXELS * 720.0_c_float / max(view_pixels, 1.0_c_float)
        radius = CENTER_PIXELS * 720.0_c_float / max(view_pixels, 1.0_c_float)
        best = huge(best)
        ! Mitte: ein kleiner Kreis um den projizierten Drehpunkt.
        call project_point(view_projection, gizmo_pivot, px, py, ok)
        if (ok) then
            call to_canvas(rect, px, py, point)
            distance = norm2([x - point(1), y - point(2)])
            if (distance <= radius) then
                best = distance
                part = GIZMO_CENTER
            end if
        end if
        ! Ebenen (nur beim Verschieben): der nächste Punkt im projizierten Quadrat.
        if (gizmo_mode == GIZMO_TRANSLATE) then
            do candidate = GIZMO_PLANE_YZ, GIZMO_PLANE_XY
                call plane_axes(candidate, u, v)
                call projected_plane(view_projection, rect, gizmo_pivot, u, v, PLANE_OFFSET * length, &
                                     PLANE_SIZE * length, corners, ok)
                if (.not. ok) cycle
                distance = distance_to_quad(x, y, corners)
                if (distance <= tolerance .and. distance < best) then
                    best = distance
                    part = candidate
                end if
            end do
        end if
        ! Achsen (beim Drehen Ringe): der nächste Abstand zur projizierten Strecke oder zum Ring.
        do candidate = 1, 3
            axis = gizmo_axes(:, candidate)
            if (gizmo_mode == GIZMO_ROTATE) then
                call ring_axes(candidate, u, v)
                call projected_ring(view_projection, rect, gizmo_pivot, u, v, length, ring, ok)
                if (.not. ok) cycle
                distance = distance_to_polyline(ring, GIZMO_RING_SEGMENTS, x, y)
            else
                call projected_axis(view_projection, rect, gizmo_pivot, axis, length, from, to, ok)
                if (.not. ok) cycle
                distance = distance_to_segment(x, y, from(1), from(2), to(1), to(2))
            end if
            if (distance <= tolerance .and. distance < best) then
                best = distance
                part = GIZMO_X + candidate - 1
            end if
        end do
    end subroutine hit_parts

    ! Die beiden Achsen einer Ebenenfläche.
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

    ! Die beiden Achsen, die einen Ring aufspannen (die anderen beiden des Rahmens).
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

    ! Normierte Bildkoordinaten in Einheiten der Zeichenfläche.
    pure subroutine to_canvas(rect, x, y, canvas)
        real(c_float), intent(in) :: rect(4), x, y
        real(c_float), intent(out) :: canvas(2)

        canvas(1) = rect(1) + x * rect(3)
        canvas(2) = rect(2) + y * rect(4)
    end subroutine to_canvas

    ! --- Ziehen --------------------------------------------------------------------------------------------------

    ! Beginnt einen Zug auf dem Teil unter dem Zeiger. Liefert falsch, wenn kein Teil getroffen ist oder die
    ! Ausgangsrechnung nicht bestimmt ist.
    function api_gizmo_begin() result(started)
        logical(c_bool) :: started

        type(camera_view) :: cam
        real(c_float) :: rect(4), aspect, origin(3), direction(3), axis(3), normal(3), point(3)
        real(c_float) :: screen_pivot(2), screen_center(2), local(9)
        integer :: index, slot
        logical :: ok, inside

        started = .false.
        if (.not. gizmo_visible) return
        if (gizmo_dragging) return
        if (gizmo_hover_part == GIZMO_NONE) return
        call pointer_ray(mouse_values(6), mouse_values(7), origin, direction, inside)
        if (.not. inside) return
        if (active_targets() < 1) return
        start_pointer = [mouse_values(6), mouse_values(7)]
        select case (gizmo_mode)
        case (GIZMO_TRANSLATE)
            select case (gizmo_hover_part)
            case (GIZMO_CENTER)
                call camera_of_ray(cam, rect, aspect)
                normal = normalize(cam%eye - gizmo_pivot)
                if (cam%ortho) normal = normalize(cam%eye - cam%target)
                call ray_plane(origin, direction, gizmo_pivot, normal, point, ok)
                if (.not. ok) return
                start_point = point
            case (GIZMO_PLANE_YZ, GIZMO_PLANE_XZ, GIZMO_PLANE_XY)
                normal = gizmo_axes(:, gizmo_hover_part - GIZMO_PLANE_YZ + 1)
                call ray_plane(origin, direction, gizmo_pivot, normal, point, ok)
                if (.not. ok) return
                start_point = point
            case default
                axis = gizmo_axes(:, gizmo_hover_part - GIZMO_X + 1)
                call closest_on_axis(origin, direction, gizmo_pivot, axis, point, ok)
                if (.not. ok) return
                start_point = point
            end select
        case (GIZMO_ROTATE)
            if (gizmo_hover_part == GIZMO_CENTER) then
                ! Die Mitte dreht um die Blickachse.
                call camera_of_ray(cam, rect, aspect)
                axis = normalize(cam%target - cam%eye)
            else
                axis = gizmo_axes(:, gizmo_hover_part - GIZMO_X + 1)
            end if
            drag_axis = axis
            call ray_plane(origin, direction, gizmo_pivot, axis, point, ok)
            if (ok) start_point = point
            ! Streifte die Ebene schon beim Beginn, rechnet der ganze Zug im Bildraum.
            rotate_screen = .not. ok
            last_angle = 0.0_c_float
        case (GIZMO_SCALE)
            if (gizmo_hover_part == GIZMO_CENTER) then
                call camera_of_ray(cam, rect, aspect)
                call project_point(camera_matrix(cam, rect(3) / max(rect(4), 1.0e-6_c_float)), gizmo_pivot, &
                                   screen_pivot(1), screen_pivot(2), ok)
                if (.not. ok) return
                call to_canvas(rect, screen_pivot(1), screen_pivot(2), screen_center)
                start_distance = norm2(start_pointer - screen_center)
                if (start_distance < 1.0_c_float) start_distance = 1.0_c_float
            else
                axis = gizmo_axes(:, gizmo_hover_part - GIZMO_X + 1)
                drag_axis = axis
                call closest_on_axis(origin, direction, gizmo_pivot, axis, point, ok)
                if (.not. ok) return
                start_point = point
                start_distance = dot_product(point - gizmo_pivot, normalize(axis))
                if (abs(start_distance) < 1.0e-3_c_float) return
            end if
        end select
        ! Anfangslagen der Ziele und ihre lokale Lage für den ersten Vergleich.
        do index = 1, target_count
            slot = target_slot(index)
            gizmo_changed_flags(index) = 0
            if (slot < 0) cycle
            target_start(:, :, index) = scene_entities%world_matrix(slot + 1)
            call local_values(index, target_start(:, :, index), local)
            gizmo_local_values(:, index) = local
            gizmo_local_before(:, index) = local
        end do
        drag_place = viewport_at(viewport_rect, viewport_active, mouse_values(6), mouse_values(7))
        gizmo_dragging = .true.
        gizmo_drag_part = gizmo_hover_part
        started = .true.
    end function api_gizmo_begin

    ! Der Schritt eines Zugs: rechnet aus dem Zeiger den Versatz, rastet ihn und setzt die Laufzeit. Liefert die Zahl
    ! der Ziele, deren lokale Lage sich geändert hat (dafür stehen gizmo_local und gizmo_changed bereit).
    function api_gizmo_move(invert_snap) result(changed)
        logical(c_bool), intent(in) :: invert_snap
        integer(c_int) :: changed

        type(camera_view) :: cam
        real(c_float) :: rect(4), aspect, origin(3), direction(3), pointer(2), axis(3), unit(3)
        real(c_float) :: point(3), delta(3), now(3), transform(4, 4), angle, factor, distance, screen_pivot(2)
        real(c_float) :: forward(3)
        logical :: ok, inside, snapping

        changed = 0
        if (.not. gizmo_dragging) return
        call pointer_ray(mouse_values(6), mouse_values(7), origin, direction, inside)
        pointer = [mouse_values(6), mouse_values(7)]
        snapping = gizmo_snap
        if (invert_snap) snapping = .not. snapping
        transform = identity()
        select case (gizmo_mode)
        case (GIZMO_TRANSLATE)
            delta = 0.0_c_float
            select case (gizmo_drag_part)
            case (GIZMO_CENTER)
                call camera_of_ray(cam, rect, aspect)
                call ray_plane(origin, direction, gizmo_pivot, &
                    normalize(merge(cam%eye - cam%target, cam%eye - gizmo_pivot, cam%ortho)), now, ok)
                if (ok) then
                    delta = now - start_point
                else
                    delta = screen_offset(cam, rect, pointer - start_pointer, gizmo_pivot)
                end if
            case (GIZMO_PLANE_YZ, GIZMO_PLANE_XZ, GIZMO_PLANE_XY)
                axis = gizmo_axes(:, gizmo_drag_part - GIZMO_PLANE_YZ + 1)
                call ray_plane(origin, direction, gizmo_pivot, axis, now, ok)
                if (.not. ok) return
                delta = now - start_point
            case default
                axis = gizmo_axes(:, gizmo_drag_part - GIZMO_X + 1)
                unit = normalize(axis)
                call closest_on_axis(origin, direction, gizmo_pivot, axis, now, ok)
                if (.not. ok) return
                distance = axis_position(now, start_point, unit)
                if (snapping) distance = snap_value(distance, gizmo_snap_move(gizmo_drag_part - GIZMO_X + 1))
                delta = unit * distance
                transform(1:3, 4) = delta
                call apply_transform(transform, changed)
                return
            end select
            if (snapping) delta = snap_frame(delta, gizmo_axes, gizmo_snap_move)
            transform(1:3, 4) = delta
        case (GIZMO_ROTATE)
            axis = drag_axis
            call camera_of_ray(cam, rect, aspect)
            forward = normalize(cam%target - cam%eye)
            ok = .false.
            if (.not. rotate_screen) then
                if (abs(dot_product(normalize(direction), normalize(axis))) >= GIZMO_GLANCING) then
                    call ray_plane(origin, direction, gizmo_pivot, axis, now, ok)
                end if
            end if
            if (ok) then
                angle = signed_angle(gizmo_pivot, start_point, now, axis)
            else
                ! Streifender Blick: über die Bewegung im Bildraum.
                call project_point(camera_matrix(cam, rect(3) / max(rect(4), 1.0e-6_c_float)), gizmo_pivot, &
                                   screen_pivot(1), screen_pivot(2), ok)
                if (.not. ok) return
                call to_canvas(rect, screen_pivot(1), screen_pivot(2), point(1:2))
                angle = screen_rotation_angle(point(1:2), start_pointer, pointer, axis, forward)
            end if
            angle = continue_angle(last_angle, angle)
            last_angle = angle
            if (snapping) angle = snap_angle(angle, gizmo_snap_angle)
            transform = rotation_about(gizmo_pivot, axis, angle)
        case (GIZMO_SCALE)
            if (gizmo_drag_part == GIZMO_CENTER) then
                call camera_of_ray(cam, rect, aspect)
                call project_point(camera_matrix(cam, rect(3) / max(rect(4), 1.0e-6_c_float)), gizmo_pivot, &
                                   screen_pivot(1), screen_pivot(2), ok)
                if (.not. ok) return
                call to_canvas(rect, screen_pivot(1), screen_pivot(2), point(1:2))
                distance = norm2(pointer - point(1:2))
                factor = distance / max(start_distance, 1.0_c_float)
                factor = min(max(factor, MIN_SCALE_FACTOR), MAX_SCALE_FACTOR)
                if (snapping) factor = snap_factor(factor, gizmo_snap_scale)
                transform = uniform_scale_about(gizmo_pivot, factor)
            else
                axis = drag_axis
                unit = normalize(axis)
                call closest_on_axis(origin, direction, gizmo_pivot, axis, now, ok)
                if (.not. ok) return
                distance = dot_product(now - gizmo_pivot, unit)
                factor = distance / start_distance
                factor = min(max(factor, MIN_SCALE_FACTOR), MAX_SCALE_FACTOR)
                if (snapping) factor = snap_factor(factor, gizmo_snap_scale)
                transform = scale_about(gizmo_pivot, axis, factor)
            end if
        end select
        call apply_transform(transform, changed)
    end function api_gizmo_move

    ! Setzt die neue Weltlage aller Ziele (schneller Weg) und schreibt die lokale Lage für die Befehle des
    ! Dokumentmodells. changed zählt die Ziele mit geänderter lokaler Lage.
    subroutine apply_transform(transform, changed)
        real(c_float), intent(in) :: transform(4, 4)
        integer(c_int), intent(inout) :: changed

        real(c_float) :: position(3), rotation(3), scale(3), local(9)
        integer :: index, slot

        changed = 0
        call drop_vanished_targets()
        do index = 1, target_count
            slot = target_slot(index)
            gizmo_changed_flags(index) = 0
            if (slot < 0) cycle
            moved_world(:, :, index) = matmul(transform, target_start(:, :, index))
            call decompose(moved_world(:, :, index), position, rotation, scale)
            call scene_entities%set_transform(slot, position, rotation, scale)
        end do
        ! Angehängte Ziele behalten ihre Weltlage über die neue lokale Lage zur Eltern.
        do index = 1, target_count
            slot = target_slot(index)
            if (slot < 0) cycle
            call set_attached_local(slot, moved_world(:, :, index))
        end do
        do index = 1, target_count
            slot = target_slot(index)
            if (slot < 0) cycle
            call local_values(index, moved_world(:, :, index), local)
            if (different(local, gizmo_local_before(:, index))) then
                gizmo_local_values(:, index) = local
                gizmo_local_before(:, index) = local
                gizmo_changed_flags(index) = 1
                changed = changed + 1
            end if
        end do
    end subroutine apply_transform

    ! Die lokale Lage eines Ziels über seine Bezugsmatrix: Ort, Drehung in Grad, Größe je Achse.
    subroutine local_values(index, world, values)
        integer, intent(in) :: index
        real(c_float), intent(in) :: world(4, 4)
        real(c_float), intent(out) :: values(9)

        real(c_float) :: position(3), rotation(3), scale(3)
        logical :: ok

        values = 0.0_c_float
        values(7:9) = 1.0_c_float
        call world_to_local(target_reference(:, :, index), world, position, rotation, scale, ok)
        if (.not. ok) return
        values(1:3) = clean(position)
        values(4:6) = anint(rotation * 1800000.0_c_float / GIZMO_PI) / 10000.0_c_float
        values(7:9) = clean(scale)
        if (abs(values(4)) < 1.0e-4_c_float) values(4) = 0.0_c_float
        if (abs(values(5)) < 1.0e-4_c_float) values(5) = 0.0_c_float
        if (abs(values(6)) < 1.0e-4_c_float) values(6) = 0.0_c_float
    end subroutine local_values

    ! Eine Zahl auf Mikrometer bzw. Millionstel gerundet und -0 zu 0: Der Text des Dokuments bleibt sauber, auch
    ! wenn die Umrechnung über die Elternmatrix Rundungsreste trägt.
    pure function clean(values) result(cleaned)
        real(c_float), intent(in) :: values(3)
        real(c_float) :: cleaned(3)

        integer :: i

        do i = 1, 3
            cleaned(i) = anint(values(i) * 1.0e6_c_float) / 1.0e6_c_float
            if (abs(cleaned(i)) < 1.0e-6_c_float) cleaned(i) = 0.0_c_float
        end do
    end function clean

    pure function different(a, b) result(changed)
        real(c_float), intent(in) :: a(9), b(9)
        logical :: changed

        integer :: i

        changed = .false.
        do i = 1, 9
            if (abs(a(i) - b(i)) > CHANGE_EPSILON) then
                changed = .true.
                return
            end if
        end do
    end function different

    ! Die Weltlage eines angehängten Ziels so setzen, dass sie moved bleibt (relativ zur jetzigen Elternlage).
    subroutine set_attached_local(slot, world)
        integer, intent(in) :: slot
        real(c_float), intent(in) :: world(4, 4)

        real(c_float) :: local(4, 4)
        logical :: shown, casts, receives
        integer :: parent, children

        call scene_entities%facts_of(slot + 1, shown, casts, receives, parent, children)
        if (parent < 1) return
        local = matmul(inverse_affine(scene_entities%world_matrix(parent)), world)
        call scene_entities%set_attached_local(slot, local)
    end subroutine set_attached_local

    ! Auflösen der Ziele; liefert die Zahl der lebenden.
    function active_targets() result(count)
        integer :: count
        integer :: index

        count = 0
        do index = 1, target_count
            target_slot(index) = scene_entities%resolve(int(target_entity(index)))
            ! Eine Entity auf einer Bühne ist für den Griff der Welt kein Ziel.
            if (scene_entities%stage_of(target_slot(index) + 1) /= 0) target_slot(index) = -1
            if (target_slot(index) >= 0) count = count + 1
        end do
    end function active_targets

    ! Während eines Zugs: Ziele, deren Kennung nicht mehr auf den gemerkten Platz zeigt (entfernt, Platz neu belegt),
    ! fallen aus dem Zug. Der Platz allein reichte nicht: Eine neue Entity auf demselben Platz würde sonst mitbewegt
    ! oder beim Abbruch auf die Anfangslage des alten Ziels gesetzt.
    subroutine drop_vanished_targets()
        integer :: index

        do index = 1, target_count
            if (target_slot(index) < 0) cycle
            if (scene_entities%resolve(int(target_entity(index))) /= target_slot(index)) then
                target_slot(index) = -1
                gizmo_changed_flags(index) = 0
            end if
        end do
    end subroutine drop_vanished_targets

    ! Ende des Zugs: die Laufzeit bleibt, wie sie ist.
    subroutine api_gizmo_end()
        gizmo_dragging = .false.
        gizmo_drag_part = GIZMO_NONE
        gizmo_hover_part = GIZMO_NONE
    end subroutine api_gizmo_end

    ! Abbruch: die Anfangslage der Ziele wiederherstellen und den Zug beenden.
    subroutine api_gizmo_cancel()
        real(c_float) :: position(3), rotation(3), scale(3)
        integer :: index, slot

        if (gizmo_dragging) then
            call drop_vanished_targets()
            do index = 1, target_count
                slot = target_slot(index)
                if (slot < 0) cycle
                call decompose(target_start(:, :, index), position, rotation, scale)
                call scene_entities%set_transform(slot, position, rotation, scale)
            end do
            do index = 1, target_count
                slot = target_slot(index)
                if (slot < 0) cycle
                call set_attached_local(slot, target_start(:, :, index))
            end do
            do index = 1, target_count
                if (target_slot(index) < 0) cycle
                gizmo_local_values(:, index) = gizmo_local_before(:, index)
                gizmo_changed_flags(index) = 0
            end do
        end if
        gizmo_dragging = .false.
        gizmo_drag_part = GIZMO_NONE
        gizmo_hover_part = GIZMO_NONE
    end subroutine api_gizmo_cancel

    ! --- Strahl und Kamera ---------------------------------------------------------------------------------------

    subroutine camera_of_ray(cam, rect, aspect)
        type(camera_view), intent(out) :: cam
        real(c_float), intent(out) :: rect(4), aspect

        call pick_camera_of(0, cam, rect, aspect)
        if (.not. gizmo_dragging .or. drag_place < 1) return
        if (.not. viewport_active(drag_place)) return
        cam = viewport_camera(drag_place)
        rect = viewport_rect(:, drag_place)
        aspect = rect(3) / max(rect(4), 1.0e-6_c_float)
    end subroutine camera_of_ray

    ! Strahl aus einem Punkt der Zeichenfläche durch die Kamera des Ansichtsfensters; inside sagt, ob der Punkt im
    ! Rechteck liegt (ein Zug außerhalb rechnet weiter).
    subroutine pointer_ray(x, y, origin, direction, inside)
        real(c_float), intent(in) :: x, y
        real(c_float), intent(out) :: origin(3), direction(3)
        logical, intent(out) :: inside

        type(camera_view) :: cam
        real(c_float) :: rect(4), aspect, nx, ny

        call camera_of_ray(cam, rect, aspect)
        origin = cam%eye
        direction = [0.0_c_float, 0.0_c_float, -1.0_c_float]
        inside = .false.
        if (rect(3) <= 0.0_c_float) return
        if (rect(4) <= 0.0_c_float) return
        nx = 2.0_c_float * (x - rect(1)) / rect(3) - 1.0_c_float
        ny = 1.0_c_float - 2.0_c_float * (y - rect(2)) / rect(4)
        inside = inside_viewport(x, y)
        origin = cam%eye
        if (cam%ortho) then
            call view_ray_ortho(cam%eye, cam%target, cam%roll, cam%ortho_height, cam%near, &
                                aspect, nx, ny, origin, direction, up_hint=cam%up)
        else
            call view_ray_direction(cam%eye, cam%target, cam%fov_y, cam%roll, aspect, nx, ny, direction, &
                cam%up)
        end if
    end subroutine pointer_ray

    ! Versatz in der Bildebene, wenn die Ebene streift: Bildpunkte mal Weltlänge je Einheit der Zeichenfläche in der
    ! Tiefe des Drehpunkts, entlang der Quer- und Hochachse der Kamera.
    function screen_offset(cam, rect, delta_pointer, pivot) result(offset)
        type(camera_view), intent(in) :: cam
        real(c_float), intent(in) :: rect(4), delta_pointer(2), pivot(3)
        real(c_float) :: offset(3)

        real(c_float) :: forward(3), right(3), up(3), depth, per_unit

        forward = normalize(cam%target - cam%eye)
        right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        if (norm2(right) < 1.0e-6_c_float) then
            right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        else
            right = normalize(right)
        end if
        up = cross(right, forward)
        if (any(cam%up /= 0.0_c_float)) call hinted_axes(forward, cam%up, right, up)
        depth = max(dot_product(pivot - cam%eye, forward), 1.0e-4_c_float)
        per_unit = 2.0_c_float * depth * tan(0.5_c_float * cam%fov_y) / max(rect(4), 1.0e-4_c_float)
        if (cam%ortho) per_unit = cam%ortho_height / max(rect(4), 1.0e-4_c_float)
        offset = right * (delta_pointer(1) * per_unit) + up * (-delta_pointer(2) * per_unit)
    end function screen_offset

    ! Vorzeichenrichtiger Drehwinkel um eine Weltachse aus zwei Punkten in der Drehebene.
    pure function signed_angle(pivot, from, to, axis) result(angle)
        real(c_float), intent(in) :: pivot(3), from(3), to(3), axis(3)
        real(c_float) :: angle

        real(c_float) :: a(3), b(3), unit(3)

        a = from - pivot
        b = to - pivot
        unit = normalize(axis)
        angle = 0.0_c_float
        if (norm2(a) < 1.0e-6_c_float) return
        if (norm2(b) < 1.0e-6_c_float) return
        angle = atan2(dot_product(cross(a, b), unit), dot_product(a, b))
    end function signed_angle

    ! --- Ergebnisse für die Skripte ------------------------------------------------------------------------------

    function api_gizmo_locals() result(address)
        type(c_ptr) :: address

        address = c_loc(gizmo_local_values)
    end function api_gizmo_locals

    function api_gizmo_changed() result(address)
        type(c_ptr) :: address

        address = c_loc(gizmo_changed_flags)
    end function api_gizmo_changed

end module api_gizmo
