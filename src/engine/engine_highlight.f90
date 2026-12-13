! Hervorheben der Auswahl im Bild: Für jede markierte, sichtbare Entity entsteht ein Umriss in der Zeichenliste der
! Oberfläche — bei einem starren Modell die Silhouette seiner Dreiecke (mesh_outline), sonst der Hüllquader (bewegte
! Modelle, große Netze). Ohne Markierung gibt es keine Zeichnung, und jedes Bild bleibt Byte für Byte das alte. Der
! Umriss gehört zu den Einheiten der Zeichenfläche (720 hoch) und zeichnet oberhalb der Szene, aber unter den übrigen
! Oberflächen.
module engine_highlight
    use, intrinsic :: iso_c_binding, only: c_float
    use :: engine_world, only: ENTITY_CAPACITY, canvas_width, highlight, highlight_used, hud, matrices, model_files, &
        scene_entities, display_scale, ui_scale, ui_units, view_camera, viewport_active, viewport_rect, &
        collecting_viewport, window_pixels
    use :: models, only: model_record => model
    use :: renderer, only: camera_matrix, camera_view
    use :: math3d, only: inverse_affine
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: mesh_outline, only: box_segments, outline_mesh, MAX_OUTLINE_TRIANGLES
    use :: ui_shapes, only: ui_pen
    use :: api_pick, only: pick_highlight_color
    implicit none
    private
    public :: draw_highlights, canvas_rect_units

    ! Ebene und Reihenfolge der Zeichnung im Bild (über der Szene, unter den Fenstern der Oberfläche).
    integer, parameter :: OUTLINE_LAYER = 4, OUTLINE_ORDER = 0
    ! Breite der Umrisslinie in Einheiten der Zeichenfläche.
    real(c_float), parameter :: OUTLINE_WIDTH = 2.0_c_float
    ! So viele Netze bleiben im Vorrat (umrissfähig) und so viele Strecken je Bild.
    integer, parameter :: OUTLINE_CACHE = 8
    integer, parameter :: SEGMENT_CAPACITY = 65536

    type(outline_mesh), save :: outlines(OUTLINE_CACHE)
    integer, save :: outline_model(OUTLINE_CACHE) = 0
    integer, save :: outline_triangles(OUTLINE_CACHE) = 0
    integer, save :: outline_checked(OUTLINE_CACHE) = 0
    character(len=:), allocatable, save :: outline_path(:)
    integer, save :: outline_next = 1
    integer, save :: rounds = 0
    integer, save :: drawing(4) = -1

    real(c_float), save :: segment_from(3, SEGMENT_CAPACITY), segment_to(3, SEGMENT_CAPACITY)

contains

    ! Wird aus engine_collect_scene nach dem Zusammenstellen der Szene gerufen: Dann stehen die gemischten Matrizen
    ! und die Kamera des Bildes fest.
    subroutine draw_highlights(aspect)
        real(c_float), intent(in) :: aspect

        real(c_float) :: rect(4), view_projection(4, 4), unit_scale, view_pixels
        real(c_float) :: matrix(4, 4), color(4)
        type(camera_view) :: cam
        type(model_record), pointer :: shape
        integer :: section, slot, slots, model, value, entry, count, produced

        if (collecting_viewport > 1) then
            if (.not. viewport_active(collecting_viewport)) then
                call drop_drawing()
                return
            end if
        end if
        if (highlight_used <= 0) then
            call drop_drawing()
            return
        end if
        call ensure_drawing(section)
        if (section == 0) return
        view_pixels = window_pixels
        rect = view_rect()
        cam = view_camera
        view_projection = camera_matrix(cam, aspect)
        ! Die Zeichnung liegt in der Einheit der Oberfläche: Die Projektion rechnet in Einheiten der Zeichenfläche, dp
        ! und Bildpunkte brauchen den Umrechnungsfaktor.
        unit_scale = 1.0_c_float
        if (ui_units == 1) unit_scale = (max(view_pixels, 1.0_c_float) / max(ui_scale, 1.0e-3_c_float)) / CANVAS_HEIGHT
        if (ui_units == 2) unit_scale = max(view_pixels, 1.0_c_float) / CANVAS_HEIGHT
        rounds = rounds + 1
        call hud%boxes%begin_drawing(section)
        slots = scene_entities%slot_count()
        if (allocated(highlight)) then
            do slot = 0, min(slots, ENTITY_CAPACITY) - 1
                value = int(highlight(slot))
                if (value <= 0) cycle
                if (.not. scene_entities%in_world(slot + 1)) cycle
                model = scene_entities%model_of(slot + 1)
                if (model < 1) cycle
                matrix = matrices(:, :, slot + 1)
                color = pick_highlight_color(value)
                shape => model_files%loaded_model(model)
                if (.not. associated(shape)) cycle
                if (.not. box_visible(matrix, shape%low, shape%high, view_projection, rect)) cycle
                entry = 0
                if (allocated(shape%collision_points)) then
                    if (allocated(shape%collision_indices)) then
                        if (size(shape%collision_indices) / 3 <= MAX_OUTLINE_TRIANGLES) &
                            entry = cached_outline(model, shape)
                    end if
                end if
                if (entry > 0) then
                    if (cam%ortho) then
                        call outlines(entry)%segments(matrix, cam%eye, segment_from, segment_to, SEGMENT_CAPACITY, &
                            produced, count, cam%target - cam%eye)
                    else
                    call outlines(entry)%segments(matrix, cam%eye, segment_from, segment_to, SEGMENT_CAPACITY, &
                                                 produced, count)
                    end if
                    call draw_segments(section, color, view_projection, rect, unit_scale, count)
                else
                    call box_segments(matrix, shape%low, shape%high, segment_from, segment_to, SEGMENT_CAPACITY, count)
                    call draw_segments(section, color, view_projection, rect, unit_scale, count)
                end if
            end do
        end if
        call hud%boxes%end_drawing(section)
    end subroutine draw_highlights

    ! Sorgt für die Zeichnung der Umrisse: legt sie beim ersten Mal an und nimmt sie nach einem Weltleeren neu.
    subroutine ensure_drawing(section)
        integer, intent(out) :: section

        section = 0
        if (drawing(collecting_viewport) >= 0) section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        if (section == 0) then
            drawing(collecting_viewport) = hud%boxes%create_drawing(OUTLINE_LAYER, OUTLINE_ORDER)
            if (drawing(collecting_viewport) < 0) return
            section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        end if
        if (section > 0) call hud%boxes%set_drawing_visible(section, .true.)
        if (section > 0) call place_drawing(section)
    end subroutine ensure_drawing

    ! Zeigt ein Kasten das Bild dieses Rechtecks (gelöstes Szenenfenster), gehört der Umriss über dieses Bild und unter
    ! den Griff: dieselbe Ebene und Reihenfolge wie der Kasten, als Zeichnung nach seinen Kästen.
    subroutine place_drawing(section)
        integer, intent(in) :: section

        integer :: layer, order
        logical :: found

        call hud%boxes%viewport_layer(collecting_viewport, canvas_rect_units(view_rect()), layer, order, found)
        if (found) then
            call hud%boxes%set_drawing_layer(section, layer, order)
        else
            call hud%boxes%set_drawing_layer(section, OUTLINE_LAYER, OUTLINE_ORDER)
        end if
    end subroutine place_drawing

    ! Rechteck der 3D-Ansicht (Platz 1) in Einheiten der Zeichenfläche, wie die Projektion der Umrisse rechnet.
    function view_rect() result(rect)
        real(c_float) :: rect(4)

        rect = [0.0_c_float, 0.0_c_float, max(canvas_width, 1.0_c_float), CANVAS_HEIGHT]
        if (viewport_active(1)) then
            if (viewport_rect(3, 1) > 0.0_c_float .and. viewport_rect(4, 1) > 0.0_c_float) rect = viewport_rect(:, 1)
        end if
    end function view_rect

    ! Nimmt die Zeichnung bei leerer Auswahl ganz aus der Zeichenliste: Ohne Markierung bleibt das Bild damit genau
    ! das alte, auch in der Reihenfolge der Stücke.
    subroutine drop_drawing()
        integer :: section

        if (drawing(collecting_viewport) < 0) return
        section = hud%boxes%drawing_slot(drawing(collecting_viewport))
        if (section > 0) call hud%boxes%remove_drawing(drawing(collecting_viewport))
        drawing(collecting_viewport) = -1
    end subroutine drop_drawing

    ! Vorrat der Umrisse: gleiche Modellnummer, gleiche Zahl Dreiecke und (einmal je Bild geprüft) gleicher Pfad.
    integer function cached_outline(model, shape) result(entry)
        integer, intent(in) :: model
        type(model_record), intent(in) :: shape

        integer :: i, triangles

        entry = 0
        triangles = size(shape%collision_indices) / 3
        do i = 1, OUTLINE_CACHE
            if (outline_model(i) /= model) cycle
            if (outline_triangles(i) /= triangles) cycle
            if (outline_checked(i) == rounds) then
                entry = i
                return
            end if
            if (outline_path(i) == model_files%path_of(model)) then
                outline_checked(i) = rounds
                entry = i
                return
            end if
        end do
        if (outline_model(outline_next) > 0) call outlines(outline_next)%clear()
        outline_model(outline_next) = model
        outline_triangles(outline_next) = triangles
        outline_checked(outline_next) = rounds
        if (.not. allocated(outline_path)) allocate (character(len=0) :: outline_path(OUTLINE_CACHE))
        outline_path(outline_next) = model_files%path_of(model)
        if (outlines(outline_next)%build(shape%collision_points, shape%collision_indices) < 0) then
            outline_model(outline_next) = 0
            outline_triangles(outline_next) = 0
            entry = 0
            outline_next = modulo(outline_next, OUTLINE_CACHE) + 1
            return
        end if
        entry = outline_next
        outline_next = modulo(outline_next, OUTLINE_CACHE) + 1
    end function cached_outline

    ! Ein Rechteck der 720 hohen Zeichenfläche in den Einheiten der Oberfläche (dp, Bildpunkte oder Zeichenfläche, wie
    ! set-ui-units sie setzt): Kästen der Oberfläche stehen in diesen Einheiten, das Rechteck des Renderers dagegen in
    ! der Zeichenfläche. Griff, Umriss und Treffertest vergleichen damit Kasten und Rechteck.
    function canvas_rect_units(rect) result(units)
        real(c_float), intent(in) :: rect(4)
        real(c_float) :: units(4)

        real(c_float) :: factor

        select case (ui_units)
        case (1)
            factor = window_pixels / (max(display_scale * ui_scale, 1.0e-6_c_float) * CANVAS_HEIGHT)
        case (2)
            factor = window_pixels / CANVAS_HEIGHT
        case default
            factor = 1.0_c_float
        end select
        units = rect * factor
    end function canvas_rect_units

    ! Ob der Quader einer Entity im Rechteck der Kamera liegen kann: acht Ecken in den Bildraum, hinter der Kamera
    ! gilt weiter (dann kann der Umriss hereinschauen).
    function box_visible(matrix, low, high, view_projection, rect) result(visible)
        real(c_float), intent(in) :: matrix(4, 4), low(3), high(3), view_projection(4, 4), rect(4)
        logical :: visible

        real(c_float) :: point(3), x, y
        integer :: corner
        logical :: ok, any_front, any_behind, any_inside

        visible = .false.
        any_front = .false.
        any_behind = .false.
        any_inside = .false.
        do corner = 0, 7
            point = [merge(high(1), low(1), btest(corner, 0)), merge(high(2), low(2), btest(corner, 1)), &
                     merge(high(3), low(3), btest(corner, 2))]
            point = matmul(matrix(1:3, 1:3), point) + matrix(1:3, 4)
            call project(view_projection, point, x, y, ok)
            if (.not. ok) then
                any_behind = .true.
                cycle
            end if
            any_front = .true.
            if (x < 0.0_c_float) cycle
            if (x > 1.0_c_float) cycle
            if (y < 0.0_c_float) cycle
            if (y > 1.0_c_float) cycle
            any_inside = .true.
        end do
        if (.not. any_front) return
        visible = any_inside .or. any_behind
    end function box_visible

    ! Zeichnet die Strecken in Einheiten der Zeichenfläche; was außerhalb des Rechtecks liegt, entfällt (mit einem
    ! viewport dürfen keine Linien daneben landen).
    subroutine draw_segments(section, color, view_projection, rect, unit_scale, count)
        integer, intent(in) :: section, count
        real(c_float), intent(in) :: color(4), view_projection(4, 4), rect(4), unit_scale

        real(c_float) :: x0, y0, x1, y1, point(3)
        type(ui_pen) :: pen
        integer :: i
        logical :: ok, ok2

        if (count <= 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%color = color
        call hud%boxes%set_drawing_pen(section, pen)
        do i = 1, count
            point = segment_from(:, i)
            call project(view_projection, point, x0, y0, ok)
            if (.not. ok) cycle
            point = segment_to(:, i)
            call project(view_projection, point, x1, y1, ok2)
            if (.not. ok2) cycle
            x0 = rect(1) + x0 * rect(3)
            y0 = rect(2) + y0 * rect(4)
            x1 = rect(1) + x1 * rect(3)
            y1 = rect(2) + y1 * rect(4)
            if (outside(x0, y0, rect)) cycle
            if (outside(x1, y1, rect)) cycle
            call hud%boxes%drawing_line(section, x0 * unit_scale, y0 * unit_scale, x1 * unit_scale, y1 * unit_scale, &
                                        OUTLINE_WIDTH * unit_scale)
        end do
    end subroutine draw_segments

    pure logical function outside(x, y, rect) result(away)
        real(c_float), intent(in) :: x, y, rect(4)

        away = .false.
        if (x < rect(1)) away = .true.
        if (x > rect(1) + rect(3)) away = .true.
        if (y < rect(2)) away = .true.
        if (y > rect(2) + rect(4)) away = .true.
    end function outside

    ! Weltpunkt in normierten Bildkoordinaten (0 links/oben, 1 rechts/unten); ok falsch hinter der Kamera.
    pure subroutine project(view_projection, point, x, y, ok)
        real(c_float), intent(in) :: view_projection(4, 4), point(3)
        real(c_float), intent(out) :: x, y
        logical, intent(out) :: ok

        real(c_float) :: clip(4)

        clip = matmul(view_projection, [point, 1.0_c_float])
        ok = clip(4) > 1.0e-5_c_float
        x = 0.0_c_float
        y = 0.0_c_float
        if (.not. ok) return
        x = 0.5_c_float + 0.5_c_float * clip(1) / clip(4)
        y = 0.5_c_float - 0.5_c_float * clip(2) / clip(4)
    end subroutine project

end module engine_highlight
