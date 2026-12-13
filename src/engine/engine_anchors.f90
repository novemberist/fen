! Angeheftete Kästen und Text der Zeichenliste. Ein Element folgt einem Weltpunkt (oder einer Entity mit Versatz); je
! Bild projiziert die Engine den Punkt mit derselben gemischten Kamera und demselben Seitenverhältnis, mit denen das
! Bild entsteht, und legt das Ergebnis im Element ab. Hinter der Kamera und außerhalb des Bildes wird es ausgeblendet.
! Eine Verdeckung rechnet die Engine nicht; wer sie will, fragt im Skript einen Strahl ab und blendet mit
! set-box-visible aus.
module engine_anchors
    use, intrinsic :: iso_c_binding, only: c_float
    use :: engine_world, only: canvas_width, hud, matrices, scene_entities, view_camera, viewport_active, viewport_rect
    use :: engine_world, only: collecting_viewport, scene_pixels, window_handle, window_pixels
    use :: platform, only: window_extent
    use :: pixel_canvas, only: pixel_extent, pixel_rectangle
    use :: renderer, only: camera_matrix, camera_view, viewport_pixels
    use :: text_overlay, only: CANVAS_HEIGHT
    implicit none
    private

    public :: update_anchors

    ! Plätze der angehefteten Kästen; wächst nur, wenn mehr dazukommen (keine Anlage je Bild).
    integer, allocatable, save :: box_slots(:)

contains

    ! Je Bild aus engine_collect_scene, nachdem die gemischte Kamera und die Matrizen der Entities stehen. aspect ist
    ! das Seitenverhältnis, mit dem die Szene zusammengestellt wurde; bei aktivem Rechteck liegt das Bild darin.
    subroutine update_anchors(aspect)
        real(c_float), intent(in) :: aspect

        type(camera_view) :: cam
        real(c_float) :: rect(4), box_rect(4), internal_rect(4), view_projection(4, 4), point(3), projected(2)
        integer :: i, count, entity, extent(2), layer, order
        logical :: attached, shown, has_viewport, has_internal_ui

        ! Ohne angeheftete Elemente kostet das Bild nichts (keine Matrix, keine Schleife).
        if (collecting_viewport /= 1) return
        call hud%boxes%world_boxes(box_slots, count)
        if (count == 0) return
        rect = [0.0_c_float, 0.0_c_float, max(canvas_width, 1.0_c_float), CANVAS_HEIGHT]
        has_viewport = viewport_active(1) .and. all(viewport_rect(3:4, 1) > 0.0_c_float)
        if (has_viewport) rect = viewport_rect(:, 1)
        cam = view_camera
        has_internal_ui = .false.
        if (scene_pixels(3) > 0) then
            call pixel_anchor_rect(rect, has_viewport, extent)
            ! Die interne HUD-Textur wird auch beim Subpixel-Scrollen ab (0, 0) gelesen.
            has_internal_ui = .not. any(viewport_active) .and. hud%scene_layer >= 0
            internal_rect = real([0, 0, extent], c_float)
            ! Bei fit-height bestimmt die Texturbreite des tatsächlichen Ziels das Seitenverhältnis.
            view_projection = camera_matrix(cam, real(extent(1), c_float) / extent(2))
        else
            view_projection = camera_matrix(cam, aspect)
        end if
        do i = 1, count
            call hud%boxes%box_world(box_slots(i), attached, entity, point)
            if (.not. attached) cycle
            projected = 0.0_c_float
            shown = .true.
            call anchor_point(entity, point, shown)
            if (shown) then
                box_rect = rect
                if (has_internal_ui) then
                    call hud%boxes%box_layer(box_slots(i), layer, order)
                    if (layer <= hud%scene_layer) box_rect = internal_rect
                end if
                call project_canvas(view_projection, box_rect, point, projected, shown)
            end if
            call hud%boxes%set_box_world_projection(box_slots(i), projected(1), projected(2), shown)
        end do
    end subroutine update_anchors

    ! Das gerundete Zielrechteck des Vergrößerungsfilters in Einheiten der Fensteroberfläche.
    subroutine pixel_anchor_rect(rect, has_viewport, extent)
        real(c_float), intent(inout) :: rect(4)
        logical, intent(in) :: has_viewport
        integer, intent(out) :: extent(2)

        integer :: target(2), window_size(2), area(4), box(4)
        real(c_float) :: units_per_pixel(2)

        call window_extent(window_handle, window_size, target)
        if (any(target <= 0)) target = max(1, nint([canvas_width / CANVAS_HEIGHT, 1.0_c_float] * window_pixels))
        area = [0, 0, target]
        if (has_viewport) area = viewport_pixels(rect, target(1), target(2), scene_texture=.true.)
        extent = pixel_extent(scene_pixels, area(3:4))
        box = pixel_rectangle(extent, area(3:4), scene_pixels(3))
        units_per_pixel = hud%surface_units(target(1), target(2)) / real(target, c_float)
        rect = real([area(1:2) + box(1:2), box(3:4)], c_float) * [units_per_pixel, units_per_pixel]
    end subroutine pixel_anchor_rect

    ! Der Punkt im Bild: An einer Entity die gemischte Matrix dieses Bildes (Lage, Drehung, Größe); das Element
    ! verschwindet, wenn es die Entity nicht mehr gibt oder sie ausgeblendet ist.
    subroutine anchor_point(entity, point, shown)
        integer, intent(in) :: entity
        real(c_float), intent(inout) :: point(3)
        logical, intent(inout) :: shown

        integer :: slot

        if (entity < 0) return
        slot = scene_entities%resolve(entity)
        if (slot < 0 .or. slot + 1 > size(matrices, 3)) then
            shown = .false.
            return
        end if
        if (.not. scene_entities%in_world(slot + 1)) then
            shown = .false.
            return
        end if
        point = matmul(matrices(1:3, 1:3, slot + 1), point) + matrices(1:3, 4, slot + 1)
    end subroutine anchor_point

    ! Projektion auf Einheiten der Zeichenfläche (Ursprung links oben, y nach unten), beschnitten auf das Bild: Der
    ! Punkt hinter der Kamera und außerhalb des Bildes wird nicht gezeigt. rect beschreibt Lage und Größe der Szene
    ! in den Einheiten, in denen der Kasten gezeichnet wird.
    pure subroutine project_canvas(view_projection, rect, point, projected, shown)
        real(c_float), intent(in) :: view_projection(4, 4), rect(4), point(3)
        real(c_float), intent(out) :: projected(2)
        logical, intent(inout) :: shown

        real(c_float) :: clip(4), nx, ny

        projected = 0.0_c_float
        clip = matmul(view_projection, [point, 1.0_c_float])
        if (clip(4) <= 1.0e-5_c_float) then
            shown = .false.
            return
        end if
        if (view_projection(4, 4) == 1.0_c_float .and. all(view_projection(4, 1:3) == 0.0_c_float)) then
            if (clip(3) < 0.0_c_float .or. clip(3) > 1.0_c_float) then
                shown = .false.
                return
            end if
        end if
        nx = clip(1) / clip(4)
        ny = clip(2) / clip(4)
        if (abs(nx) > 1.0_c_float .or. abs(ny) > 1.0_c_float) then
            shown = .false.
            return
        end if
        projected = [rect(1) + 0.5_c_float * (nx + 1.0_c_float) * rect(3), &
                     rect(2) + 0.5_c_float * (1.0_c_float - ny) * rect(4)]
    end subroutine project_canvas

end module engine_anchors
