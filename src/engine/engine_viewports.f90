! Eigene Aufträge je zusätzlichem Rechteck. Platz 1 sammelt wie das Hauptbild.
module engine_viewports
    use, intrinsic :: iso_c_binding, only: c_float
    use :: pixel_canvas, only: snap_camera, pixel_extent
    use :: engine_world, only: scene_pixels,smooth_scroll
    use :: engine_world, only: previous_camera, canvas_width, window_pixels, CAMERA_JUMP_SQUARED
    use :: renderer, only: camera_look, viewport_pixels
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: math3d, only: mixed_up
    use :: light_cells, only: light_data_used
    use :: renderer, only: camera_view, frame_scene, scene_renderer
    use :: engine_world, only: camera, viewport_camera, previous_viewport_camera, viewport_rect, viewport_active, view_camera, &
        collecting_viewport, dynamic_light, occlusion_on, shadows_on, light_grid
    use :: engine_scene, only: engine_collect_scene, engine_release_scene
    use :: engine_sky_models, only: mark_sky_batches
    use :: engine_camera_attach, only: place_camera_models
    use :: engine_light_layers, only: mark_frame_light_layers
    use :: engine_area_environment, only: mark_frame_areas
    use :: engine_world, only: matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot
    use :: api_ribbons, only: collect_ribbons
    use :: engine_gizmo, only: draw_gizmos
    use :: engine_highlight, only: draw_highlights
    use :: api_meshes, only: flush_mesh_edits
    implicit none
    private
    public :: collect_viewports, release_viewports, release_owned_scene
    type(frame_scene), save :: held(3)
    type(camera_view), save :: cameras(3)
    logical, save :: owned(3) = .false.
    ! Die Zusammenstellung des Hauptbilds gehört der Szene selbst (collect_viewports mit own), solange ein Bild der
    ! Szene allein aussteht. Nur der Aufrufer, der sie mit own angefordert hat, gibt sie vor seiner nächsten
    ! Zusammenstellung wieder frei; ein zweiter Sammler für ein Bild der Szene allein (eigener Puffer, ohne own) lässt
    ! sie stehen. Ein Bild der Szene allein darf sie nicht freigeben: Danach überschriebe die nächste Zusammenstellung
    ! ihre Zeiger, und die Kopien wären verloren.
    logical, save :: primary_owned = .false.
contains
    subroutine collect_viewports(renderer, aspect, scene, blend, own)
        type(scene_renderer), intent(inout) :: renderer
        real(c_float), intent(in) :: aspect, blend
        type(frame_scene), intent(inout) :: scene
        ! Der Aufrufer behält die Zusammenstellung über das Bild hinaus (ein Bild der Szene allein sammelt danach noch
        ! einmal und überschreibt die gemeinsamen Felder). Dann gehören die Felder der Szene selbst.
        logical, intent(in), optional :: own
        type(camera_view) :: saved_camera, saved_previous
        real(c_float) :: saved_rect(4)
        logical :: saved_active, saved_dynamic, saved_occlusion, saved_shadows, kept
        real(c_float) :: place_aspect
        integer :: i

        ! Netz aus dem Skript: Was Skripte seit dem letzten Bild geändert haben, geht vor Sicht- und Schattenauswahl
        ! hoch (Hülle, Vertex-Buffer). Ohne bearbeitete Netze kehrt der Aufruf sofort zurück.
        call flush_mesh_edits()
        kept = .false.
        if (present(own)) kept = own
        ! Nur der besitzende Aufrufer gibt die vorige Zusammenstellung frei. Ein Bild der Szene allein sammelt denselben
        ! Sammler mit eigenem Puffer und ohne own; gäbe es die Kopien des Hauptbilds dabei frei, gingen sie beim
        ! nächsten Sammeln ohne Freigabe verloren.
        if (present(own)) then
            if (primary_owned) then
                call drop_scene_arrays(scene)
                primary_owned = .false.
            end if
        end if
        if (.not. any(viewport_active(2:4)) .and. .not. any(owned)) then
            call collect_primary(aspect, scene, blend)
            if (kept) then
                call own_scene(scene)
                primary_owned = .true.
            end if
            return
        end if
        saved_dynamic = dynamic_light
        saved_occlusion = occlusion_on
        dynamic_light = .false.
        occlusion_on = .false.
        saved_camera = viewport_camera(1)
        saved_previous = previous_viewport_camera(1)
        saved_rect = viewport_rect(:, 1)
        saved_active = viewport_active(1)
        do i = 2, 4
            call release_one(i - 1)
            collecting_viewport = i
            if (.not. viewport_active(i)) then
                call draw_gizmos(aspect)
                call draw_highlights(aspect)
                cycle
            end if
            viewport_camera(1) = viewport_camera(i)
            previous_viewport_camera(1) = previous_viewport_camera(i)
            viewport_rect(:, 1) = viewport_rect(:, i)
            viewport_active(1) = .true.
            saved_shadows = shadows_on
            if (viewport_camera(i)%ortho) shadows_on = .false.
            ! In der Pixelansicht zeichnet der Renderer das Rechteck mit dem Seitenverhältnis seines internen Bildes;
            ! die Auswahl rechnet mit demselben (wie api_pick).
            place_aspect = view_aspect(i)
            call engine_collect_scene(place_aspect, held(i - 1), blend)
            ! Der Ringversatz des Tiefenfelds gehört zum Bild (engine_scene kennt ihn nicht).
            held(i - 1)%probe_ring = light_grid%ring_offset
            ! Lichtebenen in die Matrizen der Posen (vor own_scene, das sie kopiert).
            call mark_frame_light_layers(matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot)
            ! Umgebung je Bereich (danach, es ergänzt den Wert der Lichtebenen).
            call mark_frame_areas(held(i - 1), matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot, &
                                  view_camera%eye)
            call mark_sky_batches(held(i - 1))
            ! Bänder auch in den Rechtecken 2 bis 4, von hinten nach vorn für deren Kamera (der Renderer dreht sie zu
            ! ihr); own_scene kopiert die Einträge, bevor das nächste Rechteck sie überschreibt.
            call collect_ribbons(held(i - 1), view_camera%eye, blend)
            shadows_on = saved_shadows
            cameras(i - 1) = view_camera
            call own_scene(held(i - 1))
            owned(i - 1) = .true.
        end do
        dynamic_light = saved_dynamic
        occlusion_on = saved_occlusion
        collecting_viewport = 1
        viewport_camera(1) = saved_camera
        previous_viewport_camera(1) = saved_previous
        viewport_rect(:, 1) = saved_rect
        viewport_active(1) = saved_active
        call collect_primary(aspect, scene, blend)
        if (kept) then
            call own_scene(scene)
            primary_owned = .true.
        end if
        call renderer%set_extra_viewports(viewport_rect(:, 2:4), cameras, held, viewport_active(2:4))
    end subroutine collect_viewports

    subroutine collect_primary(aspect, scene, blend)
        real(c_float), intent(in) :: aspect, blend
        type(frame_scene), intent(inout) :: scene
        logical :: saved_shadows, presnap
        type(camera_view) :: saved_now, saved_before
        real(c_float) :: look(4,4), moved(3)

        saved_shadows = shadows_on
        if (viewport_active(1)) then
            if (viewport_camera(1)%ortho) shadows_on = .false.
        else if (camera%ortho) then
            shadows_on = .false.
        end if
        ! Ohne Subpixel-Scrollen zeigt das Bild die gerastete Kamera. Angeheftete Kästen, Welttext, Umrisse, Griffe und
        ! der Sichtquader entstehen in engine_collect_scene; deshalb rückt die Kamera vorher um den Rasterversatz ihres
        ! gemischten Standes (beide Stände gleich, die Mischung verschiebt sich mit) und danach zurück. Mit
        ! Subpixel-Scrollen zeigt das Bild den ungerasteten Stand (Rest beim Vergrößern), dort rückt nichts.
        presnap = .false.
        if (scene_pixels(3) > 0 .and. .not. smooth_scroll) then
            if (viewport_active(1)) then
                presnap = viewport_camera(1)%ortho
            else
                presnap = camera%ortho
            end if
        end if
        if (presnap) then
            if (viewport_active(1)) then
                saved_now = viewport_camera(1)
                saved_before = previous_viewport_camera(1)
                moved = snap_shift(viewport_camera(1), previous_viewport_camera(1), .false., aspect, blend)
                call move_camera(viewport_camera(1), moved)
                call move_camera(previous_viewport_camera(1), moved)
            else
                saved_now = camera
                saved_before = previous_camera
                moved = snap_shift(camera, previous_camera, .true., aspect, blend)
                call move_camera(camera, moved)
                call move_camera(previous_camera, moved)
            end if
        end if
        call engine_collect_scene(aspect, scene, blend)
        if (presnap) then
            if (viewport_active(1)) then
                viewport_camera(1) = saved_now
                previous_viewport_camera(1) = saved_before
            else
                camera = saved_now
                previous_camera = saved_before
            end if
        end if
        ! Der Ringversatz des Tiefenfelds gehört zum Bild (engine_scene kennt ihn nicht).
        scene%pixel_scroll=.false.
        scene%pixel_rest=0
        if (view_camera%ortho .and. scene_pixels(3)>0) then
            look=camera_look(view_camera)
            call snap_camera(view_camera%eye,view_camera%target,look(1:2,1:3), &
                             view_camera%ortho_height,[nint(aspect*scene_pixels(2)),scene_pixels(2)],scene%pixel_rest)
            scene%pixel_scroll=smooth_scroll
        end if
        scene%probe_ring = light_grid%ring_offset
        ! Was der Kamera folgt, steht in der Kamera dieses Bildes (vor own_scene, das die Matrizen kopiert).
        call place_camera_models(scene)
        ! Lichtebenen in die Matrizen der Posen (vor own_scene, das sie kopiert).
        call mark_frame_light_layers(matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot)
        ! Umgebung je Bereich (danach, es ergänzt den Wert der Lichtebenen).
        call mark_frame_areas(scene, matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot, view_camera%eye)
        ! Aufträge der Himmelsmodelle kennzeichnen, ihre Matrizen ohne Ort (vor own_scene, das sie kopiert).
        call mark_sky_batches(scene)
        ! Die Bänder des Bildes (Hauptbild, Rechteck 1, Fotos; ohne Band bleibt die Liste leer).
        call collect_ribbons(scene, view_camera%eye, blend)
        shadows_on = saved_shadows
    end subroutine collect_primary

    ! Seitenverhältnis, mit dem der Renderer das Rechteck place zeichnet: in der Pixelansicht das seines internen Bildes
    ! (Rechnung wie api_pick), sonst das des Rechtecks.
    function view_aspect(place) result(aspect)
        integer, intent(in) :: place
        real(c_float) :: aspect

        real(c_float) :: scale
        integer :: target(2), area(4), extent(2)

        aspect = viewport_rect(3, place) / viewport_rect(4, place)
        if (scene_pixels(3) <= 0) return
        scale = max(window_pixels, 1.0_c_float) / CANVAS_HEIGHT
        target = max(1, nint([canvas_width, CANVAS_HEIGHT] * scale))
        area = viewport_pixels(viewport_rect(:, place), target(1), target(2))
        extent = pixel_extent(scene_pixels, area(3:4))
        aspect = real(extent(1), c_float) / extent(2)
    end function view_aspect

    ! Versatz, um den snap_camera die Kamera des Bildes rücken wird, vorab aus dem gemischten Stand (dieselbe Mischung
    ! wie engine_collect_scene für Ort, Ziel, Rollen und, bei der Spielkamera, die orthografische Höhe). Die Achsen
    ! kommen aus dem gemischten Blick und der gemischten Hochachse (mixed_up wie dort); einen Rest durch die Hochachse
    ! senkrecht zum Blick (hinted_axes) gleicht das Rasten nach dem Zusammenstellen aus.
    function snap_shift(now, before, game_camera, aspect, blend) result(moved)
        type(camera_view), intent(in) :: now, before
        logical, intent(in) :: game_camera
        real(c_float), intent(in) :: aspect, blend
        real(c_float) :: moved(3)

        type(camera_view) :: guess
        real(c_float) :: look(4, 4), start(3), rest(2)

        guess = now
        if (blend < 1.0_c_float .and. sum((now%eye - before%eye)**2) < CAMERA_JUMP_SQUARED) then
            if (game_camera .and. now%ortho .and. before%ortho) &
                guess%ortho_height = now%ortho_height * blend + before%ortho_height * (1.0_c_float - blend)
            guess%eye = now%eye * blend + before%eye * (1.0_c_float - blend)
            guess%target = now%target * blend + before%target * (1.0_c_float - blend)
            guess%roll = now%roll * blend + before%roll * (1.0_c_float - blend)
            guess%up = mixed_up(now%up, before%up, blend)
        end if
        start = guess%eye
        look = camera_look(guess)
        call snap_camera(guess%eye, guess%target, look(1:2, 1:3), guess%ortho_height, &
                         [nint(aspect * scene_pixels(2)), scene_pixels(2)], rest)
        moved = guess%eye - start
    end function snap_shift

    subroutine move_camera(view, moved)
        type(camera_view), intent(inout) :: view
        real(c_float), intent(in) :: moved(3)

        view%eye = view%eye + moved
        view%target = view%target + moved
    end subroutine move_camera

    subroutine own_scene(scene)
        type(frame_scene), intent(inout) :: scene
        type(frame_scene) :: borrowed

        borrowed = scene
        nullify(scene%batches)
        if (associated(borrowed%batches)) allocate(scene%batches, source=borrowed%batches)
        nullify(scene%transforms)
        if (associated(borrowed%transforms)) allocate(scene%transforms, source=borrowed%transforms)
        nullify(scene%order)
        if (associated(borrowed%order)) allocate(scene%order, source=borrowed%order)
        nullify(scene%shadow_batches)
        if (associated(borrowed%shadow_batches)) allocate(scene%shadow_batches, source=borrowed%shadow_batches)
        ! Parameter je Exemplar des Schattens zeigen in ein Modulfeld, das die nächste Zusammenstellung überschreibt
        ! (und beim Wachsen freigibt); jedes gehaltene Rechteck braucht seine eigene Kopie.
        nullify(scene%shadow_params)
        if (associated(borrowed%shadow_params)) allocate(scene%shadow_params, source=borrowed%shadow_params)
        nullify(scene%uv_program_words)
        if (associated(borrowed%uv_program_words)) allocate(scene%uv_program_words, source=borrowed%uv_program_words)
        nullify(scene%uv_prepare)
        if (associated(borrowed%uv_prepare)) allocate(scene%uv_prepare, source=borrowed%uv_prepare)
        nullify(scene%light_data)
        if (associated(borrowed%light_data)) &
            allocate(scene%light_data, source=borrowed%light_data(:light_data_used(borrowed%light_data)))
        nullify(scene%sprite_data)
        if (associated(borrowed%sprite_data)) allocate(scene%sprite_data, source=borrowed%sprite_data)
        nullify(scene%sprite_group_first)
        if (associated(borrowed%sprite_group_first)) allocate(scene%sprite_group_first, source=borrowed%sprite_group_first)
        nullify(scene%sprite_group_count)
        if (associated(borrowed%sprite_group_count)) allocate(scene%sprite_group_count, source=borrowed%sprite_group_count)
        nullify(scene%sprite_group_image)
        if (associated(borrowed%sprite_group_image)) allocate(scene%sprite_group_image, source=borrowed%sprite_group_image)
        nullify(scene%world_glyph_data)
        if (associated(borrowed%world_glyph_data)) allocate(scene%world_glyph_data, source=borrowed%world_glyph_data)
        nullify(scene%world_texts)
        if (associated(borrowed%world_texts)) allocate(scene%world_texts, source=borrowed%world_texts)
        nullify(scene%line_data)
        if (associated(borrowed%line_data)) allocate(scene%line_data, source=borrowed%line_data)
        nullify(scene%ribbon_data)
        if (associated(borrowed%ribbon_data)) allocate(scene%ribbon_data, source=borrowed%ribbon_data)
        nullify(scene%decal_data)
        if (associated(borrowed%decal_data)) allocate(scene%decal_data, source=borrowed%decal_data)
        nullify(scene%decal_groups)
        if (associated(borrowed%decal_groups)) allocate(scene%decal_groups, source=borrowed%decal_groups)
    end subroutine own_scene

    ! Gibt die Felder frei, die own_scene für das Hauptbild angelegt hat (vor der nächsten Zusammenstellung).
    subroutine drop_scene_arrays(scene)
        type(frame_scene), intent(inout) :: scene

        if (associated(scene%batches)) deallocate(scene%batches)
        if (associated(scene%transforms)) deallocate(scene%transforms)
        if (associated(scene%order)) deallocate(scene%order)
        if (associated(scene%shadow_batches)) deallocate(scene%shadow_batches)
        if (associated(scene%shadow_params)) deallocate(scene%shadow_params)
        if (associated(scene%uv_program_words)) deallocate(scene%uv_program_words)
        if (associated(scene%uv_prepare)) deallocate(scene%uv_prepare)
        if (associated(scene%light_data)) deallocate(scene%light_data)
        if (associated(scene%sprite_data)) deallocate(scene%sprite_data)
        if (associated(scene%sprite_group_first)) deallocate(scene%sprite_group_first)
        if (associated(scene%sprite_group_count)) deallocate(scene%sprite_group_count)
        if (associated(scene%sprite_group_image)) deallocate(scene%sprite_group_image)
        if (associated(scene%world_glyph_data)) deallocate(scene%world_glyph_data)
        if (associated(scene%world_texts)) deallocate(scene%world_texts)
        if (associated(scene%line_data)) deallocate(scene%line_data)
        if (associated(scene%ribbon_data)) deallocate(scene%ribbon_data)
        if (associated(scene%decal_data)) deallocate(scene%decal_data)
        if (associated(scene%decal_groups)) deallocate(scene%decal_groups)
        nullify(scene%batches, scene%transforms, scene%order, scene%shadow_batches, scene%shadow_params)
        nullify(scene%uv_program_words, scene%uv_prepare, scene%light_data, scene%sprite_data)
        nullify(scene%sprite_group_first, scene%sprite_group_count, scene%sprite_group_image)
        nullify(scene%world_glyph_data, scene%world_texts, scene%line_data, scene%ribbon_data)
        nullify(scene%decal_data, scene%decal_groups)
    end subroutine drop_scene_arrays

    subroutine release_one(i)
        integer, intent(in) :: i
        if (.not. owned(i)) return
        call engine_release_scene(held(i))
        call drop_scene_arrays(held(i))
        owned(i) = .false.
    end subroutine release_one

    subroutine release_viewports()
        integer :: i
        do i = 1, 3
            call release_one(i)
        end do
    end subroutine release_viewports

    ! Gibt die Zusammenstellung frei, die der Szene selbst gehört (am Ende des Laufs). Ohne Besitzmarke bleibt die
    ! Szene, wie sie ist: Ihre Zeiger gehören dann dem Sammler, nicht dieser Kopie.
    subroutine release_owned_scene(scene)
        type(frame_scene), intent(inout) :: scene

        if (.not. primary_owned) return
        call drop_scene_arrays(scene)
        primary_owned = .false.
    end subroutine release_owned_scene
end module engine_viewports
