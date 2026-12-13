! Stellt zusammen, was der Renderer für einen Frame braucht: Modellmatrizen, die sichtbaren Entities nach Modell
! geordnet (aus Sicht der Kamera und je Schattenstufe der Sonne), die Zeichenaufträge je Materialteil und die Posen
! bewegter Modelle.
module engine_scene
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_int32_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: animation, only: pose_matrices, quaternion_matrix, slerp
    use :: parallel, only: chunk_count
    use :: models, only: ENVIRONMENT_DOUBLE, model, model_part
    use :: culling, only: frustum_planes
    use :: draw_order, only: arrange
    use :: engine_billboards, only: turn_to_camera, view_axes
    use :: math3d, only: cross, hinted_axes, inverse_affine, look_at, mixed_up, normalize, orthographic
    use :: math3d, only: look_at, perspective
    use :: pipelines, only: SHADOW_CASCADES, SHADOW_MAP_SIZE, SHADOW_VIEWS, SPOT_SHADOWS
    use :: renderer, only: camera_matrix, draw_batch, frame_scene
    use :: api_report, only: api_step_number
    use :: engine_culling, only: culling_collect
    use :: engine_world, only: occlusion_on
    ! Der Aufschlag des Bildes gilt nur bei gefangener Maus und nicht in der Pause der Entwicklung.
    use :: engine_world, only: mouse_capture_wanted, time_paused
    use :: engine_views, only: views_prepare_all, views_collect_all
    use :: engine_world, only: secondary_active
    use :: api_sky_time, only: prepare_sky_light, directional_shadow_direction
    use :: engine_light, only: engine_relight, light_settle_field
    use :: api_models, only: refresh_auto_detail
    use :: api_debug, only: collect_debug_lines
    use :: engine_highlight, only: draw_highlights
    use :: engine_gizmo, only: draw_gizmos
    use :: api_uv_programs, only: material_clock_values, shared_uv_programs, shared_uv_parts
    use :: engine_shadows, only: note_shadow_counts, shadow_lists_begin, tighten_shadow_list
    use :: engine_poses, only: conceals, concealed_nodes, entity_pose, entity_weights, watch_reaches
    use :: engine_world, only: reach_watch
    use :: meshes, only: MAX_MORPHS
    use :: engine_world, only: scene_pixels, pixel_bloom_requested
    use :: engine_world, only: scroll_clock
    use :: engine_world, only: batch_limit, detail_band, LIMIT_BATCHES, LIMIT_INSTANCES, LIMIT_POSES, LIMIT_SCATTER, &
        LIMIT_DECALS, LIMIT_SHADOW_BATCHES
    use :: engine_limits, only: grow_batches, limits_begin, limits_close, miss
    use :: engine_world, only: MAX_TEXTURE_SWAPS, swap_count, swap_entity, swap_marks, swap_part, swap_texture
    use :: engine_world, only: billboard_mode, billboards_used, lightmaps_on
    use :: engine_world, only: link_child, link_count, link_node, link_offset, link_parent
    use :: engine_world, only: stencil_mask_clear, stencil_mask_compare
    use :: engine_world, only: animation_clip, animation_fade, animation_fade_length, animation_from, animation_from_time, &
        animation_time, batch_count, batches, camera, CAMERA_JUMP_SQUARED, &
        ENTITY_CAPACITY, extra_used, frame_stamp, last_visible, light_color, light_cone, light_count, light_data, light_direction, light_grid, light_on, light_shadow, &
        light_position, light_range, lights, matrices, MAX_MODELS, model_bounds, model_centers, model_draw_distance, model_far, &
        model_far_distance, model_files, model_first, model_instances, node_list_count, node_list_first, order, &
        physics, POSE_CAPACITY, POSE_WORK_PER_THREAD, MAX_POSE_CHUNKS, pose_chunk_first, pose_job_entity, pose_job_model, pose_jobs, pose_slot, pose_stamp, pose_used, &
        previous_camera, scene_entities, shadow_batch_count, shadow_batches, &
        shadow_first, shadow_instances, shadow_reach, shadow_softness, shadow_strength, shadows_on, view_camera, &
        viewport_active, viewport_camera, previous_viewport_camera
    use :: engine_world, only: emitter_images, particles, sprite_data, sprite_group_count, sprite_group_emitter, sprite_group_first, &
        sprite_group_image, texture_files
    use :: engine_world, only: air, greenery, scatter_shown
    use :: engine_world, only: decal_data, decal_groups, decal_images, scene_decals
    use :: decals, only: MAX_GROUPS, MAX_SHOWN, decal_group
    use :: engine_decals, only: settle_decal_draws
    use :: scatter, only: FULL_SHARE, MAX_LAYERS
    use :: light_cells, only: CELL_SIZE, MAX_LIGHTS, fill_light_data, light_wave_time, light_stage_of
    use :: engine_world, only: color_lut_files
    use :: engine_world, only: view_effect
    use :: api_world_texts, only: collect_world_texts
    use :: engine_anchors, only: update_anchors
    use :: point_shadow, only: POINT_FACES, POINT_SHADOW_LIGHTS, POINT_SHADOW_VIEWS, point_field_origin
    use :: engine_display_gamma, only: display_gamma_value, display_gamma_ui
    use :: engine_color_vision, only: color_vision_kind, color_vision_mode, color_vision_strength, color_vision_ui
    use :: engine_point_shadows, only: point_atlas_height, point_first, point_instances, point_shadows_frame, &
        point_size, point_wanted
    use :: point_shadow, only: POINT_SPOT_LINEAR
    use :: api_uv_programs, only: material_clock_run, model_clock_mask, material_param_run, entity_param_words, &
        entity_extra_words, material_params_active, any_entity_material_params, entity_program_map_run, &
        entity_program_map_texture, entity_program_maps_active, any_entity_program_maps
    use :: uv_program_rules, only: UV_PART_PARAMS, UV_PART_EXTRA, UV_PART_COLOR, UV_PART_LIGHT
    use :: api_entity_blend, only: entity_blend_run, entity_blend_batch, entity_blends_active, any_entity_blends
    implicit none
    private

    public :: engine_collect_scene, engine_release_scene, scene_set_camera_look_per_frame, scene_camera_look_per_frame
    public :: scene_set_camera_look_sensitivity, scene_set_look_motion

    ! Blickrichtung je Bild (aus der Mausdrehung des Schritts) statt gemischt; die Lage mischt weiter.
    logical, save :: camera_look_per_frame = .false.
    ! Empfindlichkeit der Maus je Achse (Bogenmaß je Bildpunkt, mit dem Vorzeichen der Achse im Schritt) und die
    ! Neigungsgrenze, die die Steuerung dem Bild nennt; 0 heißt: kein Aufschlag, die Kamera steht wie im Schritt.
    real(c_float), save :: look_sensitivity(2) = 0.0_c_float, look_pitch_limit = 1.5707963_c_float
    ! Der Schritt, in dem die Steuerung die Empfindlichkeit zuletzt genannt hat. Der Aufschlag gilt nur für ihn:
    ! Eine ausgesetzte Steuerung nennt nichts mehr, dann dreht das Bild nicht weiter vor und springt nicht zurück.
    integer, save :: look_named_step = -1
    ! Mausbewegung seit dem letzten Schritt, die das Bild schon zeigen soll; der nächste Schritt verbraucht sie.
    real(c_float), save :: look_motion(2) = 0.0_c_float

    ! Durchsichtiges über Modelle hinweg ordnen (order_transparent): höchstens so viele Zeichenaufrufe entstehen
    ! dabei aus den durchsichtigen Aufträgen der Entities. Jenseits davon fasst draw_order%arrange die fernsten
    ! Exemplare wieder je Auftrag zusammen.
    integer, parameter :: BLEND_RUNS = 1024
    ! Arbeitsfelder dafür; sie wachsen bei Bedarf und bleiben über die Bilder hinweg.
    type(draw_batch), allocatable, save :: blend_templates(:)
    real(c_float), allocatable, save :: piece_distance(:)
    integer, allocatable, save :: piece_group(:), piece_entry(:), piece_sequence(:), piece_scratch(:)
    integer, allocatable, save :: run_first(:), run_count(:), run_group(:)
    ! Parameter und Zusatzvierer (Wörter 13..40) je Exemplar der Schattenaufträge mit Programm der
    ! Maske (frame_scene%shadow_params); gefüllt bis shadow_param_count.
    integer(c_int32_t), allocatable, target, save :: shadow_param_words(:, :)
    integer, save :: shadow_param_count = 0
    ! Meldung, dass ein Teil mit Maske wegen einer Würfelkarte je Entity den vollen Schatten wirft.
    logical, save :: shadow_cube_said = .false.

contains

    ! Vor Überschreiben oder am Ende des Hauptauftrags lösen; Fotos leihen denselben lebenden Auftrag.
    subroutine engine_release_scene(scene)
        type(frame_scene), intent(inout) :: scene
        call scene%looks%release(color_lut_files)
    end subroutine

    ! Verschiebung der Texturkoordinaten eines Materials in diesem Bild: Tempo mal Zeit, auf eine Kachel gekürzt.
    pure function scrolled(speed) result(shift)
        real(c_float), intent(in) :: speed(2)
        real(c_float) :: shift(2)

        shift = 0.0_c_float
        if (any(speed /= 0.0_c_float)) shift = real(modulo(real(speed, real64) * scroll_clock, 1.0_real64), c_float)
    end function scrolled

    ! Stellt zusammen, was der Renderer für diesen Frame braucht: Modellmatrizen aller Entities, die sichtbaren
    ! Entities nach Modell geordnet und pro Materialteil jedes sichtbaren Modells einen Zeichenauftrag.
    ! aspect ist das Seitenverhältnis des Ziels (Breite durch Höhe), nach dem sich der Sichtkegel richtet.
    ! blend zwischen 0 und 1: wie weit das Bild vom Stand zu Beginn des laufenden Schritts der Spiellogik (0) zum
    ! jetzigen (1) vorgerückt ist.
    subroutine engine_collect_scene(aspect, scene, blend)
        real(c_float), intent(in) :: aspect, blend
        type(frame_scene), intent(inout) :: scene

        integer :: model_index, part, slots, models, visible_total, shadow_total, light
        integer :: previous_shadow_texture, list_first, list_count, listed_node, chunks, chunk, job
        ! Die Entity eines Auftrags. Bei einem Teil an einem Knoten oder mit Haut trägt order Matrixnummern,
        ! nicht Entityplätze; die Entity der ersten Matrix liefert list_node_instances.
        integer :: node_entity, list_entity
        integer :: cascade, cascade_offset(SHADOW_VIEWS + POINT_SHADOW_VIEWS), listed, spot_light(SPOT_SHADOWS), &
            shadow_slot(MAX_LIGHTS)
        ! Punktlichter mit Schatten in diesem Bild (je Platz Licht, Wert im Lichtsatz, sechs Matrizen) und ihre
        ! Würfelflächen hinter den Ansichten der Strahler (Platz und Fläche je Ansicht).
        integer :: point_light(POINT_SHADOW_LIGHTS), point_codes(POINT_SHADOW_LIGHTS), point_views, point_slot, face
        integer :: view_slot(POINT_SHADOW_VIEWS), view_face(POINT_SHADOW_VIEWS), view_start, view_size, batch_start, point_missing
        real(c_float) :: point_matrices(4, 4, POINT_FACES, POINT_SHADOW_LIGHTS)
        integer :: layer, scatter_used, decal_group_count, blend_parts, swapped, group, range_first, range_count
        integer :: unplaced, batch_at, side_visible
        integer :: clock_end
        ! Läufe eines Schattenteils mit Programm der Maske (geteilt nach den Werten der Exemplare).
        integer :: run_next, run_end, mask_first, mask_count
        logical :: masked
        integer(c_int32_t) :: clock_route(2, 0:1), clock_mask(2), param_words(16), extra_words(12)
        type(decal_group) :: listed_decals(MAX_GROUPS)
        real(c_float) :: spin(4, 4), shift(4, 4), weight, directional_light(3), right(3), above(3)
        logical :: look_ahead

        ! Parallax: Stände der Teile nach geänderten Regeln, Höhen oder Modellen (sonst ein Vergleich).
        call model_files%refresh_parallax()
        call engine_release_scene(scene)
        scene = frame_scene()
        ! Das Ausgabegamma der Ansicht (bleibt bei Weltleeren und F5 stehen).
        scene%display_gamma = display_gamma_value()
        scene%display_gamma_ui = display_gamma_ui()
        ! Der Farbfilter bei Farbsehschwäche (bleibt wie das Gamma bei Weltleeren und F5 stehen).
        scene%color_vision = color_vision_kind()
        scene%color_vision_mode = color_vision_mode()
        scene%color_vision_strength = color_vision_strength()
        scene%color_vision_ui = color_vision_ui()
        slots = scene_entities%slot_count()
        models = min(model_files%count(), MAX_MODELS)
        batch_count = 0
        call limits_begin()
        visible_total = 0
        shadow_total = 0
        shadow_batch_count = 0
        shadow_param_count = 0
        ! Ob diese Welt überhaupt eine Schablonenmaske braucht (dann bekommt die Tiefe des Bildes eine
        ! Schablone). Ein markiertes Volumen zählt auch, wenn es gerade nicht im Blick liegt.
        scene%stencil_active = .false.
        do model_index = 1, models
            associate (shown => model_files%loaded_model(model_index))
                if (shown%stencil_volume > 0) scene%stencil_active = .true.
            end associate
        end do

        ! Kamera wie die Entities zwischen früherem und jetzigem Stand; ein großer Satz gilt als Schnitt. Mit einem
        ! aktiven viewport-Rechteck entsteht das Bild aus dessen eigener Kamera statt aus der des Spiels.
        view_camera = camera
        if (viewport_active(1)) then
            view_camera = viewport_camera(1)
            if (blend < 1.0_c_float .and. sum((viewport_camera(1)%eye - previous_viewport_camera(1)%eye)**2) < CAMERA_JUMP_SQUARED) then
                view_camera%eye = viewport_camera(1)%eye * blend + previous_viewport_camera(1)%eye * (1.0_c_float - blend)
                view_camera%target = viewport_camera(1)%target * blend + previous_viewport_camera(1)%target * (1.0_c_float - blend)
                view_camera%roll = viewport_camera(1)%roll * blend + previous_viewport_camera(1)%roll * (1.0_c_float - blend)
                ! Oben-Vektor nur mischen, wenn beide Stände einen haben (sonst gilt der jetzige); entgegengesetzte
                ! oder entartete Mischwerte nehmen den neuen.
                view_camera%up = mixed_up(viewport_camera(1)%up, previous_viewport_camera(1)%up, blend)
            end if
        else if (blend < 1.0_c_float .and. sum((camera%eye - previous_camera%eye)**2) < CAMERA_JUMP_SQUARED) then
            if (camera%ortho .and. previous_camera%ortho) &
                view_camera%ortho_height = camera%ortho_height * blend + previous_camera%ortho_height * (1.0_c_float - blend)
            view_camera%eye = camera%eye * blend + previous_camera%eye * (1.0_c_float - blend)
            view_camera%target = camera%target * blend + previous_camera%target * (1.0_c_float - blend)
            view_camera%roll = camera%roll * blend + previous_camera%roll * (1.0_c_float - blend)
            ! Oben-Vektor nur mischen, wenn beide Stände einen haben (sonst gilt der jetzige); entgegengesetzte
            ! oder entartete Mischwerte nehmen den neuen.
            view_camera%up = mixed_up(camera%up, previous_camera%up, blend)
        end if
        ! Die Blickrichtung des letzten Schritts sofort zeigen, den Standort weiter mischen. Der Schritt
        ! rechnet mit derselben Summe (die Lage der Figur folgt der Maus), das Bild hinkt ihr nicht nach. Nennt die
        ! Steuerung im letzten Schritt ihre Empfindlichkeit, dreht das Bild schon um die Mausbewegung seit diesem
        ! Schritt. Der Aufschlag gilt nur, wenn der nächste Schritt die Bewegung wirklich verbraucht: nicht bei
        ! freier Maus (Menü, Zeiger) und nicht in der Pause der Entwicklung, in der kein Schritt läuft. Die Angabe
        ! einer ausgesetzten Steuerung wird im nächsten Schritt alt und gilt dann nicht mehr.
        if (camera_look_per_frame) then
            look_ahead = look_named_step == api_step_number() .and. mouse_capture_wanted .and. .not. time_paused
            if (viewport_active(1)) then
                view_camera%target = per_frame_target(viewport_camera(1)%eye, viewport_camera(1)%target, view_camera%eye, look_ahead)
            else
                view_camera%target = per_frame_target(camera%eye, camera%target, view_camera%eye, look_ahead)
            end if
        end if
        ! Die Hochachse steht senkrecht auf dem Blick, den das Bild wirklich zeigt.
        if (any(view_camera%up /= 0.0_c_float) .and. norm2(view_camera%target - view_camera%eye) > 1.0e-9_c_float) then
            call hinted_axes(normalize(view_camera%target - view_camera%eye), view_camera%up, right, above)
            view_camera%up = above
        end if
        ! Indirektes Licht zur Laufzeit: ein Teil der Messpunkte um die Kamera bekommt eine neue Runde.
        call prepare_sky_light(real(blend, real64))
        directional_light=directional_shadow_direction()
        call engine_relight()
        slots = scene_entities%slot_count()
        call scene_entities%compute_matrices(matrices, blend)
        if (billboards_used) call face_camera(slots)
        call scene_entities%mark_shadeless(matrices)
        ! Beschriftungen und Kästen an Weltpunkten mit derselben gemischten Kamera und denselben Matrizen wie das
        ! Bild; die Ankerpunkte selbst gehen vor dem Sichtbarmachen der Szene (die Entity muss nur leben und sichtbar sein).
        call update_anchors(aspect)
        ! Rollende Kugeln und frei drehende Körper bekommen ihre Drehung aus der Physik vor die der Entity gesetzt,
        ! gemischt aus dem Stand vor dem Schritt und dem danach wie der Ort (sonst dreht sich bei mehr Bildern als
        ! Schritten alles in Stufen, und ein Glied ruckelt gegen seinen gemischten Ort).
        do part = 1, physics%dynamic_count
            model_index = physics%dynamic_list(part)
            if (model_index > slots) cycle
            if (.not. (physics%rolls(model_index) .or. physics%turns(model_index))) cycle
            weight = scene_entities%blend_weight(model_index, blend)
            if (weight < 1.0_c_float) then
                spin = quaternion_matrix(slerp(physics%previous_spin(:, model_index), physics%spin(:, model_index), weight))
            else
                spin = quaternion_matrix(physics%spin(:, model_index))
            end if
            matrices(1:3, 1:3, model_index) = matmul(spin(1:3, 1:3), matrices(1:3, 1:3, model_index))
        end do
        ! Automatische Detailstufen wechseln nach dem Öffnungswinkel der Kamera.
        call refresh_auto_detail()
        if (models > 0) then
            call scene_entities%find_visible(frustum_planes(camera_matrix(view_camera, aspect)), model_bounds(:models), &
                                             model_centers(:, :models), matrices, &
                                             order, model_first(:models), model_instances(:models), visible_total, &
                                             view_camera%eye, model_far(:models), model_far_distance(:models), &
                                             model_draw_distance(:models), band=detail_band)
        end if
        ! Zweite Liste für die Schattenkarte: alles, was aus Sicht der Sonne im beschatteten Bereich liegt.
        ! Das kann auch außerhalb des Bilds stehen und trotzdem einen Schatten hineinwerfen.
        scene%shadows = shadows_on .and. models > 0 .and. visible_total > 0
        if (secondary_active > 0) then
            call views_prepare_all(blend, side_visible)
            scene%shadow_map_only = .not. scene%shadows
            scene%shadows = shadows_on .and. models > 0 .and. (visible_total > 0 .or. side_visible > 0)
        end if
        if (occlusion_on) call culling_collect(aspect, models, slots, visible_total)
        ! Welche Entities dieses Bild wirklich zeichnet, merken (Zeit seit dem letzten Bild). Erst nach der
        ! Verdeckung: Was sie aus der Sichtliste nimmt, war in keinem Bildpunkt zu sehen, und eine Marke dort ließe
        ! das Alter einer verdeckten Entity nicht wachsen.
        block
            integer :: drawn, shown_model
            do shown_model = 1, models
                do drawn = model_first(shown_model) + 1, model_first(shown_model) + model_instances(shown_model)
                    call scene_entities%note_drawn(int(order(drawn)) + 1, api_step_number())
                end do
            end do
        end block
        shadow_slot = 0
        call shadow_lists_begin(aspect, models, slots, scene%shadows, directional_light)
        if (scene%shadows) then
            call sun_cascades(scene%shadow_matrix(:, :, :SHADOW_CASCADES), scene%shadow_texel, scene%shadow_depth, directional_light)
            call spot_views(view_camera%eye, spot_light, scene%shadow_matrix(:, :, SHADOW_CASCADES + 1:))
            do light = 1, SPOT_SHADOWS
                ! Strahler tragen ihr Feld plus POINT_SPOT_LINEAR; mesh.frag vergleicht mit dem Versatz, der
                ! linear mit dem Abstand wächst (kein Abheben dünner Dinge unter hohen Strahlern).
                if (spot_light(light) > 0) shadow_slot(spot_light(light)) = light + POINT_SPOT_LINEAR
            end do
            scene%shadow_strength = shadow_strength
            scene%shadow_softness = shadow_softness
            do cascade = 1, SHADOW_VIEWS
                cascade_offset(cascade) = visible_total + shadow_total
                shadow_instances(:models, cascade) = 0
                ! Ein Feld für Strahler, das gerade keiner braucht.
                if (cascade > SHADOW_CASCADES) then
                    if (spot_light(cascade - SHADOW_CASCADES) == 0) cycle
                end if
                call scene_entities%find_visible(frustum_planes(scene%shadow_matrix(:, :, cascade)), model_bounds(:models), &
                                                 model_centers(:, :models), matrices, &
                                                 order(cascade_offset(cascade) + 1:(1 + SHADOW_VIEWS) * ENTITY_CAPACITY), &
                                                 shadow_first(:models, cascade), shadow_instances(:models, cascade), listed, &
                                                 view_camera%eye, model_far(:models), model_far_distance(:models), &
                                                 model_draw_distance(:models), for_shadow=.true.)
                light = 0
                if (cascade > SHADOW_CASCADES) light = spot_light(cascade - SHADOW_CASCADES)
                call tighten_shadow_list(scene, cascade, light, cascade_offset(cascade), models, listed)
                ! listed reserviert die vollständige Liste: Der engere Test ändert nur first/count der Schatten,
                ! niemals den gemeinsamen Exemplarbuffer oder die Lage späterer Kamera-/Knoten-/Bewuchseinträge.
                shadow_total = shadow_total + listed
            end do
        end if
        ! Je gewähltem Punktlicht sechs Würfelflächen mit eigenen Listen hinter denen der Strahler. Ohne
        ! set-point-shadows läuft hier nichts.
        point_views = 0
        if (scene%shadows .and. point_wanted > 0) then
            call point_shadows_frame(point_light, point_codes, point_matrices)
            do point_slot = 1, POINT_SHADOW_LIGHTS
                if (point_light(point_slot) == 0) cycle
                shadow_slot(point_light(point_slot)) = point_codes(point_slot)
                do face = 1, POINT_FACES
                    point_views = point_views + 1
                    view_slot(point_views) = point_slot
                    view_face(point_views) = face
                    cascade = SHADOW_VIEWS + point_views
                    cascade_offset(cascade) = visible_total + shadow_total
                    point_instances(:models, point_views) = 0
                    if (cascade_offset(cascade) >= (1 + SHADOW_VIEWS) * ENTITY_CAPACITY) then
                        call miss(LIMIT_INSTANCES, 1, (1 + SHADOW_VIEWS) * ENTITY_CAPACITY)
                        cycle
                    end if
                    call scene_entities%find_visible(frustum_planes(point_matrices(:, :, face, point_slot)), &
                                                     model_bounds(:models), model_centers(:, :models), matrices, &
                                                     order(cascade_offset(cascade) + 1:(1 + SHADOW_VIEWS) * ENTITY_CAPACITY), &
                                                     point_first(:models, point_views), point_instances(:models, point_views), &
                                                     listed, view_camera%eye, model_far(:models), model_far_distance(:models), &
                                                     model_draw_distance(:models), for_shadow=.true., missing=point_missing)
                    if (point_missing > 0) call miss(LIMIT_INSTANCES, point_missing, (1 + SHADOW_VIEWS) * ENTITY_CAPACITY)
                    shadow_total = shadow_total + listed
                end do
            end do
        end if
        ! Dahinter entstehen die Listen und Matrizen für bewegte Modelle. Erst bekommt jedes sichtbare Exemplar
        ! eines bewegten Modells seinen Platz für die Matrizen (aus Sicht der Kamera wie der Sonne), dann werden
        ! die Posen auf mehreren Kernen gerechnet: Jede steht für sich und schreibt nur in ihren eigenen Platz.
        extra_used = visible_total + shadow_total
        pose_used = 0
        pose_jobs = 0
        frame_stamp = frame_stamp + 1
        do model_index = 1, models
            associate (shown => model_files%loaded_model(model_index))
                if (.not. allocated(shown%skeleton)) cycle
                call reserve_poses(model_index, shown%pose_size, model_first(model_index), model_instances(model_index), slots)
                if (.not. scene%shadows) cycle
                do cascade = 1, SHADOW_VIEWS
                    call reserve_poses(model_index, shown%pose_size, cascade_offset(cascade) + shadow_first(model_index, cascade), &
                                       shadow_instances(model_index, cascade), slots)
                end do
                do cascade = 1, point_views
                    call reserve_poses(model_index, shown%pose_size, &
                                       cascade_offset(SHADOW_VIEWS + cascade) + point_first(model_index, cascade), &
                                       point_instances(model_index, cascade), slots)
                end do
            end associate
        end do
        ! Stücke nach Arbeit: Jede Pose zählt mit ihren Matrizen (Knoten und Gelenke), ein Stück trägt mindestens
        ! POSE_WORK_PER_THREAD davon; die Grenzen liegen in Folge der Aufträge, jede Figur schreibt nur in ihre Matrizen.
        call split_pose_jobs(chunks)
        !$omp parallel do schedule(static) private(job) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            do job = pose_chunk_first(chunk), pose_chunk_first(chunk + 1) - 1
                call compute_pose(pose_job_entity(job), model_files%loaded_model(pose_job_model(job)), slots)
            end do
        end do
        ! Was an einem Knoten hängt, sitzt im Bild genau dort, wo der Knoten in diesem Bild ist (seine Entity folgt
        ! nur je Schritt der Spiellogik und hinkte sonst sichtbar nach). Ohne Pose in diesem Bild bleibt ihr Stand.
        do part = 1, link_count
            model_index = scene_entities%resolve(link_parent(part))
            chunk = scene_entities%resolve(link_child(part))
            if (model_index < 0 .or. chunk < 0 .or. model_index >= slots .or. chunk >= slots) cycle
            if (pose_stamp(model_index) /= frame_stamp .or. pose_slot(model_index) < 0) cycle
            ! Hat das Angehängte selbst ein Gerüst, steht seine Pose schon mit seiner bisherigen Matrix verrechnet
            ! da; zwischen zwei Schritten (blend unter 1) ist das die gemischte seiner Entity, die dem Knoten
            ! nachhinkt. Dann zieht die Pose mit um. Bei blend 1 gleichen sich beide bis auf die Rundung; dort
            ! bleibt die Pose, wie sie gerechnet ist.
            if (blend < 1.0_c_float) then
                if (pose_stamp(chunk) == frame_stamp .and. pose_slot(chunk) >= 0) then
                    shift = matrices(:, :, chunk + 1)
                    shift(4, :) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
                    shift = matmul(matmul(matrices(:, :, pose_slot(model_index) + link_node(part)), link_offset(:, :, part)), &
                                   inverse_affine(shift))
                    call rebase_pose(chunk, model_files%loaded_model(scene_entities%model_of(chunk + 1)), shift)
                end if
            end if
            matrices(:, :, chunk + 1) = matmul(matrices(:, :, pose_slot(model_index) + link_node(part)), &
                                               link_offset(:, :, part))
        end do
        ! Nur für Prüfungen (reach_shown_distance): wie weit geführte Ketten in diesem Bild von ihrem Ziel liegen.
        if (reach_watch) call watch_reaches(slots)
        ! Ausgeblendete Knoten, erst jetzt: Was an einem solchen Knoten hängt, hat ihn oben noch gefunden und bleibt
        ! zu sehen (eine Entity blendet man selbst aus), und die Gelenke einer Haut sind schon gerechnet.
        do job = 1, pose_jobs
            call conceal_pose(pose_job_entity(job), model_files%loaded_model(pose_job_model(job)))
        end do

        ! Durchsichtiges wird von hinten nach vorn gezeichnet. Ein einzelner durchsichtiger Teil im Bild ordnet
        ! dafür die Exemplare seines Modells; sind es mehrere, ordnet order_transparent danach alle zusammen.
        blend_parts = 0
        do model_index = 1, models
            if (model_instances(model_index) == 0) cycle
            associate (shown => model_files%loaded_model(model_index))
                if (shown%has_transparent_part) blend_parts = blend_parts + count(shown%parts%transparent)
                ! Getauschte Texturen teilen Aufträge; aus einem durchsichtigen Teil können so mehrere werden.
                if (shown%has_transparent_part .and. swap_count > 0) blend_parts = max(blend_parts, 2)
                if (shown%has_transparent_part .and. any(model_clock_mask(shown) /= 0)) blend_parts = max(blend_parts, 2)
                ! Eigene Parameter je Entity teilen einen durchsichtigen Teil in mehrere Aufträge.
                if (shown%has_transparent_part .and. any_entity_material_params(order, model_first(model_index), &
                    model_instances(model_index))) blend_parts = max(blend_parts, 2)
                ! Ebenso eine eigene Würfelkarte je Entity.
                if (shown%has_transparent_part .and. any_entity_program_maps(order, model_first(model_index), &
                    model_instances(model_index))) blend_parts = max(blend_parts, 2)
                ! Eine eigene Mischart je Entity teilt Läufe und kann einen deckenden Teil durchsichtig machen.
                if (any_entity_blends(order, model_first(model_index), model_instances(model_index))) &
                    blend_parts = max(blend_parts, 2)
            end associate
        end do
        do model_index = 1, models
            if (model_instances(model_index) == 0) cycle
            associate (shown => model_files%loaded_model(model_index))
                if (shown%has_transparent_part .and. blend_parts < 2) then
                    call scene_entities%sort_back_to_front( &
                        order(model_first(model_index) + 1:model_first(model_index) + model_instances(model_index)), &
                        view_camera%eye)
                end if
                ! Exemplare, denen ein Skript Texturen getauscht hat, stehen danach am Ende der Liste des Modells:
                ! Die übrigen teilen sich wie immer einen Auftrag je Teil (group 0), jedes von ihnen bekommt
                ! eigene Aufträge mit seinen Bildern.
                clock_mask = model_clock_mask(shown)
                swapped = 0
                if (swap_count > 0) call set_swapped_apart(model_first(model_index), model_instances(model_index), swapped)
                do group = 0, swapped
                    if (group == 0) then
                        range_first = model_first(model_index)
                        range_count = model_instances(model_index) - swapped
                    else
                        range_first = model_first(model_index) + model_instances(model_index) - swapped + group - 1
                        range_count = 1
                    end if
                    if (range_count == 0) cycle
                    clock_end = range_first + range_count
                    do while (range_first < clock_end)
                        range_count = clock_end - range_first
                        call material_clock_run(order, range_first, range_count, clock_mask, clock_route)
                        call material_param_run(order, range_first, range_count)
                        call entity_program_map_run(order, range_first, range_count)
                        call entity_blend_run(order, range_first, range_count)
                        ! POV-Modelle stehen nie im selben Auftrag wie die Welt (eigener Durchgang im Renderer).
                        call scene_entities%view_model_run(order, range_first, range_count)
                        listed_node = -1
                        do part = 1, size(shown%parts)
                            ! Ein Teil, von dem in einer Detailstufe nichts übrig ist.
                            if (shown%parts(part)%index_count == 0) cycle
                            list_first = range_first
                            list_count = range_count
                            if (shown%parts(part)%matrix_offset >= 0) then
                                ! Teile am selben Knoten oder mit derselben Haut teilen sich eine Liste.
                                if (shown%parts(part)%matrix_offset /= listed_node) then
                                    call list_node_instances(shown, range_first, range_count, shown%parts(part)%matrix_offset, &
                                                             node_entity)
                                    listed_node = shown%parts(part)%matrix_offset
                                end if
                                list_first = node_list_first
                                list_count = node_list_count
                            end if
                            if (list_count == 0) cycle
                            ! Ist der Vorrat auch nach dem Wachsen voll, fehlt dieser Teil im Bild; gezählt wird er.
                            if (.not. batch_room()) cycle
                            batch_count = batch_count + 1
                            ! Jeder Auftrag beginnt mit den Vorgaben: Was er nicht setzt, erbt er sonst von dem, der im
                            ! vorigen Bild an dieser Stelle stand (so bog sich Gras wie ein Baum, sobald sich die Liste
                            ! verschob).
                            batches(batch_count) = draw_batch()
                            associate (batch => batches(batch_count), source => shown%parts(part))
                                batch%mesh = shown%mesh
                                batch%first_index = source%first_index
                                batch%index_count = source%index_count
                                batch%texture = source%texture
                                ! Dieses eine Exemplar zeigt in manchen Teilen ein anderes Bild als sein Modell.
                                if (group > 0) then
                                    batch%texture = swapped_texture(int(order(range_first + 1)), part, source%texture)
                                end if
                                batch%normal_texture = source%normal_texture
                                batch%surface_texture = source%surface_texture
                                ! Lichtkarten gelten nur, solange sie eingeschaltet sind; sonst beleuchtet die Engine
                                ! selbst.
                                batch%lightmap = merge(source%lightmap, c_null_ptr, lightmaps_on)
                                batch%lightmap_scale = source%lightmap_scale
                            batch%environment = source%environment
                            batch%environment_strength = source%environment_strength
                            batch%environment_double = source%environment_mode == ENVIRONMENT_DOUBLE
                                batch%environment = source%environment
                                batch%environment_strength = source%environment_strength
                                batch%environment_double = source%environment_mode == ENVIRONMENT_DOUBLE
                                batch%base_color = source%base_color
                                batch%surface = source%surface
                                batch%emissive = source%emissive
                                batch%emissive_texture = source%emissive_texture
                                batch%emissive_mapped = source%emissive_mapped
                                batch%scatter = source%scatter
                                batch%coat = source%coat
                                batch%sheen = source%sheen
                                batch%specular = source%specular
                                batch%normal_scale = source%normal_scale
                                batch%occlusion_strength = source%occlusion_strength
                                batch%surface_ao = source%surface_ao
                                batch%specular_texture = source%specular_texture
                                batch%specular_color_texture = source%specular_color_texture
                                batch%specular_mapped = source%specular_mapped
                                batch%specular_color_mapped = source%specular_color_mapped
                                batch%model_index = model_index
                                batch%uv_shift = scrolled(source%uv_scroll)
                                batch%uv_program = source%uv_program
                                ! Gesetzte Parameter dieser Entity ersetzen die ihrer Materialregel.
                                ! Ebenso die zusätzlichen Materialvierer (dyn 0..2) dieses Teils.
                                if (material_params_active()) then
                                    ! Die Angaben gehören der Entity der Liste; bei einem Knoten- oder
                                    ! Hautteil nennt order(…) eine Matrixnummer, dort gilt die Entity der ersten
                                    ! Matrix. Der Lauf ist geteilt, alle Exemplare tragen dieselben Angaben.
                                    list_entity = int(order(list_first + 1))
                                    if (shown%parts(part)%matrix_offset >= 0) list_entity = node_entity
                                    param_words = batch%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15)
                                    if (entity_param_words(list_entity, part, param_words)) &
                                        batch%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15) = param_words
                                    extra_words = batch%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11)
                                    if (entity_extra_words(list_entity, part, extra_words)) &
                                        batch%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11) = extra_words
                                end if
                                batch%uv_clock_route = clock_route
                                batch%dependent = source%dependent
                                ! Eine eigene Würfelkarte dieser Entity ersetzt das gemeinsame Cube-Array
                                ! beider Plätze; der Samplerzustand bleibt der des Teils.
                                if (entity_program_maps_active()) then
                                    list_entity = int(order(list_first + 1))
                                    if (shown%parts(part)%matrix_offset >= 0) list_entity = node_entity
                                    call entity_program_map_texture(list_entity, part, source, &
                                                                    batch%dependent%cube_texture)
                                end if
                                ! Parallax: Höhe und Werte des Teils; ob er POM bekommt, entscheidet der Renderer.
                                batch%parallax = source%parallax
                                batch%transparent = source%transparent
                                batch%additive = source%additive
                                batch%destination_blend = source%destination_blend
                                ! Eine eigene Mischart dieser Entity (der Lauf ist geteilt, alle Exemplare
                                ! tragen dieselbe; bei Knoten- und Hautteilen die Entity der ersten Matrix).
                                if (entity_blends_active()) then
                                    list_entity = int(order(list_first + 1))
                                    if (shown%parts(part)%matrix_offset >= 0) list_entity = node_entity
                                    call entity_blend_batch(list_entity, part, source, batch)
                                end if
                                ! Volumen und geprüfte Beiträge (der Vergleich ist je Maske schaltbar).
                                batch%stencil_volume = shown%stencil_volume
                                batch%stencil_mask = shown%stencil_gate
                                if (batch%stencil_mask > 0) then
                                    if (.not. stencil_mask_compare(batch%stencil_mask)) batch%stencil_mask = 0
                                end if
                                batch%center = source%center
                                batch%skinned = source%skinned
                                batch%weights_offset = source%weights_offset
                                ! Teile, die sich im Wind wiegen (Knoten wind im Material): Je höher über
                                ! dem Fuß, desto weiter, gemessen an der Höhe des Modells.
                                batch%sway = merge(0.0_c_float, source%sway, source%skinned)
                                batch%sway_height = model_centers(2, model_index) + model_bounds(model_index)
                                batch%nature = 0.0_c_float
                                batch%fade_far = 0.0_c_float
                                ! Das Kennzeichen gilt für den ganzen Lauf (view_model_run hat ihn geteilt).
                                batch%view_model = scene_entities%view_model_of(int(order(list_first + 1)) + 1)
                                if (shown%parts(part)%matrix_offset >= 0) &
                                    batch%view_model = scene_entities%view_model_of(node_entity + 1)
                                if (batch%view_model) scene%has_view_model = .true.
                                batch%first_instance = list_first
                                batch%instance_count = list_count
                            end associate
                        end do
                        range_first = range_first + range_count
                    end do
                end do
            end associate
        end do

        if (blend_parts >= 2) call order_transparent()

        ! Bewuchs und Kleinkram: Die Matrizen der Exemplare im Blick kommen hinter die der Posen, je Schicht ein
        ! Abschnitt der Liste und ein Auftrag je Materialteil. Sie werfen keinen Schatten.
        scatter_shown = 0
        do layer = 1, MAX_LAYERS
            if (.not. greenery%layers(layer)%used .or. greenery%layers(layer)%model > models) cycle
            scatter_used = slots + pose_used + scatter_shown
            call greenery%collect(layer, frustum_planes(camera_matrix(view_camera, aspect)), view_camera%eye, matrices, &
                                  scatter_used, listed, unplaced)
            if (unplaced > 0) call miss(LIMIT_SCATTER, unplaced, size(matrices, 3))
            if (listed > size(order) - extra_used) then
                call miss(LIMIT_INSTANCES, listed - max(size(order) - extra_used, 0), size(order))
                listed = size(order) - extra_used
            end if
            if (listed <= 0) cycle
            do part = 1, listed
                order(extra_used + part) = int(slots + pose_used + scatter_shown + part - 1, c_int32_t)
            end do
            associate (shown => model_files%loaded_model(greenery%layers(layer)%model))
                do part = 1, size(shown%parts)
                    if (shown%parts(part)%matrix_offset >= 0) cycle
                    if (.not. batch_room()) cycle
                    batch_count = batch_count + 1
                    ! Jeder Auftrag beginnt mit den Vorgaben: Was er nicht setzt, erbt er sonst von dem, der im vorigen
                    ! Bild an dieser Stelle stand (so bog sich Gras wie ein Baum, sobald sich die Liste verschob).
                    batches(batch_count) = draw_batch()
                    associate (batch => batches(batch_count), source => shown%parts(part))
                        batch%mesh = shown%mesh
                        batch%first_index = source%first_index
                        batch%index_count = source%index_count
                        batch%texture = source%texture
                        batch%normal_texture = source%normal_texture
                        batch%surface_texture = source%surface_texture
                        ! Lichtkarten gelten nur, solange sie eingeschaltet sind; sonst beleuchtet die Engine selbst.
                        batch%lightmap = merge(source%lightmap, c_null_ptr, lightmaps_on)
                        batch%lightmap_scale = source%lightmap_scale
                        batch%base_color = source%base_color
                        batch%surface = source%surface
                        batch%emissive = source%emissive
                        batch%emissive_texture = source%emissive_texture
                        batch%emissive_mapped = source%emissive_mapped
                        batch%scatter = source%scatter
                        batch%coat = source%coat
                        batch%sheen = source%sheen
                        batch%specular = source%specular
                        batch%normal_scale = source%normal_scale
                        batch%occlusion_strength = source%occlusion_strength
                        batch%surface_ao = source%surface_ao
                        batch%specular_texture = source%specular_texture
                        batch%specular_color_texture = source%specular_color_texture
                        batch%specular_mapped = source%specular_mapped
                        batch%specular_color_mapped = source%specular_color_mapped
                        batch%model_index = greenery%layers(layer)%model
                        batch%uv_shift = scrolled(source%uv_scroll)
                        batch%uv_program = source%uv_program
                        batch%dependent = source%dependent
                        batch%transparent = source%transparent
                        batch%additive = source%additive
                        batch%destination_blend = source%destination_blend
                        batch%center = source%center
                        batch%skinned = source%skinned
                        batch%weights_offset = source%weights_offset
                        batch%sway = source%sway
                        batch%nature = [greenery%layers(layer)%vary, greenery%layers(layer)%foot, &
                                        greenery%layers(layer)%foot_height]
                        batch%fade_far = greenery%layers(layer)%far
                        batch%fade_full = FULL_SHARE
                        batch%separate_camera = .true.
                        batch%first_instance = extra_used
                        batch%instance_count = listed
                    end associate
                end do
            end associate
            extra_used = extra_used + listed
            scatter_shown = scatter_shown + listed
        end do

        ! Aufträge für die Schattenkarte, Stufe für Stufe: nur Deckendes.
        scene%shadow_first = 0
        scene%shadow_count = 0
        ! Hinter den Ansichten der Strahler folgen die Würfelflächen der Punktlichter (point_views, sonst 0).
        if (point_views > 0) then
            allocate (scene%point_first(point_views), scene%point_count(point_views), scene%point_origin(2, point_views), &
                      scene%point_matrix(4, 4, point_views))
            scene%point_views = point_views
            scene%point_field_size = point_size
            do cascade = 1, point_views
                scene%point_matrix(:, :, cascade) = point_matrices(:, :, view_face(cascade), view_slot(cascade))
                call point_field_origin(view_slot(cascade), view_face(cascade), point_size, scene%point_origin(1, cascade), &
                                        scene%point_origin(2, cascade))
            end do
        end if
        scene%point_height = point_atlas_height
        do cascade = 1, merge(SHADOW_VIEWS + point_views, 0, scene%shadows)
            previous_shadow_texture = 0
            batch_start = shadow_batch_count
            do model_index = 1, models
                if (cascade <= SHADOW_VIEWS) then
                    view_start = shadow_first(model_index, cascade)
                    view_size = shadow_instances(model_index, cascade)
                else
                    view_start = point_first(model_index, cascade - SHADOW_VIEWS)
                    view_size = point_instances(model_index, cascade - SHADOW_VIEWS)
                end if
                if (view_size == 0) cycle
                associate (shown => model_files%loaded_model(model_index))
                    ! Ein Schablonenvolumen ist keine Fläche des Bildes und wirft keinen Schatten.
                    if (shown%stencil_volume > 0) cycle
                    listed_node = -1
                    do part = 1, size(shown%parts)
                        ! Durchsichtiges wirft keinen Schatten.
                        if (shown%parts(part)%transparent) cycle
                        if (shown%parts(part)%index_count == 0) cycle
                        ! Ein ausgestanzter Teil mit wirksamer Maske stanzt mit ihrem Programm auch den
                        ! Schatten aus. Sein Lauf teilt sich wie im Bild nach den gelesenen Werten der Exemplare
                        ! (Uhrbindung), auch bei Knoten und Haut; sonst ein Lauf. Parameter und Zusatzvierer
                        ! reisen je Exemplar (shadow_instance_params) und teilen den Lauf nicht. Ebenso
                        ! ein gerasterter Teil mit Kabel an der Deckkraft (surface(4) = DITHER_CUTOFF, shadow_mask.frag).
                        masked = shown%parts(part)%shadow_word /= 0 .and. shown%parts(part)%surface(4) > 0.0_c_float
                        if (masked) clock_mask = model_clock_mask(shown)
                        run_end = cascade_offset(cascade) + view_start + view_size
                        run_next = cascade_offset(cascade) + view_start
                        runs: do while (run_next < run_end)
                        list_first = run_next
                        list_count = run_end - run_next
                        clock_route = 0
                        if (masked) then
                            call material_clock_run(order, list_first, list_count, clock_mask, clock_route)
                        end if
                        run_next = list_first + list_count
                        mask_first = list_first
                        mask_count = list_count
                        if (shown%parts(part)%matrix_offset >= 0) then
                            if (masked .or. shown%parts(part)%matrix_offset /= listed_node) then
                                call list_node_instances(shown, list_first, list_count, shown%parts(part)%matrix_offset, &
                                                         node_entity)
                                listed_node = merge(-1, shown%parts(part)%matrix_offset, masked)
                            end if
                            list_first = node_list_first
                            list_count = node_list_count
                        end if
                        if (list_count == 0) cycle runs
                        ! Ein Teil, der an den vorigen Auftrag derselben Ansicht anschließt, verlängert ihn: Der
                        ! Schatten braucht vom Material nur, ob und womit es ausstanzt.
                        if (shadow_batch_count > batch_start) then
                            if (continues(shadow_batches(shadow_batch_count), model_index, shown%parts(part), list_first, &
                                          list_count, previous_shadow_texture, texture_files%has_device())) then
                                shadow_batches(shadow_batch_count)%index_count = &
                                    shadow_batches(shadow_batch_count)%index_count + shown%parts(part)%index_count
                                cycle runs
                            end if
                        end if
                        ! Ist der Vorrat auch nach dem Wachsen voll, wirft dieser Teil keinen Schatten; gezählt wird er.
                        if (shadow_batch_count == size(shadow_batches)) then
                            call grow_batches(shadow_batches, shadow_batch_count, SHADOW_VIEWS * batch_limit)
                            if (shadow_batch_count == size(shadow_batches)) then
                                call miss(LIMIT_SHADOW_BATCHES, 1, size(shadow_batches))
                                cycle runs
                            end if
                        end if
                        shadow_batch_count = shadow_batch_count + 1
                        shadow_batches(shadow_batch_count) = draw_batch()
                        shadow_batches(shadow_batch_count)%mesh = shown%mesh
                        shadow_batches(shadow_batch_count)%model_index = model_index
                        shadow_batches(shadow_batch_count)%first_index = shown%parts(part)%first_index
                        shadow_batches(shadow_batch_count)%index_count = shown%parts(part)%index_count
                        shadow_batches(shadow_batch_count)%transparent = .false.
                        ! Für ausgestanzte Materialien liest der Schatten die Deckkraft aus dem Bild.
                        previous_shadow_texture = shown%parts(part)%texture_ids(1)
                        shadow_batches(shadow_batch_count)%texture = shown%parts(part)%texture
                        shadow_batches(shadow_batch_count)%base_color = shown%parts(part)%base_color
                        shadow_batches(shadow_batch_count)%surface = shown%parts(part)%surface
                        shadow_batches(shadow_batch_count)%skinned = shown%parts(part)%skinned
                        shadow_batches(shadow_batch_count)%weights_offset = shown%parts(part)%weights_offset
                        shadow_batches(shadow_batch_count)%first_instance = list_first
                        shadow_batches(shadow_batch_count)%instance_count = list_count
                        if (masked) then
                            list_entity = int(order(list_first + 1))
                            if (shown%parts(part)%matrix_offset >= 0) list_entity = node_entity
                            call shadow_mask_batch(shadow_batches(shadow_batch_count), shown%parts(part), part, &
                                                   list_entity, clock_route)
                            call shadow_instance_params(shadow_batches(shadow_batch_count), shown%parts(part), part, &
                                                        mask_first, mask_count, shown%parts(part)%matrix_offset >= 0)
                        end if
                        end do runs
                    end do
                end associate
            end do
            if (cascade <= SHADOW_VIEWS) then
                scene%shadow_first(cascade) = batch_start
                scene%shadow_count(cascade) = shadow_batch_count - batch_start
            else
                scene%point_first(cascade - SHADOW_VIEWS) = batch_start
                scene%point_count(cascade - SHADOW_VIEWS) = shadow_batch_count - batch_start
            end if
        end do
        scene%shadow_batches => shadow_batches(:shadow_batch_count)
        if (shadow_param_count > 0) then
            scene%shadow_params => shadow_param_words(:, :shadow_param_count)
        else
            nullify(scene%shadow_params)
        end if
        call note_shadow_counts(scene, models)

        ! Punktlichter und Strahler: in das Gitter um die Kamera sortiert.
        call fill_light_data(light_position, light_color, light_range, light_direction, light_cone, light_on, light_count, &
                             view_camera%eye, light_data, lights%light_cells(1:2), lights%point_count, shadow_slot)
        lights%light_cells(3:4) = [CELL_SIZE, light_data(1)]
        ! Die Zeit des Bildes für die Lichtwellen (light_cells.f90).
        lights%light_wave_time = light_wave_time()
        scene%light_data => light_data
        call particles%fill(sprite_data, scene%sprite_count, sprite_group_first, sprite_group_count, sprite_group_emitter, &
                            scene%sprite_groups)
        do part = 1, scene%sprite_groups
            sprite_group_image(part) = texture_files%white()
            if (sprite_group_emitter(part) > 0) sprite_group_image(part) = emitter_images(sprite_group_emitter(part))
        end do
        scene%sprite_group_first => sprite_group_first
        scene%sprite_group_count => sprite_group_count
        scene%sprite_group_image => sprite_group_image
        scene%sprite_data => sprite_data
        ! Welttext: Ort und Achsen je Text aus den gemischten Matrizen dieses Bildes; ohne Text nichts.
        call collect_world_texts(scene, view_camera%eye, view_camera%target)
        scene%border = view_effect%border
        scene%view_blur = view_effect%blur
        scene%afterimage = view_effect%afterimage
        scene%afterimage_stamp = view_effect%stamp
        scene%lights = lights
        if (scene_pixels(3) > 0) then
            scene%lights%occlusion_strength = 0
            scene%lights%reflection_strength = 0
            scene%lights%edge_filter = 0
            scene%lights%sharpening = 0
            if (.not. pixel_bloom_requested) scene%lights%bloom_strength = 0
        end if
        call scene%looks%hold(color_lut_files,lights%color%lut_handles)
        call light_settle_field()
        scene%probes = light_grid%loaded
        scene%probe_field = light_grid%field_shown
        scene%probe_field_texture = light_grid%field_texture
        scene%probe_texture = light_grid%texture
        scene%probe_sampler = light_grid%sampler
        scene%probe_origin = light_grid%origin
        scene%probe_spacing = light_grid%spacing
        scene%probe_counts = light_grid%counts

        ! Decals im Blick, als Zahlenreihe und in Gruppen mit ihren Bildern.
        call scene_decals%fill(frustum_planes(camera_matrix(view_camera, aspect)), view_camera%eye, decal_data, &
                               scene%decal_count, listed_decals, decal_group_count, unplaced)
        if (unplaced > 0) call miss(LIMIT_DECALS, unplaced, MAX_SHOWN)
        ! Bild, Mischart und Material je Gruppe (engine_decals.f90).
        call settle_decal_draws(listed_decals, decal_group_count, decal_groups)
        scene%decal_data => decal_data
        scene%decal_groups => decal_groups(:decal_group_count)
        ! Welche Masken dieses Bild aufbaut und ob sie vorher gelöscht werden.
        if (scene%stencil_active) then
            do batch_at = 1, batch_count
                if (batches(batch_at)%stencil_volume > 0) &
                    scene%stencil_mask_used(batches(batch_at)%stencil_volume) = .true.
                if (batches(batch_at)%stencil_mask > 0) &
                    scene%stencil_mask_used(batches(batch_at)%stencil_mask) = .true.
            end do
            scene%stencil_mask_clear = stencil_mask_clear
        end if
        scene%batches => batches(:batch_count)
        scene%wind = [air%flow, air%gusts, air%travel]
        scene%flutter = air%flutter
        ! UV-Programme: Uhren dieses Bildes und der Vorrat; alle Ansichten und Fotos sehen denselben Stand.
        scene%uv_clocks = material_clock_values()
        call shared_uv_programs(scene%uv_program_words, scene%uv_program_version)
        call shared_uv_parts(scene%uv_prepare, scene%uv_prepare_version)
        scene%transforms => matrices(:, :, :slots + pose_used + scatter_shown)
        scene%order => order(:extra_used)
        last_visible = visible_total
        ! Linien der Debug-Ansichten; sie brauchen die Matrizen und Posen dieses Bildes.
        call collect_debug_lines(scene)
        ! Umrisse der markierten Entities in die Zeichenliste der Oberfläche; ohne Markierung geschieht nichts.
        call draw_highlights(aspect)
        ! Griffe des Editors, über der Szene und den Umrissen; ohne sichtbaren Griff geschieht nichts.
        call draw_gizmos(aspect)
        ! Was in diesem Bild keinen Platz fand, zählt mit und steht gedrosselt im Terminal.
        call limits_close()
        if (secondary_active > 0) call views_collect_all(scene, shadow_slot)
    end subroutine engine_collect_scene

    ! Ob ein weiterer Zeichenauftrag Platz hat. Ist der Vorrat voll, wächst er (bis batch_limit); geht auch das
    ! nicht mehr, zählt der Aufruf einen fehlenden Auftrag.
    function batch_room() result(room)
        logical :: room

        if (batch_count == size(batches)) call grow_batches(batches, batch_count, batch_limit)
        room = batch_count < size(batches)
        if (.not. room) call miss(LIMIT_BATCHES, 1, size(batches))
    end function batch_room

    ! Ob der Teil part des Modells model_index mit der Liste (first, count) den Schattenauftrag previous fortsetzt:
    ! dasselbe Netz, dieselben Exemplare, dieselbe Art (schlicht, Haut, ausgestanzt mit demselben Bild und derselben
    ! Schwelle, dieselben Gewichte der Verformungen), und seine Indizes schließen an die des Auftrags an. Dann
    ! zeichnet ein Auftrag über beide Bereiche dieselben Dreiecke in derselben Folge.
    ! Der Schattenauftrag eines Teils mit Programm der Maske bekommt die Wörter des Bildes (Karten- und
    ! Eckpunktplätze, Uhren, Parameter und Zusatzvierer, diese wie im Bild je Entity des Laufs ersetzt), mit dem Wort 9
    ! des Schattens (shadow_word: Platz des Programms der Maske), dazu Uhrbindung, Programmkarten und die Teilkarten, die
    ! map k liest. Der Renderer erkennt ihn am Wort 9.
    subroutine shadow_mask_batch(batch, source, part, entity, route)
        type(draw_batch), intent(inout) :: batch
        type(model_part), intent(in) :: source
        integer, intent(in) :: part, entity
        integer(c_int32_t), intent(in) :: route(2, 0:1)
        integer(c_int32_t) :: words(16), extra(12)

        batch%uv_program = source%uv_program
        batch%uv_program(UV_PART_COLOR) = source%shadow_word
        ! Das Lichtprogramm zählt im Schatten nicht; ohne sein Wort findet die Maske ihre
        ! spezialisierte Pipeline (Familie spec/proc/short) unabhängig vom Licht des Teils.
        batch%uv_program(UV_PART_LIGHT) = 0
        if (material_params_active()) then
            words = batch%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15)
            if (entity_param_words(entity, part, words)) batch%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15) = words
            extra = batch%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11)
            if (entity_extra_words(entity, part, extra)) batch%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11) = extra
        end if
        batch%uv_clock_route = route
        batch%dependent = source%dependent
        batch%normal_texture = source%normal_texture
        batch%surface_texture = source%surface_texture
        batch%specular_texture = source%specular_texture
        batch%specular_color_texture = source%specular_color_texture
        batch%emissive_texture = source%emissive_texture
        batch%specular_mapped = source%specular_mapped
        batch%specular_color_mapped = source%specular_color_mapped
        batch%emissive_mapped = source%emissive_mapped
    end subroutine shadow_mask_batch

    ! Spalten der Parameter je Exemplar eines Schattenauftrags mit Programm der Maske (Wörter 13..40 des
    ! Teils, gesetzte Vierer der Entity darüber), in der Folge seiner Exemplare; batch%param_first nennt die erste. Die
    ! Entities stehen in order(first + 1:first + count), bei Knoten und Haut nur die mit Pose (wie list_node_instances).
    subroutine shadow_instance_params(batch, source, part, first, count, node)
        type(draw_batch), intent(inout) :: batch
        type(model_part), intent(in) :: source
        integer, intent(in) :: part, first, count
        logical, intent(in) :: node
        integer(c_int32_t), allocatable :: larger(:, :)
        integer(c_int32_t) :: words(16), extra(12)
        integer :: i, entity, written
        logical :: active, changed, cubes
        type(c_ptr) :: cube

        if (.not. allocated(shadow_param_words)) allocate (shadow_param_words(28, 256))
        if (shadow_param_count + batch%instance_count > size(shadow_param_words, 2)) then
            allocate (larger(28, max(2 * size(shadow_param_words, 2), shadow_param_count + batch%instance_count)))
            larger(:, :shadow_param_count) = shadow_param_words(:, :shadow_param_count)
            call move_alloc(larger, shadow_param_words)
        end if
        batch%param_first = shadow_param_count
        active = material_params_active()
        cubes = entity_program_maps_active()
        written = 0
        ! Dieselbe Folge wie list_node_instances: Ist dort der Vorrat voll, fehlen die übrigen Entities am Ende der
        ! Liste (instance_count ist die Zahl der gelisteten); das Ende bei written == instance_count bildet das nach
        ! (sonst verschöben sich die Spalten).
        do i = first + 1, first + count
            if (written == batch%instance_count) exit
            entity = int(order(i))
            if (node) then
                if (pose_stamp(entity) /= frame_stamp .or. pose_slot(entity) < 0) cycle
            end if
            words = source%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15)
            extra = source%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11)
            if (active) then
                changed = entity_param_words(entity, part, words)
                changed = entity_extra_words(entity, part, extra)
            end if
            ! Eine Würfelkarte je Entity gibt es im Schatten nicht (die Exemplare teilen die Bindungen des Auftrags);
            ! der Auftrag wirft wie bei Kamerabezogenem an der Maske den Schatten ohne Maske (mit
            ! Alpha der Farbkarte ausgestanzt, sonst voll; derselbe Rückfall wie ohne Pipeline der Maske).
            if (cubes) then
                cube = source%dependent%cube_texture
                call entity_program_map_texture(entity, part, source, cube)
                if (c_associated(cube) .and. .not. c_associated(cube, source%dependent%cube_texture)) then
                    if (.not. shadow_cube_said) then
                        shadow_cube_said = .true.
                        print '(a)', 'Schatten: Ein Teil mit Maske hat eine Würfelkarte je Entity ' // &
                            '(set-entity-program-map); er wirft den Schatten ohne Maske (Alpha der Farbkarte, sonst voll).'
                    end if
                    batch%uv_program(UV_PART_COLOR) = 0
                    batch%param_first = 0
                    return
                end if
            end if
            written = written + 1
            shadow_param_words(:16, shadow_param_count + written) = words
            shadow_param_words(17:, shadow_param_count + written) = extra
        end do
        ! Fehlende Spalten (voller Vorrat beim Listen der Knoten) bekommen die Werte des Teils.
        do i = written + 1, batch%instance_count
            shadow_param_words(:16, shadow_param_count + i) = source%uv_program(UV_PART_PARAMS:UV_PART_PARAMS + 15)
            shadow_param_words(17:, shadow_param_count + i) = source%uv_program(UV_PART_EXTRA:UV_PART_EXTRA + 11)
        end do
        shadow_param_count = shadow_param_count + batch%instance_count
    end subroutine shadow_instance_params

    pure function continues(previous, model_index, part, first, count, previous_texture, has_device) result(joins)
        type(draw_batch), intent(in) :: previous
        integer, intent(in) :: model_index, first, count, previous_texture
        logical, intent(in) :: has_device
        type(model_part), intent(in) :: part
        logical :: joins

        logical :: cut_before, cut_now

        joins = .false.
        ! Ein Auftrag mit Programm der Maske trägt eigene Bindungen (Wörter, Uhren, Karten je Teil und Lauf);
        ! er verlängert keinen anderen und wird von keinem verlängert.
        if (previous%uv_program(UV_PART_COLOR) /= 0) return
        if (part%shadow_word /= 0 .and. part%surface(4) > 0.0_c_float) return
        if (previous%model_index /= model_index .or. previous%first_instance /= first &
            .or. previous%instance_count /= count) return
        if (previous%first_index + previous%index_count /= part%first_index) return
        if ((previous%skinned .neqv. part%skinned) .or. previous%weights_offset /= part%weights_offset) return
        cut_before = previous%surface(4) > 0.0_c_float .and. c_associated(previous%texture)
        cut_now = part%surface(4) > 0.0_c_float .and. c_associated(part%texture)
        ! Ohne Gerät sind alle Texturzeiger NULL, auch der weiße Ersatz. Die Art des Materials und die
        ! Cache-Nummer bleiben vorhanden; NULL/NULL ist bei c_associated kein Gleichheitsvergleich.
        if (.not. has_device) then
            cut_before = previous%surface(4) > 0.0_c_float
            cut_now = part%surface(4) > 0.0_c_float
        end if
        if (cut_before .neqv. cut_now) return
        if (cut_now) then
            if (has_device) then
                if (.not. c_associated(previous%texture, part%texture)) return
            else
                if (previous_texture /= part%texture_ids(1)) return
            end if
            if (previous%base_color(4) /= part%base_color(4) .or. previous%surface(4) /= part%surface(4)) return
        end if
        joins = .true.
    end function continues

    ! Rückt in der Liste order(first + 1:first + count) der Exemplare eines Modells die Entities mit getauschten
    ! Texturen ans Ende; die Folge der übrigen und die der gerückten bleibt. swapped nennt ihre Zahl.
    subroutine set_swapped_apart(first, count, swapped)
        integer, intent(in) :: first, count
        integer, intent(out) :: swapped

        integer(c_int32_t) :: held(MAX_TEXTURE_SWAPS)
        integer :: i, kept

        swapped = 0
        kept = 0
        do i = first + 1, first + count
            ! Mehr Entities als Einträge können es nicht sein.
            if (swap_marks(order(i)) > 0 .and. swapped < MAX_TEXTURE_SWAPS) then
                swapped = swapped + 1
                held(swapped) = order(i)
            else
                kept = kept + 1
                order(first + kept) = order(i)
            end if
        end do
        order(first + kept + 1:first + count) = held(:swapped)
    end subroutine set_swapped_apart

    ! Die Farbtextur, die die Entity entity (ab 0) im Teil part ihres Modells zeigt: die getauschte, sonst usual.
    function swapped_texture(entity, part, usual) result(texture)
        integer, intent(in) :: entity, part
        type(c_ptr), intent(in) :: usual
        type(c_ptr) :: texture

        integer :: i

        texture = usual
        do i = 1, swap_count
            if (swap_entity(i) == entity .and. swap_part(i) == part) then
                texture = swap_texture(i)
                return
            end if
        end do
    end function swapped_texture

    ! Ordnet die durchsichtigen (und addierenden) unter den bisherigen Aufträgen von hinten nach vorn über Modelle
    ! hinweg. Ein Auftrag zeichnet einen Materialteil für alle Exemplare seines Modells in einem Aufruf, und
    ! zwischen den Aufträgen gilt sonst die Folge der Modelle und Teile: Steht ein Exemplar des einen Modells
    ! zwischen zweien des anderen, kann das nur stimmen, wenn Aufträge geteilt werden. Deshalb wird hier jedes
    ! Exemplar jedes durchsichtigen Auftrags ein Stück, die Stücke werden nach der Entfernung der Mitte ihres
    ! Teils von der Kamera geordnet (bei Gleichstand nach der Folge der Aufträge und Exemplare: immer dasselbe,
    ! gleich mit wie vielen Threads), und was vom selben Auftrag aufeinanderfolgt, wird wieder ein Aufruf
    ! (draw_order). Die deckenden Aufträge rücken zusammen, die neuen durchsichtigen folgen ihnen, ihre Exemplare
    ! stehen hinten in order.
    ! Gerufen wird nur, wenn mehr als ein durchsichtiger Teil im Bild sein kann; ein einzelner ordnet die Exemplare
    ! seines Modells selbst (sort_back_to_front), und ohne Durchsichtiges kostet es nur das Nachzählen
    ! in engine_collect_scene. Höchstens BLEND_RUNS Aufrufe
    ! entstehen (mehr nur, wenn es schon mehr Aufträge waren); darüber hinaus werden die fernsten Exemplare je
    ! Auftrag zusammengefasst gezeichnet: Dort, in der Ferne, sind Fehler der Reihenfolge am kleinsten.
    subroutine order_transparent()
        integer :: templates, pieces, i, k, kept, limit, runs, dropped, entry, run
        real(c_float) :: at(3)

        templates = 0
        pieces = 0
        do i = 1, batch_count
            if (.not. batches(i)%transparent) cycle
            templates = templates + 1
            pieces = pieces + batches(i)%instance_count
        end do
        if (templates == 0) return
        ! Die geordnete Liste braucht eigene Plätze hinter allem Bisherigen.
        if (pieces > size(order) - extra_used) return
        if (.not. allocated(blend_templates)) allocate (blend_templates(64))
        if (templates > size(blend_templates)) then
            deallocate (blend_templates)
            allocate (blend_templates(2 * templates))
        end if
        if (.not. allocated(piece_entry)) allocate (piece_distance(0), piece_group(0), piece_entry(0), piece_sequence(0), &
                                                     piece_scratch(0))
        if (pieces > size(piece_entry)) then
            deallocate (piece_distance, piece_group, piece_entry, piece_sequence, piece_scratch)
            allocate (piece_distance(2 * pieces), piece_group(2 * pieces), piece_entry(2 * pieces), &
                      piece_sequence(2 * pieces), piece_scratch(2 * pieces))
        end if

        kept = 0
        templates = 0
        pieces = 0
        do i = 1, batch_count
            if (.not. batches(i)%transparent) then
                kept = kept + 1
                if (kept /= i) batches(kept) = batches(i)
                cycle
            end if
            templates = templates + 1
            blend_templates(templates) = batches(i)
            associate (center => batches(i)%center)
                do k = batches(i)%first_instance + 1, batches(i)%first_instance + batches(i)%instance_count
                    entry = order(k) + 1
                    ! Die Mitte des Teils in der Welt; die letzte Zeile der Matrix trägt Kennzeichen und zählt nicht.
                    at = matrices(1:3, 1, entry) * center(1) + matrices(1:3, 2, entry) * center(2) &
                         + matrices(1:3, 3, entry) * center(3) + matrices(1:3, 4, entry) - view_camera%eye
                    pieces = pieces + 1
                    piece_entry(pieces) = entry - 1
                    piece_group(pieces) = templates
                    piece_distance(pieces) = at(1)**2 + at(2)**2 + at(3)**2
                end do
            end associate
        end do
        batch_count = kept
        ! Die durchsichtigen Aufträge haben ihre Plätze freigemacht: So viele Aufrufe gehen immer. Für BLEND_RUNS
        ! wächst der Vorrat, wenn er darf.
        do while (size(batches) - batch_count < BLEND_RUNS .and. size(batches) < batch_limit)
            call grow_batches(batches, batch_count, batch_limit)
        end do
        limit = max(templates, min(BLEND_RUNS, size(batches) - batch_count))
        if (.not. allocated(run_first)) allocate (run_first(0), run_count(0), run_group(0))
        if (size(run_first) < size(batches)) then
            deallocate (run_first, run_count, run_group)
            allocate (run_first(size(batches)), run_count(size(batches)), run_group(size(batches)))
        end if
        call arrange(piece_distance(:pieces), piece_group(:pieces), templates, limit, piece_sequence, piece_scratch, &
                     run_first, run_count, run_group, runs, dropped)
        do run = 1, runs
            batch_count = batch_count + 1
            batches(batch_count) = blend_templates(run_group(run))
            batches(batch_count)%first_instance = extra_used
            batches(batch_count)%instance_count = run_count(run)
            do k = run_first(run), run_first(run) + run_count(run) - 1
                extra_used = extra_used + 1
                order(extra_used) = int(piece_entry(piece_sequence(k)), c_int32_t)
            end do
        end do
    end subroutine order_transparent

    ! Gibt den Exemplaren order(first + 1:first + count) des bewegten Modells model_index, die in diesem Frame noch
    ! keinen haben, einen Platz für ihre pose_size Matrizen hinter den slots Matrizen der Entities und merkt sie
    ! zum Rechnen vor. Reicht der Vorrat nicht, fehlen die übrigen im Bild.
    subroutine reserve_poses(model_index, pose_size, first, count, slots)
        integer, intent(in) :: model_index, pose_size, first, count, slots

        integer :: i, entity

        do i = first + 1, first + count
            entity = order(i)
            if (pose_stamp(entity) == frame_stamp) cycle
            pose_stamp(entity) = frame_stamp
            if (slots + pose_used + pose_size > size(matrices, 3) .or. pose_jobs == size(pose_job_entity)) then
                pose_slot(entity) = -1
                call miss(LIMIT_POSES, 1, POSE_CAPACITY)
                cycle
            end if
            pose_slot(entity) = slots + pose_used
            pose_used = pose_used + pose_size
            pose_jobs = pose_jobs + 1
            pose_job_entity(pose_jobs) = entity
            pose_job_model(pose_jobs) = model_index
        end do
    end subroutine reserve_poses

    ! Dreht die Matrizen aller Entities, die es verlangen, der Kamera zu: Ort und Größe je Achse bleiben, die
    ! Vorderseite des Modells (+z) zeigt zur Kamera, bei BILLBOARD_UPRIGHT nur um die Hochachse gedreht. Die eigene
    ! Drehung der Entity gilt dann nicht.
    subroutine face_camera(slots)
        integer, intent(in) :: slots

        integer :: entity
        real(c_float) :: axes(4, 4)

        axes = view_axes(view_camera)
        do entity = 0, slots - 1
            if (billboard_mode(entity) == 0) cycle
            call turn_to_camera(matrices(:, :, entity + 1), int(billboard_mode(entity)), view_camera, axes)
        end do
    end subroutine face_camera


    ! Rechnet die Pose der Entity entity (ab 0) an ihren Platz: erst eine Matrix je Knoten, dann eine je Gelenk
    ! jeder Haut, alle schon mit der Matrix der Entity verrechnet. Schreibt nur dorthin; mehrere Aufrufe für
    ! verschiedene Entities dürfen gleichzeitig laufen.
    ! Teilt die Aufträge der Posen nach Arbeit in Stücke: chunks Stücke, Stück k umfasst die Aufträge
    ! pose_chunk_first(k) bis pose_chunk_first(k + 1) - 1. Die Arbeit eines Auftrags ist die Zahl der Matrizen seines
    ! Modells; ein Stück beginnt, wenn die Summe davor den Anteil k - 1 der ganzen Arbeit erreicht.
    subroutine split_pose_jobs(chunks)
        integer, intent(out) :: chunks

        integer(int64) :: total, done
        integer :: job, chunk

        total = 0
        do job = 1, pose_jobs
            total = total + work_of(job)
        end do
        chunks = min(chunk_count(int(min(total, int(huge(1), int64))), POSE_WORK_PER_THREAD), MAX_POSE_CHUNKS)
        pose_chunk_first(1) = 1
        chunk = 1
        done = 0
        do job = 1, pose_jobs
            ! Der Auftrag beginnt ein neues Stück, wenn die Arbeit davor dessen Anteil erreicht hat.
            do while (chunk < chunks .and. done * chunks >= total * chunk)
                chunk = chunk + 1
                pose_chunk_first(chunk) = job
            end do
            done = done + work_of(job)
        end do
        do while (chunk < chunks)
            chunk = chunk + 1
            pose_chunk_first(chunk) = pose_jobs + 1
        end do
        pose_chunk_first(chunks + 1) = pose_jobs + 1

    contains

        ! Die Arbeit eines Auftrags: die Matrizen seines Modells, mindestens 1.
        integer function work_of(job)
            integer, intent(in) :: job

            associate (shown => model_files%loaded_model(pose_job_model(job)))
                work_of = max(shown%pose_size, 1)
            end associate
        end function work_of
    end subroutine split_pose_jobs

    ! Folgen Knoten der Entity anderen Entities (Gliedern), gilt deren Lage in diesem Bild: die Matrizen der
    ! ersten slots Plätze, gemischt zwischen dem Stand vor dem Schritt und dem danach.
    subroutine compute_pose(entity, shown, slots)
        integer, intent(in) :: entity, slots
        type(model), intent(in) :: shown

        integer :: k, s, j, nodes, base, next
        real(c_float) :: weights(MAX_MORPHS)

        nodes = size(shown%skeleton%parent)
        base = pose_slot(entity)
        call entity_pose(entity, shown%skeleton, matrices(:, :, base + 1:base + nodes), matrices(:, :, :slots))
        do k = 1, nodes
            matrices(:, :, base + k) = matmul(matrices(:, :, entity + 1), matrices(:, :, base + k))
            ! Die letzte Zeile der Matrix einer Entity trägt Kennzeichen für den Shader (keine Schatten, Überblenden
            ! der Detailstufen); in die Matrizen der Pose gehören sie nicht.
            matrices(4, 1:3, base + k) = 0.0_c_float
        end do
        ! Knoten, die sich der Kamera zudrehen (Mündungsfeuer, Lichtschein als Teil des Modells). Was an einem
        ! solchen Knoten hängt, dreht sich nicht mit: Gedacht ist es für Blätter des Gerüsts.
        if (allocated(shown%skeleton%billboard)) then
            do k = 1, nodes
                if (shown%skeleton%billboard(k) /= 0) call turn_to_camera(matrices(:, :, base + k), shown%skeleton%billboard(k), view_camera)
            end do
        end if
        next = base + nodes
        if (allocated(shown%skeleton%skins)) then
            do s = 1, size(shown%skeleton%skins)
                associate (bound => shown%skeleton%skins(s))
                    do j = 1, size(bound%joints)
                        next = next + 1
                        matrices(:, :, next) = matmul(matrices(:, :, base + bound%joints(j)), bound%inverse_bind(:, :, j))
                    end do
                end associate
            end do
        end if
        ! Zuletzt die Gewichte der Verformungen, sechzehn in einer Matrix (shaders/morph.glsl liest sie spaltenweise).
        if (allocated(shown%skeleton%morph_rest)) then
            call entity_weights(entity, shown%skeleton, weights)
            matrices(:, :, next + 1) = reshape(weights, [4, 4])
        end if
    end subroutine compute_pose

    ! Zieht die schon gerechnete Pose der Entity entity (ab 0) um, deren Matrix nach dem Rechnen eine andere
    ! geworden ist (sie hängt an einem Knoten und sitzt jetzt genau dort): change führt von der alten Lage in die
    ! neue. Knoten und Gelenke der Häute; die Gewichte der Verformungen dahinter bleiben. Knoten, die sich der
    ! Kamera zudrehen, tun es danach noch einmal.
    subroutine rebase_pose(entity, shown, change)
        integer, intent(in) :: entity
        type(model), intent(in) :: shown
        real(c_float), intent(in) :: change(4, 4)

        integer :: k, base, count

        if (.not. allocated(shown%skeleton)) return
        base = pose_slot(entity)
        count = shown%pose_size
        if (allocated(shown%skeleton%morph_rest)) count = count - 1
        do k = 1, count
            matrices(:, :, base + k) = matmul(change, matrices(:, :, base + k))
        end do
        if (allocated(shown%skeleton%billboard)) then
            do k = 1, size(shown%skeleton%parent)
                if (shown%skeleton%billboard(k) /= 0) call turn_to_camera(matrices(:, :, base + k), shown%skeleton%billboard(k), view_camera)
            end do
        end if
    end subroutine rebase_pose

    ! Nimmt den ausgeblendeten Knoten der Entity entity (ab 0) in ihrer Pose die Größe: Mit einer Matrix, die
    ! jeden Eckpunkt auf den Ort des Knotens legt, haben seine Dreiecke keine Fläche und erscheinen weder im Bild
    ! noch in der Schattenkarte. Instancing, Aufträge und Shader wissen davon nichts. Gilt für die starren Teile am
    ! Knoten; Teile mit Haut hängen an den Gelenken, deren Matrizen bleiben.
    subroutine conceal_pose(entity, shown)
        integer, intent(in) :: entity
        type(model), intent(in) :: shown

        logical, allocatable :: concealed(:)
        integer :: k, base

        if (.not. conceals(entity, shown%skeleton)) return
        allocate (concealed(size(shown%skeleton%parent)))
        call concealed_nodes(entity, shown%skeleton, concealed)
        base = pose_slot(entity)
        do k = 1, size(concealed)
            if (concealed(k)) matrices(1:3, 1:3, base + k) = 0.0_c_float
        end do
    end subroutine conceal_pose

    ! Für ein bewegtes Modell: hängt an order für die Exemplare order(first + 1:first + count) die Nummer der
    ! Matrix an, die an der Stelle offset (ab 0) ihrer Pose steht, und merkt sich die Liste in node_list_first und
    ! node_list_count. Die Posen selbst hat engine_collect_scene vorher gerechnet. first_entity ist die Entity der
    ! ersten Matrix (order trägt dort Matrixnummern, keine Entityplätze), -1 bei leerer Liste.
    subroutine list_node_instances(shown, first, count, offset, first_entity)
        type(model), intent(in) :: shown
        integer, intent(in) :: first, count, offset
        integer, intent(out) :: first_entity

        integer :: i, entity

        node_list_first = extra_used
        node_list_count = 0
        first_entity = -1
        if (offset >= shown%pose_size) return
        do i = first + 1, first + count
            entity = order(i)
            if (pose_stamp(entity) /= frame_stamp .or. pose_slot(entity) < 0) cycle
            if (extra_used == size(order)) then
                call miss(LIMIT_INSTANCES, 1, size(order))
                cycle
            end if
            extra_used = extra_used + 1
            order(extra_used) = int(pose_slot(entity) + offset, c_int32_t)
            node_list_count = node_list_count + 1
            if (first_entity < 0) first_entity = entity
        end do
    end subroutine list_node_instances

    ! Die Schattenstufen der Sonne: je Stufe Projektion mal Blick der Sonne für einen Quader entlang der
    ! Lichtrichtung, dazu die Breite eines Texels in der Welt und die gemeinsame Tiefe der Quader. Die letzte Stufe
    ! reicht bis shadow_reach vor die Kamera, jede davor ist um SHRINK kleiner und entsprechend schärfer.
    subroutine sun_cascades(cascades, texels, depth, direction)
        real(c_float), intent(out) :: cascades(4, 4, SHADOW_CASCADES), texels(SHADOW_CASCADES), depth
        real(c_float), intent(in) :: direction(3)

        real(c_float), parameter :: MAP_TEXELS = real(SHADOW_MAP_SIZE, c_float)
        real(c_float), parameter :: SHRINK = 0.4_c_float
        ! Der Bereich einer Stufe liegt um diesen Anteil seiner halben Breite vor der Kamera: viel vor ihr, wenig
        ! hinter ihr.
        real(c_float), parameter :: AHEAD = 0.65_c_float
        real(c_float) :: to_sun(3), up(3), right(3), center(3), forward(3), half, away
        integer :: cascade

        to_sun = normalize(direction)
        ! Hilfsrichtung für "oben", die nicht mit der Lichtrichtung zusammenfällt.
        up = merge([0.0_c_float, 0.0_c_float, 1.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], abs(to_sun(2)) > 0.95_c_float)
        right = normalize(cross(-to_sun, up))
        up = cross(right, -to_sun)
        forward = normalize(view_camera%target - view_camera%eye)

        half = shadow_reach / (1.0_c_float + AHEAD)
        ! Alle Stufen blicken aus derselben Entfernung: Auch in die kleinste wirft Hohes von weit her Schatten.
        away = max(2.0_c_float * half, 50.0_c_float)
        depth = 2.0_c_float * away
        do cascade = SHADOW_CASCADES, 1, -1
            texels(cascade) = 2.0_c_float * half / MAP_TEXELS
            ! Den Mittelpunkt auf das Raster der Stufe einrasten: Sonst flimmern die Schattenränder, wenn sich die
            ! Kamera gleichmäßig bewegt.
            center = view_camera%eye + forward * (AHEAD * half)
            center = center - right * modulo(dot_product(center, right), texels(cascade)) &
                     - up * modulo(dot_product(center, up), texels(cascade))
            cascades(:, :, cascade) = matmul(orthographic(half, half, 0.1_c_float, depth), &
                                             look_at(center + away * to_sun, center, up))
            half = half * SHRINK
        end do
    end subroutine sun_cascades

    ! Wählt die Strahler, die in diesem Bild Schatten werfen: von denen, die es dürfen und an sind, die der Kamera
    ! nächsten, höchstens SPOT_SHADOWS. chosen nennt je Feld der Schattenkarte das Licht (0: unbenutzt), views die
    ! Matrix aus Projektion mal Blick des Strahlers entlang seiner Achse.
    subroutine spot_views(eye, chosen, views)
        real(c_float), intent(in) :: eye(3)
        integer, intent(out) :: chosen(SPOT_SHADOWS)
        real(c_float), intent(out) :: views(4, 4, SPOT_SHADOWS)

        real(c_float) :: away(SPOT_SHADOWS), distance, up(3), angle
        integer :: light, slot, k

        chosen = 0
        away = huge(1.0_c_float)
        views = 0.0_c_float
        do light = 1, light_count
            if (.not. (light_on(light) .and. light_shadow(light)) .or. light_cone(2, light) <= 0.0_c_float) cycle
            ! Ein Strahler einer Bühne wirft keinen Schatten in die Welt (und belegt kein Feld).
            if (light_stage_of(light) /= 0) cycle
            distance = sum((light_position(:, light) - eye)**2)
            ! In die nach Entfernung geordnete Liste einfügen; das fernste fällt heraus.
            do slot = 1, SPOT_SHADOWS
                if (distance >= away(slot)) cycle
                do k = SPOT_SHADOWS, slot + 1, -1
                    away(k) = away(k - 1)
                    chosen(k) = chosen(k - 1)
                end do
                away(slot) = distance
                chosen(slot) = light
                exit
            end do
        end do
        do slot = 1, SPOT_SHADOWS
            light = chosen(slot)
            if (light == 0) cycle
            ! Ein Strahler, der senkrecht leuchtet, braucht eine andere Richtung für oben.
            up = merge([0.0_c_float, 0.0_c_float, 1.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                       abs(light_direction(2, light)) > 0.95_c_float)
            ! Etwas weiter als der äußere Kegel, damit sein weicher Rand ganz im Feld liegt.
            angle = min(2.0_c_float * acos(light_cone(2, light)) + 0.1_c_float, 3.0_c_float)
            views(:, :, slot) = matmul(perspective(angle, 1.0_c_float, 0.1_c_float, max(light_range(light), 0.5_c_float)), &
                                       look_at(light_position(:, light), light_position(:, light) + light_direction(:, light), up))
        end do
    end subroutine spot_views

    ! Schalter für den Blick je Bild; ohne ihn wird der Blick wie der Standort gemischt.
    subroutine scene_set_camera_look_per_frame(on)
        logical, intent(in) :: on

        camera_look_per_frame = on
    end subroutine scene_set_camera_look_per_frame

    logical function scene_camera_look_per_frame() result(on)
        on = camera_look_per_frame
    end function scene_camera_look_per_frame

    ! Empfindlichkeit der Maus je Achse (Bogenmaß je Bildpunkt, mit dem Vorzeichen der Achse: Gier und Nicken
    ! wachsen damit wie im Schritt) und die Neigungsgrenze der Steuerung. Die Steuerung ruft das in jedem Schritt neu;
    ! 0 heißt kein Aufschlag, Nicht Endliches gilt als nicht genannt (dann steht die Blickrichtung wie im Schritt).
    ! Der Schritt der Nennung zählt mit: Nur eine Angabe aus dem letzten Schritt dreht das Bild vor.
    subroutine scene_set_camera_look_sensitivity(gain_x, gain_y, pitch_limit)
        real(c_float), intent(in) :: gain_x, gain_y, pitch_limit

        if (.not. abs(gain_x) <= huge(gain_x)) return
        if (.not. abs(gain_y) <= huge(gain_y)) return
        look_sensitivity = [gain_x, gain_y]
        look_named_step = api_step_number()
        if (.not. abs(pitch_limit) <= huge(pitch_limit)) return
        look_pitch_limit = pitch_limit
    end subroutine scene_set_camera_look_sensitivity

    ! Die seit dem letzten Schritt angefallene Mausbewegung (Bildpunkte). Das Bild rechnet sie ein; der nächste
    ! Schritt verbraucht sie, deshalb steht sie hier nur bis zum nächsten Bild.
    subroutine scene_set_look_motion(motion)
        real(c_float), intent(in) :: motion(2)

        if (all(abs(motion) <= huge(motion))) look_motion = motion
    end subroutine scene_set_look_motion

    ! Ziel der Kamera für dieses Bild aus dem Stand des Schritts. look_ahead: die Steuerung wird die Mausbewegung
    ! seit dem letzten Schritt im nächsten Schritt verbrauchen, dann dreht das Bild schon jetzt um sie (Gier um die
    ! Hochachse, Nicken mit der Grenze). Ohne Aufschlag ungemischt die Blickrichtung des Schritts. Der Abstand des
    ! Ziels bleibt der des Schritts.
    function per_frame_target(step_eye, step_target, image_eye, look_ahead) result(target)
        real(c_float), intent(in) :: step_eye(3), step_target(3), image_eye(3)
        logical, intent(in) :: look_ahead
        real(c_float) :: target(3)

        real(c_float) :: direction(3), away, yaw, pitch, limit

        direction = step_target - step_eye
        away = norm2(direction)
        target = image_eye + direction
        if (away < 1.0e-9_c_float) return
        if (.not. look_ahead) return
        if (all(look_sensitivity == 0.0_c_float)) return
        direction = direction / away
        pitch = asin(max(-1.0_c_float, min(1.0_c_float, direction(2))))
        yaw = atan2(-direction(1), -direction(3))
        yaw = yaw + look_sensitivity(1) * look_motion(1)
        pitch = pitch + look_sensitivity(2) * look_motion(2)
        limit = look_pitch_limit
        if (.not. (limit > 0.0_c_float) .or. limit > 1.5707963_c_float) limit = 1.5707963_c_float
        pitch = max(-limit, min(limit, pitch))
        target = image_eye + away * [-sin(yaw) * cos(pitch), sin(pitch), -cos(yaw) * cos(pitch)]
    end function per_frame_target

end module engine_scene
