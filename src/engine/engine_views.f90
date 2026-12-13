! Eigene Aufbereitung der Ansichten (view, bis MAX_VIEWS zugleich). Nur Welt, Modelle, Uhren und fertige Weltpartikel
! werden gelesen. Die Material-/Poseaufbereitung folgt engine_scene; alle veränderlichen Arbeitsfelder gehören diesem
! Besitzer.
!
! Die Modulvariablen unten sind der Arbeitsstand genau einer Ansicht; die Sammler arbeiten nur auf ihm. Der Platz 1
! wohnt dort dauerhaft (eine einzige Ansicht kostet so keinen Tausch), die Plätze 2 bis MAX_VIEWS liegen in view_slots
! und kommen mit views_swap (views_exchange) für die Dauer eines Aufrufs herein.
!
! Bühnenansicht: Eine Ansicht mit view_stage > 0 zeigt statt der Welt nur die Mitglieder ihrer Bühne. Sie rechnet
! Matrizen, Sichttest und Posen nur für diese (member_slot, aufsteigend nach Platz), sammelt wie eine Weltansicht in
! Platznummern und macht am Ende daraus eine dichte Matrixreihe (dense: Mitglied k ist Matrix k, die Posen dahinter),
! damit sie nur so viele Matrizen hochlädt, wie sie zeigt. Licht und Umgebung kommen aus view_lighting statt aus der
! Welt; Nebel, Himmel im Hintergrund, Schatten, Messpunkte, Partikel, Decals, Bewuchs und Welttext gibt es dort nicht,
! Lampen nur die der Bühne.
module engine_views
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: animation, only: quaternion_matrix, slerp
    use :: parallel, only: chunk_count, chunk_range
    use :: models, only: ENVIRONMENT_DOUBLE, model
    use :: culling, only: frustum_planes
    use :: entities, only: find_visible_view
    use :: draw_order, only: arrange
    use :: engine_billboards, only: turn_to_camera, view_axes
    use :: math3d, only: cross, hinted_axes, inverse_affine, mixed_up, normalize
    use :: renderer, only: camera_matrix, camera_view, draw_batch, frame_scene, secondary_request, secondary_ref, decal_draw, &
        MAX_VIEWS
    use :: entities, only: find_visible_members, MAX_STAGES
    use :: engine_poses, only: conceals, concealed_nodes, entity_pose, entity_weights
    use :: engine_light_layers, only: mark_frame_light_layers
    use :: engine_area_environment, only: mark_frame_areas
    use :: api_models, only: view_model_details, prepare_view_details, view_detail_basis
    use :: engine_world, only: primary_far => model_far, primary_distance => model_far_distance
    use :: meshes, only: MAX_MORPHS
    use :: engine_limits, only: grow_batches, view_limits, VIEW_TRANSFORMS, VIEW_INSTANCES, VIEW_SCATTER
    use :: engine_world, only: stencil_mask_clear, stencil_mask_compare
    use :: engine_world, only: secondary_active, clear_color, CAMERA_JUMP_SQUARED, BATCH_START, batch_limit, &
        ENTITY_CAPACITY, POSE_CAPACITY, MAX_MODELS, POSES_PER_THREAD, model_files, scene_entities, physics, &
        model_bounds, model_centers, model_draw_distance, detail_band, scroll_clock, &
        billboard_mode, billboards_used, lightmaps_on, &
        MAX_TEXTURE_SWAPS, swap_count, swap_entity, swap_marks, swap_part, swap_texture, &
        link_child, link_count, link_node, link_offset, link_parent, MAX_NODE_LINKS, &
        light_position, light_color, light_range, light_direction, light_cone, light_on, light_count, &
        greenery, scene_decals, decal_images
    use :: decals, only: MAX_GROUPS, MAX_SHOWN, DECAL_FLOATS, decal_group
    use :: engine_decals, only: settle_decal_draws
    use :: scatter, only: FULL_SHARE, MAX_LAYERS
    use :: light_cells, only: LIGHT_DATA_SIZE, CELL_SIZE, MAX_LIGHTS, fill_light_data, light_wave_time
    use :: engine_world, only: LIMIT_BATCHES, LIMIT_INSTANCES, LIMIT_POSES, LIMIT_SCATTER, LIMIT_DECALS
    use :: engine_sky_models, only: mark_sky_batches
    use :: api_uv_programs, only: material_clock_run, model_clock_mask, material_param_run, entity_param_words, &
        entity_extra_words, material_params_active, any_entity_material_params, entity_program_map_run, &
        entity_program_map_texture, entity_program_maps_active, any_entity_program_maps
    use :: uv_program_rules, only: UV_PART_PARAMS, UV_PART_EXTRA
    use :: api_entity_blend, only: entity_blend_run, entity_blend_batch, entity_blends_active, any_entity_blends
    implicit none
    private
    public :: views_configure, views_remember, views_release, views_prepare, views_collect, views_set_visible
    public :: view_request, view_camera_now, view_camera_before, view_camera, view_generation, view_exists
    public :: view_ready, shortages, visible_total, pose_used, scatter_shown, views_set_limits
    public :: view_store, views_exchange, view_shown
    public :: view_slots, views_swap, views_prepare_all, views_collect_all, views_remember_all, views_refs, &
        views_any_ready, slot_exists, slot_generation, slot_shown, slot_ready, slot_size
    public :: stage_lighting, views_set_stage, views_set_lighting, view_stage, view_lighting, member_count, slot_stage
    ! Licht und Umgebung einer Bühnenansicht (set-view-light); Vorgabe die der Engine (light_setup).
    type :: stage_lighting
        real(c_float) :: sun_direction(3) = [0.4_c_float, 0.8_c_float, 0.5_c_float]
        real(c_float) :: sun_color(3) = 0.75_c_float
        real(c_float) :: ambient(3) = 0.25_c_float
        ! Himmelsfarben nur für Umgebungslicht und Glanz; gezeichnet wird kein Himmel.
        logical :: sky = .false.
        real(c_float) :: sky_zenith(3) = [0.10_c_float, 0.26_c_float, 0.70_c_float]
        real(c_float) :: sky_horizon(3) = [0.55_c_float, 0.70_c_float, 0.88_c_float]
        real(c_float) :: sky_ground(3) = [0.16_c_float, 0.14_c_float, 0.12_c_float]
        real(c_float) :: exposure = 1.0_c_float
    end type stage_lighting
    ! Die Kamera wird im Schritt gesetzt, views_remember merkt sie, und nur bei view_ready geht der Auftrag an draw
    ! weiter. Fotos lesen das gehaltene GPU-Bild; sie rufen keinen dieser Sammler erneut auf.
    type(secondary_request), target, save :: view_request
    type(camera_view), save :: view_camera_now, view_camera_before, view_camera
    integer, save :: view_generation = 1
    logical, save :: view_exists = .false., view_ready = .false.
    ! Ob die Ansicht des Arbeitsstands sammelt und zeichnet (angelegt und sichtbar); engine_world%secondary_active zählt
    ! diese Ansichten über alle Plätze.
    logical, save :: view_shown = .false.
    ! Bühne der Ansicht des Arbeitsstands (0: die Welt) und ihr Licht; die Mitglieder dieses Bildes und die dichte
    ! Matrixreihe, die hochgeladen wird.
    integer, save :: view_stage = 0
    type(stage_lighting), save :: view_lighting
    integer, save :: member_count = 0
    integer, allocatable, save :: member_slot(:)
    real(c_float), allocatable, target, save :: dense(:, :, :)
    type(view_limits), save :: shortages
    real(c_float), allocatable, target, save :: matrices(:, :, :), light_data(:), decal_data(:)
    integer(c_int32_t), allocatable, target, save :: order(:)
    type(draw_batch), allocatable, target, save :: batches(:)
    type(decal_draw), allocatable, target, save :: decal_groups(:)
    integer, allocatable, save :: model_first(:), model_instances(:), model_far(:), seen(:), also(:), next_model(:)
    real(c_float), allocatable, save :: model_far_distance(:)
    integer, allocatable, save :: pose_slot(:), pose_stamp(:), pose_job_entity(:), pose_job_model(:)
    logical, allocatable, save :: concealed(:)
    integer, allocatable, save :: cached_far(:)
    real(c_float), allocatable, save :: cached_distance(:)
    real(c_float), save :: cached_lens = -1.0_c_float
    integer, save :: cached_models = -1
    type(view_detail_basis), allocatable, save :: detail_basis
    integer, save :: visible_total = 0, pose_used = 0, pose_jobs = 0, extra_used = 0, frame_stamp = 0
    integer, save :: prepared_jobs = 0
    integer, save :: placed_links(MAX_NODE_LINKS) = 0
    integer, save :: scatter_shown = 0, batch_count = 0, node_list_first = 0, node_list_count = 0
    integer, save :: pose_capacity_limit = POSE_CAPACITY
    integer, save :: instance_capacity_limit = VIEW_INSTANCES, matrix_capacity_limit = VIEW_TRANSFORMS
    integer, save :: batch_capacity_limit = 0, decal_capacity_limit = MAX_SHOWN
    integer, save :: scatter_capacity_limit = VIEW_SCATTER
    integer, parameter :: BLEND_RUNS = 1024
    type(draw_batch), allocatable, save :: blend_templates(:)
    real(c_float), allocatable, save :: piece_distance(:)
    integer, allocatable, save :: piece_group(:), piece_entry(:), piece_sequence(:), piece_scratch(:)
    integer, allocatable, save :: run_first(:), run_count(:), run_group(:)

    ! Ein zweiter vollständiger Stand dieser Aufbereitung (Plätze 2 bis MAX_VIEWS): views_exchange tauscht ihn mit dem
    ! obigen, der Besitzer ruft dazwischen dieselben Sammler. Die Felder ziehen mit move_alloc um,
    ! ohne Kopie; Zeiger in einen Auftrag bleiben gültig. Leer, solange niemand ihn benutzt.
    type :: view_store
        type(secondary_request) :: request
        type(camera_view) :: now, before, used
        integer :: generation = 1
        logical :: exists = .false., ready = .false., shown = .false.
        integer :: stage = 0
        type(stage_lighting) :: lighting
        integer :: member_count = 0
        integer, allocatable :: member_slot(:)
        real(c_float), allocatable :: dense(:, :, :)
        type(view_limits) :: shortages
        real(c_float), allocatable :: matrices(:, :, :), light_data(:), decal_data(:)
        integer(c_int32_t), allocatable :: order(:)
        type(draw_batch), allocatable :: batches(:)
        type(decal_draw), allocatable :: decal_groups(:)
        integer, allocatable :: model_first(:), model_instances(:), model_far(:), seen(:), also(:), next_model(:)
        real(c_float), allocatable :: model_far_distance(:)
        integer, allocatable :: pose_slot(:), pose_stamp(:), pose_job_entity(:), pose_job_model(:)
        logical, allocatable :: concealed(:)
        integer, allocatable :: cached_far(:)
        real(c_float), allocatable :: cached_distance(:)
        real(c_float) :: cached_lens = -1.0_c_float
        integer :: cached_models = -1
        type(view_detail_basis), allocatable :: detail_basis
        integer :: visible_total = 0, pose_used = 0, pose_jobs = 0, extra_used = 0, frame_stamp = 0, prepared_jobs = 0
        integer :: placed_links(MAX_NODE_LINKS) = 0
        integer :: scatter_shown = 0, batch_count = 0, node_list_first = 0, node_list_count = 0
        type(draw_batch), allocatable :: blend_templates(:)
        real(c_float), allocatable :: piece_distance(:)
        integer, allocatable :: piece_group(:), piece_entry(:), piece_sequence(:), piece_scratch(:)
        integer, allocatable :: run_first(:), run_count(:), run_group(:)
    end type view_store

    ! Die Plätze 2 bis MAX_VIEWS (Platz 1 ist der Arbeitsstand selbst; view_slots(1) bleibt leer).
    type(view_store), target, save :: view_slots(MAX_VIEWS)

contains

    ! Holt den Platz place in den Arbeitsstand oder gibt ihn zurück (zweimal gerufen ist alles wie vorher); Platz 1
    ! wohnt dort ohnehin.
    subroutine views_swap(place)
        integer, intent(in) :: place
        if (place < 2 .or. place > MAX_VIEWS) return
        call views_exchange(view_slots(place))
    end subroutine views_swap

    logical function slot_exists(place) result(exists)
        integer, intent(in) :: place
        exists = .false.
        if (place == 1) then
            exists = view_exists
        else if (place >= 2 .and. place <= MAX_VIEWS) then
            exists = view_slots(place)%exists
        end if
    end function slot_exists

    integer function slot_generation(place) result(generation)
        integer, intent(in) :: place
        generation = 0
        if (place == 1) then
            generation = view_generation
        else if (place >= 2 .and. place <= MAX_VIEWS) then
            generation = view_slots(place)%generation
        end if
    end function slot_generation

    logical function slot_shown(place) result(shown)
        integer, intent(in) :: place
        shown = .false.
        if (place == 1) then
            shown = view_exists .and. view_shown
        else if (place >= 2 .and. place <= MAX_VIEWS) then
            shown = view_slots(place)%exists .and. view_slots(place)%shown
        end if
    end function slot_shown

    logical function slot_ready(place) result(ready)
        integer, intent(in) :: place
        ready = .false.
        if (place == 1) then
            ready = view_ready
        else if (place >= 2 .and. place <= MAX_VIEWS) then
            ready = view_slots(place)%ready
        end if
    end function slot_ready

    ! Breite und Höhe der Ansicht auf dem Platz place (0, 0 ohne sie).
    function slot_size(place) result(size)
        integer, intent(in) :: place
        integer :: size(2)
        size = 0
        if (.not. slot_exists(place)) return
        if (place == 1) then
            size = [view_request%width, view_request%height]
        else
            size = [view_slots(place)%request%width, view_slots(place)%request%height]
        end if
    end function slot_size

    ! Bühne der Ansicht auf dem Platz place (0 die Welt oder ohne Ansicht).
    integer function slot_stage(place) result(stage)
        integer, intent(in) :: place
        stage = 0
        if (.not. slot_exists(place)) return
        if (place == 1) then
            stage = view_stage
        else
            stage = view_slots(place)%stage
        end if
    end function slot_stage

    ! Stellt die Ansicht des Arbeitsstands auf die Bühne stage (0 die Welt, 1..MAX_STAGES); ein Wechsel nimmt das
    ! fertige Bild zurück (der Renderer legt den Satz der anderen Art neu an).
    logical function views_set_stage(stage) result(ok)
        integer, intent(in) :: stage
        ok = .false.
        if (.not. view_exists) return
        if (stage < 0 .or. stage > MAX_STAGES) return
        if (stage /= view_stage) view_ready = .false.
        view_stage = stage
        ok = .true.
    end function views_set_stage

    subroutine views_set_lighting(lighting)
        type(stage_lighting), intent(in) :: lighting
        view_lighting = lighting
    end subroutine views_set_lighting

    logical function views_any_ready() result(ready)
        integer :: place
        ready = view_ready
        do place = 2, MAX_VIEWS
            if (view_slots(place)%ready) ready = .true.
        end do
    end function views_any_ready

    ! Die fertigen Aufträge dieses Bildes je Platz für den Renderer (draw, screenshot); ohne fertigen Auftrag bleibt der
    ! Zeiger leer. Gültig bis zum nächsten Tausch oder Sammeln.
    subroutine views_refs(refs)
        type(secondary_ref), intent(out) :: refs(MAX_VIEWS)
        integer :: place
        if (view_ready) refs(1)%request => view_request
        do place = 2, MAX_VIEWS
            if (view_slots(place)%ready) refs(place)%request => view_slots(place)%request
        end do
    end subroutine views_refs

    subroutine views_remember_all()
        integer :: place
        if (view_shown) call views_remember()
        do place = 2, MAX_VIEWS
            if (view_slots(place)%exists .and. view_slots(place)%shown) view_slots(place)%before = view_slots(place)%now
        end do
    end subroutine views_remember_all

    ! Sichtlisten aller sichtbaren Ansichten in Folge der Plätze (fest, unabhängig von Threads); seen ist die Summe
    ! ihrer sichtbaren Exemplare (für die gemeinsame Schattenentscheidung).
    subroutine views_prepare_all(blend, seen)
        real(c_float), intent(in) :: blend
        integer, intent(out) :: seen
        integer :: place

        seen = 0
        ! Bühnenansichten zeichnen ohne Schatten und zählen für die Schattenentscheidung der Welt nicht.
        if (view_exists .and. view_shown) then
            call views_prepare(blend)
            if (view_stage == 0) seen = seen + visible_total
        end if
        do place = 2, MAX_VIEWS
            if (.not. (view_slots(place)%exists .and. view_slots(place)%shown)) cycle
            call views_swap(place)
            call views_prepare(blend)
            if (view_stage == 0) seen = seen + visible_total
            call views_swap(place)
        end do
    end subroutine views_prepare_all

    subroutine views_collect_all(main, shadow_slot)
        type(frame_scene), intent(in) :: main
        integer, intent(in) :: shadow_slot(MAX_LIGHTS)
        integer :: place

        if (view_exists .and. view_shown) call views_collect(main, shadow_slot)
        do place = 2, MAX_VIEWS
            if (.not. (view_slots(place)%exists .and. view_slots(place)%shown)) cycle
            call views_swap(place)
            call views_collect(main, shadow_slot)
            call views_swap(place)
        end do
    end subroutine views_collect_all

    ! Tauscht den Stand dieser Aufbereitung mit store (zweimal gerufen ist alles wie vorher). Die Vorratsgrenzen
    ! bleiben die gemeinsamen.
    subroutine views_exchange(store)
        type(view_store), target, intent(inout) :: store

        type(secondary_request) :: request
        type(camera_view) :: camera
        type(view_limits) :: limits
        integer :: links(MAX_NODE_LINKS)

        request = store%request
        store%request = view_request
        view_request = request
        camera = store%now
        store%now = view_camera_now
        view_camera_now = camera
        camera = store%before
        store%before = view_camera_before
        view_camera_before = camera
        camera = store%used
        store%used = view_camera
        view_camera = camera
        limits = store%shortages
        store%shortages = shortages
        shortages = limits
        links = store%placed_links
        store%placed_links = placed_links
        placed_links = links
        call swap_integer(store%stage, view_stage)
        call swap_integer(store%member_count, member_count)
        block
            type(stage_lighting) :: held
            held = store%lighting
            store%lighting = view_lighting
            view_lighting = held
        end block
        call swap_integers(store%member_slot, member_slot)
        call swap_reals3(store%dense, dense)
        call swap_integer(store%generation, view_generation)
        call swap_logical(store%exists, view_exists)
        call swap_logical(store%ready, view_ready)
        call swap_logical(store%shown, view_shown)
        call swap_real(store%cached_lens, cached_lens)
        call swap_integer(store%cached_models, cached_models)
        call swap_integer(store%visible_total, visible_total)
        call swap_integer(store%pose_used, pose_used)
        call swap_integer(store%pose_jobs, pose_jobs)
        call swap_integer(store%extra_used, extra_used)
        call swap_integer(store%frame_stamp, frame_stamp)
        call swap_integer(store%prepared_jobs, prepared_jobs)
        call swap_integer(store%scatter_shown, scatter_shown)
        call swap_integer(store%batch_count, batch_count)
        call swap_integer(store%node_list_first, node_list_first)
        call swap_integer(store%node_list_count, node_list_count)
        call swap_reals3(store%matrices, matrices)
        call swap_reals(store%light_data, light_data)
        call swap_reals(store%decal_data, decal_data)
        call swap_reals(store%model_far_distance, model_far_distance)
        call swap_reals(store%cached_distance, cached_distance)
        call swap_reals(store%piece_distance, piece_distance)
        call swap_order(store%order, order)
        call swap_batches(store%batches, batches)
        call swap_batches(store%blend_templates, blend_templates)
        block
            type(decal_draw), allocatable, target :: held(:)
            call move_alloc(store%decal_groups, held)
            call move_alloc(decal_groups, store%decal_groups)
            call move_alloc(held, decal_groups)
        end block
        block
            type(view_detail_basis), allocatable, target :: held
            call move_alloc(store%detail_basis, held)
            call move_alloc(detail_basis, store%detail_basis)
            call move_alloc(held, detail_basis)
        end block
        block
            logical, allocatable, target :: held(:)
            call move_alloc(store%concealed, held)
            call move_alloc(concealed, store%concealed)
            call move_alloc(held, concealed)
        end block
        call swap_integers(store%model_first, model_first)
        call swap_integers(store%model_instances, model_instances)
        call swap_integers(store%model_far, model_far)
        call swap_integers(store%seen, seen)
        call swap_integers(store%also, also)
        call swap_integers(store%next_model, next_model)
        call swap_integers(store%pose_slot, pose_slot)
        call swap_integers(store%pose_stamp, pose_stamp)
        call swap_integers(store%pose_job_entity, pose_job_entity)
        call swap_integers(store%pose_job_model, pose_job_model)
        call swap_integers(store%cached_far, cached_far)
        call swap_integers(store%piece_group, piece_group)
        call swap_integers(store%piece_entry, piece_entry)
        call swap_integers(store%piece_sequence, piece_sequence)
        call swap_integers(store%piece_scratch, piece_scratch)
        call swap_integers(store%run_first, run_first)
        call swap_integers(store%run_count, run_count)
        call swap_integers(store%run_group, run_group)
    contains
        subroutine swap_integer(a, b)
            integer, intent(inout) :: a, b
            integer :: held
            held = a
            a = b
            b = held
        end subroutine swap_integer
        subroutine swap_logical(a, b)
            logical, intent(inout) :: a, b
            logical :: held
            held = a
            a = b
            b = held
        end subroutine swap_logical
        subroutine swap_real(a, b)
            real(c_float), intent(inout) :: a, b
            real(c_float) :: held
            held = a
            a = b
            b = held
        end subroutine swap_real
        subroutine swap_reals(a, b)
            real(c_float), allocatable, target, intent(inout) :: a(:), b(:)
            real(c_float), allocatable, target :: held(:)
            call move_alloc(a, held)
            call move_alloc(b, a)
            call move_alloc(held, b)
        end subroutine swap_reals
        subroutine swap_reals3(a, b)
            real(c_float), allocatable, target, intent(inout) :: a(:, :, :), b(:, :, :)
            real(c_float), allocatable, target :: held(:, :, :)
            call move_alloc(a, held)
            call move_alloc(b, a)
            call move_alloc(held, b)
        end subroutine swap_reals3
        subroutine swap_integers(a, b)
            integer, allocatable, target, intent(inout) :: a(:), b(:)
            integer, allocatable, target :: held(:)
            call move_alloc(a, held)
            call move_alloc(b, a)
            call move_alloc(held, b)
        end subroutine swap_integers
        subroutine swap_order(a, b)
            integer(c_int32_t), allocatable, target, intent(inout) :: a(:), b(:)
            integer(c_int32_t), allocatable, target :: held(:)
            call move_alloc(a, held)
            call move_alloc(b, a)
            call move_alloc(held, b)
        end subroutine swap_order
        subroutine swap_batches(a, b)
            type(draw_batch), allocatable, target, intent(inout) :: a(:), b(:)
            type(draw_batch), allocatable, target :: held(:)
            call move_alloc(a, held)
            call move_alloc(b, a)
            call move_alloc(held, b)
        end subroutine swap_batches
    end subroutine views_exchange

    ! Direkter Fortran-Prüfzugang, bleibt als Kern der späteren API erhalten. Keine Skriptfunktion.
    ! Größen und vollständige Kamera werden vor jeder Änderung gemeinsam geprüft.
    logical function views_configure(camera, width, height) result(ok)
        type(camera_view), intent(in) :: camera
        integer, intent(in) :: width, height

        ok = .false.
        if (width < 16 .or. width > 2048 .or. height < 16 .or. height > 2048) return
        if (.not. all(ieee_is_finite([camera%eye, camera%target, camera%fov_y, camera%near, camera%far, camera%roll, camera%up]))) return
        if (camera%fov_y <= 0.0_c_float .or. camera%fov_y >= acos(-1.0_c_float)) return
        if (camera%near <= 0.0_c_float .or. camera%far <= camera%near) return
        if (norm2(camera%target - camera%eye) < 1.0e-6_c_float) return
        ! Ein senkrechter Blick geht nur mit genanntem Oben-Vektor; sonst gäbe es keine Hochachse.
        if (all(camera%up == 0.0_c_float) .and. &
            norm2(cross(camera%target - camera%eye, [0.0_c_float, 1.0_c_float, 0.0_c_float])) < 1.0e-6_c_float) return
        if (.not. view_exists) then
            view_camera_before = camera
            view_shown = .true.
            secondary_active = secondary_active + 1
        end if
        view_camera_now = camera
        view_request%width = width
        view_request%height = height
        view_exists = .true.
        view_ready = .false.
        ok = .true.
    end function views_configure

    subroutine views_set_visible(on)
        logical, intent(in) :: on
        if (.not. view_exists) return
        if (on .and. .not. view_shown) then
            view_camera_before = view_camera_now
            secondary_active = secondary_active + 1
        else if (.not. on .and. view_shown) then
            secondary_active = secondary_active - 1
        end if
        view_shown = on
        if (.not. on) view_ready = .false.
    end subroutine views_set_visible

    subroutine views_remember()
        if (view_exists) view_camera_before = view_camera_now
    end subroutine views_remember

    ! Bindungen vorher lösen; der GPU-Besitzer räumt vor der nächsten Ausgabe ab. CPU-Vorräte gehen hier, Abschalten
    ! behält sie.
    subroutine views_release()
        if (view_exists .and. view_shown) secondary_active = secondary_active - 1
        view_shown = .false.
        view_exists = .false.
        view_ready = .false.
        if (view_generation < huge(view_generation)) view_generation = view_generation + 1
        view_request = secondary_request()
        view_stage = 0
        view_lighting = stage_lighting()
        member_count = 0
        if (allocated(member_slot)) deallocate(member_slot)
        if (allocated(dense)) deallocate(dense)
        visible_total = 0
        cached_models = -1
        shortages = view_limits()
        if (allocated(matrices)) then
            deallocate(matrices, order, batches, light_data, decal_data, decal_groups)
            deallocate(model_first, model_instances, model_far, model_far_distance, seen, also, next_model)
            deallocate(pose_slot, pose_stamp, pose_job_entity, pose_job_model, concealed, cached_far, cached_distance, detail_basis)
        end if
        if (allocated(blend_templates)) deallocate(blend_templates)
        if (allocated(piece_entry)) deallocate(piece_distance, piece_group, piece_entry, piece_sequence, piece_scratch)
        if (allocated(run_first)) deallocate(run_first, run_count, run_group)
        frame_stamp = 0
        placed_links = 0
        prepared_jobs = 0
        pose_used = 0
        scatter_shown = 0
        batch_count = 0
    end subroutine views_release

    ! Vor der gemeinsamen Schattenentscheidung. Kein Relight, keine Simulation, keine Partikelfüllung. Eine Weltansicht
    ! zeigt die Himmelsmodelle.
    subroutine views_prepare(blend)
        real(c_float), intent(in) :: blend
        integer :: slots, models, part, model_index, missing, job, outside_count
        real(c_float) :: weight, spin(4, 4), aspect
        ! Plätze (ab 1) der Eltern außerhalb der Bühne, an deren Knoten ein Mitglied hängt.
        integer, allocatable :: outside(:)

        view_ready = .false.
        if (.not. view_shown .or. .not. view_exists) return
        call reserve_fields()
        call shortages%begin()
        view_camera = view_camera_now
        if (blend < 1.0_c_float .and. sum((view_camera_now%eye - view_camera_before%eye)**2) < CAMERA_JUMP_SQUARED) then
            view_camera%eye = view_camera_now%eye * blend + view_camera_before%eye * (1.0_c_float - blend)
            view_camera%target = view_camera_now%target * blend + view_camera_before%target * (1.0_c_float - blend)
            view_camera%roll = view_camera_now%roll * blend + view_camera_before%roll * (1.0_c_float - blend)
            ! Der Oben-Vektor der Nebenansicht mischt wie der der Spielkamera; entgegengesetzte oder entartete
            ! Mischwerte nehmen den neuen.
            view_camera%up = mixed_up(view_camera_now%up, view_camera_before%up, blend)
        end if
        if (norm2(view_camera%target - view_camera%eye) < 1.0e-6_c_float .or. &
            (all(view_camera%up == 0.0_c_float) .and. &
             norm2(cross(view_camera%target - view_camera%eye, [0.0_c_float, 1.0_c_float, 0.0_c_float])) < 1.0e-6_c_float)) &
            view_camera = view_camera_now
        if (any(view_camera%up /= 0.0_c_float) .and. norm2(view_camera%target - view_camera%eye) > 1.0e-9_c_float) then
            block
                real(c_float) :: right(3), above(3)
                call hinted_axes(normalize(view_camera%target - view_camera%eye), view_camera%up, right, above)
                view_camera%up = above
            end block
        end if
        slots = scene_entities%slot_count()
        models = min(model_files%count(), MAX_MODELS)
        if (view_stage > 0) then
            ! Nur die Mitglieder der Bühne; die übrigen Plätze der Matrixreihe liest niemand.
            call gather_members()
            call scene_entities%compute_member_matrices(matrices, blend, member_slot(:member_count))
            ! Hängt ein Mitglied am Knoten einer Entity außerhalb der Bühne (attach-node an eine Figur der Welt),
            ! rechnet die Ansicht die Kette der Eltern mit; das Mitglied steht dann, wo der Knoten in der Welt steht
            ! (wie bei attach, das Weltlagen nachführt), statt mit einer leeren Matrix.
            allocate (outside(8))
            outside_count = 0
            if (link_count > 0) call gather_outside(slots, outside, outside_count)
            if (outside_count > 0) &
                call scene_entities%compute_member_matrices(matrices, blend, outside(:outside_count))
            if (billboards_used) call face_members(outside(:outside_count))
        else
            call scene_entities%compute_matrices(matrices, blend)
            if (billboards_used) call face_camera(slots)
            call scene_entities%mark_shadeless(matrices)
        end if
        do part = 1, physics%dynamic_count
            model_index = physics%dynamic_list(part)
            if (model_index > slots) cycle
            if (view_stage > 0) then
                if (scene_entities%stage_of(model_index) /= view_stage) then
                    if (.not. any(outside(:outside_count) == model_index)) cycle
                end if
            end if
            if (.not. (physics%rolls(model_index) .or. physics%turns(model_index))) cycle
            weight = scene_entities%blend_weight(model_index, blend)
            if (weight < 1.0_c_float) then
                spin = quaternion_matrix(slerp(physics%previous_spin(:, model_index), physics%spin(:, model_index), weight))
            else
                spin = quaternion_matrix(physics%spin(:, model_index))
            end if
            matrices(1:3, 1:3, model_index) = matmul(spin(1:3, 1:3), matrices(1:3, 1:3, model_index))
        end do
        ! Knotenbindungen vor dem Sichttest: Bei einem Billboard-Elternmodell kann der Nebenblick das Kind
        ! in den Sichtkegel drehen. Die Weltlage des Schritts wäre dann keine sichere Vorauswahl.
        pose_used = 0
        pose_jobs = 0
        frame_stamp = frame_stamp + 1
        do part = 1, link_count
            model_index = scene_entities%resolve(link_child(part))
            if (model_index < 0 .or. model_index >= slots) cycle
            if (view_stage > 0) then
                if (scene_entities%stage_of(model_index + 1) /= view_stage) cycle
            end if
            call reserve_parent(model_index, slots, 0)
        end do
        do job = 1, pose_jobs
            call compute_pose(pose_job_entity(job), model_files%loaded_model(pose_job_model(job)), slots)
        end do
        prepared_jobs = pose_jobs
        do part = 1, link_count
            call place_link(part, 0)
        end do
        ! Fremde Plätze der Matrixreihe bleiben null (make_dense, Glieder einer Pose): Die Eltern außerhalb haben ihre
        ! Arbeit getan, ihre Posen stehen hinter den Plätzen.
        if (view_stage > 0) then
            do part = 1, outside_count
                matrices(:, :, outside(part)) = 0.0_c_float
            end do
        end if
        ! Modell-/Linsenänderungen dürfen Reserven wachsen lassen; ein unveränderter Blick legt nichts an.
        if (cached_models /= models) then
            call update_details(models)
        else if (any(cached_far(:models) /= primary_far(:models)) .or. &
                 any(cached_distance(:models) /= primary_distance(:models))) then
            call update_details(models)
        else if (cached_lens /= view_camera%fov_y) then
            call view_model_details(view_camera%fov_y, detail_basis, model_far, model_far_distance)
            cached_lens = view_camera%fov_y
        end if
        visible_total = 0
        model_first = 0
        model_instances = 0
        aspect = real(view_request%width, c_float) / real(view_request%height, c_float)
        if (models > 0 .and. view_stage > 0) then
            call find_visible_members(scene_entities, member_slot(:member_count), view_planes(aspect), &
                model_bounds(:models), model_centers(:, :models), matrices, order(:instance_capacity_limit), model_first(:models), &
                model_instances(:models), visible_total, view_camera%eye, model_far(:models), &
                model_far_distance(:models), model_draw_distance(:models), detail_band, seen, also, next_model, missing)
            if (missing > 0) call miss(LIMIT_INSTANCES, missing, instance_capacity_limit)
        else if (models > 0) then
            call find_visible_view(scene_entities, view_planes(aspect), &
                model_bounds(:models), model_centers(:, :models), matrices, order(:instance_capacity_limit), model_first(:models), &
                model_instances(:models), visible_total, view_camera%eye, model_far(:models), &
                model_far_distance(:models), model_draw_distance(:models), detail_band, seen, also, next_model, missing, &
                sky=.true.)
            if (missing > 0) call miss(LIMIT_INSTANCES, missing, instance_capacity_limit)
        end if
    end subroutine views_prepare

    subroutine update_details(models)
        integer, intent(in) :: models
        call prepare_view_details(detail_basis)
        call view_model_details(view_camera%fov_y, detail_basis, model_far, model_far_distance)
        cached_far(:models) = primary_far(:models)
        cached_distance(:models) = primary_distance(:models)
        cached_models = models
        cached_lens = view_camera%fov_y
    end subroutine update_details

    ! Bühnen haben nie Himmelsmodelle.
    subroutine views_collect(main, shadow_slot)
        type(frame_scene), intent(in) :: main
        integer, intent(in) :: shadow_slot(MAX_LIGHTS)

        if (.not. view_shown .or. .not. view_exists) return
        call collect_view(main, shadow_slot, view_stage == 0)
        view_ready = .true.
    end subroutine views_collect

    ! Prüfbare Vorratsgrenzen; nur vor der ersten Aufbereitung ändern, damit keine gültigen Zeiger umziehen.
    logical function views_set_limits(batch_room, poses, instances, decals, scatter_room) result(ok)
        integer, intent(in) :: batch_room, poses, instances, decals
        integer, intent(in), optional :: scatter_room
        integer :: place
        ok = .false.
        if (allocated(matrices)) return
        if (any([(allocated(view_slots(place)%matrices), place = 2, MAX_VIEWS)])) return
        if (batch_room < 1 .or. batch_room > batch_limit) return
        if (poses < 0 .or. poses > POSE_CAPACITY) return
        if (instances < 0 .or. instances > VIEW_INSTANCES) return
        if (decals < 0 .or. decals > MAX_SHOWN) return
        if (present(scatter_room)) then
            if (scatter_room < 0 .or. scatter_room > VIEW_SCATTER) return
        end if
        batch_capacity_limit = batch_room
        pose_capacity_limit = poses
        instance_capacity_limit = instances
        decal_capacity_limit = decals
        if (present(scatter_room)) scatter_capacity_limit = scatter_room
        ok = .true.
    end function views_set_limits

    subroutine reserve_fields()
        if (batch_capacity_limit == 0) batch_capacity_limit = batch_limit
        if (allocated(matrices)) return
        allocate(matrices(4, 4, VIEW_TRANSFORMS), order(VIEW_INSTANCES), batches(min(BATCH_START, batch_capacity_limit)))
        allocate(light_data(LIGHT_DATA_SIZE), decal_data(MAX_SHOWN * DECAL_FLOATS), decal_groups(MAX_GROUPS))
        light_data = 0.0_c_float
        allocate(model_first(MAX_MODELS), model_instances(MAX_MODELS), model_far(MAX_MODELS), model_far_distance(MAX_MODELS))
        allocate(seen(ENTITY_CAPACITY), also(ENTITY_CAPACITY), next_model(MAX_MODELS))
        allocate(cached_far(MAX_MODELS), cached_distance(MAX_MODELS), detail_basis)
        allocate(pose_slot(0:ENTITY_CAPACITY-1), pose_stamp(0:ENTITY_CAPACITY-1))
        allocate(pose_job_entity(POSE_CAPACITY), pose_job_model(POSE_CAPACITY), concealed(0))
        pose_stamp = 0
        ! Eine Bühnenansicht rechnet nur ihre Plätze; was eine Pose an fremden Plätzen liest, ist dann fest null.
        matrices = 0.0_c_float
    end subroutine reserve_fields

    subroutine miss(kind, count, room)
        integer, intent(in) :: kind, count, room
        call shortages%miss(kind, count, room)
    end subroutine miss

    pure function scrolled(speed) result(shift)
        real(c_float), intent(in) :: speed(2)
        real(c_float) :: shift(2)
        shift = 0.0_c_float
        if (any(speed /= 0.0_c_float)) shift = real(modulo(real(speed, real64) * scroll_clock, 1.0_real64), c_float)
    end function scrolled

    subroutine collect_view(main, shadow_slot, with_sky)
        type(frame_scene), intent(in) :: main
        integer, intent(in) :: shadow_slot(MAX_LIGHTS)
        ! Himmelsmodelle der Welt in dieser Ansicht (Weltansicht, nicht Bühne).
        logical, intent(in) :: with_sky
        type(frame_scene) :: scene
        real(c_float) :: aspect

        integer :: model_index, part, slots, models
        integer :: list_first, list_count, listed_node, chunks, chunk, first_job, last_job, job
        ! Die Entity eines Auftrags; bei einem Knoten- oder Hautteil nennt order Matrixnummern, dort gilt die Entity der
        ! ersten Matrix aus list_node_instances.
        integer :: node_entity, list_entity
        integer :: listed, batch_at
        integer :: layer, scatter_used, decal_group_count, blend_parts, swapped, group, range_first, range_count
        integer :: unplaced
        integer :: clock_end
        integer(c_int32_t) :: clock_route(2, 0:1), clock_mask(2), param_words(16), extra_words(12)
        type(decal_group) :: listed_decals(MAX_GROUPS)
        ! Schattenfelder der Lampen (eine Bühne hat keine).
        integer :: lamp_shadow(MAX_LIGHTS)

        scene = main
        lamp_shadow = shadow_slot
        if (view_stage > 0) then
            call stage_scene(scene)
            lamp_shadow = 0
        end if
        scene%shadow_map_only = .false.
        scene%line_count = 0
        nullify(scene%line_data, scene%shadow_batches)
        scene%shadow_first = 0
        scene%shadow_count = 0
        scene%view_blur = 0.0_c_float
        scene%afterimage = 0.0_c_float
        aspect = real(view_request%width, c_float) / real(view_request%height, c_float)
        slots = scene_entities%slot_count()
        models = min(model_files%count(), MAX_MODELS)
        batch_count = 0
        ! Dahinter entstehen die Listen und Matrizen für bewegte Modelle. Erst bekommt jedes sichtbare Exemplar
        ! eines bewegten Modells seinen Platz für die Matrizen (aus Sicht der Kamera wie der Sonne), dann werden
        ! die Posen auf mehreren Kernen gerechnet: Jede steht für sich und schreibt nur in ihren eigenen Platz.
        extra_used = visible_total
        do model_index = 1, models
            associate (shown => model_files%loaded_model(model_index))
                if (.not. allocated(shown%skeleton)) cycle
                call reserve_poses(model_index, shown%pose_size, model_first(model_index), model_instances(model_index), slots)
            end associate
        end do
        chunks = chunk_count(pose_jobs - prepared_jobs, POSES_PER_THREAD)
        !$omp parallel do schedule(static) private(first_job, last_job, job) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(pose_jobs - prepared_jobs, chunks, chunk, first_job, last_job)
            do job = prepared_jobs + first_job, prepared_jobs + last_job
                call compute_pose(pose_job_entity(job), model_files%loaded_model(pose_job_model(job)), slots)
            end do
        end do
        ! Ausgeblendete Knoten, erst jetzt: Was an einem solchen Knoten hängt, hat ihn oben noch gefunden und bleibt
        ! zu sehen (eine Entity blendet man selbst aus), und die Gelenke einer Haut sind schon gerechnet.
        do job = 1, pose_jobs
            call conceal_pose(pose_job_entity(job), model_files%loaded_model(pose_job_model(job)))
        end do

        ! Durchsichtiges wird auch mit nur einem Teil stabil nach seinen gemischten Matrixorten geordnet.
        ! So zählt immer die Nebenkamera, auch bei Billboards und angehängten Knoten.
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
                        ! Himmelsmodelle nie im selben Auftrag wie die Welt (wie im Hauptweg).
                        if (with_sky) &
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
                                ! selbst. Auf einer Bühne gilt keine Lichtkarte der Welt.
                                batch%lightmap = merge(source%lightmap, c_null_ptr, lightmaps_on .and. view_stage == 0)
                                batch%lightmap_scale = source%lightmap_scale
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
                                ! Gesetzte Parameter dieser Entity ersetzen die ihrer Materialregel. Ebenso die
                                ! zusätzlichen Materialvierer (dyn 0..2) dieses Teils.
                                if (material_params_active()) then
                                    ! Die Angaben gehören der Entity der Liste; bei einem Knoten- oder Hautteil nennt
                                    ! order(…) eine Matrixnummer, dort gilt die Entity der ersten Matrix. Der Lauf ist
                                    ! geteilt, alle Exemplare tragen dieselben Angaben.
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
                                ! Eine eigene Würfelkarte dieser Entity ersetzt das gemeinsame Cube-Array beider Plätze;
                                ! der Samplerzustand bleibt der des Teils.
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
                                ! Eine eigene Mischart dieser Entity (der Lauf ist geteilt, alle Exemplare tragen
                                ! dieselbe; bei Knoten- und Hautteilen die Entity der ersten Matrix).
                                if (entity_blends_active()) then
                                    list_entity = int(order(list_first + 1))
                                    if (shown%parts(part)%matrix_offset >= 0) list_entity = node_entity
                                    call entity_blend_batch(list_entity, part, source, batch)
                                end if
                                ! Volumen und geprüfte Beiträge auch in der Nebenansicht.
                                batch%stencil_volume = shown%stencil_volume
                                batch%stencil_mask = shown%stencil_gate
                                if (batch%stencil_mask > 0) then
                                    if (.not. stencil_mask_compare(batch%stencil_mask)) batch%stencil_mask = 0
                                end if
                                batch%center = source%center
                                batch%skinned = source%skinned
                                batch%weights_offset = source%weights_offset
                                ! Teile, die sich im Wind wiegen (Knoten wind im Material, Schritt 4a): Je höher über
                                ! dem Fuß, desto weiter, gemessen an der Höhe des Modells.
                                batch%sway = merge(0.0_c_float, source%sway, source%skinned)
                                batch%sway_height = model_centers(2, model_index) + model_bounds(model_index)
                                batch%nature = 0.0_c_float
                                batch%fade_far = 0.0_c_float
                                batch%first_instance = list_first
                                batch%instance_count = list_count
                            end associate
                        end do
                        range_first = range_first + range_count
                    end do
                end do
            end associate
        end do

        if (blend_parts > 0) call order_transparent()

        ! Bewuchs und Kleinkram: Die Matrizen der Exemplare im Blick kommen hinter die der Posen, je Schicht ein
        ! Abschnitt der Liste und ein Auftrag je Materialteil. Sie werfen keinen Schatten.
        scatter_shown = 0
        do layer = 1, MAX_LAYERS
            ! Auf einer Bühne wächst nichts.
            if (view_stage > 0) exit
            if (.not. greenery%layers(layer)%used .or. greenery%layers(layer)%model > models) cycle
            scatter_used = slots + pose_used + scatter_shown
            call greenery%collect(layer, view_planes(aspect), view_camera%eye, &
                                  matrices(:, :, :min(matrix_capacity_limit, slots + pose_used + scatter_capacity_limit)), &
                                  scatter_used, listed, unplaced)
            if (unplaced > 0) call miss(LIMIT_SCATTER, unplaced, scatter_capacity_limit)
            if (listed > instance_capacity_limit - extra_used) then
                call miss(LIMIT_INSTANCES, listed - max(instance_capacity_limit - extra_used, 0), instance_capacity_limit)
                listed = instance_capacity_limit - extra_used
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

        ! Punktlichter und Strahler: in das Gitter um die Kamera sortiert. Eine Weltansicht nimmt die Lampen der Welt,
        ! eine Bühnenansicht nur die ihrer Bühne.
        call fill_light_data(light_position, light_color, light_range, light_direction, light_cone, light_on, light_count, &
                             view_camera%eye, light_data, scene%lights%light_cells(1:2), scene%lights%point_count, lamp_shadow, &
                             stage=view_stage)
        scene%lights%light_cells(3:4) = [CELL_SIZE, light_data(1)]
        ! Die Zeit des Bildes für die Lichtwellen (light_cells.f90).
        scene%lights%light_wave_time = light_wave_time()
        scene%light_data => light_data
        ! Decals im Blick, als Zahlenreihe und in Gruppen mit ihren Bildern (nicht auf einer Bühne).
        decal_group_count = 0
        scene%decal_count = 0
        if (view_stage == 0) then
            call scene_decals%fill(view_planes(aspect), view_camera%eye, &
                                   decal_data(:decal_capacity_limit * DECAL_FLOATS), &
                                   scene%decal_count, listed_decals, decal_group_count, unplaced)
            if (unplaced > 0) call miss(LIMIT_DECALS, unplaced, decal_capacity_limit)
        end if
        ! Bild, Mischart und Material je Gruppe (engine_decals.f90).
        call settle_decal_draws(listed_decals, decal_group_count, decal_groups)
        scene%decal_data => decal_data
        scene%decal_groups => decal_groups(:decal_group_count)
        ! Schablonenmasken der Nebenansicht wie im Hauptbild (Marken stehen am Modell).
        scene%stencil_active = .false.
        scene%stencil_mask_used = .false.
        do batch_at = 1, batch_count
            if (batches(batch_at)%stencil_volume > 0 .or. batches(batch_at)%stencil_mask > 0) then
                scene%stencil_active = .true.
                if (batches(batch_at)%stencil_volume > 0) &
                    scene%stencil_mask_used(batches(batch_at)%stencil_volume) = .true.
                if (batches(batch_at)%stencil_mask > 0) &
                    scene%stencil_mask_used(batches(batch_at)%stencil_mask) = .true.
            end if
        end do
        scene%stencil_mask_clear = stencil_mask_clear
        scene%batches => batches(:batch_count)
        ! Lichtebenen in die Matrizen der Posen dieser Ansicht.
        if (allocated(pose_slot)) &
            call mark_frame_light_layers(matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot)
        ! Umgebung je Bereich in Weltansichten; eine Bühne kennt keine Bereiche.
        if (allocated(scene%lights%area_sets)) deallocate (scene%lights%area_sets)
        if (allocated(pose_slot) .and. view_stage == 0) &
            call mark_frame_areas(scene, matrices, pose_jobs, pose_job_entity, pose_job_model, pose_slot, view_camera%eye)
        scene%transforms => matrices(:, :, :slots + pose_used + scatter_shown)
        scene%order => order(:extra_used)
        ! Aufträge der Himmelsmodelle kennzeichnen, ihre Matrizen (auch die ihrer Pose) ohne Ort; der Renderer zeichnet
        ! sie vor der Szene mit der Kamera dieser Ansicht im Ursprung. Bühnen haben keine. Nur mit angelegten
        ! Posenfeldern der Ansicht (sonst nähme mark_sky_batches still die des Hauptwegs; heute legt views_prepare sie
        ! immer vorher an).
        if (with_sky .and. allocated(pose_slot) .and. allocated(pose_stamp)) then
            call mark_sky_batches(scene, pose_slot, pose_stamp, frame_stamp)
        else
            scene%has_sky_model = .false.
        end if
        if (view_stage > 0) call make_dense(slots, scene)
        view_request%scene = scene
        view_request%camera = view_camera
        view_request%clear_color = clear_color
        ! Eine Bühne hat einen durchsichtigen Grund (gelöscht auf 0, 0, 0, 0).
        view_request%stage = view_stage > 0
        if (view_stage > 0) view_request%clear_color = 0.0_c_float
        call shortages%close()
    end subroutine collect_view

    ! Die Szene einer Bühnenansicht aus der der Welt: Tonwertkurve, Look, Kantenglättung, Diffusmodell, Uhren und
    ! Materialprogramme bleiben; Licht und Umgebung kommen aus view_lighting, alles Übrige der Welt fällt weg.
    subroutine stage_scene(scene)
        type(frame_scene), intent(inout) :: scene

        scene%lights%sun_direction = view_lighting%sun_direction
        scene%lights%sun_color = view_lighting%sun_color
        scene%lights%ambient = view_lighting%ambient
        scene%lights%sky = view_lighting%sky
        scene%lights%sky_zenith = view_lighting%sky_zenith
        scene%lights%sky_horizon = view_lighting%sky_horizon
        scene%lights%sky_ground = view_lighting%sky_ground
        scene%lights%exposure = view_lighting%exposure
        scene%lights%auto_exposure = .false.
        scene%lights%atmosphere = .false.
        scene%lights%cloud_cover = 0.0_c_float
        scene%lights%fog_visibility = 0.0_c_float
        scene%lights%fog_start = 0.0_c_float
        scene%lights%fog_end = 0.0_c_float
        scene%lights%fog_color_on = .false.
        scene%lights%volume_density = 0.0_c_float
        scene%lights%reflection_strength = 0.0_c_float
        scene%lights%wetness = 0.0_c_float
        scene%lights%bloom_strength = 0.0_c_float
        scene%lights%occlusion_strength = 0.0_c_float
        scene%lights%lens_dirt = 0.0_c_float
        scene%lights%sharpening = 0.0_c_float
        scene%shadows = .false.
        scene%shadow_map_only = .false.
        scene%probes = .false.
        scene%probe_field = .false.
        scene%has_view_model = .false.
        nullify(scene%world_texts, scene%world_glyph_data)
        scene%world_glyph_count = 0
        scene%sprite_count = 0
        scene%sprite_groups = 0
    end subroutine stage_scene

    ! Die Mitglieder der Bühne in Platzfolge nach member_slot (Plätze ab 1).
    subroutine gather_members()
        integer :: total, k
        total = scene_entities%stage_member_total(view_stage)
        if (.not. allocated(member_slot)) allocate(member_slot(max(16, total)))
        if (size(member_slot) < total) then
            deallocate(member_slot)
            allocate(member_slot(2 * total))
        end if
        do k = 1, total
            member_slot(k) = scene_entities%stage_member(view_stage, k)
        end do
        member_count = total
    end subroutine gather_members

    ! Billboards der Mitglieder (und der Eltern außerhalb, extra) drehen sich der Kamera dieser Ansicht zu (wie
    ! face_camera).
    subroutine face_members(extra)
        integer, intent(in) :: extra(:)
        integer :: k, entity
        real(c_float) :: axes(4, 4)
        axes = view_axes(view_camera)
        do k = 1, member_count + size(extra)
            if (k <= member_count) then
                entity = member_slot(k) - 1
            else
                entity = extra(k - member_count) - 1
            end if
            if (billboard_mode(entity) /= 0) call turn_to_camera(matrices(:, :, entity + 1), int(billboard_mode(entity)), view_camera, axes)
        end do
    end subroutine face_members

    ! Plätze (ab 1) aller Eltern außerhalb der Bühne, an deren Knoten (attach-node) ein Mitglied hängt, auch über
    ! mehrere Glieder (Kind an Kind an Figur); jeder einmal, in der Folge des Findens.
    subroutine gather_outside(slots, outside, count)
        integer, intent(in) :: slots
        integer, allocatable, intent(inout) :: outside(:)
        integer, intent(out) :: count
        integer :: link, child
        count = 0
        do link = 1, link_count
            child = scene_entities%resolve(link_child(link))
            if (child < 0 .or. child >= slots) cycle
            if (scene_entities%stage_of(child + 1) /= view_stage) cycle
            call note_outside(child, slots, 0, outside, count)
        end do
    end subroutine gather_outside

    recursive subroutine note_outside(child, slots, depth, outside, count)
        integer, intent(in) :: child, slots, depth
        integer, allocatable, intent(inout) :: outside(:)
        integer, intent(inout) :: count
        integer :: link, parent
        integer, allocatable :: larger(:)
        if (depth >= link_count) return
        do link = 1, link_count
            if (scene_entities%resolve(link_child(link)) /= child) cycle
            parent = scene_entities%resolve(link_parent(link))
            if (parent < 0 .or. parent >= slots) cycle
            if (scene_entities%stage_of(parent + 1) /= view_stage) then
                if (.not. any(outside(:count) == parent + 1)) then
                    if (count == size(outside)) then
                        allocate (larger(2 * count))
                        larger(:count) = outside(:count)
                        call move_alloc(larger, outside)
                    end if
                    count = count + 1
                    outside(count) = parent + 1
                end if
            end if
            call note_outside(parent, slots, depth + 1, outside, count)
        end do
    end subroutine note_outside

    ! Dichte Matrixreihe der Bühne: Mitglied k ist Matrix k (ab 1), die Posen folgen in ihrer Folge dahinter. Alle
    ! Nachschläge je Entity (Uhren, Parameter, Würfelkarten, Texturwechsel, Knoten, Indexfolgen) sind schon geschehen,
    ! als order noch Plätze nannte; danach nennt order die dichten Nummern (ab 0), und member_slot führt zurück zur
    ! Entity.
    subroutine make_dense(slots, scene)
        integer, intent(in) :: slots
        type(frame_scene), intent(inout) :: scene
        integer :: need, k, value

        need = member_count + pose_used
        if (.not. allocated(dense)) allocate(dense(4, 4, max(256, need)))
        if (size(dense, 3) < need) then
            deallocate(dense)
            allocate(dense(4, 4, 2 * need))
        end if
        do k = 1, member_count
            dense(:, :, k) = matrices(:, :, member_slot(k))
        end do
        if (pose_used > 0) dense(:, :, member_count + 1:need) = matrices(:, :, slots + 1:slots + pose_used)
        do k = 1, extra_used
            value = int(order(k))
            if (value < slots) then
                order(k) = int(member_rank(value + 1) - 1, c_int32_t)
            else
                order(k) = int(member_count + value - slots, c_int32_t)
            end if
        end do
        scene%transforms => dense(:, :, :need)
    end subroutine make_dense

    ! Stelle (ab 1) des Platzes slot unter den Mitgliedern (Halbierung, member_slot ist aufsteigend); 1, wenn er fehlt
    ! (kommt nicht vor: order nennt nur Mitglieder).
    integer function member_rank(slot) result(rank)
        integer, intent(in) :: slot
        integer :: low, high, middle
        rank = 1
        low = 1
        high = member_count
        do while (low <= high)
            middle = (low + high) / 2
            if (member_slot(middle) == slot) then
                rank = middle
                return
            else if (member_slot(middle) < slot) then
                low = middle + 1
            else
                high = middle - 1
            end if
        end do
    end function member_rank

    ! Sichtkegel der Kamera dieser Ansicht.
    function view_planes(aspect) result(planes)
        real(c_float), intent(in) :: aspect
        real(c_float) :: planes(4, 6)

        planes = frustum_planes(camera_matrix(view_camera, aspect))
    end function view_planes

    ! Ob ein weiterer Zeichenauftrag Platz hat. Ist der Vorrat voll, wächst er (bis batch_capacity_limit); geht auch das
    ! nicht mehr, zählt der Aufruf einen fehlenden Auftrag.
    function batch_room() result(room)
        logical :: room

        if (batch_count == size(batches)) call grow_batches(batches, batch_count, batch_capacity_limit)
        room = batch_count < size(batches)
        if (.not. room) call miss(LIMIT_BATCHES, 1, size(batches))
    end function batch_room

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
    ! hinweg. Ein Auftrag zeichnet einen Materialteil für alle Exemplare seines Modells in einem Aufruf, und zwischen
    ! den Aufträgen gilt sonst die Folge der Modelle und Teile: Steht ein Exemplar des einen Modells zwischen zweien des
    ! anderen, kann das nur stimmen, wenn Aufträge geteilt werden. Deshalb wird hier jedes Exemplar jedes durchsichtigen
    ! Auftrags ein Stück, die Stücke werden nach der Entfernung der Mitte ihres Teils von der Kamera geordnet (bei
    ! Gleichstand nach der Folge der Aufträge und Exemplare: immer dasselbe, gleich mit wie vielen Threads), und was vom
    ! selben Auftrag aufeinanderfolgt, wird wieder ein Aufruf (draw_order). Die deckenden Aufträge rücken zusammen, die
    ! neuen durchsichtigen folgen ihnen, ihre Exemplare stehen hinten in order. Gerufen wird nur mit Durchsichtigem; die
    ! Arbeitsfelder wachsen und bleiben beim Besitzer. Höchstens BLEND_RUNS Aufrufe entstehen (mehr nur, wenn es schon
    ! mehr Aufträge waren); darüber hinaus werden die fernsten Exemplare je Auftrag zusammengefasst gezeichnet: Dort, in
    ! der Ferne, sind Fehler der Reihenfolge am kleinsten.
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
        if (pieces > instance_capacity_limit - extra_used) then
            ! Eine unsortierte Ersatzfolge wäre falsch. Fehlt die zweite Liste, fehlen diese Stücke ausdrücklich.
            call miss(LIMIT_INSTANCES, pieces, instance_capacity_limit)
            kept = 0
            do i = 1, batch_count
                if (batches(i)%transparent) cycle
                kept = kept + 1
                if (kept /= i) batches(kept) = batches(i)
            end do
            batch_count = kept
            return
        end if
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
        do while (size(batches) - batch_count < BLEND_RUNS .and. size(batches) < batch_capacity_limit)
            call grow_batches(batches, batch_count, batch_capacity_limit)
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
            call reserve_entity(entity, model_index, pose_size, slots)
        end do
    end subroutine reserve_poses

    ! Auch ein Elternmodell außerhalb des Blicks liefert Knoten für sichtbares Angehängtes.
    recursive subroutine reserve_parent(child, slots, depth)
        integer, intent(in) :: child, slots, depth
        integer :: link, parent, model_index
        if (depth >= link_count) return
        do link = 1, link_count
            if (scene_entities%resolve(link_child(link)) /= child) cycle
            parent = scene_entities%resolve(link_parent(link))
            if (parent < 0 .or. parent >= slots) cycle
            call reserve_parent(parent, slots, depth + 1)
            model_index = scene_entities%model_of(parent + 1)
            associate (shown => model_files%loaded_model(model_index))
                if (.not. allocated(shown%skeleton)) cycle
                call reserve_entity(parent, model_index, shown%pose_size, slots)
            end associate
        end do
    end subroutine reserve_parent

    ! Eltern zuerst, unabhängig davon, in welcher Folge das Spiel die Bindungen angelegt hat.
    recursive subroutine place_link(link, depth)
        integer, intent(in) :: link, depth
        integer :: parent, child, ancestor, model_index
        real(c_float) :: placed(4, 4), previous(4, 4), change(4, 4)

        if (depth >= link_count) return
        if (placed_links(link) == frame_stamp) return
        placed_links(link) = frame_stamp
        parent = scene_entities%resolve(link_parent(link))
        child = scene_entities%resolve(link_child(link))
        if (parent < 0 .or. child < 0) return
        do ancestor = 1, link_count
            if (scene_entities%resolve(link_child(ancestor)) == parent) call place_link(ancestor, depth + 1)
        end do
        if (pose_stamp(parent) /= frame_stamp .or. pose_slot(parent) < 0) return
        model_index = scene_entities%model_of(parent + 1)
        associate (shown => model_files%loaded_model(model_index))
            if (link_node(link) < 1 .or. link_node(link) > size(shown%skeleton%parent)) return
        end associate
        placed = matmul(matrices(:, :, pose_slot(parent) + link_node(link)), link_offset(:, :, link))
        if (pose_stamp(child) == frame_stamp .and. pose_slot(child) >= 0) then
            previous = matrices(:, :, child + 1)
            previous(4, :) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            if (any(placed(1:3, :) /= previous(1:3, :))) then
                change = matmul(placed, inverse_affine(previous))
                call rebase_pose(child, model_files%loaded_model(scene_entities%model_of(child + 1)), change)
            end if
        end if
        matrices(:, :, child + 1) = placed
    end subroutine place_link

    subroutine reserve_entity(entity, model_index, pose_size, slots)
        integer, intent(in) :: entity, model_index, pose_size, slots
        if (pose_stamp(entity) == frame_stamp) return
        pose_stamp(entity) = frame_stamp
        if (pose_used + pose_size > pose_capacity_limit .or. pose_jobs == size(pose_job_entity)) then
            pose_slot(entity) = -1
            call miss(LIMIT_POSES, 1, pose_capacity_limit)
            return
        end if
        pose_slot(entity) = slots + pose_used
        pose_used = pose_used + pose_size
        pose_jobs = pose_jobs + 1
        pose_job_entity(pose_jobs) = entity
        pose_job_model(pose_jobs) = model_index
    end subroutine reserve_entity

    ! Dreht die Matrizen aller Entities, die es verlangen, der Kamera zu: Ort und Größe je Achse bleiben, die
    ! Vorderseite des Modells (+z) zeigt zur Kamera, bei BILLBOARD_UPRIGHT nur um die Hochachse gedreht. Die eigene
    ! Drehung der Entity gilt dann nicht.
    subroutine face_camera(slots)
        integer, intent(in) :: slots

        integer :: entity
        real(c_float) :: axes(4, 4)

        axes = view_axes(view_camera)
        do concurrent (entity = 0:slots - 1)
            if (billboard_mode(entity) /= 0) call turn_to_camera(matrices(:, :, entity + 1), int(billboard_mode(entity)), view_camera, axes)
        end do
    end subroutine face_camera


    ! Rechnet die Pose der Entity entity (ab 0) an ihren Platz: erst eine Matrix je Knoten, dann eine je Gelenk
    ! jeder Haut, alle schon mit der Matrix der Entity verrechnet. Schreibt nur dorthin; mehrere Aufrufe für
    ! verschiedene Entities dürfen gleichzeitig laufen.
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
        do concurrent (k = 1:nodes)
            matrices(:, :, base + k) = matmul(matrices(:, :, entity + 1), matrices(:, :, base + k))
            ! Die letzte Zeile der Matrix einer Entity trägt Kennzeichen für den Shader (keine Schatten, Überblenden
            ! der Detailstufen); in die Matrizen der Pose gehören sie nicht.
            matrices(4, 1:3, base + k) = 0.0_c_float
        end do
        ! Knoten, die sich der Kamera zudrehen (Mündungsfeuer, Lichtschein als Teil des Modells). Was an einem
        ! solchen Knoten hängt, dreht sich nicht mit: Gedacht ist es für Blätter des Gerüsts.
        if (allocated(shown%skeleton%billboard)) then
            do concurrent (k = 1:nodes)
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
        do concurrent (k = 1:count)
            matrices(:, :, base + k) = matmul(change, matrices(:, :, base + k))
        end do
        if (allocated(shown%skeleton%billboard)) then
            do concurrent (k = 1:size(shown%skeleton%parent))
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

        integer :: k, base

        if (.not. conceals(entity, shown%skeleton)) return
        if (size(concealed) < size(shown%skeleton%parent)) then
            deallocate(concealed)
            allocate(concealed(2 * size(shown%skeleton%parent)))
        end if
        call concealed_nodes(entity, shown%skeleton, concealed(:size(shown%skeleton%parent)))
        base = pose_slot(entity)
        do k = 1, size(shown%skeleton%parent)
            if (concealed(k)) matrices(1:3, 1:3, base + k) = 0.0_c_float
        end do
    end subroutine conceal_pose

    ! Für ein bewegtes Modell: hängt an order für die Exemplare order(first + 1:first + count) die Nummer der Matrix an,
    ! die an der Stelle offset (ab 0) ihrer Pose steht, und merkt sich die Liste in node_list_first und node_list_count.
    ! Die Posen selbst hat engine_collect_scene vorher gerechnet. first_entity ist die Entity der ersten Matrix (order
    ! trägt dort Matrixnummern, keine Entityplätze), -1 bei leerer Liste.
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
            if (extra_used == instance_capacity_limit) then
                call miss(LIMIT_INSTANCES, 1, instance_capacity_limit)
                cycle
            end if
            extra_used = extra_used + 1
            order(extra_used) = int(pose_slot(entity) + offset, c_int32_t)
            node_list_count = node_list_count + 1
            if (first_entity < 0) first_entity = entity
        end do
    end subroutine list_node_instances

end module engine_views
