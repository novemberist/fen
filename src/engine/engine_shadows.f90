! Schattenlisten: tighten_shadow_list kürzt die Listen der Schattenansichten konservativ auf Werfer, deren Schatten
! einen sichtbaren Empfänger treffen kann, und note_shadow_counts zählt je Ansicht Aufträge, Exemplare und Dreiecke.
module engine_shadows
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: math3d, only: cross, normalize
    use :: pipelines, only: SHADOW_CASCADES, SHADOW_VIEWS, SPOT_MAP_SIZE
    use :: renderer, only: frame_scene, camera_matrix
    use :: culling, only: frustum_planes
    use :: shadow_culling, only: sun_receiver_planes, spot_receiver_planes, shadow_receivers, shadow_receiver_ranges
    use :: math3d, only: roll_axes, hinted_axes
    use :: engine_world, only: matrices, model_bounds, model_centers, model_files, order, &
        shadow_batches, shadow_first, shadow_instances, shadow_stats, view_camera
    use :: engine_world, only: scene_entities, link_count, link_child, secondary_active, lights, light_position, light_range
    implicit none
    private

    public :: note_shadow_counts
    public :: shadow_lists_begin, tighten_shadow_list

    real(real64) :: receiver_planes(4, 4)
    real(c_float) :: camera_sides(4, 6)
    logical, allocatable :: safe_models(:), spared_entities(:), list_keep(:)
    integer, allocatable :: list_models(:)

contains

    ! Einmal je Bild, vor den Schattenlisten. Kein Gedächtnis über die Lage von Werfern oder Kamera.
    subroutine shadow_lists_begin(aspect, models, slots, active, direction)
        real(c_float), intent(in) :: aspect
        integer, intent(in) :: models, slots
        logical, intent(in) :: active
        real(c_float), intent(in), optional :: direction(3)
        real(c_float) :: forward(3), side(3), above(3), rays(3, 4), slope
        real(c_float), parameter :: SIGNS(2, 4) = reshape([-1.0_c_float, -1.0_c_float, 1.0_c_float, -1.0_c_float, &
                                                         1.0_c_float, 1.0_c_float, -1.0_c_float, 1.0_c_float], [2, 4])
        integer :: m, i, e

        receiver_planes = 0.0_real64
        if (.not. active .or. secondary_active > 0 .or. models == 0) return
        if (allocated(safe_models)) then
            if (size(safe_models) < models) deallocate(safe_models)
        end if
        if (.not. allocated(safe_models)) allocate(safe_models(models))
        if (allocated(spared_entities)) then
            if (size(spared_entities) < slots) deallocate(spared_entities)
        end if
        if (.not. allocated(spared_entities)) allocate(spared_entities(slots))
        do m = 1, models
            ! Auch Morphs haben ein Gerüst; deren aktueller Rahmen entsteht erst beim Rechnen der Pose.
            associate (shown => model_files%loaded_model(m))
                safe_models(m) = .not. allocated(shown%skeleton)
            end associate
        end do
        spared_entities(:slots) = .false.
        do i = 1, link_count
            e = scene_entities%resolve(link_child(i))
            if (e >= 0) spared_entities(e + 1) = .true.
        end do
        camera_sides = frustum_planes(camera_matrix(view_camera, aspect))
        forward = view_camera%target - view_camera%eye
        if (norm2(forward) < 1.0e-6_c_float) return
        forward = normalize(forward)
        side = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        ! Am Pol unterscheiden sich die Ersatzachsen der Kamerawege; dort kein Ausschluss.
        if (norm2(side) < 1.0e-6_c_float) return
        side = normalize(side)
        above = cross(side, forward)
        if (any(view_camera%up /= 0.0_c_float)) call hinted_axes(forward, view_camera%up, side, above)
        if (view_camera%roll /= 0.0_c_float) call roll_axes(view_camera%roll, side, above)
        slope = tan(0.5_c_float * view_camera%fov_y)
        do i = 1, 4
            rays(:, i) = forward + SIGNS(1, i) * slope * aspect * side + SIGNS(2, i) * slope * above
        end do
        if(present(direction)) then
            call sun_receiver_planes(rays, direction, view_camera%eye, receiver_planes)
        else
            call sun_receiver_planes(rays, lights%sun_direction, view_camera%eye, receiver_planes)
        end if
    end subroutine shadow_lists_begin

    ! Nach find_visible, noch vor Posen und Aufträgen: nur die verwendeten Bereiche je Modell kürzen.
    ! order und seine vollständige Reservierung total bleiben bytegleich, auch bei Nebenansicht aus/an.
    ! light ist 0 für die Sonne, sonst die gewählte Lichtnummer; first bleibt relativ zur vollständigen Ansicht.
    subroutine tighten_shadow_list(scene, view, light, offset, models, total)
        type(frame_scene), intent(in) :: scene
        integer, intent(in) :: view, light, offset, models, total
        real(real64) :: planes(4, 4), margin, span, spread
        integer :: m, start

        if (secondary_active > 0 .or. total == 0) return
        planes = receiver_planes
        span = real(scene%shadow_depth, real64)
        ! 2 Texel Normalenversatz + sqrt(2)*(4 + 1) Texel PCF samt bilinearer Probe < 10 Texel;
        ! Decals verschieben ihre einzelne Probe zusätzlich um 0,05 Welteinheiten (lamps.glsl/decals.frag).
        margin = 10.0_real64 * real(scene%shadow_texel(min(view, SHADOW_CASCADES)), real64) + 0.05_real64
        if (light > 0) then
            call spot_receiver_planes(camera_sides, light_position(:, light), planes)
            span = real(max(light_range(light), 0.5_c_float), real64)
            spread = min(norm2(real(scene%shadow_matrix(1, 1:3, view), real64)), &
                         norm2(real(scene%shadow_matrix(2, 1:3, view), real64)))
            if (spread <= 1.0e-6_real64) return
            ! PCF samt bilinearer Probe bei maximaler Projektionstiefe, plus 0,04 Normalenversatz.
            margin = 0.04_real64 + 3.0_real64 * 2.0_real64 * span / (spread * real(SPOT_MAP_SIZE, real64))
        end if
        if (all(planes == 0.0_real64)) return
        if (allocated(list_models)) then
            if (size(list_models) < total) deallocate(list_models, list_keep)
        end if
        if (.not. allocated(list_models)) allocate(list_models(total), list_keep(total))
        do m = 1, models
            start = shadow_first(m, view)
            list_models(start + 1:start + shadow_instances(m, view)) = m
        end do
        call shadow_receivers(order(offset + 1:offset + total), list_models(:total), matrices, model_centers, model_bounds, &
                              safe_models, spared_entities, planes, margin, span, list_keep(:total))
        call shadow_receiver_ranges(list_keep(:total), shadow_first(:models, view), shadow_instances(:models, view))
    end subroutine tighten_shadow_list

    ! Füllt die Kennzahlen des Bildes (shadow_stats in engine_world): je Ansicht Aufträge, Exemplare, Dreiecke.
    subroutine note_shadow_counts(scene, models)
        type(frame_scene), intent(in) :: scene
        integer, intent(in) :: models

        integer :: view, i
        integer(int64) :: triangles

        shadow_stats = 0
        if (.not. scene%shadows) return
        do view = 1, SHADOW_VIEWS
            triangles = 0
            do i = scene%shadow_first(view) + 1, scene%shadow_first(view) + scene%shadow_count(view)
                triangles = triangles + int(shadow_batches(i)%index_count / 3, int64) * shadow_batches(i)%instance_count
            end do
            shadow_stats(1, view) = int(scene%shadow_count(view), c_int32_t)
            shadow_stats(2, view) = int(sum(shadow_instances(:models, view)), c_int32_t)
            shadow_stats(3, view) = int(min(triangles, int(huge(1_c_int32_t), int64)), c_int32_t)
        end do
    end subroutine note_shadow_counts

end module engine_shadows
