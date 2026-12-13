! Verdeckung der Hauptkamera aus ausdrücklich markierten Quadern dieses Bilds. Schatten und Nebenansicht
! haben eigene Sichtlisten. Ohne Einstellung wird dieses Modul je Bild nicht gerufen.
module engine_culling
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: occlusion, only: depth_image, occluder_shape
    use :: culling, only: frustum_planes
    use :: renderer, only: camera_matrix
    use :: parallel, only: chunk_count, chunk_range
    use :: api_entity_blend, only: entity_blend_set
    use :: engine_world, only: scene_entities, model_files, model_low, model_high, model_sway, model_first, &
        model_instances, matrices, order, view_camera, link_count, link_parent, link_child, held_index, &
        occluder_count, occluder_handles, occluder_kinds, occlusion_hidden, occlusion_rastered, &
        occlusion_triangles, swap_marks
    implicit none
    private
    public :: culling_collect
    type(depth_image), allocatable :: raster
    type(occluder_shape), allocatable :: shapes(:)
    real(c_float), allocatable :: box_matrices(:, :, :), box_low(:, :), box_high(:, :)
    integer, allocatable :: selected(:), entry_model(:)
    logical, allocatable :: spared(:), hidden(:), removed(:)
    logical, allocatable :: safe_model(:), solid_model(:)
contains
    subroutine culling_collect(aspect, models, slots, total)
        real(c_float), intent(in) :: aspect
        integer, intent(in) :: models, slots, total
        real(c_float) :: projection(4, 4), planes(4, 6), middle(3), half(3), center(3), radius
        integer :: i, e, m, part, n, live, used, kept, chunks, chunk, first, last

        occlusion_hidden = 0
        occlusion_rastered = 0
        occlusion_triangles = 0
        if (occluder_count == 0 .or. total == 0) return
        call reserve(slots, total, occluder_count)
        if (allocated(safe_model)) then
            if (size(safe_model) < models) deallocate(safe_model, solid_model)
        end if
        if (.not. allocated(safe_model)) allocate(safe_model(models), solid_model(models))
        do m = 1, models
            associate (shown => model_files%loaded_model(m))
                safe_model(m) = .not. allocated(shown%skeleton) .and. model_sway(m) == 0.0_c_float
                solid_model(m) = sum(shown%parts%index_count) > 0
                do part = 1, size(shown%parts)
                    if (shown%parts(part)%index_count == 0) cycle
                    ! Ausgestanzte und gerasterte Teile (Mischart dither: surface(4) = DITHER_CUTOFF) haben Löcher und
                    ! verdecken nichts.
                    if (shown%parts(part)%transparent .or. shown%parts(part)%surface(4) > 0.0_c_float &
                        .or. shown%parts(part)%base_color(4) < 1.0_c_float) &
                        solid_model(m) = .false.
                end do
            end associate
        end do
        projection = camera_matrix(view_camera, aspect)
        planes = frustum_planes(projection)
        entry_model(:total) = 0
        selected(:slots) = 0
        spared(:slots) = .false.
        removed(:slots) = .false.
        ! Ein Himmelsmodell steht nicht an seinem Ort; nichts verdeckt es, und es verdeckt nichts.
        if (scene_entities%sky_model_total() > 0) then
            do i = 1, slots
                if (scene_entities%sky_model_of(i)) spared(i) = .true.
            end do
        end if
        ! Knotenbindungen werden später mit der Pose nachgeführt: weder Quelle noch Prüfling aus alter Lage.
        do i = 1, link_count
            e = scene_entities%resolve(link_parent(i))
            if (e >= 0) spared(e + 1) = .true.
            e = scene_entities%resolve(link_child(i))
            if (e >= 0) spared(e + 1) = .true.
        end do
        do m = 1, models
            do i = model_first(m) + 1, model_first(m) + model_instances(m)
                e = order(i) + 1
                selected(e) = m
                entry_model(i) = m
            end do
        end do
        ! Nur lebende Verdecker im Kegel. self zählt nur als genau seine gezeichnete Fassung ohne Ausblendband;
        ! proxy zählt unabhängig von visible und Sichtweite. Gerüste und Wind können ihren Rahmen verlassen.
        n = 0
        live = 0
        do i = 1, occluder_count
            e = scene_entities%resolve(occluder_handles(i))
            if (e < 0) cycle
            live = live + 1
            occluder_handles(live) = occluder_handles(i)
            occluder_kinds(live) = occluder_kinds(i)
            e = e + 1
            m = scene_entities%model_of(e)
            if (m < 1 .or. m > models) cycle
            if (spared(e) .or. held_index(e - 1) > 0) cycle
            ! Auf einer Bühne verdeckt nichts die Welt, auch kein Stellvertreter.
            if (scene_entities%stage_of(e) /= 0) cycle
            if (.not. safe_model(m)) cycle
            if (occluder_kinds(live) == 1) then
                if (.not. solid_model(m) .or. swap_marks(e - 1) > 0) cycle
                ! Eine eigene Mischart kann die Entity durchsichtig machen; dann verdeckt sie nichts.
                if (entity_blend_set(e - 1)) cycle
                if (selected(e) /= m) cycle
                if (matrices(4, 3, e) /= 0.0_c_float) cycle
                if (.not. scene_entities%in_world(e)) cycle
            end if
            middle = 0.5_c_float * (model_low(:, m) + model_high(:, m))
            half = 0.5_c_float * (model_high(:, m) - model_low(:, m))
            center = matmul(matrices(1:3, 1:3, e), middle) + matrices(1:3, 4, e)
            ! Frobeniusnorm als sichere Kugel auch bei Scherung durch attach.
            radius = norm2(half) * sqrt(sum(matrices(1:3, 1:3, e)**2))
            if (any(matmul(center, planes(1:3, :)) + planes(4, :) < -radius)) cycle
            n = n + 1
            box_matrices(:, :, n) = matrices(:, :, e)
            box_low(:, n) = model_low(:, m)
            box_high(:, n) = model_high(:, m)
        end do
        occluder_count = live
        if (n == 0) return
        call raster%from_boxes(projection, box_matrices(:, :, :n), box_low(:, :n), box_high(:, :n), shapes, used)
        call raster%expect_gpu(view_camera%near)
        occlusion_rastered = used
        if (used == 0) return
        ! Jede Listenstelle schreibt nur ihr Urteil. Zusammenführen danach in fester Folge; im LOD-Band gilt
        ! die Entity nur dann als verdeckt, wenn beide gezeichneten Rahmen verdeckt sind.
        chunks = chunk_count(total)
        !$omp parallel do schedule(static) private(first, last) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(total, chunks, chunk, first, last)
            call probe_entries(first, last, projection)
        end do
        do i = 1, total
            if (entry_model(i) == 0) cycle
            e = order(i) + 1
            if (.not. hidden(i)) spared(e) = .true.
        end do
        do m = 1, models
            kept = 0
            do i = model_first(m) + 1, model_first(m) + model_instances(m)
                e = order(i) + 1
                if (hidden(i) .and. .not. spared(e)) then
                    if (.not. removed(e)) occlusion_hidden = occlusion_hidden + 1
                    removed(e) = .true.
                    occlusion_triangles = occlusion_triangles + int(model_files%triangles_of(m), int64)
                    cycle
                end if
                kept = kept + 1
                order(model_first(m) + kept) = int(e - 1, c_int32_t)
            end do
            model_instances(m) = kept
        end do
        ! Anfang und reservierte Gesamtlänge bleiben: Schatten/Posen beginnen weiter hinter der vollen Liste.
    end subroutine culling_collect

    subroutine probe_entries(first, last, projection)
        integer, intent(in) :: first, last
        real(c_float), intent(in) :: projection(4, 4)
        integer :: i, e, m
        do concurrent (i = first:last) local(e, m)
            m = entry_model(i)
            hidden(i) = .false.
            if (m == 0) cycle
            e = order(i) + 1
            if (spared(e) .or. held_index(e - 1) > 0 .or. model_sway(m) > 0.0_c_float) cycle
            ! Frei geführte Posen/Morphs haben nicht in jedem Zustand einen zugesagten Hüllquader.
            if (.not. safe_model(m)) cycle
            hidden(i) = raster%hides(projection, matrices(:, :, e), model_low(:, m), model_high(:, m))
        end do
    end subroutine probe_entries

    subroutine reserve(slots, entries, boxes)
        integer, intent(in) :: slots, entries, boxes
        if (.not. allocated(raster)) allocate(raster)
        if (allocated(selected)) then
            if (size(selected) < slots) deallocate(selected, spared, removed)
        end if
        if (.not. allocated(selected)) allocate(selected(slots), spared(slots), removed(slots))
        if (allocated(hidden)) then
            if (size(hidden) < entries) deallocate(hidden, entry_model)
        end if
        if (.not. allocated(hidden)) allocate(hidden(entries), entry_model(entries))
        if (allocated(box_low)) then
            if (size(box_low, 2) < boxes) deallocate(box_matrices, box_low, box_high)
        end if
        if (.not. allocated(box_low)) allocate(box_matrices(4, 4, boxes), box_low(3, boxes), box_high(3, boxes))
    end subroutine reserve
end module engine_culling
