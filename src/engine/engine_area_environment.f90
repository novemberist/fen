! Umgebung je Bereich: die Bereiche der Welt (Zonen mit Umgebung, area_environment.f90) und je Bild die Zuordnung der
! gezeichneten Entities. Jede Entity bekommt den Bereich des Mittelpunkts ihres Hüllquaders in der Welt (POV-Modelle:
! den Ort der Kamera), im Übergangsband einen eigenen gemischten Satz. Die Nummer des Satzes steht als 512 · Satz im
! zweiten Wert der letzten Zeile ihrer Matrix (Bits 9..18; Bit 0 „keine Schatten“, Bits 1..8 Lichtebenen bleiben,
! engine_light_layers.f90), auch in den Matrizen ihrer Pose; die Sätze gehen mit light_setup%area_sets an den Renderer.
! Ohne Bereich kehrt alles sofort zurück und kein Wert ändert sich.
module engine_area_environment
    use, intrinsic :: iso_c_binding, only: c_float
    use :: area_environment, only: area_table, MAX_AREA_SETS, AREA_SET_FLOATS, AREA_ENTITY_FIELDS
    use :: engine_world, only: zone_world, scene_entities, model_centers, model_files
    use :: renderer, only: frame_scene
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: area_world, mark_frame_areas

    ! Bit der Satznummer im Wert der Matrix: darunter Schattenkennzeichen (1) und Lichtebenen (2 · 0..255).
    real(c_float), parameter :: SET_UNIT = 512.0_c_float

    type(area_table), save :: area_world

    ! Zwischenspeicher je Platz: wo die Mitte zuletzt stand, welcher Bereich dort galt und mit welchem Gewicht.
    ! Gilt bis zur nächsten Änderung an Bereichen (cached_revision); eine ruhende Entity prüft so keine Zone neu.
    real(c_float), allocatable, save :: cached_center(:, :), cached_weight(:)
    integer, allocatable, save :: cached_area(:), slot_set(:)
    integer, save :: cached_revision = -1
    real(c_float), save :: sets(AREA_SET_FLOATS, MAX_AREA_SETS) = 0.0_c_float

contains

    ! Ordnet die Entities eines gesammelten Bildes ihren Bereichen zu und schreibt die Satznummern in matrices (Platz
    ! ab 1) und in die Matrizen der Posen (Aufträge wie bei mark_frame_light_layers); die Sätze kommen nach
    ! scene%lights%area_sets. Aufrufen nach mark_frame_light_layers (das den Wert ohne Satz setzt). eye: Ort der
    ! Kamera dieses Bildes (für POV-Modelle). Ohne Bereiche nimmt es nur die Sätze aus der Szene.
    subroutine mark_frame_areas(scene, matrices, jobs, job_entity, job_model, pose_slot, eye)
        type(frame_scene), intent(inout) :: scene
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer, intent(in) :: jobs
        integer, contiguous, intent(in) :: job_entity(:), job_model(:), pose_slot(0:)
        real(c_float), intent(in) :: eye(3)

        integer :: slots, slot, area, used, missed, job, entity, base, count
        real(c_float) :: weight
        logical :: stale

        if (area_world%count > 0) call area_world%refresh(zone_world)
        if (area_world%count == 0) then
            if (allocated(scene%lights%area_sets)) deallocate (scene%lights%area_sets)
            return
        end if
        slots = min(scene_entities%slot_count(), size(matrices, 3))
        call ensure_cache(scene_entities%capacity())
        stale = cached_revision /= area_world%revision
        cached_revision = area_world%revision
        ! Nach einer Änderung an Bereichen gilt kein gemerkter Platz mehr, auch keiner über slots (eine Ansicht mit
        ! kleinerem Feld rechnet nur ihre Plätze neu; die übrigen dürfen keinen alten Bereich behalten).
        if (stale) cached_center = huge(1.0_c_float)
        ! Zuordnung: nur, wo sich die Mitte bewegt hat oder Bereiche sich geändert haben (ergebnisgleich, weil
        ! dieselbe Mitte denselben Bereich ergibt).
        do concurrent (slot = 1:slots)
            block
                real(c_float) :: here(3)
                integer :: found
                real(c_float) :: share
                here = entity_center(matrices(:, :, slot), slot, eye)
                if (any(here /= cached_center(:, slot))) then
                    call area_world%locate(zone_world, here, AREA_ENTITY_FIELDS, found, share)
                    cached_center(:, slot) = here
                    cached_area(slot) = found
                    cached_weight(slot) = share
                end if
            end block
        end do
        ! Sätze in fester Folge (unabhängig von Threads): erst die Bereiche, dann je Entity im Band einer.
        used = area_world%count
        sets(:, :used) = area_world%values(:, :used)
        missed = 0
        do slot = 1, slots
            slot_set(slot) = 0
            if (.not. scene_entities%is_drawn(slot)) cycle
            if (scene_entities%stage_of(slot) /= 0) cycle
            if (scene_entities%sky_model_of(slot)) cycle
            area = cached_area(slot)
            if (area == 0) cycle
            weight = cached_weight(slot)
            if (weight >= 1.0_c_float) then
                slot_set(slot) = area
            else if (weight > 0.0_c_float) then
                if (used < MAX_AREA_SETS) then
                    used = used + 1
                    sets(:, used) = area_world%values(:, area)
                    sets(8, used) = weight
                    slot_set(slot) = used
                else
                    ! Kein Satz mehr frei: der nähere Rand gilt hart (gezählt, nicht still).
                    missed = missed + 1
                    if (weight >= 0.5_c_float) slot_set(slot) = area
                end if
            end if
        end do
        if (missed > 0) call limit_miss("Sätze der Umgebungsbereiche", missed, MAX_AREA_SETS)
        do slot = 1, slots
            matrices(4, 2, slot) = modulo(matrices(4, 2, slot), SET_UNIT) + SET_UNIT * real(slot_set(slot), c_float)
        end do
        ! Posen: die Matrizen der Knoten und Gelenke (nicht die der Verformungsgewichte) tragen den Wert wie die Entity.
        do job = 1, min(jobs, size(job_entity), size(job_model))
            entity = job_entity(job)
            if (entity < 0 .or. entity > ubound(pose_slot, 1) .or. entity >= slots) cycle
            base = pose_slot(entity)
            if (base < 0) cycle
            associate (shown => model_files%loaded_model(job_model(job)))
                if (.not. allocated(shown%skeleton)) cycle
                count = shown%pose_size
                if (allocated(shown%skeleton%morph_rest)) count = count - 1
            end associate
            count = min(count, size(matrices, 3) - base)
            if (count <= 0) cycle
            matrices(4, 2, base + 1:base + count) = modulo(matrices(4, 2, base + 1:base + count), SET_UNIT) &
                                                    + SET_UNIT * real(slot_set(entity + 1), c_float)
        end do
        scene%lights%area_sets = sets(:, :used)
    end subroutine mark_frame_areas

    ! Mitte des Hüllquaders der Entity auf Platz slot in der Welt (aus ihrer Matrix dieses Bildes); POV-Modelle stehen
    ! am Ort der Kamera.
    pure function entity_center(matrix, slot, eye) result(center)
        real(c_float), intent(in) :: matrix(4, 4)
        integer, intent(in) :: slot
        real(c_float), intent(in) :: eye(3)
        real(c_float) :: center(3)

        integer :: model

        if (scene_entities%view_model_of(slot)) then
            center = eye
            return
        end if
        model = scene_entities%model_of(slot)
        center = matrix(1:3, 4)
        if (model >= 1 .and. model <= size(model_centers, 2)) &
            center = center + matmul(matrix(1:3, 1:3), model_centers(:, model))
    end function entity_center

    subroutine ensure_cache(capacity)
        integer, intent(in) :: capacity

        if (allocated(cached_area)) then
            if (size(cached_area) >= capacity) return
            deallocate (cached_center, cached_weight, cached_area, slot_set)
        end if
        allocate (cached_center(3, capacity), cached_weight(capacity), cached_area(capacity), slot_set(capacity))
        cached_center = huge(1.0_c_float)
        cached_weight = 0.0_c_float
        cached_area = 0
        slot_set = 0
        cached_revision = -1
    end subroutine ensure_cache

end module engine_area_environment
