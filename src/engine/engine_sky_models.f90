! Himmelsmodelle. Eine markierte Entity (entities.f90, sky_model) steht in jedem Bild der Kamera und wird im Renderer
! vor der Szene gezeichnet, als stünde die Kamera in ihrem Ursprung: eigene Blickmatrix nur aus der Drehung der Kamera,
! ohne ferne Schnittebene, ohne Nebel und Schatten, mit eigener Tiefe (renderer.f90, Läufe 5 und 6 in draw_scene). Hier,
! nach dem Zusammenstellen der Szene (engine_collect_scene), bekommen die Aufträge der Himmelsmodelle ihr Kennzeichen
! (draw_batch%sky_model), und ihre Matrizen verlieren den Ort der Entity: Drehung, Größe und die Lage der Knoten
! bleiben. Ohne Himmelsmodell kehrt mark_sky_batches sofort zurück. Weltansichten (view, engine_views.f90) rufen es mit
! ihren eigenen Posenfeldern (Platz und Marke der Pose je Entity, Marke des Bildes).
module engine_sky_models
    use, intrinsic :: iso_c_binding, only: c_float
    use :: renderer, only: frame_scene
    use :: engine_world, only: scene_entities, model_files, MAX_MODELS
    use :: engine_world, only: world_pose_slot => pose_slot, world_pose_stamp => pose_stamp, world_frame_stamp => frame_stamp
    implicit none
    private
    public :: mark_sky_batches, pose_range

    ! Plätze (ab 1) der lebenden Himmelsmodelle dieses Bildes; wächst mit ihrer Zahl.
    integer, allocatable, save :: sky_slots(:)

contains

    subroutine mark_sky_batches(scene, pose_slot, pose_stamp, frame_stamp)
        type(frame_scene), intent(inout) :: scene
        ! Posenfelder eines eigenen Sammlers (Weltansicht); ohne sie die des Hauptwegs (engine_world).
        integer, intent(in), optional :: pose_slot(0:), pose_stamp(0:), frame_stamp

        integer :: count, slot, slots, i, entity, matrix, first, size_of, model_index, k
        real(c_float) :: place(3)
        logical :: found

        scene%has_sky_model = .false.
        if (scene_entities%sky_model_total() <= 0) return
        if (.not. associated(scene%batches) .or. .not. associated(scene%order) .or. .not. associated(scene%transforms)) return
        slots = scene_entities%slot_count()
        if (.not. allocated(sky_slots)) allocate (sky_slots(16))
        count = 0
        do slot = 1, slots
            if (.not. scene_entities%sky_model_of(slot)) cycle
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            if (count == size(sky_slots)) call grow()
            count = count + 1
            sky_slots(count) = slot
        end do
        if (count == 0) return

        ! Aufträge: view_model_run hat die Läufe geteilt, das erste Exemplar steht für den ganzen Auftrag. order nennt
        ! Matrixnummern ab 0: unter slots die Entity selbst, sonst eine Matrix ihrer Pose (Knoten, Gelenke).
        do i = 1, size(scene%batches)
            associate (batch => scene%batches(i))
                batch%sky_model = .false.
                if (batch%instance_count <= 0) cycle
                if (batch%first_instance < 0 .or. batch%first_instance >= size(scene%order)) cycle
                matrix = int(scene%order(batch%first_instance + 1))
                if (matrix < slots) then
                    batch%sky_model = scene_entities%sky_model_of(matrix + 1)
                else
                    found = .false.
                    do k = 1, count
                        call poses_of(sky_slots(k) - 1, first, size_of)
                        if (size_of > 0 .and. matrix >= first .and. matrix < first + size_of) then
                            found = .true.
                            exit
                        end if
                    end do
                    batch%sky_model = found
                end if
                if (batch%sky_model) scene%has_sky_model = .true.
            end associate
        end do

        ! Matrizen: der Ort der Entity fällt weg (die Kamera steht in ihrem Ursprung), auch in den Matrizen ihrer Pose.
        do k = 1, count
            slot = sky_slots(k)
            if (slot > size(scene%transforms, 3)) cycle
            place = scene%transforms(1:3, 4, slot)
            scene%transforms(1:3, 4, slot) = 0.0_c_float
            entity = slot - 1
            call poses_of(entity, first, size_of)
            if (size_of <= 0) cycle
            model_index = scene_entities%model_of(slot)
            ! Die Gewichte der Verformungen hinter der Pose sind keine Lage.
            if (model_index >= 1 .and. model_index <= min(model_files%count(), MAX_MODELS)) then
                associate (shown => model_files%loaded_model(model_index))
                    if (allocated(shown%skeleton)) then
                        if (allocated(shown%skeleton%morph_rest)) size_of = size_of - 1
                    end if
                end associate
            end if
            do matrix = first + 1, min(first + size_of, size(scene%transforms, 3))
                scene%transforms(1:3, 4, matrix) = scene%transforms(1:3, 4, matrix) - place
            end do
        end do

    contains

        subroutine poses_of(entity, first, size_of)
            integer, intent(in) :: entity
            integer, intent(out) :: first, size_of
            if (present(pose_slot) .and. present(pose_stamp) .and. present(frame_stamp)) then
                call pose_range(entity, pose_slot, pose_stamp, frame_stamp, first, size_of)
            else if (allocated(world_pose_slot) .and. allocated(world_pose_stamp)) then
                call pose_range(entity, world_pose_slot, world_pose_stamp, world_frame_stamp, first, size_of)
            else
                first = 0
                size_of = 0
            end if
        end subroutine poses_of

        subroutine grow()
            integer, allocatable :: bigger(:)
            allocate (bigger(2 * size(sky_slots)))
            bigger(:size(sky_slots)) = sky_slots
            call move_alloc(bigger, sky_slots)
        end subroutine grow

    end subroutine mark_sky_batches

    ! Erste Matrixnummer (ab 0) und Zahl der Matrizen der Pose der Entity (ab 0) in diesem Bild; 0, wenn sie keine hat.
    subroutine pose_range(entity, pose_slot, pose_stamp, frame_stamp, first, size_of)
        integer, intent(in) :: entity, frame_stamp
        integer, intent(in) :: pose_slot(0:), pose_stamp(0:)
        integer, intent(out) :: first, size_of

        integer :: model_index

        first = 0
        size_of = 0
        if (entity < 0 .or. entity > ubound(pose_slot, 1) .or. entity > ubound(pose_stamp, 1)) return
        if (pose_stamp(entity) /= frame_stamp .or. pose_slot(entity) < 0) return
        model_index = scene_entities%model_of(entity + 1)
        if (model_index < 1 .or. model_index > min(model_files%count(), MAX_MODELS)) return
        first = pose_slot(entity)
        associate (shown => model_files%loaded_model(model_index))
            size_of = shown%pose_size
        end associate
    end subroutine pose_range

end module engine_sky_models
