! Entities, die der Kamera folgen (attach_camera; in Szenen über model view=true). Jede gebundene Entity hat einen
! Versatz im Raum der Kamera (x rechts, y oben, Blick -z; Drehung und ihre Größe). Zwei Stellen:
!   - je Schritt (follow_camera, aus engine_end_frame nach follow_nodes): die Entity bekommt Kamera mal Versatz als
!     Lage, so sehen Skript, Strahlen und Angehängtes sie dort, wo das Bild sie zeigt;
!   - je Bild (place_camera_models, aus collect_primary nach engine_collect_scene): ihre Matrix und die Matrizen
!     ihrer Pose und alles, was an ihr hängt, werden aus der Kamera des Bildes neu gesetzt (gemischt mit blend, mit
!     dem Blick je Bild). Sonst mischte das Bild den Ort der Entity geradlinig zwischen zwei Schritten,
!     während die Kamera dreht, und mit dem Blick je Bild hinkte sie um bis zu einen Schritt nach.
! Die Liste hält Kennungen (Platz und Generation); was sich nicht mehr auflösen lässt, fällt beim nächsten Schritt
! heraus. Eigener Zustand dieses Moduls statt engine_world; api_clear leert ihn. Ohne gebundene Entity kehren beide
! Stellen sofort zurück: jedes Bild bleibt bitgleich.
module engine_camera_attach
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: compose, decompose, inverse_affine
    use :: renderer, only: camera_view, frame_scene, camera_look
    use :: engine_world, only: scene_entities, model_files, MAX_MODELS, camera, viewport_active, viewport_camera, view_camera
    use :: engine_sky_models, only: pose_range
    use :: engine_world, only: world_pose_slot => pose_slot, world_pose_stamp => pose_stamp, world_frame_stamp => frame_stamp
    implicit none
    private
    public :: camera_attach, camera_detach, camera_attached, forget_camera_attach, forget_all_camera_attach
    public :: follow_camera, place_camera_models

    integer, save :: bound_count = 0
    integer, allocatable, save :: bound_handle(:)
    real(c_float), allocatable, save :: bound_offset(:, :, :)
    ! Je Bild: Plätze (ab 1) mit neu gesetzter Matrix und diese Matrix (für ihre Kinder).
    integer, allocatable, save :: moved_slot(:)
    real(c_float), allocatable, save :: moved_world(:, :, :)

contains

    ! Bindet die Entity (Kennung) an die Kamera: Lage x, y, z und Drehwinkel (Bogenmaß) im Raum der Kamera, ihre
    ! jetzige Größe bleibt. Ersetzt eine frühere Bindung derselben Entity.
    subroutine camera_attach(handle, place, turn)
        integer, intent(in) :: handle
        real(c_float), intent(in) :: place(3), turn(3)

        real(c_float) :: position(3), rotation(3), scale(3)
        integer :: slot, i

        slot = scene_entities%resolve(handle)
        if (.not. scene_entities%is_alive(slot)) return
        call decompose(scene_entities%world_matrix(slot + 1), position, rotation, scale)
        if (.not. allocated(bound_handle)) then
            allocate (bound_handle(8), bound_offset(4, 4, 8))
        end if
        do i = 1, bound_count
            if (bound_handle(i) /= handle) cycle
            bound_offset(:, :, i) = compose(place, turn, scale)
            call follow_camera()
            return
        end do
        if (bound_count == size(bound_handle)) call grow()
        bound_count = bound_count + 1
        bound_handle(bound_count) = handle
        bound_offset(:, :, bound_count) = compose(place, turn, scale)
        ! Gleich an Ort und Stelle, nicht erst am Ende des Schritts.
        call follow_camera()
    contains
        subroutine grow()
            integer, allocatable :: handles(:)
            real(c_float), allocatable :: offsets(:, :, :)
            allocate (handles(2 * size(bound_handle)), offsets(4, 4, 2 * size(bound_handle)))
            handles(:bound_count) = bound_handle(:bound_count)
            offsets(:, :, :bound_count) = bound_offset(:, :, :bound_count)
            call move_alloc(handles, bound_handle)
            call move_alloc(offsets, bound_offset)
        end subroutine grow
    end subroutine camera_attach

    ! Löst die Bindung der Entity (Kennung); ohne Bindung geschieht nichts. Die Entity bleibt, wo sie zuletzt stand.
    subroutine camera_detach(handle)
        integer, intent(in) :: handle

        integer :: i

        do i = 1, bound_count
            if (bound_handle(i) /= handle) cycle
            bound_handle(i:bound_count - 1) = bound_handle(i + 1:bound_count)
            bound_offset(:, :, i:bound_count - 1) = bound_offset(:, :, i + 1:bound_count)
            bound_count = bound_count - 1
            return
        end do
    end subroutine camera_detach

    logical function camera_attached(handle)
        integer, intent(in) :: handle
        camera_attached = .false.
        if (bound_count > 0) camera_attached = any(bound_handle(:bound_count) == handle)
    end function camera_attached

    ! Aus retire_entity: Mit der Entity (Platz ab 0) geht ihre Bindung.
    subroutine forget_camera_attach(entity)
        integer, intent(in) :: entity
        if (bound_count == 0) return
        call camera_detach(int(scene_entities%handle_of(entity)))
    end subroutine forget_camera_attach

    subroutine forget_all_camera_attach()
        bound_count = 0
    end subroutine forget_all_camera_attach

    ! Welt aus Kamera: Spalten rechts, oben, rückwärts (+z der Kamera) und Auge; dieselbe Basis wie die Blickmatrix
    ! des Bildes (camera_look im Renderer).
    pure function camera_frame(view) result(frame)
        type(camera_view), intent(in) :: view
        real(c_float) :: frame(4, 4)
        frame = inverse_affine(camera_look(view))
    end function camera_frame

    ! Je Schritt, nach follow_nodes und vor dem Nachführen angehängter Entities: Lage aus der Kamera des Schritts
    ! (wie engine_collect_scene sie nimmt: mit aktivem Rechteck dessen Kamera).
    subroutine follow_camera()
        real(c_float) :: frame(4, 4), position(3), rotation(3), scale(3)
        integer :: i, kept, slot

        if (bound_count == 0) return
        if (viewport_active(1)) then
            frame = camera_frame(viewport_camera(1))
        else
            frame = camera_frame(camera)
        end if
        kept = 0
        do i = 1, bound_count
            slot = scene_entities%resolve(bound_handle(i))
            if (.not. scene_entities%is_alive(slot)) cycle
            call decompose(matmul(frame, bound_offset(:, :, i)), position, rotation, scale)
            call scene_entities%set_transform(slot, position, rotation, scale)
            kept = kept + 1
            bound_handle(kept) = bound_handle(i)
            bound_offset(:, :, kept) = bound_offset(:, :, i)
        end do
        bound_count = kept
    end subroutine follow_camera

    ! Je Bild nach engine_collect_scene (Hauptbild, Rechteck 1, Fotos): Matrix jeder gebundenen Entity direkt aus der
    ! Kamera des Bildes (view_camera) mal Versatz (nicht über eine Korrektur der gemischten Matrix: weit vom Ursprung
    ! höben sich große Verschiebungen in einfacher Genauigkeit nur ungenau auf). Was an ihr hängt (Eltern vor
    ! Kindern), steht zu ihr wie im Schritt: neue Elternmatrix mal Kehrwert der Elternlage des Schritts mal eigene
    ! Lage des Schritts. Die Matrizen einer Pose gehen um dieselbe Korrektur mit wie ihre Entity; die Gewichte der
    ! Verformungen dahinter sind keine Lage und bleiben.
    subroutine place_camera_models(scene)
        type(frame_scene), intent(inout) :: scene

        real(c_float) :: frame(4, 4), placed(4, 4)
        integer :: i, slot, slots, moved, k, child, parent

        if (bound_count == 0) return
        if (.not. associated(scene%transforms)) return
        slots = scene_entities%slot_count()
        frame = camera_frame(view_camera)
        if (.not. allocated(moved_slot)) allocate (moved_slot(16), moved_world(4, 4, 16))
        moved = 0
        do i = 1, bound_count
            slot = scene_entities%resolve(bound_handle(i)) + 1
            if (slot < 1 .or. slot > slots .or. slot > size(scene%transforms, 3)) cycle
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            placed = matmul(frame, bound_offset(:, :, i))
            call place_entity(slot, placed)
        end do
        ! Angehängte folgen in der Folge der Bindungen (Eltern vor Kindern), auch über mehrere Stufen.
        do i = 1, scene_entities%attachment_count()
            call scene_entities%attachment_handles(i, child, parent)
            if (child < 0 .or. parent < 0) cycle
            parent = scene_entities%resolve(parent) + 1
            do k = 1, moved
                if (moved_slot(k) /= parent) cycle
                slot = scene_entities%resolve(child) + 1
                if (slot >= 1 .and. slot <= slots .and. slot <= size(scene%transforms, 3)) then
                    placed = matmul(matmul(moved_world(:, :, k), inverse_affine(scene_entities%world_matrix(parent))), &
                                    scene_entities%world_matrix(slot))
                    call place_entity(slot, placed)
                end if
                exit
            end do
        end do

    contains

        subroutine place_entity(slot, placed)
            integer, intent(in) :: slot
            real(c_float), intent(in) :: placed(4, 4)

            real(c_float) :: shift(4, 4)
            integer :: first, size_of, matrix, model_index

            shift = matmul(placed, inverse_affine(scene%transforms(:, :, slot)))
            scene%transforms(:, :, slot) = placed
            if (allocated(world_pose_slot) .and. allocated(world_pose_stamp)) then
                call pose_range(slot - 1, world_pose_slot, world_pose_stamp, world_frame_stamp, first, size_of)
                if (size_of > 0) then
                    model_index = scene_entities%model_of(slot)
                    if (model_index >= 1 .and. model_index <= min(model_files%count(), MAX_MODELS)) then
                        associate (shown => model_files%loaded_model(model_index))
                            if (allocated(shown%skeleton)) then
                                if (allocated(shown%skeleton%morph_rest)) size_of = size_of - 1
                            end if
                        end associate
                    end if
                    do matrix = first + 1, min(first + size_of, size(scene%transforms, 3))
                        scene%transforms(:, :, matrix) = matmul(shift, scene%transforms(:, :, matrix))
                    end do
                end if
            end if
            if (moved == size(moved_slot)) call grow_moved()
            moved = moved + 1
            moved_slot(moved) = slot
            moved_world(:, :, moved) = placed
        end subroutine place_entity

        subroutine grow_moved()
            integer, allocatable :: slots_now(:)
            real(c_float), allocatable :: worlds(:, :, :)
            allocate (slots_now(2 * size(moved_slot)), worlds(4, 4, 2 * size(moved_slot)))
            slots_now(:moved) = moved_slot(:moved)
            worlds(:, :, :moved) = moved_world(:, :, :moved)
            call move_alloc(slots_now, moved_slot)
            call move_alloc(worlds, moved_world)
        end subroutine grow_moved

    end subroutine place_camera_models

end module engine_camera_attach
