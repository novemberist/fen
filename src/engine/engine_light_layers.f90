! Lichtebenen in den Matrizen eines gesammelten Bildes. Der Wert einer Entity (entities.f90, light_layer_code) steht
! doppelt im zweiten Wert der letzten Zeile ihrer Matrix (entities%mark_light_layers), die Matrizen ihrer Pose (Knoten,
! Gelenke; engine_collect_scene setzt deren letzte Zeile auf 0) bekommen ihn hier, damit mesh.vert ihn auch für bewegte
! Modelle und Häute findet. Ohne Entity mit Angabe kehrt es sofort zurück.
module engine_light_layers
    use, intrinsic :: iso_c_binding, only: c_float
    use :: engine_world, only: model_files, scene_entities
    implicit none
    private

    public :: mark_frame_light_layers

contains

    ! Trägt für die Aufträge 1..jobs (Entity job_entity ab 0, Modell job_model, erste Matrix pose_slot(Entity) ab 0)
    ! den doppelten Lichtebenen-Wert in die Matrizen der Pose ein; die Matrix der Verformungsgewichte am Ende bleibt.
    subroutine mark_frame_light_layers(matrices, jobs, job_entity, job_model, pose_slot)
        real(c_float), contiguous, intent(inout) :: matrices(:, :, :)
        integer, intent(in) :: jobs
        integer, contiguous, intent(in) :: job_entity(:), job_model(:), pose_slot(0:)

        integer :: job, entity, base, count, code

        if (.not. scene_entities%light_layers_used()) return
        call scene_entities%mark_light_layers(matrices)
        do job = 1, min(jobs, size(job_entity), size(job_model))
            entity = job_entity(job)
            if (entity < 0 .or. entity > ubound(pose_slot, 1)) cycle
            base = pose_slot(entity)
            if (base < 0) cycle
            code = scene_entities%light_layer_code(entity)
            if (code == 0) cycle
            associate (shown => model_files%loaded_model(job_model(job)))
                if (.not. allocated(shown%skeleton)) cycle
                count = shown%pose_size
                if (allocated(shown%skeleton%morph_rest)) count = count - 1
            end associate
            count = min(count, size(matrices, 3) - base)
            if (count <= 0) cycle
            matrices(4, 2, base + 1:base + count) = 2.0_c_float * real(code, c_float)
        end do
    end subroutine mark_frame_light_layers

end module engine_light_layers
