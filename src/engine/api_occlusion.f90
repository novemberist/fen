! Skript-API: ausdrücklich markierte, blickdichte Quader und die abschaltbare Verdeckung der Hauptkamera.
module api_occlusion
    use, intrinsic :: iso_c_binding, only: c_bool, c_int
    use :: engine_world, only: scene_entities, ENTITY_CAPACITY, occlusion_on, occluder_count, &
        occluder_handles, occluder_kinds, occlusion_hidden, occlusion_rastered, occlusion_triangles
    implicit none
    private
    public :: api_set_occluder, api_occluder, api_set_occlusion_culling, api_occlusion_culling
contains
    subroutine api_set_occluder(entity, kind)
        integer(c_int), intent(in) :: entity, kind
        integer :: i, kept, slot

        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (kind < 0 .or. kind > 2) return
        if (.not. allocated(occluder_handles)) then
            if (kind == 0) return
            allocate(occluder_handles(ENTITY_CAPACITY), occluder_kinds(ENTITY_CAPACITY))
        end if
        ! Entfernte Entities (auch Kinder eines entfernten Elternobjekts) erben keine Markierung.
        kept = 0
        do i = 1, occluder_count
            if (scene_entities%resolve(occluder_handles(i)) < 0) cycle
            if (occluder_handles(i) == entity) cycle
            kept = kept + 1
            occluder_handles(kept) = occluder_handles(i)
            occluder_kinds(kept) = occluder_kinds(i)
        end do
        occluder_count = kept
        if (kind == 0) return
        occluder_count = occluder_count + 1
        occluder_handles(occluder_count) = int(entity)
        occluder_kinds(occluder_count) = int(kind)
    end subroutine api_set_occluder

    function api_occluder(entity) result(marked)
        integer(c_int), intent(in) :: entity
        logical(c_bool) :: marked
        integer :: i
        marked = .false.
        if (scene_entities%resolve(int(entity)) < 0) return
        do i = 1, occluder_count
            if (occluder_handles(i) == entity) marked = .true.
        end do
    end function api_occluder

    subroutine api_set_occlusion_culling(on)
        logical(c_bool), intent(in) :: on
        occlusion_on = on
        if (.not. on) then
            occlusion_hidden = 0
            occlusion_rastered = 0
            occlusion_triangles = 0
        end if
    end subroutine api_set_occlusion_culling

    function api_occlusion_culling() result(on)
        logical(c_bool) :: on
        on = occlusion_on
    end function api_occlusion_culling
end module api_occlusion
