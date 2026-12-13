! Zuschaltbare, ausschließlich lesende Wächter. Fundstellen bleiben bis zum Laufende im Abzug.
module api_guards
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_float, c_int32_t, c_ptr, c_f_pointer
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: bodies, only: BODY_NONE
    use :: engine_world, only: physics, scene_entities, shared_text
    use :: api_report, only: api_step_number
    implicit none
    private
    public :: api_set_guards, api_guard_report, guard_step, guards_on
    public :: api_tracks_enable, tracks_running

    integer :: guard_number = 0
    integer, parameter :: GUARD_KINDS = 5
    character(len=16), parameter :: NAMES(GUARD_KINDS) = [character(len=16) :: &
        "POSITION", "VELOCITY", "ROTATION", "JUMP", "OUTSIDE"]
    logical :: guards_on = .false., tracks_running = .false.
    logical :: found(GUARD_KINDS) = .false.
    character(len=256) :: first(GUARD_KINDS) = ""
    real(c_float) :: jump_limit = 3.0_c_float, world_limit = 100000.0_c_float
    real(c_float), allocatable :: previous(:, :)
    integer(c_int32_t), allocatable :: old_handles(:)

contains

    subroutine api_tracks_enable(on)
        logical(c_bool), intent(in) :: on
        tracks_running = on
    end subroutine api_tracks_enable

    subroutine api_set_guards(on, jump, extent)
        logical(c_bool), intent(in) :: on
        real(c_float), intent(in) :: jump, extent
        integer :: capacity
        logical :: was_on
        was_on = guards_on
        guards_on = on
        if (.not. guards_on) return
        if (.not. ieee_is_finite(jump)) then
            guards_on = .false.
            return
        end if
        if (.not. ieee_is_finite(extent)) then
            guards_on = .false.
            return
        end if
        if (jump <= 0 .or. extent <= 0) then
            guards_on = .false.
            return
        end if
        jump_limit = jump
        world_limit = extent
        capacity = scene_entities%capacity()
        if (capacity <= 0) then
            guards_on = .false.
            return
        end if
        if (.not. allocated(previous)) then
            allocate(previous(3, capacity), old_handles(capacity))
            previous = 0
            old_handles = -1
        end if
        if (.not. was_on) old_handles = -1
    end subroutine api_set_guards

    subroutine note(kind, entity, field, value)
        integer, intent(in) :: kind, entity
        character(len=*), intent(in) :: field
        real(c_double), intent(in) :: value
        if (found(kind)) return
        found(kind) = .true.
        write(first(kind), '(a,a,a,i0,a,i0,a,a,a,es24.16e3)') &
            "Wächter ", trim(NAMES(kind)), " entity ", entity, " Schritt ", guard_number, &
            " ", field, " ", value
        print '(a)', trim(first(kind))
    end subroutine note

    subroutine finite(kind, entity, field, value)
        integer, intent(in) :: kind, entity
        character(len=*), intent(in) :: field
        real(c_float), intent(in) :: value
        if (.not. ieee_is_finite(value)) call note(kind, entity, field, real(value, c_double))
    end subroutine finite

    ! Am Anfang vor der Physik (auch für NaN aus einer Kanal-Anfrage), am Ende nach dem Skript.
    ! Nur der zweite Aufruf merkt die Lage für den Sprungvergleich des nächsten Schritts.
    subroutine guard_step(remember)
        logical, intent(in) :: remember
        real(c_float), pointer :: px(:), py(:), pz(:), rx(:), ry(:), rz(:)
        integer(c_int32_t), pointer :: handles(:)
        integer :: capacity, slot, entity, component
        real(c_double) :: distance
        if (.not. guards_on) return
        guard_number = api_step_number()
        if (.not. remember) guard_number = guard_number + 1
        capacity = scene_entities%capacity()
        call c_f_pointer(scene_entities%handles_address(), handles, [capacity])
        call c_f_pointer(scene_entities%array_address(0), px, [capacity])
        call c_f_pointer(scene_entities%array_address(1), py, [capacity])
        call c_f_pointer(scene_entities%array_address(2), pz, [capacity])
        call c_f_pointer(scene_entities%array_address(3), rx, [capacity])
        call c_f_pointer(scene_entities%array_address(4), ry, [capacity])
        call c_f_pointer(scene_entities%array_address(5), rz, [capacity])
        do slot = 1, scene_entities%slot_count()
            entity = int(handles(slot))
            if (entity < 0) then
                if (remember) old_handles(slot) = -1
                cycle
            end if
            call finite(1, entity, "x", px(slot))
            call finite(1, entity, "y", py(slot))
            call finite(1, entity, "z", pz(slot))
            call finite(3, entity, "rx", rx(slot))
            call finite(3, entity, "ry", ry(slot))
            call finite(3, entity, "rz", rz(slot))
            if (allocated(physics%kind)) then
                if (physics%kind(slot) /= BODY_NONE) then
                    call finite(2, entity, "vx", physics%velocity_x(slot))
                    call finite(2, entity, "vy", physics%velocity_y(slot))
                    call finite(2, entity, "vz", physics%velocity_z(slot))
                    do component = 1, 4
                        call finite(3, entity, "spin", physics%spin(component, slot))
                    end do
                    do component = 1, 3
                        call finite(3, entity, "angular", physics%angular(component, slot))
                    end do
                    if (ieee_is_finite(px(slot)) .and. ieee_is_finite(py(slot)) .and. ieee_is_finite(pz(slot))) then
                        if (max(abs(px(slot)), abs(py(slot)), abs(pz(slot))) > world_limit) &
                            call note(5, entity, "max-abs-position", real(max(abs(px(slot)), abs(py(slot)), abs(pz(slot))), c_double))
                    end if
                end if
            end if
            if (.not. remember) cycle
            if (ieee_is_finite(px(slot)) .and. ieee_is_finite(py(slot)) .and. ieee_is_finite(pz(slot))) then
                if (old_handles(slot) == handles(slot)) then
                    ! In doppelter Genauigkeit auswerten, damit große endliche Orte nicht überlaufen.
                    distance = sqrt(sum((real([px(slot), py(slot), pz(slot)], kind=c_double) - &
                        real(previous(:, slot), kind=c_double))**2))
                    if (distance > jump_limit) call note(4, entity, "distance", distance)
                end if
                previous(:, slot) = [px(slot), py(slot), pz(slot)]
                old_handles(slot) = handles(slot)
            else
                old_handles(slot) = -1
            end if
        end do
    end subroutine guard_step

    function api_guard_report() result(address)
        type(c_ptr) :: address
        character(len=:), allocatable :: text
        integer :: kind
        text = "guards"
        do kind = 1, GUARD_KINDS
            if (found(kind)) text = text // new_line("a") // "  " // trim(first(kind))
        end do
        address = shared_text(text)
    end function api_guard_report
end module api_guards
