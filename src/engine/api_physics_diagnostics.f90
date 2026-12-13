! Lesende Physikdiagnose: Zahlen des letzten Schritts und Aufbauwerte der lebenden Netze.
! Der Zustand gehört der Körperwelt; engine_world braucht dafür keine neuen Felder.
module api_physics_diagnostics
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: engine_world, only: physics, shared_text
    use :: physics_diagnostics, only: DIAG_COUNTERS, DIAG_PHASES, DIAG_NAMES, PHASE_NAMES
    implicit none
    private
    public :: api_set_physics_sleep, api_set_physics_diagnostics, api_physics_stat, api_physics_report
contains
    subroutine api_set_physics_sleep(on)
        logical(c_bool), intent(in) :: on
        physics%sleep_enabled = logical(on)
        if (.not. on) then
            physics%wake = .true.
            physics%rest_time = 0.0_c_float
            physics%still_time = 0.0_c_float
        end if
    end subroutine api_set_physics_sleep

    subroutine api_set_physics_diagnostics(on)
        logical(c_bool), intent(in) :: on
        call physics%diagnostics%enable(logical(on), size(physics%candidate_a))
    end subroutine api_set_physics_diagnostics

    function api_physics_stat(field) result(value)
        integer(c_int), intent(in) :: field
        real(c_float) :: value
        integer :: mesh
        value = 0.0_c_float
        associate (d => physics%diagnostics)
            if (field >= 0 .and. field < DIAG_COUNTERS) then
                value = real(d%counters(field + 1), c_float)
            else if (field >= 16 .and. field < 16 + DIAG_PHASES) then
                value = real(d%milliseconds(field - 15), c_float)
            else if (field >= 28 .and. field < 43) then
                value = real(d%overflows(field - 27), c_float)
            else if (field >= 43 .and. field < 58) then
                value = real(d%full(field - 42), c_float)
            else
                select case(field)
                case(58)
                    value = real(d%overflows(16), c_float)
                case(59)
                    value = real(d%full(16), c_float)
                case(60)
                    value = real(d%ccd_casts, c_float)
                case(61)
                    value = real(d%ccd_hits, c_float)
                case(62)
                    value = real(d%ccd_stops, c_float)
                case(12)
                    value = real(d%active, c_float)
                case(13)
                    value = real(d%fixed, c_float)
                case(14)
                    value = real(d%sleeping, c_float)
                case(15)
                    value = real(d%held, c_float)
                case(25)
                    value = real(d%normal_impulse, c_float)
                case(26, 27)
                    do mesh = 1, physics%mesh_count
                        if (field == 26) value = value + real(physics%meshes(mesh)%memory_bytes(), c_float)
                        if (field == 27) value = value + real(physics%meshes(mesh)%build_ms, c_float)
                    end do
                end select
            end if
        end associate
    end function api_physics_stat

    ! Ohne times bleibt der Abzug wiederholbar; Zeiten nur ausdrücklich für Messungen aufnehmen.
    function api_physics_report(times) result(address)
        logical(c_bool), intent(in) :: times
        type(c_ptr) :: address
        character(len=:), allocatable :: text
        character(len=200) :: row
        integer :: field, mesh
        integer(int64) :: bytes
        real(real64) :: build_ms
        text = 'physics-diagnostics aus'
        if (physics%diagnostics%enabled) text = 'physics-diagnostics an'
        associate (d => physics%diagnostics)
            write(row, '(a,4(i0,1x))') 'bodies active/static/sleeping/held ', d%active, d%fixed, d%sleeping, d%held
            text = text // new_line('a') // trim(row)
            do field = 1, DIAG_COUNTERS
                write(row, '(a,1x,i0)') trim(DIAG_NAMES(field)), d%counters(field)
                text = text // new_line('a') // trim(row)
            end do
            do field = 1, 15
                write(row, '(a,i0,1x,i0)') 'overflow-', field, d%overflows(field)
                text = text // new_line('a') // trim(row)
                write(row, '(a,i0,1x,i0)') 'full-', field, d%full(field)
                text = text // new_line('a') // trim(row)
            end do
            if (physics%ccd_count > 0 .or. d%overflows(16) > 0) then
                write(row, '(a,4(i0,1x))') 'ccd casts/hits/stops/overflow ', &
                    d%ccd_casts, d%ccd_hits, d%ccd_stops, d%overflows(16)
                text = text // new_line('a') // trim(row)
            end if
            bytes = 0_int64
            build_ms = 0.0_real64
            do mesh = 1, physics%mesh_count
                bytes = bytes + physics%meshes(mesh)%memory_bytes()
                build_ms = build_ms + physics%meshes(mesh)%build_ms
            end do
            write(row, '(a,i0)') 'mesh-bytes ', bytes
            text = text // new_line('a') // trim(row)
            if (times) then
                do field = 1, DIAG_PHASES
                    write(row, '(a,1x,f16.6)') trim(PHASE_NAMES(field)) // '-ms', d%milliseconds(field)
                    text = text // new_line('a') // trim(row)
                end do
                write(row, '(a,f16.6)') 'mesh-build-ms ', build_ms
                text = text // new_line('a') // trim(row)
            end if
            write(row, '(a,f16.6)') 'normal-impulse ', &
                merge(0.0_real64, d%normal_impulse, abs(d%normal_impulse) < 0.5e-6_real64)
            text = text // new_line('a') // trim(row)
        end associate
        address = shared_text(text)
    end function api_physics_report
end module api_physics_diagnostics
