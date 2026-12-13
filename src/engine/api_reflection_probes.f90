! Skript-API der Reflexionsproben. Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über
! die erzeugten Schnittstellen in script_api. Die Gründe nennt der Bind der Komponente reflection-probe in Worten
! (scripts/scene_bindings.fnl).
module api_reflection_probes
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use :: engine_reflection_probes, only: reflection_probes_begin, reflection_probes_add, reflection_probes_commit, &
        reflection_probes_release, reflection_probes_switch, reflection_probes_field
    use :: reflection_probes, only: reflection_probe
    implicit none
    private

    public :: api_reflection_probes_begin, api_reflection_probe_add, api_reflection_probes_commit, &
        api_reflection_probes_clear, api_set_reflection_probes, api_reflection_probes_info

contains

    subroutine api_reflection_probes_begin()
        call reflection_probes_begin()
    end subroutine api_reflection_probes_begin

    function api_reflection_probe_add(number, x, y, z, x0, y0, z0, x1, y1, z1, size, cube, blend, weight) result(reason)
        integer(c_int), intent(in) :: number, size
        real(c_float), intent(in) :: x, y, z, x0, y0, z0, x1, y1, z1, blend, weight
        character(len=*), intent(in) :: cube
        integer(c_int) :: reason

        type(reflection_probe) :: probe

        probe%number = int(number)
        probe%center = [x, y, z]
        probe%low = [x0, y0, z0]
        probe%high = [x1, y1, z1]
        probe%edge = int(size)
        probe%cube = cube
        probe%blend = blend
        probe%weight = weight
        reason = int(reflection_probes_add(probe), c_int)
    end function api_reflection_probe_add

    function api_reflection_probes_commit() result(usable)
        integer(c_int) :: usable

        usable = int(reflection_probes_commit(), c_int)
    end function api_reflection_probes_commit

    subroutine api_reflection_probes_clear()
        call reflection_probes_release()
    end subroutine api_reflection_probes_clear

    subroutine api_set_reflection_probes(on)
        logical(c_bool), intent(in) :: on

        call reflection_probes_switch(logical(on))
    end subroutine api_set_reflection_probes

    function api_reflection_probes_info(field) result(value)
        integer(c_int), intent(in) :: field
        real(c_float) :: value

        value = reflection_probes_field(int(field))
    end function api_reflection_probes_info

end module api_reflection_probes
