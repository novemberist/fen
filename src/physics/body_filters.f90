! Symmetrische Filter ohne Bedeutung der Clique-Nummern. Strahlen ohne visible_only beachten query_visible nicht.
module body_filters
    use, intrinsic :: iso_c_binding, only: c_int32_t
    implicit none
    private
    public :: body_filter, filters_match

    type :: body_filter
        integer(c_int32_t) :: membership = 1_c_int32_t, mask = -1_c_int32_t
        logical :: query_visible = .true., solver_enabled = .true.
    end type body_filter
contains
    pure function filters_match(a, b) result(matches)
        type(body_filter), intent(in) :: a, b
        logical :: matches
        matches = iand(a%membership, b%mask) /= 0 .and. iand(b%membership, a%mask) /= 0
    end function filters_match
end module body_filters
