! Signalmarke ohne Abhängigkeit von Dateien oder Lua; Handler setzt ausschließlich ein Integerfeld.
module convert_control
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    integer(c_int), volatile, save :: interrupted=0
contains
    subroutine on_interrupt(number) bind(C)
        integer(c_int), value, intent(in) :: number
        if(number==2) interrupted=1
    end subroutine
end module convert_control
