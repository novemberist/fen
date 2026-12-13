! Umwandlung von C-Zeichenketten, wie sie Skripte über die FFI übergeben.
module c_strings
    use, intrinsic :: iso_c_binding, only: c_associated, c_char, c_f_pointer, c_ptr, c_size_t
    implicit none
    private

    public :: c_string

    interface
        ! Aus der C-Standardbibliothek, die ohnehin gelinkt ist.
        function strlen(text) bind(C, name="strlen") result(length)
            import :: c_ptr, c_size_t
            implicit none
            type(c_ptr), value, intent(in) :: text
            integer(c_size_t) :: length
        end function strlen
    end interface

contains

    ! Kopiert eine nullterminierte C-Zeichenkette in eine Fortran-Zeichenkette; NULL ergibt die leere.
    function c_string(text) result(string)
        type(c_ptr), intent(in) :: text
        character(len=:), allocatable :: string

        character(kind=c_char), pointer :: characters(:)
        integer :: length, i

        if (.not. c_associated(text)) then
            string = ""
            return
        end if
        length = int(strlen(text))
        call c_f_pointer(text, characters, [length])
        allocate (character(len=length) :: string)
        do i = 1, length
            string(i:i) = characters(i)
        end do
    end function c_string

end module c_strings
