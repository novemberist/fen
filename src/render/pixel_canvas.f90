! Physische Bildpunkte der Szene und ihr mittiges Zielrechteck im Fenster.
module pixel_canvas
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: iso_c_binding, only: c_float,c_double
    implicit none
    private
    public :: snap_camera
    public :: pixel_size_allowed, pixel_extent, pixel_rectangle, PIXEL_INTEGER, PIXEL_SHARP, PIXEL_AREA, PIXEL_FIT_HEIGHT, PIXEL_LIMIT
    integer, parameter :: PIXEL_LIMIT = 16384
    integer, parameter :: PIXEL_INTEGER=1, PIXEL_SHARP=2, PIXEL_AREA=3, PIXEL_FIT_HEIGHT=4
contains
    ! Nur die gemischte Bildkamera verschieben. Der Rest zählt im Texturbild nach rechts und unten.
    pure subroutine snap_camera(eye,target,axes,height,extent,rest)
        real(c_float), intent(inout) :: eye(3),target(3)
        real(c_float), intent(in) :: axes(:,:),height
        integer, intent(in) :: extent(2)
        real(c_float), intent(out) :: rest(2)
        real(c_double) :: unit,position(2),fraction(2),shift(3)
        rest=0
        if (any(extent<=0) .or. height<=0) return
        unit=real(height,c_double)/extent(2)
        position=matmul(real(axes,c_double),real(eye,c_double))/unit
        position=position-0.5_c_double*mod(extent,2)
        fraction=position-anint(position)
        shift=matmul(transpose(real(axes,c_double)),fraction)*unit
        eye=real(real(eye,c_double)-shift,c_float)
        target=real(real(target,c_double)-shift,c_float)
        rest=real([fraction(1),-fraction(2)],c_float)
    end subroutine

    pure logical function pixel_size_allowed(extent)
        integer, intent(in) :: extent(2)
        pixel_size_allowed = all(extent >= 64) .and. all(extent <= PIXEL_LIMIT)
    end function

    pure function pixel_extent(request, target) result(extent)
        integer, intent(in) :: request(3), target(2)
        integer :: extent(2)
        extent = request(1:2)
        if (request(3) == PIXEL_FIT_HEIGHT) &
            extent(1) = int(max(1_int64, min(int(PIXEL_LIMIT,int64), &
                (int(target(1),int64)*extent(2) + target(2)/2) / max(1,target(2)))))
    end function

    pure function pixel_rectangle(extent, target, mode) result(rect)
        integer, intent(in) :: extent(2), target(2), mode
        integer :: rect(4), factor, box(2)
        factor = minval(target / extent)
        if (mode == PIXEL_FIT_HEIGHT) then
            box = target
        else if (mode == PIXEL_INTEGER .and. factor >= 1) then
            box = extent * factor
        else if (int(target(1),int64)*extent(2) <= int(target(2),int64)*extent(1)) then
            box = [target(1), max(1,int(int(target(1),int64)*extent(2)/extent(1)))]
        else
            box = [max(1,int(int(target(2),int64)*extent(1)/extent(2))), target(2)]
        end if
        rect = [(target-box)/2, box]
    end function
end module
