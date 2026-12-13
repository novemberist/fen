! GPU-freie Float-Gegenrechnung des Linsenbilds; Hash mit ausdrücklich vorzeichenlosen 32-Bit-Zwischenwerten.
module lens_effects
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: color_grade, only: srgb_encode
    implicit none
    private
    public :: grain_noise, grain_lattice, grain_weight, grain_amplitude, chromatic_shift
    integer(int64), parameter :: MASK32 = int(z'FFFFFFFF',int64)
contains
    pure function hash32(input) result(h)
        integer(int64), intent(in) :: input
        integer(int64) :: h
        ! Produkte in zwei 16-Bit-Teilen: auch der signed-64-Bit-Zwischenwert läuft nicht über.
        h = iand(input,MASK32)
        h = ieor(h,shiftr(h,16))
        h = multiply32(h,int(z'7FEB352D',int64))
        h = ieor(h,shiftr(h,15))
        h = multiply32(h,int(z'846CA68B',int64))
        h = ieor(h,shiftr(h,16))
    end function hash32
    pure function multiply32(a,b) result(c)
        integer(int64), intent(in) :: a,b
        integer(int64) :: c
        c = iand(iand(a,65535_int64)*b + shiftl(iand(shiftr(a,16)*b,65535_int64),16),MASK32)
    end function multiply32
    pure function grain_lattice(x,y,step,channel) result(n)
        integer, intent(in) :: x,y,channel
        integer(int64), intent(in) :: step
        real(c_float) :: n
        integer(int64) :: h
        h = ieor(iand(int(x,int64),MASK32),hash32(int(y,int64)))
        h = ieor(h,hash32(iand(step,MASK32)))
        h = ieor(h,hash32(shiftr(step,32)+173_int64+int(channel,int64)))
        h = hash32(h)
        n = (real(shiftr(h,8),c_float)+0.5_c_float)/16777216.0_c_float-0.5_c_float
    end function grain_lattice
    pure function grain_noise(pixel,size,step,channel) result(n)
        real(c_float), intent(in) :: pixel(2),size
        integer(int64), intent(in) :: step
        integer, intent(in) :: channel
        real(c_float) :: n,p(2),f(2),a,b
        integer :: cell(2)
        p = pixel/size
        cell = floor(p)
        f = p-real(cell,c_float)
        f = f*f*(3-2*f)
        a = grain_lattice(cell(1),cell(2),step,channel)*(1-f(1)) &
            +grain_lattice(cell(1)+1,cell(2),step,channel)*f(1)
        b = grain_lattice(cell(1),cell(2)+1,step,channel)*(1-f(1)) &
            +grain_lattice(cell(1)+1,cell(2)+1,step,channel)*f(1)
        n = a*(1-f(2))+b*f(2)
    end function grain_noise
    pure function grain_weight(luma) result(weight)
        real(c_float), intent(in) :: luma
        real(c_float) :: weight
        weight = 4*luma*(1-luma)
    end function grain_weight
    pure function grain_amplitude(color,strength,color_share) result(amplitude)
        real(c_float), intent(in) :: color(3),strength,color_share
        real(c_float) :: amplitude(3),code(3),slope(3),weight,common_amplitude
        integer :: i
        code = srgb_encode(color)
        weight = grain_weight(sum(code*[.2126_c_float,.7152_c_float,.0722_c_float]))
        do i = 1,3
            slope(i) = 1.0_c_float/12.92_c_float
            if (color(i)>=.0031308_c_float) &
                slope(i) = (2.4_c_float/1.055_c_float)*color(i)**(1.0_c_float-1.0_c_float/2.4_c_float)
        end do
        amplitude = min(.12_c_float*strength*weight*slope,2*min(color,1-color))
        common_amplitude = minval(amplitude)
        amplitude = (1-color_share)*common_amplitude+color_share*amplitude
    end function grain_amplitude
    pure function chromatic_shift(uv,aspect,strength) result(offset)
        real(c_float), intent(in) :: uv(2),aspect,strength
        real(c_float) :: offset(2),radial(2),radius,corner,amount
        radial = (uv-0.5_c_float)*[aspect,1.0_c_float]
        radius = sqrt(sum(radial**2))
        corner = 0.5_c_float*sqrt(aspect**2+1)
        amount = 0.008_c_float*strength*min(radius/corner,1.0_c_float)**2
        offset = radial/max(radius,1e-8_c_float)*amount/[aspect,1.0_c_float]
    end function chromatic_shift
end module lens_effects
