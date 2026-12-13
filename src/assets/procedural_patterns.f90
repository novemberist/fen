! Kachelmuster auf einem rechteckigen Torus; Steinwerte sind fest aus Zelle und Startwert abgeleitet.
module procedural_patterns
    use, intrinsic :: iso_c_binding, only: c_float
    use :: scatter, only: cell_seed_of, noise
    use :: procedural_noise, only: fractal_noise, smooth_curve, NOISE_PERLIN
    implicit none
    private
    public :: pattern_value
    integer, parameter, public :: PATTERN_BRICK=8, PATTERN_TILE=9, PATTERN_HEX=10, PATTERN_CHECKER=11
    integer, parameter, public :: PATTERN_STRIPES=12, PATTERN_DOTS=13, PATTERN_WOOD=14, PATTERN_MARBLE=15
    real(c_float), parameter :: PI2=6.283185307179586_c_float, ROOT3=1.732050807568877_c_float
contains
    pure function pattern_value(uv, period, seed, kind, gap, bevel, offset, jitter, vary, warp) result(value)
        real(c_float), intent(in) :: uv(3), gap, bevel, offset, jitter, vary, warp
        integer, intent(in) :: period(3), seed, kind
        real(c_float) :: value, q(2), f(2), edge, tone, radius, p(3), grain, closest, distance
        real(c_float) :: centre(2), delta(2), selected(2), size_shift
        integer :: cell(2), row, column, h, i, j, k
        q=modulo(uv(:2),1.0_c_float)*real(period(:2),c_float)
        cell=floor(q)
        f=q-real(cell,c_float)
        select case(kind)
        case(PATTERN_CHECKER)
            value=real(modulo(sum(cell),2),c_float)
            return
        case(PATTERN_STRIPES)
            value=merge(1.0_c_float,0.0_c_float,f(1)>=gap)
            return
        case(PATTERN_DOTS)
            radius=norm2(f-0.5_c_float)
            value=1-smooth_curve((radius-(0.5_c_float-gap))/max(bevel,1.0e-5_c_float))
            return
        case(PATTERN_WOOD,PATTERN_MARBLE)
            p=modulo(uv,1.0_c_float)
            grain=fractal_noise(p,period,seed,2,NOISE_PERLIN,4,0,0.5_c_float,warp)
            if(kind==PATTERN_WOOD) then
                ! Geschlossene Maserung ohne nichtperiodischen radialen Abstand.
                value=0.5_c_float+0.5_c_float*sin(PI2*(q(1)+2*grain))
                value=value**3
            else
                value=0.5_c_float+0.5_c_float*sin(PI2*(q(1)+q(2)+2*grain))
                value=value**8
            end if
            return
        case(PATTERN_HEX)
            ! Dreiecksgitter mit gerader Zeilenzahl passt exakt in die rechteckige Periode.
            q(2)=q(2)*ROOT3/2
            closest=huge(closest)
            selected=0
            row=floor(q(2)*2/ROOT3)
            column=floor(q(1))
            do j=row-1,row+1
                do i=column-1,column+1
                    centre=[real(i,c_float)+0.5_c_float*real(modulo(j,2),c_float),real(j,c_float)*ROOT3/2]
                    distance=sum((q-centre)**2)
                    if(distance>=closest) cycle
                    closest=distance
                    selected=centre
                    cell=[modulo(i,period(1)),modulo(j,period(2))]
                end do
            end do
            delta=q-selected
            edge=huge(edge)
            do k=0,5
                centre=[cos(PI2*real(k,c_float)/6),sin(PI2*real(k,c_float)/6)]
                edge=min(edge,0.5_c_float-dot_product(delta,centre))
            end do
        case default
            if(kind==PATTERN_BRICK) then
                q(1)=modulo(q(1)-offset*real(modulo(cell(2),2),c_float),real(period(1),c_float))
                cell(1)=floor(q(1))
                f(1)=q(1)-real(cell(1),c_float)
            end if
            edge=minval(min(f,1-f))
        end select
        h=cell_seed_of(seed,cell(1),cell(2))
        size_shift=jitter*noise(h,1)*0.2_c_float
        tone=1-vary*noise(h,2)
        value=smooth_curve((edge-gap-size_shift)/max(bevel,1.0e-5_c_float))*tone
    end function pattern_value
end module procedural_patterns
