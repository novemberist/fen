! Periodische skalare Felder; Zufallsbits kommen aus dem bestehenden Bewuchs-Hash, nie aus globalem Zustand.
module procedural_noise
    use, intrinsic :: iso_c_binding, only: c_float
    use :: scatter, only: noise, cell_seed_of
    implicit none
    private
    public :: sample_noise, feature_point, worley, fractal_noise, smooth_curve
    integer, parameter, public :: NOISE_VALUE=1, NOISE_PERLIN=2, NOISE_SIMPLEX=3
    integer, parameter, public :: NOISE_F1=4, NOISE_F2=5, NOISE_DIFFERENCE=6, NOISE_EDGE=7
    real(c_float), parameter :: PI2=6.283185307179586_c_float
contains
    pure function smooth_curve(x) result(y)
        real(c_float), intent(in) :: x
        real(c_float) :: y, t
        t=min(1.0_c_float,max(0.0_c_float,x))
        y=t*t*t*(t*(6*t-15)+10)
    end function smooth_curve

    pure function cell_random(cell, period, seed, lane) result(value)
        integer, intent(in) :: cell(3), period(3), seed, lane
        real(c_float) :: value
        integer :: wrapped(3), h
        wrapped=modulo(cell,max(1,period))
        h=cell_seed_of(seed,wrapped(1),wrapped(2))
        h=cell_seed_of(h,wrapped(3),lane)
        value=noise(h,lane)
    end function cell_random

    pure function gradient(cell, period, seed, dimensions) result(g)
        integer, intent(in) :: cell(3), period(3), seed, dimensions
        real(c_float) :: g(3), angle, z, radius
        angle=PI2*cell_random(cell,period,seed,1)
        z=0
        if(dimensions==3) z=2*cell_random(cell,period,seed,2)-1
        radius=sqrt(max(0.0_c_float,1-z*z))
        g=[radius*cos(angle),radius*sin(angle),z]
    end function gradient

    ! p ist in Zellen, period in ganzen Zellen. 2D lässt die dritte Koordinate unbenutzt.
    pure function lattice_noise(p, period, seed, dimensions, slopes) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dimensions
        logical, intent(in) :: slopes
        real(c_float) :: value, f(3), weight, v, g(3), q(3)
        integer :: base(3), cell(3), corner, axis, bit
        q=modulo(p,real(max(1,period),c_float))
        if(dimensions==2) q(3)=0
        base=floor(q)
        f=q-real(base,c_float)
        value=0
        do corner=0,2**dimensions-1
            cell=base
            weight=1
            do axis=1,dimensions
                bit=ibits(corner,axis-1,1)
                cell(axis)=cell(axis)+bit
                if(bit==0) then
                    weight=weight*(1-smooth_curve(f(axis)))
                else
                    weight=weight*smooth_curve(f(axis))
                end if
            end do
            if(slopes) then
                g=gradient(cell,period,seed,dimensions)
                v=dot_product(g,q-real(cell,c_float))
            else
                v=cell_random(cell,period,seed,0)
            end if
            value=value+weight*v
        end do
        if(slopes) value=0.5_c_float+0.5_c_float*value
        value=min(1.0_c_float,max(0.0_c_float,value))
    end function lattice_noise

    ! Simplex in 2/3 Dimensionen: schiefes Gitter, Rangfolge der Koordinaten, kompakte radiale Beiträge.
    pure function simplex_raw(p, seed, dimensions) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: seed, dimensions
        real(c_float) :: value, skew, unskew, x(3), offset(3), t, g(3), factor
        integer :: cell(3), rank(3), step(3), corner, a, b
        if(dimensions==2) then
            skew=(sqrt(3.0_c_float)-1)/2
            unskew=(3-sqrt(3.0_c_float))/6
            factor=70
        else
            skew=1.0_c_float/3
            unskew=1.0_c_float/6
            factor=32
        end if
        cell=0
        cell(:dimensions)=floor(p(:dimensions)+sum(p(:dimensions))*skew)
        x=p-real(cell,c_float)+real(sum(cell),c_float)*unskew
        if(dimensions==2) x(3)=0
        rank=0
        do a=1,dimensions
            do b=a+1,dimensions
                if(x(a)>=x(b)) then
                    rank(a)=rank(a)+1
                else
                    rank(b)=rank(b)+1
                end if
            end do
        end do
        value=0
        do corner=0,dimensions
            step=0
            where(rank(:dimensions)>=dimensions-corner) step(:dimensions)=1
            offset=x-real(step,c_float)+real(corner,c_float)*unskew
            if(dimensions==2) offset(3)=0
            t=merge(0.5_c_float,0.6_c_float,dimensions==2)-dot_product(offset,offset)
            if(t<=0) cycle
            ! Für das unendliche Simplexgitter reicht ein großes Hash-Periodenfeld; die Torusmischung folgt außen.
            g=gradient(cell+step,[1048576,1048576,1048576],seed,dimensions)
            value=value+t**4*dot_product(g,offset)
        end do
        value=min(1.0_c_float,max(0.0_c_float,0.5_c_float+0.5_c_float*factor*value))
    end function simplex_raw

    pure function periodic_simplex(p, period, seed, dimensions) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dimensions
        real(c_float) :: value, q(3), shifted(3), weight, blend
        integer :: corner, axis
        q=modulo(p,real(max(1,period),c_float))
        if(dimensions==2) q(3)=0
        value=0
        do corner=0,2**dimensions-1
            shifted=q
            weight=1
            do axis=1,dimensions
                blend=smooth_curve(q(axis)/real(max(1,period(axis)),c_float))
                if(btest(corner,axis-1)) then
                    shifted(axis)=q(axis)-real(max(1,period(axis)),c_float)
                    weight=weight*blend
                else
                    weight=weight*(1-blend)
                end if
            end do
            value=value+weight*simplex_raw(shifted,seed,dimensions)
        end do
    end function periodic_simplex

    pure function feature_point(cell, period, seed, dimensions) result(point)
        integer, intent(in) :: cell(3), period(3), seed, dimensions
        real(c_float) :: point(3)
        integer :: axis,hash_cell(3)
        hash_cell=cell
        if(dimensions==2) hash_cell(3)=0
        point=real(cell,c_float)
        do axis=1,dimensions
            point(axis)=point(axis)+cell_random(hash_cell,period,seed,axis)
        end do
        if(dimensions==2) point(3)=0
    end function feature_point

    ! Echte Distanzen in Zellen; edge ist die Entfernung zur nächsten Voronoi-Halbierung, nicht F2-F1.
    pure subroutine worley(p, period, seed, dimensions, f1, f2, edge)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dimensions
        real(c_float), intent(out) :: f1, f2, edge
        real(c_float) :: q(3), spot(3), closest(3), distance, delta(3), span
        integer :: base(3), i, j, k, zreach
        q=modulo(p,real(max(1,period),c_float))
        if(dimensions==2) q(3)=0
        base=floor(q)
        f1=huge(f1)
        f2=f1
        closest=0
        zreach=merge(2,0,dimensions==3)
        do k=-zreach,zreach
            do j=-2,2
                do i=-2,2
                    spot=feature_point(base+[i,j,k],period,seed,dimensions)
                    distance=norm2(spot-q)
                    if(distance<f1) then
                        f2=f1
                        f1=distance
                        closest=spot
                    else if(distance<f2) then
                        f2=distance
                    end if
                end do
            end do
        end do
        edge=huge(edge)
        do k=-zreach,zreach
            do j=-2,2
                do i=-2,2
                    spot=feature_point(base+[i,j,k],period,seed,dimensions)
                    delta=spot-closest
                    span=norm2(delta)
                    if(span<1.0e-5_c_float) cycle
                    distance=dot_product((spot+closest)*0.5_c_float-q,delta)/span
                    edge=min(edge,max(0.0_c_float,distance))
                end do
            end do
        end do
    end subroutine worley

    pure function sample_noise(p, period, seed, dimensions, kind) result(value)
        real(c_float), intent(in) :: p(3)
        integer, intent(in) :: period(3), seed, dimensions, kind
        real(c_float) :: value, f1, f2, edge
        select case(kind)
        case(NOISE_VALUE)
            value=lattice_noise(p,period,seed,dimensions,.false.)
        case(NOISE_PERLIN)
            value=lattice_noise(p,period,seed,dimensions,.true.)
        case(NOISE_SIMPLEX)
            value=periodic_simplex(p,period,seed,dimensions)
        case default
            call worley(p,period,seed,dimensions,f1,f2,edge)
            select case(kind)
            case(NOISE_F2)
                value=f2
            case(NOISE_DIFFERENCE)
                value=f2-f1
            case(NOISE_EDGE)
                value=edge
            case default
                value=f1
            end select
            value=min(1.0_c_float,max(0.0_c_float,value))
        end select
    end function sample_noise

    ! mode: 0 fBm, 1 Ridged, 2 Turbulenz; ganzzahlige Verdoppelung erhält die Periode jeder Oktave.
    pure function fractal_noise(uv, period, seed, dimensions, kind, octaves, mode, gain, warp) result(value)
        real(c_float), intent(in) :: uv(3), gain, warp
        integer, intent(in) :: period(3), seed, dimensions, kind, octaves, mode
        real(c_float) :: value, q(3), weight, total, v, displacement(3)
        integer :: axis, octave, scale, octave_seed
        q=modulo(uv,1.0_c_float)
        displacement=0
        if(warp/=0) then
            do axis=1,dimensions
                octave_seed=cell_seed_of(seed,axis,93)
                displacement(axis)=sample_noise(q*real(period,c_float),period,octave_seed,dimensions,NOISE_PERLIN)-0.5_c_float
            end do
            q=q+warp*displacement
        end if
        value=0
        total=0
        weight=1
        scale=1
        do octave=1,max(1,min(8,octaves))
            octave_seed=cell_seed_of(seed,octave,0)
            v=sample_noise(q*real(period*scale,c_float),period*scale,octave_seed,dimensions,kind)
            if(mode==1) v=(1-abs(2*v-1))**2
            if(mode==2) v=abs(2*v-1)
            value=value+weight*v
            total=total+weight
            weight=weight*min(1.0_c_float,max(0.0_c_float,gain))
            scale=scale*2
        end do
        value=value/total
    end function fractal_noise
end module procedural_noise
