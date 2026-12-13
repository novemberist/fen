! Area: render
! Float-Rauschfunktion gegen Double-Interpolation, statistische Grenzen und radialen Versatz prüfen.
program lens_effects_check
    use, intrinsic :: iso_c_binding, only: c_float,c_double
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan,ieee_positive_inf,ieee_is_finite
    use :: lens_effects, only: grain_lattice,grain_noise,grain_weight,grain_amplitude,chromatic_shift
    use :: color_grade, only: color_settings
    implicit none
    type(color_settings) :: color,before
    real(c_float) :: n,pixel(2),offset(2),bad(2),candidate(3),amplitude(3),shade(3)
    real(c_double) :: limit,total,expected,f(2),p(2),radius,corner,radial(2),shift(2)
    integer :: i,j,k,c,cell(2)
    logical :: ok
    ! Hash gegen unabhängige bitweise Multiplikation, Double-Normierung an den 24-Bit-Zentren.
    do i = 0,1023
        n = grain_lattice(i,3*i,9876543210_int64,mod(i,4))
        expected = reference_lattice(i,3*i,9876543210_int64,mod(i,4))
        call require(abs(real(n,c_double)-expected)<7e-8_c_double,'Hash gegen unabhängiges Double-Orakel')
    end do
    do k = 1,4
        total = 0
        do j = 0,511
            do i = 0,511
                pixel = [real(i,c_float)+0.5_c_float,real(j,c_float)+0.5_c_float]
                n = grain_noise(pixel,real(k,c_float),9876543210_int64,0)
                call require(ieee_is_finite(n) .and. abs(n) <= 0.5_c_float,'Rauschen endlich und begrenzt')
                total = total+real(n,c_double)
                ! Unabhängige Double-Gewichte der vier Gitterwerte; gleiche ganzzahlige Hashdefinition.
                p = real(pixel,c_double)/real(k,c_double)
                ! Die Engine teilt in Float: Bei nicht dyadischer Korngröße weicht die Zellposition um bis zu einen
                ! halben Float-Abstand ab, die Glättung (Steigung bis 1,5) trägt das in den Wert.
                limit = 2e-7_c_double+3*real(maxval(spacing(real(abs(p),c_float))),c_double)
                cell = floor(p)
                p = p-real(cell,c_double)
                f = 3*p**2-2*p**3
                expected = real(grain_lattice(cell(1),cell(2),9876543210_int64,0),c_double)*(1-f(1))*(1-f(2)) &
                    +real(grain_lattice(cell(1)+1,cell(2),9876543210_int64,0),c_double)*f(1)*(1-f(2)) &
                    +real(grain_lattice(cell(1),cell(2)+1,9876543210_int64,0),c_double)*(1-f(1))*f(2) &
                    +real(grain_lattice(cell(1)+1,cell(2)+1,9876543210_int64,0),c_double)*f(1)*f(2)
                call require(abs(real(n,c_double)-expected)<limit,'Double-Interpolation')
            end do
        end do
        call require(abs(total/(512*512)) < 0.008_c_double,'Mittelwert nahe null bei jeder Korngröße')
    end do
    do i = 0,100
        shade = [real(i,c_float)/100, .18_c_float, .9_c_float]
        do j = 0,10
            amplitude = grain_amplitude(shade,1._c_float,real(j,c_float)/10)
            call require(all(ieee_is_finite(amplitude)),'Kornamplitude endlich')
            call require(all(shade-.5_c_float*amplitude>=0) .and. all(shade+.5_c_float*amplitude<=1), &
                'Kornausgabe bleibt ohne einseitigen Clamp in 0..1')
            call require(maxval(abs((shade-.5_c_float*amplitude)+(shade+.5_c_float*amplitude)-2*shade)) &
                <2e-7_c_float,'Symmetrisches Korn erhält den linearen Mittelwert')
        end do
    end do
    call require(grain_weight(0._c_float)==0 .and. grain_weight(1._c_float)==0,'Schwarz/Weiß ohne Korngewicht')
    call require(grain_weight(.5_c_float)==1,'Mitten maximales Korngewicht')
    call require(grain_noise([12.5_c_float,14.5_c_float],2._c_float,1_int64,0) /= &
        grain_noise([12.5_c_float,14.5_c_float],2._c_float,2_int64,0),'Spielschritt ändert Muster')
    do i = 0,10
        pixel = [real(i,c_float)/10,0.3_c_float]
        offset = chromatic_shift(pixel,16._c_float/9,1._c_float)
        radial = (real(pixel,c_double)-.5_c_double)*[16._c_double/9,1._c_double]
        radius = norm2(radial)
        corner = norm2([8._c_double/9,.5_c_double])
        shift = radial/max(radius,1e-8_c_double)*(.008_c_double*(radius/corner)**2)/[16._c_double/9,1._c_double]
        call require(maxval(abs(real(offset,c_double)-shift))<2e-9_c_double,'Double-Versatzfunktion')
        call require(norm2(real(offset,c_double)*[16._c_double/9,1._c_double])*1.25<=.010000001_c_double, &
            'Äußerste Probe höchstens ein Prozent Bildhöhe')
    end do
    offset = chromatic_shift([.5_c_float,.5_c_float],16._c_float/9,1._c_float)
    call require(all(offset==0),'Optische Mitte exakt unverändert')
    offset = chromatic_shift([1._c_float,.5_c_float],16._c_float/9,1._c_float)
    call require(offset(1)>0 .and. offset(2)==0,'Rot liest innen, erscheint nach außen; Blau umgekehrt')
    ok = color%set_grain(.7_c_float,2._c_float,.4_c_float)
    call require(ok,'Korn gültig')
    ok = color%set_aberration(.6_c_float)
    call require(ok,'Aberration gültig')
    before = color
    bad = [ieee_value(0._c_float,ieee_quiet_nan),ieee_value(0._c_float,ieee_positive_inf)]
    do i = 1,2
        do c = 1,3
            candidate = [.7_c_float,2._c_float,.4_c_float]
            candidate(c) = bad(i)
            ok = color%set_grain(candidate(1),candidate(2),candidate(3))
            call require(.not.ok,'Jeder nichtendliche Kornparameter abgewiesen')
        end do
        ok = color%set_aberration(bad(i))
        call require(.not.ok,'Nichtendliche Aberration abgewiesen')
    end do
    do i = 1,3
        do j = 0,1
            candidate = [.7_c_float,2._c_float,.4_c_float]
            candidate(i) = -1
            if(j==1) candidate(i)=5
            ok = color%set_grain(candidate(1),candidate(2),candidate(3))
            call require(.not.ok,'Kornbereich abgewiesen')
        end do
    end do
    ok = color%set_aberration(-1._c_float)
    call require(.not.ok,'Aberration unter null')
    ok = color%set_aberration(2._c_float)
    call require(.not.ok,'Aberration über eins')
    call require(color%grain_strength==before%grain_strength .and. color%grain_size==before%grain_size &
        .and. color%grain_color==before%grain_color .and. color%aberration==before%aberration,'Ablehnung atomar')
    call require(.not.color%active(),'Linseneffekte aktivieren keine Farbtonvariante')
    call color%clear()
    call require(color%grain_strength==0 .and. color%aberration==0,'Clear schaltet beide aus')
    print '(a)','lens_effects_check: alle Prüfungen bestanden'
contains
    pure function reference_hash(input) result(h)
        integer(int64), intent(in) :: input
        integer(int64) :: h,factor,product,part
        integer :: round,bit_index
        h = iand(input,int(z'FFFFFFFF',int64))
        do round = 1,2
            h = ieor(h,shiftr(h,17-round))
            factor = int(z'7FEB352D',int64)
            if(round==2) factor = int(z'846CA68B',int64)
            product = 0
            do bit_index = 0,31
                if (.not.btest(factor,bit_index)) cycle
                part = iand(shiftl(h,bit_index),int(z'FFFFFFFF',int64))
                product = iand(product+part,int(z'FFFFFFFF',int64))
            end do
            h = product
        end do
        h = ieor(h,shiftr(h,16))
    end function reference_hash
    pure function reference_lattice(x,y,step,channel) result(value)
        integer, intent(in) :: x,y,channel
        integer(int64), intent(in) :: step
        integer(int64) :: h
        real(c_double) :: value
        h = ieor(int(x,int64),reference_hash(int(y,int64)))
        h = ieor(h,reference_hash(ibits(step,0,32)))
        h = ieor(h,reference_hash(shiftr(step,32)+173+channel))
        h = reference_hash(h)
        value = (real(shiftr(h,8),c_double)+.5_c_double)/16777216._c_double-.5_c_double
    end function reference_lattice
    subroutine require(condition,label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if(.not.condition) then
            print '(2a)','FEHLER: ',label
            error stop 1
        end if
    end subroutine require
end program lens_effects_check
