! Area: materials
! Werte, Endpunkte, Punktabstand und bekannte Muster ohne Engine/GPU.
program procedural_noise_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: procedural_noise
    use :: procedural_patterns
    implicit none
    real(c_float) :: p(3),point(3),value,other,f1,f2,edge,a,b
    integer :: dimensions,kind,axis,i,failures
    logical :: different
    integer, parameter :: period(3)=[6,8,4]
    failures=0
    do dimensions=2,3
        do kind=1,7
            different=.false.
            do i=1,31
                p=[0.193_c_float*i,0.347_c_float*i,0.271_c_float*i]
                value=sample_noise(p,period,19,dimensions,kind)
                call check('Rauschen ist endlich in 0..1',ieee_is_finite(value).and.value>=0.and.value<=1)
                other=sample_noise(p,period,20,dimensions,kind)
                if(abs(value-other)>1.0e-7_c_float) different=.true.
                call check('gleicher Startwert exakt',value==sample_noise(p,period,19,dimensions,kind))
                do axis=1,dimensions
                    point=p
                    point(axis)=point(axis)+real(period(axis),c_float)
                    other=sample_noise(point,period,19,dimensions,kind)
                    call check('volle Periode',abs(value-other)<2.0e-5_c_float)
                    point=p
                    point(axis)=0
                    a=sample_noise(point,period,19,dimensions,kind)
                    point(axis)=real(period(axis),c_float)
                    b=sample_noise(point,period,19,dimensions,kind)
                    call check('gegenüberliegende Endpunkte exakt',a==b)
                end do
            end do
            p=[0.37_c_float,1.83_c_float,2.61_c_float]
            call check('anderer Startwert verändert Feld',different)
            do i=0,2
                value=fractal_noise(p,period,21,dimensions,kind,4,i,0.5_c_float,0.4_c_float)
                call check('Fraktale mit Warp in 0..1',ieee_is_finite(value).and.value>=0.and.value<=1)
                do axis=1,dimensions
                    point=p
                    point(axis)=0
                    a=fractal_noise(point,period,21,dimensions,kind,4,i,0.5_c_float,0.4_c_float)
                    point(axis)=1
                    b=fractal_noise(point,period,21,dimensions,kind,4,i,0.5_c_float,0.4_c_float)
                    call check('Fraktale und Warp periodisch',a==b)
                end do
            end do
        end do
        point=feature_point([2,3,1],period,19,dimensions)
        call worley(point,period,19,dimensions,f1,f2,edge)
        call check('Worley F1 an Featurepunkt null',f1<1.0e-6_c_float)
        call check('Worley F2 größer und Kante positiv',f2>f1.and.edge>0)
    end do
    do kind=8,15
        p=[0.173_c_float,0.391_c_float,0.0_c_float]
        value=pattern_value(p,period,7,kind,0.04_c_float,0.08_c_float,0.5_c_float,0.3_c_float,0.2_c_float,0.4_c_float)
        call check('Musterbereich',value>=0.and.value<=1)
        do axis=1,2
            point=p
            point(axis)=0
            a=pattern_value(point,period,7,kind,0.04_c_float,0.08_c_float,0.5_c_float,0.3_c_float,0.2_c_float,0.4_c_float)
            point(axis)=1
            b=pattern_value(point,period,7,kind,0.04_c_float,0.08_c_float,0.5_c_float,0.3_c_float,0.2_c_float,0.4_c_float)
            call check('Muster-Endpunkte exakt',a==b)
        end do
    end do
    a=pattern_value([0.01_c_float,0.01_c_float,0.0_c_float],period,7,PATTERN_CHECKER, &
        0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float)
    b=pattern_value([1.01_c_float/6,0.01_c_float,0.0_c_float],period,7,PATTERN_CHECKER, &
        0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float,0.0_c_float)
    call check('Schachbrett exakt 0/1',a==0.and.b==1)
    if(failures>0) error stop 1
    print '(a)', 'procedural_noise_check: alle Prüfungen bestanden'
contains
    subroutine check(label,ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok
        if(ok) return
        failures=failures+1
        print '(2a)', 'FEHLER: ',label
    end subroutine check
end program procedural_noise_check
