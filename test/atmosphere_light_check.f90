! Area: sky
! Himmelsvorrat: Maßstab, Sonne unter dem Horizont, stetige Abfrage und feste Quadratur ohne GPU.
program atmosphere_light_check
    use, intrinsic :: iso_c_binding, only: c_float,c_double
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: atmosphere_light, only: sky_cache,sky_supply,SKY_SAMPLES,SKY_WIDTH,supply_radiance,supply_diffuse,sky_direction
    use :: light_field, only: sky_light,sky_radiance
    implicit none
    type(sky_cache), save :: cache
    type(sky_supply) :: noon,coarse
    type(sky_light) :: sky
    real(c_float) :: sun(3),color(3),error,day_level
    real(c_double) :: angle
    integer :: i,failures
    failures=0
    sun=[0.5_c_float,sqrt(0.75_c_float),0.0_c_float]
    call cache%update(sun,[1.0_c_float,1.0_c_float,1.0_c_float],1.0_c_float,0.0_c_float, &
                      1500.0_c_float,0.0_c_float)
    noon=cache%supply
    call check(all(ieee_is_finite(noon%radiance)) .and. minval(noon%radiance)>=0,'endlicher positiver Tageshimmel')
    day_level=maxval(noon%diffuse)
    call check(day_level>0.01 .and. day_level<2,'diffuses Licht im Bestrahlungsmaß ohne doppelte Quelle')
    call cache%update(sun,[2.0_c_float,2.0_c_float,2.0_c_float],1.0_c_float,0.0_c_float, &
                      1500.0_c_float,0.0_c_float)
    call check(maxval(abs(cache%supply%radiance-2*noon%radiance))<1e-6,'lineare Quellenergie')
    sky%atmosphere=.true.; sky%radiance=noon%radiance
    do i=1,SKY_SAMPLES
        color=sky_radiance(sky,real(sky_direction(i),c_float))
        call check(maxval(abs(color-noon%radiance(1:3,i)))<2e-5,'CPU-Messpunkte lesen dieselben Richtungswerte')
    end do
    color=supply_radiance(noon%radiance,[1.0_c_float,0.0_c_float,-1e-7_c_float]) &
          -supply_radiance(noon%radiance,[1.0_c_float,0.0_c_float,1e-7_c_float])
    call check(maxval(abs(color))<1e-5,'umlaufende Azimutnaht')
    ! An den Polen gilt Azimut null: Mittel der ersten/letzten Spalte der jeweiligen Randzeile.
    color=supply_radiance(noon%radiance,[0.0_c_float,1.0_c_float,0.0_c_float])
    call check(maxval(abs(color-0.5_c_float*(noon%radiance(1:3,1)+noon%radiance(1:3,SKY_WIDTH))))<1e-7, &
               'Zenit mit festem Azimut null')
    color=supply_radiance(noon%radiance,[-0.0_c_float,-1.0_c_float,0.0_c_float])
    call check(maxval(abs(color-0.5_c_float*(noon%radiance(1:3,SKY_SAMPLES-SKY_WIDTH+1) &
              +noon%radiance(1:3,SKY_SAMPLES))))<1e-7,'Nadir mit festem Azimut null, auch bei negativem Nullwert')
    color=supply_diffuse(noon%diffuse,[0.0_c_float,1.0_c_float,0.0_c_float])
    call check(all(color==noon%diffuse(1:3,3)),'diffuse Achsen ohne zweiten Himmelsanteil')
    do i=1,3
        angle=real(merge(0,-6,i==1),c_double)*acos(-1.0_c_double)/180
        if(i==3) angle=-18*acos(-1.0_c_double)/180
        sun=real([cos(angle),sin(angle),0.0_c_double],c_float)
        call cache%update(sun,[1.0_c_float,1.0_c_float,1.0_c_float],1.0_c_float,0.0_c_float, &
                          1500.0_c_float,0.0_c_float)
        coarse=cache%supply
        call cache%update(sun,[1.0_c_float,1.0_c_float,1.0_c_float],1.0_c_float,0.0_c_float, &
                          1500.0_c_float,0.0_c_float,steps=128)
        error=maxval(abs(cache%supply%diffuse-coarse%diffuse))/max(1e-5_c_float,maxval(cache%supply%diffuse))
        print '(a,i0,a,f10.6)', 'Weltlicht: Quadraturfall ',i,' relativer Fehler ',error
        call check(error<0.10,'32 gegen 128 Streckensegmente')
    end do
    call check(maxval(cache%supply%diffuse)<day_level*0.001,'Sonne unter dem Horizont: kein festes Tageslicht')
    if(failures>0) stop 1
    print '(a)', 'atmosphere_light_check: alle Prüfungen bestanden'
contains
    subroutine check(ok,label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if(ok) return
        failures=failures+1
        print '(2a)', 'FEHLER: ',label
    end subroutine
end program
