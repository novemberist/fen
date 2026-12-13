! CPU-Transmission mit Double-Quadratur, ohne Grafik und ohne gespeicherte Tabellen.
module atmosphere_reference
    use, intrinsic :: iso_c_binding, only: c_double
    implicit none
    private
    public :: earth_transmission, earth_single_scattering, earth_multiple_scattering
contains
    pure function earth_transmission(height, cosine, aerosol, steps) result(transmission)
        real(c_double), intent(in) :: height, cosine, aerosol
        integer, intent(in), optional :: steps
        real(c_double) :: transmission(3), r, mu, b, distance, h, ds, optical(3), x
        integer :: i, count
        r = 6371.0_c_double + max(0.001_c_double, height*0.001_c_double)
        mu = max(-1.0_c_double,min(1.0_c_double,cosine))
        b = r*mu
        transmission = 0
        if (b < 0) then
            if (b*b > (r-6371.0_c_double)*(r+6371.0_c_double)) return
        end if
        distance = -b + sqrt(b*b+(6471.0_c_double-r)*(6471.0_c_double+r))
        count = 256
        if (present(steps)) count = max(1,steps)
        ds = distance/count
        optical = 0
        do i = 1,count
            x = (i-0.5_c_double)*ds
            h = max(0.0_c_double,sqrt(r*r+2*b*x+x*x)-6371.0_c_double)
            optical = optical + ds*([0.005802_c_double,0.013558_c_double,0.033100_c_double]*exp(-h/8) &
                       + 0.003996_c_double*aerosol/0.9_c_double*exp(-h/1.2_c_double) &
                       + [0.000650_c_double,0.001881_c_double,0.000085_c_double]*max(0.0_c_double,1-abs(h-25)/15))
        end do
        transmission = exp(-optical)
    end function
    ! Unabhängiger direkter CPU-Himmelsmarsch: kein LUT-Mapping und keine GPU-Hilfsfunktionen.
    pure function earth_single_scattering(height, direction, sun, aerosol, steps) result(radiance)
        real(c_double), intent(in) :: height, direction(3), sun(3), aerosol
        integer, intent(in) :: steps
        real(c_double) :: radiance(3), r0, b, disc, distance, ds, x, radius, h, cosine
        real(c_double) :: ext(3), ray(3), mie, ozone, t(3), incoming(3), position(3), g, phase_r, phase_m
        integer :: i
        r0=6371.0_c_double+max(0.001_c_double,height*0.001_c_double)
        b=r0*direction(2)
        distance=-b+sqrt(b*b+(6471.0_c_double-r0)*(6471.0_c_double+r0))
        disc=b*b-(r0-6371.0_c_double)*(r0+6371.0_c_double)
        if(b<0 .and. disc>0) distance=min(distance,-b-sqrt(disc))
        ds=distance/max(1,steps)
        cosine=dot_product(direction,sun)
        phase_r=3*(1+cosine*cosine)/(16*acos(-1.0_c_double))
        g=0.8_c_double
        phase_m=(1-g*g)/(4*acos(-1.0_c_double)*(1+g*g-2*g*cosine)**1.5_c_double)
        t=1
        radiance=0
        do i=1,max(1,steps)
            x=(i-0.5_c_double)*ds
            position=[direction(1)*x,r0+direction(2)*x,direction(3)*x]
            radius=norm2(position)
            h=max(0.0_c_double,radius-6371.0_c_double)
            ray=[0.005802_c_double,0.013558_c_double,0.033100_c_double]*exp(-h/8)
            mie=0.003996_c_double*aerosol*exp(-h/1.2_c_double)
            ozone=max(0.0_c_double,1-abs(h-25)/15)
            ext=ray+mie/0.9_c_double+[0.000650_c_double,0.001881_c_double,0.000085_c_double]*ozone
            incoming=earth_transmission(h*1000,dot_product(position,sun)/radius,aerosol,512)
            radiance=radiance+t*(ray*phase_r+mie*phase_m)*incoming*(1-exp(-ext*ds))/max(ext,1e-12_c_double)
            t=t*exp(-ext*ds)
        end do
    end function
    ! Eigenständige Kugelquadratur für die normierte isotrope Mehrfachquelle.
    pure function earth_multiple_scattering(height, sun_cosine, aerosol, albedo) result(radiance)
        real(c_double), intent(in) :: height,sun_cosine,aerosol,albedo
        real(c_double) :: radiance(3),feedback(3),second(3),t(3),p(3),d(3),q(3),sun(3)
        real(c_double) :: ext(3),ray(3),incoming(3),mie,ozone,h,b,disc,distance,ds,angle,y,radius,w(3)
        integer :: i,j
        sun=[sqrt(max(0.0_c_double,1-sun_cosine**2)),sun_cosine,0.0_c_double]
        p=[0.0_c_double,6371+max(0.001_c_double,height*0.001_c_double),0.0_c_double]
        second=0
        feedback=0
        do j=0,127
            y=1-2*(j+0.5_c_double)/128
            angle=j*acos(-1.0_c_double)*(3-sqrt(5.0_c_double))
            d=[cos(angle)*sqrt(1-y*y),y,sin(angle)*sqrt(1-y*y)]
            radius=norm2(p)
            b=dot_product(p,d)
            distance=-b+sqrt(b*b+(6471-radius)*(6471+radius))
            disc=b*b-(radius-6371)*(radius+6371)
            if(b<0 .and. disc>0) distance=min(distance,-b-sqrt(disc))
            ds=distance/80
            t=1
            do i=0,79
                q=p+d*(i+0.5_c_double)*ds
                radius=norm2(q)
                h=max(0.0_c_double,radius-6371)
                ray=[0.005802_c_double,0.013558_c_double,0.033100_c_double]*exp(-h/8)
                mie=0.003996_c_double*aerosol*exp(-h/1.2_c_double)
                ozone=max(0.0_c_double,1-abs(h-25)/15)
                ext=ray+mie/0.9_c_double+[0.000650_c_double,0.001881_c_double,0.000085_c_double]*ozone
                incoming=earth_transmission(h*1000,dot_product(q,sun)/radius,aerosol,256)
                w=t*(1-exp(-ext*ds))/max(ext,1e-12_c_double)/128
                second=second+w*(ray+mie)*incoming/(4*acos(-1.0_c_double))
                feedback=feedback+w*(ray+mie)
                t=t*exp(-ext*ds)
            end do
            if(b<0 .and. disc>0) then
                q=p+d*distance
                radius=norm2(q)
                incoming=earth_transmission(1.0_c_double,dot_product(q,sun)/radius,aerosol,256)
                second=second+t*albedo/acos(-1.0_c_double)*max(0.0_c_double,dot_product(q,sun)/radius)*incoming/128
            end if
        end do
        radiance=second/max(0.01_c_double,1-feedback)
    end function
end module
