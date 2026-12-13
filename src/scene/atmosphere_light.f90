! Gemeinsamer Himmelsvorrat ohne Sonnenscheibe. Die Tabellen im Hauptspeicher entsprechen dem Erdmodell der Kerne
! (atmosphere_model.glsl).
! Keine GPU-Rücklesung; feste Quadratur und Reihenfolge, Referenzniveau 1 m über Meer.
module atmosphere_light
    use, intrinsic :: iso_c_binding, only: c_float, c_double
    use :: atmosphere_reference, only: earth_transmission
    use :: parallel, only: chunk_count,chunk_range
    implicit none
    private
    integer, parameter, public :: SKY_WIDTH=32, SKY_HEIGHT=16, SKY_SAMPLES=SKY_WIDTH*SKY_HEIGHT
    real(c_double), parameter :: PI=acos(-1.0_c_double), RADIUS=6371.0_c_double, TOP=6471.0_c_double
    real(c_double), parameter :: RAY(3)=[0.005802_c_double,0.013558_c_double,0.033100_c_double]
    real(c_double), parameter :: OZONE(3)=[0.000650_c_double,0.001881_c_double,0.000085_c_double]
    ! Schwelle für mehrere Threads: Richtungen mal Streckensegmente je Stück (64 Richtungen bei 32 Segmenten).
    integer, parameter :: MIN_DIRECTION_WORK=2048
    type, public :: sky_supply
        ! Vierer bleiben auf CPU/GPU identisch; x läuft am schnellsten. Gleichflächig in Azimut und y.
        real(c_float) :: radiance(4,SKY_SAMPLES)=0
        real(c_float) :: diffuse(4,6)=0
        real(c_float) :: cloud_base(4)=0
    end type
    type, public :: sky_cache
        real(c_double) :: trans(3,256,64)=0, multiple(3,32,32)=0
        ! Sonnenunabhängige Streckenquadratur: kein exp pro Segment im laufenden Tag.
        real(c_double) :: positions(3,32,SKY_SAMPLES)=0, ray_weights(3,32,SKY_SAMPLES)=0
        real(c_double) :: mie_weights(3,32,SKY_SAMPLES)=0, multi_weights(3,32,SKY_SAMPLES)=0
        real(c_double) :: ground_position(3,SKY_SAMPLES)=0, ground_weight(3,SKY_SAMPLES)=0
        real(c_float) :: aerosol=-1, key(8)=huge(1.0_c_float)
        integer :: segments=0
        type(sky_supply) :: supply
    contains
        procedure :: update
    end type
    public :: supply_radiance, supply_diffuse, sky_direction
contains
    pure function sky_direction(index) result(d)
        integer, intent(in) :: index
        real(c_double) :: d(3), y,a
        y=1-2*(real((index-1)/SKY_WIDTH,c_double)+0.5_c_double)/SKY_HEIGHT
        a=2*PI*(real(modulo(index-1,SKY_WIDTH),c_double)+0.5_c_double)/SKY_WIDTH
        d=[sqrt(1-y*y)*cos(a),y,sqrt(1-y*y)*sin(a)]
    end function
    pure function supply_radiance(table,d) result(color)
        real(c_float), intent(in) :: table(4,SKY_SAMPLES),d(3)
        real(c_float) :: color(3),x,y,fx,fy,horizontal
        integer :: ix,iy,jx,jy
        ! Am Pol denselben festen Azimut null wie im Shader verwenden, kein atan2(0,0).
        horizontal=d(1)
        if(d(1)==0 .and. d(3)==0) horizontal=1
        x=modulo(atan2(d(3),horizontal)/(2*real(PI,c_float)),1.0_c_float)*SKY_WIDTH-0.5_c_float
        y=min(real(SKY_HEIGHT-1,c_float),max(0.0_c_float,(1-d(2))*0.5_c_float*SKY_HEIGHT-0.5_c_float))
        ix=floor(x); iy=floor(y); fx=x-ix; fy=y-iy
        jx=modulo(ix+1,SKY_WIDTH); ix=modulo(ix,SKY_WIDTH); jy=min(iy+1,SKY_HEIGHT-1)
        color=(1-fy)*((1-fx)*table(1:3,1+ix+SKY_WIDTH*iy)+fx*table(1:3,1+jx+SKY_WIDTH*iy)) &
                    +fy*((1-fx)*table(1:3,1+ix+SKY_WIDTH*jy)+fx*table(1:3,1+jx+SKY_WIDTH*jy))
    end function
    pure function supply_diffuse(table,n) result(color)
        real(c_float), intent(in) :: table(4,6),n(3)
        real(c_float) :: color(3)
        integer :: axis,face
        color=0
        do axis=1,3
            face=2*axis-1
            if(n(axis)<0) face=face+1
            color=color+n(axis)**2*table(1:3,face)
        end do
    end function
    pure subroutine medium(p,aerosol,ext,r,m)
        real(c_double), intent(in) :: p(3),aerosol
        real(c_double), intent(out) :: ext(3),r(3),m
        real(c_double) :: h
        h=max(0.0_c_double,norm2(p)-RADIUS)
        r=RAY*exp(-h/8)
        m=0.003996_c_double*aerosol*exp(-h/1.2_c_double)
        ext=r+m/0.9_c_double+OZONE*max(0.0_c_double,1-abs(h-25)/15)
    end subroutine
    pure logical function ground(p,d)
        real(c_double), intent(in) :: p(3),d(3)
        real(c_double) :: r,b
        r=norm2(p); b=dot_product(p,d)
        ground=b<0 .and. b*b>(r-RADIUS)*(r+RADIUS)
    end function
    pure function path(p,d) result(distance)
        real(c_double), intent(in) :: p(3),d(3)
        real(c_double) :: distance,r,b
        r=norm2(p); b=dot_product(p,d)
        distance=-b+sqrt(max(0.0_c_double,b*b+(TOP-r)*(TOP+r)))
        if(ground(p,d)) distance=min(distance,-b-sqrt(max(0.0_c_double,b*b-(r-RADIUS)*(r+RADIUS))))
    end function
    pure function sample_table(table,u,v) result(color)
        real(c_double), intent(in) :: table(:,:,:),u,v
        real(c_double) :: color(3),x,y,fx,fy
        integer :: ix,iy,jx,jy
        x=max(0.0_c_double,min(1.0_c_double,u))*(size(table,2)-1)
        y=max(0.0_c_double,min(1.0_c_double,v))*(size(table,3)-1)
        ix=floor(x)+1; iy=floor(y)+1; jx=min(ix+1,size(table,2)); jy=min(iy+1,size(table,3))
        fx=x-(ix-1); fy=y-(iy-1)
        color=(1-fy)*((1-fx)*table(:,ix,iy)+fx*table(:,jx,iy))+fy*((1-fx)*table(:,ix,jy)+fx*table(:,jx,jy))
    end function
    pure function transmission(self,p,d) result(color)
        class(sky_cache), intent(in) :: self
        real(c_double), intent(in) :: p(3),d(3)
        real(c_double) :: color(3),r,mu
        color=0
        if(ground(p,d)) return
        r=norm2(p); mu=max(-1.0_c_double,min(1.0_c_double,dot_product(p,d)/r))
        color=sample_table(self%trans,0.5_c_double+0.5_c_double*sign(sqrt(abs(mu)),mu), &
                           sqrt(max(0.0_c_double,(r-RADIUS)/100)))
    end function
    subroutine build_tables(self,aerosol)
        class(sky_cache), intent(inout) :: self
        real(c_float), intent(in) :: aerosol
        real(c_double) :: u,v,mu,p(3),sun(3),d(3),q(3),ds,t(3),ext(3),r(3),m,w(3),second(3),feedback(3)
        integer :: x,y,j,i
        do y=1,64
            v=real(y-1,c_double)/63
            do x=1,256
                u=2*real(x-1,c_double)/255-1
                self%trans(:,x,y)=earth_transmission(max(1.0_c_double,100000*v*v),sign(u*u,u), &
                                                   real(aerosol,c_double),80)
            end do
        end do
        ! Dieselbe 32x20-Kugelquadratur wie atmosphere_multi.comp, mit CPU-T-Abfrage.
        do y=1,32
            v=real(y-1,c_double)/31
            p=[0.0_c_double,RADIUS+max(0.001_c_double,100*v*v),0.0_c_double]
            do x=1,32
                mu=2*real(x-1,c_double)/31-1
                sun=[sqrt(max(0.0_c_double,1-mu*mu)),mu,0.0_c_double]
                second=0; feedback=0
                do j=0,31
                    mu=1-2*(j+0.5_c_double)/32
                    u=j*2.399963229728653_c_double
                    d=[cos(u)*sqrt(1-mu*mu),mu,sin(u)*sqrt(1-mu*mu)]
                    ds=path(p,d)/20; t=1
                    do i=0,19
                        q=p+d*(i+0.5_c_double)*ds
                        call medium(q,real(aerosol,c_double),ext,r,m)
                        w=t*(1-exp(-ext*ds))/max(ext,1e-9_c_double)
                        second=second+w*(r+m)/(4*PI)*transmission(self,q,sun)/32
                        feedback=feedback+w*(r+m)/32
                        t=t*exp(-ext*ds)
                    end do
                    if(ground(p,d)) then
                        q=p+d*20*ds
                        second=second+t*0.1_c_double/PI*max(0.0_c_double,dot_product(q,sun)/norm2(q)) &
                               *transmission(self,q+q/norm2(q)*0.001_c_double,sun)/32
                    end if
                end do
                self%multiple(:,x,y)=second/max(0.01_c_double,1-feedback)
            end do
        end do
        self%aerosol=aerosol
    end subroutine
    pure function integrate(self,d,sun,steps) result(l)
        class(sky_cache), intent(in) :: self
        real(c_double), intent(in) :: d(3),sun(3)
        integer, intent(in) :: steps
        real(c_double) :: l(3),p(3),q(3),t(3),ext(3),r(3),m,higher(3),ds,distance,a,b,mu,phase_r,phase_m
        integer :: i
        p=[0.0_c_double,RADIUS+0.001_c_double,0.0_c_double]
        distance=path(p,d); t=1; l=0
        mu=dot_product(d,sun)
        phase_r=3*(1+mu*mu)/(16*PI)
        phase_m=(1-0.8_c_double**2)/(4*PI*(1+0.8_c_double**2-1.6_c_double*mu)**1.5_c_double)
        do i=0,steps-1
            a=real(i,c_double)/steps; b=real(i+1,c_double)/steps
            q=p+d*distance*(a*a+b*b)*0.5_c_double; ds=distance*(b*b-a*a)
            call medium(q,real(self%aerosol,c_double),ext,r,m)
            higher=sample_table(self%multiple,0.5_c_double+0.5_c_double*dot_product(q,sun)/norm2(q), &
                               sqrt(max(0.0_c_double,(norm2(q)-RADIUS)/100)))
            l=l+t*PI*((r*phase_r+m*phase_m)*transmission(self,q,sun)+(r+m)*higher) &
                       *(1-exp(-ext*ds))/max(ext,1e-9_c_double)
            t=t*exp(-ext*ds)
        end do
        if(ground(p,d)) then
            q=p+d*distance
            l=l+t*0.1_c_double*max(0.0_c_double,dot_product(q,sun)/norm2(q)) &
                *transmission(self,q+q/norm2(q)*0.001_c_double,sun)
        end if
    end function
    subroutine build_paths(self)
        class(sky_cache), intent(inout) :: self
        real(c_double) :: p(3),d(3),q(3),ext(3),r(3),m,t(3),w(3),a,b,distance,ds
        integer :: i,j
        p=[0.0_c_double,RADIUS+0.001_c_double,0.0_c_double]
        do j=1,SKY_SAMPLES
            d=sky_direction(j); distance=path(p,d); t=1
            do i=1,32
                a=real(i-1,c_double)/32; b=real(i,c_double)/32
                q=p+d*distance*(a*a+b*b)*0.5_c_double; ds=distance*(b*b-a*a)
                call medium(q,real(self%aerosol,c_double),ext,r,m)
                w=PI*t*(1-exp(-ext*ds))/max(ext,1e-9_c_double)
                self%positions(:,i,j)=q
                self%ray_weights(:,i,j)=w*r
                self%mie_weights(:,i,j)=w*m
                self%multi_weights(:,i,j)=w*(r+m)
                t=t*exp(-ext*ds)
            end do
            q=p+d*distance
            self%ground_position(:,j)=q+q/norm2(q)*0.001_c_double
            self%ground_weight(:,j)=0
            if(ground(p,d)) self%ground_weight(:,j)=t*0.1_c_double
        end do
    end subroutine
    pure function integrate_cached(self,index,sun) result(l)
        class(sky_cache), intent(in) :: self
        integer, intent(in) :: index
        real(c_double), intent(in) :: sun(3)
        real(c_double) :: l(3),q(3),mu,phase_r,phase_m,higher(3),radius_q
        integer :: i
        mu=dot_product(sky_direction(index),sun)
        phase_r=3*(1+mu*mu)/(16*PI)
        phase_m=(1-0.8_c_double**2)/(4*PI*(1+0.8_c_double**2-1.6_c_double*mu)**1.5_c_double)
        l=0
        do i=1,32
            q=self%positions(:,i,index); radius_q=norm2(q)
            higher=sample_table(self%multiple,0.5_c_double+0.5_c_double*dot_product(q,sun)/radius_q, &
                               sqrt(max(0.0_c_double,(radius_q-RADIUS)/100)))
            l=l+(self%ray_weights(:,i,index)*phase_r+self%mie_weights(:,i,index)*phase_m) &
                *transmission(self,q,sun)+self%multi_weights(:,i,index)*higher
        end do
        q=self%ground_position(:,index)
        l=l+self%ground_weight(:,index)*max(0.0_c_double,dot_product(q,sun)/norm2(q))*transmission(self,q,sun)
    end function
    pure function sample_direction(self,index,sun,source,steps,dimming) result(color)
        class(sky_cache), intent(in) :: self
        integer, intent(in) :: index,steps
        real(c_double), intent(in) :: sun(3)
        real(c_float), intent(in) :: source(3),dimming
        real(c_float) :: color(4)
        color=0
        if(steps==32) then
            color(1:3)=real(max(0.0_c_double,integrate_cached(self,index,sun)*source*dimming),c_float)
        else
            color(1:3)=real(max(0.0_c_double,integrate(self,sky_direction(index),sun,steps)*source*dimming),c_float)
        end if
    end function
    subroutine update(self,sun,source,aerosol,cover,cloud_height,sea_level,steps)
        class(sky_cache), intent(inout) :: self
        real(c_float), intent(in) :: sun(3),source(3),aerosol,cover,cloud_height,sea_level
        integer, intent(in), optional :: steps
        real(c_float) :: key(8),dimming
        real(c_double) :: d(3),s(3),color(3),height
        integer :: i,face,axis,count,chunks,chunk,first,last
        key=[sun,source,cover,cloud_height-sea_level]
        count=32
        if(present(steps)) count=max(1,steps)
        if(self%aerosol==aerosol .and. all(self%key==key) .and. self%segments==count) return
        if(self%aerosol/=aerosol) then
            call build_tables(self,aerosol)
            call build_paths(self)
        end if
        self%key=key; self%segments=count; self%supply=sky_supply()
        s=real(sun,c_double)
        ! Grobe Wolkenfüllung für GI, keine zusätzliche Wetterdimmung der direkten Sonne.
        dimming=1-0.65_c_float*cover
        ! Die Richtungen sind unabhängig und schreiben nur ihre eigene Spalte: Die Schleife teilt sie in Stücke, das
        ! Ergebnis hängt nicht von der Zahl der Threads ab. Die diffuse Quadratur behält danach ihre feste Summenfolge.
        chunks=chunk_count(SKY_SAMPLES*min(count,32),MIN_DIRECTION_WORK)
        !$omp parallel do schedule(static) private(first,last) num_threads(chunks) if(chunks>1)
        do chunk=1,chunks
        call chunk_range(SKY_SAMPLES,chunks,chunk,first,last)
        do concurrent(i=first:last)
            self%supply%radiance(:,i)=sample_direction(self,i,s,source,count,dimming)
        end do
        end do
        !$omp end parallel do
        ! Feste Summenfolge nach der unabhängigen Richtungsrechnung.
        do i=1,SKY_SAMPLES
            d=sky_direction(i)
            color=real(self%supply%radiance(1:3,i),c_double)
            do face=1,6
                axis=(face+1)/2
                height=d(axis)*merge(1.0_c_double,-1.0_c_double,modulo(face,2)==1)
                self%supply%diffuse(1:3,face)=self%supply%diffuse(1:3,face) &
                    +real(color*max(0.0_c_double,height)*4/SKY_SAMPLES,c_float)
            end do
        end do
        self%supply%cloud_base(1)=cloud_height-sea_level
    end subroutine
end module atmosphere_light
