! Topologie, Nahtteilung und Prüfung parametrischer Netze, ohne Grafik oder Weltzustand.
module parametric_mesh
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private
    public :: sort_edges, mesh_builder, finish_mesh, validate_mesh, cross3, unit3, unique_columns
    ! Rohdreiecke je erzeugtem Modell; Überschreiten liefert Fehler statt Kürzen.
    integer, parameter, public :: MAX_SHAPE_TRIANGLES=32768
    ! Auch die drei Nahtecken jedes Rohdreiecks müssen vor Allokation in dieses Budget passen.
    integer, parameter, public :: MAX_SHAPE_VERTICES=100000
    type :: mesh_builder
        real(c_float), allocatable :: points(:,:), uv(:,:)
        integer, allocatable :: parts(:)
        integer :: count=0
    contains
        procedure :: init => builder_init
        procedure :: triangle => builder_triangle
    end type
contains
    pure function cross3(a,b) result(c)
        real(c_float), intent(in) :: a(3),b(3)
        real(c_float) :: c(3)
        c=[a(2)*b(3)-a(3)*b(2),a(3)*b(1)-a(1)*b(3),a(1)*b(2)-a(2)*b(1)]
    end function
    pure function unit3(a) result(b)
        real(c_float), intent(in) :: a(3)
        real(c_float) :: b(3),m
        m=sqrt(sum(a*a)); b=0
        if(m>0) b=a/m
    end function
    subroutine builder_init(self,triangles)
        class(mesh_builder), intent(inout) :: self
        integer, intent(in) :: triangles
        if(allocated(self%points)) deallocate(self%points,self%uv,self%parts)
        allocate(self%points(3,3*triangles),self%uv(2,3*triangles),self%parts(triangles))
        self%count=0
    end subroutine
    subroutine builder_triangle(self,a,b,c,uv,part)
        class(mesh_builder), intent(inout) :: self
        real(c_float), intent(in) :: a(3),b(3),c(3),uv(2,3)
        integer, intent(in) :: part
        integer :: at
        ! Die Erzeuger reservieren ihre genaue Obergrenze vor dem ersten Dreieck.
        if(self%count>=size(self%parts)) error stop 'Netzerzeuger: interne Dreieckgrenze'
        at=3*self%count
        self%points(:,at+1)=a; self%points(:,at+2)=b; self%points(:,at+3)=c
        self%uv(:,at+1:at+3)=uv
        self%count=self%count+1; self%parts(self%count)=part
    end subroutine
    pure logical function before(a,b)
        real(c_float), intent(in) :: a(:),b(:)
        integer :: j
        before=.false.
        do j=1,size(a)
            if(a(j)<b(j)) then
                before=.true.; return
            end if
            if(a(j)>b(j)) return
        end do
    end function
    ! Stabiler Merge-Sort. Gleiche Ortswerte bilden die Topologie trotz UV-/Normalennähten.
    subroutine unique_columns(a,map,unique)
        real(c_float), intent(in) :: a(:,:)
        integer, allocatable, intent(out) :: map(:),unique(:)
        integer, allocatable :: order(:),work(:),kept(:)
        integer :: n,width,left,mid,right,i,j,k,count,last
        n=size(a,2); allocate(order(n),work(n),map(n),kept(n))
        do concurrent(i=1:n)
            order(i)=i
        end do
        width=1
        do while(width<n)
            do left=1,n,2*width
                mid=min(left+width,n+1); right=min(left+2*width,n+1)
                i=left; j=mid
                do k=left,right-1
                    if(i>=mid) then
                        work(k)=order(j); j=j+1
                    else if(j>=right) then
                        work(k)=order(i); i=i+1
                    else if(before(a(:,order(j)),a(:,order(i)))) then
                        work(k)=order(j); j=j+1
                    else
                        work(k)=order(i); i=i+1
                    end if
                end do
            end do
            order=work; width=2*width
        end do
        count=0; last=0
        do k=1,n
            i=order(k)
            if(last==0) then
                count=count+1; kept(count)=i
            else if(any(a(:,i)/=a(:,last))) then
                count=count+1; kept(count)=i
            end if
            map(i)=count; last=i
        end do
        unique=kept(:count)
    end subroutine
    subroutine sort_edges(keys,signs)
        integer(int64), intent(inout) :: keys(:)
        integer, intent(inout) :: signs(:)
        integer(int64), allocatable :: work(:)
        integer, allocatable :: directions(:)
        integer :: n,width,left,mid,right,i,j,k,pick
        n=size(keys); allocate(work(n),directions(n)); width=1
        do while(width<n)
            do left=1,n,2*width
                mid=min(left+width,n+1); right=min(left+2*width,n+1); i=left; j=mid
                do k=left,right-1
                    if(i>=mid) then
                        pick=j; j=j+1
                    else if(j>=right) then
                        pick=i; i=i+1
                    else if(keys(j)<keys(i)) then
                        pick=j; j=j+1
                    else
                        pick=i; i=i+1
                    end if
                    work(k)=keys(pick); directions(k)=signs(pick)
                end do
            end do
            keys=work; signs=directions; width=2*width
        end do
    end subroutine
    integer function component_root(parent,i) result(root)
        integer, intent(inout) :: parent(:)
        integer, intent(in) :: i
        integer :: at,next
        root=i
        do while(parent(root)/=root)
            root=parent(root)
        end do
        at=i
        do while(parent(at)/=at)
            next=parent(at); parent(at)=root; at=next
        end do
    end function
    subroutine validate_mesh(vertices,indices,ok,volume,error)
        real(c_float), intent(in) :: vertices(:,:)
        integer(c_int32_t), intent(in) :: indices(:)
        logical, intent(out) :: ok
        real(real64), intent(out) :: volume
        character(len=:), allocatable, intent(out) :: error
        integer, allocatable :: map(:),unique(:),signs(:),parent(:)
        integer(int64), allocatable :: keys(:)
        real(c_float) :: a(3),b(3),c(3),normal(3),edge2
        real(real64) :: ad(3),bd(3),cd(3)
        real(real64), allocatable :: signed_volume(:),component_volume(:)
        integer :: t,i,j,k,n,u,v,at,root_a,root_b
        ok=.false.; volume=0; error='ungültige Netzfelder'
        if(size(vertices,1)<3 .or. size(vertices,2)<4 .or. size(indices)<12) return
        if(mod(size(indices),3)/=0) return
        if(.not.all(ieee_is_finite(vertices))) return
        if(any(indices<0) .or. any(indices>=size(vertices,2))) return
        call unique_columns(vertices(1:3,:),map,unique)
        n=size(unique)
        allocate(keys(size(indices)),signs(size(indices)),parent(n),signed_volume(size(indices)/3),component_volume(n))
        do i=1,n
            parent(i)=i
        end do
        component_volume=0
        do t=1,size(indices)/3
            at=3*(t-1); i=indices(at+1)+1; j=indices(at+2)+1; k=indices(at+3)+1
            a=vertices(1:3,i); b=vertices(1:3,j); c=vertices(1:3,k)
            normal=cross3(b-a,c-a)
            edge2=max(sum((b-a)**2),sum((c-a)**2),sum((c-b)**2))
            error='flächenloses oder numerisch instabiles Dreieck'
            if(sqrt(sum(normal**2))<=1.e-6_c_float*edge2) return
            ad=real(a,real64); bd=real(b,real64); cd=real(c,real64)
            signed_volume(t)=(ad(1)*(bd(2)*cd(3)-bd(3)*cd(2)) &
                +ad(2)*(bd(3)*cd(1)-bd(1)*cd(3))+ad(3)*(bd(1)*cd(2)-bd(2)*cd(1)))/6
            do j=1,3
                u=map(indices(at+j)+1); v=map(indices(at+mod(j,3)+1)+1)
                keys(at+j)=int(min(u,v),int64)*int(n+1,int64)+max(u,v)
                signs(at+j)=merge(1,-1,u<v)
                root_a=component_root(parent,u); root_b=component_root(parent,v)
                parent(max(root_a,root_b))=min(root_a,root_b)
            end do
        end do
        call sort_edges(keys,signs)
        error='offene, mehrfach belegte oder gleichgerichtete Kante'
        if(mod(size(keys),2)/=0) return
        do i=1,size(keys),2
            if(keys(i)/=keys(i+1)) return
            if(signs(i)+signs(i+1)/=0) return
            if(i+2<=size(keys)) then
                if(keys(i)==keys(i+2)) return
            end if
        end do
        error='Orientierung nach innen oder Volumen null'
        do t=1,size(indices)/3
            u=component_root(parent,map(indices(3*t-2)+1))
            component_volume(u)=component_volume(u)+signed_volume(t)
        end do
        do i=1,n
            if(parent(i)/=i) cycle
            if(component_volume(i)<=0) return
        end do
        ! Feste Dreieckfolge für das Gesamtvolumen, unabhängig von Komponenten-/Sortierfolge.
        do t=1,size(signed_volume)
            volume=volume+signed_volume(t)
        end do
        ok=.true.; error=''
    end subroutine
    subroutine finish_mesh(raw,angle,vertices,indices,parts,volume,ok,error)
        type(mesh_builder), intent(in) :: raw
        real(c_float), intent(in) :: angle
        real(c_float), allocatable, intent(out) :: vertices(:,:)
        integer(c_int32_t), allocatable, intent(out) :: indices(:)
        integer, allocatable, intent(out) :: parts(:)
        real(real64), intent(out) :: volume
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        real(c_float), allocatable :: normals(:,:),corners(:,:),attributes(:,:)
        integer, allocatable :: map(:),unique(:),counts(:),starts(:),adjacent(:),cursor(:),final_map(:),kept(:)
        integer(c_int32_t), allocatable :: sequential(:)
        integer :: n,t,i,v,j,other
        real(c_float) :: threshold
        n=3*raw%count; ok=.false.; volume=0; error='Netzbudget überschritten'
        if(n<12 .or. n>MAX_SHAPE_VERTICES .or. raw%count>MAX_SHAPE_TRIANGLES) return
        corners=raw%points(:,:n); allocate(sequential(n))
        do concurrent(i=1:n)
            sequential(i)=i-1
        end do
        call validate_mesh(corners,sequential,ok,volume,error)
        if(.not.ok) return
        call unique_columns(corners,map,unique)
        allocate(normals(3,raw%count),attributes(9,n),counts(size(unique)),starts(size(unique)+1), &
            cursor(size(unique)),adjacent(n))
        do concurrent(t=1:raw%count)
            normals(:,t)=cross3(corners(:,3*t-1)-corners(:,3*t-2),corners(:,3*t)-corners(:,3*t-2))
        end do
        counts=0
        do i=1,n
            counts(map(i))=counts(map(i))+1
        end do
        starts(1)=1
        do i=1,size(unique)
            starts(i+1)=starts(i)+counts(i)
        end do
        cursor=starts(:size(unique))
        do i=1,n
            v=map(i); adjacent(cursor(v))=(i+2)/3; cursor(v)=cursor(v)+1
        end do
        threshold=cos(angle*acos(-1.0_c_float)/180)
        do concurrent(i=1:n) local(t,v,j,other)
            t=(i+2)/3; v=map(i)
            attributes(1:3,i)=corners(:,i); attributes(4:6,i)=0
            do j=starts(v),starts(v+1)-1
                other=adjacent(j)
                if(raw%parts(other)/=raw%parts(t)) cycle
                if(dot_product(unit3(normals(:,t)),unit3(normals(:,other)))>=threshold-1.e-6_c_float) &
                    attributes(4:6,i)=attributes(4:6,i)+normals(:,other)
            end do
            attributes(4:6,i)=unit3(attributes(4:6,i))
            attributes(7:8,i)=raw%uv(:,i); attributes(9,i)=real(raw%parts(t),c_float)
        end do
        call unique_columns(attributes,final_map,kept)
        vertices=attributes(1:8,kept); indices=int(final_map-1,c_int32_t); parts=raw%parts(:raw%count)
    end subroutine
end module parametric_mesh
