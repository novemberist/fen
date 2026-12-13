! Neue Abfragegeometrie; keine Aufrufe oder Änderungen der alten Strahlformeln.
! Eine bewegte Kugel ist eine Kapsel mit identischen Endpunkten. Nur Translation.
! Der Kasten hat eigene Routinen am Ende; die der Strecke mit Radius bleiben unverändert.
module query_geometry
    use, intrinsic :: iso_fortran_env, only: real64
    use :: body_shapes, only: SHAPE_SPHERE, SHAPE_CAPSULE, SHAPE_BOX, SHAPE_MESH
    implicit none
    private
    public :: query_target, query_distance, query_cast, QUERY_EPSILON
    ! Kasten als Anfrageform (achsenparallel, feste Ausrichtung).
    public :: query_box_distance, query_box_cast
    real(real64), parameter :: QUERY_EPSILON = 1.0e-7_real64
    type :: query_target
        integer :: shape = SHAPE_SPHERE
        real(real64) :: center(3) = 0, half(3) = 0, axes(3,3) = 0
        real(real64) :: corner(3,3) = 0, face(3) = 0
    end type query_target
contains
    pure function cross(a,b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)
        c = [a(2)*b(3)-a(3)*b(2), a(3)*b(1)-a(1)*b(3), a(1)*b(2)-a(2)*b(1)]
    end function cross

    ! Nächste Punkte zweier Strecken; auch Punkte und parallele Strecken sind zulässig.
    pure subroutine segments(a,b,c,d,p,q)
        real(real64), intent(in) :: a(3),b(3),c(3),d(3)
        real(real64), intent(out) :: p(3),q(3)
        real(real64) :: u(3),v(3),w(3),aa,bb,cc,dd,ee,den,s,t
        u=b-a; v=d-c; w=a-c
        aa=dot_product(u,u); bb=dot_product(u,v); cc=dot_product(v,v)
        dd=dot_product(u,w); ee=dot_product(v,w)
        s=0; t=0
        if (aa <= tiny(aa)) then
            if (cc > tiny(cc)) t=min(1.0_real64,max(0.0_real64,ee/cc))
        else if (cc <= tiny(cc)) then
            s=min(1.0_real64,max(0.0_real64,-dd/aa))
        else
            den=max(0.0_real64,aa*cc-bb*bb)
            if (den > 1.0e-14_real64*aa*cc) s=min(1.0_real64,max(0.0_real64,(bb*ee-cc*dd)/den))
            t=(bb*s+ee)/cc
            if (t < 0) then
                t=0; s=min(1.0_real64,max(0.0_real64,-dd/aa))
            else if (t > 1) then
                t=1; s=min(1.0_real64,max(0.0_real64,(bb-dd)/aa))
            end if
        end if
        p=a+s*u; q=c+t*v
    end subroutine segments

    ! Strecke gegen Quader: an den sechs Seiten geteilt, je Teil eine quadratische Abstandsfunktion.
    pure subroutine segment_box(a,b,h,p,q)
        real(real64), intent(in) :: a(3),b(3),h(3)
        real(real64), intent(out) :: p(3),q(3)
        real(real64) :: cuts(8),u(3),s,t,tmp,mid,num,den,edge,best,pp(3),qq(3),dist
        integer :: n,i,j,k,side
        cuts=0; cuts(2)=1; n=2; u=b-a
        do k=1,3
            if (abs(u(k)) <= tiny(t)) cycle
            do side=-1,1,2
                t=(real(side,real64)*h(k)-a(k))/u(k)
                if (t <= 0 .or. t >= 1) cycle
                n=n+1; cuts(n)=t
            end do
        end do
        do i=2,n
            tmp=cuts(i); j=i-1
            do while(j >= 1)
                if(cuts(j) <= tmp) exit
                cuts(j+1)=cuts(j); j=j-1
            end do
            cuts(j+1)=tmp
        end do
        best=huge(best); p=a; q=min(h,max(-h,a))
        do i=1,n-1
            mid=(cuts(i)+cuts(i+1))*0.5_real64; num=0; den=0
            do k=1,3
                s=a(k)+mid*u(k)
                if (abs(s) <= h(k)) cycle
                edge=sign(h(k),s)
                num=num+u(k)*(a(k)-edge); den=den+u(k)*u(k)
            end do
            t=cuts(i)
            if (den > tiny(den)) t=min(cuts(i+1),max(cuts(i),-num/den))
            pp=a+t*u; qq=min(h,max(-h,pp)); dist=sum((pp-qq)**2)
            if (dist < best) then
                best=dist; p=pp; q=qq
            end if
        end do
    end subroutine segment_box

    ! Projektion auf die Dreieckfläche, sonst die nächste Kante.
    pure subroutine point_triangle(p,v,q)
        real(real64), intent(in) :: p(3),v(3,3)
        real(real64), intent(out) :: q(3)
        real(real64) :: e(3),f(3),w(3),a,b,c,d,ee,den,s,t,pp(3),qq(3),best,dist
        integer :: i,j
        e=v(:,2)-v(:,1); f=v(:,3)-v(:,1); w=p-v(:,1)
        a=dot_product(e,e); b=dot_product(e,f); c=dot_product(f,f)
        d=dot_product(w,e); ee=dot_product(w,f); den=a*c-b*b
        if(den > 0) then
            s=(c*d-b*ee)/den; t=(a*ee-b*d)/den
            if(s >= 0 .and. t >= 0 .and. s+t <= 1) then
                q=v(:,1)+s*e+t*f
                return
            end if
        end if
        best=huge(best); q=v(:,1)
        do i=1,3
            j=modulo(i,3)+1
            call segments(p,p,v(:,i),v(:,j),pp,qq)
            dist=sum((pp-qq)**2)
            if(dist < best) then
                best=dist; q=qq
            end if
        end do
    end subroutine point_triangle

    pure subroutine segment_triangle(a,b,target,p,q)
        real(real64), intent(in) :: a(3),b(3)
        type(query_target), intent(in) :: target
        real(real64), intent(out) :: p(3),q(3)
        real(real64) :: pp(3),qq(3),best,dist,den,t
        integer :: i,j
        call point_triangle(a,target%corner,q); p=a; best=sum((p-q)**2)
        call point_triangle(b,target%corner,qq); dist=sum((b-qq)**2)
        if(dist < best) then
            best=dist; p=b; q=qq
        end if
        den=dot_product(b-a,target%face)
        if(abs(den) > tiny(den)) then
            t=dot_product(target%corner(:,1)-a,target%face)/den
            if(t >= 0 .and. t <= 1) then
                pp=a+t*(b-a); call point_triangle(pp,target%corner,qq)
                dist=sum((pp-qq)**2)
                if(dist < best) then
                    best=dist; p=pp; q=qq
                end if
            end if
        end if
        do i=1,3
            j=modulo(i,3)+1
            call segments(a,b,target%corner(:,i),target%corner(:,j),pp,qq)
            dist=sum((pp-qq)**2)
            if(dist < best) then
                best=dist; p=pp; q=qq
            end if
        end do
    end subroutine segment_triangle

    ! separation ist negativ bei Überlappung; depth ein trennender Versatz entlang normal.
    pure subroutine query_distance(a,b,radius,target,separation,depth,point,normal)
        real(real64), intent(in) :: a(3),b(3),radius
        type(query_target), intent(in) :: target
        real(real64), intent(out) :: separation,depth,point(3),normal(3)
        real(real64) :: p(3),q(3),aa(3),bb(3),lift(3),distance,other_radius,move,best,local_n(3),local_q(3)
        integer :: k,side
        other_radius=0
        select case(target%shape)
        case(SHAPE_SPHERE)
            call segments(a,b,target%center,target%center,p,q)
            other_radius=target%half(1)
        case(SHAPE_CAPSULE)
            lift=target%axes(:,2)*target%half(2)
            call segments(a,b,target%center-lift,target%center+lift,p,q)
            other_radius=target%half(1)
        case(SHAPE_BOX)
            aa=matmul(transpose(target%axes),a-target%center)
            bb=matmul(transpose(target%axes),b-target%center)
            call segment_box(aa,bb,target%half,p,q)
            p=target%center+matmul(target%axes,p); q=target%center+matmul(target%axes,q)
        case(SHAPE_MESH)
            call segment_triangle(a,b,target,p,q)
        case default
            separation=huge(separation); depth=0; point=0; normal=0
            return
        end select
        distance=norm2(p-q); separation=distance-radius-other_radius
        normal=[1.0_real64,0.0_real64,0.0_real64]
        depth=max(0.0_real64,-separation)
        if(distance > 1.0e-12_real64) then
            normal=(p-q)/distance
        else
            select case(target%shape)
            case(SHAPE_BOX)
                best=huge(best)
                do k=1,3
                    do side=-1,1,2
                        move=target%half(k)+radius-min(real(side,real64)*aa(k),real(side,real64)*bb(k))
                        if(move >= best) cycle
                        best=move; local_n=0; local_n(k)=real(side,real64)
                        local_q=min(target%half,max(-target%half,matmul(transpose(target%axes),p-target%center)))
                        local_q(k)=real(side,real64)*target%half(k)
                    end do
                end do
                depth=best; normal=matmul(target%axes,local_n)
                q=target%center+matmul(target%axes,local_q)
            case(SHAPE_MESH)
                normal=target%face
                if(dot_product((a+b)*0.5_real64-target%corner(:,1),normal) < 0) normal=-normal
                depth=radius-min(dot_product(a-target%corner(:,1),normal), &
                                 dot_product(b-target%corner(:,1),normal))
            case(SHAPE_CAPSULE)
                normal=cross(b-a,target%axes(:,2))
                if(norm2(normal) <= 1.0e-12_real64) normal=cross(target%axes(:,2),[1.0_real64,0.0_real64,0.0_real64])
                if(norm2(normal) <= 1.0e-12_real64) normal=[0.0_real64,1.0_real64,0.0_real64]
                normal=normal/norm2(normal)
            case(SHAPE_SPHERE)
                normal=cross(b-a,[1.0_real64,0.0_real64,0.0_real64])
                if(norm2(normal) <= 1.0e-12_real64) normal=[0.0_real64,1.0_real64,0.0_real64]
                normal=normal/norm2(normal)
            end select
        end if
        point=q+normal*other_radius
    end subroutine query_distance

    ! Abstand zu einer konvexen Menge entlang einer Geraden ist konvex. Goldener Schnitt findet das Minimum
    ! auch bei Tangenten und sehr kurzen Durchgängen; danach Bisektion des ersten Eintritts. Keine Wegabtastung.
    pure subroutine query_cast(a,b,radius,delta,target,struck,fraction,separation,depth,point,normal,status)
        real(real64), intent(in) :: a(3),b(3),radius,delta(3)
        type(query_target), intent(in) :: target
        logical, intent(out) :: struck
        real(real64), intent(out) :: fraction,separation,depth,point(3),normal(3)
        integer, intent(out) :: status
        real(real64), parameter :: GOLD=(sqrt(5.0_real64)-1.0_real64)*0.5_real64
        real(real64) :: lo,hi,x,y,fx,fy,t,ft,end_gap
        integer :: i
        struck=.false.; fraction=0; status=0
        call query_distance(a,b,radius,target,separation,depth,point,normal)
        if(separation <= QUERY_EPSILON) then
            struck=.true.; status=3
            if(separation < -QUERY_EPSILON) status=2
            return
        end if
        if(norm2(delta) == 0) return
        lo=0; hi=1; x=hi-GOLD*(hi-lo); y=lo+GOLD*(hi-lo)
        call at(x,fx); call at(y,fy)
        do i=1,80
            if(fx <= fy) then
                hi=y; y=x; fy=fx; x=hi-GOLD*(hi-lo); call at(x,fx)
            else
                lo=x; x=y; fx=fy; y=lo+GOLD*(hi-lo); call at(y,fy)
            end if
        end do
        t=(lo+hi)*0.5_real64; call at(t,ft); call at(1.0_real64,end_gap)
        if(end_gap < ft) then
            t=1; ft=end_gap
        end if
        if(ft > QUERY_EPSILON) return
        ! Echte Eintrittswurzel, wenn vorhanden; Tangenten bzw. Abstände bis zur Toleranz am Minimum melden.
        if(ft >= 0) then
            fraction=t; struck=.true.; status=1
            call query_distance(a+t*delta,b+t*delta,radius,target,separation,depth,point,normal)
            return
        end if
        lo=0; hi=t
        do i=1,64
            t=(lo+hi)*0.5_real64; call at(t,ft)
            if(ft > 0) then
                lo=t
            else
                hi=t
            end if
        end do
        fraction=hi; struck=.true.; status=1
        call query_distance(a+hi*delta,b+hi*delta,radius,target,separation,depth,point,normal)
    contains
        pure subroutine at(tvalue,gap)
            real(real64), intent(in) :: tvalue
            real(real64), intent(out) :: gap
            real(real64) :: dummy,p(3),n(3)
            call query_distance(a+tvalue*delta,b+tvalue*delta,radius,target,gap,dummy,p,n)
        end subroutine at
    end subroutine query_cast

    ! ---- Kasten als Anfrageform ----
    ! Der Kasten liegt achsenparallel um center mit den halben Ausdehnungen half (endlich, >= 0). Null bleibt null:
    ! ein flacher Kasten, eine Strecke oder ein Punkt; nichts wird zu Kugel oder Kapsel aufgebläht. separation ist
    ! der vorzeichenbehaftete Abstand: getrennt der genaue Abstand der nächsten Merkmale (Kanten gegen den Quader
    ! über segment_box, Kastenkanten gegen das Dreieck über segment_triangle), bei Überlappung minus die Eindringtiefe
    ! nach Trennachsen (SAT). Das ist der vorzeichenbehaftete Abstand der Minkowski-Differenz zweier konvexer Mengen,
    ! entlang einer Translation konvex; der Cast setzt darauf. Kugel und Kapsel des Ziels rechnen als Punkt und
    ! Strecke, ihr Radius wird danach abgezogen. Punkt auf der Zielfläche, Normale zur bewegten Form wie oben.
    pure subroutine query_box_distance(center,half,target,separation,depth,point,normal)
        real(real64), intent(in) :: center(3),half(3)
        type(query_target), intent(in) :: target
        real(real64), intent(out) :: separation,depth,point(3),normal(3)
        type(query_target) :: local
        real(real64) :: p(3),q(3),distance,penetration,other_radius,sat_normal(3)
        integer :: k
        ! Rechnung im Raum des Kastens: das Ziel um dessen Mitte verschoben.
        local=target; other_radius=0
        select case(target%shape)
        case(SHAPE_SPHERE,SHAPE_CAPSULE)
            local%center=target%center-center; other_radius=target%half(1)
        case(SHAPE_BOX)
            local%center=target%center-center
        case(SHAPE_MESH)
            do k=1,3
                local%corner(:,k)=target%corner(:,k)-center
            end do
        case default
            separation=huge(separation); depth=0; point=0; normal=0
            return
        end select
        call box_penetration(half,local,penetration,sat_normal,q)
        if(penetration < 0) then
            call box_closest(half,local,p,q,distance)
            normal=sat_normal
            if(distance > 1.0e-12_real64) normal=(p-q)/distance
            separation=distance-other_radius
        else
            normal=sat_normal; separation=-penetration-other_radius
        end if
        depth=max(0.0_real64,-separation)
        point=center+q+normal*other_radius
    end subroutine query_box_distance

    ! Kante index (1..12) eines Quaders um middle mit Achsen axes und halben Maßen h: je Achse vier Kanten.
    pure subroutine box_edge(middle,axes,h,index,a,b)
        real(real64), intent(in) :: middle(3),axes(3,3),h(3)
        integer, intent(in) :: index
        real(real64), intent(out) :: a(3),b(3)
        real(real64) :: base(3)
        integer :: k,i,j
        k=(index-1)/4+1; i=modulo(k,3)+1; j=modulo(k+1,3)+1
        base=middle+merge(1.0_real64,-1.0_real64,btest(index-1,0))*h(i)*axes(:,i) &
                   +merge(1.0_real64,-1.0_real64,btest(index-1,1))*h(j)*axes(:,j)
        a=base-h(k)*axes(:,k); b=base+h(k)*axes(:,k)
    end subroutine box_edge

    ! Nächste Punkte des Kastens (um 0, achsenparallel) und des Zielkerns (Kugelmitte, Kapselstrecke, Quader,
    ! Dreieck): p auf dem Kasten, q auf dem Ziel. Der kleinste Abstand zweier konvexer Polytope liegt an einem Paar
    ! aus Kante (samt Ecken) des einen und dem anderen Körper; daher je Kante eines Körpers gegen den anderen ganz.
    pure subroutine box_closest(half,t,p,q,distance)
        real(real64), intent(in) :: half(3)
        type(query_target), intent(in) :: t
        real(real64), intent(out) :: p(3),q(3),distance
        real(real64) :: a(3),b(3),pa(3),qa(3),lift(3),best,dist,identity(3,3)
        integer :: e,i,j
        identity=0; identity(1,1)=1; identity(2,2)=1; identity(3,3)=1
        best=huge(best); p=0; q=0
        select case(t%shape)
        case(SHAPE_SPHERE)
            q=t%center; p=min(half,max(-half,q)); best=sum((p-q)**2)
        case(SHAPE_CAPSULE)
            lift=t%axes(:,2)*t%half(2)
            call segment_box(t%center-lift,t%center+lift,half,q,p); best=sum((p-q)**2)
        case(SHAPE_BOX)
            do e=1,12
                ! Kante des Kastens im Raum des Zielquaders gegen diesen.
                call box_edge([0.0_real64,0.0_real64,0.0_real64],identity,half,e,a,b)
                call segment_box(matmul(transpose(t%axes),a-t%center),matmul(transpose(t%axes),b-t%center), &
                                 t%half,pa,qa)
                dist=sum((pa-qa)**2)
                if(dist < best) then
                    best=dist; p=t%center+matmul(t%axes,pa); q=t%center+matmul(t%axes,qa)
                end if
            end do
            do e=1,12
                ! Kante des Zielquaders gegen den Kasten.
                call box_edge(t%center,t%axes,t%half,e,a,b)
                call segment_box(a,b,half,qa,pa)
                dist=sum((pa-qa)**2)
                if(dist < best) then
                    best=dist; p=pa; q=qa
                end if
            end do
        case(SHAPE_MESH)
            do i=1,3
                j=modulo(i,3)+1
                call segment_box(t%corner(:,i),t%corner(:,j),half,qa,pa)
                dist=sum((pa-qa)**2)
                if(dist < best) then
                    best=dist; p=pa; q=qa
                end if
            end do
            do e=1,12
                call box_edge([0.0_real64,0.0_real64,0.0_real64],identity,half,e,a,b)
                call segment_triangle(a,b,t,pa,qa)
                dist=sum((pa-qa)**2)
                if(dist < best) then
                    best=dist; p=pa; q=qa
                end if
            end do
        end select
        distance=sqrt(best)
    end subroutine box_closest

    ! Trennachsen zwischen dem Kasten (um 0, achsenparallel) und dem Zielkern: die Achsen des Kastens, die der
    ! Zielform (Quaderachsen, Dreiecknormale) und die Kreuzprodukte der Kanten; das sind die Flächennormalen der
    ! Minkowski-Differenz, die kleinste Überdeckung ist also die Eindringtiefe. Negativ heißt getrennt. normal zeigt
    ! vom Ziel zum Kasten; Gleichstand nimmt die erste Achse in dieser Folge, je Achse erst das Schieben nach +.
    ! support ist der Punkt des Zielkerns am weitesten entlang normal, bei mehreren der dem Kasten nächste.
    pure subroutine box_penetration(half,t,penetration,normal,support)
        real(real64), intent(in) :: half(3)
        type(query_target), intent(in) :: t
        real(real64), intent(out) :: penetration,normal(3),support(3)
        real(real64) :: axis(3),u(3),edges(3,3),lift(3)
        integer :: i,j
        penetration=huge(penetration); normal=[1.0_real64,0.0_real64,0.0_real64]
        do i=1,3
            axis=0; axis(i)=1; call try(axis,penetration,normal)
        end do
        select case(t%shape)
        case(SHAPE_CAPSULE)
            u=t%axes(:,2)
            do i=1,3
                axis=0; axis(i)=1; call try(cross(axis,u),penetration,normal)
            end do
        case(SHAPE_BOX)
            do j=1,3
                call try(t%axes(:,j),penetration,normal)
            end do
            do i=1,3
                do j=1,3
                    axis=0; axis(i)=1; call try(cross(axis,t%axes(:,j)),penetration,normal)
                end do
            end do
        case(SHAPE_MESH)
            call try(t%face,penetration,normal)
            edges(:,1)=t%corner(:,2)-t%corner(:,1); edges(:,2)=t%corner(:,3)-t%corner(:,2)
            edges(:,3)=t%corner(:,1)-t%corner(:,3)
            do i=1,3
                do j=1,3
                    if(norm2(edges(:,j)) <= tiny(1.0_real64)) cycle
                    axis=0; axis(i)=1; call try(cross(axis,edges(:,j)/norm2(edges(:,j))),penetration,normal)
                end do
            end do
        end select
        select case(t%shape)
        case(SHAPE_SPHERE)
            support=t%center
        case(SHAPE_CAPSULE)
            lift=t%axes(:,2)*t%half(2)
            call line_support(t%center-lift,t%center+lift,support)
        case(SHAPE_BOX)
            u=matmul(transpose(t%axes),normal); axis=matmul(transpose(t%axes),-t%center)
            do i=1,3
                if(u(i) > 1.0e-9_real64) then
                    axis(i)=t%half(i)
                else if(u(i) < -1.0e-9_real64) then
                    axis(i)=-t%half(i)
                else
                    axis(i)=min(t%half(i),max(-t%half(i),axis(i)))
                end if
            end do
            support=t%center+matmul(t%axes,axis)
        case(SHAPE_MESH)
            call triangle_support(support)
        case default
            support=0
        end select
    contains
        pure subroutine try(direction,best,best_normal)
            real(real64), intent(in) :: direction(3)
            real(real64), intent(inout) :: best,best_normal(3)
            real(real64) :: l(3),length,reach,low,high,d0,d1,d2,r
            length=norm2(direction)
            ! Fast parallele Kanten geben keine eigene Achse (die Fläche fällt mit einer anderen zusammen).
            if(length <= 1.0e-9_real64) return
            l=direction/length
            reach=sum(half*abs(l))
            select case(t%shape)
            case(SHAPE_SPHERE)
                low=dot_product(l,t%center); high=low
            case(SHAPE_CAPSULE)
                d0=dot_product(l,t%center-t%axes(:,2)*t%half(2)); d1=dot_product(l,t%center+t%axes(:,2)*t%half(2))
                low=min(d0,d1); high=max(d0,d1)
            case(SHAPE_BOX)
                r=sum(t%half*abs(matmul(transpose(t%axes),l))); low=dot_product(l,t%center)-r; high=low+2*r
            case(SHAPE_MESH)
                d0=dot_product(l,t%corner(:,1)); d1=dot_product(l,t%corner(:,2)); d2=dot_product(l,t%corner(:,3))
                low=min(d0,d1,d2); high=max(d0,d1,d2)
            case default
                return
            end select
            ! Ziel nach +l schieben kostet reach-low, nach -l high+reach; dann liegt der Kasten auf der anderen Seite.
            if(reach-low < best) then
                best=reach-low; best_normal=-l
            end if
            if(high+reach < best) then
                best=high+reach; best_normal=l
            end if
        end subroutine try

        ! Stützpunkt einer Strecke: das weitere Ende, bei Gleichstand der Punkt der Strecke nächst dem Kasten.
        pure subroutine line_support(a,b,s)
            real(real64), intent(in) :: a(3),b(3)
            real(real64), intent(out) :: s(3)
            real(real64) :: da,db,origin(3),dummy(3)
            da=dot_product(normal,a); db=dot_product(normal,b)
            if(abs(da-db) <= 1.0e-9_real64*max(1.0_real64,norm2(b-a))) then
                origin=0; call segments(origin,origin,a,b,dummy,s)
            else if(da > db) then
                s=a
            else
                s=b
            end if
        end subroutine line_support

        ! Stützpunkt des Dreiecks: eine Ecke, bei zwei gleich weiten die Kante, bei dreien die Fläche, je nächst 0.
        pure subroutine triangle_support(s)
            real(real64), intent(out) :: s(3)
            real(real64) :: d(3),top,tolerance,origin(3)
            integer :: k,n,first,second
            do k=1,3
                d(k)=dot_product(normal,t%corner(:,k))
            end do
            top=maxval(d); tolerance=1.0e-9_real64*max(1.0_real64,maxval(abs(t%corner)))
            n=0; first=0; second=0
            do k=1,3
                if(d(k) < top-tolerance) cycle
                n=n+1
                if(n == 1) first=k
                if(n == 2) second=k
            end do
            origin=0
            if(n == 1) then
                s=t%corner(:,first)
            else if(n == 2) then
                call line_support(t%corner(:,first),t%corner(:,second),s)
            else
                call point_triangle(origin,t%corner,s)
            end if
        end subroutine triangle_support
    end subroutine box_penetration

    ! Kasten linear um den vollen Weg delta bewegen; dasselbe Verfahren wie query_cast (goldener Schnitt über den
    ! konvexen Abstandsverlauf, dann Bisektion des ersten Eintritts), mit dem Kastenabstand statt der Strecke.
    pure subroutine query_box_cast(center,half,delta,target,struck,fraction,separation,depth,point,normal,status)
        real(real64), intent(in) :: center(3),half(3),delta(3)
        type(query_target), intent(in) :: target
        logical, intent(out) :: struck
        real(real64), intent(out) :: fraction,separation,depth,point(3),normal(3)
        integer, intent(out) :: status
        real(real64), parameter :: GOLD=(sqrt(5.0_real64)-1.0_real64)*0.5_real64
        real(real64) :: lo,hi,x,y,fx,fy,t,ft,end_gap
        integer :: i
        struck=.false.; fraction=0; status=0
        call query_box_distance(center,half,target,separation,depth,point,normal)
        if(separation <= QUERY_EPSILON) then
            struck=.true.; status=3
            if(separation < -QUERY_EPSILON) status=2
            return
        end if
        if(norm2(delta) == 0) return
        lo=0; hi=1; x=hi-GOLD*(hi-lo); y=lo+GOLD*(hi-lo)
        call at(x,fx); call at(y,fy)
        do i=1,80
            if(fx <= fy) then
                hi=y; y=x; fy=fx; x=hi-GOLD*(hi-lo); call at(x,fx)
            else
                lo=x; x=y; fx=fy; y=lo+GOLD*(hi-lo); call at(y,fy)
            end if
        end do
        t=(lo+hi)*0.5_real64; call at(t,ft); call at(1.0_real64,end_gap)
        if(end_gap < ft) then
            t=1; ft=end_gap
        end if
        if(ft > QUERY_EPSILON) return
        if(ft >= 0) then
            fraction=t; struck=.true.; status=1
            call query_box_distance(center+t*delta,half,target,separation,depth,point,normal)
            return
        end if
        lo=0; hi=t
        do i=1,64
            t=(lo+hi)*0.5_real64; call at(t,ft)
            if(ft > 0) then
                lo=t
            else
                hi=t
            end if
        end do
        fraction=hi; struck=.true.; status=1
        call query_box_distance(center+hi*delta,half,target,separation,depth,point,normal)
    contains
        pure subroutine at(tvalue,gap)
            real(real64), intent(in) :: tvalue
            real(real64), intent(out) :: gap
            real(real64) :: dummy,p(3),n(3)
            call query_box_distance(center+tvalue*delta,half,target,gap,dummy,p,n)
        end subroutine at
    end subroutine query_box_cast
end module query_geometry
