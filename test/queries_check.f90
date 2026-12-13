! Area: physics
! Abfragen: ausrechenbare Wände, Tangenten, unabhängiger dichter Referenzweg, Filter und volle Ausgaben.
program queries_check
    use, intrinsic :: iso_c_binding, only: c_float,c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64,int64
    use, intrinsic :: ieee_arithmetic, only: ieee_value,ieee_quiet_nan
    use :: bodies
    use :: body_filters
    use :: bodies_queries
    use :: query_geometry
    use :: body_shapes, only: collide,triangle_contact
    implicit none
    type(body_world) :: world, pair_world
    type(query_target) :: target
    type(query_result) :: hits(2),empty(0),parallel_hits(2,64),serial_hits(2)
    type(body_filter) :: filter
    real(c_float) :: px(4),py(4),pz(4),scales(4),yaw(4),vertices(3,3),transform(4,4)
    integer(c_int32_t) :: handles(4),indices(3)
    logical :: alive(4),struck,touching,interior,dense_hit
    real(real64) :: a(3),b(3),delta(3),radius,fraction,gap,depth,point(3),normal(3),expected,t
    real(c_float) :: ref_normal(3),ref_depth,ref_point(3),center(3),half_a(3),half_b(3),triangle(3,3)
    integer :: failures,i,j,k,mode,count,total,error,work(3),first_mask,second_mask,moving,shape,counts(64),totals(64)
    real(c_float) :: grid_vertices(3,1536)
    integer(c_int32_t) :: grid_indices(1536)
    integer :: reverse, visible, solver, solver_side, dynamic_slot, static_slot, v, yy, zz
    logical :: allowed
    integer :: errors(64),works(3,64),serial_count,serial_total,serial_error,serial_work(3)
    integer(int64) :: seed
    failures=0; seed=1729
    target%shape=SHAPE_BOX; target%half=1
    target%axes=0; target%axes(1,1)=1; target%axes(2,2)=1; target%axes(3,3)=1
    radius=0.5_real64; a=[-3.0_real64,0.0_real64,0.0_real64]; b=a; delta=[6.0_real64,0.0_real64,0.0_real64]
    call cast()
    call check(struck .and. abs(fraction-0.25_real64)<1.0e-7_real64,'Kugel senkrecht zur Wand')
    call check(abs(point(1)+1)<1.0e-7_real64 .and. normal(1)<-0.999_real64,'Punkt und Normale')
    b=a+[0.0_real64,2.0_real64,0.0_real64]
    call cast()
    call check(struck .and. abs(fraction-0.25_real64)<1.0e-7_real64,'Kapsel senkrecht zur Wand')
    a=[-3.0_real64,1.3_real64,0.0_real64]; b=a
    call cast(); expected=(2-sqrt(radius**2-0.3_real64**2))/6
    call check(struck .and. abs(fraction-expected)*norm2(delta)<1.0e-4_real64,'Gerundete Kante')
    a=[-3.0_real64,1.5_real64,0.0_real64]; b=a
    call cast()
    call check(struck .and. abs(fraction-1.0_real64/3)*6<1.0e-4_real64,'Tangente am Quader')
    a=[-3.0_real64,2.0_real64,0.0_real64]; b=a
    call cast(); call check(.not. struck,'Paralleler freier Weg')
    a=0; b=0; delta=0
    call cast()
    call check(struck .and. mode==2 .and. fraction==0 .and. depth>1.49_real64,'Start innen und Nullweg')
    a=[-1.5_real64,0.0_real64,0.0_real64]; b=a
    call cast(); call check(struck .and. mode==3 .and. depth==0,'Anfangsberührung')
    a=[-3.0_real64,0.0_real64,0.0_real64]; b=a; delta=[1.5_real64,0.0_real64,0.0_real64]
    call cast(); call check(struck .and. abs(fraction-1)<1.0e-7_real64,'Treffer genau am Ende')
    target%shape=SHAPE_SPHERE; target%half=1
    a=[-3.0_real64,1.5_real64,0.0_real64]; b=a; delta=[6.0_real64,0.0_real64,0.0_real64]
    call cast(); call check(struck .and. abs(fraction-0.5_real64)*6<1.0e-4_real64,'Kugeltangente')

    target%shape=SHAPE_CAPSULE; target%half=[0.25_real64,1.0_real64,0.25_real64]
    target%axes(:,2)=[1.0_real64,0.0_real64,0.0_real64]
    a=[0.0_real64,3.0_real64,0.0_real64]; b=a+[0.0_real64,1.0_real64,0.0_real64]
    delta=[0.0_real64,-6.0_real64,0.0_real64]
    call cast(); call check(struck .and. abs(fraction-0.375_real64)<1.0e-7_real64,'Gedrehte Zielkapsel')
    target%shape=SHAPE_BOX; target%half=1; target%axes=0
    target%axes(:,1)=[sqrt(0.5_real64),sqrt(0.5_real64),0.0_real64]
    target%axes(:,2)=[-sqrt(0.5_real64),sqrt(0.5_real64),0.0_real64]; target%axes(3,3)=1
    a=target%axes(:,1)*3; b=a; delta=-target%axes(:,1)*6
    call cast(); call check(struck .and. abs(fraction-0.25_real64)<1.0e-7_real64,'Gedrehter Zielquader')
    target%axes=0; target%axes(1,1)=1; target%axes(2,2)=1; target%axes(3,3)=1

    ! Unabhängiger Referenzweg: eigene analytische Kontaktgeometrie, ohne deren Kontaktmarge.
    ! Feste Zufallsfolge, beide bewegten Formen gegen jede Zielart; eine dünne Dreieckwand eingeschlossen.
    triangle(:,1)=[0.0_c_float,-2.0_c_float,-2.0_c_float]
    triangle(:,2)=[0.0_c_float,2.0_c_float,-2.0_c_float]
    triangle(:,3)=[0.0_c_float,0.0_c_float,2.0_c_float]
    do moving=SHAPE_SPHERE,SHAPE_CAPSULE,2
        do shape=SHAPE_SPHERE,SHAPE_MESH
            target%shape=shape; target%half=[0.5_real64,0.7_real64,0.5_real64]
            target%corner=real(triangle,real64); target%face=[1.0_real64,0.0_real64,0.0_real64]
            do i=1,160
                radius=0.05_real64+random_value()*0.4_real64
                a=[-3.0_real64,random_value()*4-2,random_value()*4-2]
                b=a
                half_a=real([radius,0.0_real64,radius],c_float)
                if(moving==SHAPE_CAPSULE) then
                    half_a(2)=0.6_c_float
                    a(2)=a(2)-0.6_real64; b(2)=b(2)+0.6_real64
                end if
                delta=[6.0_real64,random_value()*2-1,random_value()*2-1]
                call cast()
                dense_hit=.false.
                do j=0,512
                    t=real(j,real64)/512
                    center=real((a+b)*0.5_real64+t*delta,c_float)
                    half_b=real(target%half,c_float)
                    if(shape==SHAPE_MESH) then
                        call triangle_contact(moving,center,half_a,triangle,[1.0_c_float,0.0_c_float,0.0_c_float], &
                                              touching,ref_normal,ref_depth,ref_point,interior)
                    else
                        call collide(moving,center,half_a,shape,[0.0_c_float,0.0_c_float,0.0_c_float], &
                                     half_b,touching,ref_normal,ref_depth,ref_point)
                    end if
                    if(ref_depth >= 0) then
                        dense_hit=.true.; exit
                    end if
                end do
                if(dense_hit) call check(struck,'Kein übersehener dichter Referenztreffer')
                if(struck .and. mode==1) then
                    call check(fraction>=0 .and. fraction<=1,'Fraction im Weg')
                    call check(abs(gap)<1.0e-6_real64,'Treffer liegt an der Oberfläche')
                end if
            end do
        end do
    end do

    call world%init(4,32); px=0; py=0; pz=0; scales=1; yaw=0; alive=.true.; handles=[40,10,30,20]
    do i=1,4
        call world%set_body(i,SHAPE_SPHERE,[0.5_c_float,0.5_c_float,0.5_c_float],.false.)
    end do
    a=0; b=0; radius=0.5_real64; delta=0; filter=body_filter()
    call query(QUERY_OVERLAP)
    call check(count==2 .and. total==4 .and. hits(1)%entity==10 .and. hits(2)%entity==20,'Stabile Kennung und Präfix')
    call volume_query(world,px,py,pz,scales,alive,handles,yaw,QUERY_OVERLAP,a,b,radius,delta,0.0_real64,filter, &
                      -1,.false.,empty,count,total,error,work)
    call check(count==0 .and. total==4 .and. error==0,'Leerer Nutzerpuffer zählt alle Treffer')
    do first_mask=0,3
        do second_mask=0,3
            do k=1,2
                filter=body_filter(1_c_int32_t,int(first_mask,c_int32_t),.true.,.true.)
                world%filters=body_filter(2_c_int32_t,int(second_mask,c_int32_t),.true.,.true.)
                if(k==2) then
                    filter=body_filter(2_c_int32_t,int(second_mask,c_int32_t),.true.,.true.)
                    world%filters=body_filter(1_c_int32_t,int(first_mask,c_int32_t),.true.,.true.)
                end if
                call query(QUERY_OVERLAP)
                call check((total==4) .eqv. (iand(first_mask,2)/=0 .and. iand(second_mask,1)/=0),'Beide Maskenrichtungen')
            end do
        end do
    end do
    world%filters=body_filter(); filter=body_filter()
    world%filters(1)%query_visible=.false.; world%filters(2)%solver_enabled=.false.
    call query(QUERY_OVERLAP)
    call check(total==3 .and. hits(1)%entity==10,'Sichtbarkeit getrennt vom Löser')
    call set_body_filter(world,3,1_c_int32_t,-1_c_int32_t,.false.,.true.)
    call check(.not. world%filters_active .and. .not. any(world%wake),'Nur Querysichtbarkeit verändert keinen Löserstand')
    call set_body_filter(world,3,1_c_int32_t,-1_c_int32_t,.true.,.true.)
    world%kind(3)=BODY_DYNAMIC
    call volume_query(world,px,py,pz,scales,alive,handles,yaw,QUERY_OVERLAP,a,b,radius,delta,0.0_real64,filter, &
                      20,.true.,hits,count,total,error,work)
    call check(total==1 .and. hits(1)%entity==10,'Statische Auswahl und stabile Ignorekennung')
    world%kind(3)=BODY_STATIC
    world%clique=1
    call query(QUERY_OVERLAP); call check(total==3,'Clique erzeugt keinen Queryfilter')
    world%clique=0
    call world%clear(1)
    call world%set_body(1,SHAPE_SPHERE,[0.5_c_float,0.5_c_float,0.5_c_float],.false.)
    handles(1)=1
    call query(QUERY_OVERLAP)
    call check(total==4 .and. hits(1)%entity==1,'Wiedervergabe setzt Filter zurück')
    call set_body_filter(world,1,1_c_int32_t,-1_c_int32_t,.true.,.false.)
    call check(world%filters_active .and. all(world%wake) .and. world%rest_key_count==0,'Filteränderung weckt und verwirft')

    ! Physikalische Paare in beiden Anlagerichtungen: Sichtbarkeit darf den Löser nicht abschalten.
    call pair_world%init(4,32)
    do first_mask=0,3
        do second_mask=0,3
            do reverse=0,1
                do visible=0,1
                    do solver=0,1
                        do solver_side=0,1
                        dynamic_slot=1+reverse; static_slot=2-reverse
                        call pair_world%set_body(dynamic_slot,SHAPE_SPHERE,[0.5_c_float,0.5_c_float,0.5_c_float],.true.)
                        call pair_world%set_body(static_slot,SHAPE_SPHERE,[0.5_c_float,0.5_c_float,0.5_c_float],.false.)
                        call set_body_filter(pair_world,dynamic_slot,1_c_int32_t,int(first_mask,c_int32_t),visible==1,solver==1 .or. solver_side==1)
                        call set_body_filter(pair_world,static_slot,2_c_int32_t,int(second_mask,c_int32_t),.true.,solver==1 .or. solver_side==0)
                        px=0; px(static_slot)=0.7_c_float; pair_world%gravity=0
                        call pair_world%step(px,py,pz,scales,alive,1.0_c_float/60)
                        allowed=iand(first_mask,2)/=0 .and. iand(second_mask,1)/=0 .and. solver==1
                        call check((pair_world%pair_count==1) .eqv. allowed,'Paarfilter mit vertauschter Anlage')
                        end do
                    end do
                end do
            end do
        end do
    end do
    px=0

    ! Ein Netz mit Rückseite und bekannter Materialherkunft. Kein globaler Innenraumtest.
    vertices=triangle; indices=[0,1,2]; transform=0
    do i=1,4
        transform(i,i)=1
    end do
    call world%set_mesh(4,vertices,indices,transform,[7_c_int32_t])
    allocate(world%meshes(world%mesh_index(4))%materials(7))
    world%meshes(world%mesh_index(4))%materials(7)%surface=17
    alive=.false.; alive(4)=.true.; a=[-3.0_real64,0.0_real64,0.0_real64]; b=a
    delta=[6.0_real64,0.0_real64,0.0_real64]
    call query(QUERY_CAST_MODE)
    call check(count==1 .and. hits(1)%back .and. hits(1)%triangle==1,'Netzrückseite und Dreieckkennung')
    call check(hits(1)%part==7 .and. hits(1)%surface==17,'Materialherkunft des wirklich gewählten Dreiecks')
    call check(abs(hits(1)%travel-2.5_real64)<1.0e-4_real64,'Dünne Wand')
    ! 512 Dreiecke: großer Overlap ohne 96er-Grenze, kleiner Cast mit lokaler Baumsuche.
    v=0
    do yy=-8,7
        do zz=-8,7
            do j=1,2
                v=v+1; grid_vertices(:,v)=real([0,yy,zz],c_float)
                v=v+1; grid_vertices(:,v)=real([0,yy+1,zz+j-1],c_float)
                v=v+1; grid_vertices(:,v)=real([0,yy+2-j,zz+1],c_float)
            end do
        end do
    end do
    do j=1,v
        grid_indices(j)=int(j-1,c_int32_t)
    end do
    call world%set_mesh(4,grid_vertices,grid_indices,transform)
    radius=20
    call query(QUERY_OVERLAP)
    call check(count==1 .and. work(3)==512,'Netzanfrage ohne Grenze der nahen Dreiecke')
    radius=0.5_real64
    call query(QUERY_CAST_MODE)
    call check(count==1 .and. work(3)<512/4,'Lokale Netzkandidaten statt Vollscan')
    serial_hits=hits; serial_count=count; serial_total=total; serial_error=error; serial_work=work
    !$omp parallel do schedule(static)
    do i=1,64
        call volume_query(world,px,py,pz,scales,alive,handles,yaw,QUERY_CAST_MODE,a,b,radius,delta,0.0_real64, &
                          filter,-1,.false.,parallel_hits(:,i),counts(i),totals(i),errors(i),works(:,i))
    end do
    do i=1,64
        call check(counts(i)==serial_count .and. totals(i)==serial_total .and. errors(i)==serial_error,'Parallele Zähler')
        call check(all(works(:,i)==serial_work),'Parallele Suchkosten')
        call check(all(transfer(parallel_hits(1,i)%point,[0_int64,0_int64,0_int64]) &
                       ==transfer(serial_hits(1)%point,[0_int64,0_int64,0_int64])),'Parallele Punktbits')
        do j=1,2
            call check(all(transfer(packed(parallel_hits(j,i)),[0_int64],10) &
                          ==transfer(packed(serial_hits(j)),[0_int64],10)),'Alle parallelen Ergebnisbits')
            call check(parallel_hits(j,i)%entity==serial_hits(j)%entity .and. &
                       parallel_hits(j,i)%status==serial_hits(j)%status .and. &
                       parallel_hits(j,i)%surface==serial_hits(j)%surface .and. &
                       parallel_hits(j,i)%part==serial_hits(j)%part .and. &
                       parallel_hits(j,i)%triangle==serial_hits(j)%triangle .and. &
                       (parallel_hits(j,i)%back .eqv. serial_hits(j)%back),'Parallele Kennungen und Herkunft')
        end do
    end do
    write(*,'(a,3(es25.17,1x),3(i0,1x))') 'Abdruck: ',hits(1)%fraction,hits(1)%point(1),hits(1)%normal(1), &
                                          count,total,hits(1)%triangle
    ! Ausschlussliste vor jeder Formrechnung und vor der Begrenzung auf 64.
    call exclusion_query_checks()
    call posed_query_check()
    radius=ieee_value(radius,ieee_quiet_nan)
    call query(QUERY_OVERLAP)
    call check(error==-1 .and. count==0 .and. total==0,'NaN liefert Fehler und leere Ausgabe')
    if(failures/=0) stop 1
    print '(a)','queries_check: alle Prüfungen bestanden'
contains
    subroutine posed_query_check()
        type(body_world) :: posed_world
        type(query_result) :: hits(1)
        type(body_filter) :: filter
        real(c_float), parameter :: zero(1) = [0.0_c_float], one(1) = [1.0_c_float]
        real(c_float), parameter :: sine = sin(atan(1.0_c_float)), cosine = cos(atan(1.0_c_float))
        real(real64) :: start(3)
        integer :: found, total, error, work(3)

        call posed_world%init(1, 4)
        call posed_world%set_body(1, SHAPE_BOX, [1.0_c_float, 0.1_c_float, 0.1_c_float], .true.)
        posed_world%inverse_mass(1) = 0.0_c_float
        call posed_world%set_turning(1, .true., [0.0_c_float, 0.0_c_float, sine, cosine])
        call posed_world%set_posed(1, .true.)
        start = [-2.0_real64, 0.75_real64, 0.0_real64]
        call volume_query(posed_world,zero,zero,zero,one,[.true.],[123_c_int32_t],zero,QUERY_CAST_MODE,start,start, &
                          0.05_real64,[4.0_real64,0.0_real64,0.0_real64],0.0_real64,filter, &
                          -1,.false.,hits,found,total,error,work)
        call check(posed_world%posed(1) .and. error == 0 .and. found == 1 .and. &
                   abs(hits(1)%fraction - 0.4625_real64) < 1.0e-6_real64, 'Cast trifft den gekippten Körper mit Poseziel')
    end subroutine posed_query_check

    ! Eine Ausschlussliste wirkt wie kein Körper, vor der Formrechnung und vor der Begrenzung; eine leere Liste
    ! lässt alles bitgleich.
    subroutine exclusion_query_checks()
        integer, parameter :: MANY=70
        type(body_world) :: dense
        real(c_float) :: qx(MANY),qy(MANY),qz(MANY),qs(MANY),qyaw(MANY)
        real(real64) :: qa(3),qb(3),qdelta(3),qradius
        logical :: qalive(MANY)
        integer(c_int32_t) :: qhandles(MANY)
        integer :: j2,cnt,tot,err,wk(3)
        integer :: none(0),first(1),gone(2)
        type(query_result) :: found(64),again(64)
        type(body_filter) :: plain_filter

        call dense%init(MANY,64)
        qx=0; qy=0; qz=0; qs=1; qyaw=0; qalive=.true.
        do j2=1,MANY
            call dense%set_body(j2,SHAPE_SPHERE,[0.5_c_float,0.5_c_float,0.5_c_float],.false.)
            qhandles(j2)=int(j2,c_int32_t)
        end do
        qa=0; qb=0; qdelta=0; qradius=0.5_real64
        plain_filter=body_filter()
        call volume_query(dense,qx,qy,qz,qs,qalive,qhandles,qyaw,QUERY_OVERLAP,qa,qb,qradius,qdelta,0.0_real64, &
                          plain_filter,-1,.false.,found,cnt,tot,err,wk)
        call check(cnt==64 .and. tot==70 .and. err==0 .and. found(1)%entity==1,'Abfrage ohne Ausschluss: 64 von 70')
        call volume_query(dense,qx,qy,qz,qs,qalive,qhandles,qyaw,QUERY_OVERLAP,qa,qb,qradius,qdelta,0.0_real64, &
                          plain_filter,-1,.false.,again,cnt,tot,err,wk,exclude=none)
        call check(same_results(found,again,64) .and. cnt==64 .and. tot==70,'Abfrage: eine leere Ausschlussliste ist bitgleich')
        first=[1]
        call volume_query(dense,qx,qy,qz,qs,qalive,qhandles,qyaw,QUERY_OVERLAP,qa,qb,qradius,qdelta,0.0_real64, &
                          plain_filter,-1,.false.,again,cnt,tot,err,wk,exclude=first)
        call check(cnt==64 .and. tot==69 .and. again(1)%entity==2 .and. again(64)%entity==65, &
                   'Abfrage: Ausschluss vor der Begrenzung behält den 65. Treffer')
        gone=[1,9999]
        call volume_query(dense,qx,qy,qz,qs,qalive,qhandles,qyaw,QUERY_OVERLAP,qa,qb,qradius,qdelta,0.0_real64, &
                          plain_filter,-1,.false.,found,cnt,tot,err,wk,exclude=gone)
        call check(cnt==64 .and. tot==69 .and. found(1)%entity==2,'Abfrage: ein Platz außerhalb des Vorrats schließt nichts aus')
    end subroutine exclusion_query_checks

    pure function same_results(left,right,total) result(same)
        type(query_result), intent(in) :: left(:),right(:)
        integer, intent(in) :: total
        logical :: same
        integer :: k2
        same=.true.
        do k2=1,total
            same=same .and. left(k2)%entity==right(k2)%entity .and. left(k2)%status==right(k2)%status &
                 .and. left(k2)%part==right(k2)%part .and. left(k2)%surface==right(k2)%surface &
                 .and. left(k2)%triangle==right(k2)%triangle .and. (left(k2)%back .eqv. right(k2)%back) &
                 .and. left(k2)%fraction==right(k2)%fraction .and. left(k2)%travel==right(k2)%travel &
                 .and. left(k2)%gap==right(k2)%gap .and. left(k2)%depth==right(k2)%depth &
                 .and. all(left(k2)%point==right(k2)%point) .and. all(left(k2)%normal==right(k2)%normal)
        end do
    end function same_results

    pure function packed(hit) result(numbers)
        type(query_result), intent(in) :: hit
        real(real64) :: numbers(10)
        numbers=[hit%fraction,hit%travel,hit%gap,hit%depth,hit%point,hit%normal]
    end function packed
    subroutine check(ok,label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if(ok) return
        failures=failures+1
        print '(a)','FEHLER: '//label
    end subroutine check
    subroutine cast()
        call query_cast(a,b,radius,delta,target,struck,fraction,gap,depth,point,normal,mode)
    end subroutine cast
    subroutine query(kind)
        integer, intent(in) :: kind
        call volume_query(world,px,py,pz,scales,alive,handles,yaw,kind,a,b,radius,delta,2.0_real64,filter, &
                          -1,.false.,hits,count,total,error,work)
    end subroutine query
    function random_value() result(value)
        real(real64) :: value
        seed=modulo(seed*48271_int64,2147483647_int64)
        value=real(seed,real64)/2147483647_real64
    end function random_value
end program queries_check
