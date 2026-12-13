! Lesende Volumenabfragen. Aufrufer hält Orte, Formen und Filter während der Abfrage unverändert;
! unterschiedliche Aufrufer verwenden eigene Ergebnisfelder. Kein gemeinsamer Cache und keine Allokation.
module bodies_queries
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: bodies, only: body_world, BODY_NONE, BODY_STATIC, &
        SHAPE_SPHERE, SHAPE_BOX, SHAPE_CAPSULE, SHAPE_MESH, connected, rigid
    use :: body_filters, only: body_filter, filters_match
    use :: rigid_contacts, only: rotation_matrix
    use :: query_geometry, only: query_target, query_distance, query_cast, QUERY_EPSILON, &
        query_box_distance, query_box_cast
    use :: mesh_solid, only: point_in_mesh
    implicit none
    private
    public :: query_result, volume_query, set_body_filter
    integer, parameter, public :: QUERY_OVERLAP=0, QUERY_DISTANCE_MODE=1, QUERY_CAST_MODE=2
    type :: query_result
        integer(c_int32_t) :: entity=-1
        integer :: status=0, part=0, surface=0, triangle=0
        logical :: back=.false.
        real(real64) :: fraction=0, travel=0, gap=0, depth=0, point(3)=0, normal(3)=0
    end type query_result
contains
    subroutine set_body_filter(world,slot,membership,mask,visible,solver)
        type(body_world), intent(inout) :: world
        integer, intent(in) :: slot
        integer(c_int32_t), intent(in) :: membership,mask
        logical, intent(in) :: visible,solver
        logical :: pair_changed
        if(.not. allocated(world%kind)) return
        if(slot < 1 .or. slot > size(world%kind)) return
        if(world%kind(slot) == BODY_NONE) return
        if(world%filters(slot)%membership == membership .and. world%filters(slot)%mask == mask &
            .and. (world%filters(slot)%query_visible .eqv. visible) &
            .and. (world%filters(slot)%solver_enabled .eqv. solver)) return
        pair_changed=world%filters(slot)%membership /= membership .or. world%filters(slot)%mask /= mask &
                     .or. (world%filters(slot)%solver_enabled .neqv. solver)
        world%filters(slot)=body_filter(membership,mask,visible,solver)
        if(.not. pair_changed) return
        world%filters_active=.true.
        ! Neue Paarregeln dürfen keinen alten Warmstart, Schlafkontakt oder Träger weiterführen.
        world%remembered_key=-1
        world%rest_key_count=0
        world%pair_count=0
        world%wake=.true.
        world%carrier=0
        world%any_carried=.false.
        world%dirty=.true.
    end subroutine set_body_filter

    ! reach begrenzt Abstandsanfragen, delta ist der volle Castweg. Pro Körper ein Ergebnis;
    ! count ist das gespeicherte Präfix, total die ungekürzte Zahl. error: 0, -1 Eingabe, -2 Baumstapel.
    ! box_half: statt der Strecke mit Radius ein achsenparalleler Kasten um a (b gleich a, radius unbenutzt).
    ! blocking (nur Cast): der erste sperrende Treffer. Ein Treffer (auch Startüberlappung), nach dem
    ! der Weg dem Ziel nicht um mehr als die Duldung näher kommt (blocks: wegbewegen, gleiten, streifen, aus der
    ! Überlappung heraus), zählt nicht; ein späteres Dreieck desselben Netzes oder ein anderer Körper bleibt sichtbar.
    ! Bewegung in die Fläche hinein bleibt wie ohne die Angabe; ein Nullweg meldet nur Überlappungen.
    pure subroutine volume_query(world,px,py,pz,scale,alive,handles,yaw,mode,a,b,radius,delta,reach,filter, &
                                  ignore,static_only,results,count,total,error,work,physical_slot,exclude,box_half, &
                                  blocking)
        type(body_world), intent(in) :: world
        real(c_float), contiguous, intent(in) :: px(:),py(:),pz(:),scale(:),yaw(:)
        logical, contiguous, intent(in) :: alive(:)
        integer(c_int32_t), contiguous, intent(in) :: handles(:)
        integer, optional, intent(in) :: physical_slot
        ! Plätze (ab 1), die diese Anfrage nicht zählt: vor jeder Formrechnung und vor der Begrenzung.
        integer, optional, intent(in) :: exclude(:)
        ! Halbe Ausdehnungen des Kastens, endlich und >= 0; null bleibt null (flacher Kasten, Strecke, Punkt).
        real(real64), optional, intent(in) :: box_half(3)
        logical, optional, intent(in) :: blocking
        integer, intent(in) :: mode,ignore
        real(real64), intent(in) :: a(3),b(3),radius,delta(3),reach
        type(body_filter), intent(in) :: filter
        logical, intent(in) :: static_only
        type(query_result), intent(out) :: results(:)
        integer, intent(out) :: count,total,error,work(3)
        type(query_target) :: target
        type(query_result) :: hit,best
        real(real64) :: low(3),high(3),center(3),extent(3),axes(3,3),angle,padding
        integer :: slot,n,net,stack(64),top,node,i,tri,insert,j
        logical :: found,have
        results=query_result(); count=0; total=0; error=-1; work=0
        if(mode < QUERY_OVERLAP .or. mode > QUERY_CAST_MODE) return
        if(.not. all(ieee_is_finite(a)) .or. .not. all(ieee_is_finite(b))) return
        if(.not. all(ieee_is_finite(delta))) return
        if(.not. ieee_is_finite(radius) .or. .not. ieee_is_finite(reach)) return
        if(present(box_half)) then
            if(reach < 0 .or. .not. all(ieee_is_finite(box_half))) return
            if(any(box_half < 0) .or. any(a /= b)) return
        else if(radius <= 0 .or. reach < 0) then
            return
        end if
        if(.not. allocated(world%kind)) return
        n=size(px)
        if(size(py) /= n .or. size(pz) /= n .or. size(scale) /= n .or. size(alive) /= n) return
        if(size(handles) /= n .or. size(yaw) /= n .or. size(world%kind) < n) return
        if (present(physical_slot)) then
            if (physical_slot < 1 .or. physical_slot > n) return
        end if
        error=0
        if(present(box_half)) then
            low=a-box_half-QUERY_EPSILON; high=a+box_half+QUERY_EPSILON
            if(mode == QUERY_DISTANCE_MODE) then
                low=low-reach; high=high+reach
            end if
        else
            padding=radius+QUERY_EPSILON
            if(mode == QUERY_DISTANCE_MODE) padding=padding+reach
            low=min(a,b)-padding; high=max(a,b)+padding
        end if
        if(mode == QUERY_CAST_MODE) then
            low=min(low,low+delta); high=max(high,high+delta)
        end if
        do slot=1,n
            if(.not. alive(slot) .or. world%kind(slot) == BODY_NONE .or. handles(slot) == ignore) cycle
            if(present(exclude)) then
                if(slot_excluded(slot,exclude)) cycle
            end if
            if(static_only .and. world%kind(slot) /= BODY_STATIC) cycle
            if (present(physical_slot)) then
                if (.not. world%filters(slot)%solver_enabled) cycle
                if (.not. world%filters(physical_slot)%solver_enabled) cycle
                if (world%clique(physical_slot) /= 0) then
                    if (world%clique(physical_slot) == world%clique(slot)) cycle
                end if
                if (world%jointed(physical_slot) .and. world%jointed(slot)) then
                    if (connected(world,physical_slot,slot)) cycle
                end if
            else
                if(.not. world%filters(slot)%query_visible) cycle
            end if
            if(.not. filters_match(filter,world%filters(slot))) cycle
            work(1)=work(1)+1
            target=query_target(); target%shape=world%shape(slot)
            ! Im CCD-Schritt stehen alle Orte bereits auf der Formmitte. Skriptabfragen reichen Entity-Orte durch.
            center=real([px(slot),py(slot),pz(slot)],real64)
            if(world%offset_count > 0 .and. .not. present(physical_slot)) then
                if(world%shifted(slot)) center=real(world%center_of(slot,[px(slot),py(slot),pz(slot)],yaw(slot), &
                                                                     scale(slot)),real64)
            end if
            if(.not. all(ieee_is_finite(center)) .or. .not. ieee_is_finite(scale(slot))) then
                error=-1; exit
            end if
            if(scale(slot) <= 0) then
                error=-1; exit
            end if
            target%center=center; target%half=real(world%half(:,slot),real64)*real(scale(slot),real64)
            if(.not. all(ieee_is_finite(target%half)) .or. any(target%half < 0)) then
                error=-1; exit
            end if
            have=.false.; best=query_result()
            if(target%shape == SHAPE_MESH) then
                net=world%mesh_index(slot)
                if(net < 1 .or. net > world%mesh_count) cycle
                if(world%meshes(net)%node_total == 0) cycle
                top=1; stack(1)=1
                do while(top > 0)
                    node=stack(top); top=top-1; work(2)=work(2)+1
                    if(any(real(world%meshes(net)%node_low(:,node),real64) > high) &
                        .or. any(real(world%meshes(net)%node_high(:,node),real64) < low)) cycle
                    if(world%meshes(net)%node_left(node) /= 0) then
                        if(top+2 > size(stack)) then
                            error=-2; exit
                        end if
                        stack(top+1)=world%meshes(net)%node_left(node)
                        stack(top+2)=world%meshes(net)%node_right(node); top=top+2
                        cycle
                    end if
                    do i=world%meshes(net)%node_first(node), &
                         world%meshes(net)%node_first(node)+world%meshes(net)%node_count(node)-1
                        tri=world%meshes(net)%order(i)
                        if(any(real(world%meshes(net)%triangle_low(:,tri),real64) > high) &
                            .or. any(real(world%meshes(net)%triangle_high(:,tri),real64) < low)) cycle
                        target%corner=real(world%meshes(net)%corner(:,:,tri),real64)
                        target%face=real(world%meshes(net)%normal(:,tri),real64)
                        work(3)=work(3)+1
                        call test_target(found,hit)
                        if(.not. found) cycle
                        hit%triangle=tri
                        hit%part=world%meshes(net)%part_of(tri)
                        hit%surface=world%meshes(net)%surface_of(hit%part,world%surface(slot))
                        hit%back=dot_product((a+b)*0.5_real64+hit%fraction*delta-target%corner(:,1),target%face) < 0
                        if(have) then
                            if(.not. before(hit,best,mode)) cycle
                        end if
                        best=hit; have=.true.
                    end do
                end do
                if(error /= 0) exit
                ! Ohne Flächenberührung liegt die Form ganz im belegten oder ganz im freien Raum; ein Punkt entscheidet.
                if(.not. have .and. mode == QUERY_OVERLAP .and. world%meshes(net)%solid) then
                    if(world%kind(slot) == BODY_STATIC) then
                        if(point_in_mesh(world%meshes(net),a,world%meshes(net)%solid_inverted)) then
                            best=query_result(); best%entity=handles(slot); best%surface=world%surface(slot)
                            best%status=2; best%point=a; have=.true.
                        end if
                    end if
                end if
            else
                axes=0; axes(1,1)=1; axes(2,2)=1; axes(3,3)=1
                if(rigid(world,slot)) then
                    if(.not. all(ieee_is_finite(world%spin(:,slot)))) then
                        error=-1; exit
                    end if
                    if(abs(norm2(world%spin(:,slot))-1.0_c_float) > 1.0e-5_c_float) then
                        error=-1; exit
                    end if
                    axes=real(rotation_matrix(world%spin(:,slot)),real64)
                else if(target%shape == SHAPE_BOX) then
                    if(world%kind(slot) == BODY_STATIC .or. world%inverse_mass(slot) <= 0) then
                        if(.not. ieee_is_finite(yaw(slot))) then
                            error=-1; exit
                        end if
                        angle=real(yaw(slot),real64)
                        axes=reshape([cos(angle),0.0_real64,-sin(angle),0.0_real64,1.0_real64,0.0_real64, &
                                      sin(angle),0.0_real64,cos(angle)],[3,3])
                    end if
                end if
                target%axes=axes
                select case(target%shape)
                case(SHAPE_SPHERE); extent=target%half(1)
                case(SHAPE_CAPSULE); extent=abs(axes(:,2))*target%half(2)+target%half(1)
                case(SHAPE_BOX); extent=matmul(abs(axes),target%half)
                case default; error=-1; exit
                end select
                if(any(center-extent > high) .or. any(center+extent < low)) cycle
                call test_target(have,best)
            end if
            if(.not. have) cycle
            total=total+1
            insert=count+1
            do i=1,count
                if(before(best,results(i),mode)) then
                    insert=i; exit
                end if
            end do
            if(insert > size(results)) cycle
            count=min(count+1,size(results))
            do j=count,insert+1,-1
                results(j)=results(j-1)
            end do
            results(insert)=best
        end do
        if(error /= 0) then
            results=query_result(); count=0; total=0
        end if
    contains
        pure subroutine test_target(struck,result)
            logical, intent(out) :: struck
            type(query_result), intent(out) :: result
            real(real64) :: separation
            result=query_result(); result%entity=handles(slot); result%surface=world%surface(slot)
            if(mode == QUERY_CAST_MODE) then
                if(present(box_half)) then
                    call query_box_cast(a,box_half,delta,target,struck,result%fraction,separation,result%depth, &
                                        result%point,result%normal,result%status)
                else
                    call query_cast(a,b,radius,delta,target,struck,result%fraction,separation,result%depth, &
                                    result%point,result%normal,result%status)
                end if
                if (present(physical_slot)) then
                    ! Entfernen/Gleiten und echte Tangenten brauchen keinen translatorischen Impuls.
                    ! Pro Dreieck prüfen: ein anderes Dreieck desselben Netzes kann früher treffen.
                    ! Höchstens die Wegtoleranz der Abfragen als normaler Restweg bleibt frei.
                    if (result%status /= 2) then
                        if (dot_product(delta,result%normal) >= -QUERY_EPSILON) struck=.false.
                    end if
                end if
                if (present(blocking)) then
                    if (blocking .and. struck) then
                        if (norm2(delta) == 0) then
                            ! Nullweg: Überlappungen bleiben, Berührungen sperren nichts.
                            if (result%status /= 2) struck=.false.
                        else if (.not. blocks(result%fraction)) then
                            struck=.false.
                        end if
                    end if
                end if
                result%travel=result%fraction*norm2(delta)
            else
                if(present(box_half)) then
                    call query_box_distance(a,box_half,target,separation,result%depth,result%point,result%normal)
                else
                    call query_distance(a,b,radius,target,separation,result%depth,result%point,result%normal)
                end if
                struck=separation <= QUERY_EPSILON
                if(mode == QUERY_DISTANCE_MODE) struck=separation <= reach+QUERY_EPSILON
                result%status=1
                if(separation <= QUERY_EPSILON) result%status=3
                if(separation < -QUERY_EPSILON) result%status=2
            end if
            result%gap=max(0.0_real64,separation)
        end subroutine test_target

        ! Ob der Weg ab dem Anteil from tiefer ins Ziel führt, als erlaubt ist. Der vorzeichenbehaftete Abstand ist
        ! entlang der Translation konvex; gesucht wird sein Minimum über [from, 1] (Ende, dann goldener Schnitt).
        ! Erlaubt ist bis min(Abstand bei from, -Duldung) - QUERY_EPSILON: Aus freier Lage oder leichtem Einsinken darf
        ! der Weg höchstens bis zur Duldung eintauchen (Einsinken summiert sich über mehrere Casts nicht), aus einer
        ! tieferen Überlappung nicht tiefer. Wegbewegen, gleiten, streifen und herausbewegen sperren nicht. Entschieden
        ! wird über den Abstand, nicht über die Normale (bei Abständen nahe null schlecht bestimmt). Duldung:
        ! QUERY_EPSILON, mindestens vier float32-Schritte an der größten Koordinate des Wegs (Skriptorte sind float32).
        pure logical function blocks(from)
            real(real64), intent(in) :: from
            real(real64), parameter :: GOLD=(sqrt(5.0_real64)-1.0_real64)*0.5_real64
            real(real64) :: tolerance,start,lo,hi,x,y,fx,fy,reach
            integer :: k
            reach=maxval(abs([a,b,a+delta,b+delta]))
            tolerance=max(QUERY_EPSILON,4.0_real64*real(spacing(real(reach,c_float)),real64))
            start=min(gap_along(from),-tolerance)-QUERY_EPSILON
            blocks=.true.
            if(gap_along(1.0_real64) < start) return
            lo=from; hi=1; x=hi-GOLD*(hi-lo); y=lo+GOLD*(hi-lo)
            fx=gap_along(x); fy=gap_along(y)
            do k=1,80
                if(fx <= fy) then
                    hi=y; y=x; fy=fx; x=hi-GOLD*(hi-lo); fx=gap_along(x)
                else
                    lo=x; x=y; fx=fy; y=lo+GOLD*(hi-lo); fy=gap_along(y)
                end if
                if(min(fx,fy) < start) return
            end do
            blocks=.false.
        end function blocks

        ! Vorzeichenbehafteter Abstand der bewegten Form beim Anteil t zum aktuellen Ziel (negativ: Eindringtiefe).
        ! Strecke mit Radius: Liegt ihr Kern im Ziel (Quader, Dreieck), ist separation konstant -radius; die Tiefe
        ! (Weg hinaus) wächst dann weiter, sie gilt als Abstand.
        pure real(real64) function gap_along(t)
            real(real64), intent(in) :: t
            real(real64) :: depth,point(3),normal(3)
            if(present(box_half)) then
                call query_box_distance(a+t*delta,box_half,target,gap_along,depth,point,normal)
            else
                call query_distance(a+t*delta,b+t*delta,radius,target,gap_along,depth,point,normal)
                if(gap_along < 0) gap_along=min(gap_along,-depth)
            end if
        end function gap_along
    end subroutine volume_query

    ! Ob der Platz in der Ausschlussliste dieser Anfrage steht; ohne Liste entfällt der Aufruf.
    pure function slot_excluded(slot,exclude) result(skip)
        integer, intent(in) :: slot
        integer, intent(in) :: exclude(:)
        logical :: skip
        integer :: k
        skip=.false.
        do k=1,size(exclude)
            if(exclude(k) == slot) then
                skip=.true.
                return
            end if
        end do
    end function slot_excluded

    pure function before(a,b,mode) result(earlier)
        type(query_result), intent(in) :: a,b
        integer, intent(in) :: mode
        logical :: earlier
        real(real64) :: ma,mb
        ma=0; mb=0
        if(mode == QUERY_CAST_MODE) then
            ma=a%fraction; mb=b%fraction
        else if(mode == QUERY_DISTANCE_MODE) then
            ma=a%gap; mb=b%gap
        end if
        earlier=ma < mb
        if(ma /= mb) return
        earlier=a%entity < b%entity
        if(a%entity /= b%entity) return
        ! Überlappung/Abstand wählen bei Abstand null die tiefste Einzelberührung im Netz.
        if(mode /= QUERY_CAST_MODE) then
            if(a%depth /= b%depth) then
                earlier=a%depth > b%depth; return
            end if
        end if
        earlier=a%triangle < b%triangle
    end function before
end module bodies_queries
