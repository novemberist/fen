! Skript-API der Volumenabfragen: feste getrennte Ganzzahl- und Floatfelder, kein Weltzustand außerhalb des Moduls.
module api_queries
    use, intrinsic :: iso_c_binding, only: c_associated,c_bool,c_f_pointer,c_float,c_int,c_int32_t,c_loc,c_ptr
    use, intrinsic :: iso_fortran_env, only: real64
    use :: engine_world, only: physics,scene_entities
    use :: body_filters, only: body_filter
    use :: bodies, only: BODY_STATIC, SHAPE_MESH, ray_pass
    use :: bodies_queries, only: query_result,set_body_filter
    use :: mesh_solid, only: open_edge_count, mesh_inverted, mesh_volume
    use :: query_exclusions, only: MAX_QUERY_EXCLUSIONS, QUERY_EXCLUSIONS_LISTED, excluded_place_count, excluded_places, &
        query_exclusions_build, query_exclusions_forget, query_exclusions_set
    implicit none
    private
    public :: api_body_set_filter,api_body_filter,api_volume_query,api_query_values,api_query_ids,api_query_info
    public :: api_volume_query_box
    public :: api_query_exclusions_set
    public :: api_body_set_solid, api_body_solid
    public :: api_raycast_all, api_raycast_all_hits, api_raycast_all_entities, api_raycast_all_capacity, api_raycast_all_part
    ! Modus 3 der Skript-API ist der Cast (2) mit dem ersten sperrenden Treffer.
    integer, parameter :: CAST_BLOCKING_MODE=3
    ! Höchstens so viele Ergebnisse im Skript; Gesamtzahl und Überlauf bleiben ausdrücklich sichtbar.
    integer, parameter :: MAX_QUERY_HITS=64
    real(c_float), save, target :: values(10,MAX_QUERY_HITS)=0
    integer(c_int), save, target :: ids(6,MAX_QUERY_HITS)=0, info(7)=0, filter_values(4)=0
    ! raycast_all: So viele Treffer je Strahl behält die Engine (die nächsten). Ein Schuss durch ein Haus trifft je
    ! Wand, Tür und Scheibe einen Körper; 32 reichen für ein Dutzend Wände, und das Feld (32 mal 10 Zahlen) liegt fest,
    ! ohne dass je Aufruf etwas angelegt wird.
    integer, parameter :: MAX_ALL_HITS = 32
    ! Zahlen je Treffer: Entfernung, Punkt (3), Normale (3), von hinten (0 oder 1), Untergrund, Dicke.
    integer, parameter :: ALL_HIT_FLOATS = 10
    ! Die Treffer des letzten raycast_all, die Kennungen ihrer Entities und ihre Teilnummern; Skripte halten Zeiger
    ! auf die ersten beiden.
    real(c_float), target, save :: all_hits(ALL_HIT_FLOATS, MAX_ALL_HITS) = 0.0_c_float
    integer(c_int), target, save :: all_entities(MAX_ALL_HITS) = -1_c_int
    integer(c_int), save :: all_parts(MAX_ALL_HITS) = 0
    integer, save :: all_count = 0
contains
    subroutine api_body_set_filter(entity,membership,mask,visible,solver)
        integer(c_int), intent(in) :: entity,membership,mask
        logical(c_bool), intent(in) :: visible,solver
        integer :: place
        place=scene_entities%resolve(int(entity))
        if(.not. scene_entities%is_alive(place)) return
        call set_body_filter(physics,place+1,int(membership,c_int32_t),int(mask,c_int32_t),logical(visible),logical(solver))
    end subroutine api_body_set_filter

    function api_body_filter(entity) result(address)
        integer(c_int), intent(in) :: entity
        type(c_ptr) :: address
        integer :: place
        filter_values=0
        place=scene_entities%resolve(int(entity))
        if(scene_entities%is_alive(place)) then
            associate(f => physics%filters(place+1))
                filter_values=[int(f%membership,c_int),int(f%mask,c_int), &
                               merge(1_c_int,0_c_int,f%query_visible),merge(1_c_int,0_c_int,f%solver_enabled)]
            end associate
        end if
        address=c_loc(filter_values)
    end function api_body_filter

    ! Ersetzt die Ausschlussliste: bis 64 Entitykennungen, die die nächsten Anfragen mit ignore = -2
    ! (Skriptschlüssel :listed) nicht zählen. count 0 oder ein fehlender Zeiger hebt sie auf.
    subroutine api_query_exclusions_set(count, handles)
        integer(c_int), intent(in) :: count
        type(c_ptr), intent(in) :: handles
        integer(c_int32_t), pointer :: list(:)
        integer :: n
        n = min(max(int(count), 0), MAX_QUERY_EXCLUSIONS)
        if (n == 0 .or. .not. c_associated(handles)) then
            call query_exclusions_set([integer(c_int32_t) ::])
            return
        end if
        call c_f_pointer(handles, list, [n])
        call query_exclusions_set(list)
    end subroutine api_query_exclusions_set

    ! Eine Funktion für alle drei Modi, Kugel als Strecke der Länge null. Rückgabe gespeicherte Anzahl oder Fehler.
    function api_volume_query(mode,ax,ay,az,bx,by,bz,radius,dx,dy,dz,reach,membership,mask,ignore,static_only) result(count)
        integer(c_int), intent(in) :: mode,membership,mask,ignore
        real(c_float), intent(in) :: ax,ay,az,bx,by,bz,radius,dx,dy,dz,reach
        logical(c_bool), intent(in) :: static_only
        integer(c_int) :: count
        count=run_query(mode,real([ax,ay,az],real64),real([bx,by,bz],real64),real(radius,real64), &
                        real([dx,dy,dz],real64),real(reach,real64),membership,mask,ignore,static_only)
    end function api_volume_query

    ! Dieselben drei Modi für einen achsenparallelen Kasten um c mit halben Ausdehnungen h (endlich, >= 0).
    function api_volume_query_box(mode,cx,cy,cz,hx,hy,hz,dx,dy,dz,reach,membership,mask,ignore,static_only) &
        result(count)
        integer(c_int), intent(in) :: mode,membership,mask,ignore
        real(c_float), intent(in) :: cx,cy,cz,hx,hy,hz,dx,dy,dz,reach
        logical(c_bool), intent(in) :: static_only
        integer(c_int) :: count
        count=run_query(mode,real([cx,cy,cz],real64),real([cx,cy,cz],real64),0.0_real64, &
                        real([dx,dy,dz],real64),real(reach,real64),membership,mask,ignore,static_only, &
                        real([hx,hy,hz],real64))
    end function api_volume_query_box

    ! Gemeinsamer Lauf: Ausschlussliste, Anfrage, Ergebnisfelder. box_half wählt den Kasten statt der Kapsel.
    function run_query(mode,a,b,radius,delta,reach,membership,mask,ignore,static_only,box_half) result(count)
        integer(c_int), intent(in) :: mode,membership,mask,ignore
        real(real64), intent(in) :: a(3),b(3),radius,delta(3),reach
        logical(c_bool), intent(in) :: static_only
        real(real64), intent(in), optional :: box_half(3)
        integer(c_int) :: count
        type(query_result) :: hits(MAX_QUERY_HITS)
        type(body_filter) :: filter
        integer :: n,total,error,work(3),i,kind
        real(real64) :: packed(10)
        logical :: listed,blocking
        values=0; ids=0; ids(1,:)=-1; info=0
        kind=int(mode)
        blocking=kind == CAST_BLOCKING_MODE
        if(blocking) kind=2
        filter=body_filter(int(membership,c_int32_t),int(mask,c_int32_t),.true.,.true.)
        listed=int(ignore) == QUERY_EXCLUSIONS_LISTED
        if (listed) then
            ! Die zuletzt gesetzte Ausschlussliste statt einer einzelnen Entity.
            call query_exclusions_build()
            call scene_entities%query_bodies(physics,kind,a,b,radius,delta,reach,filter,-1,logical(static_only), &
                hits,n,total,error,work,exclude=excluded_places(:excluded_place_count),box_half=box_half, &
                blocking=blocking)
        else
            call query_exclusions_forget()
            call scene_entities%query_bodies(physics,kind,a,b,radius,delta,reach,filter,int(ignore), &
                logical(static_only),hits,n,total,error,work,box_half=box_half,blocking=blocking)
        end if
        info=[n,total,max(0,total-n),error,work]
        count=int(n,c_int)
        if(error /= 0) count=int(error,c_int)
        do i=1,n
            packed=[hits(i)%fraction,hits(i)%travel,hits(i)%gap,hits(i)%depth,hits(i)%point,hits(i)%normal]
            if(any(abs(packed) > real(huge(1.0_c_float),real64))) then
                values=0; ids=0; ids(1,:)=-1
                info=[0,0,0,-1,work]; count=-1
                return
            end if
            values(:,i)=real(packed,c_float)
            ids(:,i)=[int(hits(i)%entity,c_int),int(hits(i)%status,c_int),int(hits(i)%part,c_int), &
                      int(hits(i)%surface,c_int),int(hits(i)%triangle,c_int),merge(1_c_int,0_c_int,hits(i)%back)]
        end do
    end function run_query

    ! Kennzeichen solid eines unbeweglichen Netzkörpers: belegt ist der Raum hinter den Flächen. Setzen prüft, dass
    ! das Netz geschlossen und einheitlich ausgerichtet ist (jede Kante gleich oft in beiden Richtungen) und ein Volumen
    ! umschließt, und bestimmt, ob es umgekehrt ist (äußerste Flächen nach innen: Hülle um Luft); sonst bleibt es eine
    ! Fläche, mit Meldung. Liefert, ob das Kennzeichen danach den gewünschten Wert hat. Wegnehmen gelingt bei jedem
    ! Netzkörper.
    function api_body_set_solid(entity,solid) result(ok)
        integer(c_int), intent(in) :: entity
        logical(c_bool), intent(in) :: solid
        logical(c_bool) :: ok
        integer :: place,net,open
        real(real64) :: volume,extent
        ok=.false.
        place=scene_entities%resolve(int(entity))
        if(.not. scene_entities%is_alive(place)) return
        net=0
        if(physics%kind(place+1) == BODY_STATIC .and. physics%shape(place+1) == SHAPE_MESH) net=physics%mesh_index(place+1)
        if(net < 1) then
            print '(a)', "body_set_solid: Die Entity hat keinen unbeweglichen Netzkörper (body-mesh)"
            return
        end if
        if(.not. solid) then
            physics%meshes(net)%solid=.false.
            ok=.true.
            return
        end if
        open=open_edge_count(physics%meshes(net))
        if(open > 0) then
            print '(a,i0,a)', "body_set_solid: Das Netz ist nicht geschlossen oder nicht einheitlich ausgerichtet (", &
                open, " Kanten, auch T-Verbindungen) und bleibt eine Fläche"
            physics%meshes(net)%solid=.false.
            return
        end if
        ! Eine doppelseitige Fläche ist geschlossen, umschließt aber nichts (|Volumen| unter 1e-6 · Ausdehnung³).
        call mesh_volume(physics%meshes(net),volume,extent)
        if(abs(volume) <= 1.0e-6_real64*extent**3) then
            print '(a)', "body_set_solid: Das Netz umschließt kein Volumen (doppelseitige Fläche) und bleibt eine Fläche"
            physics%meshes(net)%solid=.false.
            return
        end if
        physics%meshes(net)%solid_inverted=mesh_inverted(physics%meshes(net))
        physics%meshes(net)%solid=.true.
        ok=.true.
    end function api_body_set_solid

    function api_body_solid(entity) result(solid)
        integer(c_int), intent(in) :: entity
        logical(c_bool) :: solid
        integer :: place,net
        solid=.false.
        place=scene_entities%resolve(int(entity))
        if(.not. scene_entities%is_alive(place)) return
        if(physics%kind(place+1) /= BODY_STATIC .or. physics%shape(place+1) /= SHAPE_MESH) return
        net=physics%mesh_index(place+1)
        if(net < 1) return
        solid=logical(physics%meshes(net)%solid,c_bool)
    end function api_body_solid

    ! Alle Treffer entlang eines Strahls in der Reihenfolge der Entfernung (bei gleicher Entfernung der kleinere
    ! Platz zuerst): je Körper ein Durchgang mit Eintritt und Dicke (body_world%raycast_all). Dieselben Regeln wie
    ! raycast, nur dass der Strahl nach einem Treffer weitergeht.
    function api_raycast_all(origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance, ignore) &
        result(count)
        real(c_float), intent(in) :: origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance
        integer(c_int), intent(in) :: ignore
        integer(c_int) :: count

        type(ray_pass) :: passes(MAX_ALL_HITS)
        real(c_float) :: start(3), unit(3)
        integer :: found, i

        count = 0
        all_count = 0
        unit = [direction_x, direction_y, direction_z]
        if (norm2(unit) < 1.0e-6_c_float) return
        unit = unit / norm2(unit)
        start = [origin_x, origin_y, origin_z]
        if (int(ignore) == QUERY_EXCLUSIONS_LISTED) then
            ! Die zuletzt gesetzte Ausschlussliste statt einer einzelnen Entity.
            call query_exclusions_build()
            call scene_entities%raycast_bodies_all(physics, start, unit, max_distance, -1, passes, found, &
                                                   exclude=excluded_places(:excluded_place_count), visible_only=.true.)
        else
            ! Ohne :listed gilt keine Ausschlussliste, auch keine von einer früheren Anfrage.
            call query_exclusions_forget()
            call scene_entities%raycast_bodies_all(physics, start, unit, max_distance, scene_entities%resolve(int(ignore)), &
                                                   passes, found, visible_only=.true.)
        end if
        do i = 1, found
            all_hits(:, i) = [passes(i)%distance, start + passes(i)%distance * unit, passes(i)%normal, &
                              merge(1.0_c_float, 0.0_c_float, passes(i)%back), real(passes(i)%surface, c_float), &
                              passes(i)%thickness]
            all_entities(i) = int(scene_entities%handle_of(passes(i)%entity), c_int)
            all_parts(i) = int(passes(i)%part, c_int)
        end do
        all_count = found
        count = int(all_count, c_int)
    end function api_raycast_all

    function api_raycast_all_part(index) result(part)
        integer(c_int), intent(in) :: index
        integer(c_int) :: part

        part = 0
        if (index < 0 .or. index >= all_count) return
        part = all_parts(index + 1)
    end function api_raycast_all_part

    function api_raycast_all_hits() result(address)
        type(c_ptr) :: address

        address = c_loc(all_hits)
    end function api_raycast_all_hits

    function api_raycast_all_entities() result(address)
        type(c_ptr) :: address

        address = c_loc(all_entities)
    end function api_raycast_all_entities

    function api_raycast_all_capacity() result(capacity)
        integer(c_int) :: capacity

        capacity = int(MAX_ALL_HITS, c_int)
    end function api_raycast_all_capacity

    function api_query_values() result(address)
        type(c_ptr) :: address
        address=c_loc(values)
    end function api_query_values
    function api_query_ids() result(address)
        type(c_ptr) :: address
        address=c_loc(ids)
    end function api_query_ids
    function api_query_info() result(address)
        type(c_ptr) :: address
        address=c_loc(info)
    end function api_query_info
end module api_queries
