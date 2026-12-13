! Skript-API: Zonen, Bereiche ohne Bild und ohne Kollision, die wissen, was in ihnen liegt (Rechenkern: zones).
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
!
! Beobachtet werden Entities (zone_watch); ihr Ort ist der Ursprung der Entity. update_zones läuft einmal je Schritt
! der Spiellogik nach den festen Körpern und vor dem Skript, wie die Berührungen.
module api_zones
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_ptr
    use :: engine_world, only: scene_entities, zone_found, zone_world
    use :: engine_world, only: model_files, texture_files
    use :: project, only: asset_path
    use :: math3d, only: compose
    use :: models, only: model
    use :: convex_parts, only: convex_set, build_convex_set
    use :: zones, only: MAX_ZONES
    use :: runtime_limits, only: limit_miss
    use :: engine_area_environment, only: area_world
    use :: area_environment, only: AREA_FIELDS, AREA_CAMERA, AREA_ENTITY_FIELDS
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    public :: api_zone_box, api_zone_sphere, api_zone_mesh, api_remove_zone, api_zone_set_position, api_zone_contains, api_zones_at, &
        api_zone_list, api_zone_watch, api_zone_event_count, api_zone_events, update_zones, hold_zones, &
        api_zone_set_environment, api_zone_clear_environment, api_zone_environment_at

contains

    function api_zone_box(x, y, z, half_x, half_y, half_z, yaw) result(zone)
        real(c_float), intent(in) :: x, y, z, half_x, half_y, half_z, yaw
        integer(c_int) :: zone

        zone = int(zone_world%add_box([x, y, z], [half_x, half_y, half_z], yaw), c_int)
        if (zone < 0) print '(a, i0, a)', "zone_box: kein Platz mehr für Zonen (höchstens ", MAX_ZONES, ")"
    end function api_zone_box

    function api_zone_sphere(x, y, z, radius) result(zone)
        real(c_float), intent(in) :: x, y, z, radius
        integer(c_int) :: zone

        zone = int(zone_world%add_sphere([x, y, z], radius), c_int)
        if (zone < 0) print '(a, i0, a)', "zone_sphere: kein Platz mehr für Zonen (höchstens ", MAX_ZONES, ")"
    end function api_zone_sphere

    ! Eine Zone in der Form des Modells: jeder Teil ein konvexer Teilraum, in der Lage aus Ort,
    ! Drehung (Bogenmaß, wie die Entities) und Größe je Achse. Meldet, was nicht geht, und Teile, die flach oder nicht
    ! konvex sind, je eine Zeile.
    function api_zone_mesh(model_path, x, y, z, turn_x, turn_y, turn_z, scale_x, scale_y, scale_z) result(zone)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: x, y, z, turn_x, turn_y, turn_z, scale_x, scale_y, scale_z
        integer(c_int) :: zone

        type(model), pointer :: source
        type(convex_set) :: mesh
        character(len=:), allocatable :: path, problem
        integer, allocatable :: triangle_part(:)
        integer :: model_index

        zone = -1
        if (len(model_path) == 0) then
            print '(a)', "zone_mesh: kein Modell genannt"
            return
        end if
        path = asset_path(model_path)
        model_index = model_files%index_of(path, texture_files)
        if (.not. model_files%valid(path)) then
            print '(3a)', "zone_mesh: ", model_path, ": lässt sich nicht laden"
            return
        end if
        source => model_files%loaded_model(model_index)
        if (.not. allocated(source%collision_points) .or. .not. allocated(source%collision_indices)) then
            print '(3a)', "zone_mesh: ", model_path, ": hat kein starres Netz (bewegtes Modell?)"
            return
        end if
        triangle_part = source%collision_parts()
        if (size(triangle_part) == 0) then
            ! Ohne vollständige Teilbereiche gilt das ganze Netz als ein Teil.
            print '(3a)', "zone_mesh: ", model_path, ": Teile unbekannt, das ganze Netz gilt als ein Teil"
            deallocate (triangle_part)
            allocate (triangle_part(size(source%collision_indices) / 3))
            triangle_part = 1
        end if
        call build_convex_set(source%collision_points, source%collision_indices, triangle_part, &
                              compose([x, y, z], [turn_x, turn_y, turn_z], [scale_x, scale_y, scale_z]), mesh, problem)
        if (len(problem) > 0) then
            print '(4a)', "zone_mesh: ", model_path, ": ", problem
            return
        end if
        if (size(mesh%flat) > 0) print '(4a)', "zone_mesh: ", model_path, ": ohne Rauminhalt, entfallen: Teil ", &
            numbers(mesh%flat)
        if (size(mesh%concave) > 0) print '(4a)', "zone_mesh: ", model_path, &
            ": nicht konvex (gilt als Raum hinter seinen stützenden Flächen): Teil ", numbers(mesh%concave)
        zone = int(zone_world%add_mesh(mesh, [x, y, z]), c_int)
        if (zone < 0) print '(a, i0, a)', "zone_mesh: kein Platz mehr für Zonen (höchstens ", MAX_ZONES, ")"
    end function api_zone_mesh

    ! Die ersten Nummern einer Liste, durch Komma getrennt; mehr als acht als Zahl der übrigen.
    function numbers(list) result(text)
        integer, intent(in) :: list(:)
        character(len=:), allocatable :: text

        character(len=12) :: buffer
        integer :: k

        text = ""
        do k = 1, min(size(list), 8)
            write (buffer, '(i0)') list(k)
            if (k > 1) text = text // ", "
            text = text // trim(buffer)
        end do
        if (size(list) > 8) then
            write (buffer, '(i0)') size(list) - 8
            text = text // " und " // trim(buffer) // " weitere"
        end if
    end function numbers

    subroutine api_remove_zone(zone)
        integer(c_int), intent(in) :: zone

        call area_world%drop(int(zone))
        call zone_world%remove(int(zone))
    end subroutine api_remove_zone

    ! Umgebung je Bereich (area_environment.f90). Sichtweite wie set_fog: 3 / Sichtweite ist die Dichte.
    function api_zone_set_environment(zone, fields, ambient_r, ambient_g, ambient_b, sun_r, sun_g, sun_b, fog_distance, &
                                      fog_start, fog_end, fog_r, fog_g, fog_b, blend) result(ok)
        integer(c_int), intent(in) :: zone, fields
        real(c_float), intent(in) :: ambient_r, ambient_g, ambient_b, sun_r, sun_g, sun_b, fog_distance, fog_start, &
                                     fog_end, fog_r, fog_g, fog_b, blend
        logical(c_bool) :: ok

        real(c_float) :: all_values(13), density, start, finish

        ok = .false._c_bool
        all_values = [ambient_r, ambient_g, ambient_b, sun_r, sun_g, sun_b, fog_distance, fog_start, fog_end, &
                      fog_r, fog_g, fog_b, blend]
        if (.not. all(ieee_is_finite(all_values))) return
        if (any(all_values < 0.0_c_float)) return
        if (fields < 0 .or. fields > AREA_FIELDS) return
        density = 0.0_c_float
        if (fog_distance > 0.0_c_float) density = 3.0_c_float / fog_distance
        ! Wie set_fog_range: Ende nicht hinter dem Anfang schaltet den linearen Nebel ab.
        start = fog_start
        finish = fog_end
        if (finish <= start) then
            start = 0.0_c_float
            finish = 0.0_c_float
        end if
        ok = logical(area_world%put(zone_world, int(zone), int(fields), [ambient_r, ambient_g, ambient_b], &
                                    [sun_r, sun_g, sun_b], density, start, finish, [fog_r, fog_g, fog_b], blend), c_bool)
    end function api_zone_set_environment

    subroutine api_zone_clear_environment(zone)
        integer(c_int), intent(in) :: zone

        call area_world%drop(int(zone))
    end subroutine api_zone_clear_environment

    function api_zone_environment_at(x, y, z) result(address)
        real(c_float), intent(in) :: x, y, z
        type(c_ptr) :: address

        real(c_float), target, save :: found(5) = 0.0_c_float
        integer :: area
        real(c_float) :: weight

        call area_world%refresh(zone_world)
        call area_world%locate(zone_world, [x, y, z], AREA_CAMERA, area, weight)
        found(1) = -1.0_c_float
        if (area > 0) found(1) = real(area_world%zone(area), c_float)
        found(2) = weight
        found(3) = real(area_world%count, c_float)
        call area_world%locate(zone_world, [x, y, z], AREA_ENTITY_FIELDS, area, weight)
        found(4) = -1.0_c_float
        if (area > 0) found(4) = real(area_world%zone(area), c_float)
        found(5) = weight
        address = c_loc(found)
    end function api_zone_environment_at

    subroutine api_zone_set_position(zone, x, y, z)
        integer(c_int), intent(in) :: zone
        real(c_float), intent(in) :: x, y, z

        call zone_world%move(int(zone), [x, y, z])
    end subroutine api_zone_set_position

    function api_zone_contains(zone, x, y, z) result(inside)
        integer(c_int), intent(in) :: zone
        real(c_float), intent(in) :: x, y, z
        logical(c_bool) :: inside

        inside = logical(zone_world%contains(int(zone), [x, y, z]), c_bool)
    end function api_zone_contains

    ! Sucht die Zonen, in denen der Punkt liegt; ihre Nummern stehen danach in der Liste von api_zone_list.
    function api_zones_at(x, y, z) result(count)
        real(c_float), intent(in) :: x, y, z
        integer(c_int) :: count

        integer :: list(size(zone_found)), found
        logical :: cut

        call zone_world%find([x, y, z], list, found, cut)
        if (cut) call limit_miss("Skript-Zonenliste", 1, size(zone_found))
        zone_found = int(list, c_int)
        count = int(found, c_int)
    end function api_zones_at

    function api_zone_list() result(address)
        type(c_ptr) :: address

        address = c_loc(zone_found)
    end function api_zone_list

    ! Beobachtet die Entity (oder nicht mehr): Betritt oder verlässt ihr Ursprung eine Zone, gibt es eine Meldung.
    subroutine api_zone_watch(entity_handle, on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on

        if (.not. on) then
            call zone_world%unwatch(int(entity_handle))
        else if (scene_entities%resolve(int(entity_handle)) >= 0) then
            ! watch zählt die Ablehnung; die gemeinsame Diagnose meldet sie einmal am Schrittende.
            if (zone_world%watch(int(entity_handle))) return
        end if
    end subroutine api_zone_watch

    function api_zone_event_count() result(count)
        integer(c_int) :: count

        count = int(zone_world%event_count, c_int)
    end function api_zone_event_count

    function api_zone_events() result(address)
        type(c_ptr) :: address

        address = c_loc(zone_world%events)
    end function api_zone_events

    ! Ein Schritt: wer wo liegt, und was sich seit dem vorigen Schritt geändert hat. Entities, die es nicht mehr
    ! gibt, fallen aus der Beobachtung.
    subroutine update_zones()
        real(c_float), allocatable :: points(:, :)
        integer :: w, entity

        if (zone_world%watched_count == 0) then
            zone_world%event_count = 0
            return
        end if
        w = 1
        do while (w <= zone_world%watched_count)
            if (scene_entities%resolve(zone_world%watched(w)) < 0) then
                call zone_world%unwatch(zone_world%watched(w))
            else
                w = w + 1
            end if
        end do
        allocate (points(3, zone_world%watched_count))
        do w = 1, zone_world%watched_count
            entity = scene_entities%resolve(zone_world%watched(w))
            points(:, w) = scene_entities%position_of(entity)
        end do
        call zone_world%update(points)
    end subroutine update_zones

    ! Ein Schritt in der Pause eines Spiels: Niemand wird neu eingeordnet, es gibt keine Ereignisse. Wer drinnen lag,
    ! bleibt drinnen; was sich in der Pause geändert hat (ein Skript versetzt die Figur), meldet der erste Schritt
    ! danach genau einmal.
    subroutine hold_zones()
        zone_world%event_count = 0
    end subroutine hold_zones

end module api_zones
