! Skript-API: indirektes Licht an Messpunkten, vorberechnet aus einer Datei oder zur Laufzeit gerechnet.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_light
    use, intrinsic :: iso_fortran_env, only: int64
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_PROBES
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_ptr
    use :: light_field, only: MAX_RELIGHT_LAMPS
    use :: engine_light, only: dynamic_lamps, dynamic_lamp_limit, light_set_depth
    use :: light_probes, only: write_probes, probe_points_fit, depth_mean_value, depth_spread_value, ring_slot
    use :: probe_depth, only: depth_texel
    use :: engine_light, only: light_add_entity, light_prepare_voxels, light_set_window, open_sky_light
    use :: engine_world, only: dynamic_light, light_buried, light_card, light_grid, lightmaps_on, relight_budget, scene_entities
    use :: entity_lights, only: entity_light_of, entity_light_set
    use :: light_cells, only: light_set_stage, light_stage_of, light_set_layers, light_layers_of
    use :: engine_world, only: light_count, light_used
    use :: entities, only: MAX_STAGES
    use :: engine_point_shadows, only: point_shadows_set, point_shadows_stats
    use :: lightmap_swaps, only: clear_lightmap_swaps, load_lightmap_swaps, lightmap_list_name
    use :: engine_world, only: shared_text
    use :: project, only: asset_path
    implicit none
    private

    public :: api_light_window, api_use_baked_lightmaps, api_baked_lightmaps
    public :: api_set_light_probes, api_light_grid, api_set_dynamic_light, api_light_add, api_set_lightmaps
    public :: api_light_of, api_set_entity_light
    public :: api_set_light_visibility
    public :: api_light_probe, api_measure_light_depth, api_light_depth_pending, api_light_probe_depth, api_write_light_probes

    public :: api_set_dynamic_light_lamps
    public :: api_light_set_stage, api_light_stage
    public :: api_light_set_layers, api_light_layers, api_set_entity_light_layers, api_entity_light_layers
    public :: api_set_point_shadows, api_point_shadows_info

contains

    ! Lichtebenen des Lichts light (ab 0) als Maske; falsch ohne Licht.
    function api_light_set_layers(light, mask) result(ok)
        integer(c_int), intent(in) :: light, mask
        logical(c_bool) :: ok

        ok = .false.
        if (light < 0 .or. light >= light_count) return
        if (.not. light_used(light + 1)) return
        call light_set_layers(int(light) + 1, int(mask))
        ok = .true.
    end function api_light_set_layers

    ! Lichtebenen des Lichts als Maske; -1 ohne Licht.
    function api_light_layers(light) result(mask)
        integer(c_int), intent(in) :: light
        integer(c_int) :: mask

        mask = -1
        if (light < 0 .or. light >= light_count) return
        if (.not. light_used(light + 1)) return
        mask = int(light_layers_of(int(light) + 1), c_int)
    end function api_light_layers

    ! Lichtebenen der Entity (Kennung) als Maske; falsch ohne lebende Entity.
    function api_set_entity_light_layers(entity_handle, mask) result(ok)
        integer(c_int), intent(in) :: entity_handle, mask
        logical(c_bool) :: ok

        integer :: entity

        ok = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        if (.not. scene_entities%is_alive(entity)) return
        call scene_entities%set_light_layers(entity, int(mask))
        ok = .true.
    end function api_set_entity_light_layers

    ! Lichtebenen der Entity (Kennung) als Maske; -1 ohne lebende Entity.
    function api_entity_light_layers(entity_handle) result(mask)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: mask

        mask = int(scene_entities%light_layers_of(scene_entities%resolve(int(entity_handle))), c_int)
    end function api_entity_light_layers

    ! Stellt das Punktlicht, den Strahler oder die Röhre light (ab 0) auf die Bühne stage (0 die Welt, 1..15).
    ! Ein Licht auf einer Bühne leuchtet nur in den Ansichten dieser Bühne; die Welt lässt es ganz aus (Bild,
    ! Schattenfelder, Punktlichtschatten, Laufzeitlicht, Vorberechnen, Flares). Falsch ohne Licht oder Bühne.
    function api_light_set_stage(light, stage) result(ok)
        integer(c_int), intent(in) :: light, stage
        logical(c_bool) :: ok

        ok = .false.
        if (light < 0 .or. light >= light_count) return
        if (.not. light_used(light + 1)) return
        if (stage < 0 .or. stage > MAX_STAGES) return
        call light_set_stage(int(light) + 1, int(stage))
        ok = .true.
    end function api_light_set_stage

    ! Bühne des Lichts (0 die Welt); -1, wenn es das Licht nicht gibt.
    function api_light_stage(light) result(stage)
        integer(c_int), intent(in) :: light
        integer(c_int) :: stage

        stage = -1
        if (light < 0 .or. light >= light_count) return
        if (.not. light_used(light + 1)) return
        stage = int(light_stage_of(int(light) + 1), c_int)
    end function api_light_stage

    ! Plätze und Feldgröße der Punktlichtschatten (engine_point_shadows); falsch, wenn die Angabe nicht gilt.
    function api_set_point_shadows(count, size) result(ok)
        integer(c_int), intent(in) :: count, size
        logical(c_bool) :: ok

        ok = logical(point_shadows_set(int(count), int(size)), c_bool)
    end function api_set_point_shadows

    ! Ein Wert des Stands (Plätze, Feldgröße, Lichter mit Schatten, Fehlzähler); sonst 0.
    function api_point_shadows_info(field) result(value)
        integer(c_int), intent(in) :: field
        integer(c_int) :: value

        integer :: wanted, size, active
        integer(int64) :: missed

        call point_shadows_stats(wanted, size, active, missed)
        select case (field)
        case (0); value = int(wanted, c_int)
        case (1); value = int(size, c_int)
        case (2); value = int(active, c_int)
        case (3); value = int(min(missed, int(huge(value), int64)), c_int)
        case default; value = 0
        end select
    end function api_point_shadows_info

    subroutine api_set_dynamic_light_lamps(on, limit)
        logical(c_bool), intent(in) :: on
        integer(c_int), intent(in) :: limit

        dynamic_lamps = logical(on)
        dynamic_lamp_limit = min(MAX_RELIGHT_LAMPS, max(1, int(limit)))
    end subroutine api_set_dynamic_light_lamps

    ! Lichtkarten der Modelle an oder aus.
    subroutine api_set_lightmaps(on)
        logical(c_bool), intent(in) :: on

        lightmaps_on = logical(on)
    end subroutine api_set_lightmaps

    ! Lädt die Liste vorberechneter Lichtkarten (lightmap_swaps.f90); der Modell-Cache fragt sie beim Bau jedes Teils
    ! mit einer Lichtkarte. Die Liste heißt lightmaps.lightmaps (Pfad wie jedes Asset: Spiel vor Engine); ein Pfad auf
    ! .txt ist ein Fehler mit dem Hinweis zum Umbenennen. Liefert die Zahl der Einträge, -1 bei einer nicht lesbaren
    ! Liste; ein leerer Pfad leert sie.
    function api_use_baked_lightmaps(path) result(count)
        character(len=*), intent(in) :: path
        integer(c_int) :: count

        character(len=:), allocatable :: error, file
        integer :: entries, used

        count = 0
        if (len_trim(path) == 0) then
            call clear_lightmap_swaps()
            return
        end if
        used = len_trim(path)
        if (used > 4) then
            if (path(used - 3:used) == ".txt") then
                print '(3a)', "Vorberechnete Lichtkarten (", path, &
                    "): Listen heißen *.lightmaps (umbenennen)"
                count = -1
                return
            end if
        end if
        file = asset_path(path)
        call load_lightmap_swaps(file, entries, error, path)
        count = int(entries, c_int)
        if (len(error) > 0) then
            print '(4a)', "Vorberechnete Lichtkarten (", path, "): ", error
            count = -1
        end if
    end function api_use_baked_lightmaps

    ! Pfad der Liste, die use_baked_lightmaps zuletzt geladen hat, wie dort genannt; leer ohne Liste. Damit stellt
    ! das Aufstellen einer Szene mit der Komponente lightmaps danach den vorigen Stand wieder her.
    function api_baked_lightmaps() result(address)
        type(c_ptr) :: address
        address = shared_text(lightmap_list_name())
    end function api_baked_lightmaps

    function api_set_light_probes(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        logical :: exists

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        ok = .false.
        if (len_trim(path) == 0) then
            call light_grid%unload()
            call light_prepare_voxels()
            return
        end if
        ! Eine Szene ohne vorberechnetes Licht ist der Normalfall und keine Meldung wert.
        inquire (file=asset_path(path), exist=exists)
        if (.not. exists) return
        call light_grid%load(asset_path(path), error)
        ok = len(error) == 0
        if (ok) then
            call light_prepare_voxels()
            allocate (character(len=len(path) + 256) :: load_line)
            write (load_line, '(3a, i0, a, i0, a, i0, a)') "Messpunkte geladen: ", path, " (", light_grid%counts(1), " x ", &
                light_grid%counts(2), " x ", light_grid%counts(3), ")"
            call note_file_load(LOAD_NOTE_PROBES, load_line, asset_path(path), load_started)
        else
            print '(4a)', "Messpunkte nicht ladbar (", path, "): ", error
        end if
    end function api_set_light_probes

    function api_light_grid(low_x, low_y, low_z, high_x, high_y, high_z, spacing) result(ok)
        real(c_float), intent(in) :: low_x, low_y, low_z, high_x, high_y, high_z, spacing
        logical(c_bool) :: ok

        character(len=:), allocatable :: error
        real(c_float) :: low(3), high(3), step(3)
        integer :: counts(3)

        ok = .false.
        if (spacing <= 0.0_c_float) return
        low = min([low_x, low_y, low_z], [high_x, high_y, high_z])
        high = max([low_x, low_y, low_z], [high_x, high_y, high_z])
        ! Vor dem Runden prüfen: Ein riesiger Rahmen mit feinem Abstand (1000 m bei 1 m) ergäbe
        ! 1001³ Messpunkte und 72 GB. Die Grenze steht in light_probes (probe_points_fit), damit jeder Weg sie trifft.
        if (any((high - low) / spacing > 4095.0_c_float)) then
            print '(a)', "light_grid: zu viele Messpunkte je Achse (Grenze 4096)"
            return
        end if
        counts = max(2, nint((high - low) / spacing) + 1)
        if (.not. probe_points_fit(counts)) then
            print '(a, i0, a, i0, a, i0, a)', "light_grid: zu viele Messpunkte (", counts(1), " × ", counts(2), " × ", &
                counts(3), ")"
            return
        end if
        step = (high - low) / real(counts - 1, c_float)
        call light_grid%create(counts, low, step, open_sky_light(), error)
        ok = len(error) == 0
        if (ok) then
            call light_prepare_voxels()
        else
            print '(2a)', "light_grid: ", error
        end if
    end function api_light_grid

    ! Messpunkte als Fenster um die Kamera, das mit ihr rückt (siehe light_set_window).
    function api_light_window(half_x, half_z, low_y, high_y, spacing) result(ok)
        real(c_float), intent(in) :: half_x, half_z, low_y, high_y, spacing
        logical(c_bool) :: ok

        ok = light_set_window(half_x, half_z, low_y, high_y, spacing)
    end function api_light_window

    ! Das Licht eines Messpunkts (Nummern ab 0, Richtung 0 bis 5: +x -x +y -y +z -z), wie es gerechnet vorliegt, für
    ! Prüfungen und Messungen ohne Bild. Rechnet die Karte, holt das ihren Stand zurück, also nicht je Bild rufen.
    ! Außerhalb des Gitters null. Gültig bis zum nächsten Aufruf.
    function api_light_probe(x, y, z, face) result(address)
        integer(c_int), intent(in) :: x, y, z, face
        type(c_ptr) :: address

        real(c_float), target, save :: color(3) = 0.0_c_float
        integer :: at(3)

        address = c_loc(color)
        color = 0.0_c_float
        if (.not. light_grid%loaded) return
        at = [int(x), int(y), int(z)] + 1
        if (any(at < 1) .or. any(at > light_grid%counts) .or. face < 0 .or. face > 5) return
        if (light_card%prepared) call light_card%fetch(light_grid, light_buried)
        color = light_grid%values(:, face + 1, at(1), at(2), at(3))
    end function api_light_probe

    ! Tiefenfeld zur Laufzeit schalten (Voxelstrahlen auf der CPU, budget Messpunkte je Bild; 0 lässt die Zahl).
    subroutine api_measure_light_depth(budget)
        integer(c_int), intent(in) :: budget

        call light_set_depth(budget /= 0, int(budget))
    end subroutine api_measure_light_depth

    ! Das Tiefenfeld wirkt im Bild: Atlas in einer eigenen Textur und die Fassung *_field von mesh.frag. Ohne Feld
    ! (weder Datei noch laufendes Gitter) bleibt alles unberührt.
    subroutine api_set_light_visibility(on)
        logical(c_bool), intent(in) :: on

        light_grid%field_wanted = logical(on)
    end subroutine api_set_light_visibility

    ! Wie viele Messpunkte noch auf ihr Tiefenfeld warten.
    function api_light_depth_pending() result(left)
        integer(c_int) :: left

        left = int(light_grid%depth_left, c_int)
    end function api_light_depth_pending

    ! Das Tiefenfeld eines Messpunkts im Texel der Richtung (dx, dy, dz): Mittel, Mittel des Quadrats, steckt (0 oder
    ! 1), vorhanden (0 oder 1). Für Prüfungen. Gültig bis zum nächsten Aufruf.
    function api_light_probe_depth(x, y, z, dx, dy, dz) result(address)
        integer(c_int), intent(in) :: x, y, z
        real(c_float), intent(in) :: dx, dy, dz
        type(c_ptr) :: address

        real(c_float), target, save :: result_values(4) = 0.0_c_float
        integer :: at(3), slot(3), texel

        address = c_loc(result_values)
        result_values = 0.0_c_float
        if (.not. allocated(light_grid%depth)) return
        at = [int(x), int(y), int(z)] + 1
        if (any(at < 1) .or. any(at > light_grid%counts)) return
        ! Die Nummern sind Plätze im Fenster; das Feld liegt im Ring.
        slot = ring_slot(light_grid, at)
        texel = depth_texel([dx, dy, dz])
        result_values(1) = depth_mean_value(light_grid%depth(1, texel, slot(1), slot(2), slot(3)), light_grid%depth_limit)
        result_values(2) = depth_spread_value(light_grid%depth(2, texel, slot(1), slot(2), slot(3)), light_grid%depth_limit)**2
        result_values(3) = merge(1.0_c_float, 0.0_c_float, light_grid%stuck(slot(1), slot(2), slot(3)))
        result_values(4) = 1.0_c_float
    end function api_light_probe_depth

    ! Schreibt die Messpunkte, wie sie gerade gelten, als .probes-Datei; mit optionalem Tiefenblock.
    ! Ein noch nicht fertig gerechnetes Feld wird nicht geschrieben (Rückgabe falsch, Meldung). Für Prüfungen und
    ! Vergleiche. Rechnet die Karte, holt das ihren Stand zurück, also nicht je Bild.
    function api_write_light_probes(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok

        character(len=:), allocatable :: error

        ok = .false.
        if (.not. light_grid%loaded) return
        if (dynamic_light .and. light_grid%field_wanted .and. .not. allocated(light_grid%depth)) then
            print '(a)', "write_light_probes: Das angeforderte Tiefenfeld fehlt."
            return
        end if
        if (light_card%prepared) call light_card%fetch(light_grid, light_buried)
        if (allocated(light_grid%depth)) then
            ! Ein unfertiges Feld trägt bei den offenen Messpunkten nur die Grenze, wäre aber in der Datei nicht als
            ! unfertig zu erkennen: Nach dem Laden gilt sie als fertig (depth_baked). Darum wird sie abgelehnt
            ! und der Aufrufer erfährt es am Rückgabewert und an der Meldung.
            if (light_grid%depth_left > 0) then
                print '(a,a,a,i0,a)', "write_light_probes: ", path, ": Tiefenfeld unfertig, offen ", light_grid%depth_left, "."
                return
            end if
            call write_probes(path, light_grid%values, light_grid%origin, light_grid%spacing, error, light_grid%depth, &
                              light_grid%stuck, light_grid%depth_limit, light_grid%ring_offset)
        else
            call write_probes(path, light_grid%values, light_grid%origin, light_grid%spacing, error)
        end if
        ok = len(error) == 0
        if (.not. ok) print '(4a)', "write_light_probes: ", path, ": ", error
    end function api_write_light_probes

    subroutine api_set_dynamic_light(on, probes_per_frame)
        logical(c_bool), intent(in) :: on
        integer(c_int), intent(in) :: probes_per_frame

        if (.not. on) call light_grid%restore_baked_depth()
        dynamic_light = logical(on)
        if (probes_per_frame > 0) relight_budget = int(probes_per_frame)
    end subroutine api_set_dynamic_light

    ! Die Nummer des Lichts, das die Szene aus der Komponente light an dieser Entity angelegt hat; -1, wenn keines.
    function api_light_of(entity_handle) result(light)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: light

        light = int(entity_light_of(int(entity_handle)), c_int)
    end function api_light_of

    ! Für das Aufstellen der Szene: Dieses Licht gehört zu dieser Entity. Eine unbekannte Entity oder ein nicht
    ! vergebenes Licht bleiben ohne Wirkung.
    subroutine api_set_entity_light(entity_handle, light)
        integer(c_int), intent(in) :: entity_handle, light

        call entity_light_set(int(entity_handle), int(light))
    end subroutine api_set_entity_light

    subroutine api_light_add(entity_handle)
        integer(c_int), intent(in) :: entity_handle

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) call light_add_entity(entity)
    end subroutine api_light_add

end module api_light
