! Indirektes Licht vorberechnen (Option --bake-light des Hauptprogramms): rechnet alle Messpunkte des Gitters, das die
! Szene eingerichtet hat, mit Strahlen gegen die Dreiecke der festen Geometrie (Rechenkerne ray_scene und light_bake)
! und schreibt sie als .probes-Datei. Fest ist, was auch in den Voxeln des Laufzeit-Lichts steht (light_static,
! eingetragen mit light_add_entity). Sonne, Himmel und Lampen sind die, die die Engine gerade zeigt. Für die Farbe an
! der getroffenen Stelle liest der Vorberechner jedes Modell ein zweites Mal aus seiner Datei (die Texturkoordinaten und
! die Bilder liegen sonst nur auf der Grafikkarte) und hält die Bilder verkleinert im Hauptspeicher. Geht das für ein
! Modell nicht, zählt es mit einer mittleren Farbe je Materialteil wie in den Voxeln. Lichtkarten (Option
! --bake-lightmaps): Für jedes Bild, das ein Materialteil als Lichtkarte nennt, rechnet engine_bake_lightmaps das Licht
! an den Stellen seiner Bildpunkte neu und schreibt es als PNG-Datei, dazu eine Liste (lightmap_swaps.f90), mit der ein
! Skript die neuen Karten anstelle der alten laden lässt.
module engine_bake
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t, c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use :: sdl3_filesystem, only: sdl_create_directory
    use :: engine_light, only: current_sky
    use :: engine_world, only: light_color, light_cone, light_direction, light_grid, light_on, light_position, light_range, &
        light_static, light_used, model_files, scene_entities, texture_files
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use :: images, only: CHANNELS, decode_bytes, decode_file, decoded_image, write_png
    use :: light_bake, only: bake_cube_row, bake_image, bake_probes, bake_surface, bake_texels, bake_world, fill_buried
    use :: lightmap_raster, only: soften, spread_borders, texel_spots, to_srgb_byte
    use :: lightmap_swaps, only: lightmap_swap, write_lightmap_swaps
    use :: light_cells, only: MAX_LIGHTS, light_flags, light_tube_ends, light_stage_of
    use :: light_probes, only: probe_field_fits, field_problem, write_probes, depth_mean_byte, depth_spread_byte
    use :: meshes, only: FLOATS_PER_VERTEX
    use :: model_reader, only: load_model_file
    use :: model_source, only: source_model
    use :: parallel, only: thread_count
    use :: probe_depth, only: DEPTH_TEXELS, DEPTH_VALUES, depth_reach
    use :: ray_scene, only: traced_scene
    use :: engine_reflection_probes, only: probe_count, probe_list
    use :: reflection_probes, only: bake_record, probe_seed, write_cube, write_text_file
    implicit none
    private

    public :: engine_bake_light, engine_bake_lightmaps, engine_bake_reflections

    ! So viele Messpunkte nimmt sich ein Thread auf einmal: Sie kosten sehr verschieden viel (einer im Freien ist
    ! schnell fertig, einer in einem Raum folgt jedem Pfad über alle Abschnitte).
    integer, parameter :: PROBES_PER_TURN = 8
    ! Längste Seite eines Bilds im Hauptspeicher: Größere werden in ganzen Schritten verkleinert (zurückgeworfenes
    ! Licht braucht keine feinen Muster, und ausgestanzte Flächen behalten ihre Umrisse).
    integer, parameter :: IMAGE_SIDE = 256
    ! So viele Bildpunkte einer Lichtkarte nimmt sich ein Thread auf einmal.
    integer, parameter :: SPOTS_PER_TURN = 64
    ! So viele Reihen weit wächst der Rand jeder Insel einer Lichtkarte nach außen.
    integer, parameter :: BORDER_ROUNDS = 4
    ! Der größte Faktor einer vorberechneten Lichtkarte: Helleres wird abgeschnitten.
    real(c_float), parameter :: BRIGHTEST = 64.0_c_float

    ! Was der Vorberechner von einem Modell aus dessen Datei braucht: Texturkoordinaten je Eckpunkt und je Teil die
    ! Nummer seines Bilds (0: keines). usable: Die Datei ließ sich lesen und passt zum geladenen Modell.
    type :: model_extra
        logical :: tried = .false.
        logical :: usable = .false.
        real(c_float), allocatable :: uvs(:, :)
        integer, allocatable :: image(:)
        ! Für Lichtkarten: Normalen und zweite Texturkoordinaten je Eckpunkt (nur bei Modellen, die welche haben) und
        ! je Teil die Nummer seiner Lichtkarte in der Liste der Karten (0: keine).
        real(c_float), allocatable :: normals(:, :), second_uv(:, :)
        integer, allocatable :: map(:)
        integer(c_int32_t), allocatable :: indices(:)
        integer, allocatable :: first(:), counts(:)
        ! Ob schon eine Entity mit diesem Modell ihre Flächen in die Karten eingetragen hat.
        logical :: mapped = .false.
    end type model_extra

    ! Eine Lichtkarte, die neu gerechnet wird: ihr Name, wie der Lader ihn führt, ihre Größe in der Datei und die
    ! Stellen ihrer Bildpunkte auf den Flächen.
    type :: lightmap_target
        character(len=:), allocatable :: key
        character(len=:), allocatable :: filename
        integer :: width = 0, height = 0
        logical, allocatable :: claimed(:, :)
        type(texel_spots) :: spots
    end type lightmap_target

    type :: image_name
        character(len=:), allocatable :: text
    end type image_name

contains

    ! Rechnet das Gitter mit paths Pfaden je Messpunkt und schreibt es nach path. Falsch, wenn es kein Gitter oder
    ! keine feste Geometrie gibt oder die Datei sich nicht schreiben lässt; die Ursache steht dann im Terminal.
    ! FPRB4 ergänzt bei angeforderter Sichtbarkeit Tiefenbytes und „steckt“. Die Lichtwerte bleiben gleich.
    function engine_bake_light(path, paths) result(ok)
        character(len=*), intent(in) :: path
        integer, intent(in) :: paths
        logical :: with_depth
        logical :: ok

        type(traced_scene) :: scene
        type(bake_world) :: world
        real(c_float), allocatable :: light(:, :, :), grid(:, :, :, :, :), depth(:, :, :)
        integer(c_int8_t), allocatable :: depth_bytes(:, :, :)
        logical, allocatable :: buried(:)
        integer, allocatable :: list(:)
        character(len=:), allocatable :: error
        integer(int64) :: start, built, finish, rate
        type(model_extra), allocatable :: extras(:)
        type(lightmap_target), allocatable :: maps(:)
        integer :: total, turns, turn, first, last, i, plain

        ok = .false.
        if (.not. light_grid%loaded) then
            print '(a)', "Licht vorberechnen: Die Szene hat kein Gitter von Messpunkten (ein Objekt mit der Eigenschaft probes)."
            return
        end if
        with_depth = light_grid%field_wanted
        if (with_depth .and. .not. probe_field_fits(light_grid%counts)) then
            print '(a)', field_problem(light_grid%counts)
            return
        end if
        call system_clock(start, rate)
        call gather(scene, world, plain, extras, maps, .false.)
        if (scene%count == 0) then
            print '(a)', "Licht vorberechnen: Es steht keine feste Geometrie in der Szene (light-add)."
            return
        end if
        call scene%build()
        world%sky = current_sky()
        call gather_lamps(world)
        call system_clock(built)

        total = product(light_grid%counts)
        allocate (list(total), light(3, 6, total), buried(total))
        if (with_depth) allocate (depth(DEPTH_VALUES, DEPTH_TEXELS, total))
        if (with_depth) allocate (depth_bytes(DEPTH_VALUES, DEPTH_TEXELS, total))
        list = [(i, i=1, total)]
        turns = (total + PROBES_PER_TURN - 1) / PROBES_PER_TURN
        ! Jeder Messpunkt für sich und jeder Abschnitt in seinen eigenen Bereich: Das Ergebnis hängt nicht von der
        ! Zahl der Threads ab.
        !$omp parallel do schedule(dynamic) private(first, last) num_threads(thread_count()) if (thread_count() > 1)
        do turn = 1, turns
            first = (turn - 1) * PROBES_PER_TURN + 1
            last = min(turn * PROBES_PER_TURN, total)
            if (with_depth) then
                call bake_probes(scene, world, light_grid%origin, light_grid%spacing, light_grid%counts, list(first:last), &
                                 paths, light(:, :, first:last), buried(first:last), depth(:, :, first:last))
            else
                call bake_probes(scene, world, light_grid%origin, light_grid%spacing, light_grid%counts, list(first:last), &
                                 paths, light(:, :, first:last), buried(first:last))
            end if
        end do
        grid = reshape(light, [3, 6, light_grid%counts(1), light_grid%counts(2), light_grid%counts(3)])
        call fill_buried(grid, reshape(buried, light_grid%counts))
        call system_clock(finish)

        if (with_depth) then
            depth_bytes(1, :, :) = depth_mean_byte(depth(1, :, :), depth_reach(light_grid%spacing))
            depth_bytes(2, :, :) = depth_spread_byte(depth(2, :, :), depth_reach(light_grid%spacing))
            call write_probes(path, grid, light_grid%origin, light_grid%spacing, error, &
                              reshape(depth_bytes, [DEPTH_VALUES, DEPTH_TEXELS, light_grid%counts(1), light_grid%counts(2), &
                                                    light_grid%counts(3)]), &
                              reshape(buried, light_grid%counts), depth_reach(light_grid%spacing))
        else
            call write_probes(path, grid, light_grid%origin, light_grid%spacing, error)
        end if
        if (len(error) > 0) then
            print '(4a)', "Licht vorberechnen: ", path, ": ", error
            return
        end if
        ok = .true.
        print '(a, i0, a, i0, a, i0, a, i0, a, i0, a, i0, a)', "Licht vorberechnet: ", light_grid%counts(1), " x ", &
            light_grid%counts(2), " x ", light_grid%counts(3), " Messpunkte, davon ", count(buried), " steckend; ", scene%count, &
            " Dreiecke, ", paths, " Pfade je Messpunkt"
        print '(a, i0, a, i0, a, i0, a, i0, a)', "Licht vorberechnet: ", world%lamps%count, " Lampen, ", size(world%images), &
            " Bilder, ", count(world%surfaces%cutoff > 0.0_c_float), " ausgestanzte Materialteile, ", plain, &
            " Materialteile nur mit mittlerer Farbe"
        print '(a, f0.2, a, f0.2, a, i0, 2a)', "Licht vorberechnet: Vorbereiten ", real(built - start) / real(rate), &
            " s, Strahlen ", real(finish - built) / real(rate), " s auf ", thread_count(), " Threads; geschrieben: ", path
    end function engine_bake_light

    ! Rechnet alle Lichtkarten neu, die Materialteile der festen Geometrie nennen, und schreibt sie als PNG-Dateien
    ! ins Verzeichnis directory (es muss bestehen), dazu die Liste lightmaps.lightmaps für use-baked-lightmaps. Je
    ! Bildpunkt paths Pfade; detail vervielfacht die Auflösung gegenüber der Karte der Datei. Die Karten enthalten,
    ! was der Szenen-Shader von einer Lichtkarte erwartet: Sonne mit Schatten, Himmel und alles zurückgeworfene
    ! Licht; das direkte Licht der Lampen nur mit lamp_direct (sonst rechnet es das Bild dazu, und es zählte
    ! doppelt). Falsch, wenn es nichts zu rechnen gibt oder sich nicht schreiben lässt.
    function engine_bake_lightmaps(directory, paths, detail, lamp_direct) result(ok)
        character(len=*), intent(in) :: directory
        integer, intent(in) :: paths, detail
        logical, intent(in) :: lamp_direct
        logical :: ok

        type(traced_scene) :: scene
        type(bake_world) :: world
        type(model_extra), allocatable :: extras(:)
        type(lightmap_target), allocatable :: maps(:)
        type(lightmap_swap), allocatable :: entries(:)
        real(c_float), allocatable :: direct(:, :), indirect(:, :), shown(:, :, :), bounced(:, :, :)
        logical, allocatable :: lost(:), valid(:, :)
        integer, allocatable :: numbers(:)
        integer(c_int8_t), allocatable :: bytes(:, :, :)
        character(len=:), allocatable :: error, file
        character(len=16) :: number
        real(c_float) :: scale
        integer(int64) :: start, built, finish, rate, spots, clipped
        integer :: plain, map, turns, turn, first, last, i, repeated, lost_count, width, height

        ok = .false.
        call system_clock(start, rate)
        call gather(scene, world, plain, extras, maps, .true.)
        if (scene%count == 0) then
            print '(a)', "Lichtkarten vorberechnen: Es steht keine Geometrie in der Szene."
            return
        end if
        call place_spots(extras, maps, max(detail, 1), repeated)
        if (size(maps) == 0 .or. sum(maps%spots%count) == 0) then
            print '(a)', "Lichtkarten vorberechnen: Kein Materialteil der Szene nennt eine Lichtkarte (extras lightmap) mit zweiten Texturkoordinaten."
            return
        end if
        call scene%build()
        world%sky = current_sky()
        call gather_lamps(world)
        call system_clock(built)

        allocate (entries(0))
        spots = 0
        clipped = 0
        lost_count = 0
        do map = 1, size(maps)
            associate (this => maps(map))
                if (this%spots%count == 0) cycle
                width = size(this%claimed, 1)
                height = size(this%claimed, 2)
                allocate (direct(3, this%spots%count), indirect(3, this%spots%count), lost(this%spots%count), numbers(this%spots%count))
                ! Die Nummer einer Stelle ist ihr Bildpunkt: Daraus folgen ihre Pfade, gleich wie verteilt wird.
                numbers = this%spots%pixel(1, :this%spots%count) + width * (this%spots%pixel(2, :this%spots%count) - 1)
                turns = (this%spots%count + SPOTS_PER_TURN - 1) / SPOTS_PER_TURN
                !$omp parallel do schedule(dynamic) private(first, last) num_threads(thread_count()) if (thread_count() > 1)
                do turn = 1, turns
                    first = (turn - 1) * SPOTS_PER_TURN + 1
                    last = min(turn * SPOTS_PER_TURN, this%spots%count)
                    call bake_texels(scene, world, this%spots%position(:, first:last), this%spots%normal(:, first:last), &
                                     numbers(first:last), paths, lamp_direct, direct(:, first:last), indirect(:, first:last), &
                                     lost(first:last))
                end do
                allocate (shown(3, width, height), bounced(3, width, height), valid(width, height))
                shown = 0.0_c_float
                bounced = 0.0_c_float
                valid = .false.
                do i = 1, this%spots%count
                    if (lost(i)) cycle
                    valid(this%spots%pixel(1, i), this%spots%pixel(2, i)) = .true.
                    shown(:, this%spots%pixel(1, i), this%spots%pixel(2, i)) = direct(:, i)
                    bounced(:, this%spots%pixel(1, i), this%spots%pixel(2, i)) = indirect(:, i)
                end do
                ! Nur das Zurückgeworfene rauscht; die Schatten der Sonne bleiben scharf.
                call soften(bounced, valid)
                shown = shown + bounced
                spots = spots + this%spots%count
                lost_count = lost_count + count(lost)
                scale = min(max(maxval(shown), 1.0e-3_c_float), BRIGHTEST)
                clipped = clipped + count(maxval(shown, dim=1) > scale)
                call spread_borders(shown, valid, BORDER_ROUNDS * max(detail, 1))
                allocate (bytes(CHANNELS, width, height))
                bytes(1:3, :, :) = to_srgb_byte(shown / scale)
                bytes(4, :, :) = -1_c_int8_t
                write (number, '(i0)') map
                file = directory // "/lightmap_" // trim(number) // ".png"
                if (allocated(this%filename)) file = directory//'/'//this%filename
                if (.not. write_png(file, bytes)) then
                    print '(3a)', "Lichtkarten vorberechnen: ", file, " lässt sich nicht schreiben (das Verzeichnis muss bestehen)."
                    return
                end if
                entries = [entries, lightmap_swap(this%key, file, scale)]
                deallocate (direct, indirect, lost, numbers, shown, bounced, valid, bytes)
            end associate
        end do
        call system_clock(finish)
        file = directory // "/lightmaps.lightmaps"
        call write_lightmap_swaps(file, entries, error)
        if (len(error) > 0) then
            print '(4a)', "Lichtkarten vorberechnen: ", file, ": ", error
            return
        end if
        ok = .true.
        print '(a, i0, a, i0, a, i0, a, i0, a, i0, a)', "Lichtkarten vorberechnet: ", size(entries), " Karten, ", spots, &
            " Bildpunkte auf Flächen, davon ", lost_count, " in anderer Geometrie; ", scene%count, " Dreiecke, ", paths, &
            " Pfade je Bildpunkt"
        print '(a, i0, a, i0, a, i0, a, l1)', "Lichtkarten vorberechnet: ", world%lamps%count, " Lampen, ", size(world%images), &
            " Bilder, ", plain, " Materialteile nur mit mittlerer Farbe; direktes Licht der Lampen in den Karten: ", lamp_direct
        if (repeated > 0) print '(a, i0, a)', "Lichtkarten vorberechnet: ", repeated, &
            " weitere Entities mit einem Modell, das schon eingetragen war (eine Karte gilt für alle Exemplare; gerechnet ist das erste)"
        if (clipped > 0) print '(a, i0, a, f0.1)', "Lichtkarten vorberechnet: ", clipped, " Bildpunkte heller als der größte Faktor ", &
            BRIGHTEST
        print '(a, f0.2, a, f0.2, a, i0, 2a)', "Lichtkarten vorberechnet: Vorbereiten ", real(built - start) / real(rate), &
            " s, Strahlen ", real(finish - built) / real(rate), " s auf ", thread_count(), " Threads; geschrieben: ", &
            directory // "/lightmaps.lightmaps"
    end function engine_bake_lightmaps

    ! Backt die Würfel aller Reflexionsproben der Tabelle in ihre Dateien: mit demselben Strahlkern und derselben Welt
    ! wie die Messpunkte, je Bildpunkt ein Strahl und paths Pfade an seinem Treffer. Falsch, wenn es keine Probe gibt
    ! oder sich eine Datei nicht schreiben lässt. Unabhängig von der Zahl der Threads: Jede Zeile schreibt in ihren
    ! Bereich, und alle Richtungen folgen aus Probe, Zeile und Pfad. Das Muster der Pfade hängt am Namen der Würfeldatei
    ! (probe_seed), nicht an der Stelle in der Tabelle. Danach je Ordner <szene>.reflections/ die Backangaben baked.txt
    ! (write_bake_records).
    function engine_bake_reflections(paths) result(ok)
        integer, intent(in) :: paths
        logical :: ok

        type(traced_scene) :: scene
        type(bake_world) :: world
        type(model_extra), allocatable :: extras(:)
        type(lightmap_target), allocatable :: maps(:)
        real(c_float), allocatable :: faces(:, :, :, :)
        type :: cube_target
            character(len=:), allocatable :: path
        end type cube_target
        type(cube_target) :: targets(size(probe_list))
        character(len=:), allocatable :: error, folder
        integer(int64) :: start, built, finish, rate
        integer :: plain, k, edge, turn, face, line, seed

        ok = .false.
        if (probe_count == 0) then
            print '(a)', "Reflexionsproben backen: Es sind keine Proben gesetzt (Komponente reflection-probe in der Szene " // &
                "oder reflection-probes-begin/add/commit)."
            return
        end if
        call system_clock(start, rate)
        ! Erst alle Zielordner anlegen, damit ein blockierter Ordner keine Würfel ohne Backangaben hinterlässt.
        do k = 1, probe_count
            targets(k)%path = probe_list(k)%cube
            folder = folder_of(targets(k)%path)
            if (len(folder) == 0) cycle
            if (.not. sdl_create_directory(folder // c_null_char)) then
                print '(2a)', "Backordner nicht anlegbar: ", folder
                return
            end if
        end do
        call gather(scene, world, plain, extras, maps, .true.)
        call scene%build()
        world%sky = current_sky()
        call gather_lamps(world)
        call system_clock(built)
        do k = 1, probe_count
            edge = probe_list(k)%edge
            seed = probe_seed(probe_list(k)%cube)
            allocate (faces(3, edge, edge, 6))
            !$omp parallel do schedule(dynamic) private(face, line) num_threads(thread_count()) if (thread_count() > 1)
            do turn = 1, 6 * edge
                face = (turn - 1) / edge + 1
                line = turn - (face - 1) * edge
                call bake_cube_row(scene, world, probe_list(k)%center, seed, paths, edge, face, line, &
                                   faces(:, :, line, face))
            end do
            call write_cube(targets(k)%path, faces, error)
            deallocate (faces)
            if (len(error) > 0) then
                print '(4a)', "Reflexionsproben backen: ", probe_list(k)%cube, ": ", error
                return
            end if
        end do
        call write_bake_records(paths, error)
        if (len(error) > 0) then
            print '(2a)', "Reflexionsproben backen: ", error
            return
        end if
        call system_clock(finish)
        ok = .true.
        print '(a, i0, a, i0, a, i0, a, i0, a, i0, a)', "Reflexionsproben gebacken: ", probe_count, " Proben, ", scene%count, &
            " Dreiecke, ", world%lamps%count, " Lampen, ", paths, " Pfade je Treffer, ", plain, &
            " Materialteile nur mit mittlerer Farbe"
        print '(a, f0.2, a, f0.2, a, i0, a)', "Reflexionsproben gebacken: Vorbereiten ", real(built - start) / real(rate), &
            " s, Strahlen ", real(finish - built) / real(rate), " s auf ", thread_count(), " Threads"
    end function engine_bake_reflections

    ! Schreibt baked.txt in jeden Ordner <szene>.reflections/ der Tabelle: je Probe dort eine Zeile (bake_record), mit
    ! der der Bind der Szene veraltete Würfel erkennt. Würfel anderswo (aus einem Skript) bekommen keine Datei.
    subroutine write_bake_records(paths, error)
        integer, intent(in) :: paths
        character(len=:), allocatable, intent(out) :: error

        character(len=*), parameter :: SUFFIX = ".reflections/"
        character(len=:), allocatable :: folder, text
        logical :: done(size(probe_list))
        integer :: k, j

        error = ""
        done = .false.
        do k = 1, probe_count
            if (done(k)) cycle
            folder = folder_of(probe_list(k)%cube)
            if (len(folder) < len(SUFFIX)) cycle
            if (folder(len(folder) - len(SUFFIX) + 1:) /= SUFFIX) cycle
            text = "reflection-probes 1" // new_line("a")
            do j = k, probe_count
                if (done(j)) cycle
                if (folder_of(probe_list(j)%cube) /= folder) cycle
                done(j) = .true.
                text = text // bake_record(probe_list(j), paths) // new_line("a")
            end do
            call write_text_file(folder // "baked.txt", text, error)
            if (len(error) > 0) then
                error = folder // "baked.txt: " // error
                return
            end if
        end do
    end subroutine write_bake_records

    pure function folder_of(path) result(folder)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: folder

        folder = path(:index(path, "/", back=.true.))
    end function folder_of

    ! Trägt für jede feste Entity, deren Modell Lichtkarten nennt, die Stellen der Bildpunkte in die Karten ein. Eine
    ! Karte gehört dem Modell: Stehen mehrere Entities mit demselben Modell in der Welt, zählt die erste, und repeated
    ! zählt die übrigen.
    subroutine place_spots(extras, maps, detail, repeated)
        type(model_extra), intent(inout) :: extras(:)
        type(lightmap_target), intent(inout) :: maps(:)
        integer, intent(in) :: detail
        integer, intent(out) :: repeated

        real(c_float) :: matrix(4, 4), corner(3, 3), normals(3, 3), uv(2, 3)
        integer :: slot, entity, model_index, part, map, triangle, k, vertex

        repeated = 0
        do map = 1, size(maps)
            allocate (maps(map)%claimed(detail * maps(map)%width, detail * maps(map)%height))
            maps(map)%claimed = .false.
        end do
        do slot = 1, scene_entities%slot_count()
            if (.not. is_fixed(slot, .true.)) cycle
            entity = slot - 1
            if (.not. scene_entities%is_alive(entity)) cycle
            model_index = scene_entities%model_of(slot)
            if (model_index < 1 .or. model_index > size(extras)) cycle
            associate (shape => model_files%loaded_model(model_index), extra => extras(model_index))
                if (.not. extra%usable .or. .not. allocated(extra%second_uv)) cycle
                if (.not. any(extra%map > 0)) cycle
                if (extra%mapped) then
                    repeated = repeated + 1
                    cycle
                end if
                extra%mapped = .true.
                matrix = scene_entities%matrix_of(entity)
                do part = 1, size(shape%parts)
                    map = extra%map(part)
                    if (map == 0 .or. shape%parts(part)%transparent) cycle
                    do triangle = 1, extra%counts(part) / 3
                        do k = 1, 3
                            vertex = extra%indices(extra%first(part) + 3 * (triangle - 1) + k) + 1
                            corner(:, k) = matmul(matrix(1:3, 1:3), shape%collision_points(:, vertex)) + matrix(1:3, 4)
                            normals(:, k) = matmul(matrix(1:3, 1:3), extra%normals(:, vertex))
                            uv(:, k) = extra%second_uv(:, vertex)
                        end do
                        call maps(map)%spots%add_triangle(size(maps(map)%claimed, 1), size(maps(map)%claimed, 2), uv, corner, &
                                                          normals, maps(map)%claimed)
                    end do
                end do
            end associate
        end do
    end subroutine place_spots

    ! Sammelt die Dreiecke aller festen Entities in der Welt und je Materialteil sein Material; die Marke der
    ! Dreiecke ist dessen Nummer in world%surfaces. Durchsichtiges bleibt draußen, wie in stamp_entity in
    ! engine_light.f90. plain zählt die Teile, die ein Bild haben, aber nur mit dessen mittlerer Farbe eingehen.
    ! extras und maps bekommen, was dabei aus den Dateien der Modelle gelesen wurde. everything: Steht nichts als
    ! feste Geometrie in der Welt (kein Gitter von Messpunkten), zählt jede Entity mit einem starren Modell.
    subroutine gather(scene, world, plain, extras, maps, everything)
        type(traced_scene), intent(inout) :: scene
        type(bake_world), intent(inout) :: world
        integer, intent(out) :: plain
        type(model_extra), allocatable, intent(out) :: extras(:)
        type(lightmap_target), allocatable, intent(out) :: maps(:)
        logical, intent(in) :: everything

        type(bake_surface), allocatable :: surfaces(:), grown(:)
        type(image_name), allocatable :: names(:)
        real(c_float) :: matrix(4, 4)
        integer :: slot, entity, model_index, part, used

        allocate (surfaces(256), names(0), world%images(0), extras(model_files%count()), maps(0))
        used = 0
        plain = 0
        if (allocated(light_static) .or. everything) then
            do slot = 1, scene_entities%slot_count()
                if (.not. is_fixed(slot, everything)) cycle
                entity = slot - 1
                if (.not. scene_entities%is_alive(entity)) cycle
                model_index = scene_entities%model_of(slot)
                if (model_index < 1 .or. model_index > size(extras)) cycle
                associate (shape => model_files%loaded_model(model_index), extra => extras(model_index))
                    if (.not. allocated(shape%collision_points)) cycle
                    if (.not. extra%tried) call read_extra(model_index, extra, names, world%images, maps)
                    matrix = scene_entities%matrix_of(entity)
                    do part = 1, size(shape%parts)
                        associate (this => shape%parts(part))
                            if (this%index_count == 0 .or. this%transparent) cycle
                            if (used == size(surfaces)) then
                                allocate (grown(2 * used))
                                grown(:used) = surfaces
                                call move_alloc(grown, surfaces)
                            end if
                            used = used + 1
                            surfaces(used)%emissive = this%emissive
                            ! Der Vorberechner führt Emission konstant je Teil: Farbmittel statt UV-Abtastung.
                            if (this%emissive_mapped) surfaces(used)%emissive = &
                                surfaces(used)%emissive * texture_files%mean_of(this%texture_ids(8))
                            surfaces(used)%opacity = this%base_color(4)
                            surfaces(used)%color = this%base_color(1:3)
                            if (extra%usable) surfaces(used)%image = extra%image(part)
                            if (surfaces(used)%image > 0) then
                                ! Gerastert (DITHER_CUTOFF): Das Backen sieht kein Raster, es stanzt bei ½ aus.
                                surfaces(used)%cutoff = merge(0.5_c_float, this%surface(4), this%surface(4) > 1.0_c_float)
                            else
                                ! Ohne das Bild selbst: seine mittlere Farbe, über seine Nummer gelesen (ohne Grafik
                                ! sind alle Texturen c_null_ptr); ausgestanzt wird dann nichts.
                                surfaces(used)%color = surfaces(used)%color * texture_files%mean_of(this%texture_ids(1))
                                if (this%texture_ids(1) > 0) plain = plain + 1
                            end if
                            surfaces(used)%color = min(max(surfaces(used)%color, 0.0_c_float), 1.0_c_float)
                            if (extra%usable) then
                                call scene%add(shape%collision_points, &
                                               extra%indices(extra%first(part)+1:extra%first(part)+extra%counts(part)), &
                                               matrix, used, extra%uvs)
                            else
                                call scene%add(shape%collision_points, &
                                               shape%collision_indices(this%original_first + 1:this%original_first + this%original_count), &
                                               matrix, used)
                            end if
                        end associate
                    end do
                end associate
            end do
        end if
        world%surfaces = surfaces(:used)
        world%cutouts = any(world%surfaces%cutoff > 0.0_c_float)
    end subroutine gather

    ! Ob die Entity auf dem Platz slot als feste Geometrie zählt: eingetragen mit light_add_entity oder, mit
    ! everything, wenn gar nichts eingetragen ist.
    function is_fixed(slot, everything) result(fixed)
        integer, intent(in) :: slot
        logical, intent(in) :: everything
        logical :: fixed

        fixed = .false.
        ! Was auf einer Bühne steht, gehört nicht zum Licht der Welt.
        if (scene_entities%stage_of(slot) /= 0) return
        ! Ein Himmelsmodell steht nicht an seinem Ort in der Welt.
        if (scene_entities%sky_model_of(slot)) return
        if (allocated(light_static)) then
            if (any(light_static)) then
                fixed = light_static(slot)
                return
            end if
        end if
        fixed = everything
    end function is_fixed

    ! Liest das Modell auf dem Platz model_index noch einmal aus seiner Datei, für Texturkoordinaten und Bilder. names
    ! und images wachsen um die Bilder, die noch nicht dabei sind, maps um die Lichtkarten, die seine Teile nennen.
    subroutine read_extra(model_index, extra, names, images, maps)
        integer, intent(in) :: model_index
        type(model_extra), intent(inout) :: extra
        type(image_name), allocatable, intent(inout) :: names(:)
        type(bake_image), allocatable, intent(inout) :: images(:)
        type(lightmap_target), allocatable, intent(inout) :: maps(:)

        type(source_model) :: parsed
        type(decoded_image) :: decoded
        type(lightmap_target) :: target
        character(len=:), allocatable :: error, name
        integer :: part, known

        extra%tried = .true.
        name = model_files%path_of(model_index)
        if (len(name) == 0) return
        associate (shape => model_files%loaded_model(model_index))
            if (allocated(shape%bake_geometry)) then
                parsed = shape%bake_geometry
            else
                if (.not. load_model_file(name, parsed, error)) return
            end if
        end associate
        associate (shape => model_files%loaded_model(model_index))
            if (.not. allocated(parsed%parts) .or. .not. allocated(parsed%mesh%vertices)) return
            if (size(parsed%parts) /= size(shape%parts)) return
            if (size(parsed%mesh%vertices, 2) /= size(shape%collision_points, 2)) return
            if (allocated(shape%bake_geometry)) then
                extra%indices = parsed%mesh%indices
                extra%first = parsed%parts%first_index
                extra%counts = parsed%parts%index_count
            else
                extra%indices = shape%collision_indices
                extra%first = shape%parts%original_first
                extra%counts = shape%parts%original_count
            end if
        end associate
        extra%uvs = parsed%mesh%vertices(FLOATS_PER_VERTEX - 1:FLOATS_PER_VERTEX, :)
        allocate (extra%image(size(parsed%parts)))
        extra%image = 0
        do part = 1, size(parsed%parts)
            associate (this => parsed%parts(part))
                if (.not. allocated(this%texture_path)) cycle
                if (len(this%texture_path) == 0) cycle
                do known = 1, size(names)
                    if (names(known)%text == this%texture_path) exit
                end do
                if (known <= size(names)) then
                    extra%image(part) = known
                    cycle
                end if
                if (allocated(this%texture_bytes)) then
                    decoded = decode_bytes(this%texture_path, this%texture_bytes)
                else
                    decoded = decode_file(this%texture_path)
                end if
                if (.not. decoded%valid()) cycle
                names = [names, image_name(this%texture_path)]
                images = [images, reduced(decoded)]
                call decoded%release()
                extra%image(part) = size(images)
            end associate
        end do
        extra%usable = .true.

        ! Lichtkarten: nur bei Modellen mit zweiten Texturkoordinaten zu jedem Eckpunkt.
        allocate (extra%map(size(parsed%parts)))
        extra%map = 0
        if (.not. allocated(parsed%mesh%second_uv)) return
        if (size(parsed%mesh%second_uv, 2) /= size(parsed%mesh%vertices, 2)) return
        extra%second_uv = parsed%mesh%second_uv
        extra%normals = parsed%mesh%vertices(4:6, :)
        do part = 1, size(parsed%parts)
            associate (this => parsed%parts(part))
                if (.not. allocated(this%lightmap_path)) cycle
                if (len(this%lightmap_path) == 0) cycle
                do known = 1, size(maps)
                    if (maps(known)%key == this%lightmap_path) exit
                end do
                if (known > size(maps)) then
                    ! Die Größe der Karte kommt aus ihrem Bild in der Datei.
                    if (allocated(target%filename)) deallocate(target%filename)
                    if (this%lightmap_size > 0) then
                        target%key = this%lightmap_path
                        target%width = this%lightmap_size
                        target%height = this%lightmap_size
                        target%filename = this%lightmap_path(scan(this%lightmap_path, '/', back=.true.)+1:)
                        ! Gleiche Dateinamen verschiedener Level dürfen keine fertige Karte überschreiben.
                        known = 1
                        do while (known <= size(maps))
                            if (allocated(maps(known)%filename)) then
                                if (maps(known)%filename == target%filename) then
                                    target%filename = 'brush_'//target%filename
                                    known = 1
                                    cycle
                                end if
                            end if
                            known = known+1
                        end do
                        maps = [maps, target]
                        extra%map(part) = size(maps)
                        cycle
                    else if (allocated(this%lightmap_bytes)) then
                        decoded = decode_bytes(this%lightmap_path, this%lightmap_bytes)
                    else
                        decoded = decode_file(this%lightmap_path)
                    end if
                    if (.not. decoded%valid()) cycle
                    target%key = this%lightmap_path
                    target%width = decoded%width
                    target%height = decoded%height
                    call decoded%release()
                    maps = [maps, target]
                end if
                extra%map(part) = known
            end associate
        end do
    end subroutine read_extra

    ! Das Bild im Hauptspeicher, linear und auf höchstens IMAGE_SIDE je Seite verkleinert: Jeder Bildpunkt ist das
    ! Mittel eines Quadrats von Bildpunkten der Datei.
    function reduced(decoded) result(image)
        type(decoded_image), intent(in) :: decoded
        type(bake_image) :: image

        real(c_float) :: linear(0:255), total(4)
        integer :: factor, columns, rows, column, row, x, y, level, channel, counted

        ! Von sRGB nach linear, wie die Grafikkarte die Farbtextur liest.
        do level = 0, 255
            if (level <= 10) then
                linear(level) = real(level, c_float) / (255.0_c_float * 12.92_c_float)
            else
                linear(level) = ((real(level, c_float) / 255.0_c_float + 0.055_c_float) / 1.055_c_float)**2.4_c_float
            end if
        end do
        factor = max(1, (max(decoded%width, decoded%height) + IMAGE_SIDE - 1) / IMAGE_SIDE)
        columns = max(1, decoded%width / factor)
        rows = max(1, decoded%height / factor)
        allocate (image%texels(4, columns, rows))
        do row = 1, rows
            do column = 1, columns
                total = 0.0_c_float
                counted = 0
                do y = (row - 1) * factor + 1, min(row * factor, decoded%height)
                    do x = (column - 1) * factor + 1, min(column * factor, decoded%width)
                        do channel = 1, 3
                            total(channel) = total(channel) + linear(iand(int(decoded%rows(CHANNELS * (x - 1) + channel, y)), 255))
                        end do
                        total(4) = total(4) + real(iand(int(decoded%rows(CHANNELS * x, y)), 255), c_float) / 255.0_c_float
                        counted = counted + 1
                    end do
                end do
                image%texels(:, column, row) = total / real(max(counted, 1), c_float)
            end do
        end do
    end function reduced

    ! Die eingeschalteten Punktlichter und Strahler der Engine, für den Rechenkern in ihr Gitter sortiert.
    subroutine gather_lamps(world)
        type(bake_world), intent(inout) :: world

        integer :: chosen(MAX_LIGHTS), count, lamp
        real(c_float) :: flags(MAX_LIGHTS)
        real(c_float) :: tube_end(3, MAX_LIGHTS), start(3), finish(3), lamp_position(3, MAX_LIGHTS)
        logical :: tube(MAX_LIGHTS), is_tube

        count = 0
        do lamp = 1, MAX_LIGHTS
            if (.not. (light_used(lamp) .and. light_on(lamp))) cycle
            ! Lichter einer Bühne leuchten nicht in der Welt.
            if (light_stage_of(lamp) /= 0) cycle
            if (light_range(lamp) <= 0.0_c_float .or. all(light_color(:, lamp) <= 0.0_c_float)) cycle
            count = count + 1
            chosen(count) = lamp
        end do
        do lamp = 1, count
            flags(lamp) = light_flags(chosen(lamp))
            ! Eine Röhre mit ihrer Strecke: Der Ort der Lampe ist ihr Anfang (nicht light_position, den das Skript für
            ! sich setzt), das Ende kommt dazu.
            lamp_position(:, lamp) = light_position(:, chosen(lamp))
            call light_tube_ends(chosen(lamp), start, finish, is_tube)
            tube(lamp) = is_tube
            tube_end(:, lamp) = finish
            if (is_tube) lamp_position(:, lamp) = start
        end do
        call world%lamps%set(lamp_position(:, :count), light_color(:, chosen(:count)), light_range(chosen(:count)), &
                             light_direction(:, chosen(:count)), light_cone(:, chosen(:count)), count, flags(:count), &
                             tube(:count), tube_end(:, :count))
    end subroutine gather_lamps

end module engine_bake
