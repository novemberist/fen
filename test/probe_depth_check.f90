! Area: light
! Modultest für das Tiefenfeld der Messpunkte: Oktaderabbildung, Keulen, Abstand an ausgerechneten Flächen, steckende
! Messpunkte, Gleichheit über Verteilung, Vorberechner mit gleichem Licht, Datei hin und zurück, kaputte Dateien, Rücken
! und Nachrechnen.
program probe_depth_check
    use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan, ieee_value
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t, c_int64_t
    use :: light_bake, only: bake_probes, bake_surface, bake_world
    use :: light_field, only: voxel_field
    use :: light_probes, only: probe_grid, write_probes, depth_mean_byte, depth_spread_byte, depth_mean_value, depth_spread_value, field_atlas_shape, field_atlas_bytes, &
                               probe_field_fits, field_problem, field_tile, field_tile_origin, field_tile_place, FIELD_SIDE, &
                               FIELD_MAX_POINTS, FIELD_ATLAS_LIMIT, field_tile_slot, pack_dirty_tiles, ring_slot, field_run
    use :: probe_depth
    use :: ray_scene, only: traced_scene
    implicit none

    character(len=*), parameter :: PATH = "build/tmp/probe_depth_check.probes"
    character(len=*), parameter :: PATH_RING = "build/tmp/probe_depth_check_ring.probes"
    character(len=*), parameter :: PATH_FRESH = "build/tmp/probe_depth_check_fresh.probes"
    integer :: failures
    real(c_float) :: directions(3, DEPTH_TEXELS)

    failures = 0
    call depth_directions(directions)
    call check_mapping()
    call check_add()
    call check_voxels()
    call check_shifted()
    call check_baked()
    call check_file()
    call check_broken()
    call check_plain_file()
    call check_grid_changes()
    call check_ring()
    call check_pack()
    call check_atlas()
    call check_refused()

    if (failures > 0) then
        print '(a, i0, a)', "probe_depth_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "probe_depth_check: alle Prüfungen bestanden"

contains

    ! Richtung zu Texel und zurück; Pole, Nähte; jede Richtung Länge 1.
    subroutine check_mapping()
        integer :: texel, a, b
        logical :: round, unit_length
        real(c_float) :: v(3)

        round = .true.
        unit_length = .true.
        do texel = 1, DEPTH_TEXELS
            if (depth_texel(directions(:, texel)) /= texel) round = .false.
            if (abs(norm2(directions(:, texel)) - 1.0_c_float) > 1.0e-5_c_float) unit_length = .false.
        end do
        call check("jedes Texel findet sich wieder", round)
        call check("Richtungen haben Länge 1", unit_length)
        ! Die Ecken der Karte sind -y, die Mitte +y.
        call check("+y in der Mitte", dot_product(directions(:, depth_texel([0.0_c_float, 1.0_c_float, 0.0_c_float])), &
                                                  [0.0_c_float, 1.0_c_float, 0.0_c_float]) > 0.98_c_float)
        call check("-y in einer Ecke", dot_product(directions(:, depth_texel([0.0_c_float, -1.0_c_float, 0.0_c_float])), &
                                                   [0.0_c_float, -1.0_c_float, 0.0_c_float]) > 0.98_c_float)
        ! Das nächste Texel einer beliebigen Richtung liegt höchstens eine halbe Diagonale weit.
        round = .true.
        do a = -9, 9
            do b = -9, 9
                v = [real(a, c_float), 3.3_c_float - 0.7_c_float * real(a + b, c_float), real(b, c_float)]
                v = v / norm2(v)
                if (dot_product(directions(:, depth_texel(v)), v) < 0.95_c_float) round = .false.
            end do
        end do
        call check("Richtung fällt in ein nahes Texel", round)
    end subroutine check_mapping

    ! Keulen: Ein gleicher Abstand aus vielen Richtungen ergibt ihn überall; Varianz null; ohne Strahl die Grenze.
    subroutine check_add()
        real(c_float) :: weights(DEPTH_TEXELS), totals(DEPTH_VALUES, DEPTH_TEXELS), field(DEPTH_VALUES, DEPTH_TEXELS)
        integer :: texel

        weights = 0.0_c_float
        totals = 0.0_c_float
        do texel = 1, DEPTH_TEXELS
            call depth_add(directions, directions(:, texel), 2.5_c_float, weights, totals)
        end do
        call depth_finish(weights, totals, 3.0_c_float, field)
        call check("gleicher Abstand bleibt", all(abs(field(1, :) - 2.5_c_float) < 1.0e-3_c_float))
        call check("Mittel des Quadrats dazu", all(abs(field(2, :) - 6.25_c_float) < 1.0e-2_c_float))
        weights = 0.0_c_float
        totals = 0.0_c_float
        call depth_add(directions, [0.0_c_float, 1.0_c_float, 0.0_c_float], 1.0_c_float, weights, totals)
        call depth_finish(weights, totals, 3.0_c_float, field)
        call check("ohne Strahl in der Keule die Grenze", &
                   abs(field(1, depth_texel([0.0_c_float, -1.0_c_float, 0.0_c_float])) - 3.0_c_float) < 1.0e-6_c_float)
        call check("mit Strahl sein Abstand", abs(field(1, depth_texel([0.0_c_float, 1.0_c_float, 0.0_c_float])) - 1.0_c_float) < 1.0e-5_c_float)
        call check("Grenze hängt am Abstand der Messpunkte", depth_reach([1.0_c_float, 2.0_c_float, 0.5_c_float]) == 6.0_c_float)
    end subroutine check_add

    ! Eine Wand als Ebene x = at_x aus zwei Dreiecken in den Voxeln (y und z von -8 bis 8).
    subroutine add_wall(field, normal_x, at_x)
        type(voxel_field), intent(inout) :: field
        real(c_float), intent(in) :: normal_x, at_x

        real(c_float) :: transform(4, 4), points(3, 4)
        integer(c_int32_t) :: triangles(6)

        transform = identity()
        points = reshape([at_x, -8.0, -8.0, at_x, 8.0, -8.0, at_x, 8.0, 8.0, at_x, -8.0, 8.0], [3, 4])
        ! Reihenfolge ergibt die Normale +x oder -x.
        if (normal_x > 0.0_c_float) then
            triangles = [0, 1, 2, 0, 2, 3]
        else
            triangles = [0, 2, 1, 0, 3, 2]
        end if
        call field%add_triangles(points, triangles, transform, [1.0_c_float, 1.0_c_float, 1.0_c_float])
    end subroutine add_wall

    ! Eine Wand als Ebene x = 0 in einem Würfel von -8 bis 8.
    subroutine make_wall(field, normal_x)
        type(voxel_field), intent(out) :: field
        real(c_float), intent(in) :: normal_x

        call field%init([-8.0_c_float, -8.0_c_float, -8.0_c_float], [8.0_c_float, 8.0_c_float, 8.0_c_float], 0.25_c_float)
        call add_wall(field, normal_x, 0.0_c_float)
    end subroutine make_wall

    ! Abstand an einer ausgerechneten Fläche, Gegenprobe ohne Fläche, steckend, Verteilung über Stücke bytegleich.
    subroutine check_voxels()
        type(voxel_field) :: field
        integer, parameter :: COUNTS(3) = [4, 1, 1], LIST(4) = [1, 2, 3, 4]
        real(c_float), parameter :: ORIGIN(3) = [2.1_c_float, 0.1_c_float, 0.1_c_float], SPACING(3) = 2.0_c_float
        real(c_float) :: depth(DEPTH_VALUES, DEPTH_TEXELS, 4), split(DEPTH_VALUES, DEPTH_TEXELS, 4), mean
        logical :: stuck(4), split_stuck(4)
        integer :: toward, away

        toward = depth_texel([-1.0_c_float, 0.0_c_float, 0.0_c_float])
        away = depth_texel([1.0_c_float, 0.0_c_float, 0.0_c_float])
        call make_wall(field, 1.0_c_float)
        call voxel_depth(field, directions, ORIGIN, SPACING, COUNTS, LIST, depth, stuck)
        ! Messpunkt 1 bei x = 2,1: Die Wand (Voxel von 0 bis 0,25 und von -0,25 bis 0) liegt rund 1,85 bis 2,1 weit.
        mean = depth(1, toward, 1)
        call check("Abstand zur Wand", mean > 1.7_c_float .and. mean < 2.35_c_float)
        call check("von der Wand weg die Grenze", abs(depth(1, away, 1) - depth_reach(SPACING)) < 1.0e-3_c_float)
        call check("Mittel des Quadrats gehört zum Mittel", depth(2, toward, 1) >= mean * mean - 1.0e-3_c_float)
        call check("Fläche von vorn: steckt nicht", .not. stuck(1))
        ! Vierter Messpunkt x = 8,1 liegt außerhalb der Voxel: kein Treffer, die Grenze.
        call check("außerhalb der Voxel nichts", abs(depth(1, toward, 4) - depth_reach(SPACING)) < 1.0e-3_c_float)
        ! Dieselbe Wand von hinten: Der Messpunkt steckt (ihre Normale zeigt von ihm weg).
        call make_wall(field, -1.0_c_float)
        call voxel_depth(field, directions, ORIGIN, SPACING, COUNTS, LIST, depth, stuck)
        call check("Rückseite als nächste Fläche: steckt", stuck(1))
        ! In zwei Stücken und in umgekehrter Folge gerechnet Byte für Byte dasselbe.
        call voxel_depth(field, directions, ORIGIN, SPACING, COUNTS, LIST(3:4), split(:, :, 3:4), split_stuck(3:4))
        call voxel_depth(field, directions, ORIGIN, SPACING, COUNTS, LIST(1:2), split(:, :, 1:2), split_stuck(1:2))
        call check("in Stücken gleich", all(split == depth) .and. all(split_stuck .eqv. stuck))
        call voxel_depth(field, directions, [7.1_c_float, 0.1_c_float, 0.1_c_float], SPACING, COUNTS, &
                         LIST(1:1), split(:, :, 1:1), split_stuck(1:1))
        call check("Rückseite jenseits der Reichweite zählt nicht für steckt", .not. split_stuck(1))
        ! Gegenprobe: Ohne Wand steht überall die Grenze.
        call field%init([-8.0_c_float, -8.0_c_float, -8.0_c_float], [8.0_c_float, 8.0_c_float, 8.0_c_float], 0.25_c_float)
        call voxel_depth(field, directions, ORIGIN, SPACING, COUNTS, LIST, depth, stuck)
        call check("Gegenprobe ohne Wand: nur die Grenze", all(abs(depth(1, :, :) - depth_reach(SPACING)) < 1.0e-3_c_float))
        call check("Gegenprobe ohne Wand: steckt nicht", .not. any(stuck))
    end subroutine check_voxels

    ! Ein gerücktes Fenster rechnet dieselben Weltpunkte wie ein frisches: Ein Gitter [20,2,20] mit einer Wand im
    ! Inneren, einmal ab 0 und einmal um 5 Messpunkte gerückt. Die Strahlen müssen am Ort hängen, nicht am Platz im
    ! Gitter, sonst weicht das gerückte Feld vom frischen ab.
    subroutine check_shifted()
        type(voxel_field) :: field
        integer, parameter :: COUNTS(3) = [20, 2, 20]
        real(c_float), parameter :: SPACING(3) = 1.0_c_float
        real(c_float) :: fresh(DEPTH_VALUES, DEPTH_TEXELS, 800), moved(DEPTH_VALUES, DEPTH_TEXELS, 800)
        logical :: fresh_stuck(800), moved_stuck(800), same_depth, same_stuck
        integer :: list(800), entry, at, shifted, x, y, z

        do entry = 1, size(list)
            list(entry) = entry
        end do
        call field%init([-8.0_c_float, -8.0_c_float, -8.0_c_float], [32.0_c_float, 8.0_c_float, 32.0_c_float], 0.25_c_float)
        call add_wall(field, 1.0_c_float, 10.0_c_float)
        call voxel_depth(field, directions, [0.0_c_float, 0.0_c_float, 0.0_c_float], SPACING, COUNTS, list, fresh, fresh_stuck)
        call voxel_depth(field, directions, [5.0_c_float, 0.0_c_float, 0.0_c_float], SPACING, COUNTS, list, moved, moved_stuck)
        ! Weltpunkte x = 5 bis 19 liegen in beiden Fenstern: frisch ab Platz 6, gerückt ab Platz 1.
        same_depth = .true.
        same_stuck = .true.
        do z = 0, 19
            do y = 0, 1
                do x = 5, 19
                    at = x + 20 * y + 40 * z + 1
                    shifted = x - 5 + 20 * y + 40 * z + 1
                    if (any(fresh(:, :, at) /= moved(:, :, shifted))) same_depth = .false.
                    if (fresh_stuck(at) .neqv. moved_stuck(shifted)) same_stuck = .false.
                end do
            end do
        end do
        call check("gerückt gleich frisch: Feld", same_depth)
        call check("gerückt gleich frisch: steckt", same_stuck)
        ! Die Wand steht im Inneren und wird gesehen: Sonst prüfte der Vergleich nur die Grenze.
        call check("Wand im Fenster gesehen", any(fresh(1, :, :) < depth_reach(SPACING) - 1.0e-3_c_float))
    end subroutine check_shifted

    ! Vorberechner: Licht mit und ohne Tiefenfeld Byte für Byte gleich; Abstand gegen Dreiecke genau.
    subroutine check_baked()
        type(traced_scene) :: scene
        type(bake_world) :: world
        real(c_float) :: positions(3, 4), plain(3, 6, 2), with(3, 6, 2), depth(DEPTH_VALUES, DEPTH_TEXELS, 2)
        logical :: buried(2), with_buried(2)
        integer(c_int32_t) :: triangles(6)

        positions = reshape([0.0, -50.0, -50.0, 0.0, 50.0, -50.0, 0.0, 50.0, 50.0, 0.0, -50.0, 50.0], [3, 4])
        triangles = [0, 1, 2, 0, 2, 3]
        call scene%add(positions, triangles, identity(), 1)
        call scene%build()
        allocate (world%surfaces(1), world%images(0))
        world%surfaces(1) = bake_surface()
        world%sky%ambient = 1.0_c_float
        call bake_probes(scene, world, [1.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], [2, 1, 1], [1, 2], &
                         512, plain, buried)
        call bake_probes(scene, world, [1.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], [2, 1, 1], [1, 2], &
                         512, with, with_buried, depth)
        call check("Licht mit Tiefenfeld unverändert", all(plain == with) .and. all(buried .eqv. with_buried))
        ! Keule um die Normale einer Ebene im Abstand 1: 1 / Kosinus, gewichtet mit Kosinus hoch 50, knapp über 1.
        call check("Tiefe an Dreiecken (nach -x)", &
                   abs(depth(1, depth_texel([-1.0_c_float, 0.0_c_float, 0.0_c_float]), 1) - 1.0_c_float) < 0.05_c_float)
        call check("weg von der Fläche die Grenze", &
                   abs(depth(1, depth_texel([1.0_c_float, 0.0_c_float, 0.0_c_float]), 1) - depth_reach([1.0_c_float, 1.0_c_float, 1.0_c_float])) < 1.0e-3_c_float)
    end subroutine check_baked

    pure function identity() result(matrix)
        real(c_float) :: matrix(4, 4)

        matrix = 0.0_c_float
        matrix(1, 1) = 1.0_c_float
        matrix(2, 2) = 1.0_c_float
        matrix(3, 3) = 1.0_c_float
        matrix(4, 4) = 1.0_c_float
    end function identity

    ! Testwerte eines Gitters 2 x 3 x 2.
    subroutine sample(light, depth, stuck)
        real(c_float), intent(out) :: light(3, 6, 2, 3, 2), depth(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2)
        logical, intent(out) :: stuck(2, 3, 2)
        integer :: i

        light = reshape([(0.01_c_float * real(i, c_float), i=1, size(light))], shape(light))
        depth = reshape([(modulo(0.003_c_float * real(i, c_float), 3.0_c_float), i=1, size(depth))], shape(depth))
        stuck = .false.
        stuck(2, 3, 1) = .true.
    end subroutine sample

    ! Hin und zurück: Licht, Lage, Feld, Kennzeichen Byte für Byte; zweimal geschrieben dieselbe Datei.
    subroutine check_file()
        real(c_float) :: light(3, 6, 2, 3, 2), depth(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2)
        integer(c_int8_t), allocatable :: bytes(:, :, :, :, :)
        logical :: stuck(2, 3, 2)
        type(probe_grid) :: grid
        character(len=:), allocatable :: error

        call sample(light, depth, stuck)
        allocate (bytes(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2))
        bytes(1, :, :, :, :) = depth_mean_byte(depth(1, :, :, :, :), 6.0_c_float)
        bytes(2, :, :, :, :) = depth_spread_byte(depth(2, :, :, :, :), 6.0_c_float)
        call write_probes(PATH, light, [1.0_c_float, 2.0_c_float, 3.0_c_float], [0.5_c_float, 1.0_c_float, 2.0_c_float], &
                          error, bytes, stuck, 6.0_c_float)
        call check("schreibt", len(error) == 0)
        call grid%load(PATH, error)
        call check("liest", len(error) == 0)
        if (len(error) > 0) print '(2a)', "  ", error
        if (.not. grid%loaded) return
        call check("Licht gleich", all(grid%values == light))
        call check("Feld gleich", all(grid%depth == bytes))
        call check("steckt gleich", all(grid%stuck .eqv. stuck))
        call check("Grenze und Herkunft", grid%depth_limit == 6.0_c_float .and. grid%depth_baked)
        call check("Lage", all(grid%origin == [1.0_c_float, 2.0_c_float, 3.0_c_float]) .and. all(grid%counts == [2, 3, 2]))
        ! Ein Feld aus der Datei bleibt, auch wenn die Laufzeit anfängt.
        call grid%start_depth()
        call check("Datei bleibt beim Start der Laufzeit", all(grid%depth == bytes) .and. grid%depth_left == 0)
        call grid%unload()
        call check("Abräumen nimmt das Feld", .not. allocated(grid%depth) .and. .not. grid%depth_baked)
    end subroutine check_file

    ! Eine Datei an einer Stelle verändern oder kürzen: scheitert mit Ursache, der vorige Stand bleibt.
    subroutine check_broken()
        real(c_float) :: light(3, 6, 2, 3, 2), depth(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2), bad
        integer(c_int8_t), allocatable :: field(:, :, :, :, :)
        logical :: stuck(2, 3, 2)
        integer(c_int8_t), allocatable :: bytes(:)
        integer :: unit, size_bytes, light_end
        character(len=:), allocatable :: error
        type(probe_grid) :: grid

        call sample(light, depth, stuck)
        allocate (field(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2))
        field(1, :, :, :, :) = depth_mean_byte(depth(1, :, :, :, :), 6.0_c_float)
        field(2, :, :, :, :) = depth_spread_byte(depth(2, :, :, :, :), 6.0_c_float)
        call write_probes(PATH, light, [1.0_c_float, 2.0_c_float, 3.0_c_float], [0.5_c_float, 1.0_c_float, 2.0_c_float], &
                          error, field, stuck, 6.0_c_float)
        ! Erst ein gültiger Stand: Die kaputten Dateien dürfen ihn nicht antasten.
        call grid%load(PATH, error)
        call check("gültiger Stand geladen", len(error) == 0 .and. grid%loaded .and. allocated(grid%depth))
        inquire (file=PATH, size=size_bytes)
        allocate (bytes(size_bytes))
        open (newunit=unit, file=PATH, access="stream", form="unformatted", action="read")
        read (unit) bytes
        close (unit)
        light_end = 46 + 12 * 6 * 12
        bad = ieee_value(bad, ieee_quiet_nan)
        call broken(grid, "gekürzt", bytes(:size_bytes - 1), light, field, stuck)
        call broken(grid, "Überhang", [bytes, 0_c_int8_t], light, field, stuck)
        call broken(grid, "nur der Kopf", bytes(:50), light, field, stuck)
        call broken(grid, "kürzer als der Kopf", bytes(:45), light, field, stuck)
        call broken(grid, "Zahl der Messpunkte passt nicht", patched(bytes, 7, transfer(3_c_int32_t, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Zahl der Messpunkte negativ", patched(bytes, 7, transfer(-2_c_int32_t, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "riesiges Gitter", patched(bytes, 7, transfer(65536_c_int32_t, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Seite der Karte unbekannt", patched(bytes, light_end+1, transfer(8_c_int32_t, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Grenze NaN", patched(bytes, light_end+5, transfer(bad, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Grenze null", patched(bytes, light_end+5, transfer(0.0_c_float, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Abstand der Messpunkte null", patched(bytes, 31, transfer(0.0_c_float, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "Licht NaN", patched(bytes, 47, transfer(bad, [0_c_int8_t])), light, field, stuck)
        call broken(grid, "steckt mit 2", patched(bytes, light_end + 9, [2_c_int8_t]), light, field, stuck)
        call broken(grid, "andere Kennung", patched(bytes, 5, [iachar("9", c_int8_t)]), light, field, stuck)
        ! Alle früheren Kennungen führen zum selben Hinweis und lassen das gültige Gitter stehen.
        call broken(grid, "alte Fassung FPRB1", patched(bytes, 5, [iachar("1", c_int8_t)]), light, field, stuck)
        call broken(grid, "alte Fassung FPRB2", patched(bytes, 5, [iachar("2", c_int8_t)]), light, field, stuck)
        call broken(grid, "alte Fassung FPRB3", patched(bytes, 5, [iachar("3", c_int8_t)]), light, field, stuck)
        call broken(grid, "unbekannte Flags", patched(bytes, 43, [2_c_int8_t]), light, field, stuck)
        ! Ein Gitter über der Speichergrenze des Atlas ist ein Fehler, keine stille Umschaltung.
        call broken(grid, "Gitter über der Speichergrenze", &
                    patched(bytes, 7, transfer([300_c_int32_t, 4_c_int32_t, 300_c_int32_t], [0_c_int8_t])), light, field, stuck)
        ! Eine Grenze weit über dem Abstand der Messpunkte (hier depth_reach 6) ergäbe im Atlas Halbwerte bis
        ! unendlich; sie wird abgelehnt. 1e30 ist endlich, also greift die Prüfung auf die Größe.
        call broken(grid, "Grenze weit über dem Abstand", patched(bytes, light_end+5, transfer(1.0e30_c_float, [0_c_int8_t])), &
                    light, field, stuck)
    end subroutine check_broken

    pure function patched(bytes, at, part) result(changed)
        integer(c_int8_t), intent(in) :: bytes(:), part(:)
        integer, intent(in) :: at
        integer(c_int8_t) :: changed(size(bytes))

        changed = bytes
        changed(at:at + size(part) - 1) = part
    end function patched

    ! Schreibt die kaputten Bytes und lädt sie in ein Gitter, das schon einen gültigen Stand hält: Der Ladeversuch
    ! scheitert mit Ursache, und danach steht der alte Stand noch Byte für Byte da.
    subroutine broken(grid, label, bytes, light, depth, stuck)
        type(probe_grid), intent(inout) :: grid
        character(len=*), intent(in) :: label
        integer(c_int8_t), intent(in) :: bytes(:)
        real(c_float), intent(in) :: light(:, :, :, :, :)
        integer(c_int8_t), intent(in) :: depth(:, :, :, :, :)
        logical, intent(in) :: stuck(:, :, :)

        character(len=:), allocatable :: error
        integer :: unit
        logical :: kept

        open (newunit=unit, file=PATH, access="stream", form="unformatted", status="replace", action="write")
        write (unit) bytes
        close (unit)
        call grid%load(PATH, error)
        call check("abgelehnt: " // label, len(error) > 0)
        if (index(label, "alte Fassung") == 1) then
            call check("Neubacken: " // label, index(error, "neu backen mit dem Werkzeug, das die Datei erzeugt hat") > 0)
        end if
        ! Fortran wertet .and. nicht verkürzt aus: erst prüfen, ob der Stand überhaupt noch da ist.
        kept = .false.
        if (grid%loaded .and. allocated(grid%values) .and. allocated(grid%depth) .and. allocated(grid%stuck)) then
            kept = all(grid%values == light) .and. all(grid%depth == depth) .and. all(grid%stuck .eqv. stuck)
        end if
        call check("Stand bleibt: " // label, kept)
    end subroutine broken

    ! Ohne Feld schreibt und liest die Engine denselben gemeinsamen Kopf.
    subroutine check_plain_file()
        real(c_float) :: light(3, 6, 2, 3, 2), depth(DEPTH_VALUES, DEPTH_TEXELS, 2, 3, 2)
        logical :: stuck(2, 3, 2)
        type(probe_grid) :: grid
        character(len=:), allocatable :: error
        character(len=6) :: head
        integer :: unit, size_bytes

        call sample(light, depth, stuck)
        call write_probes(PATH, light, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], error)
        open (newunit=unit, file=PATH, access="stream", form="unformatted", action="read")
        read (unit) head
        close (unit)
        inquire (file=PATH, size=size_bytes)
        call check("gemeinsame Kennung", head == "FPRB4" // achar(10))
        call check("Länge ohne Feld", size_bytes == 46 + 12 * 6 * 12)
        call grid%load(PATH, error)
        call check("Licht ohne Feld liest", len(error) == 0 .and. all(grid%values == light))
        call check("kein Feld reserviert", .not. allocated(grid%depth) .and. .not. grid%depth_baked)
    end subroutine check_plain_file

    ! Atlas für jedes Gitter. Die Kachel der laufenden Nummer liegt an der gerechneten Stelle (auch jenseits von nx 113);
    ! ein Gitter 121 × 5 × 121 passt in die Speichergrenze (99,3 MB), 300 × 4 × 300 nicht.
    subroutine check_atlas()
        integer, parameter :: CITY(3) = [121, 5, 121], BIG(3) = [300, 4, 300], SMALL(3) = [10, 10, 1]
        type(probe_grid) :: grid
        character(len=:), allocatable :: error
        real(c_float) :: start(3, 6)
        integer(c_int16_t), allocatable :: pixels(:, :, :, :)
        integer(c_int16_t) :: tile(2, FIELD_SIDE, FIELD_SIDE)
        integer :: shape(3), at(3), entry, x, y, z
        integer :: probes(3, 4)

        ! Breite und Höhe nur so weit wie nötig; die Grenze prüft die tatsächlich belegten Bytes der Textur.
        call check("kleines Gitter: Atlas beschnitten", all(field_atlas_shape(SMALL) == [1800, 18, 1]) .and. &
                   field_atlas_bytes(SMALL) == 129600_c_int64_t)
        call check("Atlasmaße Teststadt", all(field_atlas_shape(CITY) == [2034, 2034, 6]))
        call check("Teststadt passt in die Grenze", probe_field_fits(CITY))
        call check("Teststadt unter 128 MB", field_atlas_bytes(CITY) <= FIELD_ATLAS_LIMIT)
        call check("Grenze entspricht 89.383 Messpunkten (sieben volle Schichten)", FIELD_MAX_POINTS == 89383_c_int64_t)
        call check("genau die Grenze (sieben volle Schichten) passt", probe_field_fits([113, 113, 7]))
        call check("ein Messpunkt mehr braucht eine achte Schicht und passt nicht", .not. probe_field_fits([114, 113, 7]))
        call check("300 × 4 × 300: Atlasmaße", all(field_atlas_shape(BIG) == [2034, 2034, 29]))
        call check("300 × 4 × 300: über der Grenze", .not. probe_field_fits(BIG))
        call check("Meldung nennt Messpunkte und Grenze", index(field_problem(BIG), "Messpunkte") > 0 .and. &
                   index(field_problem(BIG), "128 MB") > 0)
        ! Kachel 0 beginnt bei (0, 0, 0); die 121. liegt in der zweiten Zeile (Umbruch nach 113 Kacheln), die letzte in
        ! Schicht 5. Dazu die Nummern beiderseits des Umbruchs und eine feste Ecke hoch oben in Schicht 28 (300 × 4 × 300).
        call check("erste Kachel", all(field_tile_origin(CITY, 1, 1, 1) == [0, 0, 0]))
        call check("Umbruch nach 113 Kacheln", all(field_tile_origin(CITY, 121, 1, 1) == [126, 18, 0]))
        call check("letzte Kachel in Schicht 5", all(field_tile_origin(CITY, 121, 5, 121) == [1674, 1476, 5]))
        call check("vor dem Umbruch", all(field_tile_slot(112) == [112, 0, 0]))
        call check("nach dem Umbruch", all(field_tile_slot(113) == [0, 1, 0]))
        call check("Kachel in der letzten Schicht", all(field_tile_origin(BIG, 300, 4, 300) == [1692, 378, 28]))
        ! Gegenprobe: Ohne Umbruch (die alte Adressierung als eine Zeile je Messpunkt) läge die letzte Kachel der
        ! Teststadt bei Spalte 120 · 18 = 2160; die Atlasbreite ist 2034. Eine Kachel dort läge außerhalb der Textur.
        shape = field_atlas_shape(CITY)
        call check("Gegenprobe: ohne Umbruch läge die letzte Kachel außerhalb", (CITY(1) - 1) * FIELD_SIDE >= shape(1))
        start = 0.5_c_float
        call grid%create(CITY, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], start, error)
        call check("Teststadt angelegt", len(error) == 0)
        call grid%start_depth()
        call check("Teststadt mit Feld", allocated(grid%depth) .and. grid%depth_left == product(CITY))
        if (.not. allocated(grid%depth)) return
        probes(:, 1) = [1, 1, 1]
        probes(:, 2) = [121, 1, 1]
        probes(:, 3) = [121, 5, 121]
        probes(:, 4) = [50, 3, 77]
        do entry = 1, 4
            x = probes(1, entry)
            y = probes(2, entry)
            z = probes(3, entry)
            grid%depth(1, 1, x, y, z) = depth_mean_byte(0.5_c_float * real(entry, c_float), grid%depth_limit)
            grid%depth(2, 1, x, y, z) = depth_spread_byte(1.0_c_float + real(entry, c_float), grid%depth_limit)
            grid%stuck(x, y, z) = modulo(entry, 2) == 0
        end do
        shape = field_atlas_shape(CITY)
        allocate (pixels(2, shape(1), shape(2), shape(3)))
        pixels = 0_c_int16_t
        do entry = 1, 4
            call field_tile_place(pixels, grid, probes(1, entry), probes(2, entry), probes(3, entry))
        end do
        ! Rücklesen: An der gerechneten Stelle steht die Kachel genau dieses Messpunkts.
        do entry = 1, 4
            x = probes(1, entry)
            y = probes(2, entry)
            z = probes(3, entry)
            at = field_tile_origin(CITY, x, y, z)
            call field_tile(grid%depth(:, :, x, y, z), grid%stuck(x, y, z), grid%depth_limit, tile)
            call check("Kachel an der gerechneten Stelle", &
                       all(pixels(:, at(1) + 1:at(1) + FIELD_SIDE, at(2) + 1:at(2) + FIELD_SIDE, at(3) + 1) == tile))
        end do
        ! Die Stelle des zweiten Messpunkts (18, 0, 0) hat keine Kachel bekommen.
        call check("andere Stellen bleiben leer", all(pixels(:, 19:18 + FIELD_SIDE, 1:FIELD_SIDE, 1) == 0_c_int16_t))
        call grid%unload()
    end subroutine check_atlas

    ! Meldung der Speichergrenze nur einmal: update_depth ruft start_depth in jedem Bild; ein Gitter über der Grenze
    ! darf die Zeile nicht 60-mal je Sekunde drucken. Der Zähler depth_refusals steht dafür, die Zeile selbst geht nach
    ! stdout (hier genau eine).
    subroutine check_refused()
        integer, parameter :: TOO_BIG(3) = [100, 10, 100]
        type(probe_grid) :: grid
        character(len=:), allocatable :: error
        real(c_float) :: start(3, 6)
        integer :: image

        start = 0.5_c_float
        call check("100.000 Messpunkte liegen über der Grenze", .not. probe_field_fits(TOO_BIG))
        call grid%create(TOO_BIG, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                         start, error)
        call check("Gitter über der Grenze angelegt", len(error) == 0)
        do image = 1, 10
            call grid%start_depth()
        end do
        call check("über der Grenze: kein Feld", .not. allocated(grid%depth))
        ! Zehn Bilder, zehn Ablehnungen — die Zeile selbst kommt nur beim ersten (Zählerstand 1), siehe start_depth.
        call check("Meldung nur beim ersten Mal, nicht je Bild", grid%depth_refusals == 10)
        call grid%unload()
        call check("Abräumen setzt den Merker zurück", grid%depth_refusals == 0)
    end subroutine check_refused

    subroutine check_grid_changes()
        type(probe_grid) :: grid
        character(len=:), allocatable :: error
        real(c_float) :: start(3, 6)
        real(c_float), allocatable :: values(:, :, :, :, :)
        integer :: left

        start = 0.5_c_float
        call grid%create([20, 2, 20], [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], start, error)
        call check("frisch kein Feld", .not. allocated(grid%depth) .and. grid%depth_left == 0)
        call grid%start_depth()
        call check("Start: alles offen", grid%depth_left == 800 .and. &
                   all(depth_mean_value(grid%depth, grid%depth_limit) == grid%depth_limit))
        call check("Start: Ring am Anfang", all(grid%ring_offset == 0) .and. grid%depth_whole)
        grid%depth_pending = .false.
        grid%depth(1, 1, 10, 1, 10) = depth_mean_byte(1.25_c_float, grid%depth_limit)
        grid%depth_left = 0
        call grid%touch_depth([10.0_c_float, 0.0_c_float, 10.0_c_float], 1.0_c_float)
        left = grid%depth_left
        ! Reichweite 3 + 1, je Achse Nummern 7 bis 16 in x und z (Ort 6 bis 15), y ganz.
        call check("Änderung nimmt nur die Umgebung", left > 0 .and. left < 800 .and. .not. grid%depth_pending(1, 1, 1) &
                   .and. grid%depth_pending(11, 1, 11))
        grid%depth_pending = .false.
        allocate (values, source=grid%values)
        call grid%shift([5, 0, 0], values, start)
        ! Ring (GI-3.2): Der Weltpunkt bleibt an seinem Platz stehen, der Versatz wandert; es wird nichts kopiert.
        call check("Ring verschiebt sich", all(grid%ring_offset == [5, 0, 0]))
        call check("Wert bleibt an seinem Platz", grid%depth(1, 1, 10, 1, 10) == depth_mean_byte(1.25_c_float, grid%depth_limit))
        ! Neue Zellen treten am hohen Ende ein (Fenster 16 bis 20, Plätze 1 bis 5) und tragen die offene Kachel.
        call check("Neues ist offen", grid%depth_pending(1, 1, 1) .and. grid%depth_pending(5, 1, 1))
        call check("neuer Platz ohne altes Feld", all(depth_mean_value(grid%depth(:, :, 5, :, :), grid%depth_limit) == &
                                                       grid%depth_limit) .and. .not. any(grid%stuck(5, :, :)))
        ! Fenster 11 bis 15 sind die alte Vorderkante, 1 bis 4 der neue Hinterrand; ihre Plätze im Ring sind 16 bis 20
        ! und 6 bis 9. Die Mitte (Fenster 5 bis 10, Plätze 10 bis 15) bleibt fertig.
        call check("Rand der alten Voxel ist offen", grid%depth_pending(16, 1, 1))
        call check("hinterer Rand ist offen", grid%depth_pending(6, 1, 1))
        call check("Mitte bleibt fertig", .not. grid%depth_pending(10, 1, 1) .and. grid%depth_left == count(grid%depth_pending))
        call grid%unload()
        call check("Abräumen nimmt das Feld", .not. allocated(grid%depth_pending) .and. grid%depth_left == 0 .and. &
                   all(grid%ring_offset == 0))
    end subroutine check_grid_changes

    ! GI-3.2: Das Feld ist ein Ring. Ein gerücktes Gitter zeigt dieselben Bytes je Weltpunkt wie ein frisch angelegtes
    ! (über das Rücklesen des Atlas verglichen, Kachel für Kachel); die Plätze, die neue Zellen übernehmen, tragen vor
    ! dem Nachrechnen die „offen“-Kachel, nicht mehr das Feld der ausgetretenen Zelle. Gegenprobe: Ohne diese Kachel
    ! stünde dort das alte Feld, und der Vergleich der Kacheln scheiterte.
    subroutine check_ring()
        integer, parameter :: COUNTS(3) = [20, 2, 20], SHIFT = 5
        type(probe_grid) :: moved_grid, fresh_grid, loaded_moved, loaded_fresh
        character(len=:), allocatable :: error
        real(c_float) :: start(3, 6)
        real(c_float), allocatable :: values(:, :, :, :, :)
        integer(c_int16_t), allocatable :: before(:, :, :, :), opened(:, :, :, :), after_moved(:, :, :, :), after_fresh(:, :, :, :)
        integer(c_int16_t) :: open_tile(2, FIELD_SIDE, FIELD_SIDE)
        integer(c_int8_t) :: open_depth(DEPTH_VALUES, DEPTH_TEXELS)
        integer :: shape(3), at_moved(3), at_fresh(3), x, y, z, world, slot_moved, slot_fresh, failures_before

        start = 0.5_c_float
        shape = field_atlas_shape(COUNTS)
        call moved_grid%create(COUNTS, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                               start, error)
        call check("Ring: Gitter angelegt", len(error) == 0)
        call moved_grid%start_depth()
        call fill_world(moved_grid, 0)
        allocate (before(2, shape(1), shape(2), shape(3)), opened(2, shape(1), shape(2), shape(3)))
        allocate (after_moved(2, shape(1), shape(2), shape(3)), after_fresh(2, shape(1), shape(2), shape(3)))
        call atlas_of(moved_grid, before)
        ! Die „offen“-Kachel: Abstand bis zur Grenze, nicht steckend.
        open_depth = depth_mean_byte(moved_grid%depth_limit, moved_grid%depth_limit)
        call field_tile(open_depth, .false., moved_grid%depth_limit, open_tile)
        ! Gegenprobe: Der Platz, den gleich der neue Weltpunkt 20 übernimmt, trägt jetzt noch das Feld des alten
        ! Weltpunkts 0. Ohne die offene Kachel beim Rücken bliebe genau dieses Feld stehen und die Prüfung scheiterte.
        call check("Gegenprobe: alter Platz trägt nicht die offene Kachel", &
                   tile_is_not(before, COUNTS, 1, 1, 1, open_tile))
        allocate (values, source=moved_grid%values)
        call moved_grid%shift([SHIFT, 0, 0], values, start)
        call atlas_of(moved_grid, opened)
        ! Plätze 1 bis 5 (Fenster 16 bis 20, Welt 20 bis 24) sind neu; jeder trägt jetzt die offene Kachel.
        do x = 1, SHIFT
            call check("Ring: neue Plätze tragen die offene Kachel", tile_is(opened, COUNTS, x, 1, 1, open_tile))
        end do
        ! Nicht alles ist offen — sonst prüfte der folgende Vergleich nur neu Gerechnetes. Gefüllt
        ! werden darum nur die offenen Plätze; die behaltenen tragen ihr Feld weiter, und der Vergleich mit dem frischen
        ! Gitter beweist, dass sie am richtigen Platz stehen und nur Offenes fehlte.
        call check("Ring: behaltene Kacheln bleiben (nicht alles offen)", moved_grid%depth_left > 0 .and. &
                   moved_grid%depth_left < product(COUNTS))
        call fill_pending(moved_grid, SHIFT)
        call check("Ring: nach dem Nachrechnen ist nichts mehr offen", moved_grid%depth_left == 0)
        call atlas_of(moved_grid, after_moved)
        call fresh_grid%create(COUNTS, [real(SHIFT, c_float), 0.0_c_float, 0.0_c_float], &
                               [1.0_c_float, 1.0_c_float, 1.0_c_float], start, error)
        call fresh_grid%start_depth()
        call fill_world(fresh_grid, SHIFT)
        call atlas_of(fresh_grid, after_fresh)
        failures_before = failures
        do z = 1, COUNTS(3)
            do y = 1, COUNTS(2)
                do world = SHIFT, SHIFT + COUNTS(1) - 1
                    slot_moved = modulo(world, COUNTS(1)) + 1
                    slot_fresh = world - SHIFT + 1
                    at_moved = field_tile_origin(COUNTS, slot_moved, y, z)
                    at_fresh = field_tile_origin(COUNTS, slot_fresh, y, z)
                    if (.not. all(after_moved(:, at_moved(1) + 1:at_moved(1) + FIELD_SIDE, &
                                                    at_moved(2) + 1:at_moved(2) + FIELD_SIDE, at_moved(3) + 1) == &
                                  after_fresh(:, at_fresh(1) + 1:at_fresh(1) + FIELD_SIDE, &
                                               at_fresh(2) + 1:at_fresh(2) + FIELD_SIDE, at_fresh(3) + 1))) &
                        failures = failures + 1
                end do
            end do
        end do
        call check("Ring: gerückt gleich frisch über den Atlas", failures == failures_before)
        ! Die Datei hält das Feld in Fensterordnung: Beide Gitter liegen am selben Ort (5), also müssen ihre
        ! geschriebenen Bytes gleich sein, obwohl die Plätze im Ring andere sind.
        call write_probes(PATH_RING, moved_grid%values, moved_grid%origin, moved_grid%spacing, error, moved_grid%depth, &
                          moved_grid%stuck, moved_grid%depth_limit, moved_grid%ring_offset)
        call check("Ring: Datei geschrieben", len(error) == 0)
        call write_probes(PATH_FRESH, fresh_grid%values, fresh_grid%origin, fresh_grid%spacing, error, fresh_grid%depth, &
                          fresh_grid%stuck, fresh_grid%depth_limit)
        call check("Ring: frische Datei geschrieben", len(error) == 0)
        call loaded_moved%load(PATH_RING, error)
        call check("Ring: Datei gelesen", len(error) == 0 .and. allocated(loaded_moved%depth))
        call loaded_fresh%load(PATH_FRESH, error)
        call check("Ring: frische Datei gelesen", len(error) == 0 .and. allocated(loaded_fresh%depth))
        if (allocated(loaded_moved%depth) .and. allocated(loaded_fresh%depth)) then
            call check("Ring: Datei in Fensterordnung", all(loaded_moved%depth == loaded_fresh%depth) .and. &
                       all(loaded_moved%stuck .eqv. loaded_fresh%stuck))
        else
            call check("Ring: Datei in Fensterordnung", .false.)
        end if
        call moved_grid%unload()
        call fresh_grid%unload()
    end subroutine check_ring

    ! Füllt nur die offenen Plätze eines Gitters mit dem Feld des Weltindex; die übrigen tragen ihr Feld weiter. So
    ! beweist der Vergleich mit dem frisch angelegten Gitter, dass Behaltenes am richtigen Platz steht.
    subroutine fill_pending(grid, ab)
        type(probe_grid), intent(inout) :: grid
        integer, intent(in) :: ab

        integer :: x, y, z, world, basis
        real(c_float) :: value(DEPTH_VALUES, DEPTH_TEXELS)

        do z = 1, grid%counts(3)
            do y = 1, grid%counts(2)
                do x = 1, grid%counts(1)
                    if (.not. grid%depth_pending(x, y, z)) cycle
                    world = ab + modulo(x - 1 - grid%ring_offset(1), grid%counts(1))
                    basis = modulo(37 * world + 11 * y + 3 * z, 97)
                    value(1, :) = 0.01_c_float * real(basis, c_float)
                    value(2, :) = 0.01_c_float * real(modulo(basis + 13, 97), c_float)
                    grid%depth(1, :, x, y, z) = depth_mean_byte(value(1, :), grid%depth_limit)
                    grid%depth(2, :, x, y, z) = depth_spread_byte(value(2, :), grid%depth_limit)
                    grid%stuck(x, y, z) = modulo(world + y + z, 5) == 0
                    grid%depth_pending(x, y, z) = .false.
                end do
            end do
        end do
        grid%depth_left = 0
    end subroutine fill_pending

    ! Füllt ein Gitter mit einem Feld, das nur am Weltindex hängt: Gerückt und frisch müssen dieselben Bytes tragen.
    ! ab ist der Weltindex des ersten Platzes (der Ringversatz wird mitgerechnet).
    subroutine fill_world(grid, ab)
        type(probe_grid), intent(inout) :: grid
        integer, intent(in) :: ab

        integer :: x, y, z, world, basis
        real(c_float) :: value(DEPTH_VALUES, DEPTH_TEXELS)

        do z = 1, grid%counts(3)
            do y = 1, grid%counts(2)
                do x = 1, grid%counts(1)
                    ! Platz x im Fenster gehört zum Weltindex ab + x - 1; der Ringversatz bildet ihn auf den Platz ab.
                    world = ab + modulo(x - 1 - grid%ring_offset(1), grid%counts(1))
                    basis = modulo(37 * world + 11 * y + 3 * z, 97)
                    value(1, :) = 0.01_c_float * real(basis, c_float)
                    value(2, :) = 0.01_c_float * real(modulo(basis + 13, 97), c_float)
                    grid%depth(1, :, x, y, z) = depth_mean_byte(value(1, :), grid%depth_limit)
                    grid%depth(2, :, x, y, z) = depth_spread_byte(value(2, :), grid%depth_limit)
                    grid%stuck(x, y, z) = modulo(world + y + z, 5) == 0
                    grid%depth_pending(x, y, z) = .false.
                end do
            end do
        end do
        grid%depth_left = 0
    end subroutine fill_world

    ! settle_field schickt aufeinanderfolgende Kacheln einer Atlaszeile als ein Rechteck und rechnet
    ! die „offen“-Kachel einmal. Der Test liest den Übergabepuffer zeilenweise wie der Upload.
    subroutine check_pack()
        integer, parameter :: COUNTS(3) = [7, 2, 5], TOTAL = 15
        type(probe_grid) :: grid
        type(field_run), allocatable :: runs(:)
        character(len=:), allocatable :: error
        real(c_float) :: start(3, 6)
        integer(c_int16_t), allocatable :: packed(:), rectangle(:, :, :)
        integer(c_int16_t) :: tile(2, FIELD_SIDE, FIELD_SIDE), open_tile(2, FIELD_SIDE, FIELD_SIDE)
        integer(c_int8_t) :: open_depth(DEPTH_VALUES, DEPTH_TEXELS)
        integer :: x, y, z, entry, found, run, basis, width, offset, values, column

        start = 0.5_c_float
        call grid%create(COUNTS, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                         start, error)
        call grid%start_depth()
        ! Ein Feld, das nur am Platz hängt; ein Teil der Plätze ist geändert, ein Teil davon noch offen.
        do z = 1, COUNTS(3)
            do y = 1, COUNTS(2)
                do x = 1, COUNTS(1)
                    basis = modulo(29 * x + 13 * y + 7 * z, 89)
                    grid%depth(1, :, x, y, z) = depth_mean_byte(0.02_c_float * real(basis, c_float), grid%depth_limit)
                    grid%depth(2, :, x, y, z) = depth_spread_byte(0.04_c_float * real(basis, c_float), grid%depth_limit)
                    grid%stuck(x, y, z) = modulo(basis, 11) == 0
                end do
            end do
        end do
        allocate (grid%field_dirty(COUNTS(1), COUNTS(2), COUNTS(3)))
        grid%field_dirty = .false.
        do x = 1, 7
            grid%field_dirty(x, 1, 1) = .true.
        end do
        do x = 3, 5
            grid%field_dirty(x, 2, 1) = .true.
        end do
        grid%field_dirty(2, 1, 2) = .true.
        do x = 4, 6
            grid%field_dirty(x, 1, 2) = .true.
        end do
        grid%field_dirty(7, 2, 3) = .true.
        ! Die ganze erste Zeile trägt die „offen“-Kachel; die übrigen Plätze tragen ihr gerechnetes Feld.
        open_depth = depth_mean_byte(grid%depth_limit, grid%depth_limit)
        do x = 1, 7
            grid%depth(1, :, x, 1, 1) = open_depth(1, :)
            grid%depth(2, :, x, 1, 1) = open_depth(2, :)
            grid%stuck(x, 1, 1) = .false.
        end do
        call field_tile(open_depth, .false., grid%depth_limit, open_tile)

        allocate (packed(2 * FIELD_SIDE**2 * TOTAL))
        packed = 0_c_int16_t
        call pack_dirty_tiles(grid, packed, runs)
        call check("Packen: Zahl der Läufe", size(runs) == 5)
        call check("Packen: Läufe decken alle geänderten Plätze", sum(runs%tiles) == TOTAL)
        call check("Packen: jeder Lauf beginnt, wo der vorige endet", runs(1)%first_entry == 1 .and. &
                   all([(runs(run)%first_entry, run=2, size(runs))] == &
                       [(runs(run - 1)%first_entry + runs(run - 1)%tiles, run=2, size(runs))]))
        found = 0
        do run = 1, size(runs)
            width = FIELD_SIDE * runs(run)%tiles
            offset = (runs(run)%first_entry - 1) * 2 * FIELD_SIDE**2
            values = 2 * width * FIELD_SIDE
            rectangle = reshape(packed(offset + 1:offset + values), [2, width, FIELD_SIDE])
            y = runs(run)%first(2)
            z = runs(run)%first(3)
            do entry = 0, runs(run)%tiles - 1
                x = runs(run)%first(1) + entry
                column = entry * FIELD_SIDE + 1
                call field_tile(grid%depth(:, :, x, y, z), grid%stuck(x, y, z), grid%depth_limit, tile)
                if (all(rectangle(:, column:column + FIELD_SIDE - 1, :) == tile)) found = found + 1
            end do
        end do
        call check("Packen: Byte für Byte wie Kachel für Kachel", found == TOTAL)
        call field_tile(grid%depth(:, :, 3, 2, 1), grid%stuck(3, 2, 1), grid%depth_limit, tile)
        call check("Packen: gerechneter Platz unterscheidet sich von offener Kachel", any(tile /= open_tile))
        ! Läufe bleiben in einer Atlaszeile: Ziel passt in die Textur, und die x des Laufs sind aufeinanderfolgend.
        do run = 1, size(runs)
            x = runs(run)%first(1)
            call check("Packen: Ziel des Laufs am gerechneten Ort", &
                       all(runs(run)%at == field_tile_origin(COUNTS, x, runs(run)%first(2), runs(run)%first(3))))
            call check("Packen: Lauf bleibt in der Atlaszeile", &
                       runs(run)%at(1) + runs(run)%tiles * FIELD_SIDE <= 2048)
        end do
        deallocate (grid%field_dirty)
        call grid%unload()
    end subroutine check_pack

    ! Die ganze Atlastextur eines Gitters im Hauptspeicher, wie field_atlas_pixels sie baut.
    subroutine atlas_of(grid, pixels)
        type(probe_grid), intent(in) :: grid
        integer(c_int16_t), intent(out) :: pixels(:, :, :, :)

        integer :: x, y, z

        pixels = 0_c_int16_t
        do z = 1, grid%counts(3)
            do y = 1, grid%counts(2)
                do x = 1, grid%counts(1)
                    call field_tile_place(pixels, grid, x, y, z)
                end do
            end do
        end do
    end subroutine atlas_of

    ! Die Kachel eines Platzes aus der ganzen Atlastextur.
    subroutine tile_of(pixels, counts, x, y, z, tile)
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        integer, intent(in) :: counts(3), x, y, z
        integer(c_int16_t), intent(out) :: tile(2, FIELD_SIDE, FIELD_SIDE)

        integer :: at(3)

        at = field_tile_origin(counts, x, y, z)
        tile = pixels(:, at(1) + 1:at(1) + FIELD_SIDE, at(2) + 1:at(2) + FIELD_SIDE, at(3) + 1)
    end subroutine tile_of

    logical function tile_is(pixels, counts, x, y, z, tile) result(same)
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        integer, intent(in) :: counts(3), x, y, z
        integer(c_int16_t), intent(in) :: tile(2, FIELD_SIDE, FIELD_SIDE)

        integer(c_int16_t) :: here(2, FIELD_SIDE, FIELD_SIDE)

        call tile_of(pixels, counts, x, y, z, here)
        same = all(here == tile)
    end function tile_is

    logical function tile_is_not(pixels, counts, x, y, z, tile) result(different)
        integer(c_int16_t), intent(in) :: pixels(:, :, :, :)
        integer, intent(in) :: counts(3), x, y, z
        integer(c_int16_t), intent(in) :: tile(2, FIELD_SIDE, FIELD_SIDE)

        different = .not. tile_is(pixels, counts, x, y, z, tile)
    end function tile_is_not

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program probe_depth_check
