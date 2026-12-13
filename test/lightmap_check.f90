! Area: light
! Modultest für das Vorberechnen von Lichtkarten: Dreiecke auf die Bildpunkte einer Karte legen, glätten, Ränder füllen
! und als Bytes ablegen (lightmap_raster), das Licht an Stellen auf Flächen (bake_texels in light_bake) an Fällen, die
! sich ausrechnen lassen, und die Liste vorberechneter Karten (lightmap_swaps).
program lightmap_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t
    use :: light_bake, only: bake_texels, bake_world
    use :: lightmap_raster, only: soften, spread_borders, texel_spots, to_srgb_byte
    use :: lightmap_swaps, only: clear_lightmap_swaps, lightmap_swap, load_lightmap_swaps, swapped_lightmap, write_lightmap_swaps
    use :: ray_scene, only: traced_scene
    implicit none

    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, &
                                                          0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0], [4, 4])
    real(c_float), parameter :: UP(3) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    character(len=*), parameter :: LIST = "build/lightmap_check_list.txt"
    type(texel_spots) :: spots
    type(traced_scene) :: nothing, ground, roofed
    type(bake_world) :: world
    type(lightmap_swap) :: entries(2)
    logical :: claimed(4, 4), valid(3, 3), lost(2), found
    real(c_float) :: corner(3, 3), normals(3, 3), uv(2, 3), image(3, 3, 3), direct(3, 2), indirect(3, 2), sun(3)
    real(c_float) :: positions(3, 2), spot_normals(3, 2), expected, scale, squared
    character(len=:), allocatable :: error, path
    integer :: failures, i, listed

    failures = 0

    ! Ein Dreieck über die halbe Karte von 4 mal 4 Bildpunkten: Es bekommt die zehn Bildpunkte, deren Mitte in ihm
    ! liegt; das zweite die übrigen sechs, keiner doppelt.
    claimed = .false.
    corner = reshape([0.0, 0.0, 0.0, 0.0, 0.0, 4.0, 4.0, 0.0, 0.0], [3, 3])
    normals = spread(UP, 2, 3)
    uv = reshape([0.0, 0.0, 0.0, 1.0, 1.0, 0.0], [2, 3])
    call spots%add_triangle(4, 4, uv, corner, normals, claimed)
    call check("das halbe Bild: zehn Bildpunkte", spots%count == 10 .and. count(claimed) == 10)
    call check("der erste liegt bei (0,5 0 0,5) mit Normale nach oben", &
               all(spots%pixel(:, 1) == [1, 1]) .and. all(abs(spots%position(:, 1) - [0.5, 0.0, 0.5]) < 1.0e-5) &
               .and. all(abs(spots%normal(:, 1) - UP) < 1.0e-5))
    corner = reshape([4.0, 0.0, 0.0, 0.0, 0.0, 4.0, 4.0, 0.0, 4.0], [3, 3])
    uv = reshape([1.0, 0.0, 0.0, 1.0, 1.0, 1.0], [2, 3])
    call spots%add_triangle(4, 4, uv, corner, normals, claimed)
    call check("das zweite Dreieck nimmt den Rest", spots%count == 16 .and. all(claimed))
    call check("auch seine Stellen liegen in der Ebene der Flächen", all(abs(spots%position(2, :16)) < 1.0e-5) &
               .and. all(abs(spots%position(1, :16) - (real(spots%pixel(1, :16), c_float) - 0.5)) < 1.0e-4) &
               .and. all(abs(spots%position(3, :16) - (real(spots%pixel(2, :16), c_float) - 0.5)) < 1.0e-4))
    ! Normalen, die von der Fläche weg zeigen, ersetzt die Normale des Dreiecks; ein Dreieck außerhalb zählt nicht.
    claimed = .false.
    spots%count = 0
    call spots%add_triangle(4, 4, uv, corner, -normals, claimed)
    ! Für sich allein bekommt auch das zweite Dreieck die vier Bildpunkte, deren Mitte genau auf der gemeinsamen Kante liegt.
    call check("verkehrte Normalen der Ecken: es gilt die der Fläche", spots%count == 10 .and. all(abs(spots%normal(:, 1) - UP) < 1.0e-5))
    call spots%add_triangle(4, 4, uv + 2.0_c_float, corner, normals, claimed)
    call check("außerhalb des Bilds entsteht nichts", spots%count == 10)

    ! Glätten: Gleichmäßiges bleibt, ein heller Punkt verteilt sich auf gültige Nachbarn, Ungültiges bleibt stehen.
    image = 2.0_c_float
    valid = .true.
    call soften(image, valid)
    call check("Glätten lässt Gleichmäßiges stehen", all(abs(image - 2.0_c_float) < 1.0e-6))
    image = 0.0_c_float
    image(:, 2, 2) = 16.0_c_float
    valid(1, 1) = .false.
    image(:, 1, 1) = 7.0_c_float
    call soften(image, valid)
    call check("ein heller Punkt verteilt sich", all(abs(image(:, 2, 2) - 16.0 * 4.0 / 15.0) < 1.0e-4) .and. all(image(:, 3, 2) > 0.0))
    call check("Ungültiges bleibt, wie es war", all(image(:, 1, 1) == 7.0_c_float))
    ! Ränder: Von einem gültigen Punkt in der Mitte wächst das Bild in einer Runde bis in die Ecken.
    image = 0.0_c_float
    image(:, 2, 2) = 5.0_c_float
    valid = .false.
    valid(2, 2) = .true.
    call spread_borders(image, valid, 1)
    call check("der Rand wächst um eine Reihe", all(valid) .and. all(abs(image - 5.0_c_float) < 1.0e-6))

    call check("Bytes einer sRGB-Textur", to_srgb_byte(0.0_c_float) == 0_c_int8_t .and. to_srgb_byte(1.0_c_float) == -1_c_int8_t &
               .and. to_srgb_byte(2.0_c_float) == -1_c_int8_t .and. to_srgb_byte(0.2140_c_float) == 127_c_int8_t &
               .and. to_srgb_byte(0.5_c_float) == int(188 - 256, c_int8_t))

    ! Licht an einer Stelle: unter offenem Himmel das Umgebungslicht, in der Sonne dazu Sonne mal Kosinus.
    allocate (world%surfaces(1), world%images(0))
    world%sky%sky = .false.
    world%sky%ambient = [0.2_c_float, 0.3_c_float, 0.4_c_float]
    sun = [0.3_c_float, 0.8_c_float, 0.2_c_float]
    world%sky%sun_direction = sun / norm2(sun)
    world%sky%sun_color = [2.0_c_float, 1.5_c_float, 1.0_c_float]
    call nothing%build()
    positions(:, 1) = [0.0_c_float, 0.0_c_float, 0.0_c_float]
    positions(:, 2) = [3.0_c_float, 0.0_c_float, 1.0_c_float]
    spot_normals = spread(UP, 2, 2)
    call bake_texels(nothing, world, positions, spot_normals, [1, 2], 64, .false., direct, indirect, lost)
    call check("offener Himmel: das Umgebungslicht", all(abs(indirect - spread(world%sky%ambient, 2, 2)) < 1.0e-5) .and. .not. any(lost))
    call check("Sonne mal Kosinus", all(abs(direct - spread(world%sky%sun_color * world%sky%sun_direction(2), 2, 2)) < 1.0e-5))
    ! Unter einem Dach (Vorderseite nach unten) bleibt die Sonne aus und der Himmel verdeckt.
    call roofed%add(reshape([-50.0, 3.0, -50.0, 50.0, 3.0, -50.0, 50.0, 3.0, 50.0, -50.0, 3.0, 50.0], [3, 4]), &
                    int([0, 1, 2, 0, 2, 3], c_int32_t), IDENTITY, 1)
    call roofed%build()
    world%surfaces(1)%color = 0.0_c_float
    call bake_texels(roofed, world, positions, spot_normals, [1, 2], 256, .false., direct, indirect, lost)
    call check("unter einem Dach keine Sonne", all(direct == 0.0_c_float))
    call check("und nur der Himmel, der am Dach vorbei zu sehen ist", all(indirect(1, :) < 0.05_c_float * world%sky%ambient(1)))
    ! Eine Lampe zwei Meter über der ersten Stelle: mit lamp_direct genau ihre Farbe mal Abnahme mal Kosinus.
    call world%lamps%set(reshape([0.0_c_float, 2.0_c_float, 0.0_c_float], [3, 1]), reshape([10.0_c_float, 8.0_c_float, 6.0_c_float], [3, 1]), &
                         [20.0_c_float], reshape(-UP, [3, 1]), reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1)
    world%sky%sun_color = 0.0_c_float
    call bake_texels(roofed, world, positions, spot_normals, [1, 2], 16, .false., direct, indirect, lost)
    call check("ohne lamp_direct zählt die Lampe an der Stelle nicht", all(direct == 0.0_c_float))
    call bake_texels(roofed, world, positions, spot_normals, [1, 2], 16, .true., direct, indirect, lost)
    squared = (2.0_c_float - 1.0e-3_c_float)**2
    expected = (1.0_c_float - (squared / 400.0_c_float)**2)**2 / (1.0_c_float + squared)
    call check("mit lamp_direct: Farbe mal Abnahme mal Kosinus", all(abs(direct(:, 1) - [10.0, 8.0, 6.0] * expected) < 1.0e-3))
    call check("schräg daneben weniger", all(direct(:, 2) < 0.5_c_float * direct(:, 1)) .and. all(direct(:, 2) > 0.0_c_float))
    ! Eine Stelle unter dem Boden sieht nur Rückseiten: verloren.
    call ground%add(reshape([-50.0, 0.0, -50.0, -50.0, 0.0, 50.0, 50.0, 0.0, 50.0, 50.0, 0.0, -50.0], [3, 4]), &
                    int([0, 1, 2, 0, 2, 3], c_int32_t), IDENTITY, 1)
    call ground%build()
    positions(:, 1) = [0.0_c_float, -0.5_c_float, 0.0_c_float]
    positions(:, 2) = [0.0_c_float, 0.5_c_float, 0.0_c_float]
    call bake_texels(ground, world, positions, spot_normals, [1, 2], 64, .false., direct, indirect, lost)
    call check("unter dem Boden verloren, darüber nicht", lost(1) .and. .not. lost(2))

    ! Die Liste vorberechneter Karten: geschrieben, gelesen, gefragt, geleert.
    entries(1) = lightmap_swap("assets/models/a light.png", "build/x/lightmap_1.png", 2.5_c_float)
    entries(2) = lightmap_swap("level.glb#image7", "build/x/lightmap_2.png", 0.75_c_float)
    call write_lightmap_swaps(LIST, entries, error)
    call check("Liste geschrieben", len(error) == 0)
    call load_lightmap_swaps(LIST, listed, error)
    call check("Liste gelesen", len(error) == 0 .and. listed == 2)
    found = swapped_lightmap("level.glb#image7", path, scale)
    call check("ein Eintrag nennt Bild und Faktor", found .and. path == "build/x/lightmap_2.png" .and. abs(scale - 0.75_c_float) < 1.0e-4)
    found = swapped_lightmap("assets/models/a light.png", path, scale)
    call check("auch mit Leerzeichen im Namen", found .and. path == "build/x/lightmap_1.png" .and. abs(scale - 2.5_c_float) < 1.0e-4)
    call check("ein fremder Name nicht", .not. swapped_lightmap("anderes.png", path, scale))
    call load_lightmap_swaps("build/gibt_es_nicht.txt", listed, error)
    call check("eine fehlende Liste ist ein Fehler und lässt die alte stehen", len(error) > 0 &
               .and. swapped_lightmap("level.glb#image7", path, scale))
    ! Ein Faktor, der keine Zahl ist (NaN, Inf, Überlauf einer Riesenzahl): Die Datei wird abgelehnt, und die alte
    ! Liste bleibt stehen. Ein NaN-Faktor käme sonst durch die Prüfung „<= 0“ und verdürbe jede Karte, die ihn nutzt.
    call raw_list(LIST, [character(len=64) :: "NaN" // achar(9) // "bild.png" // achar(9) // "karte.png"])
    call load_lightmap_swaps(LIST, listed, error)
    call check("Faktor NaN abgelehnt", len(error) > 0 &
               .and. swapped_lightmap("level.glb#image7", path, scale))
    call raw_list(LIST, [character(len=64) :: "Inf" // achar(9) // "bild.png" // achar(9) // "karte.png"])
    call load_lightmap_swaps(LIST, listed, error)
    call check("Faktor Inf abgelehnt", len(error) > 0)
    call raw_list(LIST, [character(len=64) :: "1e39" // achar(9) // "bild.png" // achar(9) // "karte.png"])
    call load_lightmap_swaps(LIST, listed, error)
    call check("Faktor über dem Wertebereich abgelehnt", len(error) > 0)
    call raw_list(LIST, [character(len=64) :: "zwei" // achar(9) // "bild.png" // achar(9) // "karte.png"])
    call load_lightmap_swaps(LIST, listed, error)
    call check("Faktor keiner Zahl abgelehnt", len(error) > 0)
    call raw_list(LIST, [character(len=64) :: "1.5" // achar(9) // "bild.png" // achar(9) // "karte.png"])
    call load_lightmap_swaps(LIST, listed, error)
    call check("gültiger Faktor wieder angenommen", len(error) == 0 .and. listed == 1 &
               .and. swapped_lightmap("karte.png", path, scale))
    call check("gültiger Faktor kommt unverändert an", scale == 1.5_c_float)
    call clear_lightmap_swaps()
    call check("geleert", .not. swapped_lightmap("level.glb#image7", path, scale))
    open (newunit=i, file=LIST, status="old")
    close (i, status="delete")

    if (failures > 0) then
        print '(a, i0, a)', "lightmap_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "lightmap_check: alle Prüfungen bestanden"

contains

    ! Schreibt Zeilen unverändert in die Liste (für verdorbene Angaben, die der Schreiber so nie erzeugt).
    subroutine raw_list(path, lines)
        character(len=*), intent(in) :: path
        character(len=*), intent(in) :: lines(:)

        integer :: unit, status, i

        open (newunit=unit, file=path, status="replace", action="write", iostat=status)
        do i = 1, size(lines)
            write (unit, '(a)') trim(lines(i))
        end do
        close (unit)
    end subroutine raw_list

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program lightmap_check
