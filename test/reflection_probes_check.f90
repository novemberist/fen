! Area: light
! Modultest für reflection_probes und das Backen (light_bake%bake_cube_row): Prüfung der Proben und Würfel (auch kaputte
! Dateien), Parallaxe, Stufe, Bedeckung und Mischen handgerechnet, Halbwerte, Kette und Datei, Backen an ausrechenbaren
! Fällen und unabhängig von der Verteilung auf Threads, stabile Zahl je Würfel und Zeile von baked.txt.
program reflection_probes_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
    use :: images, only: decoded_image, decode_bytes
    use :: light_bake, only: bake_cube_row, bake_world
    use :: mip_format, only: half_value
    use :: parallel, only: thread_count
    use :: ray_scene, only: traced_scene
    use :: reflection_probes
    implicit none

    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, &
                                                          0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0], [4, 4])
    real(c_float), parameter :: CLOSE = 1.0e-5_c_float
    type(reflection_probe) :: good, bad
    type(reflection_probe), allocatable :: known(:)
    integer :: failures

    failures = 0
    good%number = 1
    good%center = [0.0, 3.0, 0.0]
    good%low = [-8.0, 0.0, -6.0]
    good%high = [8.0, 6.0, 6.0]
    good%edge = 128
    good%cube = "path"
    allocate (known(0))

    call check_refusals()
    call check_kernels()
    call check_pick()
    call check_half()
    call check_file()
    call check_bake()
    call check_records()

    if (failures > 0) then
        print '(a, i0, a)', "reflection_probes_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "reflection_probes_check: alle Prüfungen bestanden"

contains

    subroutine check_refusals()
        integer :: k

        call check("gültige Probe", probe_refusal(good, known) == 0)
        bad = good; bad%number = 0
        call check("Nummer null", probe_refusal(bad, known) == REFUSED_NUMBER)
        call check("Nummer doppelt", probe_refusal(good, [good]) == REFUSED_TWICE)
        bad = good; bad%center(1) = ieee_value(1.0_c_float, ieee_quiet_nan)
        call check("NaN", probe_refusal(bad, known) == REFUSED_NOT_FINITE)
        bad = good; bad%high(2) = ieee_value(1.0_c_float, ieee_positive_inf)
        call check("Unendlich", probe_refusal(bad, known) == REFUSED_NOT_FINITE)
        bad = good; bad%low(3) = bad%high(3)
        call check("Hülle leer", probe_refusal(bad, known) == REFUSED_HULL)
        bad = good; bad%center(1) = 9.0_c_float
        call check("Mittelpunkt draußen", probe_refusal(bad, known) == REFUSED_OUTSIDE)
        bad = good; bad%edge = 100
        call check("keine Zweierpotenz", probe_refusal(bad, known) == REFUSED_SIZE)
        bad = good; bad%edge = 16
        call check("zu klein", probe_refusal(bad, known) == REFUSED_SIZE)
        bad = good; bad%edge = 512
        call check("zu groß", probe_refusal(bad, known) == REFUSED_SIZE)
        bad = good; bad%blend = 1.5_c_float
        call check("blend", probe_refusal(bad, known) == REFUSED_BLEND)
        bad = good; bad%weight = 0.0_c_float
        call check("weight", probe_refusal(bad, known) == REFUSED_WEIGHT)
        bad = good; bad%cube = ""
        call check("Pfad leer", probe_refusal(bad, known) == REFUSED_PATH)
        bad = good; bad%cube = "a" // achar(10) // "b"
        call check("Steuerzeichen", probe_refusal(bad, known) == REFUSED_PATH)
        bad = good; bad%cube = repeat("x", PROBE_MAX_PATH + 1)
        call check("Pfad zu lang", probe_refusal(bad, known) == REFUSED_PATH)
        bad = good
        deallocate (known)
        allocate (known(MAX_REFLECTION_PROBES))
        known%number = [(k + 1, k=1, MAX_REFLECTION_PROBES)]
        call check("volle Tabelle", probe_refusal(bad, known) == REFUSED_FULL)
        deallocate (known)
        allocate (known(0))
        call check("Stufen 128", chain_levels(128) == 8)
        call check("Stufen 32", chain_levels(32) == 6)
    end subroutine check_refusals

    subroutine check_kernels()
        real(c_float) :: d(3), expected(3), low(3), high(3)

        low = [-8.0_c_float, 0.0_c_float, -6.0_c_float]
        high = [8.0_c_float, 6.0_c_float, 6.0_c_float]
        ! Von (4, 0, 0) nach oben: Austritt bei (4, 6, 0); von der Probe (0, 3, 0) gesehen (4, 3, 0)/5.
        d = probe_parallax([4.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                           [0.0_c_float, 3.0_c_float, 0.0_c_float], low, high)
        expected = [0.8_c_float, 0.6_c_float, 0.0_c_float]
        call check("Parallaxe nach oben", all(abs(d - expected) < CLOSE))
        ! Schräg: Richtung (1, 1, 0)/√2 von (0, 0, 0): erst y = 6 bei x = 6; Probe (0, 3, 0): (6, 3, 0)/√45.
        d = probe_parallax([0.0_c_float, 0.0_c_float, 0.0_c_float], [sqrt(0.5_c_float), sqrt(0.5_c_float), 0.0_c_float], &
                           [0.0_c_float, 3.0_c_float, 0.0_c_float], low, high)
        expected = [6.0_c_float, 3.0_c_float, 0.0_c_float] / sqrt(45.0_c_float)
        call check("Parallaxe schräg", all(abs(d - expected) < CLOSE))
        ! Von außerhalb an der Hülle vorbei: bleibt r.
        expected = [0.0_c_float, 0.0_c_float, 1.0_c_float]
        d = probe_parallax([9.0_c_float, 3.0_c_float, 0.0_c_float], expected, [0.0_c_float, 3.0_c_float, 0.0_c_float], low, high)
        call check("Parallaxe verfehlt die Hülle", all(abs(d - expected) < CLOSE))
        ! Von außerhalb hinein.
        d = probe_parallax([9.0_c_float, 3.0_c_float, 0.0_c_float], [-1.0_c_float, 0.0_c_float, 0.0_c_float], &
                           [0.0_c_float, 3.0_c_float, 0.0_c_float], low, high)
        expected = [-1.0_c_float, 0.0_c_float, 0.0_c_float]
        call check("Parallaxe von außen", all(abs(d - expected) < CLOSE))

        call check("Stufe glatt", abs(probe_lod(1.0_c_float, 7.0_c_float, 7.0_c_float)) < CLOSE)
        call check("Stufe halb", abs(probe_lod(0.5_c_float, 7.0_c_float, 7.0_c_float) - 3.5_c_float) < CLOSE)
        call check("Stufe rau", abs(probe_lod(0.05_c_float, 7.0_c_float, 7.0_c_float) - 6.65_c_float) < CLOSE)
        call check("kürzere Kette liegt hinten", abs(probe_lod(0.5_c_float, 6.0_c_float, 7.0_c_float) - 4.0_c_float) < CLOSE)

        ! Rauer Metallboden: unabhängig vom Blick; Dielektrikum: f0 senkrecht, streifend die Glätte.
        call check("Metall senkrecht", abs(probe_reflectance(0.8_c_float, 0.4_c_float, 1.0_c_float) - 0.8_c_float) < CLOSE)
        call check("Metall streifend", abs(probe_reflectance(0.8_c_float, 0.4_c_float, 0.0_c_float) - 0.8_c_float) < CLOSE)
        call check("Dielektrikum senkrecht", abs(probe_reflectance(0.04_c_float, 0.4_c_float, 1.0_c_float) - 0.04_c_float) < CLOSE)
        call check("Dielektrikum streifend", abs(probe_reflectance(0.04_c_float, 0.4_c_float, 0.0_c_float) - 0.4_c_float) < CLOSE)
        call check("Dielektrikum halb", abs(probe_reflectance(0.04_c_float, 0.4_c_float, 0.5_c_float) - 0.05125_c_float) < CLOSE)
        call check("Anlaufen", abs(probe_fade(0.075_c_float) - 0.5_c_float) < CLOSE .and. probe_fade(0.05_c_float) <= 0.0_c_float &
                   .and. abs(probe_fade(0.3_c_float) - 1.0_c_float) < CLOSE)
        call check("innen 1", abs(probe_cover([0.0, 1.0, 0.0], low, high, 0.25_c_float, 0.0_c_float) - 1.0_c_float) < CLOSE)
        ! 2 außerhalb in x, Hülle 16 breit, Übergang 4: 1 - 2/4.
        call check("Übergang halb", abs(probe_cover([10.0, 1.0, 0.0], low, high, 0.25_c_float, 0.0_c_float) - 0.5_c_float) < CLOSE)
        call check("Übergang Ende", probe_cover([12.0, 1.0, 0.0], low, high, 0.25_c_float, 0.0_c_float) <= 0.0_c_float)
        call check("harte Kante drinnen", probe_cover([8.0, 1.0, 0.0], low, high, 0.0_c_float, 0.0_c_float) > 0.5_c_float)
        call check("harte Kante draußen", probe_cover([8.1, 1.0, 0.0], low, high, 0.0_c_float, 0.0_c_float) <= 0.0_c_float)
        call check("Haut hält den Boden drinnen", probe_cover([0.0, -0.01, 0.0], low, high, 0.0_c_float, 0.02_c_float) > 0.5_c_float)
    end subroutine check_kernels

    subroutine check_pick()
        real(c_float) :: rows(4, PROBE_ROWS, 3), expected, near_second, far_second, n(3), p(3), mix, share
        integer :: first, second
        type(reflection_probe) :: a

        n = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        p = 0.0_c_float
        a = good
        a%low = [-20.0_c_float, 0.0_c_float, -20.0_c_float]
        a%high = [20.0_c_float, 8.0_c_float, 20.0_c_float]
        a%center = [0.0_c_float, 2.0_c_float, 0.0_c_float]
        rows(:, :, 1) = pack_probe(a)
        call probe_pick(p, n, 0.0_c_float, rows(:, :, :1), first, second, mix, share)
        call check("eine Probe", first == 1 .and. second == 0 .and. mix == 0.0_c_float .and. abs(share - 1.0_c_float) < CLOSE)
        ! Zweite in 4 m Höhe: Gewichte 1/(4 + 0,01) und 1/(16 + 0,01).
        a%center = [0.0_c_float, 4.0_c_float, 0.0_c_float]
        rows(:, :, 2) = pack_probe(a)
        call probe_pick(p, n, 0.0_c_float, rows(:, :, :2), first, second, mix, share)
        expected = (1.0_c_float / 16.01_c_float) / (1.0_c_float / 4.01_c_float + 1.0_c_float / 16.01_c_float)
        call check("zwei Proben: nächste führt", first == 1 .and. second == 2 .and. abs(mix - expected) < CLOSE)
        ! Eine Probe hinter der Fläche zählt kaum, aber nicht null.
        a%center = [0.0_c_float, 2.0_c_float, 0.0_c_float]
        rows(:, :, 1) = pack_probe(a)
        call probe_pick(p, -n, 0.0_c_float, rows(:, :, :1), first, second, mix, share)
        call check("abgewandt trägt sie allein", first == 1 .and. abs(share - 1.0_c_float) < CLOSE)
        ! Eine dritte Probe erscheint ohne Sprung: Kurz vor und kurz nach dem Wechsel auf Platz 2 ist deren Anteil fast 0.
        a%center = [0.0_c_float, 2.0_c_float, 0.0_c_float]
        rows(:, :, 1) = pack_probe(a)
        a%center = [0.0_c_float, 4.0_c_float, 0.0_c_float]
        rows(:, :, 2) = pack_probe(a)
        a%center = [0.0_c_float, 4.0_c_float, 0.0_c_float]
        a%weight = 1.001_c_float
        rows(:, :, 3) = pack_probe(a)
        call probe_pick(p, n, 0.0_c_float, rows, first, second, near_second, share)
        a%weight = 0.999_c_float
        rows(:, :, 3) = pack_probe(a)
        call probe_pick(p, n, 0.0_c_float, rows, first, second, far_second, share)
        call check("dritte Probe ohne Sprung", near_second < 0.001_c_float .and. far_second < 0.001_c_float)
    end subroutine check_pick

    subroutine check_half()
        real(c_float), parameter :: VALUES(7) = [0.5_c_float, 1.0_c_float, 0.1_c_float, 1000.0_c_float, 3.0e-5_c_float, 1.0e-7_c_float, 2.5_c_float]
        integer :: k

        do k = 1, size(VALUES)
            call check("Halbwert hin und zurück", abs(real(half_value(half_bits(VALUES(k))), c_float) - VALUES(k)) &
                       <= 6.0e-4_c_float * VALUES(k) + 7.0e-8_c_float)
        end do
        call check("negativ wird 0", half_bits(-1.0_c_float) == 0_c_int16_t)
        call check("NaN wird 0", half_bits(ieee_value(1.0_c_float, ieee_quiet_nan)) == 0_c_int16_t)
        call check("zu groß wird der größte", half_bits(1.0e6_c_float) == 31743_c_int16_t)
    end subroutine check_half

    subroutine check_file()
        real(c_float), allocatable :: faces(:, :, :, :)
        integer(c_int8_t), allocatable :: bytes(:), bent(:)
        type(decoded_image) :: image
        character(len=:), allocatable :: reason
        integer(c_int16_t) :: word
        integer :: status, face, last, top

        allocate (faces(3, 32, 32, 6))
        do face = 1, 6
            faces(:, :, :, face) = 0.1_c_float * real(face, c_float)
        end do
        ! Rechte Hälfte der Fläche 1: Das Mittel steht in der letzten Stufe.
        faces(1, 17:32, :, 1) = 0.3_c_float
        call encode_cube(faces, bytes, status)
        call check("Kette kodiert", status == 0)
        image = decode_bytes("probe.fmip", bytes)
        call check("Rundreise lesbar", image%valid() .and. image%mips%valid)
        reason = cube_refusal(image%mips, image%mip_pixels, 32)
        call check("Rundreise passt", len(reason) == 0)
        reason = cube_refusal(image%mips, image%mip_pixels, 64)
        call check("falsche Kante", len(reason) > 0)
        ! Letzte Stufe (1 x 1) der Fläche 1, rot: (0,1 + 0,3)/2 = 0,2.
        top = image%mips%levels
        last = int(image%mips%offsets(top))
        word = int(iand(int(image%mip_pixels(last + 1)), 255) + 256 * iand(int(image%mip_pixels(last + 2)), 127), c_int16_t)
        call check("Mittel der Kette", abs(real(half_value(word), c_float) - 0.2_c_float) < 2.0e-3_c_float)
        ! NaN im Bild: wird abgewiesen.
        bent = image%mip_pixels
        bent(2) = 124_c_int8_t
        reason = cube_refusal(image%mips, bent, 32)
        call check("NaN im Würfel", len(reason) > 0)
        call image%release()
        ! Eine verdorbene Prüfsumme lehnt schon der Leser ab; ohne FMIP-Kopf ebenso.
        bent = bytes
        bent(size(bent) - 2) = ieor(bent(size(bent) - 2), 1_c_int8_t)
        image = decode_bytes("probe.fmip", bent)
        call check("Prüfsumme verdorben", .not. (image%valid() .and. image%mips%valid))
        call image%release()
        bent = bytes(:size(bytes) / 2)
        image = decode_bytes("probe.fmip", bent)
        call check("abgeschnitten", .not. (image%valid() .and. image%mips%valid))
        call image%release()
    end subroutine check_file

    subroutine check_bake()
        integer, parameter :: EDGE = 32
        type(traced_scene) :: empty, box
        type(bake_world) :: world
        real(c_float) :: faces(3, EDGE, EDGE, 6), again(3, EDGE, EDGE, 6), row(3, EDGE), direction(3)
        integer :: face, line, turn, thread_limit

        ! Offener Himmel: In jedem Bildpunkt genau der Himmel dieser Richtung.
        allocate (world%surfaces(2), world%images(0))
        world%sky%sky = .true.
        world%sky%zenith = [0.2_c_float, 0.4_c_float, 0.8_c_float]
        world%sky%horizon = [0.7_c_float, 0.8_c_float, 0.9_c_float]
        world%sky%ground = [0.3_c_float, 0.3_c_float, 0.3_c_float]
        world%sky%sun_color = 0.0_c_float
        call empty%build()
        call bake_cube_row(empty, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], 1, 4, EDGE, 3, EDGE / 2, row)
        direction = cube_direction(3, 2.0_c_float * (real(EDGE / 2, c_float) - 0.5_c_float) / EDGE - 1.0_c_float, &
                                   2.0_c_float * (real(EDGE / 2, c_float) - 0.5_c_float) / EDGE - 1.0_c_float)
        direction = direction / norm2(direction)
        call check("offener Himmel nach oben fast Zenit", all(abs(row(:, EDGE / 2) - world%sky%zenith) < 0.02_c_float))

        ! Kasten mit Innenseiten, Farbe schwarz, die Seite +x leuchtet rot: Was dorthin schaut, ist genau ihr Leuchten, was
        ! woandershin schaut, schwarz (kein Rückwurf von schwarzen Flächen).
        world%surfaces(1)%color = 0.0_c_float
        world%surfaces(2)%color = 0.0_c_float
        world%surfaces(2)%emissive = [1.5_c_float, 0.0_c_float, 0.0_c_float]
        call add_box(box)
        call box%build()
        do face = 1, 6
            do line = 1, EDGE
                call bake_cube_row(box, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], 7, 8, EDGE, face, line, faces(:, :, line, face))
            end do
        end do
        call check("Fläche +X zeigt die leuchtende Wand", all(abs(faces(1, :, :, 1) - 1.5_c_float) < CLOSE))
        call check("Fläche -X schwarz", all(abs(faces(:, :, :, 2)) < CLOSE))
        call check("Fläche +Z sieht rechts die Wand nicht", all(abs(faces(:, :, :, 5)) < CLOSE))

        ! Rot von der Farbe zurück: Boden der Kiste grau statt schwarz, Licht kommt nur über Rückwurf: mehr als null.
        world%surfaces(1)%color = 0.5_c_float
        do turn = 1, 6 * EDGE
            face = (turn - 1) / EDGE + 1
            line = turn - (face - 1) * EDGE
            call bake_cube_row(box, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], 7, 8, EDGE, face, line, again(:, :, line, face))
        end do
        call check("Wände werfen rot zurück", all(again(1, :, :, 2) > 0.0_c_float))
        ! Beliebig verteilt und rückwärts: dieselben Bits (Reihenfolge hängt nur an Probe, Zeile, Pfad).
        faces = again
        thread_limit = thread_count()
        !$omp parallel do schedule(dynamic) private(face, line) num_threads(max(thread_limit, 2))
        do turn = 6 * EDGE, 1, -1
            face = (turn - 1) / EDGE + 1
            line = turn - (face - 1) * EDGE
            call bake_cube_row(box, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], 7, 8, EDGE, face, line, again(:, :, line, face))
        end do
        call check("Backen hängt nicht von der Verteilung ab", all(transfer(faces, 0_c_int32_t, size(faces)) == transfer(again, 0_c_int32_t, size(faces))))
    end subroutine check_bake

    ! Stabile Zahl je Würfel (Backmuster) und die Zeile von baked.txt.
    subroutine check_records()
        type(reflection_probe) :: probe
        character(len=:), allocatable :: line

        call check("Zahl hängt nur am Dateinamen", probe_seed("a/b/halle.fmip") == probe_seed("x/halle.fmip"))
        call check("andere Namen, andere Zahl", probe_seed("a/halle.fmip") /= probe_seed("a/gang.fmip"))
        call check("Zahl über 0, höchstens 31 Bit", probe_seed("a/halle.fmip") > 0)
        call check("Zahl auch ohne Namen", probe_seed("folder/") > 0)
        ! CRC-32 von "halle.fmip" (zlib.crc32: 1027634306 = 0x3D407482, oberstes Bit schon 0).
        call check("Zahl ist die gefaltete CRC-32", probe_seed("scenes/yard.reflections/halle.fmip") == 1027634306)
        call check("Zahlentext 0", number_text(0.0_c_float) == "0")
        call check("Zahlentext 0,25", number_text(0.25_c_float) == "0.25")
        call check("Zahlentext -1,5", number_text(-1.5_c_float) == "-1.5")
        call check("Zahlentext -0,5", number_text(-0.5_c_float) == "-0.5")
        call check("Zahlentext 2,5", number_text(2.5_c_float) == "2.5")
        call check("Zahlentext 1000", number_text(1000.0_c_float) == "1000")
        probe = good
        probe%cube = "scenes/yard.reflections/halle.fmip"
        probe%center = [0.0, 2.5, 0.0]
        probe%low = [-6.0, 0.0, -6.0]
        probe%high = [6.0, 5.0, 6.0]
        probe%edge = 64
        line = bake_record(probe, 16)
        call check("Zeile von baked.txt", line == "halle center=0,2.5,0 low=-6,0,-6 high=6,5,6 blend=0.25 weight=1 " // &
                   "resolution=64 paths=16")
    end subroutine check_records

    ! Kasten -1..1, von innen zu sehen; +x hat die Marke 2, die übrigen 1.
    subroutine add_box(scene)
        type(traced_scene), intent(inout) :: scene

        real(c_float), parameter :: SIDE(3, 4, 6) = reshape(real([ &
            1, -1, 1, 1, -1, -1, 1, 1, -1, 1, 1, 1, &
            -1, -1, -1, -1, -1, 1, -1, 1, 1, -1, 1, -1, &
            -1, 1, -1, -1, 1, 1, 1, 1, 1, 1, 1, -1, &
            -1, -1, 1, -1, -1, -1, 1, -1, -1, 1, -1, 1, &
            -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1, &
            1, -1, -1, -1, -1, -1, -1, 1, -1, 1, 1, -1], c_float), [3, 4, 6])
        integer :: side_number

        do side_number = 1, 6
            call scene%add(SIDE(:, :, side_number), int([0, 2, 1, 0, 3, 2], c_int32_t), IDENTITY, merge(2, 1, side_number == 1))
        end do
    end subroutine add_box

    subroutine check(what, good_enough)
        character(len=*), intent(in) :: what
        logical, intent(in) :: good_enough

        if (.not. good_enough) then
            print '(2a)', "FEHLER: ", what
            failures = failures + 1
        end if
    end subroutine check

end program reflection_probes_check
