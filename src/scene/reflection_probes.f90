! Reflexionsproben ohne Grafik: der Datensatz einer Probe und seine Prüfung, die Tabelle für reflect.frag, die Rechnung
! der Abfrage (Gegenstück zu shaders/reflection_probe.glsl: wer dort etwas ändert, ändert es hier), die Richtungen der
! Würfelflächen, das Schreiben einer gebackenen Würfelkette als FMIPCU16 und die Backangaben (baked.txt, stabile Zahl je
! Würfel) der Komponente reflection-probe.
module reflection_probes
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t, c_int64_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: mip_format, only: mip_layout, mip_encode_ext, MIP_FORMAT_RGBA16F
    use :: scratch_files, only: scratch_claim, scratch_discard, scratch_finish
    use :: byte_crc32, only: crc32
    implicit none
    private

    public :: reflection_probe, probe_refusal, cube_refusal, chain_levels, pack_probe, probe_cover, probe_parallax, &
        probe_lod, probe_pick, probe_reflectance, probe_fade, cube_direction, half_bits, encode_cube, write_cube, &
        probe_seed, bake_record, number_text, write_text_file

    ! Grenzen einer Tabelle: alle Proben liegen in einem Cube-Array (Vulkan sichert 256 Schichten zu).
    integer, parameter, public :: MAX_REFLECTION_PROBES = 32
    integer, parameter, public :: PROBE_MIN_EDGE = 32, PROBE_MAX_EDGE = 256, PROBE_MAX_PATH = 200
    ! Tabelle für den Shader: je Probe drei Vierer, siehe pack_probe.
    integer, parameter, public :: PROBE_ROWS = 3
    ! Gründe, aus denen probe_refusal eine Probe abweist (die Skriptschicht der Szene nennt sie in Worten).
    integer, parameter, public :: REFUSED_NUMBER = 1, REFUSED_TWICE = 2, REFUSED_NOT_FINITE = 3, REFUSED_HULL = 4, &
        REFUSED_OUTSIDE = 5, REFUSED_SIZE = 6, REFUSED_BLEND = 7, REFUSED_WEIGHT = 8, REFUSED_PATH = 9, REFUSED_FULL = 10

    ! Dieselben Zahlen wie in shaders/reflection_probe.glsl.
    real(c_float), parameter :: NEAR_SOFTENING = 0.01_c_float, LEAST_FACING = 0.05_c_float
    real(c_float), parameter :: SMALLEST_AXIS = 1.0e-6_c_float

    type :: reflection_probe
        integer :: number = 0
        real(c_float) :: center(3) = 0.0_c_float, low(3) = 0.0_c_float, high(3) = 0.0_c_float
        ! Breite des Übergangs außerhalb der Hülle als Anteil ihrer Größe, je Achse; 0: harte Kante.
        real(c_float) :: blend = 0.25_c_float
        real(c_float) :: weight = 1.0_c_float
        integer :: edge = 0
        ! Pfad der Würfeldatei, wie die Engine sie öffnet.
        character(len=:), allocatable :: cube
    end type reflection_probe

contains

    ! 0, wenn die Probe gültig ist; sonst der Grund. known: die schon angenommenen Proben derselben Tabelle.
    pure function probe_refusal(probe, known) result(reason)
        type(reflection_probe), intent(in) :: probe, known(:)
        integer :: reason

        integer :: k

        reason = 0
        if (size(known) >= MAX_REFLECTION_PROBES) then
            reason = REFUSED_FULL
        else if (probe%number < 1) then
            reason = REFUSED_NUMBER
        else if (any([(known(k)%number == probe%number, k=1, size(known))])) then
            reason = REFUSED_TWICE
        else if (.not. all(ieee_is_finite([probe%center, probe%low, probe%high, probe%blend, probe%weight]))) then
            reason = REFUSED_NOT_FINITE
        else if (any(probe%low >= probe%high)) then
            reason = REFUSED_HULL
        else if (any(probe%center < probe%low) .or. any(probe%center > probe%high)) then
            reason = REFUSED_OUTSIDE
        else if (probe%edge < PROBE_MIN_EDGE .or. probe%edge > PROBE_MAX_EDGE .or. popcnt(probe%edge) /= 1) then
            reason = REFUSED_SIZE
        else if (probe%blend < 0.0_c_float .or. probe%blend > 1.0_c_float) then
            reason = REFUSED_BLEND
        else if (probe%weight <= 0.0_c_float .or. probe%weight > 1000.0_c_float) then
            reason = REFUSED_WEIGHT
        else if (.not. allocated(probe%cube)) then
            reason = REFUSED_PATH
        else if (len(probe%cube) == 0 .or. len(probe%cube) > PROBE_MAX_PATH) then
            reason = REFUSED_PATH
        else if (any([(iachar(probe%cube(k:k)) < 32 .or. iachar(probe%cube(k:k)) == 127, k=1, len(probe%cube))])) then
            reason = REFUSED_PATH
        end if
    end function probe_refusal

    ! Leer, wenn die gelesene FMIP-Datei die Kette einer Probe mit dieser Kantenlänge ist; sonst der Grund.
    function cube_refusal(layout, pixels, edge) result(reason)
        type(mip_layout), intent(in) :: layout
        integer(c_int8_t), intent(in) :: pixels(:)
        integer, intent(in) :: edge
        character(len=:), allocatable :: reason

        integer(c_int8_t), parameter :: ALL_EXPONENT = 124_c_int8_t

        reason = ""
        if (.not. layout%valid) then
            reason = "keine gültige FMIP-Datei"
        else if (.not. layout%cube .or. layout%format /= MIP_FORMAT_RGBA16F) then
            reason = "kein Würfel in RGBA16F (FMIPCU16)"
        else if (layout%width /= edge) then
            reason = "Kantenlänge passt nicht zu size"
        else if (layout%levels /= chain_levels(edge)) then
            reason = "keine volle Mipkette bis 1 x 1"
        else if (any(iand(pixels(2:size(pixels):2), ALL_EXPONENT) == ALL_EXPONENT)) then
            ! Das obere Byte jedes Halbwerts: alle Exponentenbits gesetzt ist NaN oder Unendlich.
            reason = "enthält NaN oder Unendlich"
        end if
    end function cube_refusal

    ! Stufen einer vollen Kette bis 1 x 1.
    pure integer function chain_levels(edge) result(levels)
        integer, intent(in) :: edge

        levels = bit_size(edge) - leadz(edge)
    end function chain_levels

    ! Die drei Vierer einer Probe in der Tabelle: Mittelpunkt und höchste Stufe ihrer Kette, untere Ecke und
    ! Übergangsbreite, obere Ecke und Gewicht.
    pure function pack_probe(probe) result(rows)
        type(reflection_probe), intent(in) :: probe
        real(c_float) :: rows(4, PROBE_ROWS)

        rows(:, 1) = [probe%center, real(chain_levels(probe%edge) - 1, c_float)]
        rows(:, 2) = [probe%low, probe%blend]
        rows(:, 3) = [probe%high, probe%weight]
    end function pack_probe

    ! Bedeckung an der Stelle p: 1 in der Hülle, außerhalb je Achse linear auf 0 über blend mal Hüllgröße; es zählt die
    ! Achse, die am weitesten draußen liegt. skin: was die Lage aus der Tiefe rauscht (0,02 + 0,002 mal Entfernung von der
    ! Kamera); ein Boden genau auf der Hülle liegt damit sicher drinnen.
    pure function probe_cover(p, low, high, blend, skin) result(cover)
        real(c_float), intent(in) :: p(3), low(3), high(3), blend, skin
        real(c_float) :: cover

        real(c_float) :: outside(3)

        outside = max(max(low - p, p - high) - skin, 0.0_c_float)
        if (blend <= 0.0_c_float) then
            cover = merge(1.0_c_float, 0.0_c_float, all(outside <= 0.0_c_float))
        else
            cover = max(1.0_c_float - maxval(outside / (blend * (high - low))), 0.0_c_float)
        end if
    end function probe_cover

    ! Richtung der Abfrage: Wo der Strahl von p in Richtung r die Hülle verlässt, von der Probe aus gesehen. Verfehlt er
    ! die Hülle (nur von außerhalb möglich), bleibt es bei r.
    pure function probe_parallax(p, r, center, low, high) result(direction)
        real(c_float), intent(in) :: p(3), r(3), center(3), low(3), high(3)
        real(c_float) :: direction(3)

        real(c_float) :: toward(3), first(3), second(3), enter, leave, spot(3), length
        integer :: axis

        do axis = 1, 3
            toward(axis) = merge(r(axis), sign(SMALLEST_AXIS, r(axis)), abs(r(axis)) >= SMALLEST_AXIS)
        end do
        first = (low - p) / toward
        second = (high - p) / toward
        enter = maxval(min(first, second))
        leave = minval(max(first, second))
        direction = r
        if (leave >= max(enter, 0.0_c_float)) then
            spot = p + r * leave - center
            length = norm2(spot)
            if (length > 1.0e-5_c_float) direction = spot / length
        end if
    end function probe_parallax

    ! Stufe im Cube-Array: Die Glätte wählt in der Kette der Probe; ist sie kürzer als die längste, liegen ihre Stufen
    ! im Array entsprechend weiter hinten. top: höchste Stufe ihrer Kette, array_top: die des Arrays.
    pure function probe_lod(gloss, top, array_top) result(lod)
        real(c_float), intent(in) :: gloss, top, array_top
        real(c_float) :: lod

        lod = (1.0_c_float - gloss) * top + (array_top - top)
    end function probe_lod

    ! Anteil, mit dem mesh.frag den Rückfall eingerechnet hat, aus Oberflächenkarte und Blickwinkel: dort reflectance mit
    ! f0 = share, Rauheit = 1 - gloss, f90 = 1. facing: Kosinus zwischen Blick und Normale. Mit Verdeckung aus der
    ! Datei ist share bereits gedämpft (mesh.frag); der streifende Teil wächst dann relativ.
    pure function probe_reflectance(share, gloss, facing) result(part)
        real(c_float), intent(in) :: share, gloss, facing
        real(c_float) :: part

        part = share + (max(gloss, share) - share) * (1.0_c_float - facing)**5
    end function probe_reflectance

    ! Von Glätte 0,05 bis 0,1 läuft die Probe an, statt an einer Rauheitskarte abzureißen.
    pure function probe_fade(gloss) result(fade)
        real(c_float), intent(in) :: gloss
        real(c_float) :: fade

        fade = max(min((gloss - 0.05_c_float) / 0.05_c_float, 1.0_c_float), 0.0_c_float)
    end function probe_fade

    ! Wählt die zwei tragenden Proben der Stelle p mit Normale n aus der Tabelle rows (4, PROBE_ROWS, count). first und
    ! second sind ihre Plätze (0: keine), mix der Anteil von second, share die Bedeckung der Mischung (0: nur Himmel).
    ! Beide Gewichte mindern um das drittgrößte: So erscheint eine dritte Probe nie mit einem Sprung.
    pure subroutine probe_pick(p, n, skin, rows, first, second, mix, share)
        real(c_float), intent(in) :: p(3), n(3), skin, rows(:, :, :)
        integer, intent(out) :: first, second
        real(c_float), intent(out) :: mix, share

        real(c_float) :: best(3), covers(2), cover, toward(3), length, weight, a, b
        integer :: k

        first = 0
        second = 0
        best = 0.0_c_float
        covers = 0.0_c_float
        do k = 1, size(rows, 3)
            cover = probe_cover(p, rows(1:3, 2, k), rows(1:3, 3, k), rows(4, 2, k), skin)
            if (cover <= 0.0_c_float) cycle
            toward = rows(1:3, 1, k) - p
            length = norm2(toward)
            weight = 1.0_c_float
            if (length > 1.0e-4_c_float) weight = max(dot_product(n, toward) / length, LEAST_FACING)
            weight = weight * cover * rows(4, 3, k) / (length * length + NEAR_SOFTENING)
            if (weight > best(1)) then
                best = [weight, best(1), best(2)]
                second = first
                first = k
                covers = [cover, covers(1)]
            else if (weight > best(2)) then
                best(2:3) = [weight, best(2)]
                second = k
                covers(2) = cover
            else if (weight > best(3)) then
                best(3) = weight
            end if
        end do
        mix = 0.0_c_float
        share = 0.0_c_float
        if (first == 0) return
        a = best(1) - best(3)
        b = best(2) - best(3)
        if (a + b <= 0.0_c_float) then
            mix = 0.5_c_float
        else
            mix = b / (a + b)
        end if
        share = covers(1) + (covers(2) - covers(1)) * mix
    end subroutine probe_pick

    ! Richtung durch den Bildpunkt (u, v je -1..1, v wächst nach unten im Bild) der Würfelfläche face (1..6: +X -X +Y -Y
    ! +Z -Z), wie Vulkan einen Würfel liest. Die Länge ist nicht 1.
    pure function cube_direction(face, u, v) result(direction)
        integer, intent(in) :: face
        real(c_float), intent(in) :: u, v
        real(c_float) :: direction(3)

        select case (face)
        case (1); direction = [1.0_c_float, -v, -u]
        case (2); direction = [-1.0_c_float, -v, u]
        case (3); direction = [u, 1.0_c_float, v]
        case (4); direction = [u, -1.0_c_float, -v]
        case (5); direction = [u, -v, 1.0_c_float]
        case default; direction = [-u, -v, -1.0_c_float]
        end select
    end function cube_direction

    ! Binary16 einer Zahl, am nächsten gerundet. Negatives und NaN werden 0, zu Großes der größte endliche Wert.
    elemental function half_bits(value) result(bits)
        real(c_float), intent(in) :: value
        integer(c_int16_t) :: bits

        integer, parameter :: LARGEST = 31743 ! 0x7BFF
        integer(c_int32_t) :: word
        integer :: exponent, fraction, code, shift

        bits = 0_c_int16_t
        if (.not. (value > 0.0_c_float)) return
        word = transfer(value, word)
        exponent = ibits(word, 23, 8) - 127
        fraction = ibits(word, 0, 23)
        if (exponent > 15) then
            code = LARGEST
        else if (exponent >= -14) then
            code = ishft(exponent + 15, 10) + ishft(fraction, -13)
            if (btest(fraction, 12)) code = code + 1
            code = min(code, LARGEST)
        else
            shift = -exponent - 14 + 13
            if (shift > 24) return
            fraction = ior(fraction, ishft(1, 23))
            code = ishft(fraction, -shift)
            if (btest(fraction, shift - 1)) code = code + 1
        end if
        bits = int(code, c_int16_t)
    end function half_bits

    ! Die Datei einer Probe aus ihren Flächen faces (Farbe, Spalte, Zeile, Fläche +X -X +Y -Y +Z -Z; linear, oberste
    ! Zeile zuerst): volle Kette bis 1 x 1, jede Stufe das Mittel je zwei mal zwei der vorigen, Deckkraft 1.
    subroutine encode_cube(faces, bytes, status)
        real(c_float), intent(in), contiguous :: faces(:, :, :, :)
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        integer, intent(out) :: status

        integer(c_int16_t), parameter :: HALF_ONE = 15360_c_int16_t
        real(c_float), allocatable :: level(:, :, :, :), next(:, :, :, :)
        integer(c_int8_t), allocatable :: payload(:)
        integer(c_int16_t) :: word
        integer(c_int64_t) :: total
        integer :: edge, levels, chain, column, row, face, channel, at, half_edge

        edge = size(faces, 2)
        levels = chain_levels(edge)
        total = 0
        do chain = 1, levels
            total = total + 48_c_int64_t * max(1, edge / 2**(chain - 1))**2
        end do
        allocate (payload(total))
        level = faces
        at = 0
        do chain = 1, levels
            do face = 1, 6
                do row = 1, size(level, 3)
                    do column = 1, size(level, 2)
                        do channel = 1, 4
                            word = HALF_ONE
                            if (channel < 4) word = half_bits(level(channel, column, row, face))
                            payload(at + 1) = int(iand(int(word), 255) - merge(256, 0, btest(int(word), 7)), c_int8_t)
                            payload(at + 2) = int(ibits(int(word), 8, 7) - merge(128, 0, btest(int(word), 15)), c_int8_t)
                            at = at + 2
                        end do
                    end do
                end do
            end do
            if (chain == levels) exit
            half_edge = size(level, 2) / 2
            allocate (next(3, half_edge, half_edge, 6))
            do concurrent(face=1:6, row=1:half_edge, column=1:half_edge)
                next(:, column, row, face) = 0.25_c_float * (level(:, 2 * column - 1, 2 * row - 1, face) &
                    + level(:, 2 * column, 2 * row - 1, face) + level(:, 2 * column - 1, 2 * row, face) &
                    + level(:, 2 * column, 2 * row, face))
            end do
            call move_alloc(next, level)
        end do
        call mip_encode_ext(edge, edge, levels, 0, MIP_FORMAT_RGBA16F, .true., payload, bytes, status)
    end subroutine encode_cube

    ! Schreibt die Datei einer Probe; leerer Fehlertext, wenn es geklappt hat.
    subroutine write_cube(path, faces, error)
        character(len=*), intent(in) :: path
        real(c_float), intent(in), contiguous :: faces(:, :, :, :)
        character(len=:), allocatable, intent(out) :: error

        integer(c_int8_t), allocatable :: bytes(:)
        integer :: unit, status
        character(len=:), allocatable :: temporary
        logical :: claimed

        error = ""
        call encode_cube(faces, bytes, status)
        if (status /= 0) then
            error = "Kette passt nicht ins Format"
            return
        end if
        ! Erst in eine eigene Nebendatei, dann umbenannt (scratch_files.f90): Ein Abbruch oder eine volle Platte
        ! mitten im Schreiben lässt den alten Würfel stehen.
        call scratch_claim(path, temporary, claimed)
        if (.not. claimed) then
            error = "Datei nicht schreibbar"
            return
        end if
        open (newunit=unit, file=temporary, access="stream", form="unformatted", status="old", action="write", &
              iostat=status)
        if (status /= 0) then
            call scratch_discard(temporary)
            error = "Datei nicht schreibbar"
            return
        end if
        write (unit, iostat=status) bytes
        ! Schließen, Größe prüfen (gfortran meldet eine volle Platte nicht), umbenennen.
        if (.not. scratch_finish(unit, temporary, path, status == 0)) status = 1
        if (status /= 0) error = "Datei nicht schreibbar"
    end subroutine write_cube

    ! Stabile Zahl einer Probe für das Backmuster: CRC-32 über den Namen der Würfeldatei ohne Ordner, auf 31 Bit
    ! gefaltet, nie 0. Gleicher Name, gleicher Würfel, gleich an welcher Stelle der Tabelle oder in welchem Ordner die
    ! Probe steht; eine eingefügte Probe ändert die übrigen nicht.
    pure integer function probe_seed(cube) result(seed)
        character(len=*), intent(in) :: cube

        integer(c_int8_t), allocatable :: bytes(:)
        integer :: start

        start = index(cube, "/", back=.true.) + 1
        allocate (bytes(len(cube) - start + 1))
        if (size(bytes) > 0) bytes = transfer(cube(start:), bytes)
        seed = int(iand(crc32(bytes), int(z'7fffffff', c_int64_t)))
        if (seed == 0) seed = 1
    end function probe_seed

    ! Eine Zeile von baked.txt: der Name der Würfeldatei ohne Ordner und Endung, dann Aufnahmepunkt, Hülle,
    ! Übergang, Gewicht, Kante und Pfade, so wie der Bind der Szene sie vergleicht (Skriptschicht der Szene).
    pure function bake_record(probe, paths) result(line)
        type(reflection_probe), intent(in) :: probe
        integer, intent(in) :: paths
        character(len=:), allocatable :: line

        character(len=:), allocatable :: name
        integer :: start, finish

        start = index(probe%cube, "/", back=.true.) + 1
        finish = len(probe%cube)
        if (finish - start >= 4) then
            if (probe%cube(finish - 4:) == ".fmip") finish = finish - 5
        end if
        name = probe%cube(start:finish)
        line = name // " center=" // triple(probe%center) // " low=" // triple(probe%low) // " high=" // &
            triple(probe%high) // " blend=" // number_text(probe%blend) // " weight=" // number_text(probe%weight) // &
            " resolution=" // whole_text(probe%edge) // " paths=" // whole_text(paths)
    contains
        pure function triple(v) result(text)
            real(c_float), intent(in) :: v(3)
            character(len=:), allocatable :: text

            text = number_text(v(1)) // "," // number_text(v(2)) // "," // number_text(v(3))
        end function triple
    end function bake_record

    ! Eine Zahl kurz als Text: höchstens sechs Nachkommastellen, ohne Nullen am Ende (0.25, 3, -1.5).
    pure function number_text(x) result(text)
        real(c_float), intent(in) :: x
        character(len=:), allocatable :: text

        character(len=64) :: buffer
        integer :: last

        write (buffer, '(f0.6)') x
        if (index(buffer, "*") > 0) write (buffer, '(es15.8)') x
        text = trim(adjustl(buffer))
        if (index(text, ".") > 0 .and. index(text, "E") == 0) then
            last = len(text)
            do while (text(last:last) == "0")
                last = last - 1
            end do
            if (text(last:last) == ".") last = last - 1
            text = text(:last)
        end if
        ! gfortran schreibt 0,25 als .250000 und 0 als .000000 (dann bleibt nichts oder nur das Vorzeichen).
        if (len(text) == 0) then
            text = "0"
        else if (text == "-") then
            text = "0"
        else if (text(1:1) == ".") then
            text = "0" // text
        else if (len(text) >= 2) then
            if (text(1:2) == "-.") text = "-0" // text(2:)
        end if
    end function number_text

    pure function whole_text(n) result(text)
        integer, intent(in) :: n
        character(len=:), allocatable :: text

        character(len=16) :: buffer

        write (buffer, '(i0)') n
        text = trim(buffer)
    end function whole_text

    ! Schreibt einen Text als Datei über eine Nebendatei (scratch_files.f90), wie write_cube: Ein Abbruch lässt die alte
    ! Datei stehen.
    subroutine write_text_file(path, text, error)
        character(len=*), intent(in) :: path, text
        character(len=:), allocatable, intent(out) :: error

        integer :: unit, status
        character(len=:), allocatable :: temporary
        logical :: claimed

        error = ""
        call scratch_claim(path, temporary, claimed)
        if (.not. claimed) then
            error = "Datei nicht schreibbar"
            return
        end if
        open (newunit=unit, file=temporary, access="stream", form="unformatted", status="old", action="write", &
              iostat=status)
        if (status /= 0) then
            call scratch_discard(temporary)
            error = "Datei nicht schreibbar"
            return
        end if
        write (unit, iostat=status) text
        if (.not. scratch_finish(unit, temporary, path, status == 0)) status = 1
        if (status /= 0) error = "Datei nicht schreibbar"
    end subroutine write_text_file

end module reflection_probes
