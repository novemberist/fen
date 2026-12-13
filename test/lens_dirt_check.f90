! Area: render
! Linsendreck ohne GPU-Gerät: eigene PNG-Dateien (ungepacktes Deflate) für jede Kopfvariante, lineares Lesen ohne
! sRGB-Dekodierung (Graustufen über decode_bytes genau), Mipmap-Stufen gegen Handrechnung, Ablehnung samt unverändertem
! Besitzer, Bereich der Stärke und die Rechenvorschrift B·(1 + k·D) des Shaders.
program lens_dirt_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int64_t, c_null_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf
    use :: byte_crc32, only: crc32
    use :: lens_dirt, only: dirt_mask, dirt_pixels, read_dirt_mask, dirt_strength_valid, dirt_glow, DIRT_MAX_STRENGTH
    implicit none

    character(len=:), allocatable :: directory, error
    character(len=32) :: pid
    type(dirt_pixels) :: pixels, other
    type(dirt_mask) :: mask
    integer :: x, failures
    integer, allocatable :: values(:, :)
    real(c_float) :: nan, inf, glow(4)

    failures = 0
    ! Getpid trennt den Lauf von gleichzeitigen Läufen derselben Prüfung.
    write (pid, '(i0)') getpid()
    directory = 'build/tmp/lens_dirt_check_' // trim(pid)
    call execute_command_line('mkdir -p ' // directory)

    ! Graustufen 4 × 3: Bytes unverändert (128 bleibt 128, keine sRGB-Dekodierung), Stufen 4×3, 2×1, 1×1.
    values = reshape([0, 64, 128, 255, 10, 20, 30, 40, 1, 2, 3, 4], [4, 3])
    call write_mask(directory // '/gray.png', 4, 3, 0, values)
    call read_dirt_mask(directory // '/gray.png', pixels, error)
    call require(len(error) == 0, 'Graustufen gelesen: ' // error)
    call require(pixels%levels == 3, 'drei Stufen')
    call require(all(pixels%widths == [4, 2, 1]) .and. all(pixels%heights == [3, 1, 1]), 'Maße der Stufen')
    call require(all(pixels%offsets == [1, 17, 33]), 'Versatz je Stufe auf 16 Bytes')
    call require(all(level_bytes(pixels, 1) == [0, 64, 128, 255, 10, 20, 30, 40, 1, 2, 3, 4]), 'Stufe 1 unverändert')
    ! (0+64+10+20+2)/4 = 24, (128+255+30+40+2)/4 = 113; danach (24+113+24+113+2)/4 = 69.
    call require(all(level_bytes(pixels, 2) == [24, 113]), 'Stufe 2 als gerundetes 2×2-Mittel')
    call require(all(level_bytes(pixels, 3) == [69]), 'Stufe 3 aus Stufe 2 mit doppeltem Randpunkt')

    ! RGB und deckendes RGBA mit R = G = B ergeben dieselbe Maske.
    call write_mask(directory // '/rgb.png', 4, 3, 2, values)
    call read_dirt_mask(directory // '/rgb.png', other, error)
    call require(len(error) == 0, 'RGB gelesen: ' // error)
    call require(all(other%bytes == pixels%bytes), 'RGB gleich Graustufen')
    call write_mask(directory // '/rgba.png', 4, 3, 6, values)
    call read_dirt_mask(directory // '/rgba.png', other, error)
    call require(len(error) == 0, 'RGBA gelesen: ' // error)
    call require(all(other%bytes == pixels%bytes), 'RGBA gleich Graustufen')

    ! Randgrößen: 1 × 1 und 2048 × 1 (zwölf Stufen).
    call write_mask(directory // '/one.png', 1, 1, 0, reshape([200], [1, 1]))
    call read_dirt_mask(directory // '/one.png', other, error)
    call require(len(error) == 0 .and. other%levels == 1, '1 × 1')
    call write_mask(directory // '/wide.png', 2048, 1, 0, reshape([(mod(x, 256), x = 0, 2047)], [2048, 1]))
    call read_dirt_mask(directory // '/wide.png', other, error)
    call require(len(error) == 0, '2048 × 1: ' // error)
    call require(other%levels == 12 .and. other%widths(12) == 1, '2048 × 1 mit zwölf Stufen')

    ! Was abgelehnt werden muss.
    call write_mask(directory // '/palette.png', 4, 3, 3, values * 0)
    call refuse(directory // '/palette.png', 'Palette')
    call write_mask(directory // '/gray_alpha.png', 4, 3, 4, values)
    call refuse(directory // '/gray_alpha.png', 'Graustufen mit Alpha')
    call write_mask(directory // '/depth16.png', 4, 3, 0, values, depth=16)
    call refuse(directory // '/depth16.png', '16 Bit')
    call write_mask(directory // '/color.png', 4, 3, 2, values, red_only=.true.)
    call refuse(directory // '/color.png', 'R ungleich G')
    call write_mask(directory // '/translucent.png', 4, 3, 6, values, alpha=128)
    call refuse(directory // '/translucent.png', 'durchscheinend')
    call write_mask(directory // '/large.png', 2049, 1, 0, reshape([(0, x = 1, 2049)], [2049, 1]))
    call refuse(directory // '/large.png', 'breiter als 2048')
    call write_mask(directory // '/gray_trns.png', 4, 3, 0, values, transparent=.true.)
    call refuse(directory // '/gray_trns.png', 'Graustufen mit durchsichtigem Wert (tRNS)')
    call write_mask(directory // '/signature.png', 4, 3, 0, values, broken=.true.)
    call refuse(directory // '/signature.png', 'Signatur')
    call refuse(directory // '/missing.png', 'fehlende Datei')
    call refuse('', 'leerer Pfad')
    call write_bytes(directory // '/short.png', [integer(c_int8_t) :: -119, 80, 78, 71])
    call refuse(directory // '/short.png', 'zu kurz')

    ! Besitzer ohne Gerät: geprüfter Pfad, eine ungültige Maske lässt den bisherigen Stand, clear mehrfach sicher.
    call mask%load(c_null_ptr, directory // '/gray.png', error)
    call require(len(error) == 0 .and. mask%current_path() == directory // '/gray.png', 'Besitzer ohne Gerät')
    call require(mask%width == 4 .and. mask%height == 3 .and. mask%levels == 3, 'Besitzer kennt die Maße')
    call mask%load(c_null_ptr, directory // '/color.png', error)
    call require(len(error) > 0 .and. mask%current_path() == directory // '/gray.png', 'Fehler lässt alte Maske')
    call mask%clear(c_null_ptr)
    call mask%clear(c_null_ptr)
    call require(mask%current_path() == '' .and. mask%levels == 0, 'clear')

    ! Stärke: endlich und 0..2.
    nan = ieee_value(nan, ieee_quiet_nan)
    inf = ieee_value(inf, ieee_positive_inf)
    call require(all(dirt_strength_valid([0.0_c_float, 1.0_c_float, DIRT_MAX_STRENGTH])), 'gültige Stärken')
    call require(.not. any(dirt_strength_valid([nan, inf, ieee_value(inf, ieee_negative_inf), -1e-3_c_float, &
                                                2.001_c_float])), 'ungültige Stärken')

    ! Rechenvorschrift: Schwarz bleibt schwarz, D = 0 oder k = 0 ist das Leuchten selbst, D = 1 mit k = 1 genau
    ! das doppelte.
    glow = [0.0_c_float, 0.37_c_float, 5.5_c_float, 31.0_c_float]
    call require(all(dirt_glow(0.0_c_float, [0.0_c_float, 0.5_c_float, 1.0_c_float], 2.0_c_float) == 0), 'Schwarz')
    call require(all(dirt_glow(glow, 0.0_c_float, 2.0_c_float) == glow), 'D = 0')
    call require(all(dirt_glow(glow, 1.0_c_float, 0.0_c_float) == glow), 'k = 0')
    call require(all(dirt_glow(glow, 1.0_c_float, 1.0_c_float) == 2 * glow), 'D = 1, k = 1 doppelt')
    call require(all(dirt_glow(glow, 1.0_c_float, 2.0_c_float) == 3 * glow), 'D = 1, k = 2 dreifach')
    call require(abs(dirt_glow(1.0_c_float, 128.0_c_float / 255, 1.0_c_float) - (1 + 128.0 / 255)) < 1e-6, 'D linear')

    call execute_command_line('rm -rf ' // directory)
    if (failures > 0) then
        print '(a,i0,a)', 'lens_dirt_check: ', failures, ' Prüfungen gescheitert'
        error stop 1
    end if
    print '(a)', 'lens_dirt_check: alle Prüfungen bestanden'

contains

    subroutine require(condition, what)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: what

        if (.not. condition) then
            print '(2a)', 'FEHLER: ', what
            failures = failures + 1
        end if
    end subroutine require

    subroutine refuse(path, what)
        character(len=*), intent(in) :: path, what

        type(dirt_pixels) :: refused

        call read_dirt_mask(path, refused, error)
        call require(len(error) > 0 .and. refused%levels == 0, 'abgelehnt: ' // what)
    end subroutine refuse

    function level_bytes(source, level) result(bytes)
        type(dirt_pixels), intent(in) :: source
        integer, intent(in) :: level
        integer, allocatable :: bytes(:)

        integer :: first

        first = source%offsets(level)
        bytes = iand(int(source%bytes(first:first + source%widths(level) * source%heights(level) - 1)), 255)
    end function level_bytes

    ! PNG mit Graustufen (0), RGB (2), Palette (3, Index 0), Graustufen mit Alpha (4) oder RGBA (6) aus den Werten
    ! values(x, y); Deflate ungepackt in Blöcken bis 65535 Bytes.
    subroutine write_mask(path, width, height, kind, values, depth, alpha, red_only, broken, transparent)
        character(len=*), intent(in) :: path
        integer, intent(in) :: width, height, kind, values(:, :)
        integer, intent(in), optional :: depth, alpha
        logical, intent(in), optional :: red_only, broken, transparent

        integer(c_int8_t), allocatable :: raw(:), file(:), stream(:)
        integer :: bits, channels, row, column, at, value, cover, block, start, a, b

        bits = 8
        if (present(depth)) bits = depth
        cover = 255
        if (present(alpha)) cover = alpha
        select case (kind)
        case (2); channels = 3
        case (4); channels = 2
        case (6); channels = 4
        case default; channels = 1
        end select
        allocate (raw(height * (1 + width * channels * bits / 8)))
        at = 0
        do row = 1, height
            at = at + 1
            raw(at) = 0
            do column = 1, width
                value = values(column, row)
                select case (kind)
                case (2, 6)
                    raw(at + 1) = byte(value)
                    raw(at + 2) = byte(value)
                    raw(at + 3) = byte(value)
                    if (present(red_only)) raw(at + 2:at + 3) = 0
                    if (kind == 6) raw(at + 4) = byte(cover)
                case (4)
                    raw(at + 1) = byte(value)
                    raw(at + 2) = byte(cover)
                case default
                    raw(at + 1:at + bits / 8) = byte(value)
                end select
                at = at + channels * bits / 8
            end do
        end do
        ! zlib: Kopf, ungepackte Blöcke, Adler-32 (höchstwertiges Byte zuerst).
        stream = [integer(c_int8_t) :: 120, 1]
        start = 1
        do
            block = min(65535, size(raw) - start + 1)
            stream = [stream, byte(merge(1, 0, start + block > size(raw))), byte(iand(block, 255)), byte(block / 256), &
                      byte(iand(not(block), 255)), byte(iand(ishft(not(block), -8), 255)), raw(start:start + block - 1)]
            start = start + block
            if (start > size(raw)) exit
        end do
        a = 1
        b = 0
        do at = 1, size(raw)
            a = mod(a + iand(int(raw(at)), 255), 65521)
            b = mod(b + a, 65521)
        end do
        stream = [stream, be32(int(b, c_int64_t) * 65536 + a)]
        file = [integer(c_int8_t) :: -119, 80, 78, 71, 13, 10, 26, 10]
        if (present(broken)) file(4) = 88
        file = [file, chunk('IHDR', [be32(int(width, c_int64_t)), be32(int(height, c_int64_t)), byte(bits), byte(kind), &
                                     byte(0), byte(0), byte(0)])]
        if (kind == 3) file = [file, chunk('PLTE', [byte(0), byte(0), byte(0)])]
        if (present(transparent)) file = [file, chunk('tRNS', [byte(0), byte(0)])]
        file = [file, chunk('IDAT', stream), chunk('IEND', [integer(c_int8_t) ::])]
        call write_bytes(path, file)
    end subroutine write_mask

    function chunk(kind, data) result(bytes)
        character(len=4), intent(in) :: kind
        integer(c_int8_t), intent(in) :: data(:)
        integer(c_int8_t), allocatable :: bytes(:)

        integer(c_int8_t), allocatable :: body(:)
        integer :: i

        body = [(byte(ichar(kind(i:i))), i = 1, 4), data]
        bytes = [be32(int(size(data), c_int64_t)), body, be32(crc32(body))]
    end function chunk

    function be32(value) result(bytes)
        integer(c_int64_t), intent(in) :: value
        integer(c_int8_t) :: bytes(4)

        integer :: i

        do i = 1, 4
            bytes(i) = byte(int(iand(ishft(value, -8 * (4 - i)), 255_c_int64_t)))
        end do
    end function be32

    elemental integer(c_int8_t) function byte(value)
        integer, intent(in) :: value

        byte = int(merge(value - 256, value, value > 127), c_int8_t)
    end function byte

    subroutine write_bytes(path, bytes)
        character(len=*), intent(in) :: path
        integer(c_int8_t), intent(in) :: bytes(:)

        integer :: unit

        open (newunit=unit, file=path, access='stream', form='unformatted', status='replace', action='write')
        write (unit) bytes
        close (unit)
    end subroutine write_bytes

end program lens_dirt_check
