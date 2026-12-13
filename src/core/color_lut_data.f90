! SDR-Look v1: reine Zahlen, R am schnellsten; kein GPU-Gerät und keine Farbdekodierung.
module color_lut_data
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: images, only: decoded_image, decode_bytes
    implicit none
    private
    public :: lut_data, read_lut, sample_lut, sample_lut_reference, lut_size_valid
    integer(int64), parameter, public :: LUT_FILE_BYTES = 32_int64 * 1024 * 1024
    integer, parameter :: LINE_BYTES = 4096
    type :: cube_input
        integer :: unit, length, offset = 0, at = 1, available = 0
        character(len=16384) :: buffer
    end type
    type :: lut_data
        logical :: indexed = .false.
        real(c_float), allocatable :: values(:, :, :, :)
    contains
        procedure :: clear
        procedure :: bytes
    end type
contains
    pure logical function lut_size_valid(n) result(ok)
        integer, intent(in) :: n
        ok = n == 16 .or. n == 32 .or. n == 64
    end function

    subroutine clear(self)
        class(lut_data), intent(inout) :: self
        self%indexed = .false.
        if (allocated(self%values)) deallocate(self%values)
    end subroutine

    pure function bytes(self) result(count)
        class(lut_data), intent(in) :: self
        integer(int64) :: count
        count = 0
        if (allocated(self%values)) count = size(self%values, kind=int64) * 4
    end function

    ! Fehler lassen das Ergebnis leer; Meldung gehört dem Aufrufer (mit Pfadkontext).
    subroutine read_lut(path, data, error, max_bytes)
        character(len=*), intent(in) :: path
        type(lut_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        integer(int64), optional, intent(in) :: max_bytes
        integer(int64) :: budget
        integer :: unit, status, length
        integer(int64) :: file_bytes
        error = ''
        budget = LUT_FILE_BYTES
        if (present(max_bytes)) budget = min(budget,max_bytes)
        open(newunit=unit, file=path, access='stream', form='unformatted', status='old', action='read', iostat=status)
        if (status /= 0) then
            error = 'Datei nicht lesbar'
            return
        end if
        inquire(unit=unit, size=file_bytes, iostat=status)
        if (status /= 0 .or. file_bytes < 1 .or. file_bytes > LUT_FILE_BYTES) then
            error = 'Dateigröße außerhalb 1..32 MiB'
        else
            length = len_trim(path)
            if (length >= 5) then
                if (path(length-4:length) == '.cube') then
                    call read_cube(unit, int(file_bytes), data, error, budget)
                else if (path(length-3:length) == '.png') then
                    call read_strip(unit, int(file_bytes), data, error, budget)
                else
                    error = 'Endung muss .cube oder .png sein'
                end if
            else
                error = 'Endung muss .cube oder .png sein'
            end if
        end if
        close(unit)
        if (len(error) /= 0) call data%clear()
    end subroutine

    ! Ein Byte über dem Limit wird noch erkannt, niemals still abgeschnitten. CRLF zählt beide Bytes.
    subroutine next_line(input, line, ended, error)
        type(cube_input), intent(inout) :: input
        character(len=*), intent(out) :: line
        logical, intent(out) :: ended
        character(len=:), allocatable, intent(out) :: error
        character :: ch
        integer :: status, used, block
        line = ''; error = ''; ended = .false.; used = 0
        do
            if (input%at > input%available) then
                block = min(len(input%buffer),input%length-input%offset)
                if (block == 0) then
                    ended = used == 0
                    exit
                end if
                read(input%unit, iostat=status) input%buffer(:block)
                if (status /= 0) then
                    error = 'Lesefehler'
                    exit
                end if
                input%offset = input%offset+block
                input%available = block; input%at = 1
            end if
            ch = input%buffer(input%at:input%at)
            input%at = input%at+1
            if (ch == achar(10)) exit
            used = used + 1
            if (used > len(line)) then
                error = 'Zeile länger als 4096 Bytes'
                exit
            end if
            line(used:used) = ch
        end do
        if (used > 0 .and. used <= len(line)) then
            if (line(used:used) == achar(13)) line(used:used) = ' '
        end if
    end subroutine

    ! Nur Leerzeichen/Tab trennen Tokens. Kommentare beginnen außerhalb eines TITLE bei #.
    subroutine tokens(line, words, count)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: words(:)
        integer, intent(out) :: count
        integer :: at, first, last
        words = ''; count = 0; at = 1; last = len_trim(line)
        do while (at <= last)
            if (line(at:at) == '#') exit
            if (line(at:at) == ' ' .or. line(at:at) == achar(9)) then
                at = at + 1
                cycle
            end if
            first = at
            do while (at <= last)
                if (index(' ' // achar(9) // '#', line(at:at)) /= 0) exit
                at = at + 1
            end do
            count = count + 1
            if (count > size(words)) return
            words(count) = line(first:at-1)
        end do
    end subroutine

    ! Enges Dezimalformat verhindert list-directed Sonderfälle (Komma, /, Wiederholung, D, NaN).
    logical function number(word, value) result(ok)
        character(len=*), intent(in) :: word
        real(c_float), intent(out) :: value
        integer :: at, n, digits, status, exponent, exponent_sign, first, before, ordinal, power, finish
        real(real64) :: wide
        ok = .false.; value = 0; n = len_trim(word); at = 1; digits = 0
        if (n == 0) return
        if (index('+-', word(at:at)) /= 0) at = at + 1
        do while (at <= n)
            if (index('0123456789', word(at:at)) == 0) exit
            digits = digits + 1; at = at + 1
        end do
        if (at <= n) then
            if (word(at:at) == '.') then
                at = at + 1
                do while (at <= n)
                    if (index('0123456789', word(at:at)) == 0) exit
                    digits = digits + 1; at = at + 1
                end do
            end if
        end if
        if (digits == 0) return
        if (at <= n) then
            if (index('eE', word(at:at)) == 0) return
            at = at + 1
            if (at <= n) then
                if (index('+-', word(at:at)) /= 0) at = at + 1
            end if
            digits = 0
            do while (at <= n)
                if (index('0123456789', word(at:at)) == 0) return
                digits = digits + 1; at = at + 1
            end do
            if (digits == 0) return
        end if
        ! Bereich vor dem Laufzeitleser dezimal prüfen: kein Überlauf/Unterlauf durch 1e9999,
        ! und auch 1.000…001 darf nicht erst durch Double-Rundung als eins gelten.
        finish = scan(word(:n),'eE')
        if (finish == 0) finish = n+1
        exponent = 0; exponent_sign = 1
        at = finish+1
        if (at <= n) then
            if (word(at:at) == '-') exponent_sign = -1
            if (index('+-',word(at:at)) /= 0) at = at+1
            do while (at <= n)
                exponent = min(100000,exponent*10+index('0123456789',word(at:at))-1)
                at = at+1
            end do
        end if
        exponent = exponent*exponent_sign
        first = 0; before = 0; ordinal = 0
        do at = 1, finish-1
            if (index('+-',word(at:at)) /= 0) cycle
            if (word(at:at) == '.') then
                before = ordinal+1
                cycle
            end if
            ordinal = ordinal+1
            if (word(at:at) /= '0' .and. first == 0) first = ordinal
        end do
        if (first == 0) then
            ok = .true.; return
        end if
        if (word(1:1) == '-') return
        if (before == 0) before = ordinal+1
        power = before-1-first+exponent
        if (power > 0) return
        if (power == 0) then
            ! Genau eine Eins, alle anderen Mantissenziffern null, bedeutet exakt 1.
            digits = 0
            do at = 1, finish-1
                if (index('+.0',word(at:at)) /= 0) cycle
                if (word(at:at) /= '1') return
                digits = digits+1
            end do
            if (digits /= 1) return
        end if
        if (power < -46) then
            ok = .true.; return
        end if
        read(word, *, decimal='point', iostat=status) wide
        if (status /= 0) return
        if (.not. ieee_is_finite(wide)) return
        if (wide < 0 .or. wide > 1) return
        value = real(wide, c_float); ok = .true.
    end function

    pure logical function all_zero(words) result(ok)
        character(len=*), intent(in) :: words(:)
        integer :: i, at
        character(len=:), allocatable :: mantissa
        ok = .false.
        do i = 1, size(words)
            at = scan(trim(words(i)), 'eE')
            if (at == 0) at = len_trim(words(i))+1
            mantissa = words(i)(:at-1)
            if (verify(mantissa, '+-.0') /= 0) return
        end do
        ok = .true.
    end function

    pure logical function all_one(words) result(ok)
        character(len=*), intent(in) :: words(:)
        ! Für die Domain 1 erlaubte Normalformen. Keine gerundete Näherung an eins.
        integer :: i, at, exponent, status, point, first
        character(len=:), allocatable :: mantissa, exponent_text
        ok = .false.
        do i = 1, size(words)
            at = scan(trim(words(i)), 'eE')
            exponent = 0
            if (at == 0) then
                mantissa = trim(words(i))
            else
                mantissa = words(i)(:at-1)
                exponent_text = trim(words(i)(at+1:))
                ! Riesige Exponenten können keine Domain 1 darstellen; vorher begrenzen.
                if (len(exponent_text) > 6) return
                read(exponent_text,*,iostat=status) exponent
                if (status /= 0) return
            end if
            if (mantissa(1:1) == '+') mantissa = mantissa(2:)
            if (mantissa(1:1) == '-') return
            point = index(mantissa,'.')
            if (point == 0) point = len(mantissa)+1
            first = 0
            do at = 1, len(mantissa)
                if (mantissa(at:at) == '.') cycle
                if (mantissa(at:at) == '0') cycle
                if (mantissa(at:at) /= '1' .or. first /= 0) return
                first = at
            end do
            if (first == 0) return
            ! Die Stelle der einzigen Eins muss nach Exponentverschiebung die Einerstelle sein.
            if (first > point) first = first-1
            if (point-first-1+exponent /= 0) return
        end do
        ok = .true.
    end function

    subroutine read_cube(unit, file_bytes, data, error, budget)
        integer, intent(in) :: unit, file_bytes
        type(lut_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        integer(int64), intent(in) :: budget
        type(cube_input) :: input
        character(len=LINE_BYTES) :: line, words(5)
        character(len=32) :: context
        integer :: count, n, status, row, records, channel, r, g, b, at, closing
        real(c_float) :: triple(3)
        logical :: ended, minimum, maximum, title
        error = ''; n = 0; row = 0; records = 0; minimum = .false.; maximum = .false.; title = .false.
        input%unit = unit; input%length = file_bytes
        do
            call next_line(input, line, ended, error)
            if (ended) exit
            row = row + 1
            if (len(error) /= 0) exit
            call tokens(line, words, count)
            if (count == 0) cycle
            select case(trim(words(1)))
            case('TITLE')
                if (title .or. records > 0) then
                    error = 'TITLE doppelt oder nach Daten'; exit
                end if
                at = index(line, 'TITLE') + 5
                do while (at <= len_trim(line))
                    if (index(' ' // achar(9),line(at:at)) == 0) exit
                    at = at+1
                end do
                line = line(at:)
                if (line(1:1) /= '"') then
                    error = 'TITLE erwartet Anführungszeichen'; exit
                end if
                closing = index(line(2:), '"') + 1
                if (closing <= 1) then
                    error = 'TITLE nicht abgeschlossen'; exit
                end if
                call tokens(line(closing+1:),words,count)
                if (count /= 0) then
                    error = 'Zusätzliche Daten nach TITLE'; exit
                end if
                title = .true.
            case('LUT_3D_SIZE')
                if (n /= 0 .or. records > 0 .or. count /= 2) then
                    error = 'LUT_3D_SIZE fehlt Wert, ist doppelt oder steht nach Daten'; exit
                end if
                select case(trim(words(2)))
                case('16'); n = 16
                case('32'); n = 32
                case('64'); n = 64
                case default
                    error = 'LUT_3D_SIZE nur 16, 32 oder 64'; exit
                end select
                if (16_int64*n**3 > budget) then
                    error = 'LUT-CPU-Vorrat überschreitet 32 MiB'; exit
                end if
                allocate(data%values(4,n,n,n), stat=status)
                if (status /= 0) then
                    error = 'CPU-Speicher nicht verfügbar'; exit
                end if
                data%values = 1
            case('DOMAIN_MIN', 'DOMAIN_MAX')
                if (count /= 4 .or. records > 0) then
                    error = 'Domain erwartet drei Werte vor Daten'; exit
                end if
                do channel = 1, 3
                    if (.not. number(trim(words(channel+1)), triple(channel))) exit
                end do
                if (channel /= 4) then
                    error = 'Domain ungültig'; exit
                end if
                if (trim(words(1)) == 'DOMAIN_MIN') then
                    if (minimum .or. .not. all_zero(words(2:4))) then
                        error = 'DOMAIN_MIN nur einmal und 0 0 0'; exit
                    end if
                    minimum = .true.
                else
                    if (maximum .or. .not. all_one(words(2:4))) then
                        error = 'DOMAIN_MAX nur einmal und 1 1 1'; exit
                    end if
                    maximum = .true.
                end if
            case default
                if (n == 0 .or. count /= 3) then
                    error = 'Unbekannte Direktive oder RGB-Tripel ohne Größe'; exit
                end if
                if (records >= n**3) then
                    error = 'Zusätzliche Daten nach N³ Tripeln'; exit
                end if
                do channel = 1, 3
                    if (.not. number(trim(words(channel)), triple(channel))) exit
                end do
                if (channel /= 4) then
                    error = 'RGB erwartet drei endliche Dezimalzahlen in 0..1'; exit
                end if
                r = mod(records,n)+1; g = mod(records/n,n)+1; b = records/(n*n)+1
                data%values(1:3,r,g,b) = triple
                records = records + 1
            end select
        end do
        if (len(error) == 0) then
            if (n == 0 .or. records /= n**3) error = 'Größe fehlt oder Anzahl der RGB-Tripel stimmt nicht'
        end if
        if (len(error) /= 0) then
            write(context,'(a,i0,a)') 'Zeile ', max(1,row), ': '
            error = trim(context) // ' ' // error
        end if
    end subroutine

    ! Vor dem Decoder IHDR prüfen: keine Graustufen, 16 Bit oder riesige Entpackung.
    subroutine read_strip(unit, file_bytes, data, error, budget)
        integer, intent(in) :: unit, file_bytes
        type(lut_data), intent(out) :: data
        character(len=:), allocatable, intent(out) :: error
        integer(int64), intent(in) :: budget
        integer(c_int8_t), allocatable, target :: content(:)
        type(decoded_image) :: image
        integer :: status, n, width, r, g, b, channel, x
        integer :: header(29)
        error = ''
        if (file_bytes < 33) then
            error = 'PNG-Kopf fehlt'; return
        end if
        allocate(content(file_bytes), stat=status)
        if (status /= 0) then
            error = 'CPU-Speicher für PNG nicht verfügbar'; return
        end if
        read(unit, iostat=status) content
        if (status /= 0) then
            error = 'PNG nicht lesbar'; return
        end if
        header = iand(int(content(:29)),255)
        if (any(header(:8) /= [137,80,78,71,13,10,26,10]) .or. &
            any(header(9:16) /= [0,0,0,13,73,72,68,82])) then
            error = 'PNG-Signatur oder IHDR ungültig'; return
        end if
        ! Hohe Größenbytes zuerst prüfen, damit kein Integer überlaufen kann.
        if (any(header(17:18) /= 0) .or. any(header(21:23) /= 0)) then
            error = 'PNG-Maße nicht N²×N'; return
        end if
        width = header(19)*256 + header(20); n = header(24)
        if (.not. lut_size_valid(n) .or. width /= n*n) then
            error = 'PNG-Maße nicht N²×N für N=16/32/64'; return
        end if
        data%indexed = header(26) == 3
        if (data%indexed) then
            if (.not.any(header(25) == [1,2,4,8])) then
                error = 'Ungültige Bittiefe der indizierten LUT'; return
            end if
        else if (header(25) /= 8 .or. (header(26) /= 2 .and. header(26) /= 6)) then
            error = 'PNG muss RGB8 oder deckendes RGBA8 sein'; return
        end if
        if (any(header(27:28) /= 0) .or. header(29) > 1) then
            error = 'PNG-Kompression/Filter/Interlace ungültig'; return
        end if
        if (16_int64*n**3 > budget) then
            error = 'LUT-CPU-Vorrat überschreitet 32 MiB'; return
        end if
        image = decode_bytes('SDR-LUT', content)
        if (.not. image%valid()) then
            error = 'PNG-Decoder fehlgeschlagen'; return
        end if
        if (image%width /= width .or. image%height /= n .or. image%translucent) then
            error = 'PNG-Maße oder Deckkraft ungültig'
        else
            allocate(data%values(4,n,n,n), stat=status)
            if (status /= 0) then
                error = 'CPU-Speicher nicht verfügbar'
            else
                data%values = 1
                do b = 0, n-1
                    do g = 0, n-1
                        do r = 0, n-1
                            x = r+b*n
                            do channel = 1, 3
                                data%values(channel,r+1,g+1,b+1) = &
                                    real(iand(int(image%rows(4*x+channel,g+1)),255),c_float)/255.0_c_float
                            end do
                        end do
                    end do
                end do
            end if
        end if
        call image%release()
    end subroutine

    ! CPU-Orakel für den späteren Shader. Ungültige Daten/Eingaben ergeben sicher Schwarz.
    pure function sample_lut(data, rgb) result(color)
        type(lut_data), intent(in) :: data
        real(c_float), intent(in) :: rgb(3)
        real(c_float) :: color(3), p(3), t(3), a(3), b(3), c(3), d(3)
        integer :: lo(3), hi(3), n
        color = 0
        if (.not. allocated(data%values)) return
        if (.not. all(ieee_is_finite(rgb))) return
        n = size(data%values,2)
        if (.not. lut_size_valid(n)) return
        if (any(shape(data%values) /= [4,n,n,n])) return
        p = min(1.0_c_float,max(0.0_c_float,rgb))*real(n-1,c_float)
        if (data%indexed) then
            lo = 1 + nint(p)
            color = data%values(1:3,lo(1),lo(2),lo(3))
            return
        end if
        lo = min(int(p)+1,n-1); hi = lo+1; t = p-real(lo-1,c_float)
        a = data%values(1:3,lo(1),lo(2),lo(3))*(1-t(1)) + data%values(1:3,hi(1),lo(2),lo(3))*t(1)
        b = data%values(1:3,lo(1),hi(2),lo(3))*(1-t(1)) + data%values(1:3,hi(1),hi(2),lo(3))*t(1)
        c = data%values(1:3,lo(1),lo(2),hi(3))*(1-t(1)) + data%values(1:3,hi(1),lo(2),hi(3))*t(1)
        d = data%values(1:3,lo(1),hi(2),hi(3))*(1-t(1)) + data%values(1:3,hi(1),hi(2),hi(3))*t(1)
        color = ((1-t(2))*a+t(2)*b)*(1-t(3)) + ((1-t(2))*c+t(2)*d)*t(3)
    end function
    ! Unabhängig: acht Gewichte summieren statt der separablen Float-Mischung des Produktionskerns.
    pure function sample_lut_reference(lut,p) result(value)
        type(lut_data), intent(in) :: lut
        real(c_float), intent(in) :: p(3)
        real(real64) :: value(3), position(3), fraction(3), weight
        integer :: base(3), corner(3), side, a, c, d
        value = 0
        if (.not. allocated(lut%values)) return
        if (.not. all(ieee_is_finite(p))) return
        side = size(lut%values,2)
        if (.not. lut_size_valid(side)) return
        if (any(shape(lut%values) /= [4,side,side,side])) return
        position = min(1.0_real64,max(0.0_real64,real(p,real64)))*real(side-1,real64)
        if (lut%indexed) then
            corner = floor(position + 0.5_real64) + 1
            value = real(lut%values(1:3,corner(1),corner(2),corner(3)),real64)
            return
        end if
        base = min(int(position),side-2); fraction = position-real(base,real64)
        value = 0
        do d = 0, 1
            do c = 0, 1
                do a = 0, 1
                    corner = [a,c,d]
                    weight = product(merge(fraction,1-fraction,corner == 1))
                    value = value + weight*real(lut%values(1:3,base(1)+a+1,base(2)+c+1,base(3)+d+1),real64)
                end do
            end do
        end do
    end function

end module color_lut_data
