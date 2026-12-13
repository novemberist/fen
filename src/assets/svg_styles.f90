! SVG-Präsentationseigenschaften (Attribute und style-Attribut), Farben, Längen und Transformationslisten, ohne
! CSS-Maschine. Unbekannte Eigenschaften sind ein Fehler, nichts wird still ausgelassen.
!
! Attribute kommen vom XML-Leser des Umwandlers (convert_xml); eine Transformationsliste mit falscher Zahl von
! Werten (etwa `translate(1 2 3)`) ist ein Fehler; Farbnamen gelten unabhängig von der Schreibweise; die Matrix
! eines Elements bleibt endlich und unter 1e12.
module svg_styles
    use :: convert_xml, only: xml_attribute
    use :: svg_types
    implicit none
    private

    public :: svg_read_style, svg_read_transform, svg_length_value, svg_attribute_value, svg_has_attribute

    integer, parameter :: wp = SVG_REAL
    real(wp), parameter :: PI = acos(-1.0_wp)
    character(len=*), parameter :: HEX_DIGITS = '0123456789abcdef'
    ! Größter Betrag einer Matrixeinträge nach einer Transformationsliste.
    real(wp), parameter :: MAX_MATRIX = 1.0e12_wp

contains

    ! Wert des Attributs `name` ohne Namensraum (das letzte, falls mehrere), sonst `default`.
    function svg_attribute_value(attrs, name, default) result(value)
        type(xml_attribute), intent(in) :: attrs(:)
        character(len=*), intent(in) :: name
        character(len=*), intent(in), optional :: default
        character(len=:), allocatable :: value
        integer :: i

        value = ''
        if (present(default)) value = default
        do i = 1, size(attrs)
            if (len(attrs(i)%uri) == 0 .and. attrs(i)%name == name) value = attrs(i)%value
        end do
    end function svg_attribute_value

    logical function svg_has_attribute(attrs, name) result(found)
        type(xml_attribute), intent(in) :: attrs(:)
        character(len=*), intent(in) :: name
        integer :: i

        found = .false.
        do i = 1, size(attrs)
            if (len(attrs(i)%uri) == 0 .and. attrs(i)%name == name) found = .true.
        end do
    end function svg_has_attribute

    pure function lower_case(text) result(lowered)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: lowered
        integer :: i

        lowered = text
        do i = 1, len(text)
            if (text(i:i) >= 'A' .and. text(i:i) <= 'Z') lowered(i:i) = achar(iachar(text(i:i)) + 32)
        end do
    end function lower_case

    ! Eine Länge: Zahl, einheitenlos oder mit px. Andere Einheiten sind ein Fehler.
    function svg_length_value(text, error) result(value)
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: value
        character(len=:), allocatable :: trimmed
        integer :: pos
        logical :: ok

        trimmed = trim(adjustl(text))
        pos = 1
        call svg_read_number(trimmed, pos, value, ok)
        if (.not. ok) then
            value = 0.0_wp
            error = 'SVG: ungültige Zahl ' // text
            return
        end if
        if (len(trimmed) >= pos) then
            if (trim(adjustl(trimmed(pos:))) /= 'px') error = 'SVG: nur einheitenlose Längen oder px unterstützt: ' // text
        end if
    end function svg_length_value

    ! Wert 0 bis 1 aus "50%" oder, durch `full` geteilt, aus einer Zahl.
    function channel_value(text, full, error) result(value)
        character(len=*), intent(in) :: text
        real(wp), intent(in) :: full
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: value
        character(len=:), allocatable :: trimmed

        trimmed = trim(adjustl(text))
        if (len(trimmed) > 0) then
            if (trimmed(len(trimmed):) == '%') then
                value = svg_length_value(trimmed(:len(trimmed) - 1), error) / 100.0_wp
                value = max(0.0_wp, min(1.0_wp, value))
                return
            end if
        end if
        value = max(0.0_wp, min(1.0_wp, svg_length_value(trimmed, error) / full))
    end function channel_value

    ! Hexfarbe #rgb, #rgba, #rrggbb oder #rrggbbaa.
    subroutine hex_color(value, paint, error)
        character(len=*), intent(in) :: value
        type(svg_paint), intent(inout) :: paint
        character(len=:), allocatable, intent(inout) :: error
        integer :: digits(8), n, i, channels(4)

        n = len(value) - 1
        if (n /= 3 .and. n /= 4 .and. n /= 6 .and. n /= 8) then
            error = 'SVG: ungültige Hexfarbe ' // value
            return
        end if
        do i = 1, n
            digits(i) = index(HEX_DIGITS, lower_case(value(i + 1:i + 1))) - 1
            if (digits(i) < 0) then
                error = 'SVG: ungültige Hexfarbe ' // value
                return
            end if
        end do
        channels = [0, 0, 0, 255]
        if (n <= 4) then
            channels(:n) = 17 * digits(:n)
        else
            channels(:n / 2) = 16 * digits(1:n:2) + digits(2:n:2)
        end if
        paint%kind = SVG_PAINT_RGB
        paint%rgb = real(channels(:3), wp) / 255.0_wp
        paint%alpha = real(channels(4), wp) / 255.0_wp
    end subroutine hex_color

    ! rgb(r, g, b) mit Zahlen 0 bis 255 oder Prozenten; body steht zwischen den Klammern.
    subroutine rgb_function(body, paint, error)
        character(len=*), intent(in) :: body
        type(svg_paint), intent(inout) :: paint
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: rgb(3)
        integer :: pos, comma, i

        pos = 1
        do i = 1, 3
            if (i < 3) then
                comma = index(body(pos:), ',')
                if (comma == 0) then
                    error = 'SVG: nicht unterstützte Farbe rgb(' // body // ')'
                    return
                end if
                rgb(i) = channel_value(body(pos:pos + comma - 2), 255.0_wp, error)
                pos = pos + comma
            else
                rgb(i) = channel_value(body(pos:), 255.0_wp, error)
            end if
            if (len(error) > 0) return
        end do
        paint%kind = SVG_PAINT_RGB
        paint%rgb = rgb
        paint%alpha = 1.0_wp
    end subroutine rgb_function

    ! Hat der Text die Form rgb(...)? (Fortran wertet .and. nicht verkürzt aus, die Länge wird deshalb zuerst geprüft.)
    logical function is_rgb_function(value) result(yes)
        character(len=*), intent(in) :: value

        yes = .false.
        if (len(value) <= 5) return
        yes = lower_case(value(:4)) == 'rgb(' .and. value(len(value):) == ')'
    end function is_rgb_function

    ! Farbangabe: none, currentColor, transparent, Namen, Hex, rgb(). "inherit" lässt den geerbten Wert stehen.
    subroutine paint_value(text, paint, error)
        character(len=*), intent(in) :: text
        type(svg_paint), intent(inout) :: paint
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: value

        value = trim(adjustl(text))
        if (value == 'inherit') return
        if (len(value) == 0) then
            error = 'SVG: leere Farbe'
            return
        end if
        paint%alpha = 1.0_wp
        select case (lower_case(value))
        case ('none')
            paint%kind = SVG_PAINT_NONE
        case ('currentcolor')
            paint%kind = SVG_PAINT_CURRENT
        case ('transparent')
            paint%kind = SVG_PAINT_RGB
            paint%rgb = 0.0_wp
            paint%alpha = 0.0_wp
        case ('black'); call hex_color('#000000', paint, error)
        case ('white'); call hex_color('#ffffff', paint, error)
        case ('red'); call hex_color('#ff0000', paint, error)
        case ('green'); call hex_color('#008000', paint, error)
        case ('blue'); call hex_color('#0000ff', paint, error)
        case ('yellow'); call hex_color('#ffff00', paint, error)
        case ('gray', 'grey'); call hex_color('#808080', paint, error)
        case ('orange'); call hex_color('#ffa500', paint, error)
        case default
            if (value(1:1) == '#') then
                call hex_color(value, paint, error)
            else if (is_rgb_function(value)) then
                call rgb_function(value(5:len(value) - 1), paint, error)
            else
                error = 'SVG: nicht unterstützte Farbe ' // value
            end if
        end select
    end subroutine paint_value

    logical function is_presentation(name) result(known)
        character(len=*), intent(in) :: name

        select case (name)
        case ('fill', 'stroke', 'color', 'fill-opacity', 'stroke-opacity', 'opacity', 'stroke-width', 'fill-rule', &
              'stroke-linecap', 'stroke-linejoin', 'stroke-miterlimit')
            known = .true.
        case default
            known = .false.
        end select
    end function is_presentation

    ! Setzt eine Eigenschaft im Stil.
    subroutine set_property(name, text, style, error)
        character(len=*), intent(in) :: name, text
        type(svg_style), intent(inout) :: style
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: value
        real(wp) :: v

        value = trim(adjustl(text))
        if (value == 'inherit' .and. name /= 'opacity') return
        select case (name)
        case ('fill'); call paint_value(value, style%fill, error)
        case ('stroke'); call paint_value(value, style%stroke, error)
        case ('color'); call paint_value(value, style%color, error)
        case ('fill-rule')
            select case (value)
            case ('nonzero'); style%rule = SVG_NONZERO
            case ('evenodd'); style%rule = SVG_EVENODD
            case default; error = 'SVG: unbekannte Füllregel ' // value
            end select
        case ('stroke-linecap')
            select case (value)
            case ('butt'); style%cap = SVG_CAP_BUTT
            case ('round'); style%cap = SVG_CAP_ROUND
            case ('square'); style%cap = SVG_CAP_SQUARE
            case default; error = 'SVG: unbekanntes Linienende ' // value
            end select
        case ('stroke-linejoin')
            select case (value)
            case ('miter'); style%join = SVG_JOIN_MITER
            case ('round'); style%join = SVG_JOIN_ROUND
            case ('bevel'); style%join = SVG_JOIN_BEVEL
            case default; error = 'SVG: unbekannte Linienverbindung ' // value
            end select
        case ('opacity', 'fill-opacity', 'stroke-opacity')
            v = channel_value(value, 1.0_wp, error)
            if (len(error) > 0) return
            select case (name)
            case ('opacity'); style%opacity = v
            case ('fill-opacity'); style%fill_opacity = v
            case default; style%stroke_opacity = v
            end select
        case ('stroke-width')
            v = svg_length_value(value, error)
            if (len(error) > 0) return
            if (v < 0.0_wp) then
                error = 'SVG: negative Konturbreite'
                return
            end if
            style%stroke_width = v
        case ('stroke-miterlimit')
            v = svg_length_value(value, error)
            if (len(error) > 0) return
            if (v < 1.0_wp) then
                error = 'SVG: stroke-miterlimit muss mindestens 1 sein'
                return
            end if
            style%miter_limit = v
        case default
            error = 'SVG: nicht unterstützte Stileigenschaft ' // name
        end select
    end subroutine set_property

    ! Liest die Präsentationsattribute und das style-Attribut in den Stil (der geerbte Stil steht schon darin).
    ! opacity erbt nicht: Gruppen werden beim Zeichnen als eigene Ebene zusammengesetzt.
    subroutine svg_read_style(attrs, style, error)
        type(xml_attribute), intent(in) :: attrs(:)
        type(svg_style), intent(inout) :: style
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: text, part
        integer :: i, pos, finish, colon

        style%opacity = 1.0_wp
        do i = 1, size(attrs)
            if (len(attrs(i)%uri) > 0) cycle
            if (is_presentation(attrs(i)%name)) call set_property(attrs(i)%name, attrs(i)%value, style, error)
            if (len(error) > 0) return
        end do
        text = svg_attribute_value(attrs, 'style')
        pos = 1
        do while (pos <= len(text))
            finish = index(text(pos:), ';')
            if (finish == 0) finish = len(text) - pos + 2
            part = trim(adjustl(text(pos:pos + finish - 2)))
            pos = pos + finish
            if (len(part) == 0) cycle
            colon = index(part, ':')
            if (colon < 2) then
                error = 'SVG: ungültige style-Deklaration'
                return
            end if
            call set_property(trim(part(:colon - 1)), part(colon + 1:), style, error)
            if (len(error) > 0) return
        end do
    end subroutine svg_read_style

    ! Liest eine Transformationsliste (matrix, translate, scale, rotate, skewX, skewY) zu einer Matrix.
    subroutine svg_read_transform(text, m, error)
        character(len=*), intent(in) :: text
        real(wp), intent(out) :: m(2, 3)
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: name
        integer :: pos, start, close, n
        real(wp) :: v(6), t(2, 3)
        logical :: ok

        m = SVG_IDENTITY
        pos = 1
        do
            call svg_skip_separators(text, pos)
            if (pos > len(text)) exit
            start = pos
            do while (pos <= len(text))
                if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ', text(pos:pos)) == 0) exit
                pos = pos + 1
            end do
            name = text(start:pos - 1)
            call svg_skip_separators(text, pos)
            if (pos > len(text)) then
                error = 'SVG: unvollständige Transformation ' // name
                return
            end if
            close = 0
            if (text(pos:pos) == '(') close = index(text(pos + 1:), ')')
            if (close == 0) then
                error = 'SVG: ungültige Transformationsliste ' // text
                return
            end if
            call svg_read_numbers(text(pos + 1:pos + close - 1), v, n, ok)
            pos = pos + close + 1
            if (.not. ok) then
                error = 'SVG: ungültige Zahlen in Transformation ' // name
                return
            end if
            call transform_matrix(name, v, n, t, error)
            if (len(error) > 0) return
            m = svg_multiply(m, t)
            if (maxval(abs(m)) > MAX_MATRIX) then
                error = 'SVG: Transformationsbereich überschritten'
                return
            end if
        end do
    end subroutine svg_read_transform

    ! Die Matrix einer einzelnen Transformation mit den n Werten aus v.
    subroutine transform_matrix(name, v, n, t, error)
        character(len=*), intent(in) :: name
        real(wp), intent(in) :: v(6)
        integer, intent(in) :: n
        real(wp), intent(out) :: t(2, 3)
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: angle, c, s, rotation(2, 3), before(2, 3), after(2, 3)
        logical :: count_ok

        t = SVG_IDENTITY
        count_ok = .true.
        select case (name)
        case ('matrix')
            count_ok = n == 6
            if (count_ok) t = reshape(v, [2, 3])
        case ('translate')
            count_ok = n == 1 .or. n == 2
            if (count_ok) t(:, 3) = [v(1), merge(v(2), 0.0_wp, n == 2)]
        case ('scale')
            count_ok = n == 1 .or. n == 2
            if (count_ok) then
                t(1, 1) = v(1)
                t(2, 2) = merge(v(2), v(1), n == 2)
            end if
        case ('rotate')
            count_ok = n == 1 .or. n == 3
            if (count_ok) then
                angle = modulo(v(1), 360.0_wp) * PI / 180.0_wp
                c = cos(angle)
                s = sin(angle)
                rotation = SVG_IDENTITY
                rotation(:, 1) = [c, s]
                rotation(:, 2) = [-s, c]
                if (n == 3) then
                    before = SVG_IDENTITY
                    after = SVG_IDENTITY
                    before(:, 3) = v(2:3)
                    after(:, 3) = -v(2:3)
                    rotation = svg_multiply(before, svg_multiply(rotation, after))
                end if
                t = rotation
            end if
        case ('skewX', 'skewY')
            count_ok = n == 1
            if (count_ok) then
                angle = modulo(v(1), 180.0_wp) * PI / 180.0_wp
                if (abs(cos(angle)) < 1.0e-8_wp) then
                    error = 'SVG: Scherwinkel ohne Tangens in ' // name
                    return
                end if
                if (name == 'skewX') t(1, 2) = tan(angle)
                if (name == 'skewY') t(2, 1) = tan(angle)
            end if
        case default
            error = 'SVG: unbekannte Transformation ' // name
            return
        end select
        if (.not. count_ok) error = 'SVG: falsche Zahl von Werten in Transformation ' // name
    end subroutine transform_matrix

end module svg_styles
