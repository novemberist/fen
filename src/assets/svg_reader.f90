! Statische SVG-Grafiken (Symbole, Formen für Anzeigen) lesen: Elemente, viewBox, Stile und Transformationen zu
! einer Geometrie (svg_document). Das XML liest der Leser des Umwandlers (convert_xml); Namensräume, Entities,
! Kommentare, Verarbeitungsanweisungen und CDATA behandelt er, DTDs lehnt er ab.
!
! Unterstützt: svg, g, path, rect (auch rx, ry), circle, ellipse, line, polygon, polyline, title und desc; die
! Präsentationsattribute aus svg_styles. Alles andere (Verläufe, Filter, Masken, defs/use, Text, CSS-Klassen,
! eingebettete Bilder, verschachtelte svg, fremde Namensräume wie die von Inkscape) ist ein Fehler, nie still
! ausgelassen: Assets werden als einfaches SVG ("Plain SVG") gespeichert.
!
! Namensräume wie `svg:rect` werden erkannt, Formen ohne Befehle entfallen, Matrix und Zahlen sind auf Endlichkeit
! und Betrag begrenzt, Polygonpunkte werden ohne festes Feld gelesen.
!
! Die Quelle ist fremd: Größe (1 MiB), Tiefe (32), Einträge, Befehle und Koordinaten sind begrenzt, jede Meldung
! beginnt mit "SVG: ".
module svg_reader
    use :: convert_xml, only: xml_reader, xml_event, xml_attribute, XML_START, XML_END, XML_TEXT, XML_EOF
    use :: svg_types
    use :: svg_styles
    use :: svg_paths
    implicit none
    private

    public :: svg_load, svg_parse

    integer, parameter :: wp = SVG_REAL
    character(len=*), parameter :: SVG_NAMESPACE = 'http://www.w3.org/2000/svg'
    character(len=*), parameter :: XML_NAMESPACE = 'http://www.w3.org/XML/1998/namespace'
    ! Attribute, die jedes Element haben darf (zwischen senkrechten Strichen, damit Teilnamen nicht passen).
    character(len=*), parameter :: COMMON_ATTRIBUTES = '|id|version|style|transform|fill|stroke|color|opacity|' // &
        'fill-opacity|stroke-opacity|fill-rule|stroke-width|stroke-linecap|stroke-linejoin|stroke-miterlimit|'

    ! Was von einem offenen Element für seine Kinder gilt.
    type :: context
        character(len=32) :: name = ''
        type(svg_style) :: style
        real(wp) :: transform(2, 3) = SVG_IDENTITY
        logical :: group = .false., metadata = .false.
    end type context

contains

    ! Liest die Datei `path` (1 Byte bis 1 MiB) und zerlegt sie. Bei einem Fehler ist `error` nicht leer.
    subroutine svg_load(path, doc, error)
        character(len=*), intent(in) :: path
        type(svg_document), intent(out) :: doc
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: source
        integer :: unit, io, size_in_bytes

        error = ''
        open (newunit=unit, file=path, status='old', action='read', access='stream', form='unformatted', iostat=io)
        if (io /= 0) then
            error = 'SVG: Datei nicht lesbar: ' // path
            return
        end if
        inquire (unit=unit, size=size_in_bytes)
        if (size_in_bytes <= 0 .or. size_in_bytes > SVG_MAX_BYTES) then
            close (unit)
            error = 'SVG: Dateigröße muss zwischen 1 Byte und 1 MiB liegen'
            return
        end if
        allocate (character(len=size_in_bytes) :: source)
        read (unit, iostat=io) source
        close (unit)
        if (io /= 0) then
            error = 'SVG: Datei nicht vollständig lesbar'
            return
        end if
        call svg_parse(source, doc, error)
    end subroutine svg_load

    ! Zerlegt SVG-Text in eine Geometrie. Bei einem Fehler ist `error` nicht leer und `doc` leer (ready falsch).
    subroutine svg_parse(source, doc, error)
        character(len=*), intent(in) :: source
        type(svg_document), intent(out) :: doc
        character(len=:), allocatable, intent(out) :: error
        type(xml_reader) :: reader
        type(xml_event) :: event
        type(context) :: stack(0:SVG_MAX_DEPTH)
        character(len=:), allocatable :: xml_error
        logical :: ok

        error = ''
        if (len(source) > SVG_MAX_BYTES) then
            error = 'SVG: Quelle größer als 1 MiB'
            return
        end if
        call reader%init(source, ok, xml_error)
        if (.not. ok) then
            error = 'SVG: ' // xml_error
            return
        end if
        do
            call reader%next(event, ok, xml_error)
            if (.not. ok) then
                error = 'SVG: ' // xml_error
                exit
            end if
            select case (event%kind)
            case (XML_START)
                call open_element(event, stack, doc, error)
            case (XML_END)
                call close_element(event, stack, doc, error)
            case (XML_TEXT)
                call check_text(event, stack, error)
            case (XML_EOF)
                exit
            end select
            if (len(error) > 0) exit
        end do
        if (len(error) == 0) then
            if (doc%count == 0 .and. .not. allocated(doc%items)) error = 'SVG: Wurzelelement fehlt'
        end if
        if (len(error) > 0) then
            doc = svg_document()
        else
            doc%ready = .true.
        end if
    end subroutine svg_parse

    pure logical function is_blank(text)
        character(len=*), intent(in) :: text
        integer :: i

        is_blank = .true.
        do i = 1, len(text)
            if (index(' ' // achar(9) // achar(10) // achar(13), text(i:i)) == 0) is_blank = .false.
        end do
    end function is_blank

    ! Text ist nur als Leerraum und in title und desc erlaubt.
    subroutine check_text(event, stack, error)
        type(xml_event), intent(in) :: event
        type(context), intent(in) :: stack(0:)
        character(len=:), allocatable, intent(inout) :: error

        if (is_blank(event%text)) return
        if (event%depth > 0) then
            if (stack(event%depth)%metadata) return
            error = 'SVG: Text nur in title/desc unterstützt'
        else
            error = 'SVG: Text außerhalb des Wurzelelements'
        end if
    end subroutine check_text

    subroutine close_element(event, stack, doc, error)
        type(xml_event), intent(in) :: event
        type(context), intent(in) :: stack(0:)
        type(svg_document), intent(inout) :: doc
        character(len=:), allocatable, intent(inout) :: error
        type(svg_item) :: item

        if (.not. stack(event%depth)%group) return
        item%kind = SVG_GROUP_END
        call svg_add_item(doc, item, error)
    end subroutine close_element

    ! Ein Elementanfang: Namen, Namensraum und Attribute prüfen, Stil und Matrix erben, Form oder Gruppenanfang
    ! eintragen und das Element auf den Stapel legen.
    subroutine open_element(event, stack, doc, error)
        type(xml_event), intent(in) :: event
        type(context), intent(inout) :: stack(0:)
        type(svg_document), intent(inout) :: doc
        character(len=:), allocatable, intent(inout) :: error
        type(context) :: current
        type(svg_item) :: item
        character(len=:), allocatable :: allowed
        real(wp) :: own(2, 3)
        integer :: depth

        depth = event%depth
        if (depth > SVG_MAX_DEPTH) then
            error = 'SVG: mehr als 32 XML-Ebenen'
            return
        end if
        if (len(event%uri) > 0 .and. event%uri /= SVG_NAMESPACE) then
            if (depth == 1) then
                error = 'SVG: falscher XML-Namensraum'
            else
                error = 'SVG: nicht unterstütztes Element <' // event%name // '>'
            end if
            return
        end if
        if (depth == 1) then
            if (event%local /= 'svg') then
                error = 'SVG: genau ein svg-Wurzelelement erwartet'
                return
            end if
        else
            if (.not. stack(depth - 1)%group) then
                error = 'SVG: untergeordnete Elemente nur in svg/g unterstützt'
                return
            end if
            if (event%local == 'svg') then
                error = 'SVG: verschachtelte svg-Viewports werden nicht unterstützt'
                return
            end if
            current%style = stack(depth - 1)%style
            current%transform = stack(depth - 1)%transform
        end if
        allowed = COMMON_ATTRIBUTES
        select case (event%local)
        case ('svg')
            allowed = allowed // 'width|height|viewBox|preserveAspectRatio|'
            current%group = .true.
        case ('g'); current%group = .true.
        case ('path'); allowed = allowed // 'd|'
        case ('rect'); allowed = allowed // 'x|y|width|height|rx|ry|'
        case ('circle'); allowed = allowed // 'cx|cy|r|'
        case ('ellipse'); allowed = allowed // 'cx|cy|rx|ry|'
        case ('line'); allowed = allowed // 'x1|y1|x2|y2|'
        case ('polygon', 'polyline'); allowed = allowed // 'points|'
        case ('title', 'desc'); current%metadata = .true.
        case default
            error = 'SVG: nicht unterstütztes Element <' // event%name // '>'
            return
        end select
        call check_attributes(event, allowed, error)
        if (len(error) > 0) return
        if (event%local == 'svg') call read_root(event%attributes, doc, error)
        if (len(error) > 0) return
        call svg_read_style(event%attributes, current%style, error)
        if (len(error) > 0) return
        call svg_read_transform(svg_attribute_value(event%attributes, 'transform'), own, error)
        if (len(error) > 0) return
        current%transform = svg_multiply(current%transform, own)
        if (maxval(abs(current%transform)) > SVG_MAX_COORDINATE) then
            error = 'SVG: Transformationsbereich überschritten'
            return
        end if
        item%style = current%style
        item%transform = current%transform
        if (current%group) then
            item%kind = SVG_GROUP_BEGIN
            call svg_add_item(doc, item, error)
        else if (.not. current%metadata) then
            item%id = svg_attribute_value(event%attributes, 'id')
            call read_shape(event%local, event%attributes, item, error)
            if (len(error) == 0 .and. item%count > 0) call svg_add_item(doc, item, error)
        end if
        current%name = event%local
        stack(depth) = current
    end subroutine open_element

    ! Jedes Attribut muss in `allowed` stehen; Attribute eines Namensraums nur als xml:space.
    subroutine check_attributes(event, allowed, error)
        type(xml_event), intent(in) :: event
        character(len=*), intent(in) :: allowed
        character(len=:), allocatable, intent(inout) :: error
        integer :: i

        do i = 1, size(event%attributes)
            associate (attribute => event%attributes(i))
                if (len(attribute%uri) > 0) then
                    if (attribute%uri == XML_NAMESPACE .and. attribute%local == 'space') cycle
                else if (index(allowed, '|' // attribute%local // '|') > 0) then
                    cycle
                end if
                error = 'SVG: <' // event%name // '>: nicht unterstütztes Attribut ' // attribute%name
                return
            end associate
        end do
    end subroutine check_attributes

    function coordinate(attrs, name, fallback, error) result(v)
        type(xml_attribute), intent(in) :: attrs(:)
        character(len=*), intent(in) :: name
        real(wp), intent(in) :: fallback
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: v

        v = fallback
        if (svg_has_attribute(attrs, name)) v = svg_length_value(svg_attribute_value(attrs, name), error)
    end function coordinate

    ! viewBox und preserveAspectRatio des Wurzelelements. Ohne viewBox bestimmen positive width und height die Fläche.
    subroutine read_root(attrs, doc, error)
        type(xml_attribute), intent(in) :: attrs(:)
        type(svg_document), intent(inout) :: doc
        character(len=:), allocatable, intent(inout) :: error
        character(len=8), parameter :: POSITIONS(9) = [character(len=8) :: 'xMinYMin', 'xMidYMin', 'xMaxYMin', &
            'xMinYMid', 'xMidYMid', 'xMaxYMid', 'xMinYMax', 'xMidYMax', 'xMaxYMax']
        real(wp) :: v(4), size_in_units(2)
        character(len=:), allocatable :: aspect, size_error
        integer :: n, i
        logical :: ok

        ! width und height zählen nur, wenn die viewBox fehlt; mit viewBox sind sie ein Hinweis auf die natürliche
        ! Größe, und Angaben wie "100%" oder "1em" ändern am Ergebnis nichts.
        size_error = ''
        size_in_units = [coordinate(attrs, 'width', 0.0_wp, size_error), coordinate(attrs, 'height', 0.0_wp, size_error)]
        if (svg_has_attribute(attrs, 'viewBox')) then
            call svg_read_numbers(svg_attribute_value(attrs, 'viewBox'), v, n, ok)
            if (.not. ok .or. n /= 4) then
                error = 'SVG: viewBox benötigt vier Zahlen'
                return
            end if
            doc%view = v
        else
            if (len(size_error) > 0) then
                error = size_error
                return
            end if
            doc%view = [0.0_wp, 0.0_wp, size_in_units]
        end if
        if (any(doc%view(3:4) <= 0.0_wp)) then
            error = 'SVG: positiver viewBox oder width/height erforderlich'
            return
        end if
        doc%natural_size = doc%view(3:4)
        if (len(size_error) == 0 .and. all(size_in_units > 0.0_wp)) doc%natural_size = size_in_units
        aspect = trim(adjustl(svg_attribute_value(attrs, 'preserveAspectRatio', 'xMidYMid meet')))
        if (aspect == 'none') then
            doc%aspect = .false.
            return
        end if
        do i = 1, 9
            if (aspect == POSITIONS(i) .or. aspect == POSITIONS(i) // ' meet' .or. aspect == POSITIONS(i) // ' slice') then
                doc%align = [real(modulo(i - 1, 3), wp) / 2.0_wp, real((i - 1) / 3, wp) / 2.0_wp]
                doc%slice = index(aspect, 'slice') > 0
                return
            end if
        end do
        error = 'SVG: nicht unterstütztes preserveAspectRatio ' // aspect
    end subroutine read_root

    ! Die Befehle einer Grundform oder eines Pfads.
    subroutine read_shape(name, attrs, item, error)
        character(len=*), intent(in) :: name
        type(xml_attribute), intent(in) :: attrs(:)
        type(svg_item), intent(inout) :: item
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: x, y, w, h

        select case (name)
        case ('path')
            call svg_read_path(svg_attribute_value(attrs, 'd'), item, error)
        case ('rect')
            call rectangle(attrs, item, error)
        case ('circle', 'ellipse')
            x = coordinate(attrs, 'cx', 0.0_wp, error)
            y = coordinate(attrs, 'cy', 0.0_wp, error)
            if (name == 'circle') then
                w = coordinate(attrs, 'r', 0.0_wp, error)
                h = w
            else
                w = coordinate(attrs, 'rx', 0.0_wp, error)
                h = coordinate(attrs, 'ry', 0.0_wp, error)
            end if
            if (w < 0.0_wp .or. h < 0.0_wp) error = 'SVG: negativer Radius'
            if (len(error) > 0 .or. w == 0.0_wp .or. h == 0.0_wp) return
            call svg_ellipse_path(item, x, y, w, h, error)
        case ('line')
            x = coordinate(attrs, 'x1', 0.0_wp, error)
            y = coordinate(attrs, 'y1', 0.0_wp, error)
            w = coordinate(attrs, 'x2', 0.0_wp, error)
            h = coordinate(attrs, 'y2', 0.0_wp, error)
            call svg_add_command(item, SVG_MOVE, [x, y], error)
            call svg_add_command(item, SVG_LINE, [w, h], error)
        case ('polygon', 'polyline')
            call points(svg_attribute_value(attrs, 'points'), name == 'polygon', item, error)
        end select
    end subroutine read_shape

    ! Rechteck, mit Rundung aus Viertelbögen, wenn rx und ry nicht 0 sind.
    subroutine rectangle(attrs, item, error)
        type(xml_attribute), intent(in) :: attrs(:)
        type(svg_item), intent(inout) :: item
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: x, y, w, h, rx, ry

        x = coordinate(attrs, 'x', 0.0_wp, error)
        y = coordinate(attrs, 'y', 0.0_wp, error)
        w = coordinate(attrs, 'width', 0.0_wp, error)
        h = coordinate(attrs, 'height', 0.0_wp, error)
        rx = coordinate(attrs, 'rx', -1.0_wp, error)
        ry = coordinate(attrs, 'ry', -1.0_wp, error)
        if (w < 0.0_wp .or. h < 0.0_wp) error = 'SVG: negative Rechteckgröße'
        if (svg_has_attribute(attrs, 'rx') .and. rx < 0.0_wp) error = 'SVG: negativer Rechteckradius'
        if (svg_has_attribute(attrs, 'ry') .and. ry < 0.0_wp) error = 'SVG: negativer Rechteckradius'
        if (len(error) > 0 .or. w == 0.0_wp .or. h == 0.0_wp) return
        if (rx < 0.0_wp) rx = max(0.0_wp, ry)
        if (ry < 0.0_wp) ry = rx
        rx = min(rx, w / 2.0_wp)
        ry = min(ry, h / 2.0_wp)
        if (rx == 0.0_wp .or. ry == 0.0_wp) then
            call svg_add_command(item, SVG_MOVE, [x, y], error)
            call svg_add_command(item, SVG_LINE, [x + w, y], error)
            call svg_add_command(item, SVG_LINE, [x + w, y + h], error)
            call svg_add_command(item, SVG_LINE, [x, y + h], error)
        else
            call svg_add_command(item, SVG_MOVE, [x + rx, y], error)
            call svg_add_command(item, SVG_LINE, [x + w - rx, y], error)
            call svg_arc_to(item, [x + w - rx, y], [x + w, y + ry], [rx, ry], 0.0_wp, .false., .true., error)
            call svg_add_command(item, SVG_LINE, [x + w, y + h - ry], error)
            call svg_arc_to(item, [x + w, y + h - ry], [x + w - rx, y + h], [rx, ry], 0.0_wp, .false., .true., error)
            call svg_add_command(item, SVG_LINE, [x + rx, y + h], error)
            call svg_arc_to(item, [x + rx, y + h], [x, y + h - ry], [rx, ry], 0.0_wp, .false., .true., error)
            call svg_add_command(item, SVG_LINE, [x, y + ry], error)
            call svg_arc_to(item, [x, y + ry], [x + rx, y], [rx, ry], 0.0_wp, .false., .true., error)
        end if
        call svg_add_command(item, SVG_CLOSE, [0.0_wp], error)
    end subroutine rectangle

    ! Punktliste von polygon (geschlossen) oder polyline.
    subroutine points(text, closed, item, error)
        character(len=*), intent(in) :: text
        logical, intent(in) :: closed
        type(svg_item), intent(inout) :: item
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: xy(2)
        integer :: pos, count, i
        logical :: ok

        pos = 1
        count = 0
        do
            call svg_skip_separators(text, pos)
            if (pos > len(text)) exit
            do i = 1, 2
                call svg_read_number(text, pos, xy(i), ok)
                if (.not. ok) then
                    error = 'SVG: ungültige Polygonpunkte'
                    return
                end if
            end do
            call svg_add_command(item, merge(SVG_MOVE, SVG_LINE, count == 0), xy, error)
            if (len(error) > 0) return
            count = count + 1
        end do
        if (closed .and. count > 0) call svg_add_command(item, SVG_CLOSE, [0.0_wp], error)
    end subroutine points

end module svg_reader
