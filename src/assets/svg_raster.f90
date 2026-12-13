! SVG beim Laden rastern: Umlaufzahlen trennen die gefüllten Streifen, signierte Kantenflächen und eine
! Laufsumme je Zeile liefern deren exakte Deckung. Striche sind die Vereinigung gleichgerichteter Polygone.
! Keine Abtastung, kein Grafikgerät. Farbausgabe linear und vormultipliziert.
module svg_raster
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: svg_types
    use :: svg_geometry
    implicit none
    private
    public :: svg_render, svg_render_coverage

    integer, parameter :: wp = SVG_REAL
    integer, parameter :: MAX_SIZE = 1024, MAX_LAYER_PIXELS = 2097152, MAX_EDGES = 262144
    integer, parameter :: MAX_ROUND = 4096
    integer(int64), parameter :: MAX_WORK = 100000000_int64
    real(wp), parameter :: PI = acos(-1.0_wp), FLATNESS = 0.01_wp

    type :: edge
        real(wp) :: x, low, high, slope
        integer :: way, paint
    end type edge

    type :: workspace
        type(edge), allocatable :: edges(:)
        integer, allocatable :: active(:), ordered(:), sorting(:)
        real(wp), allocatable :: positions(:), area(:, :), delta(:, :)
        integer :: count = 0
        integer :: next_edge = 1, active_count = 0
        integer(int64) :: work = 0
    end type workspace

contains

    ! rgba(4, x, y), Ursprung links oben, lineare RGB-Werte mal Alpha, alle Kanäle in 0..1.
    ! color ist die sRGB-Ersatzfarbe für currentColor (0xRRGGBB). Bei Fehler bleibt rgba unangelegt.
    subroutine svg_render(doc, width, height, color, rgba, error)
        type(svg_document), intent(in) :: doc
        integer, intent(in) :: width, height, color
        real(c_float), allocatable, intent(out) :: rgba(:, :, :)
        character(len=:), allocatable, intent(out) :: error

        call render_document(doc, width, height, color, 4, rgba, error)
    end subroutine svg_render

    ! Dieselbe Komposition nur mit Alpha: spart die drei Farbkanäle auch in den Gruppenebenen.
    subroutine svg_render_coverage(doc, width, height, coverage, error)
        type(svg_document), intent(in) :: doc
        integer, intent(in) :: width, height
        real(c_float), allocatable, intent(out) :: coverage(:, :)
        character(len=:), allocatable, intent(out) :: error
        real(c_float), allocatable :: pixels(:, :, :)
        integer :: status

        call render_document(doc, width, height, 0, 1, pixels, error)
        if (len(error) > 0) return
        allocate (coverage(width, height), stat=status)
        if (status /= 0) then
            error = 'SVG: Speicher für Deckung fehlt'
            return
        end if
        coverage = pixels(1, :, :)
    end subroutine svg_render_coverage

    subroutine render_document(doc, width, height, color, channels, pixels, error)
        type(svg_document), intent(in) :: doc
        integer, intent(in) :: width, height, color, channels
        real(c_float), allocatable, intent(out) :: pixels(:, :, :)
        character(len=:), allocatable, intent(out) :: error
        type(workspace) :: scratch
        real(c_float), allocatable :: layers(:, :, :, :)
        real(wp) :: viewport(2, 3), opacity(SVG_MAX_DEPTH), source(4), alpha
        logical :: isolated(SVG_MAX_DEPTH)
        integer :: depth, level, peak, i, x, y, status

        error = ''
        if (.not. doc%ready) then
            error = 'SVG: Dokument nicht geladen'
            return
        end if
        if (min(width, height) < 1 .or. max(width, height) > MAX_SIZE) then
            error = 'SVG: Rastergröße muss zwischen 1 und 1024 Pixeln je Achse liegen'
            return
        end if
        ! Erst die Ebenenzahl bestimmen. Voll deckende Gruppen brauchen keinen eigenen Puffer.
        depth = 0
        level = 0
        peak = 0
        do i = 1, doc%count
            select case (doc%items(i)%kind)
            case (SVG_GROUP_BEGIN)
                if (depth == SVG_MAX_DEPTH) then
                    error = 'SVG: zu viele Rastergruppen'
                    return
                end if
                depth = depth + 1
                isolated(depth) = doc%items(i)%style%opacity < 1.0_wp
                if (isolated(depth)) level = level + 1
                peak = max(peak, level)
            case (SVG_GROUP_END)
                if (depth == 0) then
                    error = 'SVG: ungültige Gruppenfolge'
                    return
                end if
                if (isolated(depth)) level = level - 1
                depth = depth - 1
            end select
        end do
        if (depth /= 0) then
            error = 'SVG: Transparenzgruppe nicht abgeschlossen'
            return
        end if
        if ((peak + 1) * width * height > MAX_LAYER_PIXELS) then
            error = 'SVG: Transparenzebenen überschreiten das Rasterbudget'
            return
        end if
        allocate (layers(channels, width, height, 0:peak), scratch%edges(MAX_EDGES), &
                  scratch%active(MAX_EDGES), scratch%ordered(MAX_EDGES), scratch%sorting(MAX_EDGES), &
                  scratch%positions(MAX_EDGES), &
                  scratch%area(3, width), scratch%delta(3, width + 1), stat=status)
        if (status /= 0) then
            error = 'SVG: Speicher für Rasterarbeitsfelder fehlt'
            return
        end if
        layers = 0.0_c_float
        viewport = svg_viewport_matrix(doc, real(width, wp), real(height, wp))
        depth = 0
        level = 0
        do i = 1, doc%count
            associate (item => doc%items(i))
                select case (item%kind)
                case (SVG_SHAPE)
                    call draw_shape(item, viewport, color, layers(:, :, :, level), scratch, error)
                    if (len(error) > 0) return
                case (SVG_GROUP_BEGIN)
                    depth = depth + 1
                    isolated(depth) = item%style%opacity < 1.0_wp
                    opacity(depth) = item%style%opacity
                    if (isolated(depth)) then
                        level = level + 1
                        layers(:, :, :, level) = 0.0_c_float
                    end if
                case (SVG_GROUP_END)
                    if (isolated(depth)) then
                        do y = 1, height
                            do x = 1, width
                                source(:channels) = real(layers(:, x, y, level), wp) * opacity(depth)
                                alpha = source(channels)
                                layers(:, x, y, level - 1) = real(source(:channels) + &
                                    real(layers(:, x, y, level - 1), wp) * (1.0_wp - alpha), c_float)
                            end do
                        end do
                        level = level - 1
                    end if
                    depth = depth - 1
                end select
            end associate
        end do
        allocate (pixels(channels, width, height), stat=status)
        if (status /= 0) then
            error = 'SVG: Speicher für Rasterausgabe fehlt'
            return
        end if
        pixels = layers(:, :, :, 0)
    end subroutine render_document

    pure function cross(a, b) result(value)
        real(wp), intent(in) :: a(2), b(2)
        real(wp) :: value
        value = a(1) * b(2) - a(2) * b(1)
    end function cross

    ! Farben der Quelle sind sRGB; Alpha ist bereits linear. Erst dekodieren, dann vormultiplizieren.
    pure function resolve(paint, style, color) result(rgba)
        type(svg_paint), intent(in) :: paint
        type(svg_style), intent(in) :: style
        integer, intent(in) :: color
        real(wp) :: rgba(4)
        integer :: i

        rgba = 0.0_wp
        if (paint%kind == SVG_PAINT_NONE) return
        rgba(4) = paint%alpha
        if (paint%kind == SVG_PAINT_RGB) then
            rgba(:3) = paint%rgb
        else if (style%color%kind == SVG_PAINT_RGB) then
            rgba(:3) = style%color%rgb
        else
            do i = 1, 3
                rgba(i) = real(iand(shiftr(color, (3 - i) * 8), 255), wp) / 255.0_wp
            end do
        end if
        do i = 1, 3
            if (rgba(i) <= 0.04045_wp) then
                rgba(i) = rgba(i) / 12.92_wp
            else
                rgba(i) = ((rgba(i) + 0.055_wp) / 1.055_wp)**2.4_wp
            end if
        end do
    end function resolve

    subroutine add_edge(scratch, a, b, paint, error)
        type(workspace), intent(inout) :: scratch
        real(wp), intent(in) :: a(2), b(2)
        integer, intent(in) :: paint
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: upper(2), lower(2)
        integer :: way

        if (len(error) > 0) return
        if (.not. all(ieee_is_finite(a)) .or. .not. all(ieee_is_finite(b))) then
            error = 'SVG: nicht endliche Rasterkoordinate'
            return
        end if
        if (maxval(abs(a)) > SVG_MAX_COORDINATE .or. maxval(abs(b)) > SVG_MAX_COORDINATE) then
            error = 'SVG: Rasterkoordinate außerhalb des Zahlenbereichs'
            return
        end if
        if (a(2) == b(2)) return
        if (scratch%count == size(scratch%edges)) then
            error = 'SVG: mehr als 262144 Rasterkanten'
            return
        end if
        upper = a
        lower = b
        way = 1
        if (a(2) > b(2)) then
            upper = b
            lower = a
            way = -1
        end if
        if (abs(lower(1) - upper(1)) / huge(1.0_wp) > lower(2) - upper(2)) then
            error = 'SVG: Kantensteigung außerhalb des Zahlenbereichs'
            return
        end if
        scratch%count = scratch%count + 1
        scratch%edges(scratch%count) = edge(upper(1), upper(2), lower(2), &
            (lower(1) - upper(1)) / (lower(2) - upper(2)), way, paint)
        if (.not. ieee_is_finite(scratch%edges(scratch%count)%slope)) &
            error = 'SVG: Kantensteigung außerhalb des Zahlenbereichs'
    end subroutine add_edge

    ! Kleine konvexe Strichteile werden vor der Transformation einheitlich positiv orientiert.
    subroutine polygon(scratch, vertices, matrix, error)
        type(workspace), intent(inout) :: scratch
        real(wp), intent(in) :: vertices(:, :), matrix(2, 3)
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: area, a(2), b(2)
        integer :: i, j

        area = 0.0_wp
        j = size(vertices, 2)
        do i = 1, size(vertices, 2)
            area = area + cross(vertices(:, j) - vertices(:, 1), vertices(:, i) - vertices(:, 1))
            j = i
        end do
        if (area == 0.0_wp) return
        j = size(vertices, 2)
        do i = 1, size(vertices, 2)
            a = svg_apply(matrix, vertices(:, j))
            b = svg_apply(matrix, vertices(:, i))
            if (area > 0.0_wp) then
                call add_edge(scratch, a, b, 2, error)
            else
                call add_edge(scratch, b, a, 2, error)
            end if
            j = i
        end do
    end subroutine polygon

    subroutine disk(scratch, center, radius, scale, matrix, error)
        type(workspace), intent(inout) :: scratch
        real(wp), intent(in) :: center(2), radius, scale, matrix(2, 3)
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: angle, step, a(2), b(2), screen_radius
        integer :: pieces, i

        if (len(error) > 0) return
        screen_radius = radius * scale
        ! Mindestens 64 Seiten: selbst ein Radius von einem Pixel bleibt im Flächenfehler unter 0,2 %.
        step = 2.0_wp * acos(max(-1.0_wp, 1.0_wp - min(1.0_wp, FLATNESS / max(screen_radius, FLATNESS))))
        if (step < 2.0_wp * PI / real(MAX_ROUND, wp)) then
            error = 'SVG: Rundung überschreitet 4096 Strecken'
            return
        end if
        pieces = max(64, ceiling(2.0_wp * PI / step))
        a = svg_apply(matrix, center + [radius, 0.0_wp])
        do i = 1, pieces
            angle = 2.0_wp * PI * real(i, wp) / real(pieces, wp)
            b = svg_apply(matrix, center + radius * [cos(angle), sin(angle)])
            if (i == pieces) b = svg_apply(matrix, center + [radius, 0.0_wp])
            call add_edge(scratch, a, b, 2, error)
            a = b
        end do
    end subroutine disk

    subroutine stroke_edges(poly, style, matrix, scale, scratch, error)
        type(svg_polyline), intent(in) :: poly
        type(svg_style), intent(in) :: style
        real(wp), intent(in) :: matrix(2, 3), scale
        type(workspace), intent(inout) :: scratch
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: radius, a(2), b(2), u(2), v(2), normal(2), q1(2), q2(2), tip(2), turn, length
        real(wp) :: vertices(2, 4)
        integer :: contour, first, last, i, j, previous, following

        radius = style%stroke_width / 2.0_wp
        do contour = 1, poly%contours
            if (len(error) > 0) return
            first = poly%first(contour)
            last = poly%last(contour)
            do i = first, last
                j = i + 1
                if (i == last) then
                    if (.not. poly%closed(contour)) exit
                    j = first
                end if
                a = poly%p(:, i)
                b = poly%p(:, j)
                u = b - a
                length = norm2(u)
                if (length < 1.0e-12_wp) cycle
                u = u / length
                normal = radius * [-u(2), u(1)]
                if (.not. poly%closed(contour) .and. style%cap == SVG_CAP_SQUARE) then
                    if (i == first) a = a - radius * u
                    if (j == last) b = b + radius * u
                end if
                vertices(:, 1) = a + normal
                vertices(:, 2) = a - normal
                vertices(:, 3) = b - normal
                vertices(:, 4) = b + normal
                call polygon(scratch, vertices, matrix, error)
            end do
            if (.not. poly%closed(contour)) then
                if (style%cap == SVG_CAP_ROUND) then
                    call disk(scratch, poly%p(:, first), radius, scale, matrix, error)
                    if (last /= first) call disk(scratch, poly%p(:, last), radius, scale, matrix, error)
                else if (style%cap == SVG_CAP_SQUARE .and. first == last) then
                    a = poly%p(:, first)
                    vertices(:, 1) = a + [-radius, -radius]
                    vertices(:, 2) = a + [radius, -radius]
                    vertices(:, 3) = a + [radius, radius]
                    vertices(:, 4) = a + [-radius, radius]
                    call polygon(scratch, vertices, matrix, error)
                end if
            end if
            do i = first, last
                if (.not. poly%closed(contour)) then
                    if (i == first .or. i == last) cycle
                end if
                previous = merge(last, i - 1, i == first)
                following = merge(first, i + 1, i == last)
                b = poly%p(:, i)
                u = b - poly%p(:, previous)
                v = poly%p(:, following) - b
                if (norm2(u) < 1.0e-12_wp .or. norm2(v) < 1.0e-12_wp) cycle
                u = u / norm2(u)
                v = v / norm2(v)
                if (style%join == SVG_JOIN_ROUND) then
                    call disk(scratch, b, radius, scale, matrix, error)
                    cycle
                end if
                turn = cross(u, v)
                if (abs(turn) < 1.0e-12_wp) cycle
                q1 = b - sign(radius, turn) * [-u(2), u(1)]
                q2 = b - sign(radius, turn) * [-v(2), v(1)]
                vertices(:, 1) = b
                vertices(:, 2) = q1
                vertices(:, 3) = q2
                if (style%join == SVG_JOIN_MITER) then
                    tip = q1 + u * cross(q2 - q1, v) / turn
                    if (norm2(tip - b) <= radius * style%miter_limit) then
                        vertices(:, 3) = tip
                        vertices(:, 4) = q2
                        call polygon(scratch, vertices, matrix, error)
                        cycle
                    end if
                end if
                call polygon(scratch, vertices(:, :3), matrix, error)
            end do
        end do
    end subroutine stroke_edges

    subroutine draw_shape(item, viewport, color, pixels, scratch, error)
        type(svg_item), intent(in) :: item
        real(wp), intent(in) :: viewport(2, 3)
        integer, intent(in) :: color
        real(c_float), intent(inout) :: pixels(:, :, :)
        type(workspace), intent(inout) :: scratch
        character(len=:), allocatable, intent(inout) :: error
        type(svg_polyline) :: poly
        real(wp) :: matrix(2, 3), scale, fill(4), stroke(4), source(4), covers(3), running(3)
        integer :: contour, i, j, x, y, channels

        if (item%count == 0 .or. item%style%opacity <= 0.0_wp) return
        matrix = svg_multiply(viewport, item%transform)
        if (.not. all(ieee_is_finite(matrix))) then
            error = 'SVG: nicht endliche Rastermatrix'
            return
        end if
        if (maxval(abs(matrix)) > SVG_MAX_COORDINATE) then
            error = 'SVG: Rastermatrix außerhalb des Zahlenbereichs'
            return
        end if
        if (matrix(1, 1) * matrix(2, 2) == matrix(1, 2) * matrix(2, 1)) return
        scale = norm2(reshape(matrix(:, :2), [4]))
        fill = resolve(item%style%fill, item%style, color)
        stroke = resolve(item%style%stroke, item%style, color)
        fill(4) = fill(4) * item%style%fill_opacity
        stroke(4) = stroke(4) * item%style%stroke_opacity
        if (item%style%stroke_width <= 0.0_wp) stroke = 0.0_wp
        if (fill(4) == 0.0_wp .and. stroke(4) == 0.0_wp) return
        call svg_flatten(item, FLATNESS / max(scale, 1.0e-12_wp), poly, error)
        if (len(error) > 0) return
        scratch%count = 0
        if (fill(4) > 0.0_wp) then
            do contour = 1, poly%contours
                if (poly%last(contour) - poly%first(contour) < 2) cycle
                j = poly%last(contour)
                do i = poly%first(contour), poly%last(contour)
                    call add_edge(scratch, svg_apply(matrix, poly%p(:, j)), &
                                  svg_apply(matrix, poly%p(:, i)), 1, error)
                    j = i
                end do
            end do
        end if
        if (stroke(4) > 0.0_wp) call stroke_edges(poly, item%style, matrix, scale, scratch, error)
        if (len(error) > 0) return
        call order_edges(scratch)
        fill(:3) = fill(:3) * fill(4)
        stroke(:3) = stroke(:3) * stroke(4)
        channels = size(pixels, 1)
        do y = 1, size(pixels, 3)
            call scan_row(scratch, y, item%style%rule, error)
            if (len(error) > 0) return
            running = 0.0_wp
            do x = 1, size(pixels, 2)
                running = running + scratch%delta(:, x)
                covers = max(0.0_wp, min(1.0_wp, running + scratch%area(:, x)))
                ! Die dritte Fläche ist Füllung geschnitten mit Strich. Separat gerasterte Alpha-Masken
                ! würden hier fälschlich das Produkt zweier mittlerer Deckungen verwenden.
                source = (fill * covers(1) + stroke * covers(2) - fill * stroke(4) * covers(3)) * item%style%opacity
                source = max(0.0_wp, min(1.0_wp, source))
                if (channels == 1) then
                    pixels(1, x, y) = real(source(4) + real(pixels(1, x, y), wp) * (1.0_wp - source(4)), c_float)
                else
                    pixels(:, x, y) = real(source + real(pixels(:, x, y), wp) * (1.0_wp - source(4)), c_float)
                end if
            end do
        end do
    end subroutine draw_shape

    pure function edge_x(line, y) result(x)
        type(edge), intent(in) :: line
        real(wp), intent(in) :: y
        real(wp) :: x
        x = line%x + (y - line%low) * line%slope
    end function edge_x

    ! Einmal je Form nach dem oberen Ende sortieren, stabil und O(E log E). Die Kanten selbst bleiben liegen.
    ! Die Arbeitsfelder werden auch von den folgenden Formen wiederverwendet.
    subroutine order_edges(scratch)
        type(workspace), intent(inout) :: scratch
        integer :: i, block, first, middle, last, left, right, target

        do i = 1, scratch%count
            scratch%ordered(i) = i
        end do
        block = 1
        do while (block < scratch%count)
            do first = 1, scratch%count, 2 * block
                middle = min(first + block, scratch%count + 1)
                last = min(first + 2 * block - 1, scratch%count)
                left = first
                right = middle
                do target = first, last
                    if (left >= middle) then
                        scratch%sorting(target) = scratch%ordered(right)
                        right = right + 1
                    else if (right > last) then
                        scratch%sorting(target) = scratch%ordered(left)
                        left = left + 1
                    else if (scratch%edges(scratch%ordered(left))%low <= &
                             scratch%edges(scratch%ordered(right))%low) then
                        scratch%sorting(target) = scratch%ordered(left)
                        left = left + 1
                    else
                        scratch%sorting(target) = scratch%ordered(right)
                        right = right + 1
                    end if
                end do
            end do
            scratch%ordered(:scratch%count) = scratch%sorting(:scratch%count)
            scratch%work = scratch%work + int(scratch%count, int64)
            block = 2 * block
        end do
        scratch%next_edge = 1
        scratch%active_count = 0
    end subroutine order_edges

    ! Endende Kanten entfernen und neu beginnende aus der sortierten Folge übernehmen. Keine Suche über E
    ! je Streifen: Jede Kante wird genau einmal aufgenommen; der Rest läuft nur über die aktive Liste.
    subroutine advance_edges(scratch, bottom, top)
        type(workspace), intent(inout) :: scratch
        real(wp), intent(in) :: bottom
        real(wp), intent(inout) :: top
        integer :: i, index, kept

        kept = 0
        do i = 1, scratch%active_count
            index = scratch%active(i)
            if (scratch%edges(index)%high <= bottom) cycle
            kept = kept + 1
            scratch%active(kept) = index
            top = min(top, scratch%edges(index)%high)
        end do
        do while (scratch%next_edge <= scratch%count)
            index = scratch%ordered(scratch%next_edge)
            if (scratch%edges(index)%low > bottom) then
                top = min(top, scratch%edges(index)%low)
                exit
            end if
            scratch%next_edge = scratch%next_edge + 1
            scratch%work = scratch%work + 1_int64
            if (scratch%edges(index)%high <= bottom) cycle
            kept = kept + 1
            scratch%active(kept) = index
            top = min(top, scratch%edges(index)%high)
        end do
        scratch%active_count = kept
    end subroutine advance_edges

    ! Zwischen Endpunkten und Schnittpunkten ist die Reihenfolge fest. Der nächste Schnitt muss ein
    ! Nachbarpaar betreffen: Nicht benachbarte Kanten können sich ohne vorherigen Nachbarwechsel nicht treffen.
    ! Auch evenodd und Strichvereinigungen behalten damit die genaue Flächenrechnung.
    subroutine scan_row(scratch, row, rule, error)
        type(workspace), intent(inout) :: scratch
        integer, intent(in) :: row, rule
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: bottom, top, finish, probe, slope, crossing, position, weights(3), before(3), gap
        integer :: count, i, j, a, b, index, winding(2), paint
        logical :: filled, stroked

        scratch%area = 0.0_wp
        scratch%delta = 0.0_wp
        bottom = real(row - 1, wp)
        finish = real(row, wp)
        do while (bottom < finish)
            top = finish
            call advance_edges(scratch, bottom, top)
            count = scratch%active_count
            ! Rechtsseitige Ordnung am Ereignis, mit derselben Rundungsschwelle wie zuvor. Bei genau
            ! gleichem x ordnet die Steigung; auch gleichzeitig kreuzende Kanten werden vollständig sortiert.
            probe = min(bottom + 32.0_wp * spacing(max(1.0_wp, bottom)), bottom + (top - bottom) / 2.0_wp)
            scratch%work = scratch%work + 4_int64 * int(count, int64) + 1_int64
            do i = 1, count
                index = scratch%active(i)
                position = edge_x(scratch%edges(index), probe)
                j = i - 1
                do while (j >= 1)
                    if (scratch%positions(j) < position) exit
                    if (scratch%positions(j) == position) then
                        if (scratch%edges(scratch%active(j))%slope <= scratch%edges(index)%slope) exit
                    end if
                    scratch%positions(j + 1) = scratch%positions(j)
                    scratch%active(j + 1) = scratch%active(j)
                    scratch%work = scratch%work + 1_int64
                    if (scratch%work > MAX_WORK) then
                        error = 'SVG: Arbeitsbudget des Rasterers überschritten'
                        return
                    end if
                    j = j - 1
                end do
                scratch%positions(j + 1) = position
                scratch%active(j + 1) = index
            end do
            if (scratch%work > MAX_WORK) then
                error = 'SVG: Arbeitsbudget des Rasterers überschritten'
                return
            end if
            do i = 1, count - 1
                a = scratch%active(i)
                b = scratch%active(i + 1)
                slope = scratch%edges(a)%slope / 2.0_wp - scratch%edges(b)%slope / 2.0_wp
                if (slope <= 0.0_wp) cycle
                gap = (scratch%positions(i + 1) - scratch%positions(i)) / 2.0_wp
                if (gap <= 0.0_wp) cycle
                ! Vor der Division auf den Streifen begrenzen, auch für fast parallele Kanten.
                if (gap >= slope * (top - probe)) cycle
                crossing = probe + gap / slope
                if (crossing > probe) top = min(top, crossing)
            end do
            winding = 0
            before = 0.0_wp
            do i = 1, count
                a = scratch%active(i)
                paint = scratch%edges(a)%paint
                winding(paint) = winding(paint) + scratch%edges(a)%way
                filled = winding(1) /= 0
                if (rule == SVG_EVENODD) filled = modulo(winding(1), 2) /= 0
                stroked = winding(2) /= 0
                weights = [merge(1.0_wp, 0.0_wp, filled), merge(1.0_wp, 0.0_wp, stroked), &
                           merge(1.0_wp, 0.0_wp, filled .and. stroked)]
                ! Innere Grenzen gleich gefüllter Intervalle heben sich exakt auf. Nur Änderungen
                ! integrieren, statt dieselbe Kante zweimal mit entgegengesetztem Vorzeichen zu rechnen.
                if (any(weights /= before)) call edge_area(scratch, a, bottom, top, weights - before)
                before = weights
            end do
            bottom = top
        end do
    end subroutine scan_row

    ! Integral des auf 0..1 begrenzten linearen Verlaufs zwischen a und b, über eine Höhe von 1.
    ! Aufteilen an 0 und 1 vermeidet die Auslöschung zweier großer positiver Stammfunktionen.
    pure function ramp_integral(a, b) result(area)
        real(wp), intent(in) :: a, b
        real(wp) :: area, low, high, from, to

        low = min(a, b)
        high = max(a, b)
        if (low >= 1.0_wp) then
            area = 1.0_wp
        else if (high <= 0.0_wp) then
            area = 0.0_wp
        else if (high == low) then
            area = low
        else
            from = max(0.0_wp, low)
            to = min(1.0_wp, high)
            area = ((to - from) * (to + from) / 2.0_wp + max(0.0_wp, high - 1.0_wp)) / (high - low)
        end if
    end function ramp_integral

    ! Signierte Fläche rechts der Kante: Teilzellen direkt, volle Deckung danach als Zeilendifferenz.
    ! Anders als das Klemmen der Endpunkte erhält das Integral auch schräg ins Bild laufende Kanten exakt.
    subroutine edge_area(scratch, index, bottom, top, weights)
        type(workspace), intent(inout) :: scratch
        integer, intent(in) :: index
        real(wp), intent(in) :: bottom, top, weights(3)
        real(wp) :: x0, x1, width, height, area
        integer :: first, last, x

        x0 = edge_x(scratch%edges(index), bottom)
        x1 = edge_x(scratch%edges(index), top)
        width = real(size(scratch%area, 2), wp)
        height = top - bottom
        first = floor(max(0.0_wp, min(width, min(x0, x1)))) + 1
        last = ceiling(max(0.0_wp, min(width, max(x0, x1))))
        do x = first, last
            area = height * ramp_integral(real(x, wp) - x0, real(x, wp) - x1)
            scratch%area(:, x) = scratch%area(:, x) + weights * area
        end do
        scratch%delta(:, last + 1) = scratch%delta(:, last + 1) + weights * height
    end subroutine edge_area

end module svg_raster
