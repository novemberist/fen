! Prüfreferenz: ein einfacher Rasterer mit Punkttests. Vier mal vier Abtastpunkte je Bildpunkt, jeder Punkt gegen
! alle Kanten der Form geprüft (Umlaufzahl für die Füllung, Abstand zu Strecken, Enden und Ecken für den Strich),
! Gruppen auf eigenen Ebenen.
!
! Warum er in der Engine steht: Er ist das Orakel der Prüfungen des Lesers (sie rechnen damit Flächen und Bildpunkte
! nach, vom Text bis zum Pixel) und die Vergleichsgröße für den Rasterer svg_raster. Er ist langsam (ein Kreis mit
! Strich bei 256 Bildpunkten über eine Sekunde) und kein Weg für die Anzeige: Nichts außer Prüfungen ruft ihn. Mit
! eigenen Prüfungen von svg_raster kann er entfallen.
!
! Ausgabe: ganze Zahlen 0 bis 255 (rgba(4, x, y), nicht vormultipliziert), Mischen in sRGB. Rastergröße 1 bis 1024.
module svg_reference
    use :: svg_types
    use :: svg_geometry
    implicit none
    private

    public :: svg_render_reference

    integer, parameter :: wp = SVG_REAL
    ! Abtastpunkte je Achse und Bildpunkt.
    integer, parameter :: SAMPLES = 4
    ! Zahl der Ebenen, die gleichzeitig offen sein dürfen, und Gesamtgröße aller Ebenen in Bildpunkten.
    integer, parameter :: MAX_LAYERS = 32, MAX_LAYER_PIXELS = 2097152
    integer, parameter :: MAX_SIZE = 1024

    type :: layer
        real(wp), allocatable :: pixel(:, :, :)
        real(wp) :: opacity = 1.0_wp
    end type layer

contains

    pure function cross(a, b) result(c)
        real(wp), intent(in) :: a(2), b(2)
        real(wp) :: c

        c = a(1) * b(2) - a(2) * b(1)
    end function cross

    ! Liegt p in der Füllung (Umlaufzahl nach der Füllregel)?
    pure function inside_fill(poly, p, rule) result(inside)
        type(svg_polyline), intent(in) :: poly
        real(wp), intent(in) :: p(2)
        integer, intent(in) :: rule
        logical :: inside
        integer :: contour, i, j, winding
        real(wp) :: a(2), b(2), side

        winding = 0
        do contour = 1, poly%contours
            if (poly%last(contour) - poly%first(contour) < 2) cycle
            j = poly%last(contour)
            do i = poly%first(contour), poly%last(contour)
                a = poly%p(:, j)
                b = poly%p(:, i)
                side = cross(b - a, p - a)
                if (a(2) <= p(2) .and. b(2) > p(2) .and. side > 0.0_wp) winding = winding + 1
                if (a(2) > p(2) .and. b(2) <= p(2) .and. side < 0.0_wp) winding = winding - 1
                j = i
            end do
        end do
        inside = winding /= 0
        if (rule == SVG_EVENODD) inside = modulo(winding, 2) /= 0
    end function inside_fill

    ! Liegt p im konvexen Vieleck (bis auf Rundung)?
    pure function convex(p, vertices) result(inside)
        real(wp), intent(in) :: p(2), vertices(:, :)
        logical :: inside
        real(wp) :: side
        integer :: i, j, positive, negative

        positive = 0
        negative = 0
        j = size(vertices, 2)
        do i = 1, size(vertices, 2)
            side = cross(vertices(:, i) - vertices(:, j), p - vertices(:, j))
            if (side > 1.0e-12_wp) positive = positive + 1
            if (side < -1.0e-12_wp) negative = negative + 1
            j = i
        end do
        inside = positive == 0 .or. negative == 0
    end function convex

    ! Trifft p die Ecke bei b zwischen den Strecken a-b und b-c?
    pure function join_hit(p, a, b, c, radius, join, limit) result(hit)
        real(wp), intent(in) :: p(2), a(2), b(2), c(2), radius, limit
        integer, intent(in) :: join
        logical :: hit
        real(wp) :: u(2), v(2), lu, lv, turn, normal1(2), normal2(2), q1(2), q2(2), miter(2), vertices(2, 4)

        hit = .false.
        u = b - a
        v = c - b
        lu = sqrt(sum(u * u))
        lv = sqrt(sum(v * v))
        if (lu < 1.0e-12_wp .or. lv < 1.0e-12_wp) return
        u = u / lu
        v = v / lv
        turn = cross(u, v)
        if (join == SVG_JOIN_ROUND) then
            hit = sum((p - b)**2) <= radius**2
            return
        end if
        if (abs(turn) < 1.0e-12_wp) return
        normal1 = -sign(radius, turn) * [-u(2), u(1)]
        normal2 = -sign(radius, turn) * [-v(2), v(1)]
        q1 = b + normal1
        q2 = b + normal2
        if (join == SVG_JOIN_MITER) then
            miter = q1 + u * cross(q2 - q1, v) / turn
            if (sum((miter - b)**2) <= (radius * limit)**2) then
                vertices(:, 1) = b
                vertices(:, 2) = q1
                vertices(:, 3) = miter
                vertices(:, 4) = q2
                hit = convex(p, vertices)
                return
            end if
        end if
        vertices(:, 1) = b
        vertices(:, 2) = q1
        vertices(:, 3) = q2
        hit = convex(p, vertices(:, :3))
    end function join_hit

    ! Trifft p das Ende eines offenen Teilpfads bei `tip` (Nachbarpunkt `neighbor`)?
    pure function cap_hit(p, tip, neighbor, radius, cap) result(hit)
        real(wp), intent(in) :: p(2), tip(2), neighbor(2), radius
        integer, intent(in) :: cap
        logical :: hit
        real(wp) :: d(2), norm, t

        hit = .false.
        if (cap == SVG_CAP_ROUND) then
            hit = sum((p - tip)**2) <= radius**2
            return
        end if
        if (cap /= SVG_CAP_SQUARE) return
        d = tip - neighbor
        norm = sqrt(sum(d * d))
        if (norm < 1.0e-12_wp) then
            hit = all(abs(p - tip) <= radius)
            return
        end if
        d = d / norm
        t = dot_product(p - tip, d)
        hit = t >= 0.0_wp .and. t <= radius .and. abs(cross(d, p - tip)) <= radius
    end function cap_hit

    ! Liegt p im Strich der Form (alle Strecken, Enden und Ecken)?
    pure function inside_stroke(poly, p, style) result(hit)
        type(svg_polyline), intent(in) :: poly
        real(wp), intent(in) :: p(2)
        type(svg_style), intent(in) :: style
        logical :: hit
        integer :: contour, i, j, first, last, previous, next
        real(wp) :: a(2), b(2), d(2), norm2, t, radius

        hit = .false.
        radius = style%stroke_width / 2.0_wp
        if (radius <= 0.0_wp) return
        do contour = 1, poly%contours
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
                d = b - a
                norm2 = sum(d * d)
                if (norm2 < 1.0e-24_wp) cycle
                t = dot_product(p - a, d) / norm2
                if (t >= 0.0_wp .and. t <= 1.0_wp) then
                    if (cross(d, p - a)**2 <= radius**2 * norm2) then
                        hit = .true.
                        return
                    end if
                end if
            end do
            if (.not. poly%closed(contour)) then
                if (cap_hit(p, poly%p(:, first), poly%p(:, min(first + 1, last)), radius, style%cap) .or. &
                    cap_hit(p, poly%p(:, last), poly%p(:, max(first, last - 1)), radius, style%cap)) then
                    hit = .true.
                    return
                end if
            end if
            do i = first, last
                if (.not. poly%closed(contour)) then
                    if (i == first .or. i == last) cycle
                end if
                previous = merge(last, i - 1, i == first)
                next = merge(first, i + 1, i == last)
                if (join_hit(p, poly%p(:, previous), poly%p(:, i), poly%p(:, next), radius, style%join, &
                             style%miter_limit)) then
                    hit = .true.
                    return
                end if
            end do
        end do
    end function inside_stroke

    ! Farbe (r, g, b, a) einer Füllung oder eines Strichs; currentColor nimmt die Farbe des Stils, sonst `color`
    ! (0xRRGGBB) des Aufrufers.
    function resolve(paint, style, color) result(rgba)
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
    end function resolve

    ! Zeichnet eine Form auf die Ebene (vormultipliziert, Source-over).
    subroutine draw_shape(item, viewport, color, pixels, error)
        type(svg_item), intent(in) :: item
        real(wp), intent(in) :: viewport(2, 3)
        integer, intent(in) :: color
        real(wp), intent(inout) :: pixels(:, :, :)
        character(len=:), allocatable, intent(inout) :: error
        type(svg_polyline) :: poly
        real(wp) :: m(2, 3), inverse(2, 3), det, scale, fill(4), stroke(4), lo(2), hi(2), p(2), q(2), margin
        real(wp) :: sample(4), total(4), alpha
        integer :: x, y, i, sx, sy, x0, x1, y0, y1, w, h
        logical :: has_fill, has_stroke

        if (item%count == 0 .or. item%style%opacity <= 0.0_wp) return
        m = svg_multiply(viewport, item%transform)
        det = m(1, 1) * m(2, 2) - m(1, 2) * m(2, 1)
        if (abs(det) < 1.0e-20_wp) return
        inverse(:, 1) = [m(2, 2), -m(2, 1)] / det
        inverse(:, 2) = [-m(1, 2), m(1, 1)] / det
        inverse(:, 3) = -matmul(inverse(:, 1:2), m(:, 3))
        scale = sqrt(sum(m(:, 1:2)**2))
        call svg_flatten(item, 0.15_wp / max(1.0e-12_wp, scale), poly, error)
        if (len(error) > 0 .or. poly%count == 0) return
        fill = resolve(item%style%fill, item%style, color)
        fill(4) = fill(4) * item%style%fill_opacity
        stroke = resolve(item%style%stroke, item%style, color)
        stroke(4) = stroke(4) * item%style%stroke_opacity
        has_fill = fill(4) > 0.0_wp
        has_stroke = stroke(4) > 0.0_wp .and. item%style%stroke_width > 0.0_wp
        if (.not. has_fill .and. .not. has_stroke) return
        lo = huge(1.0_wp)
        hi = -huge(1.0_wp)
        do i = 1, poly%count
            p = svg_apply(m, poly%p(:, i))
            lo = min(lo, p)
            hi = max(hi, p)
        end do
        margin = 1.0_wp
        if (has_stroke) margin = margin + scale * item%style%stroke_width * max(1.0_wp, item%style%miter_limit) / 2.0_wp
        w = size(pixels, 2)
        h = size(pixels, 3)
        x0 = floor(max(0.0_wp, min(real(w, wp), lo(1) - margin))) + 1
        y0 = floor(max(0.0_wp, min(real(h, wp), lo(2) - margin))) + 1
        x1 = ceiling(max(0.0_wp, min(real(w, wp), hi(1) + margin)))
        y1 = ceiling(max(0.0_wp, min(real(h, wp), hi(2) + margin)))
        do y = y0, y1
            do x = x0, x1
                total = 0.0_wp
                do sy = 0, SAMPLES - 1
                    do sx = 0, SAMPLES - 1
                        q = [real(x - 1, wp) + (sx + 0.5_wp) / SAMPLES, real(y - 1, wp) + (sy + 0.5_wp) / SAMPLES]
                        p = svg_apply(inverse, q)
                        sample = 0.0_wp
                        if (has_fill) then
                            if (inside_fill(poly, p, item%style%rule)) sample = [fill(:3) * fill(4), fill(4)]
                        end if
                        if (has_stroke) then
                            if (inside_stroke(poly, p, item%style)) &
                                sample = [stroke(:3) * stroke(4), stroke(4)] + sample * (1.0_wp - stroke(4))
                        end if
                        total = total + sample
                    end do
                end do
                total = total * (item%style%opacity / real(SAMPLES * SAMPLES, wp))
                alpha = total(4)
                pixels(:, x, y) = total + pixels(:, x, y) * (1.0_wp - alpha)
            end do
        end do
    end subroutine draw_shape

    ! Rastert das Dokument in width x height Bildpunkte nach rgba(1:4, x, y) (0 bis 255, Ursprung links oben).
    ! `color` ist die Farbe für currentColor (0xRRGGBB). Bei einem Fehler ist `error` nicht leer.
    subroutine svg_render_reference(doc, width, height, color, rgba, error)
        type(svg_document), intent(in) :: doc
        integer, intent(in) :: width, height, color
        integer, allocatable, intent(out) :: rgba(:, :, :)
        character(len=:), allocatable, intent(out) :: error
        type(layer), allocatable :: layers(:)
        real(wp) :: viewport(2, 3), pixel(4), alpha, opacity
        integer :: depth, i, x, y

        error = ''
        if (.not. doc%ready) then
            error = 'SVG: Dokument nicht geladen'
            return
        end if
        if (width < 1 .or. height < 1 .or. width > MAX_SIZE .or. height > MAX_SIZE) then
            error = 'SVG: Rastergröße muss zwischen 1 und 1024 Pixeln je Achse liegen'
            return
        end if
        viewport = svg_viewport_matrix(doc, real(width, wp), real(height, wp))
        allocate (layers(0:MAX_LAYERS))
        allocate (layers(0)%pixel(4, width, height))
        layers(0)%pixel = 0.0_wp
        depth = 0
        do i = 1, doc%count
            associate (item => doc%items(i))
                select case (item%kind)
                case (SVG_SHAPE)
                    call draw_shape(item, viewport, color, layers(depth)%pixel, error)
                    if (len(error) > 0) return
                case (SVG_GROUP_BEGIN)
                    if (depth >= MAX_LAYERS .or. (depth + 2) * width * height > MAX_LAYER_PIXELS) then
                        error = 'SVG: Transparenzebenen überschreiten das Rasterbudget'
                        return
                    end if
                    depth = depth + 1
                    allocate (layers(depth)%pixel(4, width, height))
                    layers(depth)%pixel = 0.0_wp
                    layers(depth)%opacity = item%style%opacity
                case (SVG_GROUP_END)
                    if (depth < 1) then
                        error = 'SVG: ungültige Gruppenfolge'
                        return
                    end if
                    opacity = layers(depth)%opacity
                    do y = 1, height
                        do x = 1, width
                            pixel = layers(depth)%pixel(:, x, y) * opacity
                            layers(depth - 1)%pixel(:, x, y) = pixel + layers(depth - 1)%pixel(:, x, y) * (1.0_wp - pixel(4))
                        end do
                    end do
                    deallocate (layers(depth)%pixel)
                    depth = depth - 1
                end select
            end associate
        end do
        if (depth /= 0) then
            error = 'SVG: Transparenzgruppe nicht abgeschlossen'
            return
        end if
        allocate (rgba(4, width, height))
        do y = 1, height
            do x = 1, width
                pixel = layers(0)%pixel(:, x, y)
                alpha = pixel(4)
                if (alpha > 1.0e-8_wp) pixel(:3) = pixel(:3) / alpha
                rgba(:, x, y) = nint(255.0_wp * max(0.0_wp, min(1.0_wp, pixel)))
            end do
        end do
    end subroutine svg_render_reference

end module svg_reference
