! Zeichen einer TrueType-Schrift als vorzeichenbehaftetes Abstandsfeld (SDF), ohne GPU. Ein Feld trägt je Texel den
! Abstand seiner Mitte zur nächsten Kante des Umrisses, innen positiv, auf ±Reichweite geklemmt, als ein Byte:
! nint(127,5 + 127,5 · d / R). Ein Shader kann daraus Kanten in jeder Größe glätten.
!
! Vier Schritte, jeder für sich aufrufbar:
!
! 1. outline_segments: Umriss aus font_file%outline in Geraden zerlegt, in Atlas-Bildpunkten (y nach oben), mit
!    höchstens SDF_FLATNESS Abweichung von den Bögen. Für den Abstand ist die Abflachung der einzige Fehler im Feld
!    (der Rasterer der Seiten nimmt 0,05 px, das genügt nur für Flächen).
! 2. union_segments: überlappende Konturen vereinigen. Variable Schriften (Adwaita Sans) setzen Zeichen aus sich
!    überlappenden Konturen zusammen; deren innere Kanten lägen sonst als falsche Kanten im Feld (helle Linien in der
!    Tinte). Alle Paare von Geraden werden geschnitten, jede Gerade an ihren Schnittpunkten (und an Enden
!    deckungsgleicher Geraden) geteilt, und ein Teilstück bleibt nur, wenn genau eine Seite Tinte hat (Füllregel
!    nonzero wie TrueType, geprüft an der Mitte des Stücks über die Umlaufzahl der ursprünglichen Konturen).
! 3. glyph_field: je Texelmitte der kleinste Abstand zu den behaltenen Geraden, Vorzeichen aus der Umlaufzahl der
!    ursprünglichen Konturen. Vorauswahl je Zeile: für den Abstand nur Geraden, die näher als R an der Zeile liegen,
!    für die Umlaufzahl nur die, welche die Zeile kreuzen (ihr Schnittpunkt mit der Zeile steht dann fest). Der Kern
!    ist eine do-concurrent-Schleife über die Texel einer Zeile mit zusammenhängenden Feldern der Vorauswahl.
! 4. glyph_sdf fasst die Schritte für ein Zeichen einer Schrift zusammen.
!
! Dieselben vereinigten Geraden gibt es auch als geschlossene Konturen (chain_contours, glyph_contours): Polygone mit
! Tinte links (außen gegen den Uhrzeigersinn, Löcher mit ihm, y nach oben), je Loch die Nummer der kleinsten äußeren
! Kontur, die es umschließt, in Geviert. Daraus kann 3D-Text Körper mit Tiefe ziehen (Triangulieren über
! convert_polygon%triangulate_polygon: je äußere Kontur ein Aufruf mit ihren Löchern).
!
! Gerechnet wird in real64; Debug und Release liefern so dieselben Bytes (Release übersetzt ohne FMA,
! -ffp-contract=off), gerundet wird nur an der Grenze zum Byte. Das Feld eines Zeichens hängt von nichts anderem
! ab, also auch nicht von der Zahl der Threads, wenn mehrere Zeichen nebeneinander entstehen (sdf_pages.f90).
!
! Umrisse kommen aus fremden Dateien (truetype.f90): Jede Grenze ist fest, und wer sie überschreitet, wird über
! limit_miss gemeldet. Ein Bogen mit mehr als MAX_CURVE_PIECES Stücken wird gröber zerlegt (gemeldet); ein Zeichen
! mit mehr als MAX_GLYPH_SEGMENTS Geraden, mehr als MAX_SPLITS Schnittpunkten oder Punkten weiter als MAX_EMS
! Geviert von der Schreibstelle bekommt kein Feld (gemeldet, das Ersatzzeichen der Seite steht dann dafür).
module sdf_glyphs
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: truetype, only: font_file
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: sdf_field, outline_segments, union_segments, glyph_field, glyph_sdf, field_byte, byte_distance, &
              chain_contours, glyph_contours

    ! Abweichung der Geraden von einem Bogen in Atlas-Bildpunkten.
    real(real64), parameter, public :: SDF_FLATNESS = 0.01_real64
    ! Stücke je Bogen höchstens: 0,01 px braucht bei einem Bogen von 128 px Sehnenhöhe rund 57 Stücke.
    integer, parameter :: MAX_CURVE_PIECES = 64
    ! Geraden je Zeichen höchstens (Adwaita Sans bei 64 px je Geviert: im Mittel rund 300), Schnittpunkte je
    ! Zeichen höchstens, Eintragungen der Zeilenbänder für die Umlaufzahl höchstens.
    integer, parameter, public :: MAX_GLYPH_SEGMENTS = 8192
    integer, parameter :: MAX_SPLITS = 65536, MAX_BAND_ENTRIES = 1048576
    ! So viele Geviert darf ein Punkt höchstens von der Schreibstelle entfernt liegen (wie MAX_LINES im Leser).
    real(real64), parameter :: MAX_EMS = 8.0_real64
    ! Kleinste Länge eines Teilstücks und Abstand der Prüfpunkte links und rechts davon (Atlas-Bildpunkte), Toleranz
    ! der Lageparameter an den Enden einer Geraden.
    real(real64), parameter :: TINY_LENGTH = 1.0e-7_real64, SIDE_STEP = 1.0e-5_real64, END_TOLERANCE = 1.0e-9_real64
    ! So nah (Atlas-Bildpunkte) müssen Ende und Anfang zweier Teilstücke liegen, damit sie eine Kontur fortsetzen.
    real(real64), parameter :: JOIN_TOLERANCE = 1.0e-6_real64

    ! Das Feld eines Zeichens: bytes(Spalte, Zeile), oberste Zeile zuerst. left ist die x-Lage des linken Rands,
    ! top die y-Lage des oberen Rands (y nach oben), beides in ganzen Atlas-Bildpunkten ab Schreibstelle und
    ! Grundlinie, wie bei truetype%render: Texel (i, j) hat seine Mitte bei (left + i - 0,5, top - j + 0,5). Um den
    ! Umriss liegen R + 1 Texel Luft, die äußersten Texel sind also ganz außen (Byte 0). Ohne Umriss ist das Feld
    ! leer (width 0). segments und kept zählen die Geraden vor und nach dem Vereinigen (für die Kosten).
    type :: sdf_field
        integer :: width = 0, height = 0, left = 0, top = 0, range = 0
        integer :: segments = 0, kept = 0
        integer(c_int8_t), allocatable :: bytes(:, :)
    end type sdf_field

contains

    ! Zerlegt einen Umriss (Punkte in Einheiten der Schrift, wie font_file%outline sie liefert) in Geraden,
    ! segments(1:4, k) = (ax, ay, bx, by) in Atlas-Bildpunkten (Einheiten mal scale, y nach oben). Die Geraden stehen
    ! in der Reihenfolge der Konturen, Geraden ohne Länge fallen weg. ok ist falsch, wenn das Zeichen mehr als
    ! MAX_GLYPH_SEGMENTS Geraden bräuchte (gemeldet); count ist dann 0.
    subroutine outline_segments(points, on_curve, ends, scale, segments, count, ok)
        real(c_float), intent(in) :: points(:, :)
        logical, intent(in) :: on_curve(:)
        integer, intent(in) :: ends(:)
        real(real64), intent(in) :: scale
        real(real64), allocatable, intent(out) :: segments(:, :)
        integer, intent(out) :: count
        logical, intent(out) :: ok

        real(real64) :: start(2), current(2), control(2), point(2), middle(2)
        integer :: contour, first, last, i
        logical :: pending

        allocate (segments(4, 256))
        count = 0
        ok = .true.
        first = 1
        do contour = 1, size(ends)
            last = ends(contour)
            if (last - first + 1 >= 2 .and. last <= size(on_curve) .and. last <= size(points, 2)) then
                ! Beginn auf der Kurve: ein Punkt dort, sonst die Mitte zwischen zwei Leitpunkten (wie truetype%render).
                if (on_curve(first)) then
                    start = real(points(:, first), real64) * scale
                else if (on_curve(last)) then
                    start = real(points(:, last), real64) * scale
                else
                    start = 0.5_real64 * real(points(:, first) + points(:, last), real64) * scale
                end if
                current = start
                pending = .false.
                do i = first, last
                    point = real(points(:, i), real64) * scale
                    if (on_curve(i)) then
                        if (pending) then
                            call add_curve(current, control, point)
                        else
                            call add_line(current, point)
                        end if
                        current = point
                        pending = .false.
                    else
                        ! Zwei Leitpunkte hintereinander: Dazwischen liegt ein gedachter Punkt auf der Kurve.
                        if (pending) then
                            middle = 0.5_real64 * (control + point)
                            call add_curve(current, control, middle)
                            current = middle
                        end if
                        control = point
                        pending = .true.
                    end if
                end do
                if (pending) then
                    call add_curve(current, control, start)
                else
                    call add_line(current, start)
                end if
            end if
            first = last + 1
            if (.not. ok) exit
        end do
        if (.not. ok) count = 0

    contains

        ! Ein quadratischer Bogen als Folge von Geraden: Mit n Stücken weicht die Sehne höchstens
        ! |a - 2c + b| / (4 n²) vom Bogen ab.
        subroutine add_curve(from, lead, to)
            real(real64), intent(in) :: from(2), lead(2), to(2)

            real(real64) :: before(2), next(2), t, bend
            integer :: pieces, piece

            bend = norm2(from - 2.0_real64 * lead + to)
            pieces = 1
            if (bend > 0.0_real64) then
                if (0.25_real64 * bend / SDF_FLATNESS > real(MAX_CURVE_PIECES, real64)**2) then
                    call limit_miss("Bogenstücke eines SDF-Zeichens", 1, MAX_CURVE_PIECES)
                    pieces = MAX_CURVE_PIECES
                else
                    pieces = max(1, ceiling(sqrt(0.25_real64 * bend / SDF_FLATNESS)))
                end if
            end if
            before = from
            do piece = 1, pieces
                t = real(piece, real64) / real(pieces, real64)
                next = (1.0_real64 - t)**2 * from + 2.0_real64 * t * (1.0_real64 - t) * lead + t**2 * to
                if (piece == pieces) next = to
                call add_line(before, next)
                before = next
            end do
        end subroutine add_curve

        subroutine add_line(a, b)
            real(real64), intent(in) :: a(2), b(2)

            real(real64), allocatable :: larger(:, :)

            if (.not. ok) return
            if (a(1) == b(1) .and. a(2) == b(2)) return
            if (count >= MAX_GLYPH_SEGMENTS) then
                call limit_miss("Geraden eines SDF-Zeichens", 1, MAX_GLYPH_SEGMENTS)
                ok = .false.
                return
            end if
            if (count >= size(segments, 2)) then
                allocate (larger(4, 2 * size(segments, 2)))
                larger(:, :count) = segments(:, :count)
                call move_alloc(larger, segments)
            end if
            count = count + 1
            segments(:, count) = [a(1), a(2), b(1), b(2)]
        end subroutine add_line

    end subroutine outline_segments

    ! Vereinigt überlappende Konturen: kept(1:4, 1:kept_count) sind die Teilstücke von segments(:, 1:count), die
    ! zwischen Tinte und Luft liegen. Was auf beiden Seiten Tinte hat (innere Kanten überlappender Konturen) oder auf
    ! keiner, fällt weg. Gleichlaufende deckungsgleiche Stücke bleiben beide (der Abstand ist derselbe),
    ! gegenläufige fallen beide weg. ok ist falsch, wenn die Schnittpunkte das Budget sprengen (gemeldet).
    subroutine union_segments(segments, count, kept, kept_count, ok)
        real(real64), intent(in) :: segments(:, :)
        integer, intent(in) :: count
        real(real64), allocatable, intent(out) :: kept(:, :)
        integer, intent(out) :: kept_count
        logical, intent(out) :: ok

        real(real64), allocatable :: low(:), high(:), split_t(:), ts(:), larger_t(:)
        integer, allocatable :: order(:), split_of(:), starts(:), fill(:), larger_of(:)
        integer, allocatable :: band_starts(:), band_items(:)
        real(real64) :: t0, t1, a(2), d(2), middle(2), normal(2), length
        integer :: p, q, i, j, splits, k, m, band_low
        logical :: inside_left, inside_right

        ok = .true.
        kept_count = 0
        allocate (kept(4, max(16, 2 * count)))
        if (count <= 0) return
        allocate (low(count), high(count), order(count))
        do i = 1, count
            low(i) = min(segments(2, i), segments(4, i))
            high(i) = max(segments(2, i), segments(4, i))
        end do
        call sort_order(low, order)

        ! Schnittpunkte über einen Durchlauf nach der unteren Kante: Ein Paar kann sich nur schneiden, wenn sich
        ! seine Höhenbereiche überdecken.
        allocate (split_of(256), split_t(256))
        splits = 0
        outer: do p = 1, count
            i = order(p)
            do q = p + 1, count
                j = order(q)
                if (low(j) > high(i) + TINY_LENGTH) exit
                if (min(segments(1, j), segments(3, j)) > max(segments(1, i), segments(3, i)) + TINY_LENGTH) cycle
                if (max(segments(1, j), segments(3, j)) < min(segments(1, i), segments(3, i)) - TINY_LENGTH) cycle
                call intersect(i, j)
                if (.not. ok) exit outer
            end do
        end do outer
        if (.not. ok) then
            kept_count = 0
            return
        end if

        ! Die Teilungen je Gerade zusammenfassen (Zählen, dann Einsortieren) und je Gerade aufsteigend ordnen.
        allocate (starts(count + 1), fill(count))
        starts = 0
        do k = 1, splits
            starts(split_of(k) + 1) = starts(split_of(k) + 1) + 1
        end do
        starts(1) = 1
        do i = 1, count
            starts(i + 1) = starts(i + 1) + starts(i)
        end do
        allocate (ts(max(1, splits)))
        fill = starts(:count)
        do k = 1, splits
            ts(fill(split_of(k))) = split_t(k)
            fill(split_of(k)) = fill(split_of(k)) + 1
        end do
        do i = 1, count
            call sort_small(ts(starts(i):starts(i + 1) - 1))
        end do

        call build_bands(segments, count, band_low, band_starts, band_items, ok)
        if (.not. ok) then
            kept_count = 0
            return
        end if

        ! Teilstücke prüfen: an der Mitte ein kleines Stück nach links und nach rechts, Tinte nach nonzero.
        do i = 1, count
            a = segments(1:2, i)
            d = segments(3:4, i) - a
            length = norm2(d)
            normal = [-d(2), d(1)] / length
            t0 = 0.0_real64
            do m = starts(i), starts(i + 1)
                if (m < starts(i + 1)) then
                    t1 = ts(m)
                else
                    t1 = 1.0_real64
                end if
                if ((t1 - t0) * length < TINY_LENGTH) cycle
                middle = a + 0.5_real64 * (t0 + t1) * d
                inside_left = band_winding(middle + SIDE_STEP * normal) /= 0
                inside_right = band_winding(middle - SIDE_STEP * normal) /= 0
                if (inside_left .neqv. inside_right) call keep(a + t0 * d, a + t1 * d)
                t0 = t1
            end do
        end do

    contains

        ! Schnitt der Geraden i und j: Teilungsstellen auf beiden, auch wo das Ende der einen auf der anderen liegt;
        ! bei deckungsgleichen (parallelen, auf einer Linie liegenden) Geraden die Enden der jeweils anderen.
        subroutine intersect(i, j)
            integer, intent(in) :: i, j

            real(real64) :: ai(2), di(2), aj(2), dj(2), e(2), den, t, u, li, lj

            ai = segments(1:2, i)
            di = segments(3:4, i) - ai
            aj = segments(1:2, j)
            dj = segments(3:4, j) - aj
            e = aj - ai
            li = norm2(di)
            lj = norm2(dj)
            den = di(1) * dj(2) - di(2) * dj(1)
            if (abs(den) > 1.0e-12_real64 * li * lj) then
                t = (e(1) * dj(2) - e(2) * dj(1)) / den
                u = (e(1) * di(2) - e(2) * di(1)) / den
                if (t > -END_TOLERANCE .and. t < 1.0_real64 + END_TOLERANCE .and. &
                    u > -END_TOLERANCE .and. u < 1.0_real64 + END_TOLERANCE) then
                    call add_split(i, t)
                    call add_split(j, u)
                end if
            else if (abs(di(1) * e(2) - di(2) * e(1)) <= TINY_LENGTH * li) then
                ! Auf einer Linie: Jede teilt die andere an ihren Enden, soweit sie innen liegen.
                call add_split(i, dot_product(e, di) / (li * li))
                call add_split(i, dot_product(segments(3:4, j) - ai, di) / (li * li))
                call add_split(j, dot_product(ai - aj, dj) / (lj * lj))
                call add_split(j, dot_product(segments(3:4, i) - aj, dj) / (lj * lj))
            end if
        end subroutine intersect

        ! Merkt eine Teilungsstelle t der Geraden k, wenn sie echt innen liegt (die Enden teilen nichts).
        subroutine add_split(k, t)
            integer, intent(in) :: k
            real(real64), intent(in) :: t

            if (.not. (t > END_TOLERANCE .and. t < 1.0_real64 - END_TOLERANCE)) return
            if (splits >= MAX_SPLITS) then
                call limit_miss("Schnittpunkte eines SDF-Zeichens", 1, MAX_SPLITS)
                ok = .false.
                return
            end if
            if (splits >= size(split_of)) then
                allocate (larger_of(2 * size(split_of)), larger_t(2 * size(split_t)))
                larger_of(:splits) = split_of(:splits)
                larger_t(:splits) = split_t(:splits)
                call move_alloc(larger_of, split_of)
                call move_alloc(larger_t, split_t)
            end if
            splits = splits + 1
            split_of(splits) = k
            split_t(splits) = t
        end subroutine add_split

        subroutine keep(from, to)
            real(real64), intent(in) :: from(2), to(2)

            real(real64), allocatable :: larger(:, :)

            if (kept_count >= size(kept, 2)) then
                allocate (larger(4, 2 * size(kept, 2)))
                larger(:, :kept_count) = kept(:, :kept_count)
                call move_alloc(larger, kept)
            end if
            kept_count = kept_count + 1
            kept(:, kept_count) = [from(1), from(2), to(1), to(2)]
        end subroutine keep

        ! Umlaufzahl der ursprünglichen Konturen an point über einen waagerechten Strahl nach rechts; nur die
        ! Geraden des Zeilenbands von point kommen in Frage.
        integer function band_winding(point) result(winding)
            real(real64), intent(in) :: point(2)

            integer :: band, item

            winding = 0
            band = floor(point(2)) - band_low + 1
            if (band < 1 .or. band >= size(band_starts)) return
            do item = band_starts(band), band_starts(band + 1) - 1
                winding = winding + crossing(segments(:, band_items(item)), point(1), point(2))
            end do
        end function band_winding

    end subroutine union_segments

    ! Das Feld aus den Geraden edges (Abstand) und contours (Vorzeichen über die Umlaufzahl, die ursprünglichen
    ! Konturen) mit Reichweite range in Texeln. Ohne Geraden bleibt das Feld leer.
    subroutine glyph_field(edges, edge_count, contours, contour_count, range, field)
        real(real64), intent(in) :: edges(:, :), contours(:, :)
        integer, intent(in) :: edge_count, contour_count, range
        type(sdf_field), intent(out) :: field

        real(real64), allocatable :: near_ax(:), near_ay(:), near_dx(:), near_dy(:), near_scale(:), near_low(:), &
                                     near_high(:), cross_x(:)
        integer, allocatable :: cross_way(:)
        real(real64) :: reach, y, px, best, t, gap, ex, ey, distance, lowest(2), highest(2)
        integer :: row, column, k, near_count, cross_count, winding, value, bottom, right

        field%range = range
        field%kept = edge_count
        if (edge_count <= 0 .or. range <= 0) then
            allocate (field%bytes(0, 0))
            return
        end if
        reach = real(range, real64)
        lowest = [minval(min(edges(1, :edge_count), edges(3, :edge_count))), &
                  minval(min(edges(2, :edge_count), edges(4, :edge_count)))]
        highest = [maxval(max(edges(1, :edge_count), edges(3, :edge_count))), &
                   maxval(max(edges(2, :edge_count), edges(4, :edge_count)))]
        field%left = floor(lowest(1)) - (range + 1)
        right = ceiling(highest(1)) + (range + 1)
        field%top = ceiling(highest(2)) + (range + 1)
        bottom = floor(lowest(2)) - (range + 1)
        field%width = right - field%left
        field%height = field%top - bottom
        allocate (field%bytes(field%width, field%height))
        allocate (near_ax(edge_count), near_ay(edge_count), near_dx(edge_count), near_dy(edge_count), &
                  near_scale(edge_count), near_low(edge_count), near_high(edge_count))
        allocate (cross_x(max(1, contour_count)), cross_way(max(1, contour_count)))

        do row = 1, field%height
            y = real(field%top - row, real64) + 0.5_real64
            ! Vorauswahl für den Abstand: Geraden, deren Höhenbereich näher als R an der Zeile liegt.
            near_count = 0
            do k = 1, edge_count
                if (min(edges(2, k), edges(4, k)) > y + reach) cycle
                if (max(edges(2, k), edges(4, k)) < y - reach) cycle
                near_count = near_count + 1
                near_ax(near_count) = edges(1, k)
                near_ay(near_count) = edges(2, k)
                near_dx(near_count) = edges(3, k) - edges(1, k)
                near_dy(near_count) = edges(4, k) - edges(2, k)
                near_scale(near_count) = 1.0_real64 / (near_dx(near_count)**2 + near_dy(near_count)**2)
                near_low(near_count) = min(edges(1, k), edges(3, k))
                near_high(near_count) = max(edges(1, k), edges(3, k))
            end do
            ! Vorauswahl für die Umlaufzahl: Geraden, die die Zeile kreuzen, mit ihrem Schnittpunkt und ihrer Richtung.
            cross_count = 0
            do k = 1, contour_count
                winding = crossing_way(contours(:, k), y)
                if (winding == 0) cycle
                cross_count = cross_count + 1
                cross_x(cross_count) = contours(1, k) + (y - contours(2, k)) / (contours(4, k) - contours(2, k)) * &
                                       (contours(3, k) - contours(1, k))
                cross_way(cross_count) = winding
            end do
            do concurrent (column = 1:field%width) local(px, best, k, t, gap, ex, ey, distance, winding, value)
                px = real(field%left + column, real64) - 0.5_real64
                best = reach * reach
                do k = 1, near_count
                    ! Waagerecht schon weiter weg als der beste Abstand: Die Gerade kann nicht näher sein.
                    gap = max(near_low(k) - px, px - near_high(k), 0.0_real64)
                    if (gap * gap >= best) cycle
                    t = ((px - near_ax(k)) * near_dx(k) + (y - near_ay(k)) * near_dy(k)) * near_scale(k)
                    t = min(max(t, 0.0_real64), 1.0_real64)
                    ex = px - near_ax(k) - t * near_dx(k)
                    ey = y - near_ay(k) - t * near_dy(k)
                    best = min(best, ex * ex + ey * ey)
                end do
                winding = 0
                do k = 1, cross_count
                    if (cross_x(k) > px) winding = winding + cross_way(k)
                end do
                distance = sqrt(best)
                if (winding == 0) distance = -distance
                value = field_byte(distance, reach)
                field%bytes(column, row) = int(merge(value - 256, value, value > 127), c_int8_t)
            end do
        end do
    end subroutine glyph_field

    ! Das Feld des Zeichens glyph bei em_pixels Atlas-Bildpunkten je Geviert und Reichweite range: Umriss, Geraden,
    ! Vereinigung, Feld. Ein Zeichen ohne Umriss (Leerzeichen) oder über einer Grenze (gemeldet) hat ein leeres Feld.
    subroutine glyph_sdf(font, glyph, em_pixels, range, field)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph, em_pixels, range
        type(sdf_field), intent(out) :: field

        real(c_float), allocatable :: points(:, :)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)
        real(real64), allocatable :: segments(:, :), kept(:, :)
        real(real64) :: scale
        integer :: count, kept_count
        logical :: ok

        field%range = range
        call font%outline(glyph, points, on_curve, ends)
        if (size(ends) == 0 .or. size(points, 2) == 0 .or. font%units_per_em <= 0) then
            allocate (field%bytes(0, 0))
            return
        end if
        scale = real(em_pixels, real64) / real(font%units_per_em, real64)
        if (maxval(abs(real(points, real64))) * scale > MAX_EMS * real(em_pixels, real64)) then
            call limit_miss("Reichweite eines SDF-Zeichens", 1, nint(MAX_EMS) * em_pixels)
            allocate (field%bytes(0, 0))
            return
        end if
        call outline_segments(points, on_curve, ends, scale, segments, count, ok)
        if (ok) call union_segments(segments, count, kept, kept_count, ok)
        if (.not. ok) then
            allocate (field%bytes(0, 0))
            return
        end if
        call glyph_field(kept, kept_count, segments, count, range, field)
        field%segments = count
    end subroutine glyph_sdf

    ! Fügt die vereinigten Geraden kept zu geschlossenen Konturen: points(:, starts(c) : starts(c + 1) - 1) ist die
    ! Kontur c ohne Wiederholung des ersten Punkts, gerichtet mit Tinte links (die Umlaufzahl der ursprünglichen
    ! Konturen contours entscheidet). hole(c) ist wahr für Löcher (Fläche negativ), parent(c) nennt für ein Loch die
    ! kleinste äußere Kontur, die es umschließt (0 für äußere). Gleichlaufend doppelte Stücke zählen einmal. ok ist
    ! falsch, wenn sich die Stücke nicht zu geschlossenen Zügen fügen (dann bleibt alles leer).
    ! Grenze: Berühren sich zwei Konturen in einem Punkt, kann eine Kontur dort in die andere übergehen (eine Acht);
    ! ein Triangulierer lehnt sie dann ab.
    subroutine chain_contours(kept, kept_count, contours, contour_count, points, starts, hole, parent, ok)
        real(real64), intent(in) :: kept(:, :), contours(:, :)
        integer, intent(in) :: kept_count, contour_count
        real(real64), allocatable, intent(out) :: points(:, :)
        integer, allocatable, intent(out) :: starts(:)
        logical, allocatable, intent(out) :: hole(:)
        integer, allocatable, intent(out) :: parent(:)
        logical, intent(out) :: ok

        logical, allocatable :: used(:)
        integer, allocatable :: chain_starts(:), larger(:)
        real(real64), allocatable :: area(:), trimmed(:, :)
        real(real64) :: first(2), here(2), middle(2), normal(2), d(2), best_area
        integer :: i, k, next, loops, n, c, other, at, length, winding
        logical :: ink_left

        ok = .false.
        allocate (points(2, max(1, kept_count)), starts(1), hole(0), parent(0))
        starts(1) = 1
        allocate (used(kept_count), chain_starts(1))
        used = .false.
        chain_starts(1) = 1
        ! Doppelte Stücke (gleichlaufend deckungsgleich) nur einmal.
        do i = 1, kept_count
            do k = 1, i - 1
                if (used(k)) cycle
                if (all(abs(kept(:, k) - kept(:, i)) <= JOIN_TOLERANCE)) then
                    used(i) = .true.
                    exit
                end if
            end do
        end do
        loops = 0
        n = 0
        do i = 1, kept_count
            if (used(i)) cycle
            used(i) = .true.
            first = kept(1:2, i)
            n = n + 1
            points(:, n) = first
            here = kept(3:4, i)
            do
                if (all(abs(here - first) <= JOIN_TOLERANCE)) exit
                next = 0
                do k = 1, kept_count
                    if (used(k)) cycle
                    if (all(abs(kept(1:2, k) - here) <= JOIN_TOLERANCE)) then
                        next = k
                        exit
                    end if
                end do
                if (next == 0) then
                    deallocate (points)
                    allocate (points(2, 0))
                    return
                end if
                used(next) = .true.
                n = n + 1
                points(:, n) = here
                here = kept(3:4, next)
            end do
            loops = loops + 1
            allocate (larger(loops + 1))
            larger(:loops) = chain_starts(:loops)
            larger(loops + 1) = n + 1
            call move_alloc(larger, chain_starts)
        end do
        call move_alloc(chain_starts, starts)
        allocate (trimmed(2, n))
        trimmed = points(:, :n)
        call move_alloc(trimmed, points)
        allocate (area(loops))
        deallocate (hole, parent)
        allocate (hole(loops), parent(loops))
        do c = 1, loops
            length = starts(c + 1) - starts(c)
            ! Tinte links? An der Mitte des ersten Stücks ein kleines Stück nach links prüfen; sonst umdrehen.
            at = starts(c)
            d = points(:, at + modulo(1, length)) - points(:, at)
            middle = points(:, at) + 0.5_real64 * d
            if (length < 3 .or. norm2(d) <= 0.0_real64) then
                deallocate (points, starts)
                allocate (points(2, 0), starts(1))
                starts(1) = 1
                deallocate (hole, parent)
                allocate (hole(0), parent(0))
                return
            end if
            normal = [-d(2), d(1)] / norm2(d)
            winding = 0
            do k = 1, contour_count
                winding = winding + crossing(contours(:, k), middle(1) + SIDE_STEP * normal(1), &
                                             middle(2) + SIDE_STEP * normal(2))
            end do
            ink_left = winding /= 0
            if (.not. ink_left) points(:, starts(c):starts(c + 1) - 1) = points(:, starts(c + 1) - 1:starts(c):-1)
            area(c) = loop_area(points(:, starts(c):starts(c + 1) - 1))
            hole(c) = area(c) < 0.0_real64
        end do
        ! Jedes Loch gehört zur kleinsten äußeren Kontur, die seinen ersten Punkt umschließt.
        parent = 0
        do c = 1, loops
            if (.not. hole(c)) cycle
            best_area = huge(1.0_real64)
            do other = 1, loops
                if (hole(other)) cycle
                if (area(other) >= best_area) cycle
                if (loop_winding(points(:, starts(other):starts(other + 1) - 1), points(:, starts(c))) /= 0) then
                    parent(c) = other
                    best_area = area(other)
                end if
            end do
        end do
        ok = .true.
    end subroutine chain_contours

    ! Konturen des Zeichens glyph in Geviert (wie chain_contours), abgeflacht mit höchstens tolerance Geviert
    ! Abweichung und vereinigt. Ein Zeichen ohne Umriss hat keine Kontur (ok wahr, starts = [1]).
    subroutine glyph_contours(font, glyph, tolerance, points, starts, hole, parent, ok)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph
        real(real64), intent(in) :: tolerance
        real(real64), allocatable, intent(out) :: points(:, :)
        integer, allocatable, intent(out) :: starts(:)
        logical, allocatable, intent(out) :: hole(:)
        integer, allocatable, intent(out) :: parent(:)
        logical, intent(out) :: ok

        real(c_float), allocatable :: outline_points(:, :)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)
        real(real64), allocatable :: segments(:, :), kept(:, :)
        real(real64) :: em
        integer :: count, kept_count

        allocate (points(2, 0), starts(1), hole(0), parent(0))
        starts(1) = 1
        ok = tolerance > 0.0_real64
        if (.not. ok) return
        call font%outline(glyph, outline_points, on_curve, ends)
        if (size(ends) == 0 .or. size(outline_points, 2) == 0 .or. font%units_per_em <= 0) return
        ! In Bildpunkten gerechnet, deren SDF_FLATNESS der verlangten Abweichung entspricht.
        em = SDF_FLATNESS / tolerance
        if (maxval(abs(real(outline_points, real64))) / real(font%units_per_em, real64) > MAX_EMS) then
            call limit_miss("Reichweite eines SDF-Zeichens", 1, nint(MAX_EMS))
            ok = .false.
            return
        end if
        call outline_segments(outline_points, on_curve, ends, em / real(font%units_per_em, real64), segments, count, ok)
        if (ok) call union_segments(segments, count, kept, kept_count, ok)
        if (ok) call chain_contours(kept, kept_count, segments, count, points, starts, hole, parent, ok)
        if (ok) points = points / em
    end subroutine glyph_contours

    ! Doppelte Fläche eines geschlossenen Polygons (positiv gegen den Uhrzeigersinn, y nach oben), halbiert.
    pure real(real64) function loop_area(loop) result(area)
        real(real64), intent(in) :: loop(:, :)

        integer :: i, j

        area = 0
        do i = 1, size(loop, 2)
            j = modulo(i, size(loop, 2)) + 1
            area = area + loop(1, i) * loop(2, j) - loop(1, j) * loop(2, i)
        end do
        area = 0.5_real64 * area
    end function loop_area

    ! Umlaufzahl eines geschlossenen Polygons am Punkt p.
    pure integer function loop_winding(loop, p) result(winding)
        real(real64), intent(in) :: loop(:, :), p(2)

        integer :: i, j

        winding = 0
        do i = 1, size(loop, 2)
            j = modulo(i, size(loop, 2)) + 1
            winding = winding + crossing([loop(:, i), loop(:, j)], p(1), p(2))
        end do
    end function loop_winding

    ! Byte eines Abstands d (Texel, innen positiv) bei Reichweite reach: 0 ganz außen, 255 ganz innen.
    pure integer function field_byte(d, reach) result(value)
        real(real64), intent(in) :: d, reach

        value = nint(127.5_real64 + 127.5_real64 * min(max(d / reach, -1.0_real64), 1.0_real64))
    end function field_byte

    ! Abstand in Texeln, den ein Byte bei Reichweite range bedeutet (wie ihn der Shader liest: (b/255 - 0,5) · 2R).
    pure real(real64) function byte_distance(byte, range) result(d)
        integer(c_int8_t), intent(in) :: byte
        integer, intent(in) :: range

        d = (real(iand(int(byte), 255), real64) / 255.0_real64 - 0.5_real64) * 2.0_real64 * real(range, real64)
    end function byte_distance

    ! Richtung, in der eine Gerade die Höhe y kreuzt: +1 aufwärts, -1 abwärts, 0 gar nicht (halboffen: das untere
    ! Ende zählt, das obere nicht, damit ein Eckpunkt genau einmal zählt).
    pure integer function crossing_way(segment, y) result(way)
        real(real64), intent(in) :: segment(4), y

        way = 0
        if (segment(2) <= y .and. segment(4) > y) then
            way = 1
        else if (segment(4) <= y .and. segment(2) > y) then
            way = -1
        end if
    end function crossing_way

    ! Beitrag einer Geraden zur Umlaufzahl am Punkt (x, y): ihre Richtung, wenn sie die Höhe rechts von x kreuzt.
    pure integer function crossing(segment, x, y) result(way)
        real(real64), intent(in) :: segment(4), x, y

        way = crossing_way(segment, y)
        if (way == 0) return
        if (segment(1) + (y - segment(2)) / (segment(4) - segment(2)) * (segment(3) - segment(1)) <= x) way = 0
    end function crossing

    ! Zeilenbänder für Abfragen der Umlaufzahl: Band b umfasst die Höhen [band_low + b - 1, band_low + b); jedes
    ! nennt die Geraden, deren Höhenbereich es berührt (items(starts(b) : starts(b + 1) - 1)).
    subroutine build_bands(segments, count, band_low, starts, items, ok)
        real(real64), intent(in) :: segments(:, :)
        integer, intent(in) :: count
        integer, intent(out) :: band_low
        integer, allocatable, intent(out) :: starts(:), items(:)
        logical, intent(inout) :: ok

        integer, allocatable :: fill(:)
        integer :: i, band, band_high, bands, total

        band_low = floor(minval(min(segments(2, :count), segments(4, :count))))
        band_high = floor(maxval(max(segments(2, :count), segments(4, :count))))
        bands = band_high - band_low + 1
        allocate (starts(bands + 1), fill(bands))
        starts = 0
        total = 0
        do i = 1, count
            total = total + floor(max(segments(2, i), segments(4, i))) - floor(min(segments(2, i), segments(4, i))) + 1
            if (total > MAX_BAND_ENTRIES) exit
        end do
        if (total > MAX_BAND_ENTRIES) then
            call limit_miss("Zeilenbänder eines SDF-Zeichens", 1, MAX_BAND_ENTRIES)
            ok = .false.
            allocate (items(0))
            return
        end if
        do i = 1, count
            do band = floor(min(segments(2, i), segments(4, i))) - band_low + 1, &
                      floor(max(segments(2, i), segments(4, i))) - band_low + 1
                starts(band + 1) = starts(band + 1) + 1
            end do
        end do
        starts(1) = 1
        do band = 1, bands
            starts(band + 1) = starts(band + 1) + starts(band)
        end do
        allocate (items(total))
        fill = starts(:bands)
        do i = 1, count
            do band = floor(min(segments(2, i), segments(4, i))) - band_low + 1, &
                      floor(max(segments(2, i), segments(4, i))) - band_low + 1
                items(fill(band)) = i
                fill(band) = fill(band) + 1
            end do
        end do
    end subroutine build_bands

    ! Reihenfolge der Schlüssel aufsteigend (Mischsortieren, stabil).
    subroutine sort_order(keys, order)
        real(real64), intent(in) :: keys(:)
        integer, intent(out) :: order(:)

        integer, allocatable :: buffer(:)
        integer :: n, width, low, middle, high, i, j, k

        n = size(keys)
        order = [(i, i = 1, n)]
        allocate (buffer(n))
        width = 1
        do while (width < n)
            low = 1
            do while (low <= n)
                middle = min(low + width - 1, n)
                high = min(low + 2 * width - 1, n)
                i = low
                j = middle + 1
                do k = low, high
                    if (j > high) then
                        buffer(k) = order(i)
                        i = i + 1
                    else if (i > middle) then
                        buffer(k) = order(j)
                        j = j + 1
                    else if (keys(order(j)) < keys(order(i))) then
                        buffer(k) = order(j)
                        j = j + 1
                    else
                        buffer(k) = order(i)
                        i = i + 1
                    end if
                end do
                low = high + 1
            end do
            order = buffer
            width = 2 * width
        end do
    end subroutine sort_order

    ! Wenige Zahlen aufsteigend (Einfügen; je Gerade liegen meist null bis vier Teilungen).
    pure subroutine sort_small(values)
        real(real64), intent(inout) :: values(:)

        real(real64) :: value
        integer :: i, j

        do i = 2, size(values)
            value = values(i)
            j = i - 1
            do while (j >= 1)
                if (values(j) <= value) exit
                values(j + 1) = values(j)
                j = j - 1
            end do
            values(j + 1) = value
        end do
    end subroutine sort_small

end module sdf_glyphs
