! Bild eines Zeichens mit Stem-Darkening: Der Umriss wird vor dem Rastern nach außen versetzt. Gerastert wird mit
! demselben Flächenverfahren wie truetype%render. Es rechnet ohne Grafik und darf beim Laden oder auf Abruf laufen,
! nie je Bild.
module truetype_hint
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: truetype, only: font_file
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: styled_render

    ! So weit (in Bildpunkten) darf eine Folge von Geraden höchstens von einem Bogen abweichen.
    real(c_float), parameter :: HINT_FLATNESS = 0.05_c_float
    integer, parameter :: HINT_MAX_SEGMENTS = 24
    ! So viele Zeilenhöhen reicht das Bild eines Zeichens höchstens nach jeder Seite (wie truetype%render).
    real(c_float), parameter :: HINT_MAX_LINES = 8.0_c_float, HINT_MAX_REACH = 2048.0_c_float

contains

    ! Bild des Zeichens glyph wie truetype%render, mit Stem-Darkening: Der Umriss wird um embolden Bildpunkte je Seite
    ! nach außen versetzt, bevor gerastert wird. coverage (Spalte, Zeile, oberste Zeile zuerst), left und top in
    ! Bildpunkten ab der Schreibstelle wie dort; x_min und x_max nennen auf Wunsch die Ränder der Tinte. embolden 0
    ! ergibt dasselbe Bild wie truetype%render.
    subroutine styled_render(font, glyph, scale, embolden, coverage, left, top, x_min, x_max)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph
        real(c_float), intent(in) :: scale, embolden
        real(c_float), allocatable, intent(out) :: coverage(:, :)
        integer, intent(out) :: left, top
        real(c_float), intent(out), optional :: x_min, x_max

        real(c_float), allocatable :: points(:, :), offset_points(:, :)
        logical, allocatable :: on_curve(:), offset_on(:)
        integer, allocatable :: ends(:), offset_ends(:)

        left = 0
        top = 0
        if (present(x_min)) x_min = 0.0_c_float
        if (present(x_max)) x_max = 0.0_c_float
        call font%outline(glyph, points, on_curve, ends)
        if (size(points, 2) > 0) then
            if (.not. (scale > 0.0_c_float) .or. .not. (abs(scale) <= huge(scale))) then
                allocate (coverage(0, 0))
                return
            end if
            points = points * scale
        end if
        if (size(points, 2) == 0 .or. size(ends) == 0 .or. size(on_curve) == 0) then
            allocate (coverage(0, 0))
            return
        end if
        if (embolden > 0.0_c_float) then
            call embolden_outline(points, on_curve, ends, embolden, offset_points, offset_ends)
            call move_alloc(offset_points, points)
            allocate (offset_on(size(points, 2)))
            offset_on = .true.
            call move_alloc(offset_on, on_curve)
            call move_alloc(offset_ends, ends)
        end if
        if (present(x_min)) x_min = minval(points(1, :), dim=1)
        if (present(x_max)) x_max = maxval(points(1, :), dim=1)
        call rasterize_hinted(font, points, on_curve, ends, coverage, left, top)
    end subroutine styled_render

    ! Versetzt die Umrisse eines Zeichens um amount Bildpunkte je Seite nach außen (Stem-Darkening). Die Kurven
    ! werden dazu wie im Rasterer in Geraden zerlegt; je Punkt verschiebt die Winkelhalbierende der beiden anliegenden
    ! Kanten nach außen (entgegen der Seite, auf der bei TrueType die Tinte liegt). An scharfen Ecken ist der Versatz
    ! auf das Doppelte gedeckelt, damit keine Spitzen entstehen; ein Zähler zieht sich dabei um beide Versätze
    ! zusammen, bleibt aber offen, solange amount klein gegen seine Breite ist.
    subroutine embolden_outline(points, on_curve, ends, amount, offset_points, offset_ends)
        real(c_float), intent(in) :: points(:, :)
        logical, intent(in) :: on_curve(:)
        integer, intent(in) :: ends(:)
        real(c_float), intent(in) :: amount
        real(c_float), allocatable, intent(out) :: offset_points(:, :)
        integer, allocatable, intent(out) :: offset_ends(:)

        real(c_float), allocatable :: flat(:, :)
        integer :: contour, first, last, count, room, i

        count = 0
        room = max(16, 2 * size(points, 2))
        allocate (flat(2, room))
        allocate (offset_ends(size(ends)))
        first = 1
        do contour = 1, size(ends)
            last = ends(contour)
            if (last > size(points, 2) .or. last < first) exit
            call flatten_contour(points, on_curve, first, last, flat, count, room)
            offset_ends(contour) = count
            first = last + 1
        end do
        ! Leere Konturen (etwa ein einzelner Punkt) fallen weg; die Enden zeigen dann auf denselben Stand wie zuvor.
        first = 1
        do contour = 1, size(offset_ends)
            last = offset_ends(contour)
            if (last > first) call embolden_contour(flat, first, last, amount)
            first = last + 1
        end do
        allocate (offset_points(2, count))
        if (count > 0) offset_points = flat(:, :count)
    end subroutine embolden_outline

    ! Zerlegt einen Umriss wie rasterize_hinted in Geraden und hängt die Eckpunkte an flat an (der erste Punkt des
    ! geschlossenen Umrisses zuerst, der letzte vor dem Schluss nicht doppelt).
    subroutine flatten_contour(points, on_curve, first, last, flat, count, room)
        real(c_float), intent(in) :: points(:, :)
        logical, intent(in) :: on_curve(:)
        integer, intent(in) :: first, last
        real(c_float), allocatable, intent(inout) :: flat(:, :)
        integer, intent(inout) :: count, room

        real(c_float) :: start(2), current(2), control(2), point(2), middle(2)
        integer :: i
        logical :: pending, started

        if (last - first + 1 < 2) return
        if (on_curve(first)) then
            start = points(:, first)
        else if (on_curve(last)) then
            start = points(:, last)
        else
            start = 0.5_c_float * (points(:, first) + points(:, last))
        end if
        call append_vertex(flat, count, room, start)
        current = start
        pending = .false.
        started = .false.
        do i = first, last
            point = points(:, i)
            if (on_curve(i)) then
                if (pending) then
                    call flatten_curve(current, control, point, start, flat, count, room)
                else if (.not. started .and. all(abs(point - start) <= 1.0e-6_c_float)) then
                    ! Der Anfangspunkt steht schon als erster Eckpunkt.
                else
                    call append_vertex(flat, count, room, point)
                end if
                current = point
                pending = .false.
                started = .true.
            else
                if (pending) then
                    middle = 0.5_c_float * (control + point)
                    call flatten_curve(current, control, middle, start, flat, count, room)
                    current = middle
                end if
                control = point
                pending = .true.
            end if
        end do
        if (pending) call flatten_curve(current, control, start, start, flat, count, room)
    end subroutine flatten_contour

    ! Eine Gerade oder ein Bogen als Folge von Eckpunkten; der Endpunkt start wird nicht doppelt angehängt.
    subroutine flatten_curve(from, lead, to, start, flat, count, room)
        real(c_float), intent(in) :: from(2), lead(2), to(2), start(2)
        real(c_float), allocatable, intent(inout) :: flat(:, :)
        integer, intent(inout) :: count, room

        real(c_float) :: next(2), t
        integer :: pieces, piece

        if (norm2(from - 2.0_c_float * lead + to) <= 1.0e-6_c_float) then
            if (all(abs(to - start) > 1.0e-6_c_float)) call append_vertex(flat, count, room, to)
            return
        end if
        pieces = min(HINT_MAX_SEGMENTS, max(1, ceiling(sqrt(0.25_c_float * norm2(from - 2.0_c_float * lead + to) / &
                                                                     HINT_FLATNESS))))
        do piece = 1, pieces
            t = real(piece, c_float) / real(pieces, c_float)
            next = (1.0_c_float - t)**2 * from + 2.0_c_float * t * (1.0_c_float - t) * lead + t**2 * to
            if (piece == pieces .and. all(abs(next - start) <= 1.0e-6_c_float)) cycle
            call append_vertex(flat, count, room, next)
        end do
    end subroutine flatten_curve

    subroutine append_vertex(flat, count, room, point)
        real(c_float), allocatable, intent(inout) :: flat(:, :)
        integer, intent(inout) :: count, room
        real(c_float), intent(in) :: point(2)

        real(c_float), allocatable :: grown(:, :)

        if (count >= room) then
            allocate (grown(2, 2 * room))
            grown(:, :count) = flat(:, :count)
            call move_alloc(grown, flat)
            room = 2 * room
        end if
        count = count + 1
        flat(:, count) = point
    end subroutine append_vertex

    ! Verschiebt die Eckpunkte eines geschlossenen Umrisses nach außen. Die Tinte liegt bei TrueType rechts der
    ! Laufrichtung; die Winkelhalbierende der beiden anliegenden Kanten zeigt nach links (nach außen) und bestimmt
    ! mit ihrer Länge den Versatz in den Ecken.
    subroutine embolden_contour(flat, first, last, amount)
        real(c_float), allocatable, intent(inout) :: flat(:, :)
        integer, intent(in) :: first, last
        real(c_float), intent(in) :: amount

        real(c_float) :: here(2), before(2), after(2), d0(2), d1(2), n0(2), n1(2), middle(2)
        real(c_float) :: length, scale
        integer :: i, previous, following

        do i = first, last
            previous = merge(last, i - 1, i == first)
            following = merge(first, i + 1, i == last)
            here = flat(:, i)
            before = flat(:, previous)
            after = flat(:, following)
            d0 = here - before
            d1 = after - here
            if (norm2(d0) <= 1.0e-6_c_float .or. norm2(d1) <= 1.0e-6_c_float) cycle
            n0 = [-d0(2), d0(1)] / norm2(d0)
            n1 = [-d1(2), d1(1)] / norm2(d1)
            middle = n0 + n1
            length = norm2(middle)
            if (length <= 1.0e-4_c_float) then
                flat(1, i) = here(1) + n0(1) * amount
            else
                scale = 2.0_c_float * amount / (length * length)
                if (2.0_c_float * amount / length > 2.0_c_float * amount) scale = 2.0_c_float * amount / length
                ! Nur waagerecht versetzen: Senkrechte Stämme werden kräftiger, waagerechte Zähler (e, a, 8, %)
                ! behalten ihre Höhe. Ein Versatz in beiden Achsen schlösse sie bei 10 px.
                flat(1, i) = here(1) + middle(1) * scale
            end if
        end do
    end subroutine embolden_contour

    ! Flächendeckung je Bildpunkt auf dem Umriss; Punkte in Bildpunkten, y nach oben, Ursprung auf der
    ! Grundlinie. Wie truetype%render, nur mit den Grenzen der Schrift gegen kaputte Dateien.
    subroutine rasterize_hinted(font, points, on_curve, ends, coverage, left, top)
        type(font_file), intent(in) :: font
        real(c_float), intent(in) :: points(:, :)
        logical, intent(in) :: on_curve(:)
        integer, intent(in) :: ends(:)
        real(c_float), allocatable, intent(out) :: coverage(:, :)
        integer, intent(out) :: left, top

        real(c_float), allocatable :: area(:)
        logical, allocatable :: here_on(:)
        integer, allocatable :: here_ends(:)
        real(c_float), allocatable :: here_points(:, :)
        real(c_float) :: start(2), current(2), control(2), point(2), middle(2), total, reach, low(2), high(2)
        integer :: width, height, contour, first, last, i, count
        logical :: pending

        left = 0
        top = 0
        reach = min(HINT_MAX_LINES * real(font%ascent - font%descent, c_float), HINT_MAX_REACH)
        if (size(points, 2) == 0 .or. size(ends) == 0 .or. size(on_curve) == 0 .or. .not. (reach > 0.0_c_float)) then
            allocate (coverage(0, 0))
            return
        end if
        here_points = points
        here_on = on_curve
        here_ends = ends
        low = max(minval(here_points, dim=2), -reach)
        high = min(maxval(here_points, dim=2), reach)
        if (any(low > high)) then
            allocate (coverage(0, 0))
            return
        end if
        left = floor(low(1)) - 1
        top = ceiling(high(2)) + 1
        width = ceiling(high(1)) - left + 2
        height = top - floor(low(2)) + 2
        if (width <= 0 .or. height <= 0 .or. int(width, int64) * int(height, int64) > 16_int64 * 1024_int64 * &
            1024_int64) then
            allocate (coverage(0, 0))
            return
        end if
        here_points(1, :) = here_points(1, :) - real(left, c_float)
        here_points(2, :) = real(top, c_float) - here_points(2, :)
        allocate (area(width * height + 2))
        area = 0.0_c_float

        first = 1
        do contour = 1, size(here_ends)
            last = here_ends(contour)
            if (last > size(here_points, 2) .or. last < first) exit
            count = last - first + 1
            if (count >= 2) then
                if (here_on(first)) then
                    start = here_points(:, first)
                else if (here_on(last)) then
                    start = here_points(:, last)
                else
                    start = 0.5_c_float * (here_points(:, first) + here_points(:, last))
                end if
                current = start
                pending = .false.
                do i = first, last
                    point = here_points(:, i)
                    if (here_on(i)) then
                        if (pending) then
                            call add_curve(current, control, point)
                        else
                            call add_line(current, point)
                        end if
                        current = point
                        pending = .false.
                    else
                        if (pending) then
                            middle = 0.5_c_float * (control + point)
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
        end do

        allocate (coverage(width, height))
        total = 0.0_c_float
        do i = 1, width * height
            total = total + area(i)
            coverage(modulo(i - 1, width) + 1, (i - 1) / width + 1) = &
                merge(min(abs(total), 1.0_c_float), 0.0_c_float, abs(total) > 1.0e-4_c_float)
        end do

    contains

        ! Ein quadratischer Bogen als Folge von Geraden, so viele, dass sie höchstens HINT_FLATNESS abweichen.
        subroutine add_curve(from, lead, to)
            real(c_float), intent(in) :: from(2), lead(2), to(2)

            real(c_float) :: before(2), next(2), t
            integer :: pieces, piece

            pieces = min(HINT_MAX_SEGMENTS, max(1, ceiling(sqrt(0.25_c_float * norm2(from - 2.0_c_float * lead + to) / &
                                                                         HINT_FLATNESS))))
            if (ceiling(sqrt(0.25_c_float * norm2(from - 2.0_c_float * lead + to) / HINT_FLATNESS)) > &
                HINT_MAX_SEGMENTS) call limit_miss("Hinting-Kurvenstücke", 1, HINT_MAX_SEGMENTS)
            before = from
            do piece = 1, pieces
                t = real(piece, c_float) / real(pieces, c_float)
                next = (1.0_c_float - t)**2 * from + 2.0_c_float * t * (1.0_c_float - t) * lead + t**2 * to
                call add_line(before, next)
                before = next
            end do
        end subroutine add_curve

        ! Trägt die Kante von a nach b ein: je Zeile, die sie durchläuft, in jeden berührten Bildpunkt die Änderung
        ! der Deckung. Was über oder unter dem Bild liegt, fällt weg.
        subroutine add_line(a, b)
            real(c_float), intent(in) :: a(2), b(2)

            real(c_float) :: upper(2), lower(2), way, slope, x, next_x, dy, d, x0, x1, x0_floor, within, share
            real(c_float) :: first_part, last_part, second_part, before_last, from_y, to_y
            integer :: row, row_start, x0_cell, x1_cell, cell

            if (a(2) == b(2)) return
            if (a(2) < b(2)) then
                way = 1.0_c_float
                upper = a
                lower = b
            else
                way = -1.0_c_float
                upper = b
                lower = a
            end if
            if (lower(2) <= 0.0_c_float .or. upper(2) >= real(height, c_float)) return
            slope = (lower(1) - upper(1)) / (lower(2) - upper(2))
            do row = floor(max(upper(2), 0.0_c_float)), ceiling(min(lower(2), real(height, c_float))) - 1
                row_start = row * width + 1
                from_y = max(real(row, c_float), upper(2))
                to_y = min(real(row + 1, c_float), lower(2))
                dy = to_y - from_y
                x = upper(1) + slope * (from_y - upper(2))
                next_x = upper(1) + slope * (to_y - upper(2))
                d = dy * way
                x0 = min(max(min(x, next_x), 0.0_c_float), real(width, c_float))
                x1 = min(max(x, next_x, 0.0_c_float), real(width, c_float))
                x0_floor = real(floor(x0), c_float)
                x0_cell = int(x0_floor)
                x1_cell = ceiling(x1)
                if (x1_cell <= x0_cell + 1) then
                    within = 0.5_c_float * (x0 + x1) - x0_floor
                    area(row_start + x0_cell) = area(row_start + x0_cell) + d - d * within
                    area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + d * within
                else
                    share = 1.0_c_float / (x1 - x0)
                    first_part = 0.5_c_float * share * (1.0_c_float - (x0 - x0_floor))**2
                    last_part = 0.5_c_float * share * (x1 - real(x1_cell, c_float) + 1.0_c_float)**2
                    area(row_start + x0_cell) = area(row_start + x0_cell) + d * first_part
                    if (x1_cell == x0_cell + 2) then
                        area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + &
                                                        d * (1.0_c_float - first_part - last_part)
                    else
                        second_part = share * (1.5_c_float - (x0 - x0_floor))
                        area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + d * (second_part - first_part)
                        do cell = x0_cell + 2, x1_cell - 2
                            area(row_start + cell) = area(row_start + cell) + d * share
                        end do
                        before_last = second_part + real(x1_cell - x0_cell - 3, c_float) * share
                        area(row_start + x1_cell - 1) = area(row_start + x1_cell - 1) + &
                                                        d * (1.0_c_float - before_last - last_part)
                    end if
                    area(row_start + x1_cell) = area(row_start + x1_cell) + d * last_part
                end if
            end do
        end subroutine add_line

    end subroutine rasterize_hinted

end module truetype_hint
