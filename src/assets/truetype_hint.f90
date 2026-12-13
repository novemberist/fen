! Leichtes Hinting kleiner Schriften: Waagerechte und senkrechte Kanten des Umrisses werden gesucht, Stämme
! paarweise auf ganze Bildpunkte gelegt (Breite gerundet, mindestens 1), Grundlinie sowie x-Höhe und Versalhöhe
! gerastet und alle übrigen Punkte zwischen diesen Ankern linear mitgeführt. Gerastert wird danach mit demselben
! Flächenverfahren wie truetype%render, nur auf dem ausgerichteten Umriss.
!
! Stämme sind zwei *benachbarte* Kanten (nach ihrer Lage), die zusammen Tinte einschließen; eine kurze Kante an einem
! Bogen kann so nicht die Gegenkante eines Stammes kapern. An einer Bezugshöhe rastet die äußere Kante des Stamms ein,
! die innere folgt mit der gerundeten Breite; beide unabhängig auf die Zone zu legen ließe dünne Striche verschwinden
! (der Bogen des f bei 10 Bildpunkten). Lücken, die breiter als ein halber Bildpunkt waren, behalten eine Bildspalte
! (der Zähler im Prozentzeichen).
!
! Die Bezugshöhen kommen aus der Schrift selbst (OS/2-Tabelle, sonst aus den Umrissen von x und H).
!
! Ohne ausdrückliche Wahl bleibt der einfache Rasterer (truetype%render) in Gebrauch; dieses Modul ändert kein
! bestehendes Bild. Es rechnet ohne Grafik und darf beim Laden oder auf Abruf laufen, nie je Bild.
module truetype_hint
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: truetype, only: font_file
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: hint_outline, hint_render, styled_render, height_zones

    ! So weit (in Bildpunkten) darf eine Folge von Geraden höchstens von einem Bogen abweichen.
    real(c_float), parameter :: HINT_FLATNESS = 0.05_c_float
    integer, parameter :: HINT_MAX_SEGMENTS = 24
    ! So viele Kanten einer Achse werden höchstens ausgerichtet; mehr ist bei Schriftzeichen nicht zu erwarten.
    integer, parameter :: HINT_MAX_EDGES = 256
    ! Ein Stamm ist höchstens ein Fünftel des Gevierts breit; so weit sucht das Verfahren nach seinem Gegenstück.
    real(c_float), parameter :: HINT_MAX_STEM = 0.2_c_float
    ! Kanten gelten als waagerecht oder senkrecht, wenn die Querbewegung höchstens 2 % der Längsbewegung ist, und nur
    ! ab einer Länge von 0,3 Bildpunkten.
    real(c_float), parameter :: HINT_STRAIGHT = 0.02_c_float, HINT_MIN_LENGTH = 0.3_c_float
    ! Kanten derselben Richtung innerhalb eines Viertelbildpunkts werden zusammengefasst.
    real(c_float), parameter :: HINT_SAME_EDGE = 0.25_c_float
    ! War die Lücke zwischen zwei Stämmen (eine Gegenkante, dann eine öffnende) mindestens so breit, bleibt eine
    ! Bildspalte frei; sonst können Stämme und Zähler aufeinanderrutschen und eine Öffnung verschwindet (Prozentzeichen
    ! bei 10 Bildpunkten).
    real(c_float), parameter :: HINT_MIN_COUNTER = 0.5_c_float
    ! Bezugshöhen rasten Kanten in ihrer Nähe mit ein: mindestens einen halben Bildpunkt weit, sonst 2,5 % des
    ! Gevierts in Bildpunkten.
    real(c_float), parameter :: HINT_MIN_REACH = 0.5_c_float, HINT_REACH = 0.025_c_float
    ! So viele Zeilenhöhen reicht das Bild eines Zeichens höchstens nach jeder Seite (wie truetype%render).
    real(c_float), parameter :: HINT_MAX_LINES = 8.0_c_float, HINT_MAX_REACH = 2048.0_c_float

    type :: hint_edge
        real(c_float) :: position = 0.0_c_float, length = 0.0_c_float
        integer :: side = 0
    end type hint_edge

contains

    ! Bezugshöhen der Schrift in ihren eigenen Einheiten: Grundlinie, x-Höhe, Versalhöhe. Zuerst aus der Tabelle
    ! OS/2; fehlt eine Angabe, aus der Oberkante der Zeichen x und H im Umriss. Fehlt auch die, bleibt die Höhe 0 und
    ! ihre Kante rastet nicht mit ein.
    subroutine height_zones(font, zones)
        type(font_file), intent(in) :: font
        real(c_float), intent(out) :: zones(3)

        zones = [0.0_c_float, 0.0_c_float, 0.0_c_float]
        if (font%x_height > 0) then
            zones(2) = real(font%x_height, c_float)
        else
            zones(2) = glyph_top(font, 120)
        end if
        if (font%cap_height > 0) then
            zones(3) = real(font%cap_height, c_float)
        else
            zones(3) = glyph_top(font, 72)
        end if
    end subroutine height_zones

    ! Oberkante des Zeichens code im Umriss, in Einheiten der Schrift; 0, wenn es das Zeichen nicht gibt.
    function glyph_top(font, code) result(top)
        type(font_file), intent(in) :: font
        integer, intent(in) :: code
        real(c_float) :: top

        real(c_float), allocatable :: points(:, :)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)
        integer :: glyph, i

        top = 0.0_c_float
        glyph = font%glyph_of(code)
        if (glyph <= 0) return
        call font%outline(glyph, points, on_curve, ends)
        if (size(points, 2) == 0) return
        ! Nur Punkte auf der Kurve: Leitpunkte von Bögen können über der wirklichen Oberkante liegen.
        do i = 1, size(points, 2)
            if (.not. on_curve(i)) cycle
            top = max(top, points(2, i))
        end do
    end function glyph_top

    ! Umriss des Zeichens glyph in Bildpunkten (y nach oben, Ursprung auf der Grundlinie), ausgerichtet. scale sind
    ! Bildpunkte je Einheit der Schrift.
    subroutine hint_outline(font, glyph, scale, points, on_curve, ends)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph
        real(c_float), intent(in) :: scale
        real(c_float), allocatable, intent(out) :: points(:, :)
        logical, allocatable, intent(out) :: on_curve(:)
        integer, allocatable, intent(out) :: ends(:)

        real(c_float) :: zones(3), reach, empty(0)
        integer :: i

        call font%outline(glyph, points, on_curve, ends)
        if (size(points, 2) == 0 .or. size(ends) == 0) return
        if (.not. (scale > 0.0_c_float) .or. .not. (abs(scale) <= huge(scale))) return
        points = points * scale
        ! Senkrechte Kanten bestimmen die Stämme; das Geviert begrenzt ihren Abstand.
        call fit_axis(points, ends, 1, HINT_MAX_STEM * real(font%units_per_em, c_float) * scale, empty, 0.0_c_float)
        ! Waagerechte Kanten rasten zusätzlich an Grundlinie, x-Höhe und Versalhöhe ein.
        call height_zones(font, zones)
        reach = max(HINT_MIN_REACH, HINT_REACH * real(font%units_per_em, c_float) * scale)
        call fit_axis(points, ends, 2, HINT_MAX_STEM * real(font%units_per_em, c_float) * scale, zones * scale, reach)
        do i = 1, size(points, 2)
            if (.not. finite(points(1, i)) .or. .not. finite(points(2, i))) then
                points = 0.0_c_float
                return
            end if
        end do
    end subroutine hint_outline

    ! Bild des Zeichens glyph wie truetype%render, aber mit ausgerichtetem Umriss. coverage (Spalte, Zeile, oberste
    ! Zeile zuerst), left und top in Bildpunkten ab der Schreibstelle wie dort. x_min und x_max nennen auf Wunsch die
    ! Ränder der Tinte im ausgerichteten Umriss in Bildpunkten; der Pixelsatz der Seite (font_size.f90) rundet damit
    ! den Abstand zum Nachbarn.
    subroutine hint_render(font, glyph, scale, coverage, left, top, x_min, x_max)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph
        real(c_float), intent(in) :: scale
        real(c_float), allocatable, intent(out) :: coverage(:, :)
        integer, intent(out) :: left, top
        real(c_float), intent(out), optional :: x_min, x_max

        real(c_float), allocatable :: points(:, :)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)

        left = 0
        top = 0
        if (present(x_min)) x_min = 0.0_c_float
        if (present(x_max)) x_max = 0.0_c_float
        call hint_outline(font, glyph, scale, points, on_curve, ends)
        if (size(points, 2) == 0 .or. size(ends) == 0 .or. size(on_curve) == 0) then
            allocate (coverage(0, 0))
            return
        end if
        if (present(x_min)) x_min = minval(points(1, :), dim=1)
        if (present(x_max)) x_max = maxval(points(1, :), dim=1)
        call rasterize_hinted(font, points, on_curve, ends, coverage, left, top)
    end subroutine hint_render

    ! Bild des Zeichens wie hint_render, aber wahlweise ohne Hinting und mit Stem-Darkening: Der Umriss wird um
    ! embolden Bildpunkte je Seite nach außen versetzt, bevor gerastert wird. Gehintet wird der ausgerichtete Umriss
    ! versetzt, damit Stämme und Grundlinie auf dem Raster bleiben. embolden 0 und hinted wahr ergeben dasselbe Bild
    ! wie hint_render, embolden 0 und hinted falsch dasselbe wie truetype%render.
    subroutine styled_render(font, glyph, scale, hinted, embolden, coverage, left, top, x_min, x_max)
        type(font_file), intent(in) :: font
        integer, intent(in) :: glyph
        real(c_float), intent(in) :: scale, embolden
        logical, intent(in) :: hinted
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
        if (hinted) then
            call hint_outline(font, glyph, scale, points, on_curve, ends)
        else
            call font%outline(glyph, points, on_curve, ends)
            if (size(points, 2) > 0) then
                if (.not. (scale > 0.0_c_float) .or. .not. (abs(scale) <= huge(scale))) then
                    allocate (coverage(0, 0))
                    return
                end if
                points = points * scale
            end if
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

    pure function finite(value) result(ok)
        real(c_float), intent(in) :: value
        logical :: ok

        ok = abs(value) <= huge(value)
    end function finite

    ! Richtet eine Achse aus (1 = x, 2 = y). Kanten liegen dort, wo zwei aufeinanderfolgende Umrisspunkte dieselbe
    ! Koordinate haben; die Laufrichtung sagt, auf welcher Seite die Farbe liegt. zones sind Bezugshöhen in
    ! Bildpunkten, reach ihr Einzugsbereich. Stämme werden zuerst paarweise ausgerichtet, dann rastet der Rest auf
    ! Bezugshöhen und ganze Bildpunkte ein.
    subroutine fit_axis(points, ends, axis, max_stem, zones, reach)
        real(c_float), intent(inout) :: points(:, :)
        integer, intent(in) :: ends(:), axis
        real(c_float), intent(in) :: max_stem, zones(:), reach

        integer, parameter :: ANCHOR_ROOM = HINT_MAX_EDGES + 2
        type(hint_edge) :: edges(HINT_MAX_EDGES)
        real(c_float) :: from(ANCHOR_ROOM), to(ANCHOR_ROOM), target(HINT_MAX_EDGES)
        real(c_float) :: a, b, delta, along, width, fitted, start, shift
        integer :: count, anchors, contour, first, last, i, j, k, other, group_first, group_last, needed
        integer :: zone_hit(HINT_MAX_EDGES)
        logical :: paired(HINT_MAX_EDGES)

        other = 3 - axis
        count = 0
        first = 1
        do contour = 1, size(ends)
            last = ends(contour)
            if (last > size(points, 2) .or. last < first) exit
            do i = first, last
                j = merge(first, i + 1, i == last)
                delta = points(axis, j) - points(axis, i)
                along = points(other, j) - points(other, i)
                if (abs(delta) <= HINT_STRAIGHT * abs(along) .and. abs(along) >= HINT_MIN_LENGTH) then
                    a = 0.5_c_float * (points(axis, i) + points(axis, j))
                    call add_edge(edges, count, a, abs(along), merge(1, -1, along > 0.0_c_float))
                end if
            end do
            first = last + 1
        end do
        if (axis == 2 .and. count == 0) return
        anchors = 0
        ! Für senkrechte Kanten beginnt die Farbe bei aufsteigendem Lauf (Umriss im Uhrzeigersinn, y nach oben),
        ! für waagerechte bei fallendem.
        if (axis == 2) edges(:count)%side = -edges(:count)%side
        call sort_edges(edges, count)

        paired = .false.
        zone_hit = 0
        ! Bezugshöhen merken: Überhänge runder Zeichen (o, n) landen auf derselben Pixelzeile wie flache Kanten.
        if (reach > 0.0_c_float) then
            do i = 1, count
                do k = 1, size(zones)
                    if (abs(edges(i)%position - zones(k)) <= reach) then
                        target(i) = real(nint(zones(k)), c_float)
                        zone_hit(i) = k
                        exit
                    end if
                end do
            end do
        end if
        ! Stämme: Nur benachbarte Kanten (nach ihrer Lage) bilden einen Stamm; zwischen zwei Kanten gleicher
        ! Laufrichtung beginnt die Tinte neu. Eine Suche nach der ersten Gegenkante innerhalb eines Fünftels Geviert
        ! ließe kurze Kanten an Bögen (Fuß von t und j) den Stamm kapern; dann rundeten beide Stammkanten auf dieselbe
        ! Bildspalte und der Stamm verschwände. Breite gerundet, mindestens 1.
        do i = 1, count - 1
            if (edges(i)%side /= 1) cycle
            if (edges(i + 1)%side /= -1) cycle
            width = edges(i + 1)%position - edges(i)%position
            if (width > max_stem) cycle
            fitted = max(1.0_c_float, real(nint(width), c_float))
            ! Bezugshöhe: Die äußere Kante des Stamms rastet ein, die innere folgt mit gerundeter Breite. Außen liegt
            ! an der Grundlinie (Zone 1) die untere Kante, an x- und Versalhöhe (Zonen 2, 3) die obere. Rastet nur die
            ! innere Kante ein, bleibt die Breite erhalten; beide auf dieselbe Zeile zu legen ließe den Strich
            ! verschwinden (so verlor das f bei 10 Bildpunkten seinen Bogen).
            if (zone_hit(i) == 1) then
                target(i) = real(nint(zones(1)), c_float)
                target(i + 1) = target(i) + fitted
            else if (zone_hit(i + 1) == 2 .or. zone_hit(i + 1) == 3) then
                target(i + 1) = real(nint(zones(zone_hit(i + 1))), c_float)
                target(i) = target(i + 1) - fitted
            else
                start = real(nint(edges(i)%position + 0.5_c_float * (width - fitted)), c_float)
                target(i) = start
                target(i + 1) = start + fitted
            end if
            paired(i) = .true.
            paired(i + 1) = .true.
        end do
        ! Kanten ohne Stamm rasten auf ganze Bildpunkte oder auf ihre Bezugshöhe ein.
        do i = 1, count
            if (.not. paired(i) .and. zone_hit(i) == 0) target(i) = real(nint(edges(i)%position), c_float)
        end do
        ! Mindestabstand der Lücken: Ein Stamm wandert als Ganzes, eine unpaarige Kante einzeln. So bleibt zwischen
        ! einer schließenden und der nächsten öffnenden Kante, was vorher breiter als ein halber Bildpunkt war, eine
        ! Bildspalte frei; sonst rutschen Stämme und Zähler aufeinander und eine Öffnung verschwindet.
        i = 1
        do while (i <= count)
            group_first = i
            group_last = i
            if (paired(i) .and. i < count) group_last = i + 1
            if (group_first > 1) then
                needed = 0
                if (edges(group_first)%side == 1 .and. edges(group_first - 1)%side == -1) then
                    if (edges(group_first)%position - edges(group_first - 1)%position >= HINT_MIN_COUNTER) needed = 1
                end if
                shift = target(group_first - 1) + real(needed, c_float) - target(group_first)
                if (shift > 0.0_c_float) target(group_first:group_last) = target(group_first:group_last) + shift
            end if
            i = group_last + 1
        end do
        ! Jeder äußere Tintenrand bekommt einen Anker (`add_outer_anchor`), damit der Pixelsatz der Seite einen
        ! ganzen Abstand messen kann: Liegt der Rand auf einer Kante, übernimmt er deren Ziel; sonst rastet er nach
        ! außen. Ein eigenes Ziel nach innen (nint) verdrängte den Anker der Stammkante (`order_anchors` verwirft bei
        ! doppelter Lage den zweiten), und die Interpolation drückte den Stamm auf null Breite („0“ läse sich wie „D“,
        ! „a“ wie „e“); außerdem nähme es zusammen mit den benachbarten Stämmen Tinte weg (Adwaita Sans „;“ und „`“,
        ! Adwaita Mono „,“, „S“ und „*“). Waagerecht bleibt der Überstand runder Zeichen über Grundlinie und x-Höhe
        ! erhalten (keine Rastung der äußeren Ränder).
        if (axis == 1) then
            call add_outer_anchor(edges, count, target, from, to, anchors, minval(points(axis, :), dim=1), -1)
            call add_outer_anchor(edges, count, target, from, to, anchors, maxval(points(axis, :), dim=1), 1)
        end if
        do i = 1, count
            call add_anchor(from, to, anchors, edges(i)%position, target(i))
        end do
        call order_anchors(from, to, anchors)
        do i = 1, size(points, 2)
            b = points(axis, i)
            points(axis, i) = interpolate(from, to, anchors, b)
        end do
    end subroutine fit_axis

    ! Gleiche Kanten (innerhalb eines Viertelbildpunkts, gleiche Seite) werden zusammengefasst.
    subroutine add_edge(edges, count, position, length, side)
        type(hint_edge), intent(inout) :: edges(:)
        integer, intent(inout) :: count
        real(c_float), intent(in) :: position, length
        integer, intent(in) :: side

        integer :: i

        do i = 1, count
            if (edges(i)%side == side .and. abs(edges(i)%position - position) < HINT_SAME_EDGE) then
                edges(i)%length = edges(i)%length + length
                return
            end if
        end do
        if (count >= size(edges)) then
            call limit_miss("Hinting-Kanten je Achse", 1, HINT_MAX_EDGES)
            return
        end if
        count = count + 1
        edges(count) = hint_edge(position, length, side)
    end subroutine add_edge

    subroutine sort_edges(edges, count)
        type(hint_edge), intent(inout) :: edges(:)
        integer, intent(in) :: count

        type(hint_edge) :: item
        integer :: i, j

        do i = 2, count
            item = edges(i)
            j = i - 1
            do while (j >= 1)
                if (edges(j)%position <= item%position) exit
                edges(j + 1) = edges(j)
                j = j - 1
            end do
            edges(j + 1) = item
        end do
    end subroutine sort_edges

    subroutine add_anchor(from, to, anchors, original, fitted)
        real(c_float), intent(inout) :: from(:), to(:)
        integer, intent(inout) :: anchors
        real(c_float), intent(in) :: original, fitted

        if (anchors >= size(from)) return
        anchors = anchors + 1
        from(anchors) = original
        to(anchors) = fitted
    end subroutine add_anchor

    ! Äußerer Tintenrand als Anker: Liegt auf ihm eine Kante, übernimmt er deren Ziel. Sonst rastet er **nach außen**
    ! (links ab, rechts auf), damit der Rand ganz wird und der Pixelsatz der Seite (font_size.f90) einen ganzen
    ! Abstand messen kann. Ein eigenes Ziel nach innen (nint) verdrängte zusammen mit den benachbarten Stämmen Tinte
    ! (Adwaita Sans „;“ und „`“, Adwaita Mono „,“, „S“ und „*“).
    subroutine add_outer_anchor(edges, count, target, from, to, anchors, position, toward)
        type(hint_edge), intent(in) :: edges(:)
        integer, intent(in) :: count
        real(c_float), intent(in) :: target(:), position
        real(c_float), intent(inout) :: from(:), to(:)
        integer, intent(inout) :: anchors
        integer, intent(in) :: toward

        integer :: i
        real(c_float) :: fitted

        do i = 1, count
            if (abs(edges(i)%position - position) <= HINT_SAME_EDGE) then
                call add_anchor(from, to, anchors, position, target(i))
                return
            end if
        end do
        if (toward < 0) then
            fitted = real(floor(position), c_float)
        else
            fitted = real(ceiling(position), c_float)
        end if
        call add_anchor(from, to, anchors, position, fitted)
    end subroutine add_outer_anchor

    ! Anker nach Ausgangslage sortieren; Anker, deren Ziel die Reihenfolge umkehren würde, entfallen.
    subroutine order_anchors(from, to, anchors)
        real(c_float), intent(inout) :: from(:), to(:)
        integer, intent(inout) :: anchors

        real(c_float) :: a, b
        integer :: i, j, kept

        do i = 2, anchors
            a = from(i)
            b = to(i)
            j = i - 1
            do while (j >= 1)
                if (from(j) <= a) exit
                from(j + 1) = from(j)
                to(j + 1) = to(j)
                j = j - 1
            end do
            from(j + 1) = a
            to(j + 1) = b
        end do
        kept = 0
        do i = 1, anchors
            if (kept > 0) then
                if (to(i) < to(kept) .or. (from(i) - from(kept) < 1.0e-4_c_float)) cycle
            end if
            kept = kept + 1
            from(kept) = from(i)
            to(kept) = to(i)
        end do
        anchors = kept
    end subroutine order_anchors

    pure function interpolate(from, to, anchors, value) result(fitted)
        real(c_float), intent(in) :: from(:), to(:), value
        integer, intent(in) :: anchors
        real(c_float) :: fitted

        integer :: i

        fitted = value
        if (anchors == 0) return
        if (value <= from(1)) then
            fitted = value + to(1) - from(1)
            return
        end if
        if (value >= from(anchors)) then
            fitted = value + to(anchors) - from(anchors)
            return
        end if
        do i = 1, anchors - 1
            if (value <= from(i + 1)) then
                fitted = to(i) + (to(i + 1) - to(i)) * (value - from(i)) / (from(i + 1) - from(i))
                return
            end if
        end do
    end function interpolate

    ! Flächendeckung je Bildpunkt auf dem ausgerichteten Umriss; Punkte in Bildpunkten, y nach oben, Ursprung auf der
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
