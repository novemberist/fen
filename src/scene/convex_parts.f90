! Raum aus konvexen Teilen: je Teil eine Menge von Ebenen, ein Punkt liegt im Raum, wenn er in einem Teil hinter allen
! Ebenen liegt. Gebaut aus den Dreiecken eines Netzes (je Teil des Modells ein Teilraum), gefragt für einen Punkt.
! Reine Rechnung ohne Grafik; Nutzer: Zonen in der Form eines Netzes (zones.f90).
!
! Ebenen je Teil kommen aus den Dreiecken (keine konvexe Hülle): je Dreieck eine Ebene in real64 aus den Eckpunkten
! in der Welt, nach außen gerichtet am Schwerpunkt der Eckpunkte des Teils (Umlauf und die zweite Fassung
! doppelseitiger Materialien zählen so nicht), gleiche Ebenen einmal; dazu der Hüllquader des Teils, damit auch ein
! offenes Netz einen begrenzten Raum ergibt. Liegt ein Eckpunkt des Teils vor einer seiner Ebenen, ist der Teil nicht
! konvex: Die Ebene entfällt (der Teil gilt als Raum hinter seinen stützenden Flächen, mindestens seine konvexe
! Hülle), und der Teil steht in concave. Teile ohne Rauminhalt fallen weg und stehen in flat.
!
! Duldung: 1e-6 der Ausdehnung des Teils, mindestens 32 Stellen float32 der Größe seiner Koordinaten (Ecken einer
! schrägen Fläche fern vom Ursprung liegen nur so genau in einer Ebene); knapp davor liegende Eckpunkte schieben die
! Ebene hinaus.
!
! Grenze: Der Rand zählt dazu (wie bei Quader und Kugel der Zonen): drin heißt n·p <= d für jede Ebene eines Teils,
! ohne Duldung. Ein Punkt auf der gemeinsamen Fläche zweier Teile liegt in beiden.
module convex_parts
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private

    public :: convex_set, build_convex_set, convex_contains, point_in_parts, shift_convex_set, forget_convex_set

    ! Höchstens so viele Teile und Ebenen (nach dem Zusammenlegen) je Raum; darüber entsteht keiner.
    integer, parameter, public :: MAX_CONVEX_PARTS = 1024, MAX_CONVEX_PLANES = 16384
    ! Bis zu so vielen Dreiecken je Teil sucht der Umriss die Diagonalen in einer Fläche; darüber zeigt er jede Kante.
    integer, parameter :: OUTLINE_SEARCH = 512
    ! Mehr Strecken zeigt der Umriss nicht (der Vorrat der Debug-Linien ist 65.536); darüber die Kanten der
    ! Hüllquader der Teile.
    integer, parameter, public :: MAX_OUTLINE = 16384

    type :: convex_set
        ! Je Ebene Normale (Länge 1, nach außen) und Abstand d: drin, wo n·p <= d. Die Ebenen eines Teils liegen
        ! hintereinander; part_last(k) ist die letzte des Teils k.
        real(real64), allocatable :: planes(:, :)
        integer, allocatable :: part_last(:)
        ! Je Teil sein Hüllquader (untere Ecke, obere Ecke), um die Duldung größer: Nur Teile, deren Quader den Punkt
        ! enthält, rechnen ihre Ebenen.
        real(real64), allocatable :: part_box(:, :)
        ! Hüllquader aller Teile, um eine kleine Duldung größer (schnelle Absage, nie enger als die Ebenen).
        real(real64) :: low(3) = 0.0_real64, high(3) = 0.0_real64
        ! Kanten zum Zeigen: je Strecke Anfang und Ende in der Welt (Kanten zwischen verschiedenen Ebenen).
        real(c_float), allocatable :: outline(:, :)
        ! Teile (Nummern des Netzes) ohne Rauminhalt und solche, die nicht konvex sind.
        integer, allocatable :: flat(:), concave(:)
    end type convex_set

contains

    ! Baut den Raum aus dem Netz: points(3, n) Eckpunkte im Raum des Modells, indices je drei Nummern ab 0,
    ! triangle_part je Dreieck die Nummer seines Teils (ab 1), matrix die Lage in der Welt. problem ist leer, wenn
    ! ein Raum entstand, sonst der Grund (dann ist set leer).
    subroutine build_convex_set(points, indices, triangle_part, matrix, set, problem)
        real(c_float), intent(in) :: points(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: triangle_part(:)
        real(c_float), intent(in) :: matrix(4, 4)
        type(convex_set), intent(out) :: set
        character(len=:), allocatable, intent(out) :: problem

        real(real64), allocatable :: planes(:, :), outline(:, :), corners(:, :, :), boxes(:, :)
        integer, allocatable :: part_last(:), members(:), flat(:), concave(:), raw_plane(:), order(:), starts(:)
        real(real64) :: world(3, 3), low(3), high(3), part_low(3), part_high(3), tolerance, reach
        integer :: triangles, parts, part, t, k, plane_count, part_count, line_count, flat_count, concave_count
        integer :: member_count, first, unused, b
        logical :: bent

        problem = ""
        triangles = size(indices) / 3
        if (triangles == 0 .or. size(triangle_part) < triangles) then
            problem = "das Netz hat keine Dreiecke"
            return
        end if
        if (any(indices(:3 * triangles) < 0) .or. any(indices(:3 * triangles) >= size(points, 2))) then
            problem = "das Netz nennt Eckpunkte, die es nicht hat"
            return
        end if
        parts = maxval(triangle_part(:triangles))
        if (parts > MAX_CONVEX_PARTS) then
            problem = "zu viele Teile (höchstens " // whole(MAX_CONVEX_PARTS) // ")"
            return
        end if
        ! Eckpunkte jedes Dreiecks in der Welt (real64).
        allocate (corners(3, 3, triangles))
        do t = 1, triangles
            do k = 1, 3
                world(:, k) = real(points(:, indices(3 * (t - 1) + k) + 1), real64)
                corners(:, k, t) = real(matrix(1:3, 1), real64) * world(1, k) + real(matrix(1:3, 2), real64) * world(2, k) &
                                   + real(matrix(1:3, 3), real64) * world(3, k) + real(matrix(1:3, 4), real64)
            end do
        end do
        allocate (planes(4, 16), part_last(16), boxes(6, 16), outline(6, 64), flat(0), concave(0), raw_plane(triangles))
        ! Dreiecke nach Teil geordnet (zählen, dann verteilen), damit jeder Teil seine findet, ohne alle anzusehen.
        allocate (starts(parts + 1), order(triangles))
        starts = 0
        do t = 1, triangles
            if (triangle_part(t) >= 1) starts(triangle_part(t) + 1) = starts(triangle_part(t) + 1) + 1
        end do
        do part = 1, parts
            starts(part + 1) = starts(part + 1) + starts(part)
        end do
        members = starts
        do t = 1, triangles
            if (triangle_part(t) < 1) cycle
            members(triangle_part(t)) = members(triangle_part(t)) + 1
            order(members(triangle_part(t))) = t
        end do
        plane_count = 0
        part_count = 0
        line_count = 0
        flat_count = 0
        concave_count = 0
        low = huge(1.0_real64)
        high = -huge(1.0_real64)
        do part = 1, parts
            member_count = starts(part + 1) - starts(part)
            if (member_count == 0) cycle
            associate (chosen => order(starts(part) + 1:starts(part + 1)))
            part_low = minval(minval(corners(:, :, chosen), dim=3), dim=2)
            part_high = maxval(maxval(corners(:, :, chosen), dim=3), dim=2)
            reach = maxval(part_high - part_low)
            ! Die Eckpunkte kommen in einfacher Genauigkeit: Fern vom Ursprung sind die Ecken einer schrägen Fläche
            ! nur bis auf einige Stellen der Größe ihrer Koordinaten in einer Ebene.
            tolerance = max(1.0e-6_real64 * max(reach, 1.0_real64), &
                            32.0_real64 * real(epsilon(1.0_c_float), real64) * maxval(abs(corners(:, :, chosen))))
            first = plane_count + 1
            call part_planes(chosen, bent)
            if (plane_count < first) then
                ! Kein Dreieck mit Fläche, die den Schwerpunkt vor sich hat: alles in einer Ebene.
                flat = [flat, part]
                flat_count = flat_count + 1
                cycle
            end if
            if (bent) then
                concave = [concave, part]
                concave_count = concave_count + 1
            end if
            ! Der Hüllquader des Teils schließt auch offene Netze.
            call add_plane(first, [1.0_real64, 0.0_real64, 0.0_real64], part_high(1), unused)
            call add_plane(first, [-1.0_real64, 0.0_real64, 0.0_real64], -part_low(1), unused)
            call add_plane(first, [0.0_real64, 1.0_real64, 0.0_real64], part_high(2), unused)
            call add_plane(first, [0.0_real64, -1.0_real64, 0.0_real64], -part_low(2), unused)
            call add_plane(first, [0.0_real64, 0.0_real64, 1.0_real64], part_high(3), unused)
            call add_plane(first, [0.0_real64, 0.0_real64, -1.0_real64], -part_low(3), unused)
            if (plane_count > MAX_CONVEX_PLANES) then
                problem = "zu viele Ebenen (höchstens " // whole(MAX_CONVEX_PLANES) // ")"
                return
            end if
            part_count = part_count + 1
            if (part_count > size(part_last)) then
                part_last = [part_last, part_last]
                boxes = reshape([boxes, boxes], [6, 2 * size(boxes, 2)])
            end if
            part_last(part_count) = plane_count
            boxes(:, part_count) = [part_low - tolerance, part_high + tolerance]
            call part_outline(chosen)
            low = min(low, part_low - tolerance)
            high = max(high, part_high + tolerance)
            end associate
        end do
        if (part_count == 0) then
            problem = "kein Teil hat Rauminhalt"
            return
        end if
        set%planes = planes(:, :plane_count)
        set%part_last = part_last(:part_count)
        set%part_box = boxes(:, :part_count)
        set%low = low
        set%high = high
        if (line_count > MAX_OUTLINE) then
            ! Zu viele Kanten zum Zeigen: die zwölf Kanten des Hüllquaders je Teil.
            line_count = 0
            do part = 1, part_count
                do b = 0, 11
                    if (line_count == size(outline, 2)) outline = reshape([outline, outline], [6, 2 * size(outline, 2)])
                    line_count = line_count + 1
                    outline(:, line_count) = box_edge(boxes(:, part), b)
                end do
            end do
        end if
        set%outline = real(outline(:, :line_count), c_float)
        set%flat = flat(:flat_count)
        set%concave = concave(:concave_count)

    contains

        ! Die Ebenen der Dreiecke eines Teils, nach außen gerichtet, ohne doppelte und ohne solche, vor denen ein
        ! Eckpunkt des Teils liegt (dann bent).
        subroutine part_planes(chosen, bent)
            integer, intent(in) :: chosen(:)
            logical, intent(out) :: bent

            real(real64) :: center(3), normal(3), length, offset, side, farthest
            integer :: i, j, kept, last

            bent = .false.
            center = sum(sum(corners(:, :, chosen), dim=3), dim=2) / real(3 * size(chosen), real64)
            raw_plane(chosen) = 0
            do i = 1, size(chosen)
                associate (a => corners(:, 1, chosen(i)), b => corners(:, 2, chosen(i)), c => corners(:, 3, chosen(i)))
                    normal = cross(b - a, c - a)
                    length = norm2(normal)
                    if (length <= 1.0e-12_real64 * max(reach, 1.0e-6_real64)**2) cycle
                    normal = normal / length
                    offset = dot_product(normal, a)
                end associate
                side = dot_product(normal, center) - offset
                if (side > 0.0_real64) then
                    normal = -normal
                    offset = -offset
                    side = -side
                end if
                ! Der Schwerpunkt liegt auf der Ebene: flach, oder ein Teil, der nicht konvex ist.
                if (-side <= tolerance) then
                    bent = .true.
                    cycle
                end if
                call add_plane(first, normal, offset, raw_plane(chosen(i)))
            end do
            ! Nur Teile mit Rauminhalt prüfen; ohne Ebenen ist der Teil flach (bent bedeutet dann nichts).
            if (plane_count < first) then
                bent = .false.
                return
            end if
            kept = first - 1
            last = plane_count
            do j = first, last
                farthest = -huge(1.0_real64)
                do i = 1, size(chosen)
                    farthest = max(farthest, maxval(planes(1, j) * corners(1, :, chosen(i)) + planes(2, j) &
                                                    * corners(2, :, chosen(i)) + planes(3, j) * corners(3, :, chosen(i))) &
                                             - planes(4, j))
                end do
                if (farthest > tolerance) then
                    bent = .true.
                    cycle
                end if
                kept = kept + 1
                planes(:, kept) = planes(:, j)
                ! Ein Eckpunkt, der wegen der Rundung knapp davor liegt, schiebt die Ebene bis zu sich hinaus.
                if (farthest > 0.0_real64) planes(4, kept) = planes(4, kept) + farthest
            end do
            plane_count = kept
        end subroutine part_planes

        ! Nimmt die Ebene in den Teil ab first auf, wenn er sie nicht schon hat; liefert ihre Stelle (für den Umriss
        ! zählt nur, ob zwei Dreiecke dieselbe haben, nicht die Stelle nach dem Aussortieren).
        subroutine add_plane(first, normal, offset, place)
            integer, intent(in) :: first
            real(real64), intent(in) :: normal(3), offset
            integer, intent(out) :: place

            do place = first, plane_count
                if (dot_product(planes(1:3, place), normal) >= 1.0_real64 - 1.0e-9_real64 &
                    .and. abs(planes(4, place) - offset) <= tolerance) return
            end do
            if (plane_count == size(planes, 2)) planes = reshape([planes, planes], [4, 2 * size(planes, 2)])
            plane_count = plane_count + 1
            planes(:, plane_count) = [normal, offset]
            place = plane_count
        end subroutine add_plane

        ! Kanten eines Teils zum Zeigen: jede Dreieckskante ohne Nachbarn auf derselben Ebene (also ohne die
        ! Diagonalen einer Fläche), jede Kante einmal. Eckpunkte vergleicht sie nach ihrem Ort in der Welt (glTF teilt
        ! Eckpunkte an harten Kanten).
        subroutine part_outline(chosen)
            integer, intent(in) :: chosen(:)

            integer :: i, j, e, f, start
            real(real64) :: a(3), b(3)
            logical :: inner, search

            search = size(chosen) <= OUTLINE_SEARCH
            start = line_count + 1
            do i = 1, size(chosen)
                do e = 1, 3
                    a = corners(:, e, chosen(i))
                    b = corners(:, modulo(e, 3) + 1, chosen(i))
                    inner = .false.
                    if (search .and. raw_plane(chosen(i)) > 0) then
                        do j = 1, size(chosen)
                            if (j == i .or. raw_plane(chosen(j)) /= raw_plane(chosen(i))) cycle
                            ! Die zweite Fassung desselben Dreiecks (doppelseitig) ist kein Nachbar.
                            if (same_triangle(corners(:, :, chosen(i)), corners(:, :, chosen(j)))) cycle
                            do f = 1, 3
                                if (same_edge(a, b, corners(:, f, chosen(j)), corners(:, modulo(f, 3) + 1, chosen(j)))) &
                                    inner = .true.
                            end do
                            if (inner) exit
                        end do
                    end if
                    if (inner) cycle
                    if (search) then
                        do j = start, line_count
                            if (same_edge(a, b, outline(1:3, j), outline(4:6, j))) inner = .true.
                        end do
                        if (inner) cycle
                    end if
                    if (line_count == size(outline, 2)) outline = reshape([outline, outline], [6, 2 * size(outline, 2)])
                    line_count = line_count + 1
                    outline(:, line_count) = [a, b]
                end do
            end do
        end subroutine part_outline

    end subroutine build_convex_set

    pure logical function same_edge(a, b, c, d)
        real(real64), intent(in) :: a(3), b(3), c(3), d(3)

        same_edge = (all(a == c) .and. all(b == d)) .or. (all(a == d) .and. all(b == c))
    end function same_edge

    pure logical function same_triangle(a, b)
        real(real64), intent(in) :: a(3, 3), b(3, 3)

        integer :: k

        same_triangle = .true.
        do k = 1, 3
            if (.not. (all(b(:, k) == a(:, 1)) .or. all(b(:, k) == a(:, 2)) .or. all(b(:, k) == a(:, 3)))) then
                same_triangle = .false.
                return
            end if
        end do
    end function same_triangle

    ! Rechenkern: ob der Punkt in einem der Teile liegt. Je Teil, dessen Hüllquader den Punkt enthält, eine Schleife
    ! über seine Ebenen (zusammenhängend: Normale und Abstand je Spalte): drin, wenn er vor keiner liegt. Der Rand
    ! zählt dazu.
    pure function point_in_parts(planes, part_last, part_box, point) result(inside)
        real(real64), intent(in), contiguous :: planes(:, :)
        integer, intent(in), contiguous :: part_last(:)
        real(real64), intent(in), contiguous :: part_box(:, :)
        real(real64), intent(in) :: point(3)
        logical :: inside

        integer :: part, first

        inside = .false.
        first = 1
        do part = 1, size(part_last)
            if (all(point >= part_box(1:3, part)) .and. all(point <= part_box(4:6, part))) then
                if (inside_planes(planes(:, first:part_last(part)), point)) then
                    inside = .true.
                    return
                end if
            end if
            first = part_last(part) + 1
        end do
    end function point_in_parts

    ! Ob der Punkt hinter allen Ebenen liegt (n·p <= d).
    pure function inside_planes(planes, point) result(inside)
        real(real64), intent(in) :: planes(:, :)
        real(real64), intent(in) :: point(3)
        logical :: inside

        logical :: beyond(size(planes, 2))
        integer :: k

        do concurrent (k = 1:size(planes, 2))
            beyond(k) = planes(1, k) * point(1) + planes(2, k) * point(2) + planes(3, k) * point(3) > planes(4, k)
        end do
        inside = .not. any(beyond)
    end function inside_planes

    ! Kante b (0 bis 11) des Quaders box (untere Ecke, obere Ecke) als Anfang und Ende.
    pure function box_edge(box, b) result(edge)
        real(real64), intent(in) :: box(6)
        integer, intent(in) :: b
        real(real64) :: edge(6)

        integer :: axis, corner, other(2)

        axis = b / 4 + 1
        corner = modulo(b, 4)
        other = pack([1, 2, 3], [1, 2, 3] /= axis)
        edge(1:3) = box(1:3)
        edge(other(1)) = merge(box(3 + other(1)), box(other(1)), btest(corner, 0))
        edge(other(2)) = merge(box(3 + other(2)), box(other(2)), btest(corner, 1))
        edge(4:6) = edge(1:3)
        edge(3 + axis) = box(3 + axis)
    end function box_edge

    ! Ob der Punkt im Raum liegt: erst der Hüllquader, dann die Teile.
    pure function convex_contains(set, point) result(inside)
        type(convex_set), intent(in) :: set
        real(c_float), intent(in) :: point(3)
        logical :: inside

        real(real64) :: at(3)

        inside = .false.
        if (.not. allocated(set%planes)) return
        at = real(point, real64)
        if (any(at < set%low) .or. any(at > set%high)) return
        inside = point_in_parts(set%planes, set%part_last, set%part_box, at)
    end function convex_contains

    ! Verschiebt den Raum um delta.
    pure subroutine shift_convex_set(set, delta)
        type(convex_set), intent(inout) :: set
        real(real64), intent(in) :: delta(3)

        integer :: k

        if (.not. allocated(set%planes)) return
        do concurrent (k = 1:size(set%planes, 2))
            set%planes(4, k) = set%planes(4, k) + (set%planes(1, k) * delta(1) + set%planes(2, k) * delta(2) &
                                                   + set%planes(3, k) * delta(3))
        end do
        set%low = set%low + delta
        set%high = set%high + delta
        do concurrent (k = 1:size(set%part_box, 2))
            set%part_box(1:3, k) = set%part_box(1:3, k) + delta
            set%part_box(4:6, k) = set%part_box(4:6, k) + delta
        end do
        do concurrent (k = 1:size(set%outline, 2))
            set%outline(1:3, k) = real(real(set%outline(1:3, k), real64) + delta, c_float)
            set%outline(4:6, k) = real(real(set%outline(4:6, k), real64) + delta, c_float)
        end do
    end subroutine shift_convex_set

    pure subroutine forget_convex_set(set)
        type(convex_set), intent(inout) :: set

        if (allocated(set%planes)) deallocate (set%planes)
        if (allocated(set%part_last)) deallocate (set%part_last)
        if (allocated(set%part_box)) deallocate (set%part_box)
        if (allocated(set%outline)) deallocate (set%outline)
        if (allocated(set%flat)) deallocate (set%flat)
        if (allocated(set%concave)) deallocate (set%concave)
        set%low = 0.0_real64
        set%high = 0.0_real64
    end subroutine forget_convex_set

    pure function cross(a, b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    pure function whole(number) result(text)
        integer, intent(in) :: number
        character(len=:), allocatable :: text

        character(len=12) :: buffer

        write (buffer, '(i0)') number
        text = trim(buffer)
    end function whole

end module convex_parts
