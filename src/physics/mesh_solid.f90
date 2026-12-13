! Belegter Raum geschlossener Netzkörper: ob ein Dreiecksnetz geschlossen ist und ob ein Punkt hinter seinen Flächen
! liegt. Gebraucht von den Volumenabfragen für Netzkörper mit dem Kennzeichen solid (bodies_queries.f90); ohne Zustand,
! rein lesend, Rechnung in real64.
!
! Regel: Belegt ist, was hinter den Flächen liegt (gegen die Normalen; Normalen zeigen ins Freie, wie bei BSP-Levels).
! Gerechnet über die Windungszahl w(p) (innen einer nach außen gerichteten Hülle +1, außerhalb 0, innerhalb einer nach
! innen gerichteten -1) plus den Wert im Unendlichen (0; 1 für ein umgekehrtes Netz, dessen Gesamtvolumen negativ ist:
! eine Hülle um Luft wie ein BSP-Level, außen ist fest). Belegt, wenn die Summe positiv ist: zwei sich überlappende
! Körper (2) sind belegt, eine Hülle mit nach innen gerichteter Innenhülle hat einen freien Hohlraum (1 - 1), zwei
! überlappende Räume eines Levels bleiben frei (-2 + 1).
!
! Geschlossen heißt: Nach dem Verschweißen gleicher Eckorte (bitgleich) wird jede Kante gleich oft in beiden Richtungen
! durchlaufen (einheitlich ausgerichtet). T-Verbindungen (eine Ecke auf der Kante eines Nachbarn) sind offen. w(p)
! zählt die Durchgänge eines Strahls mit Vorzeichen (sign(d·n)) entlang fester Richtungen über den Dreiecksbaum;
! streift der Strahl ein Dreieck an Kante oder Ecke oder liegt er in dessen Ebene, entscheidet die nächste Richtung.
! Streifen alle, entscheidet die Summe der Raumwinkel über alle Dreiecke.
module mesh_solid
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: collision_mesh, only: triangle_mesh
    implicit none
    private
    public :: open_edge_count, point_in_mesh, mesh_inverted, mesh_volume

    integer, parameter :: STACK_DEPTH = 64
    ! Feste Strahlrichtungen (vor dem Gebrauch auf Länge 1 gebracht): keine liegt auf einer Achse oder Diagonale, damit
    ! achsenparallele Kanten und Rasterecken von Levelnetzen nicht gestreift werden.
    real(real64), parameter :: DIRECTIONS(3, 3) = reshape([ &
        0.3141592653589793_real64, 0.8628738612783287_real64, 0.3963241598122245_real64, &
        -0.7253743710122876_real64, 0.2236067977499790_real64, 0.6513878188659973_real64, &
        0.5772156649015329_real64, -0.4142135623730950_real64, 0.7034648345913732_real64], [3, 3])
    ! Schwerpunktkoordinaten näher als dies an 0 oder 1 gelten als Kante oder Ecke (Strahl streift).
    real(real64), parameter :: EDGE_TOLERANCE = 1.0e-7_real64
    ! Strahl parallel zur Ebene, wenn |det| unter diesem Anteil von |e1|·|e2| liegt.
    real(real64), parameter :: PARALLEL_TOLERANCE = 1.0e-10_real64
    real(real64), parameter :: PI = 3.14159265358979323846_real64
    ! Ergebnis je Dreieck: kein Durchgang, Durchgang heraus (+1) oder hinein (-1), streift.
    integer, parameter :: MISS = 0, OUTWARD = 1, INWARD = -1, GRAZING = 2
contains

    ! Zahl der Kanten, die nicht gleich oft in beiden Richtungen durchlaufen werden (0: geschlossen und einheitlich
    ! ausgerichtet). Läuft beim Setzen des Kennzeichens, nicht je Abfrage; legt dafür Hilfsfelder in Netzgröße an.
    pure function open_edge_count(mesh) result(open)
        type(triangle_mesh), intent(in) :: mesh
        integer :: open
        integer :: n, corners, i, k, t, a, b, balance, edge_count
        integer, allocatable :: order(:), id(:), helper(:)
        integer(int64), allocatable :: edges(:), spare(:)
        real(c_float), allocatable :: points(:, :)

        open = 0
        n = mesh%triangle_count()
        if (n == 0) return
        corners = 3 * n
        allocate (points(3, corners), order(corners), id(corners), helper(corners))
        points = reshape(mesh%corner(:, :, 1:n), [3, corners])
        order = [(i, i = 1, corners)]
        call sort_points(order, helper, points)
        ! Gleiche Orte bekommen dieselbe Nummer (verschweißt; +0 und -0 gelten als gleich).
        k = 0
        do i = 1, corners
            if (i == 1) then
                k = 1
            else if (any(points(:, order(i)) /= points(:, order(i - 1)))) then
                k = k + 1
            end if
            id(order(i)) = k
        end do
        allocate (edges(corners), spare(corners))
        edge_count = 0
        ! Kanten ohne Richtung als ein Schlüssel; eine zu einem Punkt verschweißte Kante trennt nichts und entfällt.
        do t = 1, n
            do k = 0, 2
                a = id(3 * t - 2 + k)
                b = id(3 * t - 2 + mod(k + 1, 3))
                if (a == b) cycle
                edge_count = edge_count + 1
                ! Schlüssel der Kante ohne Richtung mal 2, plus 1 für die Richtung von der kleineren Nummer weg.
                edges(edge_count) = 2_int64 * (int(min(a, b), int64) * (int(corners, int64) + 1_int64) &
                                    + int(max(a, b), int64)) + merge(1_int64, 0_int64, a < b)
            end do
        end do
        call sort_keys(edges(:edge_count), spare(:edge_count))
        if (edge_count == 0) return
        balance = direction_of(edges(1))
        do i = 2, edge_count + 1
            if (i <= edge_count) then
                if (edges(i) / 2_int64 == edges(i - 1) / 2_int64) then
                    balance = balance + direction_of(edges(i))
                    cycle
                end if
            end if
            if (balance /= 0) open = open + 1
            if (i <= edge_count) balance = direction_of(edges(i))
        end do
    end function open_edge_count

    pure integer function direction_of(key)
        integer(int64), intent(in) :: key
        direction_of = merge(1, -1, mod(key, 2_int64) == 1_int64)
    end function direction_of

    ! Orientiertes Volumen (um die Mitte des Wurzelquaders gerechnet, damit große Koordinaten nicht auslöschen) und
    ! größte Kantenlänge des Wurzelquaders. Ein geschlossenes Netz mit |Volumen| nahe null (doppelseitige Fläche) trennt
    ! nichts; der Aufrufer lehnt es ab.
    pure subroutine mesh_volume(mesh, volume, extent)
        type(triangle_mesh), intent(in) :: mesh
        real(real64), intent(out) :: volume, extent
        real(real64) :: middle(3)
        integer :: tri
        volume = 0.0_real64
        extent = 0.0_real64
        if (mesh%triangle_count() == 0 .or. mesh%node_total == 0) return
        middle = 0.5_real64 * (real(mesh%node_low(:, 1), real64) + real(mesh%node_high(:, 1), real64))
        extent = maxval(real(mesh%node_high(:, 1), real64) - real(mesh%node_low(:, 1), real64))
        do tri = 1, mesh%triangle_count()
            volume = volume + dot_product(real(mesh%corner(:, 1, tri), real64) - middle, &
                                          cross(real(mesh%corner(:, 2, tri), real64) - middle, &
                                                real(mesh%corner(:, 3, tri), real64) - middle))
        end do
        volume = volume / 6.0_real64
    end subroutine mesh_volume

    ! Ob das Netz umgekehrt ist (Wert im Unendlichen 1: Hülle um Luft, außen fest). Entscheidet die Ausrichtung der
    ! äußersten Flächen: Für die sechs Dreiecke mit größtem und kleinstem Schwerpunkt je Achse ein Strahl von außerhalb
    ! des Wurzelquaders (entlang der Achse, leicht geneigt) auf ihren Schwerpunkt; die nächste Fläche auf ihm ist eine
    ! äußerste. Zeigt eine davon vom Strahlursprung weg (Normale nach innen), ist das Netz umgekehrt: So bleibt eine
    ! Levelhülle umgekehrt, auch wenn ein größeres, nach außen gerichtetes Teil im selben Netz liegt. Streift ein Strahl
    ! (Kante, Ecke, Ebene, Gleichstand), zählt er nicht; ohne einen sauberen Strahl gilt das Vorzeichen des Volumens.
    ! Einmal beim Setzen, linear in der Zahl der Dreiecke je Strahl.
    pure logical function mesh_inverted(mesh)
        type(triangle_mesh), intent(in) :: mesh
        real(real64) :: centroid(3), axis(3), origin(3), d(3), reach, best, volume, extent, value
        integer :: n, tri, k, side, pick, nearest
        logical :: clean, any_clean

        mesh_inverted = .false.
        n = mesh%triangle_count()
        if (n == 0 .or. mesh%node_total == 0) return
        reach = 2.0_real64 * norm2(real(mesh%node_high(:, 1), real64) - real(mesh%node_low(:, 1), real64)) + 1.0_real64
        any_clean = .false.
        do k = 1, 3
            do side = -1, 1, 2
                ! Äußerstes Dreieck nach Schwerpunkt; Gleichstand: kleinere Nummer.
                pick = 1
                best = side * centroid_of(1, k)
                do tri = 2, n
                    value = side * centroid_of(tri, k)
                    if (value > best) then
                        best = value
                        pick = tri
                    end if
                end do
                centroid = (real(mesh%corner(:, 1, pick), real64) + real(mesh%corner(:, 2, pick), real64) &
                            + real(mesh%corner(:, 3, pick), real64)) / 3.0_real64
                axis = 0.0_real64
                axis(k) = real(side, real64)
                axis = axis + 0.05_real64 * DIRECTIONS(:, 1) / norm2(DIRECTIONS(:, 1))
                axis = axis / norm2(axis)
                origin = centroid + reach * axis
                d = -axis
                call nearest_face(origin, d, nearest, clean)
                if (.not. clean) cycle
                any_clean = .true.
                if (nearest == OUTWARD) then
                    mesh_inverted = .true.
                    return
                end if
            end do
        end do
        if (any_clean) return
        call mesh_volume(mesh, volume, extent)
        mesh_inverted = volume < 0.0_real64
    contains
        pure real(real64) function centroid_of(index, coordinate)
            integer, intent(in) :: index, coordinate
            centroid_of = (real(mesh%corner(coordinate, 1, index), real64) + real(mesh%corner(coordinate, 2, index), &
                           real64) + real(mesh%corner(coordinate, 3, index), real64)) / 3.0_real64
        end function centroid_of

        ! Nächster Durchgang auf dem Strahl (OUTWARD oder INWARD); clean_ray falsch, wenn ein streifendes Dreieck vor
        ! oder bei ihm liegt oder ein anderer Durchgang bis auf die Duldung gleich nah ist.
        pure subroutine nearest_face(from, toward, found, clean_ray)
            real(real64), intent(in) :: from(3), toward(3)
            integer, intent(out) :: found
            logical, intent(out) :: clean_ray
            real(real64) :: closest, second, grazing, tie, at
            integer :: j, kind
            found = MISS
            closest = huge(1.0_real64)
            second = huge(1.0_real64)
            grazing = huge(1.0_real64)
            tie = EDGE_TOLERANCE * reach
            do j = 1, n
                call classify(mesh, j, from, toward, kind, at)
                if (kind == MISS) cycle
                if (kind == GRAZING) then
                    grazing = min(grazing, at)
                else if (at < closest) then
                    second = closest
                    closest = at
                    found = kind
                else
                    second = min(second, at)
                end if
            end do
            clean_ray = found /= MISS
            if (clean_ray) clean_ray = grazing > closest + tie .and. second > closest + tie
        end subroutine nearest_face
    end function mesh_inverted

    ! Ob der Punkt p belegt ist: Windungszahl plus Wert im Unendlichen (inverted) positiv. Außerhalb des Quaders um das
    ! Netz ist die Windungszahl 0. Ein Punkt auf der Fläche ist unbestimmt; die Abfrage hat ihn vorher als
    ! Flächenberührung gefunden.
    pure function point_in_mesh(mesh, p, inverted) result(inside)
        type(triangle_mesh), intent(in) :: mesh
        real(real64), intent(in) :: p(3)
        logical, intent(in) :: inverted
        logical :: inside
        integer :: k, crossings, base
        logical :: clean
        real(real64) :: direction(3)

        base = merge(1, 0, inverted)
        inside = base > 0
        if (mesh%triangle_count() == 0) return
        if (mesh%node_total > 0) then
            if (any(p < real(mesh%node_low(:, 1), real64)) .or. any(p > real(mesh%node_high(:, 1), real64))) return
        end if
        do k = 1, size(DIRECTIONS, 2)
            direction = DIRECTIONS(:, k) / norm2(DIRECTIONS(:, k))
            call count_crossings(mesh, p, direction, crossings, clean)
            if (clean) then
                inside = crossings + base > 0
                return
            end if
        end do
        inside = nint(winding_number(mesh, p)) + base > 0
    end function point_in_mesh

    ! Durchgänge des Strahls p + t·d (t > 0) durch die Dreiecke mit Vorzeichen (+1 heraus durch eine Fläche, deren Normale
    ! mit d zeigt, -1 hinein): die Windungszahl um p. clean falsch, sobald einer streift. Über den Baum des
    ! Netzes; läuft dessen Stapel über (nicht bei Bäumen der Engine, Tiefe höchstens 60), zählt die lineare Schleife.
    pure subroutine count_crossings(mesh, p, d, crossings, clean)
        type(triangle_mesh), intent(in) :: mesh
        real(real64), intent(in) :: p(3), d(3)
        integer, intent(out) :: crossings
        logical, intent(out) :: clean
        integer :: stack(STACK_DEPTH), top, node, i, tri, state
        real(real64) :: hit
        logical :: overflow

        crossings = 0
        clean = .true.
        overflow = .false.
        if (mesh%node_total > 0) then
            top = 1
            stack(1) = 1
            do while (top > 0)
                node = stack(top)
                top = top - 1
                if (.not. ray_meets_node(p, d, mesh%node_low(:, node), mesh%node_high(:, node))) cycle
                if (mesh%node_left(node) /= 0) then
                    if (top + 2 > STACK_DEPTH) then
                        overflow = .true.
                        exit
                    end if
                    stack(top + 1) = mesh%node_left(node)
                    stack(top + 2) = mesh%node_right(node)
                    top = top + 2
                    cycle
                end if
                do i = mesh%node_first(node), mesh%node_first(node) + mesh%node_count(node) - 1
                    tri = mesh%order(i)
                    call classify(mesh, tri, p, d, state, hit)
                    if (state == GRAZING) then
                        clean = .false.
                        return
                    end if
                    if (state /= MISS) crossings = crossings + state
                end do
            end do
            if (.not. overflow) return
        end if
        crossings = 0
        do tri = 1, mesh%triangle_count()
            call classify(mesh, tri, p, d, state, hit)
            if (state == GRAZING) then
                clean = .false.
                return
            end if
            if (state /= MISS) crossings = crossings + state
        end do
    end subroutine count_crossings

    ! Ob der Strahl den Quader eines Knotens erreichen kann; großzügig um eine kleine Duldung erweitert, damit ein
    ! Dreieck am Rand des Quaders nie fehlt (mehr Kandidaten kosten nur Zeit).
    pure logical function ray_meets_node(p, d, low4, high4)
        real(real64), intent(in) :: p(3), d(3)
        real(c_float), intent(in) :: low4(3), high4(3)
        real(real64) :: low(3), high(3), pad, t1, t2, near, far
        integer :: axis

        low = real(low4, real64); high = real(high4, real64)
        pad = 1.0e-6_real64 * (1.0_real64 + maxval(abs([low, high, p])))
        low = low - pad; high = high + pad
        near = 0.0_real64
        far = huge(1.0_real64)
        ray_meets_node = .false.
        do axis = 1, 3
            if (d(axis) == 0.0_real64) then
                if (p(axis) < low(axis) .or. p(axis) > high(axis)) return
                cycle
            end if
            t1 = (low(axis) - p(axis)) / d(axis)
            t2 = (high(axis) - p(axis)) / d(axis)
            near = max(near, min(t1, t2))
            far = min(far, max(t1, t2))
            if (near > far) return
        end do
        ray_meets_node = .true.
    end function ray_meets_node

    ! Strahl gegen ein Dreieck (Möller–Trumbore in real64): MISS, OUTWARD/INWARD (Vorzeichen von d·n, n = e1 × e2) oder
    ! GRAZING (Kante, Ecke, Ebene, Ursprung auf der Fläche).
    pure subroutine classify(mesh, tri, p, d, state, t)
        type(triangle_mesh), intent(in) :: mesh
        integer, intent(in) :: tri
        real(real64), intent(in) :: p(3), d(3)
        integer, intent(out) :: state
        ! Strahlparameter des Durchgangs; bei MISS groß, bei GRAZING 0 (gilt als vorn).
        real(real64), intent(out) :: t
        real(real64) :: v0(3), e1(3), e2(3), h(3), s(3), q(3), normal(3), det, size12, u, v, reach, plane

        state = MISS
        t = huge(1.0_real64)
        v0 = real(mesh%corner(:, 1, tri), real64)
        e1 = real(mesh%corner(:, 2, tri), real64) - v0
        e2 = real(mesh%corner(:, 3, tri), real64) - v0
        size12 = norm2(e1) * norm2(e2)
        if (size12 <= 0.0_real64) return
        reach = max(norm2(e1), norm2(e2))
        h = cross(d, e2)
        det = dot_product(e1, h)
        if (abs(det) <= PARALLEL_TOLERANCE * size12) then
            ! Strahl parallel zur Ebene: streift nur, wenn er in ihr liegt.
            normal = cross(e1, e2)
            if (norm2(normal) <= 0.0_real64) return
            plane = dot_product(p - v0, normal) / norm2(normal)
            if (abs(plane) <= EDGE_TOLERANCE * reach) then
                state = GRAZING
                t = 0.0_real64
            end if
            return
        end if
        s = p - v0
        u = dot_product(s, h) / det
        if (u < -EDGE_TOLERANCE .or. u > 1.0_real64 + EDGE_TOLERANCE) return
        q = cross(s, e1)
        v = dot_product(d, q) / det
        if (v < -EDGE_TOLERANCE .or. u + v > 1.0_real64 + EDGE_TOLERANCE) return
        t = dot_product(e2, q) / det
        if (t < -EDGE_TOLERANCE * reach) then
            t = huge(1.0_real64)
            return
        end if
        if (t <= EDGE_TOLERANCE * reach) then
            state = GRAZING
            return
        end if
        if (u < EDGE_TOLERANCE .or. v < EDGE_TOLERANCE .or. u + v > 1.0_real64 - EDGE_TOLERANCE) then
            state = GRAZING
            return
        end if
        ! det = d · (e2 × e1) = -d · n: positiv heißt hinein.
        state = merge(INWARD, OUTWARD, det > 0.0_real64)
    end subroutine classify

    ! Windungszahl des Netzes um p: Summe der Raumwinkel der Dreiecke (Van Oosterom und Strackee) durch 4π; in einer
    ! nach außen gerichteten Hülle +1, außen 0. Nur der Rückfall, wenn jede feste Richtung streift.
    pure real(real64) function winding_number(mesh, p)
        type(triangle_mesh), intent(in) :: mesh
        real(real64), intent(in) :: p(3)
        real(real64) :: a(3), b(3), c(3), la, lb, lc, numerator, denominator, total
        integer :: tri

        total = 0.0_real64
        do tri = 1, mesh%triangle_count()
            a = real(mesh%corner(:, 1, tri), real64) - p
            b = real(mesh%corner(:, 2, tri), real64) - p
            c = real(mesh%corner(:, 3, tri), real64) - p
            la = norm2(a); lb = norm2(b); lc = norm2(c)
            numerator = dot_product(a, cross(b, c))
            denominator = la * lb * lc + dot_product(a, b) * lc + dot_product(b, c) * la + dot_product(c, a) * lb
            total = total + 2.0_real64 * atan2(numerator, denominator)
        end do
        winding_number = total / (4.0_real64 * PI)
    end function winding_number

    pure function cross(x, y) result(z)
        real(real64), intent(in) :: x(3), y(3)
        real(real64) :: z(3)
        z = [x(2) * y(3) - x(3) * y(2), x(3) * y(1) - x(1) * y(3), x(1) * y(2) - x(2) * y(1)]
    end function cross

    ! Ordnet die Nummern in order nach den Orten points(:, Nummer), lexikographisch x, y, z (stabile Verschmelzung von
    ! unten, helper gleich groß wie order).
    pure subroutine sort_points(order, helper, points)
        integer, intent(inout) :: order(:), helper(:)
        real(c_float), intent(in) :: points(:, :)
        integer :: width, low, middle, high, i, j, k, n

        n = size(order)
        width = 1
        do while (width < n)
            low = 1
            do while (low <= n)
                middle = min(low + width - 1, n)
                high = min(low + 2 * width - 1, n)
                i = low; j = middle + 1; k = low
                do while (k <= high)
                    if (j > high) then
                        helper(k) = order(i); i = i + 1
                    else if (i > middle) then
                        helper(k) = order(j); j = j + 1
                    else if (point_less(points(:, order(j)), points(:, order(i)))) then
                        helper(k) = order(j); j = j + 1
                    else
                        helper(k) = order(i); i = i + 1
                    end if
                    k = k + 1
                end do
                low = low + 2 * width
            end do
            order = helper
            width = 2 * width
        end do
    end subroutine sort_points

    pure logical function point_less(x, y)
        real(c_float), intent(in) :: x(3), y(3)
        point_less = .false.
        if (x(1) /= y(1)) then
            point_less = x(1) < y(1)
        else if (x(2) /= y(2)) then
            point_less = x(2) < y(2)
        else
            point_less = x(3) < y(3)
        end if
    end function point_less

    ! Ordnet Schlüssel aufsteigend (Verschmelzung von unten, spare gleich groß).
    pure subroutine sort_keys(keys, spare)
        integer(int64), intent(inout) :: keys(:), spare(:)
        integer :: width, low, middle, high, i, j, k, n

        n = size(keys)
        width = 1
        do while (width < n)
            low = 1
            do while (low <= n)
                middle = min(low + width - 1, n)
                high = min(low + 2 * width - 1, n)
                i = low; j = middle + 1; k = low
                do while (k <= high)
                    if (j > high) then
                        spare(k) = keys(i); i = i + 1
                    else if (i > middle) then
                        spare(k) = keys(j); j = j + 1
                    else if (keys(j) < keys(i)) then
                        spare(k) = keys(j); j = j + 1
                    else
                        spare(k) = keys(i); i = i + 1
                    end if
                    k = k + 1
                end do
                low = low + 2 * width
            end do
            keys = spare
            width = 2 * width
        end do
    end subroutine sort_keys
end module mesh_solid
