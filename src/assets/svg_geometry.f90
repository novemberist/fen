! Geometrie aus dem gelesenen Dokument: Kurven in Strecken abflachen (nach der Auflösung, in der gezeichnet wird)
! und die Matrix, die das Dokument (viewBox, preserveAspectRatio) in eine Zeichenfläche legt. Das ist die Grundlage
! für jeden Rasterer; Füllen und Striche gehören nicht hierher. Die Punkttests gehören zur Prüfreferenz
! svg_reference.
module svg_geometry
    use :: svg_types
    implicit none
    private

    public :: svg_polyline, svg_flatten, svg_viewport_matrix
    public :: SVG_MAX_CONTOURS, SVG_MAX_FLAT_POINTS

    integer, parameter :: wp = SVG_REAL
    ! Teilpfade je Form und abgeflachte Punkte je Form.
    integer, parameter :: SVG_MAX_CONTOURS = 512, SVG_MAX_FLAT_POINTS = 65536
    ! Tiefste Halbierung einer Kurve; darunter meldet das Abflachen einen Fehler.
    integer, parameter :: MAX_SUBDIVISION = 18

    ! Eine Form als Streckenzüge: p(:, first(k):last(k)) ist der Teilpfad k, closed(k) sagt, ob er geschlossen ist
    ! (dann ist der Schlusspunkt nicht noch einmal aufgeführt).
    type :: svg_polyline
        real(wp), allocatable :: p(:, :)
        integer :: count = 0, contours = 0
        integer :: first(SVG_MAX_CONTOURS) = 0, last(SVG_MAX_CONTOURS) = 0
        logical :: closed(SVG_MAX_CONTOURS) = .false.
    end type svg_polyline

contains

    pure function cross(a, b) result(c)
        real(wp), intent(in) :: a(2), b(2)
        real(wp) :: c

        c = a(1) * b(2) - a(2) * b(1)
    end function cross

    ! Hängt einen Punkt an den laufenden Teilpfad (doppelte Punkte hintereinander entfallen).
    subroutine append(poly, p, error)
        type(svg_polyline), intent(inout) :: poly
        real(wp), intent(in) :: p(2)
        character(len=:), allocatable, intent(inout) :: error
        real(wp), allocatable :: larger(:, :)

        if (len(error) > 0) return
        if (poly%contours > 0) then
            if (poly%count >= poly%first(poly%contours)) then
                if (all(abs(poly%p(:, poly%count) - p) < 1.0e-12_wp)) return
            end if
        end if
        if (poly%count >= SVG_MAX_FLAT_POINTS) then
            error = 'SVG: mehr als 65536 abgeflachte Punkte'
            return
        end if
        if (.not. allocated(poly%p)) allocate (poly%p(2, 128))
        if (poly%count == size(poly%p, 2)) then
            allocate (larger(2, 2 * poly%count))
            larger(:, :poly%count) = poly%p(:, :poly%count)
            call move_alloc(larger, poly%p)
        end if
        poly%count = poly%count + 1
        poly%p(:, poly%count) = p
        poly%last(poly%contours) = poly%count
    end subroutine append

    subroutine new_contour(poly, p, error)
        type(svg_polyline), intent(inout) :: poly
        real(wp), intent(in) :: p(2)
        character(len=:), allocatable, intent(inout) :: error

        if (len(error) > 0) return
        if (poly%contours >= SVG_MAX_CONTOURS) then
            error = 'SVG: mehr als 512 Teilpfade'
            return
        end if
        poly%contours = poly%contours + 1
        poly%first(poly%contours) = poly%count + 1
        call append(poly, p, error)
    end subroutine new_contour

    ! Teilt die Kurve, bis die Stützpunkte höchstens `tolerance` von der Sehne abweichen und nicht hinter den
    ! Enden liegen.
    recursive subroutine cubic(poly, p0, p1, p2, p3, tolerance, depth, error)
        type(svg_polyline), intent(inout) :: poly
        real(wp), intent(in) :: p0(2), p1(2), p2(2), p3(2), tolerance
        integer, intent(in) :: depth
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: chord(2), norm, flat, a(2), b(2), c(2), d(2), e(2), middle(2)
        logical :: straight

        if (len(error) > 0) return
        chord = p3 - p0
        norm = sqrt(sum(chord**2))
        if (norm < 1.0e-14_wp) then
            flat = max(sqrt(sum((p1 - p0)**2)), sqrt(sum((p2 - p0)**2)))
            straight = flat <= tolerance
        else
            flat = max(abs(cross(chord, p1 - p0)), abs(cross(chord, p2 - p0))) / norm
            straight = flat <= tolerance .and. dot_product(p1 - p0, chord) >= 0.0_wp &
                .and. dot_product(p2 - p3, chord) <= 0.0_wp
        end if
        if (straight) then
            call append(poly, p3, error)
            return
        end if
        if (depth >= MAX_SUBDIVISION) then
            error = 'SVG: Kurve überschreitet die Abflachungsgrenze'
            return
        end if
        a = (p0 + p1) / 2.0_wp
        b = (p1 + p2) / 2.0_wp
        c = (p2 + p3) / 2.0_wp
        d = (a + b) / 2.0_wp
        e = (b + c) / 2.0_wp
        middle = (d + e) / 2.0_wp
        call cubic(poly, p0, a, d, middle, tolerance, depth + 1, error)
        call cubic(poly, middle, e, c, p3, tolerance, depth + 1, error)
    end subroutine cubic

    ! Flacht die Befehle einer Form im Koordinatensystem der Form ab. `tolerance` ist der größte Abstand zwischen
    ! Kurve und Strecken in Einheiten der Form (bei Zielauflösung: gewünschte Bildpunkte geteilt durch den Maßstab).
    subroutine svg_flatten(item, tolerance, poly, error)
        type(svg_item), intent(in) :: item
        real(wp), intent(in) :: tolerance
        type(svg_polyline), intent(out) :: poly
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: current(2), start(2)
        integer :: i

        current = 0.0_wp
        start = 0.0_wp
        do i = 1, item%count
            if (len(error) > 0) return
            associate (cmd => item%commands(i))
                ! Nach Close beginnt ein Befehl ohne Move einen neuen Teilpfad am Startpunkt.
                if (cmd%kind /= SVG_MOVE .and. cmd%kind /= SVG_CLOSE .and. poly%contours > 0) then
                    if (poly%closed(poly%contours)) call new_contour(poly, current, error)
                end if
                select case (cmd%kind)
                case (SVG_MOVE)
                    current = cmd%p(1:2)
                    start = current
                    call new_contour(poly, current, error)
                case (SVG_LINE)
                    current = cmd%p(1:2)
                    call append(poly, current, error)
                case (SVG_CUBIC)
                    call cubic(poly, current, cmd%p(1:2), cmd%p(3:4), cmd%p(5:6), max(1.0e-12_wp, tolerance), 0, error)
                    current = cmd%p(5:6)
                case (SVG_CLOSE)
                    call close_contour(poly, start, current)
                end select
            end associate
        end do
    end subroutine svg_flatten

    ! Schließt den laufenden Teilpfad; liegt der letzte Punkt schon auf dem Startpunkt, entfällt er.
    subroutine close_contour(poly, start, current)
        type(svg_polyline), intent(inout) :: poly
        real(wp), intent(in) :: start(2)
        real(wp), intent(inout) :: current(2)

        if (poly%contours == 0) return
        if (poly%last(poly%contours) > poly%first(poly%contours)) then
            if (all(abs(poly%p(:, poly%count) - start) < 1.0e-12_wp)) then
                poly%count = poly%count - 1
                poly%last(poly%contours) = poly%count
            end if
        end if
        poly%closed(poly%contours) = .true.
        current = start
    end subroutine close_contour

    ! Die Matrix, die viewBox-Koordinaten des Dokuments in eine Zeichenfläche von width x height Bildpunkten legt
    ! (Ursprung links oben): Maßstab nach meet oder slice oder, bei preserveAspectRatio none, je Achse; die Ausrichtung
    ! verteilt den Rest.
    pure function svg_viewport_matrix(doc, width, height) result(m)
        type(svg_document), intent(in) :: doc
        real(wp), intent(in) :: width, height
        real(wp) :: m(2, 3)
        real(wp) :: scales(2), extent(2), factor

        m = SVG_IDENTITY
        extent = [width, height]
        scales = extent / doc%view(3:4)
        if (doc%aspect) then
            factor = minval(scales)
            if (doc%slice) factor = maxval(scales)
            scales = factor
        end if
        m(1, 1) = scales(1)
        m(2, 2) = scales(2)
        m(:, 3) = -doc%view(:2) * scales + (extent - doc%view(3:4) * scales) * doc%align
    end function svg_viewport_matrix

end module svg_geometry
