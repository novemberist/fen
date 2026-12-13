! SVG-Pfade (Attribut d) und Grundformen als Folge von Move, Line, Cubic und Close. Quadratische Kurven werden
! kubisch, elliptische Bögen nach der Endpunktform des Standards in Kubiken von höchstens 45 Grad.
!
! Jeder Durchlauf der Leseschleife verbraucht mindestens ein Zeichen, der Leser endet also bei jeder Eingabe.
module svg_paths
    use :: svg_types
    implicit none
    private

    public :: svg_read_path, svg_arc_to, svg_ellipse_path

    integer, parameter :: wp = SVG_REAL
    real(wp), parameter :: PI = acos(-1.0_wp)

contains

    ! Hängt den Bogen von start nach finish (Radien, Drehung der x-Achse in Grad, large-arc- und sweep-Flag des
    ! Standards) als Kubiken an. Zu kleine Radien wachsen, bis der Bogen reicht; Radius 0 wird eine Gerade.
    subroutine svg_arc_to(item, start, finish, radii, rotation, large, sweep, error)
        type(svg_item), intent(inout) :: item
        real(wp), intent(in) :: start(2), finish(2), radii(2), rotation
        logical, intent(in) :: large, sweep
        character(len=:), allocatable, intent(inout) :: error
        real(wp) :: r(2), phi, c, s, p(2), center(2), local_center(2), factor, lambda, u(2), v(2)
        real(wp) :: theta, delta, step, a, b, k, pa(2), pb(2), da(2), db(2), m(2, 3)
        integer :: pieces, i

        if (all(abs(start - finish) < 1.0e-12_wp)) return
        r = abs(radii)
        if (any(r < 1.0e-12_wp)) then
            call svg_add_command(item, SVG_LINE, finish, error)
            return
        end if
        phi = modulo(rotation, 360.0_wp) * PI / 180.0_wp
        c = cos(phi)
        s = sin(phi)
        p = [c * (start(1) - finish(1)) + s * (start(2) - finish(2)), &
             -s * (start(1) - finish(1)) + c * (start(2) - finish(2))] / 2.0_wp
        lambda = sum((p / r)**2)
        if (lambda > 1.0_wp) r = r * sqrt(lambda)
        factor = sqrt(max(0.0_wp, (1.0_wp - sum((p / r)**2)) / max(1.0e-30_wp, sum((p / r)**2))))
        if (large .eqv. sweep) factor = -factor
        local_center = factor * [r(1) * p(2) / r(2), -r(2) * p(1) / r(1)]
        center = [c * local_center(1) - s * local_center(2), s * local_center(1) + c * local_center(2)] &
            + (start + finish) / 2.0_wp
        u = (p - local_center) / r
        v = (-p - local_center) / r
        theta = atan2(u(2), u(1))
        delta = atan2(u(1) * v(2) - u(2) * v(1), dot_product(u, v))
        if (sweep .and. delta < 0.0_wp) delta = delta + 2.0_wp * PI
        if (.not. sweep .and. delta > 0.0_wp) delta = delta - 2.0_wp * PI
        pieces = max(1, ceiling(abs(delta) / (PI / 4.0_wp)))
        step = delta / pieces
        m = reshape([r(1) * c, r(1) * s, -r(2) * s, r(2) * c, center(1), center(2)], [2, 3])
        k = 4.0_wp / 3.0_wp * tan(step / 4.0_wp)
        do i = 1, pieces
            a = theta + (i - 1) * step
            b = a + step
            pa = [cos(a), sin(a)]
            pb = [cos(b), sin(b)]
            da = [-sin(a), cos(a)]
            db = [-sin(b), cos(b)]
            call svg_add_command(item, SVG_CUBIC, [svg_apply(m, pa + k * da), svg_apply(m, pb - k * db), &
                svg_apply(m, pb)], error)
        end do
        ! Die genaue Endposition verhindert Lücken durch Rundungsreste.
        if (len(error) == 0) item%commands(item%count)%p(5:6) = finish
    end subroutine svg_arc_to

    ! Ellipse als geschlossener Pfad aus zwei Halbbögen, beginnend rechts.
    subroutine svg_ellipse_path(item, cx, cy, rx, ry, error)
        type(svg_item), intent(inout) :: item
        real(wp), intent(in) :: cx, cy, rx, ry
        character(len=:), allocatable, intent(inout) :: error

        call svg_add_command(item, SVG_MOVE, [cx + rx, cy], error)
        call svg_arc_to(item, [cx + rx, cy], [cx - rx, cy], [rx, ry], 0.0_wp, .false., .true., error)
        call svg_arc_to(item, [cx - rx, cy], [cx + rx, cy], [rx, ry], 0.0_wp, .false., .true., error)
        call svg_add_command(item, SVG_CLOSE, [0.0_wp], error)
    end subroutine svg_ellipse_path

    ! Anzahl der Zahlen, die ein Pfadbefehl (Großbuchstabe) je Wiederholung braucht.
    integer function argument_count(command) result(count)
        character, intent(in) :: command

        select case (command)
        case ('M', 'L', 'T'); count = 2
        case ('H', 'V'); count = 1
        case ('S', 'Q'); count = 4
        case ('C'); count = 6
        case ('A'); count = 7
        case default; count = 0
        end select
    end function argument_count

    ! Liest das Argument i eines Pfadbefehls: eine Zahl, bei Bögen für i = 4 und 5 ein Flag aus einer Ziffer 0 oder 1
    ! (ohne Trenner dahinter erlaubt, "a1 1 0 011 5" ist gültig).
    subroutine read_argument(text, pos, command, i, value, ok)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos
        character, intent(in) :: command
        integer, intent(in) :: i
        real(wp), intent(out) :: value
        logical, intent(out) :: ok

        if (command == 'A' .and. (i == 4 .or. i == 5)) then
            call svg_skip_separators(text, pos)
            value = 0.0_wp
            ok = .false.
            if (pos <= len(text)) then
                if (index('01', text(pos:pos)) > 0) then
                    value = real(iachar(text(pos:pos)) - 48, wp)
                    pos = pos + 1
                    ok = .true.
                end if
            end if
        else
            call svg_read_number(text, pos, value, ok)
        end if
    end subroutine read_argument

    ! Liest ein Pfadattribut d. Der Pfad muss mit M beginnen; Unbekanntes ist ein Fehler.
    subroutine svg_read_path(text, item, error)
        character(len=*), intent(in) :: text
        type(svg_item), intent(inout) :: item
        character(len=:), allocatable, intent(inout) :: error
        character :: command, previous, upper, ch
        integer :: pos, i
        real(wp) :: v(7), current(2), start(2), control(2), q(2), p1(2), p2(2), finish(2)
        logical :: ok, relative, have_move

        pos = 1
        command = ' '
        previous = ' '
        current = 0.0_wp
        start = 0.0_wp
        control = 0.0_wp
        have_move = .false.
        do while (pos <= len(text) .and. len(error) == 0)
            call svg_skip_separators(text, pos)
            if (pos > len(text)) exit
            ch = text(pos:pos)
            if (index('MmLlHhVvCcSsQqTtAaZz', ch) > 0) then
                command = ch
                pos = pos + 1
            else if (index('0123456789+-.', ch) == 0 .or. command == ' ') then
                error = 'SVG: unbekannter/fehlender Pfadbefehl bei ' // ch
                return
            end if
            relative = index('mlhvcsqtaz', command) > 0
            upper = command
            if (relative) upper = achar(iachar(command) - 32)
            if (.not. have_move .and. upper /= 'M') then
                error = 'SVG: Pfad muss mit M beginnen'
                return
            end if
            if (upper == 'Z') then
                call svg_add_command(item, SVG_CLOSE, [0.0_wp], error)
                current = start
                control = current
                previous = 'Z'
                command = ' '
                cycle
            end if
            v = 0.0_wp
            do i = 1, argument_count(upper)
                call read_argument(text, pos, upper, i, v(i), ok)
                if (.not. ok) then
                    error = 'SVG: ungültige Argumente für Pfadbefehl ' // upper
                    return
                end if
            end do
            select case (upper)
            case ('M', 'L')
                finish = v(1:2)
                if (relative) finish = finish + current
                if (upper == 'M') then
                    call svg_add_command(item, SVG_MOVE, finish, error)
                    start = finish
                    have_move = .true.
                    ! Weitere Zahlenpaare nach einem Move sind Geraden.
                    command = merge('l', 'L', relative)
                else
                    call svg_add_command(item, SVG_LINE, finish, error)
                end if
            case ('H', 'V')
                finish = current
                i = merge(2, 1, upper == 'V')
                finish(i) = v(1)
                if (relative) finish(i) = finish(i) + current(i)
                call svg_add_command(item, SVG_LINE, finish, error)
            case ('C', 'S')
                if (upper == 'C') then
                    p1 = v(1:2)
                    p2 = v(3:4)
                    finish = v(5:6)
                    if (relative) p1 = p1 + current
                else
                    p1 = current
                    if (previous == 'C' .or. previous == 'S') p1 = 2.0_wp * current - control
                    p2 = v(1:2)
                    finish = v(3:4)
                end if
                if (relative) then
                    p2 = p2 + current
                    finish = finish + current
                end if
                call svg_add_command(item, SVG_CUBIC, [p1, p2, finish], error)
                control = p2
            case ('Q', 'T')
                if (upper == 'Q') then
                    q = v(1:2)
                    finish = v(3:4)
                    if (relative) q = q + current
                else
                    q = current
                    if (previous == 'Q' .or. previous == 'T') q = 2.0_wp * current - control
                    finish = v(1:2)
                end if
                if (relative) finish = finish + current
                call svg_add_command(item, SVG_CUBIC, [current + 2.0_wp / 3.0_wp * (q - current), &
                    finish + 2.0_wp / 3.0_wp * (q - finish), finish], error)
                control = q
            case ('A')
                finish = v(6:7)
                if (relative) finish = finish + current
                if (any(v(1:2) < 0.0_wp)) then
                    error = 'SVG: negative Bogenradien'
                    return
                end if
                call svg_arc_to(item, current, finish, v(1:2), v(3), v(4) == 1.0_wp, v(5) == 1.0_wp, error)
            end select
            current = finish
            previous = upper
        end do
    end subroutine svg_read_path

end module svg_paths
