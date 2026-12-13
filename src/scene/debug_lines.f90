! Linien zum Hinsehen beim Entwickeln: Drahtformen von Körpern, Zonen, Wegen, alles, was man sonst nur über
! Textausgaben findet. Hier steht nur der Rechenkern ohne Grafik: eine Reihe von Strecken mit Farbe und die Formen,
! die sich daraus bauen lassen. Der Renderer zeichnet die Reihe über das fertige Bild (src/render/line_overlay.f90).
!
! Aufbau der Zahlenreihe, je Strecke LINE_FLOATS Zahlen (drei Vierer, shaders/lines.vert liest sie so):
!   Anfang x, y, z und 0
!   Ende x, y, z und 0
!   Farbe rot, grün, blau (linear) und Deckkraft
! Daneben führt die Reihe je Strecke eine Lebensdauer in Sekunden (nicht für den Shader): expire lässt vergehen, was
! abgelaufen ist. Eine Strecke mit Lebensdauer 0 lebt bis zum nächsten expire, also genau einen Schritt.
module debug_lines
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: line_set

    integer, parameter, public :: LINE_FLOATS = 12
    ! So viele Strecken fasst eine Reihe höchstens; was darüber hinausgeht, entfällt und wird gezählt (dropped).
    integer, parameter, public :: MAX_LINES = 65536
    ! Ein Kreis besteht aus so vielen Strecken.
    integer, parameter :: CIRCLE_STEPS = 24
    real(c_float), parameter :: PI = 3.14159265358979_c_float

    type :: line_set
        real(c_float), allocatable :: values(:)
        real(c_float), allocatable :: life(:)
        integer :: count = 0
        integer :: dropped = 0
    contains
        procedure :: clear
        procedure :: line
        procedure :: box
        procedure :: circle
        procedure :: sphere
        procedure :: capsule
        procedure :: point
        procedure :: arrow
        procedure :: cone
        procedure :: triangle
        procedure :: append
        procedure :: expire
    end type line_set

contains

    subroutine clear(self)
        class(line_set), intent(inout) :: self

        if (.not. allocated(self%values)) then
            allocate (self%values(MAX_LINES * LINE_FLOATS), self%life(MAX_LINES))
            self%values = 0.0_c_float
        end if
        self%count = 0
        self%dropped = 0
    end subroutine clear

    ! Eine Strecke von from nach to in der Farbe color (rot, grün, blau, Deckkraft), die seconds Sekunden lebt.
    pure subroutine line(self, from, to, color, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: from(3), to(3), color(4)
        real(c_float), intent(in), optional :: seconds

        integer :: first

        if (.not. allocated(self%values)) return
        if (self%count >= MAX_LINES) then
            self%dropped = self%dropped + 1
            return
        end if
        first = self%count * LINE_FLOATS
        self%count = self%count + 1
        self%values(first + 1:first + 3) = from
        self%values(first + 4) = 0.0_c_float
        self%values(first + 5:first + 7) = to
        self%values(first + 8) = 0.0_c_float
        self%values(first + 9:first + 12) = color
        self%life(self%count) = 0.0_c_float
        if (present(seconds)) self%life(self%count) = seconds
    end subroutine line

    ! Die zwölf Kanten eines Quaders um center mit den halben Kantenlängen half; axes (3, 3) nennt in seinen Spalten,
    ! wohin seine drei Achsen in der Welt zeigen (ohne axes liegt er an den Achsen der Welt).
    pure subroutine box(self, center, half, color, axes, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), half(3), color(4)
        real(c_float), intent(in), optional :: axes(3, 3), seconds

        real(c_float) :: corners(3, 0:7), side(3, 3)
        integer :: corner, axis, other

        side = 0.0_c_float
        do axis = 1, 3
            side(axis, axis) = half(axis)
        end do
        if (present(axes)) then
            do axis = 1, 3
                side(:, axis) = axes(:, axis) * half(axis)
            end do
        end if
        ! Die Bits der Nummer einer Ecke sagen, auf welcher Seite jeder Achse sie liegt.
        do corner = 0, 7
            corners(:, corner) = center
            do axis = 1, 3
                corners(:, corner) = corners(:, corner) + merge(side(:, axis), -side(:, axis), btest(corner, axis - 1))
            end do
        end do
        ! Eine Kante verbindet zwei Ecken, die sich in genau einem Bit unterscheiden.
        do corner = 0, 7
            do axis = 1, 3
                other = ibset(corner, axis - 1)
                if (other /= corner) call self%line(corners(:, corner), corners(:, other), color, seconds)
            end do
        end do
    end subroutine box

    ! Ein Kreis um center mit dem Radius radius in der Ebene, die first und second aufspannen (beide Länge 1,
    ! senkrecht zueinander); part: nur dieser Anteil des Kreises ab first (Vorgabe 1, der ganze).
    pure subroutine circle(self, center, radius, first, second, color, seconds, part)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), radius, first(3), second(3), color(4)
        real(c_float), intent(in), optional :: seconds, part

        real(c_float) :: from(3), to(3), angle, share
        integer :: step, steps

        share = 1.0_c_float
        if (present(part)) share = part
        steps = max(2, nint(CIRCLE_STEPS * abs(share)))
        from = center + radius * first
        do step = 1, steps
            angle = 2.0_c_float * PI * share * real(step, c_float) / real(steps, c_float)
            to = center + radius * (cos(angle) * first + sin(angle) * second)
            call self%line(from, to, color, seconds)
            from = to
        end do
    end subroutine circle

    ! Eine Kugel als drei Kreise um die Achsen der Welt.
    pure subroutine sphere(self, center, radius, color, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), radius, color(4)
        real(c_float), intent(in), optional :: seconds

        real(c_float), parameter :: X(3) = [1.0_c_float, 0.0_c_float, 0.0_c_float], Y(3) = [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                    Z(3) = [0.0_c_float, 0.0_c_float, 1.0_c_float]

        call self%circle(center, radius, X, Z, color, seconds)
        call self%circle(center, radius, X, Y, color, seconds)
        call self%circle(center, radius, Z, Y, color, seconds)
    end subroutine sphere

    ! Eine Kapsel um center: radius und die halbe Länge half_length ihrer Strecke. Ohne axes steht sie aufrecht;
    ! sonst liegt ihre Strecke entlang der zweiten Spalte von axes (die Achsen des Körpers in der Welt).
    pure subroutine capsule(self, center, radius, half_length, color, seconds, axes)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), radius, half_length, color(4)
        real(c_float), intent(in), optional :: seconds, axes(3, 3)

        real(c_float) :: x(3), y(3), z(3), top(3), bottom(3), side(3)
        integer :: k

        x = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        y = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        z = [0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (present(axes)) then
            x = axes(:, 1)
            y = axes(:, 2)
            z = axes(:, 3)
        end if
        top = center + half_length * y
        bottom = center - half_length * y
        call self%circle(top, radius, x, z, color, seconds)
        call self%circle(bottom, radius, x, z, color, seconds)
        ! Die Kappen als halbe Kreise in zwei Ebenen, dazwischen vier Mantellinien.
        call self%circle(top, radius, x, y, color, seconds, 0.5_c_float)
        call self%circle(top, radius, z, y, color, seconds, 0.5_c_float)
        call self%circle(bottom, radius, x, -y, color, seconds, 0.5_c_float)
        call self%circle(bottom, radius, z, -y, color, seconds, 0.5_c_float)
        do k = 1, 4
            side = radius * merge(x, z, k <= 2) * merge(1.0_c_float, -1.0_c_float, mod(k, 2) == 1)
            call self%line(bottom + side, top + side, color, seconds)
        end do
    end subroutine capsule

    ! Ein Punkt als kleines Kreuz aus drei Strecken der Länge size.
    pure subroutine point(self, at, size, color, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: at(3), size, color(4)
        real(c_float), intent(in), optional :: seconds

        real(c_float) :: reach(3)
        integer :: axis

        do axis = 1, 3
            reach = 0.0_c_float
            reach(axis) = 0.5_c_float * size
            call self%line(at - reach, at + reach, color, seconds)
        end do
    end subroutine point

    ! Ein Pfeil von from nach to; die Spitze ist ein Fünftel so lang wie der Pfeil, höchstens head.
    pure subroutine arrow(self, from, to, color, seconds, head)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: from(3), to(3), color(4)
        real(c_float), intent(in), optional :: seconds, head

        real(c_float) :: along(3), across(3), other(3), length, tip

        call self%line(from, to, color, seconds)
        along = to - from
        length = norm2(along)
        if (length < 1.0e-6_c_float) return
        along = along / length
        tip = 0.2_c_float * length
        if (present(head)) tip = min(tip, head)
        call sides(along, across, other)
        call self%line(to, to - tip * along + 0.4_c_float * tip * across, color, seconds)
        call self%line(to, to - tip * along - 0.4_c_float * tip * across, color, seconds)
        call self%line(to, to - tip * along + 0.4_c_float * tip * other, color, seconds)
        call self%line(to, to - tip * along - 0.4_c_float * tip * other, color, seconds)
    end subroutine arrow

    ! Ein Kegel von der Spitze apex in Richtung direction (Länge 1), length lang, mit dem halben Öffnungswinkel
    ! half_angle (Bogenmaß): der Kreis am Ende und vier Mantellinien. Für Strahler und Blickfelder.
    pure subroutine cone(self, apex, direction, length, half_angle, color, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: apex(3), direction(3), length, half_angle, color(4)
        real(c_float), intent(in), optional :: seconds

        real(c_float) :: across(3), other(3), center(3), radius
        integer :: k

        call sides(direction, across, other)
        center = apex + cos(half_angle) * length * direction
        radius = sin(half_angle) * length
        call self%circle(center, radius, across, other, color, seconds)
        do k = 1, 4
            call self%line(apex, center + radius * merge(across, other, k <= 2) &
                           * merge(1.0_c_float, -1.0_c_float, mod(k, 2) == 1), color, seconds)
        end do
    end subroutine cone

    pure subroutine triangle(self, a, b, c, color, seconds)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: a(3), b(3), c(3), color(4)
        real(c_float), intent(in), optional :: seconds

        call self%line(a, b, color, seconds)
        call self%line(b, c, color, seconds)
        call self%line(c, a, color, seconds)
    end subroutine triangle

    ! Hängt die Strecken von other an (so viele, wie noch Platz haben).
    pure subroutine append(self, other)
        class(line_set), intent(inout) :: self
        type(line_set), intent(in) :: other

        integer :: taken

        if (.not. allocated(self%values) .or. .not. allocated(other%values)) return
        taken = min(other%count, MAX_LINES - self%count)
        self%dropped = self%dropped + other%count - taken
        if (taken <= 0) return
        self%values(self%count * LINE_FLOATS + 1:(self%count + taken) * LINE_FLOATS) = other%values(:taken * LINE_FLOATS)
        self%life(self%count + 1:self%count + taken) = other%life(:taken)
        self%count = self%count + taken
    end subroutine append

    ! Lässt vergehen, was abgelaufen ist, und zieht dem Rest dt Sekunden ab. Die Reihenfolge der übrigen bleibt.
    pure subroutine expire(self, dt)
        class(line_set), intent(inout) :: self
        real(c_float), intent(in) :: dt

        integer :: i, kept

        if (.not. allocated(self%values)) return
        kept = 0
        do i = 1, self%count
            if (self%life(i) <= 0.0_c_float) cycle
            kept = kept + 1
            if (kept /= i) then
                self%values((kept - 1) * LINE_FLOATS + 1:kept * LINE_FLOATS) = self%values((i - 1) * LINE_FLOATS + 1:i * LINE_FLOATS)
            end if
            self%life(kept) = self%life(i) - dt
        end do
        self%count = kept
        self%dropped = 0
    end subroutine expire

    ! Zwei Richtungen der Länge 1 senkrecht zu along (Länge 1) und zueinander.
    pure subroutine sides(along, across, other)
        real(c_float), intent(in) :: along(3)
        real(c_float), intent(out) :: across(3), other(3)

        real(c_float) :: helper(3)

        helper = merge([1.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], abs(along(2)) > 0.9_c_float)
        across = [along(2) * helper(3) - along(3) * helper(2), along(3) * helper(1) - along(1) * helper(3), &
                  along(1) * helper(2) - along(2) * helper(1)]
        across = across / norm2(across)
        other = [along(2) * across(3) - along(3) * across(2), along(3) * across(1) - along(1) * across(3), &
                 along(1) * across(2) - along(2) * across(1)]
    end subroutine sides

end module debug_lines
