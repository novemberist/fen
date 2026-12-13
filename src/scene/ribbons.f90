! Bänder: Rechenkern ohne Grafik. Ein Band ist eine Strecke von a nach b mit Breite in Welteinheiten, Farbe und
! Deckkraft; der Vertex-Shader (shaders/ribbon.vert) dreht es um seine Längsachse zur Kamera. Hier entsteht je Bild der
! Eintrag eines Bandes im Speicher-Buffer: die Enden zwischen dem Stand vor und nach dem letzten Schritt gemischt wie
! die Entities (ein Sprung über RIBBON_JUMP Einheiten an einem Ende erscheint ohne Zwischenlage), die halbe Breite und
! die mit der Deckkraft malgenommene Farbe.
module ribbons
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: pack_ribbon, ribbon_depth

    ! Zahlen je Band im Speicher-Buffer: a (xyz) und halbe Breite, b (xyz) und 0, Farbe mal Deckkraft und Deckkraft.
    integer, parameter, public :: RIBBON_FLOATS = 12
    ! Wer in einem Schritt weiter springt (an einem Ende), wird nicht gemischt (wie Entities, CLAUDE.md „Zeit“).
    real(c_float), parameter, public :: RIBBON_JUMP = 3.0_c_float

contains

    ! Der Eintrag eines Bandes für ein Bild. before_a, before_b: Enden vor dem letzten Schritt, now_a, now_b: danach;
    ! blend: Mischverhältnis des Bildes (0 vor, 1 nach dem Schritt). Ab blend 1 sind die Enden genau now_a, now_b.
    pure subroutine pack_ribbon(before_a, before_b, now_a, now_b, blend, width, color, entry)
        real(c_float), intent(in) :: before_a(3), before_b(3), now_a(3), now_b(3), blend, width, color(4)
        real(c_float), intent(out) :: entry(RIBBON_FLOATS)

        real(c_float) :: a(3), b(3), t, alpha

        t = min(max(blend, 0.0_c_float), 1.0_c_float)
        if (t >= 1.0_c_float .or. norm2(now_a - before_a) > RIBBON_JUMP .or. norm2(now_b - before_b) > RIBBON_JUMP) then
            a = now_a
            b = now_b
        else
            a = before_a * (1.0_c_float - t) + now_a * t
            b = before_b * (1.0_c_float - t) + now_b * t
        end if
        alpha = min(max(color(4), 0.0_c_float), 1.0_c_float)
        entry(1:3) = a
        entry(4) = 0.5_c_float * max(width, 0.0_c_float)
        entry(5:7) = b
        entry(8) = 0.0_c_float
        entry(9:11) = max(color(1:3), 0.0_c_float) * alpha
        entry(12) = alpha
    end subroutine pack_ribbon

    ! Schlüssel der Reihenfolge von hinten nach vorn: Entfernung der Mitte des Eintrags zur Kamera eye.
    pure function ribbon_depth(entry, eye) result(depth)
        real(c_float), intent(in) :: entry(RIBBON_FLOATS), eye(3)
        real(c_float) :: depth

        depth = norm2(0.5_c_float * (entry(1:3) + entry(5:7)) - eye)
    end function ribbon_depth

end module ribbons
