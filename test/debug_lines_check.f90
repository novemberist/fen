! Area: render
! Modultest für debug_lines: Strecken und die Formen daraus (Quader, Kreis, Kugel, Kapsel, Punkt, Pfeil, Kegel),
! Lebensdauer und Vergehen, Anhängen und die Grenze der Reihe.
program debug_lines_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: debug_lines
    implicit none

    real(c_float), parameter :: WHITE(4) = 1.0_c_float, RED(4) = [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    real(c_float), parameter :: QUARTER = 0.78539816_c_float
    type(line_set) :: set, other
    real(c_float) :: axes(3, 3), reach, furthest
    integer :: failures, i, before

    failures = 0
    ! Vor dem ersten clear gibt es keinen Speicher; Zeichnen tut dann nichts.
    call set%line(at(0.0, 0.0, 0.0), at(1.0, 0.0, 0.0), WHITE)
    call check("ohne clear entsteht nichts und nichts bricht ab", set%count == 0)

    call set%clear()
    call set%line(at(1.0, 2.0, 3.0), at(4.0, 5.0, 6.0), RED)
    call check("eine Strecke steht mit Anfang, Ende und Farbe in der Reihe", set%count == 1 &
               .and. all(set%values(1:3) == at(1.0, 2.0, 3.0)) .and. all(set%values(5:7) == at(4.0, 5.0, 6.0)) &
               .and. all(set%values(9:12) == RED))

    call set%clear()
    call set%box(at(1.0, 2.0, 3.0), at(0.5, 1.0, 2.0), WHITE)
    call check("ein Quader hat zwölf Kanten", set%count == 12)
    call check("seine Ecken liegen an den halben Kantenlängen", all(abs(abs(coordinate(1) - 1.0) - 0.5) < 1.0e-6) &
               .and. all(abs(abs(coordinate(2) - 2.0) - 1.0) < 1.0e-6) .and. all(abs(abs(coordinate(3) - 3.0) - 2.0) < 1.0e-6))
    call check("jede Kante läuft entlang genau einer Achse", all(changed_axes() == 1))

    ! Um eine Achtelumdrehung um die Hochachse gedreht reicht ein Quader mit den halben Längen (1, 1, 1) bis Wurzel 2.
    axes(:, 1) = [cos(QUARTER), 0.0_c_float, -sin(QUARTER)]
    axes(:, 2) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    axes(:, 3) = [sin(QUARTER), 0.0_c_float, cos(QUARTER)]
    call set%clear()
    call set%box(at(0.0, 0.0, 0.0), at(1.0, 1.0, 1.0), WHITE, axes)
    furthest = max(maxval(abs(coordinate(1))), maxval(abs(coordinate(3))))
    call check("ein gedrehter Quader folgt seinen Achsen", abs(furthest - sqrt(2.0_c_float)) < 1.0e-5)

    call set%clear()
    call set%circle(at(0.0, 1.0, 0.0), 2.0_c_float, at(1.0, 0.0, 0.0), at(0.0, 0.0, 1.0), WHITE)
    reach = 0.0_c_float
    do i = 1, set%count
        reach = max(reach, abs(norm2(set%values((i - 1) * LINE_FLOATS + 1:(i - 1) * LINE_FLOATS + 3) - at(0.0, 1.0, 0.0)) - 2.0))
    end do
    call check("ein Kreis liegt auf seinem Radius und schließt sich", set%count == 24 .and. reach < 1.0e-5 &
               .and. norm2(set%values(1:3) - set%values((set%count - 1) * LINE_FLOATS + 5:(set%count - 1) * LINE_FLOATS + 7)) &
               < 1.0e-5)

    call set%clear()
    call set%sphere(at(0.0, 0.0, 0.0), 1.0_c_float, WHITE)
    call check("eine Kugel besteht aus drei Kreisen", set%count == 72)

    call set%clear()
    call set%capsule(at(0.0, 2.0, 0.0), 0.5_c_float, 1.0_c_float, WHITE)
    call check("eine Kapsel reicht von Kappe zu Kappe", abs(maxval(coordinate(2)) - 3.5) < 1.0e-5 &
               .and. abs(minval(coordinate(2)) - 0.5) < 1.0e-5 .and. maxval(abs(coordinate(1))) < 0.5 + 1.0e-5)

    call set%clear()
    call set%point(at(1.0, 1.0, 1.0), 0.4_c_float, WHITE)
    call check("ein Punkt ist ein Kreuz aus drei Strecken", set%count == 3 .and. abs(maxval(coordinate(1)) - 1.2) < 1.0e-6)

    call set%clear()
    call set%arrow(at(0.0, 0.0, 0.0), at(0.0, 5.0, 0.0), WHITE)
    call check("ein Pfeil hat einen Schaft und vier Striche an der Spitze, auch senkrecht", set%count == 5 &
               .and. all(set%values == set%values))
    call set%clear()
    call set%arrow(at(1.0, 1.0, 1.0), at(1.0, 1.0, 1.0), WHITE)
    call check("ein Pfeil ohne Länge ist nur ein Punkt in der Reihe", set%count == 1)

    call set%clear()
    call set%cone(at(0.0, 0.0, 0.0), at(0.0, 0.0, 1.0), 10.0_c_float, QUARTER, WHITE)
    reach = 0.0_c_float
    do i = 1, set%count
        reach = max(reach, abs(norm2(set%values((i - 1) * LINE_FLOATS + 5:(i - 1) * LINE_FLOATS + 7)) - 10.0))
    end do
    call check("ein Kegel: Kreis am Ende und vier Mantellinien, alle so lang wie verlangt", set%count == 28 .and. reach < 1.0e-4)

    ! Lebensdauer: Ohne Angabe lebt eine Strecke bis zum nächsten expire, mit Angabe so lange.
    call set%clear()
    call set%line(at(0.0, 0.0, 0.0), at(1.0, 0.0, 0.0), WHITE)
    call set%line(at(0.0, 0.0, 0.0), at(2.0, 0.0, 0.0), RED, 0.25_c_float)
    call set%line(at(0.0, 0.0, 0.0), at(3.0, 0.0, 0.0), WHITE)
    call set%expire(0.1_c_float)
    call check("nach einem Schritt bleibt nur, was länger leben soll, an erster Stelle", set%count == 1 &
               .and. set%values(5) == 2.0 .and. all(set%values(9:12) == RED))
    call set%expire(0.1_c_float)
    call set%expire(0.1_c_float)
    call check("es lebt, solange seine Zeit nicht abgelaufen ist", set%count == 1)
    call set%expire(0.1_c_float)
    call check("und vergeht danach", set%count == 0)

    ! Anhängen und die Grenze der Reihe.
    call set%clear()
    call other%clear()
    call set%line(at(0.0, 0.0, 0.0), at(1.0, 0.0, 0.0), WHITE)
    call other%box(at(0.0, 0.0, 0.0), at(1.0, 1.0, 1.0), RED)
    call set%append(other)
    call check("Anhängen übernimmt die Strecken hinter den eigenen", set%count == 13 &
               .and. all(set%values(LINE_FLOATS + 9:LINE_FLOATS + 12) == RED))
    do i = 1, MAX_LINES
        call set%line(at(0.0, 0.0, 0.0), at(1.0, 0.0, 0.0), WHITE)
    end do
    call check("eine volle Reihe nimmt nichts mehr und zählt, was entfällt", set%count == MAX_LINES .and. set%dropped == 13)
    before = set%dropped
    call set%append(other)
    call check("auch beim Anhängen", set%count == MAX_LINES .and. set%dropped == before + 12)

    if (failures > 0) then
        print '(a, i0, a)', "debug_lines_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "debug_lines_check: alle Prüfungen bestanden"

contains

    pure function at(x, y, z) result(point)
        real, intent(in) :: x, y, z
        real(c_float) :: point(3)

        point = real([x, y, z], c_float)
    end function at

    ! Die Koordinate axis aller Endpunkte der Reihe (Anfang und Ende jeder Strecke).
    function coordinate(axis) result(found)
        integer, intent(in) :: axis
        real(c_float), allocatable :: found(:)

        integer :: k

        allocate (found(2 * set%count))
        do k = 1, set%count
            found(2 * k - 1) = set%values((k - 1) * LINE_FLOATS + axis)
            found(2 * k) = set%values((k - 1) * LINE_FLOATS + 4 + axis)
        end do
    end function coordinate

    ! Je Strecke die Zahl der Achsen, entlang derer sich Anfang und Ende unterscheiden.
    function changed_axes() result(found)
        integer, allocatable :: found(:)

        integer :: k

        allocate (found(set%count))
        do k = 1, set%count
            found(k) = count(abs(set%values((k - 1) * LINE_FLOATS + 1:(k - 1) * LINE_FLOATS + 3) &
                                 - set%values((k - 1) * LINE_FLOATS + 5:(k - 1) * LINE_FLOATS + 7)) > 1.0e-6)
        end do
    end function changed_axes

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program debug_lines_check
