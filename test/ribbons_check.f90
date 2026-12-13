! Area: render
! Modultest der Bänder (src/scene/ribbons.f90): Eintrag eines Bandes für ein Bild (Mischen der Enden zwischen den
! Schritten, Sprung ohne Zwischenlage, genau die neuen Enden ab blend 1, halbe Breite, Farbe mal Deckkraft, Klemmen) und
! der Schlüssel der Reihenfolge. Ohne GPU.
program ribbons_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: ribbons, only: pack_ribbon, ribbon_depth, RIBBON_FLOATS, RIBBON_JUMP
    implicit none

    real(c_float), parameter :: TINY = 1.0e-6_c_float
    real(c_float) :: entry(RIBBON_FLOATS)
    integer :: failures = 0, checks = 0

    ! Gemischt: halb zwischen vorher und nachher.
    call pack_ribbon([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [1.0, 1.0, 0.0], [2.0, 1.0, 0.0], 0.5_c_float, 0.2_c_float, &
                     [0.8, 0.4, 0.2, 0.5], entry)
    call check("a gemischt", all(abs(entry(1:3) - [0.5, 0.5, 0.0]) < TINY))
    call check("b gemischt", all(abs(entry(5:7) - [1.5, 0.5, 0.0]) < TINY))
    call check("halbe Breite", abs(entry(4) - 0.1) < TINY)
    call check("Farbe mal Deckkraft", all(abs(entry(9:12) - [0.4, 0.2, 0.1, 0.5]) < TINY))
    call check("viertes Feld von b ist 0", entry(8) == 0.0)

    ! Ab blend 1 genau die neuen Enden (Bitgleichheit mit einem Schritt je Bild).
    call pack_ribbon([0.1, 0.2, 0.3], [1.1, 0.2, 0.3], [0.7, 0.9, 1.3], [1.9, 1.7, 0.3], 1.0_c_float, 0.1_c_float, &
                     [1.0, 1.0, 1.0, 1.0], entry)
    call check("blend 1 gibt genau a", all(entry(1:3) == [0.7_c_float, 0.9_c_float, 1.3_c_float]))
    call check("blend 1 gibt genau b", all(entry(5:7) == [1.9_c_float, 1.7_c_float, 0.3_c_float]))

    ! Ein Sprung über RIBBON_JUMP an einem Ende erscheint ohne Zwischenlage.
    call pack_ribbon([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [0.0, 0.0, 0.0], [1.0, RIBBON_JUMP + 0.5, 0.0], 0.25_c_float, &
                     0.1_c_float, [1.0, 1.0, 1.0, 1.0], entry)
    call check("Sprung: a neu", all(entry(1:3) == 0.0))
    call check("Sprung: b neu", all(abs(entry(5:7) - [1.0, RIBBON_JUMP + 0.5, 0.0]) < TINY))

    ! Klemmen: Deckkraft über 1, negative Farbe und Breite, blend außerhalb.
    call pack_ribbon([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [2.0, 0.0, 0.0], [3.0, 0.0, 0.0], -1.0_c_float, -0.5_c_float, &
                     [-1.0, 2.0, 0.5, 3.0], entry)
    call check("blend unter 0 ist der Stand davor", all(abs(entry(1:3) - [0.0, 0.0, 0.0]) < TINY))
    call check("Breite nicht negativ", entry(4) == 0.0)
    call check("Farbe geklemmt", all(abs(entry(9:12) - [0.0, 2.0, 0.5, 1.0]) < TINY))

    ! Reihenfolge: Entfernung der Mitte zur Kamera.
    call pack_ribbon([0.0, 0.0, -4.0], [0.0, 0.0, -2.0], [0.0, 0.0, -4.0], [0.0, 0.0, -2.0], 1.0_c_float, 0.1_c_float, &
                     [1.0, 1.0, 1.0, 1.0], entry)
    call check("Entfernung der Mitte", abs(ribbon_depth(entry, [0.0, 0.0, 6.0]) - 9.0) < 1.0e-5)

    if (failures == 0) then
        print '(a, i0, a)', "ribbons_check: alle Prüfungen bestanden (", checks, ")"
    else
        print '(a, i0, a)', "ribbons_check: ", failures, " Fehler"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program ribbons_check
