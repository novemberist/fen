! Area: core
! Modultest für math3d: prüft die Matrizen an Punkten mit bekanntem Ergebnis.
program math_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)
    real(c_float), parameter :: TOLERANCE = 1.0e-5_c_float
    real(c_float), parameter :: X(3) = [1.0_c_float, 0.0_c_float, 0.0_c_float]
    real(c_float), parameter :: Y(3) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    real(c_float), parameter :: Z(3) = [0.0_c_float, 0.0_c_float, 1.0_c_float]

    integer :: failures
    real(c_float) :: m(4, 4), clip(4), eye(3), side(3), above(3)

    failures = 0

    call check("cross: x × y = z", cross(X, Y), Z)
    call check("normalize: Länge 1", [norm2(normalize([3.0_c_float, 4.0_c_float, 0.0_c_float]))], [1.0_c_float])
    call check("normalize: Nullvektor bleibt", normalize([0.0_c_float, 0.0_c_float, 0.0_c_float]), 0.0_c_float * X)

    call check("translation verschiebt Punkte", point(translation([1.0_c_float, 2.0_c_float, 3.0_c_float]), X), &
               [2.0_c_float, 2.0_c_float, 3.0_c_float])
    call check("scaling streckt Achsen", point(scaling([2.0_c_float, 3.0_c_float, 4.0_c_float]), X + Y + Z), &
               [2.0_c_float, 3.0_c_float, 4.0_c_float])

    call check("rotation_z: x wird y", point(rotation_z(0.5_c_float * PI), X), Y)
    call check("rotation_x: y wird z", point(rotation_x(0.5_c_float * PI), Y), Z)
    call check("rotation_y: z wird x", point(rotation_y(0.5_c_float * PI), Z), X)
    call check("rotation_axis um z entspricht rotation_z", reshape(rotation_axis(Z, 0.3_c_float), [16]), &
               reshape(rotation_z(0.3_c_float), [16]))

    m = matmul(rotation_axis([1.0_c_float, 2.0_c_float, 3.0_c_float], 0.7_c_float), rotation_y(1.1_c_float))
    call check("Drehungen bleiben orthonormal", reshape(matmul(transpose(m), m), [16]), reshape(identity(), [16]))

    call check("Reihenfolge: matmul(a, b) wendet zuerst b an", &
               point(matmul(translation(X), rotation_z(0.5_c_float * PI)), X), X + Y)

    m = perspective(0.5_c_float * PI, 2.0_c_float, 0.1_c_float, 100.0_c_float)
    clip = matmul(m, [0.0_c_float, 0.0_c_float, -0.1_c_float, 1.0_c_float])
    call check("perspective: near liegt auf Tiefe 0", [clip(3) / clip(4)], [0.0_c_float])
    clip = matmul(m, [0.0_c_float, 0.0_c_float, -100.0_c_float, 1.0_c_float])
    call check("perspective: far liegt auf Tiefe 1", [clip(3) / clip(4)], [1.0_c_float])
    clip = matmul(m, [2.0_c_float, 1.0_c_float, -1.0_c_float, 1.0_c_float])
    call check("perspective: Bildrand bei 90 Grad und Seitenverhältnis 2", clip(1:2) / clip(4), &
               [1.0_c_float, 1.0_c_float])

    m = orthographic(4.0_c_float, 2.0_c_float, 1.0_c_float, 11.0_c_float)
    call check("orthographic: rechter oberer Rand und nahe Ebene", &
               point(m, [4.0_c_float, 2.0_c_float, -1.0_c_float]), [1.0_c_float, 1.0_c_float, 0.0_c_float])
    call check("orthographic: linker unterer Rand und ferne Ebene", &
               point(m, [-4.0_c_float, -2.0_c_float, -11.0_c_float]), [-1.0_c_float, -1.0_c_float, 1.0_c_float])
    call check("orthographic: Entfernung ändert die Größe nicht", &
               point(m, [2.0_c_float, 1.0_c_float, -6.0_c_float]), [0.5_c_float, 0.5_c_float, 0.5_c_float])

    eye = [3.0_c_float, 2.0_c_float, 5.0_c_float]
    m = look_at(eye, [0.0_c_float, 0.0_c_float, 0.0_c_float], Y)
    call check("look_at: Auge liegt im Ursprung", point(m, eye), 0.0_c_float * X)
    call check("look_at: Ziel liegt auf -z", point(m, [0.0_c_float, 0.0_c_float, 0.0_c_float]), -norm2(eye) * Z)

    ! Neigung einer Kamera, die entlang -z blickt: nach rechts geneigt kippt die Hochachse zur Querachse.
    side = X
    above = Y
    call roll_axes(0.5_c_float * PI, side, above)
    call check("roll_axes: ein Viertelkreis nach rechts legt die Hochachse auf die alte Querachse", above, X)
    call check("roll_axes: und die Querachse nach unten", side, -Y)
    side = X
    above = Y
    call roll_axes(0.3_c_float, side, above)
    call check("roll_axes: beide bleiben senkrecht zueinander und zum Blick, Länge 1", &
               [dot_product(side, above), side(3), above(3), norm2(side), norm2(above)], &
               [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float])
    call check("roll_axes: die Hochachse um den Winkel geneigt", [above(1), above(2)], [sin(0.3_c_float), cos(0.3_c_float)])

    if (failures > 0) then
        print '(a, i0, a)', "math_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "math_check: alle Prüfungen bestanden"

contains

    ! Wendet m auf einen Punkt an.
    pure function point(m, p) result(q)
        real(c_float), intent(in) :: m(4, 4), p(3)
        real(c_float) :: q(3)

        real(c_float) :: h(4)

        h = matmul(m, [p, 1.0_c_float])
        q = h(1:3) / h(4)
    end function point

    subroutine check(label, actual, expected)
        character(len=*), intent(in) :: label
        real(c_float), intent(in) :: actual(:), expected(:)

        if (maxval(abs(actual - expected)) > TOLERANCE) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
            print '(a, *(1x, f0.6))', "  erhalten:", actual
            print '(a, *(1x, f0.6))', "  erwartet:", expected
        end if
    end subroutine check

end program math_check
