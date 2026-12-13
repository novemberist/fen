! Vektoren und 4x4-Matrizen für die 3D-Darstellung. Matrizen sind wie in GLSL spaltenweise abgelegt:
! m(zeile, spalte), ein Punkt wird als Spaltenvektor von rechts multipliziert, matmul(a, b) wendet zuerst b an.
! Koordinaten sind rechtshändig, die Kamera blickt entlang -z, die Tiefe im Clip-Raum läuft von 0 bis 1.
module math3d
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: cross, normalize
    public :: identity, translation, scaling, rotation_x, rotation_y, rotation_z, rotation_axis
    public :: perspective, orthographic, look_at, roll_axes, hinted_axes, mixed_up
    public :: compose, decompose, inverse_affine

contains

    ! Matrix aus Ort, Drehwinkeln (um x, y, z im Bogenmaß) und Skalierung je Achse, in der Reihenfolge der
    ! Entities: Verschiebung * Gieren(y) * Neigen(x) * Rollen(z) * Skalierung.
    pure function compose(position, rotation, scale) result(m)
        real(c_float), intent(in) :: position(3), rotation(3), scale(3)
        real(c_float) :: m(4, 4)

        real(c_float) :: cx, sx, cy, sy, cz, sz

        cx = cos(rotation(1)); sx = sin(rotation(1))
        cy = cos(rotation(2)); sy = sin(rotation(2))
        cz = cos(rotation(3)); sz = sin(rotation(3))
        m(:, 1) = scale(1) * [cy * cz + sy * sx * sz, cx * sz, -sy * cz + cy * sx * sz, 0.0_c_float]
        m(:, 2) = scale(2) * [-cy * sz + sy * sx * cz, cx * cz, sy * sz + cy * sx * cz, 0.0_c_float]
        m(:, 3) = scale(3) * [sy * cx, -sx, cy * cx, 0.0_c_float]
        m(:, 4) = [position, 1.0_c_float]
    end function compose

    ! Umkehrung von compose. Scherung, wie sie entsteht, wenn ein gedrehter Körper unter einem ungleichmäßig
    ! skalierten hängt, lässt sich so nicht darstellen und geht verloren. Spiegelt die Matrix, wird die
    ! Skalierung in x negativ.
    pure subroutine decompose(m, position, rotation, scale)
        real(c_float), intent(in) :: m(4, 4)
        real(c_float), intent(out) :: position(3), rotation(3), scale(3)

        real(c_float) :: r(3, 3)
        integer :: axis

        position = m(1:3, 4)
        do axis = 1, 3
            scale(axis) = norm2(m(1:3, axis))
            r(:, axis) = m(1:3, axis) / max(scale(axis), tiny(1.0_c_float))
        end do
        if (dot_product(cross(r(:, 1), r(:, 2)), r(:, 3)) < 0.0_c_float) then
            scale(1) = -scale(1)
            r(:, 1) = -r(:, 1)
        end if
        rotation(1) = asin(min(max(-r(2, 3), -1.0_c_float), 1.0_c_float))
        if (abs(r(2, 3)) < 0.9999_c_float) then
            rotation(2) = atan2(r(1, 3), r(3, 3))
            rotation(3) = atan2(r(2, 1), r(2, 2))
        else
            ! Senkrecht nach oben oder unten geneigt: Gieren und Rollen fallen zusammen, alles geht ins Gieren.
            rotation(2) = atan2(-r(3, 1), r(1, 1))
            rotation(3) = 0.0_c_float
        end if
    end subroutine decompose

    ! Kehrwert einer Matrix aus Drehung, Skalierung und Verschiebung (letzte Zeile 0 0 0 1).
    pure function inverse_affine(m) result(inverse)
        real(c_float), intent(in) :: m(4, 4)
        real(c_float) :: inverse(4, 4)

        real(c_float) :: a(3, 3), determinant

        a = m(1:3, 1:3)
        determinant = dot_product(a(:, 1), cross(a(:, 2), a(:, 3)))
        inverse = 0.0_c_float
        inverse(4, 4) = 1.0_c_float
        if (abs(determinant) < tiny(1.0_c_float)) return
        inverse(1, 1:3) = cross(a(:, 2), a(:, 3)) / determinant
        inverse(2, 1:3) = cross(a(:, 3), a(:, 1)) / determinant
        inverse(3, 1:3) = cross(a(:, 1), a(:, 2)) / determinant
        inverse(1:3, 4) = -matmul(inverse(1:3, 1:3), m(1:3, 4))
    end function inverse_affine

    pure function cross(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! Vektor der Länge 1 in Richtung von v; der Nullvektor bleibt unverändert.
    pure function normalize(v) result(unit)
        real(c_float), intent(in) :: v(3)
        real(c_float) :: unit(3)

        real(c_float) :: length

        length = norm2(v)
        unit = merge(v / length, v, length > 0.0_c_float)
    end function normalize

    pure function identity() result(m)
        real(c_float) :: m(4, 4)

        integer :: i

        m = 0.0_c_float
        do i = 1, 4
            m(i, i) = 1.0_c_float
        end do
    end function identity

    pure function translation(offset) result(m)
        real(c_float), intent(in) :: offset(3)
        real(c_float) :: m(4, 4)

        m = identity()
        m(1:3, 4) = offset
    end function translation

    pure function scaling(factors) result(m)
        real(c_float), intent(in) :: factors(3)
        real(c_float) :: m(4, 4)

        m = identity()
        m(1, 1) = factors(1)
        m(2, 2) = factors(2)
        m(3, 3) = factors(3)
    end function scaling

    ! Drehungen im Bogenmaß, gegen den Uhrzeigersinn beim Blick entlang der Achse zum Ursprung.
    pure function rotation_x(angle) result(m)
        real(c_float), intent(in) :: angle
        real(c_float) :: m(4, 4)

        m = rotation_axis([1.0_c_float, 0.0_c_float, 0.0_c_float], angle)
    end function rotation_x

    pure function rotation_y(angle) result(m)
        real(c_float), intent(in) :: angle
        real(c_float) :: m(4, 4)

        m = rotation_axis([0.0_c_float, 1.0_c_float, 0.0_c_float], angle)
    end function rotation_y

    pure function rotation_z(angle) result(m)
        real(c_float), intent(in) :: angle
        real(c_float) :: m(4, 4)

        m = rotation_axis([0.0_c_float, 0.0_c_float, 1.0_c_float], angle)
    end function rotation_z

    ! Drehung um eine beliebige Achse durch den Ursprung (Rodrigues-Formel).
    pure function rotation_axis(axis, angle) result(m)
        real(c_float), intent(in) :: axis(3), angle
        real(c_float) :: m(4, 4)

        real(c_float) :: n(3), c, s, t

        n = normalize(axis)
        c = cos(angle)
        s = sin(angle)
        t = 1.0_c_float - c

        m = identity()
        m(1, 1:3) = [t * n(1) * n(1) + c, t * n(1) * n(2) - s * n(3), t * n(1) * n(3) + s * n(2)]
        m(2, 1:3) = [t * n(1) * n(2) + s * n(3), t * n(2) * n(2) + c, t * n(2) * n(3) - s * n(1)]
        m(3, 1:3) = [t * n(1) * n(3) - s * n(2), t * n(2) * n(3) + s * n(1), t * n(3) * n(3) + c]
    end function rotation_axis

    ! Perspektivische Projektion. fov_y ist der senkrechte Öffnungswinkel im Bogenmaß, aspect Breite durch Höhe.
    ! Punkte im Abstand near landen auf Tiefe 0, im Abstand far auf Tiefe 1.
    pure function perspective(fov_y, aspect, near, far) result(m)
        real(c_float), intent(in) :: fov_y, aspect, near, far
        real(c_float) :: m(4, 4)

        real(c_float) :: focal

        focal = 1.0_c_float / tan(0.5_c_float * fov_y)
        m = 0.0_c_float
        m(1, 1) = focal / aspect
        m(2, 2) = focal
        m(3, 3) = far / (near - far)
        m(3, 4) = near * far / (near - far)
        m(4, 3) = -1.0_c_float
    end function perspective

    ! Parallelprojektion: ein Quader von 2 * half_width mal 2 * half_height um die Blickachse, in der Tiefe von
    ! near (Tiefe 0) bis far (Tiefe 1). Für die Sicht einer weit entfernten Lichtquelle wie der Sonne.
    pure function orthographic(half_width, half_height, near, far) result(m)
        real(c_float), intent(in) :: half_width, half_height, near, far
        real(c_float) :: m(4, 4)

        m = identity()
        m(1, 1) = 1.0_c_float / half_width
        m(2, 2) = 1.0_c_float / half_height
        m(3, 3) = 1.0_c_float / (near - far)
        m(3, 4) = near / (near - far)
    end function orthographic

    ! Blickmatrix: verschiebt eye in den Ursprung und dreht so, dass target auf der negativen z-Achse liegt.
    pure function look_at(eye, target, up) result(m)
        real(c_float), intent(in) :: eye(3), target(3), up(3)
        real(c_float) :: m(4, 4)

        real(c_float) :: forward(3), right(3), true_up(3)

        forward = normalize(target - eye)
        right = normalize(cross(forward, up))
        true_up = cross(right, forward)

        m = identity()
        m(1, 1:3) = right
        m(2, 1:3) = true_up
        m(3, 1:3) = -forward
        m(1:3, 4) = [-dot_product(right, eye), -dot_product(true_up, eye), dot_product(forward, eye)]
    end function look_at

    ! Dreht die Querachse right und die Hochachse up einer Kamera um deren Blickachse: roll im Bogenmaß, positiv
    ! neigt nach rechts (die Hochachse kippt zur Querachse hin). Beide stehen senkrecht aufeinander und auf dem Blick.
    pure subroutine roll_axes(roll, right, up)
        real(c_float), intent(in) :: roll
        real(c_float), intent(inout) :: right(3), up(3)

        real(c_float) :: level(3)

        level = right
        right = level * cos(roll) - up * sin(roll)
        up = up * cos(roll) + level * sin(roll)
    end subroutine roll_axes

    ! Quer- und Hochachse einer Kamera mit gesetztem Oben-Vektor hint (ungleich null, beliebig lang): Die
    ! Hochachse ist hint, senkrecht zum Blick forward (Länge 1) gemacht. Liegt hint (fast) auf der Blickachse, gilt
    ! wie ohne Angabe die Weltsenkrechte, bei senkrechtem Blick +x als Querachse.
    pure subroutine hinted_axes(forward, hint, right, up)
        real(c_float), intent(in) :: forward(3), hint(3)
        real(c_float), intent(out) :: right(3), up(3)

        real(c_float) :: length

        length = norm2(hint)
        if (length < 1.0e-30_c_float) then
            ! Sehr kleine Längen (bis in den Subnormbereich): über die größte Komponente skalieren; mit der festen
            ! Untergrenze 1e-30 ginge die Richtung sonst verloren und es gälte die Weltsenkrechte.
            length = maxval(abs(hint))
            if (length > 0.0_c_float) then
                right = cross(forward, hint / length)
            else
                right = 0.0_c_float
            end if
        else
            right = cross(forward, hint / length)
        end if
        if (norm2(right) < 1.0e-4_c_float) right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        if (norm2(right) < 1.0e-6_c_float) right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        right = normalize(right)
        up = cross(right, forward)
    end subroutine hinted_axes

    ! Oben-Vektor eines Bildes zwischen zwei Ständen. Sind die beiden fast entgegengesetzt oder wird die Mischung
    ! (fast) null, gilt der neue Stand: Sonst stünde die Hochachse schief oder auf null, und die Blickmatrix entartete.
    pure function mixed_up(current, previous, blend) result(up)
        real(c_float), intent(in) :: current(3), previous(3), blend
        real(c_float) :: up(3)

        real(c_float) :: length, rest, mixed(3)

        up = current
        ! Lauter Nullen heißt: kein Vektor gesetzt (nicht: eine Komponente ist null).
        if (all(current == 0.0_c_float) .or. all(previous == 0.0_c_float)) return
        length = norm2(current)
        rest = norm2(previous)
        if (length < 1.0e-12_c_float .or. rest < 1.0e-12_c_float) return
        if (dot_product(current, previous) < -0.99_c_float * length * rest) return
        mixed = current * blend + previous * (1.0_c_float - blend)
        if (norm2(mixed) < 1.0e-3_c_float * max(length, rest)) return
        up = mixed
    end function mixed_up

end module math3d
