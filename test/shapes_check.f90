! Area: physics
! Modultest für body_shapes und pair_lists an Fällen, die sich von Hand ausrechnen lassen: Strahlen gegen Kugel,
! Kapsel (Mantel und Kuppen) und Quader, Durchdringung zweier Formen, Berührung mit einem Dreieck, Drehen eines
! Quaternions; dazu das Sortieren, Streichen und Zusammenführen von Paarlisten. Beides prüfen die Tests der Körper sonst
! nur mittelbar über die ganze Körperwelt.
program shapes_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: body_shapes
    use :: pair_lists, only: merge_pairs, unique_pairs
    implicit none

    real(c_float), parameter :: X(3) = [1.0, 0.0, 0.0], Y(3) = [0.0, 1.0, 0.0], Z(3) = [0.0, 0.0, 1.0]
    real(c_float) :: distance, normal(3), depth, contact(3), q(4), corner(3, 3), turned(3)
    logical :: struck, touching, interior
    integer :: failures

    failures = 0

    ! Strahlen. Kugel mit Radius 1, Strahl von x = -5 entlang +x: trifft nach 4 bei (-1, 0, 0).
    call ray_sphere([-5.0_c_float, 0.0_c_float, 0.0_c_float], X, 1.0_c_float, struck, distance, normal)
    call check("Strahl trifft die Kugel nach 4, Normale nach -x", struck .and. near(distance, 4.0) .and. same(normal, -X))
    ! Versetzt um 0,6: Die Sehne beginnt bei sqrt(1 - 0,36) = 0,8 vor dem Mittelpunkt.
    call ray_sphere([-5.0_c_float, 0.6_c_float, 0.0_c_float], X, 1.0_c_float, struck, distance, normal)
    call check("versetzt: nach 4,2", struck .and. near(distance, 4.2) .and. same(normal, [-0.8, 0.6, 0.0]))
    call ray_sphere([-5.0_c_float, 1.1_c_float, 0.0_c_float], X, 1.0_c_float, struck, distance, normal)
    call check("knapp vorbei: kein Treffer", .not. struck)
    call ray_sphere([5.0_c_float, 0.0_c_float, 0.0_c_float], X, 1.0_c_float, struck, distance, normal)
    call check("Kugel hinter dem Strahl: kein Treffer", .not. struck)
    call ray_sphere([0.2_c_float, 0.0_c_float, 0.0_c_float], X, 1.0_c_float, struck, distance, normal)
    call check("Strahl aus dem Inneren der Kugel: kein Treffer", .not. struck)

    ! Kapsel: Radius 0,5, Strecke von -1 bis 1 in der Höhe.
    call ray_capsule([0.0_c_float, 0.7_c_float, -5.0_c_float], Z, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: der Mantel nach 4,5", struck .and. near(distance, 4.5) .and. same(normal, -Z))
    ! Über dem Mantel, auf Höhe 1,4: die obere Kuppe um (0, 1, 0), Sehne 0,4 über ihrer Mitte, also sqrt(0,25 - 0,16).
    call ray_capsule([0.0_c_float, 1.4_c_float, -5.0_c_float], Z, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: die obere Kuppe nach 4,7", struck .and. near(distance, 4.7) .and. same(normal, [0.0, 0.8, -0.6]))
    call ray_capsule([0.0_c_float, -5.0_c_float, 0.0_c_float], Y, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel von unten: die untere Kuppe nach 3,5", struck .and. near(distance, 3.5) .and. same(normal, -Y))
    call ray_capsule([0.0_c_float, 1.6_c_float, -5.0_c_float], Z, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: über ihr vorbei", .not. struck)
    call ray_capsule([0.0_c_float, 0.0_c_float, 0.0_c_float], Z, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: von innen kein Treffer", .not. struck)
    ! Von innen entlang der Strecke: Die Kugel der oberen Kuppe (um (0, 1, 0), Radius 0,5) beginnt bei y = 0,5, mitten
    ! in der Kapsel; dort ist keine Fläche.
    call ray_capsule([0.0_c_float, 0.0_c_float, 0.0_c_float], Y, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: von der Mitte nach oben kein Treffer an der Kugel der Kuppe", .not. struck)
    ! Neben der Achse, aus dem Mantelstück nach oben: Die Kugel der Kuppe läge nach 1,3 - sqrt(0,25 - 0,04) = 0,842.
    call ray_capsule([0.2_c_float, -0.3_c_float, 0.0_c_float], Y, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: aus dem Mantelstück nach oben kein Treffer", .not. struck)
    ! Aus der unteren Kuppe schräg nach oben, auf die obere zu.
    call ray_capsule([0.0_c_float, -1.3_c_float, 0.0_c_float], [0.06_c_float, 0.998198_c_float, 0.0_c_float], &
                     0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: aus der unteren Kuppe nach oben kein Treffer", .not. struck)
    ! Genau auf dem Mantel beginnend zählt als außen: nach innen gerichtet kein Mantel (wie zuvor), aber die Rechnung
    ! bleibt die alte. Knapp außerhalb trifft der Strahl den Mantel gleich.
    call ray_capsule([0.0_c_float, 0.0_c_float, -0.5001_c_float], Z, 0.5_c_float, 1.0_c_float, struck, distance, normal)
    call check("Kapsel: knapp außerhalb beginnt der Strahl am Mantel", struck .and. distance < 2.0e-4_c_float &
               .and. same(normal, -Z))

    ! Quader mit halben Maßen (1, 2, 3).
    call ray_box([0.0_c_float, 0.0_c_float, -10.0_c_float], Z, [1.0_c_float, 2.0_c_float, 3.0_c_float], struck, distance, normal)
    call check("Quader: nach 7 durch die Seite bei -z", struck .and. near(distance, 7.0) .and. same(normal, -Z))
    call ray_box([-4.0_c_float, 1.5_c_float, 0.5_c_float], X, [1.0_c_float, 2.0_c_float, 3.0_c_float], struck, distance, normal)
    call check("Quader: von -x nach 3", struck .and. near(distance, 3.0) .and. same(normal, -X))
    call ray_box([0.0_c_float, 2.5_c_float, -10.0_c_float], Z, [1.0_c_float, 2.0_c_float, 3.0_c_float], struck, distance, normal)
    call check("Quader: parallel über ihm vorbei", .not. struck)
    call ray_box([0.0_c_float, 0.0_c_float, 0.0_c_float], Z, [1.0_c_float, 2.0_c_float, 3.0_c_float], struck, distance, normal)
    call check("Quader: von innen kein Treffer", .not. struck)
    call ray_box([-10.0_c_float, -10.0_c_float, 0.0_c_float], [0.70710678_c_float, 0.70710678_c_float, 0.0_c_float], &
                 [1.0_c_float, 2.0_c_float, 3.0_c_float], struck, distance, normal)
    ! Schräg von (-10, -10): x erreicht -1 nach 9 * Wurzel 2, y erreicht -2 nach 8 * Wurzel 2; es gilt der spätere.
    call check("Quader: schräg, der späteste Eintritt zählt", struck .and. near(distance, 9.0 * sqrt(2.0)) .and. same(normal, -X))

    ! Durchdringung. Zwei Kugeln mit Radius 1, Mitten 1,5 auseinander.
    call collide(SHAPE_SPHERE, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 SHAPE_SPHERE, [1.5_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    ! Der Berührungspunkt ist der tiefste Punkt der zweiten Kugel in der ersten: ihre Oberfläche bei x = 0,5.
    call check("zwei Kugeln: 0,5 tief, Normale vom ersten zum zweiten, Berührung an der Oberfläche der zweiten", &
               touching .and. near(depth, 0.5) .and. same(normal, X) .and. same(contact, [0.5, 0.0, 0.0]))
    call collide(SHAPE_SPHERE, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 SHAPE_SPHERE, [2.005_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    call check("knapp getrennt, innerhalb der Duldung: berührend mit negativer Tiefe", touching .and. depth < 0.0_c_float)
    call collide(SHAPE_SPHERE, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 SHAPE_SPHERE, [2.1_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    call check("weiter getrennt: keine Berührung", .not. touching)
    ! Zwei Quader überlappen in x um 0,5, in y um 1, in z um 2: hinaus geht es entlang x.
    call collide(SHAPE_BOX, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 SHAPE_BOX, [-1.5_c_float, 1.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    call check("zwei Quader: entlang der Achse mit der kleinsten Überlappung", touching .and. near(depth, 0.5) &
               .and. same(normal, -X))
    ! Kugel über der Ecke eines Quaders: Abstand zur Ecke (1, 1, 1).
    call collide(SHAPE_SPHERE, [1.5_c_float, 1.5_c_float, 1.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 SHAPE_BOX, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    call check("Kugel an der Kante eines Quaders", touching .and. near(depth, 1.0 - sqrt(0.5)) &
               .and. same(normal, [-sqrt(0.5), -sqrt(0.5), 0.0]))
    ! Mittelpunkt der Kugel im Quader, nah an der Oberseite: hinaus nach oben.
    call collide(SHAPE_SPHERE, [0.0_c_float, 0.8_c_float, 0.0_c_float], [0.5_c_float, 0.5_c_float, 0.5_c_float], &
                 SHAPE_BOX, [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                 touching, normal, depth, contact)
    call check("Kugel mit der Mitte im Quader: auf dem kürzesten Weg hinaus", touching .and. near(depth, 0.7) &
               .and. same(normal, -Y))
    ! Kapsel (Radius 0,5, Strecke von 0 bis 2) neben einer Kugel auf Höhe 3: es zählt das obere Ende der Strecke.
    call collide(SHAPE_CAPSULE, [0.0_c_float, 1.0_c_float, 0.0_c_float], [0.5_c_float, 1.0_c_float, 0.5_c_float], &
                 SHAPE_SPHERE, [0.0_c_float, 2.8_c_float, 0.0_c_float], [0.5_c_float, 0.5_c_float, 0.5_c_float], &
                 touching, normal, depth, contact)
    call check("Kapsel gegen Kugel darüber: vom oberen Ende aus", touching .and. near(depth, 0.2) .and. same(normal, Y))
    ! Zwei Kapseln nebeneinander, in der Höhe versetzt, aber überlappend: waagerecht auseinander.
    call collide(SHAPE_CAPSULE, [0.0_c_float, 1.0_c_float, 0.0_c_float], [0.5_c_float, 1.0_c_float, 0.5_c_float], &
                 SHAPE_CAPSULE, [0.8_c_float, 1.5_c_float, 0.0_c_float], [0.5_c_float, 1.0_c_float, 0.5_c_float], &
                 touching, normal, depth, contact)
    call check("zwei Kapseln nebeneinander: waagerecht, 0,2 tief", touching .and. near(depth, 0.2) .and. same(normal, X))

    ! Kugel mit Radius 1 über dem Inneren eines waagerechten Dreiecks, Mitte 0,7 darüber.
    corner(:, 1) = [-2.0_c_float, 0.0_c_float, -2.0_c_float]
    corner(:, 2) = [-2.0_c_float, 0.0_c_float, 3.0_c_float]
    corner(:, 3) = [3.0_c_float, 0.0_c_float, -2.0_c_float]
    call triangle_contact(SHAPE_SPHERE, [0.0_c_float, 0.7_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                          corner, Y, touching, normal, depth, contact, interior)
    call check("Kugel auf einem Dreieck: 0,3 tief, Normale zum Dreieck, Berührung im Inneren", touching .and. interior &
               .and. near(depth, 0.3) .and. same(normal, -Y) .and. same(contact, [0.0, 0.0, 0.0]))
    call triangle_contact(SHAPE_BOX, [0.0_c_float, 0.4_c_float, 0.0_c_float], [0.5_c_float, 0.5_c_float, 0.5_c_float], &
                          corner, Y, touching, normal, depth, contact, interior)
    call check("Quader auf einem Dreieck: so tief, wie seine unterste Fläche steckt", touching .and. near(depth, 0.1) &
               .and. same(normal, -Y))
    call triangle_contact(SHAPE_CAPSULE, [0.0_c_float, 1.2_c_float, 0.0_c_float], [0.3_c_float, 1.0_c_float, 0.3_c_float], &
                          corner, Y, touching, normal, depth, contact, interior)
    call check("Kapsel auf einem Dreieck: vom unteren Ende ihrer Strecke", touching .and. near(depth, 0.1) &
               .and. same(normal, -Y))
    call triangle_contact(SHAPE_SPHERE, [10.0_c_float, 0.5_c_float, 10.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float], &
                          corner, Y, touching, normal, depth, contact, interior)
    call check("weit neben dem Dreieck: keine Berührung", .not. touching)

    ! Vierteldrehung um y: Das Quaternion dreht x nach -z.
    q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    call turn(q, [0.0_c_float, 2.0_c_float * atan(1.0_c_float), 0.0_c_float])
    turned = rotate(q, X)
    call check("turn: eine Vierteldrehung um y bringt x nach -z, Länge bleibt 1", same(turned, -Z) .and. near(norm2(q), 1.0))
    call check("Kreuzprodukt x mal y ist z", same(cross_product(X, Y), Z))

    call check_pairs()

    if (failures > 0) then
        print '(a, i0, a)', "shapes_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "shapes_check: alle Prüfungen bestanden"

contains

    ! Paarlisten: Schlüssel aus zwei Nummern, sortiert und jedes Paar einmal; Zusammenführen zweier Listen; voll.
    subroutine check_pairs()
        integer(int64), allocatable :: keys(:)
        integer(c_int32_t) :: first(8), second(8), small_first(2), small_second(2)
        integer :: count

        keys = [key(3, 9), key(1, 2), key(3, 4), key(1, 2), key(0, 7), key(3, 4), key(3, 4)]
        call unique_pairs(keys, first, second, count)
        call check("Paare: sortiert, doppelte gestrichen", count == 4 .and. all(first(:4) == [0, 1, 3, 3]) &
                   .and. all(second(:4) == [7, 2, 4, 9]))
        keys = [integer(int64) ::]
        call unique_pairs(keys, first, second, count)
        call check("Paare: eine leere Liste bleibt leer", count == 0)
        call merge_pairs(first, second, count, [5_c_int32_t, 1_c_int32_t], [6_c_int32_t, 1_c_int32_t])
        call check("Paare: in eine leere Liste zusammengeführt", count == 2 .and. all(first(:2) == [1, 5]) &
                   .and. all(second(:2) == [1, 6]))
        call merge_pairs(first, second, count, [1_c_int32_t, 0_c_int32_t, 5_c_int32_t], [1_c_int32_t, 3_c_int32_t, 2_c_int32_t])
        call check("Paare: zusammengeführt, geordnet, jedes einmal", count == 4 .and. all(first(:4) == [0, 1, 5, 5]) &
                   .and. all(second(:4) == [3, 1, 2, 6]))
        ! Große Nummern: Die zweite steht in den unteren 32 Bit, die erste darüber.
        keys = [key(131071, 131070), key(2, 131071)]
        call unique_pairs(keys, first, second, count)
        call check("Paare: große Nummern bleiben erhalten", count == 2 .and. first(2) == 131071 .and. second(2) == 131070 &
                   .and. first(1) == 2 .and. second(1) == 131071)
        ! Mehr Paare als Platz: Es bleiben die kleinsten.
        keys = [key(4, 1), key(2, 1), key(3, 1), key(1, 1)]
        call unique_pairs(keys, small_first, small_second, count)
        call check("Paare: eine volle Liste behält die ersten", count == 2 .and. all(small_first == [1, 2]))
    end subroutine check_pairs

    pure function key(a, b) result(k)
        integer, intent(in) :: a, b
        integer(int64) :: k

        k = int(a, int64) * 2_int64**32 + int(b, int64)
    end function key

    ! Dreht v mit dem Quaternion q (x, y, z, w).
    pure function rotate(q, v) result(w)
        real(c_float), intent(in) :: q(4), v(3)
        real(c_float) :: w(3)

        real(c_float) :: t(3)

        t = 2.0_c_float * cross_product(q(1:3), v)
        w = v + q(4) * t + cross_product(q(1:3), t)
    end function rotate

    pure logical function near(a, b)
        real(c_float), intent(in) :: a
        real, intent(in) :: b

        near = abs(a - real(b, c_float)) < 1.0e-4_c_float
    end function near

    pure logical function same(a, b)
        real(c_float), intent(in) :: a(3)
        real, intent(in) :: b(3)

        same = all(abs(a - real(b, c_float)) < 1.0e-4_c_float)
    end function same

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program shapes_check
