! Eine Kette aus zwei Knochen an einen Punkt führen (inverse Kinematik, geschlossen gelöst): Wurzel (etwa der
! Oberarm), Mitte (der Unterarm) und Ende (die Hand) sind drei Knoten eines Gerüsts, die Mitte hängt unter der Wurzel,
! das Ende unter der Mitte. reach_chain dreht Wurzel und Mitte einer fertigen Pose so, dass der Ursprung des Endes
! im Ziel liegt; alles, was an den dreien hängt (Finger, Zwischenknoten), dreht sich starr mit.
!
! Gerechnet wird im Raum des Modells an den fertigen Matrizen der Pose (wie pose_matrices sie liefert), nicht an den
! Lagen gegenüber den Elternknoten: Die Knochenlängen sind die Abstände der drei Ursprünge in dieser Pose, also samt
! jeder Streckung, die Knoten oder Abläufe mitbringen. Jeder Knoten wird als Ganzes um ein Gelenk gedreht; seine
! Streckung und Scherung bleiben, wie sie sind, und die Längen bleiben genau erhalten.
!
! Der Weg, in drei Drehungen:
!   1. Beugen: Die Mitte dreht sich um die Beugeachse der Pose (senkrecht auf beiden Knochen), bis der Abstand
!      Wurzel-Ende der gewünschte ist (Kosinussatz). Ist die Kette in der Pose gestreckt, gibt es diese Achse nicht;
!      dann bestimmt die Polrichtung sie, und ohne Polrichtung die Achse des Mittelknotens, die am ehesten quer steht.
!   2. Schwenken: Die Wurzel dreht sich auf dem kürzesten Weg, bis das Ende in Richtung des Ziels liegt. Ohne
!      Polrichtung ist das alles: Die Beugeseite der Pose wandert auf dem kürzesten Weg mit, das Gelenk klappt nicht
!      um und springt nicht, solange das Ziel nicht genau entgegengesetzt zur Hand der Pose liegt.
!   3. Mit Polrichtung: Die Wurzel dreht sich um die Linie Wurzel-Ziel, bis das mittlere Gelenk auf der Seite der
!      Polrichtung liegt. Wo diese Drehung nicht bestimmt ist (Kette fast gestreckt, Ziel fast in Polrichtung),
!      blendet sie weich aus, statt zu springen.
! Reichweite (soft_span): Bis kurz vor der vollen Streckung liegt das Ende genau im Ziel; im letzten Stück (softness
! mal Gesamtlänge) nähert sich der Abstand der vollen Länge nur noch an und erreicht sie nie. Die Kette streckt sich
! auf ein fernes Ziel zu, ohne an der Grenze zu zittern (dort ändert sich der Winkel des Gelenks sonst unendlich
! schnell mit dem Abstand). Dasselbe gilt gespiegelt für Ziele, die näher liegen, als die Kette sich falten kann.
! Gewicht: Die drei Drehungen werden je für sich mit dem Gewicht verkürzt (auf dem Großkreis, wie slerp von „keine
! Drehung“ aus); bei 0 bleibt die Pose unberührt, bei 1 liegt das Ende im Ziel, dazwischen geht es einen Bogen.
! Drehung des Endes: Ohne Vorgabe behält das Ende seine Lage gegenüber der Mitte (die Hand dreht sich mit dem
! Unterarm). Mit facing und facing_weight wird seine Drehung im Raum des Modells zu diesem Anteil auf die Vorgabe
! geführt.
module reach
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: animation, only: matrix_quaternion
    implicit none
    private

    public :: reach_chain, soft_span, chain_fits, node_under

    ! Vorgabe für das weiche Stück vor der vollen Streckung, als Anteil der Gesamtlänge.
    real(c_float), parameter, public :: DEFAULT_SOFTNESS = 0.05_c_float

    integer, parameter :: wp = real64
    ! Unter diesem Sinus des Beugewinkels zählt die Kette der Pose als fast gestreckt: Die Ersatzachse mischt sich ein.
    real(wp), parameter :: STRAIGHT = 0.1_wp
    ! Die Drehung zur Polrichtung blendet aus, wenn das Gelenk näher als dieser Anteil der Knochenlänge an der Linie
    ! Wurzel-Ziel liegt oder die Polrichtung um weniger als diesen Sinus von ihr abweicht.
    real(wp), parameter :: POLE_NEAR = 0.05_wp, POLE_ALONG = 0.1_wp

contains

    ! Ob der Knoten node der Knoten top ist oder im Gerüst unter ihm hängt (parent: je Knoten sein Elternknoten, 0
    ! ohne; Eltern stehen vor ihren Kindern).
    pure function node_under(parent, node, top) result(under)
        integer, intent(in) :: parent(:), node, top
        logical :: under

        integer :: k

        under = .false.
        if (node < 1 .or. node > size(parent) .or. top < 1) return
        k = node
        do while (k >= top)
            if (k == top) then
                under = .true.
                return
            end if
            k = parent(k)
        end do
    end function node_under

    ! Ob root, middle und tip eine Kette sind, die reach_chain führen kann: drei verschiedene Knoten des Gerüsts,
    ! middle unter root und tip unter middle (nicht notwendig als unmittelbares Kind).
    pure function chain_fits(parent, root, middle, tip) result(fits)
        integer, intent(in) :: parent(:), root, middle, tip
        logical :: fits

        fits = .false.
        if (min(root, middle, tip) < 1 .or. max(root, middle, tip) > size(parent)) return
        if (root == middle .or. middle == tip) return
        fits = node_under(parent, middle, root) .and. node_under(parent, tip, middle)
    end function chain_fits

    ! Der Abstand Wurzel-Ende, auf den sich eine Kette mit den Knochenlängen first und second stellt, wenn das Ziel
    ! distance entfernt ist: im Inneren der Reichweite genau distance, im weichen Stück davor (softness mal
    ! Gesamtlänge, höchstens die halbe Spanne) immer langsamer wachsend, nie die volle Länge; ebenso nach unten nie
    ! weniger, als die Kette sich falten kann. Stetig, auch in der Steigung. Mit softness 0 hart begrenzt.
    pure function soft_span(distance, first, second, softness) result(span)
        real(wp), intent(in) :: distance, first, second
        real(c_float), intent(in) :: softness
        real(wp) :: span

        real(wp) :: total, low, zone

        total = first + second
        ! Ganz gefaltet (gleich lange Knochen, Abstand 0) hätte die Richtung zum Ende keinen Sinn mehr.
        low = max(abs(first - second), 1.0e-4_wp * total)
        zone = min(max(real(softness, wp), 0.0_wp), 0.5_wp) * total
        zone = min(zone, 0.25_wp * (total - low))
        span = min(max(distance, low), total)
        if (zone <= 0.0_wp) return
        if (distance > total - zone) then
            span = total - zone * exp(-(distance - (total - zone)) / zone)
        else if (distance < low + zone) then
            span = low + zone * exp(-((low + zone) - distance) / zone)
        end if
    end function soft_span

    ! Führt in der Pose matrices (je Knoten seine Matrix in den Raum des Modells; parent wie in rig) die Kette root,
    ! middle, tip so, dass der Ursprung von tip in goal liegt (Raum des Modells), zum Anteil weight (0: nichts
    ! geschieht, die Pose bleibt Bit für Bit; 1: ganz). pole ist die Richtung im Raum des Modells, zu der das mittlere
    ! Gelenk zeigen soll, oder 0, 0, 0: Dann bleibt es auf der Seite, auf der die Pose es hat. softness: siehe
    ! soft_span. facing ist die Drehung, die tip im Raum des Modells annehmen soll (drei Achsen der Länge 1), zum
    ! Anteil facing_weight (0: tip dreht sich nur mit middle mit). Alles unter root dreht sich mit seinem Knochen.
    ! Eine Kette, die keine ist (chain_fits), oder ohne Länge bleibt, wie sie ist.
    pure subroutine reach_chain(parent, root, middle, tip, goal, weight, matrices, pole, softness, facing, facing_weight)
        integer, intent(in) :: parent(:), root, middle, tip
        real(c_float), intent(in) :: goal(3), weight, pole(3), softness, facing(3, 3), facing_weight
        real(c_float), intent(inout) :: matrices(:, :, :)

        real(wp) :: shoulder(3), elbow(3), wrist(3), upper(3), lower(3), first, second, total, toward(3), far, span
        real(wp) :: along(3), hinge(3), spare(3), bent, cosine, sine, folded(3), aim(3), before(3), beside(3), aside(3)
        real(wp) :: q_bend(4), q_swing(4), q_root(4), q_lower(4), q_face(4), share, angle, fade, new_elbow(3), new_wrist(3)
        real(wp) :: turn_upper(3, 3), turn_lower(3, 3), turn_tip(3, 3), pole_wp(3), pole_length, axes(3, 3), pivot(3), base(3)
        real(wp) :: turn(3, 3), offset(3)
        integer :: bone(size(parent)), k, axis, best

        if (.not. chain_fits(parent, root, middle, tip) .or. size(matrices, 3) < size(parent)) return
        ! Auch ein Gewicht, das keine Zahl ist, ändert nichts.
        if (.not. weight > 0.0_c_float) return
        share = min(real(weight, wp), 1.0_wp)
        shoulder = real(matrices(1:3, 4, root), wp)
        elbow = real(matrices(1:3, 4, middle), wp)
        wrist = real(matrices(1:3, 4, tip), wp)
        upper = elbow - shoulder
        lower = wrist - elbow
        first = norm2(upper)
        second = norm2(lower)
        total = first + second
        if (.not. min(first, second) > 1.0e-9_wp * max(total, 1.0e-30_wp)) return
        if (.not. all(abs(real(goal, wp)) < huge(1.0_c_float))) return
        along = upper / first

        ! Wohin: die Richtung zum Ziel; liegt es in der Wurzel, die Richtung, in der das Ende in der Pose liegt.
        toward = real(goal, wp) - shoulder
        far = norm2(toward)
        if (far > 1.0e-9_wp * total) then
            aim = toward / far
        else if (norm2(wrist - shoulder) > 1.0e-9_wp * total) then
            aim = (wrist - shoulder) / norm2(wrist - shoulder)
        else
            aim = along
        end if
        span = soft_span(far, first, second, softness)

        ! 1. Die Beugeachse: die der Pose; je gestreckter die Pose, desto mehr die Ersatzachse (aus der Polrichtung,
        ! sonst die Achse des Mittelknotens, die am ehesten quer zum ersten Knochen steht).
        pole_wp = real(pole, wp)
        pole_length = norm2(pole_wp)
        spare = 0.0_wp
        if (pole_length > 0.0_wp) spare = cross(pole_wp / pole_length, along)
        if (norm2(spare) < 1.0e-6_wp) then
            best = 1
            do axis = 1, 3
                axes(:, axis) = real(matrices(1:3, axis, middle), wp)
                axes(:, axis) = axes(:, axis) / max(norm2(axes(:, axis)), 1.0e-30_wp)
                if (abs(dot_product(axes(:, axis), along)) < abs(dot_product(axes(:, best), along)) - 1.0e-9_wp) best = axis
            end do
            spare = axes(:, best) - dot_product(axes(:, best), along) * along
        end if
        spare = spare / max(norm2(spare), 1.0e-30_wp)
        hinge = cross(upper, lower) / (first * second)
        hinge = hinge + spare * max(0.0_wp, STRAIGHT - norm2(hinge))
        hinge = hinge - dot_product(hinge, along) * along
        if (norm2(hinge) < 1.0e-9_wp) hinge = spare
        hinge = hinge / norm2(hinge)

        ! Kosinussatz: der Winkel zwischen den Knochen (0 gestreckt), mit dem ihr Abstand span ist.
        cosine = min(max((span * span - first * first - second * second) / (2.0_wp * first * second), -1.0_wp), 1.0_wp)
        sine = sqrt(max(0.0_wp, 1.0_wp - cosine * cosine))
        folded = cosine * along + sine * cross(hinge, along)
        q_bend = between(lower / second, folded, hinge)

        ! 2. Schwenken, bis das Ende in Richtung des Ziels liegt.
        before = upper + second * folded
        bent = norm2(before)
        if (bent > 1.0e-9_wp * total) then
            before = before / bent
        else
            before = along
        end if
        q_swing = between(before, aim, hinge)
        q_root = q_swing

        ! 3. Um die Linie zum Ziel drehen, bis das Gelenk zur Polrichtung zeigt.
        if (pole_length > 0.0_wp) then
            beside = rotated(q_swing, upper)
            beside = beside - dot_product(beside, aim) * aim
            aside = pole_wp / pole_length
            aside = aside - dot_product(aside, aim) * aim
            if (norm2(beside) > 1.0e-9_wp * first .and. norm2(aside) > 1.0e-9_wp) then
                angle = atan2(dot_product(cross(beside, aside), aim), dot_product(beside, aside))
                fade = smooth(norm2(beside) / (POLE_NEAR * first)) * smooth(norm2(aside) / POLE_ALONG)
                q_root = times(about(aim, angle * fade), q_swing)
            end if
        end if

        ! Mit dem Gewicht verkürzt: die Wurzel um ihre Drehung, die Mitte dazu um ihre Beugung.
        q_root = partial(q_root, share)
        q_lower = times(q_root, partial(q_bend, share))
        turn_upper = as_matrix(q_root)
        turn_lower = as_matrix(q_lower)
        new_elbow = shoulder + matmul(turn_upper, upper)
        new_wrist = new_elbow + matmul(turn_lower, lower)

        ! Das Ende: mit der Mitte, und zum Anteil facing_weight auf die verlangte Drehung zu.
        turn_tip = turn_lower
        if (facing_weight > 0.0_c_float) then
            do axis = 1, 3
                axes(:, axis) = matmul(turn_lower, real(matrices(1:3, axis, tip), wp))
                axes(:, axis) = axes(:, axis) / max(norm2(axes(:, axis)), 1.0e-30_wp)
            end do
            ! Nur für Knoten, deren Achsen eine Drehung sind (nicht gespiegelt).
            if (dot_product(cross(axes(:, 1), axes(:, 2)), axes(:, 3)) > 0.5_wp) then
                q_face = real(matrix_quaternion(real(matmul(real(facing, wp), transpose(axes)), c_float)), wp)
                q_face = q_face / max(norm2(q_face), 1.0e-30_wp)
                q_face = partial(q_face, share * min(real(facing_weight, wp), 1.0_wp))
                turn_tip = matmul(as_matrix(q_face), turn_lower)
            end if
        end if

        ! Jeder Knoten ab root gehört zu dem Knochen, unter dem er hängt (1 Wurzel, 2 Mitte, 3 Ende), und dreht
        ! sich mit ihm um dessen Gelenk; Eltern stehen vor ihren Kindern.
        do k = root, size(parent)
            if (k == root) then
                bone(k) = 1
            else if (k == middle) then
                bone(k) = 2
            else if (k == tip) then
                bone(k) = 3
            else if (parent(k) >= root) then
                bone(k) = bone(parent(k))
            else
                bone(k) = 0
            end if
            select case (bone(k))
            case (1)
                turn = turn_upper
                pivot = shoulder
                base = shoulder
            case (2)
                turn = turn_lower
                pivot = elbow
                base = new_elbow
            case (3)
                turn = turn_tip
                pivot = wrist
                base = new_wrist
            case default
                cycle
            end select
            offset = real(matrices(1:3, 4, k), wp) - pivot
            matrices(1:3, 1:3, k) = real(matmul(turn, real(matrices(1:3, 1:3, k), wp)), c_float)
            matrices(1:3, 4, k) = real(base + matmul(turn, offset), c_float)
        end do
    end subroutine reach_chain

    pure function smooth(x) result(y)
        real(wp), intent(in) :: x
        real(wp) :: y

        y = min(max(x, 0.0_wp), 1.0_wp)
        y = y * y * (3.0_wp - 2.0_wp * y)
    end function smooth

    pure function cross(a, b) result(c)
        real(wp), intent(in) :: a(3), b(3)
        real(wp) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! Quaternionen (x, y, z, w): erst q, dann p.
    pure function times(p, q) result(r)
        real(wp), intent(in) :: p(4), q(4)
        real(wp) :: r(4)

        r(1:3) = p(4) * q(1:3) + q(4) * p(1:3) + cross(p(1:3), q(1:3))
        r(4) = p(4) * q(4) - dot_product(p(1:3), q(1:3))
    end function times

    pure function rotated(q, v) result(r)
        real(wp), intent(in) :: q(4), v(3)
        real(wp) :: r(3)

        real(wp) :: t(3)

        t = 2.0_wp * cross(q(1:3), v)
        r = v + q(4) * t + cross(q(1:3), t)
    end function rotated

    ! Drehung um die Achse axis (Länge 1) um angle.
    pure function about(axis, angle) result(q)
        real(wp), intent(in) :: axis(3), angle
        real(wp) :: q(4)

        q = [sin(0.5_wp * angle) * axis, cos(0.5_wp * angle)]
    end function about

    ! Die kürzeste Drehung, die die Richtung from auf die Richtung to legt (beide der Länge 1). Zeigen sie genau
    ! gegeneinander, ist sie nicht bestimmt; dann eine halbe Drehung um spare (quer zu from gestellt).
    pure function between(from, to, spare) result(q)
        real(wp), intent(in) :: from(3), to(3), spare(3)
        real(wp) :: q(4)

        real(wp) :: cosine, axis(3)

        cosine = dot_product(from, to)
        if (cosine < -1.0_wp + 1.0e-12_wp) then
            axis = spare - dot_product(spare, from) * from
            if (norm2(axis) < 1.0e-9_wp) then
                axis = cross(from, [1.0_wp, 0.0_wp, 0.0_wp])
                if (norm2(axis) < 1.0e-3_wp) axis = cross(from, [0.0_wp, 1.0_wp, 0.0_wp])
            end if
            q = [axis / norm2(axis), 0.0_wp]
            return
        end if
        q = [cross(from, to), 1.0_wp + cosine]
        q = q / norm2(q)
    end function between

    ! Der Anteil t (0 bis 1) der Drehung q, auf dem kürzeren Weg: slerp von „keine Drehung“ zu q.
    pure function partial(q, t) result(r)
        real(wp), intent(in) :: q(4), t
        real(wp) :: r(4)

        real(wp) :: length, angle, p(4)

        p = q
        if (p(4) < 0.0_wp) p = -p
        if (t >= 1.0_wp) then
            r = p
            return
        end if
        length = norm2(p(1:3))
        if (length < 1.0e-12_wp) then
            r = [0.0_wp, 0.0_wp, 0.0_wp, 1.0_wp]
            return
        end if
        angle = 2.0_wp * atan2(length, p(4))
        r = about(p(1:3) / length, angle * t)
    end function partial

    pure function as_matrix(q) result(m)
        real(wp), intent(in) :: q(4)
        real(wp) :: m(3, 3)

        m(1, :) = [1 - 2 * (q(2)**2 + q(3)**2), 2 * (q(1) * q(2) - q(3) * q(4)), 2 * (q(1) * q(3) + q(2) * q(4))]
        m(2, :) = [2 * (q(1) * q(2) + q(3) * q(4)), 1 - 2 * (q(1)**2 + q(3)**2), 2 * (q(2) * q(3) - q(1) * q(4))]
        m(3, :) = [2 * (q(1) * q(3) - q(2) * q(4)), 2 * (q(2) * q(3) + q(1) * q(4)), 1 - 2 * (q(1)**2 + q(2)**2)]
    end function as_matrix

end module reach
