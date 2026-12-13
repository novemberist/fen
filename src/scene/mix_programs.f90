! Der Mischkern. Ein Mischprogramm besteht aus Spielern (Ablauf und Zeit), Rampen (Gewichte), Masken (Gewicht je
! Knoten) und Schritten, die Posen in Plätze rechnen und mischen; das Ergebnis geht durch gehaltenen Stand,
! Elternkette und Neigen. play_program übersetzt den Stand von play (Überblenden) in ein solches
! Programm, sodass es nur einen Weg zum Mischen gibt (Masken und Neigen kommen aus Animationsgraphen).
! Rein und ohne automatische Felder: Alle Zwischenposen liegen in mix_work, das der Aufrufer einmal anlegt (je Thread
! in engine_mix). Jede Figur schreibt nur in ihre eigenen Matrizen; das Ergebnis hängt nicht von der Zahl der Threads ab.
submodule (animation) mix_programs
    implicit none

contains

    pure module subroutine reserve_mix(work, nodes)
        type(mix_work), intent(inout) :: work
        integer, intent(in) :: nodes

        integer :: room

        if (allocated(work%translation)) then
            if (size(work%translation, 2) >= nodes) return
            deallocate (work%translation, work%rotation, work%scale)
        end if
        room = max(nodes, 1)
        allocate (work%translation(3, room, MIX_REGISTERS), work%rotation(4, room, MIX_REGISTERS), &
                  work%scale(3, room, MIX_REGISTERS))
    end subroutine reserve_mix

    pure module subroutine subtree_mask(skeleton, root, except, weights)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: root
        integer, intent(in) :: except(:)
        real(c_float), intent(out) :: weights(:)

        integer :: k, e, nodes

        nodes = size(skeleton%parent)
        weights = 0.0_c_float
        if (root < 1 .or. root > nodes) return
        ! Eltern stehen vor ihren Kindern: Ein Knoten gehört dazu, wenn er die Wurzel ist oder sein Elternknoten dazu
        ! gehört; ein ausgenommener Knoten nimmt seinen Teilbaum mit, weil seine Kinder ihn als Eltern sehen.
        do k = 1, nodes
            if (k == root) then
                weights(k) = 1.0_c_float
            else if (skeleton%parent(k) > 0) then
                weights(k) = weights(skeleton%parent(k))
            end if
            do e = 1, size(except)
                if (except(e) == k) weights(k) = 0.0_c_float
            end do
        end do
    end subroutine subtree_mask

    pure module subroutine play_program(clip_index, time, plan, from_clip, from_time, share)
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        type(mix_plan), intent(out) :: plan
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share

        real(c_float) :: weight

        ! Spieler 1 ist der Grundablauf, Platz 1 trägt das Ergebnis.
        plan%player_clip(1) = clip_index
        plan%player_time(1) = time
        call add_step(plan, MIX_POSE, 1, 1, 0, 0)
        if (present(from_clip) .and. present(from_time) .and. present(share)) then
            ! Überblenden: Spieler 2 ist der vorige Ablauf, Rampe 1 der geglättete Anteil (bei vollem Anteil gar
            ! nicht gemischt).
            weight = min(max(share, 0.0_c_float), 1.0_c_float)
            if (weight < 1.0_c_float) then
                plan%player_clip(2) = from_clip
                plan%player_time(2) = from_time
                plan%ramp(1) = weight
                call add_step(plan, MIX_POSE, 2, 2, 0, 0)
                call add_step(plan, MIX_MIX, 1, 2, 1, 1)
            end if
        end if
    end subroutine play_program

    ! Hängt einen Schritt an (out, a, b, Rampe, Maske, c; ohne Angabe 0).
    pure subroutine add_step(plan, code, out, a, b, ramp, mask, c)
        type(mix_plan), intent(inout) :: plan
        integer, intent(in) :: code, out, a, b, ramp
        integer, intent(in), optional :: mask, c

        plan%steps = plan%steps + 1
        plan%op_code(plan%steps) = code
        plan%op_out(plan%steps) = out
        plan%op_a(plan%steps) = a
        plan%op_b(plan%steps) = b
        plan%op_c(plan%steps) = 0
        if (present(c)) plan%op_c(plan%steps) = c
        plan%op_ramp(plan%steps) = ramp
        plan%op_mask(plan%steps) = 0
        if (present(mask)) plan%op_mask(plan%steps) = mask
    end subroutine add_step

    pure module subroutine run_plan(skeleton, plan, masks, work, matrices, source, source_share)
        type(rig), intent(in) :: skeleton
        type(mix_plan), intent(in) :: plan
        real(c_float), intent(in) :: masks(:, :)
        type(mix_work), intent(inout) :: work
        real(c_float), intent(out) :: matrices(:, :, :)
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        call run_mix(skeleton, plan%steps, plan%output, plan%op_code, plan%op_out, plan%op_a, plan%op_b, plan%op_c, plan%op_ramp, &
                     plan%op_mask, plan%player_clip, plan%player_time, plan%ramp, masks, plan%mask_root, work, matrices, &
                     source, source_share)
    end subroutine run_plan

    pure module subroutine run_mix(skeleton, steps, output, op_code, op_out, op_a, op_b, op_c, op_ramp, op_mask, &
                                   player_clip, player_time, ramp, masks, mask_root, work, matrices, &
                                   source, source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: steps, output
        integer, intent(in) :: op_code(:), op_out(:), op_a(:), op_b(:), op_c(:), op_ramp(:), op_mask(:)
        integer, intent(in) :: player_clip(:)
        real(c_float), intent(in) :: player_time(:), ramp(:), masks(:, :)
        integer, intent(in) :: mask_root(:)
        type(mix_work), intent(inout) :: work
        real(c_float), intent(out) :: matrices(:, :, :)
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        ! Die Plätze gehen als zusammenhängende Felder in den Kern: So rechnet der Übersetzer die Adressen nicht je
        ! Zugriff über die Komponenten von work (gemessen: der Weg über work wäre 5 bis 12 % langsamer).
        call run_core(skeleton, steps, output, op_code, op_out, op_a, op_b, op_c, op_ramp, op_mask, player_clip, &
                      player_time, ramp, masks, mask_root, work%translation, work%rotation, work%scale, &
                      matrices, source, source_share)
    end subroutine run_mix

    pure subroutine run_core(skeleton, steps, output, op_code, op_out, op_a, op_b, op_c, op_ramp, op_mask, &
                             player_clip, player_time, ramp, masks, mask_root, pt, pr, ps, matrices, &
                             source, source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: steps, output
        integer, intent(in) :: op_code(:), op_out(:), op_a(:), op_b(:), op_c(:), op_ramp(:), op_mask(:)
        integer, intent(in) :: player_clip(:)
        real(c_float), intent(in) :: player_time(:), ramp(:), masks(:, :)
        integer, intent(in) :: mask_root(:)
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        real(c_float), intent(out) :: matrices(:, :, :)
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        real(c_float) :: local(4, 4), axes(3, 3), held_scale(3), arrived, source_determinant, weight, angle
        integer :: nodes, s, k, axis, r, root

        nodes = size(skeleton%parent)
        r = 0
        do s = 1, steps
            select case (op_code(s))
            case (MIX_POSE)
                call pose_step(skeleton, pt, pr, ps, nodes, op_out(s), op_a(s), player_clip, player_time)
                r = op_out(s)
            case (MIX_MIX)
                call mix_step(pt, pr, ps, nodes, op_out(s), op_a(s), op_b(s), value_of(ramp, op_ramp(s)))
                r = op_out(s)
            case (MIX_MASK)
                call mask_step(pt, pr, ps, nodes, op_out(s), op_a(s), op_b(s), value_of(ramp, op_ramp(s)), &
                               masks, op_mask(s))
                r = op_out(s)
            case (MIX_ADD)
                call add_pose_step(skeleton, pt, pr, ps, nodes, op_out(s), op_a(s), op_b(s), op_c(s), value_of(ramp, op_ramp(s)), &
                                   masks, op_mask(s))
                r = op_out(s)
            end select
        end do
        ! Das Ergebnis: der genannte Platz, sonst der des letzten Schritts, der kein tilt ist.
        if (output >= 1 .and. output <= MIX_REGISTERS) r = output
        if (r < 1) then
            ! Ohne Schritt: die Ruhelage, wie der Ablauf 0.
            r = 1
            call pose_step(skeleton, pt, pr, ps, nodes, r, 0, player_clip, player_time)
        end if

        ! Aus einem gehaltenen Stand heraus: je Knoten dessen Verschiebung, Drehung und Größe, gemischt mit dem,
        ! was das Programm ergeben hat.
        arrived = 1.0_c_float
        if (present(source) .and. present(source_share)) then
            arrived = min(max(source_share, 0.0_c_float), 1.0_c_float)
            if (arrived < 1.0_c_float .and. size(source, 3) >= nodes) then
                do k = 1, nodes
                    do axis = 1, 3
                        held_scale(axis) = norm2(source(1:3, axis, k))
                        axes(:, axis) = source(1:3, axis, k) / max(held_scale(axis), 1.0e-12_c_float)
                    end do
                    ! Eine Spiegelung trägt eine negative Größe, wie sie node_pose aus einer Knotenmatrix gewinnt.
                    ! Ohne das Vorzeichen stünde die Größe dieser Achse auf +1, das Ziel aber auf -1; bei Anteil 0,5
                    ! wäre sie null, das Netz flach und die Normalen singulär.
                    source_determinant = axes(1, 1) * (axes(2, 2) * axes(3, 3) - axes(2, 3) * axes(3, 2)) &
                                         - axes(1, 2) * (axes(2, 1) * axes(3, 3) - axes(2, 3) * axes(3, 1)) &
                                         + axes(1, 3) * (axes(2, 1) * axes(3, 2) - axes(2, 2) * axes(3, 1))
                    if (source_determinant < 0.0_c_float) then
                        held_scale(1) = -held_scale(1)
                        axes(:, 1) = -axes(:, 1)
                    end if
                    pt(:, k, r) = source(1:3, 4, k) + arrived * (pt(:, k, r) - source(1:3, 4, k))
                    ps(:, k, r) = held_scale + arrived * (ps(:, k, r) - held_scale)
                    pr(:, k, r) = slerp(matrix_quaternion(axes), pr(:, k, r), arrived)
                end do
            else
                arrived = 1.0_c_float
            end if
        end if

        do k = 1, nodes
            ! Verschiebung * Drehung * Skalierung.
            local = quaternion_matrix(pr(:, k, r))
            local(1:3, 1) = local(1:3, 1) * ps(1, k, r)
            local(1:3, 2) = local(1:3, 2) * ps(2, k, r)
            local(1:3, 3) = local(1:3, 3) * ps(3, k, r)
            local(1:3, 4) = pt(:, k, r)
            if (skeleton%parent(k) > 0) then
                matrices(:, :, k) = matmul(matrices(:, :, skeleton%parent(k)), local)
            else
                matrices(:, :, k) = local
            end if
        end do

        ! Neigen nach der Elternkette, in der Folge der Schritte: erst zur Seite (Rampe op_ramp), dann nach oben
        ! (Rampe op_b), mit dem Gewicht der Rampe op_c (0: 1); op_a und op_out zählen hier nicht.
        do s = 1, steps
            if (op_code(s) /= MIX_TILT) cycle
            if (op_mask(s) < 1 .or. op_mask(s) > min(size(masks, 2), size(mask_root))) cycle
            root = mask_root(op_mask(s))
            if (root < 1 .or. root > nodes) cycle
            weight = value_of(ramp, op_c(s))
            if (.not. weight > 0.0_c_float) cycle
            angle = ramp_or_zero(ramp, op_ramp(s))
            if (angle /= 0.0_c_float) call turn_masked(matrices, nodes, root, arrived * min(weight, 1.0_c_float) * angle, &
                                                       masks(:, op_mask(s)), .true.)
            angle = ramp_or_zero(ramp, op_b(s))
            if (angle /= 0.0_c_float) call turn_masked(matrices, nodes, root, arrived * min(weight, 1.0_c_float) * angle, &
                                                       masks(:, op_mask(s)), .false.)
        end do
        call reset_skin_world(skeleton, matrices)

    end subroutine run_core

    ! Wirksamer Wert einer Rampe; 0 ist das Gewicht 1.
    pure function value_of(ramp, number) result(value)
        real(c_float), intent(in) :: ramp(:)
        integer, intent(in) :: number
        real(c_float) :: value

        value = 1.0_c_float
        if (number >= 1 .and. number <= size(ramp)) value = ramp(number)
    end function value_of

    ! Wert einer Rampe für Winkel; ohne Rampe 0.
    pure function ramp_or_zero(ramp, number) result(value)
        real(c_float), intent(in) :: ramp(:)
        integer, intent(in) :: number
        real(c_float) :: value

        value = 0.0_c_float
        if (number >= 1 .and. number <= size(ramp)) value = ramp(number)
    end function ramp_or_zero

    ! Ob ein Platz gültig ist.
    pure function usable(place) result(fine)
        integer, intent(in) :: place
        logical :: fine

        fine = place >= 1 .and. place <= MIX_REGISTERS
    end function usable

    ! Platz out ← Pose des Spielers player (0 oder unbekannt: Ruhelage).
    pure subroutine pose_step(skeleton, pt, pr, ps, nodes, out, player, player_clip, player_time)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        integer, intent(in) :: nodes, out, player
        integer, intent(in) :: player_clip(:)
        real(c_float), intent(in) :: player_time(:)

        integer :: clip_index
        real(c_float) :: at

        if (.not. usable(out)) return
        clip_index = 0
        at = 0.0_c_float
        if (player >= 1 .and. player <= min(size(player_clip), size(player_time))) then
            clip_index = player_clip(player)
            at = player_time(player)
        end if
        call sample_pose(skeleton, clip_index, at, pt(:, :nodes, out), pr(:, :nodes, out), &
                         ps(:, :nodes, out))
    end subroutine pose_step

    ! Kopiert Platz from nach Platz out.
    pure subroutine copy_place(pt, pr, ps, nodes, out, from)
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        integer, intent(in) :: nodes, out, from

        integer :: node, i

        if (out == from) return
        ! Einzeln statt als Ausschnitt: Ziel und Quelle liegen im selben Feld, ein Ausschnitt legte eine Kopie an.
        do concurrent (node = 1:nodes)
            do i = 1, 3
                pt(i, node, out) = pt(i, node, from)
                ps(i, node, out) = ps(i, node, from)
            end do
            do i = 1, 4
                pr(i, node, out) = pr(i, node, from)
            end do
        end do
    end subroutine copy_place

    ! out ← a gemischt mit b zum Anteil w (auf 0 bis 1 begrenzt); bei vollem Anteil genau b. So rechnet das
    ! Überblenden (a der vorige Ablauf).
    pure subroutine mix_step(pt, pr, ps, nodes, out, a, b, value)
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        integer, intent(in) :: nodes, out, a, b
        real(c_float), intent(in) :: value

        real(c_float) :: w, turn(4)
        integer :: node, i

        if (.not. (usable(out) .and. usable(a) .and. usable(b))) return
        w = min(max(value, 0.0_c_float), 1.0_c_float)
        if (.not. w < 1.0_c_float) then
            call copy_place(pt, pr, ps, nodes, out, b)
            return
        end if
        ! Je Zahl ausgeschrieben (dieselben Ausdrücke je Element): Ein Ausschnitt mit Ziel und Quellen im selben Feld
        ! legte je Knoten eine Kopie an (gemessen: das Überblenden wäre so 9 %, beides 31 % langsamer).
        do concurrent (node = 1:nodes)
            turn = slerp(pr(:, node, a), pr(:, node, b), w)
            do i = 1, 3
                pt(i, node, out) = pt(i, node, a) + w * (pt(i, node, b) - pt(i, node, a))
                ps(i, node, out) = ps(i, node, a) + w * (ps(i, node, b) - ps(i, node, a))
            end do
            do i = 1, 4
                pr(i, node, out) = turn(i)
            end do
        end do
    end subroutine mix_step

    ! out ← a, in den Knoten der Maske gemischt mit b zum Anteil w mal Gewicht der Maske (w höchstens 1, bei
    ! w ≤ 0 nichts). Je Knoten gerechnet: out darf auch der Platz von b sein; eine Kopie von a vorab überschriebe
    ! sonst den Beitrag, bevor er gelesen ist.
    pure subroutine mask_step(pt, pr, ps, nodes, out, a, b, value, masks, mask)
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        integer, intent(in) :: nodes, out, a, b, mask
        real(c_float), intent(in) :: value, masks(:, :)

        real(c_float) :: w, part, turn(4)
        integer :: node, i

        if (.not. (usable(out) .and. usable(a) .and. usable(b))) return
        w = min(value, 1.0_c_float)
        if (mask < 1 .or. mask > size(masks, 2) .or. .not. w > 0.0_c_float) then
            call copy_place(pt, pr, ps, nodes, out, a)
            return
        end if
        do concurrent (node = 1:nodes)
            if (.not. masks(node, mask) > 0.0_c_float) then
                if (out /= a) then
                    do i = 1, 3
                        pt(i, node, out) = pt(i, node, a)
                        ps(i, node, out) = ps(i, node, a)
                    end do
                    do i = 1, 4
                        pr(i, node, out) = pr(i, node, a)
                    end do
                end if
                cycle
            end if
            part = w * masks(node, mask)
            turn = slerp(pr(:, node, a), pr(:, node, b), part)
            do i = 1, 3
                pt(i, node, out) = pt(i, node, a) + part * (pt(i, node, b) - pt(i, node, a))
                ps(i, node, out) = ps(i, node, a) + part * (ps(i, node, b) - ps(i, node, a))
            end do
            do i = 1, 4
                pr(i, node, out) = turn(i)
            end do
        end do
    end subroutine mask_step

    ! out ← a plus w mal Unterschied von b gegen die Bezugspose c, in den Knoten der Maske (0: alle). Ort
    ! a + w·(b − c), Größe a · (1 + w·(b/c − 1)), Drehung slerp(1, b·c⁻¹, w) · a; c = 0 ist die Ruhelage.
    ! Je Knoten gerechnet: out darf auch der Platz von b oder c sein; jeder Knoten liest seine Quellen, bevor er
    ! schreibt.
    pure subroutine add_pose_step(skeleton, pt, pr, ps, nodes, out, a, b, c, value, masks, mask)
        type(rig), intent(in) :: skeleton
        real(c_float), intent(inout), contiguous :: pt(:, :, :), pr(:, :, :), ps(:, :, :)
        integer, intent(in) :: nodes, out, a, b, c, mask
        real(c_float), intent(in) :: value, masks(:, :)

        real(c_float), parameter :: SAME(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        real(c_float) :: part, ratio(3), change(4), reference(4), base_place(3), base_size(3)
        integer :: node, axis
        logical :: everywhere

        if (.not. (usable(out) .and. usable(a) .and. usable(b))) return
        if (c /= 0 .and. .not. usable(c)) return
        everywhere = mask < 1 .or. mask > size(masks, 2)
        do concurrent (node = 1:nodes)
            part = value
            if (.not. everywhere) part = value * masks(node, mask)
            if (part /= 0.0_c_float) then
                ! Bezugspose c, ohne c die Ruhelage des Gerüsts.
                if (c == 0) then
                    base_place = skeleton%translation(:, node)
                    base_size = skeleton%scale(:, node)
                    reference = skeleton%rotation(:, node)
                else
                    base_place = pt(:, node, c)
                    base_size = ps(:, node, c)
                    reference = pr(:, node, c)
                end if
                do axis = 1, 3
                    pt(axis, node, out) = pt(axis, node, a) + part * (pt(axis, node, b) - base_place(axis))
                    ratio(axis) = 1.0_c_float
                    if (abs(base_size(axis)) > 1.0e-12_c_float) ratio(axis) = ps(axis, node, b) / base_size(axis)
                    ps(axis, node, out) = ps(axis, node, a) * (1.0_c_float + part * (ratio(axis) - 1.0_c_float))
                end do
                change = turn_product(pr(:, node, b), [-reference(1:3), reference(4)])
                change = slerp(SAME, change, part)
                change = turn_product(change, pr(:, node, a))
                change = change / norm2(change)
                do axis = 1, 4
                    pr(axis, node, out) = change(axis)
                end do
            else if (out /= a) then
                do axis = 1, 3
                    pt(axis, node, out) = pt(axis, node, a)
                    ps(axis, node, out) = ps(axis, node, a)
                end do
                do axis = 1, 4
                    pr(axis, node, out) = pr(axis, node, a)
                end do
            end if
        end do
    end subroutine add_pose_step

    ! Dreht die Knoten der Maske um den Ort von root: zur Seite (side, um die Längsachse +z, positiv zur rechten
    ! Seite der Figur, also -x) oder nach oben (um die Querachse x).
    pure subroutine turn_masked(matrices, nodes, root, turn_angle, weights, side)
        real(c_float), intent(inout) :: matrices(:, :, :)
        integer, intent(in) :: nodes, root
        real(c_float), intent(in) :: turn_angle, weights(:)
        logical, intent(in) :: side

        real(c_float) :: turn(4, 4), pivot(3)
        integer :: node

        pivot = matrices(1:3, 4, root)
        turn = identity()
        if (side) then
            ! Das Modell blickt entlang +z, oben ist +y: Seine rechte Seite liegt bei -x. Eine Drehung um +z im
            ! Gegenuhrzeigersinn bringt, was über dem Knoten liegt, nach -x.
            turn(1, 1) = cos(turn_angle)
            turn(2, 1) = sin(turn_angle)
            turn(1, 2) = -sin(turn_angle)
            turn(2, 2) = cos(turn_angle)
        else
            turn(2, 2) = cos(turn_angle)
            turn(3, 2) = -sin(turn_angle)
            turn(2, 3) = sin(turn_angle)
            turn(3, 3) = cos(turn_angle)
        end if
        turn(1:3, 4) = pivot - matmul(turn(1:3, 1:3), pivot)
        do node = 1, nodes
            if (weights(node) > 0.0_c_float) matrices(:, :, node) = matmul(turn, matrices(:, :, node))
        end do
    end subroutine turn_masked

    ! Produkt zweier Quaternionen (x, y, z, w): erst q, dann p angewandt ergibt p·q.
    pure function turn_product(p, q) result(r)
        real(c_float), intent(in) :: p(4), q(4)
        real(c_float) :: r(4)

        r(1) = p(4) * q(1) + p(1) * q(4) + p(2) * q(3) - p(3) * q(2)
        r(2) = p(4) * q(2) - p(1) * q(3) + p(2) * q(4) + p(3) * q(1)
        r(3) = p(4) * q(3) + p(1) * q(2) - p(2) * q(1) + p(3) * q(4)
        r(4) = p(4) * q(4) - p(1) * q(1) - p(2) * q(2) - p(3) * q(3)
    end function turn_product

end submodule mix_programs
