! Area: animation
! Modultest des Mischkerns (src/scene/mix_programs.f90).
! 1. Bitgleichheit: Der unmittelbare Weg von pose_matrices ohne Mischprogramm (unten als old_pose_matrices, mit seinen
!    Helfern) ist das Orakel; pose_matrices (play_program und Kern) muss für erfundene Gerüste und Abläufe in jedem Fall
!    dieselben Bits liefern: Überblenden, gehaltener Stand. Einen zweiten Ablauf auf einem Teilbaum (samt Wechsel,
!    Lehnen und Zielen) rechnet das Orakel unmittelbar (layer_spec); layered_plan schreibt ihn als Maske und Neigen: So
!    bleibt geprüft, dass Masken und Neigen eines Animationsgraphen Bit für Bit wie dieser unmittelbare zweite Ablauf
!    mischen.
! 2. Die Schritte des Programms von Hand: mix bei vollem Gewicht, mask mit Ausnahme, add, tilt, leeres Programm, Grenzen.
program mix_programs_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: animation, only: rig, clip, channel, pose_matrices, sample_pose, slerp, &
        quaternion_matrix, matrix_quaternion, reset_skin_world, mix_plan, mix_work, run_mix, run_plan, reserve_mix, &
        play_program, &
        subtree_mask, PATH_TRANSLATION, PATH_ROTATION, PATH_SCALE, &
        MIX_POSE, MIX_MIX, MIX_MASK, MIX_ADD, MIX_TILT, MIX_REGISTERS, MIX_MASKS, MIX_STEPS
    use :: math3d, only: identity
    implicit none

    integer, parameter :: CASES = 4000
    ! Der zweite Ablauf auf einem Teilbaum (ohne eigenes Tempo).
    type :: layer_spec
        integer :: root = 0
        integer :: clip = 0
        real(c_float) :: time = 0.0_c_float
        integer :: from = 0
        real(c_float) :: from_time = 0.0_c_float
        real(c_float) :: mix = 1.0_c_float
        real(c_float) :: weight = 0.0_c_float
        real(c_float) :: pitch = 0.0_c_float
        real(c_float) :: lean = 0.0_c_float
    end type layer_spec
    integer :: failures = 0, compared = 0, case_index
    real :: noise

    call random_seed(put=[(17 + case_index, case_index = 1, 64)])
    ! Mit --bench: nur die Zeitmessung alter Weg gegen Kern, keine Prüfungen.
    if (command_argument_count() > 0) then
        call bench()
        stop
    end if
    do case_index = 1, CASES
        call compare_case(case_index)
    end do
    call check_steps()
    if (failures == 0) then
        print '(a, i0, a)', "mix_programs_check: ", compared, " Fälle bitgleich mit dem alten Weg"
        print '(a)', "mix_programs_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "mix_programs_check: ", failures, " Fehler"
        error stop 1
    end if

contains

    function chance() result(value)
        real(c_float) :: value

        call random_number(noise)
        value = real(noise, c_float)
    end function chance

    function pick(low, high) result(value)
        integer, intent(in) :: low, high
        integer :: value

        value = low + min(int(chance() * real(high - low + 1)), high - low)
    end function pick

    function unit_quaternion() result(q)
        real(c_float) :: q(4)

        q = [chance() - 0.5_c_float, chance() - 0.5_c_float, chance() - 0.5_c_float, chance() - 0.5_c_float]
        q = q / norm2(q)
    end function unit_quaternion

    ! Ein erfundenes Gerüst: Baum mit nodes Knoten, Ruhelage zufällig, clips Abläufe mit Kanälen für zufällige Knoten.
    subroutine make_rig(skeleton, nodes, clips)
        type(rig), intent(out) :: skeleton
        integer, intent(in) :: nodes, clips

        integer :: k, c, n, channels, keys, key
        real(c_float) :: t

        allocate (skeleton%parent(nodes), skeleton%names(nodes), skeleton%translation(3, nodes), &
                  skeleton%rotation(4, nodes), skeleton%scale(3, nodes))
        do k = 1, nodes
            skeleton%parent(k) = 0
            if (k > 1) skeleton%parent(k) = pick(0, k - 1)
            write (skeleton%names(k), '(a, i0)') "k", k
            skeleton%translation(:, k) = [chance(), chance(), chance()] - 0.5_c_float
            skeleton%rotation(:, k) = unit_quaternion()
            skeleton%scale(:, k) = 0.5_c_float + [chance(), chance(), chance()]
        end do
        allocate (skeleton%clips(clips))
        do c = 1, clips
            skeleton%clips(c)%name = "c"
            skeleton%clips(c)%duration = 0.5_c_float + chance()
            channels = pick(1, 2 * nodes)
            allocate (skeleton%clips(c)%channels(channels))
            do n = 1, channels
                associate (track => skeleton%clips(c)%channels(n))
                    track%node = pick(1, nodes)
                    track%path = pick(1, 3)
                    track%stepped = chance() < 0.1
                    keys = pick(1, 6)
                    allocate (track%times(keys))
                    if (track%path == PATH_ROTATION) then
                        allocate (track%values(4, keys))
                    else
                        allocate (track%values(3, keys))
                    end if
                    t = 0.0_c_float
                    do key = 1, keys
                        track%times(key) = t
                        t = t + skeleton%clips(c)%duration / real(keys, c_float)
                        if (track%path == PATH_ROTATION) then
                            track%values(:, key) = unit_quaternion()
                            if (key > 1 .and. chance() < 0.3) track%values(:, key) = track%values(:, key - 1)
                        else
                            track%values(:, key) = [chance(), chance(), chance()] * 2.0_c_float - 0.5_c_float
                        end if
                    end do
                end associate
            end do
        end do
    end subroutine make_rig

    subroutine compare_case(number)
        integer, intent(in) :: number

        type(rig) :: skeleton
        type(layer_spec) :: upper
        integer :: nodes, clip_index, from_clip, k
        real(c_float) :: time, from_time, share, held_share
        real(c_float), allocatable :: old(:, :, :), new(:, :, :), held(:, :, :)
        logical :: fading, layered, sourced

        nodes = pick(1, 24)
        call make_rig(skeleton, nodes, 4)
        clip_index = pick(0, 5)
        time = chance() * 1.6_c_float - 0.1_c_float
        fading = chance() < 0.6
        from_clip = pick(0, 4)
        from_time = chance() * 1.5_c_float
        share = chance() * 1.4_c_float - 0.2_c_float
        if (chance() < 0.15) share = 1.0_c_float
        if (chance() < 0.1) share = 0.0_c_float
        layered = chance() < 0.7
        upper = layer_spec()
        if (layered) then
            upper%root = pick(0, nodes + 1)
            upper%clip = pick(0, 4)
            upper%time = chance() * 1.5_c_float
            upper%from = pick(0, 4)
            upper%from_time = chance()
            upper%mix = chance() * 1.2_c_float
            upper%weight = chance() * 1.6_c_float - 0.3_c_float
            if (chance() < 0.2) upper%weight = 1.0_c_float
            if (chance() < 0.5) upper%pitch = chance() - 0.5_c_float
            if (chance() < 0.5) upper%lean = chance() - 0.5_c_float
        end if
        sourced = chance() < 0.25
        held_share = chance() * 1.2_c_float - 0.1_c_float
        allocate (held(4, 4, nodes))
        do k = 1, nodes
            held(:, :, k) = quaternion_matrix(unit_quaternion())
            held(1:3, 4, k) = [chance(), chance(), chance()]
            if (chance() < 0.3) held(1:3, 1, k) = -held(1:3, 1, k)
        end do
        allocate (old(4, 4, nodes), new(4, 4, nodes))

        ! Dieselben Aufrufformen wie clip_pose (mit und ohne Überblenden, zweitem Ablauf und Stand).
        if (fading .and. layered .and. sourced) then
            call old_pose_matrices(skeleton, clip_index, time, old, from_clip, from_time, share, upper=upper, source=held, &
                                   source_share=held_share)
            call layered_pose(skeleton, clip_index, time, new, from_clip, from_time, share, upper=upper, source=held, &
                               source_share=held_share)
        else if (fading .and. layered) then
            call old_pose_matrices(skeleton, clip_index, time, old, from_clip, from_time, share, upper=upper)
            call layered_pose(skeleton, clip_index, time, new, from_clip, from_time, share, upper=upper)
        else if (fading) then
            call old_pose_matrices(skeleton, clip_index, time, old, from_clip, from_time, share)
            call pose_matrices(skeleton, clip_index, time, new, from_clip, from_time, share)
        else if (layered .and. sourced) then
            call old_pose_matrices(skeleton, clip_index, time, old, upper=upper, source=held, source_share=held_share)
            call layered_pose(skeleton, clip_index, time, new, upper=upper, source=held, source_share=held_share)
        else if (layered) then
            call old_pose_matrices(skeleton, clip_index, time, old, upper=upper)
            call layered_pose(skeleton, clip_index, time, new, upper=upper)
        else
            call old_pose_matrices(skeleton, clip_index, time, old)
            call pose_matrices(skeleton, clip_index, time, new)
        end if
        call same_bits(reshape(old, [16, nodes]), reshape(new, [16, nodes]), number, "matrices")
    end subroutine compare_case

    subroutine same_bits(a, b, number, what)
        real(c_float), intent(in) :: a(:, :), b(:, :)
        integer, intent(in) :: number
        character(len=*), intent(in) :: what

        compared = compared + 1
        if (all(transfer(a, 0_c_int32_t, size(a)) == transfer(b, 0_c_int32_t, size(b)))) return
        failures = failures + 1
        if (failures <= 10) print '(a, i0, 3a, es14.6)', "mix_programs_check: Fall ", number, " (", what, &
            ") weicht ab, größter Unterschied", maxval(abs(a - b))
    end subroutine same_bits

    subroutine expect(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        failures = failures + 1
        print '(2a)', "mix_programs_check: ", message
    end subroutine expect

    ! Die Schritte von Hand an einem Gerüst aus drei Knoten (2 hängt an 1, 3 an 2) ohne Kanäle außer den gesetzten.
    subroutine check_steps()
        type(rig) :: skeleton
        type(mix_plan) :: plan
        type(mix_work) :: work
        real(c_float) :: masks(3, MIX_MASKS), m(4, 4, 3), rest(4, 4, 3), q(4)
        integer :: k

        call make_rig(skeleton, 3, 2)
        skeleton%parent = [0, 1, 2]
        do k = 1, 3
            skeleton%translation(:, k) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
            skeleton%rotation(:, k) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            skeleton%scale(:, k) = 1.0_c_float
        end do
        ! Ablauf 1: Knoten 2 auf (1, 0, 0) und um 90° um z; Ablauf 2: Knoten 2 auf (0, 0, 2).
        deallocate (skeleton%clips)
        allocate (skeleton%clips(2))
        call constant_clip(skeleton%clips(1), 2, [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                           [0.0_c_float, 0.0_c_float, sin(0.25_c_float * acos(-1.0_c_float)), &
                            cos(0.25_c_float * acos(-1.0_c_float))])
        call constant_clip(skeleton%clips(2), 2, [0.0_c_float, 0.0_c_float, 2.0_c_float], &
                           [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call reserve_mix(work, 3)
        masks = 0.0_c_float
        call pose_matrices(skeleton, 0, 0.0_c_float, rest)

        ! Leeres Programm: Ruhelage.
        call fresh_plan(plan)
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "leeres Programm ist nicht die Ruhelage")

        ! mix bei vollem Gewicht: genau b.
        call fresh_plan(plan)
        plan%player_clip(1:2) = [1, 2]
        call add(plan, MIX_POSE, 1, 1, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 2, 2, 0, 0, 0, 0)
        plan%ramp(1) = 1.0_c_float
        call add(plan, MIX_MIX, 3, 1, 2, 0, 1, 0)
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m(1:3, 4, 2) == [0.0_c_float, 1.0_c_float, 2.0_c_float]), "mix bei Gewicht 1 ist nicht b")
        ! Halbe Mischung: Ort in der Mitte.
        plan%ramp(1) = 0.5_c_float
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(abs(m(1:3, 4, 2) - [0.5_c_float, 1.0_c_float, 1.0_c_float]) < 1.0e-6), "mix bei 0,5 nicht in der Mitte")

        ! mask: Wurzel 2 ohne Teilbaum 3 nimmt b nur am Knoten 2.
        call subtree_mask(skeleton, 2, [3], masks(:, 1))
        call expect(all(masks(:, 1) == [0.0_c_float, 1.0_c_float, 0.0_c_float]), "Maske mit Ausnahme falsch")
        call subtree_mask(skeleton, 1, [integer ::], masks(:, 2))
        call expect(all(masks(:, 2) == 1.0_c_float), "Maske ab der Wurzel nimmt nicht alle")
        plan%steps = 2
        plan%ramp(2) = 1.0_c_float
        call add(plan, MIX_MASK, 1, 1, 2, 0, 2, 1)
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(abs(m(1:3, 4, 2) - [0.0_c_float, 1.0_c_float, 2.0_c_float]) < 1.0e-6), "mask am Knoten 2 falsch")
        ! Knoten 3 behält seinen Ort aus Ablauf 1 relativ zu 2 (Ruhelage (0, 1, 0)), also ohne die Drehung von 2.
        call expect(all(abs(m(1:3, 4, 3) - [0.0_c_float, 2.0_c_float, 2.0_c_float]) < 1.0e-6), "mask wirkt auf ausgenommenen Knoten")
        ! Gewicht 0: genau a.
        plan%ramp(2) = 0.0_c_float
        call run_plan(skeleton, plan, masks, work, m)
        call pose_matrices(skeleton, 1, 0.0_c_float, rest)
        call expect(all(m == rest), "mask bei Gewicht 0 ist nicht a")

        ! add: a = Ablauf 2, b = Ablauf 1, Bezug = Ruhelage: Ort (1,0,0) − (0,1,0) kommt zu (0,0,2), Drehung von 1 dazu.
        call fresh_plan(plan)
        plan%player_clip(1:2) = [1, 2]
        call add(plan, MIX_POSE, 1, 1, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 2, 2, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 3, 0, 0, 0, 0, 0)
        call add(plan, MIX_ADD, 4, 2, 1, 3, 0, 0)
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(abs(m(1:3, 4, 2) - [1.0_c_float, 0.0_c_float, 2.0_c_float]) < 1.0e-6), "add: Ort falsch")
        q = matrix_quaternion(m(1:3, 1:3, 2))
        call expect(abs(abs(q(3)) - sin(0.25_c_float * acos(-1.0_c_float))) < 1.0e-5, "add: Drehung falsch")
        ! add ohne Bezugsplatz (c = 0): Bezug ist die Ruhelage, also dasselbe wie mit dem Platz der Ruhelage.
        rest = m
        plan%op_c(4) = 0
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "add mit c = 0 ist nicht die Ruhelage als Bezug")
        plan%op_c(4) = 3
        ! Ergebnis aus einem genannten Platz statt dem des letzten Schritts.
        plan%output = 2
        call run_plan(skeleton, plan, masks, work, m)
        call pose_matrices(skeleton, 2, 0.0_c_float, rest)
        call expect(all(m == rest), "output nennt nicht den Platz des Ergebnisses")
        plan%output = 0
        ! add mit Gewicht 0 über Rampe: genau a.
        plan%ramp(1) = 0.0_c_float
        plan%op_ramp(4) = 1
        call run_plan(skeleton, plan, masks, work, m)
        call pose_matrices(skeleton, 2, 0.0_c_float, rest)
        call expect(all(m == rest), "add bei Gewicht 0 ist nicht a")

        ! mask und add dürfen in den Platz ihres Beitrags (und add in den der Bezugspose) schreiben; das Ergebnis ist
        ! Bit für Bit dasselbe wie mit einem freien Platz.
        call subtree_mask(skeleton, 2, [3], masks(:, 1))
        call fresh_plan(plan)
        plan%player_clip(1:2) = [1, 2]
        plan%ramp(1) = 0.5_c_float
        call add(plan, MIX_POSE, 1, 1, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 2, 2, 0, 0, 0, 0)
        call add(plan, MIX_MASK, 3, 1, 2, 0, 1, 1)
        call run_plan(skeleton, plan, masks, work, rest)
        plan%op_out(3) = 2
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "mask in den Platz von b")
        plan%op_out(3) = 3
        plan%op_mask(3) = 2
        plan%ramp(1) = 1.0_c_float
        call run_plan(skeleton, plan, masks, work, rest)
        plan%op_out(3) = 2
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "mask in den Platz von b, volles Gewicht")
        call fresh_plan(plan)
        plan%player_clip(1:2) = [1, 2]
        plan%ramp(1) = 0.5_c_float
        call add(plan, MIX_POSE, 1, 1, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 2, 2, 0, 0, 0, 0)
        call add(plan, MIX_POSE, 3, 0, 0, 0, 0, 0)
        call add(plan, MIX_ADD, 4, 2, 1, 3, 1, 1)
        call run_plan(skeleton, plan, masks, work, rest)
        plan%op_out(4) = 1
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "add in den Platz von b")
        plan%op_out(4) = 3
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(m == rest), "add in den Platz der Bezugspose")

        ! tilt: Zielen um 90° ab Knoten 2 dreht Knoten 3 um den Ort von 2 (Ruhelage: 2 bei (0,2,0), 3 bei (0,3,0);
        ! +z zeigt danach nach oben, +y nach -z).
        call fresh_plan(plan)
        call add(plan, MIX_POSE, 1, 0, 0, 0, 0, 0)
        plan%ramp(1) = 0.5_c_float * acos(-1.0_c_float)
        plan%mask_root(2) = 2
        call add(plan, MIX_TILT, 0, 0, 1, 0, 0, 2)
        call subtree_mask(skeleton, 2, [integer ::], masks(:, 2))
        call run_plan(skeleton, plan, masks, work, m)
        call expect(all(abs(m(1:3, 4, 3) - [0.0_c_float, 2.0_c_float, -1.0_c_float]) < 1.0e-6), "tilt: Knoten 3 falsch")
        call expect(all(abs(m(1:3, 4, 2) - [0.0_c_float, 2.0_c_float, 0.0_c_float]) < 1.0e-6), "tilt bewegt die Wurzel")

        ! Ungültige Plätze und Masken tun nichts, statt zu schreiben.
        call fresh_plan(plan)
        call add(plan, MIX_POSE, MIX_REGISTERS + 1, 1, 0, 0, 0, 0)
        call add(plan, MIX_MASK, 1, 1, 1, 0, 0, MIX_MASKS + 1)
        call run_plan(skeleton, plan, masks, work, m)
        call expect(size(plan%op_code) == MIX_STEPS, "Grenze der Schritte")
    end subroutine check_steps

    ! Ein leerer Plan mit lauter Nullen (mix_plan hat außer steps keine Vorgaben).
    subroutine fresh_plan(plan)
        type(mix_plan), intent(out) :: plan

        plan%op_code = 0
        plan%op_out = 0
        plan%op_a = 0
        plan%op_b = 0
        plan%op_c = 0
        plan%op_ramp = 0
        plan%op_mask = 0
        plan%player_clip = 0
        plan%player_time = 0.0_c_float
        plan%ramp = 0.0_c_float
        plan%mask_root = 0
        plan%output = 0
    end subroutine fresh_plan

    ! Zeit je Pose: alter Weg (old_pose_matrices, automatische Felder), Kern über pose_matrices (Felder je Aufruf)
    ! und Kern mit dauerhaften Feldern (so rechnet engine_mix), für eine Kette aus 60 Knoten mit 31 Schlüsseln je
    ! Kanal in vier Fällen. Kleinster von fünf Durchgängen.
    subroutine bench()
        integer, parameter :: NODES = 60, ROUNDS = 20000
        type(rig) :: skeleton
        type(layer_spec) :: upper
        type(mix_plan) :: plan
        type(mix_work) :: work
        real(c_float) :: m(4, 4, NODES), mask(NODES, 1), sink, time
        integer(8) :: start, finish, rate
        real(8) :: best(3)
        integer :: k, c, n, key, round, pass, way, kind
        character(len=6), parameter :: NAMES(4) = ["single", "fade  ", "layer ", "both  "]

        allocate (skeleton%parent(NODES), skeleton%names(NODES), skeleton%translation(3, NODES), &
                  skeleton%rotation(4, NODES), skeleton%scale(3, NODES), skeleton%clips(3))
        do k = 1, NODES
            skeleton%parent(k) = k - 1
            write (skeleton%names(k), '(a, i0)') "k", k
            skeleton%translation(:, k) = [0.0_c_float, 0.1_c_float, 0.0_c_float]
            skeleton%rotation(:, k) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            skeleton%scale(:, k) = 1.0_c_float
        end do
        do c = 1, 3
            skeleton%clips(c)%name = "c"
            skeleton%clips(c)%duration = 1.0_c_float
            allocate (skeleton%clips(c)%channels(3 * NODES))
            do n = 1, 3 * NODES
                associate (track => skeleton%clips(c)%channels(n))
                    track%node = (n - 1) / 3 + 1
                    track%path = mod(n - 1, 3) + 1
                    allocate (track%times(31))
                    if (track%path == PATH_ROTATION) then
                        allocate (track%values(4, 31))
                    else
                        allocate (track%values(3, 31))
                    end if
                    do key = 1, 31
                        track%times(key) = real(key - 1, c_float) / 30.0_c_float
                        if (track%path == PATH_ROTATION) then
                            track%values(:, key) = [sin(0.05_c_float * key + c), 0.0_c_float, 0.0_c_float, &
                                                    cos(0.05_c_float * key + c)]
                        else
                            track%values(:, key) = [0.01_c_float * key, 0.1_c_float, 1.0_c_float + 0.001_c_float * c]
                        end if
                    end do
                end associate
            end do
        end do
        upper = layer_spec()
        upper%root = 30
        upper%clip = 3
        upper%weight = 1.0_c_float
        upper%mix = 1.0_c_float
        call reserve_mix(work, NODES)
        sink = 0.0_c_float
        call system_clock(count_rate=rate)
        do kind = 1, 4
            best = huge(1.0d0)
            do pass = 1, 5
                do way = 1, 3
                    call system_clock(start)
                    do round = 1, ROUNDS
                        time = real(mod(round, 997), c_float) / 997.0_c_float
                        select case (way)
                        case (1)
                            select case (kind)
                            case (1)
                                call old_pose_matrices(skeleton, 1, time, m)
                            case (2)
                                call old_pose_matrices(skeleton, 1, time, m, 2, time, 0.5_c_float)
                            case (3)
                                call old_pose_matrices(skeleton, 1, time, m, upper=upper)
                            case default
                                call old_pose_matrices(skeleton, 1, time, m, 2, time, 0.5_c_float, upper=upper)
                            end select
                        case (2)
                            select case (kind)
                            case (1)
                                call pose_matrices(skeleton, 1, time, m)
                            case (2)
                                call pose_matrices(skeleton, 1, time, m, 2, time, 0.5_c_float)
                            case (3)
                                call layered_pose(skeleton, 1, time, m, upper=upper)
                            case default
                                call layered_pose(skeleton, 1, time, m, 2, time, 0.5_c_float, upper=upper)
                            end select
                        case default
                            select case (kind)
                            case (1)
                                call play_program(1, time, plan)
                            case (2)
                                call play_program(1, time, plan, 2, time, 0.5_c_float)
                            case (3)
                                call layered_plan(skeleton, 1, time, plan, mask, upper=upper)
                            case default
                                call layered_plan(skeleton, 1, time, plan, mask, 2, time, 0.5_c_float, upper=upper)
                            end select
                            call run_plan(skeleton, plan, mask, work, m)
                        end select
                        sink = sink + m(1, 4, NODES)
                    end do
                    call system_clock(finish)
                    best(way) = min(best(way), real(finish - start, 8) / real(rate, 8) / ROUNDS * 1.0d6)
                end do
            end do
            print '(a, a6, 3(a, f7.3), a)', "mix_programs_check: ", NAMES(kind), "  alt ", best(1), &
                " µs  pose_matrices ", best(2), " µs  Kern ", best(3), " µs je Pose"
        end do
        if (sink == -1.0_c_float) print *, sink
    end subroutine bench

    ! Der Stand von play mit dem zweiten Ablauf als Programm: Maske 1 ist sein Teilbaum, Rampe 3 sein Gewicht,
    ! Rampen 4 und 5 Lehnen und Zielen.
    pure subroutine layered_plan(skeleton, clip_index, time, plan, mask, from_clip, from_time, share, upper)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        type(mix_plan), intent(out) :: plan
        real(c_float), intent(inout) :: mask(:, :)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share
        type(layer_spec), intent(in), optional :: upper

        integer, parameter :: NO_EXCEPT(0) = 0
        logical :: rooted, masked

        call play_program(clip_index, time, plan, from_clip, from_time, share)
        if (.not. present(upper)) return
        rooted = upper%root >= 1 .and. upper%root <= size(skeleton%parent)
        if (.not. rooted .or. .not. upper%weight > 0.0_c_float) return
        masked = .false.
        plan%ramp(3) = upper%weight
        if (upper%clip > 0 .or. upper%from > 0) then
            call subtree_mask(skeleton, upper%root, NO_EXCEPT, mask(:, 1))
            plan%mask_root(1) = upper%root
            masked = .true.
            if (upper%clip > 0) then
                plan%player_clip(3) = upper%clip
                plan%player_time(3) = upper%time
                call add(plan, MIX_POSE, 2, 3, 0, 0, 0, 0)
                if (upper%from > 0 .and. upper%mix < 1.0_c_float) then
                    plan%player_clip(4) = upper%from
                    plan%player_time(4) = upper%from_time
                    plan%ramp(2) = upper%mix
                    call add(plan, MIX_POSE, 3, 4, 0, 0, 0, 0)
                    call add(plan, MIX_MIX, 2, 3, 2, 0, 2, 0)
                end if
            else
                plan%player_clip(4) = upper%from
                plan%player_time(4) = upper%from_time
                call add(plan, MIX_POSE, 2, 4, 0, 0, 0, 0)
            end if
            call add(plan, MIX_MASK, 1, 1, 2, 0, 3, 1)
        end if
        if (upper%lean /= 0.0_c_float .or. upper%pitch /= 0.0_c_float) then
            if (.not. masked) then
                call subtree_mask(skeleton, upper%root, NO_EXCEPT, mask(:, 1))
                plan%mask_root(1) = upper%root
            end if
            plan%ramp(4) = upper%lean
            plan%ramp(5) = upper%pitch
            call add(plan, MIX_TILT, 0, 0, 5, 3, 4, 1)
        end if
    end subroutine layered_plan

    ! pose_matrices mit dem zweiten Ablauf (layered_plan), Arbeitsfelder je Aufruf.
    pure subroutine layered_pose(skeleton, clip_index, time, matrices, from_clip, from_time, share, upper, source, &
                                 source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out) :: matrices(:, :, :)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share
        type(layer_spec), intent(in), optional :: upper
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        type(mix_plan) :: plan
        type(mix_work) :: work
        real(c_float) :: mask(size(skeleton%parent), 1)

        mask = 0.0_c_float
        call layered_plan(skeleton, clip_index, time, plan, mask, from_clip, from_time, share, upper)
        call reserve_mix(work, size(skeleton%parent))
        call run_plan(skeleton, plan, mask, work, matrices, source, source_share)
    end subroutine layered_pose

    pure subroutine add(plan, code, out, a, b, c, ramp, mask)
        type(mix_plan), intent(inout) :: plan
        integer, intent(in) :: code, out, a, b, c, ramp, mask

        plan%steps = plan%steps + 1
        plan%op_code(plan%steps) = code
        plan%op_out(plan%steps) = out
        plan%op_a(plan%steps) = a
        plan%op_b(plan%steps) = b
        plan%op_c(plan%steps) = c
        plan%op_ramp(plan%steps) = ramp
        plan%op_mask(plan%steps) = mask
    end subroutine add

    subroutine constant_clip(track, node, place, turn)
        type(clip), intent(out) :: track
        integer, intent(in) :: node
        real(c_float), intent(in) :: place(3), turn(4)

        track%name = "konstant"
        track%duration = 1.0_c_float
        allocate (track%channels(2))
        track%channels(1)%node = node
        track%channels(1)%path = PATH_TRANSLATION
        track%channels(1)%times = [0.0_c_float]
        track%channels(1)%values = reshape(place, [3, 1])
        track%channels(2)%node = node
        track%channels(2)%path = PATH_ROTATION
        track%channels(2)%times = [0.0_c_float]
        track%channels(2)%values = reshape(turn, [4, 1])
    end subroutine constant_clip

    ! ---- Der unmittelbare Weg von pose_matrices ohne Mischprogramm: Orakel der Bitgleichheit. ----

    pure subroutine old_pose_matrices(skeleton, clip_index, time, matrices, from_clip, from_time, share, upper, source, &
                                  source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out) :: matrices(:, :, :)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share
        type(layer_spec), intent(in), optional :: upper
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        real(c_float) :: translation(3, size(skeleton%parent)), rotation(4, size(skeleton%parent))
        real(c_float) :: scale(3, size(skeleton%parent)), local(4, 4)
        real(c_float) :: old_translation(3, size(skeleton%parent)), old_rotation(4, size(skeleton%parent))
        real(c_float) :: old_scale(3, size(skeleton%parent)), weight, arrived, axes(3, 3), source_determinant
        logical :: led(size(skeleton%parent))
        integer :: k, axis

        call sample_pose(skeleton, clip_index, time, translation, rotation, scale)
        if (present(from_clip) .and. present(from_time) .and. present(share)) then
            weight = min(max(share, 0.0_c_float), 1.0_c_float)
            if (weight < 1.0_c_float) then
                call sample_pose(skeleton, from_clip, from_time, old_translation, old_rotation, old_scale)
                translation = old_translation + weight * (translation - old_translation)
                scale = old_scale + weight * (scale - old_scale)
                do k = 1, size(skeleton%parent)
                    rotation(:, k) = slerp(old_rotation(:, k), rotation(:, k), weight)
                end do
            end if
        end if

        if (present(upper)) then
            if (upper%weight > 0.0_c_float .and. upper%root >= 1 .and. upper%root <= size(skeleton%parent) &
                .and. (upper%clip > 0 .or. upper%from > 0)) then
                ! Die Pose des zweiten Ablaufs: der neue, solange er noch einblendet gemischt mit dem vorigen.
                if (upper%clip > 0) then
                    call sample_pose(skeleton, upper%clip, upper%time, old_translation, old_rotation, old_scale)
                    if (upper%from > 0 .and. upper%mix < 1.0_c_float) &
                        call old_mix_from(skeleton, upper%from, upper%from_time, upper%mix, old_translation, old_rotation, &
                                      old_scale)
                else
                    call sample_pose(skeleton, upper%from, upper%from_time, old_translation, old_rotation, old_scale)
                end if
                ! Geführt sind der Knoten root und alle unter ihm; Eltern stehen vor ihren Kindern.
                weight = min(upper%weight, 1.0_c_float)
                do k = 1, size(skeleton%parent)
                    led(k) = k == upper%root
                    if (skeleton%parent(k) > 0) led(k) = led(k) .or. led(skeleton%parent(k))
                    if (.not. led(k)) cycle
                    translation(:, k) = translation(:, k) + weight * (old_translation(:, k) - translation(:, k))
                    scale(:, k) = scale(:, k) + weight * (old_scale(:, k) - scale(:, k))
                    rotation(:, k) = slerp(rotation(:, k), old_rotation(:, k), weight)
                end do
            end if
        end if

        ! Aus einem gehaltenen Stand heraus: je Knoten dessen Verschiebung, Drehung und Größe, gemischt mit dem,
        ! was die Abläufe ergeben haben.
        arrived = 1.0_c_float
        if (present(source) .and. present(source_share)) then
            arrived = min(max(source_share, 0.0_c_float), 1.0_c_float)
            if (arrived < 1.0_c_float .and. size(source, 3) >= size(skeleton%parent)) then
                do k = 1, size(skeleton%parent)
                    do axis = 1, 3
                        old_scale(axis, k) = norm2(source(1:3, axis, k))
                        axes(:, axis) = source(1:3, axis, k) / max(old_scale(axis, k), 1.0e-12_c_float)
                    end do
                    ! Eine Spiegelung trägt eine negative Größe, wie sie node_pose aus einer Knotenmatrix gewinnt.
                    ! Ohne das Vorzeichen stünde die Größe dieser Achse auf +1, das Ziel aber auf -1; bei Anteil 0,5
                    ! wäre sie null, das Netz flach und die Normalen singulär.
                    source_determinant = axes(1, 1) * (axes(2, 2) * axes(3, 3) - axes(2, 3) * axes(3, 2)) &
                                         - axes(1, 2) * (axes(2, 1) * axes(3, 3) - axes(2, 3) * axes(3, 1)) &
                                         + axes(1, 3) * (axes(2, 1) * axes(3, 2) - axes(2, 2) * axes(3, 1))
                    if (source_determinant < 0.0_c_float) then
                        old_scale(1, k) = -old_scale(1, k)
                        axes(:, 1) = -axes(:, 1)
                    end if
                    translation(:, k) = source(1:3, 4, k) + arrived * (translation(:, k) - source(1:3, 4, k))
                    scale(:, k) = old_scale(:, k) + arrived * (scale(:, k) - old_scale(:, k))
                    rotation(:, k) = slerp(matrix_quaternion(axes), rotation(:, k), arrived)
                end do
            else
                arrived = 1.0_c_float
            end if
        end if

        do k = 1, size(skeleton%parent)
            ! Verschiebung * Drehung * Skalierung.
            local = quaternion_matrix(rotation(:, k))
            local(1:3, 1) = local(1:3, 1) * scale(1, k)
            local(1:3, 2) = local(1:3, 2) * scale(2, k)
            local(1:3, 3) = local(1:3, 3) * scale(3, k)
            local(1:3, 4) = translation(:, k)
            if (skeleton%parent(k) > 0) then
                matrices(:, :, k) = matmul(matrices(:, :, skeleton%parent(k)), local)
            else
                matrices(:, :, k) = local
            end if
        end do

        if (present(upper)) then
            if (upper%lean /= 0.0_c_float .and. upper%weight > 0.0_c_float .and. upper%root >= 1 &
                .and. upper%root <= size(skeleton%parent)) &
                call old_lean_over(skeleton, upper%root, arrived * min(upper%weight, 1.0_c_float) * upper%lean, matrices)
            if (upper%pitch /= 0.0_c_float .and. upper%weight > 0.0_c_float .and. upper%root >= 1 &
                .and. upper%root <= size(skeleton%parent)) &
                call old_tilt(skeleton, upper%root, arrived * min(upper%weight, 1.0_c_float) * upper%pitch, matrices)
        end if
        call reset_skin_world(skeleton, matrices)
    end subroutine old_pose_matrices

    pure subroutine old_tilt(skeleton, root, angle, matrices)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: root
        real(c_float), intent(in) :: angle
        real(c_float), intent(inout) :: matrices(:, :, :)

        real(c_float) :: turn(4, 4), pivot(3)
        logical :: below(size(skeleton%parent))
        integer :: node

        pivot = matrices(1:3, 4, root)
        turn = identity()
        turn(2, 2) = cos(angle)
        turn(3, 2) = -sin(angle)
        turn(2, 3) = sin(angle)
        turn(3, 3) = cos(angle)
        turn(1:3, 4) = pivot - matmul(turn(1:3, 1:3), pivot)
        do node = 1, size(skeleton%parent)
            below(node) = node == root
            if (skeleton%parent(node) > 0) below(node) = below(node) .or. below(skeleton%parent(node))
            if (below(node)) matrices(:, :, node) = matmul(turn, matrices(:, :, node))
        end do
    end subroutine old_tilt

    pure subroutine old_lean_over(skeleton, root, angle, matrices)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: root
        real(c_float), intent(in) :: angle
        real(c_float), intent(inout) :: matrices(:, :, :)

        real(c_float) :: turn(4, 4), pivot(3)
        logical :: below(size(skeleton%parent))
        integer :: node

        pivot = matrices(1:3, 4, root)
        turn = identity()
        ! Das Modell blickt entlang +z, oben ist +y: Seine rechte Seite liegt bei -x. Eine Drehung um +z im
        ! Gegenuhrzeigersinn bringt, was über dem Knoten liegt, nach -x.
        turn(1, 1) = cos(angle)
        turn(2, 1) = sin(angle)
        turn(1, 2) = -sin(angle)
        turn(2, 2) = cos(angle)
        turn(1:3, 4) = pivot - matmul(turn(1:3, 1:3), pivot)
        do node = 1, size(skeleton%parent)
            below(node) = node == root
            if (skeleton%parent(node) > 0) below(node) = below(node) .or. below(skeleton%parent(node))
            if (below(node)) matrices(:, :, node) = matmul(turn, matrices(:, :, node))
        end do
    end subroutine old_lean_over

    pure subroutine old_mix_from(skeleton, other, other_time, part, translation, rotation, scale)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: other
        real(c_float), intent(in) :: other_time, part
        real(c_float), intent(inout) :: translation(:, :), rotation(:, :), scale(:, :)

        real(c_float) :: t(3, size(skeleton%parent)), r(4, size(skeleton%parent)), s(3, size(skeleton%parent))
        integer :: node

        call sample_pose(skeleton, other, other_time, t, r, s)
        translation = t + part * (translation - t)
        scale = s + part * (scale - s)
        do node = 1, size(skeleton%parent)
            rotation(:, node) = slerp(r(:, node), rotation(:, node), part)
        end do
    end subroutine old_mix_from

end program mix_programs_check
