! Area: animation
! Abläufe spiegeln (src/scene/clip_mirror.f90, über apply_clip_edits in src/scene/clip_edits.f90) gegen die Rechnung.
! Ein Gerüst von Hand mit Paaren nach allen eingebauten Regeln (Arm links/rechts, Bein links/rechts, Hand.L/Hand.R,
! Bip01 L Thigh/Bip01 R Thigh) und Knoten ohne Partner (Becken, Rumpf, Kopf); Ruhelage spiegelgleich, die Arme mit
! schräger Ruhedrehung. Ein unsymmetrischer Ablauf „Lehnen rechts“ (Becken wandert in x und z und dreht sich, rechter
! Arm hebt sich, Hand, Bein, Biped-Schenkel, Kopf dreht sich) mit Ereignissen „Schritt links“ und „Schritt“.
! Geprüft: Namensregeln und Paare (auch Mixamo, Unreal, Vorsilben L_/l_/„L “, doppelte Namen, eigene Regeln ersetzen die
! eingebauten); Weltlage jedes Knotens im gespiegelten Ablauf = Spiegelbild seines Partners im Original an 61 Zeiten
! (< 1e-5 m, 0,01 Grad; Drehung relativ zur Ruhelage), über die Pose der Engine (pose_matrices); zweimal gespiegelt =
! Original Bit für Bit; relativ zur Ruhelage (Mittelknoten mit gekippten Achsen, Biped-artiges Gerüst mit x entlang des
! Knochens und Paaren 175 bis 180 Grad neben dem Spiegelbild, unsymmetrische Ruhelage 2 mm/1 Grad); Ablehnung mit Namen
! (Waffe mit Kanal unter der Hand, seitlicher Knoten ohne Partner, Paar unter Eltern, die keine Partner sind);
! Größenkanal; mirror mit trim, Naht, Tempo und pace; Ereignisnamen; Wegspur (root vor mirror): x und Gier negiert,
! root_delta stimmt; Ereigniszeilen meinen die Namen der Datei. Je Prüfung eine Gegenprobe. Ohne Engine.
program clip_mirror_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: animation, only: rig, clip, channel, PATH_ROTATION, PATH_TRANSLATION, PATH_SCALE, NODE_NAME_LENGTH, &
        pose_matrices
    use :: clip_mirror, only: mirror_rule, mirror_frame, builtin_mirror_rules, mirror_name, mirror_pairs, &
        prepare_mirror_frame, mirror_problem, mirror_clip, mirror_event_names
    use :: clip_edits, only: clip_edit, clip_edit_event, clip_edit_report, apply_clip_edits, root_delta, ROOT_X, ROOT_Z, &
        ROOT_TURN
    implicit none

    integer :: failures, checks
    real(c_float), parameter :: PI = 3.14159265358979323846_c_float
    real(c_float), parameter :: TO_DEGREES = 180.0_c_float / PI
    integer, parameter :: NODES = 11
    integer, parameter :: BECKEN = 1, RUMPF = 2, ARM_L = 3, ARM_R = 4, HAND_L = 5, HAND_R = 6, BEIN_L = 7, &
        BEIN_R = 8, THIGH_L = 9, THIGH_R = 10, KOPF = 11

    failures = 0
    checks = 0

    call case_names
    call case_pairs
    call case_world
    call case_twice
    call case_skew
    call case_tilt
    call case_biped
    call case_reject
    call case_ancestors
    call case_units
    call case_combined
    call case_scale
    call case_events
    call case_root
    call case_edit_events

    if (failures == 0) then
        print '(a)', "clip_mirror_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a, i0, a)', "clip_mirror_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            print '(3a)', "FEHLER: ", label
        end if
    end subroutine check

    pure function axis_angle(axis, angle) result(q)
        real(c_float), intent(in) :: axis(3), angle
        real(c_float) :: q(4)

        q(1:3) = axis / sqrt(sum(axis * axis)) * sin(angle / 2)
        q(4) = cos(angle / 2)
    end function axis_angle

    pure function mul(a, b) result(q)
        real(c_float), intent(in) :: a(4), b(4)
        real(c_float) :: q(4)

        q(1) = a(4) * b(1) + a(1) * b(4) + a(2) * b(3) - a(3) * b(2)
        q(2) = a(4) * b(2) - a(1) * b(3) + a(2) * b(4) + a(3) * b(1)
        q(3) = a(4) * b(3) + a(1) * b(2) - a(2) * b(1) + a(3) * b(4)
        q(4) = a(4) * b(4) - a(1) * b(1) - a(2) * b(2) - a(3) * b(3)
    end function mul

    pure function flip(q) result(m)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: m(4)

        m = [q(1), -q(2), -q(3), q(4)]
    end function flip

    ! Das Gerüst: Ruhelage spiegelgleich; skew verschiebt den rechten Arm um skew(1) Meter in x und dreht ihn um
    ! skew(2) Grad um z (unsymmetrisch).
    function make_rig(skew) result(made)
        real(c_float), intent(in), optional :: skew(2)
        type(rig) :: made

        real(c_float) :: arm(4), hand(4)

        allocate (made%parent(NODES), made%names(NODES), made%translation(3, NODES), made%rotation(4, NODES), &
                  made%scale(3, NODES))
        made%scale = 1.0_c_float
        made%rotation = 0.0_c_float
        made%rotation(4, :) = 1.0_c_float
        arm = axis_angle([0.3_c_float, 0.2_c_float, 1.0_c_float], 0.4_c_float)
        hand = axis_angle([1.0_c_float, 0.5_c_float, 0.2_c_float], 0.3_c_float)
        call node(made, BECKEN, "Becken", 0, [0.0_c_float, 0.9_c_float, 0.0_c_float])
        call node(made, RUMPF, "Rumpf", BECKEN, [0.0_c_float, 0.1_c_float, 0.0_c_float])
        call node(made, ARM_L, "Arm links", RUMPF, [0.26_c_float, 0.4_c_float, 0.01_c_float], arm)
        call node(made, ARM_R, "Arm rechts", RUMPF, [-0.26_c_float, 0.4_c_float, 0.01_c_float], flip(arm))
        call node(made, HAND_L, "Hand.L", ARM_L, [0.03_c_float, -0.5_c_float, 0.02_c_float], hand)
        call node(made, HAND_R, "Hand.R", ARM_R, [-0.03_c_float, -0.5_c_float, 0.02_c_float], flip(hand))
        call node(made, BEIN_L, "Bein links", BECKEN, [0.1_c_float, -0.1_c_float, 0.0_c_float])
        call node(made, BEIN_R, "Bein rechts", BECKEN, [-0.1_c_float, -0.1_c_float, 0.0_c_float])
        call node(made, THIGH_L, "Bip01 L Thigh", BECKEN, [0.2_c_float, 0.0_c_float, 0.05_c_float])
        call node(made, THIGH_R, "Bip01 R Thigh", BECKEN, [-0.2_c_float, 0.0_c_float, 0.05_c_float])
        call node(made, KOPF, "Kopf", RUMPF, [0.0_c_float, 0.6_c_float, 0.0_c_float])
        if (present(skew)) then
            made%translation(1, ARM_R) = made%translation(1, ARM_R) - skew(1)
            made%rotation(:, ARM_R) = mul(axis_angle([0.0_c_float, 0.0_c_float, 1.0_c_float], skew(2) / TO_DEGREES), &
                                          made%rotation(:, ARM_R))
        end if
        allocate (made%clips(1))
        made%clips(1) = lean_clip(made)
    end function make_rig

    subroutine node(made, at, name, up, place, turn)
        type(rig), intent(inout) :: made
        integer, intent(in) :: at, up
        character(len=*), intent(in) :: name
        real(c_float), intent(in) :: place(3)
        real(c_float), intent(in), optional :: turn(4)

        made%names(at) = name
        made%parent(at) = up
        made%translation(:, at) = place
        if (present(turn)) made%rotation(:, at) = turn
    end subroutine node

    ! „Lehnen rechts“ (1 s, Schlüssel alle 0,25 s, Drehungen Slerp): unsymmetrisch in allen Paaren.
    function lean_clip(skeleton) result(made)
        type(rig), intent(in) :: skeleton
        type(clip) :: made

        integer :: k, c
        real(c_float) :: t

        made%name = "Lehnen rechts"
        made%duration = 1.0_c_float
        allocate (made%channels(9))
        do c = 1, 9
            made%channels(c)%times = [(0.25_c_float * k, k = 0, 4)]
        end do
        call track(made, 1, BECKEN, PATH_TRANSLATION)
        call track(made, 2, BECKEN, PATH_ROTATION)
        call track(made, 3, ARM_R, PATH_ROTATION)
        call track(made, 4, ARM_L, PATH_ROTATION)
        call track(made, 5, HAND_R, PATH_TRANSLATION)
        call track(made, 6, BEIN_R, PATH_ROTATION)
        call track(made, 7, THIGH_L, PATH_ROTATION)
        call track(made, 8, KOPF, PATH_ROTATION)
        call track(made, 9, HAND_L, PATH_ROTATION)
        do k = 1, 5
            t = made%channels(1)%times(k)
            made%channels(1)%values(:, k) = [0.3_c_float * t, 0.9_c_float + 0.05_c_float * sin(PI * t), 1.2_c_float * t]
            made%channels(2)%values(:, k) = mul(axis_angle([0.0_c_float, 1.0_c_float, 0.0_c_float], 0.6_c_float * t), &
                                                axis_angle([0.0_c_float, 0.0_c_float, 1.0_c_float], -0.2_c_float * t))
            made%channels(3)%values(:, k) = mul(skeleton%rotation(:, ARM_R), &
                                                axis_angle([0.2_c_float, 0.1_c_float, 1.0_c_float], -1.5_c_float * t))
            made%channels(4)%values(:, k) = mul(skeleton%rotation(:, ARM_L), &
                                                axis_angle([1.0_c_float, 0.0_c_float, 0.3_c_float], 0.4_c_float * t))
            made%channels(5)%values(:, k) = skeleton%translation(:, HAND_R) + [0.05_c_float * t, 0.02_c_float, -0.1_c_float * t]
            made%channels(6)%values(:, k) = axis_angle([1.0_c_float, 0.2_c_float, 0.1_c_float], 0.7_c_float * sin(PI * t))
            made%channels(7)%values(:, k) = axis_angle([0.1_c_float, 1.0_c_float, 0.4_c_float], 0.5_c_float * t)
            made%channels(8)%values(:, k) = axis_angle([0.2_c_float, 1.0_c_float, 0.1_c_float], -0.8_c_float * t)
            made%channels(9)%values(:, k) = mul(skeleton%rotation(:, HAND_L), &
                                                axis_angle([0.0_c_float, 1.0_c_float, 1.0_c_float], 0.9_c_float * t))
        end do
        made%event_times = [0.25_c_float, 0.5_c_float, 0.75_c_float]
        made%event_names = [character(len=NODE_NAME_LENGTH) :: "Schritt links", "Schritt", "Bip01 L Fuß"]
    end function lean_clip

    subroutine track(made, at, target, path)
        type(clip), intent(inout) :: made
        integer, intent(in) :: at, target, path

        made%channels(at)%node = target
        made%channels(at)%path = path
        if (path == PATH_ROTATION) then
            allocate (made%channels(at)%values(4, 5))
        else
            allocate (made%channels(at)%values(3, 5))
        end if
    end subroutine track

    ! Partner des Gerüsts nach den eingebauten Regeln.
    function rig_partner(skeleton) result(partner)
        type(rig), intent(in) :: skeleton
        integer :: partner(size(skeleton%parent))

        integer :: doubled

        call mirror_pairs(skeleton%names, builtin_mirror_rules(), partner, doubled)
    end function rig_partner

    ! Paare und Ruhekorrektur des Gerüsts; simple (Gegenprobe) nimmt die Ruhekorrektur weg: das einfache Spiegeln (Ort
    ! x, Drehung y und z negiert).
    function rig_frame(skeleton, simple) result(frame)
        type(rig), intent(in) :: skeleton
        logical, intent(in), optional :: simple
        type(mirror_frame) :: frame

        call prepare_mirror_frame(frame, skeleton%parent, skeleton%translation, skeleton%rotation, skeleton%scale, &
                                  rig_partner(skeleton))
        if (present(simple)) then
            if (simple) then
                frame%turn = 0.0_c_float
                frame%turn(4, :) = 1.0_c_float
                frame%plain = .true.
            end if
        end if
    end function rig_frame

    ! Größte Abweichung (Meter, Grad) der Weltlage jedes Knotens in mirrored gegen das Spiegelbild seines Partners in
    ! original, über 61 Zeiten von 0 bis 1: Ort gegen den gespiegelten Ort, Drehung relativ zur Ruhelage
    ! (R'(i) · R0(i)⁻¹ gegen M · R(π(i)) · R0(π(i))⁻¹ · M; bei spiegelgleicher Ruhelage dasselbe wie R'(i) gegen M R M).
    ! skip: Knoten, die nicht verglichen werden (0: keiner).
    subroutine compare_world(skeleton, original, mirrored, partner, place, angle, only, skip)
        type(rig), intent(in) :: skeleton
        type(clip), intent(in) :: original, mirrored
        integer, intent(in) :: partner(:)
        real(c_float), intent(out) :: place, angle
        integer, intent(in), optional :: only, skip

        type(rig) :: work
        real(c_float), allocatable :: a(:, :, :), b(:, :, :), r0(:, :, :)
        real(c_float) :: t
        real(real64) :: m(3, 3), r8(3, 3), skew, mine(3, 3)
        integer :: k, i, j, low, high, n

        n = size(skeleton%parent)
        allocate (a(4, 4, n), b(4, 4, n), r0(4, 4, n))
        work = skeleton
        deallocate (work%clips)
        allocate (work%clips(3))
        work%clips(1) = original
        work%clips(2) = mirrored
        work%clips(3)%name = "Ruhe"
        work%clips(3)%duration = 1.0_c_float
        allocate (work%clips(3)%channels(0))
        call pose_matrices(work, 3, 0.0_c_float, r0)
        place = 0.0_c_float
        angle = 0.0_c_float
        low = 1
        high = n
        if (present(only)) then
            low = only
            high = only
        end if
        do k = 0, 60
            t = real(k, c_float) / 60.0_c_float
            call pose_matrices(work, 1, t, a)
            call pose_matrices(work, 2, t, b)
            do i = low, high
                if (present(skip)) then
                    if (i == skip) cycle
                end if
                j = i
                if (partner(i) > 0) j = partner(i)
                place = max(place, abs(b(1, 4, i) + a(1, 4, j)), abs(b(2, 4, i) - a(2, 4, j)), &
                            abs(b(3, 4, i) - a(3, 4, j)))
                m = matmul(real(a(1:3, 1:3, j), real64), transpose(real(r0(1:3, 1:3, j), real64)))
                m(1, :) = -m(1, :)
                m(:, 1) = -m(:, 1)
                mine = matmul(real(b(1:3, 1:3, i), real64), transpose(real(r0(1:3, 1:3, i), real64)))
                ! Winkel der Drehung zwischen beiden aus Spur und schiefem Teil (atan2, doppelt genau): acos nahe 1 hätte
                ! in einfacher Genauigkeit schon 0,02 Grad Rundung.
                r8 = matmul(transpose(mine), m)
                skew = sqrt((r8(3, 2) - r8(2, 3))**2 + (r8(1, 3) - r8(3, 1))**2 + (r8(2, 1) - r8(1, 2))**2)
                angle = max(angle, real(atan2(0.5_real64 * skew, 0.5_real64 * (r8(1, 1) + r8(2, 2) + r8(3, 3) - 1)), &
                                        c_float) * TO_DEGREES)
            end do
        end do
    end subroutine compare_world

    ! Größte Abweichung zweier Abläufe in den Werten ihrer Kanäle (Quaternionen bis auf das Vorzeichen).
    pure function channel_gap(a, b) result(gap)
        type(clip), intent(in) :: a, b
        real(c_float) :: gap

        integer :: c, k

        gap = 0.0_c_float
        do c = 1, size(a%channels)
            if (a%channels(c)%node /= b%channels(c)%node) gap = huge(gap)
            do k = 1, size(a%channels(c)%values, 2)
                gap = max(gap, min(maxval(abs(a%channels(c)%values(:, k) - b%channels(c)%values(:, k))), &
                                   maxval(abs(a%channels(c)%values(:, k) + b%channels(c)%values(:, k)))))
            end do
        end do
    end function channel_gap

    ! Ein Gerüst aus Ruhelagen im Raum des Modells (Ort, Drehung je Knoten, Eltern vor Kindern): die lokalen Lagen.
    function rig_from_world(names, parent, place, turn) result(made)
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: parent(:)
        real(c_float), intent(in) :: place(:, :), turn(:, :)
        type(rig) :: made

        integer :: i, n
        real(c_float) :: back(4), r(4)

        n = size(parent)
        allocate (made%parent(n), made%names(n), made%translation(3, n), made%rotation(4, n), made%scale(3, n))
        made%scale = 1.0_c_float
        do i = 1, n
            made%names(i) = names(i)
            made%parent(i) = parent(i)
            if (parent(i) == 0) then
                made%translation(:, i) = place(:, i)
                made%rotation(:, i) = turn(:, i)
            else
                back = [-turn(1, parent(i)), -turn(2, parent(i)), -turn(3, parent(i)), turn(4, parent(i))]
                made%rotation(:, i) = mul(back, turn(:, i))
                r = mul(mul(back, [place(:, i) - place(:, parent(i)), 0.0_c_float]), turn(:, parent(i)))
                made%translation(:, i) = r(1:3)
            end if
        end do
    end function rig_from_world

    ! Ein Kanal (Schlüssel bei 0, 0,5, 1) an einem Ablauf.
    subroutine add_track(made, target, path, values)
        type(clip), intent(inout) :: made
        integer, intent(in) :: target, path
        real(c_float), intent(in) :: values(:, :)

        type(channel), allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(made%channels)) n = size(made%channels)
        allocate (grown(n + 1))
        if (n > 0) grown(:n) = made%channels
        grown(n + 1)%node = target
        grown(n + 1)%path = path
        grown(n + 1)%times = [0.0_c_float, 0.5_c_float, 1.0_c_float]
        grown(n + 1)%values = values
        call move_alloc(grown, made%channels)
    end subroutine add_track

    ! Namensregeln: eingebaute Stücke als ganze Wortteile, in beiden Richtungen; Gegenproben ohne Treffer.
    subroutine case_names
        type(mirror_rule), allocatable :: rules(:), own(:)
        logical :: changed

        rules = builtin_mirror_rules()
        call check("Vorsilbe L_ (Maya)", mirror_name("L_Arm", rules) == "R_Arm")
        call check("Vorsilbe l_", mirror_name("l_arm", rules) == "r_arm")
        call check("Vorsilbe „L “", mirror_name("L Hand", rules) == "R Hand")
        call check("Nachsilbe „ L“ am Ende", mirror_name("Hand L", rules) == "Hand R" .and. &
                   mirror_name("Bip01 R", rules) == "Bip01 L")
        call check("Gegenprobe Nachsilbe: „Ball Lamp“ bleibt", mirror_name("Ball Lamp", rules) == "Ball Lamp")
        call check("Gegenproben Ball, Light, Cleft, Upright, Alright, Level.Low bleiben", &
                   mirror_name("Ball", rules) == "Ball" .and. mirror_name("Light", rules) == "Light" .and. &
                   mirror_name("Cleft", rules) == "Cleft" .and. mirror_name("Upright", rules) == "Upright" .and. &
                   mirror_name("Alright", rules) == "Alright" .and. mirror_name("Level.Low", rules) == "Level.Low")
        call check("Regel links/rechts", mirror_name("Arm links", rules) == "Arm rechts")
        call check("Regel rechts/links", mirror_name("Bein rechts", rules) == "Bein links")
        call check("Regel .L/.R", mirror_name("hand.L", rules) == "hand.R")
        call check("Regel .R mit Zahl dahinter", mirror_name("hand.R.001", rules) == "hand.L.001")
        call check("Regel _l/_r (Unreal)", mirror_name("upperarm_l", rules) == "upperarm_r")
        call check("Regel Left/Right (Mixamo)", mirror_name("mixamorig:LeftArm", rules) == "mixamorig:RightArm")
        call check("Regel ' L ' (Biped)", mirror_name("Bip01 L Thigh", rules) == "Bip01 R Thigh")
        call check("Regel Links (groß)", mirror_name("Links Schulter", rules) == "Rechts Schulter")
        call check("Ereignis „Schritt links“ → „Schritt rechts“", mirror_name("Schritt links", rules) == "Schritt rechts")
        own = [mirror_rule(".L", ".R")]
        call check("Gegenprobe: .L in foo.Low ist kein Wortteil", mirror_name("foo.Low", rules, changed) == "foo.Low" &
                   .and. .not. changed)
        call check("Gegenprobe: links in Linkshand nicht", mirror_name("Linkshänder", rules) == "Linkshänder")
        call check("Gegenprobe: left in upperleftarm nicht", mirror_name("upperleftarm", rules) == "upperleftarm")
        call check("Gegenprobe: Kopf bleibt", mirror_name("Kopf", rules, changed) == "Kopf" .and. .not. changed)
        call check("eigene Regeln ersetzen die eingebauten (Arm links bleibt)", mirror_name("Arm links", own) == "Arm links")
        call check("eigene Regel .L/.R wirkt", mirror_name("Arm.L", own) == "Arm.R")
    end subroutine case_names

    ! Paare: gegenseitig, nur mit vorhandenem Partner, doppelte Namen ohne Paar.
    subroutine case_pairs
        type(rig) :: skeleton
        integer :: partner(NODES), doubled, other(4)
        character(len=NODE_NAME_LENGTH) :: names(4), name

        skeleton = make_rig()
        partner = rig_partner(skeleton)
        call check("Paar Arm links ↔ Arm rechts", partner(ARM_L) == ARM_R .and. partner(ARM_R) == ARM_L)
        call check("Paar Hand.L ↔ Hand.R", partner(HAND_L) == HAND_R .and. partner(HAND_R) == HAND_L)
        call check("Paar Bein links ↔ Bein rechts", partner(BEIN_L) == BEIN_R .and. partner(BEIN_R) == BEIN_L)
        call check("Paar Bip01 L Thigh ↔ Bip01 R Thigh", partner(THIGH_L) == THIGH_R .and. partner(THIGH_R) == THIGH_L)
        call check("Becken, Rumpf, Kopf ohne Partner", partner(BECKEN) == 0 .and. partner(RUMPF) == 0 .and. &
                   partner(KOPF) == 0)
        names = [character(len=NODE_NAME_LENGTH) :: "Arm links", "Arm links", "Arm rechts", "Fuß links"]
        call mirror_pairs(names, builtin_mirror_rules(), other, doubled, name)
        call check("doppelter Name: kein Paar, gemeldet", all(other == 0) .and. doubled >= 1 .and. &
                   trim(name) == "Arm links")
        names = [character(len=NODE_NAME_LENGTH) :: "Arm links", "Kopf", "Arm rechts", "Fuß links"]
        call mirror_pairs(names, builtin_mirror_rules(), other, doubled)
        call check("Gegenprobe: eindeutig gibt das Paar, Fuß links ohne Partner bleibt allein", other(1) == 3 .and. &
                   other(3) == 1 .and. other(4) == 0 .and. doubled == 0)
        call mirror_pairs(skeleton%names, [mirror_rule(" L ", " R ")], partner, doubled)
        call check("eigene Regeln: nur die Biped-Schenkel gepaart", partner(THIGH_L) == THIGH_R .and. &
                   partner(ARM_L) == 0 .and. partner(HAND_L) == 0)
    end subroutine case_pairs

    ! Weltlage: jeder Knoten im gespiegelten Ablauf = Spiegelbild seines Partners im Original (61 Zeiten).
    subroutine case_world
        type(rig) :: skeleton
        type(clip) :: mirrored
        integer :: partner(NODES), none(NODES)
        real(c_float) :: place, angle
        type(mirror_frame) :: frame

        none = 0
        skeleton = make_rig()
        partner = rig_partner(skeleton)
        frame = rig_frame(skeleton)
        call check("spiegelgleiches Gerüst: Ruhekorrektur überall die Einheit", all(frame%plain))
        call check("spiegelgleiches Gerüst: kein Grund zur Ablehnung", &
                   mirror_problem(skeleton%clips(1), frame, skeleton%names) == "")
        mirrored = skeleton%clips(1)
        call mirror_clip(mirrored, frame)
        call compare_world(skeleton, skeleton%clips(1), mirrored, partner, place, angle, ARM_L)
        print '(a, es10.3, a, es10.3, a)', "clip_mirror_check: linker Arm gegen Spiegelbild des rechten: ", place, &
            " m, ", angle, " Grad"
        call check("Weltlage des linken Arms = Spiegelbild des rechten im Original (< 1e-5 m, 0,01 Grad)", &
                   place < 1.0e-5_c_float .and. angle < 0.01_c_float)
        call compare_world(skeleton, skeleton%clips(1), mirrored, partner, place, angle)
        call check("alle Knoten (Hände, Beine, Schenkel, Becken, Kopf) ebenso", &
                   place < 1.0e-5_c_float .and. angle < 0.01_c_float)
        call compare_world(skeleton, skeleton%clips(1), skeleton%clips(1), partner, place, angle, ARM_L)
        call check("Gegenprobe: ungespiegelt weicht der linke Arm ab (> 1 cm)", place > 0.01_c_float)
        call compare_world(skeleton, skeleton%clips(1), mirrored, none, place, angle, ARM_L)
        call check("Gegenprobe: ohne Paare (Arm an Ort und Stelle) weicht er ab", place > 0.01_c_float)
    end subroutine case_world

    ! Zweimal gespiegelt = Original Bit für Bit (Negation und Tausch sind genau).
    subroutine case_twice
        type(rig) :: skeleton
        type(clip) :: mirrored
        integer :: c
        logical :: same, differs
        type(mirror_frame) :: frame

        skeleton = make_rig()
        frame = rig_frame(skeleton)
        mirrored = skeleton%clips(1)
        call mirror_clip(mirrored, frame)
        call mirror_event_names(mirrored, builtin_mirror_rules())
        differs = .false.
        do c = 1, size(mirrored%channels)
            if (mirrored%channels(c)%node /= skeleton%clips(1)%channels(c)%node) differs = .true.
        end do
        call check("Gegenprobe: einmal gespiegelt tragen die Kanäle andere Knoten", differs)
        call mirror_clip(mirrored, frame)
        call mirror_event_names(mirrored, builtin_mirror_rules())
        same = .true.
        do c = 1, size(mirrored%channels)
            associate (a => mirrored%channels(c), b => skeleton%clips(1)%channels(c))
                if (a%node /= b%node .or. a%path /= b%path) same = .false.
                if (any(transfer(a%values, 0, size(a%values)) /= transfer(b%values, 0, size(b%values)))) &
                    same = .false.
                if (any(transfer(a%times, 0, size(a%times)) /= transfer(b%times, 0, size(b%times)))) same = .false.
            end associate
        end do
        call check("zweimal gespiegelt = Original Bit für Bit", same)
        call check("zweimal gespiegelt: Ereignisnamen wie vorher", all(mirrored%event_names == &
                                                                       skeleton%clips(1)%event_names))
    end subroutine case_twice

    ! Unsymmetrische Ruhelage (rechter Arm 2 mm weiter außen, 1 Grad gedreht): gespiegelt relativ zur Ruhelage. Die
    ! Drehung jedes Knotens relativ zu seiner Ruhelage ist das Spiegelbild (< 0,01 Grad); der Ort weicht um die
    ! Unsymmetrie ab (Millimeter). Zweimal gespiegelt bis auf Rundung das Original; ohne Gerüst gemeldet.
    subroutine case_skew
        type(rig) :: skeleton
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        type(clip), allocatable :: clips(:)
        type(clip) :: twice
        type(mirror_frame) :: frame
        real(c_float) :: place, angle

        edits(1)%name = "Lehnen links"
        edits(1)%base = "Lehnen rechts"
        edits(1)%derived = .true.
        edits(1)%mirror = .true.

        skeleton = make_rig([0.002_c_float, 1.0_c_float])
        frame = rig_frame(skeleton)
        call check("unsymmetrisch: Ruhekorrektur am rechten und linken Arm", .not. frame%plain(ARM_L) .and. &
                   .not. frame%plain(ARM_R) .and. frame%plain(BECKEN))
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        call check("unsymmetrisch 2 mm, 1 Grad: gespiegelt, kein Befund", report%bad_mirrors == 0 .and. &
                   clips(2)%channels(3)%node == ARM_L)
        call compare_world(skeleton, clips(1), clips(2), rig_partner(skeleton), place, angle)
        print '(a, es10.3, a, es10.3, a)', "clip_mirror_check: unsymmetrisch: Ort ", place, " m, Drehung relativ ", &
            angle, " Grad"
        call check("unsymmetrisch: Drehung relativ zur Ruhelage Spiegelbild (< 0,01 Grad)", angle < 0.01_c_float)
        call check("unsymmetrisch: Ort weicht um die Unsymmetrie ab (unter 1 cm)", place < 0.01_c_float)
        call compare_world(skeleton, clips(1), clips(2), rig_partner(skeleton), place, angle, BECKEN)
        call check("unsymmetrisch: Becken (ohne Unsymmetrie darüber) genau", place < 1.0e-5_c_float)
        twice = clips(2)
        call mirror_clip(twice, frame)
        call check("unsymmetrisch: zweimal gespiegelt bis auf Rundung das Original (< 1e-5)", &
                   channel_gap(twice, clips(1)) < 1.0e-5_c_float)
        call compare_world(skeleton, clips(1), clips(1), rig_partner(skeleton), place, angle, ARM_L)
        call check("Gegenprobe: ungespiegelt weicht der linke Arm ab", angle > 1.0_c_float)
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report)
        call check("ohne Gerüst: gemeldet, ungespiegelt", report%bad_mirrors == 1 .and. clips(2)%channels(3)%node == ARM_R)
    end subroutine case_skew

    ! Mittelknoten mit gekippten Achsen (Becken mit Ruhedrehung Rz(90 Grad), Kopf ohne Kanal, Arme Arm_l/Arm_r, Waffe
    ! unter Arm_r ohne Kanal). Der Kopf bleibt über dem Becken, die Arme an der richtigen Seite; Gegenprobe: das
    ! einfache Spiegeln hängt den Kopf unter das Becken. Mit Kanal an der Waffe: abgelehnt mit Namen.
    subroutine case_tilt
        type(rig) :: skeleton
        type(clip) :: lean, mirrored, simple, armed
        type(mirror_frame) :: frame
        real(c_float) :: place, angle, a(4, 4, 5), b(4, 4, 5), turns(4, 3), arms(4, 3)
        integer :: k
        character(len=:), allocatable :: reason

        allocate (skeleton%parent(5), skeleton%names(5), skeleton%translation(3, 5), skeleton%rotation(4, 5), &
                  skeleton%scale(3, 5))
        skeleton%scale = 1.0_c_float
        skeleton%names = [character(len=NODE_NAME_LENGTH) :: "Becken", "Kopf", "Arm_l", "Arm_r", "Waffe"]
        skeleton%parent = [0, 1, 1, 1, 4]
        skeleton%translation = reshape([0.0, 0.9, 0.0, 0.5, 0.0, 0.0, 0.3, -0.3, 0.0, 0.3, 0.3, 0.0, 0.1, 0.0, 0.0], &
                                       [3, 5])
        skeleton%rotation = 0.0_c_float
        skeleton%rotation(4, :) = 1.0_c_float
        skeleton%rotation(:, 1) = rz(90.0_c_float)
        skeleton%rotation(:, 3) = rz(-90.0_c_float)
        skeleton%rotation(:, 4) = rz(-90.0_c_float)
        do k = 1, 3
            turns(:, k) = rz(90.0_c_float + 10.0_c_float * (k - 1))
            arms(:, k) = mul(rz(-90.0_c_float), axis_angle([1.0_c_float, 0.0_c_float, 0.2_c_float], &
                                                            0.4_c_float * (k - 1)))
        end do
        lean%name = "Lehnen"
        lean%duration = 1.0_c_float
        call add_track(lean, 1, PATH_ROTATION, turns)
        call add_track(lean, 4, PATH_ROTATION, arms)
        call add_track(lean, 1, PATH_TRANSLATION, reshape([0.0, 0.9, 0.0, 0.1, 0.9, 0.0, 0.2, 0.92, 0.1], [3, 3]))
        allocate (skeleton%clips(1))
        skeleton%clips(1) = lean
        frame = rig_frame(skeleton)
        call check("gekippt: Becken hat eine Ruhekorrektur, Paar Arm_l/Arm_r", .not. frame%plain(1) .and. &
                   frame%partner(3) == 4)
        call check("gekippt: kein Grund zur Ablehnung (Waffe ohne Kanal folgt der Hand)", &
                   mirror_problem(lean, frame, skeleton%names) == "")
        mirrored = lean
        call mirror_clip(mirrored, frame)
        call compare_world(skeleton, lean, mirrored, frame%partner, place, angle, skip=5)
        print '(a, es10.3, a, es10.3, a)', "clip_mirror_check: gekippt: Ort ", place, " m, Drehung ", angle, " Grad"
        call check("gekippt: Becken, Kopf und Arme Spiegelbild (< 1e-5 m, 0,01 Grad)", place < 1.0e-5_c_float .and. &
                   angle < 0.01_c_float)
        call pose_matrices(with_clip(skeleton, mirrored), 1, 1.0_c_float, b)
        call pose_matrices(with_clip(skeleton, lean), 1, 1.0_c_float, a)
        call check("gekippt: Kopf über dem Becken, linker Arm links", b(2, 4, 2) > b(2, 4, 1) + 0.3_c_float .and. &
                   b(1, 4, 3) > 0.0_c_float .and. b(1, 4, 4) < 0.0_c_float)
        simple = lean
        call mirror_clip(simple, rig_frame(skeleton, .true.))
        call pose_matrices(with_clip(skeleton, simple), 1, 1.0_c_float, b)
        call check("Gegenprobe: einfach gespiegelt hängt der Kopf unter dem Becken", b(2, 4, 2) < b(2, 4, 1))
        armed = lean
        call add_track(armed, 5, PATH_TRANSLATION, reshape([0.1, 0.0, 0.0, 0.1, 0.0, 0.0, 0.1, 0.0, 0.0], [3, 3]))
        reason = mirror_problem(armed, frame, skeleton%names)
        print '(2a)', "clip_mirror_check: Waffe mit Kanal: ", reason
        call check("Waffe mit eigenem Kanal unter Arm_r: abgelehnt mit Namen", index(reason, "Waffe") > 0 .and. &
                   index(reason, "Arm_r") > 0)
        call check("Waffe ohne Kanal folgt ihrer Seite (vermerkt)", frame%follows(5) .and. &
                   .not. any(frame%follows(1:4)))
    end subroutine case_tilt

    function with_clip(skeleton, made) result(work)
        type(rig), intent(in) :: skeleton
        type(clip), intent(in) :: made
        type(rig) :: work

        work = skeleton
        if (allocated(work%clips)) deallocate (work%clips)
        allocate (work%clips(1))
        work%clips(1) = made
    end function with_clip

    pure function rz(degrees) result(q)
        real(c_float), intent(in) :: degrees
        real(c_float) :: q(4)

        q = axis_angle([0.0_c_float, 0.0_c_float, 1.0_c_float], degrees / TO_DEGREES)
    end function rz

    pure function rx(degrees) result(q)
        real(c_float), intent(in) :: degrees
        real(c_float) :: q(4)

        q = axis_angle([1.0_c_float, 0.0_c_float, 0.0_c_float], degrees / TO_DEGREES)
    end function rx

    ! Ein Gerüst wie das 3ds-Max-Biped: Wurzel Rx(−90 Grad), x entlang des Knochens (Mitte nach oben, Seiten nach
    ! außen), rechte Knochen 175 bis 180 Grad neben dem Spiegelbild der linken, Namen „Bip01 L …“/„Bip01 R …“. Ruhelage
    ! im Ort spiegelgleich: Ort und Drehung jedes Knotens Spiegelbild (< 1e-5 m, 0,01 Grad); Gegenprobe einfach
    ! gespiegelt; zweimal gespiegelt bis auf Rundung das Original.
    subroutine case_biped
        type(rig) :: skeleton
        type(clip) :: walk, mirrored, simple
        type(mirror_frame) :: frame
        real(c_float) :: place(3, 10), turn(4, 10), values(4, 3), place_values(3, 3), gap, angle
        integer :: k, j
        integer, parameter :: MOVED(5) = [6, 2, 4, 9, 8]
        character(len=NODE_NAME_LENGTH) :: names(10)

        names = [character(len=NODE_NAME_LENGTH) :: "Bip01", "Bip01 Pelvis", "Bip01 Spine", "Bip01 Head", &
                 "Bip01 L UpperArm", "Bip01 R UpperArm", "Bip01 L Forearm", "Bip01 R Forearm", "Bip01 L Thigh", &
                 "Bip01 R Thigh"]
        place = reshape([0.0, 0.0, 0.0, 0.0, 0.9, 0.0, 0.0, 1.05, 0.0, 0.0, 1.6, 0.0, 0.2, 1.45, 0.0, -0.2, 1.45, 0.0, &
                         0.3, 1.18, 0.02, -0.3, 1.18, 0.02, 0.1, 0.9, 0.0, -0.1, 0.9, 0.0], [3, 10])
        turn(:, 1) = rx(-90.0_c_float)
        turn(:, 2) = rz(90.0_c_float)
        turn(:, 3) = mul(rz(90.0_c_float), rx(4.0_c_float))
        turn(:, 4) = rz(90.0_c_float)
        turn(:, 5) = mul(rz(-70.0_c_float), rx(12.0_c_float))
        turn(:, 6) = mul(flip(turn(:, 5)), mul(rz(180.0_c_float), rx(5.0_c_float)))
        turn(:, 7) = rz(-80.0_c_float)
        turn(:, 8) = mul(flip(turn(:, 7)), rz(180.0_c_float))
        turn(:, 9) = mul(rz(-90.0_c_float), rx(3.0_c_float))
        turn(:, 10) = mul(flip(turn(:, 9)), mul(rz(180.0_c_float), rx(-4.0_c_float)))
        skeleton = rig_from_world(names, [0, 1, 2, 3, 3, 3, 5, 6, 2, 2], place, turn)
        walk%name = "Lehnen rechts"
        walk%duration = 1.0_c_float
        do j = 1, 5
            do k = 1, 3
                select case (j)
                case (1)
                    values(:, k) = mul(skeleton%rotation(:, 6), axis_angle([0.2_c_float, 1.0_c_float, 0.3_c_float], &
                                                                         0.7_c_float * (k - 1)))
                case (2)
                    values(:, k) = mul(skeleton%rotation(:, 2), axis_angle([1.0_c_float, 0.3_c_float, 0.0_c_float], &
                                                                         0.15_c_float * (k - 1)))
                case (3)
                    values(:, k) = mul(skeleton%rotation(:, 4), rx(20.0_c_float * (k - 1)))
                case (4)
                    values(:, k) = mul(skeleton%rotation(:, 9), axis_angle([0.0_c_float, 0.0_c_float, 1.0_c_float], &
                                                                         0.4_c_float * (k - 1)))
                case default
                    values(:, k) = mul(skeleton%rotation(:, 8), rz(-30.0_c_float * (k - 1)))
                end select
            end do
            call add_track(walk, MOVED(j), PATH_ROTATION, values)
        end do
        do k = 1, 3
            place_values(:, k) = skeleton%translation(:, 2) + [0.05_c_float, 0.02_c_float, 0.0_c_float] * (k - 1)
        end do
        call add_track(walk, 2, PATH_TRANSLATION, place_values)
        allocate (skeleton%clips(1))
        skeleton%clips(1) = walk
        frame = rig_frame(skeleton)
        call check("Biped: Paare über „ L “/„ R “", frame%partner(5) == 6 .and. frame%partner(9) == 10 .and. &
                   frame%partner(7) == 8)
        call check("Biped: Mitte und Paare mit Ruhekorrektur", .not. frame%plain(2) .and. .not. frame%plain(5))
        call check("Biped: kein Grund zur Ablehnung", mirror_problem(walk, frame, skeleton%names) == "")
        mirrored = walk
        call mirror_clip(mirrored, frame)
        call compare_world(skeleton, walk, mirrored, frame%partner, gap, angle)
        print '(a, es10.3, a, es10.3, a)', "clip_mirror_check: Biped: Ort ", gap, " m, Drehung ", angle, " Grad"
        call check("Biped: Ort und Drehung jedes Knotens Spiegelbild (< 1e-5 m, 0,01 Grad)", gap < 1.0e-5_c_float .and. &
                   angle < 0.01_c_float)
        simple = walk
        call mirror_clip(simple, rig_frame(skeleton, .true.))
        call compare_world(skeleton, walk, simple, frame%partner, gap, angle)
        call check("Gegenprobe Biped: einfach gespiegelt weicht ab (> 1 cm oder > 10 Grad)", gap > 0.01_c_float .or. &
                   angle > 10.0_c_float)
        simple = mirrored
        call mirror_clip(simple, frame)
        call check("Biped: zweimal gespiegelt bis auf Rundung das Original (< 1e-5)", &
                   channel_gap(simple, walk) < 1.0e-5_c_float)
    end subroutine case_biped

    ! Abgelehnt mit Namen statt still falsch: seitlicher Knoten mit Kanal ohne Partner (die Regeln greifen nur für einen
    ! Teil), Paar unter Eltern, die keine Partner sind; Gegenprobe: das unveränderte Gerüst spiegelt.
    subroutine case_reject
        type(rig) :: skeleton
        type(mirror_frame) :: frame
        character(len=:), allocatable :: reason

        skeleton = make_rig()
        skeleton%names(BEIN_R) = "Bein hinten"
        frame = rig_frame(skeleton)
        reason = mirror_problem(skeleton%clips(1), frame, skeleton%names)
        print '(2a)', "clip_mirror_check: teilweise Paare: ", reason
        call check("teilweise Paare: der seitliche Knoten mit Kanal ohne Partner wird genannt", &
                   index(reason, "Bein hinten") > 0 .and. index(reason, "seitlich") > 0)
        skeleton = make_rig()
        skeleton%parent(HAND_R) = RUMPF
        frame = rig_frame(skeleton)
        reason = mirror_problem(skeleton%clips(1), frame, skeleton%names)
        print '(2a)', "clip_mirror_check: Eltern: ", reason
        call check("Paar unter Eltern, die keine Partner sind: abgelehnt mit beiden Namen", &
                   index(reason, "Hand.L") > 0 .and. index(reason, "Hand.R") > 0)
        skeleton = make_rig()
        call check("Gegenprobe: das unveränderte Gerüst spiegelt", &
                   mirror_problem(skeleton%clips(1), rig_frame(skeleton), skeleton%names) == "")
    end subroutine case_reject

    ! Vorfahren eines Knotens mit Kanal. Schultern als Paar ohne Kanal unter verschiedenen Eltern (Schulter_l am Becken,
    ! Schulter_r am Rumpf) und eine Waffe mit Kanal unter einem Griff ohne Kanal nahe der Mitte unter Arm_r: abgelehnt
    ! mit Namen; Gegenprobe: Schultern unter demselben Elternknoten spiegeln.
    subroutine case_ancestors
        type(rig) :: skeleton
        type(clip) :: lean
        character(len=NODE_NAME_LENGTH) :: names(6)
        real(c_float) :: place(3, 6), turn(4, 6), values(4, 3)
        character(len=:), allocatable :: reason
        integer :: k

        names = [character(len=NODE_NAME_LENGTH) :: "Becken", "Rumpf", "Schulter_l", "Schulter_r", "Arm_l", "Arm_r"]
        place = reshape([0.0, 0.9, 0.0, 0.0, 1.1, 0.0, 0.15, 1.4, 0.0, -0.15, 1.4, 0.0, 0.3, 1.4, 0.0, -0.3, 1.4, 0.0], &
                        [3, 6])
        turn = 0.0_c_float
        turn(4, :) = 1.0_c_float
        skeleton = rig_from_world(names, [0, 1, 1, 2, 3, 4], place, turn)
        do k = 1, 3
            values(:, k) = rz(10.0_c_float * (k - 1))
        end do
        lean%name = "Lehnen"
        lean%duration = 1.0_c_float
        call add_track(lean, 2, PATH_ROTATION, values)
        call add_track(lean, 6, PATH_ROTATION, values)
        reason = mirror_problem(lean, rig_frame(skeleton), skeleton%names)
        print '(2a)', "clip_mirror_check: Schultern: ", reason
        call check("Schultern ohne Kanal unter verschiedenen Eltern: abgelehnt mit ihren Namen", &
                   index(reason, "Schulter_r") > 0 .and. index(reason, "Schulter_l") > 0)
        skeleton = rig_from_world(names, [0, 1, 2, 2, 3, 4], place, turn)
        call check("Gegenprobe: Schultern am selben Elternknoten spiegeln", &
                   mirror_problem(lean, rig_frame(skeleton), skeleton%names) == "")
        names(1:6) = [character(len=NODE_NAME_LENGTH) :: "Becken", "Arm_l", "Arm_r", "Griff", "Waffe", "Kopf"]
        place = reshape([0.0, 0.9, 0.0, 0.3, 1.2, 0.0, -0.3, 1.2, 0.0, -0.1, 1.2, 0.0, 0.005, 1.2, 0.0, 0.0, 1.5, 0.0], &
                        [3, 6])
        skeleton = rig_from_world(names, [0, 1, 1, 3, 4, 1], place, turn)
        deallocate (lean%channels)
        call add_track(lean, 5, PATH_ROTATION, values)
        reason = mirror_problem(lean, rig_frame(skeleton), skeleton%names)
        print '(2a)', "clip_mirror_check: Waffe unter Griff: ", reason
        call check("Waffe mit Kanal unter einem Griff ohne Kanal nahe der Mitte: abgelehnt mit Waffe und Arm_r", &
                   index(reason, "Waffe") > 0 .and. index(reason, "Arm_r") > 0)
        deallocate (lean%channels)
        call add_track(lean, 6, PATH_ROTATION, values)
        call check("Gegenprobe: nur der Kopf bewegt, die Waffe ohne Kanal folgt", &
                   mirror_problem(lean, rig_frame(skeleton), skeleton%names) == "")
    end subroutine case_ancestors

    ! Die Schwelle „seitlich“ gilt relativ zur Größe des Gerüsts: dieselbe Figur in Zentimetern mit dem Kopf 0,11
    ! Einheiten (1,1 mm) neben der Mitte und einem Kanal am Kopf spiegelt; ein seitlicher Knoten ohne Partner wird auch
    ! in Zentimetern abgelehnt.
    subroutine case_units
        type(rig) :: skeleton
        character(len=:), allocatable :: reason

        skeleton = make_rig()
        skeleton%translation = 100.0_c_float * skeleton%translation
        skeleton%translation(1, KOPF) = 0.11_c_float
        reason = mirror_problem(skeleton%clips(1), rig_frame(skeleton), skeleton%names)
        call check("Zentimeter: Kopf 0,11 Einheiten neben der Mitte mit Kanal spiegelt (" // reason // ")", reason == "")
        skeleton%names(BEIN_R) = "Bein hinten"
        reason = mirror_problem(skeleton%clips(1), rig_frame(skeleton), skeleton%names)
        call check("Gegenprobe Zentimeter: seitlicher Knoten ohne Partner abgelehnt", index(reason, "Bein hinten") > 0)
        skeleton = make_rig()
        skeleton%translation(1, KOPF) = 0.02_c_float
        reason = mirror_problem(skeleton%clips(1), rig_frame(skeleton), skeleton%names)
        call check("Gegenprobe Meter: Kopf 2 cm neben der Mitte mit Kanal gilt als seitlich", index(reason, "Kopf") > 0)
    end subroutine case_units

    ! mirror zusammen mit trim, loop seam, speed factor und pace in einem Ablauf: gleich dem Ablauf ohne mirror, danach
    ! gespiegelt (Bit für Bit am spiegelgleichen Gerüst: Ausschnitt, Naht und Tempo vertauschen mit dem Spiegeln).
    subroutine case_combined
        type(rig) :: skeleton
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        type(clip), allocatable :: plain(:), flipped(:)
        integer :: c
        logical :: same

        skeleton = make_rig()
        edits(1)%name = "Lehnen links"
        edits(1)%base = "Lehnen rechts"
        edits(1)%derived = .true.
        edits(1)%has_trim = .true.
        edits(1)%trim_start = 0.1_c_float
        edits(1)%trim_end = 0.9_c_float
        edits(1)%seam = 0.2_c_float
        edits(1)%speed = 2.0_c_float
        edits(1)%pace = 1.3_c_float
        plain = skeleton%clips
        call apply_clip_edits(plain, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        call mirror_clip(plain(2), rig_frame(skeleton))
        call mirror_event_names(plain(2), builtin_mirror_rules())
        edits(1)%mirror = .true.
        flipped = skeleton%clips
        call apply_clip_edits(flipped, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        same = size(flipped(2)%channels) == size(plain(2)%channels)
        if (same) then
            do c = 1, size(plain(2)%channels)
                if (flipped(2)%channels(c)%node /= plain(2)%channels(c)%node) same = .false.
                if (any(transfer(flipped(2)%channels(c)%values, 0, size(flipped(2)%channels(c)%values)) /= &
                        transfer(plain(2)%channels(c)%values, 0, size(plain(2)%channels(c)%values)))) same = .false.
                if (any(flipped(2)%channels(c)%times /= plain(2)%channels(c)%times)) same = .false.
            end do
        end if
        call check("mirror mit trim, Naht, Tempo, pace: Bit für Bit wie ohne mirror und danach gespiegelt", same)
        call check("mirror mit trim, Naht, Tempo, pace: Dauer, pace, Ereignisse gleich", &
                   flipped(2)%duration == plain(2)%duration .and. flipped(2)%pace == plain(2)%pace .and. &
                   abs(flipped(2)%pace - 2.6_c_float) < 1.0e-6_c_float .and. &
                   all(flipped(2)%event_names == plain(2)%event_names) .and. &
                   all(flipped(2)%event_times == plain(2)%event_times))
        call check("Gegenprobe: der Ablauf ist geschnitten und schneller (Dauer 0,4 s)", &
                   abs(flipped(2)%duration - 0.4_c_float) < 1.0e-6_c_float)
    end subroutine case_combined

    ! Größenkanal: unverändert, beim Partner.
    subroutine case_scale
        type(rig) :: skeleton
        type(clip) :: grown
        real(c_float) :: sizes(3, 3)

        skeleton = make_rig()
        grown = skeleton%clips(1)
        sizes = reshape([1.0, 1.0, 1.0, 1.2, 0.9, 1.0, 1.5, 0.8, 1.1], [3, 3])
        call add_track(grown, ARM_R, PATH_SCALE, sizes)
        call mirror_clip(grown, rig_frame(skeleton))
        call check("Größenkanal: beim Partner (Arm links), Werte unverändert", &
                   grown%channels(size(grown%channels))%node == ARM_L .and. &
                   all(grown%channels(size(grown%channels))%values == sizes))
    end subroutine case_scale

    ! Ereignisnamen durch die Regeln; „Schritt“ ohne Seite bleibt.
    subroutine case_events
        type(rig) :: skeleton
        type(clip) :: mirrored

        skeleton = make_rig()
        mirrored = skeleton%clips(1)
        call mirror_event_names(mirrored, builtin_mirror_rules())
        call check("Ereignis „Schritt links“ → „Schritt rechts“", trim(mirrored%event_names(1)) == "Schritt rechts")
        call check("Ereignis „Bip01 L Fuß“ → „Bip01 R Fuß“", trim(mirrored%event_names(3)) == "Bip01 R Fuß")
        call check("Gegenprobe: „Schritt“ bleibt, Zeiten bleiben", trim(mirrored%event_names(2)) == "Schritt" .and. &
                   all(mirrored%event_times == skeleton%clips(1)%event_times))
    end subroutine case_events

    ! Wegspur: root vor mirror (über apply_clip_edits): x und Gier negiert, y und z gleich, root_delta stimmt.
    subroutine case_root
        type(rig) :: skeleton
        type(clip_edit) :: edits(2)
        type(clip_edit_report) :: report
        type(clip), allocatable :: clips(:)
        real(c_float) :: plain(4), flipped(4)
        integer :: n

        skeleton = make_rig()
        edits(1)%name = "Lehnen rechts"
        edits(1)%base = "Lehnen rechts"
        edits(1)%has_root = .true.
        edits(1)%root_node = "Becken"
        edits(1)%root_mask = ROOT_X + ROOT_Z + ROOT_TURN
        edits(2) = edits(1)
        edits(2)%name = "Lehnen links"
        edits(2)%derived = .true.
        edits(2)%mirror = .true.
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        call check("Wurzel und Spiegeln: kein Befund", report%bad_roots == 0 .and. report%bad_mirrors == 0 .and. &
                   size(clips) == 2)
        n = size(clips(1)%root_times)
        call check("Wegspur gespiegelt: x negiert, y und z gleich", &
                   all(clips(2)%root_values(1, :) == -clips(1)%root_values(1, :)) .and. &
                   all(clips(2)%root_values(2:3, :) == clips(1)%root_values(2:3, :)))
        call check("Wegspur gespiegelt: Gier negiert", all(clips(2)%root_values(4, :) == -clips(1)%root_values(4, :)))
        call check("Gegenprobe: das Original wandert nach +x und dreht nach links", &
                   clips(1)%root_values(1, n) > 0.2_c_float .and. clips(1)%root_values(4, n) > 0.5_c_float)
        call root_delta(clips(1)%root_times, clips(1)%root_values, 1.0_c_float, 0.2_c_float, 0.7_c_float, .true., plain)
        call root_delta(clips(2)%root_times, clips(2)%root_values, 1.0_c_float, 0.2_c_float, 0.7_c_float, .true., flipped)
        call check("root_delta gespiegelt = (−dx, dy, dz, −Gier) (< 1e-6)", &
                   maxval(abs(flipped - [-plain(1), plain(2), plain(3), -plain(4)])) < 1.0e-6_c_float)
        call check("Gegenprobe: root_delta des Originals hat dx ≠ 0", abs(plain(1)) > 1.0e-3_c_float)
        call check("Wurzelknoten ohne Partner bleibt", clips(2)%root_node == BECKEN .and. &
                   clips(2)%root_mask == clips(1)%root_mask)
    end subroutine case_root

    ! Zeilen event meinen die Namen der Datei, auch in einem gespiegelten Ablauf (geerbt aus der Quelle); danach werden
    ! die Namen gespiegelt.
    subroutine case_edit_events
        type(rig) :: skeleton
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        type(clip), allocatable :: clips(:)

        skeleton = make_rig()
        edits(1)%name = "Lehnen links"
        edits(1)%base = "Lehnen rechts"
        edits(1)%derived = .true.
        edits(1)%mirror = .true.
        allocate (edits(1)%events(1))
        edits(1)%events(1)%name = "Schritt links"
        edits(1)%events(1)%ordinal = 1
        edits(1)%events(1)%has_at = .true.
        edits(1)%events(1)%at = 0.3_c_float
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        call check("event Schritt links#1 at=0.3 trifft im gespiegelten Ablauf, heißt danach Schritt rechts", &
                   report%unknown_events == 0 .and. trim(clips(2)%event_names(1)) == "Schritt rechts" .and. &
                   abs(clips(2)%event_times(1) - 0.3_c_float) < 1.0e-6_c_float)
        edits(1)%mirror = .false.
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation)
        call check("Gegenprobe: ohne mirror bleibt der Name", trim(clips(2)%event_names(1)) == "Schritt links")
        edits(1)%mirror = .true.
        clips = skeleton%clips
        call apply_clip_edits(clips, edits, report, skeleton%names, skeleton%parent, skeleton%rotation, skeleton%scale, &
                              skeleton%translation, [mirror_rule("Li", "Re")])
        call check("eigene Regeln ohne Treffer: abgelehnt, der Bericht nennt einen seitlichen Knoten", &
                   report%bad_mirrors == 1 .and. index(report%mirror_reason, "seitlich") > 0 .and. &
                   index(report%mirror_reason, "Lehnen links: ") == 1)
    end subroutine case_edit_events

end program clip_mirror_check
